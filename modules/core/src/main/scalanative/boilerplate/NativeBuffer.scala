/*
 * Copyright (c) 2025, 2026 Boilerplate contributors.
 *
 * Permission is hereby granted, free of charge, to any person obtaining a copy of
 * this software and associated documentation files (the "Software"), to deal in
 * the Software without restriction, including without limitation the rights to
 * use, copy, modify, merge, publish, distribute, sublicense, and/or sell copies of
 * the Software, and to permit persons to whom the Software is furnished to do so,
 * subject to the following conditions:
 *
 * The above copyright notice and this permission notice shall be included in all
 * copies or substantial portions of the Software.
 *
 * THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR
 * IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY, FITNESS
 * FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL THE AUTHORS OR
 * COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER LIABILITY, WHETHER
 * IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING FROM, OUT OF OR IN
 * CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER DEALINGS IN THE SOFTWARE.
 */
package boilerplate

import java.util.concurrent.atomic.AtomicInteger

import scala.annotation.internal.sharable
import scala.annotation.meta.field
import scala.annotation.tailrec
import scala.language.experimental.captureChecking
import scala.scalanative.unsafe.Ptr
import scala.scalanative.unsafe.Tag
import scala.scalanative.unsafe.UnsafeRichArray

import boilerplate.nullable.*

/** Aligned memory for C, zeroed at the start of its lifetime and wiped at the end: the memory a
  * `llama_batch`, a libuv request or a `SQLITE_STATIC` bind holds by address. Allocate with
  * [[NativeBuffer$.allocate allocate]], work through its views with `use` and `span`, grow it to
  * the size a C call reports with `fit`, and end it with `free`.
  *
  * The bytes live in a collector-managed array, held from `allocate` until `free` so an address
  * only C keeps stays the buffer's. A view that outlives its scope keeps the array alive, so it
  * reaches the buffer's own memory, wiped after `free` or after the buffer grows, and never memory
  * handed to another allocation. Growing moves the bytes, so an address C was given before is no
  * longer the buffer's: grow only when C holds none.
  *
  * The memory counts against the collector's heap and returns to it once `free` has run and no view
  * is reachable; Scala Native does not return heap memory to the operating system, so a process
  * keeps the high-water mark of its buffers.
  *
  * `use`, `span`, `fit`, `grow` and `free` may run on any thread, `grow` and `free` raising while a
  * view is in use on any of them - and `fit`, which grows, with them: a buffer that C calls fill
  * through `fit` is one thread's at a time. Ordering writes to the bytes between threads is the
  * caller's.
  */
final class NativeBuffer private (
  // Shared across threads: published by `state`, and replaced by `grow` and cleared by `free` while no view is in use.
  @(sharable @field) private var backing: Array[Byte] | Null, // scalafix:ok DisableSyntax.var
  @(sharable @field) private var offset: Int, // scalafix:ok DisableSyntax.var
  @(sharable @field) @volatile private var size: Int, // scalafix:ok DisableSyntax.var
  val alignment: Int
):
  // 0 idle, n > 0 that many views in use, Growing while `grow` moves the bytes, Freed once freed: one atomic cell, so
  // neither `grow` nor `free` can slip in between a use's liveness check and its view.
  private val state = new AtomicInteger(0)

  // The writable view of the whole buffer, made once per backing array, so a use allocates nothing.
  @(sharable @field)
  private var whole: Slice[Write] = Slice.empty // scalafix:ok DisableSyntax.var

  /** The number of bytes the buffer holds. */
  def length: Int = size
end NativeBuffer

object NativeBuffer:
  // C may hold a buffer's address where the collector cannot see it, so each array is rooted here from
  // allocate until free. A concurrent set, so `@sharable` tells -Ycheck-reentrant the sharing is meant.
  @sharable private val live = java.util.concurrent.ConcurrentHashMap.newKeySet[AnyRef]()

  final private val Growing = -1
  final private val Freed = Int.MinValue

  /** What a C call made of the room it was given, as the call reports it: `done(n)` with its
    * result, or `need(n)` with the room it needs - bytes for `fit`, elements for `fitSpan`.
    */
  opaque type Fit = Long

  object Fit:
    /** The call is done; `n`, whatever it means to the call - a length written, or a code - is
      * `fit`'s result.
      */
    def done(n: Int): Fit = n.toLong & 0xffffffffL

    /** The call needs room for `n` bytes or elements, more than it was given. Requires `n > 0`. */
    def need(n: Int): Fit =
      Check(n > 0, "need takes a positive size")
      NeedBit | n.toLong

    given fitEquality: CanEqual[Fit, Fit] = CanEqual.derived
  end Fit

  final private val NeedBit = 1L << 32

  /** `length` zeroed bytes aligned to `alignment`, a power of two of at least 8. Requires
    * `length > 0` and `length <= Int.MaxValue - (alignment - 1)`, the slack the alignment takes.
    */
  def allocate(length: Int, alignment: Int): NativeBuffer =
    Check(length > 0, "buffer length must be positive")
    Check(alignment >= 8 && (alignment & (alignment - 1)) == 0, "alignment must be a power of two of at least 8")
    Check(length <= Int.MaxValue - (alignment - 1), "buffer too large for its alignment")
    val b = new NativeBuffer(null, 0, 0, alignment) // scalafix:ok DisableSyntax.null
    place(b, length)
    b

  extension (b: NativeBuffer)
    /** Runs `f` on a writable view of the whole buffer. Raises once the buffer is freed. */
    def use[A](f: Slice[Write]^ => A): A =
      enter(b)
      try f(b.whole)
      finally exit(b)

    /** Runs `f` on a writable view of the buffer's `length / sizeOf[A]` elements of `A`. Raises
      * once the buffer is freed.
      */
    def span[A, B](f: Span[A, Write]^ => B)(using Tag[A]): B =
      enter(b)
      try f(elements[A](b))
      finally exit(b)

    /** Runs `attempt`, a C call that reports the room it needs, over a writable view of the whole
      * buffer, growing the buffer and running it again while it reports `need` for more bytes than
      * it was given; gives the result it reports with `done`. Raises when a call reports `need` for
      * no more room than it had, or more than a buffer holds.
      */
    def fit(attempt: Slice[Write]^ => Fit): Int =
      @tailrec def go(): Int =
        enter(b)
        val v = b.whole
        val r =
          try attempt(v)
          finally exit(b)
        if (r & NeedBit) == 0L then r.toInt
        else
          retry(b, (r & 0xffffffffL).toInt, v.length)
          go()
      go()
    end fit

    /** As [[fit]], over the buffer's elements of `A`, `need` counting elements. */
    def fitSpan[A](attempt: Span[A, Write]^ => Fit)(using tag: Tag[A]): Int =
      @tailrec def go(): Int =
        enter(b)
        val v = elements[A](b)
        val r =
          try attempt(v)
          finally exit(b)
        if (r & NeedBit) == 0L then r.toInt
        else
          val n = (r & 0xffffffffL).toInt
          Check(n.toLong * tag.size <= Int.MaxValue, "C asked for more room than a buffer holds")
          retry(b, n * tag.size, v.length * tag.size)
          go()
      end go
      go()
    end fitSpan

    /** Grows the buffer to hold at least `length` bytes, keeping its bytes; a buffer that long
      * already is left as it is. The memory it moves from is wiped. Raises while a view is in use,
      * and once the buffer is freed.
      */
    def grow(length: Int): Unit =
      Check(length <= Int.MaxValue - (b.alignment - 1), "buffer too large for its alignment")
      if length > b.length then
        if !b.state.compareAndSet(0, Growing) then
          val s = b.state.get()
          if s == Freed then throw new IllegalStateException("native buffer already freed")
          else throw new IllegalStateException("native buffer is in use") // scalafix:ok DisableSyntax.throw
        try
          val old = b.backing.unsafe("native buffer already freed")
          val (oldOffset, oldSize) = (b.offset, b.size)
          // Doubling where that is more than asked keeps a buffer a stream of growing reports reaches from moving
          // every time.
          val most = Int.MaxValue - (b.alignment - 1)
          val doubled = if oldSize > most / 2 then most else oldSize * 2
          place(b, math.max(length, doubled))
          System.arraycopy(old, oldOffset, b.backing.unsafe("native buffer already freed"), b.offset, oldSize)
          Slice.of(old, oldOffset, oldSize).wipe()
          val _ = live.remove(old)
        finally b.state.set(0)
        end try
      end if
    end grow

    /** Wipes the bytes and lets the memory go. Idempotent; raises while a view is in use, since
      * freeing memory mid-use is a programmer error.
      */
    def free(): Unit = release(b)
  end extension

  // A zeroed backing of `length` bytes aligned to the buffer's alignment, rooted, with the view of the whole of it.
  private def place(b: NativeBuffer, length: Int): Unit =
    val backing = new Array[Byte](length + b.alignment - 1)
    val base = backing.atUnsafe(0).toLong
    val offset = (((base + b.alignment - 1) & ~(b.alignment.toLong - 1)) - base).toInt
    val _ = live.add(backing)
    b.backing = backing
    b.offset = offset
    b.size = length
    b.whole = Slice.of(backing, offset, length)

  // Grows to `need` for a call that reported it, which must be more than the `had` it was given.
  private def retry(b: NativeBuffer, need: Int, had: Int): Unit =
    if need <= had then throw new IllegalStateException(s"C asked for $need after being given $had") // scalafix:ok DisableSyntax.throw
    b.grow(need)

  private def elements[A](b: NativeBuffer)(using tag: Tag[A]): Span[A, Write] =
    val a = b.backing.unsafe("native buffer already freed")
    Span.writable[A](a.atUnsafe(b.offset).asInstanceOf[Ptr[A]], b.size / tag.size) // scalafix:ok DisableSyntax.asInstanceOf

  @tailrec private def enter(b: NativeBuffer): Unit =
    val s = b.state.get()
    if s == Freed then throw new IllegalStateException("native buffer already freed") // scalafix:ok DisableSyntax.throw
    else if s == Growing || !b.state.compareAndSet(s, s + 1) then enter(b)

  private def exit(b: NativeBuffer): Unit =
    val _ = b.state.decrementAndGet()

  @tailrec private def release(b: NativeBuffer): Unit =
    val s = b.state.get()
    if s == Freed then ()
    else if s > 0 then throw new IllegalStateException("native buffer is in use") // scalafix:ok DisableSyntax.throw
    else if s == 0 && b.state.compareAndSet(0, Freed) then
      b.backing.fold(()) { a =>
        b.whole.wipe()
        val _ = live.remove(a)
      }
      b.backing = null // scalafix:ok DisableSyntax.null
      b.whole = Slice.empty
    else release(b)
  end release
end NativeBuffer
