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
import scala.scalanative.unsafe.sizeOf

import boilerplate.nullable.*

/** Aligned memory for C, zeroed at the start of its lifetime and wiped at the end: the memory a
  * `llama_batch`, a libuv request or a `SQLITE_STATIC` bind holds by address. Allocate with
  * [[NativeBuffer$.allocate allocate]], work through its views with `use` and `span`, and end it with
  * `free`.
  *
  * The bytes live in a collector-managed array, held from `allocate` until `free` so an address only C
  * keeps stays the buffer's. A view that outlives its scope keeps the array alive, so it reaches the
  * buffer's own memory, wiped after `free`, and never memory handed to another allocation.
  *
  * The memory counts against the collector's heap and returns to it once `free` has run and no view is
  * reachable; Scala Native does not return heap memory to the operating system, so a process keeps the
  * high-water mark of its buffers.
  *
  * `use`, `span` and `free` may run on any thread, `free` raising while a view is in use on any of them;
  * ordering writes to the bytes between threads is the caller's.
  */
final class NativeBuffer private (
  // Shared across threads: volatile, and cleared once by `free`.
  @(sharable @field) @volatile private var backing: Array[Byte] | Null, // scalafix:ok DisableSyntax.var
  private val offset: Int,
  val length: Int,
  val alignment: Int
):
  // 0 idle, n > 0 that many views in use, Int.MinValue freed: one atomic cell, so `free` cannot slip in
  // between a use's liveness check and its view.
  private val state = new AtomicInteger(0)

/** Provides the constructor and the operations of [[boilerplate.NativeBuffer NativeBuffer]]. */
object NativeBuffer:
  // C may hold a buffer's address where the collector cannot see it, so each array is rooted here from
  // allocate until free. A concurrent set, so `@sharable` tells -Ycheck-reentrant the sharing is meant.
  @sharable private val live = java.util.concurrent.ConcurrentHashMap.newKeySet[AnyRef]()

  /** `length` zeroed bytes aligned to `alignment`, a power of two of at least 8. Requires `length > 0`
    * and `length <= Int.MaxValue - (alignment - 1)`, the slack the alignment takes.
    */
  def allocate(length: Int, alignment: Int): NativeBuffer =
    require(length > 0, "buffer length must be positive")
    require(alignment >= 8 && (alignment & (alignment - 1)) == 0, "alignment must be a power of two of at least 8")
    require(length <= Int.MaxValue - (alignment - 1), "buffer too large for its alignment")
    val backing = new Array[Byte](length + alignment - 1)
    val base = backing.atUnsafe(0).toLong
    val offset = (((base + alignment - 1) & ~(alignment.toLong - 1)) - base).toInt
    val _ = live.add(backing)
    new NativeBuffer(backing, offset, length, alignment)

  extension (b: NativeBuffer)
    /** Runs `f` on a writable view of the whole buffer. Raises once the buffer is freed. */
    def use[A](f: Slice[Write]^ => A): A =
      val a = enter(b)
      try f(Slice.of(a, b.offset, b.length))
      finally exit(b)

    /** Runs `f` on a writable view of the buffer's `length / sizeOf[A]` elements of `A`. Raises once the
      * buffer is freed.
      */
    def span[A, B](f: Span[A, Write]^ => B)(using Tag[A]): B =
      val a = enter(b)
      try f(Span.anchored[A](a, a.atUnsafe(b.offset).asInstanceOf[Ptr[A]], b.length / sizeOf[A].toInt)) // scalafix:ok DisableSyntax.asInstanceOf
      finally exit(b)

    /** Wipes the bytes and lets the memory go. Idempotent; raises while a view is in use, since freeing
      * memory mid-use is a programmer error.
      */
    def free(): Unit = release(b)
  end extension

  @tailrec private def enter(b: NativeBuffer): Array[Byte] =
    val s = b.state.get()
    if s < 0 then throw new IllegalStateException("native buffer already freed") // scalafix:ok DisableSyntax.throw
    else if !b.state.compareAndSet(s, s + 1) then enter(b)
    else b.backing.unsafe("native buffer already freed")

  private def exit(b: NativeBuffer): Unit =
    val _ = b.state.decrementAndGet()

  @tailrec private def release(b: NativeBuffer): Unit =
    val s = b.state.get()
    if s == Int.MinValue then ()
    else if s > 0 then throw new IllegalStateException("native buffer is in use") // scalafix:ok DisableSyntax.throw
    else if b.state.compareAndSet(0, Int.MinValue) then
      b.backing.fold(()) { a =>
        Slice.of(a, b.offset, b.length).wipe()
        val _ = live.remove(a)
      }
      b.backing = null // scalafix:ok DisableSyntax.null
    else release(b)
end NativeBuffer
