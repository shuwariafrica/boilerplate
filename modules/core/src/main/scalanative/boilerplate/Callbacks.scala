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

import java.util.concurrent.atomic.AtomicReferenceArray

import scala.annotation.internal.sharable
import scala.annotation.publicInBinary
import scala.scalanative.runtime.Intrinsics
import scala.scalanative.runtime.fromRawPtr
import scala.scalanative.unsafe.CVoidPtr

import boilerplate.nullable.*

/** The Scala objects a C library calls back into, each named by a [[Callbacks.Token Token]] C
  * carries as its `void*` user data. A token names a slot and that slot's generation, so a token
  * kept after its release - C calling back late - finds nothing, never the slot's next occupant.
  *
  * Two registries share one surface: [[Callbacks.Confined Confined]] for one owning thread, and
  * [[Callbacks.Shared Shared]] for look-ups from any thread. A callback reads its object through
  * `fold`, whose absent case is a value the callback returns to C: an exception must not unwind
  * through C frames.
  *
  * With the Immix or Commix collector and multithreading, a callback C makes on a thread not then
  * running Scala - a library's own thread, or the calling thread inside an `@blocking` extern call -
  * first enters the runtime through one process-wide lock, which a collection also holds: such
  * entries are serialised across threads and wait out a collection in progress. A callback on the
  * calling thread inside a plain extern call does not take it.
  */
object Callbacks:
  /** What C carries as a callback's user data: a slot index in the low 24 bits and that slot's
    * generation in the high 40. Never zero, so a NULL `void*` is never a live token.
    */
  opaque type Token = Long

  /** Provides the door from C's `void*` to a [[Token]]. */
  object Token:
    /** The token a C callback received as its user data; NULL gives a token that names nothing. */
    def of(data: CVoidPtr | Null): Token = data.fold(0L)(_.toLong)

    given tokenEquality: CanEqual[Token, Token] = CanEqual.derived

  extension (t: Token)
    /** The `void*` to hand C as the callback's user data. */
    def toPtr: CVoidPtr = fromRawPtr[Byte](Intrinsics.castLongToRawPtr(t))

  /** The most objects one registry holds at once. */
  val Capacity: Int = 1 << IndexBits

  private inline val IndexBits = 24
  private inline val IndexMask = (1L << IndexBits) - 1
  private inline val GenerationMask = (1L << (64 - IndexBits)) - 1

  // Each registry starts its generations at its own seed, so another registry's token finds nothing unless
  // index and generation both match: a 2^-40 chance per stale look-up.
  private def seed(): Long =
    val mixed = (System.nanoTime() ^ System.identityHashCode(new Object).toLong * 0x9e3779b97f4a7c15L) & GenerationMask
    if mixed == 0L then 1L else mixed

  private def next(generation: Long): Long =
    val n = (generation + 1) & GenerationMask
    if n == 0L then 1L else n

  private def token(index: Int, generation: Long): Token = (generation << IndexBits) | index.toLong

  private def indexOf(t: Token): Int = (t & IndexMask).toInt

  private def generationOf(t: Token): Long = t >>> IndexBits

  /** A registry for one owning thread: every store, look-up and release happens on it. Nothing is
    * synchronised, and nothing is allocated once it has grown to its working size - for a loop that
    * registers a holder per I/O request.
    *
    * Under `-Ycheck-reentrant`, an object holding one marks that val
    * `@scala.annotation.internal.unshared`, since keeping it to one thread is the holder's.
    */
  // Arrays and an index stack mutated in place: this is the per-request path of an event loop, which
  // a persistent structure would make allocate per store.
  // scalafix:off DisableSyntax.var, DisableSyntax.while
  final class Confined[A <: AnyRef] private ():
    private var values: Array[AnyRef | Null] = new Array[AnyRef | Null](Confined.Initial)
    private val start = seed()
    private var generations: Array[Long] = Array.fill(Confined.Initial)(start)
    private var free: Array[Int] = Array.tabulate(Confined.Initial)(i => Confined.Initial - 1 - i)
    private var freeCount: Int = Confined.Initial

    /** Registers `a` and returns the token that names it until [[release]]. */
    def store(a: A): Token =
      if freeCount == 0 then grow()
      freeCount -= 1
      val i = free(freeCount)
      val g = next(generations(i))
      generations(i) = g
      values(i) = a
      token(i, g)

    /** `present` of the object `t` names, or `absent` when it names none: released, never stored,
      * or another registry's.
      */
    inline def fold[B](t: Token)(inline absent: B)(inline present: A => B): B =
      lookup(t).fold(absent)(v => present(v.asInstanceOf[A])) // scalafix:ok DisableSyntax.asInstanceOf

    /** Releases the object `t` names; false when it names none. */
    def release(t: Token): Boolean =
      val i = indexOf(t)
      if i < values.length && generations(i) == generationOf(t) && values(i).fold(false)(_ => true) then
        values(i) = null // scalafix:ok DisableSyntax.null
        generations(i) = next(generations(i))
        free(freeCount) = i
        freeCount += 1
        true
      else false

    @publicInBinary private[Callbacks] def lookup(t: Token): AnyRef | Null =
      val i = indexOf(t)
      if i < values.length && generations(i) == generationOf(t) then values(i) else null // scalafix:ok DisableSyntax.null

    private def grow(): Unit =
      val n = values.length
      require(n < Capacity, "callback registry full")
      val m = math.min(Capacity, n * 2)
      values = java.util.Arrays.copyOf(values, m)
      generations = java.util.Arrays.copyOf(generations, m)
      java.util.Arrays.fill(generations, n, m, start)
      free = java.util.Arrays.copyOf(free, m)
      var k = m - 1
      while k >= n do
        free(freeCount) = k
        freeCount += 1
        k -= 1
    end grow
  end Confined
  // scalafix:on DisableSyntax.var, DisableSyntax.while

  /** Provides the constructor for [[Callbacks.Confined Confined]]. */
  object Confined:
    private val Initial = 64

    /** An empty registry; it grows by doubling as entries are stored. */
    def apply[A <: AnyRef](): Confined[A] = new Confined[A]()

  /** A registry whose look-ups may run on any thread - a C library's own threads included -
    * concurrently with stores and releases. A look-up takes no lock and allocates nothing; store
    * and release take a lock, and store allocates one entry.
    *
    * `release` does not wait for a look-up already running on another thread: free the state behind
    * a callback only once C can no longer be inside it - after the call that runs the callback
    * returns, or in the destructor C calls when it lets go of the user data.
    */
  // As Confined, mutated in place; chunks are appended and never copied, so a look-up holding the older
  // directory sees the same slots a release clears.
  // scalafix:off DisableSyntax.var, DisableSyntax.while
  final class Shared[A <: AnyRef] private ():
    // Shared across threads: every write is under `lock`; a look-up reads the volatile directory and atomic slots.
    @sharable @volatile private var chunks: Array[AtomicReferenceArray[Shared.Entry | Null]] =
      Array(new AtomicReferenceArray[Shared.Entry | Null](Shared.ChunkSize))
    private val start = seed()
    @sharable private var generations: Array[Long] = Array.fill(Shared.ChunkSize)(start)
    @sharable private var free: Array[Int] = Array.tabulate(Shared.ChunkSize)(i => Shared.ChunkSize - 1 - i)
    @sharable private var freeCount: Int = Shared.ChunkSize
    private val lock = new Object

    /** Registers `a` and returns the token that names it until [[release]]. */
    def store(a: A): Token = lock.synchronized {
      if freeCount == 0 then grow()
      freeCount -= 1
      val i = free(freeCount)
      val g = next(generations(i))
      generations(i) = g
      chunks(i >>> Shared.ChunkBits).set(i & Shared.ChunkMask, new Shared.Entry(g, a))
      token(i, g)
    }

    /** `present` of the object `t` names, or `absent` when it names none: released, never stored,
      * or another registry's.
      */
    inline def fold[B](t: Token)(inline absent: B)(inline present: A => B): B =
      lookup(t).fold(absent)(v => present(v.asInstanceOf[A])) // scalafix:ok DisableSyntax.asInstanceOf

    /** Releases the object `t` names; false when it names none. */
    def release(t: Token): Boolean = lock.synchronized {
      val i = indexOf(t)
      val cs = chunks
      if (i >>> Shared.ChunkBits) < cs.length then
        val chunk = cs(i >>> Shared.ChunkBits)
        chunk.get(i & Shared.ChunkMask).fold(false) { e =>
          if e.generation != generationOf(t) then false
          else
            chunk.set(i & Shared.ChunkMask, null) // scalafix:ok DisableSyntax.null
            generations(i) = next(generations(i))
            free(freeCount) = i
            freeCount += 1
            true
        }
      else false
      end if
    }

    @publicInBinary private[Callbacks] def lookup(t: Token): AnyRef | Null =
      val i = indexOf(t)
      val cs = chunks
      if (i >>> Shared.ChunkBits) < cs.length then
        cs(i >>> Shared.ChunkBits)
          .get(i & Shared.ChunkMask)
          .fold[AnyRef | Null](null)(e => if e.generation == generationOf(t) then e.value else null) // scalafix:ok DisableSyntax.null
      else null // scalafix:ok DisableSyntax.null

    private def grow(): Unit =
      val n = generations.length
      require(n < Capacity, "callback registry full")
      chunks = chunks :+ new AtomicReferenceArray[Shared.Entry | Null](Shared.ChunkSize)
      generations = java.util.Arrays.copyOf(generations, n + Shared.ChunkSize)
      java.util.Arrays.fill(generations, n, n + Shared.ChunkSize, start)
      free = java.util.Arrays.copyOf(free, n + Shared.ChunkSize)
      var k = n + Shared.ChunkSize - 1
      while k >= n do
        free(freeCount) = k
        freeCount += 1
        k -= 1
    end grow
  end Shared
  // scalafix:on DisableSyntax.var, DisableSyntax.while

  /** Provides the constructor for [[Callbacks.Shared Shared]]. */
  object Shared:
    private val ChunkBits = 6
    private val ChunkSize = 1 << ChunkBits
    private val ChunkMask = ChunkSize - 1

    final private class Entry(val generation: Long, val value: AnyRef)

    /** An empty registry; it grows by 64 slots at a time. */
    def apply[A <: AnyRef](): Shared[A] = new Shared[A]()
end Callbacks
