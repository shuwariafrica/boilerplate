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

import scala.annotation.implicitNotFound
import scala.annotation.internal.sharable
import scala.scalanative.libc.stdatomic.AtomicInt
import scala.scalanative.libc.stdatomic.memory_order
import scala.scalanative.unsafe.CBool
import scala.scalanative.unsafe.CFloat
import scala.scalanative.unsafe.CFuncPtr1
import scala.scalanative.unsafe.CFuncPtr2
import scala.scalanative.unsafe.CInt
import scala.scalanative.unsafe.CVoidPtr
import scala.scalanative.unsafe.Ptr
import scala.scalanative.unsafe.UnsafeRichArray
import scala.scalanative.unsafe.extern
import scala.scalanative.unsafe.name

/** A request to stop that C reads through a bundled poll, entering no Scala: for a library that
  * asks whether to stop at a rate the binding does not set, such as ggml's abort callback after
  * every graph node, or SQLite's progress handler used as a cancel. Give the library
  * [[StopFlag$.poll poll]] and `toPtr`; set the flag in the finaliser of the step that runs the
  * call, and clear it once that step has ended, however it ended, so whatever runs next on the
  * library's context starts clear:
  *
  * {{{
  * IO.blocking(llama_decode(ctx, batch)).cancelable(IO(flag.set())).guarantee(IO(flag.clear()))
  * }}}
  *
  * A library that reports progress as it goes, as llama's model load does, takes the progress poll:
  * it records the fraction reported, which [[StopFlag$.progress progress]] reads, and answers to go
  * on while the flag is clear.
  *
  * The flag is one `int` at the start of 128 bytes of its own, so no neighbour's writes turn the
  * poll's read into a cache miss. Its address is valid from creation until `free`: free it only
  * once the library can no longer poll, after `llama_free` or after the handler is removed. `set`,
  * `clear`, `isSet` and `progress` may run on any thread.
  */
final class StopFlag private (private val backing: Array[Byte], private val offset: Int)

object StopFlag:
  // C holds the flag's address where the collector cannot see it, so each array is rooted here from
  // creation until free. A concurrent set, so `@sharable` tells -Ycheck-reentrant the sharing is meant.
  @sharable private val live = java.util.concurrent.ConcurrentHashMap.newKeySet[Array[Byte]]()

  final private val Line = 128

  /** A clear flag. */
  def apply(): StopFlag =
    val backing = new Array[Byte](2 * Line - 1)
    val base = backing.atUnsafe(0).toLong
    val offset = (((base + Line - 1) & ~(Line.toLong - 1)) - base).toInt
    val _ = live.add(backing)
    new StopFlag(backing, offset)

  /** The poll to give a C library with the flag's `toPtr`, typed for the callback the library
    * declares: `bool (*)(void *)` or `int (*)(void *)`, which answer `true` or `1` once the flag is
    * set; or the progress callback `bool (*)(float, void *)`, which records the fraction and
    * answers `true`, to go on, while the flag is clear.
    */
  def poll[F](using p: Poll[F]): F = p.function

  /** The callbacks a poll is bundled for. */
  @implicitNotFound(
    "A stop flag's poll is bundled for bool (*)(void *), int (*)(void *) and the progress callback bool (*)(float, void *)"
  )
  final class Poll[F] private (private[StopFlag] val function: F)

  object Poll:
    /** Answers `true` once the flag is set: ggml's abort callback. */
    given bool: Poll[CFuncPtr1[CVoidPtr, CBool]] = new Poll(Bundled.pollBoolAddress())

    /** Answers `1` once the flag is set: SQLite's progress handler. */
    given int: Poll[CFuncPtr1[CVoidPtr, CInt]] = new Poll(Bundled.pollIntAddress())

    /** Records the fraction reported and answers `true`, to go on, while the flag is clear: llama's
      * model-load progress callback, whose `false` stops the load.
      */
    given progress: Poll[CFuncPtr2[CFloat, CVoidPtr, CBool]] = new Poll(Bundled.progressAddress())

  extension (f: StopFlag)
    /** Asks the library to stop at its next poll. */
    def set(): Unit = cell(f).store(1, memory_order.memory_order_relaxed)

    /** Withdraws the request. */
    def clear(): Unit = cell(f).store(0, memory_order.memory_order_relaxed)

    def isSet: Boolean = cell(f).load(memory_order.memory_order_relaxed) != 0

    /** The fraction the progress poll last recorded, from 0 before any. */
    def progress: Float =
      java.lang.Float.intBitsToFloat(atomic(address(f) + 4).load(memory_order.memory_order_relaxed))

    /** The user data to give the library with [[StopFlag$.poll poll]]. */
    def toPtr: CVoidPtr = address(f)

    /** Sets the flag, so a library that polls late reads stop, and lets the memory go. Idempotent;
      * every other use after it raises.
      */
    def free(): Unit =
      if live.contains(f.backing) then
        atomic(f.backing.atUnsafe(f.offset)).store(1, memory_order.memory_order_relaxed)
        val _ = live.remove(f.backing)
  end extension

  private def address(f: StopFlag): Ptr[Byte] =
    if !live.contains(f.backing) then throw new IllegalStateException("stop flag is freed") // scalafix:ok DisableSyntax.throw
    f.backing.atUnsafe(f.offset)

  private def cell(f: StopFlag): AtomicInt = atomic(address(f))

  private def atomic(p: Ptr[Byte]): AtomicInt = new AtomicInt(p.asInstanceOf[Ptr[CInt]]) // scalafix:ok DisableSyntax.asInstanceOf

  // Scala takes no extern function's address without a runtime entry around it, so the bundled C
  // (resources/scala-native/boilerplate_stop_flag.c) hands the polls' addresses over.
  @extern private object Bundled:
    @name("scalanative_boilerplate_stop_poll_bool_address")
    def pollBoolAddress(): CFuncPtr1[CVoidPtr, CBool] = extern

    @name("scalanative_boilerplate_stop_poll_int_address")
    def pollIntAddress(): CFuncPtr1[CVoidPtr, CInt] = extern

    @name("scalanative_boilerplate_stop_progress_address")
    def progressAddress(): CFuncPtr2[CFloat, CVoidPtr, CBool] = extern
end StopFlag
