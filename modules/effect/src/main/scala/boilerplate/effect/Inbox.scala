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
package boilerplate.effect

import java.util.concurrent.atomic.AtomicInteger

import scala.util.control.NonFatal

import cats.effect.IO
import cats.effect.kernel.Resource
import cats.effect.std.Queue
import cats.effect.std.unsafe.BoundedQueue

import boilerplate.Check

/** A bounded place values arrive at from outside the effect - a C library's own threads, a
  * library's callback on a thread of its own, any thread at all - for fibers to take, in the order
  * each thread offered them.
  *
  * An offer never blocks and never raises: it answers whether the value was taken in, and is
  * refused while the inbox is full and once its resource is released, so the caller decides what a
  * refusal means - drop the value, count it, or try again. A C library's thread that calls back
  * into Scala must not wait on Scala, and must not see an exception. A value taken in is either
  * taken by a fiber or, where the inbox was released first, handed to its leftover handler.
  */
final class Inbox[A] private (private val queue: BoundedQueue[IO, A], private val state: AtomicInteger):
  /** Takes `a` in where there is room and the inbox is open, from any thread, without blocking or
    * raising.
    */
  def offer(a: A): Boolean =
    // Counted in before the open test, so a release that closes the inbox waits for this offer to finish and its value
    // reaches the drain. A raise must not reach the caller, which may be C's frames.
    if state.incrementAndGet() < 0 then
      val _ = state.decrementAndGet()
      false
    else
      // cats-effect's put raises only its full signal, which `unsafeTryOffer` answers `false` for, and before it places
      // the value; a raise past that comes from waking a waiting fiber, so the value went in.
      try queue.unsafeTryOffer(a)
      catch case NonFatal(_) => true
      finally
        val _ = state.decrementAndGet()

  /** The next value, waiting for one to arrive. */
  def take: UEff[A] = queue.take
end Inbox

object Inbox:
  // The state's sign bit marks a released inbox; the rest counts offers under way.
  private val Closed = Int.MinValue

  /** An inbox for at most `capacity` values, 2 to 65,533, refusing every offer once released;
    * values still in it then are dropped, for values that own nothing. A `capacity` outside that
    * range is a programmer error and raises.
    */
  def bounded[A](capacity: Int): EffResource[Nothing, Inbox[A]] =
    bounded(capacity, (_: A) => IO.unit)

  /** As the one-argument form, handing each value still in the inbox at release to `leftover`, once
    * offers under way have finished: a completion that owns memory is freed, not lost. Anything
    * `leftover` raises goes to the execution context's failure reporter, and the drain goes on.
    */
  def bounded[A](capacity: Int, leftover: A => UEff[Unit]): EffResource[Nothing, Inbox[A]] =
    Check(capacity > 1 && capacity < 65534, "capacity must be 2 to 65,533")
    Resource.make(Queue.unsafeBounded[IO, A](capacity).map(q => new Inbox(q, new AtomicInteger(0))))(i => release(i, leftover))

  private def release[A](i: Inbox[A], leftover: A => UEff[Unit]): IO[Unit] =
    def settled: IO[Unit] = IO(i.state.get & Int.MaxValue).flatMap(n => if n == 0 then IO.unit else IO.cede *> settled)
    def drain: IO[Unit] = i.queue.tryTakeN(None).flatMap {
      case Nil  => IO.unit
      case more =>
        more.foldLeft(IO.unit)((io, a) =>
          io *> leftover(a).absolve.handleErrorWith(t => IO.executionContext.flatMap(ec => IO(ec.reportFailure(t))))
        ) *>
          drain
    }
    IO(i.state.getAndUpdate(_ | Closed)) *> settled *> drain
end Inbox
