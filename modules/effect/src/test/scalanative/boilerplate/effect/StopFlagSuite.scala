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

import java.util.concurrent.CountDownLatch

import scala.concurrent.duration.*
import scala.scalanative.unsafe.*

import cats.effect.IO
import cats.effect.kernel.Resource
import munit.CatsEffectSuite

import boilerplate.StopFlag

// The libraries that poll, in miniature (resources/scala-native/stop_flag_harness.c). The calls that run long
// are @blocking, as a binding declares them.
@extern
object StopFlagHarness:
  def sf_now_ns(): Long = extern
  def sf_last_ran(): Long = extern
  def sf_call_bool(poll: CFuncPtr1[CVoidPtr, CBool], data: CVoidPtr): CBool = extern
  def sf_call_int(poll: CFuncPtr1[CVoidPtr, CInt], data: CVoidPtr): CInt = extern
  @blocking def sf_compute(poll: CFuncPtr1[CVoidPtr, CBool], data: CVoidPtr, nodes: Long, workNs: Long): Long = extern
  @blocking def sf_compute_int(poll: CFuncPtr1[CVoidPtr, CInt], data: CVoidPtr, steps: Long, workNs: Long): Long = extern
  @blocking def sf_load(progress: CFuncPtr2[CFloat, CVoidPtr, CBool], data: CVoidPtr, tensors: Long, workNs: Long): CBool = extern
  def sf_stopped_at(): Long = extern
  def sf_watch_start(poll: CFuncPtr1[CVoidPtr, CBool], data: CVoidPtr): CVoidPtr = extern
  @blocking def sf_watch_join(w: CVoidPtr): Long = extern
end StopFlagHarness

class StopFlagSuite extends CatsEffectSuite:
  import StopFlagHarness.*

  private val NodeNs = 100000L

  // The recipe: set in the cancelable step's finaliser, cleared when the step has ended, however it ended.
  private def compute(flag: StopFlag, nodes: Long): IO[Long] =
    IO.blocking(sf_compute(StopFlag.poll, flag.toPtr, nodes, NodeNs)).cancelable(IO(flag.set())).guarantee(IO(flag.clear()))

  private def statement(flag: StopFlag, steps: Long): IO[Long] =
    IO.blocking(sf_compute_int(StopFlag.poll, flag.toPtr, steps, NodeNs)).cancelable(IO(flag.set())).guarantee(IO(flag.clear()))

  // Starts a long call, cancels it once it is under way, and gives how many nodes it ran.
  private def cancelled(call: IO[Long]): IO[Long] =
    for
      fiber <- call.start
      _ <- IO.sleep(50.millis)
      _ <- fiber.cancel
    yield sf_last_ran()

  test("the bool and int polls answer through the pointer: fresh, set, cleared"):
    val flag = StopFlag()
    val boolPoll: CFuncPtr1[CVoidPtr, CBool] = StopFlag.poll
    val intPoll: CFuncPtr1[CVoidPtr, CInt] = StopFlag.poll
    def read = (sf_call_bool(boolPoll, flag.toPtr), sf_call_int(intPoll, flag.toPtr), flag.isSet)
    val fresh = read
    flag.set()
    val raised = read
    flag.clear()
    val cleared = read
    flag.free()
    assertEquals((fresh, raised, cleared), ((false, 0, false), (true, 1, true), (false, 0, false)))

  test("the cell starts a 128-byte line of its own"):
    val flag = StopFlag()
    try assertEquals(flag.toPtr.toLong % 128, 0L)
    finally flag.free()

  test("a library's own thread, never admitted to the runtime, sees the set"):
    val flag = StopFlag()
    val watcher = sf_watch_start(StopFlag.poll, flag.toPtr)
    val setAt = sf_now_ns()
    flag.set()
    val seenAt = sf_watch_join(watcher)
    flag.free()
    assert(seenAt >= setAt, s"the watcher gave up after two seconds (seen at ${seenAt.toString})")

  test("a cancel stops the compute at its next poll"):
    val flag = StopFlag()
    cancelled(compute(flag, 100000L))
      .map { ran =>
        assert(ran > 0L && ran < 100000L, s"${ran.toString} of 100000 nodes ran")
        assert(!flag.isSet)
      }
      .guarantee(IO(flag.free()))

  test("cancelling a model load's fiber stops the load at its next tensor, the fraction recorded and the flag clear after"):
    val flag = StopFlag()
    val load = IO.blocking(sf_load(StopFlag.poll, flag.toPtr, 100000L, NodeNs)).cancelable(IO(flag.set())).guarantee(IO(flag.clear()))
    (for
      fiber <- load.start
      _ <- IO.sleep(50.millis)
      _ <- fiber.cancel
      outcome <- fiber.join
    yield
      val at = sf_stopped_at()
      assert(outcome.isCanceled, outcome.toString)
      assert(at > 0L && at < 100000L, s"stopped at tensor ${at.toString} of 100000")
      assertEquals(flag.progress, at.toFloat / 100000f)
      assert(!flag.isSet)
    ).guarantee(IO(flag.free()))

  test("after a cancel, a call outside the recipe on the same flag runs to its end, and so does the next call"):
    val flag = StopFlag()
    (for
      _ <- cancelled(compute(flag, 100000L))
      outside <- IO.blocking(sf_compute(StopFlag.poll, flag.toPtr, 100L, NodeNs))
      next <- compute(flag, 100L)
    yield assertEquals((outside, next), (100L, 100L))).guarantee(IO(flag.free()))

  test("cleared after the step, a cancel landing before the call stops it at the first poll; cleared inside, it is lost"):
    // The step waits at a latch the finaliser opens, so the set lands before the call starts.
    def held(flag: StopFlag, clearInside: Boolean): IO[Long] =
      val latch = CountDownLatch(1)
      val step = IO
        .blocking {
          latch.await()
          if clearInside then flag.clear()
          sf_compute(StopFlag.poll, flag.toPtr, 2000L, NodeNs)
        }
        .cancelable(IO(flag.set()) *> IO(latch.countDown()))
        .guarantee(IO(flag.clear()))
      for
        fiber <- step.start
        _ <- IO.sleep(20.millis)
        _ <- fiber.cancel
      yield sf_last_ran()
    end held
    val flag = StopFlag()
    (for
      after <- held(flag, clearInside = false)
      inside <- held(flag, clearInside = true)
    yield assertEquals((after, inside), (1L, 2000L))).guarantee(IO(flag.free()))

  test("the int poll stops a statement loop at its next poll, and a statement outside the recipe then runs"):
    val flag = StopFlag()
    (for
      ran <- cancelled(statement(flag, 100000L))
      outside <- IO.blocking(sf_compute_int(StopFlag.poll, flag.toPtr, 100L, NodeNs))
    yield
      assert(ran > 0L && ran < 100000L, s"${ran.toString} of 100000 steps ran")
      assertEquals(outside, 100L)
    ).guarantee(IO(flag.free()))

  test("a scoped flag outlives the context acquired inside it, and is freed after"):
    def context(f: StopFlag, events: cats.effect.Ref[IO, List[String]]): Resource[IO, Unit] =
      Resource.make(events.update(_ :+ "context made"))(_ =>
        events.update(_ :+ s"context released, poll reads ${sf_call_bool(StopFlag.poll, f.toPtr).toString}")
      )
    for
      events <- IO.ref(List.empty[String])
      flag <- StopFlag.scoped.absolve.flatMap(f => context(f, events).map(_ => f)).use(f => IO(f.set()).as(f))
      log <- events.get
      freed <- IO(flag.toPtr).attempt
    yield
      assertEquals(log, List("context made", "context released, poll reads true"))
      assertEquals(freed.left.map(_.getMessage), Left("stop flag is freed"))

  test("after free a late poll reads stop, every other use raises, and a second free does nothing"):
    val flag = StopFlag()
    val late = flag.toPtr
    flag.free()
    def raised(f: => Any) = scala.util.Try(f).failed.toOption.map(_.getMessage)
    assert(sf_call_bool(StopFlag.poll, late))
    assertEquals(
      List(raised(flag.toPtr), raised(flag.set()), raised(flag.clear()), raised(flag.isSet)),
      List.fill(4)(Some("stop flag is freed"))
    )
    flag.free()
end StopFlagSuite
