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

import scala.concurrent.duration.*

import cats.effect.IO
import cats.effect.kernel.Ref
import cats.effect.testkit.TestControl
import munit.CatsEffectSuite

import boilerplate.TypedError

final case class Crashed(run: Int) extends TypedError(s"run $run crashed", None)

// A worker supervised by `Eff.retry`, under virtual time: `resetAfter` restarts the schedule after a
// healthy run, and a crash loop still backs off and stops.
class SupervisionSuite extends CatsEffectSuite:
  // Runs an hour and then fails, until its tenth run, which returns.
  private def hourly(runs: Ref[IO, Int]): Eff[Crashed, Unit] =
    runs.updateAndGet(_ + 1).flatMap(k => if k >= 10 then IO.unit else IO.sleep(1.hour) *> IO.raiseError(Crashed(k)))

  private def crashing(runs: Ref[IO, Int]): Eff[Crashed, Unit] =
    runs.updateAndGet(_ + 1).flatMap(k => IO.raiseError(Crashed(k)))

  private val policy = RetryPolicy.exponential(1.second).withMaxAttempts(3)

  private def supervised(worker: Ref[IO, Int] => Eff[Crashed, Unit], p: RetryPolicy) =
    TestControl.executeEmbed {
      for
        runs <- IO.ref(0)
        delays <- IO.ref(List.empty[FiniteDuration])
        result <- Eff.retry(worker(runs), p, (_: Int, _: Crashed, d: FiniteDuration) => delays.update(d :: _)).either.absolve
        n <- runs.get
        seen <- delays.get
      yield (result, n, seen.reverse)
    }

  test("without resetAfter a long-running worker is given up after its third failure"):
    supervised(hourly, policy).map(r => assertEquals(r, (Left(Crashed(3)), 3, List(1.second, 2.seconds))))

  test("with resetAfter a worker that ran long enough is restarted every time, from the first delay"):
    supervised(hourly, policy.withResetAfter(10.minutes)).map(r => assertEquals(r, (Right(()), 10, List.fill(9)(1.second))))

  test("with resetAfter each healthy run is given a fresh cumulative-delay budget"):
    // The budget holds one delay: without the reset the second retry would exceed it.
    val budget = RetryPolicy.constant(1.second).withMaxCumulativeDelay(1.second)
    supervised(hourly, budget).map(r => assertEquals(r, (Left(Crashed(2)), 2, List(1.second)))) *>
      supervised(hourly, budget.withResetAfter(10.minutes)).map(r => assertEquals(r, (Right(()), 10, List.fill(9)(1.second))))

  test("with resetAfter a crash loop still backs off and stops at its bound"):
    supervised(crashing, policy.withResetAfter(10.minutes)).map(r => assertEquals(r, (Left(Crashed(3)), 3, List(1.second, 2.seconds))))

  test("with resetAfter a defect is not restarted"):
    TestControl.executeEmbed {
      for
        runs <- IO.ref(0)
        defect = runs.update(_ + 1) *> IO.raiseError[Unit](new IllegalStateException("bug"))
        outcome <- Eff.retry(defect: Eff[Crashed, Unit], policy.withResetAfter(1.minute)).absolve.attempt
        n <- runs.get
      yield
        assertEquals(outcome.left.map(_.getMessage), Left("bug"))
        assertEquals(n, 1)
    }

  test("resetAfter must be positive"):
    val _ = intercept[IllegalArgumentException](policy.withResetAfter(Duration.Zero))
end SupervisionSuite
