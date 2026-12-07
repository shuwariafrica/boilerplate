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
import cats.effect.testkit.TestControl
import munit.CatsEffectSuite

import boilerplate.TypedError

final case class StepRefused(code: Int) extends TypedError(s"refused with $code", None)

// A step that ignores cancellation and returns only once its gate opens stands in for a blocking C call;
// the finaliser opens the gate, as setting a progress or abort flag makes the call return.
class CancelableSuite extends CatsEffectSuite:
  test("cancelling runs the finaliser, which makes the step return, and the cancel completes"):
    TestControl.executeEmbed {
      for
        gate <- IO.deferred[Unit]
        finalised <- IO.ref(false)
        step = gate.get.as(1).uncancelable: Eff[StepRefused, Int]
        fiber <- step.cancelable(finalised.set(true) *> gate.complete(()).void).absolve.start
        _ <- IO.sleep(1.second)
        _ <- fiber.cancel
        outcome <- fiber.join
        ran <- finalised.get
      yield
        assert(ran)
        assert(outcome.isCanceled)
    }

  test("a step that finishes first keeps its value and its typed error, and the finaliser does not run"):
    TestControl.executeEmbed {
      for
        finalised <- IO.ref(false)
        ok <- (Eff.succeed(7): Eff[StepRefused, Int]).cancelable(finalised.set(true)).either.absolve
        ko <- (Eff.fail(StepRefused(5)): Eff[StepRefused, Int]).cancelable(finalised.set(true)).either.absolve
        ran <- finalised.get
      yield
        assertEquals(ok, Right(7))
        assertEquals(ko, Left(StepRefused(5)))
        assert(!ran)
    }
end CancelableSuite
