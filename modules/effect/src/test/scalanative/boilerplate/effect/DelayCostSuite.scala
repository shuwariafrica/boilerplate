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

import scala.scalanative.meta.LinktimeInfo
import scala.scalanative.unsafe.*

import cats.effect.IO
import cats.effect.unsafe.implicits.global
import munit.FunSuite

import boilerplate.TypedError

// A status-code step in miniature (resources/scala-native/delay_cost_harness.c).
@extern
object DelayCostHarness:
  def dc_reset(rows: Long): Unit = extern
  def dc_step(): CInt = extern
  def dc_column(): Long = extern

// Boehm's count of bytes allocated since the process started; linked only where Boehm is the collector.
@extern
object Boehm:
  def GC_get_total_bytes(): CSize = extern

final case class StepError(code: Int) extends TypedError(s"step failed: $code", None)

// What Eff.delay costs a step, in bytes allocated, beside IO.delay deciding the same status code inside with no
// Either: a binding steps every row of a query this way. Measured only where Boehm is linked, which counts every
// byte; under another collector the rows are skipped.
class DelayCostSuite extends FunSuite:
  import DelayCostHarness.*

  private val Rows = 200000L
  private val Sum = Rows * (Rows + 1) / 2

  private inline def stepped(): Either[StepError, Long] =
    val rc = dc_step()
    if rc == 100 then Right(dc_column())
    else if rc == 101 then Right(-1L)
    else Left(StepError(rc))

  private def effDelay: Eff[StepError, Long] =
    def loop(acc: Long): Eff[StepError, Long] =
      Eff
        .delay[StepError, Long] {
          val rc = dc_step()
          if rc == 100 then Right(dc_column())
          else if rc == 101 then Right(-1L)
          else Left(StepError(rc))
        }
        .flatMap(x => if x < 0 then Eff.succeed(acc) else loop(acc + x))
    loop(0L)

  private def effHelper: Eff[StepError, Long] =
    def loop(acc: Long): Eff[StepError, Long] =
      Eff.delay[StepError, Long](stepped()).flatMap(x => if x < 0 then Eff.succeed(acc) else loop(acc + x))
    loop(0L)

  private def effAscribed: Eff[StepError, Long] =
    def loop(acc: Long): Eff[StepError, Long] =
      Eff.delay[StepError, Long](stepped(): Either[StepError, Long]).flatMap(x => if x < 0 then Eff.succeed(acc) else loop(acc + x))
    loop(0L)

  // The shape Eff.delay is inlined into: the same decision, a failure raised, no Either.
  private def ioDecided: IO[Long] =
    def loop(acc: Long): IO[Long] =
      IO.delay {
        val rc = dc_step()
        if rc == 100 then dc_column()
        else if rc == 101 then -1L
        else throw StepError(rc) // scalafix:ok DisableSyntax.throw
      }.flatMap(x => if x < 0 then IO.pure(acc) else loop(acc + x))
    loop(0L)

  // Bytes a step over a run of `Rows` steps, the least of five runs after three to warm up; the run's sum checked.
  private def bytesAStep(run: IO[Long]): Double =
    def once(): Long =
      dc_reset(Rows)
      val before = Boehm.GC_get_total_bytes().toLong
      val sum = run.unsafeRunSync()
      assertEquals(sum, Sum)
      Boehm.GC_get_total_bytes().toLong - before
    (1 to 3).foreach(_ => once())
    (1 to 5).map(_ => once()).min.toDouble / Rows

  // Within a byte a step: what IO.delay deciding inside costs, its runtime's own allocation included.
  private def costsAsDecided(name: String, run: IO[Long]): Unit =
    assume(LinktimeInfo.garbageCollector == "boehm", "the cost is counted under Boehm only")
    if LinktimeInfo.gc.isBoehm then
      val own = bytesAStep(run)
      val decided = bytesAStep(ioDecided)
      assert(math.abs(own - decided) < 1.0, f"$name: $own%.2f bytes a step against $decided%.2f for IO.delay deciding inside")

  test("Eff.delay of an Either costs what IO.delay deciding inside costs"):
    costsAsDecided("Eff.delay", effDelay.absolve)

  test("Eff.delay of an inline helper's Either costs what IO.delay deciding inside costs"):
    costsAsDecided("an inline helper", effHelper.absolve)

  test("Eff.delay of an ascribed Either costs what IO.delay deciding inside costs"):
    costsAsDecided("an ascription", effAscribed.absolve)
end DelayCostSuite
