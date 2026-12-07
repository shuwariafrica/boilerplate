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

// Each argument check the effect module makes, by its refusal: the exception and the message alone.
class CheckSuite extends munit.FunSuite:
  private def refused(body: => Any): String = intercept[IllegalArgumentException](body).getMessage.nn

  private val negative = (-1).milli

  test("RetryPolicy's constructors refuse a negative delay and a non-positive factor"):
    assertEquals(refused(RetryPolicy.constant(negative)), "delay must be non-negative")
    assertEquals(refused(RetryPolicy.exponential(negative, 2.0)), "initial must be non-negative")
    assertEquals(refused(RetryPolicy.exponential(1.milli, 0.0)), "factor must be positive")
    assertEquals(refused(RetryPolicy.fullJitter(negative, 2.0)), "initial must be non-negative")
    assertEquals(refused(RetryPolicy.fullJitter(1.milli, 0.0)), "factor must be positive")
    assertEquals(refused(RetryPolicy.decorrelated(negative, 3.0)), "base must be non-negative")
    assertEquals(refused(RetryPolicy.decorrelated(1.milli, 0.0)), "factor must be positive")

  test("RetryPolicy's bounds refuse a negative delay cap and budget, and a non-positive reset"):
    val policy = RetryPolicy.constant(1.milli)
    assertEquals(refused(policy.withMaxDelay(negative)), "maxDelay must be non-negative")
    assertEquals(refused(policy.withMaxCumulativeDelay(negative)), "maxCumulativeDelay must be non-negative")
    assertEquals(refused(policy.withResetAfter(Duration.Zero)), "resetAfter must be positive")

  test("Pool.Config refuses a non-positive capacity"):
    assertEquals(refused(Pool.Config(0)), "capacity must be positive")
end CheckSuite
