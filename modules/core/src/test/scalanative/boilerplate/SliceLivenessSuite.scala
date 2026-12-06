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

import java.util.concurrent.atomic.AtomicBoolean
import java.util.concurrent.atomic.AtomicLong

// A view whose array nothing but the view keeps reachable must keep it while other threads allocate and
// collect. Each trial builds a fresh array of 0x5A and reads it through the view's own operations,
// with the view ending at the array's end, so a pointer one past the view is one past the array; three
// threads churn the heap and collect throughout. A corrupted trial reads anything else.
class SliceLivenessSuite extends munit.FunSuite:
  private val Length = 1 << 16
  private val Pattern: Byte = 0x5a
  private val Trials = 3000
  private val reference: Array[Byte] = Array.fill(Length)(Pattern)

  @noinline private def fresh(): Array[Byte] =
    val a = new Array[Byte](Length)
    java.util.Arrays.fill(a, Pattern)
    a

  @noinline private def compareTrial(k: Int): Boolean =
    Slice.of(fresh(), k, Length - k).constantTimeEquals(Slice.of(reference, k, Length - k))

  @noinline private def readTrial(k: Int): Boolean =
    val s = Slice.of(fresh(), k, Length - k)
    (0 to s.length - 8 by 8).forall(i => s.readBE[Long](i) == 0x5a5a5a5a5a5a5a5aL)

  private def corrupted(trial: Int => Boolean): Int =
    val stop = new AtomicBoolean(false)
    val sink = new AtomicLong(0)
    val churners = List.fill(3)(new Thread(() =>
      // scalafix:off DisableSyntax.var, DisableSyntax.while
      var n = 0L
      while !stop.get() do
        val garbage = new Array[Byte](4096)
        java.util.Arrays.fill(garbage, 0x11.toByte)
        val _ = sink.addAndGet(garbage((n & 4095).toInt).toLong)
        n += 1
        if (n & 255) == 0 then System.gc()
      // scalafix:on DisableSyntax.var, DisableSyntax.while
    ))
    churners.foreach(_.start())
    try (0 until Trials).count(t => !trial(1 + (t % 23)))
    finally
      stop.set(true)
      churners.foreach(_.join())
  end corrupted

  test("constantTimeEquals keeps an array only its view reaches while the heap churns"):
    assertEquals(corrupted(compareTrial), 0)

  test("a readBE loop keeps an array only its view reaches while the heap churns"):
    assertEquals(corrupted(readTrial), 0)
end SliceLivenessSuite
