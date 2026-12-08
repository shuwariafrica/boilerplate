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

import scala.annotation.tailrec
import scala.scalanative.unsafe.*

// A load is `tensors` tensors of `work` units of busy work each, polling before each tensor.
@extern object StopFlagProgressStub:
  @blocking @name("boilerplate_test_load")
  def load(progress: CFuncPtr2[CFloat, CVoidPtr, CBool], data: CVoidPtr, tensors: Long, work: Long): CBool = extern

  @name("boilerplate_test_stopped_at")
  def stoppedAt(): Long = extern

class StopFlagProgressSuite extends munit.FunSuite:
  import StopFlagProgressStub.*

  private val progress: CFuncPtr2[CFloat, CVoidPtr, CBool] = StopFlag.poll

  test("the progress poll lets a load run whole while the flag is clear, recording 1.0 at its end"):
    val flag = StopFlag()
    try
      val before = flag.progress
      val whole = load(progress, flag.toPtr, 50L, 1000L)
      assertEquals((before, whole, stoppedAt(), flag.progress), (0.0f, true, -1L, 1.0f))
    finally flag.free()

  test("the progress poll stops a load at its first tensor when the flag is set before it, recording 0"):
    val flag = StopFlag()
    try
      flag.set()
      assertEquals((load(progress, flag.toPtr, 50L, 1000L), stoppedAt(), flag.progress), (false, 0L, 0.0f))
    finally flag.free()

  test("a set from another thread mid-load stops the load at its next tensor, the fraction recorded that tensor's"):
    val flag = StopFlag()
    // Gives up waiting after ten seconds, so a poll that records nothing fails the row instead of hanging it.
    val deadline = System.nanoTime() + 10000000000L
    val setter = new Thread(() =>
      @tailrec def await(): Unit =
        if flag.progress < 0.3f && System.nanoTime() < deadline then
          Thread.onSpinWait()
          await()
      await()
      flag.set()
    )
    try
      setter.start()
      val loaded = load(progress, flag.toPtr, 1000L, 200000L)
      setter.join()
      val at = stoppedAt()
      val fraction = flag.progress
      assert(!loaded && at >= 300L && at < 1000L, s"stopped at ${at.toString}")
      assertEqualsFloat(fraction, at.toFloat / 1000, 0.000001f)
    finally flag.free()

  test("after free the progress poll answers stop"):
    val flag = StopFlag()
    val late = flag.toPtr
    flag.free()
    assert(!progress(0.5f, late))
end StopFlagProgressSuite
