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

import java.nio.charset.StandardCharsets
import java.util.concurrent.atomic.AtomicBoolean

import scala.annotation.tailrec
import scala.scalanative.unsafe.*

@extern object CHeldTexts:
  @blocking @name("boilerplate_test_copy_after")
  def copyAfter(text: Ptr[CChar], out: Ptr[Byte], max: CInt, ms: CInt): CInt = extern

  @name("boilerplate_test_table_init")
  def tableInit(n: CInt): Unit = extern

  @name("boilerplate_test_table_put")
  def tablePut(i: CInt, p: Ptr[CChar]): Unit = extern

  @name("boilerplate_test_table_matches")
  def tableMatches(i: CInt, expected: Ptr[CChar], n: CInt): CInt = extern
end CHeldTexts

// A process of its own under a 64 MiB heap, so the churn's collections must reuse what they free and the control
// shows that they do; in a heap grown by other suites the control kept every text.
class CHeldTextSuite extends munit.FunSuite:
  private val Count = 2000

  private def pattern(i: Int): String = ("p" + i.toString + ":") * 1000

  // Allocates and drops 4 KiB arrays, collecting every 4,096 of them, until `churning` is cleared.
  private def churn(churning: AtomicBoolean): Thread =
    val t = new Thread(() =>
      val ring = new Array[Array[Byte]](256)
      @tailrec def go(i: Int): Unit =
        if churning.get() then
          val a = new Array[Byte](4096)
          java.util.Arrays.fill(a, 0x55.toByte)
          ring(i & 255) = a
          if (i & 4095) == 4095 then System.gc()
          go(i + 1)
      go(0)
    )
    t.start()
    t
  end churn

  private def churning[A](f: => A): A =
    val on = new AtomicBoolean(true)
    val t = churn(on)
    try f
    finally
      on.set(false)
      t.join()

  test("control: text only a C table holds is reclaimed under churn"):
    CHeldTexts.tableInit(Count)
    (0 until Count).foreach(i => CText.of(pattern(i)).foreach(t => CHeldTexts.tablePut(i, t.unsafePtr)))
    churning(Thread.sleep(1500))
    val kept = (0 until Count).count(i => CText.of(pattern(i)).exists(p => CHeldTexts.tableMatches(i, p.unsafePtr, p.length) != 0))
    assert(kept <= Count / 2, s"${kept.toString} of ${Count.toString} texts kept: the churn reclaimed nothing")

  test("an @blocking C call reads its text argument intact after 300 ms of churn and collections, 20 times"):
    val read = (1 to 20).map { k =>
      val s = pattern(10000 + k)
      val out = new Array[Byte](s.length + 1)
      val got = churning(CText.of(s).map(t => CHeldTexts.copyAfter(t.unsafePtr, out.atUnsafe(0), out.length, 300)))
      got.map(n => new String(out, 0, n, StandardCharsets.UTF_8)) == Right(s)
    }
    assertEquals(read.count(identity), 20)
end CHeldTextSuite
