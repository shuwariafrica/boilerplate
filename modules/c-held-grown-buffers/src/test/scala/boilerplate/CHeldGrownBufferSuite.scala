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

import scala.scalanative.unsafe.*

@extern object CHeldGrownBuffers:
  @name("boilerplate_test_table_init")
  def tableInit(n: CInt): Unit = extern

  @name("boilerplate_test_table_put")
  def tablePut(i: CInt, p: Ptr[Byte]): Unit = extern

  @name("boilerplate_test_table_matches")
  def tableMatches(i: CInt, expected: Ptr[Byte], n: CInt): CInt = extern

// A process of its own under a 64 MiB heap, as CHeldBufferSuite says why.
class CHeldGrownBufferSuite extends munit.FunSuite:
  private val Count = 1000
  private val Length = 4096

  private def bytes(i: Int): Array[Byte] = Array.tabulate[Byte](Length)(j => (i + j).toByte)

  // Buffers first, then the control's plain arrays in blocks of their own, as CHeldBufferSuite places them.
  @noinline private def handToC(): Unit =
    (0 until Count).foreach { i =>
      val b = NativeBuffer.allocate(64, 16)
      b.grow(Length)
      b.use { v =>
        val _ = Slice.of(bytes(i)).copyInto(v)
        CHeldGrownBuffers.tablePut(i, v.unsafePtr)
      }
    }
    (0 until Count).foreach(i => CHeldGrownBuffers.tablePut(Count + i, bytes(i).atUnsafe(0)))

  @noinline private def churn(): Unit =
    (0 until 20).foreach { _ =>
      System.gc()
      (0 until 16 * Count).foreach { _ =>
        val garbage = new Array[Byte](4159)
        java.util.Arrays.fill(garbage, 0x11.toByte)
      }
    }

  @noinline private def kept(from: Int): Int =
    (0 until Count).count(i => CHeldGrownBuffers.tableMatches(from + i, bytes(i).atUnsafe(0), Length) != 0)

  test("grown buffers never freed, whose addresses only C holds, keep their bytes through collections"):
    CHeldGrownBuffers.tableInit(2 * Count)
    handToC()
    churn()
    val controlKept = kept(Count)
    val grownKept = kept(0)
    assert(controlKept <= Count / 2, s"the control shows no reclamation: ${controlKept.toString} of ${Count.toString} kept")
    assertEquals(grownKept, Count, s"control: ${controlKept.toString} of ${Count.toString} plain arrays kept")
end CHeldGrownBufferSuite
