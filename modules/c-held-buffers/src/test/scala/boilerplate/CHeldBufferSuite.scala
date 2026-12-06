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

import scala.scalanative.runtime.Intrinsics
import scala.scalanative.runtime.fromRawPtr
import scala.scalanative.unsafe.*
import scala.scalanative.unsigned.*

// This check needs a process of its own: after the core suite's large buffers and registry stress the heap
// grows instead of reusing, and the control could not show that the collector reclaims anything.
class CHeldBufferSuite extends munit.FunSuite:
  private val Count = 4000
  // Keeps the stored addresses out of the conservative scan of the tables' own reads.
  private val Mask = 0x5a5a5a5aL

  // Buffers first, then the control's plain arrays in blocks of their own: Immix barely reuses a dead array
  // lying between live ones, so an interleaved control's reuse would depend on its neighbours.
  @noinline private def handToC(buffers: Ptr[Long], control: Ptr[Long]): Unit =
    (0 until Count).foreach { i =>
      val b = NativeBuffer.allocate(4096, 64)
      buffers(i) = b.use { v =>
        v(0) = 7.toByte
        v.unsafePtr.toLong
      } ^ Mask
    }
    (0 until Count).foreach { i =>
      val a = new Array[Byte](4159)
      a(64) = 7.toByte
      control(i) = a.atUnsafe(64).toLong ^ Mask
    }
  end handToC

  @noinline private def churn(): Unit =
    (0 until 20).foreach { _ =>
      System.gc()
      (0 until 16 * Count).foreach { _ =>
        val garbage = new Array[Byte](4159)
        java.util.Arrays.fill(garbage, 0x11.toByte)
      }
    }

  @noinline private def reused(table: Ptr[Long]): Int =
    (0 until Count).count(i => fromRawPtr[Byte](Intrinsics.castLongToRawPtr(table(i) ^ Mask))(0) != 7.toByte)

  test("buffers never freed, whose addresses only C holds, keep their memory through collections"):
    val buffers = scala.scalanative.libc.stdlib.malloc((8L * Count).toUSize).asInstanceOf[Ptr[Long]] // scalafix:ok DisableSyntax.asInstanceOf
    val control = scala.scalanative.libc.stdlib.malloc((8L * Count).toUSize).asInstanceOf[Ptr[Long]] // scalafix:ok DisableSyntax.asInstanceOf
    try
      handToC(buffers, control)
      churn()
      val controlReused = reused(control)
      val buffersReused = reused(buffers)
      assert(controlReused >= Count / 2, s"the control shows no reclamation: ${controlReused.toString} of ${Count.toString} reused")
      assertEquals(buffersReused, 0, s"control: ${controlReused.toString} of ${Count.toString} plain arrays reused")
    finally
      scala.scalanative.libc.stdlib.free(buffers)
      scala.scalanative.libc.stdlib.free(control)
end CHeldBufferSuite
