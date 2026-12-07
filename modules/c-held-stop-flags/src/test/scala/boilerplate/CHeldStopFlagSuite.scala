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

// A process of its own, as CHeldBufferSuite's check is: after other suites' allocations the heap grows
// instead of reusing, and the control could not show that the collector reclaims anything.
class CHeldStopFlagSuite extends munit.FunSuite:
  private val Count = 4000
  // Keeps the stored addresses out of the conservative scan of the tables' own reads.
  private val Mask = 0x5a5a5a5aL

  // Flags first, then the control's plain arrays of the same size, each cell set and its address handed
  // to a table only C reads.
  @noinline private def handToC(flags: Ptr[Long], control: Ptr[Long]): Unit =
    (0 until Count).foreach { i =>
      val f = StopFlag()
      f.set()
      flags(i) = f.toPtr.toLong ^ Mask
    }
    (0 until Count).foreach { i =>
      val a = new Array[Byte](255)
      a(0) = 1.toByte
      control(i) = a.atUnsafe(0).toLong ^ Mask
    }
  end handToC

  @noinline private def churn(): Unit =
    (0 until 20).foreach { _ =>
      System.gc()
      (0 until 20000).foreach { _ =>
        val garbage = new Array[Byte](255)
        java.util.Arrays.fill(garbage, 0x22.toByte)
      }
    }

  @noinline private def intact(table: Ptr[Long]): Int =
    (0 until Count).count(i => fromRawPtr[Byte](Intrinsics.castLongToRawPtr(table(i) ^ Mask))(0) == 1.toByte)

  test("unfreed flags whose cells only C addresses keep their memory through collections"):
    val flags = scala.scalanative.libc.stdlib.malloc((8L * Count).toUSize).asInstanceOf[Ptr[Long]] // scalafix:ok DisableSyntax.asInstanceOf
    val control = scala.scalanative.libc.stdlib.malloc((8L * Count).toUSize).asInstanceOf[Ptr[Long]] // scalafix:ok DisableSyntax.asInstanceOf
    try
      handToC(flags, control)
      churn()
      val controlKept = intact(control)
      assert(controlKept <= Count / 2, s"the control shows no reclamation: ${controlKept.toString} of ${Count.toString} kept")
      assertEquals(intact(flags), Count, s"control: ${controlKept.toString} of ${Count.toString} plain arrays kept")
    finally
      scala.scalanative.libc.stdlib.free(flags)
      scala.scalanative.libc.stdlib.free(control)
end CHeldStopFlagSuite
