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
import scala.scalanative.unsigned.*

// A buffer an object holds, as one C writes into across calls is.
object Scratch:
  val buffer: NativeBuffer = NativeBuffer.allocate(64, 8)

class NativeBufferSuite extends munit.FunSuite:
  test("a buffer an object holds is written on one thread, read on another and freed on a third"):
    def on(f: => Unit): Unit =
      val t = new Thread(() => f)
      t.start()
      t.join()
    val b = Scratch.buffer
    on(b.use(_.writeBE[Long](0, 0x0102030405060708L)))
    assertEquals(b.use(_.readBE[Long](0)), 0x0102030405060708L)
    on(b.free())
    assertEquals(intercept[IllegalStateException](b.use(_.length)).getMessage, "native buffer already freed")

  test("a buffer is aligned and zeroed, and its view writes and reads"):
    val b = NativeBuffer.allocate(1000, 64)
    try
      assertEquals(b.use(_.unsafePtr.toLong % 64), 0L)
      assert(b.use(_.toArray.forall(_ == 0)))
      b.use(_.writeBE[Int](0, 0x01020304))
      assertEquals(b.use(_.readBE[Int](0)), 0x01020304)
    finally b.free()

  test("an element view spans length / sizeOf[A] aligned elements"):
    val b = NativeBuffer.allocate(1000, 64)
    try
      val (length, aligned, last) = b.span[Float, (Int, Boolean, Float)] { s =>
        s(249) = 2.5f
        (s.length, s.unsafePtr.toLong % 64 == 0L, s(249))
      }
      assertEquals((length, aligned, last), (250, true, 2.5f))
    finally b.free()

  test("64 MiB aligned to 4096"):
    val b = NativeBuffer.allocate(64 << 20, 4096)
    try assertEquals(b.use(v => (v.unsafePtr.toLong % 4096, v.length)), (0L, 64 << 20))
    finally b.free()

  test("free during a use raises; a use after free raises; free is idempotent"):
    val b = NativeBuffer.allocate(64, 8)
    val during = b.use(_ => intercept[IllegalStateException](b.free()))
    assertEquals(during.getMessage, "native buffer is in use")
    b.free()
    assertEquals(intercept[IllegalStateException](b.use(_.length)).getMessage, "native buffer already freed")
    b.free()

  test("free raises while another thread holds a view in use, and succeeds once it is done"):
    val b = NativeBuffer.allocate(64, 8)
    val entered = new java.util.concurrent.CountDownLatch(1)
    val done = new java.util.concurrent.CountDownLatch(1)
    val holder = new Thread(() => b.use { _ => entered.countDown(); done.await() })
    holder.start()
    entered.await()
    val during =
      try intercept[IllegalStateException](b.free())
      finally
        done.countDown()
        holder.join()
    assertEquals(during.getMessage, "native buffer is in use")
    b.free()
    assertEquals(intercept[IllegalStateException](b.use(_.length)).getMessage, "native buffer already freed")

  test("free wipes the bytes"):
    val b = NativeBuffer.allocate(16, 8)
    val leaked: Slice[Write] = b.use { v =>
      v(0) = 7.toByte
      v
    }
    b.free()
    assert(leaked.toArray.forall(_ == 0))

  test("a length that cannot take its alignment's slack, and an alignment that is not a power of two, are refused"):
    val _ = intercept[IllegalArgumentException](NativeBuffer.allocate(Int.MaxValue, 64))
    val _ = intercept[IllegalArgumentException](NativeBuffer.allocate(10, 24))
    val _ = intercept[IllegalArgumentException](NativeBuffer.allocate(10, 4))
    val _ = intercept[IllegalArgumentException](NativeBuffer.allocate(0, 8))

  test("a view escaped past free reaches the buffer's own wiped memory, never another allocation's"):
    // A view escaping its scope (a file without capture checking, or inside an effect), then a churn of
    // both heaps: malloc hands a freed chunk to the next malloc, and the collector reuses unrooted lines.
    val escaping = NativeBuffer.allocate(4096, 64)
    val leaked: Slice[Write] = escaping.use { v =>
      v(0) = 7.toByte
      v
    }
    val later: () => Byte = escaping.use(v => () => v(1))
    escaping.free()
    val chunks = List.fill(64) {
      val m = scala.scalanative.libc.stdlib.malloc(4160.toUSize)
      val _ = scala.scalanative.libc.string.memset(m, 0x11, 4160.toUSize)
      m
    }
    try
      System.gc()
      (0 until 20000).foreach { _ =>
        val garbage = new Array[Byte](4096)
        java.util.Arrays.fill(garbage, 0x11.toByte)
      }
      System.gc()
      assert(leaked.toArray.forall(_ == 0), "the escaped view read memory another allocation wrote")
      assertEquals(later(), 0.toByte)
      leaked(0) = 42.toByte
      assertEquals(leaked(0), 42.toByte)
      assert(chunks.forall(m => m(0) == 0x11.toByte), "a write through the escaped view reached another allocation")
    finally chunks.foreach(m => scala.scalanative.libc.stdlib.free(m))
    end try
end NativeBufferSuite
