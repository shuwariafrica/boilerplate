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

import java.util.concurrent.atomic.AtomicInteger

import scala.scalanative.unsafe.*
import scala.scalanative.unsigned.*

import boilerplate.NativeBuffer.Fit

@extern object NativeBufferStub:
  @name("boilerplate_test_piece")
  def piece(token: CInt, buf: Ptr[Byte], length: CInt): CInt = extern

  @name("boilerplate_test_template")
  def template(n: CInt, buf: Ptr[Byte], length: CInt): CInt = extern

  @name("boilerplate_test_meta")
  def meta(key: Ptr[CChar], buf: Ptr[Byte], size: CSize): CInt = extern

  @name("boilerplate_test_tokens")
  def tokens(text: Ptr[CChar], length: CInt, tokens: Ptr[CInt], max: CInt): CInt = extern
end NativeBufferStub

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
  test("grow keeps the bytes and the alignment, and zeroes what it adds"):
    val b = NativeBuffer.allocate(16, 64)
    try
      b.use(v => (0 until 16).foreach(i => v(i) = (i + 1).toByte))
      b.grow(100)
      assert(b.length >= 100, b.length.toString)
      val (aligned, kept, added) = b.use(v => ((v.unsafePtr.toLong & 63L) == 0L, v.take(16).toArray.toList, v.drop(16).toArray.forall(_ == 0)))
      assertEquals((aligned, kept, added), (true, (1 to 16).map(_.toByte).toList, true))
    finally b.free()

  test("grow wipes the memory it moved from: a view kept from before reads zeros"):
    val b = NativeBuffer.allocate(32, 8)
    try
      val kept: Slice[Write] = b.use { v =>
        (0 until 32).foreach(i => v(i) = 0x5a.toByte)
        v
      }
      b.grow(64)
      assertEquals((kept.length, kept.toArray.forall(_ == 0), b.use(_(0))), (32, true, 0x5a.toByte))
    finally b.free()

  test("grow to no more than the length leaves the buffer where it is"):
    val b = NativeBuffer.allocate(64, 16)
    try
      val before = b.use(_.unsafePtr.toLong)
      b.grow(10)
      b.grow(64)
      assertEquals((b.length, b.use(_.unsafePtr.toLong)), (64, before))
    finally b.free()

  test("grow doubles where that is more than asked"):
    val b = NativeBuffer.allocate(64, 8)
    try
      b.grow(65)
      assertEquals(b.length, 128)
      b.grow(1000)
      assertEquals(b.length, 1000)
    finally b.free()

  test("grow raises while a view is in use, once the buffer is freed, and past what a buffer of its alignment holds"):
    val b = NativeBuffer.allocate(8, 8)
    assertEquals(b.use(_ => intercept[IllegalStateException](b.grow(100))).getMessage, "native buffer is in use")
    assertEquals(intercept[IllegalArgumentException](b.grow(Int.MaxValue)).getMessage, "buffer too large for its alignment")
    b.free()
    assertEquals(intercept[IllegalStateException](b.grow(100)).getMessage, "native buffer already freed")

  test("fit: a call that returns -size when short grows the buffer once, then fits in place"):
    val b = NativeBuffer.allocate(8, 16)
    try
      def piece(token: Int): Int = b.fit { v =>
        val n = NativeBufferStub.piece(token, v.unsafePtr, v.length)
        if n < 0 then Fit.need(-n) else Fit.done(n)
      }
      val first = piece(123456)
      val text = b.use(v => new String(v.take(first).toArray, "UTF-8"))
      val at = b.use(_.unsafePtr.toLong)
      val second = piece(123455)
      assertEquals(text, "123456|" * (123456 % 7 + 1))
      assertEquals((second, b.use(_.unsafePtr.toLong)), (7 * (123455 % 7 + 1), at))
    finally b.free()
    end try

  test("fit: a call that returns its total, more than it was given"):
    val b = NativeBuffer.allocate(16, 16)
    try
      val n = b.fit { v =>
        val total = NativeBufferStub.template(30, v.unsafePtr, v.length)
        if total > v.length then Fit.need(total) else Fit.done(total)
      }
      assertEquals((n, b.use(_(299))), (300, ('a' + (299 / 10) % 26).toByte))
    finally b.free()

  test("fit: snprintf's length, a byte short of its terminator, and its -1 as a result"):
    val b = NativeBuffer.allocate(8, 8)
    try
      def meta(key: String): Int =
        val k = CText.of(key).toOption.get
        b.fit { v =>
          val n = NativeBufferStub.meta(k.unsafePtr, v.unsafePtr, v.length.toUSize)
          if n >= v.length then Fit.need(n + 1) else Fit.done(n)
        }
      assertEquals(meta("general.name"), 40)
      assertEquals(b.use(v => CText.decode(v.unsafePtr)), Right("a-model-name-of-forty-bytes-0123456789AB"))
      assertEquals(meta("no.such"), -1)
    finally b.free()

  test("fitSpan: a call that reports the elements it needs grows to that many elements"):
    val b = NativeBuffer.allocate(16, 16)
    try
      val text = CText.of("hello, vectors and tokens").toOption.get
      val n = b.fitSpan[CInt] { v =>
        val r = NativeBufferStub.tokens(text.unsafePtr, text.length, v.unsafePtr, v.length)
        if r < 0 then Fit.need(-r) else Fit.done(r)
      }
      assertEquals((n, b.length >= 100, b.span[CInt, (Int, Int)](v => (v(0), v(24)))), (25, true, ('h'.toInt, 's'.toInt)))
    finally b.free()

  test("fit refuses a call that asks for no more room than it had, instead of running it again"):
    val b = NativeBuffer.allocate(64, 8)
    val calls = new AtomicInteger(0)
    try
      val raised = intercept[IllegalStateException](b.fit { v =>
        assert(calls.incrementAndGet() == 1, "fit ran again a call that asked for no more room")
        Fit.need(v.length)
      })
      assertEquals(raised.getMessage, "C asked for 64 after being given 64")
    finally b.free()

  test("fit runs a call again only while it asks for more: four growing asks, then done in the fifth attempt"):
    val b = NativeBuffer.allocate(8, 8)
    val calls = new AtomicInteger(0)
    try
      val r = b.fit { v =>
        val k = calls.incrementAndGet()
        assert(k <= 5, s"attempt $k: fit ran past the asks")
        if k <= 4 then Fit.need(v.length + 1) else Fit.done(k)
      }
      assertEquals((r, calls.get()), (5, 5))
    finally b.free()

  test("fitSpan refuses a need past what one buffer holds; need refuses no room"):
    val b = NativeBuffer.allocate(8, 8)
    try
      val raised = intercept[IllegalArgumentException](b.fitSpan[Long](_ => Fit.need(Int.MaxValue / 4)))
      assertEquals(raised.getMessage, "C asked for more room than a buffer holds")
      assertEquals(intercept[IllegalArgumentException](Fit.need(0)).getMessage, "need takes a positive size")
    finally b.free()
end NativeBufferSuite
