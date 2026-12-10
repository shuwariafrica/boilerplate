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

import scala.compiletime.testing.typeCheckErrors
import scala.scalanative.libc.string
import scala.scalanative.unsafe.*
import scala.scalanative.unsigned.*

import boilerplate.codec.Malformed

@extern object CTextStub:
  @name("boilerplate_test_ill_formed")
  def illFormed(): CString = extern

class CTextSuite extends munit.FunSuite:
  private def utf8(s: String): Array[Byte] = s.getBytes(StandardCharsets.UTF_8)

  private def malformedAt(r: Either[Any, Any]): Option[String] = r match
    case Left(m: Malformed) => Some(m.getMessage)
    case _                  => None

  test("of keeps the text's UTF-8 bytes and one terminator, and C reads exactly them"):
    val s = "/srv/héllo €𝄞"
    val t = CText.of(s).toOption.get
    assertEquals(t.bytes.toArray.toList, utf8(s).toList)
    assertEquals(t.length, utf8(s).length)
    assertEquals(string.strlen(t.unsafePtr).toInt, t.length)
    assertEquals(t.unsafePtr(t.length.toLong), 0.toByte)

  test("of refuses an embedded U+0000 at its index"):
    assertEquals(CText.of("photo\u0000.php"), Left(CText.EmbeddedNul(5)))

  test("of refuses an unpaired surrogate as Malformed at its index"):
    assertEquals(
      List("\ud800", "a\udc00", "ab\ud800x").map(s => malformedAt(CText.of(s))),
      List(0, 1, 2).map(i => Some(s"unpaired surrogate at index $i"))
    )

  test("of names the first character that fails"):
    assertEquals(malformedAt(CText.of("\ud800\u0000")), Some("unpaired surrogate at index 0"))
    assertEquals(CText.of("\u0000\ud800"), Left(CText.EmbeddedNul(0)))

  test("the empty text is a lone terminator at an address that is not null"):
    val t = CText.of("").toOption.get
    assertEquals((t.length, t.bytes.length, t.unsafePtr(0)), (0, 0, 0.toByte))
    assert(t.unsafePtr != null) // scalafix:ok DisableSyntax.null

  test("every scalar value but U+0000 goes to C and decodes back; U+0000 and every lone surrogate are refused"):
    val failed = (0 to 0x10ffff).iterator
      .filterNot { cp =>
        val s = String(Character.toChars(cp))
        if cp == 0 then CText.of(s) == Left(CText.EmbeddedNul(0))
        else if cp >= 0xd800 && cp <= 0xdfff then malformedAt(CText.of(s)).nonEmpty
        else CText.of(s).exists(t => CText.decode(t.unsafePtr) == Right(s) && string.strlen(t.unsafePtr).toInt == utf8(s).length)
      }
      .take(8)
      .toList
    assertEquals(failed, Nil)

  test("decode refuses bytes that are not well-formed UTF-8"):
    assertEquals(malformedAt(CText.decode(CTextStub.illFormed())), Some("ill-formed UTF-8 sequence at byte 1"))

  test("decode refuses NULL"):
    val raised = intercept[IllegalArgumentException](CText.decode(null)) // scalafix:ok DisableSyntax.null
    assertEquals(raised.getMessage, "null pointer for a C string")

  test("two texts cannot be compared with =="):
    val t = CText.of("a").toOption.get
    assertEquals(t.length, 1)
    assert(typeCheckErrors("t == t").exists(_.message.contains("cannot be compared with == or !=")))

  test("Slice.length takes every size up to Int.MaxValue"):
    assertEquals(List(0L, 1L, 4096L, Int.MaxValue.toLong).map(n => Slice.length(n.toUSize)),
                 List(Right(0), Right(1), Right(4096), Right(Int.MaxValue))
    )

  test("Slice.length refuses a size past Int.MaxValue, naming it"):
    val sizes = List(Int.MaxValue.toLong + 1, 0x100000005L, -1L)
    assertEquals(sizes.map(n => Slice.length(n.toUSize)), sizes.map(n => Left(SliceError.TooLong(n))))
  test("decodeLenient replaces what is not well-formed UTF-8 with U+FFFD"):
    assertEquals(CText.decodeLenient(CTextStub.illFormed()), "a\uFFFDb")

  test("decodeLenient decodes well-formed text as decode does"):
    val t = CText.of("/srv/héllo €𝄞").toOption.get
    assertEquals(Right(CText.decodeLenient(t.unsafePtr)), CText.decode(t.unsafePtr))

  test("decodeLenient gives empty text for NULL"):
    assertEquals(CText.decodeLenient(null), "") // scalafix:ok DisableSyntax.null

  test("decodeLenient follows UTF8.decodeLenient on every 2-byte C string and every 3-byte one a lead byte begins"):
    val buf = stackalloc[Byte](4)
    def one(bytes: Array[Byte]): Unit =
      bytes.indices.foreach(i => buf(i) = bytes(i))
      buf(bytes.length) = 0.toByte
      val ours = CText.decodeLenient(buf)
      if ours != codec.UTF8.decodeLenient(Slice.of(bytes)) then fail(s"${bytes.mkString(",")} decodes to $ours")
    for a <- 1 to 255; b <- 1 to 255 do one(Array(a.toByte, b.toByte))
    for a <- 0xc0 to 0xff; b <- 1 to 255; c <- 1 to 255 do one(Array(a.toByte, b.toByte, c.toByte))
end CTextSuite
