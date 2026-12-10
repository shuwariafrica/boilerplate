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
package boilerplate.codec

import java.nio.charset.StandardCharsets

import munit.FunSuite

class CodecSuite extends FunSuite:
  import CodecSuite.*

  private def bytes(s: String): Array[Byte] = s.getBytes(StandardCharsets.US_ASCII)
  private def text(b: Array[Byte]): String = new String(b, StandardCharsets.US_ASCII)

  // RFC 4648 section 10 test vectors, verbatim.
  private val rfc4648 = List(
    "" -> ("", "", ""),
    "f" -> ("Zg==", "Zg", "MY"),
    "fo" -> ("Zm8=", "Zm8", "MZXQ"),
    "foo" -> ("Zm9v", "Zm9v", "MZXW6"),
    "foob" -> ("Zm9vYg==", "Zm9vYg", "MZXW6YQ"),
    "fooba" -> ("Zm9vYmE=", "Zm9vYmE", "MZXW6YTB"),
    "foobar" -> ("Zm9vYmFy", "Zm9vYmFy", "MZXW6YTBOI")
  )

  test("Base64 encodes and decodes the RFC 4648 vectors (padded)"):
    rfc4648.foreach { case (plain, (b64, _, _)) =>
      assertEquals(Base64.encode(bytes(plain)), b64)
      assertEquals(Base64.decode(b64).map(text), Right(plain))
    }

  test("Base64Url encodes and decodes the RFC 4648 vectors (unpadded)"):
    rfc4648.foreach { case (plain, (_, b64u, _)) =>
      assertEquals(Base64Url.encode(bytes(plain)), b64u)
      assertEquals(Base64Url.decode(b64u).map(text), Right(plain))
    }

  test("Base32 encodes and decodes the RFC 4648 vectors (unpadded upper case)"):
    rfc4648.foreach { case (plain, (_, _, b32)) =>
      assertEquals(Base32.encode(bytes(plain)), b32)
      assertEquals(Base32.decode(b32).map(text), Right(plain))
    }

  test("Base64Url uses the url-safe alphabet"):
    assertEquals(Base64Url.encode(Array(251.toByte, 255.toByte)), "-_8")
    assertEquals(Base64Url.decode("-_8").map(_.toList), Right(List(251.toByte, 255.toByte)))

  test("Base64 rejects non-canonical input"):
    assert(Base64.decode("Zg").isLeft, "missing padding must be rejected")
    assert(Base64.decode("Zg===").isLeft, "wrong length must be rejected")
    assert(Base64.decode("Zm9!").isLeft, "non-alphabet character must be rejected")
    assertEquals(Base64.decode("Zh=="), Left(Malformed("non-canonical trailing bits")))
    assert(Base64.decode("Zm9vYg-_").isLeft, "url alphabet in std decode must be rejected")

  test("Base64Url rejects non-canonical input"):
    assert(Base64Url.decode("Zg==").isLeft, "padding must be rejected")
    assert(Base64Url.decode("Zm9vY").isLeft, "impossible length (4k+1) must be rejected")
    assertEquals(Base64Url.decode("Zh"), Left(Malformed("non-canonical trailing bits")))
    assert(Base64Url.decode("Zm+8").isLeft, "std alphabet in url decode must be rejected")

  test("Base32 rejects non-canonical input"):
    assert(Base32.decode("my").isLeft, "lower case must be rejected")
    assert(Base32.decode("MY======").isLeft, "padding must be rejected")
    assert(Base32.decode("M").isLeft, "impossible length must be rejected")
    assertEquals(Base32.decode("MZ"), Left(Malformed("non-canonical trailing bits")))
    assert(Base32.decode("M1").isLeft, "non-alphabet character must be rejected")

  test("Hex encodes lower case and decodes either case"):
    assertEquals(Hex.encode(bytes("foobar")), "666f6f626172")
    assertEquals(Hex.decode("666f6f626172").map(text), Right("foobar"))
    assertEquals(Hex.decode("666F6F626172").map(text), Right("foobar"))
    assertEquals(Hex.encode(Array[Byte]()), "")

  test("Hex rejects odd length and non-hex characters"):
    assert(Hex.decode("6").isLeft)
    assert(Hex.decode("6g").isLeft)

  test("ASCII.lower folds A-Z alone and fast-paths already-lower input"):
    assertEquals(ASCII.lower("Content-Type"), "content-type")
    val already = "content-type"
    assert(ASCII.lower(already) eq already, "already-lower input must be returned unchanged")
    assertEquals(ASCII.lower("MIXEDÄcase"), "mixedÄcase")

  test("ASCII token classes are RFC 9110 tchar"):
    assert(ASCII.isToken("GET"))
    assert(ASCII.isToken("x-request-id"))
    assert(ASCII.isTokenChar('~') && ASCII.isTokenChar('!'))
    assert(!ASCII.isToken(""))
    assert(!ASCII.isToken("a b"))
    assert(!ASCII.isTokenChar('(') && !ASCII.isTokenChar('@'))

  test("ASCII.upper folds a-z alone and fast-paths already-upper input"):
    assertEquals(ASCII.upper("content-type"), "CONTENT-TYPE")
    val already = "CONTENT-TYPE"
    assert(ASCII.upper(already) eq already, "already-upper input must be returned unchanged")
    assertEquals(ASCII.upper("mixedäCASE"), "MIXEDäCASE")

  test("ASCII character predicates admit the ASCII classes alone"):
    assert(ASCII.isDigit('7') && !ASCII.isDigit('٤') && !ASCII.isDigit('a'))
    assert(ASCII.isLetter('a') && ASCII.isLetter('Z') && !ASCII.isLetter('ä') && !ASCII.isLetter('7'))
    assert(ASCII.isAlphanumeric('a') && ASCII.isAlphanumeric('7') && !ASCII.isAlphanumeric('-'))
    assert(ASCII.isDigits("0419") && !ASCII.isDigits("٤١٩") && !ASCII.isDigits("") && !ASCII.isDigits("41a"))
    assert(ASCII.isLetters("abc") && !ASCII.isLetters("ab1") && !ASCII.isLetters(""))
    assert(ASCII.isAlphanumeric("ab12") && !ASCII.isAlphanumeric("ab-12") && !ASCII.isAlphanumeric(""))

  test("ASCII unsigned reads admit ASCII digits alone, no sign, leading zeros accepted"):
    assertEquals(ASCII.uint("419"), Some(419))
    assertEquals(ASCII.uint("0419"), Some(419))
    assertEquals(ASCII.uint("0"), Some(0))
    assertEquals(ASCII.uint("2147483647"), Some(Int.MaxValue))
    assertEquals(ASCII.uint("2147483648"), None)
    assertEquals(ASCII.uint("٤١٩"), None)
    assertEquals(ASCII.uint("+419"), None)
    assertEquals(ASCII.uint("-419"), None)
    assertEquals(ASCII.uint(""), None)
    assertEquals(ASCII.ulong("9223372036854775807"), Some(Long.MaxValue))
    assertEquals(ASCII.ulong("9223372036854775808"), None)
    assertEquals(ASCII.ulong("٤١٩"), None)

  test("the width-bounded reads accept exactly that many ASCII digits"):
    // The fixed-width wire field: a short or over-long group is a different field, not a smaller
    // number, so it is refused rather than read.
    assertEquals(ASCII.uint("0042", 4), Some(42))
    assertEquals(ASCII.uint("42", 4), None)
    assertEquals(ASCII.uint("00042", 4), None)
    assertEquals(ASCII.uint("", 0), None)
    assertEquals(ASCII.uint("00٤2", 4), None)
    assertEquals(ASCII.uint("-042", 4), None)
    assertEquals(ASCII.ulong("00000000000000000042", 20), Some(42L))
    assertEquals(ASCII.ulong("42", 20), None)
    assertEquals(ASCII.ulong("99999999999999999999", 20), None)

  test("byte codecs round-trip arbitrary binary content"):
    val data = Array.tabulate(257)(i => (i * 31 % 256).toByte)
    assertEquals(Base64.decode(Base64.encode(data)).map(_.toList), Right(data.toList))
    assertEquals(Base64Url.decode(Base64Url.encode(data)).map(_.toList), Right(data.toList))
    assertEquals(Base32.decode(Base32.encode(data)).map(_.toList), Right(data.toList))
    assertEquals(Hex.decode(Hex.encode(data)).map(_.toList), Right(data.toList))

  test("Decimal.render emits the one plain form - no exponent, trailing zeros stripped"):
    assertEquals(Decimal.render(BigDecimal("250")), "250")
    assertEquals(Decimal.render(BigDecimal("2.50")), "2.5")
    assertEquals(Decimal.render(BigDecimal("0.00")), "0")
    assertEquals(Decimal.render(BigDecimal("1E+2")), "100")
    assertEquals(Decimal.render(BigDecimal("0.010")), "0.01")
    assertEquals(Decimal.render(BigDecimal("-0.0")), "0")
    assertEquals(Decimal.render(BigDecimal("100.000")), "100")
    assertEquals(Decimal.render(BigDecimal("-2.5")), "-2.5")

  test("Decimal.parse admits plain forms alone and normalises through render"):
    assertEquals(Decimal.parse("2.5").map(Decimal.render), Right("2.5"))
    assertEquals(Decimal.parse("-0250.500").map(Decimal.render), Right("-250.5"))
    assertEquals(Decimal.parse("0").map(Decimal.render), Right("0"))
    assert(Decimal.parse("2.5E+2").isLeft, "exponent must be rejected")
    assert(Decimal.parse("+2.5").isLeft, "plus sign must be rejected")
    assert(Decimal.parse(".5").isLeft, "edge dot must be rejected")
    assert(Decimal.parse("5.").isLeft, "edge dot must be rejected")
    assert(Decimal.parse("٤١٩").isLeft, "non-ASCII digits must be rejected")
    assert(Decimal.parse("1,5").isLeft, "grouping separators must be rejected")
    assert(Decimal.parse("").isLeft)

  test("Malformed names the violated constraint"):
    Base64.decode("Zg") match
      case Left(Malformed(detail)) => assertEquals(detail, "length is not a multiple of four")
      case other                   => fail(s"expected Malformed, got ${other.toString}")
  // Base64Unpadded: the standard alphabet without padding, as PHC password strings carry salts and hashes. The vectors
  // are the argon2 reference's (phc-winner-argon2 20190702: src/test.c:77-80, README.md:82-83).
  private def hex(s: String): Array[Byte] = s.grouped(2).map(h => Integer.parseInt(h, 16).toByte).toArray

  private def bothWays(plain: Array[Byte], encoded: String): Unit =
    assertEquals(Base64Unpadded.encode(plain), encoded)
    assertEquals(Base64Unpadded.decode(encoded).map(_.toList), Right(plain.toList))

  // Base64's encoding with its padding dropped, and decoded back.
  private def roundTrips(plain: Array[Byte]): Unit =
    val encoded = Base64Unpadded.encode(plain)
    assertEquals(encoded, Base64.encode(plain).reverse.dropWhile(_ == '=').reverse)
    assertEquals(Base64Unpadded.decode(encoded).map(_.toList), Right(plain.toList), encoded)

  private def shown(d: Decoding): Either[String, List[Byte]] = d.fold(e => Left(e.getMessage), b => Right(b.toList))

  private def decodesAsTable(text: String): Unit =
    forms.foreach((name, _, decode, _, tableDecode) => assertEquals(shown(decode(text)), shown(tableDecode(text)), s"$name of $text"))

  test("each base64 form encodes as the table-driven reference: every string of 0 to 2 bytes, 64 seeded of each length to 64"):
    val random = new scala.util.Random(64)
    val inputs = Iterator(Array.empty[Byte]) ++ (0 until 256).iterator.map(a => Array(a.toByte)) ++
      (0 until 65536).iterator.map(ab => Array((ab >> 8).toByte, ab.toByte)) ++
      (3 to 64).iterator.flatMap(n => Iterator.fill(64)(Array.fill(n)(random.nextInt(256).toByte)))
    inputs.foreach(b =>
      forms.foreach((name, encode, _, tableEncode, _) => assertEquals(encode(b), tableEncode(b), s"$name of ${b.mkString(",")}"))
    )

  test("each base64 form decodes as the table-driven reference: every 1 to 3 characters over the alphabets, = and one other"):
    val chars = (standard + "-_=\u00e9").toVector
    chars.foreach(a => decodesAsTable(a.toString))
    for a <- chars; b <- chars do decodesAsTable(s"$a$b")
    for a <- chars; b <- chars; c <- chars do decodesAsTable(s"$a$b$c")
    for a <- chars; b <- chars do decodesAsTable(s"QU$a$b")

  test("every one of the 65,536 characters decodes in each base64 form as the table-driven reference, in a full group and a short one"):
    (0 until 65536).foreach { k =>
      val c = k.toChar
      decodesAsTable(s"QUJ$c")
      decodesAsTable(s"Q$c")
    }

  test("Base64Unpadded carries argon2's PHC salt and its hashes of 32 and 24 bytes, + among them, both ways"):
    bothWays("somesalt".getBytes(StandardCharsets.US_ASCII), "c29tZXNhbHQ")
    bothWays(hex("f6c4db4a54e2a370627aff3db6176b94a2a209a62c8e36152711802f7b30c694"), "9sTbSlTio3Biev89thdrlKKiCaYsjjYVJxGAL3swxpQ")
    bothWays(hex("45d7ac72e76f242b20b77b9bf9bf9d5915894e669a24e6c6"), "RdescudvJCsgt3ub+b+dWRWJTmaaJObG")

  test("Base64Unpadded round-trips every byte string of 0 to 2 bytes, its encoding Base64's with the padding dropped"):
    roundTrips(Array.empty[Byte])
    (0 until 256).foreach(a => roundTrips(Array(a.toByte)))
    (0 until 65536).foreach(ab => roundTrips(Array((ab >> 8).toByte, ab.toByte)))

  test("Base64Unpadded round-trips 64 seeded strings of each length from 3 to 64 bytes as Base64's with the padding dropped"):
    val random = new scala.util.Random(20)
    (3 to 64).foreach(n => (0 until 64).foreach(_ => roundTrips(Array.fill(n)(random.nextInt(256).toByte))))

  test("Base64Unpadded decodes every two-character final group exactly when its unused four bits are zero, back to itself"):
    (0 until 64 * 64).foreach { k =>
      val t = s"${standard(k / 64)}${standard(k % 64)}"
      Base64Unpadded.decode(t) match
        case Right(b) => assertEquals((k % 64 & 0x0f, Base64Unpadded.encode(b)), (0, t))
        case Left(e)  => assertEquals((k % 64 & 0x0f) != 0 && e.getMessage == "non-canonical trailing bits", true, t)
    }

  test("Base64Unpadded decodes every three-character final group exactly when its unused two bits are zero, back to itself"):
    (0 until 64 * 64 * 64).foreach { k =>
      val t = s"${standard(k / 4096)}${standard(k / 64 % 64)}${standard(k % 64)}"
      Base64Unpadded.decode(t) match
        case Right(b) => assertEquals((k % 64 & 0x03, Base64Unpadded.encode(b)), (0, t))
        case Left(e)  => assertEquals((k % 64 & 0x03) != 0 && e.getMessage == "non-canonical trailing bits", true, t)
    }

  test("Base64Unpadded refuses a length of one modulo four: every single character, and four characters and one"):
    standard.foreach { c =>
      assertEquals(Base64Unpadded.decode(c.toString), Left(Malformed("impossible length")))
      assertEquals(Base64Unpadded.decode("QUJD" + c), Left(Malformed("impossible length")))
    }

  test("Base64Unpadded refuses padding, the URL alphabet, and every other character in any place"):
    List("QQ==", "QQ=", "QUI=", "QUJD====", "Q-", "Q_", "QUJ-").foreach(t => assert(Base64Unpadded.decode(t).isLeft, t))
    (0 until 256).map(_.toChar).filterNot(standard.contains(_)).foreach { c =>
      (0 until 4).foreach(i => assert(Base64Unpadded.decode("QUJD".updated(i, c)).isLeft, s"$c at $i"))
    }
end CodecSuite

object CodecSuite:
  val standard = "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/"
  type Decoding = Either[Malformed, Array[Byte]]
  // Each form beside the table-driven reference's.
  val forms: List[(String, Array[Byte] => String, String => Decoding, Array[Byte] => String, String => Decoding)] = List(
    (
      "Base64",
      b => Base64.encode(b),
      t => Base64.decode(t),
      b => TableBase64.encode(boilerplate.Slice.of(b), TableBase64.stdAlphabet, pad = true),
      t => TableBase64.decode(t, TableBase64.stdInverse, padded = true)
    ),
    (
      "Base64Url",
      b => Base64Url.encode(b),
      t => Base64Url.decode(t),
      b => TableBase64.encode(boilerplate.Slice.of(b), TableBase64.urlAlphabet, pad = false),
      t => TableBase64.decode(t, TableBase64.urlInverse, padded = false)
    ),
    (
      "Base64Unpadded",
      b => Base64Unpadded.encode(b),
      t => Base64Unpadded.decode(t),
      b => TableBase64.encode(boilerplate.Slice.of(b), TableBase64.stdAlphabet, pad = false),
      t => TableBase64.decode(t, TableBase64.stdInverse, padded = false)
    )
  )
end CodecSuite
