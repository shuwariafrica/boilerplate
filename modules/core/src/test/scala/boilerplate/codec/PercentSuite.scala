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

class PercentSuite extends munit.FunSuite:
  test("Percent encodes with the keep-set and always escapes non-ASCII"):
    assertEquals(Percent.encode("a b/c", Percent.keepUnreserved), "a%20b%2Fc")
    assertEquals(Percent.encode("café", Percent.keepUnreserved), "caf%C3%A9")
    assertEquals(Percent.encode("keep-me_2.0~", Percent.keepUnreserved), "keep-me_2.0~")

  test("Percent strict decode round-trips and rejects malformed escapes"):
    assertEquals(Percent.decode("a%20b%2Fc"), Right("a b/c"))
    assertEquals(Percent.decode("caf%C3%A9"), Right("café"))
    assertEquals(Percent.decode("a%2").left.map(_.getMessage), Left("truncated percent-escape at index 1"))
    assertEquals(Percent.decode("a%GG").left.map(_.getMessage), Left("malformed percent-escape at index 1"))

  test("Percent strict decode refuses escapes that are not well-formed UTF-8; lenient decode replaces them"):
    assertEquals(Percent.decode("a%FFb").left.map(_.getMessage), Left("ill-formed UTF-8 sequence at index 1"))
    assertEquals(Percent.decode("a%E2%82").left.map(_.getMessage), Left("truncated UTF-8 sequence at index 1"))

  test("Percent strict decode names the input index of the refused escape, not its byte position"):
    assertEquals(Percent.decode("%41%FF").left.map(_.getMessage), Left("ill-formed UTF-8 sequence at index 3"))
    assertEquals(Percent.decode("caf\u00e9%E2%82").left.map(_.getMessage), Left("truncated UTF-8 sequence at index 4"))
    assertEquals(Percent.decode("\uD83D\uDE00%C3x").left.map(_.getMessage), Left("ill-formed UTF-8 sequence at index 2"))
    assertEquals(Percent.decodeLenient("a%FFb"), "a\uFFFDb")

  test("Percent strict decode passes raw non-ASCII input through"):
    assertEquals(Percent.decode("café"), Right("café"))

  test("Percent decode refuses a lone high surrogate; lenient decode replaces it and still decodes the escape after it"):
    assertEquals(Percent.decode("\uD83D%41end").left.map(_.getMessage), Left("unpaired surrogate at index 0"))
    assertEquals(Percent.decodeLenient("\uD83D%41end"), "\uFFFDAend")

  test("Percent lenient decode is total - invalid escapes pass through literally"):
    assertEquals(Percent.decodeLenient("a%41"), "aA")
    assertEquals(Percent.decodeLenient("%2"), "%2")
    assertEquals(Percent.decodeLenient("100%"), "100%")
    assertEquals(Percent.decodeLenient("%GG"), "%GG")
    assertEquals(Percent.decodeLenient("café%20x"), "café x")

  test("Percent decode refuses a\\uD800b at index 1"):
    assertEquals(Percent.decode("a\uD800b").left.map(_.getMessage), Left("unpaired surrogate at index 1"))

  test("Percent decode refuses a reversed pair at index 0"):
    assertEquals(Percent.decode("\uDC00\uD800").left.map(_.getMessage), Left("unpaired surrogate at index 0"))

  test("Percent decodeLenient gives a, U+FFFD, b for a\\uD800b"):
    assertEquals(Percent.decodeLenient("a\uD800b"), "a\uFFFDb")

  test("Percent encode gives a%EF%BF%BD for a\\uD800"):
    assertEquals(Percent.encode("a\uD800", Percent.keepUnreserved), "a%EF%BF%BD")

  test("Percent over each of the 65536 code units alone: encode, decode, decodeLenient and decode of the encoding"):
    val differing = (0 to 0xffff).filterNot { u =>
      val c = u.toChar
      val s = c.toString
      val surrogate = Character.isSurrogate(c)
      val want = if surrogate then "\uFFFD" else s
      val escaped = want.getBytes("UTF-8").map(b => f"%%${b & 0xff}%02X").mkString
      val encoded = if u < 0x80 && Percent.keepUnreserved(c) then s else escaped
      val decoded =
        if surrogate then Left("unpaired surrogate at index 0")
        else if c == '%' then Left("truncated percent-escape at index 0")
        else Right(s)
      Percent.encode(s, Percent.keepUnreserved) == encoded && Percent.decode(s).left.map(_.getMessage) == decoded &&
      Percent.decodeLenient(s) == want && Percent.decode(encoded) == Right(want)
    }
    assertEquals(differing.take(8).map(u => f"$u%04X").toList, Nil, s"${differing.size} differ")

  test("Percent over each of the 1048576 surrogate pairs, in order and reversed"):
    val differing = for
      hi <- 0xd800 to 0xdbff
      lo <- 0xdc00 to 0xdfff
      pair = s"${hi.toChar}${lo.toChar}"
      reversed = s"${lo.toChar}${hi.toChar}"
      if !(Percent.decode(pair) == Right(pair) && Percent.decodeLenient(pair) == pair &&
        Percent.decode(Percent.encode(pair, Percent.keepUnreserved)) == Right(pair) &&
        Percent.decode(reversed).left.map(_.getMessage) == Left("unpaired surrogate at index 0") &&
        Percent.decodeLenient(reversed) == "\uFFFD\uFFFD")
    yield f"$hi%04X $lo%04X"
    assertEquals(differing.take(8).toList, Nil, s"${differing.size} differ")
end PercentSuite
