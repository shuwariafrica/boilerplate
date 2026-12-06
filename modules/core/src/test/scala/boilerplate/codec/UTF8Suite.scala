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

import scala.concurrent.duration.*

import boilerplate.Slice
import boilerplate.SliceError

class UTF8Suite extends munit.FunSuite:
  // The 17-million-input walk takes about 19 s on Scala.js's optimised link on a 32-core host; munit's
  // 30 s default would fail it on a slower CI runner.
  override val munitTimeout: Duration = 5.minutes

  private val text = "héllo, wörld 😀 ∑ ẞ ﷺ 𐍈"
  private val encoded = text.getBytes(StandardCharsets.UTF_8)

  private def bytes(xs: Int*): Array[Byte] = xs.map(_.toByte).toArray

  // Independent of UTF8.scan: decoding leniently with the platform's own decoder and encoding again
  // gives back the input exactly when the input is well-formed.
  private def wellFormedByReference(b: Array[Byte]): Boolean =
    new String(b, StandardCharsets.UTF_8).getBytes(StandardCharsets.UTF_8).sameElements(b)

  private val scans: List[(Array[Byte], UTF8.Scan)] = List(
    bytes(0x41) -> UTF8.Scan.WellFormed,
    bytes(0x41, 0xe2, 0x82) -> UTF8.Scan.Truncated(1),
    bytes(0xf0, 0x9f, 0x98) -> UTF8.Scan.Truncated(0),
    bytes(0xf0) -> UTF8.Scan.Truncated(0),
    bytes(0x41, 0x80) -> UTF8.Scan.IllFormed(1),
    bytes(0xc0, 0x80) -> UTF8.Scan.IllFormed(0),
    bytes(0xed, 0xa0, 0x80) -> UTF8.Scan.IllFormed(0),
    bytes(0xf4, 0x90, 0x80, 0x80) -> UTF8.Scan.IllFormed(0),
    bytes(0xe2, 0x82, 0x41) -> UTF8.Scan.IllFormed(0),
    bytes(0xff) -> UTF8.Scan.IllFormed(0),
    bytes(0xe0, 0x9f) -> UTF8.Scan.IllFormed(0)
  )

  test("decode of well-formed bytes is the text, and of no bytes the empty string"):
    assertEquals(UTF8.decode(Slice.of(encoded)), Right(text))
    assertEquals(UTF8.decode(Slice.empty), Right(""))

  test("decode names a truncated tail and an ill-formed sequence by where they start"):
    assertEquals(UTF8.decode(Slice.of(encoded, 0, encoded.length - 1)).left.map(_.getMessage),
                 Left(s"truncated UTF-8 sequence at byte ${encoded.length - 4}")
    )
    assertEquals(UTF8.decode(Slice.of(bytes(0x41, 0xc0, 0x80))).left.map(_.getMessage), Left("ill-formed UTF-8 sequence at byte 1"))

  test("decodeLenient replaces each maximal ill-formed subpart with one U+FFFD (Unicode 3.9, Table 3-8)"):
    val table = bytes(0x61, 0xf1, 0x80, 0x80, 0xe1, 0x80, 0xc2, 0x62, 0x80, 0x63, 0x80, 0xbf, 0x64)
    assertEquals(UTF8.decodeLenient(Slice.of(table)), "a���b�c��d")

  for (input, expected) <- scans do
    test(s"scan of ${input.map(b => f"${b & 0xff}%02X").mkString(" ")} is ${expected.toString}"):
      assertEquals(UTF8.scan(Slice.of(input)), expected)

  test("scan agrees with the platform decoder over every 1-, 2- and 3-byte input and the 4-byte lead space"):
    // Every 1-, 2- and 3-byte input, then every 4-byte input led by F0..F4 with any second byte and the
    // last two drawn from the continuation range's edges: 16,971,008 inputs, written into four reused
    // arrays since a fresh array per input dominates the run.
    val edges = Array(0x00, 0x7f, 0x80, 0x8f, 0x90, 0x9f, 0xa0, 0xbf, 0xc0, 0xff)
    val buffers = Array.tabulate(4)(n => new Array[Byte](n + 1))
    def agrees(width: Int, packed: Int): Boolean =
      val b = buffers(width - 1)
      (0 until width).foreach(k => b(k) = (packed >>> (8 * (width - 1 - k))).toByte)
      (UTF8.scan(Slice.of(b)) == UTF8.Scan.WellFormed) == wellFormedByReference(b)
    val short = (1 to 3).iterator.flatMap(width => Iterator.range(0, 1 << (8 * width)).map(packed => (width, packed)))
    val long = for lead <- Iterator.range(0xf0, 0xf5); second <- Iterator.range(0, 256); third <- edges.iterator; fourth <- edges.iterator
    yield (4, (lead << 24) | (second << 16) | (third << 8) | fourth)
    val (walked, mismatches) = (short ++ long).foldLeft((0L, 0)) { case ((n, bad), (width, packed)) =>
      (n + 1, if agrees(width, packed) then bad else bad + 1)
    }
    assertEquals(walked, 16971008L)
    assertEquals(mismatches, 0)

  test("a stream split at every byte boundary, carried across reads, decodes to the text"):
    val carry = new Array[Byte](64)
    for k <- 0 to encoded.length do
      val (out, filled) = List(encoded.slice(0, k), encoded.slice(k, encoded.length)).foldLeft(("", 0)) { case ((acc, held), piece) =>
        System.arraycopy(piece, 0, carry, held, piece.length)
        val view = Slice.of(carry, 0, held + piece.length)
        val complete = UTF8.scan(view) match
          case UTF8.Scan.WellFormed       => view.length
          case UTF8.Scan.Truncated(valid) => valid
          case UTF8.Scan.IllFormed(valid) => valid
        val decoded = UTF8.decodeLenient(view.take(complete))
        System.arraycopy(carry, complete, carry, 0, view.length - complete)
        (acc + decoded, view.length - complete)
      }
      assertEquals(out, text, s"split at $k")
      assertEquals(filled, 0, s"split at $k")
    end for

  test("encode writes the UTF-8 bytes and returns their count; decode reads them back"):
    val into = Slice.of(new Array[Byte](64))
    assertEquals(UTF8.encode(text, into), Right(encoded.length))
    assert(into.take(encoded.length).toArray.sameElements(encoded))
    assertEquals(UTF8.decode(into.take(encoded.length)), Right(text))

  test("encode into a short view reports the length it needs"):
    assertEquals(UTF8.encode(text, Slice.of(new Array[Byte](5))), Left(SliceError.OutOfBounds(0, encoded.length, 5)))

  test("encode refuses an unpaired surrogate, high or low"):
    val into = Slice.of(new Array[Byte](8))
    assertEquals(UTF8.encode("a\uD800b", into).left.map(_.getMessage), Left("unpaired surrogate at index 1"))
    assertEquals(UTF8.encode("\uDC00", into).left.map(_.getMessage), Left("unpaired surrogate at index 0"))
end UTF8Suite
