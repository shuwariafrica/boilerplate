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

import boilerplate.Read
import boilerplate.Slice
import boilerplate.SliceError

class UTF8Suite extends munit.FunSuite:
  // The 17-million-input walk takes about 19 s on Scala.js's optimised link on a 32-core host, and the
  // streamed spaces are of the same order; munit's 30 s default would fail them on a slower CI runner.
  override val munitTimeout: Duration = 5.minutes

  private val text = "héllo, wörld 😀 ∑ ẞ ﷺ 𐍈"
  private val encoded = text.getBytes(StandardCharsets.UTF_8)

  private def bytes(xs: Int*): Array[Byte] = xs.map(_.toByte).toArray

  // Independent of UTF8.scan: decoding leniently with the platform's own decoder and encoding again
  // gives back the input exactly when the input is well-formed.
  private def wellFormedByReference(b: Array[Byte]): Boolean =
    new String(b, StandardCharsets.UTF_8).getBytes(StandardCharsets.UTF_8).sameElements(b)

  private def view(b: Array[Int]): Slice[Read] = Slice.of(b.map(_.toByte))
  private def hex(b: Array[Int]): String = b.map(x => f"$x%02X").mkString(" ")

  // The README's streaming program over `reads`.
  private def stream(reads: Seq[Slice[Read]]): String =
    val (out, pending) = reads.foldLeft((StringBuilder(), UTF8.Pending.empty)) { case ((out, pending), read) =>
      val step = UTF8.decodeLenient(pending, read)
      (out ++= step.text, step.pending)
    }
    (out ++= UTF8.decodeLenient(pending)).toString

  // Each split of `b` into three reads that differs from its whole-input decoding, as "i/j".
  private def splitsDiffering(b: Array[Int]): Seq[String] =
    val a = b.map(_.toByte)
    val whole = Table38.decodeLenient(b)
    for
      i <- 0 to a.length
      j <- i to a.length
      if stream(Seq(Slice.of(a, 0, i), Slice.of(a, i, j - i), Slice.of(a, j, a.length - j))) != whole
    yield s"${hex(b)} at $i/$j"

  // Every byte at an edge of Table 3-8 or of a lead's width: ASCII's ends, the ends of each continuation
  // range, the bytes that never occur, and the leads at each range's ends or with second-byte ranges of
  // their own.
  private val edges =
    Array(0x00, 0x7f, 0x80, 0x8f, 0x90, 0x9f, 0xa0, 0xbf, 0xc0, 0xc1, 0xc2, 0xdf, 0xe0, 0xe1, 0xed, 0xee, 0xef, 0xf0, 0xf1, 0xf4, 0xf5, 0xff)
  // Fourteen bytes whose strings mix ASCII, sequences of each width, a lead of each second-byte range and
  // bytes that begin nothing.
  private val significant = Array(0x61, 0xff, 0xc2, 0xe2, 0x82, 0xac, 0xf0, 0x9f, 0x80, 0xed, 0xa0, 0xe0, 0xf4, 0x90)

  private def every(alphabet: Array[Int], longest: Int)(differs: Array[Int] => Option[String]): (Int, Seq[String]) =
    val found = Seq.newBuilder[String]
    var count = 0 // scalafix:ok DisableSyntax.var
    Table38.space(alphabet, longest) { b =>
      count += 1
      differs(b).foreach(found += _)
    }
    (count, found.result())

  private def everyShort(differs: Array[Int] => Option[String]): (Int, Seq[String]) =
    val inputs = (0 until 256).map(Array(_)) ++ (for x <- 0 until 256; y <- 0 until 256 yield Array(x, y))
    (inputs.size, inputs.flatMap(differs))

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

  test("the reference decodes every scalar value's encoding back to it"):
    assertEquals(Table38.built, (scalars = 1112064, roundTrips = 1112064))

  test("61 FF E2 82 split before AC streams as a, U+FFFD, U+20AC"):
    val a = Array(0x61, 0xff, 0xe2, 0x82, 0xac).map(_.toByte)
    assertEquals(stream(Seq(Slice.of(a, 0, 4), Slice.of(a, 4, 1))), "a\uFFFD\u20AC")

  test("ED AC is two U+FFFD"):
    assertEquals(UTF8.decodeLenient(view(Array(0xed, 0xac))), "\uFFFD\uFFFD")

  test("F0 82 is two U+FFFD"):
    assertEquals(UTF8.decodeLenient(view(Array(0xf0, 0x82))), "\uFFFD\uFFFD")

  test("E0 A0, a prefix of E0 A0 80, is one U+FFFD"):
    assertEquals(UTF8.decodeLenient(view(Array(0xe0, 0xa0))), "\uFFFD")

  test("E0 A0 41 is U+FFFD then A"):
    assertEquals(UTF8.decodeLenient(view(Array(0xe0, 0xa0, 0x41))), "\uFFFDA")

  test("a read ending inside a sequence returns no text and holds it; with no further read it is one U+FFFD"):
    val step = UTF8.decodeLenient(UTF8.Pending.empty, view(Array(0xf0, 0x9f, 0x98)))
    assertEquals(step.text, "")
    assert(step.pending != UTF8.Pending.empty)
    assertEquals(UTF8.decodeLenient(step.pending), "\uFFFD")
    assertEquals(UTF8.decodeLenient(UTF8.Pending.empty), "")

  test("a stream split at every byte boundary decodes to the text"):
    for k <- 0 to encoded.length do
      assertEquals(stream(Seq(Slice.of(encoded, 0, k), Slice.of(encoded, k, encoded.length - k))), text, s"split at $k")

  test("decodeLenient equals Table 3-8 over every 1- and 2-byte input"):
    val (count, differing) = everyShort(b => Option.when(UTF8.decodeLenient(view(b)) != Table38.decodeLenient(b))(hex(b)))
    assertEquals(count, 65792)
    assertEquals(differing.take(8).toList, Nil, s"${differing.size} differ")

  test("decode refuses exactly the ill-formed inputs of one and two bytes and gives the text of the rest"):
    val (count, differing) = everyShort { b =>
      val want = Table38.decodeLenient(b)
      val holds = UTF8.decode(view(b)) match
        case Right(got) => Table38.formed(b, want) && got == want
        case Left(_)    => !Table38.formed(b, want)
      Option.when(!holds)(hex(b))
    }
    assertEquals(count, 65792)
    assertEquals(differing.take(8).toList, Nil, s"${differing.size} differ")

  test("decodeLenient equals Table 3-8 over every 1- to 4-byte input of the edge bytes"):
    val (count, differing) = every(edges, 4)(b => Option.when(UTF8.decodeLenient(view(b)) != Table38.decodeLenient(b))(hex(b)))
    assertEquals(count, 245410)
    assertEquals(differing.take(8).toList, Nil, s"${differing.size} differ")

  test("the edge bytes to four stream as whole-input decoding over every three-read split"):
    val (count, differing) = every(edges, 4)(b => splitsDiffering(b).headOption)
    assertEquals(count, 245410)
    assertEquals(differing.take(8).toList, Nil, s"${differing.size} differ")

  test("the fourteen-byte space to four bytes streams as whole-input decoding over every three-read split"):
    val (count, differing) = every(significant, 4)(b => splitsDiffering(b).headOption)
    assertEquals(count, 41370)
    assertEquals(differing.take(8).toList, Nil, s"${differing.size} differ")

  // What decode and decodeLenient rest on: text without U+FFFD came from well-formed bytes.
  test("the platform's decoder writes U+FFFD for every ill-formed input of the edge bytes to four"):
    val (_, silent) = every(edges, 4) { b =>
      Option.when(!Table38.formed(b, Table38.decodeLenient(b)) && Slice.decodeString(view(b)).indexOf(0xfffd) < 0)(hex(b))
    }
    assertEquals(silent.take(8).toList, Nil, s"${silent.size} ill-formed inputs decode without U+FFFD")

  test("encode writes the UTF-8 bytes and returns their count; decode reads them back"):
    val into = Slice.of(new Array[Byte](64))
    assertEquals(UTF8.encode(text, into), Right(encoded.length))
    assert(into.take(encoded.length).toArray.sameElements(encoded))
    assertEquals(UTF8.decode(into.take(encoded.length)), Right(text))

  test("encode into a short view reports the length it needs"):
    assertEquals(UTF8.encode(text, Slice.of(new Array[Byte](5))), Left(SliceError.OutOfBounds(0, encoded.length, 5)))

  test("encode leaves written the bytes before an unpaired surrogate"):
    val into = Slice.of(Array.fill[Byte](4)(-1))
    assert(UTF8.encode("ab\uDC00c", into).isLeft)
    assertEquals(into.toArray.toList, List[Byte]('a', 'b', -1, -1))

  test("encode refuses an unpaired surrogate, high or low"):
    val into = Slice.of(new Array[Byte](8))
    assertEquals(UTF8.encode("a\uD800b", into).left.map(_.getMessage), Left("unpaired surrogate at index 1"))
    assertEquals(UTF8.encode("\uDC00", into).left.map(_.getMessage), Left("unpaired surrogate at index 0"))
  test("encode(text) gives every scalar value's UTF-8 bytes in a view of exactly them, which decodes back"):
    val failed = (0 to 0x10ffff).iterator
      .filter(cp => cp < 0xd800 || cp > 0xdfff)
      .filterNot { cp =>
        val s = String(Character.toChars(cp))
        UTF8.encode(s).exists(v => v.toArray.sameElements(s.getBytes(StandardCharsets.UTF_8)) && UTF8.decode(v) == Right(s))
      }
      .take(8)
      .toList
    assertEquals(failed, Nil)

  test("encode(text) refuses every lone surrogate at its index"):
    val failed =
      (0xd800 to 0xdfff).filterNot(c => UTF8.encode("ab" + c.toChar.toString).left.map(_.getMessage) == Left("unpaired surrogate at index 2"))
    assertEquals(failed.toList, Nil)

  test("encode(text) refuses a high surrogate followed by a character that is not a low one"):
    assertEquals(UTF8.encode("\uD800x").left.map(_.getMessage), Left("unpaired surrogate at index 0"))

  test("encode(text) of text of several widths is its bytes, and of no text the empty view"):
    assertEquals(UTF8.encode(text).map(_.toArray.toList), Right(encoded.toList))
    assertEquals(UTF8.encode("").map(_.length), Right(0))
end UTF8Suite
