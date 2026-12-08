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

import java.util.concurrent.atomic.AtomicReference

import scala.compiletime.testing.typeCheckErrors
import scala.util.control.NonFatal

class ReaderSuite extends munit.FunSuite:
  import ReaderSuite.*

  private val rpIdHash = Array.tabulate[Byte](32)(_.toByte)
  private val credentialKey = List[Byte](0xa1.toByte, 1, 2)

  // Authenticator data with an attested credential: a 32-byte hash, flags, a counter, a 16-byte id, a 2-byte length,
  // the credential id and its key.
  private val attested: Array[Byte] =
    val head = rpIdHash.toList ++ List[Byte](0x45, 0xff.toByte, 0xff.toByte, 0xff.toByte, 0xfe.toByte)
    (head ++ List.fill[Byte](16)(7) ++ List[Byte](0, 3, 9, 8, 7) ++ credentialKey).toArray

  test("authenticator data parses field by field, the key being the bytes left"):
    assertEquals(
      authData(Slice.of(attested)),
      Right(AuthData(rpIdHash.toList, 0x45, 0xfffffffeL, List.fill[Byte](16)(7), List[Byte](9, 8, 7), credentialKey))
    )

  test("every prefix short of the credential id is Truncated; past it, the key is the bytes left"):
    val short = (0 until 58).filterNot { n =>
      authData(Slice.of(attested, 0, n)) match
        case Left(_: ReadError.Truncated) => true
        case _                            => false
    }
    assertEquals(short.toList, Nil)
    val past = (58 to attested.length).filterNot(n => authData(Slice.of(attested, 0, n)).exists(_.key.length == n - 58))
    assertEquals(past.toList, Nil)

  test("a child claiming bytes past its parent is Truncated at the parent's end, whatever the input holds after it"):
    // A SEQUENCE of 9 bytes holding a SEQUENCE that claims 12, with 3 more bytes in the input after the outer one.
    val pastParent = bytes(0x30, 0x09, 0x30, 0x0c, 0x02, 0x01, 0x05, 0x04, 0x04, 0x01, 0x02, 0x03, 0x04, 0xff, 0xff, 0xff)
    assertEquals(Reader.parse(pastParent)(r => tlv(tlv(r, 0x30), 0x30).position), Left(ReadError.Truncated(4, 12, 7)))

  test("a well-formed nested structure reads whole"):
    assertEquals(certLike(bytes(0x30, 0x0a, 0x30, 0x03, 0x02, 0x01, 0x05, 0x04, 0x03, 0x01, 0x02, 0x03)), Right((5L, List[Byte](1, 2, 3))))

  test("a length not in its shortest form is refused as Invalid at its offset"):
    assertEquals(certLike(bytes(0x30, 0x81, 0x05, 0, 0, 0, 0, 0)), Left(ReadError.Invalid(3, "length not in its shortest form")))

  test("Truncated names the offset, the bytes needed and the bytes left"):
    assertEquals(Reader.parse(bytes(1, 2, 3)) { r => r.skip(1); r.readBE[Int]() }, Left(ReadError.Truncated(1, 4, 2)))

  test("end refuses bytes left over as Trailing, and passes at the end"):
    assertEquals(Reader.parse(bytes(1, 2, 3)) { r => r.skip(1); r.end() }, Left(ReadError.Trailing(1, 2)))
    assertEquals(Reader.parse(bytes(1, 2, 3)) { r => r.skip(3); r.end(); r.remaining }, Right(0))

  test("refuse ends the parse as Invalid at the reader's position"):
    assertEquals(
      Reader.parse(bytes(1, 2)) { r => r.skip(1); r.refuse("version 1 unsupported") },
      Left(ReadError.Invalid(1, "version 1 unsupported"))
    )

  test("text is strict UTF-8: well-formed bytes are the text, ill-formed ones Invalid at the text's offset"):
    assertEquals(Reader.parse(bytes(0, 0x68, 0xc3, 0xa9)) { r => r.skip(1); r.text(3) }, Right("hé"))
    assertEquals(Reader.parse(bytes(0x61, 0xff))(_.text(2)), Left(ReadError.Invalid(0, "ill-formed UTF-8 sequence at byte 1")))

  test("a negative length is Invalid"):
    assertEquals(Reader.parse(bytes(1, 2))(_.bytes(-1).length), Left(ReadError.Invalid(0, "negative length -1")))

  test("a claimed length near Int.MaxValue is Truncated, never wrapped"):
    assertEquals(
      Reader.parse(bytes(1, 2, 3, 4)) { r => r.skip(2); r.bytes(Int.MaxValue).length },
      Left(ReadError.Truncated(2, Int.MaxValue, 2))
    )
    assertEquals(
      Reader.parse(bytes(1, 2, 3, 4)) { r => r.skip(3); r.child(Int.MaxValue - 1).remaining },
      Left(ReadError.Truncated(3, Int.MaxValue - 1, 1))
    )

  test("readBE(width) reads every width 1 to 8 as an unsigned big-endian number"):
    val v = bytes(0x81, 0x82, 0x83, 0x84, 0x85, 0x86, 0x87, 0x88)
    (1 to 8).foreach { w =>
      val expected = (0 until w).foldLeft(0L)((acc, i) => (acc << 8) | (v(i) & 0xffL))
      assertEquals(Reader.parse(v)(_.readBE(w)), Right(expected), s"width $w")
    }

  test("readBE(width) refuses a width the input states outside 1 to 8 as Invalid"):
    assertEquals(Reader.parse(bytes(9, 1, 2))(r => r.readBE(r.u8())), Left(ReadError.Invalid(1, "width 9 outside 1 to 8 bytes")))
    assertEquals(Reader.parse(bytes(0))(r => r.readBE(r.u8())), Left(ReadError.Invalid(1, "width 0 outside 1 to 8 bytes")))

  test("position and remaining track the reads; rest takes every byte left"):
    val read = Reader.parse(bytes(1, 2, 3, 4, 5)) { r =>
      val start = (r.position, r.remaining)
      r.skip(2)
      val rest = r.rest().toArray.toList
      (start, rest, r.position, r.remaining)
    }
    assertEquals(read, Right(((0, 5), List[Byte](3, 4, 5), 5, 0)))

  test("a child counts its positions from the start of the parse's input"):
    assertEquals(Reader.parse(bytes(1, 2, 3, 4)) { r => r.skip(1); val c = r.child(2); (c.position, c.u8(), c.position, r.position) },
                 Right((1, 2, 2, 3))
    )

  test("a reader kept past its parse raises an ordinary defect when it next refuses"):
    val kept = new AtomicReference[Option[Reader[Read]]](None)
    val _ = Reader.parse(bytes(1)) { r => kept.set(Some(r)); 0 }
    val raised = intercept[IllegalStateException](kept.get.map(_.readBE[Int]()))
    assert(raised.getMessage.nn.contains("outside its Reader.parse"), raised.getMessage)

  test("a parse inside a parse: each refusal leaves its own parse"):
    val outer = Reader.parse(bytes(1)) { r =>
      val inner = Reader.parse(bytes(2, 3)) { q =>
        q.skip(1)
        r.readBE[Int]() // the outer reader is short: this leaves the outer parse, not the inner
      }
      inner.isLeft
    }
    assertEquals(outer, Left(ReadError.Truncated(0, 4, 1)))
    assertEquals(Reader.parse(bytes(1))(_ => Reader.parse(bytes(2))(_.readBE[Int]())), Right(Left(ReadError.Truncated(0, 4, 1))))

  test("a NonFatal handler in the parse's function does not take the refusal"):
    val parsed = Reader.parse(bytes(1)) { r =>
      try r.readBE[Int]()
      catch case NonFatal(_) => -1
    }
    assertEquals(parsed, Left(ReadError.Truncated(0, 4, 1)))

  test("bytes(n) is a view of the input with its permission, not a copy"):
    val a = Array[Byte](1, 2, 3, 4)
    val written = Reader.parse(Slice.of(a)) { r =>
      r.skip(1)
      val v: Slice[Write] = r.bytes(2)
      v(0) = 9
      v.length
    }
    assertEquals((written, a.toList), (Right(2), List[Byte](1, 9, 3, 4)))

  test("a view from a read-only input cannot be written, nor typed as writable"):
    assert(
      typeCheckErrors("def f(s: Slice[Read]) = Reader.parse(s) { r => r.bytes(1)(0) = 1 }").exists(_.message.contains("update"))
    )
    assert(
      typeCheckErrors("def f(s: Slice[Read]): Slice[Write] = Reader.parse(s)(_.rest()).toOption.get")
        .exists(e => e.message.contains("Found:") && e.message.contains("Slice[boilerplate.Read]"))
    )
end ReaderSuite

object ReaderSuite:
  final case class AuthData(rpIdHash: List[Byte], flags: Int, signCount: Long, aaguid: List[Byte], credentialId: List[Byte], key: List[Byte])
      derives CanEqual

  // WebAuthn authenticator data (Level 3, section 6.1).
  def authData(bytes: Slice[Read]): Either[ReadError, AuthData] =
    Reader.parse(bytes) { r =>
      val rpIdHash = r.bytes(32).toArray.toList
      val flags = r.u8()
      val signCount = r.readBE[Int]().toLong & 0xffffffffL
      if (flags & 0x40) == 0 then
        r.end()
        AuthData(rpIdHash, flags, signCount, Nil, Nil, Nil)
      else
        val aaguid = r.bytes(16).toArray.toList
        val idLength = r.readBE[Short]() & 0xffff
        val id = r.bytes(idLength).toArray.toList
        AuthData(rpIdHash, flags, signCount, aaguid, id, r.rest().toArray.toList)
    }

  // A DER TLV whose content is a child, so a nested length is held to its parent's.
  def tlv[P <: Read](r: Reader[P], tag: Int): Reader[P] =
    if r.u8() != tag then r.refuse(s"tag ${tag.toHexString} expected")
    val l0 = r.u8()
    val length =
      if l0 < 0x80 then l0
      else if l0 == 0x81 then
        val n = r.u8()
        if n < 0x80 then r.refuse("length not in its shortest form")
        n
      else if l0 == 0x82 then
        val n = r.readBE(2).toInt
        if n < 0x100 then r.refuse("length not in its shortest form")
        n
      else r.refuse("length form not supported")
    r.child(length)
  end tlv

  // SEQUENCE { SEQUENCE { INTEGER }, OCTET STRING }: the integer's value and the octets.
  def certLike(der: Slice[Read]): Either[ReadError, (Long, List[Byte])] =
    Reader.parse(der) { r =>
      val outer = tlv(r, 0x30)
      r.end()
      val inner = tlv(outer, 0x30)
      val int = tlv(inner, 0x02)
      val value = int.readBE(int.remaining)
      inner.end()
      val octets = tlv(outer, 0x04).rest().toArray.toList
      outer.end()
      (value, octets)
    }

  def bytes(xs: Int*): Slice[Write] = Slice.of(xs.map(_.toByte).toArray)
end ReaderSuite
