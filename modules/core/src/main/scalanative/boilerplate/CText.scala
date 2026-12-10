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

import scala.scalanative.libc.string
import scala.scalanative.unsafe.CChar
import scala.scalanative.unsafe.Ptr
import scala.scalanative.unsafe.UnsafeRichArray

import boilerplate.codec.Malformed
import boilerplate.codec.UTF8
import boilerplate.nullable.*

/** Text as C reads it: its UTF-8 bytes and one terminating NUL, with no NUL inside, so a C function
  * that reads to the terminator reads exactly this text. Built by [[CText$.of of]], which refuses
  * the text C would misread.
  *
  * The bytes live in a collector-managed array that a `CText` keeps reachable: hand `unsafePtr` to
  * C while the value is in use, as an argument to the call that reads it. Under `strictEquality`,
  * `==` between two does not compile.
  */
opaque type CText = Array[Byte]

object CText:
  /** The text holds U+0000 at `index`, which C would read as the text's end. */
  final case class EmbeddedNul(index: Int) extends TypedError(s"U+0000 at index $index, which C reads as the end", None)

  /** `text` as C reads it. Refused, at the first character that fails: U+0000 as `EmbeddedNul`; an
    * unpaired surrogate, which UTF-8 cannot encode, as `Malformed`; and an encoding past
    * `Int.MaxValue - 1` bytes as `TooLong`.
    */
  def of(text: String): Either[Malformed | EmbeddedNul | SliceError.TooLong, CText] =
    val nul = text.indexOf(0)
    val n = UTF8.needed(text)
    if n < 0 && (nul < 0 || -(n + 1) < nul) then Left(UTF8.unpaired((-(n + 1)).toInt))
    else if nul >= 0 then Left(EmbeddedNul(nul))
    else if n > Int.MaxValue - 1 then Left(SliceError.TooLong(n + 1))
    else
      val out = new Array[Byte](n.toInt + 1)
      UTF8.fill(text, out, 0)
      Right(out)

  /** The text of the NUL-terminated string C hands over at `ptr`, or `Malformed` where its bytes
    * stop being well-formed UTF-8. A NULL is refused: test for it first where C returns one for
    * absent text.
    */
  // `Ptr[CChar] | Null` departs from the rule that Null never appears in a public signature, as Slice's pointer
  // doors do: an extern declared to return `CString` may hand back NULL, and the door states what it does with it.
  def decode(ptr: Ptr[CChar] | Null): Either[Malformed | SliceError.TooLong, String] =
    ptr.fold(throw new IllegalArgumentException("null pointer for a C string"))( // scalafix:ok DisableSyntax.throw
      p => Slice.length(string.strlen(p)).flatMap[Malformed | SliceError.TooLong, String](n => UTF8.decode(Slice.of(p, n)))
    )

  /** The text of the NUL-terminated string C hands over at `ptr`, each maximal ill-formed subpart
    * replaced by U+FFFD as [[codec.UTF8.decodeLenient UTF8.decodeLenient]] replaces it: for text a
    * C library does not promise is UTF-8, on the path that reports an error. A NULL gives empty
    * text, as C's "no message" does; test for it first where the two differ.
    */
  def decodeLenient(ptr: Ptr[CChar] | Null): String =
    // A length past a view's limit decodes up to it: no message reaches 2 GiB, and no string that long could be held.
    ptr.fold("")(p => UTF8.decodeLenient(Slice.of(p, math.min(string.strlen(p).toLong, Int.MaxValue.toLong).toInt)))

  extension (t: CText)
    /** The address of the NUL-terminated bytes, valid while `t` is reachable. */
    def unsafePtr: Ptr[CChar] = t.atUnsafe(0)

    /** The number of UTF-8 bytes before the terminator. */
    def length: Int = t.length - 1

    /** The UTF-8 bytes, without the terminator, for a C function that takes a length beside the
      * text.
      */
    def bytes: Slice[Read] = Slice.of(t, 0, t.length - 1)
end CText
