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

import scala.annotation.publicInBinary
import scala.annotation.unused
import scala.compiletime.erasedValue
import scala.compiletime.error
import scala.language.experimental.captureChecking
import scala.scalanative.libc.string
import scala.scalanative.unsafe.CSize
import scala.scalanative.unsafe.Ptr
import scala.scalanative.unsafe.Tag
import scala.scalanative.unsafe.UnsafeRichArray
import scala.scalanative.unsafe.extern
import scala.scalanative.unsafe.fromCStringSlice
import scala.scalanative.unsafe.name
import scala.scalanative.unsigned.*

import boilerplate.nullable.*

/** A bounds-checked view over bytes someone else owns, and the shape bytes cross the C boundary in.
  * A `Slice` never owns, frees or outlives its memory: it is valid while the owner keeps that
  * memory alive.
  *
  * `P` is the permission the view grants. Every view reads; a `Slice[Write]` also writes in place,
  * and is a `Slice[Read]` by subtyping, so a reader accepts either. Re-slicing keeps the
  * permission. Its operations are the extensions in [[Slice$ Slice]].
  *
  * Under `strictEquality`, `==` between views does not compile: compare content with
  * `contentEquals`, or with `constantTimeEquals` where timing must not reveal the bytes.
  *
  * Every view is a pointer into its memory and a length; a view of one or more bytes of an array
  * keeps the array reachable while the view is. `unsafePtr` hands the memory to C. It is outside
  * the permission: a write through it is not refused, whatever `P` is. It is never null.
  */
final class Slice[+P <: Read] private (val unsafePtr: Ptr[Byte], val length: Int)

object Slice:
  /** A writable view over the whole array. An empty array gives [[empty]]. */
  def of(array: Array[Byte]): Slice[Write] =
    if array.length == 0 then empty else new Slice[Write](array.atUnsafe(0), array.length)

  /** A writable view over `array[offset, offset + length)`; the range must lie within `array`. A
    * zero length gives [[empty]], which keeps no reference to `array`.
    */
  def of(array: Array[Byte], offset: Int, length: Int): Slice[Write] =
    Check(offset >= 0 && length >= 0 && length <= array.length && offset <= array.length - length, "slice bounds")
    if length == 0 then empty else new Slice[Write](array.atUnsafe(offset), length)

  // `Ptr[?] | Null` departs from the rule that Null never appears in a public signature: C hands these doors
  // NULL (a zero-length SQLite BLOB, an invalid llama output id), and the door is where the rule for it lives.

  /** A read view over `length` bytes C owns at `ptr`, which C keeps alive while the view is used. A
    * zero length gives [[empty]], whatever `ptr` is, so a NULL C returns for no bytes is the empty
    * view; a NULL with a nonzero length is refused. Any pointer may be viewed as bytes, as C reads
    * any object through `unsigned char*`.
    */
  def of(ptr: Ptr[?] | Null, length: Int): Slice[Read] = pointer(ptr, length)

  /** As [[of(ptr* of]], for memory the caller owns and may write: a receive buffer, an
    * out-parameter.
    */
  def writable(ptr: Ptr[?] | Null, length: Int): Slice[Write] = pointer(ptr, length)

  /** Runs `f` on a read view of `length` bytes at `ptr`, valid for that call alone; the caller
    * keeps the memory alive across it. A caller that imports
    * `language.experimental.captureChecking` cannot return the view, or one re-sliced from it, from
    * `f`, nor store it in a field typed for a view; held by a closure, an effect value or a Java
    * container, or widened to `Any`, it is not refused, so copy out with `toArray` before anything
    * that runs after `f`.
    */
  // Not `inline`: inlining substitutes the continuation at the call site, where the capture constraint is
  // not enforced and the escape this exists to refuse compiles.
  def borrowing[A](ptr: Ptr[?] | Null, length: Int)(f: Slice[Read]^ => A): A = f(of(ptr, length))

  /** `size` as a view's length, or `TooLong` when it is past `Int.MaxValue`, the most one view
    * spans: a `size_t` C reports, checked before a view or a buffer is made from it.
    */
  def length(size: CSize): Either[SliceError.TooLong, Int] =
    if size <= Int.MaxValue.toUSize then Right(size.toInt) else Left(SliceError.TooLong(size.toLong))

  /** The view of no bytes. Its pointer is not null. */
  val empty: Slice[Write] =
    val backing = new Array[Byte](1)
    new Slice[Write](backing.atUnsafe(0), 0)

  // A view of `length` bytes at `ptr` with permission `P`, for a Span's `bytes`, which keeps the span's permission.
  private[boilerplate] def view[P <: Read](ptr: Ptr[Byte], length: Int): Slice[P] = new Slice[P](ptr, length)

  // Whether `s` views any of `array`'s first `until` bytes: a writer refuses to copy a view of the bytes it has written
  // over. A view of other memory lies wholly outside the array, so its start decides.
  private[boilerplate] def overlaps(s: Slice[?]^, array: Array[Byte], until: Int): Boolean =
    until > 0 && s.length > 0 && {
      val d = (s.unsafePtr - array.at(0)).toLong
      d >= 0 && d < until
    }

  private def pointer(ptr: Ptr[?] | Null, length: Int): Slice[Write] =
    Check(length >= 0, "slice bounds")
    if length == 0 then empty
    else
      ptr.fold(throw new IllegalArgumentException("null pointer with a nonzero length"))( // scalafix:ok DisableSyntax.throw
        p => new Slice[Write](p.asInstanceOf[Ptr[Byte]], length) // scalafix:ok DisableSyntax.asInstanceOf
      )

  extension [P <: Read](s: Slice[P]^)
    /** A view of the first `n` bytes, with the same permission. Requires `0 <= n <= length`. */
    def take(n: Int): Slice[P]^{s} =
      Check(0 <= n && n <= s.length, "take bounds")
      new Slice[P](s.unsafePtr, n)

    /** A view past the first `n` bytes, with the same permission. Requires `0 <= n <= length`. */
    def drop(n: Int): Slice[P]^{s} =
      Check(0 <= n && n <= s.length, "drop bounds")
      new Slice[P](s.unsafePtr + n, s.length - n)

    /** A view of the bytes `[from, until)`, with the same permission. Requires
      * `0 <= from <= until <= length`.
      */
    def slice(from: Int, until: Int): Slice[P]^{s} =
      Check(0 <= from && from <= until && until <= s.length, "slice bounds")
      new Slice[P](s.unsafePtr + from, until - from)

    /** The same bytes as elements of `A`, in the host's byte order, with the same permission: a
      * vector C stores as a blob, read in place. Refused as `PartialElement` when the length is not
      * a whole number of elements, and as `Misaligned` when the address is not a multiple of `A`'s
      * alignment; copy such bytes into a span's `bytes`.
      */
    def span[A](using
      tag: Tag[A],
      @unused scalar: Span.Scalar[A]): Either[SliceError.PartialElement | SliceError.Misaligned, Span[A, P]^{s}] =
      if s.length == 0 then Right(Span.view[A, P](Span.empty[A].unsafePtr, 0))
      else if s.length % tag.size != 0 then Left(SliceError.PartialElement(s.length, tag.size))
      else if (s.unsafePtr.toLong & (tag.alignment - 1).toLong) != 0L then Left(SliceError.Misaligned(tag.alignment))
      else Right(Span.view[A, P](s.unsafePtr.asInstanceOf[Ptr[A]], s.length / tag.size)) // scalafix:ok DisableSyntax.asInstanceOf
  end extension

  extension (s: Slice[Read]^)
    /** True when the view spans no bytes. */
    def isEmpty: Boolean = s.length == 0

    /** True when the view spans at least one byte. */
    def nonEmpty: Boolean = s.length > 0

    /** Copies the viewed bytes out to a fresh array. */
    def toArray: Array[Byte] =
      val out = new Array[Byte](s.length)
      if s.length > 0 then
        val _ = string.memcpy(out.atUnsafe(0), s.unsafePtr, s.length.toUSize)
      out

    /** Copies `min(length, dst.length)` bytes into `dst`, returning the number copied. The two
      * views may overlap.
      */
    def copyInto(dst: Slice[Write]^): Int =
      val n = math.min(s.length, dst.length)
      if n > 0 then
        val _ = string.memmove(dst.unsafePtr, s.unsafePtr, n.toUSize)
      n

    /** The byte at `i`. Requires `0 <= i < length`. */
    def apply(i: Int): Byte =
      Check(0 <= i && i < s.length, "index out of range")
      s.unsafePtr(i)

    /** Whether both views span the same bytes, by `memcmp`. Not constant-time: see
      * [[constantTimeEquals]].
      */
    def contentEquals(that: Slice[Read]^): Boolean =
      s.length == that.length &&
        (s.length == 0 || string.memcmp(s.unsafePtr, that.unsafePtr, s.length.toUSize) == 0)

    /** Whether both views span the same bytes, in a time that does not depend on where they differ -
      * for secrets, MACs and authentication tags. Views of different lengths are unequal, and that
      * check is not constant-time: lengths are taken to be public. The comparison is bundled C
      * whose accumulator no optimiser can see through, so it holds whichever clang links the
      * program.
      */
    def constantTimeEquals(that: Slice[Read]^): Boolean =
      s.length == that.length &&
        (s.length == 0 || Bundled.ctDiff(s.unsafePtr, that.unsafePtr, s.length.toUSize) == 0.toUInt)

    /** The index of the first `byte` at or after `from`, or -1 when there is none. Requires
      * `0 <= from <= length`.
      */
    def indexOf(byte: Byte, from: Int): Int =
      Check(0 <= from && from <= s.length, "index out of range")
      if from == s.length then -1
      else
        val hit = string.memchr(s.unsafePtr + from, byte.toInt & 0xff, (s.length - from).toUSize)
        if hit == null then -1 else (hit.toLong - s.unsafePtr.toLong).toInt // scalafix:ok DisableSyntax.null

    /** The index of the first `byte`, or -1 when there is none. */
    def indexOf(byte: Byte): Int = indexOf(byte, 0)

    /** Reads a big-endian `Short`, `Int`, `Long`, `Float` or `Double` (per `A`) at `offset`; an
      * out-of-range read raises.
      */
    inline def readBE[A](offset: Int): A =
      inline erasedValue[A] match
        case _: Short  => beShort(s, offset).asInstanceOf[A] // scalafix:ok DisableSyntax.asInstanceOf
        case _: Int    => beInt(s, offset).asInstanceOf[A] // scalafix:ok DisableSyntax.asInstanceOf
        case _: Long   => beLong(s, offset).asInstanceOf[A] // scalafix:ok DisableSyntax.asInstanceOf
        case _: Float  => java.lang.Float.intBitsToFloat(beInt(s, offset)).asInstanceOf[A] // scalafix:ok DisableSyntax.asInstanceOf
        case _: Double => java.lang.Double.longBitsToDouble(beLong(s, offset)).asInstanceOf[A] // scalafix:ok DisableSyntax.asInstanceOf
        case _         => error("Slice.readBE reads a Short, Int, Long, Float or Double")

    /** Reads a little-endian scalar; see [[readBE]]. */
    inline def readLE[A](offset: Int): A =
      inline erasedValue[A] match
        case _: Short  => leShort(s, offset).asInstanceOf[A] // scalafix:ok DisableSyntax.asInstanceOf
        case _: Int    => leInt(s, offset).asInstanceOf[A] // scalafix:ok DisableSyntax.asInstanceOf
        case _: Long   => leLong(s, offset).asInstanceOf[A] // scalafix:ok DisableSyntax.asInstanceOf
        case _: Float  => java.lang.Float.intBitsToFloat(leInt(s, offset)).asInstanceOf[A] // scalafix:ok DisableSyntax.asInstanceOf
        case _: Double => java.lang.Double.longBitsToDouble(leLong(s, offset)).asInstanceOf[A] // scalafix:ok DisableSyntax.asInstanceOf
        case _         => error("Slice.readLE reads a Short, Int, Long, Float or Double")
  end extension

  extension (s: Slice[Write]^)
    /** Writes `value` as the byte at `i`, enabling `s(i) = value`. Requires `0 <= i < length`. */
    def update(i: Int, value: Byte): Unit =
      Check(0 <= i && i < s.length, "index out of range")
      s.unsafePtr(i) = value

    /** Overwrites the viewed bytes with zeros, to erase secret material after use, through a
      * volatile store the optimiser must keep.
      */
    def wipe(): Unit = if s.length > 0 then Bundled.wipe(s.unsafePtr, s.length.toUSize)

    /** Writes `value` - a `Short`, `Int`, `Long`, `Float` or `Double`, per `A` - big-endian at
      * `offset`; an out-of-range write raises.
      */
    inline def writeBE[A](offset: Int, value: A): Unit =
      inline erasedValue[A] match
        case _: Short => putBeShort(s, offset, value.asInstanceOf[Short]) // scalafix:ok DisableSyntax.asInstanceOf
        case _: Int   => putBeInt(s, offset, value.asInstanceOf[Int]) // scalafix:ok DisableSyntax.asInstanceOf
        case _: Long  => putBeLong(s, offset, value.asInstanceOf[Long]) // scalafix:ok DisableSyntax.asInstanceOf
        case _: Float => putBeInt(s, offset, java.lang.Float.floatToRawIntBits(value.asInstanceOf[Float])) // scalafix:ok DisableSyntax.asInstanceOf
        case _: Double => putBeLong(s, offset, java.lang.Double.doubleToRawLongBits(value.asInstanceOf[Double])) // scalafix:ok DisableSyntax.asInstanceOf
        case _ => error("Slice.writeBE writes a Short, Int, Long, Float or Double")

    /** Writes a little-endian scalar; see [[writeBE]]. */
    inline def writeLE[A](offset: Int, value: A): Unit =
      inline erasedValue[A] match
        case _: Short => putLeShort(s, offset, value.asInstanceOf[Short]) // scalafix:ok DisableSyntax.asInstanceOf
        case _: Int   => putLeInt(s, offset, value.asInstanceOf[Int]) // scalafix:ok DisableSyntax.asInstanceOf
        case _: Long  => putLeLong(s, offset, value.asInstanceOf[Long]) // scalafix:ok DisableSyntax.asInstanceOf
        case _: Float => putLeInt(s, offset, java.lang.Float.floatToRawIntBits(value.asInstanceOf[Float])) // scalafix:ok DisableSyntax.asInstanceOf
        case _: Double => putLeLong(s, offset, java.lang.Double.doubleToRawLongBits(value.asInstanceOf[Double])) // scalafix:ok DisableSyntax.asInstanceOf
        case _ => error("Slice.writeLE writes a Short, Int, Long, Float or Double")
  end extension

  // Every scalar check: `o + width` is never formed, so an offset near Int.MaxValue cannot wrap past it.
  private inline def within(s: Slice[Read]^, o: Int, width: Int, inline what: String): Unit =
    Check(o >= 0 && o <= s.length - width, what)

  // The concrete readers and writers the inline readBE/readLE/writeBE/writeLE expand to.
  @publicInBinary private[Slice] def beShort(s: Slice[Read]^, o: Int): Short =
    within(s, o, 2, "readBE out of range")
    val b = s.unsafePtr + o
    (((b(0) & 0xff) << 8) | (b(1) & 0xff)).toShort

  @publicInBinary private[Slice] def beInt(s: Slice[Read]^, o: Int): Int =
    within(s, o, 4, "readBE out of range")
    val b = s.unsafePtr + o
    ((b(0) & 0xff) << 24) | ((b(1) & 0xff) << 16) | ((b(2) & 0xff) << 8) | (b(3) & 0xff)

  @publicInBinary private[Slice] def beLong(s: Slice[Read]^, o: Int): Long =
    within(s, o, 8, "readBE out of range")
    val b = s.unsafePtr + o
    ((b(0) & 0xffL) << 56) | ((b(1) & 0xffL) << 48) | ((b(2) & 0xffL) << 40) |
      ((b(3) & 0xffL) << 32) | ((b(4) & 0xffL) << 24) | ((b(5) & 0xffL) << 16) |
      ((b(6) & 0xffL) << 8) | (b(7) & 0xffL)

  @publicInBinary private[Slice] def leShort(s: Slice[Read]^, o: Int): Short =
    within(s, o, 2, "readLE out of range")
    val b = s.unsafePtr + o
    (((b(1) & 0xff) << 8) | (b(0) & 0xff)).toShort

  @publicInBinary private[Slice] def leInt(s: Slice[Read]^, o: Int): Int =
    within(s, o, 4, "readLE out of range")
    val b = s.unsafePtr + o
    ((b(3) & 0xff) << 24) | ((b(2) & 0xff) << 16) | ((b(1) & 0xff) << 8) | (b(0) & 0xff)

  @publicInBinary private[Slice] def leLong(s: Slice[Read]^, o: Int): Long =
    within(s, o, 8, "readLE out of range")
    val b = s.unsafePtr + o
    ((b(7) & 0xffL) << 56) | ((b(6) & 0xffL) << 48) | ((b(5) & 0xffL) << 40) |
      ((b(4) & 0xffL) << 32) | ((b(3) & 0xffL) << 24) | ((b(2) & 0xffL) << 16) |
      ((b(1) & 0xffL) << 8) | (b(0) & 0xffL)

  @publicInBinary private[Slice] def putBeShort(s: Slice[Write]^, o: Int, v: Short): Unit =
    within(s, o, 2, "writeBE out of range")
    val b = s.unsafePtr + o
    b(0) = (v >>> 8).toByte
    b(1) = v.toByte

  @publicInBinary private[Slice] def putBeInt(s: Slice[Write]^, o: Int, v: Int): Unit =
    within(s, o, 4, "writeBE out of range")
    val b = s.unsafePtr + o
    b(0) = (v >>> 24).toByte
    b(1) = (v >>> 16).toByte
    b(2) = (v >>> 8).toByte
    b(3) = v.toByte

  @publicInBinary private[Slice] def putBeLong(s: Slice[Write]^, o: Int, v: Long): Unit =
    within(s, o, 8, "writeBE out of range")
    val b = s.unsafePtr + o
    b(0) = (v >>> 56).toByte
    b(1) = (v >>> 48).toByte
    b(2) = (v >>> 40).toByte
    b(3) = (v >>> 32).toByte
    b(4) = (v >>> 24).toByte
    b(5) = (v >>> 16).toByte
    b(6) = (v >>> 8).toByte
    b(7) = v.toByte
  end putBeLong

  @publicInBinary private[Slice] def putLeShort(s: Slice[Write]^, o: Int, v: Short): Unit =
    within(s, o, 2, "writeLE out of range")
    val b = s.unsafePtr + o
    b(0) = v.toByte
    b(1) = (v >>> 8).toByte

  @publicInBinary private[Slice] def putLeInt(s: Slice[Write]^, o: Int, v: Int): Unit =
    within(s, o, 4, "writeLE out of range")
    val b = s.unsafePtr + o
    b(0) = v.toByte
    b(1) = (v >>> 8).toByte
    b(2) = (v >>> 16).toByte
    b(3) = (v >>> 24).toByte

  @publicInBinary private[Slice] def putLeLong(s: Slice[Write]^, o: Int, v: Long): Unit =
    within(s, o, 8, "writeLE out of range")
    val b = s.unsafePtr + o
    b(0) = v.toByte
    b(1) = (v >>> 8).toByte
    b(2) = (v >>> 16).toByte
    b(3) = (v >>> 24).toByte
    b(4) = (v >>> 32).toByte
    b(5) = (v >>> 40).toByte
    b(6) = (v >>> 48).toByte
    b(7) = (v >>> 56).toByte
  end putLeLong

  // The platform seam `codec.UTF8` reads and writes through: unchecked byte access, and a `String` built
  // straight from the viewed memory.
  private[boilerplate] inline def byteAt(s: Slice[Read]^, i: Int): Int = s.unsafePtr(i) & 0xff

  private[boilerplate] inline def putAt(s: Slice[Write]^, i: Int, b: Int): Unit = s.unsafePtr(i) = b.toByte

  private[boilerplate] def decodeString(s: Slice[Read]^): String =
    if s.length == 0 then "" else fromCStringSlice(s.unsafePtr, s.length.toUSize, StandardCharsets.UTF_8)

  private[boilerplate] def decodeString(s: Slice[Read]^, from: Int, until: Int): String =
    if until == from then "" else fromCStringSlice(s.unsafePtr + from, (until - from).toUSize, StandardCharsets.UTF_8)

  // A C NULL reaches Scala as a null reference, so a null pointer is tested by reference.
  private given ptrNull: CanEqual[Ptr[?], Null] = CanEqual.derived
end Slice

// Scala Native has no volatile store or value barrier, so the erase and the constant-time comparison are
// bundled C (resources/scala-native/boilerplate_slice.c).
@extern private[boilerplate] object Bundled:
  @name("scalanative_boilerplate_ct_diff")
  def ctDiff(a: Ptr[Byte], b: Ptr[Byte], n: CSize): UInt = extern

  @name("scalanative_boilerplate_wipe")
  def wipe(buffer: Ptr[Byte], length: CSize): Unit = extern
