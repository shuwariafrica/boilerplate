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

import scala.annotation.implicitNotFound
import scala.language.experimental.captureChecking
import scala.reflect.ClassTag
import scala.scalanative.libc.string
import scala.scalanative.unsafe.Ptr
import scala.scalanative.unsafe.Tag
import scala.scalanative.unsafe.UnsafeRichArray
import scala.scalanative.unsafe.sizeOf
import scala.scalanative.unsigned.*

import boilerplate.nullable.*

/** A bounds-checked view of `length` elements of `A` someone else owns - the element-typed
  * counterpart of [[Slice]], for the `float*` and `int32_t*` buffers a C library reads and writes.
  * `P` is the permission, as for `Slice`: `Span[A, Write]` writes in place and is a `Span[A, Read]`
  * by subtyping. Its operations are the extensions in [[Span$ Span]].
  *
  * `unsafePtr` hands the memory to C. It is outside the permission: a write through it is not
  * refused, whatever `P` is. It is never null.
  */
final class Span[A, +P <: Read] private (val unsafePtr: Ptr[A], val length: Int)

object Span:
  /** A writable view over the whole array, which a view of one or more elements keeps reachable
    * while the view is.
    */
  def of(array: Array[Short]): Span[Short, Write] = whole(array, array.length)

  /** A writable view over the whole array, which a view of one or more elements keeps reachable
    * while the view is.
    */
  def of(array: Array[Int]): Span[Int, Write] = whole(array, array.length)

  /** A writable view over the whole array, which a view of one or more elements keeps reachable
    * while the view is.
    */
  def of(array: Array[Long]): Span[Long, Write] = whole(array, array.length)

  /** A writable view over the whole array, which a view of one or more elements keeps reachable
    * while the view is.
    */
  def of(array: Array[Float]): Span[Float, Write] = whole(array, array.length)

  /** A writable view over the whole array, which a view of one or more elements keeps reachable
    * while the view is.
    */
  def of(array: Array[Double]): Span[Double, Write] = whole(array, array.length)

  // `Ptr[A] | Null` departs from the rule that Null never appears in a public signature, as Slice's pointer
  // doors do: C returns NULL for no elements (an invalid llama output id), and the door is where the rule
  // for it lives.

  /** A read view over `length` elements C owns at `ptr`, which C keeps alive while the view is
    * used. A zero length gives the empty view, whatever `ptr` is; a NULL with a nonzero length is
    * refused.
    */
  def of[A](ptr: Ptr[A] | Null, length: Int): Span[A, Read] = pointer(ptr, length)

  /** As [[of[A](ptr* of]], for memory the caller owns and may write: a token buffer, a batch array. */
  def writable[A](ptr: Ptr[A] | Null, length: Int): Span[A, Write] = pointer(ptr, length)

  /** The view of no elements. Its pointer is not null and is never read. */
  def empty[A]: Span[A, Write] = new Span[A, Write](emptyBacking.atUnsafe(0).asInstanceOf[Ptr[A]], 0) // scalafix:ok DisableSyntax.asInstanceOf

  // One 16-byte block every element type's empty view points into: its pointer is never read.
  private val emptyBacking = new Array[Long](2)

  /** The element types bytes C hands over can be read as: `Short`, `Int`, `Long`, `Float` and
    * `Double`, each valid for any bits. A pointer, a `Boolean` or a struct read from such bytes
    * could hold a value no such type has.
    */
  @implicitNotFound("A Slice reads as a span of Short, Int, Long, Float or Double elements, whose every bit pattern is a value")
  sealed trait Scalar[A]

  object Scalar:
    given short: Scalar[Short] = new Scalar[Short] {}
    given int: Scalar[Int] = new Scalar[Int] {}
    given long: Scalar[Long] = new Scalar[Long] {}
    given float: Scalar[Float] = new Scalar[Float] {}
    given double: Scalar[Double] = new Scalar[Double] {}

  // A span of `length` elements at `ptr` with permission `P`, for a Slice's `span`, which keeps the view's permission.
  private[boilerplate] def view[A, P <: Read](ptr: Ptr[A], length: Int): Span[A, P] = new Span[A, P](ptr, length)

  private def whole[A](array: Array[A], length: Int): Span[A, Write] =
    if length == 0 then empty[A] else new Span[A, Write](array.atUnsafe(0), length)

  private def pointer[A](ptr: Ptr[A] | Null, length: Int): Span[A, Write] =
    Check(length >= 0, "span bounds")
    if length == 0 then empty[A]
    else ptr.fold(throw new IllegalArgumentException("null pointer with a nonzero length"))(p => new Span[A, Write](p, length)) // scalafix:ok DisableSyntax.throw

  // Element offsets are Long below: Scala Native multiplies an Int offset by the element size in Int,
  // which wraps past Int.MaxValue / sizeOf[A] elements after the bounds check has passed.
  extension [A, P <: Read](s: Span[A, P]^)
    /** A view of the first `n` elements, with the same permission. Requires `0 <= n <= length`. */
    def take(n: Int): Span[A, P]^{s} =
      Check(0 <= n && n <= s.length, "take bounds")
      new Span[A, P](s.unsafePtr, n)

    /** A view past the first `n` elements, with the same permission. Requires `0 <= n <= length`. */
    def drop(n: Int)(using Tag[A]): Span[A, P]^{s} =
      Check(0 <= n && n <= s.length, "drop bounds")
      new Span[A, P](s.unsafePtr + n.toLong, s.length - n)

    /** A view of the elements `[from, until)`, with the same permission. Requires
      * `0 <= from <= until <= length`.
      */
    def slice(from: Int, until: Int)(using Tag[A]): Span[A, P]^{s} =
      Check(0 <= from && from <= until && until <= s.length, "slice bounds")
      new Span[A, P](s.unsafePtr + from.toLong, until - from)

    /** The same memory as bytes, with the same permission: an embedding or a built vector handed to
      * C as a blob. Requires the elements to span at most `Int.MaxValue` bytes, the most one view
      * spans.
      */
    def bytes(using tag: Tag[A]): Slice[P]^{s} =
      val n = s.length.toLong * tag.size
      Check(n <= Int.MaxValue, "span past Int.MaxValue bytes")
      Slice.view[P](s.unsafePtr.asInstanceOf[Ptr[Byte]], n.toInt) // scalafix:ok DisableSyntax.asInstanceOf
  end extension

  extension [A](s: Span[A, Read]^)
    /** The element at `i`. Requires `0 <= i < length`. */
    inline def apply(i: Int)(using inline tag: Tag[A]): A =
      Check(0 <= i && i < s.length, "index out of range")
      s.unsafePtr(i.toLong)

    /** Copies the viewed elements out to a fresh array. */
    def toArray(using ClassTag[A], Tag[A]): Array[A] =
      val out = new Array[A](s.length)
      if s.length > 0 then
        val _ = string.memcpy(out.atUnsafe(0).asInstanceOf[Ptr[Byte]], s.unsafePtr.asInstanceOf[Ptr[Byte]], bytes(s.length)) // scalafix:ok DisableSyntax.asInstanceOf
      out

    /** Copies `min(length, dst.length)` elements into `dst`, returning the number copied. The two
      * views may overlap.
      */
    def copyInto(dst: Span[A, Write]^)(using Tag[A]): Int =
      val n = math.min(s.length, dst.length)
      if n > 0 then
        val _ = string.memmove(dst.unsafePtr.asInstanceOf[Ptr[Byte]], s.unsafePtr.asInstanceOf[Ptr[Byte]], bytes(n)) // scalafix:ok DisableSyntax.asInstanceOf
      n
  end extension

  extension [A](s: Span[A, Write]^)
    /** Writes `value` as the element at `i`, enabling `s(i) = value`. Requires `0 <= i < length`. */
    inline def update(i: Int, value: A)(using inline tag: Tag[A]): Unit =
      Check(0 <= i && i < s.length, "index out of range")
      s.unsafePtr(i.toLong) = value

  private def bytes[A](n: Int)(using Tag[A]) = (n.toLong * sizeOf[A].toLong).toUSize
end Span
