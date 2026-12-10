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

import scala.annotation.tailrec
import scala.language.experimental.captureChecking
import scala.util.hashing.MurmurHash3

import boilerplate.codec.Hex

/** An owned, immutable run of bytes that is a value: equal and hashed by its contents, ordered byte
  * by byte as unsigned numbers, and printed in hex - for bytes a program keeps past any borrow,
  * such as a payload, a column's value or a key. Where [[Slice]] borrows memory someone else keeps
  * alive, and [[Secret]] owns bytes it must erase and never compares or prints in the clear, a
  * `Bytes` owns bytes that are data.
  *
  * Construct with `Bytes(source)`, a copy, or [[Bytes$.fill fill]], which writes the bytes in
  * place; read through `toSlice`, a view of the bytes themselves. A value does not change while
  * nothing that runs after `fill` writes through `fill`'s view, and C writes nothing through
  * `toSlice`'s pointer. Capture checking, where the caller opts in, refuses the view stored from
  * `init` in a field typed for a view; held by a closure, an effect value or a Java container, or
  * widened to `Any`, it is not refused.
  */
final class Bytes private (private val array: Array[Byte]) derives CanEqual:
  override def equals(that: Any): Boolean = that match
    case other: Bytes => (this eq other) || java.util.Arrays.equals(array, other.array)
    case _            => false

  override def hashCode: Int = MurmurHash3.bytesHash(array)

  // A value prints in full up to 32 bytes; past that, its first 32 and its length, so a line stays a line.
  override def toString: String =
    if array.length <= Bytes.Shown then s"Bytes(${Hex.encode(array)})"
    else s"Bytes(${Hex.encode(Slice.of(array, 0, Bytes.Shown))}..., ${array.length} bytes)"
end Bytes

object Bytes:
  private val Shown = 32

  val empty: Bytes = new Bytes(new Array[Byte](0))

  /** A copy of the bytes `source` views. */
  def apply(source: Slice[Read]^): Bytes = fill(source.length) { destination =>
    val _ = source.copyInto(destination)
  }

  /** A copy of `source`'s bytes. */
  def apply(source: Array[Byte]): Bytes = apply(Slice.of(source))

  /** `size` bytes, written in place by `init` through a view valid for that call alone: no copy is
    * made.
    */
  // Not `inline`: inlining substitutes `init` at the call site, where the capture constraint is not enforced.
  def fill(size: Int)(init: Slice[Write]^ => Unit): Bytes =
    Check(size >= 0, "Bytes size")
    val array = new Array[Byte](size)
    init(Slice.of(array))
    new Bytes(array)

  // The array itself, for a conversion that hands it on to a holder that never writes it either.
  private[boilerplate] def unsafeArray(b: Bytes): Array[Byte] = b.array

  extension (b: Bytes)
    def length: Int = b.array.length

    def isEmpty: Boolean = b.array.length == 0

    /** The byte at `i`. Requires `0 <= i < length`. */
    def apply(i: Int): Byte =
      Check(i >= 0 && i < b.array.length, "index out of bounds")
      b.array(i)

    /** A read view of the bytes themselves, no copy made, holding as long as it is kept. */
    def toSlice: Slice[Read] = Slice.of(b.array)

    /** A copy of the bytes. */
    def toArray: Array[Byte] = b.array.clone()
  end extension

  /** Byte by byte as unsigned numbers, a shorter run before every longer one it begins. */
  given ordering: Ordering[Bytes] = (x, y) =>
    @tailrec def go(i: Int): Int =
      if i == x.array.length || i == y.array.length then Integer.compare(x.array.length, y.array.length)
      else
        val c = Integer.compare(x.array(i) & 0xff, y.array(i) & 0xff)
        if c != 0 then c else go(i + 1)
    go(0)
end Bytes
