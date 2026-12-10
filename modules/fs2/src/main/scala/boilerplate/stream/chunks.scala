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
package boilerplate.stream

import scala.annotation.tailrec
import scala.language.experimental.captureChecking

import fs2.Chunk

import boilerplate.Bytes
import boilerplate.Read
import boilerplate.Slice
import boilerplate.Write

extension (chunk: Chunk[Byte])
  /** The chunk's bytes as a read view: the chunk's own array where its bytes are one array, else a
    * copy of them. fs2 treats a chunk's array as immutable, so the view does not write it. A view
    * of an array keeps the array reachable while the view is: hold the view for as long as C reads
    * its address.
    */
  def toSlice: Slice[Read] =
    val a = chunk.toArraySlice[Byte]
    Slice.of(a.values, a.offset, a.length)

  /** Copies `min(size, dst.length)` of the chunk's bytes into `dst`, returning the number copied:
    * once, from each array the chunk holds, where [[toSlice]] would first copy a chunk of several
    * arrays into one.
    */
  def copyInto(dst: Slice[Write]^): Int =
    val n = math.min(chunk.size, dst.length)
    copyParts(chunk, dst, 0, n)
    n

  /** A [[boilerplate.Bytes Bytes]] of the chunk's bytes, copied once from each array the chunk
    * holds.
    */
  def toBytes: Bytes = Bytes.fill(chunk.size) { dst =>
    val _ = chunk.copyInto(dst)
  }
end extension

extension (b: Bytes)
  /** A chunk of the bytes themselves, no copy made: fs2 treats a chunk's array as immutable, and a
    * `Bytes` never changes.
    */
  def toChunk: Chunk[Byte] = Chunk.array(Bytes.unsafeArray(b))

// The first `n` bytes of `c` into `dst` from `at`: an array's at once, a composite chunk's part by part, and a chunk of
// another kind byte by byte.
private def copyParts(c: Chunk[Byte], dst: Slice[Write]^, at: Int, n: Int): Unit =
  c match
    case q: Chunk.Queue[Byte] =>
      @tailrec def parts(it: Iterator[Chunk[Byte]], done: Int): Unit =
        if done < n && it.hasNext then
          val part = it.next()
          val k = math.min(part.size, n - done)
          copyParts(part, dst, at + done, k)
          parts(it, done + k)
      parts(q.chunks.iterator, 0)
    case a: Chunk.ArraySlice[Byte] =>
      // fs2 builds some byte chunks over a boxed array (`Chunk.from` of a `List`, a `filter` of a chunk over no array),
      // so the array's class is tested, as `toArraySlice` tests it, before it is viewed as bytes.
      (a.values: Any) match
        case values: Array[Byte] => val _ = Slice.of(values, a.offset, n).copyInto(dst.drop(at))
        case _                   => each(a, dst, at, n)
    case other => each(other, dst, at, n)

// The first `n` bytes of `c` into `dst` from `at`, one at a time.
private def each(c: Chunk[Byte], dst: Slice[Write]^, at: Int, n: Int): Unit =
  @tailrec def bytes(i: Int): Unit =
    if i < n then
      dst(at + i) = c(i)
      bytes(i + 1)
  bytes(0)

extension (bytes: Slice[Read]^)
  /** A chunk of a copy of the viewed bytes, since a view may be memory C lends for one call, or
    * memory its owner writes again.
    */
  def toChunk: Chunk[Byte] = Chunk.array(bytes.toArray)
