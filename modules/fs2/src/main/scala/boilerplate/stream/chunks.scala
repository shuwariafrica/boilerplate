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

import scala.language.experimental.captureChecking

import fs2.Chunk

import boilerplate.Read
import boilerplate.Slice

extension (chunk: Chunk[Byte])
  /** The chunk's bytes as a read view: the chunk's own array where its bytes are one array, else a
    * copy of them. fs2 treats a chunk's array as immutable, so the view does not write it. A view
    * of an array keeps the array reachable while the view is: hold the view for as long as C reads
    * its address.
    */
  def toSlice: Slice[Read] =
    val a = chunk.toArraySlice[Byte]
    Slice.of(a.values, a.offset, a.length)

extension (bytes: Slice[Read]^)
  /** A chunk of a copy of the viewed bytes, since a view may be memory C lends for one call, or
    * memory its owner writes again.
    */
  def toChunk: Chunk[Byte] = Chunk.array(bytes.toArray)
