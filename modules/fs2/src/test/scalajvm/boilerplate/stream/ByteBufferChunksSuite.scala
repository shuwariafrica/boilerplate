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

import java.nio.ByteBuffer

import fs2.Chunk
import munit.FunSuite

class ByteBufferChunksSuite extends FunSuite:

  test("toSlice of a heap ByteBuffer's chunk views the buffer's array"):
    val a = Array[Byte](1, 2, 3, 4)
    val v = Chunk.byteBuffer(ByteBuffer.wrap(a)).toSlice
    a(0) = 9
    assertEquals(v(0), 9.toByte)

  test("toSlice of a direct ByteBuffer's chunk is a copy of its bytes"):
    val d = ByteBuffer.allocateDirect(4)
    val _ = d.put(Array[Byte](1, 2, 3, 4)).flip()
    val v = Chunk.byteBuffer(d).toSlice
    val _ = d.put(0, 9.toByte)
    assertEquals(v.toArray.toList, List[Byte](1, 2, 3, 4))
end ByteBufferChunksSuite
