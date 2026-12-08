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

import scala.scalanative.libc.stdlib
import scala.scalanative.libc.string
import scala.scalanative.unsigned.*

import munit.FunSuite

import boilerplate.Slice
import boilerplate.nullable.*

class CMemoryChunksSuite extends FunSuite:

  test("toChunk of a view of C memory gives a chunk that outlives the memory"):
    val p = stdlib.malloc(16.toUSize).unsafe("malloc returned null")
    val _ = string.memset(p, 0x2a, 16.toUSize)
    val c = Slice.of(p, 16).toChunk
    val _ = string.memset(p, 0, 16.toUSize)
    stdlib.free(p)
    assertEquals(c.toList, List.fill[Byte](16)(0x2a))
