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
import scala.scalanative.libc.stdlib
import scala.scalanative.libc.string
import scala.scalanative.meta.LinktimeInfo
import scala.scalanative.unsafe.*
import scala.scalanative.unsigned.*

import fs2.Chunk
import munit.FunSuite

import boilerplate.Bytes
import boilerplate.Slice
import boilerplate.nullable.*

// Boehm's count of bytes allocated since the process started; linked only where Boehm is the collector.
@extern
object Boehm:
  def GC_get_total_bytes(): CSize = extern

class CMemoryChunksSuite extends FunSuite:
  // 64 KiB in 16 arrays of 4 KiB, the i-th array's bytes all i.
  private val composite = (0 until 16).map(i => Chunk.array(Array.fill[Byte](4096)(i.toByte))).reduce(_ ++ _)

  // Bytes allocated a call of `f`, over `times` calls after 100 to warm.
  private def bytesPer(times: Int)(f: () => Int): Double =
    @tailrec def go(i: Int, sum: Long): Long = if i == 0 then sum else go(i - 1, sum + f())
    val warm = go(100, 0L)
    val before = Boehm.GC_get_total_bytes().toLong
    val sum = go(times, 0L)
    (Boehm.GC_get_total_bytes().toLong - before + ((warm + sum) & 0L)).toDouble / times

  test("copyInto of a chunk of 16 arrays copies its 64 KiB into C memory, in order"):
    val c = stdlib.malloc(65536.toUSize).unsafe("malloc returned null")
    try
      assertEquals(composite.copyInto(Slice.writable(c, 65536)), 65536)
      (0 until 16).foreach(i => assertEquals((c(i * 4096), c(i * 4096 + 4095)), (i.toByte, i.toByte), s"array $i"))
    finally stdlib.free(c)

  test("copyInto of a chunk of 16 arrays allocates no copy of its bytes, where toSlice then copyInto copies them all"):
    assume(LinktimeInfo.garbageCollector == "boehm", "the cost is counted under Boehm only")
    if LinktimeInfo.gc.isBoehm then
      val c = stdlib.malloc(65536.toUSize).unsafe("malloc returned null")
      try
        val dst = Slice.writable(c, 65536)
        val ours = bytesPer(1000)(() => composite.copyInto(dst))
        val earlier = bytesPer(1000)(() => composite.toSlice.copyInto(dst))
        assert(ours < 4096 && earlier >= 65536, f"copyInto $ours%.1f bytes a copy; toSlice then copyInto $earlier%.1f")
      finally stdlib.free(c)

  test("toChunk of a 64 KiB Bytes allocates no copy of it"):
    assume(LinktimeInfo.garbageCollector == "boehm", "the cost is counted under Boehm only")
    if LinktimeInfo.gc.isBoehm then
      val big = Bytes.fill(65536)(v => v(0) = 1)
      val chunk = bytesPer(1000)(() => big.toChunk.size)
      assert(chunk < 1024, f"toChunk $chunk%.1f bytes a call")

  test("toChunk of a view of C memory gives a chunk that outlives the memory"):
    val p = stdlib.malloc(16.toUSize).unsafe("malloc returned null")
    val _ = string.memset(p, 0x2a, 16.toUSize)
    val c = Slice.of(p, 16).toChunk
    val _ = string.memset(p, 0, 16.toUSize)
    stdlib.free(p)
    assertEquals(c.toList, List.fill[Byte](16)(0x2a))
end CMemoryChunksSuite
