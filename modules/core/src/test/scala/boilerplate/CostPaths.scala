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

// The per-record and per-event paths whose allocation the platforms' cost suites count: a frame of 1,000 records of
// a byte and big-endian Short, Int and Long, read and built; a poll's readiness mask turned into a set and back; and a
// 4 KiB frame built into an array the caller holds, beside a presized build of it.
object CostPaths:
  val Records = 1000

  val frame: Slice[Read] = Slice.of(Array.tabulate[Byte](Records * 15)(i => (i * 31 + 7).toByte))

  // Loops rather than a fold, whose accumulator a generic function boxes at every step.
  def read(s: Slice[Read]): Long =
    Reader
      .parse(s) { r =>
        @tailrec def go(n: Int, acc: Long): Long =
          if n == Records then acc else go(n + 1, acc + r.u8() + r.readBE[Short]() + r.readBE[Int]() + r.readBE[Long]())
        go(0, 0L)
      }
      .getOrElse(-1L)

  // `runs` calls of `step`, summed so no call is dead.
  def repeat(runs: Int)(step: Int => Long): Long =
    @tailrec def go(i: Int, sink: Long): Long = if i == runs then sink else go(i + 1, sink + step(i))
    go(0, 0L)

  def readiness(i: Int): Long =
    val s = EnumSet[EnumSetSuite.Readiness]((i & 15).toLong)
    if s.contains(EnumSetSuite.Readiness.Readable) then (s + EnumSetSuite.Readiness.Writable).mask else s.mask

  private val payload: Slice[Read] = Slice.of(Array.tabulate[Byte](4096)(i => (i * 31).toByte))
  private val held = new Array[Byte](8192)
  private val framing: Writer => Unit = w => w.bytes(payload)

  def frameInto(i: Int): Long = Writer.into(held)(framing).fold(_ => -1L, _.length.toLong + (i & 0))

  def framePresized(i: Int): Long = Writer.build(4096)(framing).fold(_ => -1L, _.length.toLong + (i & 0))
end CostPaths
