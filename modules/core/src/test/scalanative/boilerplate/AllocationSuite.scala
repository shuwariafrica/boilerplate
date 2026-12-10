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

import java.util.concurrent.atomic.AtomicReference

import scala.scalanative.unsafe.*

import boilerplate.NativeBuffer.Fit

@extern object GcCounter:
  @name("boilerplate_test_gc_total_bytes")
  def total(): CLongLong = extern

// Counted on Boehm, the one collector that reports what it allocates; run with the collector set to Boehm.
class AllocationSuite extends munit.FunSuite:
  // Where a measured step puts what it builds, so the optimiser cannot drop the allocation it measures.
  private val held = new AtomicReference[AnyRef]("")

  // Bytes allocated a run of `step`, over `runs` runs after as many to warm.
  private def perRun(runs: Int)(step: Int => Long): Double =
    assume(GcCounter.total() >= 0, "Boehm is not the collector linked")
    val warm = CostPaths.repeat(runs)(step)
    val before = GcCounter.total()
    val sink = CostPaths.repeat(runs)(step)
    (GcCounter.total() - before + ((warm + sink) & 0L)).toDouble / runs

  test("a parse allocates nothing a record, its own objects amortised over the frame"):
    val perRecord = perRun(5000)(_ => CostPaths.read(CostPaths.frame)) / CostPaths.Records
    assert(perRecord < 0.5, f"$perRecord%.2f bytes a record")

  test("a readiness mask to a set, tested, added to and back to a mask allocates nothing"):
    val perEvent = perRun(1000000)(CostPaths.readiness)
    assert(perEvent < 0.01, f"$perEvent%.4f bytes an event")

  test("CText.of allocates only its array and its Right"):
    val path = "/var/lib/service/data/main.db"
    val text = perRun(100000) { _ =>
      held.set(CText.of(path))
      1L
    }
    val own = perRun(100000) { i =>
      val a = new Array[Byte](path.length + 1)
      a(0) = i.toByte
      held.set(Right(a))
      1L
    }
    assert(text <= own + 0.5, f"CText.of: $text%.1f bytes a call; its array and Right alone: $own%.1f")

  test("fit on a grown buffer allocates nothing of its own a call, given an attempt made once"):
    val b = NativeBuffer.allocate(64, 16)
    try
      val attempt: Slice[Write] => Fit = v =>
        val n = NativeBufferStub.piece(1234, v.unsafePtr, v.length)
        if n < 0 then Fit.need(-n) else Fit.done(n)
      val perCall = perRun(100000)(_ => b.fit(attempt).toLong)
      assert(perCall < 1.0, f"$perCall%.2f bytes a call")
    finally b.free()

  test("a 4 KiB frame built into the caller's array allocates under 1 KiB, where a presized build allocates its 4,096 bytes"):
    val into = perRun(10000)(CostPaths.frameInto)
    val presized = perRun(10000)(CostPaths.framePresized)
    assert(into < 1024 && presized >= 4096, f"into $into%.1f bytes a frame; presized $presized%.1f")

  test("a 64 KiB Bytes' view allocates no copy of it, where toArray copies it"):
    val big = Bytes.fill(65536)(v => v(0) = 1)
    val view = perRun(1000)(_ => big.toSlice.length.toLong)
    val copy = perRun(1000)(_ => big.toArray.length.toLong)
    assert(view < 1024 && copy >= 65536, f"toSlice $view%.1f bytes a call; toArray $copy%.1f")

  test("comparing two equal 32-byte values allocates nothing"):
    val x = Bytes(Array.tabulate[Byte](32)(_.toByte))
    val y = Bytes(Array.tabulate[Byte](32)(_.toByte))
    val compare = perRun(100000)(_ => if x == y then 1L else 0L)
    assert(compare < 1.0, f"$compare%.2f bytes a comparison")
end AllocationSuite
