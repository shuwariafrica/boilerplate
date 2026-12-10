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

import java.lang.management.ManagementFactory

class AllocationSuite extends munit.FunSuite:
  private val threads = ManagementFactory.getThreadMXBean.asInstanceOf[com.sun.management.ThreadMXBean] // scalafix:ok DisableSyntax.asInstanceOf

  // Bytes this thread allocates a run of `step`, over `runs` runs after as many to warm the compiled path.
  private def perRun(runs: Int)(step: Int => Long): Double =
    val id = Thread.currentThread().threadId()
    val warm = CostPaths.repeat(runs)(step)
    val before = threads.getThreadAllocatedBytes(id)
    val sink = CostPaths.repeat(runs)(step)
    val bytes = threads.getThreadAllocatedBytes(id) - before
    (bytes + ((warm + sink) & 0L)).toDouble / runs

  test("a parse allocates nothing a record, its own objects amortised over the frame"):
    val perRecord = perRun(20000)(_ => CostPaths.read(CostPaths.frame)) / CostPaths.Records
    assert(perRecord < 0.5, f"$perRecord%.2f bytes a record")

  test("a readiness mask to a set, tested, added to and back to a mask allocates nothing"):
    val perEvent = perRun(1000000)(CostPaths.readiness)
    assert(perEvent < 0.01, f"$perEvent%.4f bytes an event")

  test("a 4 KiB frame built into the caller's array allocates under 1 KiB, where a presized build allocates its 4,096 bytes"):
    val into = perRun(20000)(CostPaths.frameInto)
    val presized = perRun(20000)(CostPaths.framePresized)
    assert(into < 1024 && presized >= 4096, f"into $into%.1f bytes a frame; presized $presized%.1f")
end AllocationSuite
