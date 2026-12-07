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

import scala.concurrent.duration.Duration

// A process of its own, with a heap cap sized to these rows: a registry at Capacity holds more than the
// other test binaries' cap. Every entry is one value, so the memory a row holds is the registry's own, and
// its tokens, an opaque Long, fill a primitive long array.
class CallbackCapacitySuite extends munit.FunSuite:
  // A row proves the bound, not the fill's speed, which varies by runner; the CI job's timeout is the backstop.
  override def munitTimeout: Duration = Duration.Inf

  private val value = new Object

  test("Confined holds Capacity live entries and refuses the next with callback registry full"):
    val registry = Callbacks.Confined[Object]()
    val tokens = Array.fill(Callbacks.Capacity)(registry.store(value))
    assert(tokens.forall(t => registry.fold(t)(false)(_ eq value)), "an entry below Capacity was not live")
    assertEquals(intercept[IllegalArgumentException](registry.store(value)).getMessage, "callback registry full")
    assertEquals(tokens.count(registry.release), Callbacks.Capacity)

  test("Shared holds Capacity live entries and refuses the next with callback registry full"):
    val registry = Callbacks.Shared[Object]()
    val tokens = Array.fill(Callbacks.Capacity)(registry.store(value))
    assert(tokens.forall(t => registry.fold(t)(false)(_ eq value)), "an entry below Capacity was not live")
    assertEquals(intercept[IllegalArgumentException](registry.store(value)).getMessage, "callback registry full")
    assertEquals(tokens.count(registry.release), Callbacks.Capacity)
end CallbackCapacitySuite
