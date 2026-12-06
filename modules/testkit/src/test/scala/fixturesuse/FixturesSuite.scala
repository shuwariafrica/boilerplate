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
package fixturesuse

import munit.FunSuite

import boilerplate.testkit.fixtures.*

class FixturesSuite extends FunSuite:

  test("X.ofUnsafe constructs on a companion with no throwing member"):
    assertEquals(Port.ofUnsafe(8080), Port(8080))

  test("X.ofUnsafe throws the companion's typed refusal"):
    assertEquals(intercept[PortError](Port.ofUnsafe(0)), PortError.Range)

  test("X.ofUnsafe eta-expands, as a generator maps"):
    assertEquals(List(1, 2).map(Port.ofUnsafe), List(Port(1), Port(2)))

  test("X.parseUnsafe normalises through parse, and throws the refusal"):
    assertEquals(Hostname.parseUnsafe("Example.COM"), Hostname("example.com"))
    assertEquals(intercept[HostError](Hostname.parseUnsafe("")), HostError.Empty)

  test("an opted-in companion's own ofUnsafe answers"):
    assertEquals(Label.ofUnsafe(" Edge-1 "), Label("edge-1"))

  test("a companion's own member is found before the door"):
    // The door would return a Probe, so this does not compile if the extension answered.
    val answered: String = Probe.ofUnsafe(1)
    assertEquals(answered, "member")

end FixturesSuite
