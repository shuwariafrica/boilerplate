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
package consumer

import munit.FunSuite

import boilerplate.ValueCodec
import boilerplate.testkit.fixtures.*

// The doors and the component codec from a package outside `boilerplate`, against its jar: each
// door and the codec's given expand here from TASTy, so a silence or an accessor that cannot reach
// a consumer's code fails this compile.
class OutsideSuite extends FunSuite:

  test("of normalises and refuses through the companion's validate"):
    assertEquals(Label.of(" Edge-1 ").map(_.value), Right("edge-1"))
    assertEquals(Port.of(0), Left(PortError.Range))

  test("parse normalises and refuses through the companion's validate"):
    assertEquals(Hostname.parse("Example.COM").map(Hostname.value), Right("example.com"))
    assertEquals(Hostname.parse(""), Left(HostError.Empty))

  test("the component codec's given expands here and decodes through of"):
    val codec = summon[ValueCodec[Port]]
    assertEquals(codec.decode("80").map(_.value), Right(80))
    assertEquals(codec.decode("0"), Left(PortError.Range))
    assert(codec.decode("x").isLeft)
    assertEquals(codec.encode(Port(443)), "443")

  test("an opted-in companion's own ofUnsafe answers and throws its typed refusal"):
    assertEquals(Label.ofUnsafe("A").value, "a")
    assertEquals(intercept[LabelError](Label.ofUnsafe("")), LabelError.Empty)
    assertEquals(Token.parseUnsafe("ab_c").value, "ab_c")
    assertEquals(intercept[TokenError](Token.parseUnsafe("a b")), TokenError.Form)

  test("the test door from the testkit's jar constructs and throws the companion's refusal"):
    assertEquals(Port.ofUnsafe(80).value, 80)
    assertEquals(intercept[PortError](Port.ofUnsafe(0)), PortError.Range)

end OutsideSuite
