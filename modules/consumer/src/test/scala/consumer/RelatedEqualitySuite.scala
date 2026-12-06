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

import consumer.Channels.both
import munit.FunSuite

// The comparisons TypedError.related admits, each compiled in a consumer against boilerplate's
// jar. The negatives are the build's compile fixture (checkCompileFixtures).
class RelatedEqualitySuite extends FunSuite:

  test("P1 a union channel against Right(x)"):
    assert(both(1) == Right(1))
    assert(both(0) != Right(0))

  test("P2 a union channel against Left(refusal) of either root"):
    assert(both(0) == Left(PortError.Range) && both(-1) == Left(HostError.Empty))
    assert(both(0) != Left(HostError.Empty) && both(-1) != Left(PortError.Range))

  test("P3 two values of the composite"):
    val one: PortError | HostError = PortError.Range
    assert(one == (PortError.Range: PortError | HostError))
    assert(!(one == (HostError.Empty: PortError | HostError)))
    assert(one == PortError.Range)

  test("P4 singleton arms on the union channel, in main code"):
    assertEquals(List(0, -1, 1).map(Channels.arm), List("port", "host", "ok"))

  test("P5 two composed channels of one union"):
    assert(both(0) == both(0) && both(1) == both(1))
    assert(both(1) != both(-1) && both(0) != both(-1))

  test("P6 a facet value against refusals of two roots that carry it, and two facet values"):
    val r: Retryable = Retryable.Timeout
    assert(r == Retryable.Timeout && r != Retryable.Throttled)
    assert(r == (Retryable.Timeout: Retryable) && r != (Retryable.Throttled: Retryable))

  test("P7 two abstract error types, and one against a refusal of a root"):
    def g[E1 <: TypedError, E2 <: TypedError](x: E1, y: E2): Boolean = x == y
    def h[E <: TypedError](x: E): Boolean = x == PortError.Range
    assert(g(PortError.Range, PortError.Range) && !g(PortError.Range, HostError.Empty))
    assert(h(PortError.Range) && !h(HostError.Empty))

  test("P8 under an open base, a union of its roots against a member's refusal"):
    val channel: Either[StoreError | QueueError, Int] = Left(QueueError.Full)
    assert(channel == Left(QueueError.Full) && channel != Left(StoreError.Missing))
    assert(Undefined("a") == Undefined("a"))
    assert((StoreError.Busy: StoreError.Transient) == StoreError.Busy)

  test("P9 a collection typed at the base against a list of refusals"):
    val c: List[TypedError] = List(PortError.Range, HostError.Empty)
    assert(c == List(PortError.Range, HostError.Empty))
    assert(c != List(HostError.Empty, PortError.Range))

  test("P10 a case class with no sealed ancestor against its own values, and a singleton arm on a union holding it"):
    def arm(e: NotFound | PortError): Int = e match
      case PortError.Range => 1
      case _               => 0
    assert(NotFound("a") == NotFound("a") && NotFound("a") != NotFound("b"))
    assertEquals(arm(PortError.Range), 1)
    assertEquals(arm(NotFound("a")), 0)

  test("P11 a type bound by a root, and a value of a root and a facet, against that root's refusal"):
    def g[E <: PortError](e: E): Boolean = e == PortError.Range
    val s: StoreError & Retryable = Retryable.Timeout
    assert(g(PortError.Range))
    assert(s == Retryable.Timeout && s != StoreError.Missing)

  test("P12 an object extending a case class against the case class's value"):
    assert(Lost == NotFound("lost") && Lost != NotFound("found"))

  test("a refusal compares within its root, on a channel"):
    assert(Label.of("") == Left(LabelError.Empty) && Label.of("a b") == Left(LabelError.At(1)))

  test("standard shapes holding refusals compare as before"):
    val one: PortError | HostError = PortError.Range
    assert(Option(one) == Some(PortError.Range))
    assert(!(Left(one) == Right(1)))

end RelatedEqualitySuite
