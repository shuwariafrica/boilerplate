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
package boilerplate.effect

import scala.concurrent.duration.*

import cats.effect.IO
import cats.syntax.all.*
import munit.CatsEffectSuite

class InboxSuite extends CatsEffectSuite:
  test("a capacity outside 2 to 65,533 raises"):
    List(1, 65534).foreach { c =>
      assertEquals(intercept[IllegalArgumentException](Inbox.bounded[Int](c)).getMessage, "capacity must be 2 to 65,533")
    }

  test("bounded at 2: of 5 offers with nothing taking, 2 taken in"):
    Inbox
      .bounded[Int](2)
      .use(i => IO((0 until 5).map(i.offer)))
      .absolve
      .map(r => assertEquals(r.toList, List(true, true, false, false, false)))

  test("a fiber waiting takes each value offered, in order"):
    Inbox
      .bounded[Int](8)
      .use(i =>
        i.take
          .replicateA(3)
          .start
          .flatMap(f =>
            IO.sleep(10.millis) *> IO((1 to 3).foreach { v =>
              val _ = i.offer(v)
            }) *> f.joinWithNever
          )
      )
      .absolve
      .map(got => assertEquals(got, List(1, 2, 3)))

  test("after release, an offer is refused"):
    Inbox.bounded[Int](8).use(IO.pure).absolve.map(kept => assertEquals(kept.offer(1), false))

  test("values still in the inbox at release reach its leftover handler, each once, in order"):
    for
      handed <- IO.ref(List.empty[Int])
      _ <- Inbox
             .bounded[Int](16, v => handed.update(v :: _))
             .use(i =>
               IO((0 until 10).foreach { v =>
                 val _ = i.offer(v)
               })
             )
             .absolve
      got <- handed.get
    yield assertEquals(got.reverse, (0 until 10).toList)

  test("a leftover handler that raises does not stop the drain: every later value is still handed over"):
    for
      handed <- IO.ref(List.empty[Int])
      leftover = (v: Int) => if v == 0 then IO.raiseError(new IllegalStateException("leftover")) else handed.update(v :: _)
      _ <- Inbox
             .bounded[Int](16, leftover)
             .use(i =>
               IO((0 until 4).foreach { v =>
                 val _ = i.offer(v)
               })
             )
             .absolve
      got <- handed.get
    yield assertEquals(got.reverse, List(1, 2, 3))
end InboxSuite
