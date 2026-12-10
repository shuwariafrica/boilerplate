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

import scala.scalajs.js.timers.setTimeout

import cats.effect.IO
import cats.syntax.all.*
import munit.CatsEffectSuite

// Node has one thread: values arrive from timer callbacks, outside any fiber.
class InboxTimerSuite extends CatsEffectSuite:
  test("values offered from 500 timer callbacks reach a fiber waiting, each once, in order"):
    Inbox
      .bounded[Int](64)
      .use { inbox =>
        IO((0 until 500).foreach(v => setTimeout(1.0)(while !inbox.offer(v) do ()))) *> inbox.take.replicateA(500) // scalafix:ok DisableSyntax.while
      }
      .absolve
      .map(got => assertEquals(got, (0 until 500).toList))
