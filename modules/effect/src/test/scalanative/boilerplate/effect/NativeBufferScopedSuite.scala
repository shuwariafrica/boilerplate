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

import cats.effect.IO
import munit.CatsEffectSuite

import boilerplate.NativeBuffer

class NativeBufferScopedSuite extends CatsEffectSuite:
  test("a scoped buffer is usable inside the resource and freed on release"):
    for
      escaped <- NativeBuffer.scoped(64, 16).absolve.use(b => IO(b.use(_.writeBE[Int](0, 7))).as(b))
      raised <- IO(escaped.use(_.length)).attempt
    yield assertEquals(raised.left.map(_.getMessage), Left("native buffer already freed"))

  test("a scoped buffer is freed when the use fails"):
    for
      held <- IO.ref(Option.empty[NativeBuffer])
      _ <- NativeBuffer
             .scoped(64, 16)
             .absolve
             .use(b => held.set(Some(b)) *> IO.raiseError[Unit](new IllegalStateException("use failed")))
             .attempt
      b <- held.get
      raised <- IO(b.foreach(_.use(_.length))).attempt
    yield assertEquals(raised.left.map(_.getMessage), Left("native buffer already freed"))
end NativeBufferScopedSuite
