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

import scala.language.experimental.captureChecking

import cats.effect.IO
import cats.effect.kernel.Resource

import boilerplate.NativeBuffer
import boilerplate.Secret
import boilerplate.Slice
import boilerplate.StopFlag
import boilerplate.Write

// Not in the shared sources: Native's NativeBuffer.scoped and StopFlag.scoped are other top-level `scoped`s
// in this package, and the compiler admits same-named top-level definitions only from one file (E161).
extension (secret: Secret.type)
  /** A resource filling a secret of `size` bytes through `init` and destroying it on release - on
    * success, typed error, and cancellation alike.
    */
  def scoped(size: Int)(init: Slice[Write]^ => Unit): EffResource[Nothing, Secret] =
    Resource.make(IO(Secret.fill(size)(init)))(s => IO(s.destroy()))

extension (buffer: NativeBuffer.type)
  /** A resource holding a [[boilerplate.NativeBuffer NativeBuffer]] of `length` bytes aligned to
    * `alignment`, freed on release - on success, typed error, and cancellation alike. It yields the
    * buffer, not a view: work through `use` or `span` inside it.
    */
  def scoped(length: Int, alignment: Int): EffResource[Nothing, NativeBuffer] =
    Resource.make(IO(NativeBuffer.allocate(length, alignment)))(b => IO(b.free()))

extension (flag: StopFlag.type)
  /** A resource holding a [[boilerplate.StopFlag StopFlag]], freed on release - on success, typed
    * error, and cancellation alike. Acquire it before the C context that polls it, so the context
    * is released first.
    */
  def scoped: EffResource[Nothing, StopFlag] = Resource.make(IO(StopFlag()))(f => IO(f.free()))
