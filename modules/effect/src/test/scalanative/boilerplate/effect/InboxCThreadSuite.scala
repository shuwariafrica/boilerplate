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

import java.util.concurrent.atomic.AtomicReference

import scala.scalanative.unsafe.*

// A C library's own threads (resources/scala-native/handoff_threads.c), each calling back into Scala `per` times.
@extern
object HandoffThreads:
  @blocking def handoff_run(callback: CFuncPtr2[CInt, CLongLong, Unit], threads: CInt, per: CInt): CInt = extern

// What C's threads call reaches the suite through a global, since a C function pointer captures nothing.
object Handoff:
  val target = new AtomicReference[Int => Unit](_ => ())
  val callback: CFuncPtr2[CInt, CLongLong, Unit] = CFuncPtr2.fromScalaFunction((v: CInt, _: CLongLong) => target.get().apply(v))

// Offers from threads C created, which Scala Native attaches as each first calls back.
class InboxCThreadSuite extends ForeignThreadRows:
  protected def foreign(f: Int => Unit): Unit =
    Handoff.target.set(f)
    val code = HandoffThreads.handoff_run(Handoff.callback, Threads, Per)
    assertEquals(code, 0, "handoff_run could not start its threads")

  protected def pause(): Unit = Thread.`yield`()
