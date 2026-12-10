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

import java.util.concurrent.atomic.AtomicInteger

import scala.concurrent.duration.*

import cats.effect.IO
import cats.effect.std.unsafe.BoundedQueue

// Offers from Java threads of a library's own.
class InboxThreadSuite extends ForeignThreadRows:
  protected def foreign(f: Int => Unit): Unit =
    val threads = (0 until Threads).map { t =>
      val thread = new Thread(() => (t * Per until (t + 1) * Per).foreach(f))
      thread.start()
      thread
    }
    threads.foreach(_.join())

  protected def pause(): Unit = Thread.`yield`()

  // The inbox's state and queue are private and an offer runs between its count and its put in nanoseconds, so a
  // stand-in for one stopped there reaches them by reflection; the rule it pins is shared code.
  private def field[T](inbox: Inbox[Int], c: Class[T]): T =
    val f = classOf[Inbox[?]].getDeclaredFields.toList.find(f => c.isAssignableFrom(f.getType)).get
    f.setAccessible(true)
    c.cast(f.get(inbox))

  test("the release waits for an offer under way, and hands its value to the leftover handler"):
    for
      handed <- IO.ref(List.empty[Int])
      _ <- Inbox
             .bounded[Int](16, v => handed.update(v :: _))
             .use { inbox =>
               val state = field(inbox, classOf[AtomicInteger])
               val queue = field(inbox, classOf[BoundedQueue[IO, Int]])
               IO(state.incrementAndGet()) *> (IO.sleep(200.millis) *> IO(queue.unsafeTryOffer(7)) *> IO(
                 state.decrementAndGet()
               )).start.void
             }
             .absolve
      got <- handed.get
    yield assertEquals(got, List(7))
end InboxThreadSuite
