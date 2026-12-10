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

import java.util.concurrent.ConcurrentLinkedQueue
import java.util.concurrent.atomic.AtomicLong

import scala.concurrent.duration.*
import scala.jdk.CollectionConverters.*

import cats.effect.IO
import cats.syntax.all.*
import munit.CatsEffectSuite

// Offers into an inbox from threads the effect does not own, on the platforms that have them. `foreign(f)` calls f(v)
// for every v below `Total` on `Threads` such threads, thread t taking t * `Per` until (t + 1) * `Per` in order, and
// returns once all have run.
abstract class ForeignThreadRows extends CatsEffectSuite:
  protected val Threads = 4
  protected val Per = 2000
  protected val Total: Int = Threads * Per

  protected def foreign(f: Int => Unit): Unit

  // What a foreign thread does between an offer refused and its retry: Thread.yield, which Scala.js has no form of.
  protected def pause(): Unit

  override val munitIOTimeout: Duration = 5.minutes

  test("bounded at 1,000 with nothing taking: of 8,000 offers from foreign threads, 1,000 taken in, the rest refused"):
    Inbox
      .bounded[Int](1000)
      .use { inbox =>
        IO.blocking {
          val taken = new AtomicLong
          val refused = new AtomicLong
          foreign { v =>
            val _ = if inbox.offer(v) then taken.incrementAndGet() else refused.incrementAndGet()
          }
          (taken.get, refused.get)
        }
      }
      .absolve
      .map(r => assertEquals(r, (1000L, Total - 1000L)))

  test("a fiber taking while foreign threads retry what is refused: every value arrives once, each thread's in order"):
    Inbox
      .bounded[Int](64)
      .use { inbox =>
        inbox.take.replicateA(Total).start.flatMap { taker =>
          IO.blocking(foreign(v => while !inbox.offer(v) do pause())) *> taker.joinWithNever // scalafix:ok DisableSyntax.while
        }
      }
      .absolve
      .map { received =>
        assertEquals(received.sorted, (0 until Total).toList)
        (0 until Threads).foreach(t => assertEquals(received.filter(_ / Per == t), (t * Per until (t + 1) * Per).toList))
      }

  test("after release, every one of 8,000 offers from foreign threads is refused"):
    Inbox.bounded[Int](1000).use(IO.pure).absolve.flatMap { kept =>
      IO.blocking {
        val answers = new ConcurrentLinkedQueue[Boolean]()
        foreign { v =>
          val _ = answers.add(kept.offer(v))
        }
        assertEquals((answers.size, answers.asScala.count(identity)), (Total, 0))
      }
    }

  test("offers from foreign threads racing the release: every value taken in is taken or handed to the leftover handler"):
    (1 to 20).toList
      .traverse { _ =>
        val taken = new AtomicLong
        val leftover = new AtomicLong
        Inbox
          .bounded[Int](64, _ => IO(leftover.incrementAndGet()).void)
          .use(inbox =>
            IO.blocking(foreign { v =>
              val _ = if inbox.offer(v) then taken.incrementAndGet() else 0L
            }).start <*
              inbox.take.replicateA_(20)
          )
          .absolve
          .flatMap(_.joinWithNever)
          .map(_ => taken.get - 20 - leftover.get)
      }
      .map(unaccounted => assertEquals(unaccounted, List.fill(20)(0L)))
end ForeignThreadRows
