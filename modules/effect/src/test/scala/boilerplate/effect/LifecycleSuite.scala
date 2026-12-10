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

import scala.concurrent.ExecutionContext
import scala.concurrent.duration.*
import scala.jdk.CollectionConverters.*

import cats.effect.IO
import cats.effect.kernel.Outcome
import cats.effect.kernel.Ref
import cats.effect.kernel.Resource
import cats.effect.testkit.TestControl
import cats.syntax.all.*
import munit.CatsEffectSuite

import boilerplate.effect.Pool.*

final class Item(val id: Int)

// A connection whose health probe sends a request and reads its reply.
final class Wire(val id: Int, val sent: Ref[IO, Int], val answered: Ref[IO, Int])

// The pool's lifecycle under cancellation, raising finalisers and real threads: the fresh-context reads' checks
// (reads r1 and r2).
class LifecycleSuite extends CatsEffectSuite:
  override def munitIOTimeout: Duration = 5.minutes

  final private class Counts(built: Ref[IO, Int], gone: Ref[IO, Int]):
    def make(finaliser: Int => IO[Unit]): EffResource[ConnError, Item] =
      Resource.make(built.updateAndGet(_ + 1).map(new Item(_)))(i => finaliser(i.id) *> gone.update(_ + 1))
    def get: IO[(Int, Int)] = built.get.product(gone.get)

  private def counts: IO[Counts] = (IO.ref(0), IO.ref(0)).mapN(new Counts(_, _))

  // What `fa` sends to the runtime's failure reporter, beside its result.
  private def reported[A](fa: IO[A]): IO[(A, List[String])] =
    IO.executionContext.flatMap { ec =>
      IO(new ConcurrentLinkedQueue[String]).flatMap { seen =>
        val capture = new ExecutionContext:
          def execute(r: Runnable): Unit = ec.execute(r)
          def reportFailure(t: Throwable): Unit =
            val _ = seen.add(t.toString)
        fa.evalOn(capture).flatMap(a => IO(seen.iterator.asScala.toList).map((a, _)))
      }
    }

  private def raising(failing: Int)(id: Int): IO[Unit] =
    if id == failing then IO.raiseError(new IllegalStateException(s"close of $id failed")) else IO.unit

  private def outcome[A](oc: Outcome[IO, Throwable, A]): String = oc match
    case Outcome.Canceled()   => "Canceled"
    case Outcome.Errored(e)   => "Errored " + e.getClass.getSimpleName
    case Outcome.Succeeded(_) => "Succeeded"

  test("a waiting lease's cancel takes effect at once, not at its deadline"):
    TestControl.executeEmbed {
      for
        c <- counts
        r <- Pool(c.make(_ => IO.unit), Config(1).withExhaustion(Exhaustion.Wait(1.minute, Int.MaxValue))).use { p =>
               p.lease.use { _ =>
                 for
                   f <- p.lease.use(_ => IO.unit).absolve.start
                   _ <- IO.sleep(1.second)
                   t0 <- IO.monotonic
                   _ <- f.cancel
                   t1 <- IO.monotonic
                   oc <- f.join
                 yield ((t1 - t0).toSeconds, outcome(oc))
               }.absolve
             }.absolve
      yield assertEquals(r, (0L, "Canceled"))
    }

  test("a lease cancelled during a slow health check is cancelled at once, its entry destroyed"):
    TestControl.executeEmbed {
      for
        c <- counts
        hooks = Hooks.healthy[Item](_ => IO.sleep(30.seconds).as(true))
        r <- Pool(c.make(_ => IO.unit), Config(1), hooks).use { p =>
               p.lease.use(_ => IO.unit).absolve *>
                 (for
                   f <- p.lease.use(_ => IO.unit).absolve.start
                   _ <- IO.sleep(1.second)
                   t0 <- IO.monotonic
                   _ <- f.cancel
                   t1 <- IO.monotonic
                   oc <- f.join
                   s <- Pool.stats(p).absolve
                 yield ((t1 - t0).toSeconds, outcome(oc), s))
             }.absolve
        n <- c.get
      yield assertEquals((r, n), ((0L, "Canceled", Stats(1, 0, 0, 0)), (1, 1)))
    }

  test("a lease never receives a connection whose health probe a cancel cut off part-way"):
    TestControl.executeEmbed {
      for
        ids <- IO.ref(0)
        make = Resource.make(ids.updateAndGet(_ + 1).flatMap(n => (IO.ref(0), IO.ref(0)).mapN(new Wire(n, _, _))))(_ => IO.unit)
        ping = (w: Wire) => w.sent.update(_ + 1) *> IO.sleep(5.seconds) *> w.answered.update(_ + 1).as(true)
        hooks = Hooks.healthy[Wire]((w, age) => if age.idle < 30.seconds then IO.pure(true) else ping(w))
        r <- Pool(make: EffResource[ConnError, Wire], Config(1), hooks).use { p =>
               p.lease.use(_ => IO.unit).absolve *> IO.sleep(1.minute) *>
                 p.lease.use(_ => IO.unit).absolve.start.flatMap(f => IO.sleep(1.second) *> f.cancel) *>
                 p.lease.use(w => (w.sent.get, w.answered.get).mapN((s, a) => (w.id, s - a))).absolve
             }.absolve
      yield assertEquals(r, (2, 0), s"connection ${r._1} handed over with ${r._2} probe reply unread")
    }

  test("a waiter cancelled as its grant lands gives the entry back"):
    TestControl.executeEmbed {
      for
        c <- counts
        r <- Pool(c.make(_ => IO.unit), Config(1).withExhaustion(Exhaustion.Wait(1.minute, Int.MaxValue))).use { p =>
               // The holder's release grants the waiter the entry, and the cancel follows in the same fibre, before the
               // waiter runs: the waiter leaves with its grant landed and unread.
               p.lease
                 .use(_ => p.lease.use(_ => IO.unit).absolve.start <* IO.sleep(1.second))
                 .absolve
                 .flatMap(f => f.cancel *> f.join.map(outcome))
                 .flatMap(oc => Pool.stats(p).absolve.map((oc, _)))
             }.absolve
      yield assertEquals(r, ("Canceled", Stats(1, 1, 0, 0)))
    }

  test("a lease that displaces an entry whose finaliser raises builds its own, the defect reported"):
    TestControl.executeEmbed {
      for
        c <- counts
        r <- reported(
               Pool
                 .keyed((_: Int) => c.make(raising(1)), Config(1).withTotal(1))
                 .use { p =>
                   p.lease(1).use(_ => IO.unit).absolve *>
                     p.lease(2).use(i => IO.pure(i.id)).absolve.attempt.flatMap(got => Pool.stats(p).absolve.map((got.leftMap(_.toString), _)))
                 }
                 .absolve
             )
      yield assertEquals(r, ((Right(2), Stats(1, 1, 0, 0)), List("java.lang.IllegalStateException: close of 1 failed")))
    }

  test("a lease that reaches an expired entry whose finaliser raises builds a fresh one, the defect reported"):
    TestControl.executeEmbed {
      for
        c <- counts
        r <- reported(Pool(c.make(raising(1)), Config(1).withIdleTimeout(1.minute)).use { p =>
               p.lease.use(_ => IO.unit).absolve *> IO
                 .sleep(2.minutes) *> p.lease.use(i => IO.pure(i.id)).absolve.attempt.map(_.leftMap(_.toString))
             }.absolve)
      yield assertEquals(r, (Right(2), List("java.lang.IllegalStateException: close of 1 failed")))
    }

  test("an entry granted to a waiter that leaves after the pool closed is destroyed"):
    TestControl.executeEmbed {
      for
        c <- counts
        // The holder's release grants the waiter the entry; the pool's scope then ends and the waiter is cancelled, all
        // in this fibre before the waiter runs.
        f <- Pool(c.make(_ => IO.unit), Config(1).withExhaustion(Exhaustion.Wait(1.minute, Int.MaxValue))).use { p =>
               p.lease.use(_ => p.lease.use(_ => IO.unit).absolve.start <* IO.sleep(1.second)).absolve
             }.absolve
        _ <- f.cancel *> f.join
        n <- c.get
      yield assertEquals(n, (1, 1))
    }

  test("a displacing lease whose failure reporter throws gives its place back"):
    TestControl.executeEmbed {
      for
        c <- counts
        ec <- IO.executionContext
        throwing = new ExecutionContext:
                     def execute(r: Runnable): Unit = ec.execute(r)
                     def reportFailure(t: Throwable): Unit = throw new IllegalStateException("reporter failed") // scalafix:ok DisableSyntax.throw
        r <- Pool
               .keyed((_: Int) => c.make(raising(1)), Config(1).withTotal(1))
               .use { p =>
                 p.lease(1).use(_ => IO.unit).absolve *>
                   p.lease(2)
                     .use(_ => IO.unit)
                     .absolve
                     .attempt
                     .evalOn(throwing)
                     .flatMap(got => Pool.stats(p).absolve.map((got.leftMap(_.toString), _)))
               }
               .absolve
      yield assertEquals(r, (Left("java.lang.IllegalStateException: reporter failed"), Stats(1, 0, 0, 0)))
    }

  test("a lease whose observer raises as its entry is built fails, and the entry goes back to the pool"):
    TestControl.executeEmbed {
      for
        c <- counts
        once <- IO.ref(true)
        observer =
          (e: Event) =>
            if e == Event.Created then
              once.getAndSet(false).flatMap(first => if first then IO.raiseError(new IllegalStateException("observer failed")) else IO.unit)
            else IO.unit
        r <- Pool(c.make(_ => IO.unit), Config(1).withObserver(observer)).use { p =>
               p.lease.use(_ => IO.unit).absolve.attempt.flatMap(got => Pool.stats(p).absolve.map((got.leftMap(_.toString), _)))
             }.absolve
        n <- c.get
      yield assertEquals((r, n), ((Left("java.lang.IllegalStateException: observer failed"), Stats(1, 1, 0, 0)), (1, 1)))
    }

  test("the pool's close destroys every idle entry when the first finaliser raises, and raises that defect"):
    TestControl.executeEmbed {
      for
        c <- counts
        r <- Pool(c.make(raising(1)), Config(2)).use(p => (p.lease, p.lease).tupled.use(_ => IO.unit).absolve).absolve.attempt
        n <- c.get
      yield assertEquals((r.leftMap(_.toString), n), (Left("java.lang.IllegalStateException: close of 1 failed"), (2, 1)))
    }

  test("a sweep cancelled while it destroys leaves no expired entry undestroyed"):
    TestControl.executeEmbed {
      for
        c <- counts
        _ <- Pool(c.make(_ => IO.sleep(5.seconds)), Config(2).withIdleTimeout(1.minute)).use { p =>
               (p.lease, p.lease).tupled.use(_ => IO.unit).absolve *> IO.sleep(2.minutes) *>
                 Pool.sweep(p).absolve.start.flatMap(f => IO.sleep(1.second) *> f.cancel)
             }.absolve
        n <- c.get
      yield assertEquals(n, (2, 2))
    }

  test("a sweep whose first finaliser raises still destroys the other expired entry"):
    TestControl.executeEmbed {
      for
        c <- counts
        _ <- Pool(c.make(id => if id == 1 then IO.raiseError(new IllegalStateException("close failed")) else IO.unit),
                  Config(2).withIdleTimeout(1.minute)
             ).use { p =>
               (p.lease, p.lease).tupled.use(_ => IO.unit).absolve *> IO.sleep(2.minutes) *> Pool.sweep(p).absolve.attempt.void
             }.absolve
               .attempt
        n <- c.get
      yield assertEquals(n, (2, 1))
    }

  test("an entry whose finaliser raises on invalidation does not keep its place counted"):
    TestControl.executeEmbed {
      for
        c <- counts
        r <- Pool(c.make(id => if id == 1 then IO.raiseError(new IllegalStateException("close failed")) else IO.unit), Config(1)).use { p =>
               p.lease.use(i => p.invalidate(i).absolve).absolve.attempt *> p.lease.use(i => IO.pure(i.id)).absolve.attempt
             }.absolve
      yield assertEquals(r.leftMap(_.getClass.getSimpleName), Right(2))
    }

  test("under real threads, waiters timing out as entries return lose no entry (built equals destroyed at close)"):
    // Node runs every fibre on one thread, so no grant can land between another thread's steps there.
    assume(System.getProperty("java.vm.name") != "Scala.js", "Scala.js runs one thread")
    for
      c <- counts
      s <- Pool(c.make(_ => IO.unit), Config(1).withExhaustion(Exhaustion.Wait(200.micros, Int.MaxValue))).use { p =>
             (1 to 16).toList.parTraverse_ { _ =>
               (1 to 4000).toList.traverse_(_ => p.lease.use(_ => IO.cede).absolve.attempt.void)
             } *> Pool.stats(p).absolve
           }.absolve
      n <- c.get
    yield
      assertEquals(s.inUse, 0)
      assertEquals(n._1, n._2)
end LifecycleSuite
