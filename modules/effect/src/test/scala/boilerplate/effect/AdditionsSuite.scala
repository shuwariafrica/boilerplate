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
import cats.effect.kernel.Ref
import cats.effect.kernel.Resource
import cats.effect.testkit.TestControl
import cats.syntax.all.*
import munit.CatsEffectSuite

import boilerplate.effect.Pool.*

// Items 11 to 13 over the keyed pool: an entry's lifetime, a bound on waiting leases, the key on observer events. Every
// row runs under TestControl.
class AdditionsSuite extends CatsEffectSuite:
  private val a = Peer("a")
  private val b = Peer("b")

  // A connect that counts what it built and destroyed.
  final private class Net(built: Ref[IO, Int], gone: Ref[IO, Int]):
    def connect(t: Peer): EffResource[ConnError, Link] =
      Resource.make(built.updateAndGet(_ + 1).map(i => new Link(t, i)))(_ => gone.update(_ + 1))
    def counts: IO[(Int, Int)] = built.get.product(gone.get)

  private object Net:
    def make: IO[Net] = (IO.ref(0), IO.ref(0)).mapN(new Net(_, _))

  private def run[A](io: IO[A]): IO[A] = TestControl.executeEmbed(io)

  // Item 11: lifetime.

  test("an idle entry past its lifetime is not lent: retired, and the lease builds another"):
    run {
      for
        n <- Net.make
        events <- IO.ref(List.empty[Event])
        ids <- Pool
                 .keyed(n.connect, Config(1).withLifetime(10.seconds, 10.seconds).withObserver(e => events.update(e :: _)))
                 .use { p =>
                   p.lease(a).use(l => IO.pure(l.id)).absolve.flatMap { first =>
                     IO.sleep(11.seconds) *> p.lease(a).use(l => IO.pure(l.id)).absolve.map(second => (first, second))
                   }
                 }
                 .absolve
        es <- events.get
      yield
        assertEquals(ids, (1, 2))
        assertEquals(es.count(_ == Event.Destroyed(Reason.Retired)), 1)
    }

  test("an entry past its lifetime when it comes back is retired, not kept idle"):
    run {
      for
        n <- Net.make
        events <- IO.ref(List.empty[Event])
        idle <- Pool
                  .keyed(n.connect, Config(1).withLifetime(5.seconds, 5.seconds).withObserver(e => events.update(e :: _)))
                  .use { p =>
                    p.lease(a).use(_ => IO.sleep(6.seconds)).absolve *> Pool.stats(p, a).absolve.map(_.idle)
                  }
                  .absolve
        es <- events.get
        counts <- n.counts
      yield
        assertEquals((idle, counts), (0, (1, 1)))
        assertEquals(es.contains(Event.Destroyed(Reason.Retired)), true)
        assertEquals(es.contains(Event.Returned), false)
    }

  test("sweep retires idle entries past their lifetime, with no idle timeout set"):
    run {
      for
        n <- Net.make
        r <- Pool
               .keyed(n.connect, Config(1).withLifetime(10.seconds, 10.seconds))
               .use { p =>
                 (p.lease(a), p.lease(b)).tupled.use(_ => IO.unit).absolve *> IO.sleep(9.seconds) *> Pool.sweep(p).absolve *>
                   Pool.stats(p).absolve.map(_.idle).flatMap { before =>
                     IO.sleep(2.seconds) *> Pool.sweep(p).absolve *> Pool.stats(p).absolve.map(s => (before, s.idle))
                   }
               }
               .absolve
        counts <- n.counts
      yield assertEquals((r, counts), ((2, 0), (2, 2)))
    }

  test("lifetimes are drawn between least and most as entries are built: 20 built together retire apart"):
    run {
      for
        n <- Net.make
        seen <-
          Pool
            .keyed(n.connect, Config(20).withLifetime(10.seconds, 20.seconds))
            .use { p =>
              p.lease(a).replicateA(20).use(_ => IO.unit).absolve *>
                (1 to 21).toList.traverse(i => IO.sleep(1.second) *> Pool.sweep(p).absolve *> Pool.stats(p, a).absolve.map(s => i -> s.idle))
            }
            .absolve
      yield
        val idleAt = seen.toMap
        assertEquals((1 until 10).forall(i => idleAt(i) == 20), true, "none retires before its least")
        assertEquals(idleAt(21), 0, "every one has retired after its most")
        // 20 before any retires and 0 after all have, so more than three counts are more than two instants.
        assertEquals(seen.map(_._2).distinct.size > 3, true, "retired at two instants or fewer: " + seen.mkString(", "))
    }

  test("withLifetime refuses a least that is not positive, or past most"):
    List(
      IO(Config(1).withLifetime(0.seconds, 1.second)).attempt,
      IO(Config(1).withLifetime(2.seconds, 1.second)).attempt
    ).sequence.map { r =>
      assertEquals(
        r.map(_.left.map(_.getMessage)),
        List(Left("lifetime must be positive, least to most"), Left("lifetime must be positive, least to most"))
      )
    }

  test("a lifetime's most of Long.MaxValue nanoseconds builds, lends twice and destroys its entry: none is lost"):
    run {
      for
        n <- Net.make
        // A hundred years on, a lifetime of at least two hundred: the deadline passes Long.MaxValue nanoseconds, so it
        // saturates; summed with wrapping it would lie in the past, and the second lease would build again.
        _ <- IO.sleep(36500.days)
        r <- Pool
               .keyed(n.connect, Config(1).withLifetime(73000.days, FiniteDuration(Long.MaxValue, NANOSECONDS)))
               .use(p => (p.lease(a).use(_ => IO.unit).absolve *> p.lease(a).use(_ => IO.unit).absolve).attempt)
               .absolve
        c <- n.counts
      yield
        assertEquals(r.isRight, true, "the leases: " + r)
        assertEquals(c, (1, 1))
    }

  test("an entry past its lifetime is retired without its health check running"):
    run {
      for
        n <- Net.make
        checks <- IO.ref(0)
        hooks = Hooks.healthy[Link]((_, _) => checks.update(_ + 1).as(true))
        _ <- Pool
               .keyed(n.connect, Config(1).withLifetime(1.second, 1.second), hooks)
               .use(p => p.lease(a).use(_ => IO.unit).absolve *> IO.sleep(2.seconds) *> p.lease(a).use(_ => IO.unit).absolve)
               .absolve
        c <- checks.get
        built <- n.counts
      yield
        assertEquals(c, 0, "the health check ran on a retired entry")
        assertEquals(built._1, 2)
    }

  // Item 12: a bound on waiting leases.

  test("withExhaustion refuses a Wait with a negative deadline or bound"):
    List(
      IO(Config(1).withExhaustion(Exhaustion.Wait(1.second, -1))).attempt,
      IO(Config(1).withExhaustion(Exhaustion.Wait((-1).second, 1))).attempt
    ).sequence.map { r =>
      assertEquals(r.map(_.left.map(_.getMessage)), List.fill(2)(Left("a Wait's deadline and bound must not be negative")))
    }

  test("Wait(deadline, most): with most leases waiting for a key, one more fails at once with Exhausted, reported as Shed"):
    run {
      for
        n <- Net.make
        log <- IO.ref(List.empty[Event])
        cfg = Config(1).withExhaustion(Exhaustion.Wait(1.minute, 2)).withObserver(e => log.update(e :: _))
        r <- Pool
               .keyed(n.connect, cfg)
               .use { p =>
                 p.lease(a)
                   .use { _ =>
                     val waiting = p.lease(a).use(_ => IO.unit).absolve.start
                     (waiting, waiting).tupled *> IO.sleep(1.second) *>
                       p.lease(a).use(_ => IO.unit).absolve.attempt.product(IO.monotonic).product(Pool.stats(p, a).absolve.map(_.waiting))
                   }
                   .absolve
               }
               .absolve
        seen <- log.get
      yield
        val ((outcome, at), waiting) = r
        assertEquals((outcome.left.map(_.getClass.getSimpleName), at, waiting), (Left("Exhausted"), 1.second, 2))
        assertEquals((seen.contains(Event.Shed), seen.contains(Event.Exhausted)), (true, false), seen.reverse.mkString(", "))
    }

  test("a lease that waits out its deadline is reported as Exhausted, not Shed"):
    run {
      for
        n <- Net.make
        log <- IO.ref(List.empty[Event])
        cfg = Config(1).withExhaustion(Exhaustion.Wait(1.second, 5)).withObserver(e => log.update(e :: _))
        r <- Pool.keyed(n.connect, cfg).use(p => p.lease(a).use(_ => p.lease(a).use(_ => IO.unit).absolve.attempt).absolve).absolve
        seen <- log.get
      yield
        assertEquals(r.left.map(_.getClass.getSimpleName), Left("Exhausted"))
        assertEquals((seen.contains(Event.Exhausted), seen.contains(Event.Shed)), (true, false), seen.reverse.mkString(", "))
    }

  test("the bound counts one key's waiters: a lease of another key still waits, and is served"):
    run {
      for
        n <- Net.make
        r <- Pool
               .keyed(n.connect, Config(1).withExhaustion(Exhaustion.Wait(1.minute, 2)))
               .use { p =>
                 (p.lease(a), p.lease(b)).tupled
                   .use { _ =>
                     p.lease(a).use(_ => IO.unit).absolve.start *> p.lease(a).use(_ => IO.unit).absolve.start *> IO.sleep(1.second) *>
                       p.lease(b).use(_ => IO.monotonic).absolve.start.flatMap(f => IO.sleep(4.seconds).as(f))
                   }
                   .absolve
                   .flatMap(_.joinWithNever)
               }
               .absolve
      yield assertEquals(r, 5.seconds)
    }

  test("a most of 0 waits for none: a lease past the bounds fails at once"):
    run {
      for
        n <- Net.make
        r <- Pool
               .keyed(n.connect, Config(1).withExhaustion(Exhaustion.Wait(1.minute, 0)))
               .use { p =>
                 p.lease(a).use(_ => p.lease(a).use(_ => IO.unit).absolve.attempt.product(IO.monotonic)).absolve
               }
               .absolve
      yield assertEquals((r._1.left.map(_.getClass.getSimpleName), r._2), (Left("Exhausted"), 0.seconds))
    }

  // Item 13: the key on observer events.

  test("the observer receives each event with its key, a displaced entry's with its own"):
    run {
      for
        n <- Net.make
        log <- IO.ref(List.empty[(Peer, Event)])
        cfg = Config(1).withTotal(1).withObserver[Peer]((k, e) => log.update((k, e) :: _))
        _ <- Pool.keyed(n.connect, cfg).use(p => p.lease(a).use(_ => IO.unit).absolve *> p.lease(b).use(_ => IO.unit).absolve).absolve
        seen <- log.get
      yield assertEquals(
        seen.reverse,
        List(
          a -> Event.Created,
          a -> Event.Leased(false),
          a -> Event.Returned,
          a -> Event.Destroyed(Reason.Displaced),
          b -> Event.Created,
          b -> Event.Leased(false),
          b -> Event.Returned,
          b -> Event.Destroyed(Reason.Closed)
        )
      )
    }

  test("an exhausted lease reports Exhausted with its key"):
    run {
      for
        n <- Net.make
        log <- IO.ref(List.empty[(Peer, Event)])
        cfg = Config(1).withObserver[Peer]((k, e) => log.update((k, e) :: _))
        _ <- Pool.keyed(n.connect, cfg).use(p => p.lease(a).use(_ => p.lease(a).use(_ => IO.unit).absolve.attempt).absolve).absolve
        seen <- log.get
      yield assertEquals(seen.contains(a -> Event.Exhausted), true, seen.reverse.mkString(", "))
    }

  test("an observer with the key, passed straight to Pool.keyed, takes the key's type from the pool"):
    assertEquals(
      scala.compiletime.testing
        .typeCheckErrors(
          """def f(n: Peer => EffResource[ConnError, Link]) = Pool.keyed(n, Config(1).withObserver((k, e) => IO(k.host.length).void))"""
        )
        .map(_.message),
      Nil
    )
end AdditionsSuite
