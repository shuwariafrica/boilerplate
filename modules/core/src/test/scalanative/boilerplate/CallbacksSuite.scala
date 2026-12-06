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
package boilerplate

import java.util.concurrent.atomic.AtomicBoolean
import java.util.concurrent.atomic.AtomicLong

import scala.annotation.internal.unshared
import scala.concurrent.duration.*
import scala.scalanative.unsafe.*
import scala.scalanative.unsigned.*

import boilerplate.Callbacks.Token

final class Probe(@volatile var id: Long) // scalafix:ok DisableSyntax.var

object Hammered:
  val registry: Callbacks.Shared[Probe] = Callbacks.Shared[Probe]()

  // Each probe's id is its own token's value, so a callback can tell its own object from another's.
  val callback: CFuncPtr1[CVoidPtr, CInt] = CFuncPtr1.fromScalaFunction { (data: CVoidPtr) =>
    val t = Token.of(data)
    registry.fold(t)(0)(p => if p.id == t.toPtr.toLong then 1 else -1)
  }

// A confined registry an object holds, its confinement stated on the val as -Ycheck-reentrant requires.
object Looped:
  @unshared val registry: Callbacks.Confined[Probe] = Callbacks.Confined[Probe]()

@extern object Hammer:
  @blocking
  @name("boilerplate_test_hammer")
  def run(callback: CFuncPtr1[CVoidPtr, CInt], tokens: Ptr[CVoidPtr], n: CInt, threads: CInt, iterations: CInt, out: Ptr[Long]): Unit =
    extern

class CallbacksSuite extends munit.FunSuite:

  // Each callback from a thread the runtime did not start passes Scala Native's entry guard, which
  // takes the collector's process-wide thread-list lock (0.5.13, gc/immix/MutatorThread.c:36-46). On
  // Windows that lock is a kernel mutex, so eight contending threads serialise through the kernel at
  // microseconds a callback and the churn race below runs for minutes.
  override val munitTimeout: Duration = 10.minutes

  // Runs `threads` foreign threads of `iterations` callbacks each over the first `n` of `tokens`;
  // returns found, absent and wrong, and the wall time in nanoseconds per callback per thread.
  private def hammer(tokens: Ptr[CVoidPtr], n: Int, threads: Int, iterations: Int): (Long, Long, Long, Long) =
    val out = stackalloc[Long](3.toUSize)
    val start = System.nanoTime()
    Hammer.run(Hammered.callback, tokens, n, threads, iterations, out)
    val elapsed = System.nanoTime() - start
    (out(0), out(1), out(2), elapsed / iterations)
  test("a confined registry finds what it stored, and a token is released once"):
    val r = Callbacks.Confined[Probe]()
    val a = r.store(Probe(1))
    val b = r.store(Probe(2))
    assertEquals(r.fold(a)(-1L)(_.id), 1L)
    assertEquals(r.fold(b)(-1L)(_.id), 2L)
    assert(r.release(a))
    assert(!r.release(a))

  test("a released token finds nothing, even once its slot holds another object"):
    val r = Callbacks.Confined[Probe]()
    val a = r.store(Probe(1))
    val _ = r.release(a)
    assertEquals(r.fold(a)(-1L)(_.id), -1L)
    val c = r.store(Probe(3))
    assertEquals(r.fold(a)(-1L)(_.id), -1L)
    assertEquals(r.fold(c)(-1L)(_.id), 3L)

  test("a NULL user data and another registry's token find nothing"):
    val r = Callbacks.Confined[Probe]()
    val _ = r.store(Probe(1))
    assertEquals(r.fold(Token.of(null))(-1L)(_.id), -1L) // scalafix:ok DisableSyntax.null
    val other = Callbacks.Confined[Probe]()
    assertEquals(r.fold(other.store(Probe(9)))(-1L)(_.id), -1L)
    val shared = Callbacks.Shared[Probe]()
    val _ = shared.store(Probe(1))
    assertEquals(shared.fold(Token.of(null))(-1L)(_.id), -1L) // scalafix:ok DisableSyntax.null
    assertEquals(shared.fold(other.store(Probe(9)))(-1L)(_.id), -1L)

  test("a token survives the round trip through C's void*"):
    val r = Looped.registry
    val t = r.store(Probe(5))
    assertEquals(r.fold(Token.of(t.toPtr))(-1L)(_.id), 5L)
    assert(r.release(t))

  test("a confined registry grows past its first size and keeps every entry"):
    val r = Callbacks.Confined[Probe]()
    val tokens = (0 until 10000).map(i => r.store(Probe(100L + i)))
    assert(tokens.zipWithIndex.forall((t, i) => r.fold(t)(-1L)(_.id) == 100L + i))
    assert(tokens.forall(r.release))

  test("a million store, look-up and release cycles on one confined registry"):
    val r = Callbacks.Confined[Probe]()
    val p = Probe(7)
    val failures = (0 until 1000000).count { _ =>
      val t = r.store(p)
      r.fold(t)(-1L)(_.id) != 7L || !r.release(t)
    }
    assertEquals(failures, 0)

  test("a shared registry: released, reused and live tokens under release-and-refill"):
    val r = Callbacks.Shared[Probe]()
    val a = r.store(Probe(1))
    assert(r.release(a))
    assert(!r.release(a))
    val b = r.store(Probe(2))
    assertEquals(r.fold(a)(-1L)(_.id), -1L)
    assertEquals(r.fold(b)(-1L)(_.id), 2L)
    val many = (0 until 1000).map(i => r.store(Probe(10L + i)))
    assert(many.zipWithIndex.forall((t, i) => r.fold(t)(-1L)(_.id) == 10L + i))

  test("foreign threads find every live token, alone and eight at once"):
    val n = 32
    val tokens = stackalloc[CVoidPtr](n.toUSize)
    val stored = (0 until n).map { i =>
      val p = Probe(-1)
      val t = Hammered.registry.store(p)
      p.id = t.toPtr.toLong
      tokens(i) = t.toPtr
      t
    }
    val (found1, absent1, wrong1, one) = hammer(tokens, n, 1, 200000)
    val (found8, absent8, wrong8, eight) = hammer(tokens, n, 8, 200000)
    stored.foreach(t => assert(Hammered.registry.release(t)))
    // Read in CI's log: the entry guard's cost on each platform, alone and contended.
    println(s"CallbacksSuite: ${one.toString} ns a callback on one foreign thread, ${eight.toString} ns a callback a thread on eight")
    assertEquals((found1, absent1, wrong1), (200000L, 0L, 0L))
    assertEquals((found8, absent8, wrong8), (1600000L, 0L, 0L))

  test("foreign threads look up a shared registry while another thread releases and refills it"):
    val n = 64
    val tokens = stackalloc[CVoidPtr](n.toUSize)
    val ids = (0 until n).map { i =>
      val p = Probe(-1)
      val t = Hammered.registry.store(p)
      p.id = t.toPtr.toLong
      tokens(i) = t.toPtr
      t
    }
    // Tokens 0..31 stay live; 32..63 are released and their slots refilled at once, round and round, while
    // the foreign threads run - so a stale token races a new occupant of its own slot.
    val done = new AtomicBoolean(false)
    val cycles = new AtomicLong(0)
    val churn = new Thread(() =>
      val live = Array.from(ids.drop(32))
      Iterator.from(0).takeWhile(_ => !done.get()).foreach { round =>
        val k = round % 32
        val _ = Hammered.registry.release(live(k))
        live(k) = Hammered.registry.store(Probe(Long.MinValue))
        val _ = cycles.incrementAndGet()
      }
    )
    churn.start()
    val (found, absent, wrong, each) = hammer(tokens, n, 8, 2000000)
    done.set(true)
    churn.join()
    println(s"CallbacksSuite: ${each.toString} ns a callback a thread on eight under churn, ${cycles.get().toString} cycles")
    assertEquals(wrong, 0L, "a look-up found another object than the one its token was stored for")
    assertEquals(found + absent, 16000000L)
    assert(found > 0L && absent > 0L, s"found ${found.toString}, absent ${absent.toString}")
    assert(cycles.get() > 1000L, s"only ${cycles.get().toString} release-and-refill cycles ran")
end CallbacksSuite
