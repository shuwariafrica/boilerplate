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

import scala.compiletime.testing.typeCheckErrors

class EnumSetSuite extends munit.FunSuite:
  import EnumSetSuite.*
  import Weekday.*

  private val weekend = EnumSet(Saturday, Sunday)
  private val week = Weekday.values.toList

  test("a set built from cases contains exactly them"):
    assertEquals(week.filter(weekend.contains), List(Saturday, Sunday))
    assertEquals((weekend.size, weekend.nonEmpty, weekend.isEmpty), (2, true, false))

  test("sets compare by value, alone and as a case class field"):
    assertEquals(weekend, EnumSet.empty[Weekday] + Sunday + Saturday)
    assertEquals(Calendar(weekend), Calendar(EnumSet(List(Sunday, Saturday)*)))
    assertNotEquals(weekend, EnumSet(Saturday))
    assertEquals(Calendar(weekend).copy(), Calendar(weekend))

  test("the empty set is empty, and a set of one case is not"):
    assert(EnumSet.empty[Weekday].isEmpty)
    assert(!EnumSet(Monday).isEmpty)
    assertEquals(EnumSet.empty[Weekday].toList, Nil)

  test("every subset of the week, built from a list and by +, reads back through toList, contains, size and all"):
    subsets(week).foreach { days =>
      val s = EnumSet(days*)
      assertEquals(s, days.foldLeft(EnumSet.empty[Weekday])(_ + _))
      assertEquals(s.toList, days.sortBy(_.ordinal))
      assertEquals(week.filter(s.contains), days.sortBy(_.ordinal))
      assertEquals(s.size, days.size)
      assertEquals(EnumSet.all[Weekday] &~ s, EnumSet(week.filterNot(days.contains)*))
      assert(s.subsetOf(EnumSet.all[Weekday]))
      assertEquals(s & EnumSet.all[Weekday], s)
      assertEquals(s | EnumSet.empty[Weekday], s)
    }

  test("union, intersection, difference, removal and subsetOf agree with the cases over every pair of subsets of the week"):
    val all = subsets(week)
    all.foreach { a =>
      val sa = EnumSet(a*)
      all.foreach { b =>
        val sb = EnumSet(b*)
        assertEquals((sa | sb).toList, week.filter(d => a.contains(d) || b.contains(d)))
        assertEquals((sa & sb).toList, week.filter(d => a.contains(d) && b.contains(d)))
        assertEquals((sa &~ sb).toList, week.filter(d => a.contains(d) && !b.contains(d)))
        assertEquals(sa.subsetOf(sb), a.forall(b.contains))
        assertEquals(b.foldLeft(sa)(_ - _), sa &~ sb)
      }
    }

  test("foreach visits each case in ordinal order"):
    val seen = List.newBuilder[Weekday]
    EnumSet(Sunday, Monday, Wednesday).foreach(seen += _)
    assertEquals(seen.result(), List(Monday, Wednesday, Sunday))

  test("a mask whose bits are the ordinals': every mask to a set and back"):
    (0 until 16).foreach { m =>
      val s = EnumSet[Readiness](m.toLong)
      assertEquals(s.mask, m.toLong)
      assertEquals(Readiness.values.toList.filter(s.contains), Readiness.values.toList.filter(e => (m & (1 << e.ordinal)) != 0))
    }

  test("bits no case names are left out of the set"):
    assertEquals(EnumSet[Readiness](0x31L), EnumSet(Readiness.Readable))

  test("flags whose bits are not ordinals: every subset to a mask and back, an unknown bit left out"):
    subsets(Open.values.toList).foreach { flags =>
      val s = EnumSet(flags*)
      val expected = flags.map(Open.bits).foldLeft(0L)(_ | _)
      assertEquals(s.mask, expected)
      assertEquals(EnumSet[Open](expected), s)
      assertEquals(EnumSet[Open](expected | 0x10000L), s)
    }

  test("a mask that gives a case no bit is refused"):
    val raised =
      intercept[IllegalArgumentException](EnumSet.Mask[Readiness](e => if e == Readiness.Writable then 0L else 1L << (e.ordinal + 4)))
    assertEquals(raised.getMessage, "each case needs a bit")

  test("a mask that gives two cases a bit in common is refused"):
    val raised = intercept[IllegalArgumentException](EnumSet.Mask[Open](_ => 0x3L))
    assertEquals(raised.getMessage, "two cases share a bit")

  test("an enum of 64 cases: all of them, the last one in"):
    assertEquals(EnumSet.all[Full].size, 64)
    assert(EnumSet.all[Full].contains(Full.D63))
    assertEquals(EnumSet.all[Full].toList, Full.values.toList)
    assertEquals((EnumSet.all[Full] - Full.D63).size, 63)

  test("an enum of 65 cases does not derive Cases, and says why"):
    val errors = typeCheckErrors("""
      enum Big derives EnumSet.Cases:
        case C0, C1, C2, C3, C4, C5, C6, C7, C8, C9, C10, C11, C12, C13, C14, C15, C16, C17, C18, C19, C20, C21, C22, C23, C24, C25, C26, C27, C28, C29, C30, C31, C32, C33, C34, C35, C36, C37, C38, C39, C40, C41, C42, C43, C44, C45, C46, C47, C48, C49, C50, C51, C52, C53, C54, C55, C56, C57, C58, C59, C60, C61, C62, C63, C64
    """)
    assert(errors.exists(_.message.contains("An EnumSet takes an enum of at most 64 cases")), errors.map(_.message).mkString("\n"))

  test("a set of an enum with no Cases cannot be built, not even an empty one to add to"):
    val built = typeCheckErrors("""
      enum Bare:
        case A, B
      EnumSet(Bare.A)
    """)
    val added = typeCheckErrors("""
      enum Bare:
        case A, B
      EnumSet.empty[Bare] + Bare.A
    """)
    assert(built.exists(_.message.contains("Cases")), built.map(_.message).mkString("\n"))
    assert(added.exists(_.message.contains("Cases")), added.map(_.message).mkString("\n"))
end EnumSetSuite

object EnumSetSuite:
  enum Weekday derives CanEqual, EnumSet.Cases:
    case Monday, Tuesday, Wednesday, Thursday, Friday, Saturday, Sunday

  final case class Calendar(rest: EnumSet[Weekday]) derives CanEqual

  // A poll's readiness events, whose C bits are their ordinals'.
  enum Readiness derives CanEqual, EnumSet.Cases:
    case Readable, Writable, Disconnect, Prioritized

  object Readiness:
    given mask: EnumSet.Mask[Readiness] = EnumSet.Mask {
      case Readable    => 1L
      case Writable    => 2L
      case Disconnect  => 4L
      case Prioritized => 8L
    }

  // Open flags whose C bits are not their ordinals'.
  enum Open derives CanEqual, EnumSet.Cases:
    case ReadOnly, ReadWrite, Create, Uri, Memory, NoMutex

  object Open:
    def bits(o: Open): Long = o match
      case ReadOnly  => 0x1L
      case ReadWrite => 0x2L
      case Create    => 0x4L
      case Uri       => 0x40L
      case Memory    => 0x80L
      case NoMutex   => 0x8000L

    given mask: EnumSet.Mask[Open] = EnumSet.Mask(bits)

  enum Full derives CanEqual, EnumSet.Cases:
    case D0, D1, D2, D3, D4, D5, D6, D7, D8, D9, D10, D11, D12, D13, D14, D15, D16, D17, D18, D19, D20, D21, D22, D23, D24, D25, D26, D27,
      D28, D29, D30, D31, D32, D33, D34, D35, D36, D37, D38, D39, D40, D41, D42, D43, D44, D45, D46, D47, D48, D49, D50, D51, D52, D53, D54,
      D55, D56, D57, D58, D59, D60, D61, D62, D63

  def subsets[A](xs: List[A]): List[List[A]] = xs.foldRight(List(List.empty[A]))((x, acc) => acc ++ acc.map(x :: _))
end EnumSetSuite
