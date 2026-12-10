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
package boilerplate.stream

import scala.compiletime.testing.typeCheckErrors

import fs2.Chunk
import fs2.Stream
import munit.ScalaCheckSuite
import org.scalacheck.Gen
import org.scalacheck.Prop.forAll

import boilerplate.Bytes
import boilerplate.Slice

class ChunksSuite extends ScalaCheckSuite:
  import ChunksSuite.parts

  test("toSlice of an array chunk views the chunk's own array at its offset, with no copy"):
    val array = Array.tabulate[Byte](64)(_.toByte)
    val v = Chunk.array(array, 8, 32).toSlice
    assertEquals(v.length, 32)
    assertEquals(v.toArray.toList, List.tabulate[Byte](32)(i => (i + 8).toByte))
    array(8) = 99
    array(39) = 98
    assertEquals((v(0), v(31)), (99.toByte, 98.toByte))

  test("toSlice gives a view that does not write"):
    val errors = typeCheckErrors("""
      def f(c: fs2.Chunk[Byte]) = { import boilerplate.stream.*; c.toSlice(0) = 1 }
    """)
    assert(errors.exists(_.message.contains("update")), errors.map(_.message).toString)

  test("toSlice of a chunk of several arrays is a copy of its bytes"):
    val first = Array[Byte](1, 2, 3)
    val v = (Chunk.array(first) ++ Chunk.array(Array[Byte](4, 5))).toSlice
    first(0) = 9
    assertEquals(v.toArray.toList, List[Byte](1, 2, 3, 4, 5))

  test("toSlice of a single byte, and of no bytes"):
    assertEquals(Chunk.singleton(7.toByte).toSlice.toArray.toList, List[Byte](7))
    assertEquals(Chunk.empty[Byte].toSlice.length, 0)

  test("toChunk copies: a write to the view after leaves the chunk as it was"):
    val v = Slice.of(Array[Byte](1, 2, 3, 4))
    val c = v.toChunk
    v(0) = 9
    assertEquals(c.toList, List[Byte](1, 2, 3, 4))

  property("a chunk to a view and back, and a view to a chunk and back, keep the bytes"):
    forAll(Gen.choose(0, 4096).flatMap(n => Gen.containerOfN[Array, Byte](n, Gen.choose(Byte.MinValue, Byte.MaxValue)))) { a =>
      val c = Chunk.array(a)
      assertEquals(c.toSlice.toChunk, c)
      assert(Slice.of(a).toChunk.toSlice.contentEquals(Slice.of(a)))
    }

  test("a stream's chunks read as views, each emitting a chunk of its own"):
    val in = Stream.emits(List.tabulate(100)(_.toByte)).chunkLimit(7).unchunks
    val out = in.chunks
      .map { c =>
        val v = c.toSlice
        Slice.of(Array[Byte]((0 until v.length).foldLeft(0)((acc, i) => acc + v(i)).toByte)).toChunk
      }
      .compile
      .toList
    assertEquals(out.map(_.toList), List.tabulate(100)(_.toByte).grouped(7).map(g => List(g.sum.toByte)).toList)
  test("copyInto copies a chunk of several arrays and kinds, in order, into a view"):
    val out = new Array[Byte](parts.size)
    assertEquals(parts.copyInto(Slice.of(out)), parts.size)
    assertEquals(out.toList, parts.toList)

  test("copyInto stops at the shorter of chunk and view, returning the bytes copied"):
    val short = new Array[Byte](4)
    val long = new Array[Byte](parts.size + 3)
    assertEquals(parts.copyInto(Slice.of(short)), 4)
    assertEquals(short.toList, parts.toList.take(4))
    assertEquals(parts.copyInto(Slice.of(long)), parts.size)
    assertEquals(long.toList, parts.toList ++ List[Byte](0, 0, 0))

  test("copyInto of a nested composite chunk, at every view length, copies what toSlice then copyInto copies"):
    val nested = parts ++ (Chunk.array(Array[Byte](5, 6)) ++ parts)
    (0 to nested.size + 1).foreach { k =>
      val ours = new Array[Byte](k)
      val theirs = new Array[Byte](k)
      assertEquals(nested.copyInto(Slice.of(ours)), nested.toSlice.copyInto(Slice.of(theirs)), s"view of $k")
      assertEquals(ours.toList, theirs.toList, s"view of $k")
    }

  // fs2 builds these over a boxed array: `Chunk.from` of a `List`, a `filter` of a chunk over no array, and the chunk
  // `Stream.emits` makes of a `List`.
  test("copyInto and toBytes of chunks fs2 builds over a boxed array copy their bytes"):
    val boxed = List(
      Chunk.from(List[Byte](1, 2, 3)),
      Chunk.from(Vector[Byte](1, 2, 3, 4)).filter(_ != 4),
      Stream.emits(List[Byte](1, 2, 3)).chunks.toList.head
    )
    boxed.foreach { c =>
      val out = new Array[Byte](3)
      assertEquals(c.copyInto(Slice.of(out)), 3)
      assertEquals(out.toList, List[Byte](1, 2, 3))
      assertEquals(c.toBytes, Bytes(Array[Byte](1, 2, 3)))
    }

  test("toChunk hands fs2 a Bytes' own array; toBytes copies a chunk once, and the round trip is equal"):
    val b = Bytes(Array[Byte](1, 2, 3, 4))
    val composite = Chunk.array(Array[Byte](1, 2)) ++ Chunk.array(Array[Byte](3, 4))
    assert(b.toChunk.toArraySlice.values eq b.toChunk.toArraySlice.values)
    assertEquals(b.toChunk.toBytes, b)
    assertEquals(composite.toBytes, b)

  test("toBytes is a copy: the chunk's array changing after leaves the value as it was"):
    val a = Array[Byte](5, 6)
    val b = Chunk.array(a).toBytes
    a(0) = 0
    assertEquals(b, Bytes(Array[Byte](5, 6)))
end ChunksSuite

object ChunksSuite:
  // A chunk of several arrays and of every kind: two arrays, one at an offset, a singleton and a vector.
  val parts: Chunk[Byte] =
    Chunk.array(Array[Byte](1, 2, 3)) ++ Chunk.array(Array.tabulate[Byte](8)(i => (10 + i).toByte), 2, 4) ++
      Chunk.singleton(99.toByte) ++ Chunk.from(Vector[Byte](7, 8))
