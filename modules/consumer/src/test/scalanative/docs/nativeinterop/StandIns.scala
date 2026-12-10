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
package docs.nativeinterop

import scala.scalanative.unsafe.*

import cats.effect.IO

import boilerplate.*

// What native-interop.md leaves to its reader: the C functions it calls, declared and never linked.
@extern object StandInC:
  def llama_get_logits(ctx: Ptr[Byte]): Ptr[Float] | Null = extern
  def llama_token_to_piece(vocab: Ptr[Byte], token: CInt, buf: Ptr[Byte], length: CInt, lstrip: CInt, special: CBool): CInt =
    extern
  def run_batch(batch: Ptr[Byte], count: CInt): CInt = extern
  def sqlite3_bind_blob(stmt: Ptr[Byte], index: CInt, value: CVoidPtr, n: CInt, destroy: CFuncPtr1[CVoidPtr, Unit] | Null): CInt =
    extern
  def sqlite3_column_blob(stmt: Ptr[Byte], column: CInt): Ptr[Byte] | Null = extern
  def sqlite3_column_bytes(stmt: Ptr[Byte], column: CInt): CInt = extern
  def sqlite3_create_collation_v2(
    db: Ptr[Byte],
    name: CString,
    textRep: CInt,
    arg: CVoidPtr,
    compare: CFuncPtr5[CVoidPtr, CInt, CVoidPtr, CInt, CVoidPtr, CInt],
    destroy: CFuncPtr1[CVoidPtr, Unit]
  ): CInt = extern
  def sqlite3_errmsg(db: Ptr[Byte]): CString = extern
  def sqlite3_libversion(): CString = extern
  def sqlite3_progress_handler(db: Ptr[Byte], period: CInt, poll: CFuncPtr1[CVoidPtr, CInt], data: CVoidPtr): Unit = extern
  @blocking def sqlite3_step(stmt: Ptr[Byte]): CInt = extern
  def uv_fs_rename(from: CString, to: CString): CInt = extern
end StandInC
export StandInC.*

// git's git_buf: its bytes, the capacity reserved and the length used.
type GitBuf = CStruct3[Ptr[Byte], CSize, CSize]

final val SQLITE_UTF8 = 1

final class Collation:
  def compare(a: Slice[Read], b: Slice[Read]): Int = a.length - b.length

// A completion a C library's worker thread reports, owning the request C allocated.
final case class Completion(request: Long)
val free: Completion => IO[Unit] = _ => IO.unit
def freeNow(request: Long): Unit = ()
