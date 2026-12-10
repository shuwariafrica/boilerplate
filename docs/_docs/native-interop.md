---
title: C bindings on Scala Native
---

# C bindings on Scala Native

`boilerplate` on Scala Native, and `boilerplate-native` for the build target. [Byte views and secrets](bytes.md)
covers `Slice` itself.

## Text for C: `CText`

`CText.of(text)` is text as a C function that reads to the terminator reads it: the UTF-8 bytes and one NUL, with no
NUL inside. It refuses, at the first character that fails, U+0000 as `CText.EmbeddedNul(index)`, which C would read as
the end, and an unpaired surrogate as `Malformed`, which Scala Native's `toCString` passes through or writes as `?`.

```scala
import scala.scalanative.unsafe.*
import boilerplate.*
import boilerplate.codec.Malformed

def rename(from: String, to: String): Either[Malformed | CText.EmbeddedNul | SliceError.TooLong, CInt] =
  for f <- CText.of(from); t <- CText.of(to) yield uv_fs_rename(f.unsafePtr, t.unsafePtr)

def version(): Either[Malformed | SliceError.TooLong, String] = CText.decode(sqlite3_libversion())

def failure(db: Ptr[Byte]): String = CText.decodeLenient(sqlite3_errmsg(db))
```

- The bytes live in a collector array the `CText` keeps reachable, with no `Zone` to close: pass `unsafePtr` as an
  argument to the call that reads it. An argument stays reachable while an `@blocking` call runs.
- `length` counts the bytes before the terminator, and `bytes` views them, for a function that takes a length beside
  the text. Under `strictEquality`, `==` between two does not compile.
- `CText.decode(ptr)` reads a NUL-terminated string C hands over, refusing bytes that are not well-formed UTF-8 as
  `Malformed`, where `fromCString` replaces them. A `NULL` raises `IllegalArgumentException`: test for it first where C
  returns one for absent text.
- `CText.decodeLenient(ptr)` reads text a C library does not promise is UTF-8, such as an error message, replacing
  each ill-formed sequence with U+FFFD as `UTF8.decodeLenient` does. A `NULL` gives empty text, as C's "no message"
  does; test for it first where the two differ.

`Slice.length(size)` checks a `size_t` C reports before a view or a buffer is made from it, refusing one past
`Int.MaxValue`, the most one view spans, as `SliceError.TooLong`, where `toInt` would wrap it:

```scala
import scala.scalanative.unsafe.*
import boilerplate.*

def contents(buf: Ptr[GitBuf]): Either[SliceError.TooLong, Array[Byte]] =
  Slice.length(buf._3).map(n => Slice.borrowing(buf._1, n)(_.toArray))
```

## Views over C memory

`Slice.of(ptr, length)` views bytes C owns, read-only; `Slice.writable(ptr, length)` views memory the caller may write,
such as a receive buffer. `Span[A, P]` is the element-typed view, for the `float *` and `int32_t *` buffers a C library
reads and writes: `Span.of(ptr, n)` reads, `Span.writable(ptr, n)` writes, and `Span.of(array)` views a `Short`, `Int`,
`Long`, `Float` or `Double` array.

```scala
import scala.scalanative.unsafe.*
import boilerplate.*

def logits(ctx: Ptr[Byte], vocabulary: Int): Span[Float, Read] = Span.of(llama_get_logits(ctx), vocabulary)

def argmax(values: Span[Float, Read]): Int =
  (1 until values.length).foldLeft(0)((best, i) => if values(i) > values(best) then i else best)
```

- The constructors that take a pointer accept what C returns, `NULL` included: a zero length gives the empty view whatever the pointer,
  so the `NULL` C returns for no bytes is the empty view; a `NULL` with a nonzero length raises
  `IllegalArgumentException`. An empty view's pointer is never `NULL`.
- C keeps the memory alive and unchanged while the view is used; nothing in the view can check that.
- A view of one or more bytes of an array keeps the array reachable while the view is.
- `Span` indexing is inline and bounds-checked, so a loop over a `Span` costs what one over the pointer does, plus the
  check.

`slice.span[A]` reads bytes in place as elements of `A`, in the host's byte order and with the view's permission, and
`span.bytes` sees elements as bytes, so a vector moves between C libraries with no copy:

```scala
import scala.scalanative.unsafe.*
import boilerplate.*

def bind(stmt: Ptr[Byte], embedding: Span[Float, Read]): CInt =
  val blob = embedding.bytes
  sqlite3_bind_blob(stmt, 1, blob.unsafePtr, blob.length, null)

def column(stmt: Ptr[Byte]): Either[SliceError.PartialElement | SliceError.Misaligned, Span[Float, Read]] =
  Slice.of(sqlite3_column_blob(stmt, 0), sqlite3_column_bytes(stmt, 0)).span[Float]
```

- `span` takes `Short`, `Int`, `Long`, `Float` and `Double`, each a value for any bits; another element type does not
  compile. It refuses a length that is not a whole number of elements as `PartialElement` and an address that is not
  a multiple of the element's alignment as `Misaligned`. Bytes that are misaligned copy into a span's `bytes` with
  `copyInto`.
- `bytes` raises for a span past `Int.MaxValue` bytes.

`Slice.borrowing(ptr, length)(f)` lends a read view to `f` alone. A binding that hands C's memory to its own callers
lends it the same way, so callers who enable capture checking cannot keep the view past the C call's guarantee:

```scala
import language.experimental.captureChecking
import scala.annotation.targetName
import scala.scalanative.unsafe.*
import boilerplate.*

object sqlite:
  opaque type Db = Ptr[Byte]
  opaque type Stmt = Ptr[Byte]

  @extern private object C:
    def sqlite3_close(db: Db): CInt = extern
    def sqlite3_finalize(stmt: Stmt): CInt = extern
    def sqlite3_column_blob(stmt: Stmt, column: CInt): Ptr[Byte] | Null = extern
    def sqlite3_column_bytes(stmt: Stmt, column: CInt): CInt = extern

  extension (db: Db) def close(): CInt = C.sqlite3_close(db)
  extension (stmt: Stmt)
    @targetName("finalizeStmt") def close(): CInt = C.sqlite3_finalize(stmt)
    def blob[A](column: Int)(f: Slice[Read]^ => A): A =
      Slice.borrowing(C.sqlite3_column_blob(stmt, column), C.sqlite3_column_bytes(stmt, column))(f)
```

Each C handle is an opaque type declared in the object that holds its `@extern` declarations, so the handle is its
pointer there and opaque everywhere else. A C function that can return `NULL` is declared `| Null`, and the `Null` is
eliminated through [`boilerplate.nullable`](nulls.md) or by a constructor that takes a pointer. Two handles over one representation that
share an operation name erase to one signature, so one of them takes `@targetName`.

## Memory C holds by address: `NativeBuffer`

`NativeBuffer.allocate(length, alignment)` gives zeroed memory aligned for C, held until `free()`, which wipes it.
`use` lends it as a `Slice[Write]`, `span` as a `Span[A, Write]`.

```scala
import scala.scalanative.unsafe.*
import boilerplate.*

def submit(tokens: Array[Int]): CInt =
  val batch = NativeBuffer.allocate(tokens.length * 4, 64)
  try
    batch.span[Int, Unit](ids => tokens.indices.foreach(i => ids(i) = tokens(i)))
    run_batch(batch.use(_.unsafePtr), tokens.length)
  finally batch.free()
```

- The address stays the buffer's from `allocate` to `free()`, even while only C holds it: a `llama_batch`, a libuv
  request, a `SQLITE_STATIC` bind. Free it only once C has let go.
- A view used after `free()` reaches the buffer's own wiped memory, never another allocation's.
- `use` and `span` raise `IllegalStateException` once the buffer is freed, and `free()` raises while a view is in use
  on any thread. `free()` is idempotent.
- `alignment` is a power of two of at least 8, and `length` is positive.
- The memory comes from the collector's heap, which Scala Native does not return to the operating system: a process
  keeps the high-water mark of its buffers.
- `boilerplate-effect` adds `NativeBuffer.scoped(length, alignment)`, a resource freeing the buffer on release.

### Room C reports it needs: `grow` and `fit`

`grow(length)` makes the buffer hold at least `length` bytes, keeping its bytes; it doubles where that is more than
asked. `fit(attempt)` runs a C call over the whole buffer, and where the call reports with `Fit.need(n)` that it needs
`n` bytes, more than it was given, grows the buffer and runs it again; it returns what the call reports with
`Fit.done(n)`. `fitSpan[A]` does the same over the buffer's elements, `need` counting elements.

```scala
import scala.scalanative.unsafe.*
import boilerplate.*
import boilerplate.NativeBuffer.Fit

val piece: NativeBuffer = NativeBuffer.allocate(64, 16)

def text(vocab: Ptr[Byte], token: CInt): String =
  val n = piece.fit { v =>
    val n = llama_token_to_piece(vocab, token, v.unsafePtr, v.length, 0, false)
    if n < 0 then Fit.need(-n) else Fit.done(n)
  }
  piece.use(v => new String(v.take(n).toArray, "UTF-8"))
```

- Growing moves the bytes and wipes the memory they left, so an address C was given before is no longer the buffer's:
  grow only when C holds none. A view kept from before reads its own wiped memory.
- `grow`, and `fit` where it grows, raise `IllegalStateException` while a view is in use on any thread, and once the
  buffer is freed: a buffer C calls fill through `fit` is one thread's at a time.
- `fit` raises where a call asks for no more room than it was given, instead of running it again, and where it asks
  for more than one buffer holds.
- On a grown buffer, `fit` allocates nothing of its own. An attempt written as a lambda at the call site is a function
  object Scala Native allocates each time the expression runs; a hot loop makes it once.

## Callbacks from C: `Callbacks`

A registry keeps the Scala objects a C library calls back into. `store` returns a `Callbacks.Token`, which C carries
as the callback's `void *` user data; the callback reads its object back through `fold`.

```scala
import scala.scalanative.unsafe.*
import boilerplate.*

object Collations:
  val registry: Callbacks.Shared[Collation] = Callbacks.Shared[Collation]()

  val compare: CFuncPtr5[CVoidPtr, CInt, CVoidPtr, CInt, CVoidPtr, CInt] =
    CFuncPtr5.fromScalaFunction { (data, n1, p1, n2, p2) =>
      registry.fold(Callbacks.Token.of(data))(0)(c => c.compare(Slice.of(p1, n1), Slice.of(p2, n2)))
    }

  val destroy: CFuncPtr1[CVoidPtr, Unit] =
    CFuncPtr1.fromScalaFunction(data => { val _ = registry.release(Callbacks.Token.of(data)) })

def register(db: Ptr[Byte], name: CString, collation: Collation): CInt =
  sqlite3_create_collation_v2(
    db, name, SQLITE_UTF8, Collations.registry.store(collation).toPtr, Collations.compare, Collations.destroy
  )
```

- A function made into a C function pointer closes over no local state, so the registry and the callbacks live in an
  object.
- `fold`'s first argument is what the callback returns to C when the token names nothing. A callback never throws:
  an exception must not unwind through C frames.
- A token names a slot and that slot's generation. A token C keeps after its release finds nothing, never the slot's
  next occupant; another registry's token finds nothing except by a 2^-40 chance per look-up.
- `Callbacks.Shared` looks up from any thread, C's own included, with no lock and no allocation; `store` and `release`
  take a lock. `release` does not wait for a callback already running on another thread, so free what a token names
  only once C can no longer be inside the callback: after the call that runs it returns, or in the destructor C calls
  when it lets go of the user data, as `destroy` does above.
- `Callbacks.Confined` serves one thread, an event loop's, with no synchronisation and no allocation once grown.
  Under `-Ycheck-reentrant`, a `val` holding one in an object takes `@scala.annotation.internal.unshared`.
- A registry holds at most `Callbacks.Capacity` (16,760,836) objects at once. It grows and never shrinks.

### Values from C's own threads: `Inbox`

`Inbox[A]`, in `boilerplate-effect`, takes values from threads the effect does not own - a C library's worker threads
here, a Java library's callback threads or a JavaScript callback elsewhere - for fibres to take. A binding stores the
inbox in a registry, and the callback offers into it:

```scala
import scala.scalanative.unsafe.*
import cats.effect.IO
import boilerplate.*
import boilerplate.effect.*

object Completions:
  val registry: Callbacks.Shared[Inbox[Completion]] = Callbacks.Shared[Inbox[Completion]]()

  val completed: CFuncPtr2[CVoidPtr, CLongLong, Unit] =
    CFuncPtr2.fromScalaFunction { (data, request) =>
      if !registry.fold(Callbacks.Token.of(data))(false)(_.offer(Completion(request))) then freeNow(request)
    }

def receive(handle: Completion => IO[Unit]) =
  Inbox.bounded[Completion](4096, free).use { inbox =>
    val token = Completions.registry.store(inbox)
    IO.uncancelable(poll => poll(inbox.take.absolve).flatMap(c => poll(handle(c)).guarantee(free(c)))).foreverM
      .guarantee(IO(Completions.registry.release(token)).void)
  }
```

- `offer(a)` never blocks and never raises, on any thread: it answers `true` where the value went in, and `false`
  while the inbox is full or once it is released, so the callback decides what a refusal means - free the value, drop
  it, count it, or try again. A C thread must neither wait on Scala nor see an exception.
- `take` waits for the next value; each thread's values arrive in the order it offered them.
- `Inbox.bounded(capacity, leftover)` holds 2 to 65,533 values. Its release refuses every later offer, waits for the
  offers under way, and hands each value still in it to `leftover`, so a completion that owns memory is freed, not
  lost; anything `leftover` raises goes to the execution context's failure reporter and the drain goes on.
  `Inbox.bounded(capacity)` drops what is left, for values that own nothing, such as log lines.
- Taking each value inside `uncancelable`, its wait and its handling cancelable, frees a value taken as the fibre is
  cancelled.

### What a callback costs

With the Immix or Commix collector and multithreading, Scala Native's defaults, a callback that C makes on a thread
not then running Scala - a library's own thread, or the calling thread inside an `@blocking` extern call - first
enters the runtime through one process-wide lock, which a collection also holds. Those entries are serialised across
threads, and each waits out a collection in progress. A callback on a thread the runtime has not seen also registers
that thread first, so a library that starts a thread per task pays that per task. A callback on the calling thread
inside a plain extern call takes no lock.

Measured on GitHub-hosted runners, in nanoseconds per callback:

| Target             | One foreign thread | Each of eight foreign threads |
|--------------------|-------------------:|------------------------------:|
| `linux-x86_64`     |                166 |                         1,184 |
| `linux-aarch_64`   |                198 |                         1,637 |
| `osx-aarch_64`     |                 51 |                         1,835 |
| `windows-x86_64`   |              1,301 |                        73,522 |
| `windows-aarch_64` |              1,245 |                        44,305 |

What a binding controls:

- A callback that only asks whether to stop - ggml's abort callback, SQLite's progress handler used as a cancel,
  llama's model-load progress callback - is `StopFlag`'s bundled poll, which enters no Scala.
- Where the binding sets how often C calls back, set the rate so that the entry is small against the work between
  callbacks.
- Declare an extern call `@blocking` when it may run long: collections proceed during it, but each callback inside
  it pays the entry, a collation once per comparison. Declare it plain when it is short: its callbacks pay nothing,
  and every other thread's collection waits for it to return.
- Where the rate is the application's, as libuv's completions under an `@blocking` `uv_run` are, a C callback that
  records each completion for Scala to drain after `uv_run` returns pays one entry per turn of the loop, where a
  Scala callback pays one per completion.

## Stopping a blocking C call: `StopFlag`

A blocking C call cannot be interrupted, so cancelling the fibre that runs it waits for the call to return.
`StopFlag()` is a request to stop that C reads through `StopFlag.poll`, a bundled C function of one load that enters
no Scala. The poll's type follows the callback the library declares: `CFuncPtr1[CVoidPtr, CInt]` for SQLite's
`int (*)(void *)` and `CFuncPtr1[CVoidPtr, CBool]` for ggml's `bool (*)(void *)`, which answer stop once the flag is
set, and `CFuncPtr2[CFloat, CVoidPtr, CBool]` for llama's model-load progress callback, which answers go on while the
flag is clear. Another type does not compile. `flag.toPtr` is its user data.

```scala
import scala.scalanative.unsafe.*
import cats.effect.IO
import boilerplate.StopFlag

def cancellable(db: Ptr[Byte], flag: StopFlag): Unit =
  sqlite3_progress_handler(db, 1000, StopFlag.poll, flag.toPtr)

def step(stmt: Ptr[Byte], flag: StopFlag): IO[CInt] =
  IO.blocking(sqlite3_step(stmt)).cancelable(IO(flag.set())).guarantee(IO(flag.clear()))
```

- `cancelable` runs its finaliser on cancel and then waits for the call, so setting the flag is what makes the call
  return. `Eff` has the same `cancelable`.
- Clear the flag once the step has ended, however it ended, so whatever runs next on the connection starts clear. A
  flag set before the call begins still stops it; `sqlite3_interrupt` would not, since SQLite clears an interrupt when
  a statement starts with no other statement running.
- The flag is one `int` on 128 bytes of its own, valid from creation until `free()`. `free()` sets it, so a library
  that polls late reads stop; free it only once the library can no longer poll, after the handler is removed or the
  context freed. After `free()`, everything but another `free()` raises `IllegalStateException`.
- `boilerplate-effect` adds `StopFlag.scoped`, a resource freeing the flag on release. Acquire it before the context
  that polls it, so the context is released first.
- The period, 1000 above, trades an indirect call every that many SQLite virtual machine instructions against how soon a
  cancel lands.
- The progress poll records the fraction each callback reports, which `flag.progress` reads on any thread: a model
  load of tens of gigabytes shows how far it has gone with no callback into Scala. It reads 0 before any load, and the
  last load's fraction until the next load's first callback; `clear()` leaves it.

## The build target: `boilerplate-native`

`boilerplate.Platform` gives the target's OS and architecture as compile-time constants. Exactly one of `linux`,
`darwin` and `windows`, and one of `x86_64` and `aarch64`, is `true`, because each target is its own classified jar;
`inline if` on them leaves only the branch for the target.

```scala
import boilerplate.{OS, Platform}

inline def libraryFile(name: String): String =
  inline if Platform.windows then s"$name.dll"
  else inline if Platform.darwin then s"lib$name.dylib"
  else s"lib$name.so"

def system: String = Platform.os match
  case OS.Linux   => "Linux"
  case OS.Darwin  => "macOS"
  case OS.Windows => "Windows"
```

`Platform.os` and `Platform.arch` give the `OS` and `Arch` enum values. Their cases carry sbt-snx's names for a target,
so a build definition and the code it builds agree; sbt-snx's `osx` classifier is `OS.Darwin`.
