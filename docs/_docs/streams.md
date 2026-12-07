---
title: Streams
---

# Streams

`boilerplate-fs2`, on every platform, over fs2 3.

`EffStream[E, O]` is `Stream[Eff.Of[E], O]` and `EffPipe[E, I, O]` is `Pipe[Eff.Of[E], I, O]`, so every fs2 combinator
applies, and compiling a stream gives an `Eff`.

```scala
import boilerplate.effect.*
import boilerplate.stream.*
import fs2.Stream

val rows: EffStream[DbError, Row] = Stream.eval(query).flatMap(Stream.emits)
val parse: EffPipe[ParseError, Row, Record] = _.evalMap(decode)

val records: EffStream[DbError | ParseError, Record] = rows.through(parse.widen[DbError | ParseError])
val collected: Eff[DbError | ParseError, List[Record]] = records.compile.toList
```

- A stream widens to a wider channel by subtyping, and a `Stream[IO, O]` is accepted where an `EffStream` is expected.
  A pipe does not widen: `through` takes the pipe at the receiving stream's channel, so claim the pipe at the wider
  channel with `widen`, which changes nothing it can fail with.
- `catchAll(f)` recovers typed failures with another stream, `reify` ends the stream with a typed failure as a final
  `Left` element, and `mapError` transforms the channel; each lets a defect through. `absolve` gives the
  `Stream[IO, O]`.
- fs2's own `attempt` and `handleErrorWith` catch every throwable, defects included, and as members of `Stream` they
  are chosen before any extension: call `reify` and `catchAll` by name. `either` on a stream is fs2's merge of two
  streams, not `Eff`'s `either`.
- In a for-comprehension, a `Stream[IO, O]` generator before a typed one takes `.eff`, as an `IO` does
  ([Typed effects](effect.md#an-io-step-before-a-typed-step)).
