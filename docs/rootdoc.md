The API of the JVM modules, which every platform shares. The Scala Native additions - `CText`, `Span`, `NativeBuffer`,
`Callbacks`, `StopFlag`, the pointer constructors of `Slice` and its `length` and `span`, and `boilerplate-native`'s
`Platform` - are described in [C bindings on Scala Native](docs/native-interop.html).

- [[boilerplate]] - validated opaque types, typed errors, `nullable`, `Slice`, `Reader`, `Writer`, `EnumSet`, `Secret`,
  `UUID`, `ValueCodec`.
- [[boilerplate.codec]] - UTF-8, percent-encoding, Hex, Base32, Base64, ASCII and plain decimals.
- [[boilerplate.effect]] - `Eff`, `EffResource`, `Provider`, `RetryPolicy`, `Pool`.
- [[boilerplate.stream]] - `EffStream` and `EffPipe` over fs2.
- [[boilerplate.testkit]] - the `ValueCodec` laws and the throwing constructors for test sources.
- [[boilerplate.effect.testkit]] - `Eff` generators and law instances.
