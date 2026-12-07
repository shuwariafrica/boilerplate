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

import munit.FunSuite

opaque type NonEmptyString = String

object NonEmptyString extends OpaqueType.Unsafe[NonEmptyString, String], OpaqueType.Eq[NonEmptyString]:
  type Error = IllegalArgumentException

  protected inline def wrap(repr: String): NonEmptyString = repr
  extension (s: NonEmptyString) def value: String = s
  inline def apply(inline repr: String): NonEmptyString =
    inline if repr == "" then compiletime.error("String must be non-empty") else wrap(repr)

  protected def validate(repr: String): Either[Error, String] =
    if repr.nonEmpty then Right(repr)
    else Left(new IllegalArgumentException("String must be non-empty"))

opaque type PositiveInt = Int

object PositiveInt extends OpaqueType.Unsafe[PositiveInt, Int], OpaqueType.Eq[PositiveInt]:
  type Error = IllegalArgumentException

  protected inline def wrap(repr: Int): PositiveInt = repr
  extension (n: PositiveInt) def value: Int = n
  inline def apply(inline repr: Int): PositiveInt =
    inline if repr <= 0 then compiletime.error("value must be positive") else wrap(repr)

  protected def validate(repr: Int): Either[Error, Int] =
    if repr > 0 then Right(repr)
    else Left(new IllegalArgumentException(s"$repr must be positive"))

final class EmailError(message: String) extends RuntimeException(message)

object EmailError:
  given CanEqual[EmailError, EmailError] = CanEqual.derived

opaque type Email = String

object Email extends OpaqueType.Unsafe[Email, String], OpaqueType.Eq[Email]:
  type Error = EmailError

  protected inline def wrap(repr: String): Email = repr
  extension (e: Email) def value: String = e
  // No literal can be checked at compile time, so there is no literal door.
  inline def apply(inline repr: String): Email = compiletime.error("construct an Email through of")

  protected def validate(repr: String): Either[Error, String] =
    if repr.contains("@") then Right(repr)
    else Left(new EmailError(s"Invalid email format: $repr"))

// Omits OpaqueType.Eq deliberately, so == on SecretToken is a compile error, and the throwing
// twin, so it has no ofUnsafe.
opaque type SecretToken = String

object SecretToken extends OpaqueType[SecretToken, String]:
  type Error = IllegalArgumentException

  protected inline def wrap(repr: String): SecretToken = repr
  extension (s: SecretToken) def value: String = s
  inline def apply(inline repr: String): SecretToken =
    inline if repr == "" then compiletime.error("Token must be non-empty") else wrap(repr)

  protected def validate(repr: String): Either[Error, String] =
    if repr.nonEmpty then Right(repr)
    else Left(new IllegalArgumentException("Token must be non-empty"))

  // The deliberate, author-scoped trusted seam over the protected `wrap`.
  private[boilerplate] inline def trusted(repr: String): SecretToken = wrap(repr)
end SecretToken

sealed abstract class LabelError(message: String) extends TypedError(message, None)
object LabelError:
  case object Empty extends LabelError("a label is empty")
  final case class At(index: Int) extends LabelError("a label holds a character outside a-z, 0-9 and '-'")

// Normalising: validate trims and lowers, so every door produces the canonical form.
opaque type Label = String

object Label extends OpaqueType.Unsafe[Label, String], OpaqueType.Eq[Label], OpaqueType.Codec[Label, String]:
  type Error = LabelError

  protected inline def wrap(repr: String): Label = repr
  extension (label: Label) def value: String = label
  inline def apply(inline repr: String): Label =
    inline if repr == "" then compiletime.error("a label is empty") else wrap(repr)

  protected def validate(repr: String): Either[LabelError, String] =
    val lower = codec.ASCII.lower(repr.trim.nn)
    if lower.isEmpty then Left(LabelError.Empty)
    else
      lower.indexWhere(c => !(codec.ASCII.isLetter(c) || codec.ASCII.isDigit(c) || c == '-')) match
        case -1 => Right(lower)
        case i  => Left(LabelError.At(i))
end Label

final case class LegacyError(detail: String) extends TypedError(detail, None)

// A companion written for 0.15: its validator is `protected inline def`. It implements the base's
// abstract `validate`, and the doors reach it.
opaque type Legacy = String

object Legacy extends OpaqueType[Legacy, String]:
  type Error = LegacyError

  protected inline def wrap(repr: String): Legacy = repr
  extension (l: Legacy) def value: String = l
  inline def apply(inline repr: String): Legacy = wrap(repr)

  protected inline def validate(repr: String): Either[LegacyError, String] =
    if repr.trim.nn.nonEmpty then Right(repr.trim.nn) else Left(LegacyError("empty"))

sealed trait Metres
sealed trait Feet

opaque type Distance[U] = Double

// The phantom-family recipe: the family's companion is the only one in the implicit scope of
// `Distance[U]`, so it carries what consumers summon.
object Distance:
  given sameUnit[U]: CanEqual[Distance[U], Distance[U]] = CanEqual.derived
  extension [U](d: Distance[U]) def value: Double = d
  export Metres.valueCodec as metresCodec
  export Feet.valueCodec as feetCodec

  object Metres extends OpaqueType[Distance[boilerplate.Metres], Double], OpaqueType.Codec[Distance[boilerplate.Metres], Double]:
    type Error = IllegalArgumentException

    protected inline def wrap(repr: Double): Distance[boilerplate.Metres] = repr
    extension (d: Distance[boilerplate.Metres]) def value: Double = d
    inline def apply(inline repr: Double): Distance[boilerplate.Metres] =
      inline if repr < 0.0 then compiletime.error("Distance cannot be negative") else wrap(repr)

    protected def validate(repr: Double): Either[Error, Double] =
      if repr >= 0.0 then Right(repr)
      else Left(new IllegalArgumentException(s"Distance cannot be negative: $repr"))
  end Metres

  object Feet extends OpaqueType[Distance[boilerplate.Feet], Double], OpaqueType.Codec[Distance[boilerplate.Feet], Double]:
    type Error = IllegalArgumentException

    protected inline def wrap(repr: Double): Distance[boilerplate.Feet] = repr
    extension (d: Distance[boilerplate.Feet]) def value: Double = d
    inline def apply(inline repr: Double): Distance[boilerplate.Feet] =
      inline if repr < 0.0 then compiletime.error("Distance cannot be negative") else wrap(repr)

    protected def validate(repr: Double): Either[Error, Double] =
      if repr >= 0.0 then Right(repr)
      else Left(new IllegalArgumentException(s"Distance cannot be negative: $repr"))
  end Feet
end Distance

// A wire-form type: its representation IS its wire text, so its door is parse. It offers the
// throwing twin.
final case class HashError(detail: String) extends TypedError(detail, None)

opaque type PasswordHash = String

object PasswordHash extends OpaqueType.Wire.Unsafe[PasswordHash], OpaqueType.Eq[PasswordHash]:
  type Error = HashError

  protected inline def wrap(text: String): PasswordHash = text
  extension (hash: PasswordHash) def value: String = hash

  protected def validate(text: String): Either[HashError, String] =
    if text.startsWith("$argon2id$") then Right(text) else Left(HashError("not a PHC string"))

  inline def apply(inline text: String): PasswordHash =
    inline if text == "" then compiletime.error("PasswordHash cannot be empty") else wrap(text)
end PasswordHash

sealed abstract class HostError(message: String) extends TypedError(message, None)
object HostError:
  case object Empty extends HostError("a hostname is empty")
  case object Label extends HostError("a hostname label is empty or longer than 63")

// A normalising wire-form type with no throwing twin.
opaque type Hostname = String

object Hostname extends OpaqueType.Wire[Hostname], OpaqueType.Eq[Hostname]:
  type Error = HostError

  protected inline def wrap(text: String): Hostname = text
  extension (host: Hostname) def value: String = host

  protected def validate(text: String): Either[HostError, String] =
    if text.isEmpty then Left(HostError.Empty)
    else if text.split('.').exists(l => l.isEmpty || l.length > 63) then Left(HostError.Label)
    else Right(codec.ASCII.lower(text))

  inline def apply(inline text: String): Hostname =
    inline if text == "" then compiletime.error("a hostname is empty") else wrap(text)
end Hostname

opaque type CheckedPositive = Int

object CheckedPositive extends OpaqueType[CheckedPositive, Int], OpaqueType.Eq[CheckedPositive]:
  type Error = IllegalArgumentException

  protected inline def wrap(repr: Int): CheckedPositive = repr
  extension (n: CheckedPositive) def value: Int = n

  protected def validate(repr: Int): Either[Error, Int] =
    if repr > 0 then Right(repr)
    else Left(new IllegalArgumentException(s"$repr must be positive"))

  inline def apply(inline repr: Int): CheckedPositive =
    inline if repr <= 0 then compiletime.error("value must be positive")
    else wrap(repr)
end CheckedPositive

class OpaqueTypeSuite extends FunSuite:

  // The family's codecs compose the representation's codec in scope; boilerplate ships none for
  // Double, so the suite supplies one.
  private given doubles: ValueCodec.Aux[Double, ValueCodec.Invalid] =
    ValueCodec(s => s.toDoubleOption.toRight(ValueCodec.Invalid("not a number")), _.toString)

  test("of returns Right for valid input"):
    assertEquals(NonEmptyString.of("hello"), Right(NonEmptyString("hello")))

  test("of returns Right for boundary valid input"):
    assertEquals(NonEmptyString.of("x"), Right(NonEmptyString("x")))
    assertEquals(PositiveInt.of(1), Right(PositiveInt(1)))

  test("of returns Left for invalid input"):
    assert(NonEmptyString.of("").isLeft)
    assert(PositiveInt.of(0).isLeft)
    assert(PositiveInt.of(-5).isLeft)

  test("of Left contains correct error type"):
    NonEmptyString.of("") match
      case Left(e: IllegalArgumentException) => assert(e.getMessage.contains("non-empty"))
      case other                             => fail(s"Expected Left(IllegalArgumentException), got: ${other.toString}")

  test("of preserves custom error type"):
    Email.of("invalid") match
      case Left(e: EmailError) => assert(e.getMessage.contains("Invalid email format"))
      case other               => fail(s"Expected Left(EmailError), got: ${other.toString}")

  test("of normalises through the companion's validate"):
    assertEquals(Label.of("  Edge-1 ").map(_.value), Right("edge-1"))

  test("of refuses with the companion's typed error"):
    assertEquals(Label.of("a b"), Left(LabelError.At(1)))
    assertEquals(Label.of(" "), Left(LabelError.Empty))

  test("a companion whose validate is inline, as 0.15 wrote it, normalises and refuses through the doors"):
    assertEquals(Legacy.of(" a ").map(_.value), Right("a"))
    assertEquals(Legacy.of(" "), Left(LegacyError("empty")))

  test("value reads the representation on the value and from the companion"):
    val n = PositiveInt(42)
    assertEquals(n.value, 42)
    assertEquals(PositiveInt.value(n), 42)
    assertEquals(Label("edge-1").value, "edge-1")

  test("law: of(x.value) == Right(x)"):
    val label = Label("edge-1")
    assertEquals(Label.of(label.value), Right(label))
    assertEquals(PositiveInt.of(PositiveInt(7).value), Right(PositiveInt(7)))

  test("an opted-in companion's ofUnsafe returns the normalised value"):
    assertEquals(Label.ofUnsafe(" X "), Label("x"))
    assertEquals(NonEmptyString.ofUnsafe("hello").value, "hello")
    assertEquals(PositiveInt.ofUnsafe(42).value, 42)

  test("an opted-in companion's ofUnsafe throws its typed error"):
    assertEquals(intercept[LabelError](Label.ofUnsafe("a b")), LabelError.At(1))
    intercept[IllegalArgumentException](NonEmptyString.ofUnsafe(""))

  test("ofUnsafe throws correct error type"):
    val ex = intercept[IllegalArgumentException]:
      PositiveInt.ofUnsafe(-1)
    assert(ex.getMessage.contains("-1"))

  test("ofUnsafe throws custom error type"):
    val ex = intercept[EmailError]:
      Email.ofUnsafe("not-an-email")
    assert(ex.getMessage.contains("Invalid email format"))

  test("a companion that did not opt in has no ofUnsafe"):
    val errors = scala.compiletime.testing.typeCheckErrors("boilerplate.CheckedPositive.ofUnsafe(1)")
    assert(errors.exists(_.message.contains("ofUnsafe is not a member")), errors.map(_.message).mkString)

  test("wrap is protected - unvalidated construction is a compile error outside the companion"):
    val errors = scala.compiletime.testing.typeCheckErrors:
      """
      boilerplate.NonEmptyString.wrap("")
      """
    assert(errors.exists(_.message.contains("protected method wrap can only be accessed from object NonEmptyString")),
           errors.map(_.message).mkString("\n")
    )

  test("validate is protected - a consumer reaches it only through the doors"):
    val errors = scala.compiletime.testing.typeCheckErrors("""boilerplate.Label.validate("a")""")
    assert(errors.exists(_.message.contains("protected method validate can only be accessed from object Label")),
           errors.map(_.message).mkString("\n")
    )

  test("an author-scoped trusted seam over wrap constructs without validation"):
    assertEquals(SecretToken.trusted("").value, "")

  test("OpaqueType.Eq allows same-type comparison when mixed in"):
    val a = NonEmptyString("hello")
    val b = NonEmptyString("hello")
    assertEquals(a, b)

  test("OpaqueType.Eq detects inequality when mixed in"):
    val a = NonEmptyString("hello")
    val b = NonEmptyString("world")
    assertNotEquals(a, b)

  test("CanEqual is absent when Eq is omitted - compile error on =="):
    val errors = scala.compiletime.testing.typeCheckErrors:
      """
      val a: boilerplate.SecretToken = boilerplate.SecretToken("abc")
      val b: boilerplate.SecretToken = boilerplate.SecretToken("abc")
      a == b
      """
    assert(errors.exists(_.message.contains("cannot be compared with == or !=")), errors.map(_.message).mkString)

  test("SecretToken of succeeds for valid input"):
    assert(SecretToken.of("my-secret").isRight)

  test("SecretToken of fails for empty input"):
    assert(SecretToken.of("").isLeft)

  test("SecretToken value reads the token"):
    assertEquals(SecretToken("my-secret").value, "my-secret")

  test("Error type member is accessible"):
    // Compile-time only: each companion's refined `Error` member must be ascribable from its
    // concrete exception type.
    val _: NonEmptyString.Error = new IllegalArgumentException("test")
    val _: Email.Error = new EmailError("test")

  test("Error type flows through of"):
    val result: Either[IllegalArgumentException, NonEmptyString] = NonEmptyString.of("test")
    assert(result.isRight)

  test("phantom type of succeeds for valid input"):
    assertEquals(Distance.Metres.of(100.0), Right(Distance.Metres(100.0)))
    assertEquals(Distance.Feet.of(328.0), Right(Distance.Feet(328.0)))

  test("phantom type of fails for invalid input"):
    assert(Distance.Metres.of(-1.0).isLeft)
    assert(Distance.Feet.of(-1.0).isLeft)

  test("a phantom family reads value with no import, for each instantiation"):
    val metres: Distance[Metres] = Distance.Metres(100.0)
    val feet: Distance[Feet] = Distance.Feet(328.0)
    assertEquals(metres.value, 100.0)
    assertEquals(feet.value, 328.0)
    assertEquals(Distance.Metres.value(metres), 100.0)

  test("law: of(x.value) == Right(x) on a phantom family's instantiation"):
    val m = Distance.Metres(15.0)
    assertEquals(Distance.Metres.of(m.value), Right(m))

  test("== compares two values of one instantiation, through the family's equality"):
    val m = Distance.Metres(15.0)
    assert(m == Distance.Metres(15.0) && m != Distance.Metres(20.0))

  test("each instantiation's codec resolves by its type and round-trips"):
    val metres = summon[ValueCodec[Distance[Metres]]]
    val m = Distance.Metres(15.0)
    assertEquals(metres.decode(metres.encode(m)), Right(m))
    assertEquals(summon[ValueCodec[Distance[Feet]]].decode("2").map(_.value), Right(2.0))

  test("a family's codec refuses through the instantiation's validator"):
    assert(summon[ValueCodec[Distance[Metres]]].decode("-1").isLeft)

  test("error message contains relevant information"):
    PositiveInt.of(-42) match
      case Left(e)  => assert(e.getMessage.contains("-42"))
      case Right(_) => fail("Expected Left")

  test("email error message includes input"):
    Email.of("notvalid") match
      case Left(e)  => assert(e.getMessage.contains("notvalid"))
      case Right(_) => fail("Expected Left")

  test("whitespace-only string is valid for NonEmptyString"):
    // nonEmpty, not non-blank: whitespace-only strings pass.
    assert(NonEmptyString.of("   ").isRight)

  test("zero is invalid for PositiveInt"):
    assert(PositiveInt.of(0).isLeft)

  test("negative zero for Distance is valid"):
    // IEEE 754: -0.0 == 0.0, and 0.0 >= 0.0 is true
    assert(Distance.Metres.of(-0.0).isRight)

  test("positive infinity is valid for Distance"):
    assert(Distance.Metres.of(Double.PositiveInfinity).isRight)

  test("negative infinity is invalid for Distance"):
    assert(Distance.Metres.of(Double.NegativeInfinity).isLeft)

  test("NaN comparison for Distance"):
    // NaN >= 0.0 is false, so NaN should be invalid
    assert(Distance.Metres.of(Double.NaN).isLeft)

  test("for-comprehension chains multiple validated types"):
    val result = for
      name <- NonEmptyString.of("Alice")
      age <- PositiveInt.of(30)
      email <- Email.of("alice@example.com")
    yield (name, age, email)

    assert(result.isRight)
    result.foreach { case (n, a, e) =>
      assertEquals(n.value, "Alice")
      assertEquals(a.value, 30)
      assertEquals(e.value, "alice@example.com")
    }

  test("for-comprehension short-circuits on first error"):
    var evaluatedEmail = false // scalafix:ok DisableSyntax.var

    val result = for
      name <- NonEmptyString.of("")
      email <-
        evaluatedEmail = true; Email.of("test@test.com")
    yield (name, email)

    assert(result.isLeft)
    assert(!evaluatedEmail, "Email validation should not have been evaluated")

  test("apply succeeds for valid input"):
    assertEquals(NonEmptyString("hello").value, "hello")
    assertEquals(PositiveInt(42).value, 42)

  test("apply refuses an invalid literal at compile time"):
    val empty = scala.compiletime.testing.typeCheckErrors("""boilerplate.NonEmptyString("")""")
    assert(empty.exists(_.message.contains("String must be non-empty")), empty.map(_.message).mkString)
    val email = scala.compiletime.testing.typeCheckErrors("""boilerplate.Email("a@example.com")""")
    assert(email.exists(_.message.contains("construct an Email through of")), email.map(_.message).mkString)

  test("apply with compile-time validated override succeeds for valid literal"):
    val p = CheckedPositive(42)
    assertEquals(p.value, 42)

  test("apply compile-time error for invalid literal"):
    val errors = scala.compiletime.testing.typeCheckErrors("boilerplate.CheckedPositive(0)")
    assert(errors.exists(_.message.contains("value must be positive")), errors.map(_.message).mkString)

  test("apply compile-time error for negative literal"):
    val errors = scala.compiletime.testing.typeCheckErrors("boilerplate.CheckedPositive(-1)")
    assert(errors.exists(_.message.contains("value must be positive")), errors.map(_.message).mkString)

  test("Wire parse and value round-trip through the derived codec"):
    val codec = summon[ValueCodec[PasswordHash]]
    assertEquals(codec.decode("$argon2id$x").map(codec.encode), Right("$argon2id$x"))
    assertEquals(PasswordHash.parse("$argon2id$x").map(_.value), Right("$argon2id$x"))

  test("Wire parse normalises through the companion's validate, and refuses with its typed error"):
    assertEquals(Hostname.parse("Example.COM").map(_.value), Right("example.com"))
    assertEquals(Hostname.parse("a..b"), Left(HostError.Label))

  test("law: parse(x.value) == Right(x)"):
    val host = Hostname("example.com")
    assertEquals(Hostname.parse(host.value), Right(host))
    assertEquals(Hostname.value(host), "example.com")

  test("Wire refuses text with the companion's own error, and an opted-in parseUnsafe throws it"):
    assertEquals(PasswordHash.parse("plain"), Left(HashError("not a PHC string")))
    assertEquals(PasswordHash.parseUnsafe("$argon2id$x").value, "$argon2id$x")
    val thrown = intercept[HashError](PasswordHash.parseUnsafe("plain"))
    assertEquals(thrown.detail, "not a PHC string")

  test("a wire companion that did not opt in has no parseUnsafe"):
    val errors = scala.compiletime.testing.typeCheckErrors("""boilerplate.Hostname.parseUnsafe("a")""")
    assert(errors.exists(_.message.contains("parseUnsafe is not a member")), errors.map(_.message).mkString)

  test("Wire's codec carries the companion's error member exactly"):
    val _ = summon[ValueCodec.Aux[PasswordHash, HashError]]
    assert(
      scala.compiletime.testing
        .typeCheckErrors("summon[boilerplate.ValueCodec.Aux[boilerplate.PasswordHash, Nothing]]")
        .exists(_.message.contains("No given instance of type boilerplate.ValueCodec.Aux[boilerplate.PasswordHash, Nothing]"))
    )

  test("the derived codecs encode through value"):
    assertEquals(summon[ValueCodec[Label]].encode(Label("edge-1")), "edge-1")
    assertEquals(summon[ValueCodec[Hostname]].encode(Hostname("example.com")), "example.com")

  test("Wire has one door: there is no of for a type whose representation is its wire text"):
    assert(
      scala.compiletime.testing
        .typeCheckErrors("""boilerplate.PasswordHash.of("x")""")
        .exists(_.message.contains("value of is not a member of object boilerplate.PasswordHash"))
    )
    assert(
      scala.compiletime.testing
        .typeCheckErrors("""boilerplate.PasswordHash.ofUnsafe("x")""")
        .exists(_.message.contains("value ofUnsafe is not a member of object boilerplate.PasswordHash"))
    )

  test("Wire's literal door validates at compile time"):
    assert(
      scala.compiletime.testing.typeCheckErrors("""boilerplate.PasswordHash("")""").exists(_.message.contains("PasswordHash cannot be empty"))
    )
    assertEquals(PasswordHash("$argon2id$x").value, "$argon2id$x")

  test("Codec's self-type rejects a companion whose representation is not the one it names"):
    val errors = scala.compiletime.testing.typeCheckErrors(
      "object Bad extends boilerplate.OpaqueType[boilerplate.WirePort, Int], boilerplate.OpaqueType.Codec[boilerplate.WirePort, String]"
    )
    assert(
      errors.exists(_.message.contains("does not conform to self type boilerplate.OpaqueType[boilerplate.WirePort, String]")),
      errors.map(_.message).mkString("\n")
    )

end OpaqueTypeSuite
