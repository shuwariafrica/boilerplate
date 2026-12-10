import sbt.*
import sbt.Keys.*

import xsbti.FileConverter

/** Compile facts no suite row can hold, each row compiled alone through the compiler's own reporter
  * and its diagnostics asserted: the capture-checking escapes and what capture checking does not
  * refuse, the comparisons `TypedError.related` refuses, compiled in a package outside
  * `boilerplate` against its jar with and without `strictEquality`, the warning that refuses a type
  * test for write permission, and a stop flag's poll for an answer type it has no C poll for.
  */
object CompileFixtures:

  // `typeCheckErrors` compiles its snippet in a nested scope, where the capture-checking language
  // import is rejected and the body is never capture-checked, and its `Error` carries no code.
  val checkCompileFixtures =
    taskKey[Unit]("Compile each fixture row in isolation and assert its diagnostics.")

  /** One diagnostic as the compiler reported it; `line` is 1-based. */
  final case class Reported(code: Int, line: Int, message: String)

  // Uncached deliberately: the rows compile against whatever the build produced, so a cached
  // success would outlive a change to the library they pin.
  def settings: Seq[Def.Setting[?]] = List(
    LocalRootProject / checkCompileFixtures := Def.uncached {
      given FileConverter = fileConverter.value

      def classpathOf(cp: Seq[java.nio.file.Path]) =
        cp.map(_.toAbsolutePath.toString).mkString(java.io.File.pathSeparator)

      val nativeCp = classpathOf((LocalProject("boilerplateNative") / Test / fullClasspath).value.files)
      val effectNativeCp = classpathOf((LocalProject("boilerplate-effectNative") / Test / fullClasspath).value.files)
      val effectCp = classpathOf((LocalProject("boilerplate-effect") / Test / fullClasspath).value.files)
      val coreTestCp = classpathOf((LocalProject("boilerplate") / Test / fullClasspath).value.files)
      val consumerFiles = (LocalProject("boilerplate-consumer") / Compile / fullClasspath).value.files
      val consumerCp = classpathOf(consumerFiles)
      val loader = (LocalProject("boilerplate-effect") / scalaInstance).value.loaderCompilerOnly
      val work = (LocalRootProject / target).value / "compile-fixtures"
      IO.delete(work)
      IO.createDirectory(work)

      def compile(prefix: String, index: Int, classpath: String, source: String, options: List[String]) =
        val file = work / s"$prefix$index.scala"
        val dest = work / s"$prefix$index-out"
        IO.write(file, source)
        IO.createDirectory(dest)
        compileRow(loader, classpath, dest, file, options)

      def escapes(prefix: String, path: String, render: String => String, shapes: List[(String, String, String)]) =
        shapes.zipWithIndex.flatMap { case ((label, body, expected), index) =>
          assertEscape(label, expected, compile(prefix, index, path, render(body), Nil).map(_.message).mkString("\n"))
        }

      def exact(
        prefix: String,
        path: String,
        rows: List[(String, String, List[(Int, Int, List[String])])],
        options: List[String] = gateOptions
      ) =
        rows.zipWithIndex.flatMap { case ((label, source, expected), index) =>
          assertExact(label, expected, compile(prefix, index, path, source, options))
        }

      // The consumer must meet the library as a consumer does: as a jar, not a class directory.
      val jar = consumerFiles.exists(_.getFileName.toString.matches("""boilerplate_3(-[^/]*)?\.jar"""))
      val classpathFailure =
        if jar then Nil else List(s"  - the consumer's classpath holds no boilerplate jar: $consumerCp")

      val failures = classpathFailure ++
        escapes("native", nativeCp, nativeEscapeSource, nativeEscapes) ++
        escapes("effect", effectCp, effectEscapeSource, effectEscapes) ++
        escapes("reader", coreTestCp, readerEscapeSource, readerEscapes) ++
        escapes("limit", coreTestCp, readerEscapeSource, coreLimits) ++
        escapes("topLimit", coreTestCp, topLevelSource, topLevelLimits) ++
        escapes("effectLimit", effectCp, effectEscapeSource, effectLimits) ++
        escapes("nativeLimit", nativeCp, nativeEscapeSource, nativeLimits) ++
        escapes("nativeEffectLimit", effectNativeCp, nativeEscapeSource, nativeEffectLimits) ++
        exact("related", consumerCp, relatedRows) ++
        exact("lax", consumerCp, laxRows, gateOptions.filterNot(_ == strictEquality)) ++
        exact("opaque", consumerCp, List(deadArm)) ++
        exact("family", coreTestCp, List(crossUnit)) ++
        exact("permission", consumerCp, List(writeTypeTest)) ++
        exact("poll", nativeCp, List(pollAnswerType))
      if failures.nonEmpty then sys.error(s"Compile fixture failed:\n${failures.mkString("\n")}")
    }
  )

  // The library's own gate flags, which a consumer's build is assumed to share.
  private val strictEquality = "-language:strictEquality"
  private val gateOptions = List(strictEquality, "-Yexplicit-nulls", "-Wall", "-Werror")

  private val refused = "cannot be compared with == or !="
  // The rule each refusal names, as TypedError's rule types word it.
  private val unrelated = "hold errors of unrelated roots"
  private val noRoot = "names no root and"
  private val noRoots = "name no root;"

  private val relatedHeader =
    "package rows\n\nimport consumer.*\n\nobject Row:\n" +
      "  def both(a: Int): Either[PortError | HostError, Int] = if a > 0 then Right(a) else Left(HostError.Empty)\n"
  private val relatedLine = 7

  // The comparisons TypedError.related refuses, each one E172 at its row naming its rule. The
  // comparisons it admits are the consumer project's tests.
  private def relatedRows = List(
    ("N1 the wrong concept with ==", "  val no: Boolean = PortError.Range == HostError.Empty", unrelated),
    ("N2 the wrong concept with !=", "  val no: Boolean = (PortError.Range: PortError) != (HostError.Empty: HostError)", unrelated),
    ("N3 a channel against the wrong concept's refusal", "  val no: Boolean = Label.of(\"\") == Left(HostError.Empty)", unrelated),
    ("N4 a composed channel against a third concept's refusal", "  val no: Boolean = both(0) == Left(TokenError.Form)", noRoot),
    (
      "N5 two composed channels of disjoint roots, negated",
      "  val other: Either[TokenError | LabelError, Int] = Left(TokenError.Form); val no: Boolean = both(0) != other",
      noRoots
    ),
    (
      "N6 a channel of singleton refusals of two roots against a third root's refusal",
      "  val no: Boolean = (Left(PortError.Range): Either[PortError.Range.type | HostError.Empty.type, Int]) == Left(TokenError.Form)",
      noRoot
    ),
    ("N7 two roots under an open base", "  val no: Boolean = StoreError.Missing == QueueError.Full", unrelated),
    (
      "N8 a sealed root against a final refusal under an open base",
      "  val no: Boolean = (Left(StoreError.Missing): Either[StoreError, Int]) == Left(Undefined(\"x\"))",
      unrelated
    ),
    (
      "N9 a wrong concept nested in Option",
      "  val p: Option[PortError] = Some(PortError.Range); val no: Boolean = p == Some(HostError.Empty)",
      unrelated
    ),
    (
      "N10 a value typed at the base against one refusal (the cost)",
      "  val e: TypedError = PortError.Range; val no: Boolean = e == PortError.Range",
      noRoot
    ),
    (
      "N11 two values typed at the base (the cost)",
      "  val e: TypedError = PortError.Range; val f: TypedError = HostError.Empty; val no: Boolean = e == f",
      noRoots
    ),
    ("N12 a case class with no sealed ancestor against another root's refusal",
     "  val no: Boolean = NotFound(\"a\") == PortError.Range",
     unrelated
    ),
    ("N13 a type bound by a root against another root's refusal",
     "  def no[E <: PortError](e: E): Boolean = e == HostError.Empty",
     unrelated
    ),
    (
      "N14 a value of a root and a facet against another root's refusal",
      "  val s: StoreError & Retryable = Retryable.Timeout; val no: Boolean = s == QueueError.Full",
      unrelated
    ),
    (
      "N15 a facet's binding on a root-typed scrutinee against another root's refusal",
      "  def no(e: StoreError): Boolean = e match { case r: Retryable => r == QueueError.Full; case _ => false }",
      unrelated
    ),
    (
      "N16 two values of a plain class with no sealed ancestor (the cost)",
      "  val p: Plain = Plain(); val q: Plain = Plain(); val no: Boolean = p == q",
      noRoots
    )
  ).map((label, body, rule) => (label, relatedHeader + body + "\n", List((172, relatedLine, List(refused, rule)))))

  // Without strictEquality the refusals hold, but a comparison nested one level inside another type
  // and a value typed at a base with no root fall back to base-wide equality and compile.
  private val laxFallback = Set("N9", "N10", "N11", "N16")

  private def laxRows = relatedRows.map { (label, source, expected) =>
    (s"$label, without strictEquality", source, if laxFallback(label.takeWhile(_ != ' ')) then Nil else expected)
  }

  // A lent read view must not regain write permission through a type test, which only this warning
  // refuses: permission is erased, so the test would always succeed at run time.
  private def writeTypeTest = (
    "a type test recovering write permission from a read view",
    "package rows\n\nimport boilerplate.*\n\nobject Recover:\n  def write(v: Slice[Read]): Option[Slice[Write]] = v match\n    case w: Slice[Write] => Some(w)\n",
    List((92, 7, List("Slice[boilerplate.Write]", "cannot be checked at runtime")),
         (-1, -1, List("No warnings can be incurred under -Werror"))
    )
  )

  // A stop flag's poll for a callback no bundled poll is.
  private def pollAnswerType = (
    "a stop flag's poll for a long-returning callback",
    "package rows\n\nimport scala.scalanative.unsafe.*\n\nimport boilerplate.StopFlag\n\nobject Poll:\n  val wrong: CFuncPtr1[CVoidPtr, CLong] = StopFlag.poll\n",
    List(
      (
        172,
        8,
        List("A stop flag's poll is bundled for bool (*)(void *), int (*)(void *) and the progress callback bool (*)(float, void *)")
      )
    )
  )

  // An arm no channel of the scrutinee can hold.
  private def deadArm = (
    "an arm of another concept on a channel",
    "package rows\n\nimport consumer.*\n\nobject Dead:\n  val r: Int = Label.of(\"\") match\n    case Left(HostError.Empty) => 1\n    case _                     => 2\n",
    List((172, 7, List(refused, unrelated)))
  )

  // A phantom family's equality holds one unit for both sides.
  private def crossUnit = (
    "metres compared with feet",
    "package boilerplate.rows\n\nimport boilerplate.Distance\n\nobject CrossUnit:\n  val mixed: Boolean = Distance.Metres(1.0) == Distance.Feet(1.0)\n",
    List((172, 6, List(refused)))
  )

  // (label, source body, expected diagnostic fragment - empty means it must compile cleanly)
  private def nativeEscapes = List(
    ("borrowed view returned", "def f(p: Ptr[Byte]): Slice[Read] = Slice.borrowing(p, 4)(v => v)", "outlives its scope"),
    ("borrowed view in a container", "def f(p: Ptr[Byte]): List[Slice[Read]] = Slice.borrowing(p, 4)(v => List(v))", "outlives its scope"),
    ("re-sliced view returned", "def f(p: Ptr[Byte]): Slice[Read] = Slice.borrowing(p, 4)(v => v.take(2))", "outlives its scope"),
    ("chained re-slice returned", "def f(p: Ptr[Byte]): Slice[Read] = Slice.borrowing(p, 4)(v => v.drop(1).take(1))", "outlives its scope"),
    (
      "derived view inside an Either",
      "def f(p: Ptr[Byte]): Either[SliceError, Slice[Read]] = Slice.borrowing(p, 4)(v => v.sliceOrError(0, 2))",
      "outlives its scope"
    ),
    ("secret view re-sliced out of use", "def f: Slice[Read] = Secret.fill(4)(_ => ()).use(v => v.take(2))", "outlives its scope"),
    // `init` returns Unit, so the only way out is the closure - the shape a reader most easily takes
    // for safe, and the one an `inline` on `fill` would silently open.
    (
      "fill view stashed by the closure",
      "def f(): Option[Slice[Write]] = { var stash: Option[Slice[Write]] = None; val _ = Secret.fill(4)(v => stash = Some(v)); stash }",
      "cannot flow into capture set"
    ),
    ("buffer view returned", "def f(b: NativeBuffer): Slice[Write] = b.use(v => v)", "outlives its scope"),
    ("buffer element view returned",
     "def f(b: NativeBuffer): Span[Float, Write] = b.span[Float, Span[Float, Write]](s => s)",
     "cannot flow into capture set"
    )
  )

  // A capture-checked consumer's reads, child and copies compile, and nothing the parse lends leaves it.
  private def readerEscapes = List(
    ("reader returned from its parse", "def f(s: Slice[Read]^) = Reader.parse(s)(r => r)", "outlives its scope"),
    ("view returned from its parse", "def f(s: Slice[Read]^) = Reader.parse(s)(r => r.bytes(2))", "outlives its scope"),
    ("child returned from its parse", "def f(s: Slice[Read]^) = Reader.parse(s)(r => r.child(2))", "outlives its scope"),
    (
      "POSITIVE: reads, a child and a copy inside the parse",
      "def f(s: Slice[Read]^): Either[ReadError, (Int, Array[Byte])] = Reader.parse(s) { r => val kind = r.u8(); val body = r.child(r.readBE[Short]() & 0xffff); (kind, body.bytes(body.remaining).toArray) }",
      ""
    ),
    ("POSITIVE: a build's bytes are the caller's", "def f: Either[Any, Int] = Writer.build(w => w.writeBE[Int](1)).map(_.length)", ""),
    (
      "view from a parse stored in a field typed for a view",
      "final class Holder { var kept: Option[Slice[Read]] = None }; def f(s: Slice[Read]^, h: Holder) = Reader.parse(s)(r => { h.kept = Some(r.bytes(2)) })",
      "cannot flow into capture set"
    ),
    (
      "Bytes.fill's view stashed by its init",
      "def f(): Option[Slice[Write]] = { var stash: Option[Slice[Write]] = None; val _ = Bytes.fill(4)(v => stash = Some(v)); stash }",
      "cannot flow into capture set"
    ),
    ("POSITIVE: a value written in place by fill, read through its view", "def f: Byte = Bytes.fill(4)(v => v(0) = 1).toSlice(0)", "")
  )

  // What capture checking does not refuse for the forms that lend a view to a function, as the Scaladocs of
  // `Reader.parse`, `Slice.borrowing` and `Bytes.fill` state it: a view kept in a closure or an effect value the
  // function returns (the result's capture widens to the root capability), added to a Java container (whose element
  // type carries no capture), or widened to `Any`. A row that expects such a form to compile fails the day a compiler
  // refuses it, when those Scaladocs can promise more. Beside them, the stores it does refuse.
  private def coreLimits = List(
    ("LIMIT: a parse's view kept in a closure returned from the parse",
     "def f(s: Slice[Read]^) = Reader.parse(s)(r => { val v = r.bytes(2); () => v.length })",
     ""
    ),
    ("LIMIT: a parse's view added to a Java container",
     "def f(s: Slice[Read]^, l: java.util.ArrayList[Slice[Read]]) = Reader.parse(s)(r => { val _ = l.add(r.bytes(2)) })",
     ""
    ),
    ("LIMIT: a parse's view returned as Any", "def f(s: Slice[Read]^) = Reader.parse(s)(r => (r.bytes(2): Any))", ""),
    (
      "LIMIT: a parse's view stored in a field typed Any",
      "final class Kept { var kept: Any = () }; def f(s: Slice[Read]^, h: Kept) = Reader.parse(s)(r => { h.kept = r.bytes(2) })",
      ""
    ),
    ("LIMIT: fill's view added to a Java container",
     "def f(l: java.util.ArrayList[Slice[Write]]) = Bytes.fill(4)(v => { val _ = l.add(v) })",
     ""
    ),
    ("LIMIT: fill's view stored in a field typed Any",
     "final class Kept { var kept: Any = () }; def f(h: Kept) = Bytes.fill(4)(v => { h.kept = v })",
     ""
    ),
    (
      "fill's view stored in a field typed for a view",
      "final class Kept { var kept: Option[Slice[Write]] = None }; def f(h: Kept) = Bytes.fill(4)(v => { h.kept = Some(v) })",
      "cannot flow into capture set"
    ),
    ("a closure over the reader itself, returned from the parse",
     "def f(s: Slice[Read]^) = Reader.parse(s)(r => () => r.u8())",
     "outlives its scope"
    )
  )

  // On 3.9.0 a class in a named package whose field holds a closure must extend `Capability`, and one in the empty
  // package need not: this row's holder stands in the empty package, so the row compiles only the store it is about.
  private def topLevelLimits = List(
    (
      "LIMIT: fill's view held by a closure stored in a field",
      "final class Kept:\n  var kept: () => Int = () => 0\nobject Row:\n  def f(h: Kept) = Bytes.fill(4)(v => { h.kept = () => v.length })",
      ""
    )
  )

  private def effectLimits = List(
    (
      "LIMIT: a parse's view kept in an IO returned from the parse",
      "def f(s: Slice[Read]^) = boilerplate.Reader.parse(s)(r => { val v = r.bytes(2); IO(v.length) })",
      ""
    ),
    (
      "LIMIT: fill's view kept in an IO stored in a field",
      "final class Kept { var kept: IO[Int] = IO.pure(0) }; def f(h: Kept) = boilerplate.Bytes.fill(4)(v => { h.kept = IO(v.length) })",
      ""
    )
  )

  private def nativeLimits = List(
    ("LIMIT: a borrowed view kept in a closure returned from the function",
     "def f(p: Ptr[Byte]) = Slice.borrowing(p, 4)(v => () => v.length)",
     ""
    ),
    ("LIMIT: a borrowed view added to a Java container",
     "def f(p: Ptr[Byte], l: java.util.ArrayList[Slice[Read]]) = Slice.borrowing(p, 4)(v => { val _ = l.add(v) })",
     ""
    ),
    ("LIMIT: a borrowed view stored in a field typed Any",
     "final class Kept { var kept: Any = () }; def f(p: Ptr[Byte], h: Kept) = Slice.borrowing(p, 4)(v => { h.kept = v })",
     ""
    ),
    ("LIMIT: a borrowed view returned as Any", "def f(p: Ptr[Byte]) = Slice.borrowing(p, 4)(v => (v: Any))", ""),
    (
      "a borrowed view stored in a field typed for a view",
      "final class Kept { var kept: Option[Slice[Read]] = None }; def f(p: Ptr[Byte], h: Kept) = Slice.borrowing(p, 4)(v => { h.kept = Some(v) })",
      "cannot flow into capture set"
    )
  )

  private def nativeEffectLimits = List(
    ("LIMIT: a borrowed view kept in an IO returned from the function",
     "def f(p: Ptr[Byte]) = Slice.borrowing(p, 4)(v => cats.effect.IO(v.length))",
     ""
    )
  )

  private def effectEscapes = List(
    ("wiping view through Eff.succeed", "val x: Eff[Nothing, Slice[Write]] = acquire.wiping(v => Eff.succeed(v))", "outlives its scope"),
    ("wiping view through IO", "val x: Eff[Nothing, Slice[Write]] = acquire.wiping(v => IO.pure(v))", "outlives its scope"),
    ("wiping sub-view through Eff.succeed", "val x = acquire.wiping(v => Eff.succeed(v.drop(1)))", "outlives its scope"),
    ("wiping closure over the view", "val x = acquire.wiping(v => Eff.succeed(() => v(0)))", "outlives its scope"),
    (
      "wiping view stored in a Ref",
      "def f(ref: Ref[IO, Option[Slice[Read]]]): Eff[Nothing, Unit] = acquire.wiping(v => (ref.set(Some(v)): Eff[Nothing, Unit]))",
      "Found:    Some["
    ),
    ("useEff view through Eff.succeed", "val x: Eff[Nothing, Slice[Read]] = secret.useEff(v => Eff.succeed(v))", "outlives its scope"),
    ("useEff view through IO", "val x: Eff[Nothing, Slice[Read]] = secret.useEff(v => IO.pure(v))", "outlives its scope"),
    // Protected today by delegating to the non-inline `Secret.fill`; the row gates the contract, so
    // reimplementing `scoped` to allocate its own buffer cannot silently drop the protection.
    (
      "scoped view stashed by the closure",
      "def f(): Option[Slice[Write]] = { var stash: Option[Slice[Write]] = None; val _ = Secret.scoped(4)(v => stash = Some(v)); stash }",
      "cannot flow into capture set"
    ),
    ("POSITIVE: a copy outlives the borrow",
     "val x: Eff[Nothing, List[Byte]] = acquire.wiping(v => Eff.succeed(v.drop(1).toArray.toList))",
     ""
    ),
    ("POSITIVE: a read while the effect runs", "val x: Eff[Nothing, Int] = acquire.wiping(v => Eff.suspend(v.toArray.length))", ""),
    ("POSITIVE: an in-place write while the effect runs", "val x: Eff[Nothing, Unit] = acquire.wiping(v => Eff.suspend(v.update(0, 1)))", ""),
    (
      "POSITIVE: a chain of effects reading the view",
      "val x: Eff[Nothing, Int] = acquire.wiping(v => Eff.suspend(v(0)).flatMap(b => Eff.succeed(b + v.length)))",
      ""
    ),
    (
      "POSITIVE: forwarding the view to another reader",
      "def forward(s: Slice[Read]^): Eff[Nothing, Int] = Eff.suspend(s.length); val x = acquire.wiping(v => forward(v))",
      ""
    ),
    (
      "POSITIVE: a permission-polymorphic lender",
      "def lend[P <: Read, A](view: Slice[P])(f: Slice[P]^ => Eff[Nothing, A]): Eff[Nothing, A] = f(view); val x = lend(Slice.of(Array[Byte](1)): Slice[Read])(v => Eff.succeed(v.length))",
      ""
    ),
    // An inline method with a by-name parameter in a capture-checked library file crashes a
    // capture-checked caller (scala/scala3#26783): the library's inline surface must compile from one.
    (
      "POSITIVE: a capture-checked caller of the inline surface",
      "def p(x: String | Null): String = x.getOrElse(\"absent\"); def q(x: String | Null): Int = x.fold(0)(_.length); def u(x: String | Null): Option[String] = x.option; def r(s: Slice[Read]^): Int = s.readBE[Int](0) + s.readLE[Short](4); val d: Eff[Nothing, Int] = Eff.delay(Right(1)); val b: Eff[Nothing, Int] = Eff.blocking(Right(1))",
      ""
    )
  )

  private def nativeEscapeSource(body: String) =
    s"""package boilerplate
       |import scala.language.experimental.captureChecking
       |import scala.scalanative.unsafe.*
       |object CaptureEscape:
       |  $body
       |""".stripMargin

  private def readerEscapeSource(body: String) =
    s"""package rows
       |import scala.language.experimental.captureChecking
       |import boilerplate.*
       |object ReaderEscape:
       |  $body
       |""".stripMargin

  private def topLevelSource(body: String) =
    s"""import scala.language.experimental.captureChecking
       |import boilerplate.*
       |$body
       |""".stripMargin

  private def effectEscapeSource(body: String) =
    s"""package boilerplate.effect
       |import scala.language.experimental.captureChecking
       |import cats.effect.IO
       |import cats.effect.Ref
       |import boilerplate.Read
       |import boilerplate.Secret
       |import boilerplate.Slice
       |import boilerplate.Write
       |import boilerplate.nullable.*
       |object CaptureEscape:
       |  val acquire: IO[Slice[Write]] = IO(Slice.of(Array[Byte](1, 2, 3)))
       |  val secret = Secret.fill(4)(_ => ())
       |  $body
       |""".stripMargin

  // Diagnostics come back through the compiler's own SimpleReporter, not by capturing stdout: the
  // compiler loader has its own `scala.Console`, so redirection from here captures nothing. Each is
  // the compiler's Diagnostic, so its code is `msg.errorId.errorNumber`.
  private def compileRow(loader: ClassLoader, classpath: String, dest: File, source: File, options: List[String]) =
    val module = loader.loadClass("dotty.tools.dotc.Main$").getField("MODULE$").get(null)
    val reporterClass = loader.loadClass("dotty.tools.dotc.interfaces.SimpleReporter")
    val callbackClass = loader.loadClass("dotty.tools.dotc.interfaces.CompilerCallback")
    def call(on: Object, name: String): Object = on.getClass.getMethod(name).invoke(on)
    val collected = List.newBuilder[Reported]
    val handler = new java.lang.reflect.InvocationHandler:
      def invoke(proxy: Object, method: java.lang.reflect.Method, args: Array[Object]): Object =
        if method.getName == "report" then
          val d = args(0)
          val code = call(call(call(d, "msg"), "errorId"), "errorNumber").asInstanceOf[Int]
          val position = call(d, "position").asInstanceOf[java.util.Optional[Object]]
          val line = if position.isPresent then call(position.get, "line").asInstanceOf[Int] + 1 else -1
          val message = String.valueOf(call(d, "message"))
          // The run's closing count ("1 error found") is reported with no position; it is no row's.
          val summary = line == -1 && message.linesIterator.forall(_.matches("""\d+ (error|warning)s? found"""))
          if !summary then collected += Reported(code, line, message)
        null
    val reporter = java.lang.reflect.Proxy.newProxyInstance(loader, Array(reporterClass), handler)
    val process = module.getClass.getMethod("process", classOf[Array[String]], reporterClass, callbackClass)
    val args = (List("-classpath", classpath, "-d", dest.getAbsolutePath) ++ options :+ source.getAbsolutePath).toArray
    val _ = process.invoke(module, args, reporter, null)
    collected.result()
  end compileRow

  private def assertEscape(label: String, expected: String, output: String): Option[String] =
    if expected.isEmpty then if output.trim.isEmpty then None else Some(s"  - $label: expected a clean compile, got:\n${output.take(600)}")
    else if output.trim.isEmpty then Some(s"  - $label: expected the diagnostic to contain '$expected', but the compiler reported nothing")
    else if output.contains(expected) then None
    else Some(s"  - $label: expected the diagnostic to contain '$expected', got:\n${output.take(600)}")

  // Exactly the expected diagnostics, in order: each its code, its line and every fragment.
  private def assertExact(label: String, expected: List[(Int, Int, List[String])], reported: List[Reported]): Option[String] =
    val matches = reported.sizeIs == expected.size && reported.zip(expected).forall { case (r, (code, line, fragments)) =>
      r.code == code && r.line == line && fragments.forall(r.message.contains)
    }
    if matches then None
    else
      val shown = if reported.isEmpty then "nothing"
      else reported.map(r => s"E${r.code} at line ${r.line}: ${r.message.take(400)}").mkString("\n      ")
      val wanted =
        expected.map((code, line, fragments) => s"E$code at line $line with ${fragments.mkString("'", "', '", "'")}").mkString("; ")
      Some(s"  - $label: expected $wanted, got:\n      $shown")

end CompileFixtures
