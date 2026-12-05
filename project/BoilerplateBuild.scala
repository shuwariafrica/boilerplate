import sbt.*
import sbt.Keys.*
import sbt.plugins.JvmPlugin

import org.scalafmt.sbt.ScalafmtPlugin
import org.scalafmt.sbt.ScalafmtPlugin.autoImport.*
import sbtheader.HeaderPlugin
import sbtheader.HeaderPlugin.autoImport.*
import scalafix.sbt.ScalafixPlugin
import scalafix.sbt.ScalafixPlugin.autoImport.*
import xsbti.FileConverter

/** The build's own logic: the settings every published module takes, the `check`, `format` and
  * `testFull` gates, and the verification machinery for the capture-checked sources.
  */
object BoilerplateBuild extends AutoPlugin:

  override def requires: Plugins = JvmPlugin && ScalafmtPlugin && ScalafixPlugin && HeaderPlugin
  override def trigger: PluginTrigger = allRequirements

  object autoImport:

    // Capture-checking negatives cannot be suite rows: `typeCheckErrors` compiles its snippet in a
    // nested scope, where the language import is rejected and the body is never capture-checked.
    val checkCaptureEscapes =
      taskKey[Unit]("Compile each capture-checking escape in isolation and assert its exact diagnostic.")

    // scalafix withholds by content and scalafmt by path, so a newly capture-checked file can be
    // withheld from one and not the other, breaking `format`.
    val checkCaptureCheckedExclusions =
      taskKey[Unit]("Verify .scalafmt.conf's exclusion list matches the capture-checked sources on disk.")

    // An inline method with a by-name parameter in a capture-checked file crashes the compiler of
    // any capture-checked caller (scala/scala3#26783, open on 3.9.0); retire with that fix.
    val checkCaptureCheckedInline =
      taskKey[Unit]("Refuse an inline method with a by-name parameter in a capture-checked source.")

    /** Settings every published module takes. */
    def boilerplateModule: Seq[Setting[?]] =
      compilerSettings ++ scalafixSourceSettings ++ fileHeaderSettings ++ publishSettings ++
        List(testFrameworks += new TestFramework("munit.Framework"))
  end autoImport

  import autoImport.*

  override def projectSettings: Seq[Setting[?]] =
    List(scalafmtDetailedError := true, scalafmtPrintDiff := true) ++ fixtureSettings

  override def globalSettings: Seq[Setting[?]] =
    // `test` is `testQuick` on sbt 2 (sbt's own Defaults.scala: `test := testQuick.evaluated`), so on
    // a warm tree it runs only the suites affected by the last change and still reports success.
    // This alias is the full run: every suite on every platform, whatever the incremental state.
    addCommandAlias(
      "testFull",
      "boilerplate-aggregate/Test/testOnly *; boilerplate-aggregateJS/Test/testOnly *; boilerplate-aggregateNative/Test/testOnly *"
    ) ++
      addCommandAlias("format", "scalafixAll; scalafmtAll; scalafmtSbt; headerCreateAll") ++
      addCommandAlias(
        "check",
        "scalafixAll --check; scalafmtCheckAll; scalafmtSbtCheck; headerCheckAll; " +
          "checkCaptureCheckedExclusions; checkCaptureCheckedInline; checkCaptureEscapes"
      )

  private def compilerOptions = List(
    "-language:experimental.macros",
    "-language:higherKinds",
    "-language:implicitConversions",
    "-language:strictEquality",
    "-Xkind-projector",
    "-unchecked",
    "-deprecation",
    "-feature",
    "-explain",
    "-Wall",
    "-Yexplicit-nulls",
    "-Xcheck-macros",
    "-Yrequire-targetName",
    "-Ycheck-reentrant",
    "-Ycheck-mods",
    "-Werror"
  )

  private def compilerSettings = List(
    Compile / compile / scalacOptions ++= compilerOptions,
    Test / compile / scalacOptions ++= compilerOptions,
    Compile / doc / scalacOptions := Nil,
    Test / doc / scalacOptions := Nil
  )

  // Scalafix parses with scalameta, which cannot read `Slice^` and fails the whole pass on any file
  // carrying it. The compiler still checks the withheld files under the full flag set.
  private def scalafixSourceSettings = List(
    Compile / scalafix / unmanagedSources := (Compile / unmanagedSources).value.filterNot(captureChecked),
    Test / scalafix / unmanagedSources := (Test / unmanagedSources).value.filterNot(captureChecked)
  )

  private def fileHeaderSettings = List(
    headerLicense := {
      val start = startYear.value.get
      val current = java.time.Year.now.getValue
      val timeline = if start == current then s"$current" else s"$start, $current"
      Some(HeaderLicense.MIT(timeline, "Boilerplate contributors."))
    },
    headerEmptyLine := false
  )

  private def publishSettings = List(
    packageOptions += Package.ManifestAttributes(
      "Build-Jdk" -> System.getProperty("java.version"),
      "Specification-Title" -> name.value,
      "Specification-Version" -> Keys.version.value,
      "Implementation-Title" -> name.value
    ),
    publishTo := {
      val centralSnapshots = "https://central.sonatype.com/repository/maven-snapshots/"
      if version.value.toLowerCase.contains("snapshot") then Some("central-snapshots".at(centralSnapshots))
      else localStaging.value
    },
    pomIncludeRepository := (_ => false),
    publishMavenStyle := true
  )

  /** True for a source carrying the capture-checking language import - the predicate the
    * per-project scalafix withholding and the capture-checked source checks share.
    */
  def captureChecked(source: File): Boolean =
    source.getName.endsWith(".scala") &&
      IO.readLines(source).exists(line => line.trim.matches("""import (scala\.)?language\.experimental\.captureChecking"""))

  private def captureCheckedSources(root: File): Seq[File] =
    ((root / "modules") ** "*.scala").get().filter(captureChecked)

  private def relative(root: File, file: File): String =
    root.toPath.relativize(file.toPath).toString.replace('\\', '/')

  // The signatures of every `inline def` in `text` that take a by-name parameter (`=> T`, or the
  // pure `-> T`), each read from `inline def` to the `=` that opens its body at bracket depth 0.
  private def inlineByName(text: String): List[String] =
    """\binline\s+def\b""".r
      .findAllMatchIn(text)
      .map { start =>
        val from = start.start
        val end = Iterator
          .iterate((from, 0)) { (i, depth) =>
            text.charAt(i) match
              case '(' | '[' | '{' => (i + 1, depth + 1)
              case ')' | ']' | '}' => (i + 1, depth - 1)
              case _               => (i + 1, depth)
          }
          .find { (i, depth) =>
            i >= text.length ||
            (depth == 0 && text.charAt(i) == '=' && !text.startsWith("=>", i) && !text.startsWith("==", i))
          }
          .fold(text.length)(_._1)
        text.substring(from, end)
      }
      .filter(signature => """:\s*(=>|->)""".r.findFirstIn(signature).isDefined)
      .toList

  // Uncached deliberately: these tasks discover their inputs rather than declare them, so a cached
  // success would outlive the divergence they exist to catch.
  private def fixtureSettings: Seq[Def.Setting[?]] = List(
    LocalRootProject / checkCaptureCheckedExclusions := Def.uncached {
      val root = (LocalRootProject / baseDirectory).value
      val declared = IO
        .readLines(root / ".scalafmt.conf")
        .dropWhile(line => !line.startsWith("project.excludeFilters"))
        .takeWhile(line => !line.startsWith("]"))
        .flatMap(line => """"([^"]+)"""".r.findFirstMatchIn(line).map(_.group(1)))
        .toSet
      val present = captureCheckedSources(root).map(relative(root, _)).toSet
      if declared != present then
        sys.error(
          s"""|.scalafmt.conf's capture-checking exclusions are out of step with the sources:
              |  declared but not capture-checked: ${(declared -- present).toList.sorted.mkString(", ")}
              |  capture-checked but not declared: ${(present -- declared).toList.sorted.mkString(", ")}""".stripMargin
        )
    },
    LocalRootProject / checkCaptureCheckedInline := Def.uncached {
      val root = (LocalRootProject / baseDirectory).value
      val found = captureCheckedSources(root).flatMap { file =>
        inlineByName(IO.read(file)).map(signature => s"  ${relative(root, file)}: ${signature.linesIterator.next().trim}")
      }
      if found.nonEmpty then
        sys.error(
          s"""|An inline method with a by-name parameter sits in a capture-checked source, which crashes a
              |capture-checked caller's compile (scala/scala3#26783); make it non-inline or move it:
              |${found.mkString("\n")}""".stripMargin
        )
    },
    LocalRootProject / checkCaptureEscapes := Def.uncached {
      given FileConverter = fileConverter.value

      def classpathOf(cp: Seq[java.nio.file.Path]) =
        cp.map(_.toAbsolutePath.toString).mkString(java.io.File.pathSeparator)

      val nativeCp = classpathOf((LocalProject("boilerplateNative") / Test / fullClasspath).value.files)
      val effectCp = classpathOf((LocalProject("boilerplate-effect") / Test / fullClasspath).value.files)
      val loader = (LocalProject("boilerplate-effect") / scalaInstance).value.loaderCompilerOnly
      val work = (LocalRootProject / target).value / "capture-escapes"
      IO.delete(work)
      IO.createDirectory(work)

      def run(prefix: String, path: String, render: String => String, shapes: List[(String, String, String)]) =
        shapes.zipWithIndex.flatMap { case ((label, body, expected), index) =>
          val source = work / s"$prefix$index.scala"
          val dest = work / s"$prefix$index-out"
          IO.write(source, render(body))
          IO.createDirectory(dest)
          assertEscape(label, expected, compileEscape(loader, path, dest, source))
        }

      val failures = run("native", nativeCp, nativeEscapeSource, nativeEscapes) ++
        run("effect", effectCp, effectEscapeSource, effectEscapes)
      if failures.nonEmpty then sys.error(s"Capture-checking escape fixture failed:\n${failures.mkString("\n")}")
    }
  )

  // (label, source body, expected diagnostic fragment - empty means it must compile cleanly)
  private def nativeEscapes = List(
    ("borrowed view returned", "def f(p: Ptr[Byte]): Slice = Slice.borrowing(p, 4)(v => v)", "outlives its scope"),
    ("borrowed view in a container", "def f(p: Ptr[Byte]): List[Slice] = Slice.borrowing(p, 4)(v => List(v))", "outlives its scope"),
    ("re-sliced view returned", "def f(p: Ptr[Byte]): Slice = Slice.borrowing(p, 4)(v => v.take(2))", "outlives its scope"),
    ("chained re-slice returned", "def f(p: Ptr[Byte]): Slice = Slice.borrowing(p, 4)(v => v.drop(1).take(1))", "outlives its scope"),
    (
      "derived view inside an Either",
      "def f(p: Ptr[Byte]): Either[SliceError, Slice] = Slice.borrowing(p, 4)(v => v.sliceOrError(0, 2))",
      "outlives its scope"
    ),
    ("secret view re-sliced out of use", "def f: Slice = Secret.fill(4)(_ => ()).use(v => v.take(2))", "outlives its scope"),
    // `init` returns Unit, so the only way out is the closure - the shape a reader most easily takes
    // for safe, and the one an `inline` on `fill` would silently open.
    (
      "fill view stashed by the closure",
      "def f(): Option[Slice] = { var stash: Option[Slice] = None; val _ = Secret.fill(4)(v => stash = Some(v)); stash }",
      "cannot flow into capture set"
    )
  )

  private def effectEscapes = List(
    ("wiping view through Eff.succeed", "val x: Eff[Nothing, Slice] = acquire.wiping(v => Eff.succeed(v))", "outlives its scope"),
    ("wiping view through IO", "val x: Eff[Nothing, Slice] = acquire.wiping(v => IO.pure(v))", "outlives its scope"),
    ("useEff view through Eff.succeed", "val x: Eff[Nothing, Slice] = secret.useEff(v => Eff.succeed(v))", "outlives its scope"),
    ("useEff view through IO", "val x: Eff[Nothing, Slice] = secret.useEff(v => IO.pure(v))", "outlives its scope"),
    // Protected today by delegating to the non-inline `Secret.fill`; the row gates the contract, so
    // reimplementing `scoped` to allocate its own buffer cannot silently drop the protection.
    (
      "scoped view stashed by the closure",
      "def f(): Option[Slice] = { var stash: Option[Slice] = None; val _ = Secret.scoped(4)(v => stash = Some(v)); stash }",
      "cannot flow into capture set"
    ),
    (
      "POSITIVE: a copy outlives the borrow",
      "val x: Eff[Nothing, List[Byte]] = acquire.wiping(v => Eff.succeed(v.drop(1).toArray.toList))",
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

  private def effectEscapeSource(body: String) =
    s"""package boilerplate.effect
       |import scala.language.experimental.captureChecking
       |import cats.effect.IO
       |import boilerplate.Secret
       |import boilerplate.Slice
       |object CaptureEscape:
       |  val acquire: IO[Slice] = IO(Slice.of(Array[Byte](1, 2, 3)))
       |  val secret = Secret.fill(4)(_ => ())
       |  $body
       |""".stripMargin

  // Diagnostics come back through the compiler's own SimpleReporter, not by capturing stdout: the
  // compiler loader has its own `scala.Console`, so redirection from here captures nothing.
  private def compileEscape(loader: ClassLoader, classpath: String, dest: File, source: File): String =
    val module = loader.loadClass("dotty.tools.dotc.Main$").getField("MODULE$").get(null)
    val reporterClass = loader.loadClass("dotty.tools.dotc.interfaces.SimpleReporter")
    val callbackClass = loader.loadClass("dotty.tools.dotc.interfaces.CompilerCallback")
    val diagnosticClass = loader.loadClass("dotty.tools.dotc.interfaces.Diagnostic")
    val messageMethod = diagnosticClass.getMethod("message")
    val collected = new java.util.ArrayList[String]()
    val handler = new java.lang.reflect.InvocationHandler:
      def invoke(proxy: Object, method: java.lang.reflect.Method, args: Array[Object]): Object =
        if method.getName == "report" then collected.add(String.valueOf(messageMethod.invoke(args(0))))
        null
    val reporter = java.lang.reflect.Proxy.newProxyInstance(loader, Array(reporterClass), handler)
    val process = module.getClass.getMethod("process", classOf[Array[String]], reporterClass, callbackClass)
    val args = Array("-classpath", classpath, "-d", dest.getAbsolutePath, source.getAbsolutePath)
    val _ = process.invoke(module, args, reporter, null)
    collected.toArray.mkString("\n")
  end compileEscape

  private def assertEscape(label: String, expected: String, output: String): Option[String] =
    if expected.isEmpty then if output.trim.isEmpty then None else Some(s"  - $label: expected a clean compile, got:\n${output.take(600)}")
    else if output.trim.isEmpty then Some(s"  - $label: expected the diagnostic to contain '$expected', but the compiler reported nothing")
    else if output.contains(expected) then None
    else Some(s"  - $label: expected the diagnostic to contain '$expected', got:\n${output.take(600)}")

end BoilerplateBuild
