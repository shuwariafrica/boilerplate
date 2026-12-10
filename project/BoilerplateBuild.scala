import sbt.*
import sbt.Keys.*
import sbt.plugins.JvmPlugin

import org.scalafmt.sbt.ScalafmtPlugin
import org.scalafmt.sbt.ScalafmtPlugin.autoImport.*
import sbtheader.HeaderPlugin
import sbtheader.HeaderPlugin.autoImport.*
import scalafix.sbt.ScalafixPlugin
import scalafix.sbt.ScalafixPlugin.autoImport.*

/** The build's own logic: the settings every published module takes, the `format` and `testFull`
  * aliases, the `check` command over [[Checks]], and the verification machinery for the
  * capture-checked sources.
  */
object BoilerplateBuild extends AutoPlugin:

  override def requires: Plugins = JvmPlugin && ScalafmtPlugin && ScalafixPlugin && HeaderPlugin
  override def trigger: PluginTrigger = allRequirements

  object autoImport:

    // An inline method with a by-name parameter in a capture-checked file crashes the compiler of
    // any capture-checked caller (scala/scala3#26783, open on 3.9.0); retire with that fix.
    val checkCaptureCheckedInline =
      taskKey[Unit]("Refuse an inline method with a by-name parameter in a capture-checked source.")

    /** Settings every published module takes. */
    def boilerplateModule: Seq[Setting[?]] =
      compilerSettings ++ scalafixSettings ++ fileHeaderSettings ++ publishSettings ++
        List(testFrameworks += new TestFramework("munit.Framework"))
  end autoImport

  import autoImport.*

  override def projectSettings: Seq[Setting[?]] =
    List(scalafmtDetailedError := true, scalafmtPrintDiff := true) ++ fixtureSettings ++ Checks.settings ++
      CompileFixtures.settings

  override def globalSettings: Seq[Setting[?]] =
    // `test` is `testQuick` on sbt 2 (sbt's own Defaults.scala: `test := testQuick.evaluated`), so on
    // a warm tree it runs only the suites affected by the last change and still reports success.
    // This alias is the full run: every suite on every platform, whatever the incremental state.
    addCommandAlias(
      "testFull",
      "boilerplate-aggregate/Test/testOnly *; boilerplate-aggregateJS/Test/testOnly *; boilerplate-aggregateNative/Test/testOnly *"
    ) ++
      // scalafmt 3.11.5 reaches its fixed point on some files only at a second pass, which adds an end
      // marker the first pass's rewrap made due; one pass suffices once scalafmt is idempotent there.
      addCommandAlias("format", "scalafixAll; scalafmtAll; scalafmtAll; scalafmtSbt; headerCreateAll") ++
      List(commands ++= Checks.commands)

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

  // Scaladoc's site root defaults to ./docs, which holds the documentation site's pages; a test API takes one that
  // does not exist (a module's own API takes its options from DocsSite).
  private def compilerSettings = List(
    // Moves into sbt-shuwari once that plugin sets the Java target.
    scalacOptions ++= List("-java-output-version", "25"),
    Compile / compile / scalacOptions ++= compilerOptions,
    Test / compile / scalacOptions ++= compilerOptions,
    Test / doc / scalacOptions := List("-siteroot", (target.value / "no-site").getAbsolutePath)
  )

  // Main sources take a config of their own, which refuses Predef's by-name checks. Test extends Compile,
  // so it names the shared config, or it would take Compile's and refuse munit's `assert`.
  private def scalafixSettings = List(
    Compile / scalafixConfig := Some((LocalRootProject / baseDirectory).value / ".scalafix-main.conf"),
    Test / scalafixConfig := Some((LocalRootProject / baseDirectory).value / ".scalafix.conf")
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

  private def captureChecked(source: File): Boolean =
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

  // Uncached deliberately: the task discovers its inputs rather than declares them, so a cached
  // success would outlive the source it exists to catch.
  private def fixtureSettings: Seq[Def.Setting[?]] = List(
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
    }
  )

end BoilerplateBuild
