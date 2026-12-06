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
      addCommandAlias("format", "scalafixAll; scalafmtAll; scalafmtSbt; headerCreateAll") ++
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
    }
  )

end BoilerplateBuild
