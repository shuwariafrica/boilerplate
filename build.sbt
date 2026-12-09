scalaVersion := scala3
organization := "africa.shuwari"
description := "Scala 3 building blocks for the JVM, Scala.js and Scala Native: validated opaque types, typed errors, " +
  "byte views and secrets, wire codecs, C-binding support and a typed error channel over cats-effect."
startYear := Some(2025)
homepage := Some(uri("https://github.com/shuwariafrica/boilerplate"))
semanticdbEnabled := true
licenses := List("MIT" -> uri("https://opensource.org/licenses/MIT"))
scmInfo := Some(
  ScmInfo(
    uri("https://github.com/shuwariafrica/boilerplate"),
    "scm:git:https://github.com/shuwariafrica/boilerplate.git",
    Some("scm:git:git@github.com:shuwariafrica/boilerplate.git")
  )
)

Shuwari.organisationSettings

siteUrl := Some(uri("https://dev.shuwari.africa/boilerplate/"))

def scala3 = "3.9.0"
val `cats-effect` = Def.setting("org.typelevel" %% "cats-effect" % "3.7.1")
val `cats-effect-laws` = Def.setting("org.typelevel" %% "cats-effect-laws" % "3.7.1")
val `cats-effect-testkit` = Def.setting("org.typelevel" %% "cats-effect-testkit" % "3.7.1")
val fs2 = Def.setting("co.fs2" %% "fs2-core" % "3.16.0")
val munit = Def.setting("org.scalameta" %% "munit" % "1.3.6")
val `munit-cats-effect` = Def.setting("org.typelevel" %% "munit-cats-effect" % "2.2.1")
val `munit-scalacheck` = Def.setting("org.scalameta" %% "munit-scalacheck" % "1.3.1")
val `scala-java-time` = Def.setting("io.github.cquiroz" %% "scala-java-time" % "2.11.0")
val scalacheck = Def.setting("org.scalacheck" %% "scalacheck" % "1.20.0")

val testDependencies = Def.setting(
  List(munit.value % Test, `munit-scalacheck`.value % Test, `scala-java-time`.value % Test)
)

val boilerplate =
  projectMatrix
    .in(file("modules/core"))
    .settings(boilerplateModule)
    .settings(libraryDependencies ++= testDependencies.value)
    .jvmPlatform(Seq(scala3))
    .jsPlatform(Seq(scala3))
    .snxPlatform(Seq(scala3))

val `boilerplate-effect` =
  projectMatrix
    .in(file("modules/effect"))
    .dependsOn(boilerplate)
    .settings(boilerplateModule)
    .settings(libraryDependencies ++= testDependencies.value)
    .settings(libraryDependencies += `cats-effect`.value)
    .settings(libraryDependencies += `cats-effect-testkit`.value % Test)
    .settings(libraryDependencies += `munit-cats-effect`.value % Test)
    .jvmPlatform(Seq(scala3))
    .jsPlatform(Seq(scala3))
    .snxPlatform(Seq(scala3))

val `boilerplate-fs2` =
  projectMatrix
    .in(file("modules/fs2"))
    .dependsOn(`boilerplate-effect`)
    .settings(boilerplateModule)
    .settings(libraryDependencies ++= testDependencies.value)
    .settings(libraryDependencies += fs2.value)
    .settings(libraryDependencies += `munit-cats-effect`.value % Test)
    .jvmPlatform(Seq(scala3))
    .jsPlatform(Seq(scala3))
    .snxPlatform(Seq(scala3))

val `boilerplate-testkit` =
  projectMatrix
    .in(file("modules/testkit"))
    .dependsOn(boilerplate)
    .settings(boilerplateModule)
    .settings(libraryDependencies ++= testDependencies.value)
    .settings(libraryDependencies += `munit-scalacheck`.value)
    .jvmPlatform(Seq(scala3))
    .jsPlatform(Seq(scala3))
    .snxPlatform(Seq(scala3))

val `boilerplate-effect-testkit` =
  projectMatrix
    .in(file("modules/effect-testkit"))
    .dependsOn(`boilerplate-effect`)
    .settings(boilerplateModule)
    .settings(libraryDependencies ++= testDependencies.value)
    .settings(libraryDependencies += `cats-effect`.value)
    .settings(libraryDependencies += `cats-effect-laws`.value)
    .settings(libraryDependencies += `cats-effect-testkit`.value)
    .settings(libraryDependencies += scalacheck.value)
    .settings(libraryDependencies += `munit-cats-effect`.value % Test)
    .jvmPlatform(Seq(scala3))
    .jsPlatform(Seq(scala3))
    .snxPlatform(Seq(scala3))

// Unpublished: a consumer outside `boilerplate`, built against its packaged jar, whose tests hold
// the comparisons `TypedError` admits and the construction doors as consumers meet them, and every
// page's examples, compiled on each platform the page is for.
val `boilerplate-consumer` =
  projectMatrix
    .in(file("modules/consumer"))
    .dependsOn(boilerplate, `boilerplate-fs2` % Test, `boilerplate-testkit` % Test, `boilerplate-effect-testkit` % Test)
    .enablePlugins(DocsExamples)
    .settings(boilerplateModule)
    .settings(libraryDependencies ++= testDependencies.value)
    .settings(publish / skip := true)
    // A reader's program builds as a reader's build does: the compiler's reentrancy check, the library's discipline for
    // its own global state, refuses an `IOApp` the pages show, and it reports with no source a filter could name.
    .settings(Test / compile / scalacOptions -= "-Ycheck-reentrant")
    .settings(docsPages := {
      val docs = (LocalRootProject / baseDirectory).value / "docs"
      (docs / "README.md") +: (docs / "_docs" * "*.md").get().filterNot(_.getName == "native-interop.md")
    })
    .jvmPlatform(Seq(scala3))
    .jsPlatform(Seq(scala3))
    .snxPlatform(
      Seq(scala3),
      Seq.empty,
      _.dependsOn(`boilerplate-native` % Test)
        .settings(docsPages += (LocalRootProject / baseDirectory).value / "docs" / "_docs" / "native-interop.md")
    )

val `boilerplate-native` =
  project
    .in(file("modules/native"))
    .enablePlugins(SNXPlugin)
    .settings(boilerplateModule)
    .settings(libraryDependencies ++= testDependencies.value)
    .settings(SNX.classified := true)

// An unpublished project, so its check runs as a test binary of its own (CHeldBufferSuite says why).
val `boilerplate-c-held-buffers` =
  project
    .in(file("modules/c-held-buffers"))
    .enablePlugins(SNXPlugin)
    .dependsOn(boilerplate.snxNative(scala3))
    .settings(boilerplateModule)
    .settings(libraryDependencies ++= testDependencies.value)
    .settings(publish / skip := true)

// Unpublished for the same reason: the stop flag's check needs a process of its own (CHeldStopFlagSuite).
val `boilerplate-c-held-stop-flags` =
  project
    .in(file("modules/c-held-stop-flags"))
    .enablePlugins(SNXPlugin)
    .dependsOn(boilerplate.snxNative(scala3))
    .settings(boilerplateModule)
    .settings(libraryDependencies ++= testDependencies.value)
    .settings(publish / skip := true)

// Unpublished for the same reason: text only C reads during a call, and C's own text table as the control, under the
// heap of a process of its own (CHeldTextSuite).
val `boilerplate-c-held-texts` =
  project
    .in(file("modules/c-held-texts"))
    .enablePlugins(SNXPlugin)
    .dependsOn(boilerplate.snxNative(scala3))
    .settings(boilerplateModule)
    .settings(libraryDependencies ++= testDependencies.value)
    .settings(publish / skip := true)
    .settings(nativeTestHeap := "64m")

// Unpublished for the same reason: grown buffers only C holds (CHeldGrownBufferSuite).
val `boilerplate-c-held-grown-buffers` =
  project
    .in(file("modules/c-held-grown-buffers"))
    .enablePlugins(SNXPlugin)
    .dependsOn(boilerplate.snxNative(scala3))
    .settings(boilerplateModule)
    .settings(libraryDependencies ++= testDependencies.value)
    .settings(publish / skip := true)
    .settings(nativeTestHeap := "64m")

// Unpublished, so its registries fill to Capacity in a process of its own, whose heap cap is about twice
// the binary's measured peak resident set (1.56 GiB).
val `boilerplate-callback-capacity` =
  project
    .in(file("modules/callback-capacity"))
    .enablePlugins(SNXPlugin)
    .dependsOn(boilerplate.snxNative(scala3))
    .settings(boilerplateModule)
    .settings(libraryDependencies ++= testDependencies.value)
    .settings(publish / skip := true)
    .settings(nativeTestHeap := "3g")

// Unpublished: a program using EnumSet with no test framework, which links the Formatter itself, so that
// checkFormatterFree sees only what EnumSet links.
val `boilerplate-formatter-free` =
  project
    .in(file("modules/formatter-free"))
    .enablePlugins(SNXPlugin)
    .dependsOn(boilerplate.snxNative(scala3))
    .settings(boilerplateModule)
    .settings(publish / skip := true)
    .settings(SNX.deliverable := Executable)
    .settings(FormatterFree.settings)

// The documentation site: the pages, and beside them each published module's API on each platform.
val docs =
  project
    .in(file("docs"))
    .settings(publish / skip := true)
    .settings(DocsSite.site)

val `boilerplate-aggregate` =
  projectMatrix
    .in(file("."))
    .settings(publish / skip := true)
    .jvmPlatform(Seq(scala3))
    .jsPlatform(Seq(scala3))
    .snxPlatform(
      Seq(scala3),
      Seq.empty,
      _.aggregate(
        `boilerplate-native`,
        `boilerplate-c-held-buffers`,
        `boilerplate-c-held-stop-flags`,
        `boilerplate-c-held-texts`,
        `boilerplate-c-held-grown-buffers`,
        `boilerplate-callback-capacity`
      )
    )
    .aggregate(boilerplate)
    .aggregate(`boilerplate-effect`)
    .aggregate(`boilerplate-fs2`)
    .aggregate(`boilerplate-testkit`)
    .aggregate(`boilerplate-effect-testkit`)
    .aggregate(`boilerplate-consumer`)
