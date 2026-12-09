import sbt.*
import sbt.Keys.*
import sbt.plugins.JvmPlugin

/** The documentation site: the pages, with their `@NAME@` variables given values, built by Scaladoc
  * as a site with no API of its own, and beside it each published module's API on each platform it
  * is built for, under `api/<platform>/<module>`, from that module's own `doc`. Every project's
  * `apiURL` names its place there, so one module's API links to another's.
  */
object DocsSite extends AutoPlugin:

  override def requires: Plugins = JvmPlugin
  override def trigger: PluginTrigger = allRequirements

  object autoImport:
    val siteUrl = settingKey[Option[URI]]("Where the documentation site is served, if it is.")
    val docsVariables = settingKey[Map[String, String]]("The value of each `@NAME@` a page holds.")
    val generateSite = taskKey[File]("Assemble the documentation site.")

  import autoImport.*

  // `platform` is sbt's suffix for `%%`: `sjs1` on Scala.js, `native0.5` on Scala Native. The site's order and names.
  private val platforms = List("jvm" -> "JVM", "js" -> "Scala.js", "native" -> "Scala Native")

  private def platformName(p: String): String =
    if p.startsWith("sjs") then "js" else if p.startsWith("native") then "native" else "jvm"

  override def globalSettings: Seq[Setting[?]] = List(siteUrl := None)

  // The site's address as a directory, whether or not `siteUrl` ends in a slash, so each link resolves beneath it.
  private val root = Def.setting(siteUrl.value.map(s => if s.getPath.endsWith("/") then s else uri(s"$s/")))

  override def projectSettings: Seq[Setting[?]] = List(
    docsVariables := Map("VERSION" -> version.value) ++ root.value.map(s => "SITE" -> s.resolve("docs/").toString),
    apiURL := root.value.map(_.resolve(s"api/${platformName(platform.value)}/${moduleName.value}/")),
    // sbt names each module's API by its project (`-project`); Scaladoc runs no compiler plugin and warns at each, so
    // the platform's plugin the compile options carry is left out.
    Compile / doc / scalacOptions := (Compile / doc / scalacOptions).value.filterNot(_.startsWith("-Xplugin:")) ++ {
      val module = moduleName.value
      val shown = platforms.toMap.apply(platformName(platform.value))
      // Scaladoc matches a mapping against the path of a symbol's TASTy inside its jar, which sbt's API mappings, by
      // jar name, never match (sbt 2.1, `Opts.scala`); until they do, each package of a module this one depends on maps
      // to that module's place on the site.
      val mapped = packages.all(ScopeFilter(inDependencies(ThisProject, includeRoot = false))).value.flatten
      // A module's API is its own: Scaladoc's site root defaults to ./docs, so it names one that does not exist.
      List("-siteroot", (target.value / "no-site").getAbsolutePath, "-project-version", version.value) ++
        List("-project-footer", s"$module ${version.value} for $shown", "-groups", "-Ygenerate-inkuire") ++
        socialLinks(repository.value) ++
        sourceLinks(repository.value, sourceDirectories.value) ++
        Option.when(mapped.nonEmpty)(mapped.map((dir, api) => s"(.*/)?$dir/[^/]+::scaladoc3::$api").mkString("-external-mappings:", ",", ""))
    }
  )

  private val repository = Def.setting(scmInfo.value.map(_.browseUrl))

  private def github(repository: Option[URI]): Option[URI] = repository.filter(_.getHost == "github.com")

  // The repository's link, where it is on GitHub.
  private def socialLinks(repository: Option[URI]): List[String] =
    github(repository).toList.flatMap(r => List("-social-links", s"github::$r"))

  // Each definition's source on GitHub, at the commit built (the branch outside CI): only the project's own, under its
  // source directories, since a member inherited from a library has no source in this repository.
  private def sourceLinks(repository: Option[URI], directories: Seq[String]): List[String] =
    github(repository).toList.flatMap { r =>
      val repo = r.getPath.stripPrefix("/").stripSuffix("/")
      val at = sys.env.getOrElse("GITHUB_SHA", "main")
      Option.when(directories.nonEmpty)(directories.map(d => s"$d=github://$repo/$at#$d").mkString("-source-links:", ",", "")).toList
    }

  // The project's source directories that exist, relative to the build's root.
  private val sourceDirectories = Def.setting {
    val base = (LocalRootProject / baseDirectory).value
    (Compile / unmanagedSourceDirectories).value.filter(_.isDirectory).flatMap(d => IO.relativize(base, d)).map(_.replace('\\', '/'))
  }

  // Each package directory of this project's sources, with where its API is served.
  private val packages = Def.task {
    val roots = (Compile / unmanagedSourceDirectories).value
    val dirs = (Compile / unmanagedSources).value.flatMap(f => roots.flatMap(r => IO.relativize(r, f.getParentFile))).distinct
    apiURL.value.toList.flatMap(api => dirs.filter(_.nonEmpty).map(dir => (dir.replace('\\', '/'), api.toString)))
  }

  /** The settings of the project that assembles the site from its directory's `README.md`,
    * `sidebar.yml` and `_docs`.
    */
  def site: Seq[Setting[?]] = List(generateSite := Def.uncached(assemble.value))

  /** The page's lines with each `@NAME@` given its value, and each `line: problem` where a name has
    * none.
    */
  def substitute(page: File, variables: Map[String, String]): (Vector[String], List[String]) =
    val lines =
      IO.readLines(page).toVector.map(line => variables.foldLeft(line) { case (text, (key, value)) => text.replace(s"@$key@", value) })
    (lines, lines.indices.toList.flatMap(i => """@[A-Z_]+@""".r.findAllIn(lines(i)).map(v => s"${i + 1}: $v has no value")))

  /** Fails the task with `problems` under `heading`, without a stack trace. */
  def refuse(heading: String, problems: Seq[String]): Unit =
    if problems.nonEmpty then throw new MessageOnlyException(problems.mkString(s"$heading:\n  ", "\n  ", ""))

  private def render(from: File, to: File, variables: Map[String, String]): List[String] =
    val (lines, problems) = substitute(from, variables)
    IO.writeLines(to, lines)
    problems.map(p => s"$from:$p")

  private val published = Def.task(Option.unless((publish / skip).value)(thisProjectRef.value))

  private val api = Def.task((platformName(platform.value), moduleName.value, (Compile / doc).value))

  private val assemble: Def.Initialize[Task[File]] = Def.taskDyn {
    val refs = published.all(ScopeFilter(inAnyProject)).value.flatten
    // Asked for before any module's API is built.
    val address = root.value.getOrElse(throw new MessageOnlyException("The site needs `siteUrl`, where it is served."))
    Def.task {
      val docs = baseDirectory.value
      val variables = docsVariables.value
      val apis = api.all(ScopeFilter(inProjects(refs*))).value.sortBy(a => (platforms.indexWhere(_._1 == a._1), a._2))
      refuse("Module APIs", apis.collect { case (p, module, dir) if !(dir / "index.html").exists => s"$module on $p built no API" })
      val pages = target.value / "site-pages"
      IO.delete(pages)
      val readme = target.value / "readme" / "README.md"
      val sources = (docs / "_docs" * "*.md").get().map(page => (page, pages / "_docs" / page.getName)) :+ (docs / "README.md", readme)
      refuse("Documentation pages", sources.flatMap((from, to) => render(from, to, variables)))
      IO.copyFile(docs / "sidebar.yml", pages / "sidebar.yml")
      val listed = platforms.flatMap { (platform, shown) =>
        // Absolute: Scaladoc looks for a relative link among the site's own pages.
        val modules = apis.collect { case (`platform`, module, _) => s"- [$module](${address.resolve(s"api/$platform/$module/index.html")})" }
        Option.when(modules.nonEmpty)(modules.mkString(s"## $shown\n\n", "\n", "\n"))
      }
      IO.write(pages / "_docs" / "api.md", listed.mkString("---\ntitle: API reference\n---\n\n# API reference\n\n", "\n", ""))

      // Scaladoc builds a site from its root's pages; an input directory holding no TASTy gives it no API to add.
      val site = target.value / "site"
      val none = target.value / "site-no-api"
      IO.delete(Seq(site, none))
      IO.createDirectories(Seq(site, none))
      val name = repository.value.fold(address.getPath)(_.getPath).stripSuffix("/").split('/').last
      val options =
        List("-project", name, "-project-version", version.value, "-project-footer", s"$name ${version.value}") ++
          List("-siteroot", pages.getAbsolutePath) ++ socialLinks(repository.value) :+ none.getAbsolutePath
      // sbt's compilers hold an analysing compiler, whose `doc` runs Scaladoc; sbt's own compile matches it so.
      (Compile / doc / compilers).value.scalac match
        case scaladoc: sbt.internal.inc.AnalyzingCompiler =>
          scaladoc.doc(Nil, Nil, fileConverter.value, site.toPath, options, maxErrors.value, streams.value.log)
        case other => throw new MessageOnlyException(s"Scaladoc runs on sbt's analysing compiler, not ${other.getClass.getName}")
      apis.foreach((platform, module, dir) => IO.copyDirectory(dir, site / "api" / platform / module))
      IO.write(
        site / "index.html",
        s"""<!doctype html><title>$name</title><meta http-equiv="refresh" content="0; url=docs/index.html"><a href="docs/index.html">$name</a>""" + "\n"
      )
      streams.value.log.info(s"Documentation site assembled at ${site.getAbsolutePath}")
      // The workflow reads the paths from here rather than knowing the build's target layout.
      sys.env.get("GITHUB_OUTPUT").foreach { file =>
        IO.append(new File(file), s"site_dir=${site.getAbsolutePath}\nreadme_path=${readme.getAbsolutePath}\n")
      }
      site
    }
  }
end DocsSite
