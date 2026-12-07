import sbt.*
import sbt.Keys.*
import sbt.plugins.JvmPlugin

import mdoc.MdocPlugin
import mdoc.MdocPlugin.autoImport.*
import sbtunidoc.BaseUnidocPlugin.autoImport.*
import sbtunidoc.ScalaUnidocPlugin

/** The documentation site: mdoc renders the `_docs` pages and the README source, unidoc documents
  * the JVM modules, and Scaladoc builds both into one static site under `target/site`.
  */
object DocsSite extends AutoPlugin:

  override def requires: Plugins = JvmPlugin && MdocPlugin && ScalaUnidocPlugin
  override def trigger: PluginTrigger = noTrigger

  object autoImport:
    val siteUrl = settingKey[String]("Where the documentation site is served.")
    val preprocessDocs = taskKey[File]("Render the pages and the README source, and copy the site's other files.")
    val generateSite = taskKey[File]("Assemble the documentation site.")

  import autoImport.*

  private val renderedReadme = Def.setting((ThisProject / target).value / "readme" / "README.md")

  // The pages, then the files Scaladoc reads from the site root as they are.
  private val processPages: Def.Initialize[Task[File]] = Def.task {
    val _ = (Compile / mdoc).toTask("").value
    val docsRoot = (ThisProject / baseDirectory).value
    val siteRoot = mdocOut.value.getParentFile
    List("sidebar.yml", "rootdoc.md").foreach(name => IO.copyFile(docsRoot / name, siteRoot / name))
    siteRoot
  }

  // The repo-root README is this render, committed by the release workflow; the source stays under `docs` so a
  // render never replaces its own variables. It is written outside the site root, which Scaladoc would publish.
  private val processReadme: Def.Initialize[Task[File]] = Def.taskDyn {
    val source = (ThisProject / baseDirectory).value / "README.md"
    val out = renderedReadme.value
    Def.task {
      val _ = (Compile / mdoc).toTask(s" --in ${source.getAbsolutePath} --out ${out.getAbsolutePath}").value
      out
    }
  }

  override def projectSettings: Seq[Setting[?]] = List(
    siteUrl := "https://dev.shuwari.africa/boilerplate/",
    mdocIn := (ThisProject / baseDirectory).value / "_docs",
    mdocOut := target.value / "docs" / "_docs",
    mdocVariables := Map("VERSION" -> version.value, "SITE" -> s"${siteUrl.value}docs/", "API" -> siteUrl.value),
    mdocExtraArguments := List("--no-link-hygiene"),
    preprocessDocs := Def.uncached {
      val site = processPages.value
      val _ = processReadme.value
      site
    },
    Compile / unidoc := (Compile / unidoc).dependsOn(preprocessDocs).value,
    Compile / doc / scalacOptions ++= Def.uncached {
      val siteRoot = preprocessDocs.value
      val revision = sys.env.getOrElse("GITHUB_SHA", "main")
      List(
        "-project",
        "boilerplate",
        "-project-version",
        version.value,
        "-project-url",
        siteUrl.value,
        "-project-footer",
        s"boilerplate ${version.value}",
        "-siteroot",
        siteRoot.getAbsolutePath,
        "-doc-root-content",
        (siteRoot / "rootdoc.md").getAbsolutePath,
        "-social-links",
        "github::https://github.com/shuwariafrica/boilerplate",
        "-source-links",
        s"github://shuwariafrica/boilerplate/$revision",
        "-groups",
        "-Ygenerate-inkuire"
      )
    },
    generateSite := Def.uncached {
      val api = (Compile / unidoc).value.headOption.getOrElse(target.value / "unidoc")
      val site = target.value / "site"
      IO.delete(site)
      IO.copyDirectory(api, site)
      streams.value.log.info(s"Documentation site assembled at ${site.getAbsolutePath}")
      // The workflow reads the paths from here rather than knowing the build's target layout.
      sys.env.get("GITHUB_OUTPUT").foreach { file =>
        IO.append(new File(file), s"site_dir=${site.getAbsolutePath}\nreadme_path=${renderedReadme.value.getAbsolutePath}\n")
      }
      site
    }
  )
end DocsSite
