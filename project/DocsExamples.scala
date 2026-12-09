import java.util.Optional

import scala.jdk.OptionConverters.*

import sbt.*
import sbt.Keys.*

/** Compiles the Scala blocks of documentation pages as test sources of the project that enables it,
  * so they compile on each platform that project is built for. Each block becomes a source of its
  * own in `package docs.<page>`, its lines where they stand on the page and the page's earlier
  * imports on its fence's line, so a compiler error names the page and its own line, and the block
  * sees the page's definitions as files of one package do, an opaque type opaque. A page's
  * stand-ins for what it leaves to its reader are ordinary test sources in that package. A block
  * whose fence reads `scala sbt` holds build definition lines and is not compiled; each coordinate
  * in it of this build's organisation must name a module this build publishes, and every `@NAME@`
  * on the page must have a value.
  */
object DocsExamples extends AutoPlugin:

  override def requires: Plugins = DocsSite
  override def trigger: PluginTrigger = noTrigger

  object autoImport:
    val docsPages = settingKey[Seq[File]]("The pages whose Scala blocks compile as this project's test sources.")

  import autoImport.*
  import DocsSite.autoImport.docsVariables

  override def projectSettings: Seq[Setting[?]] = List(
    docsPages := Nil,
    // A block re-imports the page's earlier imports, as a reader copying it would, so most go unused there; every
    // other warning is the reader's too.
    Test / scalacOptions += "-Wconf:id=E198&msg=unused import&src=.*/src_managed/test/docs/.*:s",
    Test / sourceGenerators += Def.task {
      // Uncached: the task reads the pages rather than declares them, so a cached result would outlive an edit.
      Def.uncached {
        val published = coordinate.all(ScopeFilter(inAnyProject)).value.flatten.toSet
        // What the build itself depends on is a module that exists too, the organisation's other libraries among them.
        val known = libraryDependencies.all(ScopeFilter(inAnyProject)).value.flatten.map(m => (m.organization, m.name)).toSet
        val out = generated.value
        IO.delete(out)
        val pages = docsPages.value
        DocsSite.refuse(
          "Documentation pages",
          // Two pages of one package would write one block's source over the other's.
          pages.groupBy(name).toList.collect { case (n, same) if same.length > 1 => s"${same.mkString(", ")} share the package docs.$n" }
        )
        pages.flatMap { page =>
          val (sources, problems) = DocsExamples.sources(page, name(page), docsVariables.value, published, known)
          DocsSite.refuse("Documentation examples", problems.map(p => s"$page:$p"))
          sources.map { (line, source) =>
            val file = out / s"${name(page)}_$line.scala"
            IO.write(file, source)
            file
          }
        }
      }
    }.taskValue,
    // A diagnostic in a block names the page: the block's lines stand at the page's.
    Test / sourcePositionMappers := Def.uncached {
      val out = generated.value.getAbsoluteFile
      val pages = docsPages.value.map(p => name(p) -> p.getAbsoluteFile).toMap
      val block = """(.+)_\d+\.scala""".r
      (Test / sourcePositionMappers).value :+ { (p: xsbti.Position) =>
        p.sourceFile.toScala.filter(_.getAbsoluteFile.getParentFile == out).map(_.getName).flatMap {
          case block(n) => pages.get(n).map(onPage(p, _))
          case _        => None
        }
      }
    }
  )

  private def name(page: File): String = page.base.filter(_.isLetterOrDigit).toLowerCase

  private val generated = Def.setting((Test / sourceManaged).value / "docs")

  private val coordinate =
    Def.task(if (publish / skip).value then None else Some((organization.value, moduleName.value)))

  private def onPage(p: xsbti.Position, page: File): xsbti.Position = new xsbti.Position:
    override def line(): Optional[Integer] = p.line()
    override def lineContent(): String = p.lineContent()
    override def offset(): Optional[Integer] = p.offset()
    override def pointer(): Optional[Integer] = p.pointer()
    override def pointerSpace(): Optional[String] = p.pointerSpace()
    override def sourcePath(): Optional[String] = Optional.of(page.getPath)
    override def sourceFile(): Optional[File] = Optional.of(page)
    override def startOffset(): Optional[Integer] = p.startOffset()
    override def endOffset(): Optional[Integer] = p.endOffset()
    override def startLine(): Optional[Integer] = p.startLine()
    override def startColumn(): Optional[Integer] = p.startColumn()
    override def endLine(): Optional[Integer] = p.endLine()
    override def endColumn(): Optional[Integer] = p.endColumn()

  // A fence: three or more backticks or tildes, then the block's language.
  private val fence = """\s*(`{3,}|~{3,})\s*(.*)""".r

  /** Each Scala block as a source, by the line of its fence, and each problem as `line: what`. */
  def sources(
    page: File,
    name: String,
    variables: Map[String, String],
    published: Set[(String, String)],
    known: Set[(String, String)]): (List[(Int, String)], List[String]) =
    val (lines, unknown) = DocsSite.substitute(page, variables)
    // Each block's fence line (0-based), the range of its lines, its words after the fence, and whether it closes.
    val fenced = Iterator
      .unfold(0) { from =>
        val open = lines.indexWhere(fence.matches, from)
        Option.when(open >= 0) {
          val fence(marks, info) = lines(open): @unchecked
          val close = lines.indexWhere(l => l.trim.startsWith(marks) && l.trim.forall(_ == marks.head), open + 1)
          val end = if close < 0 then lines.length else close
          ((open, open + 1 until end, info.trim.split("\\s+").toList, close >= 0), end + 1)
        }
      }
      .toList
    val blocks = fenced.filter(_._3.headOption.contains("scala"))
    val builds = blocks.filter(_._3.contains("sbt"))
    val code = blocks.filterNot(_._3.contains("sbt"))
    val sources = code.zipWithIndex.map { case ((at, range, _, _), k) =>
      val carried = code.take(k).flatMap(b => imports(b._2.map(lines).toList))
      val body = lines.indices.map { i =>
        if i == 0 then s"package docs.`$name`" else if i == at then carried.mkString("; ") else if range.contains(i) then lines(i) else ""
      }
      (at + 1, body.mkString("", "\n", "\n"))
    }
    val ours = published.map(_._1)
    val problems =
      builds.flatMap(_._2).flatMap { i =>
        """"([^"]+)"\s*%%%?\s*"([^"]+)"""".r
          .findAllMatchIn(lines(i))
          .map(m => (m.group(1), m.group(2)))
          .filter((organization, _) => ours.contains(organization))
          .filterNot(c => published(c) || known(c))
          .map((organization, module) => s"${i + 1}: \"$organization\" %% \"$module\" is no module this build publishes")
      } ++ unknown ++
        fenced.filterNot(_._4).map(b => s"${b._1 + 1}: the block opened here does not close") ++
        Option.when(blocks.exists(_._1 == 0))("1: a block opens on the page's first line, which holds the package").toList
    (sources, problems)
  end sources

  private val language = """import (scala\.)?language\..*""".r

  // A block's top-level imports but its language imports, which are each file's own.
  private def imports(block: List[String]): List[String] =
    block.filter(line => line.startsWith("import ") && !language.matches(line))

end DocsExamples
