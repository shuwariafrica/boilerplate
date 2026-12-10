import sbt.*
import sbt.Keys.*

/** The checks a change must pass. `check` runs every one and names each that failed; CI's analysis
  * job runs each as its own step, and `checkWorkflow` refuses a workflow whose steps differ from
  * this list, so a check cannot be added to one and not the other.
  */
object Checks:

  /** `id` is the CI step's id; `what` names the check in its step and in each failure report. */
  final case class Check(id: String, what: String, command: String)

  val all: List[Check] = List(
    Check("formatting", "formatting", "scalafmtCheckAll; scalafmtSbtCheck"),
    Check("linting", "linting", "scalafixAll --check"),
    Check("headers", "file headers", "headerCheckAll"),
    Check("inline", "inline by-name parameters in capture-checked sources", "checkCaptureCheckedInline"),
    Check("fixtures", "the compile fixtures", "checkCompileFixtures"),
    Check("scripts", "the shell scripts", "checkScripts"),
    Check("workflow", "the analysis steps against project/Checks.scala", "checkWorkflow")
  )

  val checkWorkflow =
    taskKey[Unit]("Verify the CI analysis job runs one step per check and reports every one.")

  val checkScripts =
    taskKey[Unit]("Run ShellCheck and shfmt, configured by .shellcheckrc and .editorconfig, over the CI scripts.")

  private val workflowPath = ".github/workflows/build.yml"
  private val job = "static_analysis"
  private val reporter = ".github/scripts/report-checks.sh"
  // `release` is not among them: it is a copy of the organisation's common release script, fixed there.
  private val scripts = ".github/scripts"
  // Tools CI puts on PATH, named as the command they stand in for, so without an extension.
  private val tools = "project/scripts"

  private def stepName(c: Check): String = s"Check ${c.what}"
  private def stepRun(c: Check): String = s"""sbt --server "${c.command}""""
  private def reportRun: String =
    (reporter :: all.map(c => s""""${c.what}=$${{ steps.${c.id}.outcome }}"""")).mkString(" ")

  def commands: Seq[Command] = List(check, begin, failed, report)

  def settings: Seq[Def.Setting[?]] = List(
    LocalRootProject / checkWorkflow := Def.uncached {
      val file = (LocalRootProject / baseDirectory).value / workflowPath
      val problems = workflowProblems(IO.read(file))
      if problems.nonEmpty then
        sys.error(problems.mkString(s"$workflowPath does not match the checks in project/Checks.scala:\n  ", "\n  ", ""))
    },
    LocalRootProject / checkScripts := Def.uncached {
      val root = (LocalRootProject / baseDirectory).value
      val ci = IO.listFiles(root / scripts).filter(_.getName.endsWith(".sh")).toList
      val stand = Path.allSubpaths(root / tools).collect { case (f, _) if f.isFile => f }.toList
      if ci.isEmpty then sys.error(s"no scripts under $scripts")
      val files = (ci ++ stand).map(_.getAbsolutePath).sorted
      val failed = List(List("shellcheck"), List("shfmt", "-d")).flatMap { tool =>
        val code =
          try scala.sys.process.Process(tool ++ files, root).!
          catch case _: java.io.IOException => sys.error(s"${tool.head} is not installed")
        Option.when(code != 0)(s"${tool.head} exited $code")
      }
      if failed.nonEmpty then sys.error(failed.mkString("Shell scripts failed: ", "; ", ""))
    }
  )

  // Each check runs behind a failure wall with its own failure handler, so a failing check is
  // recorded and the next one still runs; the report then fails the command when any did, which
  // the sbt client turns into a non-zero exit.
  private val failedIds = AttributeKey[List[String]]("boilerplateChecksFailed")
  private val savedOnFailure = AttributeKey[Option[Exec]]("boilerplateChecksOnFailure")
  private val Begin = "boilerplateCheckBegin"
  private val Failed = "boilerplateCheckFailed"
  private val Report = "boilerplateCheckReport"

  private val check = Command.command("check", "Runs every check and names each that failed.", "") { s =>
    val queue = all.flatMap(c => List(s"$Begin ${c.id}", c.command, BasicCommandStrings.FailureWall)) :+ Report
    s.copy(remainingCommands = queue.map(Exec(_, s.source)) ++ s.remainingCommands)
      .put(savedOnFailure, s.onFailure)
      .put(failedIds, Nil)
  }

  private val begin = Command.single(Begin) { (s, id) =>
    s.copy(onFailure = Some(Exec(s"$Failed $id", s.source)))
  }

  private val failed = Command.single(Failed) { (s, id) =>
    s.update(failedIds)(_.getOrElse(Nil) :+ id)
  }

  private val report = Command.command(Report) { s =>
    val failures = all.filter(c => s.get(failedIds).getOrElse(Nil).contains(c.id))
    val restored = s.copy(onFailure = s.get(savedOnFailure).flatten).remove(savedOnFailure).remove(failedIds)
    if failures.isEmpty then
      restored.log.info(s"All ${all.size} checks passed.")
      restored
    else
      failures.foreach(c => restored.log.error(s"Failed: ${c.what} (${c.command})"))
      restored.log.error(s"${failures.size} of ${all.size} checks failed.")
      restored.fail
  }

  // A line-level reading of the one job, not a YAML parse: any layout it does not recognise is
  // reported as a mismatch, so the guard fails closed.
  final private case class Step(fields: Map[String, String])

  private def jobLines(text: String): List[String] =
    text.linesIterator.toList
      .dropWhile(_ != s"  $job:")
      .drop(1)
      .takeWhile(line => line.isEmpty || line.startsWith("   "))

  private def steps(lines: List[String]): List[Step] =
    val starts = lines.zipWithIndex.collect { case (line, i) if line.startsWith("      - ") => i }
    starts.zip(starts.drop(1) :+ lines.size).map { (from, until) =>
      val body = lines.slice(from, until).updated(0, "        " + lines(from).drop(8))
      val fields = body.zipWithIndex.collect {
        case (line, i) if line.startsWith("        ") && !line.startsWith("         ") && line.contains(":") =>
          val key = line.trim.takeWhile(_ != ':')
          val value = line.trim.drop(key.length + 1).trim
          val block =
            if value == "|" then body.drop(i + 1).takeWhile(l => l.isEmpty || l.startsWith("          ")).map(_.trim).mkString("\n")
            else value
          key -> block
      }
      Step(fields.toMap)
    }
  end steps

  private def normalised(run: String): String = run.replace("\\\n", " ").split("\\s+").filter(_.nonEmpty).mkString(" ")

  private def workflowProblems(text: String): List[String] =
    val jobSteps = steps(jobLines(text))
    if jobSteps.isEmpty then List(s"no job `$job` with steps")
    else
      val checks = jobSteps.filter(_.fields.contains("continue-on-error"))
      val ids = checks.map(_.fields.getOrElse("id", "<no id>"))
      val order =
        if ids == all.map(_.id) then Nil
        else List(s"check steps are [${ids.mkString(", ")}]; expected [${all.map(_.id).mkString(", ")}]")
      val each = all.flatMap { c =>
        checks.find(_.fields.get("id").contains(c.id)).toList.flatMap { st =>
          List(
            Option.when(st.fields.get("name") != Some(stepName(c)))(s"step `${c.id}`: name must be `${stepName(c)}`"),
            Option.when(st.fields.get("continue-on-error") != Some("true"))(s"step `${c.id}`: continue-on-error must be true"),
            Option.when(st.fields.get("run").map(normalised) != Some(stepRun(c)))(s"step `${c.id}`: run must be `${stepRun(c)}`")
          ).flatten
        }
      }
      val reports = jobSteps.filter(_.fields.get("if").contains("always()"))
      val reportProblems = reports match
        case List(r) =>
          if r.fields.get("run").map(normalised) == Some(reportRun) then Nil
          else List(s"report step: run must be `$reportRun`")
        case _ => List(s"expected one `if: always()` step that reports the checks, found ${reports.size}")
      order ++ each ++ reportProblems
    end if
  end workflowProblems
end Checks
