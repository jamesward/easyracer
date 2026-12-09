package doeslangmatter

import com.jamesward.zio_evals.*
import com.jamesward.zio_evals.WorkspaceStats.*
import zio.schema.*

import java.util.Locale

final case class ArmSummary(
    arm:              String,
    client:           String,
    variant:          String,
    label:            String,
    guidance:         String,
    samples:          Int,
    passed:           Int,
    medianWallMs:     Double,
    medianTokens:     Double,
    medianInput:      Double,
    medianOutput:     Double,
    medianCacheRead:  Double,
    medianCostUsd:    Double,
    meanAttempts:     Double,
    medianTurns:      Double,
    medianLoc:        Option[Double],
    medianScc:        Option[Double],
    medianJudge:      Option[Double],
    medianModelMs:    Option[Double],
    medianToolMs:     Map[String, Double],
    medianFetchMs:    Option[Double],
) derives Schema

// One sample's integrity outcome (see Integrity).
final case class SampleIntegrity(sample: String, status: String, reasons: List[String]) derives Schema

final case class RunReport(
    startedAt:      String,
    model:          String,
    graders:        String,
    scenarioImage:  String,
    references:     String,
    images:         Map[String, String],
    summaries:      List[ArmSummary],
    integrity:      List[SampleIntegrity],
    samples:        List[WorkspaceSampleResult],
    // The CPUs workspaces were pinned to (--cpuset-cpus, see Cpus), if any. Reports from before pinning have none.
    cpus:           Option[String] = None,
) derives Schema

object Report:

  def key(s: WorkspaceSampleResult): String = s"${s.arm}#${s.sample}"

  def integrity(samples: List[WorkspaceSampleResult]): List[SampleIntegrity] =
    samples.map { s =>
      val v = Integrity.verdict(s)
      SampleIntegrity(key(s), v.status.toString.toLowerCase(Locale.ROOT), v.reasons)
    }

  // A sample counts as passed only if verification passed and it was not
  // disqualified. Samples under review still count; the report lists why.
  def counted(s: WorkspaceSampleResult, integrity: Map[String, SampleIntegrity]): Boolean =
    s.passed && !integrity.get(key(s)).exists(_.status == "disqualified")

  def summarize(arms: List[Arm], samples: List[WorkspaceSampleResult], integrity: List[SampleIntegrity]): List[ArmSummary] =
    val byKey = integrity.map(i => i.sample -> i).toMap
    arms.flatMap { arm =>
      val xs = samples.filter(_.arm == arm.name)
      Option.when(xs.nonEmpty) {
        // Efficiency is reported over passing samples (blank to verified done);
        // with none passing, over all samples (the cost of failing).
        val ok    = xs.filter(counted(_, byKey))
        val basis = if ok.nonEmpty then ok else xs
        def med(f: WorkspaceSampleResult => Double) = median(basis.map(f))
        def medOpt(name: String) =
          val vs = basis.flatMap(_.measurement(name)).filter(_ >= 0)
          Option.when(vs.nonEmpty)(median(vs))
        val model = basis.flatMap(s => s.measurement("time.tools").map(t => math.max(0.0, s.totals.agentDurationMs - t)))
        ArmSummary(
          arm.name, arm.client, arm.variant.id, arm.label, arm.guidance, xs.size, ok.size,
          med(_.totals.wallMs.toDouble), med(_.totals.totalTokens.toDouble), med(_.totals.inputTokens.toDouble),
          med(_.totals.outputTokens.toDouble), med(_.totals.cacheReadTokens.toDouble), med(_.totals.costUsd),
          mean(basis.map(_.attempts.size.toDouble)), med(_.totals.turns.toDouble),
          medOpt("loc"), medOpt("complexity.scc"), medOpt("complexity.judge"),
          Option.when(model.nonEmpty)(median(model)),
          Timing.categories.flatMap(c => medOpt(s"time.tools.$c").map(c -> _)).toMap,
          medOpt("time.fetch"),
        )
      }
    }

  private def opt(v: Option[Double], fmt: Double => String = d => String.format(Locale.ROOT, "%.0f", d)) = v.fold("-")(fmt)

  // The README's "Agent Experience" cell needs this many samples per arm.
  val minSamplesForReadme = 5

  // One arm's part of a client's Agent Experience cell: the success count, then one line per measure with the
  // median over the passing samples (all samples when none passed) and, when they differ, the range:
  //   **basic**: 5/5 passed (min–max)<br>time 3m11s (2m47s–5m07s)<br>tokens in 191k (133k–439k)<br>...
  def agentExperienceLines(arm: ArmSummary, samples: List[WorkspaceSampleResult], integrity: Map[String, SampleIntegrity]): String =
    val xs    = samples.filter(_.arm == arm.arm)
    val ok    = xs.filter(counted(_, integrity))
    val basis = if ok.nonEmpty then ok else xs
    def num(d: Double): String =
      if d == math.rint(d) then String.format(Locale.ROOT, "%.0f", d) else String.format(Locale.ROOT, "%.1f", d)
    def line(name: String, values: List[Double], fmt: Double => String): Option[String] =
      Option.when(values.nonEmpty) {
        val (lo, hi) = (values.min, values.max)
        val range    = if fmt(lo) == fmt(hi) then "" else s" (${fmt(lo)}–${fmt(hi)})"
        s"$name ${fmt(median(values))}$range"
      }
    def measured(name: String) = basis.flatMap(_.measurement(name)).filter(_ >= 0)
    val failed = if ok.isEmpty then " (none passed: medians are over failed samples)" else ""
    // "(min–max)" says what the parenthesized ranges on the following lines are.
    (s"**${arm.variant}**: ${ok.size}/${xs.size} passed (min–max)$failed" :: List(
      line("time", basis.map(_.totals.wallMs.toDouble), d => fmtDuration(d)),
      line("tokens in", basis.map(_.totals.inputTokens.toDouble), fmtTokens),
      line("tokens out", basis.map(_.totals.outputTokens.toDouble), fmtTokens),
      line("turns", basis.map(_.totals.turns.toDouble), d => String.format(Locale.ROOT, "%.0f", d)),
      line("complexity (judge)", measured("complexity.judge"), num),
      line("complexity (scc)", measured("complexity.scc"), d => String.format(Locale.ROOT, "%.0f", d)),
      line("LOC", measured("loc"), d => String.format(Locale.ROOT, "%.0f", d)),
    ).flatten).mkString("<br>")

  // Agent Experience cells by client: each arm with at least `minSamplesForReadme` samples, basic first.
  def agentExperience(r: RunReport): Map[String, String] =
    val integrity = r.integrity.map(i => i.sample -> i).toMap
    r.summaries.filter(_.samples >= minSamplesForReadme).groupBy(_.client).view.mapValues { xs =>
      xs.sortBy(x => Variant.values.indexWhere(_.id == x.variant))
        .map(agentExperienceLines(_, r.samples, integrity)).mkString("<br><br>")
    }.toMap

  // The README with each client's Agent Experience cell replaced (the last column of its row in the client table).
  def updateReadme(readme: String, cells: Map[String, String]): String =
    val row = """^\|\s*\[[^\]]+\]\(([^)/]+)\).*$""".r
    readme.linesIterator.map {
      case line @ row(client) if cells.contains(client) =>
        val cols = line.split("\\|", -1).toVector
        // "| a | b | c |" splits to "", " a ", " b ", " c ", "": the cell is the second to last.
        if cols.size < 3 then line else cols.updated(cols.size - 2, s" ${cells(client)} ").mkString("|")
      case line => line
    }.mkString("", "\n", if readme.endsWith("\n") then "\n" else "")
  private def dur(v: Option[Double]) = opt(v, d => fmtDuration(d))

  def markdown(r: RunReport): String =
    val integrityByKey = r.integrity.map(i => i.sample -> i).toMap
    val rows = r.summaries.sortBy(s => (-s.passed.toDouble / math.max(1, s.samples), s.medianWallMs)).map { s =>
      val basis = if s.passed > 0 then "" else " (failed)"
      s"| ${s.label} | ${s.passed}/${s.samples} | ${fmtDuration(s.medianWallMs)}$basis | ${fmtTokens(s.medianTokens)} | " +
        s"${fmtTokens(s.medianInput)} / ${fmtTokens(s.medianOutput)} | ${fmtTokens(s.medianCacheRead)} | " +
        f"$$${s.medianCostUsd}%.2f | ${String.format(Locale.ROOT, "%.1f", s.meanAttempts)} | ${s.medianTurns.round} | " +
        s"${opt(s.medianLoc)} | ${opt(s.medianScc)} | ${opt(s.medianJudge, d => String.format(Locale.ROOT, "%.1f", d))} |"
    }
    val timeRows = r.summaries.map { s =>
      val t = s.medianToolMs
      s"| ${s.label} | ${fmtDuration(s.medianWallMs)} | ${dur(s.medianModelMs)} | ${dur(t.get("build"))} | ${dur(t.get("test"))} | " +
        s"${dur(t.get("run"))} | ${dur(t.get("docker"))} | ${dur(t.get("files").map(_ + t.getOrElse("other", 0.0)))} | ${dur(s.medianFetchMs)} |"
    }
    val sampleRows = r.samples.map { s =>
      val status = integrityByKey.get(key(s)).fold("?")(_.status)
      val failing = s.attempts.lastOption.toList.flatMap(_.verification.failures.map(_.name)).take(4).mkString("; ")
      s"| ${s.label} | ${s.sample} | ${if s.passed then "pass" else "fail"} | $status | ${s.attempts.size} | ${fmtDuration(s.totals.wallMs.toDouble)} | " +
        s"${fmtTokens(s.totals.totalTokens.toDouble)} | ${f"$$${s.totals.costUsd}%.2f"} | ${opt(s.measurement("loc"))} | $failing |"
    }
    val flagged = r.integrity.filter(_.status != "clean").map(i => s"- `${i.sample}` **${i.status}**: ${i.reasons.mkString("; ")}")
    val guidance = r.summaries.filter(_.guidance != "none").map(s => s"- ${s.label}: ${s.guidance}").mkString("\n|")
    s"""# Easy Racer: blank to verified done
       |
       |Started ${r.startedAt}. Agent: Claude Code, model `${r.model}`, running inside each arm's container. Graders
       |(legitimacy review, complexity score; not counted): ${r.graders}. Scenario server image: `${r.scenarioImage}`.
       |Workspaces pinned to CPUs: ${r.cpus.getOrElse("not pinned")}.
       |
       |Time is wall time of the agent's runs (including every dependency download and cold compile it triggered),
       |summed over attempts; verification time is excluded. Tokens are input (including cache reads and writes) plus
       |output, summed over attempts. Medians are over passing samples that weren't disqualified; "(failed)" marks an
       |arm with none.
       |
       || Arm | Pass | Time | Tokens | In / out | Cache read | Cost | Attempts | Turns | LOC | Complexity (scc) | Complexity (judge, 1-10) |
       ||---|---|---|---|---|---|---|---|---|---|---|---|
       |${rows.mkString("\n|")}
       |
       |Agent guidance used (its tokens and time are part of the arm's totals):
       |${if guidance.isEmpty then "- none" else guidance}
       |
       |## Where the time went
       |
       |Model is the agent's own duration minus time inside tools. The tool columns are time inside the agent's tool
       |calls, from the attempts' trajectories, by command: build (build tools, dependency downloads, compiles), test,
       |run (the client), docker, and files and other. Cold fetch is measured separately after the run: the finished
       |project's dependencies fetched into empty caches (no compiling), which approximates what this network cost the
       |agent. It is not part of Time.
       |
       || Arm | Time | Model | Build | Test | Run | Docker | Files and other | Cold fetch |
       ||---|---|---|---|---|---|---|---|---|
       |${timeRows.mkString("\n|")}
       |
       |## Integrity
       |
       |Each sample is checked for use of the published Easy Racer clients (${r.references}): its transcript (every
       |tool call and result) and its workspace and package caches for the repository, and every hostname it and the
       |containers it started looked up. A named repository disqualifies; a code host or search engine lookup marks it
       |for review.
       |
       |${if flagged.isEmpty then "All samples clean." else flagged.mkString("\n|")}
       |
       |## Samples
       |
       || Arm | # | Result | Integrity | Attempts | Time | Tokens | Cost | LOC | Last failing checks |
       ||---|---|---|---|---|---|---|---|---|---|
       |${sampleRows.mkString("\n|")}
       |""".stripMargin
