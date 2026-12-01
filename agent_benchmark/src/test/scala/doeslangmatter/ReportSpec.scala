package doeslangmatter

import com.jamesward.zio_evals.*
import zio.test.*

import java.nio.file.Paths

object ReportSpec extends ZIOSpecDefault:
  private def subject(name: String) =
    Subject(name, Paths.get(name), s"Label $name", "Use the standard library.", Nil, Nil, Set("go"))

  private val arms = List("alpha", "beta", "gamma").map(subject).flatMap(s => Variant.values.toList.map(Arm(s, _)))

  private def sample(arm: Arm, n: Int, wallMs: Long = 1000) =
    val attempt = WorkspaceAttempt(1, "t", "a", None, 1000, WorkspaceTotals.zero, Verification(Nil), 0, Nil)
    WorkspaceSampleResult(arm.name, arm.label, "m", n, passed = true, List(attempt), WorkspaceTotals.zero.copy(wallMs = wallMs), Nil, None)

  def spec = suite("Report")(
    test("every table row keeps its leading pipe") {
      val samples = arms.flatMap(a => List(sample(a, 1), sample(a, 2)))
      val integ   = Report.integrity(samples)
      val md      = Report.markdown(RunReport("t", "m", "g", "img", "ref", Map.empty, Report.summarize(arms, samples, integ), integ, samples))
      // Rows of the tables that name an arm (the guidance list names them too, as bullets).
      val tableLines = md.linesIterator.filter(l => arms.exists(a => l.contains(a.label)) && !l.startsWith("- ")).toList
      assertTrue(tableLines.size == 6 + 6 + 12, tableLines.forall(_.startsWith("| ")))
    },
    test("Agent Experience: arms with enough samples get a line each, basic first, in their client's row") {
      // alpha's arms have 5 samples each, beta's only 2.
      val samples = arms.flatMap { a =>
        val n = if a.client == "alpha" then Report.minSamplesForReadme else 2
        (1 to n).map(sample(a, _))
      }
      val integ   = Report.integrity(samples)
      val report  = RunReport("t", "m", "g", "img", "ref", Map.empty, Report.summarize(arms, samples, integ), integ, samples)
      val cells   = Report.agentExperience(report)
      val readme  =
        """| Source | Author(s) | Agent Experience |
          ||---|---|---|
          || [Alpha](alpha)<br>![tests](x) | someone |                  |
          || [Beta](beta)<br>![tests](x) | someone |                  |
          |""".stripMargin
      val updated = Report.updateReadme(readme, cells).linesIterator.toList
      val alpha   = updated.find(_.contains("(alpha)")).get
      val beta    = updated.find(_.contains("(beta)")).get
      assertTrue(
        cells.keySet == Set("alpha"),
        cells("alpha").startsWith("**basic**: 5/5 passed (min–max)<br>time 1s<br>"),
        cells("alpha").contains("<br><br>**pro**: 5/5 passed (min–max)"),
        alpha.endsWith(s"| ${cells("alpha")} |"),
        alpha.startsWith("| [Alpha](alpha)<br>![tests](x) | someone |"),
        beta == "| [Beta](beta)<br>![tests](x) | someone |                  |",
      )
    },
    test("Agent Experience: each measure is the median, with the range when the samples differ") {
      val arm     = arms.head
      val samples = List(60000L, 120000L, 180000L, 240000L, 600000L).zipWithIndex.map((ms, i) => sample(arm, i + 1, ms))
      val integ   = Report.integrity(samples)
      val report  = RunReport("t", "m", "g", "img", "ref", Map.empty, Report.summarize(List(arm), samples, integ), integ, samples)
      val cell    = Report.agentExperience(report)(arm.client)
      assertTrue(
        cell == "**basic**: 5/5 passed (min–max)<br>time 3m00s (1m00s–10m00s)<br>tokens in 0<br>tokens out 0<br>turns 0",
      )
    },
  )
