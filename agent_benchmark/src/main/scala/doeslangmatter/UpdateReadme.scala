package doeslangmatter

import com.jamesward.zio_evals.*
import zio.*

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Paths}

// Writes a run's results into the README's "Agent Experience" column, per arm (basic, pro): the success count, and
// the median and range of time, tokens in / out, turns, complexity (judge and scc) and lines of code. Only arms with at least
// Report.minSamplesForReadme samples are written; combine smaller runs with MergeReports first.
//   ./sbta "runMain doeslangmatter.UpdateReadme <report.json>"     (-Deval.repo=.. for another checkout)
object UpdateReadme extends ZIOAppDefault:
  def run =
    for
      args    <- getArgs.map(_.toList)
      file    <- ZIO.fromOption(args.headOption).orElseFail(RuntimeException("usage: UpdateReadme <report.json>"))
      repo    <- System.property("eval.repo").map(r => Paths.get(r.filter(_.nonEmpty).getOrElse("..")).toAbsolutePath.normalize)
      json    <- ZIO.attemptBlocking(Files.readString(Paths.get(file), StandardCharsets.UTF_8))
      report  <- ZIO.fromEither(EvalCodecs.decode[RunReport](json)).mapError(e => RuntimeException(s"$file: $e"))
      cells    = Report.agentExperience(report)
      skipped  = report.summaries.filter(_.samples < Report.minSamplesForReadme)
      _       <- ZIO.foreachDiscard(skipped)(s =>
                   Console.printLine(s"skipped ${s.arm}: ${s.samples} samples, fewer than ${Report.minSamplesForReadme}"))
      readme   = repo.resolve("README.md")
      before  <- ZIO.attemptBlocking(Files.readString(readme, StandardCharsets.UTF_8))
      after    = Report.updateReadme(before, cells)
      _       <- ZIO.attemptBlocking(Files.writeString(readme, after, StandardCharsets.UTF_8))
      _       <- Console.printLine(s"updated ${cells.size} clients in $readme: ${cells.keys.toList.sorted.mkString(", ")}")
    yield ()
