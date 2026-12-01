package doeslangmatter

import com.jamesward.zio_evals.*
import zio.*

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path, Paths}
import scala.jdk.CollectionConverters.*
import scala.util.Using

// Combines the samples of several runs (their per-sample JSON files) into one
// report, renumbering samples per arm in run order:
//   ./sbt "runMain doeslangmatter.MergeReports <out-dir> <run-dir>..."
// Only runs made with the same harness, model and prompt should be merged.
object MergeReports extends ZIOAppDefault:
  private val sampleFile = """(.+)-(\d+)\.json""".r

  def run =
    for
      args <- getArgs.map(_.toList)
      _    <- ZIO.fail(RuntimeException("usage: MergeReports <out-dir> <run-dir>...")).when(args.size < 2)
      out   = Paths.get(args.head)
      runs  = args.tail.map(Paths.get(_))
      repo <- System.property("eval.repo").map(r => Paths.get(r.filter(_.nonEmpty).getOrElse("..")).toAbsolutePath.normalize)
      arms <- Arms.all(repo)
      loaded <- ZIO.foreach(runs)(dir => ZIO.attemptBlocking {
                  Using.resource(Files.list(dir))(_.iterator().asScala.toList).map(_.getFileName.toString).sorted.collect {
                    case f @ sampleFile(arm, _) if arms.exists(_.name == arm) => dir.resolve(f)
                  }
                }.flatMap(ZIO.foreach(_)(f => ZIO.attemptBlocking(Files.readString(f)).flatMap(s =>
                  ZIO.fromEither(EvalCodecs.decode[WorkspaceSampleResult](s)).mapError(e => RuntimeException(s"$f: $e"))
                ))))
      samples = loaded.flatten.groupBy(_.arm).toList.flatMap((_, xs) => xs.zipWithIndex.map((s, i) => s.copy(sample = i + 1)))
                  .sortBy(s => (arms.indexWhere(_.name == s.arm), s.sample))
      models  = samples.map(_.modelId).distinct
      _      <- ZIO.fail(RuntimeException(s"runs use different models: ${models.mkString(", ")}")).when(models.size > 1)
      used    = arms.filter(a => samples.exists(_.arm == a.name))
      integ   = Report.integrity(samples)
      report  = RunReport(
                  s"merged from ${runs.map(_.getFileName).mkString(", ")}", models.headOption.getOrElse("?"), "see source runs",
                  "see source runs", "the clients in github.com/jamesward/easyracer", Map.empty,
                  Report.summarize(used, samples, integ), integ, samples,
                )
      _      <- ZIO.attemptBlocking {
                  Files.createDirectories(out)
                  Files.writeString(out.resolve("report.json"), EvalCodecs.encode(report), StandardCharsets.UTF_8)
                  Files.writeString(out.resolve("report.md"), Report.markdown(report), StandardCharsets.UTF_8)
                }
      _      <- Console.printLine(s"${samples.size} samples from ${runs.size} runs -> $out/report.md")
    yield ()
