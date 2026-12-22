package doeslangmatter

import com.jamesward.zio_evals.*
import com.jamesward.zio_evals.cli.ClaudeStreamJson
import zio.*

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path}
import java.nio.file.attribute.BasicFileAttributes
import scala.jdk.CollectionConverters.*
import scala.util.Using

// A run's attempts as ATIF trajectories, for zio-evals' trajectory inspector (`./sbta inspector`), in its layout
// (`<arm>/<model>/sample-<n>-attempt-<k>.atif.jsonl`, TrajectoryFiles):
//
//   * live, under target/trajectories/<run>/: while an attempt runs, its Claude Code stream (the runner's
//     streamLog, `<streams>/<arm>-<n>-attempt-<k>.jsonl`) is read again every few seconds and written as a
//     trajectory; when the attempt finishes, its recorded trajectory with its outcome replaces that one.
//   * with the results, under results/<run>/trajectories/: each sample's attempts when the sample finishes.
final class Trajectories private (
    val live: Path,
    streams: Path,
    model: String,
    // Each arm's first prompt, by arm name.
    tasks: Map[String, String],
    feedback: Verification => String,
    // The sample each arm is on (samples run one at a time), the prompts of attempts after the first, the attempts
    // whose recorded trajectory is written, and each stream's size and last change when it was last read.
    current: Ref[Map[String, Int]],
    prompts: Ref[Map[Trajectories.Key, String]],
    finished: Ref[Set[Trajectories.Key]],
    seen: Ref[Map[Path, (Long, Long)]],
):
  import Trajectories.*

  def streamLog(arm: EvalArm, sample: Int, attempt: Int): Path = streams.resolve(s"${arm.name}-$sample-attempt-$attempt.jsonl")

  def sampleStarted(arm: EvalArm, sample: Int): UIO[Unit] = current.update(_.updated(arm.name, sample))

  def attemptFinished(arm: EvalArm, attempt: WorkspaceAttempt): UIO[Unit] =
    current.get.map(_.get(arm.name)).flatMap(ZIO.foreachDiscard(_) { sample =>
      val key = Key(arm.name, sample, attempt.attempt)
      finished.update(_ + key) *>
        prompts.update(_.updated(key.copy(attempt = attempt.attempt + 1), feedback(attempt.verification))) *>
        write(live, WorkspaceSampleResult(arm.name, arm.label, model, sample, attempt.verification.passed, List(attempt),
          attempt.usage, Nil, None))
    })

  def sampleFinished(result: WorkspaceSampleResult, results: Path): UIO[Unit] = write(results, result)

  // Rewrites the running attempts' trajectories from their streams, every `every`, until the scope closes.
  def follow(every: Duration = 5.seconds): URIO[Scope, Unit] =
    refresh.catchAllCause(c => ZIO.logDebugCause("live trajectories", c)).repeat(Schedule.spaced(every)).forkScoped.unit

  // Rewrites the running attempts' trajectories from their streams once.
  def refresh: Task[Unit] =
    for
      files <- ZIO.attemptBlocking(
                 if Files.isDirectory(streams) then Using.resource(Files.list(streams))(_.iterator.asScala.toList) else Nil
               )
      done  <- finished.get
      _     <- ZIO.foreachDiscard(files.flatMap(f => key(f).filterNot(done.contains).map(f -> _))) { (file, key) =>
                 ZIO.attemptBlocking(Files.size(file) -> Files.getLastModifiedTime(file).toMillis).flatMap { stamp =>
                   seen.get.map(_.get(file).contains(stamp)).flatMap(ZIO.unlessDiscard(_)(
                     liveTrajectory(file, key).flatMap(t => TrajectoryFiles.writeAtomically(live.resolve(path(key)), t)) *>
                       seen.update(_.updated(file, stamp))
                   ))
                 }
               }
    yield ()

  private def liveTrajectory(file: Path, key: Key): Task[atif.TrajectoryEntry] =
    for
      text    <- ZIO.attemptBlocking(Files.readString(file, StandardCharsets.UTF_8))
      // When the stream was created: the attempt's start (a filesystem without creation times gives its last change).
      started <- ZIO.attemptBlocking(Files.readAttributes(file, classOf[BasicFileAttributes]).creationTime.toInstant)
      prompt  <- if key.attempt == 1 then ZIO.succeed(tasks.getOrElse(key.arm, ""))
                 else prompts.get.map(_.getOrElse(key, ""))
      parsed   = ClaudeStreamJson.parse(text, Some(started))
      t       <- ZIO.fromEither(trajectoryId(key).flatMap(TranscriptTrajectory.trajectory(_, TranscriptTrajectory.agent(Some(model)), prompt,
                   parsed.events, parsed.usage, parsed.timeline)))
                   .mapError(e => RuntimeException(s"$file: $e"))
    yield t

  private def path(key: Key): Path = TrajectoryFiles.attemptPath(key.arm, model, key.sample, key.attempt)

  // The id TrajectoryFiles gives the attempt's recorded trajectory, so the live one it replaces has the same.
  private def trajectoryId(key: Key): Either[String, atif.TrajectoryId] =
    atif.TrajectoryId.from(path(key).toString.stripSuffix(TrajectoryFiles.Extension).replace('\\', '/'))

  private def write(dir: Path, result: WorkspaceSampleResult): UIO[Unit] =
    TrajectoryFiles.writeWorkspace(dir, List(result)).unit
      .catchAllCause(c => ZIO.logWarningCause(s"writing trajectories failed: ${result.arm} sample ${result.sample} in $dir", c))

object Trajectories:

  final case class Key(arm: String, sample: Int, attempt: Int) derives CanEqual

  // Where the inspector reads by default.
  val root: Path = TrajectoryFiles.DefaultDir

  def make(run: String, streams: Path, model: String, tasks: Map[String, String],
           feedback: Verification => String = WorkspaceEvalRunner.defaultFeedback, root: Path = root): UIO[Trajectories] =
    for
      current  <- Ref.make(Map.empty[String, Int])
      prompts  <- Ref.make(Map.empty[Key, String])
      finished <- Ref.make(Set.empty[Key])
      seen     <- Ref.make(Map.empty[Path, (Long, Long)])
    yield Trajectories(root.resolve(run).toAbsolutePath, streams, model, tasks, feedback, current, prompts, finished, seen)

  private val stream = """(.+)-(\d+)-attempt-(\d+)\.jsonl""".r

  private def key(file: Path): Option[Key] = file.getFileName.toString match
    case stream(arm, sample, attempt) => Some(Key(arm, sample.toInt, attempt.toInt))
    case _                            => None

