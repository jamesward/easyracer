package doeslangmatter

import com.jamesward.zio_evals.*
import com.jamesward.zio_evals.atif.Atif
import zio.*
import zio.test.*

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path}
import scala.jdk.CollectionConverters.*
import scala.util.Using

object TrajectoriesSpec extends ZIOSpecDefault:

  private val arm = EvalArm("go-stdlib-basic", "Go basic")

  // Claude Code's stream-json, as the runner's streamLog writes it: one Bash call and its result so far.
  private val running = List(
    """{"type":"system","subtype":"init","cwd":"/workspace","session_id":"s1","model":"claude-opus-5-5"}""",
    """{"type":"assistant","timestamp":"2026-12-08T09:37:19.049Z","message":{"id":"m1","role":"assistant","content":[{"type":"tool_use","id":"t1","name":"Bash","input":{"command":"go build ./..."}}],"usage":{"input_tokens":2,"output_tokens":7}},"session_id":"s1"}""",
    """{"type":"user","timestamp":"2026-12-08T09:37:20.214Z","message":{"role":"user","content":[{"type":"tool_result","tool_use_id":"t1","content":"ok"}]},"session_id":"s1"}""",
  )

  private def setUp: ZIO[Scope, Throwable, Trajectories] =
    for
      dir    <- ZIO.acquireRelease(ZIO.attemptBlocking(Files.createTempDirectory("trajectories")))(d =>
                  ZIO.attemptBlocking(Using.resource(Files.walk(d))(_.iterator.asScala.toList.reverse.foreach(Files.delete))).ignore)
      streams = dir.resolve("logs")
      _      <- ZIO.attemptBlocking(Files.createDirectories(streams))
      t      <- Trajectories.make("run", streams, "claude-opus-5-5", Map(arm.name -> "Write the client"), root = dir.resolve("trajectories"))
    yield t

  private def stream(t: Trajectories, lines: List[String]): Task[Unit] =
    ZIO.attemptBlocking(Files.writeString(t.streamLog(arm, 1, 1), lines.mkString("\n"), StandardCharsets.UTF_8)).unit

  // The file's one trajectory; decoding checks it against the ATIF spec.
  private def read(t: Trajectories) =
    ZIO.attemptBlocking(Files.readString(t.live.resolve("go-stdlib-basic/claude-opus-5-5/sample-1-attempt-1.atif.jsonl")))
      .flatMap(s => ZIO.fromEither(Atif.decode(s).flatMap(_.trajectories match
        case List(only) => Right(only)
        case other      => Left(s"expected one trajectory, not ${other.size}")
      )).mapError(RuntimeException(_)))

  def spec = suite("Trajectories")(
    test("a running attempt's stream is its live ATIF trajectory: the task, then the calls with their times") {
      for
        t         <- setUp
        _         <- t.sampleStarted(arm, 1)
        _         <- stream(t, running)
        _         <- t.refresh
        read      <- read(t)
        calls      = read.steps.flatMap(_.actions)
      yield assertTrue(
        TranscriptTrajectory.events(read.steps).map(_.prompt) == Right("Write the client"),
        calls.map(_.name.value) == List("Bash"),
        calls.forall(c => c.startTime.nonEmpty && c.endTime.nonEmpty),
        read.steps.forall(_.startTime.nonEmpty),
      )
    },
    test("a finished attempt's trajectory, with its outcome, isn't replaced by its stream's") {
      for
        t         <- setUp
        _         <- t.sampleStarted(arm, 1)
        _         <- stream(t, running)
        _         <- t.refresh
        live      <- read(t)
        events     = List(TranscriptEvent.ToolCall("Bash", """{"command":"go build ./..."}"""), TranscriptEvent.AgentMessage("done"))
        attempt    = WorkspaceAttempt(1, "Write the client", "done", None, 1000L, WorkspaceTotals.zero,
                       Verification(List(CheckOutcome("scenarios", true, "all pass"))), 10L, events)
        _         <- t.attemptFinished(arm, attempt)
        _         <- stream(t, running :+ running.last.replace("t1", "t2"))
        _         <- t.refresh
        read      <- read(t)
      yield assertTrue(
        TrajectoryFiles.outcome(read).map(_.flatMap(_.passed)) == Right(Some(true)),
        read.id == live.id,
      )
    },
  )
