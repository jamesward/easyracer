package doeslangmatter

import com.jamesward.zio_evals.*
import com.jamesward.zio_evals.cli.ClaudeStreamJson
import zio.test.*

import java.time.Instant

object TimingSpec extends ZIOSpecDefault:

  // Claude Code's stream-json, as the workspace runner records it: a message's tool calls are a line each.
  private def use(ts: String, message: String, id: String, name: String, cmd: String) =
    s"""{"type":"assistant","timestamp":"$ts","message":{"id":"$message","content":[{"type":"tool_use","id":"$id","name":"$name","input":{"command":"$cmd"}}]}}"""
  private def result(ts: String, id: String) =
    s"""{"type":"user","timestamp":"$ts","message":{"content":[{"type":"tool_result","tool_use_id":"$id","content":"ok"}]}}"""

  private val first = List(
    use("2026-10-17T13:00:00.000Z", "m1", "a", "Bash", "go mod tidy && go build ./..."),
    result("2026-10-17T13:00:30.000Z", "a"),
    // parallel calls of one message
    use("2026-10-17T13:01:00.000Z", "m2", "b", "Bash", "timeout 900 ./test.sh"),
    use("2026-10-17T13:01:00.000Z", "m2", "c", "Read", ""),
    result("2026-10-17T13:01:02.000Z", "c"),
    result("2026-10-17T13:02:00.000Z", "b"),
    "not json",
  )
  private val second = List(
    use("2026-10-17T13:03:00.000Z", "m3", "d", "Bash", "timeout 300 ./run.sh http://10.0.0.2:8080"),
    result("2026-10-17T13:03:20.000Z", "d"),
    // unfinished: no result
    use("2026-10-17T13:04:00.000Z", "m4", "e", "Bash", "docker ps"),
  )

  // An attempt as the runner records it from its stream.
  private def attempt(n: Int, lines: List[String]): WorkspaceAttempt =
    val parsed = ClaudeStreamJson.parse(lines.mkString("\n"), Some(Instant.parse("2026-10-17T12:59:59Z")))
    WorkspaceAttempt(n, "task", "", None, 0L, WorkspaceTotals.zero, Verification(Nil), 0L, parsed.events,
      parsed.timeline)

  private val sample = WorkspaceSampleResult("go-stdlib-basic", "Go", "m", 1, true,
    List(attempt(1, first), attempt(2, second)), WorkspaceTotals.zero, Nil, None)

  // In the order they started; calls that started together, in the order they finished.
  private val read  = sample.attempts.map(_.trajectory.flatMap(ToolSpan.of))
  private def spans = read.flatMap(_.toOption.toList.flatten)

  def spec = suite("Timing")(
    test("tool spans come from the trajectories' call and result times, unfinished ones dropped") {
      assertTrue(read.forall(_.isRight), spans.map(_.durationMs) == List(30000L, 2000L, 60000L, 20000L))
    },
    test("commands are classified, and parallel calls count once in the union, over every attempt") {
      val tools = Timing.toolTime(sample).map(m => m.name -> m.value).toMap
      assertTrue(
        spans.map(Timing.category) == List("build", "files", "test", "run"),
        Timing.unionMs(spans) == 30000L + 60000L + 20000L,
        tools("time.tools") == (30000L + 60000L + 20000L).toDouble,
        tools("time.tools.files") == 2000.0,
      )
    },
    test("classification of common commands") {
      def cat(cmd: String) = Timing.category("Bash", Some(cmd))
      assertTrue(
        cat("cargo build --release") == "build",
        cat("sbt -batch compile") == "build",
        cat("sbt -batch test") == "test",
        cat("cargo test -- --nocapture") == "test",
        cat("mvn -q verify") == "test",
        cat("npm install effect") == "build",
        cat("npx vitest run") == "test",
        cat("timeout 1200 easyracer-verify ./run.sh") == "test",
        cat("java -cp target/classes Main http://x") == "run",
        cat("docker run -d -p 0:8080 ghcr.io/jamesward/easyracer") == "docker",
        cat("ls -la") == "other",
      )
    },
  )
