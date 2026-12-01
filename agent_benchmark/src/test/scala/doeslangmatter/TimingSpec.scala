package doeslangmatter

import zio.test.*

object TimingSpec extends ZIOSpecDefault:

  private def use(ts: String, id: String, name: String, cmd: String) =
    s"""{"type":"assistant","timestamp":"$ts","message":{"content":[{"type":"tool_use","id":"$id","name":"$name","input":{"command":"$cmd"}}]}}"""
  private def result(ts: String, id: String) =
    s"""{"type":"user","timestamp":"$ts","message":{"content":[{"type":"tool_result","tool_use_id":"$id","content":"ok"}]}}"""

  private val log = List(
    """{"type":"queue-operation","timestamp":"2026-10-17T13:00:00.000Z"}""",
    use("2026-10-17T13:00:00.000Z", "a", "Bash", "go mod tidy && go build ./..."),
    result("2026-10-17T13:00:30.000Z", "a"),
    use("2026-10-17T13:01:00.000Z", "b", "Bash", "timeout 900 ./test.sh"),
    use("2026-10-17T13:01:00.000Z", "c", "Read", ""),
    result("2026-10-17T13:01:02.000Z", "c"),
    result("2026-10-17T13:02:00.000Z", "b"),
    // a resumed session repeats history: duplicates are ignored
    use("2026-10-17T13:00:00.000Z", "a", "Bash", "go mod tidy && go build ./..."),
    result("2026-10-17T13:00:30.000Z", "a"),
    use("2026-10-17T13:03:00.000Z", "d", "Bash", "timeout 300 ./run.sh http://10.0.0.2:8080"),
    result("2026-10-17T13:03:20.000Z", "d"),
    use("2026-10-17T13:04:00.000Z", "e", "Bash", "docker ps"),
    "not json",
  )

  def spec = suite("Timing")(
    test("tool spans come from tool_use/tool_result timestamps, once per id, unfinished ones dropped") {
      val ss = Timing.spans(log.iterator)
      assertTrue(ss.map(_.durationMs) == List(30000L, 60000L, 2000L, 20000L))
    },
    test("commands are classified, and parallel calls count once in the union") {
      val ss = Timing.spans(log.iterator)
      assertTrue(
        ss.map(Timing.category) == List("build", "test", "files", "run"),
        Timing.unionMs(ss) == 30000L + 60000L + 20000L,
      )
    },
    test("classification of common commands") {
      def cat(cmd: String) = Timing.category(Timing.ToolSpan("Bash", Some(cmd), 0, 1))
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
