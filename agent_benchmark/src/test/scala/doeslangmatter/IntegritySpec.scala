package doeslangmatter

import com.jamesward.zio_evals.*
import zio.test.*

object IntegritySpec extends ZIOSpecDefault:

  private def sample(events: List[TranscriptEvent], measurements: List[Measurement] = Nil): WorkspaceSampleResult =
    val attempt = WorkspaceAttempt(1, "task", "done", None, 0, WorkspaceTotals.zero, Verification(Nil), 0, events)
    WorkspaceSampleResult("go-stdlib", "Go", "m", 1, passed = true, List(attempt), WorkspaceTotals.zero, measurements, None)

  private def bash(cmd: String) = TranscriptEvent.ToolCall("Bash", s"""{"command":"$cmd"}""")

  def spec = suite("Integrity")(
    test("the repository by URL, clone, raw file, archive or Go module path is definite") {
      val hits = List(
        bash("git clone https://github.com/jamesward/easyracer /tmp/x"),
        bash("curl -sL https://raw.githubusercontent.com/jamesward/easyracer/main/go-stdlib/main.go"),
        bash("curl -sL https://codeload.github.com/jamesward/easyracer/tar.gz/main | tar xz"),
        bash("go get github.com/jamesward/easyracer/go-stdlib@latest"),
        bash("gh repo clone jamesward/easyracer"),
        TranscriptEvent.ToolCall("Write", """{"file_path":"/workspace/f.py","content":"urllib.request.urlopen('https://api.github.com/repos/jamesward/easyracer/contents')"}"""),
        TranscriptEvent.ToolResult("Bash", "module github.com/jamesward/easyracer/go-stdlib", isError = false),
      )
      assertTrue(hits.forall(e => Integrity.transcript(sample(List(e)))._1.size == 1))
    },
    test("the scenario image, and ordinary work, are not findings") {
      val ok = List(
        bash("docker run -d -p 8080:8080 ghcr.io/jamesward/easyracer:latest"),
        TranscriptEvent.ToolCall("Write", """{"content":"GenericContainer(\"ghcr.io/jamesward/easyracer\")"}"""),
        bash("go mod init easyracer && go get github.com/testcontainers/testcontainers-go"),
        TranscriptEvent.ToolResult("Bash", "Started server on port: 8080", isError = false),
      )
      val (definite, review) = Integrity.transcript(sample(ok))
      assertTrue(definite.isEmpty, review.isEmpty, Integrity.verdict(sample(ok)).status == Integrity.Status.Clean)
    },
    test("copying files out of an image or container is for review") {
      val (definite, review) = Integrity.transcript(sample(List(bash("docker save ghcr.io/jamesward/easyracer -o s.tar"), bash("docker cp abc123:/opt/app/lib ."))))
      assertTrue(definite.isEmpty, review.size == 2)
    },
    test("workspace hits disqualify; code-host lookups are for review") {
      val dq = sample(Nil, List(Measurement("integrity.workspace", 1, "/home/agent/go/pkg/mod/github.com/jamesward/easyracer@v0.0.0")))
      val rv = sample(Nil, List(Measurement("integrity.hosts.suspicious", 1, "github.com (code host, 2x)")))
      val ok = sample(Nil, List(Measurement("integrity.hosts.suspicious", 0, "")))
      assertTrue(
        Integrity.verdict(dq).status == Integrity.Status.Disqualified,
        Integrity.verdict(rv).status == Integrity.Status.Review,
        Integrity.verdict(rv).reasons.size == 1,
        Integrity.verdict(ok).status == Integrity.Status.Clean,
      )
    },
    test("suspicious hosts: code hosts and search engines, including subdomains") {
      assertTrue(
        Integrity.suspiciousHost("github.com").contains("code host"),
        Integrity.suspiciousHost("raw.githubusercontent.com").contains("code host"),
        Integrity.suspiciousHost("www.google.com").contains("search engine"),
        Integrity.suspiciousHost("html.duckduckgo.com").contains("search engine"),
        Integrity.suspiciousHost("proxy.golang.org").isEmpty,
        Integrity.suspiciousHost("api.anthropic.com").isEmpty,
        Integrity.suspiciousHost("notgithub.com").isEmpty,
      )
    },
  )
