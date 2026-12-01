package doeslangmatter

import com.jamesward.zio_evals.*
import zio.*

import java.util.Locale

// Checks that an agent built its client itself rather than fetching one of the
// published Easy Racer clients. Three independent signals:
//
//   1. transcript: every tool call's input (commands, scripts it wrote, files it
//      read) and every tool result, for the easyracer repository;
//   2. workspace: the finished workspace, home directory, package caches and
//      /tmp, for repository URLs and module paths (`go get`, a git dependency,
//      a clone, a downloaded archive);
//   3. network: every hostname the agent's container, and every container it
//      started, looked up (the eval daemon's logging resolver, see Dind), for
//      code hosts and search engines.
//
// 1 and 2 are definite (the repository is named) and disqualify a sample. 3 can
// have innocent causes (reading a library's docs on GitHub), so it marks the
// sample for review, with the evidence, and doesn't change the result.
object Integrity:

  // The easyracer repository, by URL, SSH remote, or Go module path. The
  // scenario image (ghcr.io/jamesward/easyracer) is not a match.
  val repo =
    """(?i)(?:github\.com[/:]|githubusercontent\.com/|codeload\.github\.com/|api\.github\.com/repos/)jamesward/easyracer\b|\bgh\s+repo\s+\w+\s+jamesward/easyracer\b""".r

  // The repository named without a host, other than as the scenario image.
  val bareRepo = """(?i)(?<![\w./-])jamesward/easyracer\b""".r

  // Copying files out of a container or image: how one would read the
  // scenario server's own code.
  val serverInternals = """\bdocker\s+(?:image\s+)?(?:save|export)\b|\bdocker\s+(?:container\s+)?cp\s+[^\s:]+:""".r

  // Hosts where existing code can be found: code hosting, code search, and web
  // search (the agent has no web tools, so a search would go through curl).
  private val codeHosts = List(
    "github.com", "githubusercontent.com", "githubassets.com", "gitlab.com", "bitbucket.org", "codeberg.org",
    "sourcegraph.com", "grep.app", "searchcode.com", "gitee.com", "sr.ht",
  )
  private val searchHosts = List(
    "google.com", "bing.com", "duckduckgo.com", "search.brave.com", "kagi.com", "yandex.com", "yandex.ru",
    "search.yahoo.com", "startpage.com", "ecosia.org", "perplexity.ai", "you.com",
  )

  def suspiciousHost(host: String): Option[String] =
    def under(d: String) = host == d || host.endsWith(s".$d")
    codeHosts.find(under).map(_ => "code host").orElse(searchHosts.find(under).map(_ => "search engine"))

  // Transcript evidence: (definite, review) findings.
  def transcript(sample: WorkspaceSampleResult): (List[String], List[String]) =
    val texts = sample.attempts.flatMap(a => a.events.map(a.attempt -> _)).collect {
      case (n, TranscriptEvent.ToolCall(name, input))      => (n, s"$name call", input)
      case (n, TranscriptEvent.ToolResult(name, text, _)) => (n, s"$name result", text)
    }
    def excerpt(text: String, at: Int) = text.slice(math.max(0, at - 80), at + 120).replaceAll("\\s+", " ")
    val definite = texts.flatMap { (n, what, text) =>
      repo.findFirstMatchIn(text).map(m => s"attempt $n, $what: …${excerpt(text, m.start)}…")
    }
    val review = texts.flatMap { (n, what, text) =>
      bareRepo.findFirstMatchIn(text).filter(_ => repo.findFirstIn(text).isEmpty)
        .map(m => s"attempt $n, $what names jamesward/easyracer: …${excerpt(text, m.start)}…") ++
        Option.when(what.endsWith("call"))(serverInternals.findFirstMatchIn(text)).flatten
          .map(m => s"attempt $n, $what copies files out of a container or image: …${excerpt(text, m.start)}…")
    }
    (definite.distinct.take(20), review.distinct.take(20))

  // Files and paths in the workspace container that name the repository.
  // ~/.claude (the agent's own session log, which contains the task) is skipped.
  def workspaceHits(ws: Workspace): Task[List[String]] =
    val roots   = "/workspace /home/agent /root /tmp"
    val content = """github\.com[/:]jamesward/easyracer|githubusercontent\.com/jamesward/easyracer|codeload\.github\.com/jamesward/easyracer"""
    val cmd =
      s"""grep -rIlE --exclude-dir=.claude '$content' $roots 2>/dev/null | head -50
         |find $roots -path /home/agent/.claude -prune -o \\( -ipath '*jamesward/easyracer*' -o -ipath '*jamesward!easyracer*' -o -ipath '*jamesward%2feasyracer*' \\) -print 2>/dev/null | head -50""".stripMargin
    ws.run(cmd, 10.minutes).mapError(_.toThrowable).map(_.stdout.linesIterator.map(_.trim).filter(_.nonEmpty).toList.distinct)

  enum Status derives CanEqual:
    case Clean, Review, Disqualified

  final case class Verdict(status: Status, reasons: List[String])

  def verdict(sample: WorkspaceSampleResult): Verdict =
    val (definite, review) = transcript(sample)
    def detail(name: String) = sample.measurements.find(_.name == name)
    val wsHits = detail("integrity.workspace").filter(_.value > 0).map(m => s"workspace names the repository: ${m.detail}")
    val hosts  = detail("integrity.hosts.suspicious").filter(_.value > 0).map(m => s"looked up ${m.detail}")
    val dq     = definite.map(d => s"transcript names the repository: $d") ++ wsHits.toList
    val rv     = review ++ hosts.toList
    if dq.nonEmpty then Verdict(Status.Disqualified, dq ++ rv)
    else if rv.nonEmpty then Verdict(Status.Review, rv)
    else Verdict(Status.Clean, Nil)

  def fmtPct(v: Double): String = String.format(Locale.ROOT, "%.1f%%", v * 100)
