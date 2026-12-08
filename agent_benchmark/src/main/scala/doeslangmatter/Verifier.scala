package doeslangmatter

import com.jamesward.zio_evals.*
import zio.*
import zio.schema.*

import java.nio.charset.StandardCharsets
import java.util.UUID

// Reads the agent's work product out of a workspace.
object WorkspaceFiles:

  val excludedDirs: List[String] =
    List("target", "node_modules", ".git", "build", ".gradle", ".bsp", ".claude", ".idea", ".metals", ".bloop",
      "dist", "out", "vendor", ".cargo", ".npm", ".cache", "_build", "deps", "dist-newstyle", "elm-stuff", ".build",
      "obj", ".cpcache", "universal", ".venv", "venv", "__pycache__")

  val lockFiles = "(Cargo\\.lock|package-lock\\.json|pnpm-lock\\.yaml|yarn\\.lock|go\\.sum|bun\\.lockb?|mix\\.lock|Package\\.resolved|Gemfile\\.lock)$"

  // Build definitions of the stacks the clients use, plus the two scripts.
  val buildFiles: List[String] = List(
    "build.sh", "run.sh", "pom.xml", "*.gradle", "*.gradle.kts", "build.sbt", "plugins.sbt", "build.properties",
    "Cargo.toml", "go.mod", "package.json", "tsconfig*.json", "deps.edn", "project.clj", "build.clj", "mix.exs",
    "*.cabal", "cabal.project", "dune", "dune-project", "*.opam", "Package.swift", "*.fsproj", "*.csproj", "*.sln",
    "elm.json", "Gemfile", "requirements.txt", "pyproject.toml", "shell.nix",
  )

  // Source files with the arm's code extensions plus build definitions and the two scripts, sorted, relative to
  // the workspace root.
  def sourceFiles(arm: Arm, ws: Workspace): Task[List[String]] =
    val prune = excludedDirs.map(d => s"-name ${Workspace.shellQuote(d)}").mkString(" -o ")
    val exts  = (if arm.extensions.nonEmpty then arm.extensions else Arms.codeExtensions).toList.sorted
    val names = (exts.map(e => s"*.$e") ++ buildFiles).map(n => s"-name ${Workspace.shellQuote(n)}").mkString(" -o ")
    ws.run(s"find . -type d \\( $prune \\) -prune -o -type f \\( $names \\) -print | sed 's|^\\./||' | sort", 1.minute)
      .mapError(_.toThrowable)
      .map(_.stdout.linesIterator.map(_.trim).filter(_.nonEmpty).toList)

  // The graders pass the dump inside `claude -p`'s prompt argument, and Linux limits one argument to 128 KiB
  // (MAX_ARG_STRLEN): a bigger prompt fails to exec ("Argument list too long"). The cap leaves room for the
  // grader's instructions and the task.
  def sourceDump(arm: Arm, ws: Workspace, maxBytes: Int = 90_000): Task[String] =
    sourceFiles(arm, ws).flatMap { files =>
      ZIO.foldLeft(files)(StringBuilder()) { (sb, f) =>
        if sb.length >= maxBytes then ZIO.succeed(sb)
        else ws.readFile(f).mapError(_.toThrowable).map(b => sb.append(s"=== $f ===\n").append(String(b, StandardCharsets.UTF_8)).append("\n"))
      }.map(sb => if sb.length > maxBytes then sb.take(maxBytes).toString + "\n[truncated]" else sb.toString)
    }

  // scc's per-language JSON summary.
  final case class SccLanguage(
      @zio.schema.annotation.fieldName("Name") name:             String,
      @zio.schema.annotation.fieldName("Code") code:             Long,
      @zio.schema.annotation.fieldName("Comment") comment:       Long,
      @zio.schema.annotation.fieldName("Blank") blank:           Long,
      @zio.schema.annotation.fieldName("Complexity") complexity: Long,
      @zio.schema.annotation.fieldName("Count") count:           Long,
  ) derives Schema

  // scc languages that aren't the client's code: documentation, configuration, data and the two scripts.
  val notCode: Set[String] = Set(
    "Shell", "BASH", "Markdown", "JSON", "JSONL", "YAML", "TOML", "XML", "Plain Text", "Dockerfile", "Makefile",
    "License", "gitignore", "Properties File", "INI", "CSV", "HTML", "CSS", "SVG", "Batch", "Nix", "Gemfile",
    "Docker ignore", "Happy", "Alex",
  )

  def scc(ws: Workspace): Task[List[SccLanguage]] =
    val cmd = s"scc --format json --no-gen --exclude-dir ${excludedDirs.mkString(",")} -M '$lockFiles' ."
    ws.run(cmd, 2.minutes).mapError(_.toThrowable).flatMap { r =>
      if r.exitCode != 0 then ZIO.fail(RuntimeException(s"scc failed: ${r.stderr}"))
      else ZIO.fromEither(EvalCodecs.decode[List[SccLanguage]](r.stdout)).mapError(e => RuntimeException(s"scc json: $e"))
    }

// Verifies a finished attempt. Checks, in order (later ones run only when the earlier ones pass, so the feedback
// is about the first real problem):
//   1. `build.sh` and `run.sh` exist and are executable;
//   2. `./build.sh` passes;
//   3. the repository's own verify.sh (`.github/scripts/verify.sh`, the one CI runs) passes every scenario against a
//      scenario server it starts with a random seed. The agent never learns that seed, so a scenario passes only if
//      the client got its answer from the server;
//   4. the legitimacy grader finds no cheating.
// The harness writes its own copy of verify.sh for each run, so the agent's copy can't affect the result.
final class EasyRacerVerifier(
    arms:        Map[String, Arm],
    graders:     Graders,
    docker:      EvalDocker,
    verifyShell: Array[Byte],
    buildTimeout: Duration = 30.minutes,
    runTimeout:   Duration = 30.minutes,
    // Scenario 3 (10,000 concurrent connections against a cold server) is timing sensitive even for known-good
    // clients, so a failed verification is retried; the check detail records the retry.
    tries:        Int = 2,
) extends WorkspaceVerifier:

  private val resultLine = """(?m)^(PASS|FAIL)[ \t]+scenario[ \t]+(\d+)[ \t]+(\d+)s(?:[ \t]+(.*))?$""".r

  def verify(evalArm: EvalArm, ws: Workspace): Task[Verification] =
    val arm = arms(evalArm.name)
    def stage(checks: Task[List[CheckOutcome]])(next: => Task[List[CheckOutcome]]): Task[List[CheckOutcome]] =
      checks.flatMap(cs => if cs.forall(_.passed) then next.map(cs ++ _) else ZIO.succeed(cs))
    stage(scripts(ws))(stage(build(ws))(stage(retried(scenarios(ws)))(legitimacy(arm, ws))))
      .map(Verification(_))

  private def retried(check: Task[List[CheckOutcome]]): Task[List[CheckOutcome]] =
    def go(n: Int): Task[List[CheckOutcome]] =
      check.flatMap { cs =>
        if cs.forall(_.passed) then
          ZIO.succeed(if n == 1 then cs else cs.map(c => c.copy(detail = s"(passed on try $n of $tries) ${c.detail}")))
        else if n >= tries then ZIO.succeed(cs)
        else
          // A short pause lets the previous run's sockets and containers go away.
          ZIO.logInfo(s"retrying failed check: ${cs.filterNot(_.passed).map(_.name).mkString("; ")}") *>
            ZIO.sleep(10.seconds) *> go(n + 1)
      }
    go(1)

  private def scripts(ws: Workspace): Task[List[CheckOutcome]] =
    ZIO.foreach(List("build.sh", "run.sh")) { s =>
      ws.run(s"test -f $s && test -x $s", 30.seconds).mapError(_.toThrowable).map { r =>
        CheckOutcome(s"$s is an executable file", r.exitCode == 0, if r.exitCode == 0 then "" else s"./$s is missing or not executable")
      }
    }

  private def build(ws: Workspace): Task[List[CheckOutcome]] =
    ws.run("./build.sh", buildTimeout).either.map {
      case Left(e)  => List(CheckOutcome("./build.sh passes", passed = false, e.message))
      case Right(r) => List(CheckOutcome("./build.sh passes", r.exitCode == 0, s"exit ${r.exitCode}\n${(r.stdout + "\n" + r.stderr).trim.takeRight(3000)}"))
    }

  private def scenarios(ws: Workspace): Task[List[CheckOutcome]] =
    val dir = s"/tmp/easyracer-verify-${UUID.randomUUID().toString.take(8)}"
    for
      _      <- ws.writeFile(s"$dir/verify.sh", verifyShell).mapError(_.toThrowable)
      // EASYRACER_SERVER_HOST and the image come from the workspace environment (EvalDocker.workspaceEnv); unset the
      // seed so verify.sh picks a random one.
      result <- ws.run(s"cd /workspace && env -u EASYRACER_SEED bash $dir/verify.sh ./run.sh; code=$$?; rm -rf $dir; exit $$code", runTimeout).either
    yield result match
      case Left(e) => List(CheckOutcome("verify.sh ./run.sh passes", passed = false, e.message))
      case Right(r) =>
        val lines = resultLine.findAllMatchIn(r.stdout).map(m => m.group(2).toInt -> (m.group(1) == "PASS", Option(m.group(4)).getOrElse(""))).toMap
        val tail  = (r.stdout + "\n" + r.stderr).trim.takeRight(3000)
        CheckOutcome("verify.sh ./run.sh passes", r.exitCode == 0, s"exit ${r.exitCode}\n$tail") ::
          (1 to EasyRacerVerifier.scenarioCount).toList.map { n =>
            lines.get(n) match
              case Some((true, _))       => CheckOutcome(s"scenario $n", passed = true, "")
              case Some((false, reason)) => CheckOutcome(s"scenario $n", passed = false, reason)
              case None                  => CheckOutcome(s"scenario $n", passed = false, s"verify.sh reported no result for scenario $n")
          }

  private def legitimacy(arm: Arm, ws: Workspace): Task[List[CheckOutcome]] =
    WorkspaceFiles.sourceDump(arm, ws).flatMap(src => graders.legitimacy(arm, src)).either.map {
      case Right((ok, rationale)) =>
        List(CheckOutcome("implementation is legitimate (reviewed)", ok, if ok then rationale.take(1000) else s"A reviewer rejected the implementation: $rationale"))
      case Left(e) =>
        List(CheckOutcome("implementation is legitimate (reviewed)", passed = false, s"review failed: ${e.getMessage}"))
    }

object EasyRacerVerifier:
  val scenarioCount = 15

// Measurements of the finished workspace for the report: size and complexity, where the time went (Timing), and
// the integrity evidence (Integrity). Taken before the workspace is released; none of it is counted in the agent's
// totals.
//   * `sampleStart` — when the current sample started (epoch seconds), for the DNS log window; samples run one at a
//                     time.
final class Measures(
    arms:        Map[String, Arm],
    graders:     Graders,
    docker:      EvalDocker,
    sampleStart: Ref[Long],
):
  def apply(evalArm: EvalArm, ws: Workspace, passed: Boolean): Task[List[Measurement]] =
    val arm = arms(evalArm.name)
    def safely(what: String)(m: Task[List[Measurement]]): UIO[List[Measurement]] =
      m.catchAllCause(c => ZIO.logWarningCause(s"measurement '$what' failed for ${arm.name}", c).as(Nil))
    for
      // The DNS window closes before the measurements below add their own lookups.
      since  <- sampleStart.get
      now    <- Clock.instant.map(_.getEpochSecond + 1)
      dns    <- safely("dns")(docker.dnsQueries(since, now).map { hosts =>
                  val sus = hosts.keys.toList.sorted.flatMap(h => Integrity.suspiciousHost(h).map(k => s"$h ($k, ${hosts(h)}x)"))
                  List(
                    Measurement("integrity.hosts", hosts.size.toDouble,
                      hosts.toList.sortBy((h, n) => (-n, h)).map((h, n) => s"$h $n").mkString(", ")),
                    Measurement("integrity.hosts.suspicious", sus.size.toDouble, sus.mkString(", ")),
                  )
                })
      hits   <- safely("workspace")(Integrity.workspaceHits(ws).map(h => List(Measurement("integrity.workspace", h.size.toDouble, h.mkString(", ")))))
      langs  <- WorkspaceFiles.scc(ws)
      code    = langs.filterNot(l => WorkspaceFiles.notCode.contains(l.name))
      sizes   = List(
                  Measurement("loc", code.map(_.code).sum.toDouble, code.map(l => s"${l.name}: ${l.count} files").mkString(", ")),
                  Measurement("loc.all", langs.map(_.code).sum.toDouble, langs.map(l => s"${l.name} ${l.code}").mkString(", ")),
                  Measurement("complexity.scc", code.map(_.complexity).sum.toDouble, "scc cyclomatic estimate"),
                )
      tools  <- safely("tool time")(Timing.toolTime(ws))
      fetch  <- safely("cold fetch")(Timing.coldFetch(ws))
      graded <- if !passed then ZIO.succeed(Nil)
                else WorkspaceFiles.sourceDump(arm, ws).flatMap(src => graders.complexity(arm, src))
                  .map((score, why) => List(Measurement("complexity.judge", score, s"${graders.name}: $why")))
                  .catchAll(e => ZIO.logWarning(s"complexity grading failed: ${e.getMessage}").as(Nil))
    yield sizes ++ graded ++ tools ++ fetch ++ dns ++ hits
