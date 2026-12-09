package doeslangmatter

import com.jamesward.zio_evals.*
import com.jamesward.zio_evals.cli.ClaudeCliAgentLoop
import com.jamesward.zio_decisions.DecisionModel
import com.jamesward.zio_decisions.typesafe.TypeSafe
import zio.*
import zio.http.Client

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path, Paths}
import java.time.format.DateTimeFormatter
import java.time.{LocalDateTime, ZoneId}
import scala.jdk.CollectionConverters.*
import scala.util.Using

// Runs the Easy Racer eval: two arms (basic, pro) per client of the repository that has a `.template` (see Arms).
// Options (JVM system properties):
//   -Deval.repo=..                       the easyracer checkout (default: the parent of this directory)
//   -Deval.clients=java-loom,go-stdlib   clients to run (default: every client with a .template)
//   -Deval.variants=basic,pro            arms per client (default: both)
//   -Deval.samples=1                     samples per arm (the README's Agent Experience needs at least 5)
//   -Deval.model=claude-opus-5-5         agent model (Claude Code --model): Opus 5.5, pinned by full name
//   -Deval.judgeModel=<model>            Claude grader model when Jev is not configured (default: eval.model)
//   -Deval.maxAttempts=1                 agent attempts per sample (a failed verification is fed back); the task
//                                        already tells the agent to keep going until every scenario passes
//   -Deval.agentTimeoutMinutes=60        per attempt: the agent's time limit, stated in the task
//   -Deval.maxBudgetUsd=30               Claude Code --max-budget-usd per attempt
//   -Deval.out=results                   output directory
object Main extends ZIOAppDefault:

  // A full model name, not the `opus` alias (which moves to whatever Opus is newest), so results stay tied to one model.
  val defaultModel = "claude-opus-5-5"

  private def prop(name: String): UIO[Option[String]] = System.property(s"eval.$name").orElseSucceed(None).map(_.filter(_.trim.nonEmpty))
  private def intProp(name: String, default: Int): UIO[Int] = prop(name).map(_.flatMap(_.toIntOption).getOrElse(default))

  // Claude Code auth inside the containers: a forwarded CLAUDE_CODE_OAUTH_TOKEN
  // or ANTHROPIC_API_KEY (preferred), otherwise a copy of the host's stored
  // login. The copy is readable by the agent's code in the sandbox.
  private def credentialSeed: Task[Map[String, Array[Byte]]] =
    ZIO.foreach(ClaudeCliAgentLoop.authEnvVars)(v => System.env(v).map(_.filter(_.trim.nonEmpty))).flatMap { envs =>
      if envs.exists(_.nonEmpty) then ZIO.succeed(Map.empty)
      else
        for
          home  <- System.property("user.home").someOrFail(RuntimeException("no user.home"))
          file   = Paths.get(home, ".claude", ".credentials.json")
          bytes <- ZIO.attemptBlocking(Files.readAllBytes(file))
                     .mapError(e => RuntimeException(s"no Claude credentials: set CLAUDE_CODE_OAUTH_TOKEN (`claude setup-token`) or log in ($e)"))
          _     <- ZIO.logWarning("copying ~/.claude/.credentials.json into each sandbox; prefer CLAUDE_CODE_OAUTH_TOKEN from `claude setup-token`")
        yield Map("/home/agent/.claude/.credentials.json" -> bytes)
    }

  // The host judge's Claude config directory (CLAUDE_CONFIG_DIR, set by build.sbt): emptied, then given only the
  // credentials (unless they come from the environment), so the user's CLAUDE.md, skills, plugins, settings and
  // memory don't reach it.
  private def isolateJudgeConfig(creds: Map[String, Array[Byte]]): Task[Unit] =
    System.env("CLAUDE_CONFIG_DIR").flatMap {
      case None =>
        ZIO.fail(RuntimeException("CLAUDE_CONFIG_DIR is not set: run the eval with `./sbta run`, which isolates the judge's Claude config"))
      case Some(dir) =>
        ZIO.attemptBlocking {
          val d = Paths.get(dir)
          if Files.exists(d) then
            Using.resource(Files.walk(d))(_.iterator().asScala.toList.reverse.filterNot(_.equals(d)).foreach(Files.delete))
          Files.createDirectories(d)
          creds.values.headOption.foreach(bytes => Files.write(d.resolve(".credentials.json"), bytes))
        }
    }

  // One tiny request from inside a workspace, with the credentials the agents get, so an expired or revoked login
  // stops the run before any sample instead of recording every sample as a failure with 0 tokens. The check can
  // refresh an expired access token, which rotates the refresh token, so the seed it returns carries the credentials
  // read back from the workspace: the agents (and the judge) must get those, not the pre-refresh copies.
  private def checkWorkspaceAuth(
      docker: EvalDocker, image: String, cpus: Option[String], scenarioImage: String, seed: Map[String, Array[Byte]]
  ): Task[Map[String, Array[Byte]]] =
    ZIO.scoped {
      for
        authEnv <- ZIO.foreach(ClaudeCliAgentLoop.authEnvVars)(v => System.env(v).map(_.filter(_.trim.nonEmpty).map(v -> _))).map(_.flatten.toMap)
        ws      <- docker.sandbox(image, cpus, scenarioImage).provision(WorkspaceSpec(seedFiles = seed)).mapError(_.toThrowable)
        r       <- ws.exec(
                     List("claude", "-p", "Reply with the single word: ok", "--setting-sources", "", "--strict-mcp-config",
                       "--output-format", "json", "--model", "haiku"),
                     2.minutes, env = authEnv + ("CLAUDE_CODE_DISABLE_AUTO_MEMORY" -> "1"),
                   ).mapError(_.toThrowable)
        failed   = r.exitCode != 0 || r.stdout.contains("\"is_error\":true")
        _       <- ZIO.fail(RuntimeException(
                     s"Claude Code can't authenticate inside a workspace (log in again, or set CLAUDE_CODE_OAUTH_TOKEN from `claude setup-token`): " +
                       (r.stdout + r.stderr).trim.take(1000)
                   )).when(failed)
        refreshed <- ZIO.foreach(seed.keys.find(_.endsWith(".credentials.json")).toList) { path =>
                       ws.readFile(path).map(bytes => Map(path -> bytes)).orElseSucceed(Map.empty)
                     }.map(_.foldLeft(Map.empty[String, Array[Byte]])(_ ++ _))
        _       <- ZIO.logInfo("claude authenticated inside a workspace")
      yield seed ++ refreshed
    }

  private def graders(judgeModel: String, task: String): ZIO[Scope, Throwable, Graders] =
    System.env("TYPESAFE_API_KEY").map(_.filter(_.trim.nonEmpty)).flatMap {
      case Some(_) =>
        (Client.default >>> TypeSafe.live).build.map(env => Graders.jev(env.get[DecisionModel], task))
      case None => ZIO.succeed(Graders.claude(judgeModel, task))
    }

  private def commit(repo: Path): UIO[String] =
    HostProcess.run(List("git", "-C", repo.toString, "rev-parse", "--short", "HEAD"), 30.seconds)
      .map(r => if r.exitCode == 0 then r.stdout.trim else "unknown").orElseSucceed("unknown")

  def run =
    ZIO.scoped {
      for
        startedAt  <- Clock.localDateTime
        model      <- prop("model").map(_.getOrElse(defaultModel))
        judgeModel <- prop("judgeModel").map(_.getOrElse(model))
        samples    <- intProp("samples", 1)
        attempts   <- intProp("maxAttempts", 1)
        timeoutMin <- intProp("agentTimeoutMinutes", 60)
        budget     <- prop("maxBudgetUsd").map(_.getOrElse("30"))
        repo       <- prop("repo").map(r => Paths.get(r.getOrElse("..")).toAbsolutePath.normalize)
        clientsArg <- prop("clients").map(_.map(_.split(",").map(_.trim).filter(_.nonEmpty).toSet))
        variantArg <- prop("variants").map(_.map(_.split(",").map(_.trim).filter(_.nonEmpty).toSet))
        // CPUs every workspace is pinned to (a cpuset list like "8-15"), or "none"; see Cpus.
        cpus       <- prop("cpus").map(_.filter(_.nonEmpty).fold(Cpus.default)(c => Option.when(c != "none")(c)))
        outRoot    <- prop("out").map(o => Paths.get(o.getOrElse("results")).toAbsolutePath)
        stamp       = startedAt.format(DateTimeFormatter.ofPattern("yyyyMMdd-HHmmss"))
        outDir      = outRoot.resolve(stamp)
        _          <- ZIO.attemptBlocking(Files.createDirectories(outDir))

        docs       <- Prompt.documents(repo)
        scenarioImage <- prop("scenarioImage").map(_.filter(_.nonEmpty).getOrElse(Prompt.image))
        task        = Prompt.task(docs, timeoutMin, scenarioImage)
        verifySh   <- ZIO.attemptBlocking(Files.readAllBytes(repo.resolve(".github/scripts/verify.sh")))
        allArms    <- Arms.all(repo)
        known       = allArms.map(_.client).toSet
        unknown     = clientsArg.getOrElse(Set.empty) -- known
        _          <- ZIO.fail(RuntimeException(s"unknown clients (or without a .template): ${unknown.mkString(", ")}; known: ${known.toList.sorted.mkString(", ")}")).when(unknown.nonEmpty)
        badVariant  = variantArg.getOrElse(Set.empty) -- Variant.values.map(_.id).toSet
        _          <- ZIO.fail(RuntimeException(s"unknown variants: ${badVariant.mkString(", ")}")).when(badVariant.nonEmpty)
        arms        = allArms.filter(a => clientsArg.forall(_.contains(a.client)) && variantArg.forall(_.contains(a.variant.id)))
        subjects    = arms.map(_.subject).distinctBy(_.name)
        repoCommit <- commit(repo)

        // Everything Docker runs on a dedicated docker-in-docker daemon.
        docker     <- Dind.start
        images     <- docker.ensureImages(Paths.get("docker", "base"), verifySh, subjects)
        scenarioImg <- docker.pullScenarioImage(scenarioImage)
        creds      <- credentialSeed
        seed       <- checkWorkspaceAuth(docker, images.values.head, cpus, scenarioImage, creds)
        _          <- isolateJudgeConfig(seed)
        _          <- ZIO.foreachDiscard(cpus)(docker.checkCpuset(images.values.head, _))
        _          <- ZIO.logInfo(s"workspaces pinned to CPUs ${cpus.getOrElse("(not pinned)")}")
        grader     <- graders(judgeModel, task)

        agent = ClaudeCliAgentLoop(
                  maxBudgetUsd = budget,
                  runTimeout   = timeoutMin.minutes,
                  workspaceEnv = Map(
                    // Builds and test runs can be long: raise Claude's Bash limits.
                    "BASH_DEFAULT_TIMEOUT_MS" -> "600000",
                    "BASH_MAX_TIMEOUT_MS"     -> "3600000",
                  ),
                )
        byName = arms.map(a => a.name -> a).toMap
        logDir  = Paths.get("target", "logs", stamp).toAbsolutePath
        sampleStart <- Ref.make(0L)
        wsArms = arms.map(a => WorkspaceArm(a.evalArm(task), WorkspaceSpec(seedFiles = seed, image = Some(images(a.client)))))
        // Each workspace image differs, so the sandbox's default image is unused.
        sandbox = docker.sandbox(images.values.head, cpus, scenarioImage)
        trajectories <- Trajectories.make(stamp, logDir, model, arms.map(a => a.name -> a.evalArm(task).effectiveTask(task)).toMap)
        _      <- trajectories.follow()
        _      <- ZIO.logInfo(s"live trajectories: ${trajectories.live} (./sbta inspector)")
        before <- Ref.make(Set.empty[String])
        observer = new WorkspaceObserver:
                     override def sampleStarted(arm: EvalArm, modelId: String, sample: Int): UIO[Unit] =
                       ZIO.logInfo(s"=== ${arm.name} sample $sample === (live stream: $logDir/${arm.name}-$sample-attempt-<n>.jsonl)") *>
                         trajectories.sampleStarted(arm, sample) *>
                         Clock.instant.flatMap(t => sampleStart.set(t.getEpochSecond - 1)) *>
                         docker.easyracerContainers(scenarioImage).orElseSucceed(Set.empty).flatMap(before.set)
                     override def attemptFinished(arm: EvalArm, a: WorkspaceAttempt): UIO[Unit] =
                       trajectories.attemptFinished(arm, a) *> ZIO.logInfo(
                         s"${arm.name} attempt ${a.attempt}: passed=${a.verification.passed} wall=${WorkspaceStats.fmtDuration(a.wallMs.toDouble)} " +
                           s"tokens=${a.usage.totalTokens} cost=${a.usage.costUsd} failing=${a.verification.failures.map(_.name).mkString("; ")}"
                       )
                     override def sampleFinished(r: WorkspaceSampleResult): UIO[Unit] =
                       // Remove scenario-server containers the agent left running.
                       (before.get <*> docker.easyracerContainers(scenarioImage).orElseSucceed(Set.empty)).flatMap((b, a) => docker.removeContainers(a -- b)) *>
                         writeJson(outDir.resolve(s"${r.arm}-${r.sample}.json"), EvalCodecs.encode(Timing.withToolTime(r))).ignoreLogged *>
                         trajectories.sampleFinished(r, outDir.resolve("trajectories"))
        config = WorkspaceEvalRunner.Config(
                   maxAttempts  = attempts,
                   agentTimeout = timeoutMin.minutes,
                   measure      = Measures(byName, grader, docker, sampleStart).apply,
                   exportTo     = Some((arm, _, n) => outDir.resolve("workspaces").resolve(s"${arm.name}-$n")),
                   streamLog    = Some((arm, _, n, k) => trajectories.streamLog(arm, n, k)),
                 )
        spec    = EvalSpec(task = task, criteria = Graders.legitimacyCriteria)
        // Tool time comes from the attempts' trajectories, which the workspace measurements don't see.
        results <- WorkspaceEvalRunner.run(spec, wsArms, List(model), samples, agent, sandbox, EasyRacerVerifier(byName, grader, docker, verifySh), config, observer)
                     .map(_.map(Timing.withToolTime))

        integrity = Report.integrity(results)
        report = RunReport(
                   startedAt.atZone(ZoneId.systemDefault()).toString, model, grader.name, scenarioImg,
                   s"the clients in github.com/jamesward/easyracer@$repoCommit",
                   images, Report.summarize(arms, results, integrity), integrity, results, cpus,
                 )
        _  <- writeJson(outDir.resolve("report.json"), EvalCodecs.encode(report))
        md  = Report.markdown(report)
        _  <- writeJson(outDir.resolve("report.md"), md)
        _  <- Console.printLine(md)
        _  <- Console.printLine(s"Results: $outDir")
      yield ()
    }

  private def writeJson(path: Path, text: String): Task[Unit] =
    ZIO.attemptBlocking(Files.writeString(path, text, StandardCharsets.UTF_8)).unit
