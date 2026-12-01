package doeslangmatter

import com.jamesward.zio_evals.*
import com.jamesward.zio_evals.cli.ClaudeCliAgentLoop
import zio.*

import java.nio.file.{Files, Paths}

// Paid smoke test of the whole agent path at minimal cost: Claude Code (haiku)
// inside go-stdlib's container writes a tiny program, a verifier feeds back a
// deliberate failure, and the resumed session fixes it. Checks that auth,
// coding tools, session resume, and usage/cost accounting work in a workspace.
//   ./sbt "Test/runMain doeslangmatter.SmokeMain"
object SmokeMain extends ZIOAppDefault:
  def run =
    ZIO.scoped {
      for
        docker <- Dind.start
        goArm  <- Fixtures.goArm
        verify <- ZIO.attemptBlocking(Files.readAllBytes(Fixtures.repo.resolve(".github/scripts/verify.sh")))
        images <- docker.ensureImages(Paths.get("docker", "base"), verify, List(goArm.subject))
        image   = images(goArm.client)
        home   <- System.property("user.home").someOrFail(RuntimeException("no home"))
        creds  <- ZIO.attemptBlocking(Files.readAllBytes(Paths.get(home, ".claude", ".credentials.json")))
        arm     = WorkspaceArm(
                    EvalArm("smoke", "smoke", policy = AgentPolicy(coding = true),
                      taskOverride = Some("Create hello.go in the current directory: a Go program printing exactly `hello`. Run it with `go run hello.go` to check. Be brief.")),
                    WorkspaceSpec(seedFiles = Map("/home/agent/.claude/.credentials.json" -> creds), image = Some(image)),
                  )
        attempt <- Ref.make(0)
        verifier = new WorkspaceVerifier:
                     def verify(a: EvalArm, ws: Workspace): Task[Verification] =
                       attempt.updateAndGet(_ + 1).flatMap { n =>
                         ws.run("go run hello.go", 5.minutes).mapError(_.toThrowable).map { r =>
                           val out = r.stdout.trim
                           // Demand a change on the first attempt to exercise resume.
                           if n == 1 then Verification(List(CheckOutcome("prints hello, world", out == "hello, world", s"printed `$out`; it must print exactly `hello, world`")))
                           else Verification(List(CheckOutcome("prints hello, world", out == "hello, world", s"printed `$out`")))
                         }
                       }
        results <- WorkspaceEvalRunner.run(
                     EvalSpec("(override)", "n/a"), List(arm), List("haiku"), 1,
                     ClaudeCliAgentLoop(maxBudgetUsd = "1.00", runTimeout = 10.minutes), docker.sandbox(image), verifier,
                     WorkspaceEvalRunner.Config(
                       maxAttempts = 3, agentTimeout = 10.minutes,
                       measure = (_, ws, _) => Timing.toolTime(ws),
                       streamLog = Some((_, _, n, k) => Paths.get("target", "logs", "smoke", s"smoke-$n-attempt-$k.jsonl").toAbsolutePath),
                     ),
                   )
        r = results.head
        _ <- ZIO.foreachDiscard(r.attempts)(a =>
               Console.printLine(s"attempt ${a.attempt}: passed=${a.verification.passed} error=${a.error} wallMs=${a.wallMs} " +
                 s"tokens=${a.usage.totalTokens} cacheRead=${a.usage.cacheReadTokens} costUsd=${a.usage.costUsd} turns=${a.usage.turns}")
             )
        _ <- Console.printLine(s"SMOKE passed=${r.passed} attempts=${r.attempts.size} totals=${r.totals}")
        _ <- Console.printLine(s"SMOKE measurements: ${r.measurements.map(m => s"${m.name}=${m.value} (${m.detail})").mkString("; ")}")
      yield ()
    }
