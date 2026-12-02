package doeslangmatter

import com.jamesward.zio_evals.*
import zio.*
import zio.test.*

import java.nio.file.Files

// Runs EasyRacerVerifier against real workspaces in go-stdlib's image: the repository's go-stdlib client must pass
// every check, and a client that only prints `right` (or a fixed answer) must fail every scenario, since verify.sh
// seeds the server with a random seed. Requires Docker (and network access for Go modules); ignored when Docker is
// unavailable. Uses a stub grader, so no model is called.
object EasyRacerVerifierSpec extends ZIOSpecDefault:

  private val passGrader = new Graders:
    val name = "stub"
    def legitimacy(arm: Arm, source: String): Task[(Boolean, String)] = ZIO.succeed((true, "stub"))
    def complexity(arm: Arm, source: String): Task[(Double, String)]  = ZIO.succeed((1.0, "stub"))

  private def verifyFiles(files: Map[String, Array[Byte]]): Task[Verification] =
    ZIO.scoped {
      for
        (docker, arm, ws) <- Fixtures.goWorkspace(files)
        _       <- docker.pullScenarioImage()
        _       <- ws.run("chmod +x *.sh 2>/dev/null; true", 30.seconds).mapError(_.toThrowable)
        verify  <- ZIO.attemptBlocking(Files.readAllBytes(Fixtures.repo.resolve(".github/scripts/verify.sh")))
        arms     = Map(arm.name -> arm)
        v       <- EasyRacerVerifier(arms, passGrader, docker, verify, buildTimeout = 15.minutes, runTimeout = 10.minutes, tries = 2)
                     .verify(arm.evalArm("task"), ws)
        start   <- Ref.make(0L)
        m       <- Measures(arms, passGrader, docker, start)(arm.evalArm("task"), ws, v.passed)
        _       <- ZIO.logInfo(s"measurements: $m")
      yield v
    }

  private val ifDocker: TestAspectPoly =
    new TestAspectPoly:
      def some[R, E](spec: Spec[R, E])(implicit trace: Trace): Spec[R, E] =
        spec.whenZIO(Live.live(DockerSandbox.isAvailable))

  private def fake(answer: String) = s"#!/bin/sh\necho $answer\n".getBytes

  def spec = suite("EasyRacerVerifier")(
    test("the go-stdlib client passes every check") {
      for
        v <- verifyFiles(Fixtures.goClient)
        _ <- ZIO.logInfo(v.failures.map(f => s"${f.name}: ${f.detail}").mkString("\n"))
      yield assertTrue(v.passed, v.checks.count(_.name.startsWith("scenario ")) == EasyRacerVerifier.scenarioCount)
    },
    test("a client that prints a fixed answer fails every scenario") {
      verifyFiles(Fixtures.goClient.updated("run.sh", fake("right"))).map { v =>
        assertTrue(!v.passed, v.failures.count(_.name.startsWith("scenario ")) == EasyRacerVerifier.scenarioCount)
      }
    },
    test("a missing build.sh fails before anything runs") {
      verifyFiles(Fixtures.goClient - "build.sh").map { v =>
        assertTrue(!v.passed, v.failures.map(_.name) == List("build.sh is an executable file"), !v.checks.exists(_.name.startsWith("scenario ")))
      }
    },
  ) @@ ifDocker @@ TestAspect.sequential @@ TestAspect.withLiveClock @@ TestAspect.withLiveSystem @@ TestAspect.timeout(45.minutes)
