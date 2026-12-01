package doeslangmatter

import com.jamesward.zio_evals.*
import zio.*

import java.nio.file.{Files, Path, Paths}

// Shared test setup: the repository this harness lives in, and the go-stdlib client in it, which serves as the
// known-good reference (it passes every scenario in CI).
object Fixtures:
  val repo: Path = Paths.get("..").toAbsolutePath.normalize

  def goArm: Task[Arm] =
    Arms.all(repo).map(_.find(_.name == "go-stdlib-basic")).someOrFail(RuntimeException("go-stdlib has no .template"))

  // go-stdlib's sources, plus the two scripts the eval asks for.
  def goClient: Map[String, Array[Byte]] =
    val dir = repo.resolve("go-stdlib")
    List("go.mod", "go.sum", "main.go").map(f => f -> Files.readAllBytes(dir.resolve(f))).toMap ++ Map(
      "build.sh" -> "#!/bin/sh\nset -e\ngo build -o easyracer .\n".getBytes,
      "run.sh"   -> "#!/bin/sh\nexec ./easyracer \"$@\"\n".getBytes,
    )

  // A workspace on the eval daemon in go-stdlib's image.
  def goWorkspace(files: Map[String, Array[Byte]] = Map.empty): ZIO[Scope, Throwable, (EvalDocker, Arm, Workspace)] =
    for
      docker <- Dind.start
      arm    <- goArm
      verify <- ZIO.attemptBlocking(Files.readAllBytes(repo.resolve(".github/scripts/verify.sh")))
      images <- docker.ensureImages(Paths.get("docker", "base"), verify, List(arm.subject))
      ws     <- docker.sandbox(images(arm.client)).provision(WorkspaceSpec(seedFiles = files)).mapError(_.toThrowable)
    yield (docker, arm, ws)
