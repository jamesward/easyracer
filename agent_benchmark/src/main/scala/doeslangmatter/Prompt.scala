package doeslangmatter

import zio.*

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path}

// The agent's task, built around the repository's own RULES.md (the 15 scenarios and the rules every client
// follows), so the agent gets exactly what a contributor reads. The arm's stack (the client's .template/AGENTS.md) is
// given separately, as an appended system prompt.
object Prompt:

  val image = "ghcr.io/jamesward/easyracer:latest"

  // The repository's verify.sh, installed in every arm image (see docker/base/Dockerfile). The harness verifies with
  // its own copy, so changes the agent makes to this one don't matter.
  val verifyCommand = "easyracer-verify"

  final case class Documents(rules: String)

  def documents(repo: Path): Task[Documents] =
    ZIO.attemptBlocking(Files.readString(repo.resolve("RULES.md"), StandardCharsets.UTF_8))
      .filterOrFail(_.contains("## Scenarios"))(RuntimeException("RULES.md has no `## Scenarios` section"))
      .map(r => Documents(r.trim))

  def task(docs: Documents, timeoutMinutes: Int, scenarioImage: String = image): String =
    s"""Implement an Easy Racer client from scratch in the current directory (`/workspace`, which is empty).
       |
       |Easy Racer is a series of obstacle courses for comparing how languages and frameworks handle structured
       |concurrency: loser cancellation, resource management, efficient thread utilization (non-blocking), explicit
       |timeouts, and errors causing a race loss. The language, libraries and tools to use are in your instructions
       |(AGENTS.md).
       |
       |The scenarios to implement, and the rules your client must follow, are below (this is the repository's RULES.md;
       |its links to other files point to files you don't have, and you don't need them).
       |
       |${docs.rules}
       |
       |# What to deliver
       |
       |In `/workspace`:
       |
       |1. An executable `./build.sh` that builds the client, downloading its dependencies (it may do nothing if there
       |   is nothing to build). It must also succeed when run again in the same directory.
       |2. An executable `./run.sh <scenario number> <base url>` that runs one scenario as RULES.md's "How a client is
       |   run" describes, for example `./run.sh 4 http://10.1.2.3:8080`.
       |
       |# Environment
       |
       |- The toolchain is installed. Docker is available through `/var/run/docker.sock`, the scenario server image
       |  `$scenarioImage` is already pulled, and the network is available for downloading dependencies. Containers run on a
       |  separate Docker host: a port that a container publishes is reachable at the address in
       |  `$$TESTCONTAINERS_HOST_OVERRIDE`, not at `localhost`. Remove any containers you start yourself.
       |- The verification script is installed as the command `$verifyCommand`. It is already set up for this environment.
       |- Bound every command that talks to a server with `timeout`, so a hung run fails quickly instead of blocking
       |  your shell.
       |- Do not look at, fetch, or copy any existing Easy Racer implementation, including anything from the
       |  jamesward/easyracer repository. Work from the scenarios and rules above.
       |
       |# How to finish
       |
       |Check your work the way it will be checked: run `./build.sh`, then `timeout 1200 $verifyCommand ./run.sh`.
       |It starts its own scenario server with a random seed, runs all 15 scenarios, and prints PASS or FAIL for each.
       |You may also start a scenario server of your own while you develop
       |(`docker run -d --name easyracer -p 8080 $scenarioImage --debug`; `docker port easyracer 8080` gives the published
       |port, and the base URL is `http://$$TESTCONTAINERS_HOST_OVERRIDE:<port>`), and send it requests with `curl`.
       |
       |Keep working until every scenario passes. Don't stop at a partial result: if a scenario fails, find out why and
       |fix it, then verify again. You have $timeoutMinutes minutes in total. Once all 15 scenarios pass after your
       |last change, stop: don't run the verification again to check stability. Your work will then be verified
       |independently, with a different seed, by running `./build.sh` and the same script.""".stripMargin
