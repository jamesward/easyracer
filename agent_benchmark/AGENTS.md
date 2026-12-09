# AGENTS.md: agent_benchmark

Measures how much time and how many tokens a coding agent (Claude Code) needs to take an Easy Racer client from
an empty directory to verified done, for two arms (basic, pro) of every client with a `.template/`. See `README.md`
for the method. Derived from `does_lang_matter`; the Scala package is still `doeslangmatter`.

## Skills

- Follow the `zen-of-projects` Skill. Extract the Skills with `./sbta extractSkillsJars` into the gitignored `.kiro/skills/`, and read the relevant ones before working.
- For Scala 3 and ZIO code (writing or reviewing it), follow `zen-of-scala`.
- For design, domain modeling, effects and testing strategy, follow `zen-of-james`.

## MCP

- The `sbta` server (this build's `./sbta --mcp`, stdio) is registered in `.mcp.json` (Claude Code) and
  `.kiro/settings/mcp.json` (Kiro). Use its tools for sbt work (`compile`, `test`, `run`, `sbt-task`, …); in Claude
  Code they're deferred, so load them with ToolSearch. Without them, fall back to `./sbta <command>`.

## Build, Test & Dev Workflow

- Working on zio-evals from source: list its checkout (`../../zio-evals`, the sibling of the easyracer checkout) in the gitignored `.local-deps` (sbt-local-deps), and the build uses its source instead of the release; list `../../zio-decisions` and `../../zio-acp` too to build those from source. The harness is the project `harness`, made current on load.
- Validation (what CI runs, `.github/workflows/agent-benchmark.yaml`): `./sbta 'Test/compile; testFull'`. It needs Docker (the tests start the eval daemon) and network access (Go modules), takes several minutes, and calls no model. Docker-backed specs are ignored when Docker is unavailable.
- Eval (paid: every arm runs Claude Code, and the graders call Claude or Jev): `./sbta -Deval.clients=go-stdlib -Deval.samples=1 run`. `-Deval.*` options are forwarded to the forked eval JVM (`build.sbt`) and documented in `Main.scala`. Never run it from CI or a maintenance routine.
- README update from a report: `./sbta "runMain doeslangmatter.UpdateReadme <report.json>"`. It writes only arms with at least 5 samples (`Report.minSamplesForReadme`).
- Trajectories are ATIF (zio-evals' `atif`, `TrajectoryFiles`): `Trajectories` writes each attempt's live (from its
  Claude Code stream, `target/logs/<run>/*.jsonl`) to `target/trajectories/<run>/`, its recorded one when it ends, and
  each sample's to `results/<run>/trajectories/`. Explore them with `./sbta inspector` (zio-evals' `TrajectoryInspector`,
  http://127.0.0.1:8079, off soness's 8078; paths after the alias for other directories); `Timing.toolTime` reads
  the tool calls' times from them. A running eval's attempts are there too, rewritten every few seconds.
- Cheap paid smoke test of the agent path (Claude haiku in go-stdlib's image, about $0.07): `./sbta "Test/runMain doeslangmatter.SmokeMain"`.
- Jev graders use `zio-decisions` (`typesafe.TypeSafe.live`). `TYPESAFE_API_KEY` can come from the gitignored `.env`, which sbt-dotenv passes to the forked test JVM; for `run`, export it in the shell.

## Project facts

- Arms come from the repository (`Arms.all`, `-Deval.repo`, default `..`): a client is a subject when it has `.template/AGENTS.md` and `.template/Dockerfile`, and gets a pro arm only when `.template/.mcp.json` has servers or `.template/.claude/skills/` has skills. Client labels come from the README's client table.
- The task is built from the repository's `RULES.md` (`Prompt.task`), which must keep its `## Scenarios` section.
- Verification uses the repository's `.github/scripts/verify.sh`, the script CI runs. It is also installed in the base image as `easyracer-verify` for the agent; the verifier writes its own copy for each check. `verify.sh` reaches the scenario server at `EASYRACER_SERVER_HOST`, which workspaces get as the eval network's gateway.
- Docker: evals run on a dedicated docker-in-docker daemon (`Dind` in `EvalDocker.scala`: container `dlm-dind`, volume `dlm-dind-data`, socket `$XDG_RUNTIME_DIR/dlm-dind/docker.sock`, network `dlm`), started on the host's Docker. Tests use it too. Don't run workspaces on the host daemon: scenario 3 is unreliable there (see README "Docker").
- Images: `docker/base` (system tools, Docker CLI 29.8.1, scc 4.1.0, Claude Code 2.1.285, `easyracer-verify`) and one per client from its `.template/Dockerfile` (`FROM ${BASE}`), tagged with a hash of the base Dockerfile, `verify.sh` and the client Dockerfile. Toolchain versions are pinned in each Dockerfile; bumping one changes the measured environment, so record it with the results.
- The eval daemon's DNS logger is `coredns/coredns:1.14.7` (pinned like the toolchains).

## Exceptions

- The agent-facing scenario image is `ghcr.io/jamesward/easyracer:latest`, not a pinned tag: it is the tag RULES.md uses, and the report records the pulled digest, so a run can be tied to the exact image.
