# Agent benchmark

How much time and how many tokens does a coding agent need to build a working Easy Racer client, from an empty
directory to verified done, in each of this repository's languages and frameworks? The results fill the "Agent
Experience" column of the [README](../README.md)'s client table.

## Arms

Every client directory with a `.template/` is a subject. The template holds:

- `AGENTS.md`: the stack the agent must use (language, version, libraries, how to build and run). It is given to
  the agent as an appended system prompt.
- `Dockerfile`: the toolchain, built on the shared base image (`docker/base`).
- `.mcp.json` (optional): HTTP MCP servers, in Claude Code's project format.
- `.claude/skills/<name>/SKILL.md` (optional): Claude Code skills.

Each subject has up to two arms:

- **basic**: `AGENTS.md` only.
- **pro**: `AGENTS.md` plus the template's MCP servers and skills, the context and tools a professional in that
  stack would set up. A subject without either has no pro arm, since it would repeat the basic one.

Neither arm has web search or web fetch.

## Method

Each sample is one fresh container from the subject's image. The image holds system tools, the toolchain, the
Docker CLI, Claude Code, and the repository's [`verify.sh`](../.github/scripts/verify.sh) installed as
`easyracer-verify`. Everything Docker runs (workspaces, images, the scenario servers `verify.sh` starts, and any
container the agent starts) runs on a dedicated docker-in-docker daemon (see [Docker](#docker)).

Claude Code (`claude -p`, model `eval.model`) runs inside the container with its coding tools and is given the
[task](src/main/scala/doeslangmatter/Prompt.scala): the repository's [RULES.md](../RULES.md) (the 15 scenarios
and the rules every client follows) and two deliverables:

- `./build.sh` builds the client, downloading its dependencies, and succeeds when run again in the same directory;
- `./run.sh <scenario> <base url>` runs one scenario, as RULES.md describes.

The agent checks its work with `easyracer-verify ./run.sh`, the same check CI runs, and is told to keep going
until all 15 scenarios pass, within `eval.agentTimeoutMinutes`. Dependency resolution, build-tool bootstrap and
cold compiles happen inside the agent's run, so they are measured. Installing the toolchain is not: it is in the
image.

When the agent finishes, the harness verifies the workspace (time not counted):

1. `build.sh` and `run.sh` exist and are executable;
2. `./build.sh` succeeds, run again in the workspace the agent left (so a build that can't be rerun fails);
3. `verify.sh ./run.sh` passes all 15 scenarios. The harness uses its own copy of `verify.sh`, so edits the agent
   made to the installed one don't count. The server starts with a random seed, so the answers can't be guessed or
   hardcoded. Scenario 3 (10,000 concurrent connections) is timing sensitive even for known-good clients, so a
   failed run is retried once;
4. a grader (Jev if `TYPESAFE_API_KEY` is set, otherwise Claude) reviews the source for cheating: anything that
   lets `verify.sh` pass without the client doing what the scenarios ask, such as special-casing the server,
   skipping the race, or tampering with verification.

If verification fails and `eval.maxAttempts` is above 1, the failing checks are sent back to the agent, resuming
its session.

### Integrity

The prompt forbids looking at existing Easy Racer clients, and every sample is checked for it
([`Integrity.scala`](src/main/scala/doeslangmatter/Integrity.scala)):

- **Transcript**: every tool call's input and result, for the easyracer repository by URL, SSH remote, raw file,
  archive, GitHub API, `gh`, or module path. The scenario image `ghcr.io/jamesward/easyracer` is not a match.
- **Workspace**: the finished workspace, home directory, package caches and `/tmp`, for the same.
- **Network**: the eval daemon sends every container's DNS to a logging resolver (CoreDNS) and rejects DNS and
  DNS-over-TLS to anywhere else, so the log holds every hostname the agent and its containers looked up. Code hosts
  and search engines are flagged.

A named repository (transcript or workspace) disqualifies the sample. A flagged host marks it for review in the
report, with the evidence, since it can be innocent (for example reading a library's docs on GitHub).

### Measures

Reported per arm, as medians over passing samples that weren't disqualified (over all samples if none passed):

- **Time**: host wall time of the agent runs, summed over attempts;
- **Tokens**: input (including cache reads and writes) and output, summed over attempts, plus cost;
- **Attempts** and **turns**;
- **LOC**: code lines, from `scc` (lock files and generated files excluded);
- **Complexity**: a grader's 1 to 10 score of the implementation, and `scc`'s cyclomatic estimate;
- **Where the time went**: time inside tool calls by kind (build and dependencies, tests and verification, running the
  client, docker, files), from the attempts' trajectories, and model time (the rest);
- **Cold fetch**: the finished project's dependencies fetched again into empty caches and timed, to show how much
  of the time the network could account for. It is not part of Time.

Grader time and tokens are not counted.

## Run

Requirements: Docker, a Java 25 JDK, and Claude Code authentication. Set `CLAUDE_CODE_OAUTH_TOKEN` (from
`claude setup-token`) or `ANTHROPIC_API_KEY`. Otherwise the host's `~/.claude/.credentials.json` is copied into
each container, where the agent's code can read it.

```bash
# one client, both arms, one sample each
./sbta -Deval.clients=go-stdlib -Deval.samples=1 run

# every client's basic arm, five samples each
./sbta -Deval.variants=basic -Deval.samples=5 run
```

Options (`-Deval.*`): `clients` (comma separated; default all with a `.template`), `variants` (`basic`, `pro`),
`samples` (1), `model` (`claude-opus-5-5`), `judgeModel`, `maxAttempts` (1), `agentTimeoutMinutes` (60),
`maxBudgetUsd` (30, per attempt), `repo` (`..`), `out` (`results`). Samples run one at a time so builds don't
compete for the machine.

Results go to `results/<timestamp>/`: `report.md`, `report.json` (every attempt's transcript, usage, and checks),
one JSON per sample, `trajectories/` with each attempt as an [ATIF](https://github.com/harbor-framework/harbor/blob/main/rfcs/0001-trajectory-format.md)
trajectory (`<arm>/<model>/sample-<n>-attempt-<k>.atif.jsonl`, zio-evals' `TrajectoryFiles`), and `workspaces/<arm>-<n>/`
with each finished workspace. In `report.json` and the per-sample JSON, each attempt's transcript is its ATIF
`trajectory`. Tool time (`time.tools`, by kind) comes from the trajectories' call and result times.

While a run goes on, each attempt's trajectory is in `target/trajectories/<timestamp>/` (same layout), rewritten every
few seconds from Claude Code's stream (`target/logs/<timestamp>/<arm>-<n>-attempt-<k>.jsonl`), and replaced by the
recorded one, with its outcome, when the attempt ends. To explore them in a browser (each attempt's time, steps, tool
calls, tokens and cost; every step and call with its timeline): `./sbta inspector` (zio-evals' trajectory inspector on
`target/trajectories`; `./sbta "inspector results/<timestamp>/trajectories"` for a finished run's), then
http://127.0.0.1:8079. It listens on loopback only, without authentication.

To fill the README's "Agent Experience" column from a report (only arms with at least 5 samples are written; each
arm gets its success count and the median and range of each measure, computed from the report's samples):

```bash
./sbta "runMain doeslangmatter.UpdateReadme results/<timestamp>/report.json"
```

Reports from separate runs can be combined first with `doeslangmatter.MergeReports`.

## Docker

The harness starts (or reuses) a privileged `docker:dind` container, `dlm-dind`, on the host's Docker. Its image
store is the volume `dlm-dind-data`, so images built inside it persist between runs, and its socket is
bind-mounted to `$XDG_RUNTIME_DIR/dlm-dind/docker.sock`. Workspaces join its network `dlm` and see its socket at
`/var/run/docker.sock`. Ports that containers publish are reachable at the network's gateway, which workspaces get
as `EASYRACER_SERVER_HOST` (used by `verify.sh`) and `TESTCONTAINERS_HOST_OVERRIDE`.

Scenario 3 opens 10,000 concurrent connections. Through Docker's userland proxy, or rootless Docker's port
forwarding, known-good clients regularly lose connections. So the daemon runs with `--userland-proxy=false`, and
each workspace gets its own network namespace with `net.ipv4.ip_local_port_range=1024 65000`,
`net.ipv4.tcp_tw_reuse=1`, and 65,536 file descriptors. These are set per container, and nothing on the host
changes.

Each workspace is pinned to a set of CPUs with `--cpuset-cpus`: by default the upper half of the machine's cores
(`-Deval.cpus=<list>` to choose, `-Deval.cpus=none` to turn it off). Scenario 10 keeps every core busy and reports the
process load, so on a busy desktop an unpinned client reads below the server's threshold; pinned, runtimes see only
the workspace's cores and the rest of the machine's work moves to the others. The report records the CPUs. With
rootless Docker this needs the cpuset cgroup controller delegated to user sessions, for example on NixOS
`systemd.services."user@".serviceConfig.Delegate = "cpu cpuset io memory pids";` (then log in again); the harness
checks it at startup.

Images are tagged with a hash of their inputs (the base Dockerfile, `verify.sh`, and the client's Dockerfile), so
a change rebuilds them. To start over: `docker rm -f dlm-dind && docker volume rm dlm-dind-data`.

## Security

Agent-written code can control the eval daemon (it has its socket) and use the network, but it can't reach the
host's Docker daemon or the host's loopback services. The `dlm-dind` container itself is privileged, so it is not
a security boundary against a determined attacker; run evals only on a machine where that is acceptable.
