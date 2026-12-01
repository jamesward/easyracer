# Maintenance Routine (Easy Racer)

This repo has its own routine instead of the zen-of-projects bootstrap: it holds about 40 clients in
different languages, Dependabot keeps their dependencies current, and the routine's job is to keep
every client following the client rules, to make sure every failing client has an open issue, and to
keep each client's versions in sync across its build, CI and benchmark template.

The run isn't finished until step 7 ("Improve the factory") is done: every finding needs a link to
the PR or issue you opened or updated for it (`jamesward/skills`, `jamesward/projects`, or here). Do
step 7 while PR checks run, not after.

Whenever a step says to stop, or the run can't finish: revert your uncommitted edits
(`git checkout -- .`), don't push a branch or open a PR, and end with a report that quotes what
failed. A cloud session's Stop hook asks you to commit uncommitted changes; don't commit unvalidated
work to satisfy it. Don't send push notifications: the routine emails its result, and your final
reply is the report.

## 1. Load guidance

- Read the zen-of-projects Skill from its repository:
  `git clone -q --depth 1 https://github.com/jamesward/skills /tmp/jamesward-skills || git -C /tmp/jamesward-skills pull -q`,
  then `/tmp/jamesward-skills/skills/zen-of-projects/SKILL.md` (or `.factory/skills/zen-of-projects/SKILL.md`
  while an unreleased version is being tested). From it, follow the general rules (one source of
  truth, PR and merge conventions, the GitHub tools and REST fallbacks for cloud sessions, "Docker
  for tests", "Workflows written in Pkl") and its Maintenance Routine's steps 8 and 9. Its dependency
  steps and build-tool sections don't apply here.
- Read `AGENTS.md` and `RULES.md`. The client rules are defined only in `RULES.md`; this file
  doesn't repeat them. When the two seem to disagree, `RULES.md` wins.

## 2. Find the open work

- List open PRs titled `Compliance:` or `Versions:` (REST: `gh api 'repos/{owner}/{repo}/pulls?state=open'`).
  Each covers one client. Decide each one again under step 6 before starting new work, and don't open a
  second PR of the same kind for a client that has one.
- Pick the clients to check this run: go through the client table in `README.md` in order, skip
  clients with an open `Compliance:` PR, and stop after **3** clients that break a rule. Report every
  client you checked and found compliant, so the next run continues past them.

## 3. Track failing clients

Every client whose CI is failing on the default branch has exactly one open issue about it, titled
`CI failing: <client>` and labeled `maintenance`.

- For each client, find the latest completed run of its workflow (`.github/workflows/<client>.yaml`)
  on the default branch (REST: `gh api 'repos/{owner}/{repo}/actions/workflows/<client>.yaml/runs?branch=main&status=completed&per_page=1'`).
  List the open `CI failing:` issues.
- A failing client with no issue: open one. A failing client with an issue: update it with a comment
  if anything changed (new failing scenarios, a different error, a fix that didn't work). Don't open a
  second issue for the same client.
- The issue body has: the link to the failing run, the commit and date it started failing (the first
  failing run after the last passing one), the failing scenarios with verify.sh's output for each
  (or the build error), the last passing run's link, and what's known about the cause. A scenario 3
  timeout on GitHub's runners is a real failure there, not the rootless Docker problem in `AGENTS.md`.
- A client whose latest run passes: close its `CI failing:` issue with a comment linking the passing
  run.
- A run that failed for reasons outside the client (a runner outage, a GitHub Actions error before
  the client's steps): rerun it once (`gh run rerun <id> --failed`) before deciding.

Fixing a failing client is step 8's work (it's an open issue), not this step's.

## 4. Keep versions in sync

Each client states its language, toolchain and library versions in several places, and they must
agree:

- the client's own build files (`pom.xml`, `build.gradle.kts`, `build.sbt`, `go.mod`, `Cargo.toml`,
  `package.json`, `pyproject.toml`, `*.cabal`, `mix.exs`, `deps.edn`, `*.csproj`, `elm.json`,
  `Package.swift`, `dune-project`/`*.opam`, a `//DEPS` line, and so on);
- its CI setup in `.github/workflows/clients.pkl` (for example the JDK, Go or Node version) and the
  workflow generated from it;
- `.template/Dockerfile`: the toolchain the benchmark installs;
- `.template/AGENTS.md`: the language version and library coordinates the benchmark's agent is told
  to use.

The build files are the source of truth: Dependabot updates them, so the other three follow.
Dependabot doesn't touch `.template/`, so every merged Dependabot PR leaves a template behind until
this step catches up. A template may use a different build tool than the published client (for
example JBang instead of Gradle); its language and library versions still match the client's.
Tools that only the template uses (JBang, scala-cli, uv, ghcup) are pinned in its Dockerfile alone:
keep them on a current release.

For each client with a `.template/`, compare these versions, in the order of the client table in
`README.md`, skipping clients with an open `Versions:` PR, and stop after **3** clients that need a
fix. Report the clients you checked and found in sync. Fix each client whose versions disagree
on its own branch, `claude/versions-<client>`, in a PR titled `Versions: <client>`, labeled
`maintenance`, whose description lists each version changed and its source. The PR may change the
client's `.template/`, the client's entry in `clients.pkl`, and that client's regenerated workflow
(`pkl eval --multiple-file-output-path . clients.pkl` in `.github/workflows`), nothing else.

Validate before pushing:

- A changed `clients.pkl` entry: run the client's `build` and `verify.sh` as in step 5, with the new
  toolchain version.
- A changed template: build its image on the benchmark's base image and check that its last `RUN`
  (which prints the toolchain versions) shows the new ones. From the repository root:
  `ctx=$(mktemp -d) && cp agent_benchmark/docker/base/Dockerfile .github/scripts/verify.sh "$ctx" && docker build -t dlm-base:check "$ctx" && docker build --build-arg BASE=dlm-base:check <client>/.template`.
  Don't run the benchmark itself: it's paid.

Merge or escalate a `Versions:` PR under the same rules as a `Compliance:` PR (step 6). When a
version bump needs code changes in the client (an API that changed), that's not this step's work:
open or update an issue for it and leave the versions as they are.

## 5. Bring a client into compliance

For each picked client, read all of its source (not only the scenario files: helpers, extensions,
adapters and utility modules are where shared code usually is) and list every rule break, with the
file, the definition and the scenarios that use it.

Fix the client on its own branch, `claude/compliance-<client>`, from the default branch:

- Inline shared code into each scenario that uses it, adapted to that scenario. Repeated code across
  scenarios is the intended result: don't introduce new shared helpers, base classes or generic
  wrappers, and don't "improve" a scenario's approach to concurrency while moving it.
- Keep each scenario's behavior the same: the same requests, race structure, cancellation and
  cleanup. Delete shared definitions once nothing uses them.
- Change only files inside the client's directory. Don't change the server, `verify.sh`,
  `clients.pkl`, `README.md`, `RULES.md`, or other clients.

Validate before pushing:

- Migrated clients (with `build` and `run` in `.github/workflows/clients.pkl`): run the `build`
  command, then `../.github/scripts/verify.sh <run>` from the client's directory. All 15 scenarios
  must pass. Start Docker first ("Docker for tests" in the Skill).
- Clients that still use their own tests: run the test command from their generated workflow
  (`.github/workflows/<client>.yaml`).
- If the client's toolchain isn't available in the session and you can't install it, say so in the
  PR and let the PR's CI be the authority. The client's workflow runs on PRs that change its
  directory.

Open the PR titled `Compliance: <client>`, labeled `maintenance`. Its description lists each rule
break you fixed and the scenarios it touched, the validation you ran (or why you couldn't), and
anything you left because fixing it needs a decision.

## 6. Merge or escalate

- **Merge** (squash) a `Compliance:` or `Versions:` PR when its CI checks have run and passed, its
  changes stay inside what its step allows (a `Compliance:` PR: one client's directory; a `Versions:`
  PR: one client's `.template/`, its `clients.pkl` entry and its generated workflow), and the
  client's validation passed or CI ran the same checks. Wait for checks to appear and finish; never merge while they're
  missing or pending.
- **Request human review** (`needs-human` and a comment saying what needs a decision) when a fix
  needs a change outside the client's directory, when following the rules would mean rewriting how
  a scenario races or cancels rather than moving code, or when a rule seems not to fit the language.
- **Escalate** when CI fails and you can't fix it: leave the PR open with `needs-human` and a comment
  with the failing scenarios, the error, and what you tried. A scenario that already failed on the
  default branch before your change isn't caused by it: say so and treat it as that client's issue,
  not a reason to hold the PR.

## 7. Improve the factory

Do the zen-of-projects Maintenance Routine's step 8 for this run. A rule in `RULES.md` that was
unclear, or that you had to interpret for a language, is a finding for this repo: propose the
clarification to `RULES.md` in a `Compliance:` PR of its own, labeled `needs-human`.

## 8. Work on open issues

Do the zen-of-projects Maintenance Routine's step 9.

## 9. Report

End with a report: one line per step, with every client checked and its result, each failing client
with its `CI failing:` issue, each PR with its CI result and what happened to it, anything that needs
the owner, step 7's findings with their links, and the "Issues" line from step 8.
