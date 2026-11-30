# Maintenance Routine (Easy Racer)

This repo has its own routine instead of the zen-of-projects bootstrap: it holds about 40 clients in
different languages, Dependabot keeps their dependencies current, and the routine's job is to keep
every client following the client rules.

The run isn't finished until step 5 ("Improve the factory") is done: every finding needs a link to
the PR or issue you opened or updated for it (`jamesward/skills`, `jamesward/projects`, or here). Do
step 5 while PR checks run, not after.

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
- Read `AGENTS.md`, and the "Client rules" and "Verifying a client" sections of `README.md`. The
  client rules are defined only in `README.md`; this file doesn't repeat them. When the two seem to
  disagree, `README.md` wins.

## 2. Find the open work

- List open PRs titled `Compliance:` (REST: `gh api 'repos/{owner}/{repo}/pulls?state=open'`). Each
  covers one client. Decide each one again under step 4 before starting new work, and don't open a
  second PR for a client that has one.
- Pick the clients to check this run: go through the client table in `README.md` in order, skip
  clients with an open `Compliance:` PR, and stop after **3** clients that break a rule. Report every
  client you checked and found compliant, so the next run continues past them.

## 3. Bring a client into compliance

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
  `clients.pkl`, `README.md`, or other clients.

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

## 4. Merge or escalate

- **Merge** (squash) a `Compliance:` PR when its CI checks have run and passed, its changes stay
  inside one client's directory, and the client's validation
  passed or CI ran the same checks. Wait for checks to appear and finish; never merge while they're
  missing or pending.
- **Request human review** (`needs-human` and a comment saying what needs a decision) when a fix
  needs a change outside the client's directory, when following the rules would mean rewriting how
  a scenario races or cancels rather than moving code, or when a rule seems not to fit the language.
- **Escalate** when CI fails and you can't fix it: leave the PR open with `needs-human` and a comment
  with the failing scenarios, the error, and what you tried. A scenario that already failed on the
  default branch before your change isn't caused by it: say so and treat it as that client's issue,
  not a reason to hold the PR.

## 5. Improve the factory

Do the zen-of-projects Maintenance Routine's step 8 for this run. A rule in `README.md` that was
unclear, or that you had to interpret for a language, is a finding for this repo: propose the
clarification to `README.md` in a `Compliance:` PR of its own, labeled `needs-human`.

## 6. Work on open issues

Do the zen-of-projects Maintenance Routine's step 9.

## 7. Report

End with a report: one line per step, with every client checked and its result, each PR with its CI
result and what happened to it, anything that needs the owner, step 5's findings with their links,
and the "Issues" line from step 6.
