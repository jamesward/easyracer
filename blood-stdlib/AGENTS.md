# AGENTS.md

A Blood package whose only source is `main.blood`, the entry point. The scenarios are the `easyracer` package, a Git
dependency on `examples/easyracer` in the fork https://github.com/jamesward/blood (branch `easyracer`, tag
`v0.0.19-easyracer`). Change a scenario there: commit to the `easyracer` branch, push a new tag (don't move an
existing one), then update the tag in `package.blood` and run `blood pkg lock`.

- Build with `blood pkg fetch && blood build -o easyracer`. Linking needs Clang 16+ and lld: without lld, linking fails
  with `TLS definition ... mismatches non-TLS reference`.
- Run `blood guide` for the language, `blood guide concurrency` for tasks, and `blood map --sig 'http.*'` for the
  `http` package's API. `blood check` type-checks.
- The Blood version is `toolchain` in `package.blood`. To move to a new release, rebase the fork's `easyracer` branch
  onto the release's tag and push it with a new tag (`v<version>-easyracer`), then update `package.blood`, and also
  `.template/Dockerfile`, `.template/AGENTS.md` and the `setup-blood@v<version>` action in
  `../.github/workflows/clients.pkl`, and run `blood pkg lock`.
- Grants: `http` is both a direct dependency and a dependency of `easyracer`, so it takes its capabilities from its
  own `Dep` entry. Blood refuses a `Grant` for it, and for its packages under `easyracer` too (they're listed once,
  under `http`).
