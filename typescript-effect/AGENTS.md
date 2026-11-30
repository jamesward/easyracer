# AGENTS.md

Read `../AGENTS.md` first. It covers the repo layout and the rootless Docker problem that makes scenario 3 hang locally.

## Stack

- Effect 4 (`effect`, `@effect/platform-node`). Effect 4 is ESM-only, so this package is `"type": "module"` with `"module": "nodenext"`.
- TypeScript 7. `tsc` type checks and emits `src` to `dist` (`npm run build`), which `node` runs. Don't reintroduce Jest or ts-jest: ts-jest needs the TypeScript JS compiler API, which TypeScript 7 doesn't have.
- `tsx` runs the app from source (`npm run dev`).
- Node version comes from `engines.node` in `package.json`, which CI also uses.

## Commands

- `npm run build`: type check and compile to `dist`.
- `node dist/index.js <scenario 1-15> <base url>`: run one scenario and print its result as the last line of stdout. With no arguments, runs all scenarios against `localhost:8080`.
- `../.github/scripts/verify.sh node dist/index.js`: build first, then verify all 15 scenarios against a server started with a random seed (needs Docker). Set `EASYRACER_SCENARIOS="12"` to run only some.
- `npm run typecheck`: type check only.
- `npm run dev`: run `src/index.ts` against a server on `localhost:8080`.

## Conventions

- Each scenario stands alone. Don't pull shared request code out into helpers; duplicating it across scenarios is intended.
- Write effects with `Effect.gen`, not `flatMap`/`andThen` chains. Combinators like `Effect.race`, `Effect.timeout`, and `Effect.delay` via `.pipe` are fine.
- HTTP requests don't need `Effect.scoped`: in Effect 4, interrupting a request aborts it, so race losers are cancelled without a `Scope`.
- Relative imports use the `.js` extension (`./lib.js`), as `nodenext` requires.
- HTTP comes from `effect/http`. The Node client layer is `NodeHttpClient.layerNodeHttp` (`node:http`).
- With a seed, the server's answers are 10 hex characters, not `right`, so don't compare response bodies to `right`.
- `Effect.race`, `Effect.timeout` and `Effect.all` (with concurrency) wait for interrupted fibers, including their finalizers, before returning. Scenarios 12, 14 and 15 rely on this, so don't add sleeps or fork losers with `forkDetach`.
