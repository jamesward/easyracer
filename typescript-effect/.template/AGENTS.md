Use TypeScript 7 on Node.js 22 with Effect 4 for concurrency and HTTP (npm packages `effect@4.1.5` and
`@effect/platform-node@4.1.5`; Effect 4's HTTP client is in `effect/http`, with the Node client layer from
`@effect/platform-node`). Effect 4 is ESM-only, so make the package `"type": "module"` and compile with
`"module": "nodenext"`. Install `typescript@7.0.2` and `@types/node` as dev dependencies with npm, compile with `tsc`,
and run the output with `node`.
