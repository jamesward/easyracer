TypeScript + Effect
-------------------

TypeScript implementation that uses [Effect](https://effect.website) 4, running on Node.

Build (installs dependencies and compiles `src` to `dist`):
```
npm ci
npm run build
```

Run all scenarios against a manually started scenario server on `localhost:8080`:
```
node dist/index.js
```

Run one scenario:
```
node dist/index.js 4 http://localhost:8080
```

Verify all scenarios against a scenario server started with a random seed:
```
../.github/scripts/verify.sh node dist/index.js
```
