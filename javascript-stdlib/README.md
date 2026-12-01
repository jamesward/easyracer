EasyRacer JavaScript Stdlib
---------------------------

JavaScript implementation on Node.js that uses only Node's built-in modules: `node:http` for HTTP, promises with
`AbortController` for racing and cancellation, and `node:worker_threads` for scenario 10's CPU-heavy work. There are no
npm dependencies and no build step.

Run all scenarios against a manually started scenario server on `localhost:8080`:
```
node main.js
```

Run one scenario:
```
node main.js 4 http://localhost:8080
```

Scenario 3 opens 10,000 connections, so it may need a higher open-file limit (`ulimit -n "$(ulimit -Hn)"`).

Verify all scenarios against a scenario server started with a random seed:
```
../.github/scripts/verify.sh sh -c 'ulimit -n "$(ulimit -Hn)"; exec node main.js "$@"' sh
```
