Blood
-----

A client in [Blood](https://github.com/anomalyco/blood) 0.0.19, using the language's structured concurrency
(`race_ok`, `all`, `scope`, `fork`, `with_timeout` and `std.tasks` on `std.tasks.PoolTasks`) and Blood's `http`
package.

The scenarios are the Easy Racer example from the Blood repository (MIT licensed), which this directory depends on
as a Blood Git package:
[`examples/easyracer/src`](https://github.com/jamesward/blood/tree/v0.0.19-easyracer/examples/easyracer/src) in the
fork [jamesward/blood](https://github.com/jamesward/blood), tag `v0.0.19-easyracer`. The fork packages the example
as a library: each scenario is in namespace `easyracer.scenario<n>`, and the entry point is here in `main.blood`,
because Blood refuses a `main` that reads the command line when it's in a dependency.

Each scenario is in its own file, since Blood can't define functions inside a function.

Two scenarios use `http.ClientReactorCore`, the non-blocking interface under `http.Client.Reactor`, instead of
`http.Client`:
- Scenario 3: `PoolTasks` runs each blocking request on its own carrier thread and caps carriers at about 256, so
  10,000 concurrent requests go through one reactor.
- Scenarios 8 and 12: `http.Client` refuses to start a request in a cancelled task, so the loser's cleanup request
  (`?close=` and `?release=`) is sent through its own reactor, which doesn't check for cancellation.

Requirements: Blood 0.0.19 (`toolchain` in `package.blood`), Clang 16+ and lld, on Linux x86-64 or arm64, or macOS
on Apple Silicon. Scenario 10 reads the process's CPU time from `/proc/self/stat`, so it needs Linux.

Build (this fetches the scenarios and the `http` package):
```
blood pkg fetch && blood build -o easyracer
```

Run one scenario against a scenario server (scenario 3 opens 10,000 connections, so raise the open file limit first,
for example `ulimit -n 16000`):
```
./easyracer 4 http://localhost:8080
```

Verify all scenarios against a scenario server started with a random seed:
```
../.github/scripts/verify.sh ./easyracer
```
