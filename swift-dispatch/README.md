Swift Grand Central Dispatch (Legacy)
-------------------------------------

Swift implementation that uses only Swift's [Grand Central Dispatch](https://developer.apple.com/documentation/DISPATCH) framework.
Before the introduction of `async`/`await`, this was the recommended way of doing concurrency in Swift,
and is still the only option for running Swift on Linux, Windows or MacOS 10.14 or earlier.

Swift's HTTP/concurrency model seems to rely on file descriptors under the hood, in order for scenario 3 to succeed,
the file descriptors limit must be increased:
```
ulimit -n 10000
```

Build:
```
swift build -c release
```

Run all scenarios against a manually started scenario server on `localhost:8080`:
```
.build/release/easyracer
```

Run one scenario:
```
.build/release/easyracer 4 http://localhost:8080
```

Verify all scenarios against a scenario server started with a random seed:
```
../.github/scripts/verify.sh .build/release/easyracer
```
