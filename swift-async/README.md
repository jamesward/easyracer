Swift Async/Await
-----------------

Swift implementation that uses only Swift's native [concurrency](https://docs.swift.org/swift-book/documentation/the-swift-programming-language/concurrency/) constructs (`async`/`await`, TaskGroups) and Foundation's `URLSession` (in the `FoundationNetworking` module on Linux).
As of 2022, this is the recommended way of doing concurrency in Swift, if you are not using any libraries.
It builds and runs on Linux and macOS 15 or later.

Scenario 3 raises the open-file limit itself, since each of its 10,000 requests needs a socket.

Build:
```
swift build -c release
```

Run one scenario against a scenario server:
```
.build/release/easyracer 4 http://localhost:8080
```

Verify all scenarios against a scenario server started with a random seed:
```
../.github/scripts/verify.sh .build/release/easyracer
```
