Swift Combine
-------------

Swift implementation that uses [Combine](https://developer.apple.com/documentation/combine) - Apple's Function Reactive Programming framework.
As of 2022, this is an alternative approach to solving concurrency problems (in addition to async/await), especially if you are already using Combine.

Combine is only available on Apple platforms. The client imports [OpenCombine](https://github.com/OpenCombine/OpenCombine)'s `OpenCombineShim`, which is Apple's Combine on Apple platforms and OpenCombine (an implementation of the same API) elsewhere, so it builds and runs on Linux and macOS 15 or later.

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
