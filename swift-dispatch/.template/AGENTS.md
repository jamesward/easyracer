Use Swift 6.4 on Linux with only the libraries that ship with the toolchain: Grand Central Dispatch (`Dispatch`) for
concurrency, not Swift's async/await, and Foundation's `URLSession` (in the `FoundationNetworking` module on Linux) for
HTTP, with no package dependencies. Build it as a SwiftPM executable package with `swift build -c release`.
