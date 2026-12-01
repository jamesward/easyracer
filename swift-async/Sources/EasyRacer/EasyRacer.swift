import Foundation
#if canImport(FoundationNetworking)
import FoundationNetworking
#endif

@main
public struct EasyRacer: Sendable {
    let baseURL: URL

    /// The scenario's URL, with an optional query string
    func url(_ scenario: Int, _ query: String? = nil) -> URL {
        URL(string: "\(baseURL.absoluteString)/\(scenario)\(query.map { "?\($0)" } ?? "")")!
    }

    // Race 2 concurrent requests
    func scenario1() async -> String? {
        let url: URL = url(1)
        let urlSession: URLSession = URLSession(configuration: .ephemeral)
        @Sendable func bodyText() async throws -> String {
            let (data, response) = try await urlSession.data(from: url)
            guard (response as? HTTPURLResponse)?.statusCode == 200 else { throw URLError(.badServerResponse) }
            return String(decoding: data, as: UTF8.self)
        }

        return await withTaskGroup(of: String?.self) { group in
            group.addTask { try? await bodyText() }
            group.addTask { try? await bodyText() }

            // The first success wins, and the losers are cancelled (the group waits for them to stop)
            for await result in group {
                if let result {
                    group.cancelAll()
                    return result
                }
            }
            return nil
        }
    }

    // Race 2 concurrent requests, where one produces a connection error
    func scenario2() async -> String? {
        let url: URL = url(2)
        let urlSession: URLSession = URLSession(configuration: .ephemeral)
        @Sendable func bodyText() async throws -> String {
            let (data, response) = try await urlSession.data(from: url)
            guard (response as? HTTPURLResponse)?.statusCode == 200 else { throw URLError(.badServerResponse) }
            return String(decoding: data, as: UTF8.self)
        }

        return await withTaskGroup(of: String?.self) { group in
            group.addTask { try? await bodyText() }
            group.addTask { try? await bodyText() }

            for await result in group {
                if let result {
                    group.cancelAll()
                    return result
                }
            }
            return nil
        }
    }

    // Race 10,000 concurrent requests, where one produces a connection error
    func scenario3() async -> String? {
        let url: URL = url(3)
        // Every request needs a socket: raise the open-file limit to the hard limit
        var limit: rlimit = rlimit()
        #if canImport(Darwin)
        let nofile = RLIMIT_NOFILE
        #else
        let nofile = __rlimit_resource_t(RLIMIT_NOFILE.rawValue)
        #endif
        if getrlimit(nofile, &limit) == 0 {
            limit.rlim_cur = min(limit.rlim_max, 65_536)
            _ = setrlimit(nofile, &limit)
        }
        let configuration: URLSessionConfiguration = .ephemeral
        configuration.timeoutIntervalForRequest = 900

        // On Linux, FoundationNetworking runs the networking of every URLSession on one shared serial queue, and
        // starting a request blocks its thread until that queue is free. On the cooperative thread pool (one thread
        // per core), only a few requests would start at a time, so the racers run on an executor with 100 threads.
        final class ThreadsExecutor: TaskExecutor, @unchecked Sendable {
            private let queues: [DispatchQueue] = (0..<100).map { DispatchQueue(label: "scenario3.\($0)") }
            private let lock: NSLock = NSLock()
            private var next: Int = 0

            func enqueue(_ job: consuming ExecutorJob) {
                let job: UnownedJob = UnownedJob(job)
                lock.lock()
                let queue: DispatchQueue = queues[next]
                next = (next + 1) % queues.count
                lock.unlock()
                queue.async { job.runSynchronously(on: self.asUnownedTaskExecutor()) }
            }
        }
        let executor: ThreadsExecutor = ThreadsExecutor()

        // A URLSession per request: each session's events go through its own queue, so one busy session doesn't
        // hold up the others
        @Sendable func bodyText() async throws -> String {
            let urlSession: URLSession = URLSession(configuration: configuration)
            defer { urlSession.finishTasksAndInvalidate() }
            let (data, response) = try await urlSession.data(from: url)
            guard (response as? HTTPURLResponse)?.statusCode == 200 else { throw URLError(.badServerResponse) }
            return String(decoding: data, as: UTF8.self)
        }

        return await withTaskGroup(of: String?.self) { group in
            for _ in 1...10_000 {
                group.addTask(executorPreference: executor) { try? await bodyText() }
            }

            for await result in group {
                if let result {
                    group.cancelAll()
                    return result
                }
            }
            return nil
        }
    }

    // Race 2 concurrent requests but 1 of them should have a 1 second timeout
    func scenario4() async -> String? {
        let url: URL = url(4)
        let urlSession: URLSession = URLSession(configuration: .ephemeral)
        struct TimeoutError: Error {}
        @Sendable func bodyText() async throws -> String {
            let (data, response) = try await urlSession.data(from: url)
            guard (response as? HTTPURLResponse)?.statusCode == 200 else { throw URLError(.badServerResponse) }
            return String(decoding: data, as: UTF8.self)
        }
        // Races the request with a 1 second timer: the loser is cancelled, so a timed out request is closed
        @Sendable func bodyTextWithin1Second() async throws -> String {
            try await withThrowingTaskGroup(of: String.self) { group in
                group.addTask { try await bodyText() }
                group.addTask {
                    try await Task.sleep(nanoseconds: 1_000_000_000)
                    throw TimeoutError()
                }
                defer { group.cancelAll() }
                return try await group.next()!
            }
        }

        return await withTaskGroup(of: String?.self) { group in
            group.addTask { try? await bodyText() }
            group.addTask { try? await bodyTextWithin1Second() }

            for await result in group {
                if let result {
                    group.cancelAll()
                    return result
                }
            }
            return nil
        }
    }

    // Race 2 concurrent requests where a non-200 response is a loser
    func scenario5() async -> String? {
        let url: URL = url(5)
        let urlSession: URLSession = URLSession(configuration: .ephemeral)
        @Sendable func bodyText() async throws -> String {
            let (data, response) = try await urlSession.data(from: url)
            guard (response as? HTTPURLResponse)?.statusCode == 200 else { throw URLError(.badServerResponse) }
            return String(decoding: data, as: UTF8.self)
        }

        return await withTaskGroup(of: String?.self) { group in
            group.addTask { try? await bodyText() }
            group.addTask { try? await bodyText() }

            for await result in group {
                if let result {
                    group.cancelAll()
                    return result
                }
            }
            return nil
        }
    }

    // Race 3 concurrent requests where a non-200 response is a loser
    func scenario6() async -> String? {
        let url: URL = url(6)
        let urlSession: URLSession = URLSession(configuration: .ephemeral)
        @Sendable func bodyText() async throws -> String {
            let (data, response) = try await urlSession.data(from: url)
            guard (response as? HTTPURLResponse)?.statusCode == 200 else { throw URLError(.badServerResponse) }
            return String(decoding: data, as: UTF8.self)
        }

        return await withTaskGroup(of: String?.self) { group in
            group.addTask { try? await bodyText() }
            group.addTask { try? await bodyText() }
            group.addTask { try? await bodyText() }

            for await result in group {
                if let result {
                    group.cancelAll()
                    return result
                }
            }
            return nil
        }
    }

    // Start a request, wait at least 3 seconds then start a second request (hedging)
    func scenario7() async -> String? {
        let url: URL = url(7)
        let urlSession: URLSession = URLSession(configuration: .ephemeral)
        @Sendable func bodyText() async throws -> String {
            let (data, response) = try await urlSession.data(from: url)
            guard (response as? HTTPURLResponse)?.statusCode == 200 else { throw URLError(.badServerResponse) }
            return String(decoding: data, as: UTF8.self)
        }

        return await withTaskGroup(of: String?.self) { group in
            group.addTask { try? await bodyText() }
            group.addTask {
                // Cancelled while sleeping if the first request wins first
                guard (try? await Task.sleep(nanoseconds: 3_000_000_000)) != nil else { return nil }
                return try? await bodyText()
            }

            for await result in group {
                if let result {
                    group.cancelAll()
                    return result
                }
            }
            return nil
        }
    }

    // Race 2 concurrent requests that "use" a resource which is obtained and released through other requests
    func scenario8() async -> String? {
        let urlSession: URLSession = URLSession(configuration: .ephemeral)
        @Sendable func bodyText(_ url: URL) async throws -> String {
            let (data, response) = try await urlSession.data(from: url)
            guard (response as? HTTPURLResponse)?.statusCode == 200 else { throw URLError(.badServerResponse) }
            return String(decoding: data, as: UTF8.self)
        }
        @Sendable func openUseAndClose() async throws -> String {
            let id: String = try await bodyText(url(8, "open"))
            let used: Result<String, Error> = await Result { try await bodyText(url(8, "use=\(id)")) }
            // Close, even if the use failed or this racer was cancelled (an unstructured task isn't cancelled)
            _ = try await Task { try await bodyText(url(8, "close=\(id)")) }.value
            return try used.get()
        }

        return await withTaskGroup(of: String?.self) { group in
            group.addTask { try? await openUseAndClose() }
            group.addTask { try? await openUseAndClose() }

            for await result in group {
                if let result {
                    group.cancelAll()
                    return result
                }
            }
            return nil
        }
    }

    // Make 10 concurrent requests where some return a 200 response with part of the answer
    func scenario9() async -> String? {
        let url: URL = url(9)
        let urlSession: URLSession = URLSession(configuration: {
            let configuration: URLSessionConfiguration = .ephemeral
            configuration.httpMaximumConnectionsPerHost = 10 // Default is 6
            return configuration
        }())
        @Sendable func bodyText() async throws -> String {
            let (data, response) = try await urlSession.data(from: url)
            guard (response as? HTTPURLResponse)?.statusCode == 200 else { throw URLError(.badServerResponse) }
            return String(decoding: data, as: UTF8.self)
        }

        return await withTaskGroup(of: String?.self) { group in
            for _ in 1...10 {
                group.addTask { try? await bodyText() }
            }

            // The 200 responses' bodies, in the order they responded
            var answer: String = ""
            for await result in group {
                if let result { answer += result }
            }
            return answer
        }
    }

    // Run a computationally heavy task in parallel to a request, cancel it when the request completes,
    // and report the process load every second
    func scenario10() async -> String? {
        let id: String = UUID().uuidString
        let urlSession: URLSession = URLSession(configuration: .ephemeral)
        let cores: Int = ProcessInfo.processInfo.activeProcessorCount

        // Keeps a core busy until cancelled
        @Sendable func busy() async {
            var hash: UInt64 = 14_695_981_039_346_656_037
            while !Task.isCancelled {
                for i in 0..<100_000 {
                    hash = (hash ^ UInt64(i)) &* 1_099_511_628_211
                }
                // Lets the other tasks (e.g. the reporter) run on the cooperative thread pool
                await Task.yield()
            }
            if hash == 0 { print("", terminator: "") }
        }

        // Part 1: the request, and the heavy computation on all cores until the request completes
        @Sendable func blocker() async {
            await withTaskGroup(of: Void.self) { group in
                group.addTask { _ = try? await urlSession.data(from: url(10, id)) }
                for _ in 0..<cores {
                    group.addTask { await busy() }
                }
                // The request is the first to complete, then the computation is cancelled
                await group.next()
                group.cancelAll()
            }
        }

        @Sendable func wallTime() -> TimeInterval {
            var now: timeval = timeval()
            gettimeofday(&now, nil)
            return TimeInterval(now.tv_sec) + TimeInterval(now.tv_usec) / 1_000_000
        }
        @Sendable func cpuTime() -> TimeInterval {
            var usage: rusage = rusage()
            #if canImport(Darwin)
            getrusage(RUSAGE_SELF, &usage)
            #else
            getrusage(RUSAGE_SELF.rawValue, &usage)
            #endif
            return TimeInterval(usage.ru_utime.tv_sec + usage.ru_stime.tv_sec)
                + TimeInterval(usage.ru_utime.tv_usec + usage.ru_stime.tv_usec) / 1_000_000
        }

        // Part 2: every second, report the process load since the previous report, until a 20x response
        @Sendable func reporter() async throws -> String {
            var lastWallTime: TimeInterval = wallTime()
            var lastCPUTime: TimeInterval = cpuTime()
            while true {
                try await Task.sleep(nanoseconds: 1_000_000_000)
                let nowWallTime: TimeInterval = wallTime()
                let nowCPUTime: TimeInterval = cpuTime()
                let load: Double = (nowCPUTime - lastCPUTime) / ((nowWallTime - lastWallTime) * Double(cores))
                lastWallTime = nowWallTime
                lastCPUTime = nowCPUTime

                let (data, response) = try await urlSession.data(from: url(10, "\(id)=\(load)"))
                guard let status: Int = (response as? HTTPURLResponse)?.statusCode else {
                    throw URLError(.badServerResponse)
                }
                switch status {
                case 200..<300: return String(decoding: data, as: UTF8.self)
                case 300..<400: continue
                default:
                    FileHandle.standardError.write("Load report failed (\(status)): \(String(decoding: data, as: UTF8.self))\n".data(using: .utf8)!)
                    throw URLError(.badServerResponse)
                }
            }
        }

        return await withTaskGroup(of: String?.self) { group in
            group.addTask { await blocker(); return nil }
            group.addTask { try? await reporter() }

            for await result in group {
                if let result {
                    group.cancelAll()
                    return result
                }
            }
            return nil
        }
    }

    // Race a request with another race of 2 requests
    func scenario11() async -> String? {
        let url: URL = url(11)
        let urlSession: URLSession = URLSession(configuration: .ephemeral)
        @Sendable func bodyText() async throws -> String {
            let (data, response) = try await urlSession.data(from: url)
            guard (response as? HTTPURLResponse)?.statusCode == 200 else { throw URLError(.badServerResponse) }
            return String(decoding: data, as: UTF8.self)
        }

        return await withTaskGroup(of: String?.self) { group in
            group.addTask {
                await withTaskGroup(of: String?.self) { subgroup in
                    subgroup.addTask { try? await bodyText() }
                    subgroup.addTask { try? await bodyText() }

                    for await result in subgroup {
                        if let result {
                            subgroup.cancelAll()
                            return result
                        }
                    }
                    return nil
                }
            }
            group.addTask { try? await bodyText() }

            for await result in group {
                if let result {
                    group.cancelAll()
                    return result
                }
            }
            return nil
        }
    }

    // Race a request that is retried after a delay with a plain request,
    // then make a request once the race, including the loser's cleanup, is over
    func scenario12() async -> String? {
        let id: String = UUID().uuidString
        let urlSession: URLSession = URLSession(configuration: .ephemeral)

        // Racer 1: retries on a 503 after its Retry-After, and releases when it stops for any reason
        @Sendable func retrying() async -> String? {
            let result: Result<String, Error> = await Result {
                while true {
                    let (data, response) = try await urlSession.data(from: url(12, "attempt=\(id)"))
                    guard let response = response as? HTTPURLResponse else { throw URLError(.badServerResponse) }
                    if response.statusCode == 200 { return String(decoding: data, as: UTF8.self) }
                    guard
                        response.statusCode == 503,
                        let retryAfter: UInt64 = response.value(forHTTPHeaderField: "Retry-After").flatMap({ UInt64($0) })
                    else { throw URLError(.badServerResponse) }
                    // Throws CancellationError when the racer is cancelled while waiting
                    try await Task.sleep(nanoseconds: retryAfter * 1_000_000_000)
                }
            }
            // Cleanup: the release request, in an unstructured task so the racer's cancellation doesn't cancel it.
            // The racer hasn't stopped until its response arrives.
            _ = try? await Task { try await urlSession.data(from: url(12, "release=\(id)")) }.value
            return try? result.get()
        }
        // Racer 2
        @Sendable func plain() async -> String? {
            guard
                let (data, response) = try? await urlSession.data(from: url(12, id)),
                (response as? HTTPURLResponse)?.statusCode == 200
            else { return nil }
            return String(decoding: data, as: UTF8.self)
        }

        // The group returns once both racers, including the loser's cleanup, have stopped
        let winner: String? = await withTaskGroup(of: String?.self) { group in
            group.addTask { await retrying() }
            group.addTask { await plain() }

            for await result in group {
                if let result {
                    group.cancelAll()
                    return result
                }
            }
            return nil
        }
        guard winner != nil else { return nil }

        guard let (data, _) = try? await urlSession.data(from: url(12, "after=\(id)")) else { return nil }
        return String(decoding: data, as: UTF8.self)
    }

    // Make 200 requests, with at most 10 open at a time
    func scenario13() async -> String? {
        let id: String = UUID().uuidString
        let urlSession: URLSession = URLSession(configuration: {
            let configuration: URLSessionConfiguration = .ephemeral
            configuration.httpMaximumConnectionsPerHost = 10 // Default is 6
            return configuration
        }())
        @Sendable func request() async throws {
            let (_, response) = try await urlSession.data(from: url(13, id))
            guard (response as? HTTPURLResponse)?.statusCode == 200 else { throw URLError(.badServerResponse) }
        }

        let succeeded: Bool = await withTaskGroup(of: Bool.self) { group in
            var remaining: Int = 200
            // Keeps 10 requests open: as soon as one completes, the next starts
            for _ in 0..<10 {
                group.addTask { (try? await request()) != nil }
                remaining -= 1
            }
            var allSucceeded: Bool = true
            for await succeeded in group {
                allSucceeded = allSucceeded && succeeded
                if remaining > 0 {
                    group.addTask { (try? await request()) != nil }
                    remaining -= 1
                }
            }
            return allSucceeded
        }
        guard succeeded else { return nil }

        guard let (data, _) = try? await urlSession.data(from: url(13, "result=\(id)")) else { return nil }
        return String(decoding: data, as: UTF8.self)
    }

    // Request each item from 0 to 99, with at most 10 open at a time, each with a 1 second timeout,
    // requesting an item again when its request times out
    func scenario14() async -> String? {
        let id: String = UUID().uuidString
        let urlSession: URLSession = URLSession(configuration: {
            let configuration: URLSessionConfiguration = .ephemeral
            configuration.httpMaximumConnectionsPerHost = 10 // Default is 6
            return configuration
        }())
        struct TimeoutError: Error {}
        @Sendable func request(_ item: Int) async throws {
            let (_, response) = try await urlSession.data(from: url(14, "\(id)=\(item)"))
            guard (response as? HTTPURLResponse)?.statusCode == 200 else { throw URLError(.badServerResponse) }
        }
        // Races the request with a 1 second timer: the loser is cancelled, so a timed out request is closed,
        // and the group only returns once it is
        @Sendable func requestWithin1Second(_ item: Int) async throws {
            try await withThrowingTaskGroup(of: Void.self) { group in
                group.addTask { try await request(item) }
                group.addTask {
                    try await Task.sleep(nanoseconds: 1_000_000_000)
                    throw TimeoutError()
                }
                defer { group.cancelAll() }
                try await group.next()
            }
        }
        // Requests the item until it has a 200 response
        @Sendable func requestUntilSuccess(_ item: Int) async -> Bool {
            while !Task.isCancelled {
                if (try? await requestWithin1Second(item)) != nil { return true }
            }
            return false
        }

        let succeeded: Bool = await withTaskGroup(of: Bool.self) { group in
            var items = (0..<100).makeIterator()
            // Keeps 10 items open: as soon as one completes, the next starts
            for _ in 0..<10 {
                if let item = items.next() {
                    group.addTask { await requestUntilSuccess(item) }
                }
            }
            var allSucceeded: Bool = true
            for await succeeded in group {
                allSucceeded = allSucceeded && succeeded
                if let item = items.next() {
                    group.addTask { await requestUntilSuccess(item) }
                }
            }
            return allSucceeded
        }
        guard succeeded else { return nil }

        guard let (data, _) = try? await urlSession.data(from: url(14, "result=\(id)")) else { return nil }
        return String(decoding: data, as: UTF8.self)
    }

    // Make 5 concurrent requests that all need to succeed: the first failure cancels the others
    func scenario15() async -> String? {
        let id: String = UUID().uuidString
        let urlSession: URLSession = URLSession(configuration: .ephemeral)
        @Sendable func request() async throws {
            let (_, response) = try await urlSession.data(from: url(15, id))
            guard (response as? HTTPURLResponse)?.statusCode == 200 else { throw URLError(.badServerResponse) }
        }

        // A child's error ends the group: the others are cancelled, and the group returns once they've stopped
        let allSucceeded: Bool = (try? await withThrowingTaskGroup(of: Void.self) { group -> Void in
            for _ in 1...5 {
                group.addTask { try await request() }
            }
            // next() rethrows the first error as soon as it happens (waitForAll would wait for every child first),
            // and leaving the group by throwing cancels the other children
            while try await group.next() != nil {}
        }) != nil
        FileHandle.standardError.write("All 5 requests succeeded: \(allSucceeded)\n".data(using: .utf8)!)

        guard let (data, _) = try? await urlSession.data(from: url(15, "result=\(id)")) else { return nil }
        return String(decoding: data, as: UTF8.self)
    }

    public static func main() async {
        let args: [String] = Array(CommandLine.arguments.dropFirst())
        guard
            args.count == 2,
            let number: Int = Int(args[0]),
            let baseURL: URL = URL(string: args[1])
        else {
            FileHandle.standardError.write("Usage: easyracer <scenario 1-15> <base url>\n".data(using: .utf8)!)
            exit(2)
        }

        let easyRacer: EasyRacer = EasyRacer(baseURL: baseURL)
        let result: String?
        switch number {
        case 1: result = await easyRacer.scenario1()
        case 2: result = await easyRacer.scenario2()
        case 3: result = await easyRacer.scenario3()
        case 4: result = await easyRacer.scenario4()
        case 5: result = await easyRacer.scenario5()
        case 6: result = await easyRacer.scenario6()
        case 7: result = await easyRacer.scenario7()
        case 8: result = await easyRacer.scenario8()
        case 9: result = await easyRacer.scenario9()
        case 10: result = await easyRacer.scenario10()
        case 11: result = await easyRacer.scenario11()
        case 12: result = await easyRacer.scenario12()
        case 13: result = await easyRacer.scenario13()
        case 14: result = await easyRacer.scenario14()
        case 15: result = await easyRacer.scenario15()
        default:
            FileHandle.standardError.write("Unknown scenario: \(number)\n".data(using: .utf8)!)
            exit(2)
        }

        guard let result else {
            FileHandle.standardError.write("Scenario \(number) failed\n".data(using: .utf8)!)
            exit(1)
        }
        print(result)
        // Exit (exit flushes stdout) even if leftover tasks or connections remain
        exit(0)
    }
}
