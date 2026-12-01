import Foundation
#if canImport(FoundationNetworking)
import FoundationNetworking
#endif
// Apple's Combine on Apple platforms, OpenCombine (the same API) elsewhere
import OpenCombineShim

@main
public struct EasyRacer {
    let baseURL: URL

    /// The scenario's URL, with an optional query string
    func url(_ scenario: Int, _ query: String? = nil) -> URL {
        URL(string: "\(baseURL.absoluteString)/\(scenario)\(query.map { "?\($0)" } ?? "")")!
    }

    // Race 2 concurrent requests
    func scenario1() -> AnyPublisher<String, Never> {
        let url: URL = url(1)
        let urlSession: URLSession = URLSession(configuration: .ephemeral)
        // Fails on a non-200 response. Cancelling the publisher cancels its request, which closes the connection.
        func bodyText() -> AnyPublisher<String, Error> {
            urlSession.dataTaskPublisher(for: url)
                .tryMap { data, response in
                    guard (response as? HTTPURLResponse)?.statusCode == 200 else { throw URLError(.badServerResponse) }
                    return String(decoding: data, as: UTF8.self)
                }
                .eraseToAnyPublisher()
        }

        // Merges the racers, and the first success wins: first() then cancels the others
        return [bodyText(), bodyText()].publisher
            .flatMap { racer in racer.map { Optional($0) }.replaceError(with: nil) }
            .compactMap { $0 }
            .first()
            .eraseToAnyPublisher()
    }

    // Race 2 concurrent requests, where one produces a connection error
    func scenario2() -> AnyPublisher<String, Never> {
        let url: URL = url(2)
        let urlSession: URLSession = URLSession(configuration: .ephemeral)
        func bodyText() -> AnyPublisher<String, Error> {
            urlSession.dataTaskPublisher(for: url)
                .tryMap { data, response in
                    guard (response as? HTTPURLResponse)?.statusCode == 200 else { throw URLError(.badServerResponse) }
                    return String(decoding: data, as: UTF8.self)
                }
                .eraseToAnyPublisher()
        }

        return [bodyText(), bodyText()].publisher
            .flatMap { racer in racer.map { Optional($0) }.replaceError(with: nil) }
            .compactMap { $0 }
            .first()
            .eraseToAnyPublisher()
    }

    // Race 10,000 concurrent requests, where one produces a connection error
    func scenario3() -> AnyPublisher<String, Never> {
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
        // starting a request blocks its thread until that queue is free. Subscribing to (and so starting) the
        // racers from 100 queues lets many requests start at once.
        let queues: [DispatchQueue] = (0..<100).map { DispatchQueue(label: "scenario3.\($0)") }
        // A URLSession per request: each session's events go through its own queue, so one busy session doesn't
        // hold up the others
        func bodyText(on queue: DispatchQueue) -> AnyPublisher<String, Error> {
            Deferred { URLSession(configuration: configuration).dataTaskPublisher(for: url) }
                .tryMap { data, response in
                    guard (response as? HTTPURLResponse)?.statusCode == 200 else { throw URLError(.badServerResponse) }
                    return String(decoding: data, as: UTF8.self)
                }
                .subscribe(on: queue)
                .eraseToAnyPublisher()
        }

        return (0..<10_000).publisher
            .flatMap { idx in
                bodyText(on: queues[idx % queues.count]).map { Optional($0) }.replaceError(with: nil)
            }
            .compactMap { $0 }
            .first()
            .eraseToAnyPublisher()
    }

    // Race 2 concurrent requests but 1 of them should have a 1 second timeout
    func scenario4() -> AnyPublisher<String, Never> {
        let url: URL = url(4)
        let urlSession: URLSession = URLSession(configuration: .ephemeral)
        let queue: DispatchQueue = DispatchQueue(label: "scenario4")
        func bodyText() -> AnyPublisher<String, Error> {
            urlSession.dataTaskPublisher(for: url)
                .tryMap { data, response in
                    guard (response as? HTTPURLResponse)?.statusCode == 200 else { throw URLError(.badServerResponse) }
                    return String(decoding: data, as: UTF8.self)
                }
                .eraseToAnyPublisher()
        }
        // The timeout cancels the request (closing its connection) and fails
        let bodyTextWithin1Second: AnyPublisher<String, Error> = bodyText()
            .timeout(.seconds(1), scheduler: queue, customError: { URLError(.timedOut) })
            .eraseToAnyPublisher()

        return [bodyText(), bodyTextWithin1Second].publisher
            .flatMap { racer in racer.map { Optional($0) }.replaceError(with: nil) }
            .compactMap { $0 }
            .first()
            .eraseToAnyPublisher()
    }

    // Race 2 concurrent requests where a non-200 response is a loser
    func scenario5() -> AnyPublisher<String, Never> {
        let url: URL = url(5)
        let urlSession: URLSession = URLSession(configuration: .ephemeral)
        func bodyText() -> AnyPublisher<String, Error> {
            urlSession.dataTaskPublisher(for: url)
                .tryMap { data, response in
                    guard (response as? HTTPURLResponse)?.statusCode == 200 else { throw URLError(.badServerResponse) }
                    return String(decoding: data, as: UTF8.self)
                }
                .eraseToAnyPublisher()
        }

        return [bodyText(), bodyText()].publisher
            .flatMap { racer in racer.map { Optional($0) }.replaceError(with: nil) }
            .compactMap { $0 }
            .first()
            .eraseToAnyPublisher()
    }

    // Race 3 concurrent requests where a non-200 response is a loser
    func scenario6() -> AnyPublisher<String, Never> {
        let url: URL = url(6)
        let urlSession: URLSession = URLSession(configuration: .ephemeral)
        func bodyText() -> AnyPublisher<String, Error> {
            urlSession.dataTaskPublisher(for: url)
                .tryMap { data, response in
                    guard (response as? HTTPURLResponse)?.statusCode == 200 else { throw URLError(.badServerResponse) }
                    return String(decoding: data, as: UTF8.self)
                }
                .eraseToAnyPublisher()
        }

        return [bodyText(), bodyText(), bodyText()].publisher
            .flatMap { racer in racer.map { Optional($0) }.replaceError(with: nil) }
            .compactMap { $0 }
            .first()
            .eraseToAnyPublisher()
    }

    // Start a request, wait at least 3 seconds then start a second request (hedging)
    func scenario7() -> AnyPublisher<String, Never> {
        let url: URL = url(7)
        let urlSession: URLSession = URLSession(configuration: .ephemeral)
        let queue: DispatchQueue = DispatchQueue(label: "scenario7")
        func bodyText() -> AnyPublisher<String, Error> {
            urlSession.dataTaskPublisher(for: url)
                .tryMap { data, response in
                    guard (response as? HTTPURLResponse)?.statusCode == 200 else { throw URLError(.badServerResponse) }
                    return String(decoding: data, as: UTF8.self)
                }
                .eraseToAnyPublisher()
        }
        let hedge: AnyPublisher<String, Error> = Just(())
            .delay(for: .seconds(3), scheduler: queue)
            .setFailureType(to: Error.self)
            .flatMap { bodyText() }
            .eraseToAnyPublisher()

        return [bodyText(), hedge].publisher
            .flatMap { racer in racer.map { Optional($0) }.replaceError(with: nil) }
            .compactMap { $0 }
            .first()
            .eraseToAnyPublisher()
    }

    // Race 2 concurrent requests that "use" a resource which is obtained and released through other requests
    func scenario8() -> AnyPublisher<String, Never> {
        let urlSession: URLSession = URLSession(configuration: .ephemeral)
        func bodyText(_ url: URL) -> AnyPublisher<String, Error> {
            urlSession.dataTaskPublisher(for: url)
                .tryMap { data, response in
                    guard (response as? HTTPURLResponse)?.statusCode == 200 else { throw URLError(.badServerResponse) }
                    return String(decoding: data, as: UTF8.self)
                }
                .eraseToAnyPublisher()
        }
        // Open, use, then close even if the use failed; the racer's result is the use's
        func openUseAndClose() -> AnyPublisher<String?, Never> {
            bodyText(url(8, "open"))
                .flatMap { id in
                    bodyText(url(8, "use=\(id)"))
                        .map { Optional($0) }.replaceError(with: nil)
                        .setFailureType(to: Error.self)
                        .flatMap { used in bodyText(url(8, "close=\(id)")).map { _ in used } }
                }
                .replaceError(with: nil)
                .eraseToAnyPublisher()
        }

        return [openUseAndClose(), openUseAndClose()].publisher
            .flatMap { $0 }
            .compactMap { $0 }
            .first()
            .eraseToAnyPublisher()
    }

    // Make 10 concurrent requests where some return a 200 response with part of the answer
    func scenario9() -> AnyPublisher<String, Never> {
        let url: URL = url(9)
        let urlSession: URLSession = URLSession(configuration: {
            let configuration: URLSessionConfiguration = .ephemeral
            configuration.httpMaximumConnectionsPerHost = 10 // Default is 6
            return configuration
        }())
        func bodyText() -> AnyPublisher<String, Error> {
            urlSession.dataTaskPublisher(for: url)
                .tryMap { data, response in
                    guard (response as? HTTPURLResponse)?.statusCode == 200 else { throw URLError(.badServerResponse) }
                    return String(decoding: data, as: UTF8.self)
                }
                .eraseToAnyPublisher()
        }

        // The 200 responses' bodies, in the order they responded
        return (1...10).publisher
            .flatMap { _ in bodyText().map { Optional($0) }.replaceError(with: nil) }
            .compactMap { $0 }
            .collect()
            .map { $0.joined() }
            .eraseToAnyPublisher()
    }

    // Run a computationally heavy task in parallel to a request, cancel it when the request completes,
    // and report the process load every second
    func scenario10() -> AnyPublisher<String, Never> {
        let id: String = UUID().uuidString
        let urlSession: URLSession = URLSession(configuration: .ephemeral)
        let queue: DispatchQueue = DispatchQueue(label: "scenario10")
        let cores: Int = ProcessInfo.processInfo.activeProcessorCount

        // Set when the heavy computation must stop
        final class StopFlag: @unchecked Sendable {
            private let lock: NSLock = NSLock()
            private var stopped: Bool = false
            var isStopped: Bool { lock.lock(); defer { lock.unlock() }; return stopped }
            func stop() { lock.lock(); stopped = true; lock.unlock() }
        }
        let stopFlag: StopFlag = StopFlag()

        // Keeps a core busy until stopped, on its own queue: the global queues run URLSession's callbacks
        func busy(_ core: Int) -> AnyPublisher<Void, Never> {
            Deferred {
                Future<Void, Never> { promise in
                    DispatchQueue(label: "scenario10.busy.\(core)").async {
                        var hash: UInt64 = 14_695_981_039_346_656_037
                        while !stopFlag.isStopped {
                            for i in 0..<100_000 {
                                hash = (hash ^ UInt64(i)) &* 1_099_511_628_211
                            }
                        }
                        if hash == 0 { print("", terminator: "") }
                        promise(.success(()))
                    }
                }
            }
            .eraseToAnyPublisher()
        }

        // Part 1: the request, and the heavy computation on all cores until the request completes or is cancelled
        let request: AnyPublisher<Void, Never> = urlSession.dataTaskPublisher(for: url(10, id))
            .map { _ in () }
            .replaceError(with: ())
            .handleEvents(receiveCompletion: { _ in stopFlag.stop() }, receiveCancel: { stopFlag.stop() })
            .eraseToAnyPublisher()
        let blocker: AnyPublisher<String?, Never> = ([request] + (0..<cores).map { busy($0) }).publisher
            .flatMap { $0 }
            .map { _ in nil }
            .eraseToAnyPublisher()

        func wallTime() -> TimeInterval {
            var now: timeval = timeval()
            gettimeofday(&now, nil)
            return TimeInterval(now.tv_sec) + TimeInterval(now.tv_usec) / 1_000_000
        }
        func cpuTime() -> TimeInterval {
            var usage: rusage = rusage()
            #if canImport(Darwin)
            getrusage(RUSAGE_SELF, &usage)
            #else
            getrusage(RUSAGE_SELF.rawValue, &usage)
            #endif
            return TimeInterval(usage.ru_utime.tv_sec + usage.ru_stime.tv_sec)
                + TimeInterval(usage.ru_utime.tv_usec + usage.ru_stime.tv_usec) / 1_000_000
        }

        // Part 2: a second after the previous report, reports the process load since then, until a 20x response
        func report(lastWallTime: TimeInterval, lastCPUTime: TimeInterval) -> AnyPublisher<String, Error> {
            Just(())
                .delay(for: .seconds(1), scheduler: queue)
                .setFailureType(to: Error.self)
                .flatMap { () -> AnyPublisher<String, Error> in
                    let nowWallTime: TimeInterval = wallTime()
                    let nowCPUTime: TimeInterval = cpuTime()
                    let load: Double = (nowCPUTime - lastCPUTime) / ((nowWallTime - lastWallTime) * Double(cores))

                    return urlSession.dataTaskPublisher(for: url(10, "\(id)=\(load)"))
                        .mapError { $0 as Error }
                        .flatMap { data, response -> AnyPublisher<String, Error> in
                            switch (response as? HTTPURLResponse)?.statusCode ?? 0 {
                            case 200..<300:
                                return Just(String(decoding: data, as: UTF8.self))
                                    .setFailureType(to: Error.self).eraseToAnyPublisher()
                            case 300..<400:
                                return report(lastWallTime: nowWallTime, lastCPUTime: nowCPUTime)
                            case let status:
                                FileHandle.standardError.write(
                                    "Load report failed (\(status)): \(String(decoding: data, as: UTF8.self))\n".data(using: .utf8)!
                                )
                                return Fail(error: URLError(.badServerResponse)).eraseToAnyPublisher()
                            }
                        }
                        .eraseToAnyPublisher()
                }
                .eraseToAnyPublisher()
        }
        let reporter: AnyPublisher<String?, Never> = Deferred { report(lastWallTime: wallTime(), lastCPUTime: cpuTime()) }
            .map { Optional($0) }
            .replaceError(with: nil)
            .eraseToAnyPublisher()

        // The reporter's result, and then first() cancels the blocker
        return [blocker, reporter].publisher
            .flatMap { $0 }
            .compactMap { $0 }
            .first()
            .eraseToAnyPublisher()
    }

    // Race a request with another race of 2 requests
    func scenario11() -> AnyPublisher<String, Never> {
        let url: URL = url(11)
        let urlSession: URLSession = URLSession(configuration: .ephemeral)
        func bodyText() -> AnyPublisher<String, Error> {
            urlSession.dataTaskPublisher(for: url)
                .tryMap { data, response in
                    guard (response as? HTTPURLResponse)?.statusCode == 200 else { throw URLError(.badServerResponse) }
                    return String(decoding: data, as: UTF8.self)
                }
                .eraseToAnyPublisher()
        }
        let innerRace: AnyPublisher<String?, Never> = [bodyText(), bodyText()].publisher
            .flatMap { racer in racer.map { Optional($0) }.replaceError(with: nil) }
            .compactMap { $0 }
            .first()
            .map { Optional($0) }
            .eraseToAnyPublisher()
        let plain: AnyPublisher<String?, Never> = bodyText().map { Optional($0) }.replaceError(with: nil)
            .eraseToAnyPublisher()

        return [innerRace, plain].publisher
            .flatMap { $0 }
            .compactMap { $0 }
            .first()
            .eraseToAnyPublisher()
    }

    // Race a request that is retried after a delay with a plain request,
    // then make a request once the race, including the loser's cleanup, is over
    func scenario12() -> AnyPublisher<String, Never> {
        let id: String = UUID().uuidString
        let urlSession: URLSession = URLSession(configuration: .ephemeral)
        let queue: DispatchQueue = DispatchQueue(label: "scenario12")
        // Each racer stops the other when it wins: prefix(untilOutputFrom:) cancels the loser and completes it
        let racer1Won: PassthroughSubject<Void, Never> = PassthroughSubject()
        let racer2Won: PassthroughSubject<Void, Never> = PassthroughSubject()

        // Racer 1: retries on a 503 after its Retry-After
        func attempt() -> AnyPublisher<String, Error> {
            urlSession.dataTaskPublisher(for: url(12, "attempt=\(id)"))
                .mapError { $0 as Error }
                .flatMap { data, response -> AnyPublisher<String, Error> in
                    guard let response = response as? HTTPURLResponse else {
                        return Fail(error: URLError(.badServerResponse)).eraseToAnyPublisher()
                    }
                    if response.statusCode == 200 {
                        return Just(String(decoding: data, as: UTF8.self))
                            .setFailureType(to: Error.self).eraseToAnyPublisher()
                    }
                    guard
                        response.statusCode == 503,
                        let retryAfter: Int = response.value(forHTTPHeaderField: "Retry-After").flatMap({ Int($0) })
                    else {
                        return Fail(error: URLError(.badServerResponse)).eraseToAnyPublisher()
                    }
                    return Just(())
                        .delay(for: .seconds(retryAfter), scheduler: queue)
                        .setFailureType(to: Error.self)
                        .flatMap { attempt() }
                        .eraseToAnyPublisher()
                }
                .eraseToAnyPublisher()
        }
        // When racer 1 stops for any reason, its cleanup is the release request,
        // and racer 1 only completes once the release response has arrived
        let racer1: AnyPublisher<String?, Never> = attempt()
            .map { Optional($0) }
            .replaceError(with: nil)
            .handleEvents(receiveOutput: { if $0 != nil { racer1Won.send(()) } })
            .prefix(untilOutputFrom: racer2Won)
            .collect()
            .flatMap { results in
                urlSession.dataTaskPublisher(for: url(12, "release=\(id)"))
                    .map { _ in results.compactMap { $0 }.first }
                    .replaceError(with: results.compactMap { $0 }.first)
            }
            .eraseToAnyPublisher()
        // Racer 2
        let racer2: AnyPublisher<String?, Never> = urlSession.dataTaskPublisher(for: url(12, id))
            .map { data, response in
                (response as? HTTPURLResponse)?.statusCode == 200 ? String(decoding: data, as: UTF8.self) : nil
            }
            .replaceError(with: nil)
            .handleEvents(receiveOutput: { if $0 != nil { racer2Won.send(()) } })
            .prefix(untilOutputFrom: racer1Won)
            .eraseToAnyPublisher()

        // collect() waits for both racers, including the loser's cleanup, to complete
        return [racer1, racer2].publisher
            .flatMap { $0 }
            .collect()
            .filter { results in results.contains { $0 != nil } }
            .flatMap { _ in
                urlSession.dataTaskPublisher(for: url(12, "after=\(id)"))
                    .map { data, _ in Optional(String(decoding: data, as: UTF8.self)) }
                    .replaceError(with: nil)
            }
            .compactMap { $0 }
            .eraseToAnyPublisher()
    }

    // Make 200 requests, with at most 10 open at a time
    func scenario13() -> AnyPublisher<String, Never> {
        let id: String = UUID().uuidString
        let urlSession: URLSession = URLSession(configuration: {
            let configuration: URLSessionConfiguration = .ephemeral
            configuration.httpMaximumConnectionsPerHost = 10 // Default is 6
            return configuration
        }())
        func request() -> AnyPublisher<Void, Error> {
            urlSession.dataTaskPublisher(for: url(13, id))
                .tryMap { _, response in
                    guard (response as? HTTPURLResponse)?.statusCode == 200 else { throw URLError(.badServerResponse) }
                }
                .eraseToAnyPublisher()
        }

        // flatMap subscribes to at most 10 requests at a time: as soon as one completes, the next starts
        return (1...200).publisher
            .setFailureType(to: Error.self)
            .flatMap(maxPublishers: .max(10)) { _ in request() }
            .collect()
            .flatMap { _ in
                urlSession.dataTaskPublisher(for: url(13, "result=\(id)"))
                    .map { data, _ in String(decoding: data, as: UTF8.self) }
                    .mapError { $0 as Error }
            }
            .map { Optional($0) }
            .replaceError(with: nil)
            .compactMap { $0 }
            .eraseToAnyPublisher()
    }

    // Request each item from 0 to 99, with at most 10 open at a time, each with a 1 second timeout,
    // requesting an item again when its request times out
    func scenario14() -> AnyPublisher<String, Never> {
        let id: String = UUID().uuidString
        let urlSession: URLSession = URLSession(configuration: {
            let configuration: URLSessionConfiguration = .ephemeral
            configuration.httpMaximumConnectionsPerHost = 10 // Default is 6
            return configuration
        }())
        let queue: DispatchQueue = DispatchQueue(label: "scenario14")
        // The timeout cancels the request (closing its connection) and fails, and retry() then subscribes again,
        // which makes a new request, until the item has a 200 response
        func request(_ item: Int) -> AnyPublisher<Void, Error> {
            urlSession.dataTaskPublisher(for: url(14, "\(id)=\(item)"))
                .tryMap { _, response in
                    guard (response as? HTTPURLResponse)?.statusCode == 200 else { throw URLError(.badServerResponse) }
                }
                .timeout(.seconds(1), scheduler: queue, customError: { URLError(.timedOut) })
                .retry(Int.max)
                .eraseToAnyPublisher()
        }

        // flatMap subscribes to at most 10 items at a time: as soon as one completes, the next starts
        return (0..<100).publisher
            .setFailureType(to: Error.self)
            .flatMap(maxPublishers: .max(10)) { item in request(item) }
            .collect()
            .flatMap { _ in
                urlSession.dataTaskPublisher(for: url(14, "result=\(id)"))
                    .map { data, _ in String(decoding: data, as: UTF8.self) }
                    .mapError { $0 as Error }
            }
            .map { Optional($0) }
            .replaceError(with: nil)
            .compactMap { $0 }
            .eraseToAnyPublisher()
    }

    // Make 5 concurrent requests that all need to succeed: the first failure cancels the others
    func scenario15() -> AnyPublisher<String, Never> {
        let id: String = UUID().uuidString
        let urlSession: URLSession = URLSession(configuration: .ephemeral)
        func request() -> AnyPublisher<Void, Error> {
            urlSession.dataTaskPublisher(for: url(15, id))
                .tryMap { _, response in
                    guard (response as? HTTPURLResponse)?.statusCode == 200 else { throw URLError(.badServerResponse) }
                }
                .eraseToAnyPublisher()
        }

        // A request's failure fails flatMap, which cancels the other requests
        return (1...5).publisher
            .setFailureType(to: Error.self)
            .flatMap { _ in request() }
            .collect()
            .map { _ in true }
            .replaceError(with: false)
            .flatMap { allSucceeded in
                FileHandle.standardError.write("All 5 requests succeeded: \(allSucceeded)\n".data(using: .utf8)!)
                return urlSession.dataTaskPublisher(for: url(15, "result=\(id)"))
                    .map { data, _ in Optional(String(decoding: data, as: UTF8.self)) }
                    .replaceError(with: nil)
            }
            .compactMap { $0 }
            .eraseToAnyPublisher()
    }

    public static func main() {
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
        let scenarios: [() -> AnyPublisher<String, Never>] = [
            easyRacer.scenario1, easyRacer.scenario2, easyRacer.scenario3, easyRacer.scenario4,
            easyRacer.scenario5, easyRacer.scenario6, easyRacer.scenario7, easyRacer.scenario8,
            easyRacer.scenario9, easyRacer.scenario10, easyRacer.scenario11, easyRacer.scenario12,
            easyRacer.scenario13, easyRacer.scenario14, easyRacer.scenario15,
        ]
        guard scenarios.indices.contains(number - 1) else {
            FileHandle.standardError.write("Unknown scenario: \(number)\n".data(using: .utf8)!)
            exit(2)
        }

        let completed: DispatchSemaphore = DispatchSemaphore(value: 0)
        var result: String? = nil
        let subscription: AnyCancellable = scenarios[number - 1]()
            .sink(
                receiveCompletion: { _ in completed.signal() },
                receiveValue: { result = $0 }
            )
        completed.wait()
        withExtendedLifetime(subscription) {}

        guard let result else {
            FileHandle.standardError.write("Scenario \(number) failed\n".data(using: .utf8)!)
            exit(1)
        }
        print(result)
        // Exit (exit flushes stdout) even if leftover tasks or connections remain
        exit(0)
    }
}
