import Foundation
#if canImport(FoundationNetworking)
import FoundationNetworking
#endif

#if canImport(Darwin)
let rusageSelf = RUSAGE_SELF
#else
let rusageSelf = RUSAGE_SELF.rawValue
#endif

extension URLSession {
    func bodyTextTask(
        with url: URL, completionHandler: @escaping (Result<String, Error>) -> Void
    ) -> URLSessionDataTask {
        dataTask(with: url) { data, response, error in
            if let error = error {
                completionHandler(.failure(error))
                return
            }
            
            guard
                let response: HTTPURLResponse = response as? HTTPURLResponse,
                (200..<300).contains(response.statusCode)
            else {
                completionHandler(.failure(URLError(.badServerResponse)))
                return
            }
            
            guard
                let data: Data = data,
                let text: String = String(data: data, encoding: .utf8)
            else {
                completionHandler(.failure(URLError(.cannotDecodeContentData)))
                return
            }
            
            completionHandler(.success(text))
        }
    }
}

@main
public struct EasyRacer {
    let baseURL: URL
    
    func scenario1(scenarioHandler: @escaping @Sendable (String?) -> Void) {
        let url: URL = baseURL.appendingPathComponent("1")
        let urlSession: URLSession = URLSession(configuration: .ephemeral)
        let allRequestsGroup: DispatchGroup = DispatchGroup()
        let expectedResponsesGroup: DispatchGroup = DispatchGroup()
        var result: String? = nil
        let resultLock: NSLock = NSLock()
        expectedResponsesGroup.enter() // Expecting one response
        
        // Set up HTTP requests without executing
        let dataTasks: [URLSessionDataTask] = (1...2)
            .map { _ in
                urlSession.bodyTextTask(with: url) { bodyText in
                    if case let .success(text) = bodyText {
                        resultLock.lock()
                        defer { resultLock.unlock() }
                        
                        if result == nil {
                            result = text
                            expectedResponsesGroup.leave()
                        }
                    }
                    allRequestsGroup.leave()
                }
            }
        
        // Executing requests, adding them to the DispatchGroup
        for dataTask in dataTasks {
            allRequestsGroup.enter()
            dataTask.resume()
        }
        
        // Got what we wanted, cancel remaining requests
        expectedResponsesGroup.notify(queue: .global()) {
            for dataTask in dataTasks {
                dataTask.cancel()
            }
        }
        
        // Send result
        allRequestsGroup.notify(queue: .global()) {
            scenarioHandler(result)
        }
    }
    
    func scenario2(scenarioHandler: @escaping @Sendable (String?) -> Void) {
        let url: URL = baseURL.appendingPathComponent("2")
        let urlSession: URLSession = URLSession(configuration: .ephemeral)
        let allRequestsGroup: DispatchGroup = DispatchGroup()
        let expectedResponsesGroup: DispatchGroup = DispatchGroup()
        var result: String? = nil
        let resultLock: NSLock = NSLock()
        expectedResponsesGroup.enter() // Expecting one response
        
        // Set up HTTP requests without executing
        let dataTasks: [URLSessionDataTask] = (1...2)
            .map { _ in
                urlSession.bodyTextTask(with: url) { bodyText in
                    if case let .success(text) = bodyText {
                        resultLock.lock()
                        defer { resultLock.unlock() }
                        
                        if result == nil {
                            result = text
                            expectedResponsesGroup.leave()
                        }
                    }
                    allRequestsGroup.leave()
                }
            }
        
        // Executing requests, adding them to the DispatchGroup
        for dataTask in dataTasks {
            allRequestsGroup.enter()
            dataTask.resume()
        }
        
        // Got what we wanted, cancel remaining requests
        expectedResponsesGroup.notify(queue: .global()) {
            for dataTask in dataTasks {
                dataTask.cancel()
            }
        }
        
        // Send result
        allRequestsGroup.notify(queue: .global()) {
            scenarioHandler(result)
        }
    }
    
    func scenario3(scenarioHandler: @escaping @Sendable (String?) -> Void) {
        let url: URL = baseURL.appendingPathComponent("3")
        // Ideally, we'd use a single URLSession configured to handle 10k connections.
        // This doesn't seem to work - observed from the scenario server, it'll create
        // ~110 connections, and then stall.
        // URLSession is close-sourced, so it's hard to tell what is going on.
        //            let urlSession: URLSession = URLSession(
        //                configuration: {
        //                    let urlSessionCfg = URLSessionConfiguration.ephemeral
        //                    urlSessionCfg.httpMaximumConnectionsPerHost = 10_000
        //                    return urlSessionCfg
        //                }(),
        //                delegate: nil,
        //                delegateQueue: {
        //                    let opQueue: OperationQueue = OperationQueue()
        //                    opQueue.maxConcurrentOperationCount = 10_000
        //                    return opQueue
        //                }()
        //            )
        let urlSessionCfg = URLSessionConfiguration.ephemeral
        urlSessionCfg.timeoutIntervalForRequest = 900 // Seems to be required for GitHub Action environment
        let allRequestsGroup: DispatchGroup = DispatchGroup()
        let expectedResponsesGroup: DispatchGroup = DispatchGroup()
        var result: String? = nil
        let resultLock: NSLock = NSLock()
        expectedResponsesGroup.enter() // Expecting one response
        
        // Creating sessions concurrently, as creating 10,000 sessions one by one is slow on Linux
        var optionalURLSessions: [URLSession?] = Array(repeating: nil, count: 10_000)
        let urlSessionsLock: NSLock = NSLock()
        DispatchQueue.concurrentPerform(iterations: optionalURLSessions.count) { idx in
            let urlSession: URLSession = URLSession(configuration: urlSessionCfg)
            urlSessionsLock.lock()
            defer { urlSessionsLock.unlock() }
            optionalURLSessions[idx] = urlSession
        }
        let urlSessions: [URLSession] = optionalURLSessions.compactMap { $0 }
        
        // Set up HTTP requests without executing
        let dataTasks: [URLSessionDataTask] = urlSessions
            .map { urlSession in
                urlSession.bodyTextTask(with: url) { bodyText in
                    if case let .success(text) = bodyText {
                        resultLock.lock()
                        defer { resultLock.unlock() }
                        
                        if result == nil {
                            result = text
                            expectedResponsesGroup.leave()
                        }
                    }
                    allRequestsGroup.leave()
                }
            }
        
        // Executing requests, adding them to the DispatchGroup
        // Resuming concurrently, as resuming 10,000 tasks one by one is very slow on Linux
        for _ in dataTasks {
            allRequestsGroup.enter()
        }
        DispatchQueue.concurrentPerform(iterations: dataTasks.count) { idx in
            dataTasks[idx].resume()
        }
        
        // Got what we wanted, cancel remaining requests
        expectedResponsesGroup.notify(queue: .global()) {
            for dataTask in dataTasks {
                dataTask.cancel()
            }
        }
        
        // Send result
        allRequestsGroup.notify(queue: .global()) {
            scenarioHandler(result)
        }
    }
    
    func scenario4(scenarioHandler: @escaping @Sendable (String?) -> Void) {
        let url: URL = baseURL.appendingPathComponent("4")
        let urlSession: URLSession = URLSession(configuration: .ephemeral)
        let urlSession1SecTimeout: URLSession = URLSession(
            configuration: {
                let configuration: URLSessionConfiguration = .ephemeral
                configuration.timeoutIntervalForRequest = 1
                return configuration
            }()
        )
        let allRequestsGroup: DispatchGroup = DispatchGroup()
        let expectedResponsesGroup: DispatchGroup = DispatchGroup()
        var result: String? = nil
        let resultLock: NSLock = NSLock()
        expectedResponsesGroup.enter() // Expecting one response
        
        // Set up HTTP requests without executing
        let dataTasks: [URLSessionDataTask] = [urlSession, urlSession1SecTimeout]
            .map { urlSession in
                urlSession.bodyTextTask(with: url) { bodyText in
                    if case let .success(text) = bodyText {
                        resultLock.lock()
                        defer { resultLock.unlock() }
                        
                        if result == nil {
                            result = text
                            expectedResponsesGroup.leave()
                        }
                    }
                    allRequestsGroup.leave()
                }
            }
        
        // Executing requests, adding them to the DispatchGroup
        for dataTask in dataTasks {
            allRequestsGroup.enter()
            dataTask.resume()
        }
        
        // Got what we wanted, cancel remaining requests
        expectedResponsesGroup.notify(queue: .global()) {
            for dataTask in dataTasks {
                dataTask.cancel()
            }
        }
        
        // Send result
        allRequestsGroup.notify(queue: .global()) {
            scenarioHandler(result)
        }
    }
    
    func scenario5(scenarioHandler: @escaping @Sendable (String?) -> Void) {
        let url: URL = baseURL.appendingPathComponent("5")
        let urlSession: URLSession = URLSession(configuration: .ephemeral)
        let allRequestsGroup: DispatchGroup = DispatchGroup()
        let expectedResponsesGroup: DispatchGroup = DispatchGroup()
        var result: String? = nil
        let resultLock: NSLock = NSLock()
        expectedResponsesGroup.enter() // Expecting one response
        
        // Set up HTTP requests without executing
        let dataTasks: [URLSessionDataTask] = (1...2)
            .map { _ in
                urlSession.bodyTextTask(with: url) { bodyText in
                    if case let .success(text) = bodyText {
                        resultLock.lock()
                        defer { resultLock.unlock() }
                        
                        if result == nil {
                            result = text
                            expectedResponsesGroup.leave()
                        }
                    }
                    allRequestsGroup.leave()
                }
            }
        
        // Executing requests, adding them to the DispatchGroup
        for dataTask in dataTasks {
            allRequestsGroup.enter()
            dataTask.resume()
        }
        
        // Got what we wanted, cancel remaining requests
        expectedResponsesGroup.notify(queue: .global()) {
            for dataTask in dataTasks {
                dataTask.cancel()
            }
        }
        
        // Send result
        allRequestsGroup.notify(queue: .global()) {
            scenarioHandler(result)
        }
    }
    
    func scenario6(scenarioHandler: @escaping @Sendable (String?) -> Void) {
        let url: URL = baseURL.appendingPathComponent("6")
        let urlSession: URLSession = URLSession(configuration: .ephemeral)
        let allRequestsGroup: DispatchGroup = DispatchGroup()
        let expectedResponsesGroup: DispatchGroup = DispatchGroup()
        var result: String? = nil
        let resultLock: NSLock = NSLock()
        expectedResponsesGroup.enter() // Expecting one response
        
        // Set up HTTP requests without executing
        let dataTasks: [URLSessionDataTask] = (1...3)
            .map { _ in
                urlSession.bodyTextTask(with: url) { bodyText in
                    if case let .success(text) = bodyText {
                        resultLock.lock()
                        defer { resultLock.unlock() }
                        
                        if result == nil {
                            result = text
                            expectedResponsesGroup.leave()
                        }
                    }
                    allRequestsGroup.leave()
                }
            }
        
        // Executing requests, adding them to the DispatchGroup
        for dataTask in dataTasks {
            allRequestsGroup.enter()
            dataTask.resume()
        }
        
        // Got what we wanted, cancel remaining requests
        expectedResponsesGroup.notify(queue: .global()) {
            for dataTask in dataTasks {
                dataTask.cancel()
            }
        }
        
        // Send result
        allRequestsGroup.notify(queue: .global()) {
            scenarioHandler(result)
        }
    }
    
    func scenario7(scenarioHandler: @escaping @Sendable (String?) -> Void) {
        let url: URL = baseURL.appendingPathComponent("7")
        let urlSession: URLSession = URLSession(configuration: .ephemeral)
        let allRequestsGroup: DispatchGroup = DispatchGroup()
        allRequestsGroup.enter()
        var result: String? = nil
        
        let secondDataTask: URLSessionDataTask = urlSession.bodyTextTask(with: url) { _ in
            allRequestsGroup.leave()
        }
        
        // Execute first HTTP request
        urlSession
            .bodyTextTask(with: url) { bodyText in
                if case let .success(text) = bodyText {
                    result = text
                }
                secondDataTask.cancel()
            }
            .resume()
        
        // Execute second request after 3 seconds
        DispatchQueue.global().asyncAfter(deadline: .now() + 3.0) {
            secondDataTask.resume()
        }
        
        // Send result
        allRequestsGroup.notify(queue: .global()) {
            scenarioHandler(result)
        }
    }
    
    func scenario8(scenarioHandler: @escaping @Sendable (String?) -> Void) {
        let url: URL = baseURL.appendingPathComponent("8")
        let urlSession: URLSession = URLSession(configuration: .ephemeral)
        let allRequestsGroup: DispatchGroup = DispatchGroup()
        let expectedResponsesGroup: DispatchGroup = DispatchGroup()
        var result: String? = nil
        let resultLock: NSLock = NSLock()
        expectedResponsesGroup.enter() // Expecting one response
        
        guard
            let urlComps: URLComponents = URLComponents(
                url: url, resolvingAgainstBaseURL: false
            )
        else {
            scenarioHandler(nil)
            return
        }
        
        // Build "open" URL
        var openURLComps = urlComps
        openURLComps.queryItems = [URLQueryItem(name: "open", value: nil)]
        
        guard
            let openURL: URL = openURLComps.url
        else {
            scenarioHandler(nil)
            return
        }
        
        // Set up HTTP requests without executing
        let dataTasks: [URLSessionDataTask] = (1...2)
            .map { _ in
                // Open
                urlSession.bodyTextTask(with: openURL) { openBodyText in
                    if case let .success(id) = openBodyText {
                        // Use
                        var useURLComps = urlComps
                        useURLComps.queryItems = [URLQueryItem(name: "use", value: id)]
                        
                        guard
                            let useURL: URL = useURLComps.url
                        else {
                            allRequestsGroup.leave()
                            return
                        }
                        urlSession.bodyTextTask(with: useURL) { useBodyText in
                            if case let .success(text) = useBodyText {
                                resultLock.lock()
                                defer { resultLock.unlock() }
                                
                                if result == nil {
                                    result = text
                                    expectedResponsesGroup.leave()
                                }
                            }
                            
                            // Close
                            var closeURLComps = urlComps
                            closeURLComps.queryItems = [URLQueryItem(name: "close", value: id)]
                            
                            guard
                                let closeURL: URL = closeURLComps.url
                            else {
                                allRequestsGroup.leave()
                                return
                            }
                            urlSession.bodyTextTask(with: closeURL) { _ in
                                allRequestsGroup.leave()
                            }.resume()
                        }.resume()
                    }
                }
            }
        
        // Executing requests, adding them to the DispatchGroup
        for dataTask in dataTasks {
            allRequestsGroup.enter()
            dataTask.resume()
        }
        
        // Got what we wanted, cancel remaining requests
        expectedResponsesGroup.notify(queue: .global()) {
            for dataTask in dataTasks {
                dataTask.cancel()
            }
        }
        
        // Send result
        allRequestsGroup.notify(queue: .global()) {
            scenarioHandler(result)
        }
    }
    
    func scenario9(scenarioHandler: @escaping @Sendable (String?) -> Void) {
        let url: URL = baseURL.appendingPathComponent("9")
        let urlSession: URLSession = URLSession(
            configuration: {
                let configuration: URLSessionConfiguration = .ephemeral
                configuration.httpMaximumConnectionsPerHost = 10 // Default is 6
                return configuration
            }()
        )
        let allRequestsGroup: DispatchGroup = DispatchGroup()
        var resultAccum: String = ""
        let resultLock: NSLock = NSLock()
        
        // Set up HTTP requests without executing
        let dataTasks: [URLSessionDataTask] = (1...10)
            .map { _ in
                urlSession.bodyTextTask(with: url) { bodyText in
                    if case let .success(text) = bodyText {
                        resultLock.lock()
                        defer { resultLock.unlock() }
                        
                        resultAccum += text
                    }
                    allRequestsGroup.leave()
                }
            }
        
        // Executing requests, adding them to the DispatchGroup
        for dataTask in dataTasks {
            allRequestsGroup.enter()
            dataTask.resume()
        }
        
        // Notify failure if all requests completed before expected number of successful requests
        allRequestsGroup.notify(queue: .global()) {
            scenarioHandler(resultAccum)
        }
    }
    
    func scenario10(scenarioHandler: @escaping @Sendable (String?) -> Void) {
        let url: URL = baseURL.appendingPathComponent("10")
        let urlSession: URLSession = URLSession(configuration: .ephemeral)
        let blockerGroup: DispatchGroup = DispatchGroup()
        let id: String = UUID().uuidString
        
        guard
            let urlComps: URLComponents = URLComponents(
                url: url, resolvingAgainstBaseURL: false
            )
        else {
            scenarioHandler(nil)
            return
        }
        
        // Set up blocking task without executing
        var blockingTask: DispatchWorkItem?
        blockingTask = DispatchWorkItem {
            while true {
                if blockingTask?.isCancelled ?? true {
                    blockerGroup.leave()
                    blockingTask = nil
                    break
                }
                // busy waiting
            }
        }
        
        // Build "blocker" URL
        var blockerURLComps = urlComps
        blockerURLComps.queryItems = [URLQueryItem(name: id, value: nil)]
        
        guard
            let blockerURL: URL = blockerURLComps.url
        else {
            scenarioHandler(nil)
            return
        }
        
        // Set up HTTP request without executing
        let dataTask: URLSessionDataTask = urlSession
            .dataTask(with: blockerURL) { _, _, _ in
                // We don't much care what happens with this request
                blockingTask?.cancel()
                blockerGroup.leave()
            }
        
        // Executing tasks, adding them to the DispatchGroup
        blockerGroup.enter()
        dataTask.resume()
        
        if let blockingTask = blockingTask {
            blockerGroup.enter()
            DispatchQueue.global().async(execute: blockingTask)
        }
        func cancelBlockerGroup() {
            blockingTask?.cancel()
            dataTask.cancel()
            blockerGroup.notify(queue: .global()) {
                scenarioHandler(nil)
            }
        }
        
        // Report process load
        func currentWallTime() -> TimeInterval {
            var timeval: timeval = timeval()
            // Should never error as parameters are valid
            gettimeofday(&timeval, nil)
            
            return TimeInterval(timeval.tv_sec) + TimeInterval(timeval.tv_usec) / 1_000_000.0
        }
        func currentCPUTime() -> TimeInterval {
            var rusage: rusage = rusage()
            // Should never error as parameters are valid
            getrusage(rusageSelf, &rusage)
            let utime = rusage.ru_utime
            let stime = rusage.ru_stime
            let secs = utime.tv_sec + stime.tv_sec
            let usecs = utime.tv_usec + stime.tv_usec
            
            return TimeInterval(secs) + TimeInterval(usecs) / 1_000_000.0
        }
        func reportProcessLoad(startWallTime: TimeInterval, startCPUTime: TimeInterval) {
            let endWallTime: TimeInterval = currentWallTime()
            let endCPUTime: TimeInterval = currentCPUTime()
            let totalUsageOfCPU: Double = (endCPUTime - startCPUTime) / (endWallTime - startWallTime)
            
            // Build "reporter" URL
            var reporterURLComps = urlComps
            reporterURLComps.queryItems = [URLQueryItem(name: id, value: "\(totalUsageOfCPU)")]
            
            guard
                let reporterURL: URL = reporterURLComps.url
            else {
                cancelBlockerGroup()
                return
            }
            
            urlSession
                .dataTask(with: reporterURL) { data, response, error in
                    guard
                        error == nil,
                        let response: HTTPURLResponse = response as? HTTPURLResponse,
                        (200..<400) ~= response.statusCode
                    else {
                        cancelBlockerGroup()
                        return
                    }
                    
                    if 300..<400 ~= response.statusCode {
                        DispatchQueue.global().asyncAfter(deadline: .now() + 1.0) {
                            reportProcessLoad(startWallTime: endWallTime, startCPUTime: endCPUTime)
                        }
                        return
                    }
                    
                    guard
                        let data: Data = data,
                        let text: String = String(data: data, encoding: .utf8)
                    else {
                        cancelBlockerGroup()
                        return
                    }
                    
                    blockerGroup.notify(queue: .global()) {
                        scenarioHandler(text)
                    }
                }
                .resume()
        }
        reportProcessLoad(startWallTime: currentWallTime(), startCPUTime: currentCPUTime())
    }
    
    func scenario11(scenarioHandler: @escaping @Sendable (String?) -> Void) {
        let url: URL = baseURL.appendingPathComponent("11")
        let urlSession: URLSession = URLSession(configuration: .ephemeral)
        let outerRequestsGroup: DispatchGroup = DispatchGroup()
        let innerRequestsGroup: DispatchGroup = DispatchGroup()
        let expectedResponsesGroup: DispatchGroup = DispatchGroup()
        var result: String? = nil
        let resultLock: NSLock = NSLock()
        expectedResponsesGroup.enter() // Expecting one response
        
        // Set up HTTP requests without executing
        let innerDataTasks: [URLSessionDataTask] = (1...2)
            .map { _ in
                urlSession.bodyTextTask(with: url) { bodyText in
                    if case let .success(text) = bodyText {
                        resultLock.lock()
                        defer { resultLock.unlock() }
                        
                        if result == nil {
                            result = text
                            expectedResponsesGroup.leave()
                        }
                    }
                    innerRequestsGroup.leave()
                }
            }
        let outerDataTask: URLSessionDataTask = urlSession.bodyTextTask(with: url) { bodyText in
            if case let .success(text) = bodyText {
                resultLock.lock()
                defer { resultLock.unlock() }
                
                if result == nil {
                    result = text
                    expectedResponsesGroup.leave()
                }
            }
            outerRequestsGroup.leave()
        }
        
        // Executing requests, adding them to the DispatchGroup
        outerRequestsGroup.enter()
        for dataTask in innerDataTasks {
            innerRequestsGroup.enter()
            dataTask.resume()
        }
        innerRequestsGroup.notify(queue: .global()) {
            outerRequestsGroup.leave()
        }
        outerRequestsGroup.enter()
        outerDataTask.resume()
        
        // Got what we wanted, cancel remaining requests
        expectedResponsesGroup.notify(queue: .global()) {
            for dataTask in innerDataTasks {
                dataTask.cancel()
            }
            outerDataTask.cancel()
        }
        
        // Send result
        outerRequestsGroup.notify(queue: .global()) {
            scenarioHandler(result)
        }
    }
    
    func scenario12(scenarioHandler: @escaping @Sendable (String?) -> Void) {
        let url: URL = baseURL.appendingPathComponent("12")
        let urlSession: URLSession = URLSession(configuration: .ephemeral)
        let id: String = UUID().uuidString
        let allRacersGroup: DispatchGroup = DispatchGroup()
        let stateLock: NSLock = NSLock()
        
        guard
            let urlComps: URLComponents = URLComponents(
                url: url, resolvingAgainstBaseURL: false
            )
        else {
            scenarioHandler(nil)
            return
        }
        
        // Build URLs
        var attemptURLComps = urlComps
        attemptURLComps.queryItems = [URLQueryItem(name: "attempt", value: id)]
        var releaseURLComps = urlComps
        releaseURLComps.queryItems = [URLQueryItem(name: "release", value: id)]
        var plainURLComps = urlComps
        plainURLComps.queryItems = [URLQueryItem(name: id, value: nil)]
        var afterURLComps = urlComps
        afterURLComps.queryItems = [URLQueryItem(name: "after", value: id)]
        
        guard
            let attemptURL: URL = attemptURLComps.url,
            let releaseURL: URL = releaseURLComps.url,
            let plainURL: URL = plainURLComps.url,
            let afterURL: URL = afterURLComps.url
        else {
            scenarioHandler(nil)
            return
        }
        
        // Racer 1 (retrying request) state, guarded by stateLock
        var retryingCancelled: Bool = false
        var retryingStopped: Bool = false
        var attemptDataTask: URLSessionDataTask? = nil
        var retryWorkItem: DispatchWorkItem? = nil
        
        // Racer 2 (plain request), set up below
        var plainDataTask: URLSessionDataTask? = nil
        
        // Stops racer 1 (once). Its cleanup is the release request, and
        // racer 1 hasn't stopped until the release response arrives
        func stopRetrying() {
            stateLock.lock()
            if retryingStopped {
                stateLock.unlock()
                return
            }
            retryingStopped = true
            stateLock.unlock()
            
            urlSession.dataTask(with: releaseURL) { _, _, _ in
                allRacersGroup.leave()
            }.resume()
        }
        
        // Cancels racer 1: cancels the pending retry or the request in progress, then cleans up
        func cancelRetrying() {
            stateLock.lock()
            retryingCancelled = true
            let dataTask = attemptDataTask
            let workItem = retryWorkItem
            stateLock.unlock()
            
            workItem?.cancel()
            dataTask?.cancel()
            stopRetrying()
        }
        
        // Makes an attempt, waiting for Retry-After and trying again on a 503
        func attempt() {
            stateLock.lock()
            if retryingCancelled {
                stateLock.unlock()
                stopRetrying()
                return
            }
            let dataTask: URLSessionDataTask = urlSession.dataTask(with: attemptURL) { _, response, error in
                guard
                    error == nil,
                    let response: HTTPURLResponse = response as? HTTPURLResponse
                else {
                    // Cancelled or failed
                    stopRetrying()
                    return
                }
                
                if response.statusCode == 200 {
                    // Racer 1 won, cancel racer 2
                    stateLock.lock()
                    let plain = plainDataTask
                    stateLock.unlock()
                    plain?.cancel()
                    stopRetrying()
                    return
                }
                
                guard
                    response.statusCode == 503,
                    let retryAfter: String = response.value(forHTTPHeaderField: "Retry-After"),
                    let retryAfterSecs: Int = Int(retryAfter)
                else {
                    stopRetrying()
                    return
                }
                
                // Wait for the retry delay, then try again, unless cancelled
                let workItem: DispatchWorkItem = DispatchWorkItem {
                    attempt()
                }
                stateLock.lock()
                if retryingCancelled {
                    stateLock.unlock()
                    stopRetrying()
                    return
                }
                attemptDataTask = nil
                retryWorkItem = workItem
                stateLock.unlock()
                DispatchQueue.global().asyncAfter(
                    deadline: .now() + .seconds(retryAfterSecs), execute: workItem
                )
            }
            attemptDataTask = dataTask
            retryWorkItem = nil
            stateLock.unlock()
            dataTask.resume()
        }
        
        stateLock.lock()
        plainDataTask = urlSession.dataTask(with: plainURL) { _, response, error in
            if
                error == nil,
                let response: HTTPURLResponse = response as? HTTPURLResponse,
                response.statusCode == 200
            {
                // Racer 2 won ("winner" is not the result), cancel racer 1
                cancelRetrying()
            }
            allRacersGroup.leave()
        }
        let plain = plainDataTask
        stateLock.unlock()
        
        // Executing racers, adding them to the DispatchGroup
        allRacersGroup.enter()
        attempt()
        allRacersGroup.enter()
        plain?.resume()
        
        // Once both racers, including racer 1's cleanup, have stopped, make the "after" request
        allRacersGroup.notify(queue: .global()) {
            urlSession.dataTask(with: afterURL) { data, _, error in
                guard
                    error == nil,
                    let data: Data = data,
                    let text: String = String(data: data, encoding: .utf8)
                else {
                    scenarioHandler(nil)
                    return
                }
                scenarioHandler(text)
            }.resume()
        }
    }
    
    func scenario13(scenarioHandler: @escaping @Sendable (String?) -> Void) {
        let url: URL = baseURL.appendingPathComponent("13")
        let urlSession: URLSession = URLSession(
            configuration: {
                let configuration: URLSessionConfiguration = .ephemeral
                configuration.httpMaximumConnectionsPerHost = 10 // Default is 6
                return configuration
            }()
        )
        let id: String = UUID().uuidString
        let allRequestsGroup: DispatchGroup = DispatchGroup()
        let permits: DispatchSemaphore = DispatchSemaphore(value: 10)
        
        guard
            let urlComps: URLComponents = URLComponents(
                url: url, resolvingAgainstBaseURL: false
            )
        else {
            scenarioHandler(nil)
            return
        }
        
        // Build URLs
        var requestURLComps = urlComps
        requestURLComps.queryItems = [URLQueryItem(name: id, value: nil)]
        var resultURLComps = urlComps
        resultURLComps.queryItems = [URLQueryItem(name: "result", value: id)]
        
        guard
            let requestURL: URL = requestURLComps.url,
            let resultURL: URL = resultURLComps.url
        else {
            scenarioHandler(nil)
            return
        }
        
        // Start the 200 requests, waiting for a permit before each,
        // and returning the permit when its request completes
        DispatchQueue.global().async {
            for _ in 1...200 {
                permits.wait()
                allRequestsGroup.enter()
                urlSession.dataTask(with: requestURL) { _, _, _ in
                    permits.signal()
                    allRequestsGroup.leave()
                }.resume()
            }
            
            // Once all requests have completed, make the "result" request
            allRequestsGroup.notify(queue: .global()) {
                urlSession.dataTask(with: resultURL) { data, _, error in
                    guard
                        error == nil,
                        let data: Data = data,
                        let text: String = String(data: data, encoding: .utf8)
                    else {
                        scenarioHandler(nil)
                        return
                    }
                    scenarioHandler(text)
                }.resume()
            }
        }
    }
    
    func scenario14(scenarioHandler: @escaping @Sendable (String?) -> Void) {
        let url: URL = baseURL.appendingPathComponent("14")
        let urlSession: URLSession = URLSession(
            configuration: {
                let configuration: URLSessionConfiguration = .ephemeral
                configuration.httpMaximumConnectionsPerHost = 10 // Default is 6
                return configuration
            }()
        )
        let id: String = UUID().uuidString
        let allItemsGroup: DispatchGroup = DispatchGroup()
        // Serial queue guarding the window state
        let windowQueue: DispatchQueue = DispatchQueue(label: "scenario14.window")
        var pendingItems: [Int] = Array(0..<100)
        var openRequests: Int = 0
        
        guard
            let urlComps: URLComponents = URLComponents(
                url: url, resolvingAgainstBaseURL: false
            )
        else {
            scenarioHandler(nil)
            return
        }
        
        // Build "result" URL
        var resultURLComps = urlComps
        resultURLComps.queryItems = [URLQueryItem(name: "result", value: id)]
        
        guard
            let resultURL: URL = resultURLComps.url
        else {
            scenarioHandler(nil)
            return
        }
        
        // Requests an item with a 1 second timeout. The timeout cancels the request, which closes
        // its connection, and the item only leaves the window once its request has completed
        // Must be called on windowQueue
        func request(item: Int) {
            var itemURLComps = urlComps
            itemURLComps.queryItems = [URLQueryItem(name: id, value: "\(item)")]
            guard
                let itemURL: URL = itemURLComps.url
            else {
                allItemsGroup.leave()
                return
            }
            
            openRequests += 1
            var timeoutWorkItem: DispatchWorkItem? = nil
            let dataTask: URLSessionDataTask = urlSession.dataTask(with: itemURL) { _, response, error in
                timeoutWorkItem?.cancel()
                let succeeded: Bool = error == nil && (response as? HTTPURLResponse)?.statusCode == 200
                windowQueue.async {
                    openRequests -= 1
                    if succeeded {
                        allItemsGroup.leave()
                    } else {
                        // Timed out (cancelled) or failed, request the item again
                        pendingItems.append(item)
                    }
                    startRequests()
                }
            }
            let workItem: DispatchWorkItem = DispatchWorkItem {
                dataTask.cancel()
            }
            timeoutWorkItem = workItem
            dataTask.resume()
            DispatchQueue.global().asyncAfter(deadline: .now() + 1.0, execute: workItem)
        }
        
        // Fills the window up to 10 open requests
        // Must be called on windowQueue
        func startRequests() {
            while openRequests < 10 && !pendingItems.isEmpty {
                request(item: pendingItems.removeFirst())
            }
        }
        
        // Executing requests, adding each item to the DispatchGroup
        for _ in pendingItems {
            allItemsGroup.enter()
        }
        windowQueue.async {
            startRequests()
        }
        
        // Once every item has a 200 response, make the "result" request
        allItemsGroup.notify(queue: .global()) {
            urlSession.dataTask(with: resultURL) { data, _, error in
                guard
                    error == nil,
                    let data: Data = data,
                    let text: String = String(data: data, encoding: .utf8)
                else {
                    scenarioHandler(nil)
                    return
                }
                scenarioHandler(text)
            }.resume()
        }
    }
    
    func scenario15(scenarioHandler: @escaping @Sendable (String?) -> Void) {
        let url: URL = baseURL.appendingPathComponent("15")
        let urlSession: URLSession = URLSession(configuration: .ephemeral)
        let id: String = UUID().uuidString
        let allRequestsGroup: DispatchGroup = DispatchGroup()
        
        guard
            let urlComps: URLComponents = URLComponents(
                url: url, resolvingAgainstBaseURL: false
            )
        else {
            scenarioHandler(nil)
            return
        }
        
        // Build URLs
        var requestURLComps = urlComps
        requestURLComps.queryItems = [URLQueryItem(name: id, value: nil)]
        var resultURLComps = urlComps
        resultURLComps.queryItems = [URLQueryItem(name: "result", value: id)]
        
        guard
            let requestURL: URL = requestURLComps.url,
            let resultURL: URL = resultURLComps.url
        else {
            scenarioHandler(nil)
            return
        }
        
        // Set up HTTP requests without executing, the first failure cancels all of them
        var dataTasks: [URLSessionDataTask] = []
        let dataTasksLock: NSLock = NSLock()
        dataTasksLock.lock()
        dataTasks = (1...5)
            .map { _ in
                urlSession.dataTask(with: requestURL) { _, response, error in
                    let succeeded: Bool = error == nil && (response as? HTTPURLResponse)?.statusCode == 200
                    if !succeeded {
                        dataTasksLock.lock()
                        let tasks = dataTasks
                        dataTasksLock.unlock()
                        for dataTask in tasks {
                            dataTask.cancel()
                        }
                    }
                    allRequestsGroup.leave()
                }
            }
        let tasks = dataTasks
        dataTasksLock.unlock()
        
        // Executing requests, adding them to the DispatchGroup
        for dataTask in tasks {
            allRequestsGroup.enter()
            dataTask.resume()
        }
        
        // Once all requests have stopped, make the "result" request
        allRequestsGroup.notify(queue: .global()) {
            urlSession.dataTask(with: resultURL) { data, _, error in
                guard
                    error == nil,
                    let data: Data = data,
                    let text: String = String(data: data, encoding: .utf8)
                else {
                    scenarioHandler(nil)
                    return
                }
                scenarioHandler(text)
            }.resume()
        }
    }
    
    // Runs scenarios one by one, blocking until they are all complete
    public func scenarios(scenariosHandler: @escaping @Sendable ([String?]) -> Void) {
        let scenarios = [
            (1, scenario1),
            (2, scenario2),
            (3, scenario3),
            (4, scenario4),
            (5, scenario5),
            (6, scenario6),
            (7, scenario7),
            (8, scenario8),
            (9, scenario9),
            (10, scenario10),
            (11, scenario11),
            (12, scenario12),
            (13, scenario13),
            (14, scenario14),
            (15, scenario15),
        ]
        let completions: DispatchSemaphore = DispatchSemaphore(value: 0)
        func sortResultsAndNotify(results: [(Int, String?)]) {
            scenariosHandler(results.sorted { $0.0 < $1.0 }.map { $0.1 })
            completions.signal()
        }
        scenarios.reversed().reduce(sortResultsAndNotify) { nextScenarios, currentScenario in
            { resultsAccum in
                let (scenarioNumber, scenario) = currentScenario
                scenario { result in
                    nextScenarios(resultsAccum + [(scenarioNumber, result)])
                }
            }
        }([])
        completions.wait()
    }
    
    // Runs one scenario, blocking until it is complete
    public func scenario(_ number: Int, scenarioHandler: @escaping @Sendable (String?) -> Void) -> Bool {
        let scenarios = [
            scenario1, scenario2, scenario3, scenario4, scenario5, scenario6,
            scenario7, scenario8, scenario9, scenario10, scenario11, scenario12,
            scenario13, scenario14, scenario15,
        ]
        guard scenarios.indices.contains(number - 1) else { return false }
        
        let completion: DispatchSemaphore = DispatchSemaphore(value: 0)
        let scenario = scenarios[number - 1]
        scenario { result in
            scenarioHandler(result)
            completion.signal()
        }
        completion.wait()
        return true
    }
    
    public static func main() {
        let args = CommandLine.arguments.dropFirst()
        
        // With arguments <scenario number> <base url>, runs one scenario and prints its result
        if !args.isEmpty {
            guard
                args.count == 2,
                let number = Int(args[args.startIndex]),
                let baseURL = URL(string: args[args.startIndex + 1])
            else {
                FileHandle.standardError.write("Usage: easyracer [<scenario 1-15> <base url>]\n".data(using: .utf8)!)
                exit(2)
            }
            
            var output: String? = nil
            let validScenario = EasyRacer(baseURL: baseURL).scenario(number) { result in
                output = result
            }
            guard validScenario else {
                FileHandle.standardError.write("Unknown scenario: \(number)\n".data(using: .utf8)!)
                exit(2)
            }
            guard let result = output else {
                FileHandle.standardError.write("Scenario \(number) failed\n".data(using: .utf8)!)
                exit(1)
            }
            print(result)
            fflush(stdout)
            // Exit even if leftover tasks or sockets remain
            exit(0)
        }
        
        guard
            let baseURL = URL(string: "http://localhost:8080")
        else { return }
        
        EasyRacer(baseURL: baseURL).scenarios { results in
            for (idx, result) in results.enumerated() {
                print("Scenario \(idx + 1): \(result ?? "error")")
            }
        }
    }
}
