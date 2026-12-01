import Combine
import DockerClientSwift
import Logging
import XCTest
@testable import EasyRacer

final class EasyRacerTests: XCTestCase {
    // Set-up is async, like swift-async's test: the synchronous `wait()` versions of the Docker client calls crashed
    // the test process (signal 11) on the macOS runner.
    func testAllScenarios() async throws {
        // Set up
        var logger = Logger(label: "docker-client")
        logger.logLevel = .error
        let client = DockerClient(logger: logger)
        let image = try await client.images
            .pullImage(byName: "ghcr.io/jamesward/easyracer", tag: "latest").get()
        let container = try await client.containers
            .createContainer(image: image, portBindings: [PortBinding(containerPort: 8080)]).get()
        let portBindings = try await container.start(on: client).get()
        let randomPort = portBindings[0].hostPort
        let baseURL = URL(string: "http://localhost:\(randomPort)")!
        // Wait for scenario server to start handling HTTP requests
        while true {
            do {
                _ = try await URLSession.shared.data(from: baseURL)
                break
            } catch {
                try await Task.sleep(nanoseconds: 10_000_000) // 10ms
            }
        }

        // Test
        let results: [(Int, String?)] = await withCheckedContinuation { continuation in
            var subscription: AnyCancellable?
            subscription = EasyRacer(baseURL: baseURL).scenarios()
                .collect()
                .sink(
                    receiveCompletion: { _ in _ = subscription },
                    receiveValue: { results in continuation.resume(returning: results.sorted { $0.0 < $1.0 }) }
                )
        }
        XCTAssertEqual(results.count, 11, "Number of Scenarios")
        for (scenario, result) in results {
            XCTAssertEqual(result, "right", "Scenario \(scenario)")
        }

        // Tear down
        try? await client.containers.stop(container: container).get()
        _ = try? await client.containers.prune().get()
        try? client.syncShutdown()
    }
}
