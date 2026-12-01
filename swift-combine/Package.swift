// swift-tools-version: 6.0
// The swift-tools-version declares the minimum version of Swift required to build this package.

import PackageDescription

let package = Package(
    name: "EasyRacer",
    platforms: [
        .macOS(.v15)
    ],
    dependencies: [
        .package(url: "https://github.com/alexsteinerde/docker-client-swift.git", from: "0.1.2"),
    ],
    targets: [
        .executableTarget(
            name: "EasyRacer"),
        .testTarget(
            name: "EasyRacerTests",
            dependencies: [
                "EasyRacer",
                .product(name: "DockerClientSwift", package: "docker-client-swift"),
            ],
            // DockerClientSwift's types (PortBinding) aren't Sendable, which Swift 6 mode rejects in the test's set-up.
            swiftSettings: [.swiftLanguageMode(.v5)]),
    ]
)
