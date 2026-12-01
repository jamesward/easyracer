// swift-tools-version: 6.0
// The swift-tools-version declares the minimum version of Swift required to build this package.

import PackageDescription

let package = Package(
    name: "EasyRacer",
    platforms: [
        .macOS(.v15)
    ],
    products: [
        .executable(name: "easyracer", targets: ["EasyRacer"])
    ],
    dependencies: [
        // Combine's API on platforms without Combine (Linux); on Apple platforms, OpenCombineShim is Combine itself
        .package(url: "https://github.com/OpenCombine/OpenCombine.git", from: "0.14.0"),
    ],
    targets: [
        .executableTarget(
            name: "EasyRacer",
            dependencies: [
                .product(name: "OpenCombineShim", package: "OpenCombine"),
            ],
            // Combine's (and OpenCombine's) types aren't Sendable, which Swift 6 mode requires across its closures
            swiftSettings: [.swiftLanguageMode(.v5)]),
    ]
)
