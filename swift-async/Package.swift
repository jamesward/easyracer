// swift-tools-version: 6.0
// The swift-tools-version declares the minimum version of Swift required to build this package.

import PackageDescription

let package = Package(
    name: "EasyRacer",
    platforms: [
        .macOS(.v15) // TaskExecutor
    ],
    products: [
        .executable(name: "easyracer", targets: ["EasyRacer"])
    ],
    targets: [
        .executableTarget(name: "EasyRacer")
    ]
)
