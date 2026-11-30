// swift-tools-version:5.7
// The swift-tools-version declares the minimum version of Swift required to build this package.

import PackageDescription

let package = Package(
    name: "EasyRacer",
    platforms: [
        .macOS(.v10_14)
    ],
    products: [
        .executable(name: "easyracer", targets: ["EasyRacer"])
    ],
    targets: [
        .executableTarget(
            name: "EasyRacer",
            dependencies: [])
    ]
)
