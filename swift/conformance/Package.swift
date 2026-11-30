// swift-tools-version: 5.9
// ----------------------------------------------------------------------------------------------------
//  Copyright (c) Microsoft Corporation. All rights reserved.
// ----------------------------------------------------------------------------------------------------

import PackageDescription

// The protocol conformance client (test/conformance/README.md). It uses only the public API of
// the SDK package in the parent directory, whose package identity is its directory name.
let package = Package(
    name: "CopilotSDKConformance",
    platforms: [
        .macOS(.v13)
    ],
    dependencies: [
        .package(path: "..")
    ],
    targets: [
        .executableTarget(
            name: "ConformanceClient",
            dependencies: [.product(name: "CopilotSDK", package: "swift")],
            path: "Sources/ConformanceClient"
        )
    ]
)
