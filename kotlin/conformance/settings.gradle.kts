/*---------------------------------------------------------------------------------------------
 *  Copyright (c) Microsoft Corporation. All rights reserved.
 *--------------------------------------------------------------------------------------------*/

rootProject.name = "kotlin-conformance"

// Build the SDK from this checkout (the parent directory) instead of a published artifact.
includeBuild("..") {
    dependencySubstitution {
        substitute(module("io.github.jeremiahjordanisaacson:copilot-sdk-supercharged-kotlin")).using(project(":"))
    }
}
