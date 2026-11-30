/*---------------------------------------------------------------------------------------------
 *  Copyright (c) Microsoft Corporation. All rights reserved.
 *--------------------------------------------------------------------------------------------*/

// Real-CLI conformance client for the Kotlin SDK (see conformance/README.md).

plugins {
    kotlin("jvm") version "1.9.22"
    application
}

repositories {
    mavenCentral()
}

dependencies {
    // Resolved to the SDK in the parent directory by settings.gradle.kts.
    implementation("io.github.jeremiahjordanisaacson:copilot-sdk-supercharged-kotlin")
    implementation("org.jetbrains.kotlinx:kotlinx-coroutines-core:1.7.3")
    implementation("org.jetbrains.kotlinx:kotlinx-serialization-json:1.6.2")
}

kotlin {
    jvmToolchain(17)
}

application {
    mainClass.set("com.github.copilot.conformance.ConformanceClientKt")
}
