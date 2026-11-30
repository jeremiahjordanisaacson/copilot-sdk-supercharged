#!/usr/bin/env bash
# Builds the Kotlin SDK (from this checkout) and its conformance client once, into
# conformance/build/install/kotlin-conformance. Needs Gradle 8 or newer and a JDK 17 toolchain;
# Gradle downloads the dependencies, so run this before the conformance runner.
set -euo pipefail
cd "$(dirname "$0")"
gradle --no-daemon --console=plain installDist
