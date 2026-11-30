#!/usr/bin/env bash
# Builds the Java SDK and its conformance client once, before the conformance runner starts
# (the runner's proxy blocks package registries, so client.sh must not need Maven or a network).
# Output: target/classes (SDK), conformance/target/lib (runtime dependencies) and
# conformance/target/classes (client).
set -euo pipefail
cd "$(dirname "$0")/.."

mvn -q -B -DskipTests package dependency:copy-dependencies \
    -DincludeScope=runtime -DoutputDirectory=conformance/target/lib

sep=":"
case "$(uname -s)" in MINGW* | MSYS* | CYGWIN*) sep=";" ;; esac

rm -rf conformance/target/classes
mkdir -p conformance/target/classes
javac -d conformance/target/classes -cp "target/classes${sep}conformance/target/lib/*" \
    conformance/src/com/github/copilot/conformance/ConformanceClient.java
