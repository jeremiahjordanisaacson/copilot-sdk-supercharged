#!/usr/bin/env bash
# Builds the Scala SDK sources of this checkout together with the conformance client and writes
# the runtime classpath to conformance/target/classpath.txt. Needs sbt; it downloads the
# dependencies, so run this before the conformance runner.
set -euo pipefail
cd "$(dirname "$0")"
sbt -batch compile writeClasspath
