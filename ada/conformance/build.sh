#!/usr/bin/env bash
# Builds the Ada SDK conformance client once (needs GNAT's gnatmake on PATH).
# CI runs it before test/conformance/run.mjs; client.sh only starts the binary.
set -euo pipefail
cd "$(dirname "$0")"
mkdir -p obj
gnatmake -q conformance_client.adb -I../src -aI../src -D obj -o obj/conformance_client
