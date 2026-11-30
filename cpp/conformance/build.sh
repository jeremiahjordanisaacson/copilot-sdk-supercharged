#!/usr/bin/env bash
# Builds the C++ SDK and its conformance client once (CI runs this before the runner).
# Set CPP_CONFORMANCE_BUILD_DIR to build somewhere other than ./build (client.sh reads it too).
set -euo pipefail
cd "$(dirname "$0")/.."

BUILD_DIR="${CPP_CONFORMANCE_BUILD_DIR:-build}"
cmake -S . -B "$BUILD_DIR" -DCOPILOT_SDK_BUILD_CONFORMANCE=ON
cmake --build "$BUILD_DIR" --target copilot_conformance_client
