#!/usr/bin/env bash
# Builds the Rust SDK and its conformance client (the `conformance` example) once.
# Run from the rust/ directory: bash conformance/build.sh
set -euo pipefail
cd "$(dirname "$0")/.."
cargo build --example conformance
