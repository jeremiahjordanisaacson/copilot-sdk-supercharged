#!/usr/bin/env bash
# Builds the Crystal conformance client once; CI runs this before the runner.
set -euo pipefail
cd "$(dirname "$0")/.."
mkdir -p conformance/bin
crystal build conformance/client.cr -o conformance/bin/client
