#!/usr/bin/env bash
# Starts the prebuilt Objective-C protocol conformance client (build it first with
# conformance/build.sh). The runner (test/conformance/run.mjs) provides the environment.
set -euo pipefail
here="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
exec "$here/.build/conformance-client"
