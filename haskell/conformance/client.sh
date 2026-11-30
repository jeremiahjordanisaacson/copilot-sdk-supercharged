#!/usr/bin/env bash
# Starts the prebuilt Haskell conformance client (build it first with
# conformance/build.sh). The runner calls this with cwd = haskell/.
set -euo pipefail

exec "$(dirname "$0")/bin/copilot-conformance"
