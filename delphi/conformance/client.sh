#!/usr/bin/env bash
# Starts the prebuilt Delphi SDK conformance client (build it with build.sh).
# The runner executes this with cwd = delphi/ and the scenario environment.
set -euo pipefail
exec "$(dirname "$0")/obj/ConformanceClient" "$@"
