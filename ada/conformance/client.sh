#!/usr/bin/env bash
# Starts the prebuilt Ada SDK conformance client (build it with build.sh).
# The runner executes this with cwd = ada/ and the scenario environment.
set -euo pipefail
exec "$(dirname "$0")/obj/conformance_client" "$@"
