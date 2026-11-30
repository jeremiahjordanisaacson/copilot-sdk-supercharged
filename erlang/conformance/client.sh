#!/usr/bin/env bash
# Runs the conformance client against the SDK built by conformance/build.sh.
# The runner starts it with cwd = erlang/ and the scenario environment
# (CONFORMANCE_SCENARIO, CONFORMANCE_WORK_DIR, COPILOT_CLI_PATH, ...).
set -euo pipefail
cd "$(dirname "$0")/.."
exec escript conformance/client.escript
