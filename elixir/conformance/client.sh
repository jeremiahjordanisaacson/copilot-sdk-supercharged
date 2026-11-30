#!/usr/bin/env bash
# Runs the conformance client against the SDK built by conformance/build.sh.
# The runner starts it with cwd = elixir/ and the scenario environment
# (CONFORMANCE_SCENARIO, CONFORMANCE_WORK_DIR, COPILOT_CLI_PATH, ...).
set -euo pipefail
cd "$(dirname "$0")/.."
lib="${MIX_BUILD_ROOT:-_build}/prod/lib"
exec elixir -pa "$lib/jason/ebin" -pa "$lib/copilot_sdk_supercharged/ebin" conformance/client.exs
