#!/usr/bin/env bash
# Starts the prebuilt conformance client (build it first with conformance/build.sh). The runner
# executes this with cwd = visualbasic/ and passes CONFORMANCE_SCENARIO, CONFORMANCE_WORK_DIR and
# COPILOT_CLI_PATH in the environment.
set -euo pipefail
cd "$(dirname "$0")/.."
exec dotnet conformance/bin/conformance-client.dll
