#!/usr/bin/env bash
# Starts the Lua SDK conformance client (see conformance/README.md). The runner
# sets CONFORMANCE_SCENARIO, CONFORMANCE_WORK_DIR and COPILOT_CLI_PATH. Set LUA to
# use another interpreter (default: lua).
set -euo pipefail
cd "$(dirname "$0")/.."
export LUA_PATH="./?.lua;./?/init.lua;${LUA_PATH:-;}"
exec "${LUA:-lua}" conformance/client.lua
