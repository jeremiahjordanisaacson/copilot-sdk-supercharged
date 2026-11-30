#!/usr/bin/env bash
# Checks that the Lua SDK conformance client can run: lua-cjson is installed and
# the SDK and client load. Installs lua-cjson with luarocks when it is missing.
set -euo pipefail
cd "$(dirname "$0")/.."
LUA="${LUA:-lua}"
if ! "$LUA" -e 'require("cjson")' 2>/dev/null; then
    luarocks install lua-cjson
fi
LUA_PATH="./?.lua;./?/init.lua;${LUA_PATH:-;}" "$LUA" -e '
    require("copilot.client")
    assert(loadfile("conformance/client.lua"))
'
