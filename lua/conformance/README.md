# Lua SDK conformance client

`client.lua` runs the protocol conformance scenarios of
[`test/conformance/README.md`](../../test/conformance/README.md) (custom tool,
permission reject, tool progress, ask-user) against the real Copilot CLI, using
only the Lua SDK's public API. It doubles as a usage example for tools,
permission and user input handlers and `reportProgress`.

## Run it

From the `lua/` directory on Linux or macOS, with Lua 5.1 or newer, lua-cjson
(`luarocks install lua-cjson`) and the replay proxy's dependencies installed
(`cd ../test/harness && npm install --ignore-scripts`):

```bash
export COPILOT_CLI_PATH=/path/to/copilot        # the CLI under test
bash conformance/build.sh                       # installs lua-cjson if missing, loads the client
node ../test/conformance/run.mjs --scenario all -- bash conformance/client.sh
```

Set `LUA` to use another interpreter (for example `LUA=luajit`). The SDK spawns
the CLI through a POSIX named pipe, so the client runs on POSIX systems; the
Windows spawn path of the SDK cannot keep a bidirectional pipe open.

The runner starts the replaying CAPI proxy, sets `CONFORMANCE_SCENARIO`,
`CONFORMANCE_WORK_DIR` and `COPILOT_CLI_PATH`, and judges the single
`CONFORMANCE_RESULT <json>` line the client prints. The client starts the CLI in
`CONFORMANCE_WORK_DIR` (the `cwd` client option), uses it as the session working
directory, and lets the CLI inherit the runner's environment.
