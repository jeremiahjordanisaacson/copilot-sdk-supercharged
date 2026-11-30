# Zig SDK conformance client

`client.zig` runs the shared protocol conformance scenarios (`tools`, `permission-reject`,
`tool-progress`, `ask-user`) from [`test/conformance/README.md`](../../test/conformance/README.md)
against the real Copilot CLI through the replaying proxy. It uses only the SDK's public API:
a custom tool with a `handler`, `on_permission_request`, `ToolInvocation.reportProgress` and
`on_user_input`.

Build it once (the runner's proxy blocks package downloads), then run the runner from `zig/`:

```bash
cd test/harness && npm install --ignore-scripts && cd -   # once
cd zig
bash conformance/build.sh                                 # zig build conformance -p conformance/zig-out
export COPILOT_CLI_PATH="$PWD/../nodejs/node_modules/.bin/copilot"
node ../test/conformance/run.mjs --scenario all -- bash conformance/client.sh
```

On Windows (PowerShell), build with the same `zig build conformance -p conformance/zig-out`,
set `$env:COPILOT_CLI_PATH` to `nodejs\node_modules\@github\copilot-win32-x64\copilot.exe`
and run `node ..\test\conformance\run.mjs --scenario all -- bash conformance/client.sh`; the
runner starts `bash` with Git Bash.

The client spawns the CLI from `COPILOT_CLI_PATH` (the SDK reads it when `cli_path` is not
set) in `CONFORMANCE_WORK_DIR`, prints one `CONFORMANCE_RESULT` line and exits with code 0. On
Copilot CLI 1.0.113 `tool-progress` reports SKIP because that runtime lacks
`session.tools.reportProgress`.
