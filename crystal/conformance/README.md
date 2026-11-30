# Crystal SDK conformance client

`client.cr` runs the shared protocol conformance scenarios (`tools`, `permission-reject`,
`tool-progress`, `ask-user`) from [`test/conformance/README.md`](../../test/conformance/README.md)
against the real Copilot CLI through the replaying proxy. It uses only the SDK's public API:
a `ToolDefinition` with a `handler`, `on_permission_request`,
`ToolInvocation#report_progress` and `on_user_input_request`.

Build it once (the runner's proxy blocks package downloads), then run the runner from
`crystal/`:

```bash
cd test/harness && npm install --ignore-scripts && cd -   # once
cd crystal
bash conformance/build.sh                                 # crystal build conformance/client.cr -o conformance/bin/client
export COPILOT_CLI_PATH="$PWD/../nodejs/node_modules/.bin/copilot"
node ../test/conformance/run.mjs --scenario all -- bash conformance/client.sh
```

On Windows (PowerShell), build with `crystal build conformance/client.cr -o conformance/bin/client`
from a shell where the Crystal toolchain works (the MSVC build needs the Visual Studio
`vcvars64.bat` environment), set `$env:COPILOT_CLI_PATH` to
`nodejs\node_modules\@github\copilot-win32-x64\copilot.exe` and run
`node ..\test\conformance\run.mjs --scenario all -- bash conformance/client.sh`; the runner
starts `bash` with Git Bash.

The client spawns the CLI from `COPILOT_CLI_PATH` (the SDK reads it when `cli_path` is not
set), uses `CONFORMANCE_WORK_DIR` as the session working directory, prints one
`CONFORMANCE_RESULT` line and exits with code 0. On Copilot CLI 1.0.113 `tool-progress` reports
SKIP because that runtime lacks `session.tools.reportProgress`.
