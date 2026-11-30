# Nim conformance client

`client.nim` is the Nim SDK's client for the shared protocol conformance suite
(`test/conformance/README.md`). It uses only the public `copilot_sdk` API and implements the
`tools`, `permission-reject`, `tool-progress`, and `ask-user` scenarios against the real
Copilot CLI, with the replaying proxy standing in for the model.

## Run it

From the `nim/` directory, build once, then run the runner (it needs `test/harness`
dependencies, `npm install --ignore-scripts` in `test/harness`):

```bash
bash conformance/build.sh            # nim c ... -o:conformance/build/client
export COPILOT_CLI_PATH=/path/to/copilot
node ../test/conformance/run.mjs --scenario all -- bash conformance/client.sh
```

On Windows (PowerShell), with Git for Windows installed and `nim` (plus a C compiler) on
`PATH`:

```powershell
cd nim
nim c --hints:off --path:src -o:conformance/build/client conformance/client.nim
$env:COPILOT_CLI_PATH = "$PWD\..\nodejs\node_modules\@github\copilot-win32-x64\copilot.exe"
node ..\test\conformance\run.mjs --scenario all -- bash conformance/client.sh
```

`client.sh` only starts the prebuilt binary in `conformance/build/` (ignored by git). The client
spawns the CLI named by `COPILOT_CLI_PATH` (used when `cliPath` is not set) and prints one
`CONFORMANCE_RESULT` line; progress notes go to stderr. On Copilot CLI 1.0.113,
`tool-progress` reports SKIP because that runtime does not implement
`session.tools.reportProgress`; the other scenarios must PASS.
