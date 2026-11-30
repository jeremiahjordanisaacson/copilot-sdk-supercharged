# Visual Basic conformance client

`Program.vb` runs one scenario of the shared protocol conformance suite
([`test/conformance/README.md`](../../test/conformance/README.md)) against the real Copilot CLI,
using only the SDK's public API, and prints one `CONFORMANCE_RESULT` line. It doubles as a small
example of custom tools (`DefineTool.InvocationHandler`), tool progress
(`invocation.ReportProgressAsync`), permission handling (`OnPermissionRequest` with
`PermissionDecisionKind`), ask_user (`OnUserInputRequest`) and session events.

Build it once (this also builds the SDK), then run the suite from `visualbasic/`:

```bash
cd visualbasic
bash conformance/build.sh
export COPILOT_CLI_PATH="$PWD/../nodejs/node_modules/.bin/copilot"
node ../test/conformance/run.mjs --scenario all -- bash conformance/client.sh
```

On Windows (PowerShell; the runner uses Git Bash for `bash`):

```powershell
cd visualbasic
& "C:\Program Files\Git\bin\bash.exe" conformance/build.sh
$env:COPILOT_CLI_PATH = "$PWD\..\nodejs\node_modules\@github\copilot-win32-x64\copilot.exe"
node ..\test\conformance\run.mjs --scenario all -- bash conformance/client.sh
```

`client.sh` only starts the prebuilt `conformance/bin/conformance-client.dll` (no build, no network
access), because the runner's proxy blocks package registries. The client spawns the CLI at
`COPILOT_CLI_PATH` over stdio with the inherited environment and uses `CONFORMANCE_WORK_DIR` as the
CLI's working directory. With CLI 1.0.113 the `tool-progress` scenario reports SKIP (the runtime
lacks `session.tools.reportProgress`); the other scenarios must PASS.

The unit tests are in `tests/` (`dotnet test tests/CopilotSDK.Supercharged.VB.Tests.vbproj`); a plain
`dotnet test` in `visualbasic/` picks the library project and runs no tests.
