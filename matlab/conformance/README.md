# MATLAB SDK conformance client

`conformance_client.m` runs the protocol conformance scenarios of
[`test/conformance`](../../test/conformance/README.md) (`tools`,
`permission-reject`, `tool-progress`, `ask-user`) against the real Copilot CLI
through the replaying proxy. It uses only the SDK's public API: a
`copilot.CopilotClient` that spawns the CLI at `COPILOT_CLI_PATH`, a session with
the `encrypt_string` tool, an `OnPermissionRequest` handler and (for `ask-user`)
an `OnUserInputRequest` handler, `session.on` for events and
`client.processEvents` to wait for `session.idle`. It prints one
`CONFORMANCE_RESULT` line.

`client.sh` runs it under GNU Octave (`octave-cli`; set `OCTAVE` to use another
binary). There is nothing to build.

From the `matlab/` directory (Linux or macOS):

```bash
export COPILOT_CLI_PATH="$PWD/../nodejs/node_modules/.bin/copilot"
node ../test/conformance/run.mjs --scenario all -- bash conformance/client.sh
```

Windows (PowerShell, Git Bash installed; Octave from the GNU Octave zip):

```powershell
$env:COPILOT_CLI_PATH = "$PWD\..\nodejs\node_modules\@github\copilot-win32-x64\copilot.exe"
$env:OCTAVE = "C:\path\to\octave\mingw64\bin\octave-cli.exe"
node ..\test\conformance\run.mjs --scenario all -- bash conformance/client.sh
```

`test/harness` needs its dependencies (`npm install --ignore-scripts` there).
With CLI 1.0.113 `tool-progress` reports SKIP (the CLI lacks
`session.tools.reportProgress`); every other scenario must PASS.
