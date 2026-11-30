# R SDK conformance client

`client.R` runs the protocol conformance scenarios of
[`test/conformance`](../../test/conformance/README.md) (`tools`,
`permission-reject`, `tool-progress`, `ask-user`) against the real Copilot CLI
through the replaying proxy. It uses only the SDK's public API: a
`CopilotClient` that spawns the CLI at `COPILOT_CLI_PATH`, a session with the
`encrypt_string` tool, an `on_permission_request` handler and (for `ask-user`)
an `on_user_input_request` handler, `session$on()` for events and
`client$poll()` to wait for `session.idle`. It prints one `CONFORMANCE_RESULT`
line.

`build.sh` installs the SDK from this checkout into `conformance/.rlib` (run it
once, outside the runner: the runner's proxy blocks package downloads). The
package dependencies (`jsonlite`, `R6`, `processx`, `uuid`) must be installed.
`client.sh` starts `Rscript conformance/client.R`, which loads that library.

From the `r/` directory (Linux or macOS):

```bash
bash conformance/build.sh
export COPILOT_CLI_PATH="$PWD/../nodejs/node_modules/.bin/copilot"
node ../test/conformance/run.mjs --scenario all -- bash conformance/client.sh
```

Windows (PowerShell, Git Bash installed, R's `bin` directory on `PATH`; the
runner runs `bash` commands with Git Bash, and so should you, because `bash`
on `PATH` is often the WSL launcher):

```powershell
& "C:\Program Files\Git\bin\bash.exe" conformance/build.sh
$env:COPILOT_CLI_PATH = "$PWD\..\nodejs\node_modules\@github\copilot-win32-x64\copilot.exe"
node ..\test\conformance\run.mjs --scenario all -- bash conformance/client.sh
```

Set `R` / `RSCRIPT` to use other R binaries. `test/harness` needs its
dependencies (`npm install --ignore-scripts` there). With CLI 1.0.113
`tool-progress` reports SKIP (the CLI lacks `session.tools.reportProgress`);
every other scenario must PASS.
