# Ada SDK conformance client

`conformance_client.adb` runs the scenarios of the shared protocol
conformance suite ([test/conformance/README.md](../../test/conformance/README.md))
against the real Copilot CLI, using only the Ada SDK's public API: custom
tools with `Tool_Handlers`, protocol 4 permission decisions, tool progress
with `Report_Progress`, the ask_user handler and an event observer.

Build it once (GNAT's `gnatmake` must be on `PATH`), then let the runner start
it through `client.sh`:

```bash
cd ada
bash conformance/build.sh
export COPILOT_CLI_PATH=/path/to/copilot   # the CLI under test
node ../test/conformance/run.mjs --scenario all -- bash conformance/client.sh
```

On Windows (PowerShell, Git Bash installed):

```powershell
cd ada
& "C:\Program Files\Git\bin\bash.exe" conformance/build.sh
$env:COPILOT_CLI_PATH = "$PWD\..\nodejs\node_modules\@github\copilot-win32-x64\copilot.exe"
node ..\test\conformance\run.mjs --scenario all -- bash conformance/client.sh
```

The binary is written to `conformance/obj/` (ignored by git). `client.sh`
does not compile anything, so the runner's proxy environment (which blocks
package registries) does not matter. On CLI 1.0.113 `tool-progress` reports
SKIP because that runtime lacks `session.tools.reportProgress`; every other
scenario must PASS.
