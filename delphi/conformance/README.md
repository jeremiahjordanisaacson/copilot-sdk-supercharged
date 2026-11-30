# Delphi / Free Pascal SDK conformance client

`ConformanceClient.dpr` runs the scenarios of the shared protocol conformance
suite ([test/conformance/README.md](../../test/conformance/README.md)) against
the real Copilot CLI, using only the SDK's public API: a custom tool defined
with `DefineTool`, protocol 4 permission decisions (`pdApproveOnce`,
`pdReject`), tool progress with `TToolInvocation.ReportProgress`, the
user-input (ask_user) handler and a session event handler.

Build it once with Free Pascal (`fpc` on `PATH`; on Ubuntu install the `fpc`
package, which includes the `fcl-process` and `rtl-generics` units the SDK
uses), then let the runner start it through `client.sh`:

```bash
cd delphi
bash conformance/build.sh
export COPILOT_CLI_PATH=/path/to/copilot   # the CLI under test
node ../test/conformance/run.mjs --scenario all -- bash conformance/client.sh
```

On Windows (PowerShell, Git Bash installed and first on `PATH`, `fpc` on
`PATH`):

```powershell
cd delphi
& "C:\Program Files\Git\bin\bash.exe" conformance/build.sh
$env:PATH = "C:\Program Files\Git\bin;$env:PATH"
$env:COPILOT_CLI_PATH = "$PWD\..\nodejs\node_modules\@github\copilot-win32-x64\copilot.exe"
node ..\test\conformance\run.mjs --scenario all -- bash conformance/client.sh
```

The binary is written to `conformance/obj/` (ignored by git). `client.sh` does
not compile anything, so the runner's proxy environment (which blocks package
registries) does not matter. On CLI 1.0.113 `tool-progress` reports SKIP
because that runtime lacks `session.tools.reportProgress`; every other
scenario must PASS.
