# Solidity SDK conformance client

`client.ts` runs one scenario of the shared real-CLI conformance suite
(`test/conformance/README.md`) with the public API of
`copilot-sdk-supercharged-solidity` (plus `defineTool` from the base
`copilot-sdk-supercharged` package): a custom tool (`encrypt_string`) with a
permission handler, a rejecting permission handler, tool progress
(`invocation.reportProgress`) and a user input handler. It prints one
`CONFORMANCE_RESULT <json>` line.

The runner starts the replaying proxy and runs the client against the real
Copilot CLI, which the SDK spawns over stdio from `COPILOT_CLI_PATH`, with the
session working directory set to `CONFORMANCE_WORK_DIR`.

## Run it

From `solidity/`, with Node.js 20 or newer, `test/harness` dependencies
installed (`cd test/harness && npm install`) and Git Bash on Windows:

```bash
bash conformance/build.sh   # builds ../nodejs, this SDK (dist/) and conformance/build/client.js
COPILOT_CLI_PATH=/path/to/copilot node ../test/conformance/run.mjs --scenario all -- bash conformance/client.sh
```

On Windows PowerShell:

```powershell
bash conformance/build.sh
$env:COPILOT_CLI_PATH = "<repo>\nodejs\node_modules\@github\copilot-win32-x64\copilot.exe"
node ..\test\conformance\run.mjs --scenario all -- bash conformance/client.sh
```

`build.sh` installs `../nodejs` dependencies only when they are missing, then
builds the Node.js SDK, installs this SDK's dependencies (no lockfile), runs
`npm run build` and compiles the client with `conformance/tsconfig.json` into
`conformance/build/` (ignored by git). `client.sh` only starts
`node conformance/build/client.js`. With Copilot CLI 1.0.113 the
`tool-progress` scenario reports SKIP because the runtime does not implement
`session.tools.reportProgress` yet; every other scenario must PASS.
