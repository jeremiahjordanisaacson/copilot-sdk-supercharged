# V SDK conformance client

`client.v` is the V SDK's client for the shared real-CLI conformance runner (`test/conformance/run.mjs`, documented in `test/conformance/README.md`). It uses only the public SDK API and implements every scenario: a custom tool (`encrypt_string`), tool progress, permission approve and reject, and an ask_user answer. It prints exactly one `CONFORMANCE_RESULT <json>` line.

## Run it

From `vlang/`, with a V compiler and Node.js installed:

```bash
bash conformance/build.sh                     # builds conformance/bin/copilot-sdk-conformance once
(cd ../test/harness && npm install --ignore-scripts)   # replay proxy dependencies, once
export COPILOT_CLI_PATH=/path/to/copilot      # the Copilot CLI to test
node ../test/conformance/run.mjs --scenario all -- bash conformance/client.sh
```

Set `V=/path/to/v` when the V compiler is not on `PATH`. On Windows run the commands from Git Bash, or from PowerShell with `$env:COPILOT_CLI_PATH = "...\copilot.exe"`; the runner runs `bash` through Git Bash.

- `build.sh` copies `src/` (without the tests) to `conformance/build/modules/copilot`, the module layout V resolves `import copilot` from, and compiles `client.v`.
- `client.sh` only starts the prebuilt executable; it never compiles.
- The client spawns `COPILOT_CLI_PATH` over stdio with the inherited environment. The SDK has no process working directory option, so the client changes to `CONFORMANCE_WORK_DIR` before starting the CLI and also uses it as the session working directory.

With Copilot CLI 1.0.113 the `tool-progress` scenario reports SKIP (that runtime has no `session.tools.reportProgress`); every other scenario must PASS.
