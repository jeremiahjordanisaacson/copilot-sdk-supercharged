# D SDK conformance client

`client.d` is the D SDK's client for the shared real-CLI conformance runner (`test/conformance/run.mjs`, documented in `test/conformance/README.md`). It uses only the public SDK API and implements every scenario: a custom tool (`encrypt_string`), tool progress, permission approve and reject, and an ask_user answer. It prints exactly one `CONFORMANCE_RESULT <json>` line.

## Run it

From `dlang/`, with the D toolchain (DMD or LDC plus dub) and Node.js installed:

```bash
bash conformance/build.sh                     # builds the SDK and conformance/bin/copilot-sdk-conformance once
(cd ../test/harness && npm install --ignore-scripts)   # replay proxy dependencies, once
export COPILOT_CLI_PATH=/path/to/copilot      # the Copilot CLI to test
node ../test/conformance/run.mjs --scenario all -- bash conformance/client.sh
```

On Windows use Git Bash, or PowerShell with `$env:COPILOT_CLI_PATH = "...\copilot.exe"`; the runner runs `bash` through Git Bash.

- `build.sh` runs `dub build` on `conformance/dub.json`, which depends on the SDK through a path dependency.
- `client.sh` only starts the prebuilt executable; it never compiles.
- The client spawns `COPILOT_CLI_PATH` over stdio with the inherited environment, and uses `CONFORMANCE_WORK_DIR` as both the CLI process directory and the session working directory.

With Copilot CLI 1.0.113 the `tool-progress` scenario reports SKIP (that runtime has no `session.tools.reportProgress`); every other scenario must PASS.
