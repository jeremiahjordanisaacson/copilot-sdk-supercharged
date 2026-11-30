# Dart SDK conformance client

`client.dart` runs one scenario of the shared real-CLI conformance suite
(`test/conformance/README.md`) with the Dart SDK's public API: a custom tool
(`encrypt_string`) with a permission handler, a rejecting permission handler,
tool progress (`invocation.reportProgress`) and a user input handler. It prints
one `CONFORMANCE_RESULT <json>` line.

The runner starts the replaying proxy and runs the client against the real
Copilot CLI (spawned over stdio from `COPILOT_CLI_PATH`), with the session
working directory set to `CONFORMANCE_WORK_DIR`.

## Run it

From `dart/`, with the Dart SDK on the PATH, `test/harness` dependencies
installed (`cd test/harness && npm install`) and Git Bash on Windows:

```bash
bash conformance/build.sh   # dart pub get + dart compile exe (once)
COPILOT_CLI_PATH=/path/to/copilot node ../test/conformance/run.mjs --scenario all -- bash conformance/client.sh
```

On Windows PowerShell:

```powershell
bash conformance/build.sh
$env:COPILOT_CLI_PATH = "<repo>\nodejs\node_modules\@github\copilot-win32-x64\copilot.exe"
node ..\test\conformance\run.mjs --scenario all -- bash conformance/client.sh
```

`build.sh` compiles the client to `conformance/build/conformance_client`
(`.exe` on Windows, ignored by git); `client.sh` only starts that executable.
With Copilot CLI 1.0.113 the `tool-progress` scenario reports SKIP because the
runtime does not implement `session.tools.reportProgress` yet; every other
scenario must PASS.
