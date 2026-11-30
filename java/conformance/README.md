# Java SDK conformance client

`src/com/github/copilot/conformance/ConformanceClient.java` runs the shared protocol 4 scenarios
(`tools`, `permission-reject`, `tool-progress`, `ask-user`) from
[`test/conformance/README.md`](../../test/conformance/README.md) against the real Copilot CLI. It
uses only the SDK's public API, so it doubles as a usage example: a custom tool with a handler that
reports progress, a permission handler that answers `approve-once` or `reject`, and an ask_user
handler.

## Run it

Build the SDK and the client once (Maven and a JDK 17+ on `PATH`; this step needs network access
for Maven), then let the runner start the prebuilt client for each scenario:

```bash
cd java
bash conformance/build.sh
export COPILOT_CLI_PATH="$PWD/../nodejs/node_modules/.bin/copilot"
node ../test/conformance/run.mjs --scenario all -- bash conformance/client.sh
```

On Windows (PowerShell), with Git for Windows installed:

```powershell
cd java
& "C:\Program Files\Git\bin\bash.exe" conformance/build.sh
$env:COPILOT_CLI_PATH = "$PWD\..\nodejs\node_modules\@github\copilot-win32-x64\copilot.exe"
node ..\test\conformance\run.mjs --scenario all -- bash conformance/client.sh
```

- `build.sh` runs `mvn -q -B -DskipTests package dependency:copy-dependencies` and compiles the
  client into `conformance/target/classes` (runtime jars go to `conformance/target/lib`; both are
  ignored by git).
- `client.sh` only starts `java` with that classpath. It needs no Maven or network access, because
  the runner's proxy blocks package registries.
- The client spawns the CLI from `COPILOT_CLI_PATH` over stdio (the SDK's fallback when no
  `cliPath` is set), with the inherited environment, and uses `CONFORMANCE_WORK_DIR` as both the
  CLI's and the session's working directory.

With CLI 1.0.113, `tool-progress` reports SKIP (the runtime lacks `session.tools.reportProgress`);
every other scenario must PASS.
