# Kotlin SDK conformance client

`src/main/kotlin/com/github/copilot/conformance/ConformanceClient.kt` runs the protocol 4
conformance scenarios (`tools`, `permission-reject`, `tool-progress`, `ask-user`) from
[`test/conformance/README.md`](../../test/conformance/README.md) against the real Copilot CLI. It
uses only the SDK's public API, so it is also a compact usage example: a custom tool, a
permission handler, tool progress, a user input handler and event subscriptions.

It is a separate Gradle build (`settings.gradle.kts` includes the SDK in the parent directory as
an included build), so the SDK's own `gradle test` is unaffected.

## Run it

Build once (Gradle 8 or newer and a JDK 17 toolchain; Gradle downloads the dependencies):

```bash
cd kotlin
bash conformance/build.sh
```

Then run the scenarios through the shared runner from the `kotlin/` directory. `client.sh` only
starts the prebuilt program (`conformance/build/install/kotlin-conformance`), so it needs no
network access.

```bash
export COPILOT_CLI_PATH="$PWD/../nodejs/node_modules/.bin/copilot"
node ../test/conformance/run.mjs --scenario all -- bash conformance/client.sh
```

On Windows (PowerShell, with Git for Windows installed):

```powershell
$env:COPILOT_CLI_PATH = "$PWD\..\nodejs\node_modules\@github\copilot-win32-x64\copilot.exe"
node ..\test\conformance\run.mjs --scenario all -- bash conformance/client.sh
```

The client reads `CONFORMANCE_SCENARIO`, `CONFORMANCE_WORK_DIR` and `CONFORMANCE_TIMEOUT_SECONDS`,
lets the SDK spawn the CLI at `COPILOT_CLI_PATH` over stdio with the inherited environment, and
prints one `CONFORMANCE_RESULT {...}` line. On CLI 1.0.113, `tool-progress` reports SKIP because
that runtime lacks `session.tools.reportProgress`; every other scenario must PASS.
