# Scala SDK conformance client

`src/main/scala/conformance/ConformanceClient.scala` runs the protocol 4 conformance scenarios
(`tools`, `permission-reject`, `tool-progress`, `ask-user`) from
[`test/conformance/README.md`](../../test/conformance/README.md) against the real Copilot CLI. It
uses only the SDK's public API, so it is also a compact usage example: a custom tool, a
permission handler, tool progress, a user input handler and event subscriptions.

It is a separate sbt build (`build.sbt` compiles the SDK sources in `../src/main/scala` together
with the client), so the SDK's own `sbt test` is unaffected.

## Run it

Build once (sbt and a JDK 17 or newer; sbt downloads the dependencies). The build writes the
runtime classpath to `conformance/target/classpath.txt`:

```bash
cd scala
bash conformance/build.sh
```

Then run the scenarios through the shared runner from the `scala/` directory. `client.sh` only
starts the prebuilt program with `java`, so it needs no sbt and no network access.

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
