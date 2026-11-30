# Groovy SDK conformance client

`src/main/groovy/conformance/ConformanceClient.groovy` implements the protocol 4 conformance
scenarios of [`test/conformance/README.md`](../../test/conformance/README.md) (`tools`,
`permission-reject`, `tool-progress`, `ask-user`) with the SDK's public API only: a custom tool
answered through `external_tool.requested`, permission decisions (`approve-once`, `reject`),
best-effort tool progress through `ToolInvocation.reportProgress`, and an ask_user answer. The
shared runner plays each scenario against the real Copilot CLI through the replaying proxy and
judges the client's `CONFORMANCE_RESULT` line.

## Files

| File | Purpose |
| --- | --- |
| `src/main/groovy/conformance/ConformanceClient.groovy` | the client (`conformance.ConformanceClient`) |
| `settings.gradle`, `build.gradle` | a small Gradle build that builds the SDK from this checkout (`includeBuild('..')`) and the client |
| `build.sh` | `gradle installDist` into `conformance/build/install/groovy-conformance` |
| `client.sh` | starts the prebuilt client with `java -cp "<install>/lib/*" conformance.ConformanceClient` |

## Run it

Needs a JDK 17+, Gradle 8 or newer, Node.js, and the harness dependencies
(`cd test/harness && npm install --ignore-scripts`). Build first: the runner's proxy blocks
package registries, so `client.sh` never downloads anything.

```bash
cd groovy
bash conformance/build.sh
export COPILOT_CLI_PATH="$PWD/../nodejs/node_modules/.bin/copilot"
node ../test/conformance/run.mjs --scenario all -- bash conformance/client.sh
```

On Windows (PowerShell), build with `gradle --no-daemon installDist` in `groovy/conformance`,
then run the runner from `groovy/`:

```powershell
$env:COPILOT_CLI_PATH = "$PWD\..\nodejs\node_modules\@github\copilot-win32-x64\copilot.exe"
node ..\test\conformance\run.mjs --scenario all -- bash conformance/client.sh
```

With CLI 1.0.113 `tool-progress` is reported as SKIP (the runtime answers
`session.tools.reportProgress` with method-not-found); every other scenario must PASS.
