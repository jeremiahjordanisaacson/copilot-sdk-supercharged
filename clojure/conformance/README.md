# Clojure SDK conformance client

`src/conformance/client.clj` implements the protocol 4 conformance scenarios of
[`test/conformance/README.md`](../../test/conformance/README.md) (`tools`, `permission-reject`,
`tool-progress`, `ask-user`) with the SDK's public API only: a custom tool answered through
`external_tool.requested`, permission decisions (`approve-once`, `reject`), best-effort tool
progress through the invocation's `:report-progress`, and an ask_user answer. The shared runner
plays each scenario against the real Copilot CLI through the replaying proxy and judges the
client's `CONFORMANCE_RESULT` line.

## Files

| File | Purpose |
| --- | --- |
| `src/conformance/client.clj` | the client (`conformance.client/-main`) |
| `build.sh` | resolves the dependencies (`:conformance` alias in `deps.edn`), AOT-compiles the client and the SDK into `conformance/classes`, and writes `conformance/classpath.txt` |
| `client.sh` | starts the prebuilt client: `java -cp "$(cat conformance/classpath.txt)" clojure.main -m conformance.client` |

## Run it

Needs a JDK, the Clojure CLI, Node.js, and the harness dependencies
(`cd test/harness && npm install --ignore-scripts`). Build first: the runner's proxy blocks
package registries, so `client.sh` never downloads anything.

```bash
cd clojure
bash conformance/build.sh
export COPILOT_CLI_PATH="$PWD/../nodejs/node_modules/.bin/copilot"
node ../test/conformance/run.mjs --scenario all -- bash conformance/client.sh
```

On Windows the Clojure CLI is a PowerShell module, so run the two `clojure` commands of
`build.sh` from PowerShell in `clojure/` (the classpath it prints uses `;`, which Windows `java`
expects), then start the runner from PowerShell:

```powershell
$env:COPILOT_CLI_PATH = "$PWD\..\nodejs\node_modules\@github\copilot-win32-x64\copilot.exe"
node ..\test\conformance\run.mjs --scenario all -- bash conformance/client.sh
```

With CLI 1.0.113 `tool-progress` is reported as SKIP (the runtime answers
`session.tools.reportProgress` with method-not-found); every other scenario must PASS.
