# Swift conformance client

`Sources/ConformanceClient/ConformanceClient.swift` is the Swift SDK's client for the shared
protocol conformance suite ([test/conformance/README.md](../../test/conformance/README.md)). It
uses only the public `CopilotSDK` API and implements the `tools`, `permission-reject`,
`tool-progress`, and `ask-user` scenarios against the real Copilot CLI, with the replaying proxy
standing in for the model. It doubles as an example of custom tools, protocol 4 permission
decisions, tool progress (`ToolInvocation.reportProgress`) and user input.

It is a separate SwiftPM package (`Package.swift` in this directory) that depends on the SDK
package in the parent directory, so the SDK's own `swift build` and `swift test` are unchanged.

## Run it

Build once (no network access is needed), then run the runner from the `swift/` directory. The
runner needs the `test/harness` dependencies (`npm install --ignore-scripts` in `test/harness`):

```bash
bash conformance/build.sh
export COPILOT_CLI_PATH="$PWD/../nodejs/node_modules/.bin/copilot"
node ../test/conformance/run.mjs --scenario all -- bash conformance/client.sh
```

`build.sh` runs `swift build` in this directory and records `swift build --show-bin-path` in
`.build/conformance-bin-path`; extra arguments are passed to `swift build`. `client.sh` only
starts the prebuilt `ConformanceClient` binary, which spawns the CLI named by
`COPILOT_CLI_PATH` over stdio with the inherited environment and prints one
`CONFORMANCE_RESULT` line.

On Windows (PowerShell) with the Swift toolchain and Git for Windows installed, use the native
build system and keep the Swift runtime DLLs on `PATH` (the installer's environment does):

```powershell
cd swift
& "C:\Program Files\Git\bin\bash.exe" conformance/build.sh --build-system native
$env:COPILOT_CLI_PATH = "$PWD\..\nodejs\node_modules\@github\copilot-win32-x64\copilot.exe"
node ..\test\conformance\run.mjs --scenario all -- bash conformance/client.sh
```

With Copilot CLI 1.0.113, `tool-progress` reports SKIP because that runtime does not implement
`session.tools.reportProgress`; every other scenario must PASS.
