# Objective-C conformance client

`main.m` is the Objective-C SDK's client for the shared protocol conformance suite
([test/conformance/README.md](../../test/conformance/README.md)). It uses only the public SDK
API (`CPCopilotClient`, `CPSessionConfig.onPermissionRequest`, `userInputHandler`,
`CPDefineTool`, `-[CPToolInvocation reportProgress:completion:]`) and implements the `tools`,
`permission-reject`, `tool-progress`, and `ask-user` scenarios against the real Copilot CLI,
with the replaying proxy standing in for the model.

## Run it

On macOS with the Xcode command line tools, build once (no network access is needed), then run
the runner from the `objc/` directory. The runner needs the `test/harness` dependencies
(`npm install --ignore-scripts` in `test/harness`):

```bash
bash conformance/build.sh
export COPILOT_CLI_PATH="$PWD/../nodejs/node_modules/.bin/copilot"
node ../test/conformance/run.mjs --scenario all -- bash conformance/client.sh
```

`build.sh` compiles the SDK sources (`src/*.m`) and `main.m` with ARC into
`conformance/.build/conformance-client`. `client.sh` only starts that binary, which spawns the
CLI named by `COPILOT_CLI_PATH` over stdio with the inherited environment and prints one
`CONFORMANCE_RESULT` line.

With Copilot CLI 1.0.113, `tool-progress` reports SKIP because that runtime does not implement
`session.tools.reportProgress`; every other scenario must PASS.
