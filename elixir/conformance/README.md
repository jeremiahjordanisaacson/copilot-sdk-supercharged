# Elixir conformance client

`client.exs` implements the protocol conformance scenarios of
[`test/conformance/README.md`](../../test/conformance/README.md) with the public API of this
SDK: a custom tool (`encrypt_string`) with a permission handler, tool progress
(`Copilot.Types.ToolInvocation.report_progress/2`), and an ask_user handler. The shared runner
plays each scenario against the real Copilot CLI through the replaying proxy and judges the
`CONFORMANCE_RESULT` line the client prints.

The client sets no `cli_path`: the SDK starts the CLI named by the `COPILOT_CLI_PATH`
environment variable, which the runner provides.

## Run it

Prerequisites: Elixir 1.15+ with Erlang/OTP, Node.js, and `npm install --ignore-scripts` in
`test/harness` (and in `nodejs/` for the CLI).

```bash
cd elixir
bash conformance/build.sh            # once: mix deps.get and MIX_ENV=prod mix compile
export COPILOT_CLI_PATH="$PWD/../nodejs/node_modules/.bin/copilot"
node ../test/conformance/run.mjs --scenario all -- bash conformance/client.sh
```

On Windows (PowerShell), the runner starts `bash` with Git Bash:

```powershell
cd elixir
& "C:\Program Files\Git\bin\bash.exe" conformance/build.sh
$env:COPILOT_CLI_PATH = "$PWD\..\nodejs\node_modules\@github\copilot-win32-x64\copilot.exe"
node ..\test\conformance\run.mjs --scenario all -- bash conformance/client.sh
```

`client.sh` does not compile anything: it runs `client.exs` with `elixir`, using the SDK and
Jason built by `build.sh` under `_build/prod` (or `$MIX_BUILD_ROOT/prod` when
`MIX_BUILD_ROOT` is set). With Copilot CLI 1.0.113 the `tool-progress` scenario reports SKIP
(the runtime lacks `session.tools.reportProgress`); the other scenarios must pass.
