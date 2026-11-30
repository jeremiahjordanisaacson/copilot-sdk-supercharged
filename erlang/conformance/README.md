# Erlang conformance client

`client.escript` implements the protocol conformance scenarios of
[`test/conformance/README.md`](../../test/conformance/README.md) with the public API of this
SDK: a custom tool (`encrypt_string`, built with `copilot_tools:define_tool/4`) with a
permission handler, tool progress (`copilot_tools:report_progress/2`), and an ask_user handler.
The shared runner plays each scenario against the real Copilot CLI through the replaying proxy
and judges the `CONFORMANCE_RESULT` line the client prints.

The client sets no `cli_path`: the SDK starts the CLI named by the `COPILOT_CLI_PATH`
environment variable, which the runner provides.

## Run it

Prerequisites: Erlang/OTP 25+ with rebar3, Node.js, and `npm install --ignore-scripts` in
`test/harness` (and in `nodejs/` for the CLI).

```bash
cd erlang
bash conformance/build.sh            # once: rebar3 compile (fetches jsx)
export COPILOT_CLI_PATH="$PWD/../nodejs/node_modules/.bin/copilot"
node ../test/conformance/run.mjs --scenario all -- bash conformance/client.sh
```

On Windows (PowerShell), the runner starts `bash` with Git Bash:

```powershell
cd erlang
& "C:\Program Files\Git\bin\bash.exe" conformance/build.sh
$env:COPILOT_CLI_PATH = "$PWD\..\nodejs\node_modules\@github\copilot-win32-x64\copilot.exe"
node ..\test\conformance\run.mjs --scenario all -- bash conformance/client.sh
```

`client.sh` does not compile the SDK: it runs `client.escript` with `escript`, adding the code
paths that `build.sh` produced under `_build/default/lib` (or `$REBAR_BASE_DIR/default/lib`
when `REBAR_BASE_DIR` is set). With Copilot CLI 1.0.113 the `tool-progress` scenario reports
SKIP (the runtime lacks `session.tools.reportProgress`); the other scenarios must pass.
