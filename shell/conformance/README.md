# Shell conformance client

`client.sh` runs the shared protocol conformance scenarios (`tools`, `permission-reject`,
`tool-progress`, `ask-user`) against the real Copilot CLI with this SDK's public API. The
scenarios, the environment, and the result format are defined in
[test/conformance/README.md](../../test/conformance/README.md).

There is nothing to build. The client needs bash 4.1+ and `jq`.

Run every scenario from the `shell/` directory (the runner needs Node.js and the
`test/harness` dependencies, installed once with `cd test/harness && npm install --ignore-scripts`):

```bash
export COPILOT_CLI_PATH=/path/to/copilot
cd shell
node ../test/conformance/run.mjs --scenario all -- bash conformance/client.sh
```

On Windows (PowerShell, Git Bash and `jq` installed; the runner starts `bash` with Git Bash):

```powershell
$env:COPILOT_CLI_PATH = "$PWD\nodejs\node_modules\@github\copilot-win32-x64\copilot.exe"
cd shell
node ..\test\conformance\run.mjs --scenario all -- bash conformance/client.sh
```

`tool-progress` reports SKIP on CLIs without `session.tools.reportProgress` (CLI 1.0.113);
every other scenario must PASS. Starting many short-lived processes is slow under Git Bash, so
each scenario takes noticeably longer on Windows than on Linux.
