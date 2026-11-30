# COBOL SDK conformance client

`CONFORMANCE-CLIENT.cob` (with the callback programs in `CONFORMANCE-HANDLERS.cob`) runs the
shared protocol conformance scenarios (`tools`, `permission-reject`, `tool-progress`,
`ask-user`) against the real Copilot CLI. It uses only the public SDK: the `COPILOT-CLIENT`
entries, the session engine copybooks (`COPILOT-SESSION-WS.cpy`, `COPILOT-SESSION-PROC.cpy`)
and callback programs named in the session options. The scenarios and the result format are
described in [`test/conformance/README.md`](../../test/conformance/README.md).

## Requirements

- GnuCOBOL 3.x (`cobc`) and the C compiler it uses (the SDK's pipe transport,
  `src/copilot_pipe.c`, is compiled into the program)
- Node.js and the test harness dependencies (`cd test/harness && npm install --ignore-scripts`)
- A Copilot CLI executable in `COPILOT_CLI_PATH`

## Run

Build the client once, then run the runner from the `cobol` directory:

```bash
cd cobol
bash conformance/build.sh
export COPILOT_CLI_PATH="$GITHUB_WORKSPACE/nodejs/node_modules/.bin/copilot"
node ../test/conformance/run.mjs --scenario all -- bash conformance/client.sh
```

On Windows (PowerShell, GnuCOBOL from MSYS2 or another MinGW build on `PATH`):

```powershell
cd cobol
& "C:\Program Files\Git\bin\bash.exe" conformance/build.sh
$env:COPILOT_CLI_PATH = "$PWD\..\nodejs\node_modules\@github\copilot-win32-x64\copilot.exe"
node ..\test\conformance\run.mjs --scenario all -- bash conformance/client.sh
```

`build.sh` writes `conformance/build/conformance-client`; `client.sh` only starts it (from
`CONFORMANCE_WORK_DIR`, so the CLI runs in the scenario's empty work directory). With Copilot
CLI 1.0.113 the `tool-progress` scenario reports SKIP because that runtime does not implement
`session.tools.reportProgress`; the other scenarios must pass.
