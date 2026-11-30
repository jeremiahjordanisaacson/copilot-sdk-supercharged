# Haskell conformance client

`Conformance.hs` runs the scenarios of the shared protocol conformance suite
([`test/conformance/README.md`](../../test/conformance/README.md)) with the
Haskell SDK's public API: the custom tool `encrypt_string`, a permission handler
(approve once, or reject), tool progress through `reportToolProgress`, and an
ask_user handler. It prints one `CONFORMANCE_RESULT` line for the runner.

It is a small separate package (`copilot-conformance.cabal`, with a
`cabal.project` that also builds the SDK from `..`), so the published SDK package
does not change.

Build it once (from `haskell/`; extra arguments go to cabal, for example
`--offline`), then run the suite against the real CLI:

```bash
cd haskell
bash conformance/build.sh            # copies the binary to conformance/bin/
export COPILOT_CLI_PATH="$PWD/../nodejs/node_modules/.bin/copilot"
node ../test/conformance/run.mjs --scenario all -- bash conformance/client.sh
```

On Windows (PowerShell), with Git Bash installed:

```powershell
cd haskell
bash conformance/build.sh
$env:COPILOT_CLI_PATH = "$PWD\..\nodejs\node_modules\@github\copilot-win32-x64\copilot.exe"
node ..\test\conformance\run.mjs --scenario all -- bash conformance/client.sh
```

`client.sh` only starts the prebuilt `conformance/bin/copilot-conformance`. The
client reads `CONFORMANCE_SCENARIO`, `CONFORMANCE_WORK_DIR` (the session working
directory and the CLI's working directory), and `CONFORMANCE_TIMEOUT_SECONDS`;
the SDK spawns the CLI from `COPILOT_CLI_PATH` with the inherited environment.
