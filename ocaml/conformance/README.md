# OCaml conformance client

`conformance.ml` runs the scenarios of the shared protocol conformance suite
([`test/conformance/README.md`](../../test/conformance/README.md)) with the
OCaml SDK's public API: the custom tool `encrypt_string`, a permission handler
(`on_permission_request`, approving or rejecting), tool progress through
`Session.report_progress`, and an ask_user handler. It prints one
`CONFORMANCE_RESULT` line for the runner.

Build it once (from `ocaml/`, after `opam install . --deps-only --with-test -y`),
then run the suite against the real CLI:

```bash
cd ocaml
bash conformance/build.sh   # dune build ./conformance/conformance.exe
export COPILOT_CLI_PATH="$PWD/../nodejs/node_modules/.bin/copilot"
node ../test/conformance/run.mjs --scenario all -- bash conformance/client.sh
```

On Windows (PowerShell), with Git Bash installed, use
`$env:COPILOT_CLI_PATH = "$PWD\..\nodejs\node_modules\@github\copilot-win32-x64\copilot.exe"`
and `node ..\test\conformance\run.mjs --scenario all -- bash conformance/client.sh`.

`client.sh` only starts the prebuilt `_build/default/conformance/conformance.exe`.
The client reads `CONFORMANCE_SCENARIO`, `CONFORMANCE_WORK_DIR` (the session
working directory), and `CONFORMANCE_TIMEOUT_SECONDS`; the SDK spawns the CLI
from `COPILOT_CLI_PATH`, and the CLI inherits the environment.
