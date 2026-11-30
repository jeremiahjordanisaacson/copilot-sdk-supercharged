# C conformance client

`conformance_client.c` runs the shared protocol conformance scenarios
(`tools`, `permission-reject`, `tool-progress`, `ask-user`; see
[test/conformance/README.md](../../test/conformance/README.md)) against the real Copilot CLI,
using only the public C SDK API. It doubles as an example of custom tools, permission
decisions, tool progress and user input.

## Run it

Build the SDK and the client once (CMake target `copilot_conformance_client`, enabled with
`-DCOPILOT_SDK_BUILD_CONFORMANCE=ON`), then run the runner from `c/`:

```bash
bash conformance/build.sh
export COPILOT_CLI_PATH="$PWD/../nodejs/node_modules/.bin/copilot"
node ../test/conformance/run.mjs --scenario all -- bash conformance/client.sh
```

`client.sh` only starts the prebuilt binary, which spawns `COPILOT_CLI_PATH` (the client
leaves `cli_path` NULL). Both scripts use `./build` unless `C_CONFORMANCE_BUILD_DIR` names
another build directory (the runner removes every `COPILOT_*` variable from the client
environment, so the variable must not start with `COPILOT_`).

On Windows, run the runner from PowerShell with Git Bash installed; the runner starts
`bash conformance/client.sh` with Git Bash. Link the client statically (for example
`-DCMAKE_EXE_LINKER_FLAGS=-static -DBUILD_SHARED_LIBS=OFF` with MinGW) so that Git Bash's own
runtime DLLs do not replace the compiler's:

```powershell
$env:COPILOT_CLI_PATH = "$PWD\..\nodejs\node_modules\@github\copilot-win32-x64\copilot.exe"
node ..\test\conformance\run.mjs --scenario all -- bash conformance/client.sh
```

With Copilot CLI 1.0.113 `tool-progress` reports SKIP (the runtime lacks
`session.tools.reportProgress`); every other scenario must PASS.
