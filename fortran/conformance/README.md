# Fortran conformance client

`conformance_client.f90` runs the protocol conformance scenarios of
[`test/conformance`](../../test/conformance/README.md) (`tools`, `permission-reject`,
`tool-progress`, `ask-user`) with the SDK's public API: it spawns the Copilot CLI at
`COPILOT_CLI_PATH` over stdio in `CONFORMANCE_WORK_DIR`, registers the `encrypt_string` tool, a
permission handler and (for `ask-user`) a user-input handler, sends the scenario prompt with
`send_and_wait`, and prints one `CONFORMANCE_RESULT` line.

Build it once with gfortran and a C compiler (`FC` and `CC` override the defaults), then run the
runner from the `fortran` directory:

```bash
cd fortran
bash conformance/build.sh
export COPILOT_CLI_PATH="$PWD/../nodejs/node_modules/.bin/copilot"
node ../test/conformance/run.mjs --scenario all -- bash conformance/client.sh
```

On Windows (PowerShell, with a MinGW-w64 gfortran and gcc on `PATH`, and Git Bash installed):

```powershell
cd fortran
& "C:\Program Files\Git\bin\bash.exe" conformance/build.sh
$env:COPILOT_CLI_PATH = "$PWD\..\nodejs\node_modules\@github\copilot-win32-x64\copilot.exe"
node ..\test\conformance\run.mjs --scenario all -- bash conformance/client.sh
```

`build.sh` writes the program and module files to `conformance/build/` (ignored by git);
`client.sh` only starts the built program. With Copilot CLI 1.0.113 the `tool-progress` scenario
reports SKIP because that CLI lacks `session.tools.reportProgress`; every other scenario must pass.
