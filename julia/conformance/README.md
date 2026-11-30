# Julia conformance client

`client.jl` runs the shared protocol conformance scenarios (`tools`, `permission-reject`,
`tool-progress`, `ask-user`) against the real Copilot CLI with this SDK's public API. The
scenarios, the environment, and the result format are defined in
[test/conformance/README.md](../../test/conformance/README.md).

Build once (installs and precompiles the package; the runner's proxy blocks package
registries, so this must happen before the run):

```bash
cd julia
bash conformance/build.sh
```

Then run every scenario from the `julia/` directory (the runner needs Node.js and the
`test/harness` dependencies, installed once with `cd test/harness && npm install --ignore-scripts`):

```bash
export COPILOT_CLI_PATH=/path/to/copilot
node ../test/conformance/run.mjs --scenario all -- bash conformance/client.sh
```

On Windows (PowerShell, Git Bash installed, `julia` on `PATH`; the runner starts `bash` with Git
Bash, while `bash` typed in PowerShell is usually WSL, so build with `julia` directly):

```powershell
$env:COPILOT_CLI_PATH = "$PWD\nodejs\node_modules\@github\copilot-win32-x64\copilot.exe"
cd julia
julia --project=. -e "using Pkg; Pkg.instantiate(); Pkg.precompile()"
node ..\test\conformance\run.mjs --scenario all -- bash conformance/client.sh
```

`tool-progress` reports SKIP on CLIs without `session.tools.reportProgress` (CLI 1.0.113);
every other scenario must PASS.
