# PHP SDK conformance client

`client.php` implements every scenario of the real-CLI protocol conformance suite
([`test/conformance/README.md`](../../test/conformance/README.md)) with the PHP SDK's public
API: a custom tool (`encrypt_string`), a permission handler (approve once or reject), tool
progress (`$invocation->reportProgress()`) and an `ask_user` handler. It also works as a
compact, end-to-end usage example.

`client.sh` starts it (`php conformance/client.php`; set `PHP` to use another interpreter).
The SDK has no runtime dependencies, so there is no build step and no `build.sh`: the client
uses Composer's autoloader when `vendor/` exists and loads the sources from `src/` otherwise.

## Running it

From the `php/` directory, with the test harness dependencies installed
(`cd ../test/harness && npm install --ignore-scripts`) and a Copilot CLI:

```bash
export COPILOT_CLI_PATH=/path/to/copilot   # CI: $GITHUB_WORKSPACE/nodejs/node_modules/.bin/copilot
node ../test/conformance/run.mjs --scenario all -- bash conformance/client.sh
```

On Windows (PowerShell), the runner uses Git Bash for `bash`:

```powershell
$env:COPILOT_CLI_PATH = "$PWD\..\nodejs\node_modules\@github\copilot-win32-x64\copilot.exe"
node ..\test\conformance\run.mjs --scenario all -- bash conformance/client.sh
```

Pass `--scenario tools` (or `permission-reject`, `tool-progress`, `ask-user`) to run one
scenario, and `--verbose` to stream the client and proxy output. With CLI 1.0.113,
`tool-progress` reports SKIP because that runtime lacks `session.tools.reportProgress`; every
other scenario must PASS.
