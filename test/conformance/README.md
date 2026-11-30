# Protocol conformance suite

This suite checks that an SDK handles the Copilot CLI's SDK protocol 4 correctly: external
tool calls, permission requests, tool progress and user input. Each SDK provides a small
**conformance client** program. The runner, `run.mjs`, plays every scenario against the real
CLI through the shared replaying proxy (`test/harness/server.ts`), so no live model is involved.
The client reports what it saw on one JSON line, and the runner judges it.

The runner, the scenarios and this document are the contract. The four scenarios, their exact
inputs and the result format below are fixed; clients in every language are written against them.

## Quick start

CI (Linux or macOS), from an SDK directory:

```bash
cd test/harness && npm install --ignore-scripts && cd -   # once per job
export COPILOT_CLI_PATH="$GITHUB_WORKSPACE/nodejs/node_modules/.bin/copilot"
cd ruby && node ../test/conformance/run.mjs --scenario all -- bash conformance/client.sh
```

Locally on Windows (PowerShell), from the repository root:

```powershell
$env:COPILOT_CLI_PATH = "$PWD\nodejs\node_modules\@github\copilot-win32-x64\copilot.exe"
cd ruby
node ..\test\conformance\run.mjs --scenario all -- bash conformance/client.sh
```

On Windows a client command whose first word is `bash` runs with **Git Bash**, never with the
WSL launcher that `bash` usually resolves to (`C:\Windows\System32\bash.exe`): the runner uses
the `GIT_BASH` environment variable when it is set, otherwise
`C:\Program Files\Git\bin\bash.exe`, and stops with a clear error when neither exists. On Linux
and macOS `bash` is used as is. Commands that are Windows `.cmd`/`.bat` shims (for example `npx`)
also work.

The reference client for the core Python SDK shows a complete implementation:

```bash
bash test/conformance/reference/run-reference.sh             # all scenarios
bash test/conformance/reference/run-reference.sh --scenario tools
```

## The runner

```text
node test/conformance/run.mjs --scenario <name|all> [options] -- <command> [args...]

  --scenario <name|all>  scenario to run (a comma-separated list also works); default all
  --timeout <seconds>    per-scenario limit for the client process; default 180
  --cli <path>           Copilot CLI to test; default $COPILOT_CLI_PATH (required one way or the other)
  --keep                 keep the temporary work/home directories and the client/proxy logs
  --pkg-cache <dir>      keep the CLI's extracted runtime package in <dir> between runs (local speed-up)
  --verbose              stream client and proxy output while running
  --list                 list the scenarios and exit
```

The client command runs with the runner's working directory, so CI runs the runner from the SDK
directory. `--scenario all` runs every scenario in order, each with a fresh client process.

For every scenario the runner:

1. Starts a fresh replaying proxy (`test/harness/server.ts`, launched as
   `node --import tsx server.ts` from `test/harness`) in replay-only mode: `GITHUB_ACTIONS=true`
   and `replayOnly: true`, so a request without a recorded answer fails instead of reaching a real
   API, and snapshots are never written. It replays only the copies in `test/conformance/snapshots/`.
2. Creates an isolated work directory, `COPILOT_HOME` and `COPILOT_CACHE_HOME` under the OS temp
   directory. The CLI's extracted runtime package (about 270 MB) is shared between scenarios
   through a link, so only the first CLI start of a run pays for the extraction.
3. For `tool-progress` only, asks the CLI directly whether it implements
   `session.tools.reportProgress`: it starts the CLI once over stdio and calls the method for an
   unknown session. A missing method answers `-32601`; an existing one answers
   `-32603 Session not found`.
4. Runs the client command with the environment below and waits up to `--timeout` seconds.
5. Kills the client's whole process tree on timeout, reaps processes the client left behind,
   stops the proxy with `POST /stop?skipWritingCache=true`, deletes the temporary directories and
   judges the result. Leftovers are found through the client's process group plus a scan for
   `CONFORMANCE_RUN_ID` in process environments on Linux and macOS. On Windows, where listing
   processes can take many seconds, the runner walks the client's process tree only when there is
   evidence of a leftover: the client's stdout/stderr stay open after it exits, or its temporary
   home cannot be deleted because a file is still in use.

It prints a PASS/FAIL/SKIP line per scenario with timings and a table at the end. For a failure
it also prints every reason plus the last 60 lines of client output and the last 40 lines of the
proxy log (the proxy explains replay misses there: `No cached response found ...` with the first
differing message). The exit code is 0 only when no scenario failed (SKIP is not a failure),
1 when one failed, and 2 for usage or setup errors (unknown scenario, no CLI, missing
`test/harness` dependencies, Git Bash missing on Windows).

### Environment of the client process

The client inherits the runner's environment **minus every `COPILOT_*` variable**, plus:

| Variable | Value |
| --- | --- |
| `CONFORMANCE_SCENARIO` | scenario name: `tools`, `permission-reject`, `tool-progress` or `ask-user` |
| `CONFORMANCE_WORK_DIR` | absolute path of an empty directory for this scenario |
| `COPILOT_CLI_PATH` | absolute path of the CLI under test (from `--cli` or the runner's `COPILOT_CLI_PATH`) |
| `CONFORMANCE_TIMEOUT_SECONDS` | the runner's per-scenario limit (optional to use, see below) |
| `CONFORMANCE_RUN_ID` | unique per run; the runner uses it to find leftover processes |
| `COPILOT_API_URL`, `COPILOT_DEBUG_GITHUB_API_URL` | the replay proxy URL |
| `HTTP_PROXY`, `HTTPS_PROXY` (and lower-case on Linux/macOS) | the harness CONNECT proxy, which intercepts GitHub hosts and blocks other hosts |
| `NO_PROXY` (and `no_proxy`) | `127.0.0.1,localhost,::1` |
| `NODE_EXTRA_CA_CERTS`, `SSL_CERT_FILE`, `REQUESTS_CA_BUNDLE`, `CURL_CA_BUNDLE`, `GIT_SSL_CAINFO` | the CONNECT proxy's CA bundle |
| `COPILOT_HOME`, `GH_CONFIG_DIR`, `XDG_CONFIG_HOME`, `XDG_STATE_HOME` | the scenario's isolated home |
| `COPILOT_CACHE_HOME` | the scenario's isolated cache |
| `GH_TOKEN`, `GITHUB_TOKEN`, `COPILOT_GITHUB_TOKEN`, `COPILOT_SDK_AUTH_TOKEN` | `fake-token-for-e2e-tests`, which the proxy accepts |
| `GH_ENTERPRISE_TOKEN`, `GITHUB_ENTERPRISE_TOKEN`, `COPILOT_HMAC_KEY`, `CAPI_HMAC_KEY` | empty |
| `COPILOT_MCP_APPS`, `MCP_APPS` | `true` |

Because `HTTP(S)_PROXY` points at a proxy that blocks package registries, **build the client
before running the suite** and make the command start it without network access (for example a
compiled binary or jar, `dotnet run --no-build`, `cargo run --offline`, `mvn -o`,
`gradle --offline`). Never let the SDK download a CLI: always use `COPILOT_CLI_PATH`.

## Writing a conformance client

### Process contract

1. Read `CONFORMANCE_SCENARIO`, `CONFORMANCE_WORK_DIR` and `COPILOT_CLI_PATH`.
2. Run the scenario exactly as specified below, using your SDK's public API.
3. Print **exactly one** line to stdout:

   ```text
   CONFORMANCE_RESULT {"scenario":"tools","toolCalls":[...],"permissionRequests":[...],"progressMessages":[...],"userInputRequests":[...],"finalMessage":"...","error":null}
   ```

   `CONFORMANCE_RESULT`, one space, then a JSON object on that same line (escape newlines inside
   strings, as every JSON encoder does). Any other stdout or stderr output is allowed and is shown
   when the scenario fails.
4. Stop the session and the client (which stops the CLI), then exit with code **0**, also when
   `error` is set. The runner fails the scenario when the client exits non-zero or by a signal,
   prints no result line or more than one, or is still running at the limit (it then kills the
   whole process tree). Processes the client leaves running after it exits are killed and
   reported as a note.

If the scenario name is unknown, print a result with `error` set to say so. If anything throws,
still print the result line with what you collected and the `error` text.

### Result JSON

Include every field, using empty arrays when nothing happened. Field order does not matter.

| Field | Type | Content |
| --- | --- | --- |
| `scenario` | string | `CONFORMANCE_SCENARIO`, unchanged |
| `toolCalls` | `[{"name": string, "arguments": object}]` | one entry per invocation of **your tool handler**, in order: the tool name and the arguments as a parsed JSON object (parse them if your SDK hands you a string) |
| `permissionRequests` | `[{"kind": string}]` | one entry per call of **your permission handler**: the request's `kind`, for example `"custom-tool"` |
| `progressMessages` | `[string]` | `data.progressMessage` of every `tool.execution_progress` session event, in order (the event also carries `data.toolCallId`) |
| `userInputRequests` | `[{"question": string}]` | one entry per call of **your user-input handler**: the request's `question` text |
| `finalMessage` | string | `data.content` of the last `assistant.message` event received before the `session.idle` that ends the turn; `""` when there was none |
| `error` | string or null | `null` on success; otherwise a short description: an exception message, `session.error: <data.message>` for the first `session.error` event, or a timeout such as `timed out waiting for session.idle` |

### Setup shared by every scenario

- **Client.** Create one client that spawns the CLI at `COPILOT_CLI_PATH` (stdio, the usual
  default; TCP also works) and **inherits the process environment**. Do not set a CLI URL, do not
  replace the child environment, do not override `COPILOT_HOME`, and do not let the SDK download a
  runtime. If the SDK has a client mode, use its CLI-like default (Python: `mode="coding-agent"`).
- **Authentication.** Configure no token: the environment already provides a fake token that the
  replay proxy accepts. If your SDK insists on an explicit token, pass the value of `GH_TOKEN`.
  Do not disable environment tokens (for example `use_logged_in_user = false` without a token).
- **Session.** Create exactly one session with:
  - model `claude-sonnet-4.5` (the model the snapshots were recorded with);
  - working directory `CONFORMANCE_WORK_DIR`. This matters: an empty directory outside any
    repository keeps repository instructions out of the conversation. If the SDK also lets you
    choose the CLI process's working directory, use the same directory.
  - streaming off (the default; streaming on also works);
  - nothing else: no system message changes, custom agents, MCP servers, skills, hooks or
    infinite-session settings beyond the defaults.
  - the scenario's tools and handlers, described below. Register the permission handler in every
    scenario; on the protocol 4 wire that sends `permissions.request: true`.
- **Events.** Subscribe to session events **before** sending the prompt. Ignore events that come
  from a sub-agent (a non-empty `agentId`). Record `assistant.message` content,
  `tool.execution_progress` `progressMessage` and the first `session.error` message as described
  in the result table.
- **Prompt.** Send the scenario's prompt **byte for byte** (the replay proxy matches it exactly),
  then wait for `session.idle`. `CONFORMANCE_TIMEOUT_SECONDS` is the runner's hard limit; stop
  waiting about 20 seconds before it and print a result with a timeout `error`, which explains a
  hang better than being killed.

### The custom tool (`tools`, `permission-reject`, `tool-progress`)

Register one tool:

- name: `encrypt_string`
- description: `Encrypts a string`
- parameters (JSON Schema):

  ```json
  {"type":"object","properties":{"input":{"type":"string","description":"String to encrypt"}},"required":["input"]}
  ```

- no `skipPermission`, no `overridesBuiltInTool`, not deferred.
- handler: append `{"name": <invoked tool name>, "arguments": <arguments object>}` to `toolCalls`,
  then return the text **`HELLO`** as a successful result: either the plain string `HELLO` or the
  SDK's success result object whose text for the model is `HELLO` (on the wire,
  `{"textResultForLlm":"HELLO","resultType":"success"}` works too). The bytes must be exactly
  `HELLO`; never return a JSON-encoded string such as `"HELLO"` with quotes. (It equals
  `arguments.input` upper-cased; computing it that way is fine.)

The prompt for all three tool scenarios is:

```text
Use encrypt_string to encrypt this string: Hello
```

### Scenario `tools`

- Tool: the custom tool above.
- Permission handler: append `{"kind": request.kind}` to `permissionRequests`, then **approve
  once**: protocol 4 decision `{"kind":"approve-once"}`.
- Prompt: `Use encrypt_string to encrypt this string: Hello`
- Expected result:
  - `toolCalls` is exactly `[{"name":"encrypt_string","arguments":{"input":"Hello"}}]`;
  - `permissionRequests` contains `{"kind":"custom-tool"}`;
  - `finalMessage` contains `The encrypted string is: **HELLO**`;
  - `error` is `null`.

### Scenario `permission-reject`

- Tool: the custom tool above (its handler must not run).
- Permission handler: append `{"kind": request.kind}` to `permissionRequests`, then **reject**:
  protocol 4 decision `{"kind":"reject"}` with **no feedback text** (feedback would be sent to
  the model and change the conversation).
- Prompt: `Use encrypt_string to encrypt this string: Hello`
- Expected result:
  - `toolCalls` is `[]`;
  - `permissionRequests` contains `{"kind":"custom-tool"}`;
  - `finalMessage` is exactly `""`: after a rejection the runtime ends the turn without asking the
    model again, so the turn's last `assistant.message` is the tool-call message itself, whose
    content is empty;
  - `error` is `null`.

### Scenario `tool-progress`

- Tool: the custom tool above, but the handler, after recording the call and **before**
  returning `HELLO`, reports tool progress with the message **`encrypting`** through the SDK's
  tool progress API (Node: `await invocation.reportProgress("encrypting")`, Python:
  `await invocation.report_progress("encrypting")`). The SDK sends
  `session.tools.reportProgress {sessionId, requestId, message}`, where `requestId` is the
  `external_tool.requested` request ID of this call.
  Do **not** wrap that call in your own error handling: a progress API must be best-effort and
  must never throw or fail the tool call, including on runtimes that answer `-32601` because
  they lack the method. The scenario checks exactly that on such runtimes.
- Permission handler: approve once, as in `tools`.
- Record every `tool.execution_progress` event's `data.progressMessage` in `progressMessages`.
- Prompt: `Use encrypt_string to encrypt this string: Hello`
- Expected result:
  - everything `tools` expects (one tool call, a `custom-tool` permission request, the final
    message, no error);
  - when the runtime implements `session.tools.reportProgress` (CLI 1.0.116 does):
    `progressMessages` contains `encrypting`;
  - when it does not (CLI 1.0.113 answers `-32601`): the scenario is **SKIP** with the reason
    `runtime lacks session.tools.reportProgress`, provided the tool call itself still passed.
    If the tool call failed, it is a FAIL.

### Scenario `ask-user`

- No custom tools.
- Enable user input by registering a user-input (ask_user) handler; on the protocol 4 wire that
  sends `interaction.requestUserInput: true`. The handler appends `{"question": request.question}`
  to `userInputRequests` and answers **`{"answer": "Option A", "wasFreeform": false}`**.
  `wasFreeform` must be `false`: with `true` the runtime tells the model `User responded: Option A`
  instead of `User selected: Option A`, and the replay no longer matches.
- Permission handler: approve once, as in `tools` (ask_user normally needs no permission).
- Prompt (one line, one space after `tool.`):

  ```text
  Ask me to choose between 'Option A' and 'Option B' using the ask_user tool. Wait for my response before continuing.
  ```

- Expected result:
  - `userInputRequests` is exactly `[{"question":"Please choose between the following options:"}]`;
  - `finalMessage` contains `You selected **Option A**`;
  - `error` is `null`.

## What the runtime does on the wire (protocol 4)

Measured against the real CLI (1.0.113 and 1.0.116) with the replay proxy; useful when a
scenario fails:

- **External tools.** The CLI never sends a `tool.call` JSON-RPC request. A call to an SDK tool
  arrives only as the broadcast session event `external_tool.requested`
  `{requestId, sessionId, toolCallId, toolName, arguments, workingDirectory}`; the SDK answers with
  `session.tools.handlePendingToolCall {sessionId, requestId, result | error}`, which returns
  `{"success":true}`. A second answer for the same `requestId`, or an unknown one, returns
  `{"success":false}`. `external_tool.completed {requestId}` follows. An SDK that only handles
  `tool.call` never answers, and the turn hangs (a `tools` timeout).
- **Permissions.** With `permissions.request: true`, prompts arrive only as the session event
  `permission.requested {requestId, permissionRequest: {kind, ...}, ...}`; the SDK answers with
  `session.permissions.handlePendingPermissionRequest {sessionId, requestId, result}`. The runtime
  accepts only the protocol 4 decision kinds (`approve-once`, `approve-for-session`,
  `approve-for-location`, `reject`, `user-not-available`, `approved`); legacy kinds such as
  `denied-interactively-by-user` are acknowledged but then fail the tool with
  `unknown variant`. Without `permissions.request`, custom tools are denied without asking.
- **Tool progress.** `session.tools.reportProgress {sessionId, requestId, message}` makes the
  runtime emit `tool.execution_progress {toolCallId, progressMessage}`. CLI 1.0.113 does not have
  the method (`-32601`); 1.0.116 does.
- **User input.** ask_user is the exception: besides the `user_input.requested` event the CLI
  sends a server-to-client JSON-RPC **request** `userInput.request
  {sessionId, requestId, question, choices, allowFreeform}` (1.0.116 adds
  `imageAttachmentConstraints`), and the SDK answers it with `{answer, wasFreeform}`.
  `user_input.completed` follows.
- **Session options.** `session.create` takes the grouped protocol 4 options, for example
  `tools.definitions`, `permissions.request` and `interaction.requestUserInput`. The legacy flat
  keys are rejected with `-32602` (for example `Session option 'requestPermission' has moved to
  'permissions.request' in protocol 4`).

## Snapshots

`snapshots/` holds the replayed conversations. They are copies, never edit the originals in
`test/snapshots/`:

| Scenario | File | Source |
| --- | --- | --- |
| `tools`, `tool-progress` | `snapshots/tools.yaml` | `test/snapshots/tools/invokes_custom_tool_with_permission_handler.yaml` |
| `permission-reject` | `snapshots/permission-reject.yaml` | `test/snapshots/tools/denies_custom_tool_when_permission_denied.yaml` |
| `ask-user` | `snapshots/ask-user.yaml` | `test/snapshots/ask_user/should_invoke_user_input_handler_when_model_uses_ask_user_tool.yaml` |

All three replay unchanged on CLI 1.0.113 and 1.0.116. The proxy matches the system message by
placeholder and every other message exactly, so if a future CLI changes the text it sends (a
tool result such as `User selected: Option A`, for example), update the copy here and the
expectation in `lib/scenarios.mjs` together, and keep this document in sync.

## Reference client

`reference/python_client.py` implements every scenario with the core Python SDK (`python/`).
`reference/run-reference.sh` runs it through the runner without installing anything: it uses
`$PYTHON`, or the first of `python3`/`python` that can `import copilot` (as installed, then with
`python/` on `PYTHONPATH`), and passes its arguments to the runner (default `--scenario all`).

```bash
bash test/conformance/reference/run-reference.sh
```

On Windows, point `PYTHON` at an environment that has the SDK installed:

```powershell
$env:PYTHON = "C:\path\to\venv\Scripts\python.exe"
& "C:\Program Files\Git\bin\bash.exe" test/conformance/reference/run-reference.sh
# or directly:
node test\conformance\run.mjs --scenario all -- $env:PYTHON test\conformance\reference\python_client.py
```

Negative controls show that the runner catches broken SDKs:

```bash
# A tool nobody answers: the turn never ends, the runner kills the client tree at the limit -> FAIL
REFERENCE_NEGATIVE=no-tool-handler bash test/conformance/reference/run-reference.sh --scenario tools --timeout 60
# The tool is not registered: no tool call is recorded -> FAIL
REFERENCE_NEGATIVE=no-tool bash test/conformance/reference/run-reference.sh --scenario tools
```

## Troubleshooting

- **`no CONFORMANCE_RESULT line`**: the client crashed or printed the line to stderr; check the
  client output tail.
- **Timeout in `tools`**: the SDK did not answer `external_tool.requested` (it may still wait for
  a `tool.call` request) or did not answer `permission.requested`.
- **`finalMessage` mismatch with a `session.error`**: the conversation diverged from the
  snapshot. The proxy log tail shows the first differing message; typical causes are a different
  prompt, a JSON-encoded tool result, a legacy permission decision or `wasFreeform: true`.
- **Slow first scenario**: the CLI extracts its runtime package on first start (20 seconds or
  more on Windows). Locally, `--pkg-cache <dir>` keeps the extraction between runs.
- **Windows**: install Git for Windows (or set `GIT_BASH`) for `bash` clients; Python clients
  should set `PYTHONDONTWRITEBYTECODE=1` to keep `__pycache__` out of the checkout.

## Files

| File | Purpose |
| --- | --- |
| `run.mjs` | the runner (entry point) |
| `lib/scenarios.mjs` | scenario definitions, expected values and result validation |
| `lib/proxy.mjs` | starts and stops the replay proxy in replay-only mode |
| `lib/runtime-probe.mjs` | asks the CLI whether it implements `session.tools.reportProgress` |
| `lib/processes.mjs` | cross-platform process launch, tree kill and leftover reaping |
| `snapshots/*.yaml` | the replayed conversations |
| `reference/python_client.py` | reference client (core Python SDK) |
| `reference/run-reference.sh` | CI wrapper that runs the reference client |
