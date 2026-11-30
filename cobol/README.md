# Copilot Supercharged SDK for COBOL

COBOL SDK for the GitHub Copilot CLI. Communicates with the Copilot CLI server via JSON-RPC 2.0 over stdio pipes using Content-Length header framing. Built for GnuCOBOL (the free, open-source COBOL compiler).

COBOL developers deserve nice things too.

## Requirements

- **GnuCOBOL** 3.0 or later (`cobc` compiler; CI uses GnuCOBOL 3.2) and the C compiler it
  uses (the stdio pipe transport, `src/copilot_pipe.c`, is C)
- **Make** (GNU Make recommended)
- **GitHub Copilot CLI** 1.0.113 or newer installed and available on PATH (or set `WS-CLI-PATH` or the `COPILOT_CLI_PATH` environment variable)

### Installing GnuCOBOL

**Debian/Ubuntu:**
```bash
sudo apt install gnucobol
```

**macOS (Homebrew):**
```bash
brew install gnucobol
```

**Fedora/RHEL:**
```bash
sudo dnf install gnucobol
```

**Windows (MSYS2):**
```bash
pacman -S mingw-w64-x86_64-gnucobol
```

## Building

```bash
cd cobol
make all
```

To build only the SDK modules:
```bash
make lib
```

To syntax-check without linking:
```bash
make check
```

A program that uses the SDK COPYs the session engine (`COPILOT-SESSION-WS.cpy` in its
WORKING-STORAGE SECTION, `COPILOT-SESSION-PROC.cpy` at the end of its PROCEDURE DIVISION)
and is linked with `COPILOT-CLIENT.cob` and the pipe transport. Callback programs (tools,
permission handlers, ...) are linked in the same way:
```bash
cobc -x -I src -o my-program my-program.cob my-callbacks.cob \
  src/COPILOT-CLIENT.cob src/copilot_pipe.c
```

## Quick Start

```cobol
       IDENTIFICATION DIVISION.
       PROGRAM-ID. HELLO-COPILOT.

       DATA DIVISION.
       WORKING-STORAGE SECTION.
       COPY "COPILOT-TYPES.cpy".
       COPY "COPILOT-VERSION.cpy".
      *    The session engine: session options, state and work fields
       COPY "COPILOT-SESSION-WS.cpy".

       PROCEDURE DIVISION.
       MAIN-PARA.
      *    Initialize the client (auto-starts the CLI over stdio)
           MOVE 1 TO WS-AUTO-START
           CALL "COPILOT-CLIENT-INIT"
               USING WS-CLIENT-OPTIONS WS-RETURN-CODE
           IF WS-RETURN-CODE NOT = 0
      *        The client state holds the error text (WS-LAST-ERROR)
               CALL "COPILOT-CLIENT-STATUS" USING WS-CLIENT-STATE
               DISPLAY FUNCTION TRIM(WS-LAST-ERROR)
               STOP RUN
           END-IF

      *    Create a session
           MOVE "my-cobol-app" TO WS-SESS-AGENT-NAME
           MOVE "1.0.0" TO WS-SESS-AGENT-VER
           PERFORM CREATE-SESSION THRU CREATE-SESSION-EXIT

      *    Send a message and wait (at most 60 seconds) for the reply
           MOVE "What is 2 + 2?" TO WS-SEND-MESSAGE
           MOVE 60000 TO WS-SEND-TIMEOUT-MS
           PERFORM SEND-MESSAGE THRU SEND-MESSAGE-EXIT

      *    Display the response
           DISPLAY "Response: "
               FUNCTION TRIM(WS-RESULT-MESSAGE)

      *    Clean up
           PERFORM DESTROY-SESSION THRU DESTROY-SESSION-EXIT
           CALL "COPILOT-CLIENT-STOP" USING WS-RETURN-CODE
           STOP RUN
           .

      *    The session engine paragraphs (CREATE-SESSION, SEND-MESSAGE,
      *    DESTROY-SESSION, ...)
       COPY "COPILOT-SESSION-PROC.cpy".
```

The session paragraphs run inside your program, so its own paragraph and data names must
not reuse the engine's names (`CREATE-SESSION`, `WS-PARAMS-BUFFER`, `JSON-*`, `PB-*`,
...). Calling the `COPILOT-SESSION` program itself does nothing but print how to use the
engine.

## Custom Tools, Permissions, Elicitation and Slash Commands

SDK protocol 4 delivers custom tool calls, permission prompts, elicitations and slash
commands only as broadcast session events. While `SEND-MESSAGE` (or any other session
paragraph) reads messages, the engine CALLs the program you named and answers with the
matching session RPC:

| Option | Session event | Answer | Program receives |
|---|---|---|---|
| `WS-TOOL-HANDLER-PGM` (for `WS-TOOL-DEF`) | `external_tool.requested` | `session.tools.handlePendingToolCall` (`result`, or `error` when the program sets `TOOL-FAILED`) | `WS-TOOL-INVOCATION`, `WS-TOOL-RESULT` |
| `WS-PERMISSION-PGM` | `permission.requested` | `session.permissions.handlePendingPermissionRequest` | `WS-PERMISSION-REQUEST`, `WS-PERMISSION-RESULT` |
| `WS-ELICITATION-PGM` | `elicitation.requested` | `session.ui.handlePendingElicitation` | `WS-ELICITATION-REQUEST`, `WS-ELICITATION-RESULT` |
| `WS-COMMAND-PGM` (for `WS-COMMAND-DEF`) | `command.execute` | `session.commands.handlePendingCommand` | `WS-COMMAND-CONTEXT`, `WS-COMMAND-RESULT` |
| `WS-EVENT-PGM` | every event of the session | (none) | `WS-SESSION-EVENT` |

Naming a program also declares it in the create and resume payloads: the tool definition is
sent with `hasHandler: true`, `WS-PERMISSION-PGM` sends `permissions.request: true` (without
it the runtime denies custom tools without asking), `WS-ELICITATION-PGM` sends
`interaction.requestElicitation: true` and the command is sent in `interaction.commands`.
Tool calls for other tools, events with `hasHandler: false` and a repeated `requestId` are
left alone (another connection may own them). An answer that the runtime acknowledges with
`{"success": false}` (another connection answered first) is not an error.

Set `WS-PRS-KIND` to a protocol 4 permission decision: `approve-once`,
`approve-for-session`, `approve-for-location`, `reject` (with optional `WS-PRS-FEEDBACK`,
which is sent to the model) or `user-not-available` (88-levels `PRS-APPROVE-ONCE`,
`PRS-REJECT`, ...). `no-result` leaves the request unanswered. The legacy values
`approved`, `approve` and `allow` are sent as `approve-once`, and `deny`, `denied` and every
`denied-...` kind (for example `denied-interactively-by-user`) as `reject`; any other
value, or a program that cannot be CALLed, sends `user-not-available`. Requests that a
permission hook already resolved (`resolvedByHook`) are not passed to the program.

```cobol
      *    Session options
           MOVE "lookup" TO WS-TOOL-NAME
           MOVE "Looks up an account" TO WS-TOOL-DESCRIPTION
           MOVE '{"type":"object","properties":{}}' TO WS-TOOL-SCHEMA
           MOVE "MY-LOOKUP-TOOL" TO WS-TOOL-HANDLER-PGM
           MOVE "MY-PERMISSIONS" TO WS-PERMISSION-PGM
           PERFORM CREATE-SESSION THRU CREATE-SESSION-EXIT
```

```cobol
       IDENTIFICATION DIVISION.
       PROGRAM-ID. MY-PERMISSIONS.
       DATA DIVISION.
       LINKAGE SECTION.
       COPY "COPILOT-TYPES.cpy".
       PROCEDURE DIVISION USING WS-PERMISSION-REQUEST
           WS-PERMISSION-RESULT.
      *    WS-PRQ-KIND is "custom-tool", "read", "write", "shell", ...
           IF WS-PRQ-KIND = "custom-tool"
               SET PRS-APPROVE-ONCE TO TRUE
           ELSE
               SET PRS-REJECT TO TRUE
               MOVE "Only custom tools are allowed" TO WS-PRS-FEEDBACK
           END-IF
           GOBACK.
```

An elicitation program sets `WS-ELS-ACTION` (`ELS-ACCEPT`, `ELS-DECLINE` or `ELS-CANCEL`)
and, for accept, the raw JSON `WS-ELS-CONTENT-JSON`; an invalid action or a program that
cannot be CALLed answers `cancel`, and without a program the event is left alone. A command
program sets `COMMAND-FAILED` and `WS-CRS-ERROR` to fail; `command.execute` for any other
command name is answered with the error `Unknown command: <name>`.

## Tool Progress, MCP Tool Deferral, and Extension Sources

### Tool progress (experimental)

While a tool program runs it can report progress: move the text to `WS-INVOKE-PROGRESS`
and CALL `COPILOT-REPORT-PROGRESS` with the `WS-TOOL-INVOCATION` it received. The SDK
sends `session.tools.reportProgress {sessionId, requestId, message}` with the call's
pending request id (`WS-INVOKE-REQUEST-ID`); the runtime emits a `tool.execution_progress`
event (`toolCallId`, `progressMessage`). Reporting is best-effort: nothing is returned,
failures (including runtimes without the method, such as CLI 1.0.113) never fail the tool,
and calls after the program returned or after the client stopped do nothing.

```cobol
       IDENTIFICATION DIVISION.
       PROGRAM-ID. MY-LOOKUP-TOOL.
       DATA DIVISION.
       LINKAGE SECTION.
       COPY "COPILOT-TYPES.cpy".
       PROCEDURE DIVISION USING WS-TOOL-INVOCATION WS-TOOL-RESULT.
           MOVE "Searching the ledger" TO WS-INVOKE-PROGRESS
           CALL "COPILOT-REPORT-PROGRESS" USING WS-TOOL-INVOCATION
      *    WS-INVOKE-ARGS holds the arguments as raw JSON
           MOVE "Account 42: ACME Corp" TO WS-TRES-OUTPUT
           SET TOOL-SUCCEEDED TO TRUE
           GOBACK.
```

### MCP tool deferral

`WS-MCP-SERVER-CONFIG` is sent as `mcp.servers` (keyed by `WS-MCP-SERVER-NAME`; a local
server sets `WS-MCP-SERVER-CMD` and the JSON array `WS-MCP-SERVER-ARGS`, a remote one type
`http` or `sse` and `WS-MCP-SERVER-URL`). `WS-MCP-DEFER-TOOLS` is sent as `deferTools` only
when set: `MCP-DEFER-TOOLS-NEVER` keeps the server's tools in the model's initial tool list
even when tool search is enabled, `MCP-DEFER-TOOLS-AUTO` lets the runtime defer them behind
tool search, and SPACES uses the runtime default.

```cobol
           MOVE "files" TO WS-MCP-SERVER-NAME
           MOVE "node" TO WS-MCP-SERVER-CMD
           MOVE '["server.js"]' TO WS-MCP-SERVER-ARGS
           SET MCP-DEFER-TOOLS-NEVER TO TRUE
```

### Extension sources and host extension paths

`WS-EXT-SOURCE-USER`, `WS-EXT-SOURCE-PROJECT` and `WS-EXT-SOURCE-PLUGINS` ("Y", "N" or
SPACE) are sent as the root `extensionSources` object with only the sources you set; for
example `EXT-SOURCE-PLUGINS-OFF` excludes plugin extension processes.
`WS-EXTENSION-PATHS` (a JSON array) is sent as `extensionPaths`, including an explicit `[]`
(on resume an empty list removes previously supplied entries), and SPACES sends nothing.
The paths name standalone `extension.mjs`, `extension.cjs` or `extension.js` modules trusted
by the host; relative paths resolve against the session working directory. Neither option
enables extensions or grants trust, warm resumes cannot change source overrides, and both
need a runtime that supports them. `WS-EXCLUDED-TOOLS` (a JSON array) is sent as
`tools.excludedTools`.

```cobol
           SET EXT-SOURCE-PLUGINS-OFF TO TRUE
           MOVE '["tools/extension.mjs"]' TO WS-EXTENSION-PATHS
           PERFORM CREATE-SESSION THRU CREATE-SESSION-EXIT
```

### Host policy pre-check (experimental)

Name a program in `WS-HOST-POLICY-PGM` and set `WS-HOST-POLICY-REVISION` (0 to
9007199254740991). The option is never sent in the create or resume payload: after the
session starts, the SDK sends `session.permissions.getCapabilities` and, only when the
runtime reports `hostPolicyPreCheck` true, `session.permissions.configure`
`{hostPolicyPreCheck: {enabled: true, policyRevision}}`; an error from either call fails
`CREATE-SESSION` / `RESUME-SESSION`. The runtime then sends `hostPolicy.preCheck` requests:
the program receives `WS-HOST-POLICY-REQUEST` (session id, request id, `policyRevision`,
`agentMode` and the raw `permissionRequest` / `promptRequest`) and sets `HPR-APPROVE`
(the request proceeds) or `HPR-DEFER` (the normal Assisted Permissions flow decides) in
`WS-HOST-POLICY-RESULT`. It must decide without prompting or side effects. Without an
owner (no program, another session, or after `DESTROY-SESSION`) the SDK answers JSON-RPC
error -32600 `Host policy pre-check owner is unavailable`. Supply the option again on
resume; unsupported and remote runtimes ignore it.

The two session RPCs are also available on their own: `GET-PERMISSION-CAPABILITIES` fills
`WS-PERMISSIONS-CAPABILITIES` (`PCAP-ASSISTED-APPROVAL-YES`,
`PCAP-BYPASS-PERMISSIONS-YES`, `PCAP-HOST-POLICY-CHECK-YES`), and `CONFIGURE-PERMISSIONS`
sends the members of the JSON object in `WS-PCFG-PARAMS-JSON` (for example
`{"approveAllReadPermissionRequests":true}`) and sets `PCFG-SUCCEEDED`.

### Runtime command catalog (experimental)

`COPILOT-LIST-COMMANDS` sends the server-scoped `commands.list` with `includeUnavailable`
and `forgeAgentEnabled` only when set in `WS-COMMAND-CATALOG-REQ`; the commands
(`name`, `description`, `kind`, `allowDuringAgentExecution`, ...) are in the raw response.
It is not the session-scoped `session.commands.list`.

```cobol
           SET CCR-INCLUDE-UNAVAILABLE-YES TO TRUE
           CALL "COPILOT-LIST-COMMANDS" USING WS-COMMAND-CATALOG-REQ
               WS-RPC-RESPONSE WS-RETURN-CODE
```

### Context board consolidation prompt (experimental)

`COPILOT-CONSOLIDATION-PROMPT` sends `contextBoard.getConsolidationPrompt` and decodes the
runtime-owned instructions for an agent that consolidates a session context board into
`WS-CONSOLIDATION-PROMPT`.

```cobol
           CALL "COPILOT-CONSOLIDATION-PROMPT" USING
               WS-CONSOLIDATION-PROMPT WS-RPC-RESPONSE WS-RETURN-CODE
```

### Event occurredAt

`WS-SESSION-EVENT`, passed to `WS-EVENT-PGM` for every event, has `WS-EVT-OCCURRED-AT`:
when the event originally happened (ISO 8601; SPACES when absent). For copies recorded later,
such as a sub-agent's event forwarded to its parent, `WS-EVT-TIMESTAMP` is when the copy was
recorded. `WS-EVT-AGENT-ID` is set for sub-agent events and `WS-EVT-DATA` holds the raw
event data.

## What's New in v3.1.0

Parity with the Microsoft Copilot SDK 2.0.3-preview.0. The new `COPILOT-CLIENT`
entries below send server-scoped requests that require **Copilot CLI 1.0.116 or
newer**; older CLIs answer with a JSON-RPC method-not-found error, reported like
any other RPC error (return code -1, message in `WS-LAST-ERROR`). Each entry
takes its `COPILOT-TYPES.cpy` record, a PIC X(8192) item for the raw JSON-RPC
response (`WS-RPC-RESPONSE` below) and the return code.

### MCP secret store

Save and delete legacy MCP configuration credentials in the runtime-owned
secret store (`WS-MCP-SECRETS-REQ`). The secret value is never logged; a blank
`WS-MSQ-CONFIG-DIR` uses the runtime's configuration root.

```cobol
      *    mcp.secrets.save
           MOVE "my-server-token" TO WS-MSQ-SECRET-ID
           ACCEPT WS-MSQ-VALUE FROM ENVIRONMENT "MY_SERVER_TOKEN"
           CALL "COPILOT-MCP-SECRETS-SAVE"
               USING WS-MCP-SECRETS-REQ WS-RPC-RESPONSE WS-RETURN-CODE
           IF MSQ-USED-KEYCHAIN
               DISPLAY "Stored in the OS keychain"
           ELSE
               DISPLAY "Stored in the file backend"
           END-IF
      *    mcp.secrets.delete
           CALL "COPILOT-MCP-SECRETS-DELETE"
               USING WS-MCP-SECRETS-REQ WS-RPC-RESPONSE WS-RETURN-CODE
      *    mcp.secrets.deleteServer: every credential indexed for it
           MOVE "my-server" TO WS-MSQ-SERVER-NAME
           CALL "COPILOT-MCP-SECRETS-DEL-SERVER"
               USING WS-MCP-SECRETS-REQ WS-RPC-RESPONSE WS-RETURN-CODE
```

### Plugin extension approvals

Persist, list and revoke user-scoped approvals for installed plugin extensions
(`WS-EXT-APPROVALS-REQ`). List and revoke send `WS-EAQ-SESSION-ID` only when it
is set, to use an attached session's configuration profile. The approvals
(`extensionName`, `pluginName`, `capabilities`, `grantedAt`, `installationKey`,
`installationLabel`) are in the raw response.

```cobol
      *    Persist a pending extension permission request before
      *    answering it normally
           MOVE WS-SESSION-ID TO WS-EAQ-SESSION-ID
           MOVE WS-PENDING-REQUEST-ID TO WS-EAQ-REQUEST-ID
           CALL "COPILOT-EXT-APPROVALS-GRANT"
               USING WS-EXT-APPROVALS-REQ WS-RPC-RESPONSE WS-RETURN-CODE
           IF EAQ-GRANTED
               DISPLAY FUNCTION TRIM(WS-RPC-RESPONSE)
           END-IF
      *    List (the approvals array is in WS-RPC-RESPONSE)
           MOVE SPACES TO WS-EAQ-SESSION-ID
           CALL "COPILOT-EXT-APPROVALS-LIST"
               USING WS-EXT-APPROVALS-REQ WS-RPC-RESPONSE WS-RETURN-CODE
      *    Revoke with the approval's extensionName and installationKey
           MOVE "plugin:my-plugin:my-ext" TO WS-EAQ-EXTENSION-NAME
           MOVE WS-SAVED-INSTALL-KEY TO WS-EAQ-INSTALL-KEY
           CALL "COPILOT-EXT-APPROVALS-REVOKE"
               USING WS-EXT-APPROVALS-REQ WS-RPC-RESPONSE WS-RETURN-CODE
           IF EAQ-REVOKED
               DISPLAY "Approval revoked"
           END-IF
```

### Ask-user image attachments

Name a program in `WS-USER-INPUT-PGM` to answer the agent's ask_user questions
(`userInput.request`; the SDK then sends `interaction.requestUserInput`). It
receives `WS-USER-INPUT-REQ` and fills `WS-USER-INPUT-RESP`. When the runtime
accepts images in the answer, `UIR-IMAGES-ACCEPTED` is set and the request's
`imageAttachmentConstraints` are in `WS-UIR-ALLOWED-MIME-TYPES` (raw JSON
array), `WS-UIR-MAX-BYTES-PER-IMAGE` and `WS-UIR-MAX-COUNT`.
`WS-UIR-REQUEST-ID` and `WS-UIR-META` (the raw `_meta` object) are filled when
sent. To reply with `attachments`, set `WS-UIRESP-ATTACH-COUNT` and up to 4
`WS-UIRESP-ATTACHMENT` entries (base64 `WS-UIA-DATA`, `WS-UIA-MIME-TYPE`,
optional `WS-UIA-DESCRIPTION` and `WS-UIA-DISPLAY-NAME`); the wire `type` is
always `"image"` and attachments are sent only when the count is above zero.
Image-only answers use a blank `WS-UIRESP-ANSWER` with
`UIRESP-WAS-FREEFORM-YES`; the runtime enforces the limits. The whole reply
must fit the SDK's 4096-byte reply buffer, so keep images small.

```cobol
       IDENTIFICATION DIVISION.
       PROGRAM-ID. MY-ASK-USER.
       DATA DIVISION.
       WORKING-STORAGE SECTION.
       01  WS-PNG-COUNT              PIC 9(4)   VALUE 0.
       LINKAGE SECTION.
       COPY "COPILOT-TYPES.cpy".
       PROCEDURE DIVISION USING WS-USER-INPUT-REQ
           WS-USER-INPUT-RESP.
           MOVE 0 TO WS-PNG-COUNT
           INSPECT WS-UIR-ALLOWED-MIME-TYPES TALLYING WS-PNG-COUNT
               FOR ALL '"image/png"'
           SET UIRESP-WAS-FREEFORM-YES TO TRUE
           IF UIR-IMAGES-ACCEPTED AND WS-PNG-COUNT > 0
      *        Image-only answer: blank answer and one base64 PNG
               MOVE 1 TO WS-UIRESP-ATTACH-COUNT
               ACCEPT WS-UIA-DATA(1) FROM ENVIRONMENT "SCREENSHOT_B64"
               MOVE "image/png" TO WS-UIA-MIME-TYPE(1)
               MOVE "screenshot.png" TO WS-UIA-DISPLAY-NAME(1)
           ELSE
               MOVE "No screenshot available" TO WS-UIRESP-ANSWER
           END-IF
           GOBACK.
```

## What's New in v3.0.0

The COBOL SDK now speaks **SDK protocol 4** (the Microsoft Copilot SDK 2.0
protocol) and requires **Copilot CLI 1.0.113 or newer**. Starting the client
runs the `connect` handshake (falling back to `ping`) and rejects any other
protocol version: `WS-RETURN-CODE` is -4 and `WS-LAST-ERROR` holds
`SDK protocol version mismatch: SDK supports version 4, but server reports version N. Please update your SDK or server to ensure compatibility.`

Existing options keep working: you set the same flat working-storage items as
before. `BUILD-SESSION-PARAMS` (procedure copybook `COPILOT-PARAMS.cpy`, the
protocol 4 translation layer) writes them as the grouped payload
(`inference`, `tools`, `permissions`, `events`, `agents`, `github`, ...) for
both `session.create` (`CREATE-SESSION`) and `session.resume`
(`RESUME-SESSION`). Options without a protocol 4 group (for example
`otlpProtocol` or `rewindEnabled`) stay at the top level, and
`trustWorkingDirectory` is only sent on create. The agent name and version
(`WS-SESS-AGENT-NAME`, `WS-SESS-AGENT-VER`) are now sent as `clientName`,
because protocol 4 rejects the old `agent` identity object. Streaming
(`WS-SESS-STREAMING`) is sent as `events.streaming`.

Session options live in `COPILOT-SESSION-OPTS.cpy`; client options, callback
records and constants in `COPILOT-TYPES.cpy`. Tri-state flags hold `"Y"`,
`"N"` or SPACE (not sent) and have 88-level names.

### Client options

```cobol
      *    Client info handshake (clientInfo in the connect params)
           MOVE "MyEditor" TO WS-CI-EDITOR-NAME
           MOVE "1.2.0" TO WS-CI-EDITOR-VERSION
           MOVE "my-extension" TO WS-CI-EXTENSION-NAME
           MOVE "0.1.0" TO WS-CI-EXTENSION-VER
      *    Client mode: "coding-agent" (default) or "empty". Empty mode
      *    requires WS-AVAILABLE-TOOLS on every session and turns
      *    ambient features off (telemetry, embeddings, memory, ...).
           SET CLIENT-MODE-EMPTY TO TRUE
      *    Network callbacks, registered with network.setProvider
           SET NET-SCOPE-CONNECTION TO TRUE
           MOVE "MY-PROXY-RESOLVER" TO WS-NET-PROXY-PGM
           CALL "COPILOT-CLIENT-INIT" USING WS-CLIENT-OPTIONS
               WS-RETURN-CODE

      *    Clear cached enterprise managed settings
      *    (managedSettings.clearCache); WS-RPC-RESPONSE is PIC X(8192)
           CALL "COPILOT-CLEAR-SETTINGS-CACHE" USING WS-RPC-RESPONSE
               WS-RETURN-CODE
```

### Session options

```cobol
           MOVE '["view","grep"]' TO WS-AVAILABLE-TOOLS
           MOVE "elicitation" TO WS-ASK-USER-VARIANT
           SET SANDBOX-ON TO TRUE
           SET SANDBOX-BYPASS-ON TO TRUE
           MOVE '{"my-flag":true}' TO WS-FEATURE-FLAG-OVERRIDES
           MOVE '["claude-sonnet-4.5"]' TO WS-ALLOWED-MODELS
           MOVE "https://example.com/client.json"
               TO WS-AUTH-CLIENT-MD-URL
      *    capabilities.limits.max_output_tokens
           MOVE 4096 TO WS-MAX-OUTPUT-TOKENS
           MOVE '["/repo/.agents"]' TO WS-AGENT-DIRECTORIES
           MOVE '["/repo/.hooks"]' TO WS-HOOK-DIRECTORIES
           MOVE "/repo" TO WS-SESS-WORKING-DIR
      *    trustWorkingDirectory: "session" or "user" (create only)
           SET TRUST-WD-SESSION TO TRUE
           SET IMAGE-GEN-ON TO TRUE
           SET IMAGE-GEN-SAVE-TO-DISK TO TRUE
           SET AUTOPILOT-CONTINUE-ON TO TRUE
           MOVE 5 TO WS-AUTOPILOT-MAX-CONT
           PERFORM CREATE-SESSION THRU CREATE-SESSION-EXIT
```

### Named BYOK providers

```cobol
           MOVE 1 TO WS-PROVIDER-COUNT
           MOVE "local" TO WS-NP-NAME(1)
           MOVE "openai" TO WS-NP-TYPE(1)
           MOVE "http://localhost:11434/v1" TO WS-NP-BASE-URL(1)
      *    apiKeyCommand: the command's output is the API key
           MOVE "cat /keys/local.txt" TO WS-NP-API-KEY-CMD(1)
           MOVE 1 TO WS-PROVIDER-MODEL-COUNT
           MOVE "local" TO WS-PM-PROVIDER(1)
           MOVE "llama3" TO WS-PM-ID(1)
           MOVE 2048 TO WS-PM-MAX-OUTPUT(1)
           MOVE "local" TO WS-DEFAULT-PROVIDER
           MOVE "local/llama3" TO WS-SESS-MODEL
      *    github.capi enabled false: BYOK models only
           SET CAPI-MODELS-OFF TO TRUE
```

Up to 4 providers (`WS-PROVIDER-ENTRY`) and 8 models (`WS-PROVIDER-MODEL`)
are sent as `inference.providers` and `inference.models`.

### Idempotent tools

A tool definition (`WS-TOOL-DEF`) is sent in `tools.definitions` (with
`hasHandler: true`) once a handler program is named; `external_tool.requested`
events CALL it with `WS-TOOL-INVOCATION` and `WS-TOOL-RESULT`, and the result is
returned with `session.tools.handlePendingToolCall`.

```cobol
           MOVE "lookup" TO WS-TOOL-NAME
           MOVE "Read-only lookup" TO WS-TOOL-DESCRIPTION
           MOVE '{"type":"object","properties":{}}' TO WS-TOOL-SCHEMA
           SET TOOL-IDEMPOTENT-YES TO TRUE
           MOVE "MY-LOOKUP-TOOL" TO WS-TOOL-HANDLER-PGM
```

### Message options

`SEND-MESSAGE` uses `session.send` (the text goes out as `prompt`) and reads
`session.event` notifications until `session.idle`.

```cobol
           MOVE "Summarize the diff" TO WS-SEND-MESSAGE
      *    MessageSource: "user", "system" or "agent-<id>"
           MOVE "agent-reviewer" TO WS-SEND-SOURCE
           MOVE "turn-42" TO WS-SEND-CLIENT-TURN-ID
      *    responseSchema: sent as a json_schema responseFormat
           MOVE '{"type":"object"}' TO WS-SEND-RESPONSE-SCHEMA
           PERFORM SEND-MESSAGE THRU SEND-MESSAGE-EXIT
```

### Session operations

```cobol
      *    session.model.switchAutoTier (model "auto" only)
           SET AUTO-TIER-BALANCE TO TRUE
           PERFORM SWITCH-AUTO-TIER
      *    session.permissions.setMode: "manual", "assisted" or
      *    "allow-all"
           MOVE "allow-all" TO WS-PERMISSION-MODE
           PERFORM SET-PERMISSION-MODE
           IF PMR-MANAGED-POLICY
               DISPLAY "Refused by enterprise policy (managed_policy)"
           END-IF
      *    session.managedSettings.recheckPolicyHelper
           PERFORM RECHECK-POLICY-HELPER
      *    session.detach (the session stays on disk)
           PERFORM DETACH-SESSION
```

### Resume options

```cobol
           MOVE WS-SAVED-SESSION-ID TO WS-SESSION-ID
      *    suppressResumeEvent, allowTranscriptRecovery and
      *    continuePendingWork are resume-only root keys
           SET RESUME-EVENT-SUPPRESSED TO TRUE
           SET RESUME-TRANSCRIPT-RECOVERY TO TRUE
           SET RESUME-CONTINUE-PENDING TO TRUE
      *    Send defaultProvider null to clear it
           SET CLEAR-DEFAULT-PROVIDER TO TRUE
           PERFORM RESUME-SESSION THRU RESUME-SESSION-EXIT
```

### Callback programs

Name a CALLable program in the option; the session engine CALLs it when the
runtime sends the request and writes the JSON-RPC reply. Unknown requests get
a "Method not found" error. The event-path programs (tools, permissions,
elicitation, slash commands and the event observer) are described in
[Custom Tools, Permissions, Elicitation and Slash Commands](#custom-tools-permissions-elicitation-and-slash-commands).

| Option | Runtime request (and what the SDK sends) | Program receives |
|---|---|---|
| `WS-GH-TOKEN-PGM` | `gitHubToken.getToken` (`github.tokenProviderRegistrationId`, a generated UUID) | `WS-GITHUB-TOKEN-REQ`, `WS-GITHUB-TOKEN-RESP` |
| `WS-SHELL-AUTH-PGM` | `shellAuthentication.request` (`interaction.requestShellAuthentication`) | `WS-SHELL-AUTH-REQ`, `WS-SHELL-AUTH-RESP` |
| `WS-USER-INPUT-PGM` | `userInput.request`, the ask_user tool (`interaction.requestUserInput`) | `WS-USER-INPUT-REQ`, `WS-USER-INPUT-RESP` |
| `WS-MEMORY-STORE-PGM` | `memoryStore.store` (`state.hasMemoryStore`) | `WS-STORED-MEMORY` |
| `WS-SUBAGENT-START-PGM`, `WS-SUBAGENT-STOP-PGM` | `hooks.invoke` for `subagentStart` / `subagentStop` (`hooks.hasHandlers`) | `WS-SUBAGENT-HOOK-INPUT`, `WS-SUBAGENT-HOOK-OUTPUT` |
| `WS-NET-PROXY-PGM`, `WS-NET-NEGOTIATE-PGM`, `WS-NET-BASIC-PGM` | `network.resolveProxy`, `network.authenticateNegotiate`, `network.authenticateBasic` (`network.setProvider`) | `WS-NETWORK-REQUEST`, `WS-NETWORK-RESPONSE` |
| `WS-HOST-POLICY-PGM` | `hostPolicy.preCheck` (experimental; see [Host policy pre-check](#host-policy-pre-check-experimental)) | `WS-HOST-POLICY-REQUEST`, `WS-HOST-POLICY-RESULT` |
| `WS-TOOL-HANDLER-PGM` | `external_tool.requested` events | `WS-TOOL-INVOCATION`, `WS-TOOL-RESULT` |
| `WS-PERMISSION-PGM` | `permission.requested` events (`permissions.request`) | `WS-PERMISSION-REQUEST`, `WS-PERMISSION-RESULT` |
| `WS-ELICITATION-PGM` | `elicitation.requested` events (`interaction.requestElicitation`) | `WS-ELICITATION-REQUEST`, `WS-ELICITATION-RESULT` |
| `WS-COMMAND-PGM` | `command.execute` events (`interaction.commands`) | `WS-COMMAND-CONTEXT`, `WS-COMMAND-RESULT` |
| `WS-EVENT-PGM` | every session event | `WS-SESSION-EVENT` |
| `WS-SHELL-OUTPUT-PGM` | `tool.shell_output` events | `WS-SHELL-OUTPUT-EVENT` |

The GitHub token provider is mutually exclusive with a static token
(`WS-AUTH-TOKEN` / `WS-SESS-AUTH-TOKEN`) and its registration is released by
`DETACH-SESSION`. A callback program can copy the SDK records into its
linkage section:

```cobol
       IDENTIFICATION DIVISION.
       PROGRAM-ID. MY-TOKEN-PROVIDER.
       DATA DIVISION.
       LINKAGE SECTION.
       COPY "COPILOT-TYPES.cpy".
       PROCEDURE DIVISION USING WS-GITHUB-TOKEN-REQ
           WS-GITHUB-TOKEN-RESP.
           ACCEPT WS-GTP-ACCESS-TOKEN FROM ENVIRONMENT "GH_TOKEN"
           MOVE "Bearer" TO WS-GTP-TOKEN-TYPE
           MOVE 3600 TO WS-GTP-EXPIRES-IN
           GOBACK.
```

### Errors

JSON-RPC errors (including `session.delete` and `session.setForeground`
failures) set `WS-RETURN-CODE` to -1 with the message in `WS-LAST-ERROR`.
When `session.create` or `session.resume` fails because of the enterprise
Policy Helper, `WS-POLICY-HELPER-FAILURE` holds the `policyHelperFailure`
details (`PHF-PRESENT`, `WS-PHF-CATEGORY`, `WS-PHF-FAILURE-MODE`,
`WS-PHF-MESSAGE`, `PHF-PREVIOUS-RETAINED`, ...).

### Known limitations

- The runtime-supervised AHP host (`startAhpHost`, `ahp.*` / `host.*`) is not
  available: it is an experimental upstream surface that depends on the
  runtime's in-process hosting library.
- In-process native runtime hosting is not the default connection: the COBOL
  SDK spawns the Copilot CLI over stdio. Connecting to an external server
  (`WS-CLI-URL`, TCP) is not supported: `COPILOT-CLIENT-START` returns -4.
- JSON is built and read with `STRING` and character scans over fixed-size
  fields: messages are limited to 8192 bytes (longer ones are cut, so their
  later fields are lost), option fields to their `PIC` sizes, and `\uXXXX`
  escapes in received strings are kept as written.
- Callbacks are answered synchronously while messages are read, so
  `shellAuthentication.cancel` is acknowledged without further action and an
  `external_tool.completed` event never has a running tool program to cancel.
  Answers to tool calls, permission prompts, elicitations and commands are
  written without waiting for their responses, so a failed delivery is not
  retried.
- One tool definition (`WS-TOOL-DEF`) and one slash command (`WS-COMMAND-DEF`)
  per session, and one session per copy of the session engine: events of other
  sessions are ignored while the engine serves `WS-SESSION-ID`.
- `exitPlanMode.request`, `autoModeSwitch.request` and `systemMessage.transform`
  requests are answered with "Method not found" (the SDK never asks the runtime
  for them), and MCP OAuth (`mcp.oauth_required`) has no handler program.
- `WS-CLIENT-INFO`, `WS-NETWORK-OPTIONS` and `WS-CLIENT-MODE` are not passed to
  `COPILOT-CLIENT` (only `WS-CLIENT-OPTIONS` is), so the client does not send
  `clientInfo` or register network callbacks; client mode "empty" still
  shapes the session payload built by the session engine.

## Architecture

```
Your COBOL Program
    |  COPY COPILOT-SESSION-WS.cpy / COPILOT-SESSION-PROC.cpy
    |  CALL "COPILOT-CLIENT-INIT", PERFORM CREATE-SESSION, SEND-MESSAGE, ...
    v
+--------------------------+
| Session engine           |  Session lifecycle, message sending, protocol 4
| (COPILOT-SESSION-PROC)   |  payloads (COPILOT-PARAMS.cpy), event dispatch to
+--------------------------+  your callback programs, server requests
    |
    | CALL "COPILOT-CLIENT-WRITE" / "COPILOT-CLIENT-READ"
    v
+---------------------+
| COPILOT-CLIENT.cob  |  CLI process, request ids, handshake, client RPCs
| copilot_pipe.c      |  stdio pipes and Content-Length framing (C helper)
+---------------------+
    |
    | stdio pipes (Content-Length framing)
    v
+---------------------+
| Copilot CLI Server  |  JSON-RPC server (copilot --headless --stdio)
+---------------------+
```

`COPILOT-CLIENT` keeps the messages it reads while one of its own requests
waits (for example a callback program calling `COPILOT-EXT-APPROVALS-GRANT`) and
hands them to the session engine afterwards, so no event is lost.
`COPILOT-JSONRPC.cob` provides standalone JSON-RPC message build and parse
helpers.

## Module Reference

### COPILOT-CLIENT.cob

Main client module managing CLI process lifecycle and I/O.

| Entry Point | Parameters | Description |
|---|---|---|
| `COPILOT-CLIENT-INIT` | `WS-CLIENT-OPTIONS`, `WS-RETURN-CODE` | Initialize client with options (starts the CLI when `WS-AUTO-START` is 1) |
| `COPILOT-CLIENT-START` | `WS-RETURN-CODE` | Start the CLI process and run the protocol 4 handshake |
| `COPILOT-CLIENT-STOP` | `WS-RETURN-CODE` | Stop the CLI process |
| `COPILOT-CLIENT-PING` | `WS-RETURN-CODE` | Health check (0 = healthy) |
| `COPILOT-CLIENT-STATUS` | `WS-CLIENT-STATE` | Copy the client state (`CLIENT-IS-ACTIVE`, `WS-LAST-ERROR`) |
| `COPILOT-CLIENT` | request, response, rc | Send a raw JSON-RPC message and receive its response |
| `COPILOT-CLIENT-WRITE` | request, rc | Write one JSON-RPC message (requests, callback replies) |
| `COPILOT-CLIENT-READ` | response, rc | Read the next JSON-RPC message |
| `COPILOT-CLIENT-READ-WAIT` | response, timeout ms (PIC 9(10)), rc | Read the next message, rc -2 on timeout |
| `COPILOT-CLIENT-NEXT-ID` | `WS-REQUEST-ID` | Next request id (shared by the session engine) |
| `COPILOT-REPORT-PROGRESS` | `WS-TOOL-INVOCATION` | Report tool progress (`session.tools.reportProgress`, experimental) |
| `COPILOT-GET-FG-SESSION` / `COPILOT-SET-FG-SESSION` | `WS-SESSION-ID`, rc | Foreground session (`session.getForeground` / `session.setForeground`) |
| `COPILOT-GET-LAST-SESSION-ID` | `WS-SESSION-ID`, rc | Last session id (`session.getLastId`) |
| `COPILOT-GET-SESSION-METADATA` | `WS-SESSION-ID`, response, rc | Session metadata (`session.getMetadata`) |
| `COPILOT-LIST-MODELS`, `COPILOT-GET-STATUS`, `COPILOT-GET-AUTH-STATUS`, `COPILOT-LIST-SESSIONS` | response, rc | `models.list`, `status.get`, `auth.getStatus`, `session.list` |
| `COPILOT-DELETE-SESSION` | `WS-SESSION-ID`, rc | Delete a session (`session.delete`) |
| `COPILOT-LIST-COMMANDS` | `WS-COMMAND-CATALOG-REQ`, response, rc | Runtime command catalog (`commands.list`, experimental) |
| `COPILOT-CONSOLIDATION-PROMPT` | `WS-CONSOLIDATION-PROMPT`, response, rc | Context board consolidation prompt (`contextBoard.getConsolidationPrompt`, experimental) |
| `COPILOT-CLEAR-SETTINGS-CACHE` | response, rc | Clear cached managed settings (`managedSettings.clearCache`) |
| `COPILOT-MCP-SECRETS-SAVE` | `WS-MCP-SECRETS-REQ`, response, rc | Save an MCP credential (`mcp.secrets.save`); sets `MSQ-USED-KEYCHAIN` |
| `COPILOT-MCP-SECRETS-DELETE` | `WS-MCP-SECRETS-REQ`, response, rc | Delete an MCP credential (`mcp.secrets.delete`) |
| `COPILOT-MCP-SECRETS-DEL-SERVER` | `WS-MCP-SECRETS-REQ`, response, rc | Delete the MCP credentials indexed for a server (`mcp.secrets.deleteServer`) |
| `COPILOT-EXT-APPROVALS-GRANT` | `WS-EXT-APPROVALS-REQ`, response, rc | Persist a pending plugin extension approval (`permissions.extensionApprovals.grant`); sets `EAQ-GRANTED` |
| `COPILOT-EXT-APPROVALS-LIST` | `WS-EXT-APPROVALS-REQ`, response, rc | List plugin extension approvals (`permissions.extensionApprovals.list`) |
| `COPILOT-EXT-APPROVALS-REVOKE` | `WS-EXT-APPROVALS-REQ`, response, rc | Revoke a plugin extension approval (`permissions.extensionApprovals.revoke`); sets `EAQ-REVOKED` |

Responses are PIC X(8192) items; JSON-RPC errors set rc -1 with the message in
`WS-LAST-ERROR` (read it with `COPILOT-CLIENT-STATUS`).

### Session engine (COPILOT-SESSION-PROC.cpy)

Session management for conversations. PERFORM the paragraphs (the ones with an
`-EXIT` paragraph with `THRU`).

| Paragraph | Description |
|---|---|
| `CREATE-SESSION` | Create a new Copilot session (`session.create`, protocol 4 grouped payload) |
| `RESUME-SESSION` | Resume `WS-SESSION-ID` (`session.resume`, protocol 4 grouped payload) |
| `SEND-MESSAGE` | Send a message (`session.send`) and read events until `session.idle` or `WS-SEND-TIMEOUT-MS` (0: no limit; a timeout sets rc -2) |
| `DESTROY-SESSION` / `DETACH-SESSION` | Detach from the session (`session.detach`) |
| `SWITCH-AUTO-TIER` | Request an Auto routing tier (`session.model.switchAutoTier`) |
| `RECHECK-POLICY-HELPER` | Re-run the Policy Helper (`session.managedSettings.recheckPolicyHelper`) |
| `SET-PERMISSION-MODE` | Change the permission mode (`session.permissions.setMode`) |
| `GET-PERMISSION-CAPABILITIES` | Permission capabilities (`session.permissions.getCapabilities`) into `WS-PERMISSIONS-CAPABILITIES` |
| `CONFIGURE-PERMISSIONS` | `session.permissions.configure` with `WS-PCFG-PARAMS-JSON` |

`COPILOT-SESSION.cob` compiles the engine on its own; CALLing it only reports
how to use the copybooks.

### COPILOT-JSONRPC.cob

JSON-RPC 2.0 message construction and parsing.

| Paragraph | Description |
|---|---|
| `BUILD-REQUEST` | Build a JSON-RPC request with id |
| `BUILD-NOTIFICATION` | Build a JSON-RPC notification (no id) |
| `BUILD-CONTENT-FRAME` | Wrap message in Content-Length framing |
| `PARSE-RESPONSE` | Parse a JSON-RPC response |

### Copybooks

| File | Description |
|---|---|
| `COPILOT-TYPES.cpy` | Record layouts for all data structures (client options, session state, send options, results, tools, events, framing, protocol 4 and v3.2.0 callback records) |
| `COPILOT-VERSION.cpy` | Protocol version constants (SDK protocol 4) and SDK identity |
| `COPILOT-SESSION-OPTS.cpy` | Session options (`WS-UPSTREAM-CONFIG`, `WS-V4-SESSION-OPTIONS`, `WS-V32-SESSION-OPTIONS`) and builder work fields |
| `COPILOT-SESSION-WS.cpy` | Session engine working storage (includes `COPILOT-SESSION-OPTS.cpy`) |
| `COPILOT-SESSION-PROC.cpy` | Session engine paragraphs (includes `COPILOT-PARAMS.cpy`) |
| `COPILOT-PARAMS.cpy` | Procedure copybook with `BUILD-SESSION-PARAMS`, the protocol 4 translation layer |
| `copilot_pipe.c` | C helper that starts the CLI and frames messages over its stdin and stdout (POSIX and Windows) |

## Configuration Options

Set fields in `WS-CLIENT-OPTIONS` before calling `COPILOT-CLIENT-INIT`:

| Field | PIC | Default | Description |
|---|---|---|---|
| `WS-CLI-PATH` | X(256) | SPACES | Path to the Copilot CLI binary (`COPILOT_CLI_PATH` when blank, else `copilot` on the PATH; `.js` paths run through `node`) |
| `WS-CLI-URL` | X(256) | SPACES | Not supported (the SDK connects over stdio): a non-blank URL makes the start fail with -4 |
| `WS-AUTO-START` | 9 | 1 | Auto-start CLI on init (1=yes, 0=no) |
| `WS-GITHUB-TOKEN` | X(256) | SPACES | GitHub authentication token |

`WS-CLIENT-MODE` (`CLIENT-MODE-CODING-AGENT`, `CLIENT-MODE-EMPTY`),
`WS-CLIENT-INFO` and `WS-NETWORK-OPTIONS` are separate client records in
`COPILOT-TYPES.cpy` (see What's New in v3.0.0).

## Session Configuration

Set fields in `WS-SESSION-CONFIG` before creating a session:

| Field | PIC | Default | Description |
|---|---|---|---|
| `WS-SESS-AGENT-NAME` | X(64) | SPACES | Your agent/app name |
| `WS-SESS-AGENT-VER` | X(16) | SPACES | Your agent/app version |
| `WS-SESS-SYS-PROMPT` | X(1024) | SPACES | System prompt for the assistant |
| `WS-SESS-STREAMING` | 9 | 0 | Enable streaming (1=on, 0=off) |
| `WS-SESS-HISTORY-LEN` | 9(5) | 100 | Conversation history length |

## Recent Features (v2.4–v2.5)

The session engine (`COPILOT-SESSION-PROC.cpy`) emits camelCase wire keys for the options
added in the v2.4 and v2.5 upstream syncs. Populate the corresponding working-storage
items (`WS-UPSTREAM-CONFIG`, `WS-UPSTREAM-HANDLERS`, `WS-SEND-OPTIONS-EXT`) before
creating a session; `BUILD-CREATE-PARAMS` includes any that are set. Since v3.0.0
the session keys below are placed in their SDK protocol 4 groups (for example
`reasoningEffort` in `inference`); see What's New in v3.0.0.

### v2.5 session options

| Field | Toggle / PIC | Wire key |
|---|---|---|
| `WS-REASONING-EFFORT` | X(16) | `reasoningEffort` |
| `WS-TOOL-SEARCH` | X(1024) | `toolSearch` |
| `WS-REWIND-ENABLED` | `SET REWIND-ON` | `rewindEnabled` |
| `WS-CONTENT-EXCLUSION` | `SET CONTENT-EXCLUSION-ON` | `contentExclusion` |
| `WS-ADDITIONAL-DIRS` | X(1024) | `additionalDirectories` |
| `WS-DISABLED-MCP` | X(1024) | `disabledMcpServers` |
| `WS-GITHUB-MCP-CONFIG` | X(1024) | `githubMcpToolConfig` |
| `WS-CANVAS-PROVIDER` | X(1024) | `canvasProvider` |
| `WS-CUSTOM-AGENTS-LCL` | `SET CUSTOM-AGENTS-LOCAL-ON` | `customAgentsLocalOnly` |
| `WS-DECISION-CONTEXT` | X(1024) | `decisionContext` |
| `WS-USER-PROMPT-XFORM` | `SET USER-PROMPT-XFORM-ON` | `userPromptTransformed` |
| `WS-BUILTIN-PLUGIN-DIR` | X(1024) | `builtinPluginDirectories` |
| `WS-ARGS-SCHEMA` | X(1024) | `argsSchema` |
| `WS-IN-PROCESS` | `SET IN-PROCESS-ON` | `inProcess` |
| `WS-EXPERIMENTAL-MODE` | `SET EXPERIMENTAL-ON` | `experimentalMode` |

### v2.4 session options and handlers

| Field | Toggle / PIC | Wire key |
|---|---|---|
| `WS-ENABLE-CITATIONS` | `SET CITATIONS-ON` | `enableCitations` |
| `WS-EXCLUDED-BUILTIN` | X(1024) | `excludedBuiltinAgents` |
| `WS-MAX-AI-CREDITS` | 9(10) | `sessionLimits.maxAiCredits` |
| `WS-MEMORY-ENABLED` | `SET MEMORY-ON` | `memory` |
| `WS-OTLP-PROTOCOL` | X(16) | `otlpProtocol` |
| `WS-ENABLE-WEBSOCKET` | `SET WEBSOCKET-ON` | `enableWebSocketResponses` |
| `WS-EXP-ASSIGNMENTS` | X(1024) | `expAssignments` |
| `WS-MCP-AUTH-HANDLER` | `SET MCP-AUTH-ON` | `mcpAuthHandler` |
| `WS-BEARER-PROVIDER` | `SET BEARER-PROVIDER-ON` | `bearer_token_provider` |
| `WS-REQUEST-HANDLER` | `SET REQUEST-HANDLER-ON` | `CopilotRequestHandler` |
| `WS-POST-TOOL-USE` | `SET POST-TOOL-USE-ON` | `post_tool_use` |
| `WS-PRE-MCP-TOOL-CALL` | `SET PRE-MCP-TOOL-CALL-ON` | `pre_mcp_tool_call` |
| `WS-SEND-AGENT-MODE` | X(32) | `agentMode` |
| `WS-SEND-DISPLAY-PROMPT` | X(4096) | `displayPrompt` |

Constants: `WS-TOOL-DEFER` (`TOOL-DEFER-AUTO`/`TOOL-DEFER-NEVER`),
`WS-SECTION-PREAMBLE`/`WS-SECTION-PRESERVE`, `WS-GH-COMMIT`/`WS-GH-REPOSITORY`.

### Example

```cobol
      *    Reasoning effort and tool search
           MOVE "high" TO WS-REASONING-EFFORT
           MOVE '{"enabled":true}' TO WS-TOOL-SEARCH

      *    Session rewind and content exclusion
           SET REWIND-ON TO TRUE
           SET CONTENT-EXCLUSION-ON TO TRUE

      *    Additional workspace directories (JSON array)
           MOVE '["/data/shared","/data/reference"]'
               TO WS-ADDITIONAL-DIRS

      *    Cap AI-credit spend for the session
           MOVE 500 TO WS-MAX-AI-CREDITS

           PERFORM CREATE-SESSION THRU CREATE-SESSION-EXIT
```

## Return Codes

All operations set `WS-RETURN-CODE` with 88-level conditions:

| Code | 88-Level | Meaning |
|---|---|---|
| 0 | `RC-SUCCESS` | Operation succeeded |
| -1 | `RC-ERROR` | General error |
| -2 | `RC-TIMEOUT` | Operation timed out |
| -3 | `RC-PARSE-ERROR` | JSON parse failure |
| -4 | `RC-CONNECTION-ERROR` | CLI connection failure |

## Error Handling

```cobol
           MOVE 60000 TO WS-SEND-TIMEOUT-MS
           PERFORM SEND-MESSAGE THRU SEND-MESSAGE-EXIT

           EVALUATE TRUE
               WHEN RC-TIMEOUT
                   DISPLAY "No session.idle within the timeout"
               WHEN RESULT-HAS-ERROR
                   DISPLAY "Error: "
                       FUNCTION TRIM(WS-RESULT-ERROR-MSG)
               WHEN RC-CONNECTION-ERROR
                   DISPLAY "Not connected: "
                       FUNCTION TRIM(WS-LAST-ERROR)
               WHEN OTHER
                   DISPLAY FUNCTION TRIM(WS-RESULT-MESSAGE)
           END-EVALUATE
```

## Running Tests

```bash
make test
```

or, without make:

```bash
cd cobol
mkdir -p build
cobc -x -I src -I tests -o build/test-client tests/TEST-CLIENT.cob \
  tests/TEST-HANDLERS.cob src/COPILOT-CLIENT.cob tests/fake_pipe.c
./build/test-client
```

The unit tests link the real `COPILOT-CLIENT.cob` and session engine with a
scripted transport (`tests/fake_pipe.c`) instead of the CLI. They validate:
- Version copybook values, record defaults and 88-level condition names
- Return code value mapping and JSON-RPC message building
- Protocol 4 grouped `session.create` / `session.resume` payloads (string
  escaping, unknown keys kept at the root, create-only members dropped on
  resume, `extensionSources`, `extensionPaths`, `tools.excludedTools`, MCP
  servers with `deferTools`) and the client mode "empty" `availableTools` check
- The event path: `external_tool.requested` to
  `session.tools.handlePendingToolCall` (errors, other tools, `hasHandler`
  false, repeated requests, `external_tool.completed` before the answer's
  response, `{"success":false}`), `permission.requested` with mapped decisions,
  `elicitation.requested` and `command.execute`
- Tool progress, host policy pre-check, `session.permissions.configure`,
  `commands.list`, `contextBoard.getConsolidationPrompt`, `occurredAt`, request
  ids and the `SEND-MESSAGE` timeout

The protocol conformance client in [conformance/](conformance/README.md) runs
the shared scenarios against the real Copilot CLI.

## Cookbook

See the [cookbook/](cookbook/) directory for practical recipes:

- [Error Handling](cookbook/error-handling.md)
- [Multiple Sessions](cookbook/multiple-sessions.md)
- [Persisting Sessions](cookbook/persisting-sessions.md)
- [Tools and Skills](cookbook/tools-and-skills.md)
- [Advanced Features](cookbook/advanced-features.md)
- [Batch Processing](cookbook/batch-processing.md)

## COBOL Idioms Used

This SDK follows standard COBOL conventions:

- **IDENTIFICATION/ENVIRONMENT/DATA/PROCEDURE DIVISIONs** in every program
- **01-level records** with 05/10-level subordinates for structured data
- **88-level condition names** for boolean flags and return codes
- **PERFORM paragraphs** for modular code organization
- **STRING/UNSTRING** for JSON construction and parsing
- **CALL** for inter-module communication and callback programs
- **EVALUATE TRUE** for case/switch logic
- **COPY** for shared record layouts and the session engine (copybooks)
- A small C helper (`copilot_pipe.c`) for the CLI process and its pipes

## License

See the [LICENSE](../LICENSE) file in the repository root.
