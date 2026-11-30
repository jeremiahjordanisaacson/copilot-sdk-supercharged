# GitHub Copilot SDK for Nim

The Nim SDK for the GitHub Copilot CLI. Build AI-powered applications using idiomatic Nim with async/await, ref objects, templates, and the standard library.

## Requirements

- Nim >= 2.0.0
- GitHub Copilot CLI 1.0.113 or newer installed (or set `COPILOT_CLI_PATH`)

## Installation

The `copilot_sdk` package is not in the Nimble package directory yet, so install it from a clone of this repository first:

```bash
git clone https://github.com/jeremiahjordanisaacson/copilot-sdk-supercharged.git
cd copilot-sdk-supercharged/nim
nimble install
```

Then add it to your `.nimble` file:

```nim
requires "copilot_sdk >= 3.1.0"
```

## Quick Start

```nim
import std/[asyncdispatch, json]
import copilot_sdk

proc main() {.async.} =
  let client = newCopilotClient()
  await client.start()

  let session = await client.createSession(newSessionConfig(
    systemPrompt = "You are a helpful assistant.",
  ))

  let response = await session.sendAndWait(newMessageOptions("Hello!"))
  echo response.message

  client.stop()

waitFor main()
```

## What's New in v3.1.0

Parity with the Microsoft Copilot SDK 2.0.3-preview.0. The new client procedures below call server-scoped RPCs that require **Copilot CLI 1.0.116 or newer**; older CLIs answer with a JSON-RPC method-not-found error, raised as `CopilotRpcError` like any other RPC error.

### MCP secret store

Save and delete legacy MCP configuration credentials in the runtime-owned secret store. The secret value is never logged.

```nim
let saved = await client.mcpSecretsSave("my-server-token", getEnv("MY_SERVER_TOKEN"))  # optional configDir
echo(if saved.usedKeychain: "Stored in the OS keychain" else: "Stored in the file backend")

await client.mcpSecretsDelete("my-server-token")
await client.mcpSecretsDeleteServer("my-server")  # every legacy credential indexed for the server
```

### Plugin extension approvals

Persist, list and revoke user-scoped approvals for installed plugin extensions. `extensionApprovalsList` and `extensionApprovalsRevoke` take an optional `sessionId` to use an attached session's configuration profile.

```nim
# Persist a pending extension permission request before answering it normally
let grant = await client.extensionApprovalsGrant(session.sessionId, requestId)
if grant.granted and grant.approval.isSome:
  echo "Approved ", grant.approval.get().extensionName

let listed = await client.extensionApprovalsList()
for approval in listed.approvals:
  # extensionName, pluginName, capabilities, grantedAt, installationKey, installationLabel
  discard await client.extensionApprovalsRevoke(approval.extensionName, approval.installationKey)
```

### Ask-user image attachments

Set `onUserInputRequest` on the session (it sends `requestUserInput`) to answer the agent's ask_user questions with a `UserInputResponse`. When the runtime accepts images in the answer, the `UserInputRequest` carries `imageAttachmentConstraints` (`allowedMimeTypes`, `maxBytesPerImage`, `maxCount`); it is `none` otherwise. The request also exposes `requestId` and `meta` (the opaque `_meta` object) when sent. Answer with `attachments`, a seq of `UserInputImageAttachment` (base64 `data`, `mimeType`, optional `description` and `displayName`; the wire `type` is always `"image"`). Image-only answers use an empty `answer` with `wasFreeform: true`; the runtime enforces the limits.

```nim
import std/base64

let session = await client.createSession(newSessionConfig(
  onUserInputRequest = proc(req: UserInputRequest): UserInputResponse =
    let constraints = req.imageAttachmentConstraints
    if constraints.isSome and "image/png" in constraints.get().allowedMimeTypes:
      UserInputResponse(answer: "", wasFreeform: true, attachments: @[
        UserInputImageAttachment(data: encode(readFile("screenshot.png")),
                                 mimeType: "image/png", displayName: "screenshot.png")])
    else:
      UserInputResponse(answer: "No screenshot available", wasFreeform: true)
))
```

Elicitation requests pass `requestId` and the opaque `meta` (`_meta`) through to the `ElicitationContext` your `onElicitationRequest` handler receives (see [Permission and UI Handlers](#permission-and-ui-handlers)).

## What's New in v3.0.0

**SDK protocol 4.** The SDK now speaks SDK protocol 4 (`SdkProtocolVersion == 4`), which requires Copilot CLI 1.0.113 or newer. Older CLIs are rejected at `start` with an `SDK protocol version mismatch` error. Existing options keep working: you pass the same `newSessionConfig` options as before, and the SDK translates the flat payload into the grouped protocol 4 shape (`groupSessionParams`) right before `session.create` and `session.resume`. A legacy single `provider` is translated into a named `"default"` provider automatically.

New client options:

```nim
var config = newClientConfig(
  mode = cmCodingAgent,  # default; cmEmpty requires availableTools on every session
  clientInfo = ClientInfo(editorName: "my-editor", editorVersion: "1.2.0"),
)
# Network callbacks, registered with network.setProvider after connecting.
config.network = NetworkOptions(
  scope: "connection",
  resolveProxy: proc(url: string): Option[string] = some("PROXY proxy.example:8080; DIRECT"),
  authenticateBasic: proc(req: NetworkBasicAuthRequest): Option[NetworkBasicCredentials] =
    some(NetworkBasicCredentials(username: "user", password: getEnv("PROXY_PASSWORD"))),
)
let client = newCopilotClient(config)
await client.start()
await client.clearManagedSettingsCache()  # managedSettings.clearCache
```

In `cmEmpty` mode every `createSession` / `resumeSession` must pass `availableTools`, and conservative defaults (no telemetry, in-memory OAuth and embedding storage, no repository hooks, no host git operations) are applied beneath your own values:

```nim
let client = newCopilotClient(newClientConfig(mode = cmEmpty))
let session = await client.createSession(newSessionConfig(
  availableTools = some(@["view", "grep"]),
))
```

New session options (all optional named arguments of `newSessionConfig`):

```nim
let session = await client.createSession(newSessionConfig(
  model = "gateway/chat",
  askUserVariant = AskUserVariantElicitation,
  featureFlags = {"my_flag": true}.toTable,
  allowedModels = @["gpt-5", "claude-sonnet-4.5"],
  authClientIdMetadataUrl = "https://example.com/oauth/client.json",
  agentDirectories = @["./agents"],
  hookDirectories = @["./hooks"],
  trustWorkingDirectory = TrustWorkingDirectorySession,
  sandbox = some(SandboxConfig(enabled: true, allowBypass: true)),
  modelCapabilities = some(ModelCapabilitiesOverride(maxOutputTokens: 4096)),
  imageGeneration = some(ImageGenerationConfig(enabled: some(true), saveToDisk: some(false))),
  autopilot = some(AutopilotConfig(continuationEnabled: some(true), maxContinues: some(3))),
))
```

Named BYOK providers (select a registered model with `"provider/id"`), with `apiKeyCommand` for fresh keys:

```nim
let session = await client.createSession(newSessionConfig(
  model = "gateway/chat",
  providers = @[NamedProviderConfig(name: "gateway", `type`: "openai",
                                    baseUrl: "https://models.example.com/v1",
                                    apiKeyCommand: "get-model-key")],
  models = @[ProviderModelConfig(provider: "gateway", id: "chat", wireModel: "gpt-5")],
  defaultProvider = "gateway",
  capi = some(CapiConfig(enabled: some(false))),
))

# The legacy single provider still works and gains apiKeyCommand:
let legacy = await client.createSession(newSessionConfig(
  model = "my-deployment",
  provider = some(ProviderConfig(`type`: "openai", baseUrl: "https://models.example.com/v1",
                                 apiKeyCommand: "get-model-key")),
))
```

GitHub token provider (mutually exclusive with `githubToken`; unregistered when the session closes):

```nim
let session = await client.createSession(newSessionConfig(
  gitHubTokenProvider = proc(req: GitHubTokenRequest): GitHubTokenResult =
    GitHubTokenResult(accessToken: fetchToken(req.host), expiresIn: 7200),
))
```

Hooks, including the subagent lifecycle hooks (`HookSubagentStart`, `HookSubagentStop`):

```nim
var hooks = initTable[string, HookHandler]()
hooks[HookSubagentStart] = proc(input: JsonNode): JsonNode =
  echo "subagent started: ", input
  nil
hooks[HookSubagentStop] = proc(input: JsonNode): JsonNode = nil
let session = await client.createSession(newSessionConfig(hooks = hooks))
```

Shell authentication and memory store callbacks:

```nim
let session = await client.createSession(newSessionConfig(
  onShellAuthenticationRequest = proc(req: ShellAuthenticationRequest): ShellAuthenticationResponse =
    if req.program == "sudo": ShellAuthenticationResponse(accept: true, value: getEnv("SUDO_PASSWORD"))
    else: ShellAuthenticationResponse(accept: false),
  onStoreMemory = proc(memory: StoredMemory) =
    echo "remember: ", memory.subject, " = ", memory.fact
))
```

Idempotent tools, declared per session:

```nim
let lookup = newTool("lookup", "Look up a record", @[newToolParameter("id", "string", "Record id")],
  proc(params: JsonNode): string = $(%*{"id": params{"id"}.getStr()}),
  idempotent = true)
let session = await client.createSession(newSessionConfig(tools = @[lookup]))
```

Message options: source, client turn id, and structured output:

```nim
let reply = await session.send(newMessageOptions(
  "List three colors",
  source = MessageSourceSystem,          # or agentMessageSource("reviewer")
  clientTurnId = "turn-42",
  responseSchemaJson = """{"type": "object", "properties": {"colors": {"type": "array"}}}""",
))
```

Session methods:

```nim
discard await session.switchAutoTier(atBalance)        # session.model.switchAutoTier
discard await session.recheckPolicyHelper()            # session.managedSettings.recheckPolicyHelper
let modeResult = await session.setPermissionMode("yolo")
if not modeResult.success and modeResult.reason == PermissionModeRefusalManagedPolicy:
  echo "Blocked by managed policy"
await session.detach()                                 # session.detach
```

Resume options: transcript recovery and resume event suppression:

```nim
let resumed = await client.resumeSession(newResumeSessionConfig(
  "existing-session-id",
  options = newSessionConfig(tools = @[lookup]),
  allowTranscriptRecovery = true,
  disableResume = true,  # sent as suppressResumeEvent
))
```

Shell output events and Policy Helper failures:

```nim
session.on("tool.shell_output", proc(event: SessionEvent) =
  let chunk = parseShellOutputData(event.data)
  stdout.write(chunk.text)
)

try:
  discard await client.createSession(newSessionConfig())
except CopilotRpcError as e:
  let failure = e.policyHelperFailure()
  if failure.isSome:
    echo "Policy Helper: ", failure.get().message
```

### Known limitations

- The runtime-supervised AHP host (`startAhpHost`, the `ahp.*` / `host.*` RPC families) is not implemented: it is an experimental upstream surface that depends on the runtime's in-process hosting library.
- In-process native runtime hosting is not the default connection. The SDK keeps spawning the Copilot CLI over stdio (`cliUrl` remains unsupported).
- Server requests are answered synchronously on the thread that started the client, so `shellAuthentication.cancel` cannot interrupt a handler that is already running; the cancellation is acknowledged.
- The `connect` handshake is only sent when `clientInfo` is set; otherwise the SDK uses `ping` as before.

## Architecture

```
Your App --> CopilotClient --> JSON-RPC (stdio) --> Copilot CLI
                 |
                 +-- CopilotSession (conversation)
                 +-- Tools (model-callable functions)
                 +-- Permissions / UI handlers
```

The SDK spawns the Copilot CLI as a child process and communicates over JSON-RPC 2.0 with Content-Length framing (the LSP base protocol).

## Module Structure

| Module | Purpose |
|--------|---------|
| `copilot_sdk` | Main entry point, re-exports all modules |
| `copilot_sdk/client` | `CopilotClient` -- lifecycle, tools, sessions |
| `copilot_sdk/session` | `CopilotSession` -- send, events, state |
| `copilot_sdk/jsonrpc` | JSON-RPC 2.0 framing and message builders |
| `copilot_sdk/types` | All type definitions (objects, enums) |
| `copilot_sdk/tools` | Tool definition helpers and schema generation |
| `copilot_sdk/session_params` | Protocol 4 session payload translation (`groupSessionParams`) |
| `copilot_sdk/sdk_protocol_version` | `SdkProtocolVersion` (4) |

## Creating a Client

```nim
import copilot_sdk

# Default: auto-detect CLI
let client = newCopilotClient()

# Explicit CLI path
let client2 = newCopilotClient(newClientConfig(
  cliPath = "/usr/local/bin/github-copilot",
))

# With extra CLI arguments
let client3 = newCopilotClient(newClientConfig(
  extraArgs = @["--verbose"],
))
```

## Sessions

### Create a Session

```nim
let session = await client.createSession(newSessionConfig(
  systemPrompt = "You are a Nim programming expert.",
))
```

### Send and Wait

```nim
let response = await session.sendAndWait(newMessageOptions("Explain Nim templates"))
echo response.message
```

### Streaming Events

```nim
session.on("assistant.message_delta", proc(event: SessionEvent) =
  if event.data.hasKey("delta"):
    stdout.write(event.data["delta"].getStr())
)

discard await session.send(newMessageOptions("Explain generics", streaming = true))
```

### Resume a Session

```nim
let resumed = await client.resumeSession(newResumeSessionConfig(
  sessionId = "existing-session-id",
  systemPrompt = "You are a helpful assistant.",
))
```

### Session Lifecycle

```nim
await session.disconnect()  # Graceful disconnect (session.detach); the session stays resumable
await session.destroy()     # Release server resources
await session.abort()       # Abort current turn
```

`sendAndWait` waits for the `session.idle` event that ends the turn (60 seconds by default;
`timeoutMs = 0` waits forever) and returns the last assistant message plus the turn's events in
`rawEvents`. A `session.error` event raises `IOError`.

## Defining Tools

Declare tools on the session (`tools` in `newSessionConfig`) or register them on the client
before creating sessions. SDK protocol 4 declares the tools of each session in
`session.create` / `session.resume` (`tools.definitions`, with `hasHandler: true` for tools
with a handler). The runtime asks for a call with the session event `external_tool.requested`;
the SDK runs the handler and answers with `session.tools.handlePendingToolCall` (the returned
string, or an `error` when the handler raises). Calls for tools without a handler in this
client are left for the client that owns them. The runtime only runs custom tools when a
permission handler approves them, so also set `onPermissionRequest` (see
[Permission and UI Handlers](#permission-and-ui-handlers)).

### Using `defineTool` Template

```nim
import std/times

let tool = defineTool("get_time", "Returns current time", @[]):
  $now()

let session = await client.createSession(newSessionConfig(
  tools = @[tool],
  onPermissionRequest = proc(req: PermissionRequest): PermissionResult =
    PermissionResult(kind: prkApproveOnce),
))
```

### With Parameters

```nim
await client.defineTool(
  "calculate",
  "Performs basic arithmetic",
  @[
    newToolParameter("a", "number", "First operand"),
    newToolParameter("b", "number", "Second operand"),
    newToolParameter("op", "string", "Operation: add, sub, mul, div"),
  ],
  proc(params: JsonNode): string =
    let a = params["a"].getFloat()
    let b = params["b"].getFloat()
    case params["op"].getStr()
    of "add": $(%*{"result": a + b})
    of "sub": $(%*{"result": a - b})
    of "mul": $(%*{"result": a * b})
    of "div":
      if b == 0: $(%*{"error": "Division by zero"})
      else: $(%*{"result": a / b})
    else: $(%*{"error": "Unknown operation"})
)
# Tools registered on the client are declared for the sessions created or resumed afterwards.
let session = await client.createSession(newSessionConfig(
  onPermissionRequest = proc(req: PermissionRequest): PermissionResult =
    PermissionResult(kind: prkApproveOnce),
))
```

### Tool with newTool Constructor

```nim
let tool = newTool(
  "read_file",
  "Read a file from disk",
  @[newToolParameter("path", "string", "File path")],
  proc(params: JsonNode): string =
    let path = params["path"].getStr()
    try:
      $(%*{"content": readFile(path)})
    except IOError as e:
      $(%*{"error": e.msg})
)
await client.registerTool(tool)
```

A handler of type `ToolInvocationHandler` (`proc(params: JsonNode; invocation: ToolInvocation): string`,
also accepted by `newTool`) receives the `ToolInvocation` too: `sessionId`, `toolCallId`,
`requestId`, `toolName`, `arguments`, and `reportProgress` (see
[Tool progress](#tool-progress-experimental)).

## Permission and UI Handlers

Set `onPermissionRequest` on the session config. The SDK then sends `permissions.request: true`,
receives each prompt as a `permission.requested` session event, and answers it with
`session.permissions.handlePendingPermissionRequest`. Return a `PermissionResult` with an SDK
protocol 4 decision: `prkApproveOnce`, `prkApproveForSession`, `prkReject` (optional
`feedback`), `prkUserNotAvailable`, or `prkNoResult` (leave the request unanswered, for example
for another client). A handler that raises is answered with `user-not-available`; requests
already resolved by a `permissionRequest` hook are not passed to the handler. The
`PermissionRequest` carries `kind` (for example `"custom-tool"`, `"read"`, `"write"`,
`"shell"`), `requestId`, `toolCallId`, `toolName`, and the full request in `data`. Without a
permission handler the runtime denies custom tools.

```nim
let session = await client.createSession(newSessionConfig(
  onPermissionRequest = proc(req: PermissionRequest): PermissionResult =
    echo "Permission for ", req.kind, " ", req.toolName
    if req.kind in ["custom-tool", "read"]: PermissionResult(kind: prkApproveOnce)
    else: PermissionResult(kind: prkReject),
))
```

The client-wide `client.permissionHandler` (`PermissionDecision`) still works for every
session: the legacy `pdAllow` is sent as `approve-once` and `pdDeny` as `reject`. A session's
`onPermissionRequest` takes precedence.

```nim
client.permissionHandler = proc(req: PermissionRequest): PermissionDecision =
  echo "Allowing: ", req.toolName
  pdAllow

# ask_user questions, answered through the `userInput.request` callback.
# Prefer SessionConfig.onUserInputRequest, which can also answer with images.
client.userInputHandler = proc(req: UserInputRequest): string =
  echo req.question
  stdout.write("> ")
  stdin.readLine()
```

Elicitations (`elicitation.requested` events) are answered by the session's
`onElicitationRequest` (the SDK sends `interaction.requestElicitation` for you) with
`session.ui.handlePendingElicitation`: return an `ElicitationResult` with `action` `"accept"`
(and the form `content`), `"decline"`, or `"cancel"`; a handler that raises answers `cancel`.
The `ElicitationContext` carries `message`, `requestedSchema`, `mode`, `url`, `requestId`, and
`meta` (`_meta`). The client-wide `client.elicitationHandler` is not called by SDK protocol 4
runtimes and is kept only so existing code compiles.

Slash commands with handlers go in `commands` (a seq of `CommandDefinition`): they are
declared as `interaction.commands`, and a `command.execute` event runs the handler and is
answered with `session.commands.handlePendingCommand` (with `error` when the handler raises or
the command is unknown).

```nim
let session = await client.createSession(newSessionConfig(
  onElicitationRequest = proc(ctx: ElicitationContext): ElicitationResult =
    echo ctx.message
    ElicitationResult(action: "decline"),
  commands = @[CommandDefinition(name: "deploy", description: "Deploy the current branch",
    handler: proc(ctx: CommandContext) = echo "deploying ", ctx.args)],
))
```

MCP servers that need OAuth credentials from the host are handled by `onMcpAuthRequest`
(`McpAuthHandler`): after the session opens, the SDK registers interest in `mcp.oauth_required`
events (`session.eventLog.registerInterest`), calls the handler with `ProviderTokenArgs`
(`sessionId`, the server's `serverUrl`, and the requested `scopes`), and answers
`session.mcp.oauth.handlePendingRequest` with the returned access token, or `cancelled` when
the handler raises or returns an empty string.

Messages from the CLI are processed by the async dispatcher of the thread that called
`client.start` (`waitFor` / `await`), so handlers run on that thread; keep using the client
from it.

## Tool Progress, MCP Tool Deferral, and Extension Sources

These options track the Microsoft Copilot SDK 2.0.3-preview.1 through preview.5. Each is a new
named argument of `newSessionConfig` (or a new procedure) with a default that sends nothing, so
existing code is unaffected.

### Tool progress (experimental)

A tool handler that receives the `ToolInvocation` can report progress with
`invocation.reportProgress(message)`. The SDK sends `session.tools.reportProgress
{sessionId, requestId, message}` and the runtime turns it into a `tool.execution_progress`
session event (`toolCallId`, `progressMessage`; decode it with
`parseToolExecutionProgressData`). Reporting is best effort: failures, including runtimes
without the method (Copilot CLI 1.0.113 answers method-not-found), are ignored and never fail
the tool call. Calls do nothing after the handler returns (even if you kept the invocation)
and after the session disconnects.

```nim
let build = newTool("build_project", "Builds the project", @[],
  proc(params: JsonNode; invocation: ToolInvocation): string =
    invocation.reportProgress("compiling")
    # ... long-running work ...
    invocation.reportProgress("linking")
    "build succeeded")

session.on("tool.execution_progress", proc(event: SessionEvent) =
  let progress = parseToolExecutionProgressData(event.data)
  echo progress.toolCallId, ": ", progress.progressMessage
)
```

### MCP tool deferral

`mcpServerOptions` maps a server name in `mcpServersJson` to `McpServerOptions`, whose
`deferTools` is sent as that server's `deferTools`, for local (stdio) and remote (HTTP/SSE)
servers alike. `mdtNever` keeps the server's tools in the model's initial tool list even when
tool search is enabled; `mdtAuto` lets the runtime defer them behind tool search; `mdtDefault`
(the default) sends nothing and uses the runtime default.

```nim
let session = await client.createSession(newSessionConfig(
  mcpServersJson = """{"github": {"type": "http", "url": "https://api.githubcopilot.com/mcp/", "tools": ["*"]}}""",
  mcpServerOptions = {"github": McpServerOptions(deferTools: mdtNever)}.toTable,
))
```

### Extension sources and host extension paths

`extensionSources` (`some(ExtensionSources(...))`, sent as `extensionSources`) selects the
extension discovery sources `user`, `project`, and `plugins`; only the sources you set are
sent, so `plugins: some(false)` alone excludes plugin extension processes. `extensionPaths`
(`some(@[...])`, sent as `extensionPaths`) supplies standalone `extension.mjs`,
`extension.cjs`, or `extension.js` modules trusted by the host; it is sent whenever it is
`some`, including an empty list, which on resume removes previously supplied entries. Relative
paths resolve against the session working directory. Neither option enables extensions or
grants trust, warm resumes cannot change source overrides, and both require a supporting
runtime.

```nim
let session = await client.createSession(newSessionConfig(
  extensionSources = some(ExtensionSources(plugins: some(false))),
  extensionPaths = some(@["./tools/extension.mjs"]),
))
```

### Host policy pre-check (experimental)

`hostPolicyPreCheck = some(HostPolicyPreCheckOptions(policyRevision: ..., onRequest: ...))`
lets your host policy approve eligible path, read, and custom-tool requests before the
Assisted Permissions judge runs. It is never sent in the create or resume payload: after the
session opens, the SDK calls `session.permissions.getCapabilities` and, only when the runtime
reports `hostPolicyPreCheck: true`, declares the pre-check with
`session.permissions.configure`. The runtime then calls `onRequest` (`hostPolicy.preCheck`)
with a `HostPolicyPreCheckRequest`; return `hpdApprove` to let the request proceed or
`hpdDefer` to hand it to the normal Assisted Permissions flow, with the revision you decided
under. The callback must decide without prompting and without side effects. Re-supply the
option on resume; unsupported and remote runtimes ignore it. `session.getPermissionCapabilities()`
and `session.configurePermissions(%*{...})` are also available directly.

```nim
let session = await client.createSession(newSessionConfig(
  hostPolicyPreCheck = some(HostPolicyPreCheckOptions(
    policyRevision: 3,
    onRequest: proc(req: HostPolicyPreCheckRequest): HostPolicyPreCheckResult =
      let decision = if req.permissionRequest{"kind"}.getStr() == "read": hpdApprove
                     else: hpdDefer
      HostPolicyPreCheckResult(decision: decision, policyRevision: req.policyRevision),
  )),
))
```

### Runtime command catalog (experimental)

`client.listCommands(includeUnavailable = some(true))` calls the server-scoped `commands.list`
(`includeUnavailable` also lists commands that are not available right now;
`forgeAgentEnabled` is the other optional filter) and returns `{"commands": [...]}`, each entry
with `name`, `description`, `kind`, `allowDuringAgentExecution`, and optional metadata such as
`aliases` and `input`. This is the runtime's catalog, not the commands a session registers.

```nim
let catalog = await client.listCommands(includeUnavailable = some(true))
for command in catalog["commands"]:
  echo "/", command["name"].getStr(), ": ", command["description"].getStr()
```

### Context board consolidation prompt (experimental)

`client.getContextBoardConsolidationPrompt()` calls `contextBoard.getConsolidationPrompt` and
returns the runtime-owned instructions for an agent that consolidates a session context board.

### Event `occurredAt`

`SessionEvent.occurredAt` (`occurredAt`, ISO 8601) is set on copies of events recorded later,
such as a sub-agent's event forwarded to its parent: `timestamp` is when the copy was recorded
and `occurredAt` is when the event originally happened. It is empty when the runtime does not
send it. `SessionEvent.eventType` holds the event type string for every event, including types
without a `SessionEventKind` (`sekUnknown`), and `session.on` subscribes by that type.

## Per-Session Authentication

```nim
let session = await client.createSession(newSessionConfig(
  systemPrompt = "You are a helpful assistant.",
  githubToken = getEnv("GITHUB_TOKEN"),
))
```

## Session State Persistence

```nim
import std/json

# Save state
let state = session.getState()
writeFile("session.json", $state)

# Later: resume from saved session ID
let saved = parseJson(readFile("session.json"))
let resumed = await client.resumeSession(newResumeSessionConfig(
  sessionId = saved["sessionId"].getStr(),
))
```

## Error Handling

```nim
try:
  await client.start()
except IOError as e:
  echo "Connection failed: ", e.msg

try:
  let response = await session.sendAndWait(newMessageOptions("Hello"))
  echo response.message
except CatchableError as e:
  echo "Request failed: ", e.msg
finally:
  client.stop()
```

## Recent Features (v2.4–v2.5)

Recent upstream syncs added session and client options for parity with `@github/copilot-sdk`. `newSessionConfig` accepts each session option as a named argument; complex JSON-valued options use a `*Json` string field.

**v2.5 wave (`newSessionConfig` args unless noted):**

- **Reasoning effort** — `reasoningEffort` (e.g. `"minimal"`, `"low"`, `"medium"`, `"high"`, `"max"`).
- **Tool search** — `toolSearchJson` (JSON string); discover tools on demand.
- **Session rewind** — `rewindEnabled`; roll the conversation back to an earlier turn.
- **Content exclusion** — `contentExclusion`; honor rules that hide files from the agent.
- **Additional directories** — `additionalDirectories`.
- **Disabled MCP servers** — `disabledMcpServers`.
- **GitHub MCP tool config** — `githubMcpToolConfigJson`.
- **Canvas provider** — `canvasProvider`.
- **Custom agents local-only** — `customAgentsLocalOnly`.
- **Experimental mode** — `experimentalMode`.
- **Permission decision context** — `decisionContextJson` (on the permission reply).
- **Agent factory args** — `argsSchemaJson`.
- **Built-in plugin directories** — `ClientConfig.builtinPluginDirectories`.
- **In-process FFI transport** — `ClientConfig.inProcess`.

**v2.4 wave:**

- **BYOK bearer token provider** — `ClientConfig.bearerTokenProvider` (`BearerTokenProvider`, receives `ProviderTokenArgs`).
- **MCP OAuth token handler** — `onMcpAuthRequest` (`McpAuthHandler`).
- **HTTP request handler** — `ClientConfig.requestHandler` (`CopilotRequestHandler`).
- **Session citations** — `enableCitations`.
- **Excluded built-in agents** — `excludedBuiltinAgents`.
- **Session spending limits** — `sessionLimits` (`SessionLimitsConfig.maxAiCredits`).
- **OTLP telemetry protocol** — `otlpProtocol`.
- **WebSocket transport** — `enableWebSocketResponses`.
- **Session memory** — `memory` (`MemoryConfiguration`).
- **Experiment assignments** — `expAssignmentsJson`.
- **Message agent mode / display prompt** — `MessageOptions.agentMode`, `MessageOptions.displayPrompt`.
- **Tool defer loading** — `ToolDefer` (`tdAuto` / `tdNever`).
- **System-message sections** — `SystemMessageSection` (`smsPreamble` / `smsPreserve`).
- **Hook identifiers** — `HookPostToolUse`, `HookPreMcpToolCall`, `HookUserPromptTransformed`.
- **GitHub attachments** — `GitHubCommit`, `GitHubRepository`.

### Reasoning effort

```nim
let session = await client.createSession(newSessionConfig(
  reasoningEffort = "high",
))
```

### Session rewind & additional directories

```nim
let session = await client.createSession(newSessionConfig(
  rewindEnabled = true,
  additionalDirectories = @["/repo/docs", "/repo/vendor"],
))
```

### Content exclusion

```nim
let session = await client.createSession(newSessionConfig(
  contentExclusion = true,
))
```

### Tool search

```nim
let session = await client.createSession(newSessionConfig(
  toolSearchJson = """{"enabled": true}""",
))
```

### BYOK bearer token provider & in-process transport

```nim
var config = newClientConfig(cliPath = "/usr/local/bin/copilot")
config.bearerTokenProvider = proc(args: ProviderTokenArgs): string =
  fetchToken(args.sessionId)
config.inProcess = true
config.builtinPluginDirectories = @["./plugins"]
let client = newCopilotClient(config)
```

### Spending limits & citations

```nim
let session = await client.createSession(newSessionConfig(
  sessionLimits = SessionLimitsConfig(maxAiCredits: 5.0),
  enableCitations = true,
))
```

## Running Tests

```bash
cd nim
nimble test
# Or directly:
nim c -r tests/test_client.nim
```

## Running Examples

```bash
cd nim
nim c -r examples/basic_example.nim
```

## Cookbook

See the [cookbook/](cookbook/) directory for practical recipes:

- [Error Handling](cookbook/error-handling.md)
- [Multiple Sessions](cookbook/multiple-sessions.md)
- [Persisting Sessions](cookbook/persisting-sessions.md)
- [Tools and Skills](cookbook/tools-and-skills.md)
- [Advanced v2.0 Features](cookbook/advanced-features.md)

## API Summary

### Types

| Type | Description |
|------|-------------|
| `CopilotClient` | Main SDK client, manages CLI process and sessions |
| `CopilotSession` | A single conversation with event subscriptions |
| `ClientConfig` | Client configuration (CLI path, URL, args) |
| `SessionConfig` | Session creation options |
| `ResumeSessionConfig` | Session resume options |
| `MessageOptions` | Message sending options |
| `SendResult` | Response from `sendAndWait` |
| `Tool` | Tool definition with handler |
| `ToolParameter` | Single tool parameter descriptor |
| `SessionEvent` | Server event with kind and data |
| `PermissionRequest` | Permission request from server (`kind`, `requestId`, `data`, ...) |
| `PermissionResult` / `PermissionResultKind` | SDK protocol 4 permission decision for `onPermissionRequest` |
| `PermissionDecision` | Legacy allow or deny for `client.permissionHandler` |
| `ToolInvocation` | A tool call passed to a `ToolInvocationHandler`, with `reportProgress` |
| `ElicitationContext` / `ElicitationResult` | Elicitation request and answer for `onElicitationRequest` |
| `CommandDefinition` / `CommandContext` | Slash command with handler, and its invocation |
| `ExtensionSources` | Extension discovery sources (`extensionSources`) |
| `McpServerOptions` / `McpDeferTools` | Per-server MCP options such as `deferTools` |
| `HostPolicyPreCheckOptions` | Host policy pre-check callback and revision (experimental) |
| `PermissionsCapabilities` | Result of `getPermissionCapabilities` |
| `ToolExecutionProgressData` | Data of a `tool.execution_progress` event |
| `ConnectionState` | Client connection state enum |
| `ClientMode` | `cmCodingAgent` (default) or `cmEmpty` |
| `ClientInfo` | Integrating application identity for `connect` |
| `NetworkOptions` | Proxy resolution and proxy authentication callbacks |
| `NamedProviderConfig` / `ProviderModelConfig` | Named BYOK providers and their models |
| `ProviderConfig` | Legacy single BYOK provider (translated automatically) |
| `SandboxConfig` | Sandbox settings, including `allowBypass` |
| `CopilotRpcError` | JSON-RPC error with `code`, `data`, and `policyHelperFailure` |
| `PolicyHelperFailure` | Structured Policy Helper failure |
| `PermissionModeResult` | Result of `setPermissionMode`, with refusal `reason` |
| `ShellOutputData` | Data of a `tool.shell_output` event |
| `UserInputRequest` / `UserInputResponse` | ask_user question (with `imageAttachmentConstraints`) and answer (with image `attachments`) |
| `UserInputImageAttachment` | Image attached to an ask_user answer |
| `McpSecretsSaveResult` | Result of `mcpSecretsSave` (`usedKeychain`) |
| `PermissionsExtensionApproval` | A user-scoped plugin extension approval |

### Key Procedures

| Procedure | Description |
|-----------|-------------|
| `newCopilotClient` | Create a new client |
| `client.start` | Start CLI and connect (checks SDK protocol 4) |
| `client.stop` | Stop CLI and clean up |
| `client.createSession` | Create a new conversation |
| `client.resumeSession` | Resume an existing conversation |
| `client.registerTools` | Register tools declared for the sessions created afterwards |
| `client.defineTool` | Define and register a tool |
| `client.listCommands` | Runtime slash command catalog (`commands.list`, experimental) |
| `client.getContextBoardConsolidationPrompt` | Context board consolidation instructions (experimental) |
| `client.attachTransport` / `client.processMessage` | Drive the client over your own transport (advanced, tests) |
| `client.clearManagedSettingsCache` | Clear cached managed settings |
| `client.mcpSecretsSave` | Save an MCP credential in the runtime secret store |
| `client.mcpSecretsDelete` | Delete an MCP credential |
| `client.mcpSecretsDeleteServer` | Delete the MCP credentials indexed for a server |
| `client.extensionApprovalsGrant` | Persist a pending plugin extension approval |
| `client.extensionApprovalsList` | List plugin extension approvals |
| `client.extensionApprovalsRevoke` | Revoke a plugin extension approval |
| `session.send` | Send a message (non-blocking) |
| `session.sendAndWait` | Send and wait for idle |
| `session.on` | Subscribe to events |
| `session.disconnect` | Disconnect session |
| `session.detach` | Detach from a session without ending it |
| `session.switchAutoTier` | Switch the Auto routing tier |
| `session.recheckPolicyHelper` | Re-run the Policy Helper |
| `session.setPermissionMode` | Set the permission mode |
| `session.getPermissionCapabilities` | Permission capabilities (`session.permissions.getCapabilities`, experimental) |
| `session.configurePermissions` | Patch permission policy (`session.permissions.configure`, experimental) |
| `invocation.reportProgress` | Report tool progress (`session.tools.reportProgress`, experimental) |
| `session.getState` | Serialize session state |
| `groupSessionParams` | Translate a flat session payload to protocol 4 groups |
| `defineTool` (template) | Inline tool definition |
