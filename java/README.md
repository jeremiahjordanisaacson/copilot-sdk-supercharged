# GitHub Copilot Supercharged SDK for Java

Java SDK for programmatic control of GitHub Copilot CLI via JSON-RPC.

[![Build](https://github.com/jeremiahjordanisaacson/copilot-sdk-supercharged/actions/workflows/additional-sdk-tests.yml/badge.svg?branch=main)](https://github.com/jeremiahjordanisaacson/copilot-sdk-supercharged/actions/workflows/additional-sdk-tests.yml)
[![Maven Central](https://img.shields.io/maven-central/v/io.github.jeremiahjordanisaacson/copilot-sdk-supercharged)](https://central.sonatype.com/artifact/io.github.jeremiahjordanisaacson/copilot-sdk-supercharged)
[![Java 17+](https://img.shields.io/badge/Java-17%2B-blue?logo=openjdk&logoColor=white)](https://openjdk.org/)

## Requirements

- Java 17+
- Maven 3.8+ or Gradle 8+

## Installation

### Maven

```xml
<dependency>
    <groupId>io.github.jeremiahjordanisaacson</groupId>
    <artifactId>copilot-sdk-supercharged</artifactId>
    <version>3.1.1</version>
</dependency>
```

### Gradle

```groovy
implementation 'io.github.jeremiahjordanisaacson:copilot-sdk-supercharged:3.1.1'
```

## Quick Start

**📦 The upstream Java SDK is maintained in a separate repository: [`github/copilot-sdk-java`](https://github.com/github/copilot-sdk-java)**

> **Note:** This SDK is in public preview and may change in breaking ways.

```java
import com.github.copilot.CopilotClient;
import com.github.copilot.CopilotSession;
import com.github.copilot.MessageOptions;
import com.github.copilot.SessionConfig;
import com.github.copilot.Types.PermissionRequestResult;

public class QuickStart {
    public static void main(String[] args) throws Exception {
        // Spawns the `copilot` CLI found on PATH (or COPILOT_CLI_PATH).
        // Use new CopilotClientOptions().cliUrl("localhost:3000") to connect to a running server instead.
        CopilotClient client = new CopilotClient();
        try {
            client.start();

            // Approve every permission request (replace this with your own policy)
            CopilotSession session = client.createSession(new SessionConfig()
                .model("gpt-5")
                .onPermissionRequest((request, sessionId) -> PermissionRequestResult.approveOnce()));

            // Print each assistant message as it arrives
            session.on("assistant.message", event -> System.out.println(event.data.get("content")));

            // Send a message and block until the session is idle (60 second default timeout)
            session.sendAndWait(new MessageOptions("What is 2+2?"));
        } finally {
            client.stop(); // also detaches the client's sessions
        }
    }
}
```

The snippets in the rest of this README are fragments. They assume `import com.github.copilot.*;`,
`import com.github.copilot.Types.*;`, the `java.util` and `java.nio.file` imports they use, and an
existing `client` and `session`.

## Tool Progress, MCP Tool Deferral, and Extension Sources

Long-running tools can report progress, MCP servers can stay out of tool-search deferral, and hosts
can choose where a session discovers extensions. Older runtimes reject the new RPCs in this section
as unknown methods and may ignore the new session options.

### Tool Progress (experimental)

A tool handler can report progress for the running call with `invocation.reportProgress(message)`.
The SDK sends `session.tools.reportProgress` with the call's `requestId` (from the
`external_tool.requested` event), and the runtime emits a `tool.execution_progress` session event
whose `data` carries the call's `toolCallId` and the message verbatim in `progressMessage`.
Reporting is best-effort: it never throws and never fails the tool call (CLI 1.0.113 answers
method-not-found; newer runtimes implement it), and calls made after the handler returned or threw,
or after the session or client disconnected, do nothing. `reportProgress` returns once the runtime
answered the report (or the request failed), so reports reach the runtime before the tool result.

```java
Tool build = DefineTool.create("build_project")
    .description("Build the project and report each stage")
    .parameters(Map.of("type", "object", "properties", Map.of("target", Map.of("type", "string"))))
    .handler((args, invocation) -> {
        String target = (String) ((Map<?, ?>) args).get("target");
        invocation.reportProgress("Restoring packages for " + target);
        restorePackages(target);
        invocation.reportProgress("Compiling");
        return compile(target);
    })
    .build();

session.on("tool.execution_progress", event ->
    System.out.println("[" + event.data.get("toolCallId") + "] " + event.data.get("progressMessage")));
```

`ToolInvocation` also exposes the call's `requestId`, `traceparent`, `tracestate` and `agentId`
(null for the main agent).

### MCP Tool Deferral

Set `deferTools` on a local/stdio (`MCPStdioServerConfig`) or remote http/sse
(`MCPHTTPServerConfig`) server config; it is sent as `deferTools` only when set.
`Types.McpDeferTools.NEVER` (`"never"`) keeps the server's tools in the model's initial tool list
even when tool search is enabled; `Types.McpDeferTools.AUTO` (`"auto"`) lets the runtime defer them
behind tool search. Leave it unset (null) to use the runtime default. Unset MCP config fields are
omitted from the payload.

```java
CopilotSession session = client.createSession(new SessionConfig()
    .toolSearch(Map.of("enabled", true))
    .mcpServers(Map.of(
        "github", new MCPHTTPServerConfig("https://api.githubcopilot.com/mcp/").deferTools(Types.McpDeferTools.NEVER),
        "docs", new MCPStdioServerConfig("node", List.of("docs-server.js")).deferTools(Types.McpDeferTools.AUTO))));
```

### Extension Sources and Paths

`SessionConfig.extensionSources(ExtensionSources)` and `SessionConfig.extensionPaths(List<String>)`
apply to `createSession` and `resumeSession` and are sent as the root-level `extensionSources` and
`extensionPaths` keys. Neither enables extensions or grants trust, so keep your existing extension
enablement. Both require a supporting runtime.

```java
ExtensionSources sources = new ExtensionSources().plugins(false);
List<String> paths = List.of("./extensions/audit/extension.mjs");
CopilotSession session = client.createSession(new SessionConfig()
    .model("gpt-5").extensionSources(sources).extensionPaths(paths));
// Re-supply both options on resume.
client.resumeSession(session.getSessionId(), new SessionConfig().extensionSources(sources).extensionPaths(paths));
```

- `ExtensionSources` has optional `user`, `project` and `plugins` booleans; only the sources you set
  are sent. `false` excludes a source: `plugins(false)` excludes plugin extension processes. A warm
  resume cannot change source overrides.
- `extensionPaths` lists standalone `extension.mjs`, `extension.cjs` or `extension.js` modules
  supplied and trusted by the host. Relative entries resolve against the session working directory.
  The SDK sends the list whenever you set it, including an empty list (on resume `List.of()`
  removes the previously supplied entries); it is omitted when you never call `extensionPaths`.

### Host Policy Pre-Check (experimental)

`SessionConfig.hostPolicyPreCheck(new HostPolicyPreCheckOptions(policyRevision, handler))` lets the
host approve eligible path, read and custom-tool permission requests from its own policy before the
Assisted Permissions judge runs. The handler must decide without prompting or side effects:
`HostPolicyPreCheckResult.approve(revision)` lets the request proceed and
`HostPolicyPreCheckResult.defer(revision)` hands it to the normal Assisted Permissions flow. The
option is never sent in the create/resume payload: after the session opens, the SDK calls
`session.permissions.getCapabilities` and, only when the runtime reports `hostPolicyPreCheck: true`,
declares it with `session.permissions.configure`. The runtime then sends `hostPolicy.preCheck`
requests to the handler. `policyRevision` must be from 0 through 2^53 - 1. Re-supply the option on
resume; unsupported and remote runtimes ignore it.

```java
CopilotSession session = client.createSession(new SessionConfig()
    .onPermissionRequest((request, sessionId) -> PermissionRequestResult.userNotAvailable())
    .hostPolicyPreCheck(new HostPolicyPreCheckOptions(42, request ->
        isAllowedByHostPolicy(request.permissionRequest)
            ? HostPolicyPreCheckResult.approve(request.policyRevision)
            : HostPolicyPreCheckResult.defer(request.policyRevision))));

// The two RPCs are also available directly:
PermissionsCapabilities capabilities = session.getPermissionCapabilities();
session.configurePermissions(new PermissionsConfigureParams().approveAllReadPermissionRequests(true));
```

### Command Catalog and Context Board Prompt (experimental)

These server-scoped RPCs need no session. `client.listCommands()` calls `commands.list` and returns
the runtime's slash command catalog; `client.listCommands(true)` sends `includeUnavailable: true` to
add commands that need session state, authentication or a synced session, and
`listCommands(includeUnavailable, forgeAgentEnabled)` sends each flag only when it is not null.
This is not the session-scoped `session.commands.list`. `client.getContextBoardConsolidationPrompt()`
returns the runtime-owned instructions for an agent that consolidates a session context board.

```java
CommandList catalog = client.listCommands(true);
for (SlashCommandInfo command : catalog.commands) {
    System.out.println("/" + command.name + " [" + command.kind + "] " + command.description);
}

// Give this prompt to the consolidation agent your host launches.
String prompt = client.getContextBoardConsolidationPrompt();
```

Each `SlashCommandInfo` has `name`, `description`, `kind` and `allowDuringAgentExecution`, plus
optional `displayName`, `source`, `aliases`, `input` (`hint`, `choices`, `required`, `completion`,
`preserveMultilineInput`), `stopsQueueProcessing`, `availableAtSessionStart`, `cliArgsJson`,
`skillName`, `pluginName`, `experimental` and `schedulable`.

### Event `occurredAt`

`SessionEvent.occurredAt` is the envelope's optional ISO 8601 `occurredAt` string (null when absent).
It appears on copies of events recorded later, such as a sub-agent's event forwarded to its parent:
`timestamp` is when the copy was recorded and `occurredAt` is when the event happened. The other
envelope fields (`id`, `parentId`, `timestamp`, `agentId`, `ephemeral`) are filled for live events and
for `session.getMessages()` history.

```java
session.on(event -> {
    String happenedAt = event.occurredAt != null ? event.occurredAt : event.timestamp;
    System.out.println(event.type + " happened at " + happenedAt);
});
```

## What's New in v3.1.0

Parity with the Microsoft Copilot SDK 2.0.3-preview.0. The new `CopilotClient` methods below call
server-scoped RPCs that require **Copilot CLI 1.0.116 or newer**; older CLIs answer with a JSON-RPC
method-not-found error, which is thrown like any other RPC error.

### MCP secret store

Save and delete legacy MCP configuration credentials in the runtime-owned secret store
(`mcp.secrets.save`, `mcp.secrets.delete`, `mcp.secrets.deleteServer`). The secret value is never
logged. Each method has an overload that takes a `configDir` (null selects the runtime's default).

```java
Types.McpSecretsSaveResult saved = client.mcpSecretsSave("my-server-token", System.getenv("MY_SERVER_TOKEN"));
System.out.println(saved.usedKeychain ? "Stored in the OS keychain" : "Stored in the file backend");

client.mcpSecretsDelete("my-server-token");
client.mcpSecretsDeleteServer("my-server");   // every legacy credential indexed for the server
```

### Plugin extension approvals

Persist, list and revoke user-scoped approvals for installed plugin extensions
(`permissions.extensionApprovals.grant`, `list` and `revoke`). `extensionApprovalsList` and
`extensionApprovalsRevoke` have overloads that take a `sessionId` to use an attached session's
configuration profile.

```java
// Persist a pending extension permission request (its requestId) before answering it normally
Types.PermissionsExtensionApprovalsGrantResult grant = client.extensionApprovalsGrant(session.getSessionId(), requestId);
if (grant.granted) System.out.println("Approved " + grant.approval.extensionName);

for (Types.PermissionsExtensionApproval approval : client.extensionApprovalsList().approvals) {
    // extensionName, pluginName, capabilities, grantedAt, installationKey, installationLabel
    if (client.extensionApprovalsRevoke(approval.extensionName, approval.installationKey).revoked) {
        System.out.println("Revoked " + approval.extensionName);
    }
}
```

### Ask-user image attachments

When the runtime accepts images in an answer, `Types.UserInputRequest.imageAttachmentConstraints`
carries `allowedMimeTypes`, `maxBytesPerImage` and `maxCount`; it is null otherwise. The request also
exposes `requestId` and `meta` (the opaque `_meta` object) when the runtime sends them. Answer with
`new Types.UserInputResponse(answer, wasFreeform, attachments)`, where each
`Types.UserInputImageAttachment` holds base64 `data`, a `mimeType`, and an optional `description` and
`displayName` (the wire `type` is always `"image"`). Attachments are sent only when set; image-only
answers use an empty answer and `wasFreeform = true`. The runtime enforces the limits.

```java
new SessionConfig().onUserInputRequest((request, sessionId) -> {
    Types.UserInputImageAttachmentConstraints constraints = request.imageAttachmentConstraints;
    if (constraints != null && constraints.allowedMimeTypes.contains("image/png")) {
        String data = Base64.getEncoder().encodeToString(Files.readAllBytes(Path.of("screenshot.png")));
        Types.UserInputImageAttachment image = new Types.UserInputImageAttachment(data, "image/png")
            .displayName("screenshot.png");
        return new Types.UserInputResponse("", true, List.of(image));
    }
    return new Types.UserInputResponse("No screenshot available", true);
});
```

## What's New in v3.0.0

This release moves the SDK to **SDK protocol 4** (the protocol of upstream SDK 2.0).

* **Requires Copilot CLI 1.0.113 or newer.** Older CLIs are rejected at `start()` with
  `SDK protocol version mismatch: SDK supports version 4, but server reports version N.`
* **Existing options keep working.** You still configure `SessionConfig` with the same flat
  builders; the SDK translates the payload into the grouped protocol 4 shape (`inference`,
  `tools`, `permissions`, `interaction`, `events`, `agents`, `mcp`, `github`, `state`, ...)
  right before `session.create` and `session.resume`.
* **Legacy BYOK keeps working.** `SessionConfig.provider(ProviderConfig)` becomes a named
  `"default"` connection that is also the default provider, and Copilot API models are disabled
  for that session, exactly as in v1. Explicit `providers`/`defaultProvider`/`capi` win.
* **Protocol 4 tool and permission flow.** Custom tools and `onPermissionRequest` are served
  through the runtime's `external_tool.requested` and `permission.requested` events, answered
  with `session.tools.handlePendingToolCall` and `session.permissions.handlePendingPermissionRequest`.

### New in v3.0.0

```java
// Named BYOK providers and model definitions (select a model as "provider/id")
CopilotSession session = client.createSession(new SessionConfig()
    .model("gateway/chat")
    .providers(List.of(new Types.NamedProviderConfig("gateway", "https://models.example.com/v1")
        .apiKeyCommand("print-model-key")
        .wireApi("responses")))
    .models(List.of(new Types.ProviderModelConfig("gateway", "chat")
        .wireModel("my-deployment")
        .maxOutputTokens(8192)))
    .capi(new Types.CapiConfig(false)));          // BYOK-only catalog

// Use a connection for unqualified model names; defaultProvider(null) clears it on resume
new SessionConfig().model("my-deployment").defaultProvider("gateway").capi(new Types.CapiConfig(false));
```

```java
// Idempotent tools: the runtime may safely retry them
Tool lookup = DefineTool.create("lookup_order")
    .description("Look up an order by ID")
    .idempotent(true)
    .handler((args, inv) -> "shipped")
    .build();

// Client turn IDs are echoed on the turn's events
session.send(new MessageOptions("Summarize the diff").clientTurnId("turn-42"));

// Resume without emitting session.resume
client.resumeSession(sessionId, new SessionConfig().suppressResumeEvent(true));
```

```java
// Client mode: "coding-agent" (default) or "empty" (every session must pick its tools,
// and telemetry, repository hooks, cross-session memory, and similar features default off)
CopilotClient client = new CopilotClient(new CopilotClientOptions().mode(Types.ClientMode.EMPTY));
CopilotSession session = client.createSession(new SessionConfig().availableTools(List.of("view", "grep")));
```

```java
// Live shell output events
session.on(Types.ToolShellOutputData.EVENT_TYPE, event -> {
    Types.ToolShellOutputData out = Types.ToolShellOutputData.fromEvent(event);
    System.out.print(out.text);                    // out.stream is "stdout", "stderr", or null
});

// Shell authentication: answer sudo/ssh prompts from programs that shell tools run
new SessionConfig().onShellAuthenticationRequest((request, sessionId) ->
    "confirm".equals(request.inputKind)
        ? Types.ShellAuthenticationResult.accept("yes")
        : Types.ShellAuthenticationResult.cancel());

// Memory store: receive the memories the agent saves (requires memory enabled)
new SessionConfig().memory(new Types.MemoryConfiguration(true)
    .storeMemory(memory -> myStore.save(memory.subject, memory.fact)));
```

```java
// Network callbacks: proxy resolution and proxy authentication (never log credentials)
CopilotClient client = new CopilotClient(new CopilotClientOptions()
    .network(new Types.NetworkConfig()
        .scope(Types.NetworkScope.CONNECTION)
        .resolveProxy(request -> "PROXY proxy.corp.example:8080; DIRECT")
        .authenticateBasic(request -> new Types.NetworkBasicCredentials(proxyUser, proxyPassword))));
```

```java
// Policy Helper failures on create/resume, and permission-mode refusal reasons
try {
    client.createSession(new SessionConfig().permissionMode(Types.PermissionMode.MANUAL));
} catch (Exception e) {
    Types.PolicyHelperFailure failure = Types.PolicyHelperFailure.fromError(e);
    if (failure != null) System.err.println(failure.category + ": " + failure.message);
}

Types.PermissionModeResult result = session.setPermissionMode(Types.PermissionMode.ALLOW_ALL);
if (!result.success && Types.PermissionModeRefusalReason.MANAGED_POLICY.equals(result.reason)) {
    System.out.println("Blocked by managed policy; mode stays " + result.mode);
}
```

### Also available (shipped in v2.6.0)

* **Client info handshake**: `new CopilotClientOptions().clientInfo(new Types.ClientInfo("acme-portal", "2.4.0").integrationName("acme-plugin"))`.
* **Auto routing tier**: `session.setAutoTier(Types.AutoTier.BALANCE)` (sends `session.model.switchAutoTier`) or `SessionConfig.autoTier(...)`.
* **Ask-user variant**: `new SessionConfig().askUserVariant(Types.AskUserVariant.ELICITATION)`.
* **GitHub token provider**: `new SessionConfig().gitHubTokenProvider(args -> Types.GitHubTokenProviderResult.token(fetchToken(args.host), 3600))`.
* **Sandbox bypass**: `new SessionConfig().sandboxConfig(new Types.SandboxConfig(true).allowBypass(true))`.
* **Feature flag overrides**: `new SessionConfig().featureFlags(Map.of("my_flag", true))`.
* **Session detach**: `session.destroy()` sends `session.detach`, so the session can be resumed later.
* **Message source**: `new MessageOptions("Run the checks").source(Types.MessageSource.agent("planner"))`.
* **Managed settings cache clear**: `client.clearManagedSettingsCache()`.
* **Policy helper recheck**: `Map<String, Object> snapshot = session.recheckPolicyHelper();` (parse `snapshot.get("policyHelperFailure")` with `Types.PolicyHelperFailure.fromMap`).
* **Model allowlist**: `new SessionConfig().allowedModels(List.of("gpt-5", "claude-sonnet-4.5"))`.
* **OAuth client metadata URL**: `new SessionConfig().authClientIdMetadataUrl("https://example.com/oauth/client.json")`.
* **Max output tokens override**: `new SessionConfig().modelCapabilities(Map.of("limits", Map.of("max_output_tokens", 8192)))`.
* **Structured output**: `JsonNode json = session.sendAndWaitStructured("List three colors", schema);` or `new MessageOptions(prompt).responseSchema(schema)`.
* **Agent/hook directories**: `new SessionConfig().agentDirectories(List.of("./agents")).hookDirectories(List.of("./hooks"))`.
* **Working directory trust** (create only): `new SessionConfig().trustWorkingDirectory(Types.WorkingDirectoryTrust.SESSION)`.
* **Transcript recovery** (resume only): `new SessionConfig().allowTranscriptRecovery(true)`.
* **Image generation config**: `new SessionConfig().imageGeneration(new Types.ImageGenerationConfig(true).watermark(true).saveToDisk(false))`.
* **Autopilot options**: `new SessionConfig().autopilot(new Types.AutopilotOptions().continuationEnabled(true).maxContinues(3))`.
* **Subagent lifecycle hooks**: `new SessionHooks().onSubagentStart((input, id) -> Map.of("additionalContext", "Follow the style guide"))` and `.onSubagentStop(...)`.
* **BYOK API key command**: `provider.apiKeyCommand = "print-model-key";` on `ProviderConfig`, or `NamedProviderConfig.apiKeyCommand(...)`.

### Known limitations

* **AHP host**: the runtime-supervised AHP host (`startAhpHost` and the `ahp.*`/`host.*` RPC
  families) is not implemented. It is an experimental upstream surface that depends on the
  runtime's in-process hosting library.
* **Accepted but not implemented**: `CopilotClientOptions.inProcess`, `requestHandler`,
  `bearerTokenProvider` and `autoRestart` are accepted for source compatibility but have no effect:
  this SDK always spawns the CLI (or connects over TCP), does not serve the runtime's LLM inference
  or provider token callbacks, and does not restart a CLI that exits.
* **Not implemented callbacks**: auto-mode switch requests (`autoModeSwitch.request`) and system
  message transform callbacks (`systemMessage.transform`) have no Java API, so the SDK never asks the
  runtime for them.
* **Session filesystem**: `SessionFsConfig.provider` serves the text operations (`readFile`,
  `writeFile`, `appendFile`, `exists`, `stat`, `mkdir`, `readdir`, `readdirWithTypes`, `rm`,
  `rename`). The SDK does not declare the binary, byte-range or SQLite capabilities, and answers
  those requests as unsupported.
* **Legacy response format**: `MessageOptions.responseFormat(String)` is no longer sent, because
  protocol 4 rejects the string form. Use `responseSchema` for structured output and
  `SessionConfig.imageGeneration` for images. `SessionConfig.responseFormat(String)` is deprecated
  and not sent either.
* **Session-level OTLP protocol**: `SessionConfig.otlpProtocol(String)` is deprecated and not sent;
  the runtime reads the protocol from its environment, so use `CopilotClientOptions.otlpProtocol`.
* **Session-level request headers**: protocol 4 has no session option for headers, so
  `SessionConfig.requestHeaders` is sent with every `session.send`, merged under the message's own
  `MessageOptions.requestHeaders` (message values win).
* **Unverified pass-through options**: `SessionConfig.rewindEnabled` and `contentExclusion` are sent
  as root-level `rewindEnabled`/`contentExclusion` keys, which have no counterpart in the core SDKs'
  protocol 4 session options. CLI 1.0.113 accepts them, but their effect is not verified.
* **Callback cancellation**: Java callbacks receive no cancellation token. When the runtime
  cancels a shell authentication prompt or an external tool call, or the session is destroyed, the
  SDK stops waiting for the handler and interrupts its thread.

## Custom Tools

```java
Tool weatherTool = DefineTool.create("get_weather")
    .description("Get weather for a location")
    .parameters(Map.of(
        "type", "object",
        "properties", Map.of(
            "location", Map.of("type", "string", "description", "City name")
        ),
        "required", List.of("location")
    ))
    .handler((args, invocation) -> {
        Map<String, Object> argMap = (Map<String, Object>) args;
        return "72°F in " + argMap.get("location");
    })
    .build();

CopilotSession session = client.createSession(
    new SessionConfig().tools(List.of(weatherTool))
);
```

Protocol 4 delivers each call as an `external_tool.requested` session event. The SDK runs the
handler on a worker thread and answers with `session.tools.handlePendingToolCall`: the handler's
return value as `result` (a `String`, a `ToolResultObject`, or a map with `textResultForLlm`; other
objects are sent as JSON text), or its exception message as `error`. Calls for tools this session
did not register, or declared without a handler (`hasHandler: false`), are left for their owner, and
an `external_tool.completed` event cancels a handler that is still running (its thread is
interrupted). Declare a tool with a null `handler` to have it answered by another client.

## Permission Requests

Register `onPermissionRequest` to answer the runtime's permission prompts (`permission.requested`
events). With a handler the session is created with `permissions.request: true`; without one the
runtime denies custom tools without asking.

```java
CopilotSession session = client.createSession(new SessionConfig()
    .tools(List.of(weatherTool))
    .onPermissionRequest((request, sessionId) -> {
        // request.kind: "custom-tool", "read", "write", "shell", "url", "mcp", ...
        // request.details holds the complete wire request (toolName, path, url, args, ...)
        if ("custom-tool".equals(request.kind) && "get_weather".equals(request.toolName)) {
            return PermissionRequestResult.approveOnce();
        }
        return PermissionRequestResult.reject("Only get_weather is allowed");
    }));
```

The decision is sent with `session.permissions.handlePendingPermissionRequest`. Use the protocol 4
kinds in `Types.PermissionDecisionKind` (or the `PermissionRequestResult` factories):
`approve-once` (`approveOnce()`), `approve-for-session` (`approveForSession()`),
`approve-for-location` (set `approval` and `locationKey`), `reject` (`reject()` or
`reject(feedback)`) and `user-not-available` (`userNotAvailable()`). `no-result` (`noResult()`)
leaves the request unanswered for another client. The legacy values are still accepted as aliases
and mapped on the wire: `approved` becomes `approve-once`, and every denied value
(`denied-interactively-by-user`, `denied-by-rules`,
`denied-no-approval-rule-and-could-not-request-from-user`) becomes `reject`. A handler that throws or
returns null answers `user-not-available`. Requests already resolved by a permission hook
(`resolvedByHook`) are not passed to the handler.

The other interactive callbacks work the same way:

- `onElicitationRequest(context -> new ElicitationResult("accept", Map.of(...)))` answers
  `elicitation.requested` with `session.ui.handlePendingElicitation` (`accept`, `decline` or
  `cancel`; a failing handler answers `cancel`).
- `commands(List.of(new CommandDefinition("deploy", "Deploy the app", context -> ...)))` runs the
  handler for `command.execute` and answers `session.commands.handlePendingCommand` (with `error` when
  the handler throws, or `Unknown command: <name>` for commands without a handler).
- `onExitPlanModeRequest(request -> new ExitPlanModeResponse(true))` answers the runtime's
  `exitPlanMode.request`.
- `onMcpAuthRequest((request, sessionId) -> token)` answers `mcp.oauth_required` with
  `session.mcp.oauth.handlePendingRequest` (a null or empty token cancels).
- `onUserInputRequest` answers the `userInput.request` (ask_user) request.

These handlers run on SDK worker threads (not on the connection's reader thread), so they may call
session methods. Event listeners registered with `session.on` run on the reader thread: keep them
short and do not wait for RPC responses there.

### Session Idle Timeout

Configure automatic session cleanup after a period of inactivity:

```java
CopilotClient client = new CopilotClient(
    new CopilotClientOptions().sessionIdleTimeoutSeconds(300)
);
```

### SessionFs (Persistent Session Filesystem)

SessionFs provides a virtual filesystem scoped to each session, enabling persistent state across
compaction boundaries and session resumes. The client registers itself with
`sessionFs.setProvider` and answers the runtime's `sessionFs.*` requests with your
`SessionFsProvider` (each method receives the session ID). Throw `java.nio.file.NoSuchFileException`
or `java.io.FileNotFoundException` for a missing path; it is reported as `ENOENT`. The provider is
required: `createSession` and `resumeSession` throw `IllegalStateException` when `sessionFs` is set
without one.

```java
SessionFsConfig sessionFs = new SessionFsConfig();
sessionFs.initialCwd = "/repo";
sessionFs.sessionStatePath = "/tmp/state";
sessionFs.conventions = "posix";
sessionFs.provider = new MySessionFsProvider();   // implements Types.SessionFsProvider

CopilotClientOptions opts = new CopilotClientOptions().sessionFs(sessionFs);
```

### Session Metadata

Look up one session without listing all of them. Returns null when the session does not exist:

```java
SessionMetadata meta = client.getSessionMetadata("session-123");
if (meta != null) {
    // sessionId, startTime, modifiedTime, summary, isRemote, context, clientName, lastClientName
    System.out.println(meta.summary + " (started " + meta.startTime + ")");
}
```

### Skills and Sub-Agent Orchestration

Register skill directories and control sub-agent behavior:

```java
SessionConfig config = new SessionConfig()
    .skillDirectories(List.of("./skills"))
    .disabledSkills(List.of("test-skill"))
    .includeSubAgentStreamingEvents(true);
```

- `skillDirectories` - Paths to directories containing skill definitions
- `disabledSkills` - Skills to exclude from the session
- `includeSubAgentStreamingEvents` - When `true`, receive streaming events from sub-agents

## Custom Provider (BYOK)

```java
ProviderConfig provider = new ProviderConfig();
provider.type = "openai";
provider.baseUrl = "http://localhost:11434/v1";

CopilotSession session = client.createSession(
    new SessionConfig().model("llama3").provider(provider)
);
```

## Streaming

```java
CopilotSession session = client.createSession(
    new SessionConfig().streaming(true)
);

session.on("assistant.message_delta", event -> {
    System.out.print(event.data.get("deltaContent"));
});
```

## Try it with JBang

Run the Quick Start without setting up a project by using [JBang](https://www.jbang.dev/). Add these lines
to the top of `QuickStart.java`:

```java
///usr/bin/env jbang "$0" "$@" ; exit $?
//JAVA 17+
//DEPS io.github.jeremiahjordanisaacson:copilot-sdk-supercharged:3.1.1
```

Then run it:

```bash
jbang QuickStart.java
```

## API Reference

### CopilotClient

| Method | Description |
|--------|-------------|
| `start()` | Start CLI server and connect |
| `stop()` | Graceful shutdown |
| `forceStop()` | Force shutdown |
| `createSession(config)` | Create a new session |
| `resumeSession(id, config)` | Resume an existing session |
| `listSessions()` | List all sessions |
| `getSessionMetadata(id)` | Get one session's metadata (null when not found) |
| `deleteSession(id)` | Delete a session |
| `ping(message)` | Ping the server |
| `listModels()` | List available models |
| `getState()` | Get connection state |
| `listCommands([includeUnavailable[, forgeAgentEnabled]])` | Runtime slash command catalog (`commands.list`, experimental) |
| `getContextBoardConsolidationPrompt()` | Context board consolidation prompt (experimental) |
| `mcpSecretsSave(secretId, value[, configDir])` | Save an MCP credential (returns `McpSecretsSaveResult`) |
| `mcpSecretsDelete(secretId[, configDir])` | Delete an MCP credential |
| `mcpSecretsDeleteServer(serverName[, configDir])` | Delete the MCP credentials indexed for a server |
| `extensionApprovalsGrant(sessionId, requestId)` | Persist a pending plugin extension approval |
| `extensionApprovalsList([sessionId])` | List plugin extension approvals |
| `extensionApprovalsRevoke(extensionName, installationKey[, sessionId])` | Revoke a plugin extension approval |
| `on(handler)` | Subscribe to lifecycle events |

### CopilotSession

| Method | Description |
|--------|-------------|
| `send(options)` | Send a message |
| `sendAndWait(options)` | Send and wait for idle |
| `on(handler)` | Subscribe to all events |
| `on(type, handler)` | Subscribe to specific event type |
| `getMessages()` | Get conversation history |
| `abort()` | Abort current processing |
| `getPermissionCapabilities()` | `session.permissions.getCapabilities` (experimental) |
| `configurePermissions(params)` | `session.permissions.configure` (experimental) |
| `destroy()` | Destroy the session |

## Image Generation

Opt in to image generation for the session with `SessionConfig.imageGeneration`. Per-message
`imageOptions` are still forwarded; the legacy `responseFormat` string is no longer sent because
protocol 4 rejects it (use `responseSchema` for structured output).

```java
CopilotSession session = client.createSession(
    new SessionConfig().imageGeneration(new Types.ImageGenerationConfig(true).saveToDisk(false))
);
SessionEvent response = session.sendAndWait(
    new MessageOptions("Generate a sunset over mountains")
        .imageOptions(new Types.ImageOptions("1024x1024", "hd", "natural"))
);
```

## Recent Features (v2.4–v2.5)

Parity options tracking the upstream `@github/copilot` SDK. All are exposed as fluent
builders on `SessionConfig`, `CopilotClientOptions`, `MessageOptions`, and `SessionHooks`.

### v2.5.0

- **Reasoning effort** — `SessionConfig.reasoningEffort(String)` (`"low"`/`"medium"`/`"high"`/`"xhigh"`; see `Types.ReasoningEffort`).
- **Session rewind** — `SessionConfig.rewindEnabled(boolean)`; roll back to an earlier snapshot (`session.snapshot_rewind` event).
- **Additional directories** — `SessionConfig.additionalDirectories(List<String>)`; extra workspace roots the agent may read.
- **Content exclusion** — `SessionConfig.contentExclusion(boolean)`; honor repository content-exclusion rules.
- **Tool search** — `SessionConfig.toolSearch(Map<String, Object>)`; on-demand tool discovery for large tool sets.
- **Disabled MCP servers** — `SessionConfig.disabledMcpServers(List<String>)`.
- **GitHub MCP tool config** — `SessionConfig.githubMcpToolConfig(Map<String, Object>)`.
- **Canvas provider** — `SessionConfig.canvasProvider(Map<String, Object>)`.
- **Custom agents local-only** — `SessionConfig.customAgentsLocalOnly(boolean)`.
- **Experimental mode** — `SessionConfig.experimentalMode(boolean)`.
- **User-prompt-transformed hook** — `SessionHooks.onUserPromptTransformed(HookHandler)`.
- **Built-in plugin directories**: `CopilotClientOptions.builtinPluginDirectories(List<String>)` (sent with `plugins.builtin.set` after connecting).
- **In-process (FFI) transport**: `CopilotClientOptions.inProcess(boolean)` (accepted but not implemented; see Known limitations).
- **Agent factory args schema** — `Types.CustomAgentConfig.argsSchema`.
- **Permission decision context** — `Types.PermissionRequestResult.decisionContext`.

### v2.4.0

- **BYOK bearer token provider**: `CopilotClientOptions.bearerTokenProvider(BearerTokenProvider)` (`getBearerToken(ProviderTokenArgs)`; accepted but not implemented, see Known limitations).
- **HTTP request handler**: `CopilotClientOptions.requestHandler(CopilotRequestHandler)` (accepted but not implemented, see Known limitations).
- **MCP OAuth token handler** — `SessionConfig.onMcpAuthRequest(McpAuthHandler)`.
- **Session citations** — `SessionConfig.enableCitations(boolean)`.
- **Excluded built-in agents** — `SessionConfig.excludedBuiltinAgents(List<String>)`.
- **Session spending limits** — `SessionConfig.sessionLimits(SessionLimitsConfig)` (`maxAiCredits`).
- **Session memory** — `SessionConfig.memory(MemoryConfiguration)`.
- **OTLP protocol**: `CopilotClientOptions.otlpProtocol(String)` (`"http/protobuf"`/`"http/json"`), passed to the spawned CLI as `OTEL_EXPORTER_OTLP_PROTOCOL`. The session-level `SessionConfig.otlpProtocol(String)` is deprecated and not sent.
- **WebSocket responses** — `SessionConfig.enableWebSocketResponses(boolean)`.
- **Experiment assignments** — `SessionConfig.expAssignments(Map<String, Object>)`.
- **Post-tool-use / pre-MCP-tool-call hooks** — `SessionHooks.onPostToolUse(...)`, `SessionHooks.onPreMcpToolCall(...)`.
- **Per-message agent mode & display prompt** — `MessageOptions.agentMode(String)`, `MessageOptions.displayPrompt(String)`.
- **System-message sections** — `CopilotClient.SystemMessageSection.PREAMBLE` / `.PRESERVE`.
- **Tool defer policy** — `CopilotClient.ToolDefer.AUTO` / `.NEVER` (`Tool.defer`).
- **GitHub attachment variants** — `CopilotClient.GitHubAttachment.GITHUB_COMMIT` / `.GITHUB_REPOSITORY`.

### Examples

```java
// Reasoning effort — trade latency for depth on models that support it
CopilotSession session = client.createSession(
    new SessionConfig()
        .model("gpt-5")
        .reasoningEffort("high")          // "low" | "medium" | "high" | "xhigh"
);
```

```java
// Roll back to an earlier snapshot, expose extra roots, and honor content exclusion
CopilotSession session = client.createSession(
    new SessionConfig()
        .rewindEnabled(true)              // emits session.snapshot_rewind events
        .additionalDirectories(List.of("/repo/shared", "/repo/docs"))
        .contentExclusion(true)
);
```

```java
// On-demand tool discovery for large tool sets
CopilotSession session = client.createSession(
    new SessionConfig().toolSearch(Map.of("enabled", true))   // forwarded to the CLI tool-search config
);
```

```java
// Client-level options: built-in plugin directories and the spawned CLI's OTLP protocol
CopilotClient client = new CopilotClient(
    new CopilotClientOptions()
        .builtinPluginDirectories(List.of("/opt/copilot/plugins"))
        .otlpProtocol("http/protobuf")
);
```

## Testing

Unit tests drive the real `CopilotClient` against a scripted JSON-RPC server (no CLI needed):

```bash
cd java && mvn test
```

The conformance client in [`conformance/`](conformance/README.md) runs the shared protocol
scenarios against the real Copilot CLI.

## Documentation & Resources

| Resource                      | Link                                                                                                                         |
| ----------------------------- | ---------------------------------------------------------------------------------------------------------------------------- |
| **Getting Started Guide**     | [Quick Start](#quick-start)                                                                                                  |
| **API Reference (Javadoc)**   | [javadoc.io: io.github.jeremiahjordanisaacson:copilot-sdk-supercharged](https://javadoc.io/doc/io.github.jeremiahjordanisaacson/copilot-sdk-supercharged) (package `com.github.copilot`) |
| **Maven Central**             | [io.github.jeremiahjordanisaacson:copilot-sdk-supercharged](https://central.sonatype.com/artifact/io.github.jeremiahjordanisaacson/copilot-sdk-supercharged) |
| **Cookbook**                  | [Java recipes](https://github.com/jeremiahjordanisaacson/copilot-sdk-supercharged/tree/main/java/cookbook)                   |
| **Source Code**               | [java/ in copilot-sdk-supercharged](https://github.com/jeremiahjordanisaacson/copilot-sdk-supercharged/tree/main/java)        |
| **Issues & Feature Requests** | [GitHub Issues](https://github.com/jeremiahjordanisaacson/copilot-sdk-supercharged/issues)                                  |
| **Releases**                  | [GitHub Releases](https://github.com/jeremiahjordanisaacson/copilot-sdk-supercharged/releases)                              |

## Contributing

Contributions are welcome! Please see the [Contributing Guide](https://github.com/jeremiahjordanisaacson/copilot-sdk-supercharged/blob/main/CONTRIBUTING.md).

## License

MIT. See [LICENSE](https://github.com/jeremiahjordanisaacson/copilot-sdk-supercharged/blob/main/LICENSE) for details.
