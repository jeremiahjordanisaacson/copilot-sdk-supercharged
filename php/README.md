# GitHub Copilot Supercharged PHP SDK

PHP SDK for the GitHub Copilot CLI. Communicates with the Copilot CLI server via JSON-RPC 2.0 over stdio or TCP.

## Requirements

- PHP 8.1 or later
- The GitHub Copilot CLI installed and accessible on PATH (or provide a custom path)
- A valid GitHub Copilot subscription

## Installation

The package (`github/copilot-sdk-supercharged`) is not on Packagist yet, so install it from a clone of this repository through a Composer path repository. Clone the repository next to your project, then run this from your project directory:

```bash
composer config repositories.copilot-sdk-supercharged path ../copilot-sdk-supercharged/php
composer require "github/copilot-sdk-supercharged:*@dev"
```

Or add the same settings to your `composer.json` and run `composer update`:

```json
{
    "repositories": [
        { "type": "path", "url": "../copilot-sdk-supercharged/php" }
    ],
    "require": {
        "github/copilot-sdk-supercharged": "*@dev"
    }
}
```

The `@dev` flag is needed because a checkout of a branch has a `dev-` version.

## Quick Start

```php
<?php

require_once 'vendor/autoload.php';

use GitHub\Copilot\CopilotClient;
use GitHub\Copilot\MessageOptions;
use GitHub\Copilot\SessionConfig;
use GitHub\Copilot\SessionEvent;

// Create and start client
$client = new CopilotClient();
$client->start();

// Create a session
$session = $client->createSession(new SessionConfig(
    model: 'gpt-4',
));

// Listen for events
$session->on(function (SessionEvent $event) {
    if ($event->type === 'assistant.message') {
        echo $event->data['content'] ?? '';
    }
});

// Send a message and wait for the response
$response = $session->sendAndWait(new MessageOptions(
    prompt: 'Explain what PHP generics would look like.',
));

echo $response?->data['content'] ?? 'No response';

// Clean up
$session->destroy();
$client->stop();
```

## Tool Progress, MCP Tool Deferral, and Extension Sources

Parity with the Microsoft Copilot SDK 2.0.3-preview.1 to preview.5. Items marked experimental may change in a later release.

### Protocol 4 tool and permission dispatch

SDK protocol 4 never sends the legacy `tool.call` / `permission.request` requests. Custom tools and permission prompts arrive as broadcast session events (`external_tool.requested`, `permission.requested`), and the SDK answers them with session RPCs (`session.tools.handlePendingToolCall`, `session.permissions.handlePendingPermissionRequest`). Elicitations (`elicitation.requested`), slash commands (`command.execute`) and MCP OAuth requests (`mcp.oauth_required`) work the same way. This fixes custom tools that hung (with a permission handler) or were denied (without one). Nothing changes in your code: tools are declared with `hasHandler: true`, a permission handler sets `permissions.request: true`, and an event for a tool this session did not register is left for the connection that owns it. As before, callbacks run while the client processes messages (during a request, `sendAndWait()` or `processMessages()`); event handlers see each event before the SDK answers it.

### Tool progress (experimental)

A tool handler can report progress with `$invocation->reportProgress($message)`. The runtime turns each report into a `tool.execution_progress` session event with the call's `toolCallId` and the message in `progressMessage`.

```php
use GitHub\Copilot\SessionEvent;
use GitHub\Copilot\Tool;
use GitHub\Copilot\ToolInvocation;

$indexer = new Tool(
    name: 'index_repo',
    description: 'Index the repository',
    handler: function (mixed $args, ToolInvocation $invocation): string {
        $invocation->reportProgress('Scanning files');
        $files = glob('*.php');
        $invocation->reportProgress('Indexing ' . count($files) . ' files');
        return 'Indexed ' . count($files) . ' files';
    },
);

$session = $client->createSession(new SessionConfig(tools: [$indexer]));
$session->onEvent('tool.execution_progress', function (SessionEvent $event): void {
    echo "{$event->data['toolCallId']}: {$event->data['progressMessage']}\n";
});
```

Progress is best-effort: a failure (including a runtime without `session.tools.reportProgress`, such as CLI 1.0.113) is swallowed and never fails the tool call. After the handler returns or throws, and after the session or client disconnects, `reportProgress()` does nothing. `$invocation->requestId` is the runtime's pending request id for the call.

### MCP tool deferral

`MCPLocalServerConfig` and `MCPRemoteServerConfig` accept `deferTools:` (`'auto'` or `'never'`, also available as `ToolDefer::AUTO` / `ToolDefer::NEVER`), sent as `deferTools` only when set. `'never'` keeps the server's tools in the model's initial tool list even when tool search is enabled, `'auto'` lets the runtime defer them behind tool search, and leaving it unset uses the runtime default.

```php
$session = $client->createSession(new SessionConfig(
    mcpServers: [
        'docs' => new MCPRemoteServerConfig(tools: ['*'], type: 'http', url: 'https://example.com/mcp', deferTools: ToolDefer::NEVER),
    ],
));
```

### Extension sources and host extension paths

`extensionSources:` (an `ExtensionSources` or an array with `user`, `project` and `plugins` flags) selects the extension discovery sources; only the flags you set are sent, so `plugins: false` excludes plugin extension processes. `extensionPaths:` supplies standalone `extension.mjs` / `extension.cjs` / `extension.js` modules trusted by the host. Both are root-level options of `SessionConfig` and `ResumeSessionConfig`. `extensionPaths` is sent whenever you supply it, including an empty array, which on resume removes previously supplied paths; leave it `null` to keep them.

```php
use GitHub\Copilot\ExtensionSources;

$session = $client->createSession(new SessionConfig(
    extensionSources: new ExtensionSources(plugins: false),
    extensionPaths: ['tools/extension.mjs'],
));
```

Neither option enables extensions nor grants trust. Relative paths resolve against the session working directory, warm resumes cannot change source overrides, and both require a runtime that supports them.

### Host policy pre-check (experimental)

`hostPolicyPreCheck:` registers a non-prompting host policy callback that the runtime may call before the Assisted Permissions judge for eligible path, read and custom-tool requests. The callback receives a `HostPolicyPreCheckRequest` (`sessionId`, `requestId`, `permissionRequest`, `promptRequest`, `agentMode`, `policyRevision`) and returns a `HostPolicyPreCheckResult` (or an array with `decision` and `policyRevision`). It must decide without prompting or side effects: `'approve'` lets the request proceed, `'defer'` hands it to the normal Assisted Permissions flow.

```php
use GitHub\Copilot\HostPolicyPreCheckDecision;
use GitHub\Copilot\HostPolicyPreCheckOptions;
use GitHub\Copilot\HostPolicyPreCheckRequest;
use GitHub\Copilot\HostPolicyPreCheckResult;

$session = $client->createSession(new SessionConfig(
    hostPolicyPreCheck: new HostPolicyPreCheckOptions(
        policyRevision: 1, // 0 through 2^53 - 1
        onRequest: fn (HostPolicyPreCheckRequest $request) => new HostPolicyPreCheckResult(
            ($request->permissionRequest['kind'] ?? null) === 'read'
                ? HostPolicyPreCheckDecision::APPROVE
                : HostPolicyPreCheckDecision::DEFER,
            $request->policyRevision,
        ),
    ),
));
```

The option is never sent in the session payload. After the session is created or resumed, the SDK calls `session.permissions.getCapabilities` and, only when the runtime reports `hostPolicyPreCheck: true`, declares the callback with `session.permissions.configure`; errors from either call make `createSession()` / `resumeSession()` throw. Re-supply the option on resume. Unsupported and remote runtimes ignore it. The same RPCs are available directly as `$session->getPermissionCapabilities()` (returns `PermissionsCapabilities`) and `$session->configurePermissions($params)` (a `PermissionsConfigureParams` or an array with wire keys).

### Runtime command catalog (experimental)

`$client->listCommands()` returns the runtime's built-in slash commands without a session, as `SlashCommandInfo[]` (`name`, `description`, `kind`, `allowDuringAgentExecution`, `aliases`, `input`, ...). By default, commands that need session state, authentication or a synced session are omitted; `includeUnavailable: true` returns the complete catalog and its argument grammar. Presentation flags never grant execution permissions.

```php
foreach ($client->listCommands(includeUnavailable: true) as $command) {
    echo "/{$command->name} - {$command->description}\n";
}
```

### Context board consolidation prompt (experimental)

`$client->getContextBoardConsolidationPrompt()` returns the runtime-owned instructions (a string) for an agent that consolidates a session context board, so hosts that launch such an agent do not copy runtime instructions. Runtimes without it throw `JsonRpcException` (method not found).

### Event `occurredAt`

`SessionEvent::$occurredAt` (ISO 8601) is set on copies of events recorded later, such as a sub-agent's event forwarded to its parent: `$timestamp` is when the copy was recorded and `$occurredAt` is when the event originally happened. It is `null` for other events.

## What's New in v3.1.0

Parity with the Microsoft Copilot SDK 2.0.3-preview.0. The new client methods below call server-scoped RPCs that require **Copilot CLI 1.0.116 or newer**; older CLIs answer with a JSON-RPC method-not-found error, thrown as `JsonRpcException` like any other RPC error.

### MCP secret store

Save and delete legacy MCP configuration credentials in the runtime-owned secret store. The secret value is never logged.

```php
$result = $client->mcpSecretsSave('my-server-token', getenv('MY_SERVER_TOKEN')); // optional configDir:
echo $result->usedKeychain ? "Stored in the OS keychain\n" : "Stored in the file backend\n";

$client->mcpSecretsDelete('my-server-token');
$client->mcpSecretsDeleteServer('my-server'); // every legacy credential indexed for the server
```

### Plugin extension approvals

Persist, list and revoke user-scoped approvals for installed plugin extensions. `extensionApprovalsList()` and `extensionApprovalsRevoke()` take an optional `sessionId:` to use an attached session's configuration profile.

```php
// Persist a pending extension permission request before answering it normally
$grant = $client->extensionApprovalsGrant($session->sessionId, $requestId);
if ($grant->granted) {
    echo "Approved {$grant->approval->extensionName}\n";
}

foreach ($client->extensionApprovalsList()->approvals as $approval) {
    // extensionName, pluginName, capabilities, grantedAt, installationKey, installationLabel
    $client->extensionApprovalsRevoke($approval->extensionName, $approval->installationKey);
}
```

### Ask-user image attachments

When the runtime accepts images in an answer, the `UserInputRequest` carries `imageAttachmentConstraints` (a `UserInputImageAttachmentConstraints` with `allowedMimeTypes`, `maxBytesPerImage` and `maxCount`); it is `null` otherwise. The request also exposes `requestId` and `meta` (the opaque `_meta` object) when sent. Answer with `attachments:`, a list of `UserInputImageAttachment` (base64 `data`, `mimeType`, optional `description` and `displayName`; the wire `type` is always `"image"`). Image-only answers use `answer: ''` and `wasFreeform: true`; the runtime enforces the limits.

```php
use GitHub\Copilot\UserInputImageAttachment;
use GitHub\Copilot\UserInputRequest;
use GitHub\Copilot\UserInputResponse;

$session = $client->createSession(new SessionConfig(
    onUserInputRequest: function (UserInputRequest $request, array $context): UserInputResponse {
        $constraints = $request->imageAttachmentConstraints;
        if ($constraints !== null && in_array('image/png', $constraints->allowedMimeTypes, true)) {
            $image = new UserInputImageAttachment(
                data: base64_encode(file_get_contents('screenshot.png')),
                mimeType: 'image/png',
                displayName: 'screenshot.png',
            );
            return new UserInputResponse(answer: '', wasFreeform: true, attachments: [$image]);
        }
        return new UserInputResponse(answer: 'No screenshot available', wasFreeform: true);
    },
));
```

## What's New in v3.0.0

This release speaks **SDK protocol v4**, the protocol of the Microsoft Copilot SDK 2.0 runtime. It requires **Copilot CLI 1.0.113 or newer**; older CLIs are rejected by `start()` with an `SDK protocol version mismatch` error.

Existing options keep working: you keep passing the same `SessionConfig` / `ResumeSessionConfig` arguments, and the SDK translates them into the grouped v4 wire payload (for example `streaming` becomes `events.streaming` and `onPermissionRequest` becomes `permissions.request`). A legacy single `provider` (BYOK) is translated into a named `"default"` provider with Copilot API models disabled, matching v1 behavior.

### Named BYOK providers

```php
use GitHub\Copilot\CapiConfig;
use GitHub\Copilot\NamedProviderConfig;
use GitHub\Copilot\ProviderModelConfig;
use GitHub\Copilot\ResumeSessionConfig;

$gateway = new NamedProviderConfig(
    name: 'gateway',
    baseUrl: 'https://models.example.com/v1',
    type: 'openai',
    apiKeyCommand: 'print-model-key',
);

$session = $client->createSession(new SessionConfig(
    model: 'gateway/chat',
    providers: [$gateway],
    models: [new ProviderModelConfig(provider: 'gateway', id: 'chat', modelId: 'gpt-4o', maxOutputTokens: 4096)],
    capi: new CapiConfig(enabled: false), // BYOK-only catalog
));

// Route unqualified model names through a connection, then clear it again on resume
$session = $client->createSession(new SessionConfig(
    model: 'deployment',
    providers: [$gateway],
    defaultProvider: 'gateway',
    capi: ['enabled' => false],
));
$client->resumeSession($session->sessionId, new ResumeSessionConfig(
    model: 'gpt-5.4',
    capi: ['enabled' => true],
    clearDefaultProvider: true,
));
```

### Idempotent tools

```php
$tool = DefineTool::create('lookup_order')
    ->description('Look up an order')
    ->idempotent()
    ->handler(fn ($args) => "Order {$args['id']} shipped")
    ->build();
```

### Client turn IDs

```php
$session->sendAndWait(new MessageOptions(prompt: 'Summarize the diff', clientTurnId: 'turn-42'));
```

### Client mode

`mode: 'coding-agent'` (the default) keeps today's behavior. `mode: 'empty'` requires every session to set `availableTools` and applies conservative defaults (no telemetry, in-memory OAuth and embedding storage, no cross-session store or memory, no on-demand instruction discovery, repository hooks or host git operations). Values you pass win. `'copilot-cli'` is accepted as an alias of `'coding-agent'`.

```php
use GitHub\Copilot\ClientMode;

$client = new CopilotClient(new CopilotClientOptions(mode: ClientMode::EMPTY));
$session = $client->createSession(new SessionConfig(model: 'gpt-5.4', availableTools: ['view']));
```

### Shell output events

```php
use GitHub\Copilot\ShellOutputData;

$session->onEvent(ShellOutputData::EVENT_TYPE, function (SessionEvent $event) {
    $chunk = ShellOutputData::fromArray($event->data);
    echo $chunk->text; // $chunk->stream is "stdout", "stderr" or null (stdout)
});
```

### Shell authentication

Answer credential prompts from shell programs (for example `git` asking for a password). Failures and malformed answers cancel; the answer is never logged.

```php
use GitHub\Copilot\ShellAuthenticationRequest;
use GitHub\Copilot\ShellAuthenticationResponse;

$session = $client->createSession(new SessionConfig(
    onShellAuthenticationRequest: function (ShellAuthenticationRequest $request, array $ctx) {
        // $request->program, ->prompt, ->inputKind ("secret", "text" or "confirm"), ->command, ->cwd
        return ShellAuthenticationResponse::accept(fetchSecret($request->program));
    },
));
```

### Memory store

```php
use GitHub\Copilot\StoredMemory;

$session = $client->createSession(new SessionConfig(
    storeMemory: function (StoredMemory $memory, array $ctx): void {
        saveMemory($memory->subject, $memory->fact);
    },
));
```

### Network callbacks

Resolve proxies and answer proxy authentication challenges from your application. Tokens and passwords are never logged.

```php
use GitHub\Copilot\NetworkAuthenticateBasicRequest;
use GitHub\Copilot\NetworkConfig;
use GitHub\Copilot\NetworkResolveProxyRequest;
use GitHub\Copilot\NetworkScope;

$client = new CopilotClient(new CopilotClientOptions(
    network: new NetworkConfig(
        scope: NetworkScope::RUNTIME,
        resolveProxy: fn (NetworkResolveProxyRequest $r) => str_starts_with($r->url, 'https://internal')
            ? 'DIRECT'
            : 'PROXY proxy.example:8080',
        authenticateBasic: fn (NetworkAuthenticateBasicRequest $r) => $r->previousRejected
            ? null
            : ['username' => 'svc', 'password' => getenv('PROXY_PASSWORD')],
    ),
));
```

### Policy helper failures

```php
use GitHub\Copilot\JsonRpcException;

try {
    $client->createSession(new SessionConfig(model: 'gpt-5.4'));
} catch (JsonRpcException $e) {
    $failure = $e->getPolicyHelperFailure();
    if ($failure !== null) {
        error_log("Policy helper failed ({$failure->category}, {$failure->failureMode}): {$failure->message}");
    }
    throw $e;
}
```

### Permission mode refusal reason

```php
use GitHub\Copilot\PermissionMode;
use GitHub\Copilot\PermissionModeRefusalReason;

$result = $session->setPermissionMode(PermissionMode::ALLOW_ALL);
if ($result->reason === PermissionModeRefusalReason::MANAGED_POLICY) {
    error_log('Blocked by managed policy');
}
```

The v2.6.0 features (client info, Auto routing tier, ask-user variant, GitHub token provider, sandbox bypass, feature flags, session detach, message source, managed settings cache clear, policy helper recheck, model allowlist, OAuth client metadata URL, max output tokens override, structured output, agent and hook directories, working directory trust, transcript recovery, image generation config, Autopilot options, subagent lifecycle hooks and BYOK `apiKeyCommand`) are unchanged and are sent in their v4 groups.

### Known limitations

* The runtime-supervised AHP host (`startAhpHost`, `ahp.*` / `host.*` RPC families) is not available: it is an experimental upstream surface that depends on the runtime's in-process hosting library.
* In-process runtime hosting is not the default connection: the PHP SDK keeps spawning the CLI (or connecting over TCP with `cliUrl`).
* PHP is single-threaded, so server callbacks (tools, permissions, elicitations, slash commands, MCP OAuth, shell authentication, memory store and network callbacks) are answered only while the client processes messages: during a request, `sendAndWait()`, or `processMessages()`. A `shellAuthentication.cancel` that arrives while your handler runs is applied when the handler returns, and the prompt then answers `cancel`.
* On Windows, PHP cannot wait on `proc_open()` pipes with a timeout, so the stdio transport is not reliable there: spawn the CLI with `useStdio: false` (TCP), as the conformance client does. Linux and macOS support both transports.

## Architecture

The SDK follows the same patterns as all other SDKs in this repository (40 languages supported):

```
CopilotClient
  |-- spawns CLI process (--headless --no-auto-update --stdio)
  |-- JsonRpcClient (Content-Length header framing)
  |     |-- sends requests (session.create, session.send, ping, etc.)
  |     |-- receives notifications (session.event, session.lifecycle)
  |     |-- handles server requests (userInput.request, hooks.invoke, hostPolicy.preCheck, etc.)
  |-- CopilotSession[]
        |-- event handlers
        |-- answers broadcast request events (external_tool.requested, permission.requested,
        |   elicitation.requested, command.execute, mcp.oauth_required) with session RPCs
        |-- permission / user input / hooks handlers
```

### Protocol

Messages use JSON-RPC 2.0 with Content-Length header framing (Language Server Protocol style):

```
Content-Length: 123\r\n
\r\n
{"jsonrpc":"2.0","id":1,"method":"ping","params":{}}
```

The SDK protocol version (currently `4`) is verified on startup through the `connect` handshake (falling back to `ping` on older servers).

## API Reference

### CopilotClient

The main entry point. Manages the connection to the CLI server and provides session management.

```php
use GitHub\Copilot\CopilotClient;
use GitHub\Copilot\CopilotClientOptions;
use GitHub\Copilot\LogLevel;

// Default options - spawns CLI server using stdio
$client = new CopilotClient();

// Custom options
$client = new CopilotClient(new CopilotClientOptions(
    cliPath: '/usr/local/bin/copilot',
    logLevel: LogLevel::Debug,
    useStdio: true,
));

// Connect to an existing server
$client = new CopilotClient(new CopilotClientOptions(
    cliUrl: 'localhost:3000',
));

// Authenticate with a token
$client = new CopilotClient(new CopilotClientOptions(
    githubToken: 'ghp_...',
));
```

#### Methods

| Method | Description |
|--------|-------------|
| `start()` | Start the CLI server and connect |
| `stop(): string[]` | Gracefully stop, returns any cleanup errors |
| `forceStop()` | Force stop without cleanup |
| `createSession(SessionConfig): CopilotSession` | Create a new session |
| `resumeSession(string, ResumeSessionConfig): CopilotSession` | Resume existing session |
| `getState(): ConnectionState` | Get connection state |
| `ping(string): PingResponse` | Ping the server |
| `getStatus(): GetStatusResponse` | Get CLI version/protocol info |
| `getAuthStatus(): GetAuthStatusResponse` | Get authentication status |
| `listModels(): ModelInfo[]` | List available models (cached) |
| `getLastSessionId(): ?string` | Get most recent session ID |
| `deleteSession(string)` | Delete a session from disk |
| `listSessions(): SessionMetadata[]` | List all sessions |
| `getForegroundSessionId(): ?string` | Get foreground session (TUI mode) |
| `setForegroundSessionId(string)` | Set foreground session (TUI mode) |
| `clearManagedSettingsCache()` | Clear cached managed (enterprise policy) settings |
| `mcpSecretsSave(string, string, ?string): McpSecretsSaveResult` | Save an MCP credential (secret id, value, optional config dir) |
| `mcpSecretsDelete(string, ?string)` | Delete an MCP credential |
| `mcpSecretsDeleteServer(string, ?string)` | Delete the MCP credentials indexed for a server |
| `extensionApprovalsGrant(string, string): PermissionsExtensionApprovalsGrantResult` | Persist a pending plugin extension approval (session id, request id) |
| `extensionApprovalsList(?string): PermissionsExtensionApprovalsListResult` | List plugin extension approvals |
| `extensionApprovalsRevoke(string, string, ?string): PermissionsExtensionApprovalsRevokeResult` | Revoke a plugin extension approval |
| `listCommands(?bool, ?bool): SlashCommandInfo[]` | Runtime slash command catalog (experimental; includeUnavailable, forgeAgentEnabled) |
| `getContextBoardConsolidationPrompt(): string` | Context board consolidation prompt (experimental) |
| `onLifecycle(callable): callable` | Subscribe to all lifecycle events |
| `onLifecycleEvent(string, callable): callable` | Subscribe to specific lifecycle event |
| `processMessages(float)` | Process pending server messages |

### CopilotSession

Represents a conversation session. Created via `CopilotClient::createSession()`.

```php
use GitHub\Copilot\SessionConfig;
use GitHub\Copilot\MessageOptions;

$session = $client->createSession(new SessionConfig(
    model: 'gpt-4',
    tools: [$myTool],
    streaming: true,
    workingDirectory: '/path/to/project',
));
```

#### Methods

| Method | Description |
|--------|-------------|
| `send(MessageOptions): string` | Send a message, returns message ID |
| `sendAndWait(MessageOptions, float): ?SessionEvent` | Send and wait for idle |
| `on(callable): callable` | Subscribe to all events |
| `onEvent(string, callable): callable` | Subscribe to specific event type |
| `getMessages(): SessionEvent[]` | Get conversation history |
| `setAutoTier(?string): array` | Change the Auto routing preference |
| `setPermissionMode(string): PermissionModeSetResult` | Change the permission mode |
| `getPermissionCapabilities(): PermissionsCapabilities` | Permission capabilities (experimental) |
| `configurePermissions(PermissionsConfigureParams\|array): array` | Patch the permission policy (experimental) |
| `recheckPolicyHelper(): array` | Re-run the managed-settings policy helper |
| `destroy()` | Detach from the session (state is kept for resume) |
| `abort()` | Abort current processing |

#### Session Events

Events received from the server include:

| Event Type | Description |
|------------|-------------|
| `assistant.message` | Final assistant response |
| `assistant.message_delta` | Streaming response chunk |
| `assistant.reasoning_delta` | Streaming reasoning chunk |
| `session.idle` | Session finished processing |
| `session.error` | Session error |
| `session.resume` | Session resumed |
| `tool.execution_start` | Tool execution started |
| `tool.execution_progress` | Tool progress (`toolCallId`, `progressMessage`) |
| `tool.execution_complete` | Tool execution completed |

### Defining Tools

Tools allow the LLM to call custom functions. Use the `DefineTool` builder:

```php
use GitHub\Copilot\DefineTool;
use GitHub\Copilot\ToolInvocation;

// Builder pattern
$tool = DefineTool::create('get_weather')
    ->description('Get weather for a location')
    ->parameters([
        'type' => 'object',
        'properties' => [
            'location' => [
                'type' => 'string',
                'description' => 'City name',
            ],
        ],
        'required' => ['location'],
    ])
    ->handler(function (mixed $args, ToolInvocation $invocation): string {
        return "Sunny, 72F in {$args['location']}";
    })
    ->build();

// Simple helper
$tool = DefineTool::simple(
    name: 'get_weather',
    description: 'Get weather for a location',
    parameters: [...],
    handler: fn($args) => "Sunny, 72F",
);
```

Tool handlers can return:
- `string` - wrapped as a successful result
- `ToolResultObject` - passed through directly
- `array` with `textResultForLlm` + `resultType` - passed through
- Any other value - JSON-encoded as success
- Exceptions in `DefineTool` handlers are caught and returned as failure results (details hidden from LLM); a plain `Tool` handler that throws fails the call with the exception message

The `ToolInvocation` passed to the handler carries `sessionId`, `toolCallId`, `toolName`, `arguments`, `requestId`, `traceparent` / `tracestate` and `reportProgress()` (see [Tool progress](#tool-progress-experimental)). A `Tool` without a handler is declared with `hasHandler: false` and left for the consumer of the `external_tool.requested` event.

### Permission Handling

When the agent needs permission for operations (file writes, shell commands, etc.), the runtime broadcasts a `permission.requested` session event and the SDK answers it with `session.permissions.handlePendingPermissionRequest`:

```php
use GitHub\Copilot\PermissionKind;
use GitHub\Copilot\PermissionRequest;
use GitHub\Copilot\PermissionRequestResult;

$session = $client->createSession(new SessionConfig(
    onPermissionRequest: function (PermissionRequest $request, array $context): PermissionRequestResult {
        // $context: sessionId, requestId, and when sent promptRequest, agentMode, permissionMode, ...
        // Auto-approve reads, reject everything else
        if ($request->kind === 'read') {
            return new PermissionRequestResult(kind: PermissionKind::APPROVE_ONCE);
        }
        return new PermissionRequestResult(kind: PermissionKind::REJECT, feedback: 'Only reads are allowed');
    },
));
```

Permission result kinds (`PermissionKind` constants):

| Constant | Wire `kind` | Meaning |
|---|---|---|
| `APPROVE_ONCE` | `approve-once` | Approve this request only |
| `APPROVE_FOR_SESSION` | `approve-for-session` | Approve and remember for the session |
| `APPROVE_FOR_LOCATION` | `approve-for-location` | Approve and persist for the project location (array form with `approval` and `locationKey`) |
| `REJECT` | `reject` | Reject, with optional `feedback` |
| `USER_NOT_AVAILABLE` | `user-not-available` | No user could answer |
| `NO_RESULT` | (not sent) | Leave the request unanswered, for example for another client |

The legacy values remain accepted as aliases and are mapped on the wire: `'approved'` (`PermissionKind::APPROVED`) is sent as `approve-once`, and `'denied-by-rules'`, `'denied-no-approval-rule-and-could-not-request-from-user'`, `'denied-interactively-by-user'` (any `denied-*` value) are sent as `reject`. If the handler throws, the SDK answers `user-not-available`. Requests already resolved by a permission hook are not passed to the handler.

### Slash Commands and Elicitation

Register slash commands with handlers and answer elicitation (form or URL) requests:

```php
use GitHub\Copilot\CommandContext;
use GitHub\Copilot\CommandDefinition;
use GitHub\Copilot\ElicitationContext;
use GitHub\Copilot\ElicitationResult;

$session = $client->createSession(new SessionConfig(
    commands: [
        new CommandDefinition(
            name: 'deploy',
            description: 'Deploy the current project',
            handler: function (CommandContext $context): void {
                echo "Deploying {$context->args}\n";
            },
        ),
    ],
    onElicitationRequest: fn (ElicitationContext $context) => new ElicitationResult(
        action: 'accept',
        content: ['environment' => 'staging'],
    ),
));
```

A command handler that throws answers the command with its error; a command without a handler is answered with `Unknown command: <name>`. An elicitation handler returns `action` `'accept'` (with `content`), `'decline'` or `'cancel'`; if it throws, the SDK answers `cancel`.

`onMcpAuthRequest:` handles MCP OAuth requests (`mcp.oauth_required`): it receives a `McpAuthRequest` (`serverName`, `serverUrl`, `reason`, ...) and a `['sessionId' => ...]` context and returns an access token string, `['accessToken' => ..., 'tokenType' => ..., 'expiresIn' => ...]`, `['kind' => 'cancelled']`, or `['kind' => 'runtimeRefresh']` for a refresh request with `runtimeRefreshSupported`. Anything else cancels the request.

### User Input Handling

Enable the `ask_user` tool so the agent can ask questions:

```php
use GitHub\Copilot\UserInputRequest;
use GitHub\Copilot\UserInputResponse;

$session = $client->createSession(new SessionConfig(
    onUserInputRequest: function (UserInputRequest $request, array $context): UserInputResponse {
        echo "Agent asks: {$request->question}\n";
        $answer = readline('> ');
        return new UserInputResponse(answer: $answer, wasFreeform: true);
    },
));
```

### Session Hooks

Hooks allow intercepting session lifecycle events:

```php
use GitHub\Copilot\SessionHooks;

$session = $client->createSession(new SessionConfig(
    hooks: new SessionHooks(
        onPreToolUse: function (mixed $input, array $context): ?array {
            echo "About to use tool: {$input['toolName']}\n";
            return ['permissionDecision' => 'allow'];
        },
        onPostToolUse: function (mixed $input, array $context): ?array {
            echo "Tool completed: {$input['toolName']}\n";
            return null;
        },
        onSessionStart: function (mixed $input, array $context): ?array {
            echo "Session started\n";
            return null;
        },
    ),
));
```

### MCP Server Configuration

Add MCP (Model Context Protocol) servers to a session:

```php
use GitHub\Copilot\MCPLocalServerConfig;
use GitHub\Copilot\MCPRemoteServerConfig;

$session = $client->createSession(new SessionConfig(
    mcpServers: [
        'my-local-server' => new MCPLocalServerConfig(
            tools: ['*'],
            command: 'node',
            args: ['./my-mcp-server.js'],
        ),
        'my-remote-server' => new MCPRemoteServerConfig(
            tools: ['tool1', 'tool2'],
            type: 'http',
            url: 'https://my-mcp-server.example.com',
        ),
    ],
));
```

### Session Idle Timeout

Configure automatic session cleanup after a period of inactivity:

```php
$client = new CopilotClient(['sessionIdleTimeoutSeconds' => 300]);
```

### SessionFs (Persistent Session Filesystem)

SessionFs provides a virtual filesystem scoped to each session, enabling persistent state across compaction boundaries and session resumes.

```php
$client = new CopilotClient([
    'sessionFs' => [
        'initialCwd' => '/repo',
        'sessionStatePath' => '/tmp/state',
        'conventions' => 'posix',
    ],
]);
```

### Session Metadata

Retrieve metadata about a session (model, creation time, status):

```php
$meta = $client->getSessionMetadata('session-123');
```

### Skills and Sub-Agent Orchestration

Register skill directories and control sub-agent behavior:

```php
$session = $client->createSession([
    'skillDirectories' => ['./skills'],
    'disabledSkills' => ['test-skill'],
    'includeSubAgentStreamingEvents' => true,
]);
```

- `skillDirectories` - Paths to directories containing skill definitions
- `disabledSkills` - Skills to exclude from the session
- `includeSubAgentStreamingEvents` - When `true`, receive streaming events from sub-agents

### Custom Providers (BYOK)

Use your own API endpoint instead of the Copilot API:

```php
use GitHub\Copilot\ProviderConfig;

$session = $client->createSession(new SessionConfig(
    provider: new ProviderConfig(
        baseUrl: 'https://api.openai.com/v1',
        apiKey: 'sk-...',
        type: 'openai',
    ),
));
```

### Session Lifecycle Events

Monitor session creation, deletion, and state changes (useful in TUI+server mode):

```php
// All lifecycle events
$unsubscribe = $client->onLifecycle(function ($event) {
    echo "Lifecycle: {$event->type} for session {$event->sessionId}\n";
});

// Specific event type
$unsubscribe = $client->onLifecycleEvent('session.created', function ($event) {
    echo "New session: {$event->sessionId}\n";
});

// Unsubscribe when done
$unsubscribe();
```

## Recent Features (v2.4–v2.5)

Recent upstream syncs added several session and client options. Session options are named arguments on `SessionConfig`; BYOK transport options are named arguments on `CopilotClientOptions`. Enum and constant helpers live in the `GitHub\Copilot` namespace.

### New in v2.5

- **Reasoning effort** — `reasoningEffort:` (`ReasoningEffort::Low|Medium|High|XHigh`).
- **Tool search** — `toolSearch:` — discover tools on demand.
- **Content exclusion** — `contentExclusion:` — honor content-exclusion rules.
- **Session rewind** — `rewindEnabled:` — allow rolling back to an earlier snapshot.
- **Additional directories** — `additionalDirectories:` — extra workspace directories.
- **Disabled MCP servers** — `disabledMcpServers:`.
- **GitHub MCP tool config** — `githubMcpToolConfig:`.
- **Canvas provider** — `canvasProvider:`.
- **Custom agents local-only** — `customAgentsLocalOnly:`.
- **Built-in plugin directories** — `builtinPluginDirectories:`.
- **Agent-factory authoring** — `argsSchema:`.
- **Permission decision context** — `decisionContext:`.
- **In-process transport** — `inProcess:`.
- **Experimental mode** — `experimentalMode:`.
- **MCP OAuth handler** — `onMcpAuthRequest:`.

### New in v2.4

- **Session citations** — `enableCitations:`.
- **Excluded built-in agents** — `excludedBuiltinAgents:`.
- **Spending limits** — `sessionLimits:` with `new SessionLimitsConfig(maxAiCredits: ...)`.
- **Session memory** — `memory:` with `new MemoryConfiguration(enabled: ...)`.
- **OTLP protocol** — `otlpProtocol:`.
- **WebSocket responses** — `enableWebSocketResponses:`.
- **Experiment assignments** — `expAssignments:`.
- **BYOK request handler / bearer token** — `CopilotClientOptions(requestHandler:, bearerTokenProvider:)` (extend `CopilotRequestHandler`).
- **Tool defer loading** — `ToolDefer::AUTO` / `ToolDefer::NEVER`.
- **System-message sections** — `SystemMessageSection::PREAMBLE` / `::PRESERVE`.
- **GitHub attachments** — `GitHubAttachment::GITHUB_COMMIT`, `::GITHUB_REPOSITORY`.
- **Hooks** — `SessionHooks(onPostToolUse:, onUserPromptTransformed:, onPreMcpToolCall:)`.
- **Per-message overrides** — `MessageOptions(agentMode:, displayPrompt:)`.

### Examples

```php
use GitHub\Copilot\SessionConfig;
use GitHub\Copilot\ReasoningEffort;

// Reasoning effort + on-demand tool search + content exclusion
$session = $client->createSession(new SessionConfig(
    reasoningEffort: ReasoningEffort::High,
    toolSearch: true,
    contentExclusion: true,
));
```

```php
use GitHub\Copilot\SessionConfig;

// Enable session rewind and grant extra workspace directories
$session = $client->createSession(new SessionConfig(
    rewindEnabled: true,
    additionalDirectories: ['../shared-lib', '../docs'],
));
```

```php
use GitHub\Copilot\SessionConfig;
use GitHub\Copilot\SessionLimitsConfig;
use GitHub\Copilot\MemoryConfiguration;

// Cap AI-credit spend and enable persistent memory
$session = $client->createSession(new SessionConfig(
    sessionLimits: new SessionLimitsConfig(maxAiCredits: 500),
    memory: new MemoryConfiguration(enabled: true),
));
```

```php
use GitHub\Copilot\CopilotClient;
use GitHub\Copilot\CopilotClientOptions;
use GitHub\Copilot\ProviderTokenArgs;

// BYOK: supply bearer tokens dynamically per session
$client = new CopilotClient(new CopilotClientOptions(
    bearerTokenProvider: fn (ProviderTokenArgs $args): string => getToken($args->sessionId),
));
```

## Transport Modes

### stdio (default)

The SDK spawns the CLI process and communicates via stdin/stdout pipes. This is the recommended mode.

```php
$client = new CopilotClient(new CopilotClientOptions(
    useStdio: true, // default
));
```

### TCP

The SDK spawns the CLI process with a TCP port, or connects to an existing server.

```php
// Spawn with random port
$client = new CopilotClient(new CopilotClientOptions(
    useStdio: false,
    port: 0, // random
));

// Connect to existing server
$client = new CopilotClient(new CopilotClientOptions(
    cliUrl: 'localhost:3000',
));
```

## Event Loop

Since PHP is synchronous, the SDK uses blocking I/O with timeouts. The `sendAndWait()` method processes messages in a loop until the session becomes idle.

If you need to process events outside of `sendAndWait()`, call `processMessages()` periodically:

```php
// Send without waiting
$messageId = $session->send(new MessageOptions(prompt: 'Hello'));

// Manually process events
while (true) {
    $client->processMessages(0.1); // Process for up to 100ms
    // Your other logic here...
}
```

## File Structure

```
php/
  composer.json              # Composer package configuration
  README.md                  # This file
  src/
    SdkProtocolVersion.php   # Protocol version constant
    Types.php                # All type definitions
    JsonRpcClient.php        # JSON-RPC 2.0 client
    CopilotClient.php        # Main client class
    CopilotSession.php       # Session class
    DefineTool.php           # Tool definition helper
  tests/                     # Unit tests (fake CLI over TCP)
  conformance/               # Real-CLI conformance client (see conformance/README.md)
  examples/
    basic_example.php        # Full working example
```

## Image Generation

Request image responses using `responseFormat` and `imageOptions`:

```php
$response = $session->sendAndWait(new MessageOptions(
    prompt: 'Generate a sunset over mountains',
    responseFormat: ResponseFormat::IMAGE,
    imageOptions: new ImageOptions(size: '1024x1024', quality: 'hd', style: 'natural'),
));
```

## License

MIT - Copyright (c) Microsoft Corporation. All rights reserved.
