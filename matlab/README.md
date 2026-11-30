# MATLAB SDK for the GitHub Copilot CLI

> Part of [copilot-sdk-supercharged](https://github.com/jeremiahjordanisaacson/copilot-sdk-supercharged) -- 40 languages, one SDK.

Embed Copilot's agentic workflows in your MATLAB application. The SDK
speaks JSON-RPC 2.0 over stdio to a local Copilot CLI process, giving
you programmatic access to the same agent runtime behind GitHub Copilot.

## Requirements

| Requirement | Version |
|-------------|---------|
| MATLAB or GNU Octave | MATLAB R2020b or later, or GNU Octave 8.4 or later |
| Copilot CLI | 1.0.113 or newer, SDK protocol 4 (`npm install -g @github/copilot`) |
| Process I/O | MATLAB: the bundled Java runtime; GNU Octave: `popen2` (no Java needed) |

The same `+copilot` package runs in MATLAB and GNU Octave. Octave has no
timers and no MATLAB events, so in Octave subscribe with `session.on(...)` and
let the SDK pump messages (`sendAndWait`, any request, or
`client.processEvents(seconds)`); see [Events in GNU Octave](#events-in-gnu-octave).

## Installation

### Option 1 -- `addpath` (recommended for development)

```matlab
addpath('/path/to/copilot-sdk-supercharged/matlab');
```

Add the line to your `startup.m` to make it permanent.

### Option 2 -- MATLAB Add-Ons

Copy the `matlab/` folder into your MATLAB Add-Ons directory:

```
%USERPROFILE%/Documents/MATLAB/Add-Ons/copilot-sdk/
```

Then add it to the path via **Home > Set Path > Add with Subfolders**.

## Quick Start

```matlab
% 1. Create and start the client
client = copilot.CopilotClient();
client.start();

% 2. Open a session
config  = copilot.SessionConfig('Model', 'gpt-5');
session = client.createSession(config);

% 3. Send a message and wait for the response
response = session.sendAndWait( ...
    copilot.MessageOptions('Prompt', 'What is 2+2?'));
disp(response.Content);

% 4. Clean up
session.disconnect();
client.stop();
```

## Tool Progress, MCP Tool Deferral, and Extension Sources

v3.2 brings parity with the Microsoft Copilot SDK 2.0.3-preview.1 to
preview.5 and fixes how custom tools and permission prompts are answered.

**Custom tools and permission prompts (SDK protocol 4).** The CLI never sends
tool-call or permission JSON-RPC requests. It broadcasts the session events
`external_tool.requested` and `permission.requested`, and the session answers
them with `session.tools.handlePendingToolCall` and
`session.permissions.handlePendingPermissionRequest`. Tool definitions are sent
with `hasHandler: true`, and `'OnPermissionRequest'` sends
`permissions.request: true`; without a permission handler the runtime denies
operations that need approval, including custom tools (unless the tool sets
`'SkipPermission', true`). Elicitations (`'ElicitationHandler'`), slash commands
(`'Commands'` with a `Handler`) and MCP OAuth (`'OnMcpAuthRequest'`) use the same
event path. Earlier releases never answered these events, so custom tools and
permission prompts hung.

Permission handlers return a protocol 4 decision kind: `'approve-once'`,
`'approve-for-session'`, `'approve-for-location'`, `'reject'` (optionally
`struct('kind', 'reject', 'feedback', '...')`) or `'user-not-available'`, or
`'no-result'` to leave the request to another client (constants:
`copilot.Types.Permission*`). `true` / `false` approve once or reject. Legacy
values are accepted as aliases: `'approved'` is sent as `'approve-once'` and
every `'denied-*'` value as `'reject'`. A handler that throws answers
`'user-not-available'`.

**Tool progress (experimental).** Declare the handler with a second input to
receive a `copilot.ToolInvocation` (`SessionId`, `ToolCallId`, `ToolName`,
`Arguments`, `RequestId`) and call `invocation.reportProgress(message)`. It sends
`session.tools.reportProgress`; the runtime emits a `tool.execution_progress`
event (`data.toolCallId`, `data.progressMessage`). Reports are best-effort:
failures (including CLIs without the method, such as 1.0.113) are ignored, and
calls after the handler returned or the session disconnected do nothing.
Handlers with one input keep receiving only the arguments.

```matlab
tool = copilot.DefineTool('Name', 'encrypt_string', 'Description', 'Encrypts a string', ...
    'Parameters', struct('type', 'object', 'properties', struct('input', ...
        struct('type', 'string')), 'required', {{'input'}}), ...
    'Handler', @encrypt);

function result = encrypt(args, invocation)
    invocation.reportProgress('encrypting');   % best-effort
    result = upper(args.input);
end
```

**MCP tool deferral.** Add `DeferTools` (or the wire name `deferTools`) to an
entry of `'McpServers'` (local/stdio and remote http/sse configs): `'never'`
(`copilot.Types.McpDeferToolsNever`) keeps the server's tools in the model's
initial tool list even when tool search is enabled; `'auto'`
(`copilot.Types.McpDeferToolsAuto`) lets the runtime defer them behind tool
search. Unset uses the runtime default.

```matlab
servers = struct('docs', struct('type', 'stdio', 'command', 'node', ...
    'args', {{'docs-server.js'}}, 'tools', {{'*'}}, 'DeferTools', 'never'));
config = copilot.SessionConfig('McpServers', servers);
```

**Extension sources and host extension paths.** `'ExtensionSources'` (wire
`extensionSources`) selects extension discovery sources with optional logical
`User`, `Project` and `Plugins` members; only the members you set are sent
(`struct('Plugins', false)` excludes plugin extension processes).
`'ExtensionPaths'` (wire `extensionPaths`) supplies standalone
`extension.mjs` / `extension.cjs` / `extension.js` modules trusted by the host;
relative paths resolve against the session working directory. It is sent
whenever set, including `{}` (on resume an empty list removes earlier entries).
Neither option enables extensions or grants trust, warm resumes cannot change
source overrides, and both require a supporting runtime.

```matlab
config = copilot.SessionConfig( ...
    'ExtensionSources', struct('Plugins', false), ...
    'ExtensionPaths',   {'tools/extension.mjs'});
```

**Host policy pre-check (experimental).** `'HostPolicyPreCheck'` takes
`struct('PolicyRevision', <integer>, 'OnRequest', @(request) ...)`. It is never
sent in the create/resume payload: after the session opens the client calls
`session.permissions.getCapabilities` and, only when it reports
`hostPolicyPreCheck: true`, `session.permissions.configure` with
`hostPolicyPreCheck: {enabled: true, policyRevision}`. The runtime then sends
`hostPolicy.preCheck` requests; the callback receives a struct (`SessionId`,
`RequestId`, `PermissionRequest`, `PromptRequest`, `AgentMode`, `PolicyRevision`)
and returns `'approve'` (the request proceeds) or `'defer'` (it goes to the
normal Assisted Permissions flow), or `struct('decision', ..., 'policyRevision', ...)`.
It must decide without prompting or side effects. Re-supply the option on
resume; unsupported and remote runtimes ignore it. The raw wrappers are
`session.getPermissionCapabilities()` and `session.configurePermissions(params)`
(any `PermissionsConfigureParams` members, for example
`approveAllReadPermissionRequests`).

```matlab
config = copilot.SessionConfig('HostPolicyPreCheck', struct( ...
    'PolicyRevision', 3, 'OnRequest', @(request) 'defer'));
```

**Runtime command catalog (experimental).** `client.listCommands()` calls the
server-scoped `commands.list` (no session; not `session.commands.list`) and
returns a struct whose `commands` lists `SlashCommandInfo` entries (`name`,
`description`, `kind`, `allowDuringAgentExecution`, and optional `aliases`,
`input`, `experimental`, ...). Commands that need session state,
authentication or a synced session are omitted unless you pass
`'IncludeUnavailable', true`; `'ForgeAgentEnabled'` is also accepted.

```matlab
catalog = client.listCommands('IncludeUnavailable', true);
```

**Context board consolidation prompt (experimental).**
`client.getContextBoardConsolidationPrompt()` returns the runtime-owned
instructions for an agent that consolidates a session context board
(`contextBoard.getConsolidationPrompt`).

**Event `occurredAt`.** Session events are structs; when the runtime sends the
envelope's `occurredAt` (ISO 8601) it is the field `event.occurredAt`. On copies
recorded later, such as a sub-agent's event forwarded to its parent,
`event.timestamp` is when the copy was recorded and `occurredAt` is when the
event happened. `copilot.CopilotSession.eventOccurredAt(event)` returns
`occurredAt` when present and `timestamp` otherwise.

### Events in GNU Octave

```matlab
unsubscribe = session.on(@(event) disp(event.type));   % MATLAB and Octave
session.send(copilot.MessageOptions('Prompt', 'Hello'));
client.processEvents(10);    % dispatch events (and run handlers) for up to 10 s
unsubscribe();
```

`session.on` works in MATLAB and Octave; the MATLAB events `SessionEvent` and
`TurnComplete` (`addlistener`) remain available in MATLAB only. Handlers run
while the SDK pumps the connection: during any request, `sendAndWait` and
`processEvents`, and in MATLAB also from a background timer while MATLAB is idle.
A handler may call SDK methods; nested requests pump the same connection.

## What's New in v3.1.0

Parity with the Microsoft Copilot SDK 2.0.3-preview.0. The new client methods
below call server-scoped RPCs that require **Copilot CLI 1.0.116 or newer**;
older CLIs answer with a JSON-RPC method-not-found error, raised as
`copilot:rpcError` like any other RPC error.

### MCP secret store

Save and delete legacy MCP configuration credentials in the runtime-owned
secret store. The secret value is never logged. Each method takes an optional
trailing `configDir` (the runtime's default when omitted).

```matlab
result = client.mcpSecretsSave('my-server-token', getenv('MY_SERVER_TOKEN'));  % mcp.secrets.save
if result.UsedKeychain
    disp('Stored in the OS keychain');          % false: the file backend
end
client.mcpSecretsDelete('my-server-token');     % mcp.secrets.delete
client.mcpSecretsDeleteServer('my-server');     % every credential indexed for the server
```

### Plugin extension approvals

Persist, list and revoke user-scoped approvals for installed plugin extensions.
`extensionApprovalsList` and `extensionApprovalsRevoke` take an optional
trailing session id to use an attached session's configuration profile.

```matlab
% Persist a pending extension permission request before answering it normally
grant = client.extensionApprovalsGrant(session.SessionId, requestId);
if grant.Granted
    fprintf('Approved %s\n', grant.Approval.ExtensionName);
end

list = client.extensionApprovalsList();
for i = 1:numel(list.Approvals)
    approval = list.Approvals{i};   % copilot.PermissionsExtensionApproval
    % ExtensionName, PluginName, Capabilities, GrantedAt, InstallationKey, InstallationLabel
    client.extensionApprovalsRevoke(approval.ExtensionName, approval.InstallationKey);
end
```

### Ask-user image attachments

Set `'OnUserInputRequest'` on `copilot.SessionConfig` to answer the agent's
ask_user questions (this sends `requestUserInput`). The handler receives a
`copilot.UserInputRequest`. When the runtime accepts images in the answer, its
`ImageAttachmentConstraints` is a `copilot.UserInputImageAttachmentConstraints`
(`AllowedMimeTypes`, `MaxBytesPerImage`, `MaxCount`); it is `[]` otherwise.
The request also carries `RequestId` and `Meta` (the decoded `_meta` object)
when the runtime sends them. Return a `copilot.UserInputResponse` whose
`'Attachments'` is a cell of `copilot.UserInputImageAttachment` (base64 `Data`,
`MimeType`, optional `Description` and `DisplayName`; the wire `type` is always
`"image"`). Attachments are sent only when set. Image-only answers use
`'Answer', ''` and `'WasFreeform', true`; the runtime enforces the limits.

```matlab
config = copilot.SessionConfig('OnUserInputRequest', @answerUser);
session = client.createSession(config);

function response = answerUser(request)
    constraints = request.ImageAttachmentConstraints;
    if ~isempty(constraints) && any(strcmp(constraints.AllowedMimeTypes, 'image/png'))
        fid = fopen('screenshot.png', 'r');
        bytes = fread(fid, Inf, '*uint8')';
        fclose(fid);
        image = copilot.UserInputImageAttachment( ...
            'Data', matlab.net.base64encode(bytes), ...   % base64
            'MimeType', 'image/png', 'DisplayName', 'screenshot.png');
        response = copilot.UserInputResponse('Answer', '', 'WasFreeform', true, ...
            'Attachments', {image});
    else
        response = copilot.UserInputResponse('Answer', 'No screenshot available', ...
            'WasFreeform', true);
    end
end
```

## What's New in v3.0.0

The MATLAB SDK now speaks **SDK protocol 4** (the Microsoft Copilot SDK 2.0
protocol). It requires **Copilot CLI 1.0.113 or newer**: `start()` rejects
older CLIs with `SDK protocol version mismatch: SDK supports version 4, but
server reports version N. Please update your SDK or server to ensure
compatibility.` The handshake now uses `connect` (falling back to `ping`).

Existing options keep working. `copilot.SessionConfig` still takes the same
name-value pairs; `copilot.groupSessionParams` converts the flat payload into
the protocol 4 grouped shape (`inference`, `tools`, `permissions`, `events`,
...) right before `session.create` and `session.resume` are sent. Server
callbacks (token providers, shell authentication, memory store, hooks, network)
are answered by `copilot.JsonRpcClient` while MATLAB waits or idles.

### Client options

```matlab
opts = copilot.CopilotClientOptions( ...
    'ClientInfo', struct('EditorName', 'MyEditor', 'EditorVersion', '1.2.0', ...
                         'ExtensionName', 'my-ext', 'ExtensionVersion', '0.1.0'), ...
    'Mode', 'empty', ...                       % or 'coding-agent' (default)
    'Network', struct( ...
        'Scope', 'connection', ...
        'ResolveProxy', @(url) 'http://proxy.local:8080', ...
        'AuthenticateBasic', @(proxy, realm, previousRejected) ...
            struct('username', 'me', 'password', getenv('PROXY_PASSWORD'))));
client = copilot.CopilotClient(opts);
client.start();
client.clearManagedSettingsCache();            % managedSettings.clearCache
```

`'Mode', 'empty'` requires `'AvailableTools'` on every create and resume and
turns off ambient features (telemetry, repository hooks, embeddings, memory).

### Session options

```matlab
config = copilot.SessionConfig( ...
    'Model',                   'claude-sonnet-4.5', ...
    'AvailableTools',          {'view', 'grep'}, ...
    'AskUserVariant',          'elicitation', ...
    'Sandbox',                 copilot.SandboxConfig('Enabled', true, 'AllowBypass', true), ...
    'FeatureFlags',            struct('my_flag', true), ...
    'AllowedModels',           {'claude-sonnet-4.5'}, ...
    'AuthClientIdMetadataUrl', 'https://example.com/client.json', ...
    'MaxOutputTokens',         4096, ...    % limits.max_output_tokens
    'AgentDirectories',        {'/repo/.agents'}, ...
    'HookDirectories',         {'/repo/.hooks'}, ...
    'WorkingDirectory',        '/repo', ...
    'TrustWorkingDirectory',   'session', ... % create only: 'session' or 'user'
    'ImageGeneration',         copilot.ImageGenerationConfig('Enabled', true, 'SaveToDisk', false), ...
    'Autopilot',               copilot.AutopilotConfig('ContinuationEnabled', true, 'MaxContinues', 5));
session = client.createSession(config);
```

### Named BYOK providers

```matlab
local = copilot.ProviderConfig('Name', 'local', 'Type', 'openai', ...
    'BaseUrl', 'http://localhost:11434/v1', ...
    'ApiKeyCommand', 'cat ~/.keys/local');     % apiKeyCommand
llama = copilot.ProviderModelConfig('Provider', 'local', 'Id', 'llama3', ...
    'MaxOutputTokens', 2048);
config = copilot.SessionConfig( ...
    'Providers', {local}, 'Models', {llama}, ...
    'DefaultProvider', 'local', 'Model', 'local/llama3', ...
    'CapiEnabled', false);                       % BYOK only
```

The legacy single provider still works: `'Provider', copilot.ProviderConfig(...)`
is sent as the named provider `"default"`.

### Idempotent tools, message options and session methods

```matlab
tool = copilot.DefineTool('Name', 'lookup', 'Description', 'Read-only lookup', ...
    'Idempotent', true, 'Handler', @(p) 'ok');

msg = copilot.MessageOptions( ...
    'Prompt',         'Summarize the diff', ...
    'Source',         'agent-reviewer', ...   % MessageSource: user, system or agent-<id>
    'ClientTurnId',   'turn-42', ...
    'ResponseSchema', struct('type', 'object', ...
        'properties', struct('summary', struct('type', 'string'))));
response = session.sendAndWait(msg);

session.switchAutoTier('balance');           % session.model.switchAutoTier
snapshot = session.recheckPolicyHelper();    % session.managedSettings.recheckPolicyHelper
result = session.setPermissionMode('allow-all');
if isfield(result, 'reason') && strcmp(result.reason, copilot.Types.PermissionModeReasonManagedPolicy)
    disp('Blocked by enterprise policy');
end
session.detach();                            % session.detach
```

### Resume options

```matlab
session = client.resumeSession(sessionId, copilot.SessionConfig( ...
    'DisableResume', true, ...               % suppressResumeEvent
    'AllowTranscriptRecovery', true));
```

### Callbacks

```matlab
config = copilot.SessionConfig( ...
    'GitHubTokenProvider', @(req) struct('accessToken', getenv('GH_TOKEN'), ...
                                         'tokenType', 'Bearer', 'expiresIn', 3600), ...
    'OnShellAuthenticationRequest', @(req) getenv('SUDO_PASSWORD'), ... % [] cancels
    'StoreMemory', @(memory) fprintf('Remember: %s\n', memory.fact), ...
    'OnSubagentStart', @(input) struct('additionalContext', 'Be concise.'), ...
    'OnSubagentStop', @(input) struct('modifiedResponse', input.response));
```

The token provider answers `gitHubToken.getToken` (return `[]` to cancel) and is
released when the session is detached.

### Events and errors

```matlab
addlistener(session, 'SessionEvent', @(~, evt) onEvent(evt));

function onEvent(evt)
    if isfield(evt.Payload, 'event') && ...
            strcmp(evt.Payload.event.type, copilot.Types.EventToolShellOutput)
        fprintf('%s', evt.Payload.event.data.text);   % tool.shell_output
    end
end
```

```matlab
try
    session = client.createSession(config);
catch me
    failure = client.LastPolicyHelperFailure;   % copilot.PolicyHelperFailure or []
    if ~isempty(failure)
        fprintf('Policy helper: %s\n', failure.Message);
    end
end
```

JSON-RPC errors (including `session.abort`, `session.delete` and
`session.setForeground` failures) are raised as `copilot:rpcError`.

### Known limitations

- The runtime-supervised AHP host (`startAhpHost`, `ahp.*` / `host.*`) is not
  available: it is an experimental upstream surface that depends on the
  runtime's in-process hosting library.
- In-process native runtime hosting is not the default connection: the SDK
  spawns the Copilot CLI over stdio (through Java in MATLAB, `popen2` in GNU
  Octave).
- Server callbacks and session events are handled while the SDK pumps the
  connection (requests, `sendAndWait`, `processEvents`) and, in MATLAB, from a
  timer while MATLAB is idle or paused. Shell authentication prompts are
  answered synchronously, so `shellAuthentication.cancel` is acknowledged
  without further action.
- GNU Octave cannot load the MATLAB-only `copilot.RpcEventData` (MATLAB events)
  or the enumeration classes `copilot.RemoteSessionMode` and
  `copilot.ResponseFormat`; nothing else in the package depends on them.

## Architecture

```
Your MATLAB / Octave App
      |
      v
copilot.CopilotClient          (process lifecycle, session registry)
      |
      v
copilot.JsonRpcClient           (JSON-RPC 2.0 over stdio)
      |
      v
Copilot CLI  (--headless --stdio)  (agent runtime, tool execution)
```

In MATLAB the SDK starts the CLI with `java.lang.ProcessBuilder` and reads and
writes its byte streams through Java; in GNU Octave it uses `popen2`. Messages
are Content-Length framed UTF-8 JSON in both.

## API Reference

### copilot.CopilotClient

| Method | Description |
|--------|-------------|
| `CopilotClient(options)` | Create a client. Accepts a `CopilotClientOptions`. |
| `start()` | Spawn the CLI and negotiate the protocol. |
| `start(transport)` | Advanced: connect over a caller-provided transport struct (`write`, `read`, optional `isAlive`, `close`). |
| `stop()` | Gracefully shut down the CLI. |
| `forceStop()` | Kill the CLI process immediately. |
| `createSession(config)` | Open a new session. Returns `CopilotSession`. |
| `resumeSession(id, config)` | Reconnect to a disconnected session. |
| `processEvents(seconds)` | Dispatch incoming events and callbacks for up to `seconds` (needed in GNU Octave after `send`). |
| `listCommands(...)` | Runtime slash command catalog (`commands.list`, experimental); `'IncludeUnavailable'`, `'ForgeAgentEnabled'`. |
| `getContextBoardConsolidationPrompt()` | Context board consolidation prompt (`contextBoard.getConsolidationPrompt`, experimental). |
| `getSessionMetadata(id)` | Retrieve metadata for a session. |
| `setForegroundSessionId(id)` | Mark a session as foreground. |
| `getForegroundSessionId()` | Get the foreground session ID. |
| `listSessions(filter)` | List active sessions. |
| `deleteSession(id)` | Permanently delete a session. |
| `ping(message)` | Ping the server. |
| `getStatus()` | Return the CLI server status. |
| `getAuthStatus()` | Return the auth status. |
| `listModels()` | Return available models. |
| `getLastSessionId()` | Return the last-used session ID. |
| `clearManagedSettingsCache()` | Clear cached enterprise managed settings. |
| `mcpSecretsSave(secretId, value, configDir)` | Save an MCP credential (returns `McpSecretsSaveResult`). |
| `mcpSecretsDelete(secretId, configDir)` | Delete an MCP credential. |
| `mcpSecretsDeleteServer(serverName, configDir)` | Delete the MCP credentials indexed for a server. |
| `extensionApprovalsGrant(sessionId, requestId)` | Persist a pending plugin extension approval. |
| `extensionApprovalsList(sessionId)` | List plugin extension approvals. |
| `extensionApprovalsRevoke(extensionName, installationKey, sessionId)` | Revoke a plugin extension approval. |
| `LastPolicyHelperFailure` | Policy Helper failure of the last failed create/resume. |

### copilot.CopilotClientOptions

| Property | Type | Default | Description |
|----------|------|---------|-------------|
| `CliPath` | char | `''` | Path to the Copilot CLI binary. |
| `CliArgs` | cell | `{}` | Extra CLI arguments. |
| `Cwd` | char | `''` | Working directory for the CLI process. |
| `CliUrl` | char | `''` | URL of an external CLI server. |
| `LogLevel` | char | `'info'` | Log level (`debug`, `info`, `warn`, `error`). |
| `Env` | containers.Map | empty | Extra environment variables. |
| `GitHubToken` | char | `''` | GitHub personal-access token. |
| `UseLoggedInUser` | logical | `false` | Authenticate with the logged-in GitHub user. |
| `UseStdio` | logical | `true` | Use stdio transport. |
| `Port` | double | `0` | TCP port for a non-stdio connection. |

### copilot.SessionConfig

| Property | Type | Default | Description |
|----------|------|---------|-------------|
| `Model` | char | `''` | Model identifier (e.g. `'gpt-5'`). |
| `SystemMessage` | char | `''` | System prompt text. |
| `SystemMessageMode` | char | `'append'` | `'append'`, `'replace'`, or `'customize'`. |
| `Tools` | cell | `{}` | Cell array of `DefineTool` objects. |
| `IdleTimeout` | double | `0` | Session idle timeout in seconds. |
| `Streaming` | logical | `true` | Enable streaming deltas. |
| `Skills` | cell | `{}` | Skills to preload. |
| `ExcludedTools` | cell | `{}` | Built-in tools to exclude. |
| `Metadata` | containers.Map | empty | Arbitrary key-value metadata. |
| `RequestHeaders` | containers.Map | empty | Custom HTTP headers. |
| `ModelCapabilities` | struct | `struct()` | Model capability overrides. |
| `OnUserInputRequest` | function_handle | `[]` | ask_user handler: receives a `UserInputRequest`, returns a `UserInputResponse`. |
| `OnPermissionRequest` | function_handle | `[]` | Permission handler `@(request)` or `@(request, invocation)`; returns a protocol 4 decision kind (sends `permissions.request`). |
| `ElicitationHandler` | function_handle | `[]` | Elicitation handler `@(context)`; returns `struct('action', ..., 'content', ...)`. |
| `ExitPlanModeHandler` | function_handle | `[]` | Exit-plan-mode handler; returns `struct('approved', ...)`. |
| `Commands` | cell | `{}` | Slash commands: structs with `Name`, `Description`, `Handler`. |
| `McpServers` | struct | `struct()` | MCP servers (name -> wire config; `DeferTools` -> `deferTools`). |
| `ExtensionSources` | struct | `[]` | Extension discovery sources (`User`, `Project`, `Plugins`). |
| `ExtensionPaths` | cell | `[]` | Host extension paths (sent when set, including `{}`). |
| `HostPolicyPreCheck` | struct | `[]` | Experimental host policy pre-check (`PolicyRevision`, `OnRequest`). |

### copilot.CopilotSession

| Method | Description |
|--------|-------------|
| `send(msgOpts)` | Send a message without waiting. |
| `sendAndWait(msgOpts)` | Send a message and block until the turn completes (raises `copilot:sessionError` on `session.error`). |
| `on(handler)` | Subscribe to session events (MATLAB and Octave); returns an unsubscribe function. |
| `abort()` | Cancel the active turn. |
| `getMessages()` | Return all collected messages. |
| `disconnect()` | Detach from the session (ignores errors). |
| `detach()` | Detach from the session (`session.detach`). |
| `switchAutoTier(tier)` | Request an Auto routing tier. |
| `recheckPolicyHelper()` | Re-run the enterprise Policy Helper. |
| `setPermissionMode(mode)` | Change the permission mode. |
| `getPermissionCapabilities()` | `session.permissions.getCapabilities` (experimental). |
| `configurePermissions(params)` | `session.permissions.configure` (experimental). |
| `CopilotSession.eventOccurredAt(event)` | Static: the event's `occurredAt`, else its `timestamp`. |

**Events (MATLAB only; use `on` in GNU Octave):**

| Event | Description |
|-------|-------------|
| `SessionEvent` | Every session notification from the server. |
| `TurnComplete` | The agent finished processing the turn. |

### copilot.MessageOptions

| Property | Type | Default | Description |
|----------|------|---------|-------------|
| `Prompt` | char | `''` | User prompt text. |
| `RequestHeaders` | containers.Map | empty | Per-turn HTTP headers. |
| `Timeout` | double | `120` | Timeout in seconds for `sendAndWait`. |

### copilot.DefineTool

| Property | Type | Default | Description |
|----------|------|---------|-------------|
| `Name` | char | `''` | Tool name (snake_case). |
| `Description` | char | `''` | Human-readable description. |
| `Parameters` | struct | `struct(...)` | JSON Schema for tool parameters. |
| `Handler` | function_handle | `@(~) struct()` | `@(args)` or `@(args, invocation)` (a `copilot.ToolInvocation` with `reportProgress`). |
| `OverridesBuiltInTool` | logical | `false` | Override a built-in tool. |
| `SkipPermission` | logical | `false` | Skip the permission prompt. |

### copilot.SdkProtocolVersion

| Constant | Value |
|----------|-------|
| `VERSION` | `4` |
| `MIN_VERSION` | `4` |
| `MAX_VERSION` | `4` |

## Custom Tools

```matlab
tool = copilot.DefineTool( ...
    'Name',        'list_files', ...
    'Description', 'List files in a directory.', ...
    'Parameters',  struct( ...
        'type', 'object', ...
        'properties', struct( ...
            'directory', struct('type', 'string')), ...
        'required', {{'directory'}}), ...
    'Handler', @(p) dir(p.directory));

config = copilot.SessionConfig('Model', 'gpt-5', 'Tools', {tool}, ...
    'OnPermissionRequest', @(request) 'approve-once');
session = client.createSession(config);
```

The agent can now call `list_files` during a conversation. The SDK answers the
runtime's `external_tool.requested` event with your handler's result
(`session.tools.handlePendingToolCall`): text is sent as is, a struct with
`textResultForLlm` / `resultType` as a tool result object, and any other value
JSON-encoded; an error raised by the handler is reported as the call's error.
Custom tools need permission: register `'OnPermissionRequest'` (or define the
tool with `'SkipPermission', true`), otherwise the runtime denies the call.

## Streaming Events

```matlab
addlistener(session, 'SessionEvent', @(~, evt) onSessionEvent(evt));

function onSessionEvent(evt)
    if isfield(evt.Payload, 'event')
        e = evt.Payload.event;
        if isfield(e, 'type') && strcmp(e.type, 'assistant.message_delta')
            fprintf('%s', e.content);
        end
    end
end
```

## System Prompt

```matlab
% Append to the default prompt
cfg = copilot.SessionConfig( ...
    'SystemMessage',     'Always include MATLAB examples.', ...
    'SystemMessageMode', 'append');

% Replace the default prompt
cfg = copilot.SessionConfig( ...
    'SystemMessage',     'You are a Simulink expert.', ...
    'SystemMessageMode', 'replace');
```

## Persisting Sessions

```matlab
% Save
sessionId = session.SessionId;
save('session.mat', 'sessionId');
session.disconnect();

% Resume later
load('session.mat', 'sessionId');
session = client.resumeSession(sessionId);
```

## Error Handling

```matlab
try
    client.start();
catch me
    switch me.identifier
        case 'copilot:cliNotFound'
            error('Install the Copilot CLI first.');
        case 'copilot:timeout'
            error('CLI did not respond in time.');
        otherwise
            rethrow(me);
    end
end
```

Use `onCleanup` for guaranteed teardown:

```matlab
client.start();
c = onCleanup(@() client.stop());
```

## Cookbook

| Recipe | Description |
|--------|-------------|
| [Error Handling](./cookbook/error-handling.md) | Connection failures, timeouts, cleanup |
| [Multiple Sessions](./cookbook/multiple-sessions.md) | Parallel conversations |
| [Persisting Sessions](./cookbook/persisting-sessions.md) | Save and resume |
| [Tools and Skills](./cookbook/tools-and-skills.md) | Custom tools, skills, sub-agents |
| [Advanced Features](./cookbook/advanced-features.md) | Auth, SessionFs, commands, images |
| [Streaming Events](./cookbook/streaming-events.md) | Real-time delta processing |

## Examples

- [`examples/basic_example.m`](./examples/basic_example.m) -- Minimal usage
- [`examples/tool_example.m`](./examples/tool_example.m) -- Custom tools
- [`examples/streaming_example.m`](./examples/streaming_example.m) -- Streaming events

## Running Tests

The unit tests run in GNU Octave and MATLAB against an in-process fake CLI
(`tests/FakeCli.m`); `run_tests` raises an error when a test fails. From the
`matlab/` directory:

```bash
octave-cli --no-gui --quiet --eval "addpath(pwd); addpath(fullfile(pwd, 'tests')); run_tests"
```

```matlab
results = runtests('tests/TestClient.m');   % MATLAB unittest wrapper of the same suite
disp(results);
```

The real-CLI conformance client is described in
[`conformance/README.md`](./conformance/README.md).

## Module Layout

```
matlab/
  +copilot/
    CopilotClient.m          Main client class
    CopilotClientOptions.m   Client configuration
    CopilotSession.m         Session handle (event dispatch)
    SessionConfig.m          Session configuration
    JsonRpcClient.m          JSON-RPC 2.0 transport
    DefineTool.m             Tool definition helper
    ToolInvocation.m         Tool call context (reportProgress)
    MessageOptions.m         Message send options
    RpcEventData.m           Event data carrier (MATLAB events)
    SdkProtocolVersion.m     Protocol version constant
  conformance/
    conformance_client.m     Real-CLI conformance client
    client.sh                Runs it under GNU Octave
  examples/
    basic_example.m
    tool_example.m
    streaming_example.m
  cookbook/
    README.md
    error-handling.md
    multiple-sessions.md
    persisting-sessions.md
    tools-and-skills.md
    advanced-features.md
    streaming-events.md
  tests/
    run_tests.m              Portable test runner
    test_*.m                 Test suites
    FakeCli.m                Scripted fake CLI
    TestClient.m             matlab.unittest wrapper
  info.xml                   Toolbox metadata
  README.md                  This file
```

## v2.0 Features

All v2.0 features from the upstream SDK are available:

- Per-session GitHub authentication
- Session idle timeout
- System prompt customization (append / replace / customize)
- Per-agent skills and excluded tools
- Custom request headers per turn
- Model capabilities override
- Session persistence (save / resume / delete)
- Streaming events (message deltas, reasoning deltas)
- Custom tool definitions with JSON Schema
- Image generation support
- Config discovery

## Recent Features (v2.4–v2.5)

The SDK tracks upstream `@github/copilot-sdk`. These are name-value pairs on
`copilot.SessionConfig`, with per-message options on `copilot.MessageOptions`.

### v2.5

- **Reasoning effort** — `'ReasoningEffort'` (`'low'`, `'medium'`, `'high'`).
- **Session rewind** — `'RewindEnabled'` rolls the conversation back to an earlier turn.
- **Additional directories** — `'AdditionalDirectories'` (cell of char).
- **Content exclusion** — `'ContentExclusion'`.
- **Tool search** — `'ToolSearch'` discovers tools on demand.
- **Disabled MCP servers** — `'DisabledMcpServers'`.
- **GitHub MCP tool config** — `'GithubMcpToolConfig'`.
- **Canvas provider** — `'CanvasProvider'`.
- **Custom agents local-only** — `'CustomAgentsLocalOnly'`.
- **Experimental mode / in-process FFI** — `'ExperimentalMode'`, `'InProcess'`.
- **User-prompt-transformed hook** — `'OnUserPromptTransformed'` (function handle).
- **Permission decision context** — `'DecisionContext'`.
- **Agent-factory args schema** — `'ArgsSchema'`.
- **Built-in plugin directories** — `'BuiltinPluginDirectories'`.

### v2.4

- **BYOK bearer token provider** — `'BearerTokenProvider'` (function handle).
- **MCP OAuth token handler** — `'OnMcpAuthRequest'` (function handle).
- **HTTP request handler** — `'RequestHandler'`.
- **Session citations** — `'EnableCitations'`.
- **Excluded built-in agents** — `'ExcludedBuiltinAgents'`.
- **Spending limits** — `'SessionLimits'` with `copilot.SessionLimits('MaxAiCredits', ...)`.
- **Session memory** — `'Memory'` with `copilot.MemoryConfiguration('Enabled', ...)`.
- **OTLP protocol / WebSocket transport** — `'OtlpProtocol'`, `'EnableWebSocketResponses'`.
- **Post-tool-use / pre-MCP-tool-call hooks** — `'OnPostToolUse'`, `'OnPreMcpToolCall'`.
- **Message agent mode / display prompt** — `copilot.MessageOptions('AgentMode', ...)`, `'DisplayPrompt'`.
- **Experiment assignments** — `'ExpAssignments'`.
- **Constants** — `copilot.Types.SystemMessagePreamble`, `copilot.Types.SystemMessagePreserve`, `copilot.Types.GitHubCommit`, `copilot.Types.GitHubRepository`, `copilot.Types.OtlpProtocolGrpc`.

```matlab
% Reasoning effort + session rewind + extra workspace roots
config = copilot.SessionConfig( ...
    'Model',                 'gpt-5', ...
    'ReasoningEffort',       'high', ...
    'RewindEnabled',         true, ...
    'AdditionalDirectories', {'/repo/pkg-a', '/repo/pkg-b'});
session = client.createSession(config);
```

```matlab
% Honor content exclusion and discover tools on demand
config = copilot.SessionConfig( ...
    'ContentExclusion', true, ...
    'ToolSearch',       struct('mode', 'auto'));
```

```matlab
% Cap AI-credit spend and emit citations
config = copilot.SessionConfig( ...
    'EnableCitations', true, ...
    'SessionLimits',   copilot.SessionLimits('MaxAiCredits', 5));
```

```matlab
% Bring-your-own-key: supply bearer tokens dynamically
config = copilot.SessionConfig( ...
    'BearerTokenProvider', @(args) myTokenFor(args));
```

```matlab
% Per-message agent mode and display prompt
msg = copilot.MessageOptions( ...
    'Prompt',        'Refactor this module', ...
    'AgentMode',     'plan', ...
    'DisplayPrompt', 'Refactor (planning)');
response = session.sendAndWait(msg);
```

## License

MIT. See the repository [LICENSE](../LICENSE) for details.
