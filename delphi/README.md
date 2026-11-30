# Copilot Supercharged SDK for Delphi/Object Pascal

Delphi SDK for the GitHub Copilot CLI. Communicates with the Copilot CLI server via JSON-RPC 2.0 over stdio pipes using Content-Length header framing.

## Requirements

- Delphi 11 Alexandria or later (RAD Studio 11+)
- Or Free Pascal 3.2.2+ (Windows, Linux, macOS): every unit in `delphi/src`
  builds in `{$MODE DELPHIUNICODE}` (`fpc -Sd` also works). Free Pascal has no
  anonymous methods, so callbacks there are method pointers (`of object`), and
  Linux/macOS programs must list `cthreads` first in their `uses` clause. On
  Ubuntu install the `fpc` package (it includes the `fcl-process` and
  `rtl-generics` units the SDK uses).
- [GitHub Copilot CLI](https://github.com/github/copilot) installed and available on PATH (or specify path via `TCopilotClientOptions.CliPath`)

## Installation

The SDK is not available as a Boss package (this repository has no `boss.json` at its root, and the units live in `delphi/src`), so install it manually from a clone of this repository.

### Manual Installation

1. Clone or download this repository.
2. Add the `delphi/src` directory to your project's search path.
3. Add the units to your `uses` clause:

```pascal
uses
  Copilot.Client, Copilot.Session, Copilot.Types, Copilot.DefineTool;
```

### Search Path Configuration

In your `.dproj` or IDE options, add:

```
..\delphi\src
```

## Quick Start

```pascal
program QuickStart;
{$APPTYPE CONSOLE}
uses
  System.SysUtils, System.SyncObjs, System.JSON,
  Copilot.Client, Copilot.Session, Copilot.Types;

var
  Client: TCopilotClient;
  Session: TCopilotSession;
  Config: TSessionConfig;
  Opts: TMessageOptions;
  TurnEnded: TEvent;
begin
  TurnEnded := TEvent.Create(nil, True, False, '');
  Client := TCopilotClient.Create;
  try
    Client.Start;

    Config := Default(TSessionConfig);
    Config.Streaming := True;
    Config.OnPermissionRequest :=
      function(const Req: TPermissionRequest): TPermissionResult
      begin
        Result := Default(TPermissionResult);
        Result.Decision := pdApproveOnce;
      end;

    Session := Client.CreateSession(Config);

    // Subscribe before sending. The turn ends with session.idle.
    Session.On_(
      procedure(const Event: TSessionEvent)
      begin
        if Event.EventType = 'assistant.message_delta' then
          Write(Event.Data.GetValue<string>('deltaContent', ''))
        else if Event.EventType = 'session.idle' then
          TurnEnded.SetEvent;
      end
    );

    Opts := Default(TMessageOptions);
    Opts.Prompt := 'What is 2 + 2?';
    Session.Send(Opts);
    // Tool calls and permission prompts are answered while the turn runs.
    TurnEnded.WaitFor(120000);
    WriteLn;

    Session.Disconnect;
  finally
    Client.Free;  // stops the CLI
    TurnEnded.Free;
  end;
end.
```

With Free Pascal, assign methods of an object instead of anonymous methods
(see `conformance/ConformanceClient.dpr` for a complete program):

```pascal
type
  THandlers = class
    function Permission(const Req: TPermissionRequest): TPermissionResult;
    procedure Observe(const Event: TSessionEvent);
  end;
...
Config.OnPermissionRequest := Handlers.Permission;
Session.On_(Handlers.Observe);
```

## Tool Progress, MCP Tool Deferral, and Extension Sources

New in v3.2.0. Names below are the SDK's real API.

**Tool progress (experimental).** A tool handler reports progress with
`Invocation.ReportProgress(Message)`; the SDK sends
`session.tools.reportProgress {sessionId, requestId, message}` and the runtime
emits a `tool.execution_progress` event. It is best effort: it never raises,
never fails the tool call (runtimes without the method, such as CLI 1.0.113,
answer `-32601`, which is ignored) and does nothing once the handler returned.

```pascal
Tool := DefineTool('encrypt_string', 'Encrypts a string', Schema,
  function(const Args: TJSONObject;
    const Invocation: TToolInvocation): TToolResultObject
  begin
    Invocation.ReportProgress('encrypting');
    Result := ToolSuccess(UpperCase(Args.GetValue<string>('input', '')));
  end);

Session.OnEvent(EventToolExecutionProgress,
  procedure(const Event: TSessionEvent)
  begin
    WriteLn(TCopilotSession.ParseToolProgress(Event.Data).ProgressMessage);
  end);
```

**MCP tool deferral.** `TMCPServerConfig.DeferTools` is sent as the server's
`deferTools`: `McpDeferToolsNever` keeps its tools in the model's initial tool
list even when tool search is enabled, `McpDeferToolsAuto` lets the runtime
defer them, `''` (the default) leaves it to the runtime. It works for local
servers (`Command`, `Args`, `EnvJson`, `WorkingDirectory`) and remote ones
(`ServerType := 'http'` or `'sse'`, `Url`, `HeadersJson`).

```pascal
Server := Default(TMCPServerConfig);
Server.ServerType := 'http';
Server.Url := 'https://example.com/mcp';
Server.DeferTools := McpDeferToolsNever;
Config.MCPServers := TDictionary<string, TMCPServerConfig>.Create;
Config.MCPServers.Add('docs', Server);
```

**Extension sources.** `TSessionConfig.ExtensionSources` (`User`, `Project`,
`Plugins`, each a `TOptionalBool`) is sent as the root key `extensionSources`
with only the members you set. `ExtensionPaths` (host-trusted extension
modules) is sent as `extensionPaths` when not empty, or when
`ExtensionPathsSet` is `True`, so an explicitly empty list clears entries
supplied earlier. Both work with `CreateSession` and, through
`TResumeSessionConfig.Options`, with `ResumeSession`.

```pascal
Config.ExtensionSources.Plugins := obFalse;
Config.ExtensionPaths := ['/opt/extensions/audit.js'];
```

**Host policy pre-check (experimental).** Set
`TSessionConfig.HostPolicyPreCheck.OnRequest` (and `PolicyRevision`). After
the session is created or resumed, the SDK calls
`session.permissions.getCapabilities` and, only when it reports
`hostPolicyPreCheck = true`, declares the pre-check with
`session.permissions.configure`. The handler answers `hostPolicy.preCheck`
with a `THostPolicyPreCheckResult` (`hpApprove` or `hpDefer`, which hands the
request to the normal permission flow, plus the `PolicyRevision` it used). A
request for a session without a handler is answered with error `-32600`
`Host policy pre-check owner is unavailable`. Call
`Session.ConfigureHostPolicyPreCheck(Options)` again to declare a new
revision; `Session.GetPermissionCapabilities` and
`Session.ConfigurePermissions(Params)` wrap the two RPCs.

**Runtime command catalog (experimental).** `Client.ListCommands` (or
`Client.ListCommands(Options)` with `TCommandCatalogOptions.IncludeUnavailable`
and `ForgeAgentEnabled`) calls `commands.list` and returns
`TArray<TSlashCommandInfo>` (`Name`, `Description`, `Kind`, `Aliases`, ... and
the whole object in `RawJson`). Unset options are not sent.

**Context board consolidation prompt (experimental).**
`Client.GetContextBoardConsolidationPrompt` returns the prompt text of
`contextBoard.getConsolidationPrompt`.

**Event time.** `TSessionEvent.OccurredAt` holds the event's `occurredAt`
timestamp (`''` when the runtime omits it), next to `Timestamp`.

## What's New in v3.1.0

Parity with the Microsoft Copilot SDK 2.0.3-preview.0. The new `TCopilotClient`
methods below are server-scoped requests that need **Copilot CLI 1.0.116 or
newer**; older CLIs answer method-not-found, raised as `EJsonRpcError`
(`Code = -32601`) like any other RPC error.

### MCP secret store

Save and delete legacy MCP configuration credentials in the runtime-owned
secret store (`mcp.secrets.save`, `mcp.secrets.delete`,
`mcp.secrets.deleteServer`). Each method also takes an optional `ConfigDir`.
The secret value is never logged.

```pascal
var Saved := Client.McpSecretsSave('my-server-token',
  GetEnvironmentVariable('MY_SERVER_TOKEN'));
if Saved.UsedKeychain then
  WriteLn('Stored in the OS keychain')
else
  WriteLn('Stored in the file backend');

Client.McpSecretsDelete('my-server-token');
Client.McpSecretsDeleteServer('my-server'); // every credential of the server
```

### Plugin extension approvals

Persist, list and revoke user-scoped approvals for installed plugin extensions
(`permissions.extensionApprovals.grant`, `.list`, `.revoke`).
`ExtensionApprovalsList` and `ExtensionApprovalsRevoke` take an optional
`ASessionId` to use an attached session's configuration profile.

```pascal
// Persist a pending extension permission request before answering it.
var Grant := Client.ExtensionApprovalsGrant(Session.SessionId, PendingRequestId);
if Grant.Granted and Grant.HasApproval then
  WriteLn('Approved ', Grant.Approval.ExtensionName);

for var Approval in Client.ExtensionApprovalsList do
  // ExtensionName, PluginName, Capabilities, GrantedAt, InstallationKey,
  // InstallationLabel
  if Client.ExtensionApprovalsRevoke(Approval.ExtensionName,
    Approval.InstallationKey).Revoked then
    WriteLn('Revoked ', Approval.ExtensionName);
```

### Ask-user image attachments

`TSessionConfig.OnUserInputRequest` answers the runtime's `userInput.request`
(the ask_user tool); setting it now also sends `requestUserInput`, so the
runtime offers the tool. `TUserInputRequest` carries `Choices`,
`AllowFreeform`, `RequestId`, `MetaJson` (the opaque `_meta` object) and
`ImageAttachmentConstraints` (`Present`, `AllowedMimeTypes`,
`MaxBytesPerImage`, `MaxCount`); `Present` is False when the runtime does not
accept images. Answer with `Attachments`, an array of
`TUserInputImageAttachment` (base64 `Data`, `MimeType`, optional `Description`
and `DisplayName`; the wire `type` is always `'image'`). They are sent only
when the array is not empty. The reply also carries `wasFreeform`, True unless
`Answer` is one of the offered `Choices`, so an image-only answer simply uses
an empty `Answer`. The runtime enforces the limits.

```pascal
Config.OnUserInputRequest :=
  function(const Req: TUserInputRequest): TUserInputResponse
  var
    Image: TUserInputImageAttachment;
  begin
    Result := Default(TUserInputResponse);
    if Req.ImageAttachmentConstraints.Present and
      MatchStr('image/png', Req.ImageAttachmentConstraints.AllowedMimeTypes) then
    begin
      Image := Default(TUserInputImageAttachment);
      Image.Data := ScreenshotBase64; // base64 image bytes, no line breaks
      Image.MimeType := 'image/png';
      Image.DisplayName := 'screenshot.png';
      Result.Attachments := [Image]; // image-only answer: Answer stays ''
    end
    else
      Result.Answer := 'No screenshot available';
  end;
```

## What's New in v3.0.0

The Delphi SDK now speaks **SDK protocol 4** (the Microsoft Copilot SDK 2.0
protocol). It requires **Copilot CLI 1.0.113 or newer**: `Start` rejects older
CLIs with `SDK protocol version mismatch: SDK supports version 4, but server
reports version N. Please update your SDK or server to ensure compatibility.`

Existing options keep working. `CreateSession` and `ResumeSession` take the same
`TSessionConfig` fields; `GroupSessionParams` (unit `Copilot.SessionParams`)
converts the flat payload into the protocol 4 grouped shape (`inference`,
`tools`, `permissions`, `events`, ...) right before `session.create` and
`session.resume` are sent. JSON-RPC errors (including `session.abort`,
`session.delete` and `session.setForeground` failures) raise `EJsonRpcError`.

### Client options

```pascal
var
  Opts: TCopilotClientOptions;
begin
  Opts := Default(TCopilotClientOptions);
  // Client info handshake: sent as clientInfo on connect.
  Opts.ClientInfo.EditorName := 'MyEditor';
  Opts.ClientInfo.EditorVersion := '1.2.0';
  Opts.ClientInfo.ExtensionName := 'my-extension';
  Opts.ClientInfo.ExtensionVersion := '0.1.0';
  // Client mode: 'coding-agent' (default) or 'empty'. Empty mode requires
  // AvailableTools on every session and turns off ambient features.
  Opts.Mode := ClientModeEmpty;
  // Network callbacks (network.setProvider).
  Opts.Network.Scope := 'connection';
  Opts.Network.ResolveProxy :=
    function(const Url: string): string
    begin
      Result := 'http://proxy.local:8080';
    end;
  Client := TCopilotClient.Create(Opts);
  Client.Start;
  Client.ClearManagedSettingsCache; // managedSettings.clearCache
end;
```

### Session options

```pascal
Config := Default(TSessionConfig);
Config.AvailableTools := ['view', 'grep'];
Config.AskUserVariant := AskUserVariantElicitation;
Config.Sandbox.Enabled := True;
Config.Sandbox.AllowBypass := True;
Config.FeatureFlags := TDictionary<string, Boolean>.Create;
Config.FeatureFlags.Add('my-flag', True);
Config.AllowedModels := ['claude-sonnet-4.5'];
Config.AuthClientIdMetadataUrl := 'https://example.com/client.json';
Config.MaxOutputTokens := 4096; // limits.max_output_tokens
Config.AgentDirectories := ['C:\repo\.agents'];
Config.HookDirectories := ['C:\repo\.hooks'];
Config.WorkingDirectory := 'C:\repo';
Config.TrustWorkingDirectory := WorkingDirectoryTrustSession; // create only
Config.ImageGeneration.Enabled := obTrue;
Config.ImageGeneration.SaveToDisk := obFalse;
Config.Autopilot.ContinuationEnabled := obTrue;
Config.Autopilot.MaxContinues := 5;
Session := Client.CreateSession(Config);
```

### Named BYOK providers

```pascal
var
  Local: TNamedProviderConfig;
  Llama: TProviderModelConfig;
begin
  Local := Default(TNamedProviderConfig);
  Local.Name := 'local';
  Local.ProviderType := 'openai';
  Local.BaseUrl := 'http://localhost:11434/v1';
  Local.ApiKeyCommand := 'type C:\keys\local.txt'; // apiKeyCommand
  Llama := Default(TProviderModelConfig);
  Llama.Provider := 'local';
  Llama.Id := 'llama3';
  Llama.MaxOutputTokens := 2048;
  Config.Providers := [Local];
  Config.Models := [Llama];
  Config.DefaultProvider := 'local';
  Config.Model := 'local/llama3';
  Config.CapiEnabled := obFalse; // BYOK only
end;
```

The legacy single provider still works: `Config.Provider.BaseUrl` (plus
`ApiKey` or `ApiKeyCommand`) is sent as the named provider `"default"`.

### Idempotent tools and message options

```pascal
Tool := DefineTool('lookup', 'Read-only lookup', Params, Handler);
Tool.Idempotent := True; // safe to retry
Config.Tools := [Tool];

Opts := Default(TMessageOptions);
Opts.Prompt := 'Summarize the diff';
Opts.Source := 'agent-reviewer';  // MessageSource: user, system or agent-<id>
Opts.ClientTurnId := 'turn-42';
Opts.ResponseSchema := TJSONObject.ParseJSONValue(
  '{"type":"object","properties":{"summary":{"type":"string"}}}') as TJSONObject;
Session.Send(Opts); // responseFormat json_schema
```

### Session methods

```pascal
Session.SwitchAutoTier(AutoTierBalance); // session.model.switchAutoTier
Snapshot := Session.RecheckPolicyHelper; // caller frees
try
  ModeResult := Session.SetPermissionMode('allow-all');
  if ModeResult.Reason = PermissionModeReasonManagedPolicy then
    WriteLn('Blocked by enterprise policy');
finally
  Snapshot.Free;
end;
Session.Detach; // session.detach
```

### Resume options

```pascal
Resume := Default(TResumeSessionConfig);
Resume.SessionId := SavedId;
Resume.Streaming := True;
Resume.DisableResume := True;            // suppressResumeEvent
Resume.AllowTranscriptRecovery := True;
Resume.Options.AvailableTools := ['view'];
Session := Client.ResumeSession(Resume);
```

### Callbacks

```pascal
Config.GitHubTokenProvider :=
  function(const Request: TGitHubTokenRequest): TGitHubTokenResult
  begin
    Result := Default(TGitHubTokenResult);
    Result.AccessToken := GetEnvironmentVariable('GH_TOKEN');
    Result.TokenType := 'Bearer';
    Result.ExpiresIn := 3600;
  end;
Config.OnShellAuthenticationRequest :=
  function(const Request: TShellAuthenticationRequest): TShellAuthenticationResponse
  begin
    Result.Accepted := Request.InputKind = 'secret';
    Result.Value := GetEnvironmentVariable('SUDO_PASSWORD');
  end;
Config.StoreMemory :=
  procedure(const Memory: TStoredMemory)
  begin
    WriteLn('Remember: ', Memory.Fact);
  end;
Config.Hooks.OnSubagentStart :=
  function(const Input: TSubagentHookInput; const SessionId: string): string
  begin
    Result := 'Be concise.';
  end;
Config.Hooks.OnSubagentStop :=
  function(const Input: TSubagentHookInput; const SessionId: string): TSubagentStopDecision
  begin
    Result := Default(TSubagentStopDecision);
    Result.ModifiedResponse := Input.Response;
  end;
```

`GitHubTokenProvider` answers `gitHubToken.getToken`, is mutually exclusive with
`GithubToken`, and is released when the session is detached.

### Events and errors

```pascal
Session.OnEvent(EventToolShellOutput,
  procedure(const Event: TSessionEvent)
  begin
    Write(TCopilotSession.ParseShellOutput(Event.Data).Text);
  end);

try
  Session := Client.CreateSession(Config);
except
  on E: EJsonRpcError do
    if Client.LastPolicyHelperFailure.Present then
      WriteLn('Policy helper: ', Client.LastPolicyHelperFailure.Message);
end;
```

### Known limitations

- The runtime-supervised AHP host (`startAhpHost`, `ahp.*` / `host.*`) is not
  available: it is an experimental upstream surface that depends on the
  runtime's in-process hosting library.
- In-process native runtime hosting is not the default connection: the SDK
  spawns the Copilot CLI over stdio (Delphi on Windows, Free Pascal on every
  platform); `CliUrl` (TCP) is not supported yet.
- `TSessionConfig.Instructions` (free-form strings) has no protocol 4
  equivalent and is not sent; use `InstructionDirectories`.
- Shell authentication prompts are answered synchronously, so
  `shellAuthentication.cancel` is acknowledged without further action.
- `SendAndWait` returns the `session.send` result once the message is
  admitted; it does not wait for `session.idle`. Wait for `session.idle` with
  an event handler (see Quick Start) before disconnecting or stopping.
- `TUserInputResponse.Accepted` is kept for source compatibility but is not
  sent (protocol 4 replies are `{answer, wasFreeform}`); `wasFreeform` is
  `true` when the answer is not one of the offered choices.
- The `e2e/` suite (fpcunit, replay proxy) has not been updated for Free
  Pascal and does not build yet; `tests/ProtocolTests.dpr` and the
  conformance client cover the protocol.

## Architecture

The SDK mirrors the architecture of all other SDKs in this repository:

```
TCopilotClient
  |-- Spawns CLI process (copilot --headless --no-auto-update --log-level info --stdio)
  |-- TJsonRpcClient (Content-Length framed JSON-RPC 2.0 over pipes)
  |     |-- Reader thread (reads CLI stdout, delivers responses and notifications)
  |     |-- Pending requests (TEvent-based futures)
  |     |-- Request handlers (server->client calls, each on a worker thread)
  |-- Sessions (TCopilotSession)
        |-- Event handlers (wildcard and typed, called on the reader thread)
        |-- Tool, permission, elicitation and command handlers
        |     (answer broadcast session events, each on a worker thread)
        |-- User input, exit plan mode and hook handlers
```

### Custom tools, permissions, elicitations and commands (protocol 4)

The CLI never sends `tool.call` or `permission.request` requests. These
requests arrive as broadcast `session.event` notifications, and the session
that owns the handler answers each with a session RPC:

| Event | Handler | Answer |
|-------|---------|--------|
| `external_tool.requested` | the tool's `Handler` | `session.tools.handlePendingToolCall {sessionId, requestId, result \| error}` |
| `permission.requested` | `OnPermissionRequest` | `session.permissions.handlePendingPermissionRequest {sessionId, requestId, result: {kind}}` |
| `elicitation.requested` | `OnElicitationRequest` | `session.ui.handlePendingElicitation {sessionId, requestId, result: {action, content}}` |
| `command.execute` | the command's `Handler` | `session.commands.handlePendingCommand {sessionId, requestId, error?}` |
| `mcp.oauth_required` | `OnMcpAuthRequest` | `session.mcp.oauth.handlePendingRequest {sessionId, requestId, result}` |

Handlers run on worker threads, so they may block and call the SDK. Tool
requests for tools this client did not register, or flagged
`hasHandler: false`, are left to other clients; a request that
`external_tool.completed` resolves meanwhile is not answered. A `{"success":
false}` answer (another client answered first) is not an error.

The runtime sends `mcp.oauth_required` only to a registered consumer: when
`OnMcpAuthRequest` is assigned, `CreateSession` and `ResumeSession` call
`session.eventLog.registerInterest` for it (`Session.RegisterEventInterest`
does it on a live session). The handler returns an access token, or `''` to
cancel.

### Transport Protocol

Messages are framed using the LSP base protocol:

```
Content-Length: <byte-count>\r\n
\r\n
<JSON-RPC message>
```

### JSON-RPC Methods

**Client -> Server (requests):**
- `connect` - Handshake (clientInfo, protocol version); falls back to `ping`
- `ping` - Verify connectivity and protocol version
- `session.create` - Create a new session (protocol 4 grouped payload)
- `session.resume` - Resume an existing session (protocol 4 grouped payload)
- `session.send` - Send a message to a session
- `session.getMessages` - Get session history
- `session.detach` - Detach from a session (`Disconnect` / `Detach`)
- `session.abort` - Abort current processing
- `session.delete` - Delete a session permanently
- `session.list` - List all sessions
- `session.setForeground` - Set foreground session (TUI mode)
- `session.model.switchAutoTier` - Request an Auto routing tier
- `session.managedSettings.recheckPolicyHelper` - Re-run the Policy Helper
- `session.permissions.setMode` - Change the permission mode
- `session.permissions.getCapabilities` / `session.permissions.configure` - Permission capabilities and policy (host policy pre-check)
- `session.tools.handlePendingToolCall` / `session.tools.reportProgress` - Answer a tool request, report tool progress
- `session.permissions.handlePendingPermissionRequest` - Answer a permission request
- `session.ui.handlePendingElicitation` - Answer an elicitation
- `session.commands.handlePendingCommand` - Answer a slash command
- `session.mcp.oauth.handlePendingRequest` - Answer an MCP OAuth request
- `session.eventLog.registerInterest` - Receive `mcp.oauth_required` (sent when `OnMcpAuthRequest` is set)
- `commands.list` - Runtime command catalog (`ListCommands`)
- `contextBoard.getConsolidationPrompt` - Context board consolidation prompt
- `managedSettings.clearCache` - Clear cached managed settings
- `mcp.secrets.save` / `mcp.secrets.delete` / `mcp.secrets.deleteServer` - MCP secret store
- `permissions.extensionApprovals.grant` / `.list` / `.revoke` - Plugin extension approvals
- `network.setProvider` - Register network callbacks

**Server -> Client (notifications):**
- `session.event` - Session events (assistant.message, session.idle, etc.),
  including the broadcast requests above
- `session.lifecycle` - Session lifecycle events (created, deleted, etc.)

**Server -> Client (requests):**
- `userInput.request` - Request input from the user (ask_user)
- `exitPlanMode.request` - Ask whether to leave plan mode (`OnExitPlanModeRequest`)
- `hooks.invoke` - Invoke a hook handler (including `subagentStart` / `subagentStop`)
- `hostPolicy.preCheck` - Host policy pre-check (`HostPolicyPreCheck`)
- `gitHubToken.getToken` - Mint a GitHub token (`GitHubTokenProvider`)
- `shellAuthentication.request` / `shellAuthentication.cancel` - Shell authentication prompts
- `memoryStore.store` - Store a memory (`StoreMemory`)
- `network.resolveProxy` / `network.authenticateNegotiate` / `network.authenticateBasic` - Network callbacks

## API Reference

### TCopilotClient

The main entry point. Manages the CLI server connection and session lifecycle.

```pascal
var
  Opts: TCopilotClientOptions;
  Client: TCopilotClient;
begin
  Opts := Default(TCopilotClientOptions);
  Opts.CliPath := 'C:\Program Files\copilot\copilot.exe';
  Opts.LogLevel := 'debug';

  Client := TCopilotClient.Create(Opts);
  try
    Client.Start;
    // ... use sessions ...
  finally
    Client.Stop;
    Client.Free;
  end;
end;
```

#### Methods

| Method | Description |
|--------|-------------|
| `Create` / `Create(Options)` | Constructor with optional configuration |
| `Start` | Spawn CLI process and connect |
| `Stop` | Terminate CLI process and clean up |
| `Ping` | Verify connectivity, returns `TPingResponse` |
| `CreateSession(Config)` | Create a new session |
| `ResumeSession(Config)` | Resume an existing session |
| `GetSessionMetadata(Id)` | Retrieve session metadata |
| `SetForegroundSessionId(Id)` | Set the foreground session (TUI) |
| `ListSessions` / `ListSessions(Filter)` | List sessions |
| `DeleteSession(Id)` | Permanently delete a session |
| `OnLifecycle(Handler)` | Subscribe to lifecycle events |
| `ClearManagedSettingsCache` | Clear cached enterprise managed settings |
| `McpSecretsSave(SecretId, Value, ConfigDir)` | Save an MCP credential, returns `TMcpSecretsSaveResult` |
| `McpSecretsDelete(SecretId, ConfigDir)` | Delete an MCP credential |
| `McpSecretsDeleteServer(ServerName, ConfigDir)` | Delete the MCP credentials indexed for a server |
| `ExtensionApprovalsGrant(SessionId, RequestId)` | Persist a pending plugin extension approval |
| `ExtensionApprovalsList(SessionId)` | List plugin extension approvals |
| `ExtensionApprovalsRevoke(ExtensionName, InstallationKey, SessionId)` | Revoke a plugin extension approval |
| `ListCommands` / `ListCommands(Options)` | Runtime command catalog (`commands.list`, experimental) |
| `GetContextBoardConsolidationPrompt` | Context board consolidation prompt (experimental) |
| `LastPolicyHelperFailure` | Policy Helper failure of the last failed create/resume |

### TCopilotSession

Represents a conversation session.

```pascal
var
  Config: TSessionConfig;
  Session: TCopilotSession;
  Unsub: TUnsubscribeProc;
  MsgOpts: TMessageOptions;
begin
  Config := Default(TSessionConfig);
  Config.Model := 'gpt-4';
  Config.Streaming := True;

  Session := Client.CreateSession(Config);

  // Subscribe to a specific event type
  Unsub := Session.OnEvent('assistant.message',
    procedure(const Event: TSessionEvent)
    begin
      WriteLn(Event.Data.GetValue<string>('content', ''));
    end
  );

  // Send and wait
  MsgOpts := Default(TMessageOptions);
  MsgOpts.Prompt := 'Hello!';
  var Response := Session.SendAndWait(MsgOpts, 30000);
  Response.Free;

  // Unsubscribe
  Unsub();

  // Clean up
  Session.Disconnect;
end;
```

#### Methods

| Method | Description |
|--------|-------------|
| `Send(Options)` | Send a message (returns once admitted) |
| `SendAndWait(Options, Timeout)` | Send a message and return the `session.send` result (does not wait for `session.idle`) |
| `Abort` | Abort current processing (errors are raised) |
| `GetMessages` | Get message history |
| `Disconnect` | Detach from the session |
| `Detach` | Detach from the session (`session.detach`) |
| `SwitchAutoTier(Tier)` | Request an Auto routing tier |
| `RecheckPolicyHelper` | Re-run the enterprise Policy Helper |
| `SetPermissionMode(Mode)` | Change the permission mode |
| `GetPermissionCapabilities` | `session.permissions.getCapabilities` |
| `ConfigurePermissions(Params)` | `session.permissions.configure` (returns `success`) |
| `ConfigureHostPolicyPreCheck(Options)` | Declare the host policy pre-check (experimental) |
| `RegisterEventInterest(EventType)` | `session.eventLog.registerInterest` (returns the handle) |
| `On_(Handler)` | Subscribe to all events |
| `OnEvent(Type, Handler)` | Subscribe to specific event type |
| `Off(HandlerId)` | Remove a handler |
| `ParseToolProgress(Data)` | Decode a `tool.execution_progress` event (class function) |

### Tools

Define custom tools that the assistant can invoke:

```pascal
uses
  Copilot.DefineTool;

var
  CalcTool: TTool;
begin
  CalcTool := DefineTool(
    'calculate',
    'Perform a calculation',
    TJSONObject.ParseJSONValue(
      '{"type":"object","properties":{"expression":{"type":"string"}},' +
      '"required":["expression"]}') as TJSONObject,
    function(const Args: TJSONObject;
      const Inv: TToolInvocation): TToolResultObject
    begin
      var Expr := Args.GetValue<string>('expression', '');
      // ... evaluate expression ...
      Result := ToolSuccess('Result: 42');
    end
  );
end;
```

Helper functions for tool results:
- `ToolSuccess(Text)` - Create a successful result (sent as the plain text)
- `ToolFailure(ErrorMsg)` - Create a failed result (sent as
  `{"textResultForLlm": ErrorMsg, "resultType": "failure"}`)

A tool with a `Handler` is declared with `hasHandler: true` and answered from
the `external_tool.requested` event; a tool without one is declared with
`hasHandler: false` and left to another client. The handler runs on a worker
thread. `TToolInvocation` carries `ToolCallId`, `ToolName`, `RequestId`,
`SessionId`, `WorkingDirectory`, `Traceparent`/`Tracestate` and
`ReportProgress` (see
[Tool Progress, MCP Tool Deferral, and Extension Sources](#tool-progress-mcp-tool-deferral-and-extension-sources)).
An exception raised by the handler is sent as the call's `error`.

### Permissions

Handle permission requests from the assistant. Setting `OnPermissionRequest`
sends `permissions.request: true`; without a handler the runtime denies custom
tools without asking. Decide with a protocol 4 kind:

| Decision | Sent as |
|----------|---------|
| `pdApproveOnce` | `approve-once` |
| `pdApproveForSession` | `approve-for-session` |
| `pdApproveForLocation` | `approve-for-location` |
| `pdReject` | `reject` (with `Result.Feedback` when not empty) |
| `pdUserNotAvailable` | `user-not-available` |
| `pdNoResult` | nothing: another client answers |
| `pdApproved` (legacy alias) | `approve-once` |
| `pdDeniedByUser`, `pdDeniedByPolicy` (legacy aliases) | `reject` |

```pascal
Config.OnPermissionRequest :=
  function(const Req: TPermissionRequest): TPermissionResult
  begin
    Result := Default(TPermissionResult);
    if Req.Kind = 'read' then
      Result.Decision := pdApproveOnce
    else
    begin
      Result.Decision := pdReject;
      Result.Feedback := 'Only reads are allowed';
    end;
  end;
```

`Req.Kind` is the wire kind (`custom-tool`, `read`, `write`, `shell`, `url`,
`mcp`, ...), `Req.Resource` the path, command, URL or tool name and
`Req.RequestJson` the whole `permissionRequest` object. A handler that raises
is answered `user-not-available`; requests already resolved by a
`permissionRequest` hook are not passed to the handler.

### User Input

Handle user input requests (enables the ask_user tool):

```pascal
Config.OnUserInputRequest :=
  function(const Req: TUserInputRequest): TUserInputResponse
  begin
    WriteLn('Agent asks: ', Req.Question);
    Result := Default(TUserInputResponse);
    ReadLn(Result.Answer);
  end;
```

The reply is `{answer, wasFreeform}`; `wasFreeform` is `false` when the answer
is one of `Req.Choices`.

### Elicitation and Slash Commands

`OnElicitationRequest` (sends `requestElicitation`) answers
`elicitation.requested`: set `Action` to `ElicitationActionAccept` (with the
submitted values in `ContentJson`), `ElicitationActionDecline` or
`ElicitationActionCancel`. A handler that raises is answered `cancel`.

```pascal
Config.OnElicitationRequest :=
  function(const Req: TElicitationRequest): TElicitationResponse
  begin
    Result := Default(TElicitationResponse);
    Result.Action := ElicitationActionAccept;
    Result.ContentJson := '{"name":"Ada"}';
  end;
```

`TSessionConfig.Commands` declares slash commands (`interaction.commands`);
each command's `Handler` answers `command.execute`. Raise an exception to
report a failure; a command without a handler is answered
`Unknown command: <name>`.

```pascal
SetLength(Config.Commands, 1);
Config.Commands[0].Name := 'deploy';
Config.Commands[0].Description := 'Deploy the app';
Config.Commands[0].Handler :=
  procedure(const Context: TCommandContext)
  begin
    WriteLn('Deploying ', Context.Args);
  end;
```

### Hooks

Intercept session lifecycle events:

```pascal
var
  Hooks: TSessionHooks;
begin
  Hooks.OnPreToolUse :=
    function(const Input: TPreToolUseHookInput;
      const SessionId: string): TPreToolUseHookOutput
    begin
      WriteLn('About to use tool: ', Input.ToolName);
      Result.PermissionDecision := 'allow';
    end;

  Config.Hooks := Hooks;
end;
```

### Session Lifecycle Events

Monitor session lifecycle at the client level:

```pascal
var
  Unsub: TUnsubscribeProc;
begin
  Unsub := Client.OnLifecycle(
    procedure(const Event: TSessionLifecycleEvent)
    begin
      WriteLn('Lifecycle: ', Event.EventType, ' session=', Event.SessionId);
    end
  );

  // Later: Unsub() to unsubscribe
end;
```

### Session Idle Timeout

Configure automatic session cleanup after a period of inactivity:

```pascal
var
  Opts: TCopilotClientOptions;
begin
  Opts := Default(TCopilotClientOptions);
  Opts.SessionIdleTimeoutSeconds := 300;

  Client := TCopilotClient.Create(Opts);
end;
```

### SessionFs (Persistent Session Filesystem)

SessionFs provides a virtual filesystem scoped to each session, enabling persistent state across compaction boundaries and session resumes.

```pascal
var
  Opts: TCopilotClientOptions;
begin
  Opts := Default(TCopilotClientOptions);
  Opts.SessionFs.WorkspaceRoot := '/repo';
  Opts.SessionFs.StateRoot := '/state';
  Opts.SessionFs.PathStyle := 'posix';

  Client := TCopilotClient.Create(Opts);
end;
```

### Session Metadata

Retrieve metadata about a session:

```pascal
var
  Meta: TSessionMetadata;
begin
  Meta := Client.GetSessionMetadata('session-123');
  WriteLn('Model: ', Meta.Model);
  WriteLn('Status: ', Meta.Status);
  WriteLn('Messages: ', Meta.MessageCount);
end;
```

### Skills and Sub-Agent Orchestration

Register skill directories and control sub-agent behavior:

```pascal
Config.SkillDirectories := ['./skills'];
Config.DisabledSkills := ['test-skill'];
Config.IncludeSubAgentStreamingEvents := True;
```

- `SkillDirectories` - list of directories containing skill definitions
- `DisabledSkills` - list of skill names to explicitly disable
- `IncludeSubAgentStreamingEvents` - surfaces streaming events from sub-agents

### System Message Customization

Customize the system prompt:

```pascal
Config.SystemMessage.Mode := 'customize';
// Sections can be configured via the Sections dictionary
```

### Instructions

Add custom instructions to the session:

```pascal
Config.Instructions := [
  'Always respond in French.',
  'Use formal language.'
];
```

### BYOK (Bring Your Own Key)

Use a custom model provider:

```pascal
Config.Provider.ProviderType := 'openai';
Config.Provider.BaseUrl := 'https://api.openai.com/v1';
Config.Provider.ApiKey := 'sk-...';
Config.Model := 'gpt-4';
```

### Streaming

When `Streaming` is True, you receive delta events:

```pascal
Session.On_(
  procedure(const Event: TSessionEvent)
  begin
    case IndexStr(Event.EventType, [
      'assistant.message_delta',
      'assistant.message',
      'assistant.reasoning_delta',
      'session.idle'
    ]) of
      0: Write(Event.Data.GetValue<string>('content', ''));
      1: WriteLn;  // Final message
      2: Write('[Reasoning] ', Event.Data.GetValue<string>('content', ''));
      3: WriteLn('[Idle]');
    end;
  end
);
```

### Infinite Sessions

Sessions persist workspace state to `~/.copilot/session-state/{sessionId}`. Compaction events are emitted:

- `session.compaction_start` - Compaction has begun
- `session.compaction_complete` - Compaction finished

### Image Generation

Request image responses:

```pascal
MsgOpts.ResponseFormat := rfImage;
MsgOpts.ImageOptions.Size := '1024x1024';
MsgOpts.ImageOptions.Quality := 'hd';
MsgOpts.ImageOptions.Style := 'natural';
MsgOpts.Prompt := 'Generate a sunset over mountains';
```

## Recent Features (v2.4–v2.5)

Fields added in the v2.4 and v2.5 upstream syncs. Unless noted, they are fields of
`TSessionConfig` (passed to `CreateSession`); a few live on `TCopilotClientOptions`
or `TMessageOptions`. JSON-valued fields (e.g. `ToolSearch`) take a JSON string.

### v2.5 session options

- **Reasoning effort** — `Config.ReasoningEffort` (`'low'`/`'medium'`/`'high'`).
- **Tool search** — `Config.ToolSearch` (JSON string).
- **Session rewind** — `Config.RewindEnabled`.
- **Content exclusion** — `Config.ContentExclusion`.
- **Additional directories** — `Config.AdditionalDirectories` (`TArray<string>`).
- **Disabled MCP servers** — `Config.DisabledMcpServers` (`TArray<string>`).
- **GitHub MCP tool config** — `Config.GithubMcpToolConfig` (JSON string).
- **Canvas provider** — `Config.CanvasProvider` (JSON string).
- **Custom agents local-only** — `Config.CustomAgentsLocalOnly`.
- **Permission decision context** — `Config.DecisionContext` (JSON string).
- **User-prompt-transformed hook** — `Config.Hooks.OnUserPromptTransformed`.
- **Built-in plugin directories** — `Config.BuiltinPluginDirectories` (`TArray<string>`).
- **Agent-factory args schema** — `Config.ArgsSchema` (JSON string).
- **In-process FFI transport** — `Config.InProcess`.
- **Experimental mode** — `Config.ExperimentalMode`.

### v2.4 session options

- **BYOK bearer token provider** — `Options.BearerTokenProvider` (`TBearerTokenProvider`).
- **HTTP request handler** — `Options.RequestHandler` (`TCopilotRequestHandler`).
- **MCP OAuth token handler** — `Config.OnMcpAuthRequest` (`TMcpAuthHandler`).
- **Session citations** — `Config.EnableCitations`.
- **Excluded built-in agents** — `Config.ExcludedBuiltinAgents` (`TArray<string>`).
- **Session spending limits** — `Config.SessionLimits.MaxAiCredits`.
- **Session memory** — `Config.Memory.Enabled`.
- **OTLP protocol** — `Config.OtlpProtocol`.
- **WebSocket transport** — `Config.EnableWebSocketResponses`.
- **Experiment assignments** — `Config.ExpAssignments`.
- **Post/pre-tool hooks** — `Config.Hooks.OnPostToolUse`, `Config.Hooks.OnPreMcpToolCall`.
- **Per-message overrides** — `MsgOpts.AgentMode`, `MsgOpts.DisplayPrompt`.
- **Constants** — `ToolDeferAuto`/`ToolDeferNever`, `SectionPreamble`/`SectionPreserve`, `GitHubCommit`/`GitHubRepository`.

### Reasoning effort and tool search

```pascal
Config := Default(TSessionConfig);
Config.ReasoningEffort := 'high';
Config.ToolSearch := '{"enabled":true}';
Session := Client.CreateSession(Config);
```

### Session rewind

```pascal
Config := Default(TSessionConfig);
Config.RewindEnabled := True;
Session := Client.CreateSession(Config);
```

### Content exclusion and additional directories

```pascal
Config := Default(TSessionConfig);
Config.ContentExclusion := True;
Config.AdditionalDirectories := ['C:\shared', 'C:\reference'];
Session := Client.CreateSession(Config);
```

### BYOK bearer token provider

```pascal
Opts := Default(TCopilotClientOptions);
Opts.BearerTokenProvider :=
  function(const Args: TProviderTokenArgs): string
  begin
    // Return a fresh bearer token for Args.SessionId
    Result := 'Bearer-token-value';
  end;
Client := TCopilotClient.Create(Opts);
```

### Session spending limits

```pascal
Config := Default(TSessionConfig);
Config.SessionLimits.MaxAiCredits := 500;
Session := Client.CreateSession(Config);
```

## Thread Safety

- All public methods on `TCopilotClient` and `TCopilotSession` use `TCriticalSection` for thread safety.
- Event handlers (`On_`, `OnEvent`, `OnLifecycle`) are called on the
  connection's reader thread, which also delivers RPC responses: keep them
  short and do not call blocking SDK methods (any RPC, such as `Abort` or
  `GetMessages`) from them. Signal another thread instead (see Quick Start).
- Tool, permission, elicitation, command, user input, exit plan mode, hook
  and host policy handlers run on worker threads; they may block and call the
  SDK. Handlers of one session can run concurrently, so they must be
  thread-safe.
- `Stop` (and `Free`) closes the CLI's stdin, waits for it to exit (killing
  it after 3 seconds) and waits up to 5 seconds for running handlers; a
  handler that is still running after that keeps its session and the
  connection objects allocated rather than freed.

## Protocol Version

The SDK speaks SDK protocol 4 (`Copilot.SdkProtocolVersion.pas`). `Start` sends `connect` (falling back to `ping` on runtimes without it) and accepts exactly protocol version 4; any other version, or a server that reports none, raises `SDK protocol version mismatch: ...` during `Start`.

## Unit Structure

| Unit | Description |
|------|-------------|
| `Copilot.Client` | Main client class, process management |
| `Copilot.Session` | Session class, event handling |
| `Copilot.JsonRpc` | JSON-RPC 2.0 transport layer (`EJsonRpcError`) |
| `Copilot.JsonCompat` | JSON helpers; under Free Pascal also a `System.JSON`-compatible `TJSONValue` family |
| `Copilot.Types` | All type definitions, records, callbacks |
| `Copilot.DefineTool` | Tool definition helpers |
| `Copilot.SessionParams` | SDK protocol 4 grouped session payloads (`GroupSessionParams`) |
| `Copilot.SdkProtocolVersion` | Protocol version constant |

## Platform Support

- Windows with Delphi: spawns the CLI with Win32 `CreateProcess` and pipes.
- Windows, Linux and macOS with Free Pascal 3.2.2+: spawns the CLI with
  `TProcess` (`fcl-process`). Linux/macOS programs must list `cthreads` first
  in their `uses` clause. On Unix the SDK ignores `SIGPIPE` (unless the
  application installed its own handler) so a CLI that exits cannot kill the
  program; writes then fail with an exception instead.
- A `CliPath` ending in `.js` (for example the CLI's `npm-loader.js`) runs
  through `node`; any other path runs directly. `COPILOT_CLI_PATH` is used
  when `CliPath` is empty.

## Running Tests

Protocol tests (Free Pascal, node on `PATH`; they drive the real client
against `tests/fake_cli.js`, a scripted fake CLI, and exit with code 1 on a
failure):

```bash
cd delphi/tests
mkdir -p obj
fpc -Sd -Fu../src -FUobj -FEobj ProtocolTests.dpr && ./obj/ProtocolTests
```

`tests/TestClient.pas` holds DUnitX unit tests for Delphi (build and run it
with a DUnitX runner from the IDE).

The conformance client runs the shared protocol conformance scenarios
against a real CLI; see [conformance/README.md](conformance/README.md).

## License

See the LICENSE file in the repository root.
