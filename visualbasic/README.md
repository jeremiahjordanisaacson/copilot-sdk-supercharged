# Copilot SDK for Visual Basic .NET

Visual Basic .NET SDK for programmatic control of the GitHub Copilot CLI.

> **Note:** This SDK is in public preview and may change in breaking ways.

## Installation

The Visual Basic package (`CopilotSDK.Supercharged.VB`) is not published to NuGet yet, so reference the project from a clone of this repository:

```bash
git clone https://github.com/jeremiahjordanisaacson/copilot-sdk-supercharged.git
dotnet add reference path/to/copilot-sdk-supercharged/visualbasic/CopilotSDK.Supercharged.VB.vbproj
```

Or add the project reference to your `.vbproj` by hand:

```xml
<ProjectReference Include="..\copilot-sdk-supercharged\visualbasic\CopilotSDK.Supercharged.VB.vbproj" />
```

## Quick Start

```vb
Imports GitHub.Copilot.SDK

' Create and start client
Using client As New CopilotClient()
    Await client.StartAsync()

    ' Create a session (OnPermissionRequest is required)
    Dim session = Await client.CreateSessionAsync(New SessionConfig With {
        .Model = "gpt-4",
        .OnPermissionRequest = PermissionHandlers.ApproveAll()
    })

    ' Listen for events
    Dim done As New TaskCompletionSource(Of Boolean)()

    session.On(Sub(evt)
        If TypeOf evt Is AssistantMessageEvent Then
            Console.WriteLine(DirectCast(evt, AssistantMessageEvent).Data?.Content)
        ElseIf TypeOf evt Is SessionIdleEvent Then
            done.TrySetResult(True)
        End If
    End Sub)

    ' Send a message and wait for completion
    Await session.SendAsync(New MessageOptions With { .Prompt = "What is 2+2?" })
    Await done.Task
End Using
```

## Tool Progress, MCP Tool Deferral, and Extension Sources

Under SDK protocol 4 the CLI never sends `tool.call` or `permission.request` requests. Custom tool
calls, permission prompts, elicitations, slash commands and MCP OAuth requests arrive as broadcast
session events (`external_tool.requested`, `permission.requested`, `elicitation.requested`,
`command.execute`, `mcp.oauth_required`). The session runs your handler off the transport's read
loop and answers with the matching session RPC (`session.tools.handlePendingToolCall`,
`session.permissions.handlePendingPermissionRequest`, `session.ui.handlePendingElicitation`,
`session.commands.handlePendingCommand`, `session.mcp.oauth.handlePendingRequest`). Tools with a
handler are declared with `hasHandler: true`, and `permissions.request: true` is sent when
`OnPermissionRequest` is set (without it the runtime denies custom tools instead of asking). A
session only answers for tools it registered, so several clients can share a session. The APIs
marked experimental below need a runtime that implements them; older runtimes answer with a
method-not-found `JsonRpcException` (`Code = -32601`), which tool progress swallows.

### Tool progress (experimental)

Set `InvocationHandler` instead of `Handler` on a `DefineTool` to receive the call's
`ToolInvocation` (`SessionId`, `ToolCallId`, `ToolName`, `Arguments`, `RequestId`). Call
`Await invocation.ReportProgressAsync(message)` to send `session.tools.reportProgress`; the runtime
emits a `ToolExecutionProgressEvent` (`tool.execution_progress`) whose `Data` has the call's
`ToolCallId` and the message verbatim in `ProgressMessage`. Reporting is best-effort: failures
(including CLI 1.0.113, which lacks the method) are swallowed and never fail the tool call, and calls
after the handler returned or after a disconnect do nothing.

```vb
Dim buildTool As New DefineTool With {
    .Name = "build_project",
    .Description = "Build the project",
    .InvocationHandler = Async Function(input, invocation)
                             Await invocation.ReportProgressAsync("Restoring packages")
                             Await RestorePackagesAsync()
                             Await invocation.ReportProgressAsync("Compiling")
                             Return Await CompileAsync()
                         End Function
}

Dim session = Await client.CreateSessionAsync(New SessionConfig With {
    .Tools = New List(Of DefineTool) From {buildTool},
    .OnPermissionRequest = PermissionHandlers.ApproveAll()
})
session.On(Of ToolExecutionProgressEvent)(Sub(evt) Console.WriteLine($"[{evt.Data.ToolCallId}] {evt.Data.ProgressMessage}"))
```

### MCP tool deferral

Set `DeferTools` on `MCPStdioServerConfig` or `MCPHttpServerConfig` (sent as `deferTools` only when
set): `McpDeferTools.Never` keeps the server's tools in the model's initial tool list even when tool
search is enabled, `McpDeferTools.Auto` lets the runtime defer them behind tool search, and
`Nothing` uses the runtime default. Both classes are sent with camelCase keys through their `ToWire()`.

```vb
Dim session = Await client.CreateSessionAsync(New SessionConfig With {
    .McpServers = New Dictionary(Of String, Object) From {
        {"github", New MCPHttpServerConfig With {.Type = "http", .Url = "https://api.githubcopilot.com/mcp/", .DeferTools = McpDeferTools.Never}},
        {"docs", New MCPStdioServerConfig With {.Command = "node", .Args = New List(Of String) From {"docs-server.js"}, .DeferTools = McpDeferTools.Auto}}
    },
    .OnPermissionRequest = PermissionHandlers.ApproveAll()
})
```

### Extension sources and paths

`ExtensionSources` and `ExtensionPaths` on `SessionConfig` and `ResumeSessionConfig` are sent as the
root-level `extensionSources` and `extensionPaths`. `ExtensionSources` has optional `User`, `Project`
and `Plugins` (`Boolean?`) and only the members that are set are sent (for example
`Plugins = False` excludes plugin extension processes). `ExtensionPaths` lists standalone
`extension.mjs` / `extension.cjs` / `extension.js` modules trusted by the host; it is sent whenever it
is set, including an empty list, which on resume removes previously supplied entries. Relative paths
resolve against the session working directory. Neither option enables extensions or grants trust, a
warm resume cannot change source overrides, and both require a supporting runtime.

```vb
Dim session = Await client.CreateSessionAsync(New SessionConfig With {
    .ExtensionSources = New ExtensionSources With {.Plugins = False},
    .ExtensionPaths = New List(Of String) From {"./extensions/audit/extension.mjs"},
    .OnPermissionRequest = PermissionHandlers.ApproveAll()
})
```

### Host policy pre-check (experimental)

`HostPolicyPreCheck` (`HostPolicyPreCheckOptions`: `PolicyRevision` and `OnRequest`) on
`SessionConfig` or `ResumeSessionConfig` registers a non-prompting host policy callback before
`session.create` / `session.resume` is sent; it is never part of the payload. After the session
starts, the client calls `session.permissions.getCapabilities` and, only when
`PermissionsCapabilities.HostPolicyPreCheck` is `True`, sends `session.permissions.configure` with
`hostPolicyPreCheck: { enabled: true, policyRevision }`. The runtime then sends `hostPolicy.preCheck`
requests (`HostPolicyPreCheckRequest`), and your callback returns a `HostPolicyPreCheckResult` whose
`Decision` is `HostPolicyPreCheckDecision.Approve` (the request proceeds) or
`HostPolicyPreCheckDecision.Defer` (the normal Assisted Permissions flow decides), with the policy
revision it used. The callback must decide without prompting or side effects. Re-supply the option
on resume; unsupported and remote runtimes ignore it. The raw RPCs are
`session.GetPermissionCapabilitiesAsync()` and `session.ConfigurePermissionsAsync(PermissionsConfigureParams)`.

```vb
Dim session = Await client.CreateSessionAsync(New SessionConfig With {
    .OnPermissionRequest = PermissionHandlers.ApproveAll(),
    .HostPolicyPreCheck = New HostPolicyPreCheckOptions With {
        .PolicyRevision = 7,
        .OnRequest = Function(request) Task.FromResult(New HostPolicyPreCheckResult With {
            .Decision = If(PolicyAllows(request.PermissionRequest), HostPolicyPreCheckDecision.Approve, HostPolicyPreCheckDecision.Defer),
            .PolicyRevision = request.PolicyRevision
        })
    }
})
```

### Runtime command catalog and context board prompt (experimental)

`client.ListCommandsAsync(includeUnavailable:=True)` calls the server-scoped `commands.list` (not the
session's commands) and returns a `CommandList` of `SlashCommandInfo` (`Name`, `Description`, `Kind`
(`"builtin"`, `"skill"` or `"client"`), `AllowDuringAgentExecution`, plus optional `Aliases`, `Input`,
`DisplayName` and more). `includeUnavailable` also returns the commands that are unavailable in the
current context; it and `forgeAgentEnabled` are sent only when supplied.
`client.GetContextBoardConsolidationPromptAsync()` returns the runtime-owned instructions
(`contextBoard.getConsolidationPrompt`) for an agent that consolidates a session context board.

```vb
Dim catalog = Await client.ListCommandsAsync(includeUnavailable:=True)
For Each info In catalog.Commands
    Console.WriteLine($"/{info.Name} [{info.Kind}] {info.Description}")
Next
Dim prompt = Await client.GetContextBoardConsolidationPromptAsync()
```

### Event `OccurredAt`

`SessionEvent.OccurredAt` is the envelope's `occurredAt` when the runtime sends it: on copies of
events recorded later, such as a sub-agent's event forwarded to its parent, `Timestamp` is when the
copy was recorded and `OccurredAt` is when the event happened.

```vb
session.On(Sub(evt As SessionEvent)
               Console.WriteLine($"{evt.Type} happened at {If(evt.OccurredAt, evt.Timestamp)}")
           End Sub)
```

## What's New in v3.1.0

Parity with the Microsoft Copilot SDK 2.0.3-preview.0. The new client methods below call
server-scoped RPCs that require **Copilot CLI 1.0.116 or newer**; older CLIs answer with a JSON-RPC
method-not-found error, thrown as a `JsonRpcException` (`Code = -32601`) like any other RPC error.

### MCP secret store

Save and delete legacy MCP configuration credentials in the runtime-owned secret store
(`mcp.secrets.save`, `mcp.secrets.delete`, `mcp.secrets.deleteServer`). Each method also takes an
optional `configDir`. The secret value is never logged.

```vb
Dim saved = Await client.McpSecretsSaveAsync("my-server-token", Environment.GetEnvironmentVariable("MY_SERVER_TOKEN"))
Console.WriteLine(If(saved.UsedKeychain, "Stored in the OS keychain", "Stored in the file backend"))

Await client.McpSecretsDeleteAsync("my-server-token")
Await client.McpSecretsDeleteServerAsync("my-server") ' every legacy credential indexed for the server
```

### Plugin extension approvals

Persist, list and revoke user-scoped approvals for installed plugin extensions
(`permissions.extensionApprovals.grant`, `.list`, `.revoke`). `ExtensionApprovalsListAsync` and
`ExtensionApprovalsRevokeAsync` take an optional `sessionId` to use an attached session's
configuration profile.

```vb
' Persist a pending extension permission request before answering it normally
Dim grant = Await client.ExtensionApprovalsGrantAsync(session.SessionId, requestId)
If grant.Granted Then Console.WriteLine($"Approved {grant.Approval.ExtensionName}")

Dim listed = Await client.ExtensionApprovalsListAsync()
For Each approval In listed.Approvals
    ' ExtensionName, PluginName, Capabilities, GrantedAt, InstallationKey, InstallationLabel
    Dim result = Await client.ExtensionApprovalsRevokeAsync(approval.ExtensionName, approval.InstallationKey)
    Console.WriteLine($"{approval.ExtensionName} revoked: {result.Revoked}")
Next
```

### Ask-user image attachments

The client now answers `userInput.request` (the ask_user tool). Set `OnUserInputRequest` on
`SessionConfig` or `ResumeSessionConfig` to receive a `UserInputRequest` (`Question`, `Choices`,
`AllowFreeform`, `RequestId`, and `Meta` for the opaque `_meta` object) and return a
`UserInputResponse`. When the runtime accepts images in the answer, `ImageAttachmentConstraints`
(`AllowedMimeTypes`, `MaxBytesPerImage`, `MaxCount`) is set; it is `Nothing` otherwise. Answer with
`Attachments`, a list of `UserInputImageAttachment` (base64 `Data`, `MimeType`, optional `Description`
and `DisplayName`; the wire `type` is always `"image"`). `attachments` is sent only when set.
Image-only answers use `Answer = ""` and `WasFreeform = True`; the runtime enforces the limits. The
answer-only `OnUserInput` handler is used when `OnUserInputRequest` is not set.

```vb
Dim session = Await client.CreateSessionAsync(New SessionConfig With {
    .OnPermissionRequest = PermissionHandlers.ApproveAll(),
    .OnUserInputRequest = Function(request)
                              Dim constraints = request.ImageAttachmentConstraints
                              If constraints IsNot Nothing AndAlso constraints.AllowedMimeTypes.Contains("image/png") Then
                                  Dim image As New UserInputImageAttachment With {
                                      .Data = Convert.ToBase64String(IO.File.ReadAllBytes("screenshot.png")),
                                      .MimeType = "image/png",
                                      .DisplayName = "screenshot.png"
                                  }
                                  Return Task.FromResult(New UserInputResponse With {
                                      .Answer = "", .WasFreeform = True,
                                      .Attachments = New List(Of UserInputImageAttachment) From {image}})
                              End If
                              Return Task.FromResult(New UserInputResponse With {
                                  .Answer = "No screenshot available", .WasFreeform = True})
                          End Function
})
```

## What's New in v3.0.0

This release speaks **SDK protocol 4** (the protocol of the Microsoft Copilot SDK 2.0 runtime) and
requires **Copilot CLI 1.0.113 or newer**. `StartAsync` sends `connect` (falling back to `ping` on
older servers) and rejects any server that does not report protocol version 4 with an
`SDK protocol version mismatch: SDK supports version 4, but server reports version N` error.
`SdkProtocolVersion.Version` is now the integer `4`.

Existing options keep working. `SessionConfig`, `ResumeSessionConfig`, and `MessageOptions` keep
their flat properties; right before sending `session.create` and `session.resume`, the client
translates the flat payload into the grouped v4 shape (`inference`, `tools`, `permissions`,
`interaction`, `events`, `agents`, `mcp`, `github`, `state`, ...) with
`SessionWire.GroupSessionParams`. The legacy single `Provider` is sent as a named provider called
`default` (with `inference.defaultProvider = "default"` and `github.capi.enabled = false`, as v1 BYOK
behaved) unless you also pass the new `Providers` / `DefaultProvider` / `CapiEnabled` options.
`Skills` is sent as `skills.includedBuiltinSkills`.

The client now answers the runtime's server-to-client requests (`gitHubToken.getToken`,
`hooks.invoke`, `exitPlanMode.request`, `shellAuthentication.request` / `.cancel`,
`memoryStore.store`, and the `network.*` callbacks), so the options below are live, not just typed.

| Feature | Visual Basic API |
|---|---|
| Client info handshake | `CopilotClientOptions.ClientInfo` (`CopilotClientInfo`), sent with `connect` |
| Client mode | `CopilotClientOptions.Mode = ClientMode.Empty` (default `ClientMode.CodingAgent`; `"copilot-cli"` is accepted as an alias). Empty mode requires `AvailableTools` on every create/resume and applies locked-down defaults under your values |
| Network callbacks | `CopilotClientOptions.Network` (`NetworkOptions`: `ResolveProxy`, `AuthenticateNegotiate`, `AuthenticateBasic`, `Scope`), registered with `network.setProvider` |
| Auto routing tier | `SessionConfig.AutoTier` (sent as `github.capi.autoTier`); `session.SetAutoTierAsync(AutoTier.Fast)` sends `session.model.switchAutoTier` |
| Ask-user variant | `AskUserVariant = AskUserVariant.Elicitation` |
| GitHub token provider | `GitHubTokenProvider` answers `gitHubToken.getToken` with `GitHubTokenProviderResult.Token(...)` or `.Cancelled()`; mutually exclusive with `SessionConfig.GitHubToken` |
| Sandbox bypass | `SandboxConfig = New SandboxConfig With {.Enabled = True, .AllowBypass = True}` |
| Feature flags | `FeatureFlags` (`experiments.flags`) |
| Session detach | `session.DisconnectAsync()` sends `session.detach` (falls back to `session.destroy`) |
| Message source | `MessageOptions.Source = MessageSource.User` / `MessageSource.System` / `MessageSource.Agent("id")` |
| Managed settings | `client.ClearManagedSettingsCacheAsync()`, `session.GetManagedSettingsAsync()`, `session.RecheckPolicyHelperAsync()` |
| Model allowlist | `AllowedModels` (`policy.allowedModels`) |
| OAuth client metadata URL | `AuthClientIdMetadataUrl` (`mcp.authClientIdMetadataUrl`) |
| Max output tokens | `ModelCapabilities` with `ModelCapabilitiesLimits.MaxOutputTokens` (`limits.max_output_tokens`) |
| Structured output | `MessageOptions.ResponseSchema` (sent as a `json_schema` `responseFormat`) |
| Agent / hook directories | `AgentDirectories`, `HookDirectories` |
| Working directory trust | `TrustWorkingDirectory = WorkingDirectoryTrust.Session` (create only) |
| Transcript recovery | `ResumeSessionConfig.AllowTranscriptRecovery` |
| Image generation | `ImageGeneration = New ImageGenerationConfig With {.Enabled = True, .SaveToDisk = True}` |
| Autopilot | `Autopilot = New AutopilotOptions With {.ContinuationEnabled = True, .MaxContinues = 5}` |
| Sub-agent hooks | `OnSubagentStart` / `OnSubagentStop` (dispatched from `hooks.invoke`) |
| BYOK API key command | `ProviderConfig.ApiKeyCommand`, `NamedProviderConfig.ApiKeyCommand` |
| Named BYOK providers | `Providers` (`NamedProviderConfig`), `Models` (`ProviderModelConfig`), `DefaultProvider`, `CapiEnabled`; `ResumeSessionConfig.ClearDefaultProvider` sends `defaultProvider: null` |
| Idempotent tools | `DefineTool.Idempotent = True` (sent in `tools.definitions`) |
| Client turn ID | `MessageOptions.ClientTurnId` |
| Shell output events | `ToolShellOutputEvent` (`tool.shell_output`): `ToolCallId`, `Text`, `Sequence`, `Stream` |
| Shell authentication | `OnShellAuthenticationRequest` returns `ShellAuthenticationResponse.Accept(value)` or `.Cancel()`; the token fires on `shellAuthentication.cancel` |
| Memory store | `OnStoreMemory` receives `StoredMemory` (sends `state.hasMemoryStore`) |
| Policy helper failure | `JsonRpcException.PolicyHelperFailure` reads `error.data.policyHelperFailure` |
| Permission mode refusal reason | `session.SetPermissionModeAsync(PermissionMode.AllowAll)` returns `PermissionModeSetResult` whose `Reason` can be `PermissionModeRefusalReason.ManagedPolicy` (`"managed_policy"`) |
| Resume event suppression | `ResumeSessionConfig.SuppressResumeEvent = True` (wire `suppressResumeEvent`) |

```vb
Imports GitHub.Copilot.SDK

Dim client As New CopilotClient(New CopilotClientOptions With {
    .ClientInfo = New CopilotClientInfo With {.ApplicationName = "my-ide", .ApplicationVersion = "1.4.0"},
    .Mode = ClientMode.Empty, ' every session must list AvailableTools
    .Network = New NetworkOptions With {
        .Scope = NetworkScope.Connection,
        .ResolveProxy = Function(url) Task.FromResult("PROXY proxy.contoso.com:8080; DIRECT"),
        .AuthenticateBasic = Function(request) Task.FromResult(New NetworkBasicCredentials With {
            .Username = "svc-copilot", .Password = LoadSecret()})
    }
})
Await client.StartAsync()

Dim lookupOrder As New DefineTool("lookup_order", "Look up an order", Nothing,
                                  Function(input) Task.FromResult("shipped")) With {.Idempotent = True}

Dim session As CopilotSession
Try
    session = Await client.CreateSessionAsync(New SessionConfig With {
        .Model = "ollama/llama3",
        .Name = "release-triage",
        .AvailableTools = New List(Of String) From {"lookup_order", "view"},
        .Tools = New List(Of DefineTool) From {lookupOrder},
        .AutoTier = AutoTier.Intelligence,
        .AskUserVariant = AskUserVariant.Elicitation,
        .SandboxConfig = New SandboxConfig With {.Enabled = True, .AllowBypass = True},
        .FeatureFlags = New Dictionary(Of String, Boolean) From {{"my-flag", True}},
        .AllowedModels = New List(Of String) From {"ollama/llama3"},
        .AuthClientIdMetadataUrl = "https://example.com/oauth/client.json",
        .AgentDirectories = New List(Of String) From {"./agents"},
        .HookDirectories = New List(Of String) From {"./hooks"},
        .TrustWorkingDirectory = WorkingDirectoryTrust.Session,
        .ImageGeneration = New ImageGenerationConfig With {.Enabled = True, .SaveToDisk = True},
        .Autopilot = New AutopilotOptions With {.ContinuationEnabled = True, .MaxContinues = 5},
        .ModelCapabilities = New Dictionary(Of String, Object) From {
            {"limits", New ModelCapabilitiesLimits With {.MaxOutputTokens = 16384}.ToWire()}},
        .Providers = New List(Of NamedProviderConfig) From {
            New NamedProviderConfig With {
                .Name = "ollama", .Type = "openai", .BaseUrl = "http://localhost:11434/v1",
                .ApiKeyCommand = "op read op://dev/ollama/key"}},
        .Models = New List(Of ProviderModelConfig) From {
            New ProviderModelConfig With {.Provider = "ollama", .Id = "llama3", .MaxOutputTokens = 4096}},
        .DefaultProvider = "ollama",
        .CapiEnabled = False,
        .GitHubTokenProvider = Function(args) Task.FromResult(
            GitHubTokenProviderResult.Token(LoadToken(args.Host), expiresIn:=28800)),
        .OnSubagentStart = Function(input) Task.FromResult(New SubagentStartHookOutput With {
            .AdditionalContext = $"You are {input.AgentName}; be concise."}),
        .OnShellAuthenticationRequest = Function(request, cancellationToken)
                                            If request.InputKind = ShellAuthenticationInputKind.Confirm Then
                                                Return Task.FromResult(ShellAuthenticationResponse.Cancel())
                                            End If
                                            Return Task.FromResult(ShellAuthenticationResponse.Accept(AskUser(request.Prompt)))
                                        End Function,
        .OnStoreMemory = Function(memory) SaveMemoryAsync(memory.Subject, memory.Fact, memory.Citations)
    })
Catch ex As JsonRpcException When ex.PolicyHelperFailure IsNot Nothing
    Console.WriteLine($"Blocked by the policy helper ({ex.PolicyHelperFailure.Category}): {ex.PolicyHelperFailure.Message}")
    Throw
End Try

session.On(Of ToolShellOutputEvent)(Sub(evt) Console.Write(evt.Data?.Text))

Await session.SendAsync(New MessageOptions With {
    .Prompt = "Where is order 42? Answer as JSON.",
    .Source = MessageSource.Agent("reviewer"),
    .ClientTurnId = "turn-1",
    .ResponseSchema = New Dictionary(Of String, Object) From {{"type", "object"}}
})

Await session.SetAutoTierAsync(AutoTier.Fast)
Dim settings = Await session.GetManagedSettingsAsync()
Dim policy = Await session.RecheckPolicyHelperAsync()
Await client.ClearManagedSettingsCacheAsync()

Dim modeResult = Await session.SetPermissionModeAsync(PermissionMode.AllowAll)
If Not modeResult.Success AndAlso modeResult.Reason = PermissionModeRefusalReason.ManagedPolicy Then
    Console.WriteLine($"Managed policy keeps the permission mode at {modeResult.Mode}")
End If

' Detach (state on disk is kept) and resume later
Await session.DisconnectAsync()
Dim resumed = Await client.ResumeSessionAsync(session.SessionId, New ResumeSessionConfig With {
    .AvailableTools = New List(Of String) From {"lookup_order", "view"},
    .AllowTranscriptRecovery = True,
    .SuppressResumeEvent = True,
    .ClearDefaultProvider = True
})
```

### Known limitations

- The runtime-supervised AHP host (`startAhpHost`, `ahp.*` / `host.*` RPC families) is not
  available: it is an experimental upstream surface that depends on the runtime's in-process
  hosting library.
- In-process native runtime hosting is not the default connection: this SDK spawns the CLI over
  stdio, or connects to `CliUrl` over TCP. The existing `InProcess` option is unchanged.
- Tool calls and permission prompts arrive as `external_tool.requested` / `permission.requested`
  session events (see [Tool Progress, MCP Tool Deferral, and Extension
  Sources](#tool-progress-mcp-tool-deferral-and-extension-sources)). Tool handlers take no
  cancellation token: when the runtime settles a call first (`external_tool.completed`), the
  handler's result is simply not sent.

## API Reference

### CopilotClient

#### Constructor

```vb
Dim client As New CopilotClient(Optional options As CopilotClientOptions = Nothing)
```

**Options:**

| Property | Type | Default | Description |
|---|---|---|---|
| `CliPath` | `String` | env or `"copilot"` | Path to CLI executable |
| `CliArgs` | `String()` | `Nothing` | Extra arguments for the CLI process |
| `CliUrl` | `String` | `Nothing` | URL of existing CLI server |
| `Port` | `Integer` | `0` | Server port (0 = random) |
| `UseStdio` | `Boolean` | `True` | Use stdio transport |
| `LogLevel` | `String` | `"info"` | Log level |
| `AutoStart` | `Boolean` | `True` | Auto-start server when needed |
| `Cwd` | `String` | `Nothing` | Working directory |
| `Environment` | `Dictionary(Of String, String)` | `Nothing` | Env vars for CLI |
| `GitHubToken` | `String` | `Nothing` | GitHub token for auth |
| `UseLoggedInUser` | `Boolean?` | `Nothing` | Use logged-in user auth |
| `Streaming` | `Boolean` | `False` | Enable streaming deltas |
| `SessionFs` | `SessionFsConfig` | `Nothing` | Session filesystem config |
| `Telemetry` | `TelemetryConfig` | `Nothing` | OpenTelemetry config |
| `SessionIdleTimeoutSeconds` | `Integer?` | `Nothing` | Idle timeout in seconds |

#### Methods

##### StartAsync

```vb
Await client.StartAsync(Optional cancellationToken As CancellationToken = Nothing)
```

Starts the CLI server process and connects. Called automatically if `AutoStart` is `True`.

##### StopAsync

```vb
Await client.StopAsync()
```

Gracefully shuts down all sessions and kills the CLI process.

##### CreateSessionAsync

```vb
Dim session = Await client.CreateSessionAsync(Optional config As SessionConfig = Nothing)
```

Creates a new conversation session. See [SessionConfig](#sessionconfig) for options.

##### ResumeSessionAsync

```vb
Dim session = Await client.ResumeSessionAsync(sessionId, Optional config As ResumeSessionConfig = Nothing)
```

Resumes a previously created session by its ID.

##### GetSessionMetadataAsync

```vb
Dim metadata = Await client.GetSessionMetadataAsync(sessionId)
```

Returns metadata (creation time, model, workspace path) for a session.

##### SetForegroundSessionIdAsync

```vb
Await client.SetForegroundSessionIdAsync(sessionId)
```

Tells the server which session is in the foreground.

##### ListSessionsAsync

```vb
Dim sessions = Await client.ListSessionsAsync()
```

Lists all sessions on the server.

##### DeleteSessionAsync

```vb
Await client.DeleteSessionAsync(sessionId)
```

Permanently deletes a session and its on-disk data.

##### PingAsync

```vb
Dim response = Await client.PingAsync(Optional message As String = Nothing)
```

Pings the CLI server. Returns a `PingResponse` with `Message` and `ServerTime`.

##### ListModelsAsync

```vb
Dim models = Await client.ListModelsAsync()
```

Lists available models from the server.

---

### CopilotSession

#### Properties

| Property | Type | Description |
|---|---|---|
| `SessionId` | `String` | Unique session identifier |
| `WorkspacePath` | `String` | Workspace path (infinite sessions) |
| `Capabilities` | `SessionCapabilities` | Host capabilities |

#### Methods

##### SendAsync

```vb
Dim messageId = Await session.SendAsync(New MessageOptions With { .Prompt = "Hello" })
```

Sends a message and returns immediately with the message ID.

##### SendAndWaitAsync

```vb
Dim response = Await session.SendAndWaitAsync(
    New MessageOptions With { .Prompt = "Hello" },
    Optional timeout As TimeSpan? = Nothing
)
```

Sends a message and waits until the session becomes idle. Returns the final `AssistantMessageEvent`.

##### On

```vb
Dim subscription = session.On(Sub(evt)
    ' Handle all events
End Sub)

' Or typed:
Dim sub2 = session.On(Of AssistantMessageEvent)(Sub(msg)
    Console.WriteLine(msg.Data?.Content)
End Sub)
```

Registers a callback for session events. Returns an `IDisposable` for unsubscribing.

##### RegisterTool

```vb
session.RegisterTool(New DefineTool With {
    .Name = "my_tool",
    .Description = "Does something",
    .Handler = Async Function(input) "result"
})
```

##### AbortAsync

```vb
Await session.AbortAsync()
```

Aborts the current in-flight operation.

##### GetMessagesAsync

```vb
Dim messages = Await session.GetMessagesAsync()
```

Retrieves the conversation message history.

##### DisconnectAsync

```vb
Await session.DisconnectAsync()
```

Disconnects from the session without deleting server-side data.

---

### SessionConfig

| Property | Type | Description |
|---|---|---|
| `Model` | `String` | Model to use (e.g. "gpt-4") |
| `SystemMessage` | `String` | System message prepended to conversation |
| `OnPermissionRequest` | `PermissionHandler` | Permission request handler |
| `OnUserInput` | `Func(Of UserInputRequest, Task(Of String))` | User input handler (answer text only) |
| `OnUserInputRequest` | `Func(Of UserInputRequest, Task(Of UserInputResponse))` | User input handler that can attach images (takes precedence over `OnUserInput`) |
| `OnElicitation` | `Func(Of ElicitationRequest, Task(Of ElicitationResponse))` | Elicitation handler |
| `Tools` | `List(Of DefineTool)` | Custom tools |
| `Skills` | `List(Of String)` | Enabled skills |
| `CustomizeMode` | `Boolean` | Enable customize/edit mode |
| `AgentMode` | `Boolean` | Enable agent mode |
| `Attachments` | `List(Of Attachment)` | Initial attachments |

---

### Event Types

| Event Class | Type String | Description |
|---|---|---|
| `AssistantMessageEvent` | `assistant.message` | Complete assistant message |
| `AssistantMessageDeltaEvent` | `assistant.message_delta` | Streaming partial message |
| `AssistantReasoningEvent` | `assistant.reasoning` | Reasoning content |
| `SessionIdleEvent` | `session.idle` | Session finished processing |
| `SessionErrorEvent` | `session.error` | Session error |
| `ToolExecutionProgressEvent` | `tool.execution_progress` | Tool progress report (`ToolCallId`, `ProgressMessage`) |
| `ToolShellOutputEvent` | `tool.shell_output` | Live shell output |
| `SessionCompactionStartEvent` | `session.compaction_start` | Compaction started |
| `SessionCompactionCompleteEvent` | `session.compaction_complete` | Compaction finished |

Every event has `Type`, `Id`, `Timestamp`, `ParentId`, `AgentId`, `Ephemeral`, `SessionId` and
`OccurredAt`. Other event types arrive as the base `SessionEvent`. `ToolCallEvent` stays in the API
for compatibility, but the runtime never sends a `tool.call` event.

---

### DefineTool

```vb
Dim tool As New DefineTool With {
    .Name = "calculator",
    .Description = "Evaluate a math expression",
    .ParametersSchema = New Dictionary(Of String, Object) From {
        {"type", "object"},
        {"properties", New Dictionary(Of String, Object) From {
            {"expression", New Dictionary(Of String, Object) From {
                {"type", "string"},
                {"description", "Math expression to evaluate"}
            }}
        }},
        {"required", New String() {"expression"}}
    },
    .Handler = Async Function(input)
                   Return "42"
               End Function
}
```

---

### Permission Handling

`OnPermissionRequest` answers the runtime's `permission.requested` events. The `PermissionRequest`
has `Kind` (`"custom-tool"`, `"read"`, `"write"`, `"shell"`, `"url"`, `"mcp"`, ...), `ToolName`,
`ToolCallId`, `RequestId`, `SessionId`, `PermissionRequestJson` (the runtime's full request),
`PromptRequest`, `AgentMode` and `PermissionMode`; the older `Type`, `Tool`, `Description` and
`Input` (the tool arguments) are filled too. Answer with a protocol 4 decision in
`PermissionResponse.Kind` (`PermissionDecisionKind.ApproveOnce`, `ApproveForSession`,
`ApproveForLocation`, `Reject`, `UserNotAvailable`, or `NoResult` to leave the request to another
client). The legacy `Allowed` flag still works when `Kind` is not set: `True` is sent as
`approve-once` and `False` as `reject`, with `Reason` as the rejection feedback. Legacy kinds are
mapped too (`approved`/`allow` to `approve-once`, `denied-*`/`deny` to `reject`). A handler that
throws answers `user-not-available`, and requests already resolved by a hook are not passed to the
handler.

```vb
' Approve everything
Dim config As New SessionConfig With {
    .OnPermissionRequest = PermissionHandlers.ApproveAll()
}

' Deny everything (sent as "reject")
Dim config2 As New SessionConfig With {
    .OnPermissionRequest = PermissionHandlers.DenyAll()
}

' Custom logic
Dim config3 As New SessionConfig With {
    .OnPermissionRequest = Async Function(req)
        If req.Kind = "shell" Then
            Return New PermissionResponse With { .Kind = PermissionDecisionKind.Reject, .Reason = "blocked" }
        End If
        Return New PermissionResponse With { .Kind = PermissionDecisionKind.ApproveOnce }
    End Function
}
```

### Elicitation and Slash Commands

`OnElicitation` (on `SessionConfig` and `ResumeSessionConfig`) answers `elicitation.requested`
events with `session.ui.handlePendingElicitation`. The `ElicitationRequest` has `Message`,
`RequestedSchema`, `Mode`, `ElicitationSource`, `Url`, `Meta` and `RequestId`; return an
`ElicitationResponse` with `Action` (`"accept"`, `"decline"` or `"cancel"`) and, for accept,
`Content`. The legacy `Result` is used as the action when `Action` is not set, and a failing handler
answers `"cancel"`. Each `CommandDefinition` in `Commands` is declared to the runtime and its
`Handler` (which receives the argument text) runs on `command.execute`; a handler that throws answers
with the error, and commands without a handler are answered with `Unknown command: <name>`.

---

## v2.0 Features

### Session Filesystem (SessionFs)

```vb
Dim client As New CopilotClient(New CopilotClientOptions With {
    .SessionFs = New SessionFsConfig With {
        .InitialCwd = "C:\MyProject",
        .SessionStatePath = "C:\SessionData"
    }
})
```

### Idle Timeout

```vb
Dim client As New CopilotClient(New CopilotClientOptions With {
    .SessionIdleTimeoutSeconds = 300
})
```

### Skills

```vb
Dim session = Await client.CreateSessionAsync(New SessionConfig With {
    .Skills = New List(Of String) From {"code-review", "testing"}
})
```

### Session Metadata

```vb
Dim metadata = Await client.GetSessionMetadataAsync(session.SessionId)
Console.WriteLine($"Created: {metadata.CreatedAt}")
Console.WriteLine($"Model: {metadata.Model}")
```

### Customize Mode

```vb
Dim session = Await client.CreateSessionAsync(New SessionConfig With {
    .CustomizeMode = True
})
```

### Agent Mode

```vb
Dim session = Await client.CreateSessionAsync(New SessionConfig With {
    .AgentMode = True,
    .OnPermissionRequest = PermissionHandlers.ApproveAll()
})
```

### Streaming

Subscribe to delta events for real-time streaming:

```vb
session.On(Of AssistantMessageDeltaEvent)(Sub(delta)
    Console.Write(delta.Data?.Delta)
End Sub)
```

### Infinite Sessions

Sessions persist by default. Resume any session later:

```vb
Dim session = Await client.ResumeSessionAsync("previous-session-id")
Console.WriteLine($"Workspace: {session.WorkspacePath}")
```

### Tools

Register custom tools for the assistant to invoke:

```vb
Dim tool As New DefineTool("search_db", "Search the database",
    schema, Async Function(input)
        Return "found 42 results"
    End Function)

Dim session = Await client.CreateSessionAsync(New SessionConfig With {
    .Tools = New List(Of DefineTool) From {tool},
    .OnPermissionRequest = PermissionHandlers.ApproveAll()
})
```

### Telemetry

```vb
Dim client As New CopilotClient(New CopilotClientOptions With {
    .Telemetry = New TelemetryConfig With {
        .ExporterType = "otlp-http",
        .OtlpEndpoint = "http://localhost:4318",
        .SourceName = "my-app"
    }
})
```

### Multiple Sessions

```vb
Dim session1 = Await client.CreateSessionAsync(New SessionConfig With { .Model = "gpt-4" })
Dim session2 = Await client.CreateSessionAsync(New SessionConfig With { .Model = "gpt-5" })

Await client.SetForegroundSessionIdAsync(session1.SessionId)
```

### Listing and Deleting Sessions

```vb
Dim sessions = Await client.ListSessionsAsync()
For Each meta In sessions
    Console.WriteLine($"{meta.SessionId} - {meta.Model}")
Next

Await client.DeleteSessionAsync(sessions(0).SessionId)
```

---

## Recent Features (v2.4–v2.5)

Options added in the v2.4 and v2.5 upstream syncs. Unless noted, these are properties
of `SessionConfig` (passed to `CreateSessionAsync`); a few live on `CopilotClientOptions`
or `MessageOptions`.

### v2.5 session options

- **Reasoning effort** — `SessionConfig.ReasoningEffort` (`"low"`/`"medium"`/`"high"`).
- **Tool search** — `SessionConfig.ToolSearch` (discover tools on demand).
- **Session rewind** — `SessionConfig.RewindEnabled` (restore an earlier turn).
- **Content exclusion** — `SessionConfig.ContentExclusion` (honor content-exclusion rules).
- **Additional directories** — `SessionConfig.AdditionalDirectories` (extra workspace dirs).
- **Disabled MCP servers** — `SessionConfig.DisabledMcpServers`.
- **GitHub MCP tool config** — `SessionConfig.GithubMcpToolConfig`.
- **Canvas provider** — `SessionConfig.CanvasProvider`.
- **Custom agents local-only** — `SessionConfig.CustomAgentsLocalOnly`.
- **Permission decision context** — `SessionConfig.DecisionContext`.
- **User-prompt-transformed hook** — `SessionConfig.OnUserPromptTransformed`.
- **Built-in plugin directories** — `SessionConfig.BuiltinPluginDirectories`.
- **Agent-factory args schema** — `SessionConfig.ArgsSchema`.
- **In-process FFI transport** — `SessionConfig.InProcess`.
- **Experimental mode** — `SessionConfig.ExperimentalMode`.

### v2.4 session options

- **BYOK bearer token provider** — `CopilotClientOptions.BearerTokenProvider` (receives `ProviderTokenArgs`).
- **HTTP request handler** — `CopilotClientOptions.RequestHandler` (`CopilotRequestHandler`).
- **MCP OAuth token handler** — `SessionConfig.OnMcpAuthRequest`.
- **Session citations** — `SessionConfig.EnableCitations`.
- **Excluded built-in agents** — `SessionConfig.ExcludedBuiltinAgents`.
- **Session spending limits** — `SessionConfig.SessionLimits` (`SessionLimitsConfig.MaxAiCredits`).
- **Session memory** — `SessionConfig.Memory` (`MemoryConfiguration`).
- **OTLP protocol** — `SessionConfig.OtlpProtocol`.
- **WebSocket transport** — `SessionConfig.EnableWebSocketResponses`.
- **Experiment assignments** — `SessionConfig.ExpAssignments`.
- **Post/pre-tool hooks** — `SessionConfig.OnPostToolUse`, `SessionConfig.OnPreMcpToolCall`.
- **Per-message overrides** — `MessageOptions.AgentMode`, `MessageOptions.DisplayPrompt`.
- **Constants** — `ToolDefer.Auto`/`ToolDefer.Never`, `SystemMessageSection.Preamble`/`Preserve`, `GitHubAttachment.GitHubCommit`/`GitHubRepository`.

### Reasoning effort and tool search

```vb
Dim session = Await client.CreateSessionAsync(New SessionConfig With {
    .ReasoningEffort = "high",
    .ToolSearch = New Dictionary(Of String, Object) From {{"enabled", True}},
    .OnPermissionRequest = PermissionHandlers.ApproveAll()
})
```

### Session rewind

```vb
Dim session = Await client.CreateSessionAsync(New SessionConfig With {
    .RewindEnabled = True,
    .OnPermissionRequest = PermissionHandlers.ApproveAll()
})
```

### Content exclusion and additional directories

```vb
Dim session = Await client.CreateSessionAsync(New SessionConfig With {
    .ContentExclusion = True,
    .AdditionalDirectories = New List(Of String) From {"C:\shared", "C:\reference"},
    .OnPermissionRequest = PermissionHandlers.ApproveAll()
})
```

### BYOK bearer token provider

```vb
Dim client As New CopilotClient(New CopilotClientOptions With {
    .BearerTokenProvider = Function(args As ProviderTokenArgs)
        ' Return a fresh bearer token for args.SessionId
        Return Task.FromResult("Bearer-token-value")
    End Function
})
```

### Session spending limits

```vb
Dim session = Await client.CreateSessionAsync(New SessionConfig With {
    .SessionLimits = New SessionLimitsConfig With { .MaxAiCredits = 500 },
    .OnPermissionRequest = PermissionHandlers.ApproveAll()
})
```

---

## Building from Source

```bash
cd visualbasic
dotnet restore
dotnet build
```

## Running Tests

```bash
cd visualbasic
dotnet test tests/CopilotSDK.Supercharged.VB.Tests.vbproj
```

A plain `dotnet test` in `visualbasic/` picks the library project and runs no tests. The protocol
tests (`tests/ProtocolTests.vb`) drive the public API against a fake CLI over TCP; the real-CLI
conformance client is in [`conformance/`](conformance/README.md).

## License

MIT
