{---------------------------------------------------------------------------------------------
 Copyright (c) Microsoft Corporation. All rights reserved.
 --------------------------------------------------------------------------------------------}

unit Copilot.Types;

{ Public types of the SDK.

  Callback types are anonymous method types (reference to ...) with Delphi
  and method pointer types (... of object) with Free Pascal, which has no
  anonymous methods: Free Pascal programs pass methods of an object. }

{$IFDEF FPC}
  {$MODE DELPHIUNICODE}
  {$H+}
{$ENDIF}

interface

uses
{$IFDEF FPC}
  SysUtils, Classes, Generics.Collections,
{$ELSE}
  System.SysUtils, System.Classes, System.JSON, System.Generics.Collections,
{$ENDIF}
  Copilot.JsonCompat;

type
{$IFDEF FPC}
  // System.SysUtils.TProc of Delphi.
  TProc = procedure of object;
{$ENDIF}

  // Permission decisions. pdApproved, pdDeniedByUser and pdDeniedByPolicy are
  // the legacy values: on the protocol 4 wire pdApproved is sent as
  // "approve-once" and both denials as "reject". The other values are the
  // protocol 4 kinds; pdNoResult sends no answer (another client decides).
  TPermissionDecision = (pdApproved, pdDeniedByUser, pdDeniedByPolicy,
    pdApproveOnce, pdApproveForSession, pdApproveForLocation, pdReject,
    pdUserNotAvailable, pdNoResult);

  // A permission.requested event. Kind is the wire kind ('custom-tool',
  // 'read', 'write', 'shell', 'url', 'mcp', ...); RequestJson is the whole
  // permissionRequest object with its kind-specific fields.
  TPermissionRequest = record
    Kind: string;
    // Path, file name, command, URL or tool name of the request.
    Resource: string;
    // The request's intention or tool description.
    Description: string;
    SessionId: string;
    // --- v3.2.0 (protocol 4 event path) ---
    RequestId: string;
    ToolCallId: string;
    ToolName: string;
    RequestJson: string;
    PromptRequestJson: string;  // '' when absent
    AgentMode: string;
    PermissionMode: string;
    OwnerSessionId: string;
    ProgramToolCallId: string;
  end;
  TPermissionResult = record
    Decision: TPermissionDecision;
    // Optional explanation sent with a rejection ('' = none).
    Feedback: string;
  end;
{$IFDEF FPC}
  TPermissionHandler = function(const Request: TPermissionRequest): TPermissionResult of object;
{$ELSE}
  TPermissionHandler = reference to function(const Request: TPermissionRequest): TPermissionResult;
{$ENDIF}

  // Image support advertised by a userInput.request (ask_user). Present is
  // False when the runtime does not accept images in the answer; the runtime
  // enforces the limits.
  TUserInputImageAttachmentConstraints = record
    Present: Boolean;
    AllowedMimeTypes: TArray<string>;
    MaxBytesPerImage: Int64;
    MaxCount: Integer;
  end;

  // An inline image attached to an ask_user answer. Data is the base64
  // encoded image; the wire type is always 'image'.
  TUserInputImageAttachment = record
    Data: string;
    MimeType: string;
    Description: string;  // optional ('' = not sent)
    DisplayName: string;  // optional ('' = not sent)
  end;

  // User input handler callback
  TUserInputRequest = record
    Question: string;
    SessionId: string;
    // Offered choices (empty when the question has none).
    Choices: TArray<string>;
    // Whether a freeform answer is allowed.
    AllowFreeform: Boolean;
    // Id of the pending request ('' when the runtime omits it).
    RequestId: string;
    // Image support; Present is False when images are not accepted.
    ImageAttachmentConstraints: TUserInputImageAttachmentConstraints;
    // The request's opaque _meta object as JSON text ('' when absent).
    MetaJson: string;
  end;
  TUserInputResponse = record
    Answer: string;
    Accepted: Boolean;
    // Optional images, only valid when the request advertised
    // ImageAttachmentConstraints; sent only when not empty. An image-only
    // answer uses an empty Answer.
    Attachments: TArray<TUserInputImageAttachment>;
  end;
{$IFDEF FPC}
  TUserInputHandler = function(const Request: TUserInputRequest): TUserInputResponse of object;
{$ELSE}
  TUserInputHandler = reference to function(const Request: TUserInputRequest): TUserInputResponse;
{$ENDIF}

  // Sends tool progress for one running tool call (implemented by
  // TCopilotSession; see TToolInvocation.ReportProgress).
  IToolProgressReporter = interface
    ['{6F0C5D1E-2B7A-4C8E-9D41-3A5B7C9E1F20}']
    procedure Report(const Message: string);
  end;

  // Tool definitions
  TToolInvocation = record
    ToolCallId: string;
    SessionId: string;
    // --- v3.2.0 (protocol 4 event path) ---
    ToolName: string;
    // The runtime's pending external tool request id (external_tool.requested).
    RequestId: string;
    WorkingDirectory: string;
    Traceparent: string;
    Tracestate: string;
    // Set by the SDK for the duration of the handler call.
    ProgressReporter: IToolProgressReporter;
    // Tool progress (experimental): sends session.tools.reportProgress; the
    // runtime emits a tool.execution_progress event with the message. Best
    // effort: never raises and never fails the tool call; does nothing after
    // the handler returned, after the session disconnected, or when the
    // invocation was not created by the SDK.
    procedure ReportProgress(const Message: string);
  end;
  TToolResultObject = record
    Content: string;
    IsError: Boolean;
  end;
{$IFDEF FPC}
  TToolHandler = function(const Args: TJSONObject;
    const Invocation: TToolInvocation): TToolResultObject of object;
{$ELSE}
  TToolHandler = reference to function(const Args: TJSONObject;
    const Invocation: TToolInvocation): TToolResultObject;
{$ENDIF}

  TTool = record
    Name: string;
    Description: string;
    Parameters: TJSONObject;
    Handler: TToolHandler;
    // Defer loading policy: '' (default), 'auto' (lazy) or 'never' (eager).
    // See the ToolDefer* constants below.
    Defer: string;
    // Safe to retry: repeated calls have no extra effect (wire: idempotent).
    Idempotent: Boolean;
  end;

  // Hook types
  TPreToolUseHookInput = record
    ToolName: string;
    ToolArgs: TJSONObject;
  end;
  TPreToolUseHookOutput = record
    PermissionDecision: string;
  end;
{$IFDEF FPC}
  TPreToolUseHandler = function(const Input: TPreToolUseHookInput;
    const SessionId: string): TPreToolUseHookOutput of object;
{$ELSE}
  TPreToolUseHandler = reference to function(const Input: TPreToolUseHookInput;
    const SessionId: string): TPreToolUseHookOutput;
{$ENDIF}

  TPostToolUseHookInput = record
    ToolName: string;
    ToolResult: string;
  end;
  TPostToolUseHookOutput = record
    OverrideResult: string;
  end;
{$IFDEF FPC}
  TPostToolUseHandler = function(const Input: TPostToolUseHookInput;
    const SessionId: string): TPostToolUseHookOutput of object;
{$ELSE}
  TPostToolUseHandler = reference to function(const Input: TPostToolUseHookInput;
    const SessionId: string): TPostToolUseHookOutput;
{$ENDIF}

  // Pre-MCP-tool-call hook (runs before an MCP server tool is invoked)
  TPreMcpToolCallHookInput = record
    ServerName: string;
    ToolName: string;
    ToolArgs: TJSONObject;
  end;
  TPreMcpToolCallHookOutput = record
    PermissionDecision: string;
  end;
{$IFDEF FPC}
  TPreMcpToolCallHandler = function(const Input: TPreMcpToolCallHookInput;
    const SessionId: string): TPreMcpToolCallHookOutput of object;
{$ELSE}
  TPreMcpToolCallHandler = reference to function(const Input: TPreMcpToolCallHookInput;
    const SessionId: string): TPreMcpToolCallHookOutput;
{$ENDIF}

  // User-prompt-transformed hook (runs after a user prompt is transformed)
  TUserPromptTransformedHookInput = record
    Prompt: string;
  end;
{$IFDEF FPC}
  TUserPromptTransformedHandler = procedure(const Input: TUserPromptTransformedHookInput;
    const SessionId: string) of object;
{$ELSE}
  TUserPromptTransformedHandler = reference to procedure(const Input: TUserPromptTransformedHookInput;
    const SessionId: string);
{$ENDIF}

  // Sub-agent lifecycle hooks (hookType "subagentStart" / "subagentStop").
  TSubagentHookInput = record
    AgentName: string;
    AgentDisplayName: string;
    AgentDescription: string;
    TranscriptPath: string;
    // subagentStop only
    AgentId: string;
    AgentType: string;
    StopReason: string;
    Response: string;
  end;
  TSubagentStopDecision = record
    Block: Boolean;
    Reason: string;
    ModifiedResponse: string;
  end;
{$IFDEF FPC}
  // Returns additional context prepended to the child prompt ('' = none).
  TSubagentStartHandler = function(const Input: TSubagentHookInput;
    const SessionId: string): string of object;
  TSubagentStopHandler = function(const Input: TSubagentHookInput;
    const SessionId: string): TSubagentStopDecision of object;
{$ELSE}
  // Returns additional context prepended to the child prompt ('' = none).
  TSubagentStartHandler = reference to function(const Input: TSubagentHookInput;
    const SessionId: string): string;
  TSubagentStopHandler = reference to function(const Input: TSubagentHookInput;
    const SessionId: string): TSubagentStopDecision;
{$ENDIF}

  TSessionHooks = record
    OnPreToolUse: TPreToolUseHandler;
    OnPostToolUse: TPostToolUseHandler;
    OnPreMcpToolCall: TPreMcpToolCallHandler;
    OnUserPromptTransformed: TUserPromptTransformedHandler;
    OnSubagentStart: TSubagentStartHandler;
    OnSubagentStop: TSubagentStopHandler;
  end;

  // Session event. Data is valid only during the handler call.
  TSessionEvent = record
    EventType: string;
    Id: string;
    Timestamp: string;
    ParentId: string;
    AgentId: string;
    Ephemeral: Boolean;
    SessionId: string;
    Data: TJSONObject;
    // When the event originally happened (ISO 8601, '' when absent). For
    // copies recorded later, such as a sub-agent event forwarded to its
    // parent, Timestamp is when the copy was recorded.
    OccurredAt: string;
  end;
{$IFDEF FPC}
  TSessionEventHandler = procedure(const Event: TSessionEvent) of object;
{$ELSE}
  TSessionEventHandler = reference to procedure(const Event: TSessionEvent);
{$ENDIF}

  // Session lifecycle event
  TSessionLifecycleEvent = record
    EventType: string;
    SessionId: string;
    Data: TJSONObject;
  end;
{$IFDEF FPC}
  TSessionLifecycleHandler = procedure(const Event: TSessionLifecycleEvent) of object;
{$ELSE}
  TSessionLifecycleHandler = reference to procedure(const Event: TSessionLifecycleEvent);
{$ENDIF}

  // Provider config for BYOK (legacy single provider, sent as the named
  // provider "default").
  TProviderConfig = record
    ProviderType: string;
    BaseUrl: string;
    ApiKey: string;
    // Command whose output is the API key (wire: apiKeyCommand).
    ApiKeyCommand: string;
    BearerToken: string;
    WireApi: string;
    MaxOutputTokens: Integer;
  end;

  // MCP server config (TSessionConfig.MCPServers, sent as mcp.servers). A
  // local/stdio server sets Command (and optionally Args, EnvJson,
  // WorkingDirectory); a remote server sets ServerType 'http' or 'sse' and
  // Url (and optionally HeadersJson).
  TMCPServerConfig = record
    Command: string;
    Args: TArray<string>;
    // Tools to include; empty includes all ('*').
    Tools: TArray<string>;
    // --- v3.2.0 ---
    // '' (local/stdio), 'local', 'stdio', 'http' or 'sse' (wire: type).
    ServerType: string;
    Url: string;
    HeadersJson: string;       // JSON object of HTTP headers
    EnvJson: string;           // JSON object of environment variables
    WorkingDirectory: string;  // wire: cwd
    Timeout: Integer;          // tool call timeout in ms (0 = default)
    // Tool deferral: 'never' keeps the server's tools in the model's initial
    // tool list even when tool search is enabled; 'auto' lets the runtime
    // defer them behind tool search; '' uses the runtime default. See the
    // McpDeferTools* constants.
    DeferTools: string;
  end;

  // System message section override
  TSectionOverrideAction = (soaAppend, soaPrepend, soaReplace, soaRemove, soaTransform);
  TSectionOverride = record
    Action: TSectionOverrideAction;
    Content: string;
  end;
  TSystemMessageConfig = record
    Mode: string; // 'default' or 'customize'
    Sections: TDictionary<string, TSectionOverride>;
  end;

  // Response format
  TResponseFormat = (rfText, rfImage);

  // Image options
  TImageOptions = record
    Size: string;
    Quality: string;
    Style: string;
  end;

  // SessionFs configuration
  TSessionFsConfig = record
    InitialCwd: string;
    SessionStatePath: string;
    Conventions: string;
  end;

  // Elicitation (elicitation.requested). Id and RequestId both hold the
  // request id.
  TElicitationRequest = record
    Id: string;
    Title: string;
    Message: string;
    Options: TArray<string>;
    SessionId: string;
    // --- v3.2.0 (protocol 4 event path) ---
    RequestId: string;
    RequestedSchemaJson: string;  // the requested form schema ('' = none)
    Mode: string;                 // 'form' or 'url' ('' when omitted)
    ElicitationSource: string;
    Url: string;
    MetaJson: string;
  end;
  // Action is 'accept', 'decline' or 'cancel' (see the ElicitationAction*
  // constants). When Action is empty, Result is used as the action if it is
  // one of these words; anything else cancels.
  TElicitationResponse = record
    Result: string;
    // --- v3.2.0 ---
    Action: string;
    ContentJson: string;  // submitted values as a JSON object (accept only)
    MetaJson: string;
  end;
{$IFDEF FPC}
  TElicitationHandler = function(const Request: TElicitationRequest): TElicitationResponse of object;
{$ELSE}
  TElicitationHandler = reference to function(const Request: TElicitationRequest): TElicitationResponse;
{$ENDIF}

  // A slash command run (command.execute).
  TCommandContext = record
    SessionId: string;
    Command: string;      // the full command text, for example '/deploy prod'
    CommandName: string;
    Args: string;
  end;
  // Raise an exception to report a failure to the runtime.
{$IFDEF FPC}
  TCommandHandler = procedure(const Context: TCommandContext) of object;
{$ELSE}
  TCommandHandler = reference to procedure(const Context: TCommandContext);
{$ENDIF}

  // Command definition (sent as interaction.commands). Handler answers
  // command.execute; commands without a handler are answered
  // 'Unknown command: <name>'.
  TCommandDefinition = record
    Name: string;
    Description: string;
    Handler: TCommandHandler;
  end;

  // Exit plan mode (exitPlanMode.request).
  TExitPlanModeRequest = record
    SessionId: string;
    Summary: string;
    PlanContent: string;
    Actions: TArray<string>;
    RecommendedAction: string;
    RequestId: string;
  end;
  TExitPlanModeResult = record
    Approved: Boolean;
    SelectedAction: string;  // '' = not sent
    Feedback: string;        // '' = not sent
  end;
{$IFDEF FPC}
  TExitPlanModeHandler = function(const Request: TExitPlanModeRequest): TExitPlanModeResult of object;
{$ELSE}
  TExitPlanModeHandler = reference to function(const Request: TExitPlanModeRequest): TExitPlanModeResult;
{$ENDIF}

  // Message options
  TMessageOptions = record
    Prompt: string;
    Model: string;
    ResponseFormat: TResponseFormat;
    ImageOptions: TImageOptions;
    // Per-send agent mode override (wire key: agentMode)
    AgentMode: string;
    // Prompt text shown to the user instead of the real prompt (wire key: displayPrompt)
    DisplayPrompt: string;
    // Custom HTTP headers for this send's outbound model requests (wire key: requestHeaders)
    RequestHeaders: TDictionary<string, string>;
    // Who sent the message (upstream MessageSource, wire key: source):
    // 'user', 'system' or 'agent-<id>'.
    Source: string;
    // Opaque caller-chosen id echoed on this turn's events (wire key: clientTurnId).
    ClientTurnId: string;
    // JSON schema for structured output (upstream responseSchema). Sent as
    // responseFormat {type: "json_schema", jsonSchema: {...}}.
    ResponseSchema: TJSONObject;
  end;

  // --- SDK protocol 4 / v3.0.0 types (Microsoft Copilot SDK 2.0) ---

  // Optional boolean: obUnset leaves the option out of the wire payload.
  TOptionalBool = (obUnset, obFalse, obTrue);

  // Integrating application identity sent as clientInfo in the connect
  // handshake. Empty fields are dropped; nothing is sent when all are empty.
  TClientInfo = record
    EditorName: string;
    EditorVersion: string;
    ExtensionName: string;
    ExtensionVersion: string;
  end;

  // GitHub token provider (answers the gitHubToken.getToken server request).
  TGitHubTokenRequest = record
    RegistrationId: string;
    Host: string;
    SessionId: string;
    Reason: string;
  end;
  TGitHubTokenResult = record
    Cancelled: Boolean;
    AccessToken: string;
    TokenType: string;
    ExpiresIn: Integer; // seconds; 0 = not reported
  end;
{$IFDEF FPC}
  TGitHubTokenProvider = function(const Request: TGitHubTokenRequest): TGitHubTokenResult of object;
{$ELSE}
  TGitHubTokenProvider = reference to function(
    const Request: TGitHubTokenRequest): TGitHubTokenResult;
{$ENDIF}

  // Shell authentication prompts (shellAuthentication.request).
  TShellAuthenticationRequest = record
    SessionId: string;
    RequestId: string;
    ProgramName: string;
    Prompt: string;
    InputKind: string; // 'secret', 'text' or 'confirm'
    Command: string;
    Cwd: string;
  end;
  TShellAuthenticationResponse = record
    Accepted: Boolean; // False replies {"action":"cancel"}
    Value: string;
  end;
{$IFDEF FPC}
  TShellAuthenticationHandler = function(
    const Request: TShellAuthenticationRequest): TShellAuthenticationResponse of object;
{$ELSE}
  TShellAuthenticationHandler = reference to function(
    const Request: TShellAuthenticationRequest): TShellAuthenticationResponse;
{$ENDIF}

  // Memory store callback (memoryStore.store).
  TStoredMemory = record
    SessionId: string;
    Subject: string;
    Fact: string;
    CitationsJson: string;
    Reason: string;
  end;
{$IFDEF FPC}
  TMemoryStoreHandler = procedure(const Memory: TStoredMemory) of object;
{$ELSE}
  TMemoryStoreHandler = reference to procedure(const Memory: TStoredMemory);
{$ENDIF}

  // Network callbacks (network.setProvider). Return '' to decline.
  TBasicCredentials = record
    Username: string;
    Password: string;
  end;
{$IFDEF FPC}
  TProxyResolver = function(const Url: string): string of object;
  TNegotiateAuthenticator = function(const Spn: string): string of object;
  TBasicAuthenticator = function(const Proxy, Realm: string;
    PreviousRejected: Boolean): TBasicCredentials of object;
{$ELSE}
  TProxyResolver = reference to function(const Url: string): string;
  TNegotiateAuthenticator = reference to function(const Spn: string): string;
  TBasicAuthenticator = reference to function(const Proxy, Realm: string;
    PreviousRejected: Boolean): TBasicCredentials;
{$ENDIF}
  TNetworkOptions = record
    Scope: string; // 'connection' or 'runtime'
    ResolveProxy: TProxyResolver;
    AuthenticateNegotiate: TNegotiateAuthenticator;
    AuthenticateBasic: TBasicAuthenticator;
  end;

  // Command sandbox (permissions.sandbox). AllowBypass lets the agent ask to
  // run a single command outside the sandbox through the permission flow.
  TSandboxConfig = record
    Enabled: Boolean;
    AllowBypass: Boolean;
    AddCurrentWorkingDirectory: TOptionalBool;
    UserPolicyJson: string;
  end;

  // Image generation (tools.imageGeneration).
  TImageGenerationConfig = record
    Enabled: TOptionalBool;
    Watermark: TOptionalBool;
    SaveToDisk: TOptionalBool;
  end;

  // Autopilot continuation (execution.autopilot). MaxContinues = 0 keeps
  // the runtime default.
  TAutopilotConfig = record
    ContinuationEnabled: TOptionalBool;
    MaxContinues: Integer;
  end;

  // Named BYOK provider (inference.providers[]).
  TNamedProviderConfig = record
    Name: string;
    ProviderType: string; // 'openai', 'azure', 'anthropic'
    BaseUrl: string;
    ApiKey: string;
    ApiKeyCommand: string; // command whose output is the API key
    BearerToken: string;
    WireApi: string;       // 'completions' or 'responses'
    Transport: string;     // 'http' or 'websockets'
    AzureJson: string;
    HeadersJson: string;
    ModelProvider: string;
  end;

  // Model served by a named provider (inference.models[]). Select it as the
  // session model with "provider/id".
  TProviderModelConfig = record
    Provider: string;
    Id: string;
    ModelId: string;
    WireModel: string;
    Name: string;
    MaxPromptTokens: Integer;
    MaxContextWindowTokens: Integer;
    MaxOutputTokens: Integer;
    CapabilitiesJson: string;
  end;

  // Structured Policy Helper failure (PolicyHelperFailure), read from
  // error.data.policyHelperFailure when session.create/resume fails.
  TPolicyHelperFailure = record
    Present: Boolean;
    Category: string;
    FailureMode: string;
    Message: string;
    PreviousPolicyRetained: Boolean;
    Reason: string;
    Severity: string;
    Authority: string;
    Code: string;
    DetailsJson: string;
    Diagnostic: string;
    HelpLinkUrl: string;
    HelpLinkLabel: string;
    Remediation: string;
  end;

  // Permission-mode change result (PermissionsSetModeResult).
  TPermissionModeResult = record
    Success: Boolean;
    Mode: string;
    Reason: string; // e.g. 'managed_policy' when policy refused the change
  end;

  // Data of a tool.shell_output event.
  TShellOutputEventData = record
    ToolCallId: string;
    Text: string;
    Sequence: Integer;
    Stream: string; // 'stdout', 'stderr' or '' when omitted
  end;

  // --- v3.1.0 types (Microsoft Copilot SDK 2.0.3-preview.0) ---

  // Result of TCopilotClient.McpSecretsSave (mcp.secrets.save).
  TMcpSecretsSaveResult = record
    // True when the OS keychain stored the credential, False for the file
    // backend.
    UsedKeychain: Boolean;
  end;

  // A user-scoped approval for one installed plugin extension.
  TPermissionsExtensionApproval = record
    // Stable identity, for example 'plugin:plugin-name:extension-name'.
    ExtensionName: string;
    PluginName: string;
    // The exact privileged capabilities the user approved.
    Capabilities: TArray<string>;
    // RFC 3339 timestamp.
    GrantedAt: string;
    // Opaque; pass it back unchanged to ExtensionApprovalsRevoke.
    InstallationKey: string;
    InstallationLabel: string; // optional ('' when absent)
  end;

  // Result of TCopilotClient.ExtensionApprovalsGrant
  // (permissions.extensionApprovals.grant). HasApproval is False when the
  // runtime returned no stored approval.
  TPermissionsExtensionApprovalsGrantResult = record
    Granted: Boolean;
    HasApproval: Boolean;
    Approval: TPermissionsExtensionApproval;
  end;

  // Result of TCopilotClient.ExtensionApprovalsRevoke
  // (permissions.extensionApprovals.revoke).
  TPermissionsExtensionApprovalsRevokeResult = record
    Revoked: Boolean;
  end;

  // BYOK bearer token provider: mint a per-session bearer token on demand.
  TProviderTokenArgs = record
    SessionId: string;
  end;

  // MCP OAuth host token handler: supply an OAuth token for an MCP server
  // (mcp.oauth_required); return '' to cancel.
  TMcpAuthRequest = record
    SessionId: string;
    ServerUrl: string;
    // --- v3.2.0 ---
    RequestId: string;
    ServerName: string;
    Reason: string;  // 'initial', 'refresh', 'reauth' or 'upscope'
  end;
{$IFDEF FPC}
  TBearerTokenProvider = function(const Args: TProviderTokenArgs): string of object;
  TMcpAuthHandler = function(const Request: TMcpAuthRequest): string of object;
  // HTTP request handler: intercept/mutate outbound LLM inference requests.
  TCopilotRequestHandler = function(const Request: TJSONObject): TJSONObject of object;
{$ELSE}
  TBearerTokenProvider = reference to function(const Args: TProviderTokenArgs): string;
  TMcpAuthHandler = reference to function(const Request: TMcpAuthRequest): string;
  // HTTP request handler: intercept/mutate outbound LLM inference requests.
  TCopilotRequestHandler = reference to function(const Request: TJSONObject): TJSONObject;
{$ENDIF}

  // Per-session AI-credit spending limits (SessionLimitsConfig).
  TSessionLimitsConfig = record
    MaxAiCredits: Integer;
  end;

  // Persistent session memory configuration (MemoryConfiguration).
  TMemoryConfiguration = record
    Enabled: Boolean;
  end;

  // --- v3.2.0 types (Microsoft Copilot SDK 2.0.3-preview.1 to preview.5) ---

  // Extension discovery sources (root key extensionSources). Only the
  // members that are set are sent; nothing is sent when all are obUnset.
  TExtensionSources = record
    User: TOptionalBool;
    Project: TOptionalBool;
    Plugins: TOptionalBool;
  end;

  // Host policy pre-check (hostPolicy.preCheck, experimental).
  THostPolicyPreCheckRequest = record
    SessionId: string;
    RequestId: string;
    // Same shapes as the permission.requested fields, as JSON text.
    PermissionRequestJson: string;
    PromptRequestJson: string;
    AgentMode: string;
    PolicyRevision: Int64;
  end;
  // hpDefer hands the request to the normal Assisted Permissions flow.
  THostPolicyDecision = (hpDefer, hpApprove);
  THostPolicyPreCheckResult = record
    Decision: THostPolicyDecision;
    PolicyRevision: Int64;
  end;
{$IFDEF FPC}
  THostPolicyPreCheckHandler = function(
    const Request: THostPolicyPreCheckRequest): THostPolicyPreCheckResult of object;
{$ELSE}
  THostPolicyPreCheckHandler = reference to function(
    const Request: THostPolicyPreCheckRequest): THostPolicyPreCheckResult;
{$ENDIF}
  // TSessionConfig.HostPolicyPreCheck: supplied when OnRequest is assigned.
  // PolicyRevision is 0 to 2^53 - 1.
  THostPolicyPreCheckOptions = record
    PolicyRevision: Int64;
    OnRequest: THostPolicyPreCheckHandler;
  end;

  // Result of TCopilotSession.GetPermissionCapabilities
  // (session.permissions.getCapabilities).
  TPermissionsCapabilities = record
    AssistedApproval: Boolean;
    BypassPermissions: Boolean;
    HostPolicyPreCheck: TOptionalBool;  // obUnset when not reported
  end;

  // Options of TCopilotClient.ListCommands (commands.list).
  TCommandCatalogOptions = record
    IncludeUnavailable: TOptionalBool;
    ForgeAgentEnabled: TOptionalBool;
  end;

  // One runtime command (SlashCommandInfo). RawJson holds the whole object,
  // including stopsQueueProcessing, availableAtSessionStart, cliArgsJson,
  // skillName and pluginName.
  TSlashCommandInfo = record
    Name: string;
    Description: string;
    Kind: string;  // runtime built-in, skill-backed or client-owned
    AllowDuringAgentExecution: Boolean;
    DisplayName: string;
    Source: string;
    Aliases: TArray<string>;
    InputJson: string;  // the input hint object ('' when absent)
    Experimental: Boolean;
    Schedulable: Boolean;
    RawJson: string;
  end;

  // Data of a tool.execution_progress event.
  TToolProgressEventData = record
    ToolCallId: string;
    ProgressMessage: string;
  end;

  // Session configuration
  TSessionConfig = record
    Model: string;
    Streaming: Boolean;
    // Custom tools; tools with a Handler are declared with hasHandler and
    // answered from external_tool.requested events.
    Tools: TArray<TTool>;
    // Setting it sends permissions.request: the runtime sends permission
    // requests (and allows custom tools) only when a handler answers them.
    OnPermissionRequest: TPermissionHandler;
    OnUserInputRequest: TUserInputHandler;
    OnElicitationRequest: TElicitationHandler;
    Hooks: TSessionHooks;
    SkillDirectories: TArray<string>;
    DisabledSkills: TArray<string>;
    ExcludedTools: TArray<string>;
    IncludeSubAgentStreamingEvents: Boolean;
    Provider: TProviderConfig;
    MCPServers: TDictionary<string, TMCPServerConfig>;
    SystemMessage: TSystemMessageConfig;
    Instructions: TArray<string>;
    Commands: TArray<TCommandDefinition>;
    RequestHeaders: TDictionary<string, string>;
    ModelCapabilities: TDictionary<string, string>;
    EnableConfigDiscovery: Boolean;
    GithubToken: string;
    ResponseFormat: TResponseFormat;
    ImageOptions: TImageOptions;
    AuthToken: string;
    InstructionDirectories: TArray<string>;
    // --- Upstream-sync session options (parity with @github/copilot-sdk) ---
    EnableCitations: Boolean;
    ExcludedBuiltinAgents: TArray<string>;
    SessionLimits: TSessionLimitsConfig;
    Memory: TMemoryConfiguration;
    OtlpProtocol: string;
    EnableWebSocketResponses: Boolean;
    ExpAssignments: TDictionary<string, string>;
    OnMcpAuthRequest: TMcpAuthHandler;
    // --- Newly-synced session options (parity with @github/copilot-sdk) ---
    RewindEnabled: Boolean;
    AdditionalDirectories: TArray<string>;
    DisabledMcpServers: TArray<string>;
    GithubMcpToolConfig: string;
    CanvasProvider: string;
    CustomAgentsLocalOnly: Boolean;
    DecisionContext: string;
    BuiltinPluginDirectories: TArray<string>;
    ArgsSchema: string;
    ReasoningEffort: string;
    ToolSearch: string;
    InProcess: Boolean;
    ExperimentalMode: Boolean;
    ContentExclusion: Boolean;
    // --- SDK protocol 4 / v3.0.0 session options ---
    // Working directory of the session (wire: workingDirectory).
    WorkingDirectory: string;
    // Tool allowlist (wire: availableTools). Required in client mode 'empty'.
    AvailableTools: TArray<string>;
    // Ask-user tool variant: 'legacy' or 'elicitation'.
    AskUserVariant: string;
    // Callback minting GitHub tokens (gitHubToken.getToken). Mutually
    // exclusive with GithubToken.
    GitHubTokenProvider: TGitHubTokenProvider;
    Sandbox: TSandboxConfig;
    // Feature flag overrides (wire: featureFlags).
    FeatureFlags: TDictionary<string, Boolean>;
    // Model allowlist (wire: allowedModels).
    AllowedModels: TArray<string>;
    // OAuth client id metadata document URL for MCP servers.
    AuthClientIdMetadataUrl: string;
    // Model capabilities override limits.max_output_tokens (0 = unset).
    MaxOutputTokens: Integer;
    AgentDirectories: TArray<string>;
    HookDirectories: TArray<string>;
    // Grant directory trust at creation: 'session' or 'user' (create only).
    TrustWorkingDirectory: string;
    ImageGeneration: TImageGenerationConfig;
    Autopilot: TAutopilotConfig;
    // Named BYOK providers and the models they serve.
    Providers: TArray<TNamedProviderConfig>;
    Models: TArray<TProviderModelConfig>;
    DefaultProvider: string;
    // Copilot API models: obFalse disables them (BYOK only).
    CapiEnabled: TOptionalBool;
    OnShellAuthenticationRequest: TShellAuthenticationHandler;
    StoreMemory: TMemoryStoreHandler;
    // --- v3.2.0 session options ---
    // Extension discovery sources (root key extensionSources).
    ExtensionSources: TExtensionSources;
    // Host-trusted standalone extension modules (root key extensionPaths).
    // Sent when not empty, or when ExtensionPathsSet is True (an explicitly
    // empty list removes previously supplied entries on resume).
    ExtensionPaths: TArray<string>;
    ExtensionPathsSet: Boolean;
    // Host policy pre-check (experimental); never sent in the payload.
    HostPolicyPreCheck: THostPolicyPreCheckOptions;
    // Answers exitPlanMode.request (sends requestExitPlanMode).
    OnExitPlanModeRequest: TExitPlanModeHandler;
  end;

  // Resume session config
  TResumeSessionConfig = record
    SessionId: string;
    Model: string;
    Streaming: Boolean;
    Tools: TArray<TTool>;
    OnPermissionRequest: TPermissionHandler;
    OnUserInputRequest: TUserInputHandler;
    OnElicitationRequest: TElicitationHandler;
    Hooks: TSessionHooks;
    Commands: TArray<TCommandDefinition>;
    ExcludedTools: TArray<string>;
    IncludeSubAgentStreamingEvents: Boolean;
    InstructionDirectories: TArray<string>;
    // Options shared with CreateSession (providers, sandbox, callbacks, ...).
    // The fields above take precedence over the same fields in Options.
    Options: TSessionConfig;
    // Do not emit a session.resume event (wire: suppressResumeEvent).
    DisableResume: Boolean;
    // Continue work that was pending when the session was saved.
    ContinuePendingWork: Boolean;
    // Rebuild a damaged session from its transcript.
    AllowTranscriptRecovery: Boolean;
    // Send an explicit null defaultProvider to clear it.
    ClearDefaultProvider: Boolean;
  end;

  // Session metadata
  TSessionMetadata = record
    SessionId: string;
    Model: string;
    CreatedAt: TDateTime;
    Status: string;
    MessageCount: Integer;
  end;

  // Session list filter
  TSessionListFilter = record
    Status: string;
  end;

  // Ping response
  TPingResponse = record
    ProtocolVersion: string;
    ServerVersion: string;
    Status: string;
  end;

  // Auth status
  TAuthStatus = record
    Authenticated: Boolean;
    Username: string;
  end;

  // Model info
  TModelInfo = record
    Id: string;
    Name: string;
    Provider: string;
  end;

  // Client options
  TCopilotClientOptions = record
    // CLI to spawn; '' uses the COPILOT_CLI_PATH environment variable, then
    // 'copilot' on PATH. A '.js' entry point runs through node.
    CliPath: string;
    CliUrl: string;
    LogLevel: string;
    SessionIdleTimeoutSeconds: Integer;
    SessionFs: TSessionFsConfig;
    CopilotHome: string;
    TcpConnectionToken: string;
    // HTTP request handler for outbound LLM inference requests (CopilotRequestHandler).
    RequestHandler: TCopilotRequestHandler;
    // BYOK bearer token provider (per-session token minting).
    BearerTokenProvider: TBearerTokenProvider;
    // Integrating application identity sent as clientInfo on connect.
    ClientInfo: TClientInfo;
    // Client mode: 'coding-agent' (default when empty), 'empty', or the
    // legacy alias 'copilot-cli'.
    Mode: string;
    // Proxy / authentication callbacks (network.setProvider).
    Network: TNetworkOptions;
  end;

  // Unsubscribe token
{$IFDEF FPC}
  TUnsubscribeProc = procedure of object;
{$ELSE}
  TUnsubscribeProc = reference to procedure;
{$ENDIF}

const
  // Tool "defer" loading policy (ToolDefer): eager pre-load or lazy search.
  ToolDeferAuto = 'auto';   // lazy: discovered on demand
  ToolDeferNever = 'never'; // eager: always pre-loaded

  // MCP server tool deferral (TMCPServerConfig.DeferTools).
  McpDeferToolsAuto = 'auto';
  McpDeferToolsNever = 'never';

  // Elicitation actions (TElicitationResponse.Action).
  ElicitationActionAccept = 'accept';
  ElicitationActionDecline = 'decline';
  ElicitationActionCancel = 'cancel';

  // System-message section identifiers (used with system_message overrides).
  // 'preamble' targets the identity preamble; 'preserve' shields a section
  // from a group-level remove.
  SectionPreamble = 'preamble';
  SectionIdentity = 'identity';
  SectionToolInstructions = 'tool_instructions';
  SectionPreserve = 'preserve';

  // GitHub-anchored attachment variants.
  GitHubCommit = 'GitHubCommit';
  GitHubRelease = 'GitHubRelease';
  GitHubActionsJob = 'GitHubActionsJob';
  GitHubRepository = 'GitHubRepository';
  GitHubFileDiff = 'GitHubFileDiff';
  GitHubTreeComparison = 'GitHubTreeComparison';
  GitHubUrl = 'GitHubUrl';
  GitHubFile = 'GitHubFile';
  GitHubSnippet = 'GitHubSnippet';

  // --- SDK protocol 4 / v3.0.0 constants ---

  // Client modes (TCopilotClientOptions.Mode). 'copilot-cli' is a legacy
  // alias of 'coding-agent'.
  ClientModeCodingAgent = 'coding-agent';
  ClientModeCopilotCli = 'copilot-cli';
  ClientModeEmpty = 'empty';

  // Auto routing tiers for TCopilotSession.SwitchAutoTier.
  AutoTierFast = 'fast';
  AutoTierEfficiency = 'efficiency';
  AutoTierBalance = 'balance';
  AutoTierIntelligence = 'intelligence';

  // Ask-user tool variants (TSessionConfig.AskUserVariant).
  AskUserVariantLegacy = 'legacy';
  AskUserVariantElicitation = 'elicitation';

  // Message sources (MessageSource) for TMessageOptions.Source; agent
  // sources use 'agent-<id>'.
  MessageSourceUser = 'user';
  MessageSourceSystem = 'system';

  // Working-directory trust grants (TSessionConfig.TrustWorkingDirectory).
  WorkingDirectoryTrustSession = 'session';
  WorkingDirectoryTrustUser = 'user';

  // Streamed shell output event (replaces tool.execution_partial_result).
  EventToolShellOutput = 'tool.shell_output';

  // Tool progress event (data: toolCallId, progressMessage).
  EventToolExecutionProgress = 'tool.execution_progress';

  // Permission-mode refusal reason (TPermissionModeResult.Reason).
  PermissionModeReasonManagedPolicy = 'managed_policy';

  // Helper functions for tool results
  function ToolSuccess(const Text: string): TToolResultObject;
  function ToolFailure(const ErrorMsg: string): TToolResultObject;

  // Protocol 4 permission result kind sent for a decision ('' for
  // pdNoResult, which sends no answer).
  function PermissionDecisionKind(Decision: TPermissionDecision): string;

implementation

function ToolSuccess(const Text: string): TToolResultObject;
begin
  Result.Content := Text;
  Result.IsError := False;
end;

function ToolFailure(const ErrorMsg: string): TToolResultObject;
begin
  Result.Content := ErrorMsg;
  Result.IsError := True;
end;

function PermissionDecisionKind(Decision: TPermissionDecision): string;
begin
  case Decision of
    pdApproved, pdApproveOnce: Result := 'approve-once';
    pdApproveForSession: Result := 'approve-for-session';
    pdApproveForLocation: Result := 'approve-for-location';
    pdUserNotAvailable: Result := 'user-not-available';
    pdNoResult: Result := '';
  else
    // pdDeniedByUser, pdDeniedByPolicy, pdReject: the runtime fails tools
    // answered with a legacy denial kind.
    Result := 'reject';
  end;
end;

{ TToolInvocation }

procedure TToolInvocation.ReportProgress(const Message: string);
begin
  if Assigned(ProgressReporter) then
  try
    ProgressReporter.Report(Message);
  except
    // Progress is best effort and never fails the tool call.
  end;
end;

end.
