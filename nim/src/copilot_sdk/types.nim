## Core types for the GitHub Copilot SDK for Nim.
##
## Provides object definitions for client configuration, sessions,
## tools, messages, and JSON-RPC protocol structures.

import std/[json, tables, options]

# ---------------------------------------------------------------------------
# JSON-RPC types
# ---------------------------------------------------------------------------

type
  JsonRpcRequest* = object
    jsonrpc*: string
    id*: int
    `method`*: string
    params*: JsonNode

  JsonRpcResponse* = object
    jsonrpc*: string
    id*: int
    result*: JsonNode
    error*: Option[JsonRpcError]

  JsonRpcNotification* = object
    jsonrpc*: string
    `method`*: string
    params*: JsonNode

  JsonRpcError* = object
    code*: int
    message*: string
    data*: JsonNode

# ---------------------------------------------------------------------------
# Upstream-sync feature types (parity with @github/copilot-sdk)
# ---------------------------------------------------------------------------

type
  # Context passed to a bearer-token / MCP-auth provider callback.
  ProviderTokenArgs* = object
    sessionId*: string
    serverUrl*: string
    scopes*: seq[string]

  # Per-session spending / usage guardrails.
  SessionLimitsConfig* = object
    maxAiCredits*: float

  # Persistent session-memory settings.
  MemoryConfiguration* = object
    enabled*: bool

  # Custom handler used to intercept outbound CAPI HTTP requests.
  CopilotRequestHandler* = proc(requestJson: string): string {.closure.}

  # BYOK bearer-token provider invoked for authenticated model requests.
  BearerTokenProvider* = proc(args: ProviderTokenArgs): string {.closure.}

  # Handler invoked to satisfy an MCP OAuth authorization request.
  McpAuthHandler* = proc(args: ProviderTokenArgs): string {.closure.}

  # Controls when a tool definition is materialised for the model.
  ToolDefer* = enum
    tdAuto = "auto"
    tdNever = "never"

  # Named sections of the composed system message.
  SystemMessageSection* = enum
    smsPreamble = "preamble"
    smsIdentity = "identity"
    smsToolInstructions = "tool_instructions"
    smsPreserve = "preserve"

const
  # Hook-type identifiers (the "hookType" field of a hooks.invoke request).
  HookPreToolUse* = "preToolUse"
  HookPostToolUse* = "postToolUse"
  HookUserPromptSubmitted* = "userPromptSubmitted"
  HookUserPromptTransformed* = "userPromptTransformed"
  HookSessionStart* = "sessionStart"
  HookSessionEnd* = "sessionEnd"
  HookErrorOccurred* = "errorOccurred"
  HookPreMcpToolCall* = "preMcpToolCall"

  # GitHub-anchored attachment type identifiers.
  GitHubCommit* = "GitHubCommit"
  GitHubRelease* = "GitHubRelease"
  GitHubActionsJob* = "GitHubActionsJob"
  GitHubRepository* = "GitHubRepository"
  GitHubFileDiff* = "GitHubFileDiff"
  GitHubTreeComparison* = "GitHubTreeComparison"
  GitHubPullRequest* = "GitHubPullRequest"
  GitHubIssue* = "GitHubIssue"

# ---------------------------------------------------------------------------
# Tool types
# ---------------------------------------------------------------------------

type
  ToolParameter* = object
    name*: string
    `type`*: string
    description*: string
    required*: bool

  ToolHandler* = proc(params: JsonNode): string {.closure.}

  ToolInvocationHandler* = proc(params: JsonNode; invocation: ToolInvocation): string {.closure.}
    ## Tool handler that also receives the `ToolInvocation` (session, tool call and
    ## request IDs, and `reportProgress`).

  Tool* = object
    name*: string
    description*: string
    parameters*: seq[ToolParameter]
    handler*: ToolHandler
    idempotent*: bool
      ## Marks the tool as safe to retry; sent as `idempotent` in the tool definition.
    invocationHandler*: ToolInvocationHandler
      ## Used instead of `handler` when set. See `newTool` and `reportProgress`.

  ToolInvocation* = object
    ## One call of a custom tool (`external_tool.requested`).
    callId*: string
      ## The tool call ID (same as `toolCallId`).
    toolName*: string
    parameters*: JsonNode
      ## The call arguments (same as `arguments`).
    sessionId*: string
    toolCallId*: string
    requestId*: string
      ## The runtime's pending request ID for this call.
    arguments*: JsonNode
    progressReporter*: proc(message: string) {.closure.}
      ## Set by the SDK while the handler runs; call `reportProgress` instead.

  ToolResult* = object
    callId*: string
    result*: string

proc hasHandler*(tool: Tool): bool =
  ## Whether the tool has a handler (`handler` or `invocationHandler`).
  not tool.handler.isNil or not tool.invocationHandler.isNil

proc reportProgress*(invocation: ToolInvocation; message: string) =
  ## Reports progress for this tool call (experimental): sends
  ## `session.tools.reportProgress`, which the runtime turns into a
  ## `tool.execution_progress` session event. Best effort: delivery failures,
  ## including runtimes without the method, are ignored and never fail the call.
  ## Calls do nothing once the handler has returned or the session disconnected.
  if not invocation.progressReporter.isNil:
    invocation.progressReporter(message)

# ---------------------------------------------------------------------------
# SDK protocol 4 / v3.0.0 feature types
# ---------------------------------------------------------------------------

type
  ClientMode* = enum
    ## Client behavior profile. `cmCodingAgent` (the default) keeps the
    ## coding-agent behavior. `cmEmpty` requires `availableTools` on every
    ## session and applies conservative defaults beneath the user's options.
    cmCodingAgent = "coding-agent"
    cmEmpty = "empty"

  ClientInfo* = object
    ## Identity of the integrating application, sent as `clientInfo` on `connect`.
    ## Empty fields are dropped; nothing is sent when every field is empty.
    editorName*: string
    editorVersion*: string
    extensionName*: string
    extensionVersion*: string

  AutoTier* = enum
    ## Routing tier for `CopilotSession.switchAutoTier`.
    atFast = "fast"
    atEfficiency = "efficiency"
    atBalance = "balance"
    atIntelligence = "intelligence"

  GitHubTokenRequest* = object
    ## A `gitHubToken.getToken` request from the runtime.
    registrationId*: string
    host*: string
    sessionId*: string
    reason*: string

  GitHubTokenResult* = object
    ## Answer to a `GitHubTokenRequest`. Set `cancelled` (or leave
    ## `accessToken` empty) to decline.
    accessToken*: string
    tokenType*: string
    expiresIn*: int
      ## Remaining token lifetime in seconds.
    cancelled*: bool

  GitHubTokenProvider* = proc(req: GitHubTokenRequest): GitHubTokenResult {.closure.}

  SandboxConfig* = object
    ## Sandbox settings sent as `permissions.sandbox`.
    enabled*: bool
    allowBypass*: bool
      ## Let the agent ask (through the permission flow) to run a command outside the sandbox.
    addCurrentWorkingDirectory*: Option[bool]
    sandboxMcpServers*: Option[bool]
    userPolicyJson*: string
      ## Optional user policy fragment as a JSON string.

  ModelCapabilitiesOverride* = object
    ## Model capability overrides sent as `inference.capabilities`.
    supportsVision*: Option[bool]
    supportsToolCalls*: Option[bool]
    supportsReasoningEffort*: Option[bool]
    maxPromptTokens*: int
    maxContextWindowTokens*: int
    maxOutputTokens*: int
      ## Sent as `limits.max_output_tokens`; 0 leaves the model default.

  ImageGenerationConfig* = object
    ## Image generation settings sent as `tools.imageGeneration`.
    enabled*: Option[bool]
    watermark*: Option[bool]
    saveToDisk*: Option[bool]

  AutopilotConfig* = object
    ## Autopilot continuation settings sent as `execution.autopilot`.
    continuationEnabled*: Option[bool]
    maxContinues*: Option[int]

  AzureProviderOptions* = object
    apiVersion*: string

  ProviderConfig* = object
    ## Legacy single BYOK provider. On the protocol 4 wire it becomes a named
    ## "default" provider in `inference.providers` with Copilot models disabled.
    `type`*: string
    baseUrl*: string
    apiKey*: string
    apiKeyCommand*: string
      ## Command run before each request to obtain a fresh API key.
    bearerToken*: string
    wireApi*: string
    transport*: string
    azure*: AzureProviderOptions
    headers*: Table[string, string]
    modelProvider*: string
    modelId*: string
    wireModel*: string
    maxPromptTokens*: int
    maxContextWindowTokens*: int
    maxOutputTokens*: int

  NamedProviderConfig* = object
    ## A named BYOK provider connection (`inference.providers`).
    name*: string
    `type`*: string
    baseUrl*: string
    apiKey*: string
    apiKeyCommand*: string
    bearerToken*: string
    wireApi*: string
    transport*: string
    azure*: AzureProviderOptions
    headers*: Table[string, string]
    modelProvider*: string

  ProviderModelConfig* = object
    ## A BYOK model served by a named provider (`inference.models`).
    ## Select it with the model id "provider/id".
    provider*: string
    id*: string
    modelId*: string
    wireModel*: string
    name*: string
    maxPromptTokens*: int
    maxContextWindowTokens*: int
    maxOutputTokens*: int
    capabilities*: Option[ModelCapabilitiesOverride]

  CapiConfig* = object
    ## Copilot API (CAPI) model availability (`github.capi`).
    enabled*: Option[bool]

  ShellAuthenticationRequest* = object
    ## A password or other answer a shell command asks for (`shellAuthentication.request`).
    sessionId*: string
    requestId*: string
    program*: string
    prompt*: string
    inputKind*: string
      ## "secret", "text", or "confirm".
    command*: string
    cwd*: string

  ShellAuthenticationResponse* = object
    ## Set `accept` with a `value` to answer; leave `accept` false to cancel.
    accept*: bool
    value*: string

  ShellAuthenticationHandler* = proc(req: ShellAuthenticationRequest): ShellAuthenticationResponse {.closure.}

  StoredMemory* = object
    ## A memory the agent asked to store (`memoryStore.store`).
    sessionId*: string
    subject*: string
    fact*: string
    citations*: string
    reason*: string

  StoreMemoryHandler* = proc(memory: StoredMemory) {.closure.}

  HookHandler* = proc(input: JsonNode): JsonNode {.closure.}
    ## Handles one hook type (for example `HookSubagentStart`); the returned
    ## JSON (or nil) is sent back as the hook `output`.

  NetworkBasicAuthRequest* = object
    proxy*: string
    realm*: string
    previousRejected*: bool

  NetworkBasicCredentials* = object
    username*: string
    password*: string

  ProxyResolver* = proc(url: string): Option[string] {.closure.}
    ## Returns a PAC-style proxy list such as "PROXY proxy:8080; DIRECT", or none.
  NegotiateAuthenticator* = proc(spn: string): Option[string] {.closure.}
    ## Returns a base64 SPNEGO token for the service principal, or none.
  BasicAuthenticator* = proc(req: NetworkBasicAuthRequest): Option[NetworkBasicCredentials] {.closure.}

  NetworkOptions* = object
    ## Network callbacks registered with `network.setProvider` after connecting.
    scope*: string
      ## "connection" or "runtime"; empty uses the runtime default.
    resolveProxy*: ProxyResolver
    authenticateNegotiate*: NegotiateAuthenticator
    authenticateBasic*: BasicAuthenticator

  PolicyHelperFailure* = object
    ## Structured Policy Helper failure reported in RPC error data. The text is
    ## untrusted: render it as plain text.
    category*: string
    failureMode*: string
    message*: string
    previousPolicyRetained*: bool
    reason*: string
    authority*: string
    code*: string
    diagnostic*: string
    details*: JsonNode
    helpLink*: JsonNode

  PermissionModeResult* = object
    ## Result of `CopilotSession.setPermissionMode`.
    success*: bool
    mode*: string
    reason*: string
      ## Why the mode was refused, for example `PermissionModeRefusalManagedPolicy`.

  ExitPlanModeHandler* = proc(request: JsonNode): JsonNode {.closure.}
    ## Answers an `exitPlanMode.request` with its JSON reply.

const
  HookSubagentStart* = "subagentStart"
  HookSubagentStop* = "subagentStop"
  AskUserVariantLegacy* = "legacy"
  AskUserVariantElicitation* = "elicitation"
  TrustWorkingDirectorySession* = "session"
  TrustWorkingDirectoryUser* = "user"
  PermissionModeRefusalManagedPolicy* = "managed_policy"

proc parseClientMode*(value: string): ClientMode =
  ## Parses a client mode name. "copilot-cli" is accepted as an alias of "coding-agent".
  case value
  of "", "coding-agent", "copilot-cli": cmCodingAgent
  of "empty": cmEmpty
  else: raise newException(ValueError, "Unknown client mode: " & value)

proc toWireJson*(info: ClientInfo): JsonNode =
  ## `clientInfo` connect payload, or nil when every field is empty.
  result = newJObject()
  if info.editorName.len > 0: result["editorName"] = %info.editorName
  if info.editorVersion.len > 0: result["editorVersion"] = %info.editorVersion
  if info.extensionName.len > 0: result["extensionName"] = %info.extensionName
  if info.extensionVersion.len > 0: result["extensionVersion"] = %info.extensionVersion
  if result.len == 0:
    result = nil

proc toWireJson*(res: GitHubTokenResult): JsonNode =
  ## Wire answer for `gitHubToken.getToken`.
  if res.cancelled or res.accessToken.len == 0:
    return %*{"kind": "cancelled"}
  result = %*{"kind": "token", "accessToken": res.accessToken,
              "expiresIn": res.expiresIn}
  if res.tokenType.len > 0:
    result["tokenType"] = %res.tokenType

proc toWireJson*(sandbox: SandboxConfig): JsonNode =
  result = %*{"enabled": sandbox.enabled}
  if sandbox.allowBypass:
    result["allowBypass"] = %true
  if sandbox.addCurrentWorkingDirectory.isSome:
    result["addCurrentWorkingDirectory"] = %sandbox.addCurrentWorkingDirectory.get()
  if sandbox.sandboxMcpServers.isSome:
    result["sandboxMcpServers"] = %sandbox.sandboxMcpServers.get()
  if sandbox.userPolicyJson.len > 0:
    result["userPolicy"] = parseJson(sandbox.userPolicyJson)

proc toWireJson*(caps: ModelCapabilitiesOverride): JsonNode =
  result = newJObject()
  let supports = newJObject()
  if caps.supportsVision.isSome: supports["vision"] = %caps.supportsVision.get()
  if caps.supportsToolCalls.isSome: supports["toolCalls"] = %caps.supportsToolCalls.get()
  if caps.supportsReasoningEffort.isSome:
    supports["reasoningEffort"] = %caps.supportsReasoningEffort.get()
  if supports.len > 0:
    result["supports"] = supports
  let limits = newJObject()
  if caps.maxPromptTokens > 0: limits["max_prompt_tokens"] = %caps.maxPromptTokens
  if caps.maxOutputTokens > 0: limits["max_output_tokens"] = %caps.maxOutputTokens
  if caps.maxContextWindowTokens > 0:
    limits["max_context_window_tokens"] = %caps.maxContextWindowTokens
  if limits.len > 0:
    result["limits"] = limits

proc toWireJson*(cfg: ImageGenerationConfig): JsonNode =
  result = newJObject()
  if cfg.enabled.isSome: result["enabled"] = %cfg.enabled.get()
  if cfg.watermark.isSome: result["watermark"] = %cfg.watermark.get()
  if cfg.saveToDisk.isSome: result["saveToDisk"] = %cfg.saveToDisk.get()

proc toWireJson*(cfg: AutopilotConfig): JsonNode =
  result = newJObject()
  if cfg.continuationEnabled.isSome:
    result["continuationEnabled"] = %cfg.continuationEnabled.get()
  if cfg.maxContinues.isSome: result["maxContinues"] = %cfg.maxContinues.get()

proc addConnectionFields(node: JsonNode; providerType, baseUrl, apiKey,
                         apiKeyCommand, bearerToken, wireApi, transport,
                         modelProvider: string; azure: AzureProviderOptions;
                         headers: Table[string, string]) =
  if providerType.len > 0: node["type"] = %providerType
  if baseUrl.len > 0: node["baseUrl"] = %baseUrl
  if apiKey.len > 0: node["apiKey"] = %apiKey
  if apiKeyCommand.len > 0: node["apiKeyCommand"] = %apiKeyCommand
  if bearerToken.len > 0: node["bearerToken"] = %bearerToken
  if wireApi.len > 0: node["wireApi"] = %wireApi
  if transport.len > 0: node["transport"] = %transport
  if modelProvider.len > 0: node["modelProvider"] = %modelProvider
  if azure.apiVersion.len > 0: node["azure"] = %*{"apiVersion": azure.apiVersion}
  if headers.len > 0:
    let h = newJObject()
    for k, v in headers:
      h[k] = %v
    node["headers"] = h

proc toWireJson*(p: ProviderConfig): JsonNode =
  ## Legacy flat `provider` object (translated by `groupSessionParams`).
  result = newJObject()
  result.addConnectionFields(p.`type`, p.baseUrl, p.apiKey, p.apiKeyCommand,
                             p.bearerToken, p.wireApi, p.transport,
                             p.modelProvider, p.azure, p.headers)
  if p.modelId.len > 0: result["modelId"] = %p.modelId
  if p.wireModel.len > 0: result["wireModel"] = %p.wireModel
  if p.maxPromptTokens > 0: result["maxPromptTokens"] = %p.maxPromptTokens
  if p.maxContextWindowTokens > 0:
    result["maxContextWindowTokens"] = %p.maxContextWindowTokens
  if p.maxOutputTokens > 0: result["maxOutputTokens"] = %p.maxOutputTokens

proc toWireJson*(p: NamedProviderConfig): JsonNode =
  result = %*{"name": p.name}
  result.addConnectionFields(p.`type`, p.baseUrl, p.apiKey, p.apiKeyCommand,
                             p.bearerToken, p.wireApi, p.transport,
                             p.modelProvider, p.azure, p.headers)

proc toWireJson*(m: ProviderModelConfig): JsonNode =
  result = %*{"provider": m.provider, "id": m.id}
  if m.modelId.len > 0: result["modelId"] = %m.modelId
  if m.wireModel.len > 0: result["wireModel"] = %m.wireModel
  if m.name.len > 0: result["name"] = %m.name
  if m.maxPromptTokens > 0: result["maxPromptTokens"] = %m.maxPromptTokens
  if m.maxContextWindowTokens > 0:
    result["maxContextWindowTokens"] = %m.maxContextWindowTokens
  if m.maxOutputTokens > 0: result["maxOutputTokens"] = %m.maxOutputTokens
  if m.capabilities.isSome:
    result["capabilities"] = m.capabilities.get().toWireJson()

proc toWireJson*(capi: CapiConfig): JsonNode =
  result = newJObject()
  if capi.enabled.isSome: result["enabled"] = %capi.enabled.get()

proc parsePolicyHelperFailure*(node: JsonNode): Option[PolicyHelperFailure] =
  ## Decodes a `policyHelperFailure` object, or none when absent.
  if node.isNil or node.kind != JObject:
    return none(PolicyHelperFailure)
  some(PolicyHelperFailure(
    category: node{"category"}.getStr(),
    failureMode: node{"failureMode"}.getStr(),
    message: node{"message"}.getStr(),
    previousPolicyRetained: node{"previousPolicyRetained"}.getBool(),
    reason: node{"reason"}.getStr(),
    authority: node{"authority"}.getStr(),
    code: node{"code"}.getStr(),
    diagnostic: node{"diagnostic"}.getStr(),
    details: node{"details"},
    helpLink: node{"helpLink"},
  ))

proc parsePermissionModeResult*(node: JsonNode): PermissionModeResult =
  ## Decodes a `session.permissions.setMode` result.
  if node.isNil or node.kind != JObject:
    return PermissionModeResult()
  PermissionModeResult(
    success: node{"success"}.getBool(),
    mode: node{"mode"}.getStr(),
    reason: node{"reason"}.getStr(),
  )

# ---------------------------------------------------------------------------
# v3.1.0 feature types (parity with the Microsoft Copilot SDK 2.0.3-preview.0)
# ---------------------------------------------------------------------------

type
  UserInputImageAttachmentConstraints* = object
    ## Image limits a `userInput.request` advertises (`imageAttachmentConstraints`)
    ## when the runtime accepts images in the answer.
    allowedMimeTypes*: seq[string]
      ## Accepted MIME types, for example "image/png".
    maxBytesPerImage*: int
    maxCount*: int
      ## Most images accepted in one answer.

  UserInputRequest* = object
    ## A question from the agent's ask_user tool (`userInput.request`).
    id*: string
    prompt*: string
    sessionId*: string
    question*: string
    choices*: seq[string]
    allowFreeform*: bool
      ## Whether a freeform answer is allowed in addition to the choices.
    requestId*: string
      ## Runtime id of the pending request, when the runtime sends it.
    imageAttachmentConstraints*: Option[UserInputImageAttachmentConstraints]
      ## Image limits; none when the runtime does not accept image answers.
    meta*: JsonNode
      ## Opaque request metadata (`_meta`), nil when absent.

  UserInputImageAttachment* = object
    ## An image sent with a `UserInputResponse` (the wire `type` is always
    ## "image"). Only valid when the request advertised
    ## `imageAttachmentConstraints`; the runtime enforces the limits.
    data*: string
      ## Base64-encoded image bytes.
    mimeType*: string
    description*: string
    displayName*: string

  UserInputResponse* = object
    ## Answer to a `UserInputRequest`. For an image-only answer, use an empty
    ## `answer` with `wasFreeform` true.
    answer*: string
    wasFreeform*: bool
      ## True when the user typed the answer instead of picking a choice.
    attachments*: seq[UserInputImageAttachment]
      ## Images sent with the answer (`attachments`); omitted when empty.

  UserInputRequestHandler* = proc(req: UserInputRequest): UserInputResponse {.closure.}
    ## Answers the agent's ask_user questions for one session
    ## (`SessionConfig.onUserInputRequest`).

  McpSecretsSaveResult* = object
    ## Result of `CopilotClient.mcpSecretsSave` (`mcp.secrets.save`).
    usedKeychain*: bool
      ## True when the OS keychain stored the credential, false for the file backend.

  PermissionsExtensionApproval* = object
    ## A user-scoped approval for one installed plugin extension
    ## (`permissions.extensionApprovals.*`).
    extensionName*: string
      ## Stable identity, for example "plugin:plugin-name:extension-name".
    pluginName*: string
    capabilities*: seq[string]
      ## Exact privileged capabilities the user approved.
    grantedAt*: string
      ## RFC 3339 timestamp of the grant.
    installationKey*: string
      ## Opaque installation identity; pass it back unchanged to revoke.
    installationLabel*: string

  PermissionsExtensionApprovalsGrantResult* = object
    ## Result of `CopilotClient.extensionApprovalsGrant`.
    granted*: bool
      ## Whether the pending request was eligible and persisted.
    approval*: Option[PermissionsExtensionApproval]
      ## The persisted approval, when granted.

  PermissionsExtensionApprovalsListResult* = object
    ## Result of `CopilotClient.extensionApprovalsList`.
    approvals*: seq[PermissionsExtensionApproval]

  PermissionsExtensionApprovalsRevokeResult* = object
    ## Result of `CopilotClient.extensionApprovalsRevoke`.
    revoked*: bool
      ## Whether a matching approval was revoked.

proc parseUserInputRequest*(params: JsonNode): UserInputRequest =
  ## Decodes `userInput.request` params, passing `imageAttachmentConstraints`,
  ## `requestId` and `_meta` through.
  if params.isNil or params.kind != JObject:
    return UserInputRequest(allowFreeform: true)
  result = UserInputRequest(
    id: params{"id"}.getStr(),
    prompt: params{"prompt"}.getStr(),
    sessionId: params{"sessionId"}.getStr(),
    question: params{"question"}.getStr(),
    allowFreeform: params{"allowFreeform"}.getBool(true),
    requestId: params{"requestId"}.getStr(),
    meta: params{"_meta"},
  )
  for choice in params{"choices"}.getElems():
    result.choices.add(choice.getStr())
  let constraints = params{"imageAttachmentConstraints"}
  if not constraints.isNil and constraints.kind == JObject:
    var parsed = UserInputImageAttachmentConstraints(
      maxBytesPerImage: constraints{"maxBytesPerImage"}.getInt(),
      maxCount: constraints{"maxCount"}.getInt(),
    )
    for mimeType in constraints{"allowedMimeTypes"}.getElems():
      parsed.allowedMimeTypes.add(mimeType.getStr())
    result.imageAttachmentConstraints = some(parsed)

proc toWireJson*(attachment: UserInputImageAttachment): JsonNode =
  ## Wire form of an ask_user image attachment.
  result = %*{"type": "image", "data": attachment.data,
              "mimeType": attachment.mimeType}
  if attachment.description.len > 0:
    result["description"] = %attachment.description
  if attachment.displayName.len > 0:
    result["displayName"] = %attachment.displayName

proc toWireJson*(res: UserInputResponse): JsonNode =
  ## Wire answer for `userInput.request`; `attachments` is sent only when set.
  result = %*{"answer": res.answer, "wasFreeform": res.wasFreeform}
  if res.attachments.len > 0:
    let attachments = newJArray()
    for attachment in res.attachments:
      attachments.add(attachment.toWireJson())
    result["attachments"] = attachments

proc parseMcpSecretsSaveResult*(node: JsonNode): McpSecretsSaveResult =
  ## Decodes a `mcp.secrets.save` result.
  McpSecretsSaveResult(usedKeychain: node{"usedKeychain"}.getBool())

proc parsePermissionsExtensionApproval*(node: JsonNode): PermissionsExtensionApproval =
  ## Decodes one `PermissionsExtensionApproval` object.
  result = PermissionsExtensionApproval(
    extensionName: node{"extensionName"}.getStr(),
    pluginName: node{"pluginName"}.getStr(),
    grantedAt: node{"grantedAt"}.getStr(),
    installationKey: node{"installationKey"}.getStr(),
    installationLabel: node{"installationLabel"}.getStr(),
  )
  for capability in node{"capabilities"}.getElems():
    result.capabilities.add(capability.getStr())

proc parsePermissionsExtensionApprovalsGrantResult*(node: JsonNode): PermissionsExtensionApprovalsGrantResult =
  ## Decodes a `permissions.extensionApprovals.grant` result.
  result.granted = node{"granted"}.getBool()
  let approval = node{"approval"}
  if not approval.isNil and approval.kind == JObject:
    result.approval = some(parsePermissionsExtensionApproval(approval))

proc parsePermissionsExtensionApprovalsListResult*(node: JsonNode): PermissionsExtensionApprovalsListResult =
  ## Decodes a `permissions.extensionApprovals.list` result.
  for approval in node{"approvals"}.getElems():
    if approval.kind == JObject:
      result.approvals.add(parsePermissionsExtensionApproval(approval))

proc parsePermissionsExtensionApprovalsRevokeResult*(node: JsonNode): PermissionsExtensionApprovalsRevokeResult =
  ## Decodes a `permissions.extensionApprovals.revoke` result.
  PermissionsExtensionApprovalsRevokeResult(revoked: node{"revoked"}.getBool())

# ---------------------------------------------------------------------------
# v3.2.0 feature types (parity with the Microsoft Copilot SDK 2.0.3-preview.5)
# ---------------------------------------------------------------------------

type
  PermissionResultKind* = enum
    ## SDK protocol 4 permission decisions for `SessionConfig.onPermissionRequest`.
    prkApproveOnce = "approve-once"
      ## Approve this request only.
    prkApproveForSession = "approve-for-session"
      ## Approve and remember for the rest of the session.
    prkReject = "reject"
      ## Reject the request (optional `feedback`).
    prkUserNotAvailable = "user-not-available"
      ## No user is available to decide.
    prkNoResult = "no-result"
      ## Do not answer the request (for example, let another client answer it).

  PermissionResult* = object
    ## Answer of a `PermissionRequestHandler`.
    kind*: PermissionResultKind
    feedback*: string
      ## Optional rejection feedback, sent only with `prkReject` when not empty.
    decisionContext*: JsonNode
      ## Optional opaque decision context, sent as `decisionContext` when not nil.

  ExtensionSources* = object
    ## Extension discovery sources (`extensionSources`); only the sources that are
    ## set are sent. `plugins: some(false)` excludes plugin extension processes.
    user*: Option[bool]
    project*: Option[bool]
    plugins*: Option[bool]

  McpDeferTools* = enum
    ## Whether an MCP server's tools may be deferred behind tool search (`deferTools`).
    mdtDefault = ""
      ## Not sent: the runtime default.
    mdtAuto = "auto"
      ## Let the runtime defer the server's tools behind tool search.
    mdtNever = "never"
      ## Keep the server's tools in the model's initial tool list, even when tool
      ## search is enabled.

  McpServerOptions* = object
    ## Options merged into one `mcpServersJson` entry (local or remote) by name.
    deferTools*: McpDeferTools

  HostPolicyDecision* = enum
    hpdApprove = "approve"
      ## Host policy approves the request; it proceeds without prompting.
    hpdDefer = "defer"
      ## Hand the request to the normal Assisted Permissions flow.

  HostPolicyPreCheckRequest* = object
    ## One non-prompting host policy decision requested by the runtime
    ## (`hostPolicy.preCheck`). Experimental.
    sessionId*: string
    requestId*: string
    permissionRequest*: JsonNode
      ## Same shape as `permission.requested` `permissionRequest`.
    promptRequest*: JsonNode
    agentMode*: string
    policyRevision*: int64

  HostPolicyPreCheckResult* = object
    decision*: HostPolicyDecision
    policyRevision*: int64
      ## The policy revision used for the decision.

  HostPolicyPreCheckHandler* = proc(req: HostPolicyPreCheckRequest): HostPolicyPreCheckResult {.closure.}
    ## Must decide without prompting and without side effects. Raise to fail the request.

  HostPolicyPreCheckOptions* = object
    ## Non-prompting host policy pre-check (experimental), never sent in the create
    ## or resume payload. After the session opens, the SDK calls
    ## `session.permissions.getCapabilities` and, only when the runtime reports
    ## `hostPolicyPreCheck: true`, declares it with `session.permissions.configure`.
    policyRevision*: int64
      ## Host policy revision, 0 through 2^53 - 1.
    onRequest*: HostPolicyPreCheckHandler

  PermissionsCapabilities* = object
    ## Result of `session.permissions.getCapabilities`.
    assistedApproval*: bool
    bypassPermissions*: bool
    hostPolicyPreCheck*: Option[bool]

  ElicitationContext* = object
    ## An `elicitation.requested` event passed to `SessionConfig.onElicitationRequest`.
    sessionId*: string
    requestId*: string
    message*: string
    requestedSchema*: JsonNode
    mode*: string
      ## "form" or "url".
    elicitationSource*: string
    url*: string
    meta*: JsonNode
      ## Opaque `_meta`, nil when absent.

  ElicitationResult* = object
    ## Answer of an `ElicitationRequestHandler`.
    action*: string
      ## "accept", "decline", or "cancel".
    content*: JsonNode
      ## Form values for "accept"; nil to omit.
    meta*: JsonNode
      ## Optional `_meta`; nil to omit.

  ElicitationRequestHandler* = proc(ctx: ElicitationContext): ElicitationResult {.closure.}
    ## Raise to answer `cancel`.

  CommandContext* = object
    ## A `command.execute` event passed to a `CommandHandler`.
    sessionId*: string
    command*: string
    commandName*: string
    args*: string

  CommandHandler* = proc(ctx: CommandContext) {.closure.}
    ## Raise to report the command as failed.

  CommandDefinition* = object
    ## A slash command declared as `interaction.commands` with its handler.
    name*: string
      ## Command name without the leading slash.
    description*: string
    handler*: CommandHandler

proc parsePermissionsCapabilities*(node: JsonNode): PermissionsCapabilities =
  ## Decodes a `session.permissions.getCapabilities` result.
  result = PermissionsCapabilities(
    assistedApproval: node{"assistedApproval"}.getBool(),
    bypassPermissions: node{"bypassPermissions"}.getBool(),
  )
  let preCheck = node{"hostPolicyPreCheck"}
  if not preCheck.isNil and preCheck.kind == JBool:
    result.hostPolicyPreCheck = some(preCheck.getBool())

proc toWireJson*(sources: ExtensionSources): JsonNode =
  ## The `extensionSources` object with only the sources that are set.
  result = newJObject()
  if sources.user.isSome: result["user"] = %sources.user.get()
  if sources.project.isSome: result["project"] = %sources.project.get()
  if sources.plugins.isSome: result["plugins"] = %sources.plugins.get()

# ---------------------------------------------------------------------------
# Permission and UI handler types
# ---------------------------------------------------------------------------

type
  PermissionRequest* = object
    id*: string
    toolName*: string
    description*: string
    ## Opaque decision context echoed back on the permission reply (`decisionContext`).
    decisionContextJson*: string
    kind*: string
      ## `permissionRequest.kind`, for example "custom-tool", "read", "write",
      ## "shell", "url", or "mcp".
    requestId*: string
      ## The runtime's pending permission request ID.
    sessionId*: string
    toolCallId*: string
    data*: JsonNode
      ## The full `permissionRequest` object with the kind-specific fields.

  PermissionDecision* = enum
    pdAllow = "allow"
    pdDeny = "deny"

  PermissionHandler* = proc(req: PermissionRequest): PermissionDecision {.closure.}
    ## Client-wide permission handler. `pdAllow` is answered as `approve-once` and
    ## `pdDeny` as `reject`. Prefer `SessionConfig.onPermissionRequest`.

  PermissionRequestHandler* = proc(req: PermissionRequest): PermissionResult {.closure.}
    ## Answers the session's `permission.requested` events with SDK protocol 4
    ## decisions (`SessionConfig.onPermissionRequest`). Raise to answer
    ## `user-not-available`.

  UserInputHandler* = proc(req: UserInputRequest): string {.closure.}
    ## Client-wide user input handler answered with a plain string. Prefer
    ## `SessionConfig.onUserInputRequest`, which can also answer with images.

  ElicitationRequest* = object
    id*: string
    message*: string
    options*: seq[string]
    requestId*: string
      ## Runtime id of the pending elicitation, when the runtime sends it.
    meta*: JsonNode
      ## Opaque negotiated-extension metadata (`_meta`), forwarded unchanged;
      ## nil when absent.

  ElicitationHandler* = proc(req: ElicitationRequest): string {.closure.}

# ---------------------------------------------------------------------------
# Client configuration
# ---------------------------------------------------------------------------

type
  ClientConfig* = object
    cliPath*: string
    cliUrl*: string
    extraArgs*: seq[string]
    sessionIdleTimeoutSeconds*: int
    sessionFs*: SessionFsConfig
    copilotHome*: string
    tcpConnectionToken*: string
    requestHandler*: CopilotRequestHandler
    bearerTokenProvider*: BearerTokenProvider
    builtinPluginDirectories*: seq[string]
    inProcess*: bool
    mode*: ClientMode
      ## `cmCodingAgent` (default) or `cmEmpty`. See `ClientMode`.
    clientInfo*: ClientInfo
      ## Integrating application identity sent on the `connect` handshake.
    network*: NetworkOptions
      ## Proxy and proxy-authentication callbacks (`network.setProvider`).

  SessionFsConfig* = object
    initialCwd*: string
    sessionStatePath*: string
    conventions*: string

# ---------------------------------------------------------------------------
# Session configuration
# ---------------------------------------------------------------------------

type
  SessionConfig* = object
    systemPrompt*: string
    githubToken*: string
    sessionIdleTimeoutSeconds*: int
    skillDirectories*: seq[string]
    disabledSkills*: seq[string]
    excludedTools*: seq[string]
    enableConfigDiscovery*: bool
    modelCapabilitiesJson*: string
    mcpServersJson*: string
    commandsJson*: string
    responseFormat*: string
    imageSize*: string
    imageQuality*: string
    imageStyle*: string
    includeSubAgentStreamingEvents*: bool
    authToken*: string
    instructionDirectories*: seq[string]
    enableCitations*: bool
    excludedBuiltinAgents*: seq[string]
    sessionLimits*: SessionLimitsConfig
    memory*: MemoryConfiguration
    otlpProtocol*: string
    enableWebSocketResponses*: bool
    expAssignmentsJson*: string
    onMcpAuthRequest*: McpAuthHandler
    mcpAuthHandler*: bool
    # --- 2026-08 upstream-sync session options (parity with @github/copilot-sdk) ---
    rewindEnabled*: bool
    additionalDirectories*: seq[string]
    disabledMcpServers*: seq[string]
    githubMcpToolConfigJson*: string
    canvasProvider*: string
    customAgentsLocalOnly*: bool
    reasoningEffort*: string
    toolSearchJson*: string
    experimentalMode*: bool
    contentExclusion*: bool
    argsSchemaJson*: string
    # --- v3.0.0 / SDK protocol 4 session options ---
    model*: string
      ## Model id, or "provider/id" for a model registered through `models`.
    tools*: seq[Tool]
      ## Tools declared for this session (`tools.definitions`).
    availableTools*: Option[seq[string]]
      ## Tool allowlist. Required on every session when the client mode is `cmEmpty`.
    askUserVariant*: string
      ## `AskUserVariantLegacy` or `AskUserVariantElicitation`.
    gitHubTokenProvider*: GitHubTokenProvider
      ## Supplies GitHub tokens on demand (`gitHubToken.getToken`).
      ## Mutually exclusive with `githubToken`.
    sandbox*: Option[SandboxConfig]
    featureFlags*: Table[string, bool]
      ## Runtime feature flag overrides (`experiments.flags`).
    allowedModels*: seq[string]
      ## Model allowlist (`policy.allowedModels`).
    authClientIdMetadataUrl*: string
      ## OAuth client metadata document URL for MCP servers.
    modelCapabilities*: Option[ModelCapabilitiesOverride]
    agentDirectories*: seq[string]
    hookDirectories*: seq[string]
    trustWorkingDirectory*: string
      ## Trust the working directory: `TrustWorkingDirectorySession` or
      ## `TrustWorkingDirectoryUser` (create only; empty leaves trust unchanged).
    imageGeneration*: Option[ImageGenerationConfig]
    autopilot*: Option[AutopilotConfig]
    hooks*: Table[string, HookHandler]
      ## Hook handlers keyed by hook type, for example `HookSubagentStart`.
    provider*: Option[ProviderConfig]
      ## Legacy single BYOK provider.
    providers*: seq[NamedProviderConfig]
    models*: seq[ProviderModelConfig]
    defaultProvider*: string
    capi*: Option[CapiConfig]
    onShellAuthenticationRequest*: ShellAuthenticationHandler
    onStoreMemory*: StoreMemoryHandler
    onUserInputRequest*: UserInputRequestHandler
      ## Answers the agent's ask_user questions, including image answers
      ## (`userInput.request`; sends `interaction.requestUserInput`).
    # --- v3.2.0 session options (protocol 4 conformance, parity with @github/copilot-sdk) ---
    onPermissionRequest*: PermissionRequestHandler
      ## Answers `permission.requested` events; sends `permissions.request: true`.
      ## Without a permission handler (this or `CopilotClient.permissionHandler`)
      ## the runtime denies custom tools.
    onElicitationRequest*: ElicitationRequestHandler
      ## Answers `elicitation.requested` events; sends `interaction.requestElicitation`.
    commands*: seq[CommandDefinition]
      ## Slash commands with handlers, declared as `interaction.commands`.
    extensionSources*: Option[ExtensionSources]
      ## Extension discovery sources (`extensionSources`).
    extensionPaths*: Option[seq[string]]
      ## Standalone extension modules trusted by the host (`extensionPaths`); sent
      ## whenever set, including an empty list.
    mcpServerOptions*: Table[string, McpServerOptions]
      ## Per-server MCP options (for example `deferTools`) merged into the
      ## `mcpServersJson` entry with the same name.
    hostPolicyPreCheck*: Option[HostPolicyPreCheckOptions]
      ## Non-prompting host policy pre-check (experimental).
    workingDirectory*: string
      ## Working directory of the session (`workingDirectory`); empty uses the
      ## CLI's working directory.

  ResumeSessionConfig* = object
    sessionId*: string
    systemPrompt*: string
    githubToken*: string
    instructionDirectories*: seq[string]
    options*: SessionConfig
      ## Session options re-supplied on resume (tools, handlers, providers, ...).
      ## Create-only options such as `trustWorkingDirectory` are not sent.
    disableResume*: bool
      ## Suppress the resume event (`suppressResumeEvent` on the wire).
    allowTranscriptRecovery*: bool
      ## Allow recovering the session from its transcript when its state is unavailable.
    clearDefaultProvider*: bool
      ## Send an explicit null default provider to clear the resident one.

# ---------------------------------------------------------------------------
# Message types
# ---------------------------------------------------------------------------

type
  MessageRole* = enum
    mrUser = "user"
    mrAssistant = "assistant"
    mrSystem = "system"

  Message* = object
    role*: MessageRole
    content*: string
    turnId*: string

  MessageOptions* = object
    message*: string
    streaming*: bool
    agentMode*: string
    displayPrompt*: string
    requestHeaders*: Table[string, string]
    source*: string
      ## Message provenance sent as `source`: "user", "system", or "agent-<id>".
      ## See `MessageSourceUser`, `MessageSourceSystem`, and `agentMessageSource`.
    clientTurnId*: string
      ## Opaque caller-chosen turn identifier sent as `clientTurnId`.
    responseSchemaJson*: string
      ## JSON Schema (as a JSON string) for structured output. Sent as
      ## `responseFormat: {type: "json_schema", jsonSchema: {...}}`.

const
  MessageSourceUser* = "user"
  MessageSourceSystem* = "system"

proc agentMessageSource*(agentId: string): string =
  ## Message source for a message authored by the agent with the given id.
  "agent-" & agentId

# ---------------------------------------------------------------------------
# Session events
# ---------------------------------------------------------------------------

type
  SessionEventKind* = enum
    ## Known session event types. Events of other types arrive as `sekUnknown`;
    ## `SessionEvent.eventType` always holds the type string.
    sekAssistantMessage = "assistant.message"
    sekAssistantMessageDelta = "assistant.message_delta"
    sekAssistantReasoning = "assistant.reasoning"
    sekAssistantReasoningDelta = "assistant.reasoning_delta"
    sekSessionIdle = "session.idle"
    sekToolCall = "external_tool.requested"
      ## A custom tool call for this client (answered by the SDK).
    sekToolResult = "tool.execution_complete"
      ## A tool call finished.
    sekPermissionRequest = "permission.requested"
      ## A permission prompt (answered by the SDK when a handler is set).
    sekUserInputRequest = "user_input.requested"
      ## An ask_user question (answered through `userInput.request`).
    sekHooksInvoke = "hooks.invoke"
    sekElicitationRequest = "elicitation.requested"
      ## An elicitation request (answered by the SDK when a handler is set).
    sekSessionCompactionStart = "session.compaction_start"
    sekSessionCompactionComplete = "session.compaction_complete"
    sekToolShellOutput = "tool.shell_output"
    sekUnknown = "unknown"

  SessionEvent* = object
    kind*: SessionEventKind
    data*: JsonNode
    id*: string
    timestamp*: string
      ## When this copy of the event was recorded.
    parentId*: string
    agentId*: string
    ephemeral*: bool
    eventType*: string
      ## The event type string (`type`), also for `sekUnknown` events, for example
      ## "tool.execution_progress".
    occurredAt*: string
      ## When the event originally happened (`occurredAt`, ISO 8601), set on copies
      ## recorded later such as a sub-agent's event forwarded to its parent; empty
      ## when the runtime does not send it.

  SendResult* = object
    message*: string
    turnId*: string
    rawEvents*: seq[SessionEvent]

  ShellOutputData* = object
    ## Payload of a `tool.shell_output` event: one chunk of live shell output.
    toolCallId*: string
    text*: string
    sequence*: int
    stream*: string
      ## "stdout", "stderr", or empty when the runtime omits it.

proc parseShellOutputData*(data: JsonNode): ShellOutputData =
  ## Decode the data of a `tool.shell_output` event.
  if data.isNil or data.kind != JObject:
    return ShellOutputData()
  ShellOutputData(
    toolCallId: data{"toolCallId"}.getStr(),
    text: data{"text"}.getStr(),
    sequence: data{"sequence"}.getInt(),
    stream: data{"stream"}.getStr(),
  )

type
  ToolExecutionProgressData* = object
    ## Payload of a `tool.execution_progress` event: one progress report of a tool.
    toolCallId*: string
    progressMessage*: string
      ## The reported message, verbatim.

proc parseToolExecutionProgressData*(data: JsonNode): ToolExecutionProgressData =
  ## Decode the data of a `tool.execution_progress` event.
  if data.isNil or data.kind != JObject:
    return ToolExecutionProgressData()
  ToolExecutionProgressData(
    toolCallId: data{"toolCallId"}.getStr(),
    progressMessage: data{"progressMessage"}.getStr(),
  )

# ---------------------------------------------------------------------------
# Connection state
# ---------------------------------------------------------------------------

type
  ConnectionState* = enum
    csDisconnected = "disconnected"
    csConnecting = "connecting"
    csConnected = "connected"
    csError = "error"

# ---------------------------------------------------------------------------
# Helper constructors
# ---------------------------------------------------------------------------

proc newClientConfig*(cliPath = ""; cliUrl = "";
                      extraArgs: seq[string] = @[];
                      sessionIdleTimeoutSeconds = 0;
                      sessionFs = SessionFsConfig();
                      copilotHome = "";
                      tcpConnectionToken = "";
                      mode = cmCodingAgent;
                      clientInfo = ClientInfo();
                      network = NetworkOptions()): ClientConfig =
  ClientConfig(cliPath: cliPath, cliUrl: cliUrl, extraArgs: extraArgs,
               sessionIdleTimeoutSeconds: sessionIdleTimeoutSeconds,
               sessionFs: sessionFs, copilotHome: copilotHome,
               tcpConnectionToken: tcpConnectionToken, mode: mode,
               clientInfo: clientInfo, network: network)

proc newSessionConfig*(systemPrompt = ""; githubToken = "";
                       sessionIdleTimeoutSeconds = 0;
                       skillDirectories: seq[string] = @[];
                       disabledSkills: seq[string] = @[];
                       excludedTools: seq[string] = @[];
                       enableConfigDiscovery = false;
                       modelCapabilitiesJson = "";
                       mcpServersJson = "";
                       commandsJson = "";
                       responseFormat = "";
                       imageSize = "";
                       imageQuality = "";
                       imageStyle = "";
                       includeSubAgentStreamingEvents = false;
                       authToken = "";
                       instructionDirectories: seq[string] = @[];
                       enableCitations = false;
                       excludedBuiltinAgents: seq[string] = @[];
                       sessionLimits = SessionLimitsConfig();
                       memory = MemoryConfiguration();
                       otlpProtocol = "";
                       enableWebSocketResponses = false;
                       expAssignmentsJson = "";
                       onMcpAuthRequest: McpAuthHandler = nil;
                       mcpAuthHandler = false;
                       rewindEnabled = false;
                       additionalDirectories: seq[string] = @[];
                       disabledMcpServers: seq[string] = @[];
                       githubMcpToolConfigJson = "";
                       canvasProvider = "";
                       customAgentsLocalOnly = false;
                       reasoningEffort = "";
                       toolSearchJson = "";
                       experimentalMode = false;
                       contentExclusion = false;
                       argsSchemaJson = "";
                       model = "";
                       tools: seq[Tool] = @[];
                       availableTools = none(seq[string]);
                       askUserVariant = "";
                       gitHubTokenProvider: GitHubTokenProvider = nil;
                       sandbox = none(SandboxConfig);
                       featureFlags = initTable[string, bool]();
                       allowedModels: seq[string] = @[];
                       authClientIdMetadataUrl = "";
                       modelCapabilities = none(ModelCapabilitiesOverride);
                       agentDirectories: seq[string] = @[];
                       hookDirectories: seq[string] = @[];
                       trustWorkingDirectory = "";
                       imageGeneration = none(ImageGenerationConfig);
                       autopilot = none(AutopilotConfig);
                       hooks = initTable[string, HookHandler]();
                       provider = none(ProviderConfig);
                       providers: seq[NamedProviderConfig] = @[];
                       models: seq[ProviderModelConfig] = @[];
                       defaultProvider = "";
                       capi = none(CapiConfig);
                       onShellAuthenticationRequest: ShellAuthenticationHandler = nil;
                       onStoreMemory: StoreMemoryHandler = nil;
                       onUserInputRequest: UserInputRequestHandler = nil;
                       onPermissionRequest: PermissionRequestHandler = nil;
                       onElicitationRequest: ElicitationRequestHandler = nil;
                       commands: seq[CommandDefinition] = @[];
                       extensionSources = none(ExtensionSources);
                       extensionPaths = none(seq[string]);
                       mcpServerOptions = initTable[string, McpServerOptions]();
                       hostPolicyPreCheck = none(HostPolicyPreCheckOptions);
                       workingDirectory = ""): SessionConfig =
  SessionConfig(
    systemPrompt: systemPrompt,
    githubToken: githubToken,
    sessionIdleTimeoutSeconds: sessionIdleTimeoutSeconds,
    skillDirectories: skillDirectories,
    disabledSkills: disabledSkills,
    excludedTools: excludedTools,
    enableConfigDiscovery: enableConfigDiscovery,
    modelCapabilitiesJson: modelCapabilitiesJson,
    mcpServersJson: mcpServersJson,
    commandsJson: commandsJson,
    responseFormat: responseFormat,
    imageSize: imageSize,
    imageQuality: imageQuality,
    imageStyle: imageStyle,
    includeSubAgentStreamingEvents: includeSubAgentStreamingEvents,
    authToken: authToken,
    instructionDirectories: instructionDirectories,
    enableCitations: enableCitations,
    excludedBuiltinAgents: excludedBuiltinAgents,
    sessionLimits: sessionLimits,
    memory: memory,
    otlpProtocol: otlpProtocol,
    enableWebSocketResponses: enableWebSocketResponses,
    expAssignmentsJson: expAssignmentsJson,
    onMcpAuthRequest: onMcpAuthRequest,
    mcpAuthHandler: mcpAuthHandler,
    rewindEnabled: rewindEnabled,
    additionalDirectories: additionalDirectories,
    disabledMcpServers: disabledMcpServers,
    githubMcpToolConfigJson: githubMcpToolConfigJson,
    canvasProvider: canvasProvider,
    customAgentsLocalOnly: customAgentsLocalOnly,
    reasoningEffort: reasoningEffort,
    toolSearchJson: toolSearchJson,
    experimentalMode: experimentalMode,
    contentExclusion: contentExclusion,
    argsSchemaJson: argsSchemaJson,
    model: model,
    tools: tools,
    availableTools: availableTools,
    askUserVariant: askUserVariant,
    gitHubTokenProvider: gitHubTokenProvider,
    sandbox: sandbox,
    featureFlags: featureFlags,
    allowedModels: allowedModels,
    authClientIdMetadataUrl: authClientIdMetadataUrl,
    modelCapabilities: modelCapabilities,
    agentDirectories: agentDirectories,
    hookDirectories: hookDirectories,
    trustWorkingDirectory: trustWorkingDirectory,
    imageGeneration: imageGeneration,
    autopilot: autopilot,
    hooks: hooks,
    provider: provider,
    providers: providers,
    models: models,
    defaultProvider: defaultProvider,
    capi: capi,
    onShellAuthenticationRequest: onShellAuthenticationRequest,
    onStoreMemory: onStoreMemory,
    onUserInputRequest: onUserInputRequest,
    onPermissionRequest: onPermissionRequest,
    onElicitationRequest: onElicitationRequest,
    commands: commands,
    extensionSources: extensionSources,
    extensionPaths: extensionPaths,
    mcpServerOptions: mcpServerOptions,
    hostPolicyPreCheck: hostPolicyPreCheck,
    workingDirectory: workingDirectory,
  )

proc newResumeSessionConfig*(sessionId: string; systemPrompt = "";
                             githubToken = "";
                             instructionDirectories: seq[string] = @[];
                             options = SessionConfig();
                             disableResume = false;
                             allowTranscriptRecovery = false;
                             clearDefaultProvider = false): ResumeSessionConfig =
  ResumeSessionConfig(
    sessionId: sessionId,
    systemPrompt: systemPrompt,
    githubToken: githubToken,
    instructionDirectories: instructionDirectories,
    options: options,
    disableResume: disableResume,
    allowTranscriptRecovery: allowTranscriptRecovery,
    clearDefaultProvider: clearDefaultProvider,
  )

proc newMessageOptions*(message: string; streaming = false;
                        agentMode = ""; displayPrompt = "";
                        requestHeaders = initTable[string, string]();
                        source = ""; clientTurnId = "";
                        responseSchemaJson = ""): MessageOptions =
  MessageOptions(
    message: message,
    streaming: streaming,
    agentMode: agentMode,
    displayPrompt: displayPrompt,
    requestHeaders: requestHeaders,
    source: source,
    clientTurnId: clientTurnId,
    responseSchemaJson: responseSchemaJson,
  )
