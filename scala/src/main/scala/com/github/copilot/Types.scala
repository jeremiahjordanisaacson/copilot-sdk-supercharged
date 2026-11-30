// Copyright (c) Microsoft Corporation. All rights reserved.

package com.github.copilot

import io.circe.*
import io.circe.generic.semiauto.*
import io.circe.syntax.*
import scala.concurrent.Future

// ============================================================================
// Connection State
// ============================================================================

/** Connection state of the client. */
enum ConnectionState:
  case Disconnected, Connecting, Connected, Error

// ============================================================================
// Tool Types
// ============================================================================

/** Result type for tool invocations. */
enum ToolResultType(val value: String):
  case Success  extends ToolResultType("success")
  case Failure  extends ToolResultType("failure")
  case Rejected extends ToolResultType("rejected")
  case Denied   extends ToolResultType("denied")

object ToolResultType:
  given Encoder[ToolResultType] = Encoder.encodeString.contramap(_.value)
  given Decoder[ToolResultType] = Decoder.decodeString.emap:
    case "success"  => Right(ToolResultType.Success)
    case "failure"  => Right(ToolResultType.Failure)
    case "rejected" => Right(ToolResultType.Rejected)
    case "denied"   => Right(ToolResultType.Denied)
    case other      => Left(s"Unknown ToolResultType: $other")

/** Binary result payload from a tool invocation. */
case class ToolBinaryResult(
  data: String,
  mimeType: String,
  `type`: String,
  description: Option[String] = None
)

object ToolBinaryResult:
  given Encoder[ToolBinaryResult] = deriveEncoder
  given Decoder[ToolBinaryResult] = deriveDecoder

/** Structured result object returned by a tool handler. */
case class ToolResultObject(
  textResultForLlm: String,
  resultType: ToolResultType,
  binaryResultsForLlm: Option[List[ToolBinaryResult]] = None,
  error: Option[String] = None,
  sessionLog: Option[String] = None,
  toolTelemetry: Option[Map[String, Json]] = None
)

object ToolResultObject:
  given Encoder[ToolResultObject] = deriveEncoder
  given Decoder[ToolResultObject] = deriveDecoder

/**
 * Tool invocation context passed to tool handlers.
 *
 * @param requestId   ID of the runtime's pending external tool request (`external_tool.requested`)
 * @param agentId     ID of the sub-agent whose turn requested this call, when a sub-agent made it
 * @param traceparent W3C `traceparent` of the runtime's tool call span, when sent
 * @param tracestate  W3C `tracestate` of the runtime's tool call span, when sent
 */
case class ToolInvocation(
  sessionId: String,
  toolCallId: String,
  toolName: String,
  arguments: Json,
  requestId: Option[String] = None,
  agentId: Option[String] = None,
  traceparent: Option[String] = None,
  tracestate: Option[String] = None
):
  @volatile private[copilot] var progressReporter: Option[String => Future[Unit]] = None

  /**
   * Reports progress for this tool call (experimental). The runtime turns each report into a
   * `tool.execution_progress` session event whose `progressMessage` is `message` verbatim.
   *
   * Best-effort: the returned Future always succeeds, also when the runtime lacks
   * `session.tools.reportProgress`. Calls after the handler's Future completed, after the session or
   * client disconnected, and on a `copy` of this invocation do nothing.
   */
  def reportProgress(message: String): Future[Unit] =
    progressReporter.fold(Future.unit)(report => report(message))

object ToolInvocation:
  given Encoder[ToolInvocation] = deriveEncoder
  given Decoder[ToolInvocation] = deriveDecoder

/**
 * Tool handler function type.
 * Receives the parsed arguments as Json and the invocation context.
 * Returns a Future of either a ToolResultObject or any value (which will be wrapped).
 */
type ToolHandler = (Json, ToolInvocation) => Future[ToolResultObject]

/**
 * A tool definition exposed to the Copilot CLI.
 *
 * @param name        Unique name of the tool
 * @param description Human-readable description
 * @param parameters  JSON Schema describing the tool's parameters
 * @param handler     Function invoked when the CLI calls this tool
 */
case class Tool(
  name: String,
  description: Option[String] = None,
  parameters: Option[JsonObject] = None,
  handler: ToolHandler,

  /** Tool deferral policy: "auto" (default) or "never". See [[ToolDefer]]. */
  defer: Option[String] = None,

  /** Declares that repeating a call with the same arguments has no additional effect, so the runtime may retry it. */
  idempotent: Option[Boolean] = None
)

// ============================================================================
// Session Configuration
// ============================================================================

/** Known system prompt section identifiers for the "customize" mode. */
object SystemPromptSection:
  val Identity            = "identity"
  val Tone                = "tone"
  val ToolEfficiency      = "tool_efficiency"
  val EnvironmentContext  = "environment_context"
  val CodeChangeRules     = "code_change_rules"
  val Guidelines          = "guidelines"
  val Safety              = "safety"
  val ToolInstructions    = "tool_instructions"
  val CustomInstructions  = "custom_instructions"
  val LastInstructions    = "last_instructions"

/** Override action for a system prompt section. */
object SectionOverrideAction:
  val Replace = "replace"
  val Remove  = "remove"
  val Append  = "append"
  val Prepend = "prepend"

/** Override operation for a single system prompt section. */
case class SectionOverride(
  action: String,
  content: Option[String] = None
)

object SectionOverride:
  given Encoder[SectionOverride] = deriveEncoder
  given Decoder[SectionOverride] = deriveDecoder

/** System message configuration -- append mode (default). */
case class SystemMessageAppendConfig(
  mode: Option[String] = Some("append"),
  content: Option[String] = None
)

object SystemMessageAppendConfig:
  given Encoder[SystemMessageAppendConfig] = deriveEncoder
  given Decoder[SystemMessageAppendConfig] = deriveDecoder

/** System message configuration -- replace mode. */
case class SystemMessageReplaceConfig(
  mode: String = "replace",
  content: String
)

object SystemMessageReplaceConfig:
  given Encoder[SystemMessageReplaceConfig] = deriveEncoder
  given Decoder[SystemMessageReplaceConfig] = deriveDecoder

/** Unified system message config sent over the wire. */
case class SystemMessageConfig(
  mode: Option[String] = None,
  content: Option[String] = None,
  sections: Option[Map[String, SectionOverride]] = None
)

object SystemMessageConfig:
  given Encoder[SystemMessageConfig] = deriveEncoder
  given Decoder[SystemMessageConfig] = deriveDecoder

  def append(content: String): SystemMessageConfig =
    SystemMessageConfig(mode = Some("append"), content = Some(content))

  def replace(content: String): SystemMessageConfig =
    SystemMessageConfig(mode = Some("replace"), content = Some(content))

  def customize(sections: Map[String, SectionOverride], content: Option[String] = None): SystemMessageConfig =
    SystemMessageConfig(mode = Some("customize"), content = content, sections = Some(sections))

// ============================================================================
// Provider Configuration
// ============================================================================

/** Azure-specific provider options. */
case class AzureProviderOptions(
  apiVersion: Option[String] = None
)

object AzureProviderOptions:
  given Encoder[AzureProviderOptions] = deriveEncoder
  given Decoder[AzureProviderOptions] = deriveDecoder

/** Custom model provider configuration (BYOK). */
case class ProviderConfig(
  baseUrl: String,
  `type`: Option[String] = None,
  wireApi: Option[String] = None,
  apiKey: Option[String] = None,
  bearerToken: Option[String] = None,
  azure: Option[AzureProviderOptions] = None,

  /** Product serving the model, reported as `model_provider` (see [[ModelProvider]]). */
  modelProvider: Option[String] = None,

  /** Command run before each provider request; its stdout is used as the API key. */
  apiKeyCommand: Option[String] = None
)

object ProviderConfig:
  // The optional v2.6.0 fields are omitted when unset so existing provider payloads are unchanged.
  given Encoder[ProviderConfig] = deriveEncoder[ProviderConfig].mapJsonObject(
    _.filter { case (key, value) => !(value.isNull && (key == "modelProvider" || key == "apiKeyCommand")) }
  )
  given Decoder[ProviderConfig] = deriveDecoder

// ============================================================================
// MCP Server Configuration
// ============================================================================

/** MCP server configuration, sent as a JSON object. */
type MCPServerConfig = JsonObject

/**
 * Helpers to build MCP server configs. `deferTools` ("auto" or "never", see [[ToolDefer]]) controls
 * tool deferral: "never" keeps the server's tools in the model's initial tool list even when tool
 * search is enabled; "auto" lets the runtime defer them behind tool search; None uses the runtime
 * default. It is sent as `deferTools` only when set.
 */
object MCPServerConfig:
  def local(
    command: String,
    args: List[String],
    tools: List[String] = List("*"),
    `type`: Option[String] = None,
    env: Option[Map[String, String]] = None,
    cwd: Option[String] = None,
    timeout: Option[Int] = None,
    deferTools: Option[String] = None
  ): JsonObject =
    JsonObject(
      "command" -> command.asJson,
      "args" -> args.asJson,
      "tools" -> tools.asJson,
      "type" -> `type`.getOrElse("local").asJson,
      "env" -> env.asJson,
      "cwd" -> cwd.asJson,
      "timeout" -> timeout.asJson,
      "deferTools" -> deferTools.asJson,
    ).filter { case (_, v) => !v.isNull }

  def remote(
    url: String,
    `type`: String = "http",
    tools: List[String] = List("*"),
    headers: Option[Map[String, String]] = None,
    timeout: Option[Int] = None,
    deferTools: Option[String] = None
  ): JsonObject =
    JsonObject(
      "url" -> url.asJson,
      "type" -> `type`.asJson,
      "tools" -> tools.asJson,
      "headers" -> headers.asJson,
      "timeout" -> timeout.asJson,
      "deferTools" -> deferTools.asJson,
    ).filter { case (_, v) => !v.isNull }

// ============================================================================
// Custom Agent Configuration
// ============================================================================

/** Configuration for a custom agent. */
case class CustomAgentConfig(
  name: String,
  prompt: String,
  displayName: Option[String] = None,
  description: Option[String] = None,
  tools: Option[List[String]] = None,
  mcpServers: Option[Map[String, JsonObject]] = None,
  infer: Option[Boolean] = None,

  /** List of skill names to preload into this agent's context. */
  skills: Option[List[String]] = None,

  /** JSON schema declaring a factory's arguments. */
  argsSchema: Option[Map[String, Json]] = None
)

object CustomAgentConfig:
  given Encoder[CustomAgentConfig] = deriveEncoder
  given Decoder[CustomAgentConfig] = deriveDecoder

// ============================================================================
// Infinite Session Configuration
// ============================================================================

/** Configuration for infinite sessions with automatic context compaction. */
case class InfiniteSessionConfig(
  enabled: Option[Boolean] = None,
  backgroundCompactionThreshold: Option[Double] = None,
  bufferExhaustionThreshold: Option[Double] = None
)

object InfiniteSessionConfig:
  given Encoder[InfiniteSessionConfig] = deriveEncoder
  given Decoder[InfiniteSessionConfig] = deriveDecoder

// ============================================================================
// Session Configuration
// ============================================================================

/** Valid reasoning effort levels. */
enum ReasoningEffort(val value: String):
  case Low    extends ReasoningEffort("low")
  case Medium extends ReasoningEffort("medium")
  case High   extends ReasoningEffort("high")
  case XHigh  extends ReasoningEffort("xhigh")

object ReasoningEffort:
  given Encoder[ReasoningEffort] = Encoder.encodeString.contramap(_.value)
  given Decoder[ReasoningEffort] = Decoder.decodeString.emap:
    case "low"    => Right(ReasoningEffort.Low)
    case "medium" => Right(ReasoningEffort.Medium)
    case "high"   => Right(ReasoningEffort.High)
    case "xhigh"  => Right(ReasoningEffort.XHigh)
    case other    => Left(s"Unknown ReasoningEffort: $other")

// ============================================================================
// Command & Elicitation Types
// ============================================================================

/** Context for a slash-command invocation. */
case class CommandContext(
  sessionId: String,
  command: String,
  commandName: String,
  args: String
)

/** Handler invoked when a registered slash-command is executed. */
type CommandHandler = CommandContext => Future[Unit]

/** Definition of a slash command registered with the session. */
case class CommandDefinition(
  name: String,
  description: Option[String] = None,
  handler: CommandHandler
)

/**
 * Context for an elicitation request from the server (`elicitation.requested`).
 *
 * @param requestId ID of the pending elicitation request, when the runtime sends one
 * @param meta      The request's opaque `_meta` object, when the runtime sends one
 */
case class ElicitationContext(
  sessionId: String,
  message: String,
  requestedSchema: Option[Map[String, Json]] = None,
  mode: Option[String] = None,
  elicitationSource: Option[String] = None,
  url: Option[String] = None,
  requestId: Option[String] = None,
  meta: Option[Json] = None
)

/**
 * Result returned from an elicitation handler. `action` is "accept" (with `content`), "decline" or
 * "cancel"; `meta` is sent back to the runtime as `_meta` when set.
 */
case class ElicitationResult(
  action: String,
  content: Option[Map[String, Json]] = None,
  meta: Option[Json] = None
)

object ElicitationResult:
  given Encoder[ElicitationResult] = deriveEncoder
  given Decoder[ElicitationResult] = deriveDecoder

/** Handler for elicitation requests. */
type ElicitationHandler = ElicitationContext => Future[ElicitationResult]

/** Configuration for creating a new session. */
/** Provider bearer-token request arguments (BYOK). */
case class ProviderTokenArgs(
  sessionId: String
)

object ProviderTokenArgs:
  given Encoder[ProviderTokenArgs] = deriveEncoder
  given Decoder[ProviderTokenArgs] = deriveDecoder

/** Supplies a bearer token for outbound model requests (bring-your-own-key). */
type BearerTokenProvider = ProviderTokenArgs => Future[String]

/** Handles an MCP OAuth authorization request, returning an access token. */
type McpAuthHandler = ProviderTokenArgs => Future[String]

/** Custom transport for outbound Copilot HTTP requests. */
trait CopilotRequestHandler:
  def sendRequest(request: Json): Future[Json]

/** Per-session resource limits. */
case class SessionLimitsConfig(
  maxAiCredits: Option[Double] = None
)

object SessionLimitsConfig:
  given Encoder[SessionLimitsConfig] = deriveEncoder
  given Decoder[SessionLimitsConfig] = deriveDecoder

/** Long-term memory configuration for a session. */
case class MemoryConfiguration(
  enabled: Boolean = true,

  /**
   * Stores the memories the agent saves (sent to the runtime as `state.hasMemoryStore`).
   * Requires `enabled`. Never serialized.
   */
  storeMemory: Option[MemoryStoreHandler] = None
)

object MemoryConfiguration:
  given Encoder[MemoryConfiguration] = Encoder.instance(m => Json.obj("enabled" -> m.enabled.asJson))
  given Decoder[MemoryConfiguration] = Decoder.instance(c =>
    c.getOrElse[Boolean]("enabled")(true).map(enabled => MemoryConfiguration(enabled = enabled))
  )

case class SessionConfig(
  sessionId: Option[String] = None,
  model: Option[String] = None,
  reasoningEffort: Option[ReasoningEffort] = None,
  configDir: Option[String] = None,
  tools: List[Tool] = Nil,
  systemMessage: Option[SystemMessageConfig] = None,
  availableTools: Option[List[String]] = None,
  excludedTools: Option[List[String]] = None,
  provider: Option[ProviderConfig] = None,
  onPermissionRequest: Option[PermissionHandler] = None,
  onUserInputRequest: Option[UserInputHandler] = None,
  hooks: Option[SessionHooks] = None,
  workingDirectory: Option[String] = None,
  streaming: Option[Boolean] = None,

  /** Include sub-agent streaming events in the event stream. Default: true. */
  includeSubAgentStreamingEvents: Option[Boolean] = None,

  mcpServers: Option[Map[String, JsonObject]] = None,
  customAgents: Option[List[CustomAgentConfig]] = None,
  skillDirectories: Option[List[String]] = None,
  disabledSkills: Option[List[String]] = None,
  infiniteSessions: Option[InfiniteSessionConfig] = None,

  /** Per-property overrides for model capabilities, deep-merged over runtime defaults. */
  modelCapabilities: Option[Map[String, Json]] = None,

  /** When true, auto-discovers MCP server configs from working directory. Default: false. */
  enableConfigDiscovery: Option[Boolean] = None,

  /** GitHub token for authentication. When set on session config, overrides the client-level token for this session only. */
  gitHubToken: Option[String] = None,

  /** Slash commands registered for this session. */
  commands: Option[List[CommandDefinition]] = None,

  /** Handler for elicitation requests from the server. */
  onElicitationRequest: Option[ElicitationHandler] = None,

  /** Handler for exit plan mode requests from the server. */
  onExitPlanMode: Option[ExitPlanModeHandler] = None,

  /** Additional HTTP headers sent with each model request. */
  requestHeaders: Option[Map[String, String]] = None,
  /** Response format for image generation ("text", "image", "json_object"). */
  responseFormat: Option[String] = None,
  /**
   * Not sent: the runtime has no per-session idle timeout. Use
   * `CopilotClientOptions.sessionIdleTimeoutSeconds`, which applies to every session of the CLI.
   */
  idleTimeout: Option[Int] = None,
  /** Custom instruction directory paths. */
  instructionDirectories: Option[Seq[String]] = None,

  /** Enable inline source citations in assistant responses. */
  enableCitations: Option[Boolean] = None,

  /** Names of built-in agents to exclude from this session. */
  excludedBuiltinAgents: Option[List[String]] = None,

  /** Per-session resource limits (e.g. max AI credits). */
  sessionLimits: Option[SessionLimitsConfig] = None,

  /** Long-term memory configuration. */
  memory: Option[MemoryConfiguration] = None,

  /** OTLP export protocol for telemetry ("grpc" or "http/protobuf"). */
  otlpProtocol: Option[String] = None,

  /** Stream model responses over WebSocket transport. */
  enableWebSocketResponses: Option[Boolean] = None,

  /** Experiment assignment overrides. */
  expAssignments: Option[Map[String, Json]] = None,

  /** Handler invoked when an MCP server requires OAuth authorization. */
  onMcpAuthRequest: Option[McpAuthHandler] = None,

  /** Enable session rewind to restore earlier session points. */
  rewindEnabled: Option[Boolean] = None,

  /** Extra working directories available to the session. */
  additionalDirectories: Option[List[String]] = None,

  /** Names of configured MCP servers to disable for this session. */
  disabledMcpServers: Option[List[String]] = None,

  /** Configuration for the built-in GitHub MCP tools. */
  githubMcpToolConfig: Option[Map[String, Json]] = None,

  /** Identity of the canvas provider to register. */
  canvasProvider: Option[Map[String, Json]] = None,

  /** Only load workspace-local custom agents. */
  customAgentsLocalOnly: Option[Boolean] = None,

  /** Tool search configuration for large tool sets. */
  toolSearch: Option[Map[String, Json]] = None,

  /** Enable experimental runtime features. */
  experimentalMode: Option[Boolean] = None,

  /** Respect repository content-exclusion rules. */
  contentExclusion: Option[Boolean] = None,

  /** Auto-model routing preference (see [[AutoTier]]); sent under `capi`. Experimental. */
  autoTier: Option[String] = None,

  /** Model-facing shape of the built-in ask_user tool (see [[AskUserVariant]]). */
  askUserVariant: Option[String] = None,

  /** Acquires short-lived GitHub tokens on demand. Mutually exclusive with `gitHubToken`. */
  gitHubTokenProvider: Option[GitHubTokenProvider] = None,

  /** Sandbox configuration applied before MCP servers or session tools start. */
  sandboxConfig: Option[SandboxConfig] = None,

  /** Host-resolved feature-flag values; sent whenever provided, even if empty. */
  featureFlags: Option[Map[String, Boolean]] = None,

  /** Exact model IDs allowed by the host. */
  allowedModels: Option[List[String]] = None,

  /** OAuth Client ID Metadata Document URL identifying the host for MCP authorization. */
  authClientIdMetadataUrl: Option[String] = None,

  /** Session name applied at creation. */
  name: Option[String] = None,

  /** Explicit discovery-only custom-agent roots. */
  agentDirectories: Option[List[String]] = None,

  /** Explicit discovery-only file-hook roots. */
  hookDirectories: Option[List[String]] = None,

  /** Declares that a human drives this session's conversation. */
  interactiveUser: Option[Boolean] = None,

  /** Managed-setting paths this host handles externally or does not support. */
  excludedManagedSettings: Option[List[String]] = None,

  /** Enforce locked managed model controls for this session. */
  enforceManagedModelDefaults: Option[Boolean] = None,

  /** Grants trust to the working directory at creation (see [[WorkingDirectoryTrust]]). */
  trustWorkingDirectory: Option[String] = None,

  /** Invalidate the custom-instruction discovery cache before creating the session. */
  refreshCustomInstructions: Option[Boolean] = None,

  /** Session-level image generation opt-in. */
  imageGeneration: Option[ImageGenerationConfig] = None,

  /** Autopilot continuation policy. */
  autopilot: Option[AutopilotOptions] = None,

  /** Named BYOK provider connections (`inference.providers`). */
  providers: Option[List[NamedProviderConfig]] = None,

  /** BYOK model definitions served by `providers` (`inference.models`); select one as "provider/id". */
  models: Option[List[ProviderModelConfig]] = None,

  /** Connection that serves unqualified model names (`inference.defaultProvider`). */
  defaultProvider: Option[String] = None,

  /** Copilot API options (`github.capi`); its members win over `autoTier` and `enableWebSocketResponses`. */
  capi: Option[CapiConfig] = None,

  /** Answers secret, text, or confirmation prompts from programs run by shell tools. */
  onShellAuthenticationRequest: Option[ShellAuthenticationHandler] = None,

  /** Initial permission mode (see [[PermissionMode]]). */
  permissionMode: Option[String] = None,

  /**
   * Extension discovery sources (`extensionSources`); only the set members are sent, for example
   * `ExtensionSources(plugins = Some(false))` excludes plugin extension processes. Requires a
   * supporting runtime.
   */
  extensionSources: Option[ExtensionSources] = None,

  /**
   * Standalone `extension.mjs`/`extension.cjs`/`extension.js` modules trusted by the host
   * (`extensionPaths`); sent whenever set, including an empty list. Relative paths resolve against
   * the session working directory. Requires a supporting runtime.
   */
  extensionPaths: Option[List[String]] = None,

  /**
   * Non-prompting host policy callback consulted before Assisted Permissions (experimental). Never
   * sent in the create payload; see [[HostPolicyPreCheckOptions]].
   */
  hostPolicyPreCheck: Option[HostPolicyPreCheckOptions] = None,
)

/** Configuration for resuming an existing session. */
case class ResumeSessionConfig(
  model: Option[String] = None,
  reasoningEffort: Option[ReasoningEffort] = None,
  configDir: Option[String] = None,
  tools: List[Tool] = Nil,
  systemMessage: Option[SystemMessageConfig] = None,
  availableTools: Option[List[String]] = None,
  excludedTools: Option[List[String]] = None,
  provider: Option[ProviderConfig] = None,
  onPermissionRequest: Option[PermissionHandler] = None,
  onUserInputRequest: Option[UserInputHandler] = None,
  hooks: Option[SessionHooks] = None,
  workingDirectory: Option[String] = None,
  streaming: Option[Boolean] = None,

  /** Include sub-agent streaming events in the event stream. Default: true. */
  includeSubAgentStreamingEvents: Option[Boolean] = None,

  mcpServers: Option[Map[String, JsonObject]] = None,
  customAgents: Option[List[CustomAgentConfig]] = None,
  skillDirectories: Option[List[String]] = None,
  disabledSkills: Option[List[String]] = None,
  infiniteSessions: Option[InfiniteSessionConfig] = None,

  /** Per-property overrides for model capabilities, deep-merged over runtime defaults. */
  modelCapabilities: Option[Map[String, Json]] = None,

  /** When true, auto-discovers MCP server configs from working directory. Default: false. */
  enableConfigDiscovery: Option[Boolean] = None,

  /** GitHub token for authentication. When set on session config, overrides the client-level token for this session only. */
  gitHubToken: Option[String] = None,

  /** Slash commands registered for this session. */
  commands: Option[List[CommandDefinition]] = None,

  /** Handler for elicitation requests from the server. */
  onElicitationRequest: Option[ElicitationHandler] = None,

  /** Handler for exit plan mode requests from the server. */
  onExitPlanMode: Option[ExitPlanModeHandler] = None,

  disableResume: Option[Boolean] = None,
  /** Custom instruction directory paths. */
  instructionDirectories: Option[Seq[String]] = None,

  /** Stream model responses over WebSocket transport; sent under `capi`. */
  enableWebSocketResponses: Option[Boolean] = None,

  /** Auto-model routing preference (see [[AutoTier]]); sent under `capi`. Experimental. */
  autoTier: Option[String] = None,

  /** Model-facing shape of the built-in ask_user tool (see [[AskUserVariant]]). */
  askUserVariant: Option[String] = None,

  /** Acquires short-lived GitHub tokens on demand. Mutually exclusive with `gitHubToken`. */
  gitHubTokenProvider: Option[GitHubTokenProvider] = None,

  /** Sandbox configuration applied before MCP servers or session tools start. */
  sandboxConfig: Option[SandboxConfig] = None,

  /** Host-resolved feature-flag values; sent whenever provided, even if empty. */
  featureFlags: Option[Map[String, Boolean]] = None,

  /** Exact model IDs allowed by the host. */
  allowedModels: Option[List[String]] = None,

  /** OAuth Client ID Metadata Document URL identifying the host for MCP authorization. */
  authClientIdMetadataUrl: Option[String] = None,

  /** Explicit discovery-only custom-agent roots. */
  agentDirectories: Option[List[String]] = None,

  /** Explicit discovery-only file-hook roots. */
  hookDirectories: Option[List[String]] = None,

  /** Declares that a human drives this session's conversation. */
  interactiveUser: Option[Boolean] = None,

  /** Managed-setting paths this host handles externally or does not support. */
  excludedManagedSettings: Option[List[String]] = None,

  /** Enforce locked managed model controls for this session. */
  enforceManagedModelDefaults: Option[Boolean] = None,

  /** Allow the runtime to recover a damaged transcript during resume. */
  allowTranscriptRecovery: Option[Boolean] = None,

  /** Session-level image generation opt-in. */
  imageGeneration: Option[ImageGenerationConfig] = None,

  /** Autopilot continuation policy. */
  autopilot: Option[AutopilotOptions] = None,

  /** Skip emitting the `session.resume` event (same as `disableResume`). */
  suppressResumeEvent: Option[Boolean] = None,

  /** Continue tool calls and permission prompts that were pending when the session was suspended. */
  continuePendingWork: Option[Boolean] = None,

  /** Named BYOK provider connections (`inference.providers`); re-supply them on cold resume. */
  providers: Option[List[NamedProviderConfig]] = None,

  /** BYOK model definitions served by `providers` (`inference.models`). */
  models: Option[List[ProviderModelConfig]] = None,

  /** Connection that serves unqualified model names (`inference.defaultProvider`). */
  defaultProvider: Option[String] = None,

  /** When true, sends `inference.defaultProvider: null` to clear the session's default provider. */
  clearDefaultProvider: Boolean = false,

  /** Copilot API options (`github.capi`); its members win over `autoTier` and `enableWebSocketResponses`. */
  capi: Option[CapiConfig] = None,

  /** Long-term memory configuration, including the `storeMemory` callback. */
  memory: Option[MemoryConfiguration] = None,

  /** Answers secret, text, or confirmation prompts from programs run by shell tools. */
  onShellAuthenticationRequest: Option[ShellAuthenticationHandler] = None,

  /** Permission mode to apply (see [[PermissionMode]]). */
  permissionMode: Option[String] = None,

  /**
   * Extension discovery sources (`extensionSources`); only the set members are sent. Warm resumes
   * cannot change source overrides. Requires a supporting runtime.
   */
  extensionSources: Option[ExtensionSources] = None,

  /**
   * Standalone extension modules trusted by the host (`extensionPaths`); sent whenever set. An empty
   * list removes previously supplied entries. Requires a supporting runtime.
   */
  extensionPaths: Option[List[String]] = None,

  /**
   * Non-prompting host policy callback consulted before Assisted Permissions (experimental).
   * Re-supply it on every resume; see [[HostPolicyPreCheckOptions]].
   */
  hostPolicyPreCheck: Option[HostPolicyPreCheckOptions] = None,

  /** Handler invoked when an MCP server requires OAuth authorization; re-supply it on every resume. */
  onMcpAuthRequest: Option[McpAuthHandler] = None,
)

// ============================================================================
// Exit Plan Mode Types
// ============================================================================

/** Request payload for an exit plan mode request from the server. */
case class ExitPlanModeRequest(
  sessionId: String
)

object ExitPlanModeRequest:
  given Decoder[ExitPlanModeRequest] = deriveDecoder

/** Response for an exit plan mode request. */
case class ExitPlanModeResponse(
  approved: Boolean
)

object ExitPlanModeResponse:
  given Encoder[ExitPlanModeResponse] = deriveEncoder
  given Decoder[ExitPlanModeResponse] = deriveDecoder

/** Handler for exit plan mode requests. */
type ExitPlanModeHandler = ExitPlanModeRequest => Future[ExitPlanModeResponse]

// ============================================================================
// Trace Context Types
// ============================================================================

/** Trace context for distributed tracing. */
case class TraceContext(
  traceparent: Option[String] = None,
  tracestate: Option[String] = None
)

object TraceContext:
  given Encoder[TraceContext] = deriveEncoder
  given Decoder[TraceContext] = deriveDecoder

/** Provider that returns a trace context for outbound requests. */
type TraceContextProvider = () => Future[TraceContext]

// ============================================================================
// Session Events
// ============================================================================

/**
 * A session event from the Copilot CLI.
 * Events are represented as a typed wrapper around the raw JSON, giving access
 * to the event type discriminator and the full payload.
 *
 * `timestamp` is when this copy of the event was recorded. For copies recorded later, such as a
 * sub-agent's event forwarded to its parent, `occurredAt` (ISO 8601) is when the event originally
 * happened. `agentId` is set on events that come from a sub-agent.
 */
case class SessionEvent(
  `type`: String,
  id: String,
  parentId: Option[String],
  timestamp: String,
  ephemeral: Option[Boolean] = None,
  data: Json = Json.obj(),
  agentId: Option[String] = None,
  occurredAt: Option[String] = None
)

object SessionEvent:
  given Decoder[SessionEvent] = Decoder.instance { c =>
    for
      tpe        <- c.get[String]("type")
      id         <- c.get[String]("id")
      parentId   <- c.get[Option[String]]("parentId")
      timestamp  <- c.get[String]("timestamp")
      ephemeral  <- c.get[Option[Boolean]]("ephemeral")
      data       <- c.get[Json]("data")
      agentId    <- c.get[Option[String]]("agentId")
      occurredAt <- c.get[Option[String]]("occurredAt")
    yield SessionEvent(tpe, id, parentId, timestamp, ephemeral, data, agentId, occurredAt)
  }

  given Encoder[SessionEvent] = Encoder.instance { e =>
    Json.obj(
      "type" -> e.`type`.asJson,
      "id" -> e.id.asJson,
      "parentId" -> e.parentId.asJson,
      "timestamp" -> e.timestamp.asJson,
      "ephemeral" -> e.ephemeral.asJson,
      "data" -> e.data
    ).deepMerge(Json.obj(
      "agentId" -> e.agentId.asJson,
      "occurredAt" -> e.occurredAt.asJson
    ).dropNullValues)
  }

/** All known session event type strings. */
object SessionEventType:
  val Abort                       = "abort"
  val AssistantIntent             = "assistant.intent"
  val AssistantMessage            = "assistant.message"
  val AssistantMessageDelta       = "assistant.message_delta"
  val AssistantReasoning          = "assistant.reasoning"
  val AssistantReasoningDelta     = "assistant.reasoning_delta"
  val AssistantTurnEnd            = "assistant.turn_end"
  val AssistantTurnStart          = "assistant.turn_start"
  val AssistantUsage              = "assistant.usage"
  val HookEnd                     = "hook.end"
  val HookStart                   = "hook.start"
  val PendingMessagesModified     = "pending_messages.modified"
  val SessionCompactionComplete   = "session.compaction_complete"
  val SessionCompactionStart      = "session.compaction_start"
  val SessionError                = "session.error"
  val SessionHandoff              = "session.handoff"
  val SessionIdle                 = "session.idle"
  val SessionInfo                 = "session.info"
  val SessionModelChange          = "session.model_change"
  val SessionResume               = "session.resume"
  val SessionShutdown             = "session.shutdown"
  val SessionSnapshotRewind       = "session.snapshot_rewind"
  val SessionStart                = "session.start"
  val SessionTruncation           = "session.truncation"
  val SessionUsageInfo            = "session.usage_info"
  val SkillInvoked                = "skill.invoked"
  val SubagentCompleted           = "subagent.completed"
  val SubagentFailed              = "subagent.failed"
  val SubagentSelected            = "subagent.selected"
  val SubagentStarted             = "subagent.started"
  val SystemMessage               = "system.message"
  val ToolExecutionComplete       = "tool.execution_complete"
  val ToolExecutionPartialResult  = "tool.execution_partial_result"
  val ToolExecutionProgress       = "tool.execution_progress"
  val ToolExecutionStart          = "tool.execution_start"
  val ToolShellOutput             = "tool.shell_output"
  val ToolUserRequested           = "tool.user_requested"
  val UserMessage                 = "user.message"

// ============================================================================
// Permission Types
// ============================================================================

/**
 * Permission request from the server (`permission.requested`). `kind` is the request kind, for
 * example `custom-tool`, `read`, `write`, `shell`, `url` or `mcp`; `extra` holds the full request
 * object with its kind-specific fields (for example `toolName` for `custom-tool`).
 */
case class PermissionRequest(
  kind: String,
  toolCallId: Option[String] = None,
  extra: Json = Json.obj()
)

object PermissionRequest:
  given Decoder[PermissionRequest] = Decoder.instance { c =>
    for
      kind       <- c.get[String]("kind")
      toolCallId <- c.get[Option[String]]("toolCallId")
    yield PermissionRequest(kind, toolCallId, c.value)
  }

/**
 * Result of a permission request. Set `kind` to one of the protocol 4 decisions ([[ApproveOnce]],
 * [[ApproveForSession]], [[ApproveForLocation]], [[Reject]], [[UserNotAvailable]]) or [[NoResult]]
 * to leave the request unanswered. The legacy values [[Approved]] and the `denied-*` kinds are
 * still accepted: they are sent as `approve-once` and `reject`.
 *
 * @param rules        Legacy rule list; not sent under protocol 4
 * @param feedback     Optional feedback explaining a `reject` decision
 * @param approval     Approval to remember for `approve-for-session` (optional) or `approve-for-location` (required)
 * @param domain       URL domain to approve for the rest of the session (`approve-for-session`, URL prompts only)
 * @param locationKey  Location key (git root or working directory) for `approve-for-location`
 */
case class PermissionRequestResult(
  kind: String,
  rules: Option[List[Json]] = None,

  /** Opaque context forwarded on permission replies. */
  decisionContext: Option[Map[String, Json]] = None,
  feedback: Option[String] = None,
  approval: Option[Json] = None,
  domain: Option[String] = None,
  locationKey: Option[String] = None
)

object PermissionRequestResult:
  given Encoder[PermissionRequestResult] = deriveEncoder
  given Decoder[PermissionRequestResult] = deriveDecoder

  /** Approve this single request. */
  val ApproveOnce = "approve-once"
  /** Approve and remember for the rest of the session. */
  val ApproveForSession = "approve-for-session"
  /** Approve and persist for the project location (requires `approval` and `locationKey`). */
  val ApproveForLocation = "approve-for-location"
  /** Reject the request, optionally with `feedback`. */
  val Reject = "reject"
  /** No user is available to answer. */
  val UserNotAvailable = "user-not-available"
  /** Do not answer; another client or a later call settles the request. */
  val NoResult = "no-result"

  /** Legacy alias of [[ApproveOnce]]. */
  val Approved = "approved"
  /** Legacy denial; sent as [[Reject]]. */
  val DeniedByRules = "denied-by-rules"
  /** Legacy denial; sent as [[Reject]]. */
  val DeniedNoApprovalRule = "denied-no-approval-rule-and-could-not-request-from-user"
  /** Legacy denial; sent as [[Reject]]. */
  val DeniedInteractively = "denied-interactively-by-user"

/**
 * Maps legacy permission result kinds onto protocol 4 decision kinds: `approved` (and `allow`)
 * become `approve-once`, `approved-for-session`/`approved-for-location` become their protocol 4
 * forms, and every denial (`denied-*`, `deny`, `denied`) becomes `reject`.
 */
private[copilot] def toProtocolPermissionKind(kind: String): String = kind match
  case "approved" | "allow" | "approve" => PermissionRequestResult.ApproveOnce
  case "approved-for-session" => PermissionRequestResult.ApproveForSession
  case "approved-for-location" => PermissionRequestResult.ApproveForLocation
  case "deny" | "denied" => PermissionRequestResult.Reject
  case other if other.startsWith("denied-") => PermissionRequestResult.Reject
  case other => other

/** Permission handler function type. */
type PermissionHandler = (PermissionRequest, PermissionInvocation) => Future[PermissionRequestResult]

/**
 * Context for a permission request invocation.
 *
 * @param requestId                  ID of the pending permission request
 * @param promptRequest              The user-facing prompt the runtime would show, when sent
 * @param agentMode                  Agent mode captured for the request, when sent
 * @param permissionMode             Session permission mode when the request was made, when sent
 * @param ownerSessionId             Session that owns the request, when sent
 * @param assistedApprovalAssessment Assisted approval assessment of the request, when sent
 * @param programToolCallId          Tool call ID of the program that made the request, when sent
 */
case class PermissionInvocation(
  sessionId: String,
  requestId: Option[String] = None,
  promptRequest: Option[Json] = None,
  agentMode: Option[String] = None,
  permissionMode: Option[String] = None,
  ownerSessionId: Option[String] = None,
  assistedApprovalAssessment: Option[Json] = None,
  programToolCallId: Option[String] = None
)

// ============================================================================
// User Input Types
// ============================================================================

/**
 * Request for user input from the agent (enables ask_user tool).
 *
 * @param requestId                  ID of the pending user input request, when the runtime sends one
 * @param imageAttachmentConstraints Image support advertised by the runtime; None when the runtime does
 *                                   not accept images in the answer. When set, the answer may carry
 *                                   [[UserInputResponse.attachments]]
 * @param meta                       The request's opaque `_meta` object, when the runtime sends one
 */
case class UserInputRequest(
  question: Option[String] = None,
  choices: Option[List[String]] = None,
  allowFreeform: Option[Boolean] = None,
  requestId: Option[String] = None,
  imageAttachmentConstraints: Option[UserInputImageAttachmentConstraints] = None,
  meta: Option[Json] = None
)

object UserInputRequest:
  // `meta` travels as `_meta` on the wire.
  given Encoder[UserInputRequest] = deriveEncoder[UserInputRequest].mapJsonObject(o =>
    o("meta").fold(o)(m => o.remove("meta").add("_meta", m))
  )
  given Decoder[UserInputRequest] = deriveDecoder[UserInputRequest].prepare(cursor =>
    cursor.withFocus(json => json.mapObject(o => o("_meta").fold(o)(m => o.remove("_meta").add("meta", m))))
  )

/**
 * Response to a user input request.
 *
 * @param attachments Images attached to the answer, sent only when set. Only valid when the request
 *                    advertised [[UserInputRequest.imageAttachmentConstraints]]; for an image-only
 *                    answer use an empty `answer` and `wasFreeform = true`. The runtime enforces the
 *                    advertised limits.
 */
case class UserInputResponse(
  answer: String,
  wasFreeform: Boolean,
  attachments: Option[List[UserInputImageAttachment]] = None
)

object UserInputResponse:
  given Encoder[UserInputResponse] = Encoder.instance { r =>
    val base = Json.obj("answer" -> r.answer.asJson, "wasFreeform" -> r.wasFreeform.asJson)
    r.attachments.fold(base)(images => base.deepMerge(Json.obj("attachments" -> images.asJson)))
  }
  given Decoder[UserInputResponse] = deriveDecoder

/** User input handler function type. */
type UserInputHandler = (UserInputRequest, UserInputInvocation) => Future[UserInputResponse]

/** Context for a user input invocation. */
case class UserInputInvocation(sessionId: String)

// ============================================================================
// Hook Types
// ============================================================================

/** Context for hook invocations. */
case class HookInvocation(sessionId: String)

/** Input for pre-tool-use hook. */
case class PreToolUseHookInput(
  timestamp: Long,
  cwd: String,
  toolName: String,
  toolArgs: Json
)

object PreToolUseHookInput:
  given Decoder[PreToolUseHookInput] = deriveDecoder

/** Output for pre-tool-use hook. */
case class PreToolUseHookOutput(
  permissionDecision: Option[String] = None,
  permissionDecisionReason: Option[String] = None,
  modifiedArgs: Option[Json] = None,
  additionalContext: Option[String] = None,
  suppressOutput: Option[Boolean] = None
)

object PreToolUseHookOutput:
  given Encoder[PreToolUseHookOutput] = deriveEncoder

type PreToolUseHandler = (PreToolUseHookInput, HookInvocation) => Future[Option[PreToolUseHookOutput]]

/** Input for post-tool-use hook. */
case class PostToolUseHookInput(
  timestamp: Long,
  cwd: String,
  toolName: String,
  toolArgs: Json,
  toolResult: Json
)

object PostToolUseHookInput:
  given Decoder[PostToolUseHookInput] = deriveDecoder

/** Output for post-tool-use hook. */
case class PostToolUseHookOutput(
  modifiedResult: Option[Json] = None,
  additionalContext: Option[String] = None,
  suppressOutput: Option[Boolean] = None
)

object PostToolUseHookOutput:
  given Encoder[PostToolUseHookOutput] = deriveEncoder

type PostToolUseHandler = (PostToolUseHookInput, HookInvocation) => Future[Option[PostToolUseHookOutput]]

/** Input for user-prompt-submitted hook. */
case class UserPromptSubmittedHookInput(
  timestamp: Long,
  cwd: String,
  prompt: String
)

object UserPromptSubmittedHookInput:
  given Decoder[UserPromptSubmittedHookInput] = deriveDecoder

/** Output for user-prompt-submitted hook. */
case class UserPromptSubmittedHookOutput(
  modifiedPrompt: Option[String] = None,
  additionalContext: Option[String] = None,
  suppressOutput: Option[Boolean] = None
)

object UserPromptSubmittedHookOutput:
  given Encoder[UserPromptSubmittedHookOutput] = deriveEncoder

type UserPromptSubmittedHandler = (UserPromptSubmittedHookInput, HookInvocation) => Future[Option[UserPromptSubmittedHookOutput]]

/** Input for session-start hook. */
case class SessionStartHookInput(
  timestamp: Long,
  cwd: String,
  source: String,
  initialPrompt: Option[String] = None
)

object SessionStartHookInput:
  given Decoder[SessionStartHookInput] = deriveDecoder

/** Output for session-start hook. */
case class SessionStartHookOutput(
  additionalContext: Option[String] = None,
  modifiedConfig: Option[Map[String, Json]] = None
)

object SessionStartHookOutput:
  given Encoder[SessionStartHookOutput] = deriveEncoder

type SessionStartHandler = (SessionStartHookInput, HookInvocation) => Future[Option[SessionStartHookOutput]]

/** Input for session-end hook. */
case class SessionEndHookInput(
  timestamp: Long,
  cwd: String,
  reason: String,
  finalMessage: Option[String] = None,
  error: Option[String] = None
)

object SessionEndHookInput:
  given Decoder[SessionEndHookInput] = deriveDecoder

/** Output for session-end hook. */
case class SessionEndHookOutput(
  suppressOutput: Option[Boolean] = None,
  cleanupActions: Option[List[String]] = None,
  sessionSummary: Option[String] = None
)

object SessionEndHookOutput:
  given Encoder[SessionEndHookOutput] = deriveEncoder

type SessionEndHandler = (SessionEndHookInput, HookInvocation) => Future[Option[SessionEndHookOutput]]

/** Input for error-occurred hook. */
case class ErrorOccurredHookInput(
  timestamp: Long,
  cwd: String,
  error: String,
  errorContext: String,
  recoverable: Boolean
)

object ErrorOccurredHookInput:
  given Decoder[ErrorOccurredHookInput] = deriveDecoder

/** Output for error-occurred hook. */
case class ErrorOccurredHookOutput(
  suppressOutput: Option[Boolean] = None,
  errorHandling: Option[String] = None,
  retryCount: Option[Int] = None,
  userNotification: Option[String] = None
)

object ErrorOccurredHookOutput:
  given Encoder[ErrorOccurredHookOutput] = deriveEncoder

type ErrorOccurredHandler = (ErrorOccurredHookInput, HookInvocation) => Future[Option[ErrorOccurredHookOutput]]

/** Input for the sub-agent start hook (`subagentStart`); session metadata belongs to the parent. */
case class SubagentStartHookInput(
  timestamp: Long,
  cwd: String,
  transcriptPath: String,
  agentName: String,
  agentDisplayName: Option[String] = None,
  agentDescription: Option[String] = None
)

object SubagentStartHookInput:
  given Decoder[SubagentStartHookInput] = deriveDecoder

/** Output for the sub-agent start hook. Context is prepended to the child's initial prompt. */
case class SubagentStartHookOutput(
  additionalContext: Option[String] = None
)

object SubagentStartHookOutput:
  given Encoder[SubagentStartHookOutput] = deriveEncoder[SubagentStartHookOutput].mapJson(_.dropNullValues)

type SubagentStartHandler = (SubagentStartHookInput, HookInvocation) => Future[Option[SubagentStartHookOutput]]

/** Input for the sub-agent stop hook (`subagentStop`), fired after a sub-agent completes a turn. */
case class SubagentStopHookInput(
  timestamp: Long,
  cwd: String,
  transcriptPath: String,
  agentName: String,
  agentType: String,
  stopReason: String,
  response: String,
  agentDisplayName: Option[String] = None,
  agentDescription: Option[String] = None,
  agentId: Option[String] = None
)

object SubagentStopHookInput:
  given Decoder[SubagentStopHookInput] = deriveDecoder

/**
 * Output for the sub-agent stop hook. `decision = Some("block")` with a non-empty `reason` continues
 * the child; otherwise `modifiedResponse` replaces the response reported to the parent.
 */
case class SubagentStopHookOutput(
  decision: Option[String] = None,
  reason: Option[String] = None,
  modifiedResponse: Option[String] = None
)

object SubagentStopHookOutput:
  given Encoder[SubagentStopHookOutput] = deriveEncoder[SubagentStopHookOutput].mapJson(_.dropNullValues)

type SubagentStopHandler = (SubagentStopHookInput, HookInvocation) => Future[Option[SubagentStopHookOutput]]

/** Configuration for session hooks. */
case class SessionHooks(
  onPreToolUse: Option[PreToolUseHandler] = None,
  onPostToolUse: Option[PostToolUseHandler] = None,
  onPreMcpToolCall: Option[PostToolUseHandler] = None,
  onUserPromptSubmitted: Option[UserPromptSubmittedHandler] = None,

  /** Invoked after the user prompt has been transformed. */
  onUserPromptTransformed: Option[UserPromptSubmittedHandler] = None,
  onSessionStart: Option[SessionStartHandler] = None,
  onSessionEnd: Option[SessionEndHandler] = None,
  onErrorOccurred: Option[ErrorOccurredHandler] = None,

  /** Called before a sub-agent's first turn; return context to prepend to its prompt. */
  onSubagentStart: Option[SubagentStartHandler] = None,

  /** Called after a sub-agent completes a turn; block to continue it or rewrite its response. */
  onSubagentStop: Option[SubagentStopHandler] = None
):
  /** Returns true if at least one hook handler is registered. */
  def hasAny: Boolean =
    onPreToolUse.isDefined || onPostToolUse.isDefined ||
      onPreMcpToolCall.isDefined ||
      onUserPromptSubmitted.isDefined || onUserPromptTransformed.isDefined ||
      onSessionStart.isDefined ||
      onSessionEnd.isDefined || onErrorOccurred.isDefined ||
      onSubagentStart.isDefined || onSubagentStop.isDefined

// ============================================================================
// Ping Response
// ============================================================================

/** Response from a ping request. */
case class PingResponse(
  message: String,
  timestamp: String,
  protocolVersion: Option[Int] = None
)

object PingResponse:
  given Decoder[PingResponse] = deriveDecoder

// ============================================================================
// Status Responses
// ============================================================================

/** Response from status.get. */
case class GetStatusResponse(
  version: String,
  protocolVersion: Int
)

object GetStatusResponse:
  given Decoder[GetStatusResponse] = deriveDecoder

/** Response from auth.getStatus. */
case class GetAuthStatusResponse(
  isAuthenticated: Boolean,
  authType: Option[String] = None,
  host: Option[String] = None,
  login: Option[String] = None,
  statusMessage: Option[String] = None
)

object GetAuthStatusResponse:
  given Decoder[GetAuthStatusResponse] = deriveDecoder

// ============================================================================
// Model Information
// ============================================================================

/** Model support flags. */
case class ModelSupports(
  vision: Boolean,
  reasoningEffort: Boolean
)

object ModelSupports:
  given Decoder[ModelSupports] = deriveDecoder

/** Model vision limits. */
case class ModelVisionLimits(
  supported_media_types: List[String],
  max_prompt_images: Int,
  max_prompt_image_size: Int
)

object ModelVisionLimits:
  given Decoder[ModelVisionLimits] = deriveDecoder

/** Model limits. */
case class ModelLimits(
  max_context_window_tokens: Int,
  max_prompt_tokens: Option[Int] = None,
  vision: Option[ModelVisionLimits] = None,
  max_output_tokens: Option[Int] = None
)

object ModelLimits:
  given Decoder[ModelLimits] = deriveDecoder

/** Model capabilities and limits. */
case class ModelCapabilities(
  supports: Option[ModelSupports] = None,
  limits: Option[ModelLimits] = None
)

object ModelCapabilities:
  given Decoder[ModelCapabilities] = deriveDecoder

/** Model policy state. */
case class ModelPolicy(
  state: String,
  terms: String
)

object ModelPolicy:
  given Decoder[ModelPolicy] = deriveDecoder

/** Completion type for slash command input. */
enum SlashCommandInputCompletion(val value: String):
  case Directory extends SlashCommandInputCompletion("directory")

object SlashCommandInputCompletion:
  given Encoder[SlashCommandInputCompletion] = Encoder.encodeString.contramap(_.value)
  given Decoder[SlashCommandInputCompletion] = Decoder.decodeString.emap:
    case "directory" => Right(SlashCommandInputCompletion.Directory)
    case other       => Left(s"Unknown SlashCommandInputCompletion: $other")

/** Kind of slash command. */
enum SlashCommandKind(val value: String):
  case Builtin extends SlashCommandKind("builtin")
  case Client  extends SlashCommandKind("client")
  case Skill   extends SlashCommandKind("skill")

object SlashCommandKind:
  given Encoder[SlashCommandKind] = Encoder.encodeString.contramap(_.value)
  given Decoder[SlashCommandKind] = Decoder.decodeString.emap:
    case "builtin" => Right(SlashCommandKind.Builtin)
    case "client"  => Right(SlashCommandKind.Client)
    case "skill"   => Right(SlashCommandKind.Skill)
    case other     => Left(s"Unknown SlashCommandKind: $other")

/** Price category for the model picker. */
enum ModelPickerPriceCategory(val value: String):
  case High     extends ModelPickerPriceCategory("high")
  case Low      extends ModelPickerPriceCategory("low")
  case Medium   extends ModelPickerPriceCategory("medium")
  case VeryHigh extends ModelPickerPriceCategory("very_high")

object ModelPickerPriceCategory:
  given Encoder[ModelPickerPriceCategory] = Encoder.encodeString.contramap(_.value)
  given Decoder[ModelPickerPriceCategory] = Decoder.decodeString.emap:
    case "high"      => Right(ModelPickerPriceCategory.High)
    case "low"       => Right(ModelPickerPriceCategory.Low)
    case "medium"    => Right(ModelPickerPriceCategory.Medium)
    case "very_high" => Right(ModelPickerPriceCategory.VeryHigh)
    case other       => Left(s"Unknown ModelPickerPriceCategory: $other")

/** Token prices for model billing. */
case class ModelBillingTokenPrices(
  batchSize: Option[Int] = None,
  cachePrice: Option[Int] = None,
  inputPrice: Option[Int] = None,
  outputPrice: Option[Int] = None
)

object ModelBillingTokenPrices:
  given Decoder[ModelBillingTokenPrices] = deriveDecoder

/** Model billing information. */
case class ModelBilling(
  multiplier: Double,
  tokenPrices: Option[ModelBillingTokenPrices] = None,
  pickerPriceCategory: Option[ModelPickerPriceCategory] = None
)

object ModelBilling:
  given Decoder[ModelBilling] = deriveDecoder

/** Information about an available model. */
case class ModelInfo(
  id: String,
  name: String,
  capabilities: ModelCapabilities,
  policy: Option[ModelPolicy] = None,
  billing: Option[ModelBilling] = None,
  supportedReasoningEfforts: Option[List[String]] = None,
  defaultReasoningEffort: Option[String] = None
)

object ModelInfo:
  given Decoder[ModelInfo] = deriveDecoder

// ============================================================================
// Slash Command Types
// ============================================================================

/** Input configuration for a slash command. */
case class SlashCommandInput(
  hint: String,
  completion: Option[SlashCommandInputCompletion] = None,

  /** Literal choices the input accepts, each with a description, as sent by the runtime. */
  choices: Option[List[Json]] = None,

  /** Whether the command requires non-empty input. */
  required: Option[Boolean] = None,

  /** Whether the full text after the command name is one argument. */
  preserveMultilineInput: Option[Boolean] = None
)

object SlashCommandInput:
  given Decoder[SlashCommandInput] = deriveDecoder

/**
 * Information about a slash command, for example from the runtime command catalog
 * ([[CopilotClient.listRuntimeCommands]], experimental).
 */
case class SlashCommandInfo(
  allowDuringAgentExecution: Boolean,
  description: String,
  kind: SlashCommandKind,
  name: String,
  aliases: Option[List[String]] = None,
  experimental: Option[Boolean] = None,
  input: Option[SlashCommandInput] = None,

  /** Display name, including the leading slash. */
  displayName: Option[String] = None,

  /** Command source, such as runtime, skill, or protocol-client. */
  source: Option[String] = None,

  /** Whether invocation stops processing the queued commands. */
  stopsQueueProcessing: Option[Boolean] = None,

  /** Whether the command can be the first message in a session. */
  availableAtSessionStart: Option[Boolean] = None,

  /** Nested terminal argument grammar, serialized as JSON. */
  cliArgsJson: Option[String] = None,

  /** Skill that provides the command. */
  skillName: Option[String] = None,

  /** Plugin that provides the command. */
  pluginName: Option[String] = None,

  /** Whether the command may be the target of `/every` and `/after` schedules. */
  schedulable: Option[Boolean] = None
)

object SlashCommandInfo:
  given Decoder[SlashCommandInfo] = deriveDecoder

// ============================================================================
// Command Request Types
// ============================================================================

/** Request to invoke a command. */
case class CommandsInvokeRequest(
  name: String,
  input: Option[String] = None
)

object CommandsInvokeRequest:
  given Encoder[CommandsInvokeRequest] = deriveEncoder
  given Decoder[CommandsInvokeRequest] = deriveDecoder

/** Request to list commands. */
case class CommandsListRequest(
  includeBuiltins: Option[Boolean] = None,
  includeClientCommands: Option[Boolean] = None,
  includeSkills: Option[Boolean] = None
)

object CommandsListRequest:
  given Encoder[CommandsListRequest] = deriveEncoder
  given Decoder[CommandsListRequest] = deriveDecoder

/** Experimental: Diagnostics from loading skills. */
case class SkillsLoadDiagnostics(
  errors: List[String],
  warnings: List[String]
)

object SkillsLoadDiagnostics:
  given Decoder[SkillsLoadDiagnostics] = deriveDecoder

// ============================================================================
// Remote Session Types
// ============================================================================

/** Per-session remote mode. "off" disables remote, "export" exports session events to Mission Control without enabling remote steering, "on" enables both export and remote steering. */
enum RemoteSessionMode(val value: String):
  case Export extends RemoteSessionMode("export")
  case Off    extends RemoteSessionMode("off")
  case On     extends RemoteSessionMode("on")

object RemoteSessionMode:
  given Encoder[RemoteSessionMode] = Encoder.encodeString.contramap(_.value)
  given Decoder[RemoteSessionMode] = Decoder.decodeString.emap:
    case "export" => Right(RemoteSessionMode.Export)
    case "off"    => Right(RemoteSessionMode.Off)
    case "on"     => Right(RemoteSessionMode.On)
    case other    => Left(s"Unknown RemoteSessionMode: $other")

/** Experimental: Request to enable remote mode for a session. */
case class RemoteEnableRequest(
  mode: Option[RemoteSessionMode] = None
)

object RemoteEnableRequest:
  given Encoder[RemoteEnableRequest] = deriveEncoder
  given Decoder[RemoteEnableRequest] = deriveDecoder

/** Experimental: Result of enabling remote mode for a session. */
case class RemoteEnableResult(
  remoteSteerable: Boolean,
  url: Option[String] = None
)

object RemoteEnableResult:
  given Encoder[RemoteEnableResult] = deriveEncoder
  given Decoder[RemoteEnableResult] = deriveDecoder

// ============================================================================
// Session Metadata
// ============================================================================

/** Metadata about a session. */
case class SessionMetadata(
  sessionId: String,
  startTime: String,
  modifiedTime: String,
  summary: Option[String] = None,
  isRemote: Boolean = false
)

object SessionMetadata:
  given Decoder[SessionMetadata] = deriveDecoder

// ============================================================================
// Session Lifecycle Events
// ============================================================================

/** Types of session lifecycle events. */
object SessionLifecycleEventType:
  val Created    = "session.created"
  val Deleted    = "session.deleted"
  val Updated    = "session.updated"
  val Foreground = "session.foreground"
  val Background = "session.background"

/** Metadata attached to lifecycle events. */
case class SessionLifecycleEventMetadata(
  startTime: String,
  modifiedTime: String,
  summary: Option[String] = None
)

object SessionLifecycleEventMetadata:
  given Decoder[SessionLifecycleEventMetadata] = deriveDecoder

/** Session lifecycle event notification. */
case class SessionLifecycleEvent(
  `type`: String,
  sessionId: String,
  metadata: Option[SessionLifecycleEventMetadata] = None
)

object SessionLifecycleEvent:
  given Decoder[SessionLifecycleEvent] = deriveDecoder

/** Handler for session lifecycle events. */
type SessionLifecycleHandler = SessionLifecycleEvent => Unit

// ============================================================================
// Response Format & Image Types
// ============================================================================

/** Response format for message responses. */
object ResponseFormat:
  val Text: String = "text"
  val Image: String = "image"
  val JsonObject: String = "json_object"

/** Options for image generation. */
case class ImageOptions(
  size: Option[String] = None,
  quality: Option[String] = None,
  style: Option[String] = None
)

object ImageOptions:
  given Encoder[ImageOptions] = deriveEncoder
  given Decoder[ImageOptions] = deriveDecoder

/** Image data from an assistant image response. */
case class AssistantImageData(
  format: String,
  base64: String,
  url: Option[String] = None,
  revisedPrompt: Option[String] = None,
  width: Int,
  height: Int
)

object AssistantImageData:
  given Encoder[AssistantImageData] = deriveEncoder
  given Decoder[AssistantImageData] = deriveDecoder

/** A content block in a mixed text+image response. */
sealed trait ContentBlock

case class TextBlock(text: String) extends ContentBlock

object TextBlock:
  given Encoder[TextBlock] = deriveEncoder
  given Decoder[TextBlock] = deriveDecoder

case class ImageBlock(image: AssistantImageData) extends ContentBlock

object ImageBlock:
  given Encoder[ImageBlock] = deriveEncoder
  given Decoder[ImageBlock] = deriveDecoder

object ContentBlock:
  given Encoder[ContentBlock] = Encoder.instance:
    case tb: TextBlock  => tb.asJson(using TextBlock.given_Encoder_TextBlock).deepMerge(Json.obj("type" -> "text".asJson))
    case ib: ImageBlock => ib.asJson(using ImageBlock.given_Encoder_ImageBlock).deepMerge(Json.obj("type" -> "image".asJson))

  given Decoder[ContentBlock] = Decoder.instance { c =>
    c.get[String]("type").flatMap:
      case "text"  => c.as[TextBlock]
      case "image" => c.as[ImageBlock]
      case other   => Left(DecodingFailure(s"Unknown content block type: $other", c.history))
  }

// ============================================================================
// Message Options
// ============================================================================

/** File attachment. */
case class FileAttachment(path: String, displayName: Option[String] = None)

/** Directory attachment. */
case class DirectoryAttachment(path: String, displayName: Option[String] = None)

/** Selection position. */
case class SelectionPosition(line: Int, character: Int)

object SelectionPosition:
  given Encoder[SelectionPosition] = deriveEncoder
  given Decoder[SelectionPosition] = deriveDecoder

/** Selection range. */
case class SelectionRange(start: SelectionPosition, end: SelectionPosition)

object SelectionRange:
  given Encoder[SelectionRange] = deriveEncoder
  given Decoder[SelectionRange] = deriveDecoder

/** Selection attachment. */
case class SelectionAttachment(
  filePath: String,
  displayName: String,
  selection: Option[SelectionRange] = None,
  text: Option[String] = None
)

/** A message attachment -- one of file, directory, or selection. */
enum Attachment:
  case File(path: String, displayName: Option[String] = None)
  case Directory(path: String, displayName: Option[String] = None)
  case Selection(
    filePath: String,
    displayName: String,
    selection: Option[SelectionRange] = None,
    text: Option[String] = None
  )

object Attachment:
  given Encoder[Attachment] = Encoder.instance:
    case Attachment.File(path, dn) =>
      Json.obj(
        "type" -> "file".asJson,
        "path" -> path.asJson,
        "displayName" -> dn.asJson
      )
    case Attachment.Directory(path, dn) =>
      Json.obj(
        "type" -> "directory".asJson,
        "path" -> path.asJson,
        "displayName" -> dn.asJson
      )
    case Attachment.Selection(fp, dn, sel, txt) =>
      Json.obj(
        "type" -> "selection".asJson,
        "filePath" -> fp.asJson,
        "displayName" -> dn.asJson,
        "selection" -> sel.asJson,
        "text" -> txt.asJson
      )

  given Decoder[Attachment] = Decoder.instance { c =>
    c.get[String]("type").flatMap:
      case "file" =>
        for
          path <- c.get[String]("path")
          dn   <- c.get[Option[String]]("displayName")
        yield Attachment.File(path, dn)
      case "directory" =>
        for
          path <- c.get[String]("path")
          dn   <- c.get[Option[String]]("displayName")
        yield Attachment.Directory(path, dn)
      case "selection" =>
        for
          fp  <- c.get[String]("filePath")
          dn  <- c.get[String]("displayName")
          sel <- c.get[Option[SelectionRange]]("selection")
          txt <- c.get[Option[String]]("text")
        yield Attachment.Selection(fp, dn, sel, txt)
      case other =>
        Left(DecodingFailure(s"Unknown attachment type: $other", c.history))
  }

/** Options for sending a message to a session. */
case class MessageOptions(
  prompt: String,
  attachments: Option[List[Attachment]] = None,
  mode: Option[String] = None,

  /**
   * Legacy per-message response format. No longer sent: protocol 4 only accepts the structured
   * `responseSchema` format. Use `SessionConfig.imageGeneration` for images.
   */
  responseFormat: Option[String] = None,
  imageOptions: Option[ImageOptions] = None,

  /** Custom HTTP headers to include in outbound model requests for this turn. */
  requestHeaders: Option[Map[String, String]] = None,

  /** Agent execution mode for this turn (e.g. "agent", "chat"). */
  agentMode: Option[String] = None,

  /** Prompt text to display in the UI in place of the actual prompt. */
  displayPrompt: Option[String] = None,

  /** Message provenance: "user", "system", or "agent-<id>" (see [[MessageSource]]). */
  source: Option[String] = None,

  /** JSON Schema for structured output; sent as a `json_schema` response format when set. */
  responseSchema: Option[JsonObject] = None,

  /** Opaque caller-chosen identifier for this turn, echoed on the turn's events. */
  clientTurnId: Option[String] = None
)

// ============================================================================
// Session Filesystem Types
// ============================================================================

/** Configuration for a custom session filesystem provider. */
case class SessionFsConfig(
  initialCwd: String,
  sessionStatePath: String,
  conventions: String
)

object SessionFsConfig:
  given Encoder[SessionFsConfig] = deriveEncoder
  given Decoder[SessionFsConfig] = deriveDecoder

/** File metadata returned by session filesystem operations. */
case class SessionFsFileInfo(
  name: String,
  size: Long,
  isDirectory: Boolean,
  isFile: Boolean,
  createdAt: Option[String] = None,
  modifiedAt: Option[String] = None
)

object SessionFsFileInfo:
  given Encoder[SessionFsFileInfo] = deriveEncoder
  given Decoder[SessionFsFileInfo] = deriveDecoder

/** Trait for session filesystem providers. */
trait SessionFsProvider:
  def readFile(sessionId: String, path: String): Future[String]
  def writeFile(sessionId: String, path: String, content: String): Future[Unit]
  def appendFile(sessionId: String, path: String, content: String): Future[Unit]
  def exists(sessionId: String, path: String): Future[Boolean]
  def stat(sessionId: String, path: String): Future[SessionFsFileInfo]
  def mkdir(sessionId: String, path: String, recursive: Boolean = false): Future[Unit]
  def readdir(sessionId: String, path: String): Future[List[String]]
  def readdirWithTypes(sessionId: String, path: String): Future[List[SessionFsFileInfo]]
  def rm(sessionId: String, path: String, recursive: Boolean = false): Future[Unit]
  def rename(sessionId: String, oldPath: String, newPath: String): Future[Unit]

// ============================================================================
// Client Options
// ============================================================================

/**
 * Options for creating a CopilotClient.
 *
 * @param cliPath          Path to the Copilot CLI executable
 * @param cliArgs          Extra arguments to pass to the CLI before SDK-managed args
 * @param cwd              Working directory for the CLI process
 * @param port             Port for TCP transport (0 = random)
 * @param useStdio         Use stdio transport instead of TCP (default: true)
 * @param cliUrl           URL of an existing CLI server (mutually exclusive with cliPath/useStdio)
 * @param logLevel         Log level for the CLI server
 * @param autoStart        Auto-start on first use (default: true)
 * @param autoRestart      Auto-restart on crash (default: true)
 * @param env              Environment variables for the CLI process
 * @param githubToken      GitHub token for authentication
 * @param useLoggedInUser  Whether to use logged-in user authentication
 */
case class CopilotClientOptions(
  cliPath: Option[String] = None,
  cliArgs: List[String] = Nil,
  cwd: Option[String] = None,
  port: Int = 0,
  useStdio: Boolean = true,
  cliUrl: Option[String] = None,
  logLevel: String = "info",
  autoStart: Boolean = true,
  autoRestart: Boolean = true,
  env: Option[Map[String, String]] = None,
  githubToken: Option[String] = None,
  useLoggedInUser: Option[Boolean] = None,

  /** Server-wide idle timeout for sessions in seconds. */
  sessionIdleTimeoutSeconds: Option[Int] = None,

  /** Custom session filesystem provider configuration. */
  sessionFs: Option[SessionFsConfig] = None,

  /** Configurable data directory, passed as COPILOT_HOME env var. */
  copilotHome: Option[String] = None,

  /** Provider for trace context to include in outbound requests. */
  onGetTraceContext: Option[TraceContextProvider] = None,

  /** Auth token for TCP server connections. */
  tcpConnectionToken: Option[String] = None,

  /** Custom transport for outbound Copilot HTTP requests. */
  requestHandler: Option[CopilotRequestHandler] = None,

  /** Supplies bearer tokens for outbound model requests (bring-your-own-key). */
  bearerTokenProvider: Option[BearerTokenProvider] = None,

  /** Directories to load built-in plugins from. */
  builtinPluginDirectories: Option[List[String]] = None,

  /** Use the in-process (FFI) transport instead of a subprocess. */
  inProcess: Option[Boolean] = None,

  /** Identity of the integrating application, sent on the `connect` handshake. */
  clientInfo: Option[ClientInfo] = None,

  /**
   * Client mode: [[ClientMode.CodingAgent]] (default, unchanged behavior) or [[ClientMode.Empty]]
   * (every session must set `availableTools`; runtime features default off). The legacy value
   * "copilot-cli" is accepted as an alias of "coding-agent".
   */
  mode: String = ClientMode.CodingAgent,

  /** Network callbacks (proxy resolution and proxy authentication), registered after connecting. */
  network: Option[NetworkConfig] = None
)

// ============================================================================
// Canvas, Cloud Session, and Prompt Types
// ============================================================================

/** Declaration for a canvas exposed by an extension. */
case class CanvasDeclaration(
  id: String,
  displayName: String,
  description: String,
  inputSchema: Option[JsonObject] = None,
  actions: Option[List[CanvasAction]] = None
)

object CanvasDeclaration:
  given Encoder[CanvasDeclaration] = deriveEncoder
  given Decoder[CanvasDeclaration] = deriveDecoder

/** Action exposed by a canvas. */
case class CanvasAction(
  name: String,
  description: String,
  inputSchema: Option[JsonObject] = None
)

object CanvasAction:
  given Encoder[CanvasAction] = deriveEncoder
  given Decoder[CanvasAction] = deriveDecoder

/** Response returned when opening a canvas. */
case class CanvasOpenResponse(
  url: Option[String] = None,
  title: Option[String] = None,
  status: Option[String] = None
)

object CanvasOpenResponse:
  given Encoder[CanvasOpenResponse] = deriveEncoder
  given Decoder[CanvasOpenResponse] = deriveDecoder

/** Host capabilities available to canvases. */
case class CanvasHostCapabilities(
  canvases: Boolean = false
)

object CanvasHostCapabilities:
  given Encoder[CanvasHostCapabilities] = deriveEncoder
  given Decoder[CanvasHostCapabilities] = deriveDecoder

/** Host context available to canvases. */
case class CanvasHostContext(
  capabilities: CanvasHostCapabilities
)

object CanvasHostContext:
  given Encoder[CanvasHostContext] = deriveEncoder
  given Decoder[CanvasHostContext] = deriveDecoder

/** Context passed when opening a canvas. */
case class CanvasOpenContext(
  sessionId: String,
  extensionId: String,
  canvasId: String,
  instanceId: String,
  input: Json,
  host: Option[CanvasHostContext] = None
)

object CanvasOpenContext:
  given Encoder[CanvasOpenContext] = deriveEncoder
  given Decoder[CanvasOpenContext] = deriveDecoder

/** Context passed when invoking a canvas action. */
case class CanvasActionContext(
  sessionId: String,
  extensionId: String,
  canvasId: String,
  instanceId: String,
  actionName: String,
  input: Json,
  host: Option[CanvasHostContext] = None
)

object CanvasActionContext:
  given Encoder[CanvasActionContext] = deriveEncoder
  given Decoder[CanvasActionContext] = deriveDecoder

/** Lifecycle context for a canvas instance. */
case class CanvasLifecycleContext(
  sessionId: String,
  extensionId: String,
  canvasId: String,
  instanceId: String,
  host: Option[CanvasHostContext] = None
)

object CanvasLifecycleContext:
  given Encoder[CanvasLifecycleContext] = deriveEncoder
  given Decoder[CanvasLifecycleContext] = deriveDecoder

/** Repository context for a cloud session. */
case class CloudSessionRepository(
  owner: String,
  name: String,
  branch: Option[String] = None
)

object CloudSessionRepository:
  given Encoder[CloudSessionRepository] = deriveEncoder
  given Decoder[CloudSessionRepository] = deriveDecoder

/** Options for creating a cloud session. */
case class CloudSessionOptions(
  repository: Option[CloudSessionRepository] = None
)

object CloudSessionOptions:
  given Encoder[CloudSessionOptions] = deriveEncoder
  given Decoder[CloudSessionOptions] = deriveDecoder

/** System message configuration -- customize mode. */
case class SystemMessageCustomizeConfig(
  mode: String = "customize",
  sections: Option[Map[String, SectionOverride]] = None,
  content: Option[String] = None
)

object SystemMessageCustomizeConfig:
  given Encoder[SystemMessageCustomizeConfig] = deriveEncoder
  given Decoder[SystemMessageCustomizeConfig] = deriveDecoder

// ============================================================================
// v2.6.0 upstream-sync feature types
// ============================================================================

/**
 * Identity of the integrating application, declared once on the `connect` handshake so runtime
 * telemetry is attributed to a consistent surface. Empty fields are dropped and an all-empty
 * identity skips the handshake entirely.
 *
 * @param applicationName    Name of the application using the SDK, e.g. "acme-developer-portal"
 * @param applicationVersion Version of the application using the SDK
 * @param integrationName    Name of a specific integration (extension or plugin) within the application
 * @param integrationVersion Version of the integration identified by `integrationName`
 */
case class ClientInfo(
  applicationName: Option[String] = None,
  applicationVersion: Option[String] = None,
  integrationName: Option[String] = None,
  integrationVersion: Option[String] = None
)

/** Auto-model routing preferences for `autoTier` and [[CopilotSession.setAutoTier]] (experimental). */
object AutoTier:
  val Efficiency   = "efficiency"
  val Balance      = "balance"
  val Intelligence = "intelligence"
  val Fast         = "fast"

/** Model-facing shapes of the built-in `ask_user` tool. */
object AskUserVariant:
  val Legacy      = "legacy"
  val Elicitation = "elicitation"

/** Working-directory trust scopes for `SessionConfig.trustWorkingDirectory`. */
object WorkingDirectoryTrust:
  /** Trust applies only to this session. */
  val Session = "session"
  /** Trust is persisted for later sessions. */
  val User    = "user"

/** Message provenance values for `MessageOptions.source`. */
object MessageSource:
  val User   = "user"
  val System = "system"

  /** Builds the source value for a message originating from an identified agent. */
  def agent(agentId: String): String = s"agent-$agentId"

/** Products serving a BYOK model, for `ProviderConfig.modelProvider`. */
object ModelProvider:
  val OpenAI       = "openai"
  val Anthropic    = "anthropic"
  val AzureOpenAI  = "azure_openai"
  val Ollama       = "ollama"
  val LmStudio     = "lm_studio"
  val FoundryLocal = "foundry_local"
  val LlamaCpp     = "llama_cpp"

/**
 * Sandbox configuration applied before MCP servers or session tools start (experimental).
 *
 * @param enabled                    Whether sandboxing is enabled for the session
 * @param userPolicy                 User-managed policy fragment merged into the auto-discovered base policy
 * @param addCurrentWorkingDirectory Auto-add the working directory to read-write paths (runtime default: true)
 * @param sandboxMcpServers          Confine MCP servers the session launches (runtime default: true)
 * @param sandboxLspServers          Confine language servers the session launches (runtime default: true)
 * @param sandboxExtensions          Confine extension processes the session launches (runtime default: true)
 * @param allowBypass                Opt-in: let the agent request that an individual command run outside the
 *                                   sandbox, approved or denied through the normal permission flow (default: false)
 */
case class SandboxConfig(
  enabled: Boolean,
  userPolicy: Option[Map[String, Json]] = None,
  addCurrentWorkingDirectory: Option[Boolean] = None,
  sandboxMcpServers: Option[Boolean] = None,
  sandboxLspServers: Option[Boolean] = None,
  sandboxExtensions: Option[Boolean] = None,
  allowBypass: Option[Boolean] = None
)

object SandboxConfig:
  given Encoder[SandboxConfig] = deriveEncoder[SandboxConfig].mapJson(_.dropNullValues)

/**
 * Non-persisted session-level opt-in to image generation (experimental).
 *
 * @param enabled    Opt in to image generation through an authorized Copilot image model
 * @param watermark  Request a visible "Made with AI" label on generated and edited images
 * @param saveToDisk Save generated images under the session-state `images` folder (runtime default: true)
 */
case class ImageGenerationConfig(
  enabled: Option[Boolean] = None,
  watermark: Option[Boolean] = None,
  saveToDisk: Option[Boolean] = None
)

object ImageGenerationConfig:
  given Encoder[ImageGenerationConfig] = deriveEncoder[ImageGenerationConfig].mapJson(_.dropNullValues)

/**
 * Autopilot continuation policy (experimental).
 *
 * @param continuationEnabled Enable runtime-owned automatic continuation in Autopilot mode (runtime default: true)
 * @param maxContinues        Maximum automatic continuations outside an active objective (runtime default: 5)
 */
case class AutopilotOptions(
  continuationEnabled: Option[Boolean] = None,
  maxContinues: Option[Int] = None
)

object AutopilotOptions:
  given Encoder[AutopilotOptions] = deriveEncoder[AutopilotOptions].mapJson(_.dropNullValues)

/**
 * Arguments passed to a [[GitHubTokenProvider]].
 *
 * @param host      Effective GitHub host for which a token is required
 * @param sessionId Session receiving the token, if already assigned
 * @param reason    Why a token is requested: "initial" or "refresh"
 */
case class GitHubTokenProviderArgs(
  host: String,
  sessionId: Option[String],
  reason: String
)

/** Tagged token or cancellation returned by a [[GitHubTokenProvider]]. */
enum GitHubTokenProviderResult:
  /** A GitHub access token with its remaining lifetime in seconds. */
  case Token(accessToken: String, expiresIn: Long, tokenType: Option[String] = None)
  /** The host declined to supply a token. */
  case Cancelled

object GitHubTokenProviderResult:
  given Encoder[GitHubTokenProviderResult] = Encoder.instance:
    case GitHubTokenProviderResult.Token(accessToken, expiresIn, tokenType) =>
      Json.obj(
        "kind" -> "token".asJson,
        "accessToken" -> accessToken.asJson,
        "expiresIn" -> expiresIn.asJson,
        "tokenType" -> tokenType.asJson
      ).dropNullValues
    case GitHubTokenProviderResult.Cancelled =>
      Json.obj("kind" -> "cancelled".asJson)

/** Acquires short-lived GitHub credentials for one session on demand. */
type GitHubTokenProvider = GitHubTokenProviderArgs => Future[GitHubTokenProviderResult]

// ============================================================================
// v3.0.0 feature types (SDK protocol 4)
// ============================================================================

/** Client modes for `CopilotClientOptions.mode`. */
object ClientMode:
  /** The default: the full Copilot coding agent, identical to earlier SDK behavior. */
  val CodingAgent = "coding-agent"
  /** Every session must set `availableTools`; telemetry, repository hooks, and similar features default off. */
  val Empty       = "empty"
  /** Legacy alias of [[CodingAgent]]. */
  val CopilotCli  = "copilot-cli"

/**
 * Copilot API (CAPI) provider options, sent as `github.capi`.
 *
 * @param enabled                  Enables Copilot API models; set false to keep a BYOK-only catalog
 * @param autoTier                 Routing preference used when the session model is `auto` (see [[AutoTier]])
 * @param enableWebSocketResponses Whether to use the WebSocket transport for the CAPI Responses API
 */
case class CapiConfig(
  enabled: Option[Boolean] = None,
  autoTier: Option[String] = None,
  enableWebSocketResponses: Option[Boolean] = None
)

/**
 * A named BYOK provider connection, sent in `inference.providers`. Model definitions
 * ([[ProviderModelConfig]]) reference it by `name`.
 *
 * @param name          Stable connection identifier; must not contain `/`
 * @param baseUrl       API endpoint URL
 * @param `type`        Provider type: "openai" (default), "azure", or "anthropic"
 * @param apiKeyCommand Command run before each request whose stdout is used as the API key
 * @param wireApi       "completions" (default) or "responses"
 * @param transport     "http" (default) or "websockets" (Responses API only)
 */
case class NamedProviderConfig(
  name: String,
  baseUrl: String,
  `type`: Option[String] = None,
  apiKey: Option[String] = None,
  apiKeyCommand: Option[String] = None,
  bearerToken: Option[String] = None,
  wireApi: Option[String] = None,
  transport: Option[String] = None,
  azure: Option[AzureProviderOptions] = None,
  headers: Option[Map[String, String]] = None,
  modelProvider: Option[String] = None
)

object NamedProviderConfig:
  given Encoder[NamedProviderConfig] = deriveEncoder[NamedProviderConfig].mapJson(_.dropNullValues)

/**
 * A BYOK model definition served by a [[NamedProviderConfig]], sent in `inference.models`.
 * Select it with the canonical "provider/id" model ID.
 *
 * @param provider  Name of the [[NamedProviderConfig]] that serves this model
 * @param id        Provider-local model ID, unique within its provider
 * @param modelId   Well-known base model ID used for capability lookup; defaults to `id`
 * @param wireModel Model or deployment name sent to the provider API; defaults to `id`
 * @param name      Display name; defaults to "provider/id"
 */
case class ProviderModelConfig(
  provider: String,
  id: String,
  modelId: Option[String] = None,
  wireModel: Option[String] = None,
  name: Option[String] = None,
  maxPromptTokens: Option[Int] = None,
  maxContextWindowTokens: Option[Int] = None,
  maxOutputTokens: Option[Int] = None,
  capabilities: Option[Map[String, Json]] = None
)

object ProviderModelConfig:
  given Encoder[ProviderModelConfig] = deriveEncoder[ProviderModelConfig].mapJson(_.dropNullValues)

/**
 * A program's request for a secret or confirmation while a shell command runs.
 *
 * @param prompt    Prompt text the program printed; treat it as untrusted
 * @param inputKind "secret", "text", or "confirm"
 */
case class ShellAuthenticationRequest(
  requestId: String,
  program: String,
  prompt: String,
  inputKind: String,
  command: String = "",
  cwd: String = ""
)

/** Answer to a [[ShellAuthenticationRequest]]. */
sealed trait ShellAuthenticationResult

object ShellAuthenticationResult:
  /** Sends `value` to the program. */
  final case class Accept(value: String) extends ShellAuthenticationResult:
    override def toString: String = "Accept(value=***)"

  /** Declines the prompt. */
  case object Cancel extends ShellAuthenticationResult

/** Answers shell authentication prompts (`shellAuthentication.request`). */
type ShellAuthenticationHandler = (ShellAuthenticationRequest, String) => Future[ShellAuthenticationResult]

/** A memory the agent asked to store, after validation, secret filtering, and approval. */
case class StoredMemory(
  sessionId: String,
  subject: String,
  fact: String,
  citations: String,
  reason: String
)

/** Stores the memories the agent saves (`memoryStore.store`). */
type MemoryStoreHandler = StoredMemory => Future[Unit]

/** Network traffic scopes for `NetworkConfig.scope`. */
object NetworkScope:
  /** Requests made for sessions this client creates or resumes (the default). */
  val Connection = "connection"
  /** Also the runtime's shared background traffic; only one connection can hold it. */
  val Runtime    = "runtime"

/** Arguments of a `network.resolveProxy` request. */
case class NetworkResolveProxyRequest(url: String)

/** Arguments of a `network.authenticateNegotiate` request (`service/host[@REALM]` SPN). */
case class NetworkAuthenticateNegotiateRequest(spn: String)

/** Arguments of a `network.authenticateBasic` request; `realm` is untrusted text from the proxy. */
case class NetworkAuthenticateBasicRequest(
  proxy: String,
  realm: Option[String] = None,
  previousRejected: Boolean = false
)

/** Proxy credentials returned by a Basic authentication callback. */
case class NetworkBasicCredentials(username: Option[String] = None, password: Option[String] = None):
  override def toString: String = "NetworkBasicCredentials(username=***, password=***)"

/** Returns a PAC-style proxy list (for example "PROXY proxy:8080; DIRECT"), or None for default routing. */
type ProxyResolver = NetworkResolveProxyRequest => Future[Option[String]]

/** Returns a base64 SPNEGO token without the `Negotiate` prefix, or None when unavailable. */
type NegotiateAuthenticator = NetworkAuthenticateNegotiateRequest => Future[Option[String]]

/** Returns credentials for a proxy's Basic challenge, or None when unavailable. */
type BasicAuthenticator = NetworkAuthenticateBasicRequest => Future[Option[NetworkBasicCredentials]]

/**
 * Network callbacks through which the host takes over parts of the runtime's networking (proxy
 * resolution and proxy authentication). Registered with `network.setProvider` after the client
 * connects when at least one callback is set. Never log the tokens or passwords they return.
 *
 * @param scope Traffic the callbacks serve (see [[NetworkScope]]); the runtime default is "connection"
 */
case class NetworkConfig(
  scope: Option[String] = None,
  resolveProxy: Option[ProxyResolver] = None,
  authenticateNegotiate: Option[NegotiateAuthenticator] = None,
  authenticateBasic: Option[BasicAuthenticator] = None
):
  /** True when at least one callback is set. */
  def hasCallbacks: Boolean = resolveProxy.isDefined || authenticateNegotiate.isDefined || authenticateBasic.isDefined

/**
 * Data of a `tool.shell_output` session event: live, append-only output of a running shell tool call.
 *
 * @param sequence Zero-based publication sequence across all streams of the tool call
 * @param stream   "stdout", "stderr", or None (stdout)
 */
case class ToolShellOutputData(
  toolCallId: String,
  text: String,
  sequence: Long,
  stream: Option[String] = None
)

object ToolShellOutputData:
  /** The session event type carrying this data. */
  val EventType: String = SessionEventType.ToolShellOutput

  /** Reads the data of a `tool.shell_output` event, or None for other events. */
  def fromEvent(event: SessionEvent): Option[ToolShellOutputData] =
    if event.`type` != EventType then None
    else
      val c = event.data.hcursor
      Some(ToolShellOutputData(
        toolCallId = c.get[String]("toolCallId").getOrElse(""),
        text = c.get[String]("text").getOrElse(""),
        sequence = c.get[Long]("sequence").getOrElse(0L),
        stream = c.get[String]("stream").toOption
      ))

/**
 * The latest unresolved Policy Helper failure. Carried by `session.create` and `session.resume`
 * errors as `error.data.policyHelperFailure` and by the managed settings snapshot as
 * `policyHelperFailure`. Helper-authored text is untrusted plain text.
 *
 * @param category               Stable runtime classification, for example "timeout"
 * @param failureMode            Effective runtime behavior: "ignore" or "failClosed"
 * @param previousPolicyRetained True when an earlier successful helper-derived layer still contributes
 * @param reason                 Invocation reason, for example "sessionStart"
 */
case class PolicyHelperFailure(
  category: String,
  failureMode: String,
  message: String,
  previousPolicyRetained: Boolean,
  reason: String,
  authority: Option[String] = None,
  code: Option[String] = None,
  details: Option[List[Json]] = None,
  diagnostic: Option[String] = None,
  helpLink: Option[Json] = None,
  remediation: Option[String] = None,
  severity: Option[String] = None
)

object PolicyHelperFailure:
  /** Reads the failure carried by a failed `session.create` or `session.resume` request. */
  def fromError(error: Throwable): Option[PolicyHelperFailure] =
    Iterator.iterate(error)(_.getCause).takeWhile(_ != null)
      .collectFirst { case ex: JsonRpcException => ex }
      .flatMap(_.error.data)
      .flatMap(_.hcursor.downField("policyHelperFailure").focus)
      .flatMap(fromJson)

  /** Parses a failure from its wire shape, for example a managed settings snapshot's `policyHelperFailure`. */
  def fromJson(json: Json): Option[PolicyHelperFailure] =
    json.asObject.map { _ =>
      val c = json.hcursor
      PolicyHelperFailure(
        category = c.get[String]("category").getOrElse(""),
        failureMode = c.get[String]("failureMode").getOrElse(""),
        message = c.get[String]("message").getOrElse(""),
        previousPolicyRetained = c.get[Boolean]("previousPolicyRetained").getOrElse(false),
        reason = c.get[String]("reason").getOrElse(""),
        authority = c.get[String]("authority").toOption,
        code = c.get[String]("code").toOption,
        details = c.get[List[Json]]("details").toOption,
        diagnostic = c.get[String]("diagnostic").toOption,
        helpLink = c.downField("helpLink").focus.filter(_.isObject),
        remediation = c.get[String]("remediation").toOption,
        severity = c.get[String]("severity").toOption
      )
    }

/** Permission modes for `SessionConfig.permissionMode` and [[CopilotSession.setPermissionMode]]. */
object PermissionMode:
  /** Permission requests follow the normal approval flow. */
  val Manual   = "manual"
  /** Permission requests include an LLM safety recommendation. */
  val Assisted = "assisted"
  /** Tool, path, and URL permission requests are approved automatically. */
  val AllowAll = "allow-all"

/** Known values of [[PermissionModeResult.reason]]. */
object PermissionModeRefusalReason:
  /** Managed (enterprise) policy refused the requested mode. */
  val ManagedPolicy = "managed_policy"

/**
 * Result of a permission-mode change: whether it applied and the authoritative mode afterwards.
 *
 * @param reason Why the mode was refused, when known (see [[PermissionModeRefusalReason]])
 */
case class PermissionModeResult(
  success: Boolean,
  mode: Option[String],
  reason: Option[String] = None
)

// ============================================================================
// v3.1.0 feature types (parity with the Microsoft Copilot SDK 2.0.3-preview.0)
// ============================================================================

/**
 * Image support advertised by a `userInput.request` ([[UserInputRequest.imageAttachmentConstraints]]).
 * Absent (None) when the runtime does not accept images in the answer.
 *
 * @param allowedMimeTypes MIME types accepted by the request
 * @param maxBytesPerImage Maximum decoded byte length of each image
 * @param maxCount         Maximum number of images accepted in one answer
 */
case class UserInputImageAttachmentConstraints(
  allowedMimeTypes: List[String] = Nil,
  maxBytesPerImage: Long = 0L,
  maxCount: Int = 0
)

object UserInputImageAttachmentConstraints:
  given Encoder[UserInputImageAttachmentConstraints] = deriveEncoder
  given Decoder[UserInputImageAttachmentConstraints] = Decoder.instance { c =>
    if !c.value.isObject then Left(DecodingFailure("Expected an imageAttachmentConstraints object", c.history))
    else
      Right(UserInputImageAttachmentConstraints(
        allowedMimeTypes = c.get[List[String]]("allowedMimeTypes").getOrElse(Nil),
        maxBytesPerImage = c.get[Long]("maxBytesPerImage").getOrElse(0L),
        maxCount = c.get[Int]("maxCount").getOrElse(0)
      ))
  }

/**
 * An inline image attached to an ask_user answer ([[UserInputResponse.attachments]]). The wire
 * `type` is always "image"; the runtime enforces the advertised MIME types, size and count limits.
 *
 * @param data        Image bytes encoded as standard padded base64, without a data URL prefix
 * @param mimeType    MIME type of the image, matching an advertised allowed MIME type
 * @param description Optional description of the image
 * @param displayName Optional client-facing name of the image
 */
case class UserInputImageAttachment(
  data: String,
  mimeType: String,
  description: Option[String] = None,
  displayName: Option[String] = None
):
  /** The attachment's wire `type`, always "image". */
  def `type`: String = UserInputImageAttachment.Type

object UserInputImageAttachment:
  /** The attachment's wire `type`. */
  val Type: String = "image"

  given Encoder[UserInputImageAttachment] = Encoder.instance { a =>
    Json.obj(
      "type" -> Type.asJson,
      "data" -> a.data.asJson,
      "mimeType" -> a.mimeType.asJson,
      "description" -> a.description.asJson,
      "displayName" -> a.displayName.asJson
    ).dropNullValues
  }
  given Decoder[UserInputImageAttachment] = deriveDecoder

/**
 * Result of [[CopilotClient.mcpSecretsSave]].
 *
 * @param usedKeychain True when the OS keychain stored the credential, false when the runtime used
 *                     its file backend
 */
case class McpSecretsSaveResult(usedKeychain: Boolean)

object McpSecretsSaveResult:
  /** Parses an `mcp.secrets.save` result from its wire shape. */
  def fromJson(json: Json): McpSecretsSaveResult =
    McpSecretsSaveResult(usedKeychain = json.hcursor.get[Boolean]("usedKeychain").getOrElse(false))

/**
 * A user-scoped approval for one installed plugin extension. Pass `installationKey` back unchanged
 * to [[CopilotClient.extensionApprovalsRevoke]].
 *
 * @param extensionName     Stable extension identity, for example "plugin:plugin-name:extension-name"
 * @param pluginName        Name of the plugin that provides the extension
 * @param capabilities      Exact privileged capabilities the user approved
 * @param grantedAt         When the approval was granted (RFC 3339 timestamp)
 * @param installationKey   Opaque installation identity; pass it back unchanged to revoke
 * @param installationLabel Human-readable installation label
 */
case class PermissionsExtensionApproval(
  extensionName: String,
  pluginName: String,
  capabilities: List[String],
  grantedAt: String,
  installationKey: String,
  installationLabel: Option[String] = None
)

object PermissionsExtensionApproval:
  /** Parses an approval from its wire shape, or None when `json` is not an object. */
  def fromJson(json: Json): Option[PermissionsExtensionApproval] =
    json.asObject.map { _ =>
      val c = json.hcursor
      PermissionsExtensionApproval(
        extensionName = c.get[String]("extensionName").getOrElse(""),
        pluginName = c.get[String]("pluginName").getOrElse(""),
        capabilities = c.get[List[String]]("capabilities").getOrElse(Nil),
        grantedAt = c.get[String]("grantedAt").getOrElse(""),
        installationKey = c.get[String]("installationKey").getOrElse(""),
        installationLabel = c.get[String]("installationLabel").toOption
      )
    }

/**
 * Result of [[CopilotClient.extensionApprovalsGrant]].
 *
 * @param granted  Whether the pending request was eligible and persisted
 * @param approval The stored approval when it was persisted
 */
case class PermissionsExtensionApprovalsGrantResult(
  granted: Boolean,
  approval: Option[PermissionsExtensionApproval] = None
)

object PermissionsExtensionApprovalsGrantResult:
  /** Parses a `permissions.extensionApprovals.grant` result from its wire shape. */
  def fromJson(json: Json): PermissionsExtensionApprovalsGrantResult =
    val c = json.hcursor
    PermissionsExtensionApprovalsGrantResult(
      granted = c.get[Boolean]("granted").getOrElse(false),
      approval = c.downField("approval").focus.flatMap(PermissionsExtensionApproval.fromJson)
    )

/** Result of [[CopilotClient.extensionApprovalsList]]: every user-scoped plugin extension approval. */
case class PermissionsExtensionApprovalsListResult(approvals: List[PermissionsExtensionApproval])

object PermissionsExtensionApprovalsListResult:
  /** Parses a `permissions.extensionApprovals.list` result from its wire shape. */
  def fromJson(json: Json): PermissionsExtensionApprovalsListResult =
    PermissionsExtensionApprovalsListResult(
      json.hcursor.get[List[Json]]("approvals").getOrElse(Nil).flatMap(PermissionsExtensionApproval.fromJson)
    )

/**
 * Result of [[CopilotClient.extensionApprovalsRevoke]].
 *
 * @param revoked Whether a matching approval was revoked
 */
case class PermissionsExtensionApprovalsRevokeResult(revoked: Boolean)

object PermissionsExtensionApprovalsRevokeResult:
  /** Parses a `permissions.extensionApprovals.revoke` result from its wire shape. */
  def fromJson(json: Json): PermissionsExtensionApprovalsRevokeResult =
    PermissionsExtensionApprovalsRevokeResult(revoked = json.hcursor.get[Boolean]("revoked").getOrElse(false))

// ============================================================================
// v3.2.0 feature types (parity with the Microsoft Copilot SDK 2.0.3-preview.5)
// ============================================================================

/**
 * Extension discovery sources (`extensionSources`, a root-level session option). Only the set
 * members are sent; an unset member keeps the runtime's existing discovery. Selecting sources does
 * not enable extensions or grant trust.
 *
 * @param user    Discover personal extensions when true; exclude them when false
 * @param project Discover project extensions when true; exclude them when false
 * @param plugins Permit extensions from otherwise-active plugins (runtime default true); false
 *                excludes plugin extension processes
 */
case class ExtensionSources(
  user: Option[Boolean] = None,
  project: Option[Boolean] = None,
  plugins: Option[Boolean] = None
):
  /** Returns the wire shape with only the set members. */
  def toJson: Json = Json.obj(
    "user" -> user.asJson,
    "project" -> project.asJson,
    "plugins" -> plugins.asJson
  ).dropNullValues

/** Decisions a host policy pre-check can return ([[HostPolicyPreCheckResult.decision]]). */
object HostPolicyPreCheckDecision:
  /** Host policy settles the request as approved without prompting. */
  val Approve = "approve"
  /** The runtime continues through its normal Assisted Permissions flow. */
  val Defer = "defer"

/**
 * A `hostPolicy.preCheck` request from the runtime (experimental).
 *
 * @param permissionRequest The permission request being evaluated (same shape as
 *                          `permission.requested`'s `permissionRequest`)
 * @param promptRequest     The user-facing gate the host may settle (same shape as
 *                          `permission.requested`'s `promptRequest`)
 * @param agentMode         Agent mode captured for the request, when available
 * @param policyRevision    Live host policy revision whose decision the runtime will accept
 */
case class HostPolicyPreCheckRequest(
  sessionId: String,
  requestId: String,
  permissionRequest: Json,
  promptRequest: Json,
  agentMode: Option[String],
  policyRevision: Long
)

/**
 * The answer to a [[HostPolicyPreCheckRequest]].
 *
 * @param decision       [[HostPolicyPreCheckDecision.Approve]] or [[HostPolicyPreCheckDecision.Defer]]
 * @param policyRevision Policy revision used for the decision
 */
case class HostPolicyPreCheckResult(decision: String, policyRevision: Long)

/** Decides a host policy pre-check. It must not prompt or have side effects. */
type HostPolicyPreCheckHandler = HostPolicyPreCheckRequest => Future[HostPolicyPreCheckResult]

/**
 * Host policy pre-check (experimental): a non-prompting callback the runtime may consult before the
 * Assisted Permissions judge for eligible path, read, and custom-tool requests. "approve" lets the
 * request proceed; "defer" hands it to the normal Assisted Permissions flow.
 *
 * Never sent in the create/resume payload. After the session opens, the SDK calls
 * `session.permissions.getCapabilities` and, only when the runtime reports `hostPolicyPreCheck`,
 * declares the callback with `session.permissions.configure`. Re-supply it on every resume.
 * Unsupported and remote runtimes ignore it.
 *
 * @param policyRevision Host policy revision, from 0 through 2^53 - 1
 * @param onRequest      Decides each pre-check
 */
case class HostPolicyPreCheckOptions(policyRevision: Long, onRequest: HostPolicyPreCheckHandler):
  require(
    policyRevision >= 0 && policyRevision <= HostPolicyPreCheckOptions.MaxPolicyRevision,
    s"policyRevision must be between 0 and ${HostPolicyPreCheckOptions.MaxPolicyRevision}, got $policyRevision"
  )

object HostPolicyPreCheckOptions:
  /** Largest accepted policy revision (2^53 - 1). */
  val MaxPolicyRevision: Long = 9007199254740991L

/**
 * Result of [[CopilotSession.getPermissionCapabilities]] (`session.permissions.getCapabilities`,
 * experimental).
 *
 * @param assistedApproval   Whether LLM-assisted approval is enabled for this session
 * @param bypassPermissions  Whether managed policy currently permits unconditional approval
 * @param hostPolicyPreCheck Whether this local session supports `hostPolicy.preCheck`; None when not reported
 */
case class PermissionsCapabilities(
  assistedApproval: Boolean,
  bypassPermissions: Boolean,
  hostPolicyPreCheck: Option[Boolean] = None
)

object PermissionsCapabilities:
  /** Parses a `session.permissions.getCapabilities` result from its wire shape. */
  def fromJson(json: Json): PermissionsCapabilities =
    val c = json.hcursor
    PermissionsCapabilities(
      assistedApproval = c.get[Boolean]("assistedApproval").getOrElse(false),
      bypassPermissions = c.get[Boolean]("bypassPermissions").getOrElse(false),
      hostPolicyPreCheck = c.get[Boolean]("hostPolicyPreCheck").toOption
    )

/**
 * Host policy pre-check declaration for [[PermissionsConfigureParams.hostPolicyPreCheck]].
 *
 * @param enabled        Whether this connection declares the pre-check; false disables it
 * @param policyRevision Host policy revision, from 0 through 2^53 - 1
 */
case class PermissionsConfigureHostPolicyPreCheck(enabled: Boolean, policyRevision: Long)

/**
 * Parameters of [[CopilotSession.configurePermissions]] (`session.permissions.configure`,
 * experimental). Every field is optional and only the set fields are sent; an omitted field leaves
 * the runtime's value unchanged. Use the `Json` overload for fields not listed here.
 *
 * @param approveAllToolPermissionRequests Auto-approve tool permission requests without prompting
 * @param approveAllReadPermissionRequests Auto-approve path/URL read permission requests
 * @param assistedApprovalInstructions     Instructions appended to the assisted-approval judge's
 *                                         system prompt; empty clears them
 * @param hostPolicyPermissionHandler      Declares that this connection's permission handler applies
 *                                         non-human host policy
 * @param hostPolicyPreCheck               Declares (or disables) the host policy pre-check
 */
case class PermissionsConfigureParams(
  approveAllToolPermissionRequests: Option[Boolean] = None,
  approveAllReadPermissionRequests: Option[Boolean] = None,
  assistedApprovalInstructions: Option[String] = None,
  hostPolicyPermissionHandler: Option[Boolean] = None,
  hostPolicyPreCheck: Option[PermissionsConfigureHostPolicyPreCheck] = None
):
  /** Returns the wire shape with only the set fields (without `sessionId`). */
  def toJson: Json = Json.obj(
    "approveAllToolPermissionRequests" -> approveAllToolPermissionRequests.asJson,
    "approveAllReadPermissionRequests" -> approveAllReadPermissionRequests.asJson,
    "assistedApprovalInstructions" -> assistedApprovalInstructions.asJson,
    "hostPolicyPermissionHandler" -> hostPolicyPermissionHandler.asJson,
    "hostPolicyPreCheck" -> hostPolicyPreCheck.map { p =>
      Json.obj("enabled" -> p.enabled.asJson, "policyRevision" -> p.policyRevision.asJson)
    }.asJson
  ).dropNullValues
