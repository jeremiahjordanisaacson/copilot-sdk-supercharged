# Copilot Supercharged SDK for Crystal

A Crystal client library for programmatic control of GitHub Copilot CLI via JSON-RPC 2.0.

This SDK communicates with the Copilot CLI server using JSON-RPC 2.0 over stdio or TCP, with Content-Length header framing (LSP protocol style). It follows the same architecture as all other SDKs in this repository (see the [full list of supported languages](../README.md#available-sdks)).

## Installation

The SDK lives in the `crystal/` directory of this repository, so add it as a path dependency on a clone. The dependency key must match the shard's name (`copilot-sdk-supercharged`). In your `shard.yml`:

```yaml
dependencies:
  copilot-sdk-supercharged:
    path: ../copilot-sdk-supercharged/crystal
```

Then run:

```sh
shards install
```

Shards installs it as `lib/copilot-sdk-supercharged`, so require it as `require "copilot-sdk-supercharged/copilot_sdk"`.

## Quick Start

```crystal
require "copilot-sdk-supercharged/copilot_sdk"

# Create and start a client
client = CopilotSDK::CopilotClient.new(
  CopilotSDK::CopilotClientOptions.new(cli_path: "/usr/local/bin/copilot-cli")
)
client.start

# Create a session
session = client.create_session(
  CopilotSDK::SessionConfig.new(model: "gpt-4")
)

# Subscribe to events
session.on do |event|
  if content = event.assistant_message_content
    puts "Assistant: #{content}"
  end
end

# Send a message and wait for the response
result = session.send_and_wait(
  CopilotSDK::MessageOptions.new(prompt: "What is 2 + 2?")
)
puts result

# Clean up
session.destroy
client.stop
```

## Tool Progress, MCP Tool Deferral, and Extension Sources

Parity with the Microsoft Copilot SDK 2.0.3-preview.1 to preview.5. Custom tools, permission
prompts, elicitations, slash commands and MCP OAuth now use the protocol 4 event path (see
[Tools](#tools), [Permissions](#permissions) and
[Elicitation, Slash Commands, and MCP OAuth](#elicitation-slash-commands-and-mcp-oauth)).
Features marked experimental may change.

### Tool progress (experimental)

A tool handler can report progress while it runs with `invocation.report_progress(message)`.
It sends `session.tools.reportProgress` with the call's `requestId` (from the
`external_tool.requested` event, also in `invocation.request_id`), and the runtime turns each
report into a `tool.execution_progress` session event with the message verbatim in
`progressMessage` (`ToolExecutionProgressData.from_event(event)`: `tool_call_id`,
`progress_message`). Reporting is best-effort: failures, including runtimes without the method
(Copilot CLI 1.0.113 answers method-not-found), are ignored and never fail the tool call, and
calls made after the handler returned or after the session was released do nothing.

```crystal
encrypt = CopilotSDK::ToolDefinition.new("encrypt_string", "Encrypts a string",
  JSON.parse(%({"type":"object","properties":{"input":{"type":"string"}},"required":["input"]})),
  handler: ->(args : JSON::Any, invocation : CopilotSDK::ToolInvocation) {
    invocation.report_progress("encrypting")
    JSON::Any.new(args["input"].as_s.upcase)
  })

session.on(CopilotSDK::SessionEventTypes::TOOL_EXECUTION_PROGRESS) do |event|
  if progress = CopilotSDK::ToolExecutionProgressData.from_event(event)
    puts "#{progress.tool_call_id}: #{progress.progress_message}"
  end
end
```

### MCP tool deferral

`McpServerConfig#defer_tools` (`CopilotSDK::ToolDeferMode`, sent as `deferTools` only when set)
applies to local (stdio) and remote (http) servers: `Never` keeps the server's tools in the
model's initial tool list even when tool search is enabled, `Auto` lets the runtime defer them
behind tool search, and nil uses the runtime default.

```crystal
session = client.create_session(CopilotSDK::SessionConfig.new(mcp_servers: {
  "tickets" => CopilotSDK::McpServerConfig.new(CopilotSDK::McpServerType::Http,
    url: "https://mcp.example.com/tickets", defer_tools: CopilotSDK::ToolDeferMode::Never),
  "files" => CopilotSDK::McpServerConfig.new(CopilotSDK::McpServerType::Stdio,
    command: "mcp-files", defer_tools: CopilotSDK::ToolDeferMode::Auto),
}))
```

### Extension sources and host extension paths

`extension_sources` (`ExtensionSources.new(user:, project:, plugins:)`) selects extension
discovery sources and is sent as the root-level `extensionSources` with only the keys you set;
for example `plugins: false` excludes plugin extension processes. `extension_paths` supplies
standalone `extension.mjs`, `extension.cjs` or `extension.js` modules trusted by the host and is
sent as `extensionPaths` whenever you set it, including an empty array (on resume an empty array
removes the previously supplied paths). Both exist on `SessionConfig` and
`ResumeSessionConfig`. Neither enables extensions nor grants trust, relative paths resolve
against the session working directory, warm resumes cannot change the source overrides, and
both require a supporting runtime.

```crystal
session = client.create_session(CopilotSDK::SessionConfig.new(
  extension_sources: CopilotSDK::ExtensionSources.new(plugins: false),
  extension_paths: ["./extensions/audit/extension.mjs"],
))
```

### Host policy pre-check (experimental)

`host_policy_pre_check` (`HostPolicyPreCheckOptions.new(policy_revision, on_request)`, on
`SessionConfig` and `ResumeSessionConfig`) lets the host decide permission requests by policy
before the normal permission flow. It is never sent in the session payload: after
`session.create` / `session.resume` the client calls `session.permissions.getCapabilities` and,
only when the runtime reports `hostPolicyPreCheck: true`, enables the pre-check with
`session.permissions.configure`; errors from these calls are raised like any other
session-creation error. The runtime then sends `hostPolicy.preCheck` requests
(`HostPolicyPreCheckRequest`: `request_id`, `permission_request`, `prompt_request`,
`agent_mode`, `policy_revision`). The callback must decide without prompting or side effects:
`HostPolicyPreCheckResult.approve(revision)` lets the request proceed and
`HostPolicyPreCheckResult.defer(revision)` hands it to the normal Assisted Permissions flow. A
request for a session without a pre-check is answered with the JSON-RPC error -32600
`Host policy pre-check owner is unavailable`. Re-supply the option on resume; unsupported and
remote runtimes ignore it. `session.get_permission_capabilities` and
`session.configure_permissions(params)` (`PermissionsConfigureParams` or a raw hash) are also
available directly.

```crystal
pre_check = CopilotSDK::HostPolicyPreCheckOptions.new(1, ->(request : CopilotSDK::HostPolicyPreCheckRequest) {
  # allowed_by_policy? is your own check of request.permission_request (any JSON).
  if allowed_by_policy?(request.permission_request)
    CopilotSDK::HostPolicyPreCheckResult.approve(request.policy_revision)
  else
    CopilotSDK::HostPolicyPreCheckResult.defer(request.policy_revision)
  end
})
session = client.create_session(CopilotSDK::SessionConfig.new(host_policy_pre_check: pre_check))
```

### Runtime command catalog (experimental)

`client.list_commands(include_unavailable: true)` returns the runtime's slash command catalog
(`commands.list`) as a `CommandList` of `SlashCommandInfo` (`name`, `description`, `kind`,
`allow_during_agent_execution`, `display_name`, `aliases`, `input`, and more).
`include_unavailable` also lists commands that are unavailable before session creation and
`forge_agent_enabled` shows Forge chronicle choices; each key is sent only when set. This is the
server-scoped catalog, not the session-scoped `session.commands.list`.

### Context board consolidation prompt (experimental)

`client.get_context_board_consolidation_prompt` returns the runtime-owned instructions for an
agent that consolidates a session context board (`contextBoard.getConsolidationPrompt`).

### Event `occurredAt`

`SessionEvent#occurred_at` holds the envelope's `occurredAt` (ISO 8601) when present. For
copies of events recorded later, such as a sub-agent's event forwarded to its parent,
`timestamp` is when the copy was recorded and `occurred_at` is when the event originally
happened.

### Conformance client

[`conformance/`](conformance/README.md) holds a client that runs the shared protocol
conformance scenarios against the real Copilot CLI.

## What's New in v3.1.0

Parity with the Microsoft Copilot SDK 2.0.3-preview.0. The new client methods below call
server-scoped RPCs that require **Copilot CLI 1.0.116 or newer**; older CLIs answer with a
JSON-RPC method-not-found error, raised as `CopilotSDK::JsonRpcError` (`method_not_found?` is
true) like any other RPC error.

### MCP secret store

Save and delete legacy MCP configuration credentials in the runtime-owned secret store. The
secret value is never logged. Each method takes an optional `config_dir`.

```crystal
result = client.mcp_secrets_save("my-server-token", ENV["MY_SERVER_TOKEN"]) # mcp.secrets.save
puts result.used_keychain ? "Stored in the OS keychain" : "Stored in the file backend"

client.mcp_secrets_delete("my-server-token")  # mcp.secrets.delete
client.mcp_secrets_delete_server("my-server") # mcp.secrets.deleteServer: every credential indexed for the server
```

### Plugin extension approvals

Persist, list and revoke user-scoped approvals for installed plugin extensions
(`PermissionsExtensionApproval`: `extension_name`, `plugin_name`, `capabilities`, `granted_at`,
`installation_key`, `installation_label`). `extension_approvals_list` and
`extension_approvals_revoke` take an optional `session_id` to use an attached session's
configuration profile.

```crystal
# Persist a pending extension permission request before answering it normally.
grant = client.extension_approvals_grant(session.session_id, request_id)
if grant.granted && (approval = grant.approval)
  puts "Approved #{approval.extension_name}"
end

client.extension_approvals_list.approvals.each do |approval|
  client.extension_approvals_revoke(approval.extension_name, approval.installation_key)
end
```

### Ask-user image attachments

`SessionConfig#on_user_input_request` (and `ResumeSessionConfig#on_user_input_request`) answers
the agent's ask_user questions (`userInput.request`; the client sends
`interaction.requestUserInput`). When the runtime accepts images in the answer, the
`UserInputRequest` carries `image_attachment_constraints` (`allowed_mime_types`,
`max_bytes_per_image`, `max_count`); it is `nil` otherwise. The request also exposes
`request_id` and `meta` (the opaque `_meta` object) when sent. Answer with
`UserInputResponse.new(answer, was_freeform, attachments)`, where `attachments` is an array of
`UserInputImageAttachment` (base64 `data`, `mime_type`, optional `description` and
`display_name`; the wire `type` is always `"image"`) and is sent only when set. Image-only
answers use an empty `answer` with `was_freeform` true; the runtime enforces the limits.

```crystal
require "base64"

session = client.create_session(CopilotSDK::SessionConfig.new(
  on_user_input_request: ->(request : CopilotSDK::UserInputRequest) {
    constraints = request.image_attachment_constraints
    if constraints && constraints.allowed_mime_types.includes?("image/png")
      image = CopilotSDK::UserInputImageAttachment.new(
        data: Base64.strict_encode(File.read("screenshot.png")),
        mime_type: "image/png", display_name: "screenshot.png")
      CopilotSDK::UserInputResponse.new("", true, [image])
    else
      CopilotSDK::UserInputResponse.new("No screenshot available", true)
    end
  },
))
```

## What's New in v3.0.0

SDK protocol 4 support (the upstream SDK 2.0 wire format). **Requires Copilot CLI 1.0.113 or
newer**: `start` rejects older CLIs with
`SDK protocol version mismatch: SDK supports version 4, but server reports version N.`

Existing options keep working. You still pass the flat `SessionConfig` / `ResumeSessionConfig`
options; right before `session.create` / `session.resume` the client groups them into the
protocol 4 payload (`streaming` becomes `events.streaming`, `skill_directories` becomes
`skills.directories`, and so on). A legacy `provider` is sent as a `"default"` named provider
with `inference.defaultProvider = "default"` and Copilot API models disabled
(`github.capi.enabled = false`). A plain-string `system_message` is sent as
`{mode: "append", content: ...}`, `destroy` now sends `session.detach` (falling back to
`session.destroy`), messages go to `session.send`, events arrive through `session.event`, and
server requests are answered in their own fibers.

```crystal
require "copilot-sdk-supercharged/copilot_sdk"

client = CopilotSDK::CopilotClient.new(CopilotSDK::CopilotClientOptions.new(
  # Client info: sent as `clientInfo` on the `connect` handshake.
  client_info: CopilotSDK::ClientInfo.new(editor_name: "acme-portal", editor_version: "2.4.0"),
  # Client mode: ClientMode::CODING_AGENT (default) or ClientMode::EMPTY.
  mode: CopilotSDK::ClientMode::CODING_AGENT,
  # Network callbacks: `network.setProvider` is called after connecting.
  network: CopilotSDK::NetworkConfig.new(
    resolve_proxy: ->(url : String) { url.includes?("corp.example") ? "PROXY proxy.corp.example:8080" : nil },
  ),
))
client.start

hooks = CopilotSDK::SessionHooks.new(
  on_subagent_start: ->(input : CopilotSDK::SubagentStartHookInput, session_id : String) {
    CopilotSDK::SubagentStartHookOutput.new(additional_context: "Focus for #{input.agent_name}").as(CopilotSDK::SubagentStartHookOutput?)
  },
)

session = client.create_session(CopilotSDK::SessionConfig.new(
  # Named BYOK providers: select a registered model with "<provider>/<id>".
  model: "local/qwen3",
  providers: [CopilotSDK::NamedProviderConfig.new("local", "http://localhost:11434/v1",
    type: "openai", api_key_command: "op read op://dev/llm/api-key")],
  models: [CopilotSDK::ProviderModelConfig.new("local", "qwen3", max_output_tokens: 8192_i64)],
  default_provider: "local",
  capi: CopilotSDK::CapiSessionOptions.new(enabled: false),
  # Idempotent tools: `idempotent` is sent in tools.definitions[].
  tools: [CopilotSDK::ToolDefinition.new("lookup_ticket", "Look up a ticket", idempotent: true)],
  # Max output tokens override (`limits.max_output_tokens`).
  model_capabilities: CopilotSDK::ModelCapabilitiesOverride.new(
    limits: CopilotSDK::ModelLimitsOverride.new(max_output_tokens: 8192_i64)).to_h,
  # Memory store: answers `memoryStore.store` (sends state.hasMemoryStore).
  memory_config: CopilotSDK::MemoryConfiguration.new(
    store_memory: ->(memory : CopilotSDK::StoredMemory) { puts "remember #{memory.fact}"; nil }),
  working_directory: "/repo",
  name: "ticket-triage",
  ask_user_variant: CopilotSDK::AskUserVariant::ELICITATION,
  sandbox_config: CopilotSDK::SandboxConfig.new(enabled: true, allow_bypass: true),
  feature_flags: {"someRuntimeFlag" => true},
  allowed_models: ["local/qwen3", "gpt-5"],
  auth_client_id_metadata_url: "https://example.com/oauth/client.json",
  agent_directories: ["./.github/agents"],
  hook_directories: ["./.github/hooks"],
  trust_working_directory: CopilotSDK::WorkingDirectoryTrust::SESSION,
  image_generation: CopilotSDK::ImageGenerationConfig.new(enabled: true, save_to_disk: true),
  autopilot: CopilotSDK::AutopilotOptions.new(continuation_enabled: true, max_continues: 5),
  # Subagent lifecycle hooks (`subagentStart` / `subagentStop`).
  hooks: hooks,
  # Shell authentication: answers `shellAuthentication.request` prompts.
  on_shell_authentication_request: ->(request : CopilotSDK::ShellAuthenticationRequest) {
    request.input_kind == "confirm" ? CopilotSDK::ShellAuthenticationResponse.accept("yes") : CopilotSDK::ShellAuthenticationResponse.cancel
  },
))

# Shell output events (`tool.shell_output`).
session.on_shell_output { |chunk| print chunk.text; nil }

# Client turn ID, message source, and structured output.
answer = session.send_and_wait(CopilotSDK::MessageOptions.new(
  prompt: "Summarize open tickets",
  source: CopilotSDK::MessageSource.agent("triage"),
  response_schema: JSON.parse(%({"type":"object","properties":{"count":{"type":"integer"}}})),
  client_turn_id: "turn-42",
))

# Permission mode refusal reason.
result = session.set_permission_mode("allow-all")
if !result.success && result.reason == CopilotSDK::PermissionModeRefusalReason::MANAGED_POLICY
  puts "Managed policy keeps the current permission mode"
end

session.detach # session.detach: the on-disk state is kept

begin
  resumed = client.resume_session(CopilotSDK::ResumeSessionConfig.new(
    session.session_id,
    suppress_resume_event: true,
    allow_transcript_recovery: true,
    clear_default_provider: true,
  ))
  resumed.detach
rescue ex : CopilotSDK::CopilotError
  puts ex.message
end

client.clear_managed_settings_cache # managedSettings.clearCache
client.stop
```

GitHub token provider (answers `gitHubToken.getToken`; mutually exclusive with `github_token`),
Auto routing tier (the session model must be `auto`), and the managed-settings Policy Helper:

```crystal
session = client.create_session(CopilotSDK::SessionConfig.new(
  model: "auto",
  github_token_provider: ->(request : CopilotSDK::GitHubTokenRequest) {
    CopilotSDK::GitHubTokenResult.token(access_token: mint_token(request.host), expires_in: 7200)
  },
))
session.switch_auto_tier(CopilotSDK::AutoTier::EFFICIENCY) # session.model.switchAutoTier
session.recheck_policy_helper # session.managedSettings.recheckPolicyHelper
```

A Policy Helper failure during `create_session` / `resume_session` is available from the raised
`CopilotSDK::JsonRpcError` (`error.data.policyHelperFailure`):

```crystal
begin
  client.create_session(CopilotSDK::SessionConfig.new)
rescue ex : CopilotSDK::JsonRpcError
  if failure = ex.policy_helper_failure
    puts "#{failure.category}: #{failure.message}"
  end
end
```

Empty client mode: every session must set `available_tools` (`create_session` raises
otherwise), and the empty-mode defaults (no experimental mode, telemetry, persistent MCP tokens,
embeddings, cross-session store, memory, on-demand instructions, repository hooks, or host git
operations) are applied under your own values:

```crystal
minimal = CopilotSDK::CopilotClient.new(CopilotSDK::CopilotClientOptions.new(
  mode: CopilotSDK::ClientMode::EMPTY))
session = minimal.create_session(CopilotSDK::SessionConfig.new(available_tools: ["view", "grep"]))
```

New in this release:

- **Protocol 4 grouped payloads** (`CopilotSDK.group_session_params`), with
  `ResumeSessionConfig#suppress_resume_event` (alias `disable_resume`) and
  `allow_transcript_recovery` kept top level.
- **Named BYOK providers**: `providers`, `models`, `default_provider` (or
  `clear_default_provider: true` on resume), `capi` (which also carries the legacy
  `enable_web_socket_responses` option); legacy `provider` (`ProviderConfig`, including
  `api_key_command`).
- **Client mode**, **client info**, **network callbacks** (`NetworkConfig`), **shell
  authentication** (cancelled prompts resolve to cancel), **memory store**
  (`MemoryConfiguration#store_memory`), **shell output events**
  (`SessionEventTypes::TOOL_SHELL_OUTPUT`, `ToolShellOutputData`, `on_shell_output`),
  **idempotent tools** (`ToolDefinition#idempotent`, `ToolBuilder#idempotent`), **client turn
  ID**, **policy helper failure** (`JsonRpcError#policy_helper_failure`, `PolicyHelperFailure`),
  and **permission mode refusal reason** (`PermissionModeSetResult#reason`,
  `PermissionModeRefusalReason::MANAGED_POLICY`).
- **v2.6.0 parity**: `switch_auto_tier`, `ask_user_variant`, `github_token_provider`,
  `SandboxConfig#allow_bypass`, `feature_flags`, `detach`, `MessageSource`,
  `clear_managed_settings_cache`, `recheck_policy_helper`, `allowed_models`,
  `auth_client_id_metadata_url`, `ModelLimitsOverride#max_output_tokens`
  (`max_output_tokens`), `response_schema`, `agent_directories` / `hook_directories`,
  `trust_working_directory` (`"session"` or `"user"`, create only),
  `allow_transcript_recovery`, `ImageGenerationConfig#save_to_disk`,
  `AutopilotOptions#max_continues`, and `SessionHooks` with `on_subagent_start` /
  `on_subagent_stop` (other hooks via `SessionHooks#on(HookType, &block)`).
- `experimental_mode` is now sent as `experiments.enableExperimentalMode`, and
  `available_tools` is a new `SessionConfig` option.

### Known limitations

- The runtime-supervised AHP host (`startAhpHost`, `ahp.*` / `host.*` RPC families) is an
  experimental upstream surface that depends on the runtime's in-process hosting library; it
  is not available in this SDK.
- In-process native runtime hosting is not available: the client spawns the CLI over stdio or
  connects to `cli_url`. The `in_process` option is accepted but has no effect.
- `instructions` (a plain string, which collides with the protocol 4 `instructions` group),
  `agent_mode`, `response_format`, `request_headers`, and the legacy `elicitation_handler` and
  `mcp_auth_handler` flags on `SessionConfig` are passed through unchanged as top-level keys.
  Use `on_elicitation_request` and `CopilotClientOptions#on_mcp_auth_request` for the handlers.
- `github_token` on `CopilotClientOptions` is not yet passed to the spawned CLI; use the
  session-level `github_token` or `github_token_provider`.

## Connecting to an External Server

```crystal
client = CopilotSDK::CopilotClient.new(
  CopilotSDK::CopilotClientOptions.new(cli_url: "localhost:3000")
)
client.start
```

## Tools

Declare tools when you create (or resume) the session. Protocol 4 delivers each call as an
`external_tool.requested` session event: the session runs the tool's `handler` in its own fiber
and answers with `session.tools.handlePendingToolCall` (`result`, or `error` with the message
when the handler raises). A definition with a `handler` is sent with `hasHandler: true`. The
handler returns a string, a tool result object (for example
`JSON.parse(CopilotSDK::ToolResultObject.new("Sunny", "success").to_json)`), or any other JSON
value, which is sent as a string. Calls for tools this session has no handler for (another
client may own them), calls declared with `hasHandler: false`, and duplicates of a call in
flight are left alone; a call that `external_tool.completed` reports as finished before its
handler returns is not answered.

```crystal
weather = CopilotSDK::ToolDefinition.new("get_weather", "Get the current weather for a city",
  JSON.parse(%({"type":"object","properties":{"city":{"type":"string"}},"required":["city"]})),
  handler: ->(args : JSON::Any, invocation : CopilotSDK::ToolInvocation) {
    JSON::Any.new("Sunny, 72F in #{args["city"].as_s}")
  })

session = client.create_session(CopilotSDK::SessionConfig.new(
  tools: [weather],
  # Custom tools need a permission answer, see Permissions.
  on_permission_request: ->(request : CopilotSDK::PermissionRequest, _session_id : String) {
    CopilotSDK::PermissionRequestResult.approve_once
  },
))
```

The builder DSL attaches the handler to the definition, so `defn, _ = CopilotSDK.define_tool(...)`
can go straight into `SessionConfig#tools`. `session.add_tool(definition) { ... }` attaches a
handler to a tool declared without one; the runtime only calls tools declared at session
creation or resume.

## Streaming Events

Subscribe to specific event types for streaming responses:

```crystal
session.on("assistant.message_delta") do |event|
  if delta = event.delta_text
    print delta
  end
end

session.on("assistant.message") do |event|
  puts # newline after streaming
end
```

## Permissions

Set `on_permission_request` when you create (or resume) the session. It sends
`permissions.request: true`, and protocol 4 delivers each prompt as a `permission.requested`
session event: the session calls the handler and answers with
`session.permissions.handlePendingPermissionRequest`. Without a permission handler the runtime
cannot ask the app and denies custom tools. Requests already resolved by a hook are not
answered, and a raising handler answers `user-not-available`.

Answer with a protocol 4 decision: `PermissionRequestResult.approve_once`,
`.approve_for_session(approval = nil)`, `.reject(feedback = nil)` (feedback is sent to the
model), `.user_not_available`, or `.no_result` (send nothing), or set `kind` to a
`PermissionDecisionKind` value (`approve-for-location` also takes `approval` and
`location_key`). The legacy form still works and is mapped on the wire: `allowed: true` is sent
as `approve-once`, and `allowed: false` or a legacy denied kind (for example
`denied-interactively-by-user`) as `reject`; `reason` stays local. `PermissionRequest` carries
`kind` (for example `custom-tool`, `read`, `write`, `shell`, `url`, `mcp`), `request_id`,
`tool_call_id`, `details` (the full `permissionRequest`), `prompt_request`, and `resource` (the
command, file, path, URL or tool name; `action` repeats the kind).

```crystal
session = client.create_session(CopilotSDK::SessionConfig.new(
  on_permission_request: ->(request : CopilotSDK::PermissionRequest, _session_id : String) {
    if request.kind == "custom-tool" || request.kind == "read"
      CopilotSDK::PermissionRequestResult.approve_once
    else
      CopilotSDK::PermissionRequestResult.reject("Only reads are allowed")
    end
  },
))

# The built-in helpers keep working too.
session.on_permission do |request, session_id|
  CopilotSDK.approve_all_permissions(request, session_id)
end
```

`session.on_permission` replaces the handler later; the runtime only asks when the session was
created or resumed with `on_permission_request`.

## Elicitation, Slash Commands, and MCP OAuth

- **Elicitation.** `on_elicitation_request` (`ElicitationHandler`) sends
  `interaction.requestElicitation`. Each `elicitation.requested` event calls it with an
  `ElicitationRequest` (`message`, `mode`, `requested_schema`, `request_id`,
  `elicitation_source`, `url`, `meta`), and the session answers with
  `session.ui.handlePendingElicitation` (`ElicitationResult`: `action` `"accept"`, `"decline"`
  or `"cancel"`, optional `content` and `meta`). A raising handler answers `cancel`.
- **Slash commands.** `commands` (`CommandDefinition` with an optional `handler`) is sent as
  `interaction.commands`. Each `command.execute` event runs the command's handler with a
  `CommandContext` (`command`, `command_name`, `args`) and is answered with
  `session.commands.handlePendingCommand`, with `error` when the handler raises or
  `Unknown command: <name>` when no handler is registered for the command.
- **MCP OAuth.** `CopilotClientOptions#on_mcp_auth_request` (`McpAuthHandler`) registers
  interest in `mcp.oauth_required` for every session (`session.eventLog.registerInterest`) and
  answers those events with `session.mcp.oauth.handlePendingRequest`: the returned access token,
  or `cancelled` when it returns an empty string or raises.

```crystal
session = client.create_session(CopilotSDK::SessionConfig.new(
  on_elicitation_request: ->(request : CopilotSDK::ElicitationRequest) {
    CopilotSDK::ElicitationResult.new("accept", {"environment" => JSON::Any.new("staging")})
  },
  commands: [CopilotSDK::CommandDefinition.new("deploy", "Deploy the app",
    handler: ->(context : CopilotSDK::CommandContext) { puts "deploying #{context.args}"; nil })],
))
```

## Architecture

```
Your Application
       |
   CopilotClient (Crystal)
       | (JSON-RPC 2.0 over stdio or TCP)
   Copilot CLI Server
       |
   LLM Provider
```

The SDK uses Crystal's built-in concurrency model:
- **Fibers** for non-blocking I/O on the JSON-RPC read loop
- **Channels** for request/response matching with timeouts
- **Mutex** for thread-safe access to shared state
- **JSON::Serializable** for type-safe serialization

## API Reference

### CopilotClient

| Method | Description |
|--------|-------------|
| `#start` | Connect to the CLI server |
| `#stop` | Disconnect and clean up |
| `#create_session(config)` | Create a new conversation session |
| `#resume_session(config)` | Resume an existing session |
| `#get_status` | Get server status |
| `#get_auth_status` | Get authentication status |
| `#list_models` | List available models |
| `#list_sessions` | List active sessions |
| `#clear_managed_settings_cache` | Clear cached managed settings (`managedSettings.clearCache`) |
| `#mcp_secrets_save(secret_id, value, config_dir = nil)` | Save an MCP credential (`mcp.secrets.save`) |
| `#mcp_secrets_delete(secret_id, config_dir = nil)` | Delete an MCP credential (`mcp.secrets.delete`) |
| `#mcp_secrets_delete_server(server_name, config_dir = nil)` | Delete a server's MCP credentials (`mcp.secrets.deleteServer`) |
| `#extension_approvals_grant(session_id, request_id)` | Persist a pending plugin extension approval (`permissions.extensionApprovals.grant`) |
| `#extension_approvals_list(session_id = nil)` | List plugin extension approvals (`permissions.extensionApprovals.list`) |
| `#extension_approvals_revoke(extension_name, installation_key, session_id = nil)` | Revoke a plugin extension approval (`permissions.extensionApprovals.revoke`) |
| `#list_commands(include_unavailable = nil, forge_agent_enabled = nil)` | Runtime slash command catalog (`commands.list`, experimental) |
| `#get_context_board_consolidation_prompt` | Context board consolidation prompt (`contextBoard.getConsolidationPrompt`, experimental) |

### CopilotSession

| Method | Description |
|--------|-------------|
| `#send(options)` | Send a message (`session.send`) |
| `#send_and_wait(options)` | Send and wait for the final response |
| `#on(&block)` | Subscribe to all events |
| `#on(type, &block)` | Subscribe to a specific event type |
| `#on_shell_output(&block)` | Subscribe to `tool.shell_output` events |
| `#off(id)` | Unsubscribe a handler |
| `#add_tool(defn, &handler)` | Attach a handler to a declared tool (prefer `ToolDefinition#handler`) |
| `#define_tool(name, &block)` | Same, using the builder DSL |
| `#on_permission(&block)` | Replace the permission handler (set `on_permission_request` at creation) |
| `#get_permission_capabilities` | Permission capabilities (`session.permissions.getCapabilities`, experimental) |
| `#configure_permissions(params)` | Update permission settings (`session.permissions.configure`, experimental) |
| `#switch_auto_tier(tier)` | Change the Auto routing tier (`session.model.switchAutoTier`) |
| `#recheck_policy_helper` | Re-run the Policy Helper (`session.managedSettings.recheckPolicyHelper`) |
| `#set_permission_mode(mode)` | Set the permission mode (`session.permissions.setMode`) |
| `#detach` | Release the session, keeping its state (`session.detach`) |
| `#destroy` | Best-effort `detach` |

### Session Events

| Event Type | Description |
|------------|-------------|
| `assistant.message` | Final assistant message |
| `assistant.message_delta` | Streaming text delta |
| `assistant.reasoning` | Final reasoning content |
| `assistant.reasoning_delta` | Streaming reasoning delta |
| `session.idle` | Turn completed (`send_and_wait` returns) |
| `tool.shell_output` | Live shell output of a running tool |
| `tool.execution_progress` | Progress reported by a running tool (`ToolExecutionProgressData`) |
| `turn.end` | Turn completed (legacy) |
| `session.compaction_start` | Session compaction began |
| `session.compaction_complete` | Session compaction finished |

## Recent Features (v2.4–v2.5)

Recent upstream syncs added session and client options for parity with `@github/copilot-sdk`. Properties live on `SessionConfig`, `MessageOptions`, or `CopilotClientOptions` unless noted.

**v2.5 wave (`SessionConfig` unless noted):**

- **Reasoning effort** — `reasoning_effort` (e.g. `"minimal"`, `"low"`, `"medium"`, `"high"`, `"max"`).
- **Tool search** — `tool_search` (`JSON::Any`); discover tools on demand.
- **Session rewind** — `rewind_enabled`; roll the conversation back to an earlier turn.
- **Content exclusion** — `content_exclusion`; honor rules that hide files from the agent.
- **Additional directories** — `additional_directories`.
- **Disabled MCP servers** — `disabled_mcp_servers`.
- **GitHub MCP tool config** — `github_mcp_tool_config`.
- **Canvas provider** — `canvas_provider`.
- **Custom agents local-only** — `custom_agents_local_only`.
- **Experimental mode** — `experimental_mode`.
- **Permission decision context** — `PermissionRequestResult#decision_context`.
- **Agent factory args** — `AgentFactoryOptions#args_schema`.
- **Built-in plugin directories** — `CopilotClientOptions#builtin_plugin_directories`.
- **In-process FFI transport** — `CopilotClientOptions#in_process`.

**v2.4 wave:**

- **BYOK bearer token provider** — `CopilotClientOptions#bearer_token_provider` (`BearerTokenProvider`).
- **MCP OAuth token handler** — `CopilotClientOptions#on_mcp_auth_request` (`McpAuthHandler`).
- **Session citations** — `enable_citations`.
- **Excluded built-in agents** — `excluded_builtin_agents`.
- **Session spending limits** — `session_limits` (`SessionLimits#max_ai_credits`).
- **OTLP telemetry protocol** — `otlp_protocol`.
- **WebSocket transport** — `enable_web_socket_responses`.
- **Session memory** — `memory_config` (`MemoryConfiguration`).
- **Experiment assignments** — `exp_assignments`.
- **Message agent mode / display prompt** — `MessageOptions#agent_mode`, `MessageOptions#display_prompt`.
- **Tool defer loading** — `ToolDeferMode::Auto` / `ToolDeferMode::Never`.
- **System-message sections** — `SystemMessageSection::Preamble`, `SystemMessageSection::Preserve`.
- **Hook identifiers** — `HookType::PostToolUse`, `HookType::PreMcpToolCall`, `HookType::UserPromptTransformed`.
- **GitHub attachments** — `GitHubAttachmentType::GitHubCommit`, `GitHubAttachmentType::GitHubRepository`.

### Reasoning effort

```crystal
session = client.create_session(
  CopilotSDK::SessionConfig.new(
    model: "gpt-4o",
    reasoning_effort: "high",
  )
)
```

### Session rewind & additional directories

```crystal
session = client.create_session(
  CopilotSDK::SessionConfig.new(
    rewind_enabled: true,
    additional_directories: ["/repo/docs", "/repo/vendor"],
  )
)
```

### Content exclusion

```crystal
session = client.create_session(
  CopilotSDK::SessionConfig.new(content_exclusion: true)
)
```

### BYOK bearer token provider

```crystal
client = CopilotSDK::CopilotClient.new(
  CopilotSDK::CopilotClientOptions.new(
    bearer_token_provider: ->(args : JSON::Any) { fetch_token(args) },
  )
)
```

### Spending limits & citations

```crystal
session = client.create_session(
  CopilotSDK::SessionConfig.new(
    session_limits: CopilotSDK::SessionLimits.new(max_ai_credits: 5.0),
    enable_citations: true,
  )
)
```

### In-process transport

```crystal
client = CopilotSDK::CopilotClient.new(
  CopilotSDK::CopilotClientOptions.new(
    in_process: true,
    builtin_plugin_directories: ["./plugins"],
  )
)
```

## Development

```sh
# Install dependencies
shards install

# Run tests
crystal spec

# Format code
crystal tool format

# Lint with ameba
bin/ameba
```

## Cookbook

See the [cookbook/](cookbook/) directory for recipes:

- [Advanced Features](cookbook/advanced-features.md) - Agent mode, model selection, streaming
- [Error Handling](cookbook/error-handling.md) - Retry logic, timeouts, graceful shutdown
- [Multiple Sessions](cookbook/multiple-sessions.md) - Running parallel conversations
- [Persisting Sessions](cookbook/persisting-sessions.md) - Session state across restarts
- [Tools and Skills](cookbook/tools-and-skills.md) - Defining and composing tools
- [Fibers and Channels](cookbook/fibers-and-channels.md) - Crystal concurrency patterns

## License

MIT
