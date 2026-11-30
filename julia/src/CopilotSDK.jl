# --------------------------------------------------------------------------------------------
#  Copyright (c) Microsoft Corporation. All rights reserved.
# --------------------------------------------------------------------------------------------

"""
    CopilotSDK

Julia SDK for the GitHub Copilot CLI.

Communicates with the Copilot CLI server via JSON-RPC 2.0 over stdio or TCP,
using Content-Length header framing (LSP protocol style).

# Quick start

```julia
using CopilotSDK

client = CopilotClient(cli_path="/path/to/copilot-cli")
start!(client)

session = create_session(client;
    model="gpt-4",
    on_permission_request=approve_all,
)

on(session) do event
    if event.type == "assistant.message"
        println(get(event.data, "content", ""))
    end
end

send(session, "What is 2+2?")
sleep(5)

disconnect(session)
stop!(client)
```
"""
module CopilotSDK

using JSON3
using UUIDs
import Sockets

# Source files (order matters: types first, then transport, then higher-level)
include("types.jl")
include("jsonrpc.jl")
include("tools.jl")
include("session.jl")
include("client.jl")

# Public API
export CopilotClient, CopilotClientOptions, CopilotSession
export SessionConfig, SessionFsConfig, MessageOptions, SessionEvent
export Tool, ToolResult, ToolInvocation, ToolResultType, define_tool
export PermissionRequest, ServerStatus, AuthStatus, ModelInfo, SessionMetadata
export ExitPlanModeRequest, ExitPlanModeResult, TraceContext
export ConnectionState, LogLevel
export CanvasAction, CanvasDeclaration, CanvasOpenResponse
export CanvasHostCapabilities, CanvasHostContext, CanvasOpenContext, CanvasActionContext, CanvasLifecycleContext
export CloudSessionRepository, CloudSessionOptions
export SectionOverride, SystemMessageAppendConfig, SystemMessageReplaceConfig, SystemMessageCustomizeConfig
export UserInputRequest, UserInputResponse, ResponseFormat, ImageOptions
export start!, stop!, create_session, resume_session, get_status, get_models, list_sessions
export get_session_metadata, set_session_fs_provider
export on, send, send_and_wait, disconnect
export handle_exit_plan_mode, get_trace_context
export approve_all, deny_all, tool_to_wire

# Upstream-sync feature types & constants (parity with @github/copilot-sdk)
export SessionLimitsConfig, MemoryConfiguration, ProviderTokenArgs
export SystemMessageSection, GitHubAttachment, ToolDefer, CopilotRequestHandler
export TOOL_DEFER_EAGER, TOOL_DEFER_LAZY
export SYSTEM_MESSAGE_PREAMBLE, SYSTEM_MESSAGE_PRESERVE
export GITHUB_COMMIT_ATTACHMENT, GITHUB_REPOSITORY_ATTACHMENT
export GITHUB_PULL_REQUEST_ATTACHMENT, GITHUB_ISSUE_ATTACHMENT
export OTLP_PROTOCOL_GRPC, OTLP_PROTOCOL_HTTP

# v2.6.0 / v3.0.0 (SDK protocol 4) features
export SDK_PROTOCOL_VERSION, group_session_params
export ClientInfo, NetworkConfig, SandboxConfig, ImageGenerationConfig, AutopilotOptions
export ProviderConfig, NamedProviderConfig, ProviderModelConfig, GitHubTokenProviderArgs
export ShellAuthenticationRequest, StoredMemory, ShellOutputEventData
export PermissionModeSetResult, PolicyHelperFailure
export CLIENT_MODE_CODING_AGENT, CLIENT_MODE_EMPTY
export EVENT_TOOL_SHELL_OUTPUT, EVENT_TOOL_EXECUTION_PARTIAL_RESULT, EVENT_EXTERNAL_TOOL_REQUESTED
export PERMISSION_MODE_REFUSAL_MANAGED_POLICY
export MESSAGE_SOURCE_USER, MESSAGE_SOURCE_SYSTEM, message_source_agent
export detach_session, switch_auto_tier, get_managed_settings, recheck_policy_helper
export set_permission_mode, clear_managed_settings_cache, policy_helper_failure
export shell_output_event_data

# v3.1.0 features (parity with the Microsoft Copilot SDK 2.0.3-preview.0)
export UserInputImageAttachment, UserInputImageAttachmentConstraints
export McpSecretsSaveResult, PermissionsExtensionApproval, PermissionsExtensionApprovalsGrantResult
export PermissionsExtensionApprovalsListResult, PermissionsExtensionApprovalsRevokeResult
export mcp_secrets_save, mcp_secrets_delete, mcp_secrets_delete_server
export extension_approvals_grant, extension_approvals_list, extension_approvals_revoke

# v3.2.0 features (protocol 4 event dispatch; Microsoft Copilot SDK 2.0.3-preview.1 to preview.5)
export McpServerConfig, MCP_DEFER_TOOLS_AUTO, MCP_DEFER_TOOLS_NEVER
export CommandDefinition, CommandContext, ElicitationContext, ElicitationResult
export ExtensionSources, HostPolicyPreCheckOptions, HostPolicyPreCheckRequest, HostPolicyPreCheckResult
export HOST_POLICY_PRE_CHECK_APPROVE, HOST_POLICY_PRE_CHECK_DEFER
export report_progress, get_permission_capabilities, configure_permissions
export list_commands, get_context_board_consolidation_prompt

# Enum values & constants used by tests and consumers
export DISCONNECTED, CONNECTING, CONNECTED, CONNECTION_ERROR
export LOG_NONE, LOG_ERROR, LOG_WARNING, LOG_INFO, LOG_DEBUG, LOG_ALL
export LOG_LEVEL_STRINGS
export TOOL_SUCCESS, TOOL_FAILURE, TOOL_REJECTED, TOOL_DENIED, TOOL_TIMEOUT
export TOOL_RESULT_STRINGS

# Error types
export JsonRpcError, ProcessExitedError

end # module CopilotSDK
