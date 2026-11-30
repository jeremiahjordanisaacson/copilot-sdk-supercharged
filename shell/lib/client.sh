#!/usr/bin/env bash
# Copilot CLI SDK Client - Main entry point for the Shell/Bash Copilot SDK.
#
# This module provides functions for managing the connection to the Copilot CLI
# server and session management capabilities.
#
# Requires: json_rpc.sh, sdk_protocol_version.sh

# --- Client State ---
COPILOT_CLIENT_STATE="disconnected"  # disconnected | connecting | connected | error
COPILOT_CLIENT_CLI_PATH=""
COPILOT_CLIENT_LOG_LEVEL="info"

# --- Client Config Variables ---
# Path to the Copilot home directory (string, optional): passed to the CLI process as its
# COPILOT_HOME environment variable. When empty, the CLI gets the COPILOT_HOME exported when the
# SDK was sourced (if any); the same holds for COPILOT_GITHUB_TOKEN and COPILOT_AUTO_TIER below.
COPILOT_HOME=""
# TCP connection token for authenticated server connections (string, optional)
COPILOT_TCP_CONNECTION_TOKEN=""
# Client info (ClientInfo): identity of the integrating application (strings, optional).
# When at least one field is set, copilot_client_start sends a `connect` request with
# {"clientInfo":{"editorName","editorVersion","extensionName","extensionVersion"}}
# before the ping handshake (older CLIs without `connect` are tolerated).
COPILOT_CLIENT_INFO_APPLICATION_NAME=""
COPILOT_CLIENT_INFO_APPLICATION_VERSION=""
COPILOT_CLIENT_INFO_INTEGRATION_NAME=""
COPILOT_CLIENT_INFO_INTEGRATION_VERSION=""
# Client mode: "coding-agent" (default, CLI-like coding tools and defaults) or "empty".
# Empty mode is enforced by the SDK: every create/resume must set COPILOT_AVAILABLE_TOOLS,
# and restrictive defaults (no experimental mode, telemetry, embedding retrieval, cross-session
# store, memory, on-demand instruction discovery, repository hooks, or host git operations;
# in-memory OAuth and embedding storage) are applied under explicit options.
# "copilot-cli" is accepted as an alias of "coding-agent".
COPILOT_CLIENT_MODE="coding-agent"
# Network callbacks (function names). When any is set, copilot_client_start registers them
# with network.setProvider after the protocol handshake. Never log tokens or passwords.
#   my_resolve_proxy <request_json>          request: {"url"}
#       → echo a PAC-style proxy list (e.g. "PROXY proxy.example:8080; DIRECT"), or nothing
#   my_authenticate_negotiate <request_json> request: {"spn"}
#       → echo a base64 SPNEGO token (without the "Negotiate " prefix), or nothing
#   my_authenticate_basic <request_json>     request: {"proxy","realm","previousRejected"}
#       → echo {"username":"...","password":"..."}, or nothing
# COPILOT_NETWORK_SCOPE: "connection" (default) or "runtime".
COPILOT_NETWORK_SCOPE=""
COPILOT_NETWORK_RESOLVE_PROXY=""
COPILOT_NETWORK_AUTHENTICATE_NEGOTIATE=""
COPILOT_NETWORK_AUTHENTICATE_BASIC=""
# PolicyHelperFailure (JSON object) carried by the last failed create/resume, or empty.
COPILOT_POLICY_HELPER_FAILURE=""

# --- Session Config Variables ---
# Set these before calling copilot_client_create_session to include in the payload.
# Server-wide idle timeout for sessions in seconds (integer, optional)
COPILOT_SESSION_IDLE_TIMEOUT_SECONDS=""
# Alias: idle_timeout (seconds) for session inactivity before auto-close
COPILOT_IDLE_TIMEOUT=""
# Elicitation handler callback function name (optional)
# When set, the client calls this function to handle elicitation requests from the server.
COPILOT_ELICITATION_HANDLER=""
# Custom HTTP headers for outbound model requests (JSON object string, optional)
# Example: '{"X-Custom":"value"}'
COPILOT_REQUEST_HEADERS=""
# List of skill names to preload (JSON array string, optional)
# Example: '["skill1","skill2"]'
COPILOT_AGENT_SKILLS=""
# Model capabilities overrides (JSON object string, optional)
COPILOT_MODEL_CAPABILITIES=""
# Auto-discover MCP server configs (boolean string: "true"/"false", optional, default: false)
COPILOT_ENABLE_CONFIG_DISCOVERY=""
# Include sub-agent streaming events (boolean string: "true"/"false", optional, default: true)
COPILOT_INCLUDE_SUB_AGENT_STREAMING_EVENTS=""
# MCP servers config (JSON object string, optional)
# Example: '{"myserver":{"tools":["*"],"command":"npx","args":["-y","my-mcp-server"]}}'
# For local/stdio servers, include: tools, command, args, and optionally type, timeout, env, cwd
# For remote HTTP/SSE servers, include: tools, type ("http"/"sse"), url, and optionally timeout, headers
COPILOT_MCP_SERVERS=""
# GitHub token for authentication (string, optional)
# When set, overrides the client-level token for this session only. This option is not the
# CLI's COPILOT_GITHUB_TOKEN environment variable: one exported when the SDK was sourced is still
# passed to the CLI process while this option is empty.
COPILOT_GITHUB_TOKEN=""

# Instruction directories (JSON array string of directory paths, optional)
# Example: '["./instructions","/etc/copilot/instructions"]'
COPILOT_INSTRUCTION_DIRECTORIES=""

# Excluded built-in tools (JSON array string, optional)
# Example: '["view","edit"]'
COPILOT_EXCLUDED_TOOLS=""
# Available/allowed tools (JSON array string, optional; takes precedence over excluded_tools)
# Example: '["grep","glob"]'
COPILOT_AVAILABLE_TOOLS=""
# Commands (JSON array string of {name, description} objects, optional)
# Example: '[{"name":"deploy","description":"Deploy to prod"}]'
COPILOT_COMMANDS=""

# --- Upstream-sync Session Config (parity with @github/copilot-sdk) ---
# Enable inline source citations in assistant responses (boolean string "true"/"false", optional)
COPILOT_ENABLE_CITATIONS=""
# Built-in agents to exclude from this session (JSON array string, optional)
# Example: '["copilot-code-review"]'
COPILOT_EXCLUDED_BUILTIN_AGENTS=""
# Per-session spending limits as a JSON object (SessionLimitsConfig, optional)
# Example: '{"maxAiCredits":100}'
COPILOT_SESSION_LIMITS=""
# Convenience: cap AI-credit spend; folded into sessionLimits as {"maxAiCredits":N}
COPILOT_MAX_AI_CREDITS=""
# Persistent session memory (MemoryConfiguration); enable with "true"/"false" (optional)
COPILOT_MEMORY_ENABLED=""
# OTLP telemetry export protocol, e.g. "grpc" or "http/protobuf" (string, optional)
COPILOT_OTLP_PROTOCOL=""
# Stream model responses over a WebSocket transport (boolean string "true"/"false", optional)
COPILOT_ENABLE_WEB_SOCKET_RESPONSES=""
# Experiment assignment overrides (JSON object string, optional)
# Example: '{"my-experiment":"treatment"}'
COPILOT_EXP_ASSIGNMENTS=""
# --- Second upstream-sync batch (2026-08 parity with @github/copilot-sdk) ---
# Reasoning effort control (string: minimal|low|medium|high|max, optional)
COPILOT_REASONING_EFFORT=""
# Enable session rewind (boolean string "true"/"false", optional)
COPILOT_REWIND_ENABLED=""
# Additional session directories (JSON array string, optional)
COPILOT_ADDITIONAL_DIRECTORIES=""
# MCP server names to disable (JSON array string, optional)
COPILOT_DISABLED_MCP_SERVERS=""
# GitHub MCP tool configuration (JSON object string, optional)
COPILOT_GITHUB_MCP_TOOL_CONFIG=""
# Canvas provider config (JSON object string or provider name, optional)
COPILOT_CANVAS_PROVIDER=""
# Restrict custom agents to locally-defined agents only (boolean string, optional)
COPILOT_CUSTOM_AGENTS_LOCAL_ONLY=""
# Built-in plugin directories (JSON array string, optional)
COPILOT_BUILTIN_PLUGIN_DIRECTORIES=""
# Agent-factory authoring args schema (JSON object string, optional)
COPILOT_ARGS_SCHEMA=""
# Permission decision context (JSON object string, optional)
COPILOT_DECISION_CONTEXT=""
# Tool search configuration (JSON object string or boolean, optional)
COPILOT_TOOL_SEARCH=""
# Use the in-process FFI transport (boolean string "true"/"false", optional)
COPILOT_IN_PROCESS=""
# Enable experimental mode (boolean string "true"/"false", optional)
COPILOT_EXPERIMENTAL_MODE=""
# Enable content exclusion (boolean string "true"/"false", optional)
COPILOT_CONTENT_EXCLUSION=""
# User-prompt-transformed hook function name (optional).
# When set, session.create signals userPromptTransformed=true. Convention:
#   copilot_on_user_prompt_transformed <context_json>  → echoes JSON result
COPILOT_ON_USER_PROMPT_TRANSFORMED=""
# MCP OAuth host token handler function name (optional).
# When set, session.create signals mcpAuthHandler=true so the runtime routes
# MCP OAuth token requests to this handler. Convention:
#   copilot_on_mcp_auth_request <context_json>  → echoes JSON token result
COPILOT_ON_MCP_AUTH_REQUEST=""

# --- v2.6.0 upstream-sync Session Config (parity with @github/copilot-sdk) ---
# Unless noted, these apply to both copilot_client_create_session and
# copilot_client_resume_session. Unset (empty) values are not sent.
# Auto routing tier, experimental (string: efficiency|balance|intelligence|fast).
# Sent inside "capi" together with COPILOT_ENABLE_WEB_SOCKET_RESPONSES.
COPILOT_AUTO_TIER=""
# Ask-user tool variant (string: legacy|elicitation)
COPILOT_ASK_USER_VARIANT=""
# GitHub token provider function name (mutually exclusive with COPILOT_GITHUB_TOKEN).
# The runtime calls back with gitHubToken.getToken; the SDK invokes:
#   my_github_token_provider <args_json>  → echoes JSON result
#   args_json: {"host":"github.com","sessionId":"..."|null,"reason":"initial"|"refresh"}
#   result:    {"kind":"token","accessToken":"...","tokenType":"...","expiresIn":3600}
#              or {"kind":"cancelled"}
COPILOT_GITHUB_TOKEN_PROVIDER=""
# Sandbox configuration (JSON object string, e.g. from copilot_sandbox_config)
COPILOT_SANDBOX_CONFIG=""
# Runtime feature flags (JSON object string of booleans; sent whenever set, even '{}')
COPILOT_FEATURE_FLAGS=""
# Model allowlist (JSON array string)
COPILOT_ALLOWED_MODELS=""
# OAuth client ID metadata document URL (string)
COPILOT_AUTH_CLIENT_ID_METADATA_URL=""
# Session name (string; create only)
COPILOT_SESSION_NAME=""
# Custom agent directories / hook directories (JSON array strings)
COPILOT_AGENT_DIRECTORIES=""
COPILOT_HOOK_DIRECTORIES=""
# Whether a human user is present (boolean string "true"/"false")
COPILOT_INTERACTIVE_USER=""
# Managed settings to ignore (JSON array string)
COPILOT_EXCLUDED_MANAGED_SETTINGS=""
# Enforce managed model defaults (boolean string "true"/"false")
COPILOT_ENFORCE_MANAGED_MODEL_DEFAULTS=""
# Working-directory trust scope (string: session|user; create only)
COPILOT_TRUST_WORKING_DIRECTORY=""
# Re-read custom instructions (boolean string "true"/"false"; create only)
COPILOT_REFRESH_CUSTOM_INSTRUCTIONS=""
# Allow recovering a damaged transcript (boolean string "true"/"false"; resume only)
COPILOT_ALLOW_TRANSCRIPT_RECOVERY=""
# Image generation config (JSON object string, e.g. from copilot_image_generation_config)
COPILOT_IMAGE_GENERATION=""
# Autopilot options (JSON object string, e.g. from copilot_autopilot_options)
COPILOT_AUTOPILOT=""
# BYOK provider config (JSON object string, e.g. from copilot_provider_config). Sent as the
# named "default" connection (inference.providers) with Copilot API models disabled, which
# preserves the v1 single-provider behavior on SDK protocol 4.
COPILOT_PROVIDER=""

# --- v3.0.0 (SDK protocol 4) Session Config ---
# Unless noted, these apply to both copilot_client_create_session and
# copilot_client_resume_session. Unset (empty) values are not sent.
# Named BYOK provider connections (JSON array string of NamedProviderConfig objects, e.g. built
# with copilot_named_provider_config). Select a registered model with "<provider>/<id>".
COPILOT_PROVIDERS=""
# BYOK model definitions (JSON array string of ProviderModelConfig objects, e.g. built with
# copilot_provider_model_config)
COPILOT_MODELS=""
# Default connection for unqualified model aliases (string). The literal "null" sends JSON
# null, which clears a saved default provider on resume.
COPILOT_DEFAULT_PROVIDER=""
# Built-in Copilot API options (JSON object string, e.g. '{"enabled":false}' for a
# BYOK-only catalog). Merged with COPILOT_AUTO_TIER / COPILOT_ENABLE_WEB_SOCKET_RESPONSES.
COPILOT_CAPI=""
# Custom tool definitions (JSON array string of tool definitions, normally built with
# copilot_register_tool, which also registers the handler that answers the tool's calls)
COPILOT_TOOLS=""
# Shell authentication handler function name. When set, create/resume request shell
# authentication and shellAuthentication.request is answered by:
#   my_shell_auth_handler <request_json>
#       request: {"sessionId","requestId","program","prompt","inputKind","command","cwd"}
#                (inputKind: "secret" | "text" | "confirm"; answer "yes" to confirm)
#       → echo {"action":"accept","value":"..."} or {"action":"cancel"}
# Any other output, or a failing handler, cancels the prompt. Never log the answer.
COPILOT_SHELL_AUTHENTICATION_HANDLER=""
# Memory store handler function name. When set, create/resume declare an app memory store and
# memoryStore.store requests are answered by:
#   my_memory_store <memory_json>   memory: {"sessionId","subject","fact","citations","reason"}
#       → exit 0 once the memory is stored (a non-zero exit fails the store_memory tool call)
COPILOT_MEMORY_STORE_HANDLER=""
# Permission handler function name. When set, create/resume request permission prompts, which
# arrive as permission.requested events during send_and_wait and are answered by:
#   my_permission_handler <permission_request_json>
#       request: {"kind":"shell"|"write"|"read"|"mcp"|"url"|"custom-tool"|..., "toolCallId", ...}
#       → echo a decision (see copilot_permission_decision_json), for example "approve",
#         "deny", or {"kind":"reject","feedback":"..."}
# Without a handler the runtime denies operations that need approval, including custom tools
# not registered with skip_permission (see copilot_approve_all / copilot_deny_all).
COPILOT_PERMISSION_HANDLER=""

# --- v3.1.0 Session Config (parity with the Microsoft Copilot SDK 2.0.3-preview.0) ---
# User input handler function name (the ask_user tool). When set, create/resume request user
# input and userInput.request is answered by:
#   my_user_input_handler <request_json>
#       request: {"sessionId","question","choices"?,"allowFreeform"?,"requestId"?,
#                 "imageAttachmentConstraints"?,"_meta"?}
#                imageAttachmentConstraints ({"allowedMimeTypes","maxBytesPerImage","maxCount"})
#                is present only when the runtime accepts images in the answer
#       → echo a UserInputResponse JSON (see copilot_user_input_response), for example
#         {"answer":"yes","wasFreeform":false}; any other output is sent as a freeform answer
# A failing handler fails the ask_user tool call.
COPILOT_USER_INPUT_HANDLER=""

# --- v3.2.0 Session Config (Microsoft Copilot SDK 2.0.3-preview.1 to preview.5) ---
# Session working directory (string, optional; wire: workingDirectory). The runtime uses the
# CLI process's directory when unset.
COPILOT_WORKING_DIRECTORY=""
# Extension discovery sources (JSON object string with optional "user", "project", and
# "plugins" booleans; only set keys are sent; wire: extensionSources), for example
# '{"plugins":false}' to exclude plugin extension processes. Selecting sources does not enable
# extensions or grant trust; a warm resume cannot change source overrides.
COPILOT_EXTENSION_SOURCES=""
# Standalone extension modules trusted by the host (JSON array string of extension.mjs,
# extension.cjs, or extension.js paths; relative paths resolve against the session working
# directory; wire: extensionPaths). Sent whenever set, including '[]' (on resume an empty list
# removes the previously supplied entries).
COPILOT_EXTENSION_PATHS=""

# --- MCP Tool Deferral Constants (deferTools) ---
# Set MCP_DEFER_TOOLS before copilot_mcp_stdio_config / copilot_mcp_http_config:
COPILOT_MCP_DEFER_TOOLS_AUTO="auto"    # the runtime may defer the server's tools behind tool search
COPILOT_MCP_DEFER_TOOLS_NEVER="never"  # keep them in the model's initial tool list

# --- Runtime Command Catalog / Context Board Results (experimental) ---
# JSON array of SlashCommandInfo objects from the last copilot_client_list_commands.
COPILOT_COMMANDS_CATALOG=""
# Prompt text from the last copilot_client_get_context_board_consolidation_prompt.
COPILOT_CONTEXT_BOARD_PROMPT=""

# --- MCP Secret Store / Plugin Extension Approval Results ---
# "true" when the last copilot_client_mcp_secrets_save stored the credential in the OS
# keychain, "false" when the runtime used its file backend.
COPILOT_MCP_SECRETS_USED_KEYCHAIN=""
# Result JSON of the last copilot_client_extension_approvals_grant:
# {"granted":true|false,"approval"?:<PermissionsExtensionApproval>} (see types.sh).
COPILOT_EXTENSION_APPROVALS_GRANT_RESULT=""
# JSON array of PermissionsExtensionApproval objects from the last
# copilot_client_extension_approvals_list.
COPILOT_EXTENSION_APPROVALS=""
# "true" when the last copilot_client_extension_approvals_revoke removed an approval.
COPILOT_EXTENSION_APPROVAL_REVOKED=""

# --- GitHub Token Provider Registry (client-level) ---
# Newline-separated "registration_id|function_name|session_id" records used to answer
# gitHubToken.getToken requests. Cleared by copilot_client_stop.
COPILOT_GITHUB_TOKEN_PROVIDER_REGISTRY=""
# Registration ID generated by the last create/resume that used a token provider.
COPILOT_GITHUB_TOKEN_REGISTRATION_ID=""
_COPILOT_GITHUB_TOKEN_REGISTRATION_COUNTER=0

# --- Session Filesystem Config ---
# Session filesystem configuration (JSON object string, optional)
# Example: '{"initialCwd":"/home/user/project","sessionStatePath":"/tmp/state","conventions":"posix"}'
COPILOT_SESSION_FS=""
# Session filesystem provider RPC registration fields (optional)
# When COPILOT_SESSION_FS_INITIAL_CWD is set, sessionFs.setProvider is called after connect.
COPILOT_SESSION_FS_INITIAL_CWD=""
COPILOT_SESSION_FS_STATE_PATH=""
COPILOT_SESSION_FS_CONVENTIONS=""

# Session Filesystem Provider:
# To implement a session filesystem provider in Shell, define the following
# functions and set COPILOT_SESSION_FS_PROVIDER="custom":
#
#   copilot_session_fs_read_file       <session_id> <path>             → stdout: file content
#   copilot_session_fs_write_file      <session_id> <path> <content>   → exit 0
#   copilot_session_fs_append_file     <session_id> <path> <content>   → exit 0
#   copilot_session_fs_exists          <session_id> <path>             → exit 0 (exists) / exit 1 (not)
#   copilot_session_fs_stat            <session_id> <path>             → stdout: JSON SessionFsFileInfo
#   copilot_session_fs_mkdir           <session_id> <path> [recursive] → exit 0
#   copilot_session_fs_readdir         <session_id> <path>             → stdout: newline-separated names
#   copilot_session_fs_readdir_types   <session_id> <path>             → stdout: JSON array of FileInfo
#   copilot_session_fs_rm              <session_id> <path> [recursive] → exit 0
#   copilot_session_fs_rename          <session_id> <old> <new>        → exit 0
COPILOT_SESSION_FS_PROVIDER=""

# --- MCP Server Config Helpers ---

# Build a local/stdio MCP server config JSON.
#
# Arguments:
#   $1 - command (required)
#   $2 - args as JSON array string (default: "[]")
#   $3 - tools as JSON array string (default: '["*"]')
#
# Optional env vars to set before calling:
#   MCP_TYPE    - "local" or "stdio" (default: "local")
#   MCP_TIMEOUT - timeout in ms
#   MCP_ENV     - JSON object of env vars
#   MCP_CWD     - working directory
#   MCP_DEFER_TOOLS - "never" (keep the server's tools in the model's initial tool list even
#                 when tool search is enabled) or "auto" (let the runtime defer them behind
#                 tool search); unset uses the runtime default (wire: deferTools)
#
# Outputs the JSON object to stdout.
copilot_mcp_stdio_config() {
    local command="$1"
    local mcp_args="${2:-[]}"
    local mcp_tools="${3:-[\"*\"]}"

    local json
    json=$(jq -c -n \
        --arg cmd "$command" \
        --argjson args "$mcp_args" \
        --argjson tools "$mcp_tools" \
        '{"command":$cmd,"args":$args,"tools":$tools}')

    if [[ -n "${MCP_TYPE:-}" ]]; then
        json=$(echo "$json" | jq -c --arg t "$MCP_TYPE" '. + {"type":$t}')
    fi
    if [[ -n "${MCP_TIMEOUT:-}" ]]; then
        json=$(echo "$json" | jq -c --argjson t "$MCP_TIMEOUT" '. + {"timeout":$t}')
    fi
    if [[ -n "${MCP_ENV:-}" ]]; then
        json=$(echo "$json" | jq -c --argjson e "$MCP_ENV" '. + {"env":$e}')
    fi
    if [[ -n "${MCP_CWD:-}" ]]; then
        json=$(echo "$json" | jq -c --arg c "$MCP_CWD" '. + {"cwd":$c}')
    fi
    if [[ -n "${MCP_DEFER_TOOLS:-}" ]]; then
        json=$(echo "$json" | jq -c --arg d "$MCP_DEFER_TOOLS" '. + {"deferTools":$d}')
    fi

    echo "$json"
}

# Build a remote HTTP/SSE MCP server config JSON.
#
# Arguments:
#   $1 - url (required)
#   $2 - type: "http" or "sse" (default: "http")
#   $3 - tools as JSON array string (default: '["*"]')
#
# Optional env vars to set before calling:
#   MCP_TIMEOUT - timeout in ms
#   MCP_HEADERS - JSON object of HTTP headers
#   MCP_DEFER_TOOLS - "never" or "auto" (see copilot_mcp_stdio_config; wire: deferTools)
#
# Outputs the JSON object to stdout.
copilot_mcp_http_config() {
    local url="$1"
    local mcp_type="${2:-http}"
    local mcp_tools="${3:-[\"*\"]}"

    local json
    json=$(jq -c -n \
        --arg url "$url" \
        --arg type "$mcp_type" \
        --argjson tools "$mcp_tools" \
        '{"url":$url,"type":$type,"tools":$tools}')

    if [[ -n "${MCP_TIMEOUT:-}" ]]; then
        json=$(echo "$json" | jq -c --argjson t "$MCP_TIMEOUT" '. + {"timeout":$t}')
    fi
    if [[ -n "${MCP_HEADERS:-}" ]]; then
        json=$(echo "$json" | jq -c --argjson h "$MCP_HEADERS" '. + {"headers":$h}')
    fi
    if [[ -n "${MCP_DEFER_TOOLS:-}" ]]; then
        json=$(echo "$json" | jq -c --arg d "$MCP_DEFER_TOOLS" '. + {"deferTools":$d}')
    fi

    echo "$json"
}

# --- Client Functions ---

# Start the Copilot CLI client.
#
# Spawns the CLI server process and verifies the protocol version.
#
# Arguments:
#   $1 - Path to the copilot CLI binary (default: $COPILOT_CLI_PATH, else "copilot" from PATH)
#   $2 - Log level (default: "info")
#
# Returns 0 on success, 1 on failure.
copilot_client_start() {
    local cli_path="${1:-${COPILOT_CLI_PATH:-copilot}}"
    local log_level="${2:-info}"

    if [[ "$COPILOT_CLIENT_STATE" == "connected" ]]; then
        echo "Client is already connected." >&2
        return 0
    fi

    if [[ "$(_copilot_client_mode)" == "invalid" ]]; then
        echo "ERROR: Invalid COPILOT_CLIENT_MODE \"${COPILOT_CLIENT_MODE}\": expected \"coding-agent\" or \"empty\"" >&2
        return 1
    fi

    COPILOT_CLIENT_STATE="connecting"
    COPILOT_CLIENT_CLI_PATH="$cli_path"
    COPILOT_CLIENT_LOG_LEVEL="$log_level"

    # Start the JSON-RPC transport with the CLI process
    local extra_args=()
    if [[ "${COPILOT_REMOTE:-}" == "true" ]]; then
        extra_args+=("--remote")
    fi
    if ! copilot_jsonrpc_start "$cli_path" "--log-level" "$log_level" "${extra_args[@]}"; then
        COPILOT_CLIENT_STATE="error"
        echo "ERROR: Failed to start Copilot CLI process" >&2
        return 1
    fi

    # Declare the integrating application's identity (connect handshake) before ping
    if ! _copilot_client_send_connect; then
        COPILOT_CLIENT_STATE="error"
        copilot_jsonrpc_stop
        return 1
    fi

    # Verify protocol version
    if ! _copilot_client_verify_protocol_version; then
        COPILOT_CLIENT_STATE="error"
        copilot_jsonrpc_stop
        return 1
    fi

    # Register network callbacks (network.setProvider) if any are configured
    if ! _copilot_client_register_network_provider; then
        COPILOT_CLIENT_STATE="error"
        copilot_jsonrpc_stop
        return 1
    fi

    # Register session filesystem provider if configured
    if [[ -n "${COPILOT_SESSION_FS_INITIAL_CWD:-}" ]]; then
        local fs_params
        fs_params=$(jq -c -n \
            --arg cwd "$COPILOT_SESSION_FS_INITIAL_CWD" \
            --arg state "${COPILOT_SESSION_FS_STATE_PATH:-}" \
            --arg conv "${COPILOT_SESSION_FS_CONVENTIONS:-}" \
            '{initialCwd: $cwd, sessionStatePath: $state, conventions: $conv}')
        if ! copilot_jsonrpc_request "sessionFs.setProvider" "$fs_params"; then
            echo "WARN: Failed to register sessionFs provider" >&2
        fi
    fi

    COPILOT_CLIENT_STATE="connected"
    return 0
}

# Stop the Copilot CLI client and clean up resources.
#
# Returns 0 on success.
copilot_client_stop() {
    # Running tool calls are not answered once the connection is gone
    if declare -f _copilot_tool_jobs_cancel_all > /dev/null 2>&1; then
        _copilot_tool_jobs_cancel_all
    fi
    copilot_jsonrpc_stop
    COPILOT_GITHUB_TOKEN_PROVIDER_REGISTRY=""
    _COPILOT_HOST_POLICY_SESSIONS=""
    COPILOT_CLIENT_STATE="disconnected"
    return 0
}

# Send a ping to the server and verify connectivity.
#
# Arguments:
#   $1 - Optional message to include in the ping
#
# Sets:
#   COPILOT_JSONRPC_LAST_RESPONSE - The full ping response
#
# Usage:
#   copilot_client_ping "hello"
#   protocol_version=$(copilot_jsonrpc_get_result_field '.protocolVersion')
#
# Returns 0 on success, 1 on failure.
copilot_client_ping() {
    local message="${1:-}"

    local params
    if [[ -n "$message" ]]; then
        params=$(jq -c -n --arg msg "$message" '{"message":$msg}')
    else
        params='{}'
    fi

    copilot_jsonrpc_request "ping" "$params"
}

# Create a new conversation session.
#
# Arguments:
#   $1 - Optional model name (string)
#   $2 - Optional system message (string)
#
# Sets:
#   COPILOT_SESSION_ID - The ID of the created session
#   COPILOT_JSONRPC_LAST_RESPONSE - The full create session response
#
# Returns 0 on success, 1 on failure.
copilot_client_create_session() {
    local model="${1:-}"
    local system_message="${2:-}"

    _copilot_client_ensure_connected || return 1
    _copilot_client_require_available_tools || return 1

    local params='{}'
    if [[ -n "$model" ]] && [[ -n "$system_message" ]]; then
        params=$(jq -c -n \
            --arg model "$model" \
            --arg sysMsg "$system_message" \
            '{"model":$model,"systemMessage":$sysMsg}')
    elif [[ -n "$model" ]]; then
        params=$(jq -c -n --arg model "$model" '{"model":$model}')
    elif [[ -n "$system_message" ]]; then
        params=$(jq -c -n --arg sysMsg "$system_message" '{"systemMessage":$sysMsg}')
    fi

    # Append optional session config fields if set
    if [[ -n "$COPILOT_MODEL_CAPABILITIES" ]]; then
        params=$(echo "$params" | jq -c --argjson mc "$COPILOT_MODEL_CAPABILITIES" '. + {"modelCapabilities":$mc}')
    fi
    if [[ -n "$COPILOT_ENABLE_CONFIG_DISCOVERY" ]]; then
        if [[ "$COPILOT_ENABLE_CONFIG_DISCOVERY" == "true" ]]; then
            params=$(echo "$params" | jq -c '. + {"enableConfigDiscovery":true}')
        else
            params=$(echo "$params" | jq -c '. + {"enableConfigDiscovery":false}')
        fi
    fi
    if [[ -n "$COPILOT_SESSION_FS" ]]; then
        params=$(echo "$params" | jq -c --argjson sf "$COPILOT_SESSION_FS" '. + {"sessionFs":$sf}')
    fi
    if [[ -n "$COPILOT_INCLUDE_SUB_AGENT_STREAMING_EVENTS" ]]; then
        if [[ "$COPILOT_INCLUDE_SUB_AGENT_STREAMING_EVENTS" == "true" ]]; then
            params=$(echo "$params" | jq -c '. + {"includeSubAgentStreamingEvents":true}')
        else
            params=$(echo "$params" | jq -c '. + {"includeSubAgentStreamingEvents":false}')
        fi
    fi
    if [[ -n "$COPILOT_GITHUB_TOKEN" ]]; then
        params=$(echo "$params" | jq -c --arg tok "$COPILOT_GITHUB_TOKEN" '. + {"gitHubToken":$tok}')
    fi
    if [[ -n "$COPILOT_EXCLUDED_TOOLS" ]]; then
        params=$(echo "$params" | jq -c --argjson et "$COPILOT_EXCLUDED_TOOLS" '. + {"excludedTools":$et}')
    fi
    if [[ -n "$COPILOT_AVAILABLE_TOOLS" ]]; then
        params=$(echo "$params" | jq -c --argjson at "$COPILOT_AVAILABLE_TOOLS" '. + {"availableTools":$at}')
    fi
    # COPILOT_COMMANDS is sent by _copilot_client_add_common_session_options (create and resume)
    if [[ -n "$COPILOT_INSTRUCTION_DIRECTORIES" ]]; then
        params=$(echo "$params" | jq -c --argjson id "$COPILOT_INSTRUCTION_DIRECTORIES" '. + {"instructionDirectories":$id}')
    fi
    if [[ "${COPILOT_ENABLE_SESSION_TELEMETRY:-}" == "true" ]]; then
        params=$(echo "$params" | jq -c '. + {"enableSessionTelemetry":true}')
    fi
    if [[ -n "$COPILOT_EXIT_PLAN_MODE_HANDLER" ]] && declare -f "$COPILOT_EXIT_PLAN_MODE_HANDLER" > /dev/null 2>&1; then
        params=$(echo "$params" | jq -c '. + {"requestExitPlanMode":true}')
    fi

    # --- Upstream-sync session config passthroughs (camelCase wire keys) ---
    if [[ -n "$COPILOT_ENABLE_CITATIONS" ]]; then
        if [[ "$COPILOT_ENABLE_CITATIONS" == "true" ]]; then
            params=$(echo "$params" | jq -c '. + {"enableCitations":true}')
        else
            params=$(echo "$params" | jq -c '. + {"enableCitations":false}')
        fi
    fi
    if [[ -n "$COPILOT_EXCLUDED_BUILTIN_AGENTS" ]]; then
        params=$(echo "$params" | jq -c --argjson eba "$COPILOT_EXCLUDED_BUILTIN_AGENTS" '. + {"excludedBuiltinAgents":$eba}')
    fi
    if [[ -n "$COPILOT_SESSION_LIMITS" ]]; then
        params=$(echo "$params" | jq -c --argjson sl "$COPILOT_SESSION_LIMITS" '. + {"sessionLimits":$sl}')
    elif [[ -n "$COPILOT_MAX_AI_CREDITS" ]]; then
        params=$(echo "$params" | jq -c --argjson mac "$COPILOT_MAX_AI_CREDITS" '. + {"sessionLimits":{"maxAiCredits":$mac}}')
    fi
    if [[ -n "$COPILOT_MEMORY_ENABLED" ]]; then
        if [[ "$COPILOT_MEMORY_ENABLED" == "true" ]]; then
            params=$(echo "$params" | jq -c '. + {"memory":{"enabled":true}}')
        else
            params=$(echo "$params" | jq -c '. + {"memory":{"enabled":false}}')
        fi
    fi
    if [[ -n "$COPILOT_OTLP_PROTOCOL" ]]; then
        params=$(echo "$params" | jq -c --arg op "$COPILOT_OTLP_PROTOCOL" '. + {"otlpProtocol":$op}')
    fi
    # COPILOT_ENABLE_WEB_SOCKET_RESPONSES is sent inside "capi" (see _copilot_client_add_common_session_options)
    if [[ -n "$COPILOT_EXP_ASSIGNMENTS" ]]; then
        params=$(echo "$params" | jq -c --argjson ea "$COPILOT_EXP_ASSIGNMENTS" '. + {"expAssignments":$ea}')
    fi
    # --- Second upstream-sync batch (2026-08 parity with @github/copilot-sdk) ---
    if [[ -n "$COPILOT_REASONING_EFFORT" ]]; then
        params=$(echo "$params" | jq -c --arg re "$COPILOT_REASONING_EFFORT" '. + {"reasoningEffort":$re}')
    fi
    if [[ -n "$COPILOT_REWIND_ENABLED" ]]; then
        if [[ "$COPILOT_REWIND_ENABLED" == "true" ]]; then
            params=$(echo "$params" | jq -c '. + {"rewindEnabled":true}')
        else
            params=$(echo "$params" | jq -c '. + {"rewindEnabled":false}')
        fi
    fi
    if [[ -n "$COPILOT_ADDITIONAL_DIRECTORIES" ]]; then
        params=$(echo "$params" | jq -c --argjson ad "$COPILOT_ADDITIONAL_DIRECTORIES" '. + {"additionalDirectories":$ad}')
    fi
    if [[ -n "$COPILOT_DISABLED_MCP_SERVERS" ]]; then
        params=$(echo "$params" | jq -c --argjson dms "$COPILOT_DISABLED_MCP_SERVERS" '. + {"disabledMcpServers":$dms}')
    fi
    if [[ -n "$COPILOT_GITHUB_MCP_TOOL_CONFIG" ]]; then
        params=$(echo "$params" | jq -c --argjson gmtc "$COPILOT_GITHUB_MCP_TOOL_CONFIG" '. + {"githubMcpToolConfig":$gmtc}')
    fi
    if [[ -n "$COPILOT_CANVAS_PROVIDER" ]]; then
        params=$(echo "$params" | jq -c --arg cp "$COPILOT_CANVAS_PROVIDER" '. + {"canvasProvider":$cp}')
    fi
    if [[ -n "$COPILOT_CUSTOM_AGENTS_LOCAL_ONLY" ]]; then
        if [[ "$COPILOT_CUSTOM_AGENTS_LOCAL_ONLY" == "true" ]]; then
            params=$(echo "$params" | jq -c '. + {"customAgentsLocalOnly":true}')
        else
            params=$(echo "$params" | jq -c '. + {"customAgentsLocalOnly":false}')
        fi
    fi
    if [[ -n "$COPILOT_BUILTIN_PLUGIN_DIRECTORIES" ]]; then
        params=$(echo "$params" | jq -c --argjson bpd "$COPILOT_BUILTIN_PLUGIN_DIRECTORIES" '. + {"builtinPluginDirectories":$bpd}')
    fi
    if [[ -n "$COPILOT_ARGS_SCHEMA" ]]; then
        params=$(echo "$params" | jq -c --argjson as "$COPILOT_ARGS_SCHEMA" '. + {"argsSchema":$as}')
    fi
    if [[ -n "$COPILOT_DECISION_CONTEXT" ]]; then
        params=$(echo "$params" | jq -c --argjson dc "$COPILOT_DECISION_CONTEXT" '. + {"decisionContext":$dc}')
    fi
    if [[ -n "$COPILOT_TOOL_SEARCH" ]]; then
        params=$(echo "$params" | jq -c --argjson ts "$COPILOT_TOOL_SEARCH" '. + {"toolSearch":$ts}')
    fi
    if [[ -n "$COPILOT_IN_PROCESS" ]]; then
        if [[ "$COPILOT_IN_PROCESS" == "true" ]]; then
            params=$(echo "$params" | jq -c '. + {"inProcess":true}')
        else
            params=$(echo "$params" | jq -c '. + {"inProcess":false}')
        fi
    fi
    if [[ -n "$COPILOT_EXPERIMENTAL_MODE" ]]; then
        if [[ "$COPILOT_EXPERIMENTAL_MODE" == "true" ]]; then
            params=$(echo "$params" | jq -c '. + {"experimentalMode":true}')
        else
            params=$(echo "$params" | jq -c '. + {"experimentalMode":false}')
        fi
    fi
    if [[ -n "$COPILOT_CONTENT_EXCLUSION" ]]; then
        if [[ "$COPILOT_CONTENT_EXCLUSION" == "true" ]]; then
            params=$(echo "$params" | jq -c '. + {"contentExclusion":true}')
        else
            params=$(echo "$params" | jq -c '. + {"contentExclusion":false}')
        fi
    fi
    # User-prompt-transformed hook: signal to the runtime that a handler is registered.
    if [[ -n "$COPILOT_ON_USER_PROMPT_TRANSFORMED" ]]; then
        params=$(echo "$params" | jq -c '. + {"userPromptTransformed":true}')
    fi
    # MCP OAuth host token handler: signal to the runtime that a handler is registered.
    if [[ -n "$COPILOT_ON_MCP_AUTH_REQUEST" ]]; then
        params=$(echo "$params" | jq -c '. + {"mcpAuthHandler":true}')
    fi

    # --- v2.6.0 upstream-sync session options (create only) ---
    if [[ -n "${COPILOT_SESSION_NAME:-}" ]]; then
        params=$(echo "$params" | jq -c --arg sn "$COPILOT_SESSION_NAME" '. + {"name":$sn}')
    fi
    if [[ -n "${COPILOT_TRUST_WORKING_DIRECTORY:-}" ]]; then
        params=$(echo "$params" | jq -c --arg twd "$COPILOT_TRUST_WORKING_DIRECTORY" '. + {"trustWorkingDirectory":$twd}')
    fi
    if [[ -n "${COPILOT_REFRESH_CUSTOM_INSTRUCTIONS:-}" ]]; then
        params=$(echo "$params" | jq -c --argjson rci "$(_copilot_json_bool "$COPILOT_REFRESH_CUSTOM_INSTRUCTIONS")" '. + {"refreshCustomInstructions":$rci}')
    fi
    # --- v2.6.0 options shared with resume ---
    params=$(_copilot_client_add_common_session_options "$params") || return 1

    # GitHub token provider: register it client-side and send its registration ID
    local gh_registration_id=""
    if [[ -n "${COPILOT_GITHUB_TOKEN_PROVIDER:-}" ]]; then
        if [[ -n "$COPILOT_GITHUB_TOKEN" ]]; then
            echo "ERROR: COPILOT_GITHUB_TOKEN and COPILOT_GITHUB_TOKEN_PROVIDER are mutually exclusive" >&2
            return 1
        fi
        _copilot_github_token_provider_register "$COPILOT_GITHUB_TOKEN_PROVIDER" ""
        gh_registration_id="$COPILOT_GITHUB_TOKEN_REGISTRATION_ID"
        params=$(echo "$params" | jq -c --arg rid "$gh_registration_id" '. + {"gitHubTokenProviderRegistrationId":$rid}')
    fi

    # Translate the flat options to the SDK protocol 4 grouped payload
    local wire_params
    if ! wire_params=$(_copilot_client_session_wire_params "$params" false); then
        echo "ERROR: Failed to build session.create params" >&2
        if [[ -n "$gh_registration_id" ]]; then
            _copilot_github_token_provider_unregister "$gh_registration_id"
        fi
        return 1
    fi

    COPILOT_POLICY_HELPER_FAILURE=""
    if ! copilot_jsonrpc_request "session.create" "$wire_params"; then
        echo "ERROR: Failed to create session" >&2
        _copilot_client_capture_policy_helper_failure
        if [[ -n "$gh_registration_id" ]]; then
            _copilot_github_token_provider_unregister "$gh_registration_id"
        fi
        return 1
    fi

    COPILOT_SESSION_ID=$(copilot_jsonrpc_get_result_field '.sessionId')
    if [[ -z "$COPILOT_SESSION_ID" ]] || [[ "$COPILOT_SESSION_ID" == "null" ]]; then
        echo "ERROR: No sessionId in response" >&2
        if [[ -n "$gh_registration_id" ]]; then
            _copilot_github_token_provider_unregister "$gh_registration_id"
        fi
        return 1
    fi

    if [[ -n "$gh_registration_id" ]]; then
        _copilot_github_token_provider_commit "$gh_registration_id" "$COPILOT_SESSION_ID"
    fi

    local create_response="$COPILOT_JSONRPC_LAST_RESPONSE"
    if ! _copilot_client_finish_session_setup "$COPILOT_SESSION_ID"; then
        if [[ -n "$gh_registration_id" ]]; then
            _copilot_github_token_provider_unregister "$gh_registration_id"
        fi
        COPILOT_SESSION_ID=""
        return 1
    fi
    COPILOT_JSONRPC_LAST_RESPONSE="$create_response"

    return 0
}

# Resume an existing conversation session.
#
# Arguments:
#   $1 - Session ID to resume (required)
#   $2 - Optional model name (string)
#
# Sets:
#   COPILOT_SESSION_ID - The ID of the resumed session
#   COPILOT_JSONRPC_LAST_RESPONSE - The full resume session response
#
# Returns 0 on success, 1 on failure.
copilot_client_resume_session() {
    local session_id="$1"
    local model="${2:-}"

    _copilot_client_ensure_connected || return 1

    if [[ -z "$session_id" ]]; then
        echo "ERROR: session_id is required" >&2
        return 1
    fi

    _copilot_client_require_available_tools || return 1

    local params
    if [[ -n "$model" ]]; then
        params=$(jq -c -n \
            --arg sid "$session_id" \
            --arg model "$model" \
            '{"sessionId":$sid,"model":$model}')
    else
        params=$(jq -c -n --arg sid "$session_id" '{"sessionId":$sid}')
    fi

    # Append optional session config fields for resume
    if [[ -n "$COPILOT_EXCLUDED_TOOLS" ]]; then
        params=$(echo "$params" | jq -c --argjson et "$COPILOT_EXCLUDED_TOOLS" '. + {"excludedTools":$et}')
    fi
    if [[ -n "$COPILOT_AVAILABLE_TOOLS" ]]; then
        params=$(echo "$params" | jq -c --argjson at "$COPILOT_AVAILABLE_TOOLS" '. + {"availableTools":$at}')
    fi
    if [[ -n "$COPILOT_INSTRUCTION_DIRECTORIES" ]]; then
        params=$(echo "$params" | jq -c --argjson id "$COPILOT_INSTRUCTION_DIRECTORIES" '. + {"instructionDirectories":$id}')
    fi
    if [[ "${COPILOT_ENABLE_SESSION_TELEMETRY:-}" == "true" ]]; then
        params=$(echo "$params" | jq -c '. + {"enableSessionTelemetry":true}')
    fi
    if [[ -n "$COPILOT_EXIT_PLAN_MODE_HANDLER" ]] && declare -f "$COPILOT_EXIT_PLAN_MODE_HANDLER" > /dev/null 2>&1; then
        params=$(echo "$params" | jq -c '. + {"requestExitPlanMode":true}')
    fi

    # --- v2.6.0 upstream-sync session options (resume only) ---
    if [[ -n "${COPILOT_ALLOW_TRANSCRIPT_RECOVERY:-}" ]]; then
        params=$(echo "$params" | jq -c --argjson atr "$(_copilot_json_bool "$COPILOT_ALLOW_TRANSCRIPT_RECOVERY")" '. + {"allowTranscriptRecovery":$atr}')
    fi
    # --- v2.6.0 options shared with create ---
    params=$(_copilot_client_add_common_session_options "$params") || return 1

    # GitHub token provider: register it client-side and send its registration ID
    local gh_registration_id=""
    if [[ -n "${COPILOT_GITHUB_TOKEN_PROVIDER:-}" ]]; then
        if [[ -n "$COPILOT_GITHUB_TOKEN" ]]; then
            echo "ERROR: COPILOT_GITHUB_TOKEN and COPILOT_GITHUB_TOKEN_PROVIDER are mutually exclusive" >&2
            return 1
        fi
        _copilot_github_token_provider_register "$COPILOT_GITHUB_TOKEN_PROVIDER" "$session_id"
        gh_registration_id="$COPILOT_GITHUB_TOKEN_REGISTRATION_ID"
        params=$(echo "$params" | jq -c --arg rid "$gh_registration_id" '. + {"gitHubTokenProviderRegistrationId":$rid}')
    fi

    # Translate the flat options to the SDK protocol 4 grouped payload
    local wire_params
    if ! wire_params=$(_copilot_client_session_wire_params "$params" true); then
        echo "ERROR: Failed to build session.resume params" >&2
        if [[ -n "$gh_registration_id" ]]; then
            _copilot_github_token_provider_unregister "$gh_registration_id"
        fi
        return 1
    fi

    COPILOT_POLICY_HELPER_FAILURE=""
    # A host policy pre-check that arrives while the resume is pending is routed to this session
    if [[ -n "${COPILOT_HOST_POLICY_PRE_CHECK_HANDLER:-}" ]] && [[ -n "${COPILOT_HOST_POLICY_PRE_CHECK_REVISION:-}" ]]; then
        _copilot_host_policy_register "$session_id" "$COPILOT_HOST_POLICY_PRE_CHECK_HANDLER" \
            "$COPILOT_HOST_POLICY_PRE_CHECK_REVISION"
    fi
    if ! copilot_jsonrpc_request "session.resume" "$wire_params"; then
        echo "ERROR: Failed to resume session $session_id" >&2
        _copilot_client_capture_policy_helper_failure
        _copilot_host_policy_unregister "$session_id"
        if [[ -n "$gh_registration_id" ]]; then
            _copilot_github_token_provider_unregister "$gh_registration_id"
        fi
        return 1
    fi

    COPILOT_SESSION_ID=$(copilot_jsonrpc_get_result_field '.sessionId')
    if [[ -z "$COPILOT_SESSION_ID" ]] || [[ "$COPILOT_SESSION_ID" == "null" ]]; then
        echo "ERROR: No sessionId in resume response" >&2
        _copilot_host_policy_unregister "$session_id"
        if [[ -n "$gh_registration_id" ]]; then
            _copilot_github_token_provider_unregister "$gh_registration_id"
        fi
        return 1
    fi

    if [[ -n "$gh_registration_id" ]]; then
        _copilot_github_token_provider_commit "$gh_registration_id" "$COPILOT_SESSION_ID"
    fi

    local resume_response="$COPILOT_JSONRPC_LAST_RESPONSE"
    if ! _copilot_client_finish_session_setup "$COPILOT_SESSION_ID"; then
        _copilot_host_policy_unregister "$session_id"
        if [[ -n "$gh_registration_id" ]]; then
            _copilot_github_token_provider_unregister "$gh_registration_id"
        fi
        COPILOT_SESSION_ID=""
        return 1
    fi
    COPILOT_JSONRPC_LAST_RESPONSE="$resume_response"

    return 0
}

# Delete a session permanently.
#
# Arguments:
#   $1 - Session ID to delete (required)
#
# Returns 0 on success, 1 on failure.
copilot_client_delete_session() {
    local session_id="$1"

    _copilot_client_ensure_connected || return 1

    if [[ -z "$session_id" ]]; then
        echo "ERROR: session_id is required" >&2
        return 1
    fi

    local params
    params=$(jq -c -n --arg sid "$session_id" '{"sessionId":$sid}')

    if ! copilot_jsonrpc_request "session.delete" "$params"; then
        echo "ERROR: Failed to delete session $session_id" >&2
        return 1
    fi

    local success
    success=$(copilot_jsonrpc_get_result_field '.success')
    if [[ "$success" != "true" ]]; then
        local error_msg
        error_msg=$(copilot_jsonrpc_get_result_field '.error')
        echo "ERROR: Failed to delete session $session_id: $error_msg" >&2
        return 1
    fi

    return 0
}

# List all available models.
#
# Sets:
#   COPILOT_JSONRPC_LAST_RESPONSE - The full list models response
#
# Usage:
#   copilot_client_list_models
#   models=$(copilot_jsonrpc_get_result_field '.models')
#   echo "$models" | jq -r '.[].id'
#
# Returns 0 on success, 1 on failure.
copilot_client_list_models() {
    _copilot_client_ensure_connected || return 1

    if ! copilot_jsonrpc_request "models.list" "{}"; then
        echo "ERROR: Failed to list models" >&2
        return 1
    fi

    return 0
}

# Get the last session ID.
#
# Sets:
#   COPILOT_LAST_SESSION_ID - The last session ID (or empty)
#   COPILOT_JSONRPC_LAST_RESPONSE - The full response
#
# Returns 0 on success, 1 on failure.
copilot_client_get_last_session_id() {
    _copilot_client_ensure_connected || return 1

    if ! copilot_jsonrpc_request "session.getLastId" "{}"; then
        echo "ERROR: Failed to get last session ID" >&2
        return 1
    fi

    COPILOT_LAST_SESSION_ID=$(copilot_jsonrpc_get_result_field '.sessionId')
    if [[ "$COPILOT_LAST_SESSION_ID" == "null" ]]; then
        COPILOT_LAST_SESSION_ID=""
    fi

    return 0
}

# Get metadata for a session by ID.
#
# Arguments:
#   $1 - Session ID (required)
#
# Sets:
#   COPILOT_JSONRPC_LAST_RESPONSE - The full metadata response
#
# Returns 0 on success, 1 on failure.
copilot_client_get_session_metadata() {
    local session_id="$1"

    _copilot_client_ensure_connected || return 1

    if [[ -z "$session_id" ]]; then
        echo "ERROR: session_id is required" >&2
        return 1
    fi

    local params
    params=$(jq -c -n --arg sid "$session_id" '{"sessionId":$sid}')

    if ! copilot_jsonrpc_request "session.getMetadata" "$params"; then
        echo "ERROR: Failed to get session metadata for $session_id" >&2
        return 1
    fi

    return 0
}

# Get CLI status including version and protocol information.
#
# Sets:
#   COPILOT_JSONRPC_LAST_RESPONSE - The full status response
#
# Returns 0 on success, 1 on failure.
copilot_client_get_status() {
    _copilot_client_ensure_connected || return 1

    if ! copilot_jsonrpc_request "status.get" "{}"; then
        echo "ERROR: Failed to get status" >&2
        return 1
    fi

    return 0
}

# Get current authentication status.
#
# Sets:
#   COPILOT_JSONRPC_LAST_RESPONSE - The full auth status response
#
# Returns 0 on success, 1 on failure.
copilot_client_get_auth_status() {
    _copilot_client_ensure_connected || return 1

    if ! copilot_jsonrpc_request "auth.getStatus" "{}"; then
        echo "ERROR: Failed to get auth status" >&2
        return 1
    fi

    return 0
}

# Clear the runtime's cached managed (enterprise) settings so they are re-read.
#
# Sets:
#   COPILOT_JSONRPC_LAST_RESPONSE - The full managedSettings.clearCache response
#
# Returns 0 on success, 1 on failure.
copilot_client_clear_managed_settings_cache() {
    _copilot_client_ensure_connected || return 1

    if ! copilot_jsonrpc_request "managedSettings.clearCache" "{}"; then
        echo "ERROR: Failed to clear managed settings cache" >&2
        return 1
    fi

    return 0
}

# List the runtime's slash command catalog (commands.list, experimental; no session).
#
# Arguments:
#   $1 - Optional includeUnavailable ("true"/"false"): "true" adds the commands that need
#        session state, authentication, or a synced session, with their argument grammar
#   $2 - Optional forgeAgentEnabled ("true"/"false"): shows Forge chronicle choices (metadata
#        only)
#   Each is sent only when given.
#
# Sets:
#   COPILOT_COMMANDS_CATALOG      - JSON array of SlashCommandInfo objects ({"name",
#                                   "description","kind","allowDuringAgentExecution",
#                                   "displayName"?,"aliases"?,"input"?,...})
#   COPILOT_JSONRPC_LAST_RESPONSE - The full commands.list response
#
# Usage:
#   copilot_client_list_commands true
#   echo "$COPILOT_COMMANDS_CATALOG" | jq -r '.[] | "/\(.name) \(.description)"'
#
# Returns 0 on success, 1 on failure.
copilot_client_list_commands() {
    local include_unavailable="${1:-}"
    local forge_agent_enabled="${2:-}"

    COPILOT_COMMANDS_CATALOG=""
    _copilot_client_ensure_connected || return 1

    local params='{}'
    if [[ -n "$include_unavailable" ]]; then
        params=$(echo "$params" | jq -c --argjson v "$(_copilot_json_bool "$include_unavailable")" \
            '. + {"includeUnavailable":$v}') || return 1
    fi
    if [[ -n "$forge_agent_enabled" ]]; then
        params=$(echo "$params" | jq -c --argjson v "$(_copilot_json_bool "$forge_agent_enabled")" \
            '. + {"forgeAgentEnabled":$v}') || return 1
    fi

    if ! copilot_jsonrpc_request "commands.list" "$params"; then
        echo "ERROR: Failed to list the runtime command catalog" >&2
        return 1
    fi

    COPILOT_COMMANDS_CATALOG=$(copilot_jsonrpc_get_result | jq -c 'if (.commands | type) == "array"
        then .commands else [] end' 2>/dev/null) || COPILOT_COMMANDS_CATALOG='[]'
    return 0
}

# Get the runtime-owned instructions for an agent that consolidates a session context board
# (contextBoard.getConsolidationPrompt, experimental; no session).
#
# Sets:
#   COPILOT_CONTEXT_BOARD_PROMPT  - The prompt text
#   COPILOT_JSONRPC_LAST_RESPONSE - The full response
#
# Returns 0 on success, 1 on failure.
copilot_client_get_context_board_consolidation_prompt() {
    COPILOT_CONTEXT_BOARD_PROMPT=""
    _copilot_client_ensure_connected || return 1

    if ! copilot_jsonrpc_request "contextBoard.getConsolidationPrompt" "{}"; then
        echo "ERROR: Failed to get the context board consolidation prompt" >&2
        return 1
    fi

    COPILOT_CONTEXT_BOARD_PROMPT=$(copilot_jsonrpc_get_result_field '.prompt // ""')
    return 0
}

# After create/resume: enable the host policy pre-check when the runtime supports it and
# register interest in MCP OAuth requests (mcp.oauth_required events) when
# COPILOT_ON_MCP_AUTH_REQUEST is set. Failures are reported like any other session-creation
# error.
#
# Arguments:
#   $1 - Session ID
#
# Returns 0 on success, 1 on failure.
_copilot_client_finish_session_setup() {
    local session_id="$1"

    if [[ -n "${COPILOT_HOST_POLICY_PRE_CHECK_HANDLER:-}" ]] && [[ -n "${COPILOT_HOST_POLICY_PRE_CHECK_REVISION:-}" ]]; then
        if [[ ! "$COPILOT_HOST_POLICY_PRE_CHECK_REVISION" =~ ^[0-9]{1,16}$ ]] || \
            (( 10#$COPILOT_HOST_POLICY_PRE_CHECK_REVISION > 9007199254740991 )); then
            echo "ERROR: COPILOT_HOST_POLICY_PRE_CHECK_REVISION must be an integer from 0 through 2^53 - 1" >&2
            return 1
        fi
        local revision=$(( 10#$COPILOT_HOST_POLICY_PRE_CHECK_REVISION ))
        _copilot_host_policy_register "$session_id" "$COPILOT_HOST_POLICY_PRE_CHECK_HANDLER" "$revision"
        if ! copilot_session_get_permission_capabilities "$session_id"; then
            _copilot_host_policy_unregister "$session_id"
            return 1
        fi
        if [[ "$(echo "$COPILOT_PERMISSION_CAPABILITIES" | jq -r '.hostPolicyPreCheck == true' 2>/dev/null)" == "true" ]]; then
            local configure
            configure=$(jq -c -n --argjson rev "$revision" \
                '{"hostPolicyPreCheck":{"enabled":true,"policyRevision":$rev}}')
            if ! copilot_session_configure_permissions "$configure" "$session_id"; then
                _copilot_host_policy_unregister "$session_id"
                return 1
            fi
        fi
    fi

    if [[ -n "${COPILOT_ON_MCP_AUTH_REQUEST:-}" ]]; then
        local interest
        interest=$(jq -c -n --arg sid "$session_id" '{"sessionId":$sid,"eventType":"mcp.oauth_required"}')
        if ! copilot_jsonrpc_request "session.eventLog.registerInterest" "$interest"; then
            echo "ERROR: Failed to register interest in MCP OAuth requests" >&2
            _copilot_host_policy_unregister "$session_id"
            return 1
        fi
    fi

    return 0
}

# Save a legacy MCP configuration credential in the runtime-owned secret store
# (mcp.secrets.save). Requires Copilot CLI 1.0.116 or newer; older CLIs answer with a
# JSON-RPC method-not-found error (see COPILOT_JSONRPC_LAST_ERROR).
#
# The value is a credential: it is sent only to the runtime and never logged.
#
# Arguments:
#   $1 - Secret ID (required)
#   $2 - Secret value (required)
#   $3 - Optional configuration directory (configDir; the runtime default when empty)
#
# Sets:
#   COPILOT_MCP_SECRETS_USED_KEYCHAIN - "true" when the OS keychain stored the credential,
#                                       "false" for the file backend
#   COPILOT_JSONRPC_LAST_RESPONSE     - The full mcp.secrets.save response
#
# Usage:
#   copilot_client_mcp_secrets_save "my-server-token" "$MY_SERVER_TOKEN"
#   echo "Keychain: $COPILOT_MCP_SECRETS_USED_KEYCHAIN"
#
# Returns 0 on success, 1 on failure.
copilot_client_mcp_secrets_save() {
    local secret_id="${1:-}"
    local value="${2:-}"
    local config_dir="${3:-}"

    COPILOT_MCP_SECRETS_USED_KEYCHAIN=""

    _copilot_client_ensure_connected || return 1

    if [[ -z "$secret_id" ]] || [[ -z "$value" ]]; then
        echo "ERROR: secret_id and value are required" >&2
        return 1
    fi

    local params
    params=$(jq -c -n --arg sid "$secret_id" --arg val "$value" '{"secretId":$sid,"value":$val}') || return 1
    if [[ -n "$config_dir" ]]; then
        params=$(echo "$params" | jq -c --arg cd "$config_dir" '. + {"configDir":$cd}') || return 1
    fi

    if ! copilot_jsonrpc_request "mcp.secrets.save" "$params"; then
        echo "ERROR: Failed to save MCP secret $secret_id" >&2
        return 1
    fi

    COPILOT_MCP_SECRETS_USED_KEYCHAIN=$(copilot_jsonrpc_get_result | jq -r '.usedKeychain == true' 2>/dev/null) || COPILOT_MCP_SECRETS_USED_KEYCHAIN="false"
    return 0
}

# Delete a legacy MCP configuration credential from the runtime-owned secret store
# (mcp.secrets.delete). Requires Copilot CLI 1.0.116 or newer.
#
# Arguments:
#   $1 - Secret ID (required)
#   $2 - Optional configuration directory (configDir; the runtime default when empty)
#
# Sets:
#   COPILOT_JSONRPC_LAST_RESPONSE - The full mcp.secrets.delete response
#
# Returns 0 on success, 1 on failure.
copilot_client_mcp_secrets_delete() {
    local secret_id="${1:-}"
    local config_dir="${2:-}"

    _copilot_client_ensure_connected || return 1

    if [[ -z "$secret_id" ]]; then
        echo "ERROR: secret_id is required" >&2
        return 1
    fi

    local params
    params=$(jq -c -n --arg sid "$secret_id" '{"secretId":$sid}') || return 1
    if [[ -n "$config_dir" ]]; then
        params=$(echo "$params" | jq -c --arg cd "$config_dir" '. + {"configDir":$cd}') || return 1
    fi

    if ! copilot_jsonrpc_request "mcp.secrets.delete" "$params"; then
        echo "ERROR: Failed to delete MCP secret $secret_id" >&2
        return 1
    fi

    return 0
}

# Delete every legacy credential indexed for an MCP server (mcp.secrets.deleteServer).
# Requires Copilot CLI 1.0.116 or newer.
#
# Arguments:
#   $1 - MCP server name (required)
#   $2 - Optional configuration directory (configDir; the runtime default when empty)
#
# Sets:
#   COPILOT_JSONRPC_LAST_RESPONSE - The full mcp.secrets.deleteServer response
#
# Returns 0 on success, 1 on failure.
copilot_client_mcp_secrets_delete_server() {
    local server_name="${1:-}"
    local config_dir="${2:-}"

    _copilot_client_ensure_connected || return 1

    if [[ -z "$server_name" ]]; then
        echo "ERROR: server_name is required" >&2
        return 1
    fi

    local params
    params=$(jq -c -n --arg sn "$server_name" '{"serverName":$sn}') || return 1
    if [[ -n "$config_dir" ]]; then
        params=$(echo "$params" | jq -c --arg cd "$config_dir" '. + {"configDir":$cd}') || return 1
    fi

    if ! copilot_jsonrpc_request "mcp.secrets.deleteServer" "$params"; then
        echo "ERROR: Failed to delete the MCP secrets of server $server_name" >&2
        return 1
    fi

    return 0
}

# Persist a pending plugin extension permission request as a user-scoped approval, before
# answering that request normally (permissions.extensionApprovals.grant). Requires Copilot CLI
# 1.0.116 or newer.
#
# Arguments:
#   $1 - Session ID that owns the pending request (required)
#   $2 - Request ID of the pending extension permission request (required)
#
# Sets:
#   COPILOT_EXTENSION_APPROVALS_GRANT_RESULT - The result JSON ({"granted","approval"?}):
#     whether the request was eligible and persisted, and the stored approval
#   COPILOT_JSONRPC_LAST_RESPONSE            - The full response
#
# Returns 0 on success (check "granted" in the result), 1 on failure.
copilot_client_extension_approvals_grant() {
    local session_id="${1:-}"
    local request_id="${2:-}"

    COPILOT_EXTENSION_APPROVALS_GRANT_RESULT=""

    _copilot_client_ensure_connected || return 1

    if [[ -z "$session_id" ]] || [[ -z "$request_id" ]]; then
        echo "ERROR: session_id and request_id are required" >&2
        return 1
    fi

    local params
    params=$(jq -c -n --arg sid "$session_id" --arg rid "$request_id" '{"sessionId":$sid,"requestId":$rid}') || return 1

    if ! copilot_jsonrpc_request "permissions.extensionApprovals.grant" "$params"; then
        echo "ERROR: Failed to grant the extension approval for request $request_id" >&2
        return 1
    fi

    COPILOT_EXTENSION_APPROVALS_GRANT_RESULT=$(copilot_jsonrpc_get_result | jq -c 'if type == "object"
        then {"granted": (.granted == true)} + (if .approval == null then {} else {"approval": .approval} end)
        else {"granted": false} end' 2>/dev/null) || COPILOT_EXTENSION_APPROVALS_GRANT_RESULT='{"granted":false}'
    return 0
}

# List the user-scoped plugin extension approvals (permissions.extensionApprovals.list).
# Requires Copilot CLI 1.0.116 or newer.
#
# Arguments:
#   $1 - Optional attached session ID whose configuration profile to list (the server
#        profile when empty)
#
# Sets:
#   COPILOT_EXTENSION_APPROVALS   - JSON array of PermissionsExtensionApproval objects
#   COPILOT_JSONRPC_LAST_RESPONSE - The full response
#
# Usage:
#   copilot_client_extension_approvals_list
#   echo "$COPILOT_EXTENSION_APPROVALS" | jq -r '.[].extensionName'
#
# Returns 0 on success, 1 on failure.
copilot_client_extension_approvals_list() {
    local session_id="${1:-}"

    COPILOT_EXTENSION_APPROVALS=""

    _copilot_client_ensure_connected || return 1

    local params='{}'
    if [[ -n "$session_id" ]]; then
        params=$(jq -c -n --arg sid "$session_id" '{"sessionId":$sid}') || return 1
    fi

    if ! copilot_jsonrpc_request "permissions.extensionApprovals.list" "$params"; then
        echo "ERROR: Failed to list extension approvals" >&2
        return 1
    fi

    COPILOT_EXTENSION_APPROVALS=$(copilot_jsonrpc_get_result | jq -c 'if (.approvals | type) == "array"
        then .approvals else [] end' 2>/dev/null) || COPILOT_EXTENSION_APPROVALS='[]'
    return 0
}

# Revoke one user-scoped plugin extension approval (permissions.extensionApprovals.revoke).
# Requires Copilot CLI 1.0.116 or newer.
#
# Arguments:
#   $1 - Extension name of the approval (required)
#   $2 - Installation key of the approval, passed back unchanged (required)
#   $3 - Optional attached session ID whose configuration profile holds the approval
#
# Sets:
#   COPILOT_EXTENSION_APPROVAL_REVOKED - "true" when a matching approval was revoked
#   COPILOT_JSONRPC_LAST_RESPONSE      - The full response
#
# Returns 0 on success (check COPILOT_EXTENSION_APPROVAL_REVOKED), 1 on failure.
copilot_client_extension_approvals_revoke() {
    local extension_name="${1:-}"
    local installation_key="${2:-}"
    local session_id="${3:-}"

    COPILOT_EXTENSION_APPROVAL_REVOKED=""

    _copilot_client_ensure_connected || return 1

    if [[ -z "$extension_name" ]] || [[ -z "$installation_key" ]]; then
        echo "ERROR: extension_name and installation_key are required" >&2
        return 1
    fi

    local params
    params=$(jq -c -n --arg en "$extension_name" --arg ik "$installation_key" \
        '{"extensionName":$en,"installationKey":$ik}') || return 1
    if [[ -n "$session_id" ]]; then
        params=$(echo "$params" | jq -c --arg sid "$session_id" '. + {"sessionId":$sid}') || return 1
    fi

    if ! copilot_jsonrpc_request "permissions.extensionApprovals.revoke" "$params"; then
        echo "ERROR: Failed to revoke the extension approval for $extension_name" >&2
        return 1
    fi

    COPILOT_EXTENSION_APPROVAL_REVOKED=$(copilot_jsonrpc_get_result | jq -r '.revoked == true' 2>/dev/null) || COPILOT_EXTENSION_APPROVAL_REVOKED="false"
    return 0
}

# List all available sessions.
#
# Sets:
#   COPILOT_JSONRPC_LAST_RESPONSE - The full list sessions response
#
# Usage:
#   copilot_client_list_sessions
#   sessions=$(copilot_jsonrpc_get_result_field '.sessions')
#   echo "$sessions" | jq -r '.[].sessionId'
#
# Returns 0 on success, 1 on failure.
copilot_client_list_sessions() {
    _copilot_client_ensure_connected || return 1

    if ! copilot_jsonrpc_request "session.list" "{}"; then
        echo "ERROR: Failed to list sessions" >&2
        return 1
    fi

    return 0
}

# Get the foreground session ID.
#
# Sets:
#   COPILOT_FOREGROUND_SESSION_ID - The foreground session ID (or empty)
#   COPILOT_JSONRPC_LAST_RESPONSE - The full response
#
# Returns 0 on success, 1 on failure.
copilot_client_get_foreground_session_id() {
    _copilot_client_ensure_connected || return 1

    if ! copilot_jsonrpc_request "session.getForeground" "{}"; then
        echo "ERROR: Failed to get foreground session" >&2
        return 1
    fi

    COPILOT_FOREGROUND_SESSION_ID=$(copilot_jsonrpc_get_result_field '.sessionId')
    if [[ "$COPILOT_FOREGROUND_SESSION_ID" == "null" ]]; then
        COPILOT_FOREGROUND_SESSION_ID=""
    fi

    return 0
}

# Set the foreground session ID.
#
# Arguments:
#   $1 - Session ID to set as foreground (required)
#
# Returns 0 on success, 1 on failure.
copilot_client_set_foreground_session_id() {
    local session_id="$1"

    _copilot_client_ensure_connected || return 1

    if [[ -z "$session_id" ]]; then
        echo "ERROR: session_id is required" >&2
        return 1
    fi

    local params
    params=$(jq -c -n --arg sid "$session_id" '{"sessionId":$sid}')

    if ! copilot_jsonrpc_request "session.setForeground" "$params"; then
        echo "ERROR: Failed to set foreground session $session_id" >&2
        return 1
    fi

    local success
    success=$(copilot_jsonrpc_get_result_field '.success')
    if [[ "$success" != "true" ]]; then
        local error_msg
        error_msg=$(copilot_jsonrpc_get_result_field '.error')
        echo "ERROR: Failed to set foreground session $session_id: $error_msg" >&2
        return 1
    fi

    return 0
}

# --- Internal Functions ---

# Ensure the client is connected.
# Returns 0 if connected, 1 if not.
_copilot_client_ensure_connected() {
    if [[ "$COPILOT_CLIENT_STATE" != "connected" ]]; then
        echo "ERROR: Client not connected. Call copilot_client_start first." >&2
        return 1
    fi

    if ! copilot_jsonrpc_is_connected; then
        COPILOT_CLIENT_STATE="error"
        echo "ERROR: CLI process is no longer running" >&2
        return 1
    fi

    return 0
}

# Verify the protocol version matches between SDK and server.
# Returns 0 on match, 1 on mismatch.
_copilot_client_verify_protocol_version() {
    local expected_version
    expected_version=$(copilot_get_sdk_protocol_version)

    if ! copilot_client_ping; then
        echo "ERROR: Failed to ping server during protocol verification" >&2
        return 1
    fi

    local server_version
    server_version=$(copilot_jsonrpc_get_result_field '.protocolVersion')

    if [[ -z "$server_version" ]] || [[ "$server_version" == "null" ]]; then
        echo "ERROR: SDK protocol version mismatch: SDK supports version $expected_version, but server does not report a protocol version. Please update your server to ensure compatibility." >&2
        return 1
    fi

    if [[ "$server_version" != "$expected_version" ]]; then
        echo "ERROR: SDK protocol version mismatch: SDK supports version $expected_version, but server reports version $server_version. Please update your SDK or server to ensure compatibility." >&2
        return 1
    fi

    return 0
}

# Send the `connect` handshake declaring the integrating application (ClientInfo).
# Skipped when every COPILOT_CLIENT_INFO_* field is empty; a method-not-found error
# from older CLIs is ignored. Returns 0 on success/skip, 1 on other errors.
_copilot_client_send_connect() {
    local client_info
    client_info=$(jq -c -n \
        --arg aname "${COPILOT_CLIENT_INFO_APPLICATION_NAME:-}" \
        --arg aver "${COPILOT_CLIENT_INFO_APPLICATION_VERSION:-}" \
        --arg iname "${COPILOT_CLIENT_INFO_INTEGRATION_NAME:-}" \
        --arg iver "${COPILOT_CLIENT_INFO_INTEGRATION_VERSION:-}" \
        '{"editorName":$aname,"editorVersion":$aver,"extensionName":$iname,"extensionVersion":$iver} | with_entries(select(.value != ""))') || return 1

    if [[ "$client_info" == "{}" ]]; then
        return 0
    fi

    local params
    params=$(jq -c -n --argjson ci "$client_info" '{"clientInfo":$ci}') || return 1

    if copilot_jsonrpc_request "connect" "$params"; then
        return 0
    fi

    local error_code error_message
    error_code=$(echo "$COPILOT_JSONRPC_LAST_ERROR" | jq -r '.code // empty' 2>/dev/null) || error_code=""
    error_message=$(echo "$COPILOT_JSONRPC_LAST_ERROR" | jq -r '.message // empty' 2>/dev/null) || error_message=""
    if [[ "$error_code" == "-32601" ]] || [[ "$error_message" == *"Unhandled method connect"* ]]; then
        return 0
    fi

    echo "ERROR: connect handshake failed: ${error_message:-unknown error}" >&2
    return 1
}

# Append the v2.6.0 session options shared by session.create and session.resume.
#
# Arguments:
#   $1 - The params JSON object
#
# Outputs the updated params JSON object. Returns 1 if a value is not valid JSON.
_copilot_client_add_common_session_options() {
    local params="$1"

    # CAPI options (moved under github.capi on the wire): COPILOT_CAPI members plus the auto
    # routing tier and the WebSocket transport toggle.
    local capi="${COPILOT_CAPI:-}"
    if [[ -z "$capi" ]]; then
        capi='{}'
    fi
    if [[ -n "${COPILOT_AUTO_TIER:-}" ]]; then
        capi=$(echo "$capi" | jq -c --arg at "$COPILOT_AUTO_TIER" '. + {"autoTier":$at}') || return 1
    fi
    if [[ -n "${COPILOT_ENABLE_WEB_SOCKET_RESPONSES:-}" ]]; then
        capi=$(echo "$capi" | jq -c --argjson ws "$(_copilot_json_bool "$COPILOT_ENABLE_WEB_SOCKET_RESPONSES")" '. + {"enableWebSocketResponses":$ws}') || return 1
    fi
    if [[ "$capi" != "{}" ]]; then
        params=$(echo "$params" | jq -c --argjson capi "$capi" '. + {"capi":$capi}') || return 1
    fi

    if [[ -n "${COPILOT_ASK_USER_VARIANT:-}" ]]; then
        params=$(echo "$params" | jq -c --arg auv "$COPILOT_ASK_USER_VARIANT" '. + {"askUserVariant":$auv}') || return 1
    fi
    if [[ -n "${COPILOT_SANDBOX_CONFIG:-}" ]]; then
        params=$(echo "$params" | jq -c --argjson sc "$COPILOT_SANDBOX_CONFIG" '. + {"sandboxConfig":$sc}') || return 1
    fi
    if [[ -n "${COPILOT_FEATURE_FLAGS:-}" ]]; then
        params=$(echo "$params" | jq -c --argjson ff "$COPILOT_FEATURE_FLAGS" '. + {"featureFlags":$ff}') || return 1
    fi
    if [[ -n "${COPILOT_ALLOWED_MODELS:-}" ]]; then
        params=$(echo "$params" | jq -c --argjson am "$COPILOT_ALLOWED_MODELS" '. + {"allowedModels":$am}') || return 1
    fi
    if [[ -n "${COPILOT_AUTH_CLIENT_ID_METADATA_URL:-}" ]]; then
        params=$(echo "$params" | jq -c --arg acmu "$COPILOT_AUTH_CLIENT_ID_METADATA_URL" '. + {"authClientIdMetadataUrl":$acmu}') || return 1
    fi
    if [[ -n "${COPILOT_AGENT_DIRECTORIES:-}" ]]; then
        params=$(echo "$params" | jq -c --argjson agd "$COPILOT_AGENT_DIRECTORIES" '. + {"agentDirectories":$agd}') || return 1
    fi
    if [[ -n "${COPILOT_HOOK_DIRECTORIES:-}" ]]; then
        params=$(echo "$params" | jq -c --argjson hd "$COPILOT_HOOK_DIRECTORIES" '. + {"hookDirectories":$hd}') || return 1
    fi
    if [[ -n "${COPILOT_INTERACTIVE_USER:-}" ]]; then
        params=$(echo "$params" | jq -c --argjson iu "$(_copilot_json_bool "$COPILOT_INTERACTIVE_USER")" '. + {"interactiveUser":$iu}') || return 1
    fi
    if [[ -n "${COPILOT_EXCLUDED_MANAGED_SETTINGS:-}" ]]; then
        params=$(echo "$params" | jq -c --argjson ems "$COPILOT_EXCLUDED_MANAGED_SETTINGS" '. + {"excludedManagedSettings":$ems}') || return 1
    fi
    if [[ -n "${COPILOT_ENFORCE_MANAGED_MODEL_DEFAULTS:-}" ]]; then
        params=$(echo "$params" | jq -c --argjson emmd "$(_copilot_json_bool "$COPILOT_ENFORCE_MANAGED_MODEL_DEFAULTS")" '. + {"enforceManagedModelDefaults":$emmd}') || return 1
    fi
    if [[ -n "${COPILOT_IMAGE_GENERATION:-}" ]]; then
        params=$(echo "$params" | jq -c --argjson ig "$COPILOT_IMAGE_GENERATION" '. + {"imageGeneration":$ig}') || return 1
    fi
    if [[ -n "${COPILOT_AUTOPILOT:-}" ]]; then
        params=$(echo "$params" | jq -c --argjson ap "$COPILOT_AUTOPILOT" '. + {"autopilot":$ap}') || return 1
    fi
    if [[ -n "${COPILOT_PROVIDER:-}" ]]; then
        params=$(echo "$params" | jq -c --argjson prov "$COPILOT_PROVIDER" '. + {"provider":$prov}') || return 1
    fi
    # Sub-agent lifecycle hooks: ask the runtime to send hooks.invoke (dispatched in session.sh)
    if [[ -n "${COPILOT_ON_SUBAGENT_START:-}" ]] || [[ -n "${COPILOT_ON_SUBAGENT_STOP:-}" ]]; then
        params=$(echo "$params" | jq -c '. + {"hooks":true}') || return 1
    fi

    # --- v3.0.0 (SDK protocol 4) options ---
    if [[ -n "${COPILOT_TOOLS:-}" ]]; then
        # Tools registered with a handler (copilot_register_tool) declare "hasHandler": true;
        # an explicit hasHandler in a definition is kept.
        local handled='[]' line
        while IFS= read -r line; do
            if [[ -n "$line" ]]; then
                handled=$(echo "$handled" | jq -c --arg n "${line%%|*}" '. + [$n]') || return 1
            fi
        done <<< "${COPILOT_TOOL_HANDLER_REGISTRY:-}"
        params=$(echo "$params" | jq -c --argjson tl "$COPILOT_TOOLS" --argjson handled "$handled" \
            '. + {"tools": [$tl[] | if type == "object" and (has("hasHandler") | not)
                then . + {"hasHandler": (.name as $n | $handled | index($n) != null)} else . end]}') || return 1
    fi
    if [[ -n "${COPILOT_PROVIDERS:-}" ]]; then
        params=$(echo "$params" | jq -c --argjson pv "$COPILOT_PROVIDERS" '. + {"providers":$pv}') || return 1
    fi
    if [[ -n "${COPILOT_MODELS:-}" ]]; then
        params=$(echo "$params" | jq -c --argjson md "$COPILOT_MODELS" '. + {"models":$md}') || return 1
    fi
    if [[ "${COPILOT_DEFAULT_PROVIDER:-}" == "null" ]]; then
        params=$(echo "$params" | jq -c '. + {"defaultProvider":null}') || return 1
    elif [[ -n "${COPILOT_DEFAULT_PROVIDER:-}" ]]; then
        params=$(echo "$params" | jq -c --arg dp "$COPILOT_DEFAULT_PROVIDER" '. + {"defaultProvider":$dp}') || return 1
    fi
    if [[ -n "${COPILOT_SHELL_AUTHENTICATION_HANDLER:-}" ]]; then
        params=$(echo "$params" | jq -c '. + {"requestShellAuthentication":true}') || return 1
    fi
    if [[ -n "${COPILOT_MEMORY_STORE_HANDLER:-}" ]]; then
        params=$(echo "$params" | jq -c '. + {"hasMemoryStore":true}') || return 1
    fi
    if [[ -n "${COPILOT_PERMISSION_HANDLER:-}" ]]; then
        params=$(echo "$params" | jq -c '. + {"requestPermission":true}') || return 1
    fi

    # --- v3.1.0 options ---
    if [[ -n "${COPILOT_USER_INPUT_HANDLER:-}" ]]; then
        params=$(echo "$params" | jq -c '. + {"requestUserInput":true}') || return 1
    fi

    # --- v3.2.0 options ---
    # Elicitation requests arrive as elicitation.requested events answered by the handler
    if [[ -n "${COPILOT_ELICITATION_HANDLER:-}" ]]; then
        params=$(echo "$params" | jq -c '. + {"requestElicitation":true}') || return 1
    fi
    # Commands: only name and description are sent (a "handler" member stays local)
    if [[ -n "${COPILOT_COMMANDS:-}" ]]; then
        params=$(echo "$params" | jq -c --argjson cmds "$COPILOT_COMMANDS" \
            '. + {"commands": [$cmds[] | if type == "object"
                then {"name": .name, "description": (.description // "")} else . end]}') || return 1
    fi
    if [[ -n "${COPILOT_WORKING_DIRECTORY:-}" ]]; then
        params=$(echo "$params" | jq -c --arg wd "$COPILOT_WORKING_DIRECTORY" '. + {"workingDirectory":$wd}') || return 1
    fi
    # MCP servers (wire: mcp.servers, with env values passed through as given)
    if [[ -n "${COPILOT_MCP_SERVERS:-}" ]]; then
        params=$(echo "$params" | jq -c --argjson ms "$COPILOT_MCP_SERVERS" '. + {"mcpServers":$ms}') || return 1
    fi
    if [[ -n "${COPILOT_EXTENSION_SOURCES:-}" ]]; then
        params=$(echo "$params" | jq -c --argjson es "$COPILOT_EXTENSION_SOURCES" \
            '. + {"extensionSources": ($es | with_entries(select(.value != null)))}') || return 1
    fi
    if [[ -n "${COPILOT_EXTENSION_PATHS:-}" ]]; then
        params=$(echo "$params" | jq -c --argjson ep "$COPILOT_EXTENSION_PATHS" '. + {"extensionPaths":$ep}') || return 1
    fi

    echo "$params"
}

# --- SDK protocol 4 session payload translation ---

# jq program converting a flat session.create / session.resume payload to the SDK protocol 4
# grouped shape. Root keys (sessionId, model, systemMessage, workingDirectory, ...) and unknown
# keys stay at the top level; known flat keys move into their option group (for example
# "streaming" becomes events.streaming and "hooks": true becomes hooks.hasHandlers). Objects
# already keyed by a group name are merged with their explicit members winning, null values are
# skipped (except a null defaultProvider, which clears the saved default on resume), empty
# groups are not emitted, configDir becomes configDirectory, and disableResume becomes
# suppressResumeEvent on resume. A legacy single "provider" becomes the named "default"
# connection with Copilot API models disabled, unless named providers, a default provider, or
# capi.enabled are set explicitly. Requires: --argjson resume true|false
_COPILOT_SESSION_GROUPING_JQ='
def option_groups: ["inference","tools","permissions","interaction","events","agents","skills",
    "mcp","github","filesystem","execution","instructions","hooks","git","state","plugins",
    "canvases","extensions","experiments","policy"];
def flat_paths: {
    "reasoningEffort":["inference","reasoningEffort"],
    "reasoningSummary":["inference","reasoningSummary"], "contextTier":["inference","contextTier"],
    "allowMultipleToolCalls":["inference","allowMultipleToolCalls"],
    "enableCitations":["inference","enableCitations"],
    "modelCapabilities":["inference","capabilities"], "verbosity":["inference","verbosity"],
    "providers":["inference","providers"], "models":["inference","models"],
    "defaultProvider":["inference","defaultProvider"], "tools":["tools","definitions"],
    "availableTools":["tools","availableTools"], "excludedTools":["tools","excludedTools"],
    "toolSearch":["tools","search"], "largeOutput":["tools","largeOutput"],
    "imageGeneration":["tools","imageGeneration"],
    "manageScheduleEnabled":["tools","manageScheduleEnabled"], "webSearch":["tools","webSearch"],
    "shell":["tools","shell"], "maxInlineBinaryBytes":["tools","maxInlineBinaryBytes"],
    "requestPermission":["permissions","request"], "sandboxConfig":["permissions","sandbox"],
    "sandbox":["permissions","sandbox"], "permissionMode":["permissions","mode"],
    "sandboxConfigSource":["permissions","sandboxSource"], "commands":["interaction","commands"],
    "askUserVariant":["interaction","askUserVariant"],
    "requestUserInput":["interaction","requestUserInput"],
    "requestElicitation":["interaction","requestElicitation"],
    "requestShellAuthentication":["interaction","requestShellAuthentication"],
    "requestExitPlanMode":["interaction","requestExitPlanMode"],
    "requestAutoModeSwitch":["interaction","requestAutoModeSwitch"],
    "requestAutoModeRecovery":["interaction","requestAutoModeRecovery"],
    "streaming":["events","streaming"],
    "includeSubAgentStreamingEvents":["events","includeSubAgentStreamingEvents"],
    "customAgents":["agents","definitions"], "defaultAgent":["agents","default"],
    "agent":["agents","selected"], "includedBuiltinAgents":["agents","includedBuiltinAgents"],
    "excludedBuiltinAgents":["agents","excludedBuiltinAgents"],
    "customAgentsLocalOnly":["agents","localDiscoveryOnly"],
    "agentDirectories":["agents","directories"], "skillDirectories":["skills","directories"],
    "enableSkills":["skills","enabled"],
    "includedBuiltinSkills":["skills","includedBuiltinSkills"],
    "disabledSkills":["skills","disabledSkills"], "hasSkillProvider":["skills","hasProvider"],
    "ignoredSkillsLocations":["skills","ignoredLocations"], "mcpServers":["mcp","servers"],
    "disabledMcpServers":["mcp","disabledServers"], "requestMcpApps":["mcp","enableApps"],
    "enableMcpApps":["mcp","enableApps"], "mcpOAuthTokenStorage":["mcp","oauthTokenStorage"],
    "authClientIdMetadataUrl":["mcp","authClientIdMetadataUrl"],
    "envValueMode":["mcp","envValueMode"], "managedMcpServers":["mcp","managedServers"],
    "allowAllMcpServerInstructions":["mcp","allowAllServerInstructions"],
    "gitHubToken":["github","token"],
    "gitHubTokenProviderRegistrationId":["github","tokenProviderRegistrationId"],
    "githubMcpToolConfig":["github","mcp"], "capi":["github","capi"],
    "enableSessionTelemetry":["github","telemetryEnabled"],
    "enableManagedSettings":["github","fetchManagedSettings"],
    "interactiveUser":["github","interactiveUser"],
    "enableGitHubTelemetryForwarding":["github","telemetryForwarding"],
    "authInfo":["github","authInfo"], "copilotUrl":["github","copilotUrl"],
    "additionalDirectories":["filesystem","additionalDirectories"],
    "enableFileChangeTracking":["filesystem","trackFileChanges"],
    "trustWorkingDirectory":["filesystem","trustWorkingDirectory"],
    "sessionLimits":["execution","limits"], "autopilot":["execution","autopilot"],
    "autopilotContinuation":["execution","autopilotContinuation"],
    "instructionDirectories":["instructions","directories"],
    "organizationCustomInstructions":["instructions","organizationText"],
    "enableOnDemandInstructionDiscovery":["instructions","onDemandDiscovery"],
    "skipCustomInstructions":["instructions","skipCustomInstructions"],
    "refreshCustomInstructions":["instructions","refreshCustomInstructions"],
    "hooks":["hooks","hasHandlers"], "hookDirectories":["hooks","directories"],
    "enableFileHooks":["hooks","enableRepositoryHooks"],
    "coauthorEnabled":["git","coauthorEnabled"],
    "enableHostGitOperations":["git","enableHostGitOperations"],
    "infiniteSessions":["state","infiniteSessions"], "memory":["state","memory"],
    "hasMemoryStore":["state","hasMemoryStore"],
    "enableSessionStore":["state","enableCrossSessionStore"],
    "skipEmbeddingRetrieval":["state","skipEmbeddingRetrieval"],
    "embeddingCacheStorage":["state","embeddingCacheStorage"],
    "pluginDirectories":["plugins","directories"], "installedPlugins":["plugins","installed"],
    "canvases":["canvases","definitions"], "canvasProvider":["canvases","provider"],
    "requestCanvasRenderer":["canvases","requestRenderer"], "openCanvases":["canvases","open"],
    "requestExtensions":["extensions","enabled"], "extensionSdkPath":["extensions","sdkPath"],
    "extensionInfo":["extensions","identity"],
    "enableExperimentalMode":["experiments","enableExperimentalMode"],
    "isExperimentalMode":["experiments","enableExperimentalMode"],
    "featureFlags":["experiments","flags"], "expAssignments":["experiments","assignments"],
    "featureFlagConfiguration":["experiments","configuration"],
    "allowedModels":["policy","allowedModels"], "managedSettings":["policy","managedSettings"],
    "excludedManagedSettings":["policy","excludedManagedSettings"],
    "enforceManagedModelDefaults":["policy","enforceManagedModelDefaults"]
};
def legacy_model_keys: ["modelId","wireModel","maxPromptTokens","maxContextWindowTokens",
    "maxOutputTokens","capabilities"];
def is_legacy_model_key: . as $k | any(legacy_model_keys[]; . == $k);
. as $flat
| flat_paths as $paths
| reduce (to_entries[] | select(.value != null or .key == "defaultProvider")) as $e
    ({"root": {}, "groups": {}, "explicit": {}};
    if $e.key == "provider" then .
    elif any(option_groups[]; . == $e.key) and (($e.value | type) == "object") then
        .explicit[$e.key] = $e.value
    elif $e.key == "configDir" then
        (if $flat.configDirectory == null then .root.configDirectory = $e.value else . end)
    elif $e.key == "disableResume" then
        (if $resume and $flat.suppressResumeEvent == null
         then .root.suppressResumeEvent = $e.value else . end)
    elif $resume and ($e.key == "trustWorkingDirectory" or $e.key == "refreshCustomInstructions")
    then .
    elif ($resume | not) and $e.key == "openCanvases" then .
    elif $paths[$e.key] != null then .groups[$paths[$e.key][0]][$paths[$e.key][1]] = $e.value
    else .root[$e.key] = $e.value
    end)
| reduce (.explicit | to_entries[]) as $g (.;
    reduce ($g.value | to_entries[]
            | select(.value != null or ($g.key == "inference" and .key == "defaultProvider")))
        as $m (.; .groups[$g.key][$m.key] = $m.value))
| if (($flat.provider | type) == "object") and (($flat.provider | length) > 0)
     and .groups.inference.providers == null
     and ((.groups.inference // {}) | has("defaultProvider") | not)
     and .groups.github.capi.enabled == null
  then
    ($flat.provider | with_entries(select(.value != null))) as $p
    | ($p | with_entries(select((.key | is_legacy_model_key) | not)) | del(.name)) as $connection
    | ($p | with_entries(select(.key | is_legacy_model_key))) as $model_fields
    | .groups.inference.providers = [{"name": "default"} + $connection]
    | .groups.inference.defaultProvider = "default"
    | (if ($model_fields | length) > 0 and $flat.model != null
          and .groups.inference.models == null
       then .groups.inference.models = [{"provider": "default", "id": $flat.model} + $model_fields]
       else . end)
    | .groups.github.capi = ((.groups.github.capi // {}) + {"enabled": false})
  else . end
| if .groups.mcp.servers != null and .groups.mcp.envValueMode == null
  then .groups.mcp.envValueMode = "direct" else . end
| .root + (.groups | with_entries(select((.value | type) == "object" and (.value | length) > 0)))
'

# Defaults applied (under explicit options) to every session of an "empty" mode client.
_COPILOT_EMPTY_MODE_DEFAULTS_JQ='
reduce ([["experiments", "enableExperimentalMode", false], ["github", "telemetryEnabled", false],
         ["mcp", "oauthTokenStorage", "in-memory"], ["state", "skipEmbeddingRetrieval", true],
         ["state", "embeddingCacheStorage", "in-memory"],
         ["state", "enableCrossSessionStore", false], ["state", "memory", {"enabled": false}],
         ["instructions", "onDemandDiscovery", false],
         ["hooks", "enableRepositoryHooks", false],
         ["git", "enableHostGitOperations", false]][]) as $d (.;
    if .[$d[0]][$d[1]] == null then .[$d[0]][$d[1]] = $d[2] else . end)
'

# Convert a flat session.create / session.resume payload to the SDK protocol 4 grouped shape.
#
# Arguments:
#   $1 - The flat params JSON object
#   $2 - "true" for session.resume (drops create-only members); default "false"
#
# Outputs the grouped params JSON object. Returns 1 if the input is not a JSON object.
_copilot_group_session_params() {
    local flat="$1"
    local is_resume="${2:-false}"

    echo "$flat" | jq -c --argjson resume "$(_copilot_json_bool "$is_resume")" \
        "$_COPILOT_SESSION_GROUPING_JQ"
}

# Build the session.create / session.resume wire params: the grouped payload, plus the
# empty-mode defaults when COPILOT_CLIENT_MODE is "empty".
#
# Arguments:
#   $1 - The flat params JSON object
#   $2 - "true" for session.resume; default "false"
#
# Outputs the wire params JSON object.
_copilot_client_session_wire_params() {
    local flat="$1"
    local is_resume="${2:-false}"

    local grouped
    grouped=$(_copilot_group_session_params "$flat" "$is_resume") || return 1
    if [[ "$(_copilot_client_mode)" == "empty" ]]; then
        grouped=$(echo "$grouped" | jq -c "$_COPILOT_EMPTY_MODE_DEFAULTS_JQ") || return 1
    fi
    echo "$grouped"
}

# Normalize COPILOT_CLIENT_MODE: echoes "coding-agent", "empty", or "invalid".
_copilot_client_mode() {
    case "${COPILOT_CLIENT_MODE:-}" in
        ""|"coding-agent"|"copilot-cli") echo "coding-agent" ;;
        "empty") echo "empty" ;;
        *) echo "invalid" ;;
    esac
}

# In "empty" client mode every create/resume must declare its tool allowlist.
# Returns 0 when allowed, 1 (with an error) otherwise.
_copilot_client_require_available_tools() {
    if [[ "$(_copilot_client_mode)" == "empty" ]] && [[ -z "${COPILOT_AVAILABLE_TOOLS:-}" ]]; then
        echo "ERROR: Client mode \"empty\" requires COPILOT_AVAILABLE_TOOLS on every create and resume" >&2
        return 1
    fi
    return 0
}

# Register the configured network callbacks with network.setProvider.
# Skipped when no COPILOT_NETWORK_* callback is set. Returns 0 on success/skip, 1 on failure.
_copilot_client_register_network_provider() {
    local params='{}'
    if [[ -n "${COPILOT_NETWORK_RESOLVE_PROXY:-}" ]]; then
        params=$(echo "$params" | jq -c '. + {"resolveProxy":{}}') || return 1
    fi
    if [[ -n "${COPILOT_NETWORK_AUTHENTICATE_NEGOTIATE:-}" ]]; then
        params=$(echo "$params" | jq -c '. + {"authenticateNegotiate":{}}') || return 1
    fi
    if [[ -n "${COPILOT_NETWORK_AUTHENTICATE_BASIC:-}" ]]; then
        params=$(echo "$params" | jq -c '. + {"authenticateBasic":{}}') || return 1
    fi
    if [[ "$params" == "{}" ]]; then
        return 0
    fi
    if [[ -n "${COPILOT_NETWORK_SCOPE:-}" ]]; then
        params=$(echo "$params" | jq -c --arg scope "$COPILOT_NETWORK_SCOPE" '. + {"scope":$scope}') || return 1
    fi

    if ! copilot_jsonrpc_request "network.setProvider" "$params"; then
        echo "ERROR: Failed to register network callbacks (network.setProvider)" >&2
        return 1
    fi
    return 0
}

# Extract a PolicyHelperFailure object from a JSON-RPC error (data.policyHelperFailure) or a
# managed settings snapshot (policyHelperFailure). Outputs nothing when none is present.
#
# Arguments:
#   $1 - JSON object (for example $COPILOT_JSONRPC_LAST_ERROR)
#
# Usage:
#   failure=$(copilot_policy_helper_failure "$COPILOT_JSONRPC_LAST_ERROR")
#   echo "$failure" | jq -r '.message'
copilot_policy_helper_failure() {
    local json="${1:-}"
    if [[ -z "$json" ]]; then
        return 0
    fi
    echo "$json" | jq -c 'first(((.data | objects | .policyHelperFailure), .policyHelperFailure) | objects)' 2>/dev/null || true
}

# Record the PolicyHelperFailure carried by the last JSON-RPC error (if any) in
# COPILOT_POLICY_HELPER_FAILURE and report its message on stderr.
_copilot_client_capture_policy_helper_failure() {
    COPILOT_POLICY_HELPER_FAILURE=$(copilot_policy_helper_failure "${COPILOT_JSONRPC_LAST_ERROR:-}")
    if [[ -n "$COPILOT_POLICY_HELPER_FAILURE" ]]; then
        echo "ERROR: Policy helper failure: $(echo "$COPILOT_POLICY_HELPER_FAILURE" | jq -r '.message // "unknown"')" >&2
    fi
    return 0
}

# --- GitHub token provider registry helpers ---

# Register a GitHub token provider function under a new unique registration ID
# (a UUID when uuidgen or /proc is available).
#
# Arguments:
#   $1 - Provider function name
#   $2 - Session ID the registration belongs to (may be empty until known)
#
# Sets:
#   COPILOT_GITHUB_TOKEN_REGISTRATION_ID - The new registration ID
_copilot_github_token_provider_register() {
    local provider="$1"
    local session_id="${2:-}"
    local reg_id=""

    _COPILOT_GITHUB_TOKEN_REGISTRATION_COUNTER=$(( _COPILOT_GITHUB_TOKEN_REGISTRATION_COUNTER + 1 ))
    if command -v uuidgen > /dev/null 2>&1; then
        reg_id=$(uuidgen 2>/dev/null) || reg_id=""
    elif [[ -r /proc/sys/kernel/random/uuid ]]; then
        reg_id=$(cat /proc/sys/kernel/random/uuid 2>/dev/null) || reg_id=""
    fi
    if [[ -z "$reg_id" ]]; then
        reg_id="ghtp-$$-$(date +%s)-${RANDOM}${RANDOM}-${_COPILOT_GITHUB_TOKEN_REGISTRATION_COUNTER}"
    fi

    COPILOT_GITHUB_TOKEN_PROVIDER_REGISTRY+="${reg_id}|${provider}|${session_id}"$'\n'
    COPILOT_GITHUB_TOKEN_REGISTRATION_ID="$reg_id"
    return 0
}

# Remove a registration by ID.
_copilot_github_token_provider_unregister() {
    local reg_id="$1"
    local updated="" line
    while IFS= read -r line; do
        if [[ -n "$line" ]] && [[ "${line%%|*}" != "$reg_id" ]]; then
            updated+="${line}"$'\n'
        fi
    done <<< "$COPILOT_GITHUB_TOKEN_PROVIDER_REGISTRY"
    COPILOT_GITHUB_TOKEN_PROVIDER_REGISTRY="$updated"
    return 0
}

# Remove every registration bound to a session (used when the session is destroyed).
_copilot_github_token_provider_unregister_session() {
    local session_id="$1"
    local updated="" line rid fn sid
    while IFS= read -r line; do
        if [[ -z "$line" ]]; then
            continue
        fi
        IFS='|' read -r rid fn sid <<< "$line"
        if [[ "$sid" != "$session_id" ]]; then
            updated+="${line}"$'\n'
        fi
    done <<< "$COPILOT_GITHUB_TOKEN_PROVIDER_REGISTRY"
    COPILOT_GITHUB_TOKEN_PROVIDER_REGISTRY="$updated"
    return 0
}

# Bind a registration to its session, replacing any earlier registration for the
# same session (for example from a previous resume).
_copilot_github_token_provider_commit() {
    local reg_id="$1"
    local session_id="$2"
    local updated="" line rid fn sid
    while IFS= read -r line; do
        if [[ -z "$line" ]]; then
            continue
        fi
        IFS='|' read -r rid fn sid <<< "$line"
        if [[ "$rid" == "$reg_id" ]]; then
            updated+="${rid}|${fn}|${session_id}"$'\n'
        elif [[ "$sid" != "$session_id" ]]; then
            updated+="${line}"$'\n'
        fi
    done <<< "$COPILOT_GITHUB_TOKEN_PROVIDER_REGISTRY"
    COPILOT_GITHUB_TOKEN_PROVIDER_REGISTRY="$updated"
    return 0
}

# Look up a registration by ID.
#
# Sets:
#   _COPILOT_GITHUB_TOKEN_PROVIDER_FN      - The provider function name
#   _COPILOT_GITHUB_TOKEN_PROVIDER_SESSION - The bound session ID (may be empty)
#
# Returns 0 if found, 1 if not.
_copilot_github_token_provider_lookup() {
    local reg_id="$1"
    local line rid fn sid
    _COPILOT_GITHUB_TOKEN_PROVIDER_FN=""
    _COPILOT_GITHUB_TOKEN_PROVIDER_SESSION=""
    while IFS= read -r line; do
        if [[ -z "$line" ]]; then
            continue
        fi
        IFS='|' read -r rid fn sid <<< "$line"
        if [[ -n "$reg_id" ]] && [[ "$rid" == "$reg_id" ]]; then
            _COPILOT_GITHUB_TOKEN_PROVIDER_FN="$fn"
            _COPILOT_GITHUB_TOKEN_PROVIDER_SESSION="$sid"
            return 0
        fi
    done <<< "$COPILOT_GITHUB_TOKEN_PROVIDER_REGISTRY"
    return 1
}
