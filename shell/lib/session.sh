#!/usr/bin/env bash
# Copilot Session - functions for managing individual conversation sessions.
#
# This module provides functions for sending messages, receiving responses,
# and managing the lifecycle of a conversation session with the Copilot CLI.
#
# Requires: json_rpc.sh

# --- Response Format Constants ---
# Use these with the response_format parameter of send functions.
COPILOT_RESPONSE_FORMAT_TEXT="text"
COPILOT_RESPONSE_FORMAT_IMAGE="image"
COPILOT_RESPONSE_FORMAT_JSON_OBJECT="json_object"

# --- System Prompt Section Constants ---
COPILOT_SECTION_IDENTITY="identity"
COPILOT_SECTION_TONE="tone"
COPILOT_SECTION_TOOL_EFFICIENCY="tool_efficiency"
COPILOT_SECTION_ENVIRONMENT_CONTEXT="environment_context"
COPILOT_SECTION_CODE_CHANGE_RULES="code_change_rules"
COPILOT_SECTION_GUIDELINES="guidelines"
COPILOT_SECTION_SAFETY="safety"
COPILOT_SECTION_TOOL_INSTRUCTIONS="tool_instructions"
COPILOT_SECTION_CUSTOM_INSTRUCTIONS="custom_instructions"
COPILOT_SECTION_LAST_INSTRUCTIONS="last_instructions"

# --- Section Override Action Constants ---
COPILOT_OVERRIDE_REPLACE="replace"
COPILOT_OVERRIDE_REMOVE="remove"
COPILOT_OVERRIDE_APPEND="append"
COPILOT_OVERRIDE_PREPEND="prepend"

# --- System Message Mode Constants ---
COPILOT_SYSTEM_MESSAGE_APPEND="append"
COPILOT_SYSTEM_MESSAGE_REPLACE="replace"
COPILOT_SYSTEM_MESSAGE_CUSTOMIZE="customize"

# --- Tool Defer Loading Constants (ToolDefer) ---
# Control whether a tool is eagerly pre-loaded or lazily discovered via search.
# Set a tool's "defer" field (wire key: toolDefer) to one of these:
COPILOT_TOOL_DEFER_AUTO="auto"     # lazy: discovered on demand
COPILOT_TOOL_DEFER_NEVER="never"   # eager: always pre-loaded

# --- System Message Section (extended) ---
# The identity "preamble" section, and the "preserve" action that shields an
# individually-addressable section from a group-level remove.
COPILOT_SECTION_PREAMBLE="preamble"
COPILOT_OVERRIDE_PRESERVE="preserve"

# --- GitHub Attachment Type Constants ---
# GitHub-anchored attachment variants for context attachments.
COPILOT_GITHUB_COMMIT="GitHubCommit"
COPILOT_GITHUB_RELEASE="GitHubRelease"
COPILOT_GITHUB_ACTIONS_JOB="GitHubActionsJob"
COPILOT_GITHUB_REPOSITORY="GitHubRepository"
COPILOT_GITHUB_FILE_DIFF="GitHubFileDiff"
COPILOT_GITHUB_TREE_COMPARISON="GitHubTreeComparison"
COPILOT_GITHUB_URL="GitHubUrl"
COPILOT_GITHUB_FILE="GitHubFile"
COPILOT_GITHUB_SNIPPET="GitHubSnippet"

# --- Message Send Options ---
# Set these before calling copilot_session_send / _send_and_wait to include them
# in the session.send payload (camelCase wire keys).
# Agent mode override for a single send (wire: agentMode)
COPILOT_AGENT_MODE=""
# Display prompt shown to the user instead of the real prompt (wire: displayPrompt)
COPILOT_DISPLAY_PROMPT=""
# Message source (wire: source): "user", "system", or "agent-<id>"
# (use the COPILOT_MESSAGE_SOURCE_* constants or copilot_message_source_agent)
COPILOT_MESSAGE_SOURCE=""
# JSON Schema for a structured response (JSON object string). When set, the send
# payload carries responseFormat {"type":"json_schema","jsonSchema":{"name":"response",
# "strict":true,"schema":<schema>}} in place of the legacy string response format.
COPILOT_RESPONSE_SCHEMA=""
# Opaque caller-chosen ID for the next turn (wire: clientTurnId), echoed on that turn's events
COPILOT_CLIENT_TURN_ID=""
# tool.shell_output handler function name. During send_and_wait each streamed chunk is passed
# to it as {toolCallId, text, sequence, stream?} (see copilot_shell_output_event_data).
COPILOT_ON_SHELL_OUTPUT=""

# --- Custom Tools ---
# Newline-separated "tool_name|handler_function" records used to answer
# external_tool.requested events during send_and_wait (see copilot_register_tool).
COPILOT_TOOL_HANDLER_REGISTRY=""

# Register a custom tool: appends its definition to COPILOT_TOOLS (sent on the next
# create/resume, with "hasHandler": true) and its handler to COPILOT_TOOL_HANDLER_REGISTRY.
#
# Calls arrive as external_tool.requested session events during copilot_session_send_and_wait.
# Each handler runs as a background job (bash 4.1+), so a slow tool never blocks event
# reading; the call is answered with session.tools.handlePendingToolCall when it finishes.
# A handler is called as:
#   my_tool <arguments_json> <invocation_json>
# where invocation_json is {"sessionId","toolCallId","toolName","requestId","arguments"}
# (also available as $COPILOT_TOOL_INVOCATION). It echoes the result text; a non-zero exit
# reports the call as failed. Inside a handler, copilot_tool_report_progress reports progress.
# Handlers run in a subshell: they cannot change the caller's variables and must not call
# other SDK functions (their connection is closed in the job).
#
# Arguments:
#   $1 - Tool name
#   $2 - Description shown to the model
#   $3 - Handler function name (see above)
#   $4 - Optional JSON Schema for the parameters (JSON object string)
#   $5 - Optional idempotent flag ("true"/"false")
#   $6 - Optional skip_permission flag ("true"): run without a permission prompt; otherwise
#        set COPILOT_PERMISSION_HANDLER to approve the tool
#
# Usage:
#   lookup_order() { echo "Order $(echo "$1" | jq -r '.id') shipped"; }
#   copilot_register_tool "lookup_order" "Look up an order" lookup_order \
#       '{"type":"object","properties":{"id":{"type":"string"}}}' true
copilot_register_tool() {
    local name="$1"
    local description="$2"
    local handler="$3"
    local parameters="${4:-}"
    local idempotent="${5:-}"
    local skip_permission="${6:-}"

    local definition
    definition=$(copilot_tool_definition "$name" "$description" "$parameters" "$idempotent" \
        "$skip_permission") || return 1
    COPILOT_TOOLS=$(jq -c -n --argjson tools "${COPILOT_TOOLS:-[]}" --argjson def "$definition" \
        '[$tools[] | select(.name != $def.name)] + [$def]') || return 1
    COPILOT_TOOL_HANDLER_REGISTRY+="${name}|${handler}"$'\n'
    return 0
}

# --- Tool Progress (experimental) ---
# Running tool calls, one per line: "request_id|fd|pid|session_id|tool_name".
_COPILOT_TOOL_JOBS=""
# Inside a tool handler: the job's channel to the SDK, and the call's invocation JSON.
_COPILOT_TOOL_CHANNEL_FD=""
COPILOT_TOOL_INVOCATION=""

# Report progress for the running tool call (session.tools.reportProgress). Call it from a
# tool handler; the runtime emits a tool.execution_progress session event with the call's
# toolCallId and the message in progressMessage. Best-effort: failures (including runtimes
# without the method) are ignored and never fail the tool call, and calls outside a handler,
# after it returned, or after the client stopped do nothing.
#
# Arguments:
#   $1 - Progress message
#
# Usage:
#   build_tool() { copilot_tool_report_progress "Compiling"; make >&2; echo "built"; }
copilot_tool_report_progress() {
    local message="${1:-}"
    if [[ -z "${_COPILOT_TOOL_CHANNEL_FD:-}" ]]; then
        return 0
    fi
    local encoded
    encoded=$(printf '%s' "$message" | jq -Rs -c . 2>/dev/null) || return 0
    ( trap '' PIPE; printf 'P %s\n' "$encoded" >&"$_COPILOT_TOOL_CHANNEL_FD" ) 2>/dev/null || true
    return 0
}

# The envelope's occurredAt of a session event (ISO 8601), or nothing when absent. On copies
# of events recorded later, such as a sub-agent's event forwarded to its parent, "timestamp"
# is when the copy was recorded and "occurredAt" is when the event originally happened.
#
# Arguments:
#   $1 - Session event JSON object
copilot_event_occurred_at() {
    local event="${1:-}"
    if [[ -z "$event" ]]; then
        return 0
    fi
    printf '%s' "$event" | jq -r '.occurredAt // empty' 2>/dev/null || true
}

# --- Message Source Constants (MessageSource) ---
COPILOT_MESSAGE_SOURCE_USER="user"
COPILOT_MESSAGE_SOURCE_SYSTEM="system"

# Build an agent message source ("agent-<id>").
# Usage: COPILOT_MESSAGE_SOURCE=$(copilot_message_source_agent "build-bot")
copilot_message_source_agent() {
    echo "agent-$1"
}

# --- Additional Handler Conventions (parity with @github/copilot-sdk) ---
# Like COPILOT_ELICITATION_HANDLER, set each of these to a shell function name.
#
# BYOK bearer token provider (per-session token minting). Convention:
#   copilot_bearer_token_provider <session_id>   → echoes bearer token
# (also referred to as get_bearer_token in other SDKs)
COPILOT_BEARER_TOKEN_PROVIDER=""
# HTTP request handler intercepting outbound LLM inference requests
# (CopilotRequestHandler). Convention:
#   copilot_request_handler <request_json>       → echoes (possibly mutated) request_json
COPILOT_REQUEST_HANDLER=""
# Lifecycle hooks (set to function names). Hook conventions:
#   copilot_on_pre_tool_use      <context_json>
#   copilot_on_post_tool_use     <context_json>   (post_tool_use)
#   copilot_on_pre_mcp_tool_call <context_json>   (pre_mcp_tool_call)
#   copilot_on_user_prompt_transformed <context_json>   (user_prompt_transformed)
#   copilot_on_mcp_auth_request  <context_json>
COPILOT_ON_POST_TOOL_USE=""
COPILOT_ON_PRE_MCP_TOOL_CALL=""
# Sub-agent lifecycle hooks (subagentStart / subagentStop). Setting either one makes
# create/resume send "hooks": true; hooks.invoke requests are then answered by
# _copilot_session_handle_hooks_invoke, which also dispatches COPILOT_ON_POST_TOOL_USE
# and COPILOT_ON_PRE_MCP_TOOL_CALL. Conventions (echo a JSON output object, or nothing):
#   copilot_on_subagent_start <input_json>
#       input: {transcriptPath, agentName, agentDisplayName?, agentDescription?, ...}
#       output: {"additionalContext":"..."}
#   copilot_on_subagent_stop  <input_json>
#       input: start fields + {agentId?, agentType, stopReason:"end_turn", response}
#       output: {"decision":"block"|"allow","reason":"...","modifiedResponse":"..."}
COPILOT_ON_SUBAGENT_START=""
COPILOT_ON_SUBAGENT_STOP=""

# --- Command Handler Support ---
# Commands (COPILOT_COMMANDS) run as command.execute session events during send_and_wait and
# are answered with session.commands.handlePendingCommand. Command contexts are passed as JSON
# strings with these fields:
#   sessionId     - Session ID where the command was invoked
#   command       - Full command text (e.g. "/deploy production")
#   commandName   - Command name without leading /
#   args          - Raw argument string after the command name
#
# Command definitions are JSON objects with:
#   name          - Command name (without leading /)
#   description   - Human-readable description (optional)
#   handler       - Name of the shell function to call (optional; only name and description
#                   are sent to the runtime)
#
# Command handlers are shell functions that receive a JSON context string:
#   my_command_handler() { local context="$1"; ... }
# A command's own handler is used, else COPILOT_COMMAND_HANDLER; without either the runtime is
# told "Unknown command: <name>". A non-zero exit reports the handler's output (or
# "Command /<name> failed") as the error.

# --- Elicitation Support ---
# Set COPILOT_ELICITATION_HANDLER to answer elicitation.requested session events (create and
# resume then request elicitation); answers are sent with session.ui.handlePendingElicitation.
# Elicitation contexts are passed as JSON strings with these fields:
#   sessionId         - Session that triggered the request
#   message           - Prompt message to show the user
#   requestedSchema   - JSON schema for expected input (optional)
#   mode              - Elicitation mode (optional)
#   elicitationSource - Source that initiated the request (optional)
#   url               - Optional URL for context
#   requestId         - Pending request ID
#   _meta             - Opaque metadata of negotiated extensions (optional)
#
# Elicitation results are JSON objects with:
#   action   - "accept", "decline", or "cancel"
#   content  - JSON object of form values (optional, for "accept")
#   _meta    - Opaque metadata (optional), sent back to the runtime unchanged
# A failing handler (or an invalid result) cancels the request.
#
# Elicitation handlers are shell functions that receive a JSON context string
# and echo a JSON result:
#   my_elicitation_handler() { local context="$1"; echo '{"action":"accept","content":{}}'; }

# --- Handler Registration ---
# Set these to a shell function name to handle callbacks during send_and_wait.

# Elicitation handler function name (receives JSON context, echoes JSON result)
COPILOT_ELICITATION_HANDLER=""
# Command handler function name used for commands without their own handler
COPILOT_COMMAND_HANDLER=""
# Session event observer function name. During send_and_wait it is called (in the calling
# shell, so it can update variables) with each session event object:
#   my_event_handler <event_json>   event: {"id","timestamp","type","data","parentId"?,
#                                           "ephemeral"?,"agentId"?,"occurredAt"?}
COPILOT_EVENT_HANDLER=""

# --- Host Policy Pre-check (experimental) ---
# Set both to declare a non-prompting callback that the runtime calls before the Assisted
# Permissions judge. After create/resume the SDK enables it only when
# session.permissions.getCapabilities reports hostPolicyPreCheck true; it is never part of the
# create/resume payload, so set it again before resuming. The callback receives the request
# {"sessionId","requestId","permissionRequest","promptRequest","agentMode"?,"policyRevision"}
# and must decide without prompting or side effects, echoing {"decision":"approve"|"defer",
# "policyRevision":N} (or just "approve" / "defer" for the declared revision). "approve" settles
# the request without prompting; "defer" continues through the normal permission flow.
COPILOT_HOST_POLICY_PRE_CHECK_HANDLER=""
# Policy revision (integer from 0 through 2^53 - 1)
COPILOT_HOST_POLICY_PRE_CHECK_REVISION=""
# Sessions that declared a pre-check, one per line: "session_id|handler|revision".
_COPILOT_HOST_POLICY_SESSIONS=""

# --- Session State ---
# The active session ID (set by copilot_client_create_session / resume)
COPILOT_SESSION_ID=""
# Last assistant message content from send_and_wait
COPILOT_SESSION_LAST_RESPONSE=""
# Last session events JSON array from get_messages
COPILOT_SESSION_MESSAGES=""
# Parsed structured result (compact JSON) from send_and_wait_structured
COPILOT_SESSION_STRUCTURED_RESPONSE=""
# Result JSON of the last copilot_session_set_permission_mode ({"success","mode","reason"?})
COPILOT_PERMISSION_MODE_RESULT=""

# --- Session Functions ---

# Send a message to the current session.
#
# Arguments:
#   $1 - The prompt text (required)
#   $2 - Optional session ID (defaults to COPILOT_SESSION_ID)
#   $3 - Optional response format (use COPILOT_RESPONSE_FORMAT_* constants)
#   $4 - Optional image options JSON string (e.g. '{"size":"1024x1024","quality":"high","style":"natural"}')
#
# Sets:
#   COPILOT_JSONRPC_LAST_RESPONSE - The full send response
#
# Usage:
#   copilot_session_send "What is 2+2?"
#   copilot_session_send "Generate a cat" "" "$COPILOT_RESPONSE_FORMAT_IMAGE" '{"size":"1024x1024","quality":"high","style":"natural"}'
#   message_id=$(copilot_jsonrpc_get_result_field '.messageId')
#
# Returns 0 on success, 1 on failure.
copilot_session_send() {
    local prompt="$1"
    local session_id="${2:-$COPILOT_SESSION_ID}"
    local response_format="${3:-}"
    local image_options="${4:-}"

    if [[ -z "$session_id" ]]; then
        echo "ERROR: No active session. Create or resume a session first." >&2
        return 1
    fi

    if [[ -z "$prompt" ]]; then
        echo "ERROR: prompt is required" >&2
        return 1
    fi

    local params
    params=$(jq -c -n \
        --arg sid "$session_id" \
        --arg prompt "$prompt" \
        '{"sessionId":$sid,"prompt":$prompt}')

    # Add optional responseFormat if provided
    if [[ -n "$response_format" ]]; then
        params=$(echo "$params" | jq -c --arg rf "$response_format" '. + {"responseFormat":$rf}')
    fi

    # Add optional imageOptions if provided (expects a JSON string)
    if [[ -n "$image_options" ]]; then
        params=$(echo "$params" | jq -c --argjson io "$image_options" '. + {"imageOptions":$io}')
    fi

    # Add custom HTTP headers for outbound model requests if set
    if [[ -n "$COPILOT_REQUEST_HEADERS" ]]; then
        params=$(echo "$params" | jq -c --argjson rh "$COPILOT_REQUEST_HEADERS" '. + {"requestHeaders":$rh}')
    fi

    # Add message agent mode override if set
    if [[ -n "$COPILOT_AGENT_MODE" ]]; then
        params=$(echo "$params" | jq -c --arg am "$COPILOT_AGENT_MODE" '. + {"agentMode":$am}')
    fi

    # Add display prompt (shown to the user in place of the real prompt) if set
    if [[ -n "$COPILOT_DISPLAY_PROMPT" ]]; then
        params=$(echo "$params" | jq -c --arg dp "$COPILOT_DISPLAY_PROMPT" '. + {"displayPrompt":$dp}')
    fi

    # Add message source and structured-output schema if set
    params=$(_copilot_session_add_message_options "$params") || return 1

    if ! copilot_jsonrpc_request "session.send" "$params"; then
        echo "ERROR: Failed to send message" >&2
        return 1
    fi

    return 0
}

# Send a message and wait for the session to become idle.
#
# This function sends a prompt, then polls for events until it receives
# a session.idle event, indicating the assistant has finished responding.
#
# Arguments:
#   $1 - The prompt text (required)
#   $2 - Optional session ID (defaults to COPILOT_SESSION_ID)
#   $3 - Timeout in seconds (default: 60)
#   $4 - Poll interval in seconds (default: 1)
#   $5 - Optional response format (use COPILOT_RESPONSE_FORMAT_* constants)
#   $6 - Optional image options JSON string (e.g. '{"size":"1024x1024","quality":"high","style":"natural"}')
#
# Sets:
#   COPILOT_SESSION_LAST_RESPONSE - The last assistant message content (text)
#   COPILOT_JSONRPC_LAST_RESPONSE - The last raw JSON-RPC response
#
# Returns 0 on success (idle reached), 1 on failure or timeout.
copilot_session_send_and_wait() {
    local prompt="$1"
    local session_id="${2:-$COPILOT_SESSION_ID}"
    local timeout="${3:-60}"
    local poll_interval="${4:-1}"
    local response_format="${5:-}"
    local image_options="${6:-}"

    COPILOT_SESSION_LAST_RESPONSE=""

    if [[ -z "$session_id" ]]; then
        echo "ERROR: No active session. Create or resume a session first." >&2
        return 1
    fi

    if [[ -z "$prompt" ]]; then
        echo "ERROR: prompt is required" >&2
        return 1
    fi

    # Send the message
    local params
    params=$(jq -c -n \
        --arg sid "$session_id" \
        --arg prompt "$prompt" \
        '{"sessionId":$sid,"prompt":$prompt}')

    # Add optional responseFormat if provided
    if [[ -n "$response_format" ]]; then
        params=$(echo "$params" | jq -c --arg rf "$response_format" '. + {"responseFormat":$rf}')
    fi

    # Add optional imageOptions if provided (expects a JSON string)
    if [[ -n "$image_options" ]]; then
        params=$(echo "$params" | jq -c --argjson io "$image_options" '. + {"imageOptions":$io}')
    fi

    # Add custom HTTP headers for outbound model requests if set
    if [[ -n "$COPILOT_REQUEST_HEADERS" ]]; then
        params=$(echo "$params" | jq -c --argjson rh "$COPILOT_REQUEST_HEADERS" '. + {"requestHeaders":$rh}')
    fi

    # Add message agent mode override if set
    if [[ -n "$COPILOT_AGENT_MODE" ]]; then
        params=$(echo "$params" | jq -c --arg am "$COPILOT_AGENT_MODE" '. + {"agentMode":$am}')
    fi

    # Add display prompt (shown to the user in place of the real prompt) if set
    if [[ -n "$COPILOT_DISPLAY_PROMPT" ]]; then
        params=$(echo "$params" | jq -c --arg dp "$COPILOT_DISPLAY_PROMPT" '. + {"displayPrompt":$dp}')
    fi

    # Add message source and structured-output schema if set
    params=$(_copilot_session_add_message_options "$params") || return 1

    # Answer requests that arrived before this call (their stale idle/error events are ignored)
    _COPILOT_WAIT_DONE=""
    _COPILOT_WAIT_CONTENT=""
    _COPILOT_WAIT_ERROR=""
    _copilot_session_drain_events "$session_id" "requests-only"

    if ! copilot_jsonrpc_request "session.send" "$params"; then
        echo "ERROR: Failed to send message" >&2
        return 1
    fi

    # Dispatch events until session.idle. Custom tool handlers run as background jobs, so
    # events keep being read while they work; poll_interval bounds each wait for input.
    local started=$SECONDS
    local readable=0
    local wait_seconds
    while true; do
        _copilot_session_drain_events "$session_id" ""
        if [[ -n "$_COPILOT_WAIT_DONE" ]]; then
            break
        fi
        _copilot_tool_jobs_poll

        if (( SECONDS - started >= timeout )); then
            echo "ERROR: Timeout after ${timeout}s waiting for session.idle" >&2
            COPILOT_SESSION_LAST_RESPONSE="$_COPILOT_WAIT_CONTENT"
            return 1
        fi

        wait_seconds="$poll_interval"
        if [[ -n "$_COPILOT_TOOL_JOBS" ]]; then
            wait_seconds="0.05"
        fi
        readable=0
        _copilot_jsonrpc_wait_readable "$wait_seconds" || readable=$?
        if (( readable == 0 )); then
            if ! copilot_jsonrpc_read_message; then
                echo "ERROR: Lost the connection to the Copilot CLI while waiting for session.idle" >&2
                COPILOT_SESSION_LAST_RESPONSE="$_COPILOT_WAIT_CONTENT"
                return 1
            fi
            _copilot_session_dispatch "$COPILOT_JSONRPC_LAST_RESPONSE" "$session_id" ""
            if [[ -n "$_COPILOT_WAIT_DONE" ]]; then
                break
            fi
        elif (( readable == 2 )); then
            echo "ERROR: The Copilot CLI closed the connection while waiting for session.idle" >&2
            COPILOT_SESSION_LAST_RESPONSE="$_COPILOT_WAIT_CONTENT"
            return 1
        fi
    done

    COPILOT_SESSION_LAST_RESPONSE="$_COPILOT_WAIT_CONTENT"
    if [[ "$_COPILOT_WAIT_DONE" == "error" ]]; then
        echo "ERROR: Session error: $_COPILOT_WAIT_ERROR" >&2
        return 1
    fi
    return 0
}

# Wait state of copilot_session_send_and_wait: "idle" or "error" once done, the last assistant
# message content, and the session error message.
_COPILOT_WAIT_DONE=""
_COPILOT_WAIT_CONTENT=""
_COPILOT_WAIT_ERROR=""

# Dispatch the session events queued while a request waited for its response (see
# COPILOT_JSONRPC_PENDING_EVENTS), oldest first, until the wait is done.
#
# Arguments:
#   $1 - Session ID being waited on
#   $2 - "requests-only" to answer request events without updating the wait state
_copilot_session_drain_events() {
    local session_id="$1"
    local mode="${2:-}"
    local queued
    while (( ${#COPILOT_JSONRPC_PENDING_EVENTS[@]} > 0 )); do
        queued="${COPILOT_JSONRPC_PENDING_EVENTS[0]}"
        COPILOT_JSONRPC_PENDING_EVENTS=("${COPILOT_JSONRPC_PENDING_EVENTS[@]:1}")
        _copilot_session_dispatch "$queued" "$session_id" "$mode"
        if [[ -n "$_COPILOT_WAIT_DONE" ]]; then
            break
        fi
    done
    return 0
}

# Dispatch one message read from the CLI while waiting: session events (requests that
# protocol 4 delivers as events are answered with session RPCs) and server -> client requests.
#
# Arguments:
#   $1 - The raw JSON-RPC message
#   $2 - Session ID being waited on (its idle, error, and assistant.message events end or
#        update the wait)
#   $3 - "requests-only" to answer request events without updating the wait state
_copilot_session_dispatch() {
    local msg="$1"
    local session_id="$2"
    local mode="${3:-}"
    local fields method="" event_type="" event_session="" has_id=""
    fields=$(printf '%s' "$msg" | jq -r '(.method // ""), (.params.event.type // ""),
        (.params.sessionId // ""), (if has("id") then "1" else "" end)' 2>/dev/null) || return 0
    { IFS= read -r method; IFS= read -r event_type; IFS= read -r event_session; IFS= read -r has_id; } \
        <<< "$fields" || true

    if [[ "$method" != "session.event" ]]; then
        # Server -> client requests (userInput.request, hooks.invoke, hostPolicy.preCheck, ...)
        if [[ -n "$method" ]] && [[ -n "$has_id" ]]; then
            _copilot_handle_server_request "$msg" || true
        fi
        # Responses to answers sent without waiting ({"success": false} included) are ignored
        return 0
    fi

    if [[ -n "${COPILOT_EVENT_HANDLER:-}" ]] && declare -f "$COPILOT_EVENT_HANDLER" > /dev/null 2>&1; then
        local event
        event=$(printf '%s' "$msg" | jq -c '.params.event' 2>/dev/null) || event=""
        if [[ -n "$event" ]]; then
            "$COPILOT_EVENT_HANDLER" "$event" || true
        fi
    fi

    local own_session=""
    if [[ -z "$event_session" ]] || [[ "$event_session" == "$session_id" ]]; then
        own_session="true"
    fi

    case "$event_type" in
        "assistant.message")
            if [[ "$mode" != "requests-only" ]] && [[ -n "$own_session" ]]; then
                _COPILOT_WAIT_CONTENT=$(printf '%s' "$msg" | jq -r '.params.event.data.content // empty' 2>/dev/null) || true
            fi
            ;;
        "tool.shell_output")
            if [[ -n "${COPILOT_ON_SHELL_OUTPUT:-}" ]] && declare -f "$COPILOT_ON_SHELL_OUTPUT" > /dev/null 2>&1; then
                local shell_output
                shell_output=$(copilot_shell_output_event_data "$(printf '%s' "$msg" | jq -c '.params.event' 2>/dev/null)")
                if [[ -n "$shell_output" ]]; then
                    "$COPILOT_ON_SHELL_OUTPUT" "$shell_output" || true
                fi
            fi
            ;;
        "external_tool.requested")
            _copilot_session_handle_external_tool "$msg" "$session_id" || true
            ;;
        "external_tool.completed")
            local completed_id
            completed_id=$(printf '%s' "$msg" | jq -r '.params.event.data.requestId // empty' 2>/dev/null) || completed_id=""
            if [[ -n "$completed_id" ]]; then
                _copilot_tool_job_cancel "$completed_id"
            fi
            ;;
        "permission.requested")
            _copilot_session_handle_permission_requested "$msg" "$session_id" || true
            ;;
        "elicitation.requested")
            _copilot_session_handle_elicitation "$msg" "$session_id" || true
            ;;
        "command.execute")
            _copilot_session_handle_command "$msg" "$session_id" || true
            ;;
        "mcp.oauth_required")
            _copilot_session_handle_mcp_oauth "$msg" "$session_id" || true
            ;;
        "session.idle")
            if [[ "$mode" != "requests-only" ]] && [[ -n "$own_session" ]]; then
                _COPILOT_WAIT_DONE="idle"
            fi
            ;;
        "session.error")
            if [[ "$mode" != "requests-only" ]] && [[ -n "$own_session" ]]; then
                _COPILOT_WAIT_ERROR=$(printf '%s' "$msg" | jq -r '.params.event.data.message // "Unknown error"' 2>/dev/null) || _COPILOT_WAIT_ERROR="Unknown error"
                _COPILOT_WAIT_DONE="error"
            fi
            ;;
    esac
    return 0
}

# Get all messages/events from the current session history.
#
# Arguments:
#   $1 - Optional session ID (defaults to COPILOT_SESSION_ID)
#
# Sets:
#   COPILOT_SESSION_MESSAGES - JSON array of all session events
#   COPILOT_JSONRPC_LAST_RESPONSE - The full getMessages response
#
# Usage:
#   copilot_session_get_messages
#   echo "$COPILOT_SESSION_MESSAGES" | jq '.[] | select(.type == "assistant.message") | .data.content'
#
# Returns 0 on success, 1 on failure.
copilot_session_get_messages() {
    local session_id="${1:-$COPILOT_SESSION_ID}"

    COPILOT_SESSION_MESSAGES=""

    if [[ -z "$session_id" ]]; then
        echo "ERROR: No active session. Create or resume a session first." >&2
        return 1
    fi

    local params
    params=$(jq -c -n --arg sid "$session_id" '{"sessionId":$sid}')

    if ! copilot_jsonrpc_request "session.getMessages" "$params"; then
        echo "ERROR: Failed to get messages" >&2
        return 1
    fi

    COPILOT_SESSION_MESSAGES=$(copilot_jsonrpc_get_result_field '.events')
    return 0
}

# Get metadata for the current session.
#
# Arguments:
#   $1 - Optional session ID (defaults to COPILOT_SESSION_ID)
#
# Sets:
#   COPILOT_JSONRPC_LAST_RESPONSE - The full getMetadata response
#
# Usage:
#   copilot_session_get_metadata
#   echo "$COPILOT_JSONRPC_LAST_RESPONSE" | jq '.result'
#
# Returns 0 on success, 1 on failure.
copilot_session_get_metadata() {
    local session_id="${1:-$COPILOT_SESSION_ID}"

    if [[ -z "$session_id" ]]; then
        echo "ERROR: No active session. Create or resume a session first." >&2
        return 1
    fi

    local params
    params=$(jq -c -n --arg sid "$session_id" '{"sessionId":$sid}')

    if ! copilot_jsonrpc_request "session.getMetadata" "$params"; then
        echo "ERROR: Failed to get metadata" >&2
        return 1
    fi

    return 0
}

# Abort the currently processing message in the session.
#
# Arguments:
#   $1 - Optional session ID (defaults to COPILOT_SESSION_ID)
#
# Returns 0 on success, 1 on failure.
copilot_session_abort() {
    local session_id="${1:-$COPILOT_SESSION_ID}"

    if [[ -z "$session_id" ]]; then
        echo "ERROR: No active session. Create or resume a session first." >&2
        return 1
    fi

    local params
    params=$(jq -c -n --arg sid "$session_id" '{"sessionId":$sid}')

    if ! copilot_jsonrpc_request "session.abort" "$params"; then
        echo "ERROR: Failed to abort session" >&2
        return 1
    fi

    return 0
}

# Destroy the current session and release resources.
#
# Sends session.detach (keeping on-disk state so the session can be resumed);
# falls back to session.destroy when the CLI does not implement session.detach.
#
# Arguments:
#   $1 - Optional session ID (defaults to COPILOT_SESSION_ID)
#
# Returns 0 on success, 1 on failure.
copilot_session_destroy() {
    local session_id="${1:-$COPILOT_SESSION_ID}"

    if [[ -z "$session_id" ]]; then
        echo "ERROR: No active session." >&2
        return 1
    fi

    local params
    params=$(jq -c -n --arg sid "$session_id" '{"sessionId":$sid}')

    if ! copilot_jsonrpc_request "session.detach" "$params"; then
        local error_code
        error_code=$(echo "$COPILOT_JSONRPC_LAST_ERROR" | jq -r '.code // empty' 2>/dev/null) || error_code=""
        # -32601 (method not found): older CLI without session.detach
        if [[ "$error_code" != "-32601" ]] || ! copilot_jsonrpc_request "session.destroy" "$params"; then
            echo "ERROR: Failed to destroy session" >&2
            return 1
        fi
    fi

    # Drop GitHub token provider registrations bound to this session
    if declare -f _copilot_github_token_provider_unregister_session > /dev/null 2>&1; then
        _copilot_github_token_provider_unregister_session "$session_id"
    fi
    # Running tool calls of the session are no longer answered; drop its host policy pre-check
    _copilot_tool_jobs_cancel_all "$session_id"
    _copilot_host_policy_unregister "$session_id"

    # Clear session state if this was the active session
    if [[ "$session_id" == "$COPILOT_SESSION_ID" ]]; then
        COPILOT_SESSION_ID=""
        COPILOT_SESSION_LAST_RESPONSE=""
        COPILOT_SESSION_MESSAGES=""
    fi

    return 0
}

# Send a message with a JSON Schema and parse the structured result.
#
# Sets COPILOT_RESPONSE_SCHEMA for this call only, waits via
# copilot_session_send_and_wait, and parses the final assistant content as JSON.
#
# Arguments:
#   $1 - The prompt text (required)
#   $2 - JSON Schema (JSON object string, required)
#   $3 - Optional session ID (defaults to COPILOT_SESSION_ID)
#   $4 - Timeout in seconds (default: 60)
#
# Sets:
#   COPILOT_SESSION_STRUCTURED_RESPONSE - The parsed result (compact JSON)
#   COPILOT_SESSION_LAST_RESPONSE       - The raw assistant message content
#
# Usage:
#   copilot_session_send_and_wait_structured "What is 2+2?" \
#       '{"type":"object","properties":{"answer":{"type":"integer"}},"required":["answer"],"additionalProperties":false}'
#   echo "$COPILOT_SESSION_STRUCTURED_RESPONSE" | jq '.answer'
#
# Returns 0 on success, 1 on failure (including a missing or non-JSON result).
copilot_session_send_and_wait_structured() {
    local prompt="$1"
    local response_schema="${2:-}"
    local session_id="${3:-$COPILOT_SESSION_ID}"
    local timeout="${4:-60}"

    COPILOT_SESSION_STRUCTURED_RESPONSE=""

    if [[ -z "$response_schema" ]]; then
        echo "ERROR: response_schema is required" >&2
        return 1
    fi

    local COPILOT_RESPONSE_SCHEMA="$response_schema"
    if ! copilot_session_send_and_wait "$prompt" "$session_id" "$timeout"; then
        return 1
    fi

    if [[ -z "$COPILOT_SESSION_LAST_RESPONSE" ]]; then
        echo "ERROR: The requested run completed without a structured assistant response" >&2
        return 1
    fi

    local parsed
    if ! parsed=$(echo "$COPILOT_SESSION_LAST_RESPONSE" | jq -c . 2>/dev/null); then
        echo "ERROR: The structured assistant response is not valid JSON" >&2
        return 1
    fi
    COPILOT_SESSION_STRUCTURED_RESPONSE="$parsed"
    return 0
}

# Change the Auto routing preference (experimental) without changing the model.
#
# Arguments:
#   $1 - Tier: efficiency|balance|intelligence|fast; "" or "null" returns to
#        default Auto routing (sends JSON null)
#   $2 - Optional session ID (defaults to COPILOT_SESSION_ID)
#
# Sets:
#   COPILOT_JSONRPC_LAST_RESPONSE - The response (status, effectiveAutoTier,
#     pendingAutoTier, activatingAutoTier, supersededAutoTier)
#
# Usage:
#   copilot_session_set_auto_tier "intelligence"
#   copilot_jsonrpc_get_result_field '.status'
#
# Returns 0 on success, 1 on failure.
copilot_session_set_auto_tier() {
    local auto_tier="${1:-}"
    local session_id="${2:-$COPILOT_SESSION_ID}"

    if [[ -z "$session_id" ]]; then
        echo "ERROR: No active session. Create or resume a session first." >&2
        return 1
    fi

    local params
    if [[ -z "$auto_tier" ]] || [[ "$auto_tier" == "null" ]]; then
        params=$(jq -c -n --arg sid "$session_id" '{"sessionId":$sid,"autoTier":null}')
    else
        params=$(jq -c -n --arg sid "$session_id" --arg tier "$auto_tier" '{"sessionId":$sid,"autoTier":$tier}')
    fi

    if ! copilot_jsonrpc_request "session.model.switchAutoTier" "$params"; then
        echo "ERROR: Failed to switch auto tier" >&2
        return 1
    fi

    return 0
}

# Get the managed (enterprise) settings resolved for a session.
#
# Arguments:
#   $1 - Optional session ID (defaults to COPILOT_SESSION_ID)
#
# Sets:
#   COPILOT_JSONRPC_LAST_RESPONSE - The session.managedSettings.get response
#
# Returns 0 on success, 1 on failure.
copilot_session_get_managed_settings() {
    local session_id="${1:-$COPILOT_SESSION_ID}"

    if [[ -z "$session_id" ]]; then
        echo "ERROR: No active session. Create or resume a session first." >&2
        return 1
    fi

    local params
    params=$(jq -c -n --arg sid "$session_id" '{"sessionId":$sid}')

    if ! copilot_jsonrpc_request "session.managedSettings.get" "$params"; then
        echo "ERROR: Failed to get managed settings" >&2
        return 1
    fi

    return 0
}

# Re-run the managed-settings policy helper for a session.
#
# Arguments:
#   $1 - Optional session ID (defaults to COPILOT_SESSION_ID)
#
# Sets:
#   COPILOT_JSONRPC_LAST_RESPONSE - The session.managedSettings.recheckPolicyHelper response
#
# Returns 0 on success, 1 on failure.
copilot_session_recheck_policy_helper() {
    local session_id="${1:-$COPILOT_SESSION_ID}"

    if [[ -z "$session_id" ]]; then
        echo "ERROR: No active session. Create or resume a session first." >&2
        return 1
    fi

    local params
    params=$(jq -c -n --arg sid "$session_id" '{"sessionId":$sid}')

    if ! copilot_jsonrpc_request "session.managedSettings.recheckPolicyHelper" "$params"; then
        echo "ERROR: Failed to recheck policy helper" >&2
        return 1
    fi

    return 0
}

# Change the session's permission mode.
#
# Arguments:
#   $1 - Permission mode: "manual", "assisted", or "allow-all"
#   $2 - Optional session ID (defaults to COPILOT_SESSION_ID)
#
# Sets:
#   COPILOT_PERMISSION_MODE_RESULT - The result JSON ({"success","mode","reason"?})
#   COPILOT_JSONRPC_LAST_RESPONSE  - The full session.permissions.setMode response
#
# When the runtime refuses the mode, the result has "success":false and, when known, a
# "reason" such as $COPILOT_PERMISSION_MODE_REFUSAL_MANAGED_POLICY ("managed_policy").
#
# Returns 0 when the mode was applied, 1 when it was refused or the request failed.
copilot_session_set_permission_mode() {
    local mode="$1"
    local session_id="${2:-$COPILOT_SESSION_ID}"

    COPILOT_PERMISSION_MODE_RESULT=""

    if [[ -z "$session_id" ]]; then
        echo "ERROR: No active session. Create or resume a session first." >&2
        return 1
    fi

    local params
    params=$(jq -c -n --arg sid "$session_id" --arg mode "$mode" '{"sessionId":$sid,"mode":$mode}')

    if ! copilot_jsonrpc_request "session.permissions.setMode" "$params"; then
        echo "ERROR: Failed to set permission mode" >&2
        return 1
    fi

    COPILOT_PERMISSION_MODE_RESULT=$(copilot_jsonrpc_get_result | jq -c '.' 2>/dev/null) || COPILOT_PERMISSION_MODE_RESULT=""
    if [[ "$(echo "$COPILOT_PERMISSION_MODE_RESULT" | jq -r '.success // false' 2>/dev/null)" != "true" ]]; then
        local reason
        reason=$(echo "$COPILOT_PERMISSION_MODE_RESULT" | jq -r '.reason // "unknown"' 2>/dev/null) || reason="unknown"
        echo "ERROR: Permission mode \"$mode\" was refused (reason: $reason)" >&2
        return 1
    fi

    return 0
}

# --- Internal Functions ---

# Append the message source and structured-output schema (if set) to send params.
# Outputs the updated params JSON object.
_copilot_session_add_message_options() {
    local params="$1"

    if [[ -n "${COPILOT_MESSAGE_SOURCE:-}" ]]; then
        params=$(echo "$params" | jq -c --arg src "$COPILOT_MESSAGE_SOURCE" '. + {"source":$src}') || return 1
    fi
    if [[ -n "${COPILOT_CLIENT_TURN_ID:-}" ]]; then
        params=$(echo "$params" | jq -c --arg ctid "$COPILOT_CLIENT_TURN_ID" '. + {"clientTurnId":$ctid}') || return 1
    fi
    if [[ -n "${COPILOT_RESPONSE_SCHEMA:-}" ]]; then
        params=$(echo "$params" | jq -c --argjson rs "$COPILOT_RESPONSE_SCHEMA" \
            '. + {"responseFormat":{"type":"json_schema","jsonSchema":{"name":"response","strict":true,"schema":$rs}}}') || return 1
    fi

    echo "$params"
}

# Answer a server -> client JSON-RPC request the SDK handles inline.
# Called from copilot_jsonrpc_request and copilot_session_send_and_wait.
#
# Arguments:
#   $1 - The raw JSON-RPC message
#
# Returns 0 when the request was answered (unknown methods get a -32601 error), 1 when the
# message is not a request.
_copilot_handle_server_request() {
    local msg="$1"
    local method req_id
    method=$(echo "$msg" | jq -r '.method // empty' 2>/dev/null) || method=""
    req_id=$(echo "$msg" | jq -c '.id // empty' 2>/dev/null) || req_id=""

    if [[ -z "$req_id" ]]; then
        return 1
    fi

    case "$method" in
        "gitHubToken.getToken")
            _copilot_session_handle_github_token_request "$msg" "$req_id"
            return 0
            ;;
        "hooks.invoke")
            _copilot_session_handle_hooks_invoke "$msg" "$req_id"
            return 0
            ;;
        "shellAuthentication.request")
            _copilot_session_handle_shell_authentication "$msg" "$req_id"
            return 0
            ;;
        "shellAuthentication.cancel")
            # Handlers run synchronously, so a cancellation only arrives after the handler
            # for that request has returned; acknowledge it.
            _copilot_send_rpc_result "$req_id" '{}'
            return 0
            ;;
        "memoryStore.store")
            _copilot_session_handle_memory_store "$msg" "$req_id"
            return 0
            ;;
        "network.resolveProxy"|"network.authenticateNegotiate"|"network.authenticateBasic")
            _copilot_handle_network_request "$method" "$msg" "$req_id"
            return 0
            ;;
        "userInput.request")
            _copilot_session_handle_user_input "$msg" "$req_id"
            return 0
            ;;
        "exitPlanMode.request")
            _copilot_session_handle_exit_plan_mode "$msg" "$req_id"
            return 0
            ;;
        "hostPolicy.preCheck")
            _copilot_session_handle_host_policy_pre_check "$msg" "$req_id"
            return 0
            ;;
    esac

    # Never leave a request unanswered: the runtime would wait for it forever.
    _copilot_send_rpc_error "$req_id" -32601 "Method not found: $method"
    return 0
}

# Send a JSON-RPC success response.
# Arguments:
#   $1 - Request id (JSON)
#   $2 - Result (JSON)
_copilot_send_rpc_result() {
    local response
    response=$(jq -c -n --argjson id "$1" --argjson res "$2" '{"jsonrpc":"2.0","id":$id,"result":$res}') || return 1
    copilot_jsonrpc_send_message "$response"
}

# Send a JSON-RPC error response.
# Arguments:
#   $1 - Request id (JSON)
#   $2 - Error code (integer)
#   $3 - Error message
_copilot_send_rpc_error() {
    local response
    response=$(jq -c -n --argjson id "$1" --argjson code "$2" --arg msg "$3" \
        '{"jsonrpc":"2.0","id":$id,"error":{"code":$code,"message":$msg}}') || return 1
    copilot_jsonrpc_send_message "$response"
}

# Answer shellAuthentication.request by calling COPILOT_SHELL_AUTHENTICATION_HANDLER.
# Only {"action":"accept","value":<string>} is forwarded; anything else cancels the prompt.
# The answer is never logged.
_copilot_session_handle_shell_authentication() {
    local msg="$1"
    local req_id="$2"
    local result='{"action":"cancel"}'
    local handler="${COPILOT_SHELL_AUTHENTICATION_HANDLER:-}"
    local request
    request=$(echo "$msg" | jq -c '.params // {}' 2>/dev/null) || request='{}'

    if [[ -n "$handler" ]] && declare -f "$handler" > /dev/null 2>&1 && \
        echo "$request" | jq -e '(.requestId | type) == "string" and (.program | type) == "string"
            and (.prompt | type) == "string"
            and (.inputKind == "secret" or .inputKind == "text" or .inputKind == "confirm")' \
            > /dev/null 2>&1; then
        local answer=""
        answer=$("$handler" "$request" 2>/dev/null) || answer=""
        if [[ -n "$answer" ]] && \
            echo "$answer" | jq -e '.action == "accept" and (.value | type) == "string"' > /dev/null 2>&1; then
            result=$(echo "$answer" | jq -c '{"action":"accept","value":.value}') || result='{"action":"cancel"}'
        fi
    fi

    _copilot_send_rpc_result "$req_id" "$result"
}

# Answer memoryStore.store by calling COPILOT_MEMORY_STORE_HANDLER; replies with a null result.
_copilot_session_handle_memory_store() {
    local msg="$1"
    local req_id="$2"
    local handler="${COPILOT_MEMORY_STORE_HANDLER:-}"

    if [[ -z "$handler" ]] || ! declare -f "$handler" > /dev/null 2>&1; then
        _copilot_send_rpc_error "$req_id" -32603 "No memory store is registered"
        return 0
    fi

    local memory
    memory=$(echo "$msg" | jq -c '.params | {"sessionId": .sessionId, "subject": .subject,
        "fact": .fact, "citations": .citations, "reason": .reason}' 2>/dev/null) || memory='{}'
    if ! "$handler" "$memory" >&2; then
        echo "WARN: Memory store callback failed" >&2
        _copilot_send_rpc_error "$req_id" -32603 "Memory store callback failed"
        return 0
    fi

    _copilot_send_rpc_result "$req_id" 'null'
}

# Answer userInput.request (the ask_user tool) by calling COPILOT_USER_INPUT_HANDLER with the
# request params ({"sessionId","question","choices"?,"allowFreeform"?,"requestId"?,
# "imageAttachmentConstraints"?,"_meta"?}). A JSON object output is sent as the
# UserInputResponse: answer, wasFreeform, and attachments (normalized to
# {"type":"image","data","mimeType","description"?,"displayName"?}, sent only when non-empty).
# Any other output is sent as a freeform answer. The response is piped to jq rather than
# passed as an argument, so base64 image attachments are not limited by the argument size.
_copilot_session_handle_user_input() {
    local msg="$1"
    local req_id="$2"
    local handler="${COPILOT_USER_INPUT_HANDLER:-}"

    if [[ -z "$handler" ]] || ! declare -f "$handler" > /dev/null 2>&1; then
        _copilot_send_rpc_error "$req_id" -32603 "No user input handler is registered"
        return 0
    fi

    local request
    request=$(echo "$msg" | jq -c '.params // {}' 2>/dev/null) || request='{}'

    local output=""
    if ! output=$("$handler" "$request"); then
        _copilot_send_rpc_error "$req_id" -32603 "User input handler failed"
        return 0
    fi

    local result=""
    result=$(printf '%s' "$output" | jq -c 'select(type == "object")
        | {"answer": ((.answer // "") | tostring), "wasFreeform": (.wasFreeform == true)}
          + ([(.attachments // [])[]? | select(type == "object")
              | {"type": "image", "data": .data, "mimeType": .mimeType}
                + (if .description == null then {} else {"description": .description} end)
                + (if .displayName == null then {} else {"displayName": .displayName} end)]
             | if length > 0 then {"attachments": .} else {} end)' 2>/dev/null) || result=""
    if [[ -z "$result" ]]; then
        result=$(jq -c -n --arg answer "$output" '{"answer":$answer,"wasFreeform":true}') || return 1
    fi

    local response
    response=$(printf '%s' "$result" | jq -c --argjson id "$req_id" '{"jsonrpc":"2.0","id":$id,"result":.}') || return 1
    copilot_jsonrpc_send_message "$response"
}

# Answer network.resolveProxy / network.authenticateNegotiate / network.authenticateBasic by
# calling the matching COPILOT_NETWORK_* function. Tokens and passwords are never logged.
_copilot_handle_network_request() {
    local method="$1"
    local msg="$2"
    local req_id="$3"
    local handler request

    case "$method" in
        "network.resolveProxy")
            handler="${COPILOT_NETWORK_RESOLVE_PROXY:-}"
            request=$(echo "$msg" | jq -c '{"url": .params.url}' 2>/dev/null) || request='{}'
            ;;
        "network.authenticateNegotiate")
            handler="${COPILOT_NETWORK_AUTHENTICATE_NEGOTIATE:-}"
            request=$(echo "$msg" | jq -c '{"spn": .params.spn}' 2>/dev/null) || request='{}'
            ;;
        *)
            handler="${COPILOT_NETWORK_AUTHENTICATE_BASIC:-}"
            request=$(echo "$msg" | jq -c '{"proxy": .params.proxy, "realm": .params.realm,
                "previousRejected": (.params.previousRejected == true)}' 2>/dev/null) || request='{}'
            ;;
    esac

    if [[ -z "$handler" ]] || ! declare -f "$handler" > /dev/null 2>&1; then
        _copilot_send_rpc_error "$req_id" -32603 "No callback is registered for $method"
        return 0
    fi

    local output=""
    if ! output=$("$handler" "$request"); then
        _copilot_send_rpc_error "$req_id" -32603 "The $method callback failed"
        return 0
    fi

    local result
    case "$method" in
        "network.resolveProxy")
            result=$(jq -c -n --arg v "$output" 'if $v == "" then {} else {"proxy": $v} end')
            ;;
        "network.authenticateNegotiate")
            result=$(jq -c -n --arg v "$output" 'if $v == "" then {} else {"token": $v} end')
            ;;
        *)
            # Send only the credential fields, never other members of the handler output.
            result=$(echo "${output:-null}" | jq -c 'if type == "object"
                then {"username": .username, "password": .password} | with_entries(select(.value != null))
                else {} end' 2>/dev/null) || result='{}'
            ;;
    esac

    _copilot_send_rpc_result "$req_id" "$result"
}

# --- Custom tool calls (external_tool.requested events) ---

# Registered handler function of a tool (see copilot_register_tool), or failure when the tool
# is not registered here.
# Arguments:
#   $1 - Tool name
_copilot_tool_handler_for() {
    local tool_name="$1"
    local handler="" line
    while IFS= read -r line; do
        if [[ -n "$line" ]] && [[ "${line%%|*}" == "$tool_name" ]]; then
            handler="${line#*|}"
        fi
    done <<< "${COPILOT_TOOL_HANDLER_REGISTRY:-}"
    if [[ -z "$handler" ]]; then
        return 1
    fi
    printf '%s\n' "$handler"
}

# The _COPILOT_TOOL_JOBS line of a running tool call, or failure when none.
# Arguments:
#   $1 - Request ID
_copilot_tool_job_line() {
    local request_id="$1"
    local line
    while IFS= read -r line; do
        if [[ -n "$line" ]] && [[ "${line%%|*}" == "$request_id" ]]; then
            printf '%s\n' "$line"
            return 0
        fi
    done <<< "$_COPILOT_TOOL_JOBS"
    return 1
}

# Stop tracking a running tool call.
# Arguments:
#   $1 - Request ID
_copilot_tool_job_remove() {
    local request_id="$1"
    local line updated=""
    while IFS= read -r line; do
        if [[ -n "$line" ]] && [[ "${line%%|*}" != "$request_id" ]]; then
            updated+="${line}"$'\n'
        fi
    done <<< "$_COPILOT_TOOL_JOBS"
    _COPILOT_TOOL_JOBS="$updated"
}

# Answer an external_tool.requested event for a registered tool: the handler runs as a
# background job whose output is collected by _copilot_tool_jobs_poll, which then answers with
# session.tools.handlePendingToolCall. Events for tools without a handler here (another
# connection may own them), with "hasHandler": false, or for a request already running are
# ignored.
#
# Arguments:
#   $1 - The raw session.event notification
#   $2 - Fallback session ID
_copilot_session_handle_external_tool() {
    local msg="$1"
    local session_id="$2"
    local fields tool_name="" request_id="" has_handler="" event_session_id="" tool_call_id=""
    fields=$(printf '%s' "$msg" | jq -r '.params.event.data as $d | ($d.toolName // ""),
        ($d.requestId // ""), (if $d.hasHandler == false then "false" else "" end),
        (.params.sessionId // ""), ($d.toolCallId // "")' 2>/dev/null) || return 0
    { IFS= read -r tool_name; IFS= read -r request_id; IFS= read -r has_handler
      IFS= read -r event_session_id; IFS= read -r tool_call_id; } <<< "$fields" || true
    if [[ -n "$event_session_id" ]]; then
        session_id="$event_session_id"
    fi
    if [[ -z "$tool_name" ]] || [[ -z "$request_id" ]] || [[ "$has_handler" == "false" ]]; then
        return 0
    fi

    local handler
    handler=$(_copilot_tool_handler_for "$tool_name") || return 0
    if ! declare -f "$handler" > /dev/null 2>&1; then
        return 0
    fi
    if _copilot_tool_job_line "$request_id" > /dev/null; then
        return 0
    fi

    local arguments invocation
    arguments=$(printf '%s' "$msg" | jq -c '.params.event.data.arguments // {}' 2>/dev/null) || arguments='{}'
    invocation=$(jq -c -n --arg sid "$session_id" --arg tcid "$tool_call_id" --arg tool "$tool_name" \
        --arg rid "$request_id" --argjson args "$arguments" \
        '{"sessionId":$sid,"toolCallId":$tcid,"toolName":$tool,"requestId":$rid,"arguments":$args}') || return 0

    if (( BASH_VERSINFO[0] == 4 && BASH_VERSINFO[1] < 1 )); then
        # bash 4.0 has no {fd} redirections: run the handler in the foreground
        local output="" status=0
        output=$(COPILOT_TOOL_INVOCATION="$invocation" "$handler" "$arguments" "$invocation") || status=$?
        _copilot_tool_answer "$session_id" "$request_id" "$tool_name" "$status" \
            "$(printf '%s' "$output" | jq -Rs -c .)"
        return 0
    fi

    local fd pid=""
    exec {fd}< <(_copilot_tool_job "$handler" "$arguments" "$invocation")
    IFS= read -r pid <&"$fd" || pid=""
    _COPILOT_TOOL_JOBS+="${request_id}|${fd}|${pid}|${session_id}|${tool_name}"$'\n'
    return 0
}

# Body of a tool call's background job; its stdout is the job's channel to the SDK. The first
# line is the job's PID, then "P <json string>" for each progress report and finally
# "R <exit status> <json string of the handler's output>".
# Arguments:
#   $1 - Handler function name
#   $2 - Arguments JSON
#   $3 - Invocation JSON
_copilot_tool_job() {
    local handler="$1"
    local arguments="$2"
    local invocation="$3"
    printf '%s\n' "$BASHPID"
    # The job never talks to the CLI directly: only this process writes the channel's results.
    if [[ -n "${COPILOT_JSONRPC_FD_IN:-}" ]]; then
        eval "exec ${COPILOT_JSONRPC_FD_IN}>&-" 2>/dev/null || true
    fi
    if [[ -n "${COPILOT_JSONRPC_FD_OUT:-}" ]]; then
        eval "exec ${COPILOT_JSONRPC_FD_OUT}<&-" 2>/dev/null || true
    fi
    COPILOT_JSONRPC_FD_IN=""
    COPILOT_JSONRPC_FD_OUT=""
    exec {_COPILOT_TOOL_CHANNEL_FD}>&1
    COPILOT_TOOL_INVOCATION="$invocation"
    local output="" status=0
    output=$("$handler" "$arguments" "$invocation") || status=$?
    local encoded
    encoded=$(printf '%s' "$output" | jq -Rs -c . 2>/dev/null) || encoded='""'
    printf 'R %d %s\n' "$status" "$encoded" >&"$_COPILOT_TOOL_CHANNEL_FD"
}

# Collect the output of running tool calls: forward their progress reports and answer the
# calls whose handler finished.
_copilot_tool_jobs_poll() {
    if [[ -z "$_COPILOT_TOOL_JOBS" ]]; then
        return 0
    fi
    local request_id fd pid session_id tool_name line status
    while IFS='|' read -r request_id fd pid session_id tool_name; do
        if [[ -z "$request_id" ]]; then
            continue
        fi
        while read -r -t 0 -u "$fd" 2>/dev/null; do
            line=""
            if ! IFS= read -r -u "$fd" line; then
                # The job ended without a result (it was killed or crashed)
                _copilot_tool_job_finish "$request_id" "$fd" "$session_id" "$tool_name" 1 '""'
                break
            fi
            case "$line" in
                "P "*)
                    _copilot_tool_send_progress "$session_id" "$request_id" "${line#P }"
                    ;;
                "R "*)
                    line="${line#R }"
                    status="${line%% *}"
                    _copilot_tool_job_finish "$request_id" "$fd" "$session_id" "$tool_name" \
                        "$status" "${line#* }"
                    break
                    ;;
            esac
        done
    done <<< "$_COPILOT_TOOL_JOBS"
    return 0
}

# A tool call's handler finished: claim the request (so an external_tool.completed that
# arrives before the answer's response is ignored), close the job's channel, and answer.
# Arguments:
#   $1 - Request ID   $2 - Channel fd   $3 - Session ID   $4 - Tool name
#   $5 - Handler exit status   $6 - JSON string of the handler's output
_copilot_tool_job_finish() {
    local request_id="$1"
    local fd="$2"
    _copilot_tool_job_remove "$request_id"
    exec {fd}<&- 2>/dev/null || true
    _copilot_tool_answer "$3" "$request_id" "$4" "$5" "$6"
}

# Send session.tools.handlePendingToolCall without waiting: the handler's output as the result,
# or an error when it failed. A {"success": false} reply (another connection answered first,
# or the request is gone) is not an error.
# Arguments:
#   $1 - Session ID   $2 - Request ID   $3 - Tool name   $4 - Handler exit status
#   $5 - JSON string of the handler's output
_copilot_tool_answer() {
    local session_id="$1"
    local request_id="$2"
    local tool_name="$3"
    local status="$4"
    local encoded="${5:-\"\"}"
    local params
    if [[ "$status" == "0" ]]; then
        params=$(jq -c -n --arg sid "$session_id" --arg rid "$request_id" --argjson out "$encoded" \
            '{"sessionId":$sid,"requestId":$rid,"result":($out | tostring)}') || return 0
    else
        params=$(jq -c -n --arg sid "$session_id" --arg rid "$request_id" --arg tool "$tool_name" \
            '{"sessionId":$sid,"requestId":$rid,"error":("Tool " + $tool + " failed")}') || return 0
    fi
    _copilot_jsonrpc_send_request_nowait "session.tools.handlePendingToolCall" "$params" || true
}

# Forward a progress report of a running tool call (session.tools.reportProgress, without
# waiting; failures are ignored).
# Arguments:
#   $1 - Session ID   $2 - Request ID   $3 - JSON string of the message
_copilot_tool_send_progress() {
    local params
    params=$(jq -c -n --arg sid "$1" --arg rid "$2" --argjson message "$3" \
        '{"sessionId":$sid,"requestId":$rid,"message":($message | tostring)}' 2>/dev/null) || return 0
    _copilot_jsonrpc_send_request_nowait "session.tools.reportProgress" "$params" || true
}

# Stop a running tool call that completed elsewhere (external_tool.completed) or whose session
# ended: its job is stopped (best-effort) and the call is not answered. Calls already answered
# are not tracked, so this does nothing for them.
# Arguments:
#   $1 - Request ID
_copilot_tool_job_cancel() {
    local request_id="$1"
    local line rid fd pid rest
    line=$(_copilot_tool_job_line "$request_id") || return 0
    IFS='|' read -r rid fd pid rest <<< "$line"
    _copilot_tool_job_remove "$request_id"
    if [[ -n "$pid" ]]; then
        if command -v pkill > /dev/null 2>&1; then
            pkill -P "$pid" 2>/dev/null || true
        fi
        kill "$pid" 2>/dev/null || true
    fi
    exec {fd}<&- 2>/dev/null || true
    return 0
}

# Stop every running tool call (of one session, or all when no session is given).
# Arguments:
#   $1 - Optional session ID
_copilot_tool_jobs_cancel_all() {
    local session_id="${1:-}"
    local request_id fd pid job_session rest
    while IFS='|' read -r request_id fd pid job_session rest; do
        if [[ -n "$request_id" ]] && { [[ -z "$session_id" ]] || [[ "$job_session" == "$session_id" ]]; }; then
            _copilot_tool_job_cancel "$request_id"
        fi
    done <<< "$_COPILOT_TOOL_JOBS"
    return 0
}

# Permission decision JSON for a COPILOT_PERMISSION_HANDLER result, using the protocol 4 kinds
# approve-once, approve-for-session, approve-for-location, reject, and user-not-available:
# "approve" / "allow" / "true" (and the legacy "approved") approve once; the other protocol 4
# kinds are sent as given; "deny" / "reject" / "false" and every legacy denial
# ("denied-interactively-by-user", "denied-by-rules",
# "denied-no-approval-rule-and-could-not-request-from-user", ...) reject; "user-not-available"
# (or empty output) reports that no user is available; and a JSON object with "kind" (for
# example {"kind":"reject","feedback":"..."}) is sent with its kind mapped the same way.
# "no-result" outputs nothing (no reply: the request stays pending for another client).
# Arguments:
#   $1 - Handler result
copilot_permission_decision_json() {
    local decision="${1:-}"
    local kind="" object='{}'
    if [[ "$decision" == "{"* ]]; then
        object=$(printf '%s' "$decision" | jq -c 'if type == "object" then . else {} end' 2>/dev/null) || object='{}'
        decision=$(printf '%s' "$object" | jq -r '.kind // ""' 2>/dev/null) || decision=""
    fi
    case "$decision" in
        "no-result") return 0 ;;
        "approve"|"approved"|"allow"|"approve-once"|"true"|"yes") kind="approve-once" ;;
        "approve-for-session"|"approve-for-location"|"approve-permanently"|"approve-read-only-for-session")
            kind="$decision"
            ;;
        ""|"user-not-available") kind="user-not-available" ;;
        *) kind="reject" ;;
    esac
    printf '%s' "$object" | jq -c --arg k "$kind" '. + {"kind":$k}'
}

# Permission handlers for COPILOT_PERMISSION_HANDLER.
copilot_approve_all() {
    echo "approve"
}

copilot_deny_all() {
    echo "deny"
}

# Answer a permission.requested event with COPILOT_PERMISSION_HANDLER and send
# session.permissions.handlePendingPermissionRequest without waiting for its response (a late
# answer gets {"success": false}, which is not an error). The handler is called as
#   my_permission_handler <permission_request_json> <invocation_json>
# where invocation_json is {"sessionId","requestId","promptRequest"?,"agentMode"?,
# "permissionMode"?}. A failing handler reports that no user is available. Requests already
# resolved by a permission hook are not answered.
#
# Arguments:
#   $1 - The raw session.event notification
#   $2 - Fallback session ID
_copilot_session_handle_permission_requested() {
    local msg="$1"
    local session_id="$2"
    local handler="${COPILOT_PERMISSION_HANDLER:-}"
    if [[ -z "$handler" ]] || ! declare -f "$handler" > /dev/null 2>&1; then
        return 0
    fi
    local fields request_id="" resolved_by_hook="" event_session_id=""
    fields=$(printf '%s' "$msg" | jq -r '(.params.event.data.requestId // ""),
        (if .params.event.data.resolvedByHook == true then "true" else "" end),
        (.params.sessionId // "")' 2>/dev/null) || return 0
    { IFS= read -r request_id; IFS= read -r resolved_by_hook; IFS= read -r event_session_id; } \
        <<< "$fields" || true
    if [[ -n "$event_session_id" ]]; then
        session_id="$event_session_id"
    fi
    if [[ -z "$request_id" ]] || [[ "$resolved_by_hook" == "true" ]]; then
        return 0
    fi

    local request invocation decision result
    request=$(printf '%s' "$msg" | jq -c '.params.event.data.permissionRequest // {}' 2>/dev/null) || request='{}'
    invocation=$(printf '%s' "$msg" | jq -c --arg sid "$session_id" '.params.event.data as $d
        | {"sessionId":$sid,"requestId":$d.requestId}
          + ($d | with_entries(select(.key == "promptRequest" or .key == "agentMode"
              or .key == "permissionMode") | select(.value != null)))' 2>/dev/null) || invocation='{}'
    if decision=$("$handler" "$request" "$invocation"); then
        result=$(copilot_permission_decision_json "$decision") || result='{"kind":"user-not-available"}'
    else
        result='{"kind":"user-not-available"}'
    fi
    if [[ -z "$result" ]]; then
        return 0
    fi

    local params
    params=$(jq -c -n --arg sid "$session_id" --arg rid "$request_id" --argjson res "$result" \
        '{"sessionId":$sid,"requestId":$rid,"result":$res}') || return 0
    _copilot_jsonrpc_send_request_nowait "session.permissions.handlePendingPermissionRequest" "$params" || true
}

# --- Elicitation, commands, and MCP OAuth (session events) ---

# Answer an elicitation.requested event with COPILOT_ELICITATION_HANDLER via
# session.ui.handlePendingElicitation (see "Elicitation Support"). No handler: the event is
# ignored. A failing handler, or a result without a valid action, cancels the request.
#
# Arguments:
#   $1 - The raw session.event notification
#   $2 - Fallback session ID
_copilot_session_handle_elicitation() {
    local msg="$1"
    local session_id="$2"
    local handler="${COPILOT_ELICITATION_HANDLER:-}"
    if [[ -z "$handler" ]] || ! declare -f "$handler" > /dev/null 2>&1; then
        return 0
    fi
    local event_session_id request_id context output="" result=""
    event_session_id=$(printf '%s' "$msg" | jq -r '.params.sessionId // empty' 2>/dev/null) || event_session_id=""
    if [[ -n "$event_session_id" ]]; then
        session_id="$event_session_id"
    fi
    request_id=$(printf '%s' "$msg" | jq -r '.params.event.data.requestId // empty' 2>/dev/null) || request_id=""
    if [[ -z "$request_id" ]]; then
        return 0
    fi
    context=$(printf '%s' "$msg" | jq -c --arg sid "$session_id" '.params.event.data
        | {"sessionId":$sid} + with_entries(select(.value != null))' 2>/dev/null) || context='{}'
    if output=$("$handler" "$context" 2>/dev/null); then
        result=$(printf '%s' "$output" | jq -c 'select(type == "object"
            and (.action == "accept" or .action == "decline" or .action == "cancel"))
            | {"action":.action}
              + (if .content == null then {} else {"content":.content} end)
              + (if ._meta == null then {} else {"_meta":._meta} end)' 2>/dev/null) || result=""
    fi
    if [[ -z "$result" ]]; then
        result='{"action":"cancel"}'
    fi
    local params
    params=$(jq -c -n --arg sid "$session_id" --arg rid "$request_id" --argjson res "$result" \
        '{"sessionId":$sid,"requestId":$rid,"result":$res}') || return 0
    _copilot_jsonrpc_send_request_nowait "session.ui.handlePendingElicitation" "$params" || true
}

# Answer a command.execute event via session.commands.handlePendingCommand (see "Command
# Handler Support").
#
# Arguments:
#   $1 - The raw session.event notification
#   $2 - Fallback session ID
_copilot_session_handle_command() {
    local msg="$1"
    local session_id="$2"
    local fields request_id="" command_name="" event_session_id=""
    fields=$(printf '%s' "$msg" | jq -r '(.params.event.data.requestId // ""),
        (.params.event.data.commandName // ""), (.params.sessionId // "")' 2>/dev/null) || return 0
    { IFS= read -r request_id; IFS= read -r command_name; IFS= read -r event_session_id; } \
        <<< "$fields" || true
    if [[ -n "$event_session_id" ]]; then
        session_id="$event_session_id"
    fi
    if [[ -z "$request_id" ]]; then
        return 0
    fi

    local handler=""
    if [[ -n "${COPILOT_COMMANDS:-}" ]]; then
        handler=$(printf '%s' "$COPILOT_COMMANDS" | jq -r --arg name "$command_name" \
            'first(.[]? | select(type == "object" and .name == $name) | .handler // empty)' 2>/dev/null) || handler=""
    fi
    if [[ -z "$handler" ]]; then
        handler="${COPILOT_COMMAND_HANDLER:-}"
    fi

    local params
    if [[ -z "$handler" ]] || ! declare -f "$handler" > /dev/null 2>&1; then
        params=$(jq -c -n --arg sid "$session_id" --arg rid "$request_id" --arg name "$command_name" \
            '{"sessionId":$sid,"requestId":$rid,"error":("Unknown command: " + $name)}') || return 0
    else
        local context output=""
        context=$(printf '%s' "$msg" | jq -c --arg sid "$session_id" '.params.event.data
            | {"sessionId":$sid,"command":(.command // ""),"commandName":(.commandName // ""),
               "args":(.args // "")}' 2>/dev/null) || context='{}'
        if output=$("$handler" "$context"); then
            params=$(jq -c -n --arg sid "$session_id" --arg rid "$request_id" \
                '{"sessionId":$sid,"requestId":$rid}') || return 0
        else
            params=$(jq -c -n --arg sid "$session_id" --arg rid "$request_id" --arg name "$command_name" \
                --arg out "$output" '{"sessionId":$sid,"requestId":$rid,
                "error":(if ($out | length) > 0 then $out else ("Command /" + $name + " failed") end)}') || return 0
        fi
    fi
    _copilot_jsonrpc_send_request_nowait "session.commands.handlePendingCommand" "$params" || true
}

# Answer an mcp.oauth_required event with COPILOT_ON_MCP_AUTH_REQUEST via
# session.mcp.oauth.handlePendingRequest. The handler gets the event data plus "sessionId" and
# echoes a token ({"accessToken":"...","tokenType"?,"expiresIn"?} or a bare token string),
# {"kind":"runtimeRefresh"} (honored only when the request sets runtimeRefreshSupported), or
# anything else to cancel. A failing handler cancels.
#
# Arguments:
#   $1 - The raw session.event notification
#   $2 - Fallback session ID
_copilot_session_handle_mcp_oauth() {
    local msg="$1"
    local session_id="$2"
    local handler="${COPILOT_ON_MCP_AUTH_REQUEST:-}"
    if [[ -z "$handler" ]] || ! declare -f "$handler" > /dev/null 2>&1; then
        return 0
    fi
    local event_session_id request_id request output="" result=""
    event_session_id=$(printf '%s' "$msg" | jq -r '.params.sessionId // empty' 2>/dev/null) || event_session_id=""
    if [[ -n "$event_session_id" ]]; then
        session_id="$event_session_id"
    fi
    request_id=$(printf '%s' "$msg" | jq -r '.params.event.data.requestId // empty' 2>/dev/null) || request_id=""
    if [[ -z "$request_id" ]]; then
        return 0
    fi
    request=$(printf '%s' "$msg" | jq -c --arg sid "$session_id" '.params.event.data + {"sessionId":$sid}' 2>/dev/null) || request='{}'
    if output=$("$handler" "$request" 2>/dev/null); then
        result=$(printf '%s' "$output" | jq -c --argjson request "$request" '
            if type == "object" then
                ((.accessToken // .access_token) // "") as $token
                | if .kind == "cancelled" then {"kind":"cancelled"}
                  elif ($token | type) == "string" and ($token | length) > 0 then
                      {"kind":"token","accessToken":$token}
                      + (if (.tokenType // .token_type) == null then {}
                         else {"tokenType":(.tokenType // .token_type)} end)
                      + (if (.expiresIn // .expires_in) == null then {}
                         else {"expiresIn":(.expiresIn // .expires_in)} end)
                  elif .kind == "runtimeRefresh" and $request.runtimeRefreshSupported == true then
                      {"kind":"runtimeRefresh"}
                  else {"kind":"cancelled"} end
            else {"kind":"cancelled"} end' 2>/dev/null) || result=""
        if [[ -z "$result" ]] && [[ -n "$output" ]] && [[ "$output" != *[[:space:]]* ]]; then
            result=$(jq -c -n --arg token "$output" '{"kind":"token","accessToken":$token}') || result=""
        fi
    fi
    if [[ -z "$result" ]]; then
        result='{"kind":"cancelled"}'
    fi
    local params
    params=$(jq -c -n --arg sid "$session_id" --arg rid "$request_id" --argjson res "$result" \
        '{"sessionId":$sid,"requestId":$rid,"result":$res}') || return 0
    _copilot_jsonrpc_send_request_nowait "session.mcp.oauth.handlePendingRequest" "$params" || true
}

# --- Exit plan mode and host policy pre-check (server -> client requests) ---

# Answer exitPlanMode.request with COPILOT_EXIT_PLAN_MODE_HANDLER (called with the request
# params {"sessionId","summary","planContent"?,"actions","recommendedAction","requestId"?} and
# echoing {"approved":true|false,"selectedAction"?,"feedback"?}). Without a handler the plan is
# approved; a failing handler fails the request.
_copilot_session_handle_exit_plan_mode() {
    local msg="$1"
    local req_id="$2"
    local handler="${COPILOT_EXIT_PLAN_MODE_HANDLER:-}"
    if [[ -z "$handler" ]] || ! declare -f "$handler" > /dev/null 2>&1; then
        _copilot_send_rpc_result "$req_id" '{"approved":true}'
        return 0
    fi
    local request output="" result=""
    request=$(printf '%s' "$msg" | jq -c '.params // {}' 2>/dev/null) || request='{}'
    if ! output=$("$handler" "$request"); then
        _copilot_send_rpc_error "$req_id" -32603 "Exit plan mode handler failed"
        return 0
    fi
    result=$(printf '%s' "$output" | jq -c 'select(type == "object")
        | {"approved": (.approved != false)}
          + (if .selectedAction == null then {} else {"selectedAction":.selectedAction} end)
          + (if .feedback == null then {} else {"feedback":.feedback} end)' 2>/dev/null) || result=""
    if [[ -z "$result" ]]; then
        result='{"approved":true}'
    fi
    _copilot_send_rpc_result "$req_id" "$result"
}

# Register the host policy pre-check of a session (see COPILOT_HOST_POLICY_PRE_CHECK_HANDLER).
# Arguments:
#   $1 - Session ID   $2 - Handler function name   $3 - Policy revision
_copilot_host_policy_register() {
    _copilot_host_policy_unregister "$1"
    _COPILOT_HOST_POLICY_SESSIONS+="${1}|${2}|${3}"$'\n'
}

# Forget the host policy pre-check of a session.
# Arguments:
#   $1 - Session ID
_copilot_host_policy_unregister() {
    local session_id="$1"
    local line updated=""
    while IFS= read -r line; do
        if [[ -n "$line" ]] && [[ "${line%%|*}" != "$session_id" ]]; then
            updated+="${line}"$'\n'
        fi
    done <<< "$_COPILOT_HOST_POLICY_SESSIONS"
    _COPILOT_HOST_POLICY_SESSIONS="$updated"
}

# Answer hostPolicy.preCheck with the requesting session's pre-check callback. Without one the
# request fails with JSON-RPC error -32600 "Host policy pre-check owner is unavailable".
_copilot_session_handle_host_policy_pre_check() {
    local msg="$1"
    local req_id="$2"
    local session_id line handler="" revision=""
    session_id=$(printf '%s' "$msg" | jq -r '.params.sessionId // empty' 2>/dev/null) || session_id=""
    while IFS= read -r line; do
        if [[ -n "$line" ]] && [[ -n "$session_id" ]] && [[ "${line%%|*}" == "$session_id" ]]; then
            line="${line#*|}"
            handler="${line%%|*}"
            revision="${line#*|}"
        fi
    done <<< "$_COPILOT_HOST_POLICY_SESSIONS"
    if [[ -z "$handler" ]] || ! declare -f "$handler" > /dev/null 2>&1; then
        _copilot_send_rpc_error "$req_id" -32600 "Host policy pre-check owner is unavailable"
        return 0
    fi

    local request output="" result=""
    request=$(printf '%s' "$msg" | jq -c '.params // {}' 2>/dev/null) || request='{}'
    if ! output=$("$handler" "$request"); then
        _copilot_send_rpc_error "$req_id" -32603 "Host policy pre-check callback failed"
        return 0
    fi
    result=$(printf '%s' "$output" | jq -c --argjson revision "$revision" '
        if type == "object" then
            select((.decision == "approve" or .decision == "defer")
                and (.policyRevision | type) == "number" and .policyRevision == (.policyRevision | floor))
            | {"decision":.decision,"policyRevision":.policyRevision}
        elif type == "string" and (. == "approve" or . == "defer") then
            {"decision":.,"policyRevision":$revision}
        else empty end' 2>/dev/null) || result=""
    if [[ -z "$result" ]]; then
        case "$output" in
            approve|defer) result=$(jq -c -n --arg d "$output" --argjson revision "$revision" \
                '{"decision":$d,"policyRevision":$revision}') || result="" ;;
        esac
    fi
    if [[ -z "$result" ]]; then
        _copilot_send_rpc_error "$req_id" -32603 \
            "A host policy pre-check must return a decision (approve or defer) and an integer policyRevision"
        return 0
    fi
    _copilot_send_rpc_result "$req_id" "$result"
}

# Get the permission capabilities of a session (session.permissions.getCapabilities).
#
# Arguments:
#   $1 - Optional session ID (defaults to COPILOT_SESSION_ID)
#
# Sets:
#   COPILOT_PERMISSION_CAPABILITIES - The result JSON ({"assistedApproval","bypassPermissions",
#                                     "hostPolicyPreCheck"?})
#
# Returns 0 on success, 1 on failure.
copilot_session_get_permission_capabilities() {
    local session_id="${1:-$COPILOT_SESSION_ID}"
    COPILOT_PERMISSION_CAPABILITIES=""
    if [[ -z "$session_id" ]]; then
        echo "ERROR: No active session. Create or resume a session first." >&2
        return 1
    fi
    local params
    params=$(jq -c -n --arg sid "$session_id" '{"sessionId":$sid}')
    if ! copilot_jsonrpc_request "session.permissions.getCapabilities" "$params"; then
        echo "ERROR: Failed to get permission capabilities" >&2
        return 1
    fi
    COPILOT_PERMISSION_CAPABILITIES=$(copilot_jsonrpc_get_result) || COPILOT_PERMISSION_CAPABILITIES=""
    return 0
}

# Configure session permissions (session.permissions.configure, experimental).
#
# Arguments:
#   $1 - PermissionsConfigureParams JSON object (every member optional), for example
#        '{"hostPolicyPreCheck":{"enabled":true,"policyRevision":3}}',
#        approveAllToolPermissionRequests, approveAllReadPermissionRequests,
#        assistedApprovalInstructions, or hostPolicyPermissionHandler
#   $2 - Optional session ID (defaults to COPILOT_SESSION_ID)
#
# Sets:
#   COPILOT_JSONRPC_LAST_RESPONSE - The response ({"success": true|false} result)
#
# Returns 0 on success, 1 on failure.
copilot_session_configure_permissions() {
    local configure="${1:-}"
    local session_id="${2:-$COPILOT_SESSION_ID}"
    if [[ -z "$session_id" ]]; then
        echo "ERROR: No active session. Create or resume a session first." >&2
        return 1
    fi
    local params
    [[ -n "$configure" ]] || configure='{}'
    params=$(printf '%s' "$configure" | jq -c --arg sid "$session_id" \
        'if type == "object" then . + {"sessionId":$sid} else error("not an object") end' 2>/dev/null) || {
        echo "ERROR: The permissions configuration must be a JSON object" >&2
        return 1
    }
    if ! copilot_jsonrpc_request "session.permissions.configure" "$params"; then
        echo "ERROR: Failed to configure permissions" >&2
        return 1
    fi
    return 0
}

# Answer gitHubToken.getToken by calling the registered COPILOT_GITHUB_TOKEN_PROVIDER.
_copilot_session_handle_github_token_request() {
    local msg="$1"
    local req_id="$2"
    local reg_id host session_id reason
    reg_id=$(echo "$msg" | jq -r '.params.registrationId // empty' 2>/dev/null) || reg_id=""
    host=$(echo "$msg" | jq -r '.params.host // empty' 2>/dev/null) || host=""
    session_id=$(echo "$msg" | jq -r '.params.sessionId // empty' 2>/dev/null) || session_id=""
    reason=$(echo "$msg" | jq -r '.params.reason // empty' 2>/dev/null) || reason=""

    local response
    if ! _copilot_github_token_provider_lookup "$reg_id" || \
        ! declare -f "$_COPILOT_GITHUB_TOKEN_PROVIDER_FN" > /dev/null 2>&1; then
        response=$(jq -c -n --argjson id "$req_id" \
            --arg msg "No GitHub token provider registered for registration ID \"$reg_id\"" \
            '{"jsonrpc":"2.0","id":$id,"error":{"code":-32603,"message":$msg}}')
        copilot_jsonrpc_send_message "$response"
        return 0
    fi

    if [[ -z "$session_id" ]]; then
        session_id="$_COPILOT_GITHUB_TOKEN_PROVIDER_SESSION"
    fi

    local args_json result=""
    args_json=$(jq -c -n --arg host "$host" --arg sid "$session_id" --arg reason "$reason" \
        '{"host":$host,"sessionId":(if $sid == "" then null else $sid end),"reason":$reason}')

    if ! result=$("$_COPILOT_GITHUB_TOKEN_PROVIDER_FN" "$args_json") || \
        ! echo "$result" | jq -e 'type == "object"' > /dev/null 2>&1; then
        response=$(jq -c -n --argjson id "$req_id" \
            '{"jsonrpc":"2.0","id":$id,"error":{"code":-32603,"message":"GitHub token provider failed or returned invalid JSON"}}')
        copilot_jsonrpc_send_message "$response"
        return 0
    fi

    response=$(jq -c -n --argjson id "$req_id" --argjson res "$result" \
        '{"jsonrpc":"2.0","id":$id,"result":$res}')
    copilot_jsonrpc_send_message "$response"
    return 0
}

# Answer hooks.invoke by dispatching to the configured hook function (if any).
# Unconfigured hook types are answered with a null output (default behavior).
_copilot_session_handle_hooks_invoke() {
    local msg="$1"
    local req_id="$2"
    local hook_type input handler="" output="null"
    hook_type=$(echo "$msg" | jq -r '.params.hookType // empty' 2>/dev/null) || hook_type=""
    input=$(echo "$msg" | jq -c '.params.input // {}' 2>/dev/null) || input="{}"

    case "$hook_type" in
        "subagentStart")  handler="${COPILOT_ON_SUBAGENT_START:-}" ;;
        "subagentStop")   handler="${COPILOT_ON_SUBAGENT_STOP:-}" ;;
        "postToolUse")    handler="${COPILOT_ON_POST_TOOL_USE:-}" ;;
        "preMcpToolCall") handler="${COPILOT_ON_PRE_MCP_TOOL_CALL:-}" ;;
    esac

    if [[ -n "$handler" ]] && declare -f "$handler" > /dev/null 2>&1; then
        local hook_result=""
        hook_result=$("$handler" "$input" 2>/dev/null) || hook_result=""
        if [[ -n "$hook_result" ]] && echo "$hook_result" | jq -e 'type == "object"' > /dev/null 2>&1; then
            output=$(echo "$hook_result" | jq -c .)
        fi
    fi

    local response
    response=$(jq -c -n --argjson id "$req_id" --argjson out "$output" \
        '{"jsonrpc":"2.0","id":$id,"result":{"output":$out}}')
    copilot_jsonrpc_send_message "$response"
    return 0
}
