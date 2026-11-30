#!/usr/bin/env bash
# Minimal JSON-RPC 2.0 client for stdio transport using coproc.
#
# This module provides functions for communicating with the Copilot CLI server
# via JSON-RPC 2.0 over stdio using Content-Length framed messages.
# Requires: bash 4+, jq

# --- State ---
# File descriptors for the coproc stdin/stdout
COPILOT_JSONRPC_FD_IN=""
COPILOT_JSONRPC_FD_OUT=""
# PID of the coproc process
COPILOT_JSONRPC_PID=""
# Request ID counter
COPILOT_JSONRPC_REQUEST_ID=0
# Last response (raw JSON)
COPILOT_JSONRPC_LAST_RESPONSE=""
# Last error (raw JSON or empty)
COPILOT_JSONRPC_LAST_ERROR=""
# session.event notifications read while copilot_jsonrpc_request waited for its response,
# oldest first (raw JSON messages). copilot_session_send_and_wait dispatches them, so a custom
# tool or permission request that arrives during a request is not lost.
COPILOT_JSONRPC_PENDING_EVENTS=()
# At most this many events are kept in COPILOT_JSONRPC_PENDING_EVENTS (the oldest are dropped).
COPILOT_JSONRPC_MAX_PENDING_EVENTS=2000
# First byte of the next message when _copilot_jsonrpc_wait_readable consumed it.
_COPILOT_JSONRPC_PEEKED=""
# Scratch results of _copilot_jsonrpc_byte_length / _copilot_jsonrpc_read_bytes.
_COPILOT_JSONRPC_BYTES=0
_COPILOT_JSONRPC_BODY=""

# CLI environment variables that share their name with an SDK option variable (client.sh resets
# the option variables when sourced): the values exported when the SDK was first sourced, as
# "NAME=value" entries. copilot_jsonrpc_start hands them to the CLI process while the option
# variable is empty, so sourcing the SDK never hides them from the CLI.
_COPILOT_JSONRPC_CLI_ENV_NAMES=(COPILOT_HOME COPILOT_GITHUB_TOKEN COPILOT_AUTO_TIER)
if [[ -z "${_COPILOT_JSONRPC_CLI_ENV_CAPTURED:-}" ]]; then
    _COPILOT_JSONRPC_CLI_ENV_CAPTURED=1
    _COPILOT_JSONRPC_CLI_ENV=()
    for _copilot_env_name in "${_COPILOT_JSONRPC_CLI_ENV_NAMES[@]}"; do
        if [[ "$(declare -p "$_copilot_env_name" 2>/dev/null)" =~ ^declare\ -[a-zA-Z]*x ]] \
            && [[ -n "${!_copilot_env_name:-}" ]]; then
            _COPILOT_JSONRPC_CLI_ENV+=("${_copilot_env_name}=${!_copilot_env_name}")
        fi
    done
    unset _copilot_env_name
fi

# --- Internal Helpers ---

# Generate the next request ID.
# Sets COPILOT_JSONRPC_REQUEST_ID to the new value.
_copilot_jsonrpc_next_id() {
    COPILOT_JSONRPC_REQUEST_ID=$(( COPILOT_JSONRPC_REQUEST_ID + 1 ))
}

# Run in the CLI process's shell only: an empty SDK option variable that shares its name with a
# CLI environment variable is not passed to the CLI, which gets the inherited value instead
# (see _COPILOT_JSONRPC_CLI_ENV), and a non-empty COPILOT_HOME is passed to the CLI.
_copilot_jsonrpc_restore_cli_env() {
    local name entry
    for name in "${_COPILOT_JSONRPC_CLI_ENV_NAMES[@]}"; do
        if [[ -z "${!name:-}" ]]; then
            unset "$name"
        fi
    done
    for entry in ${_COPILOT_JSONRPC_CLI_ENV[@]+"${_COPILOT_JSONRPC_CLI_ENV[@]}"}; do
        name="${entry%%=*}"
        if [[ -z "${!name:-}" ]]; then
            export "$entry"
        fi
    done
    if [[ -n "${COPILOT_HOME:-}" ]]; then
        export COPILOT_HOME
    fi
}

# --- Public Functions ---

# Start the CLI process as a coproc for bidirectional JSON-RPC communication.
#
# Arguments:
#   $1 - Path to the copilot CLI binary (default: "copilot")
#   $2..$n - Additional CLI arguments (optional)
#
# Sets:
#   COPILOT_JSONRPC_FD_IN  - File descriptor for writing to the CLI process stdin
#   COPILOT_JSONRPC_FD_OUT - File descriptor for reading from the CLI process stdout
#   COPILOT_JSONRPC_PID    - PID of the CLI process
#
# Returns 0 on success, 1 on failure.
copilot_jsonrpc_start() {
    local cli_path="${1:-copilot}"
    shift 2>/dev/null || true

    local cli_args=("--headless" "--no-auto-update" "--log-level" "info" "--stdio")
    if [[ $# -gt 0 ]]; then
        cli_args+=("$@")
    fi

    # Verify jq is available
    if ! command -v jq &>/dev/null; then
        echo "ERROR: jq is required but not found in PATH" >&2
        return 1
    fi

    # Verify the CLI exists (if not a bare command name). A .js entry point (for example
    # npm-loader.js) is run with node; any other path is executed directly.
    local launcher=()
    if [[ "$cli_path" == *.js ]]; then
        if [[ ! -f "$cli_path" ]]; then
            echo "ERROR: Copilot CLI entry point not found at: $cli_path" >&2
            return 1
        fi
        launcher=("node")
    elif [[ "$cli_path" == */* ]] && [[ ! -x "$cli_path" ]]; then
        echo "ERROR: Copilot CLI not found or not executable at: $cli_path" >&2
        return 1
    fi

    # Start the coproc (exec: its PID is the CLI's, so copilot_jsonrpc_stop stops the CLI)
    coproc COPILOT_COPROC {
        _copilot_jsonrpc_restore_cli_env
        exec ${launcher[@]+"${launcher[@]}"} "$cli_path" "${cli_args[@]}" 2>/dev/null
    }

    if [[ -z "${COPILOT_COPROC_PID:-}" ]]; then
        echo "ERROR: Failed to start copilot CLI process" >&2
        return 1
    fi

    COPILOT_JSONRPC_FD_IN="${COPILOT_COPROC[1]}"
    COPILOT_JSONRPC_FD_OUT="${COPILOT_COPROC[0]}"
    COPILOT_JSONRPC_PID="${COPILOT_COPROC_PID}"
    COPILOT_JSONRPC_REQUEST_ID=0

    return 0
}

# Stop the CLI process and clean up file descriptors.
#
# Returns 0 on success.
copilot_jsonrpc_stop() {
    # Close file descriptors
    if [[ -n "$COPILOT_JSONRPC_FD_IN" ]]; then
        eval "exec ${COPILOT_JSONRPC_FD_IN}>&-" 2>/dev/null || true
        COPILOT_JSONRPC_FD_IN=""
    fi

    # Terminate process
    if [[ -n "$COPILOT_JSONRPC_PID" ]]; then
        kill "$COPILOT_JSONRPC_PID" 2>/dev/null || true
        wait "$COPILOT_JSONRPC_PID" 2>/dev/null || true
        COPILOT_JSONRPC_PID=""
    fi

    COPILOT_JSONRPC_FD_OUT=""
    COPILOT_JSONRPC_REQUEST_ID=0
    COPILOT_JSONRPC_PENDING_EVENTS=()
    _COPILOT_JSONRPC_PEEKED=""

    return 0
}

# Send a Content-Length framed JSON-RPC message to the CLI process.
#
# Arguments:
#   $1 - The JSON message body (string)
#
# Returns 0 on success, 1 on failure.
copilot_jsonrpc_send_message() {
    local message="$1"

    if [[ -z "$COPILOT_JSONRPC_FD_IN" ]]; then
        echo "ERROR: JSON-RPC connection not started" >&2
        return 1
    fi

    # Content-Length counts bytes: measure the message in the C locale (in a UTF-8 locale
    # ${#message} counts characters, which breaks framing for non-ASCII text)
    local content_length
    _copilot_jsonrpc_byte_length "$message"
    content_length="$_COPILOT_JSONRPC_BYTES"

    # Write the framed message to the coproc stdin
    printf "Content-Length: %d\r\n\r\n%s" "$content_length" "$message" >&"${COPILOT_JSONRPC_FD_IN}"

    return 0
}

# Read a Content-Length framed JSON-RPC message from the CLI process.
#
# Sets:
#   COPILOT_JSONRPC_LAST_RESPONSE - The raw JSON message body
#
# Returns 0 on success, 1 on failure/EOF.
copilot_jsonrpc_read_message() {
    COPILOT_JSONRPC_LAST_RESPONSE=""

    if [[ -z "$COPILOT_JSONRPC_FD_OUT" ]]; then
        echo "ERROR: JSON-RPC connection not started" >&2
        return 1
    fi

    # Read the Content-Length header line (its first byte may already have been read by
    # _copilot_jsonrpc_wait_readable)
    local header_line=""
    if ! IFS= read -r header_line <&"${COPILOT_JSONRPC_FD_OUT}"; then
        echo "ERROR: Failed to read header (EOF or broken pipe)" >&2
        return 1
    fi
    header_line="${_COPILOT_JSONRPC_PEEKED}${header_line}"
    _COPILOT_JSONRPC_PEEKED=""

    # Strip trailing \r if present
    header_line="${header_line%$'\r'}"

    # Parse Content-Length
    if [[ ! "$header_line" =~ ^Content-Length:\ *([0-9]+)$ ]]; then
        echo "ERROR: Invalid header: $header_line" >&2
        return 1
    fi
    local content_length="${BASH_REMATCH[1]}"

    # Read the blank separator line
    local blank_line=""
    IFS= read -r blank_line <&"${COPILOT_JSONRPC_FD_OUT}" || true

    # Read exactly content_length bytes of the body (byte-at-a-time, so nothing past the body
    # is consumed; see _copilot_jsonrpc_read_bytes)
    local body=""
    if ! _copilot_jsonrpc_read_bytes "$content_length"; then
        echo "ERROR: Short read: expected $content_length bytes, got $_COPILOT_JSONRPC_BYTES" >&2
        return 1
    fi
    body="$_COPILOT_JSONRPC_BODY"
    _COPILOT_JSONRPC_BODY=""

    COPILOT_JSONRPC_LAST_RESPONSE="$body"
    return 0
}

# Number of bytes of a string, in _COPILOT_JSONRPC_BYTES (no subshell).
# Arguments:
#   $1 - The string
_copilot_jsonrpc_byte_length() {
    local LC_ALL=C
    _COPILOT_JSONRPC_BYTES=${#1}
}

# Read exactly N bytes from the CLI into _COPILOT_JSONRPC_BODY. In the C locale `read -N`
# counts bytes, and bash reads pipes one byte at a time, so the next message stays unread.
# Arguments:
#   $1 - Number of bytes
# Returns 0 on success, 1 on a short read (the count read is in _COPILOT_JSONRPC_BYTES).
_copilot_jsonrpc_read_bytes() {
    local LC_ALL=C
    local count="$1"
    _COPILOT_JSONRPC_BODY=""
    IFS= read -r -N "$count" _COPILOT_JSONRPC_BODY <&"${COPILOT_JSONRPC_FD_OUT}" || true
    _COPILOT_JSONRPC_BYTES=${#_COPILOT_JSONRPC_BODY}
    (( _COPILOT_JSONRPC_BYTES >= count ))
}

# Send a JSON-RPC 2.0 request and wait for the response.
#
# Arguments:
#   $1 - Method name (string)
#   $2 - Params JSON object (string, default: "{}")
#   $3 - Timeout in seconds (integer, default: 30)
#
# Sets:
#   COPILOT_JSONRPC_LAST_RESPONSE - The full JSON-RPC response
#   COPILOT_JSONRPC_LAST_ERROR    - The error object JSON (empty if no error)
#
# Returns 0 on success, 1 on error or timeout.
copilot_jsonrpc_request() {
    local method="$1"
    local params="${2:-\{\}}"
    local timeout="${3:-30}"

    COPILOT_JSONRPC_LAST_RESPONSE=""
    COPILOT_JSONRPC_LAST_ERROR=""

    _copilot_jsonrpc_next_id
    local request_id="$COPILOT_JSONRPC_REQUEST_ID"

    # Build JSON-RPC request using jq for safe JSON construction
    local request
    request=$(jq -c -n \
        --arg method "$method" \
        --arg id "$request_id" \
        --argjson params "$params" \
        '{"jsonrpc":"2.0","id":($id | tonumber),"method":$method,"params":$params}')

    # Send the request
    if ! copilot_jsonrpc_send_message "$request"; then
        COPILOT_JSONRPC_LAST_ERROR='{"code":-1,"message":"Failed to send request"}'
        return 1
    fi

    # Read responses, skipping notifications until we find our response
    local deadline=$(( SECONDS + timeout ))

    while true; do
        if (( SECONDS >= deadline )); then
            COPILOT_JSONRPC_LAST_ERROR='{"code":-1,"message":"Request timed out"}'
            return 1
        fi

        if ! copilot_jsonrpc_read_message; then
            COPILOT_JSONRPC_LAST_ERROR='{"code":-1,"message":"Failed to read response"}'
            return 1
        fi

        local response="$COPILOT_JSONRPC_LAST_RESPONSE"

        # Check if this response has our request ID (server -> client requests carry
        # their own "id" plus a "method", so they are never mistaken for our response)
        local response_id="" has_method="" fields
        fields=$(printf '%s' "$response" | jq -r '(.id // "" | tostring), (has("method") | tostring)' 2>/dev/null) || fields=""
        { IFS= read -r response_id; IFS= read -r has_method; } <<< "$fields" || true

        if [[ "$has_method" != "true" ]] && [[ "$response_id" == "$request_id" ]]; then
            # This is our response. Check for error.
            local has_error
            has_error=$(echo "$response" | jq 'has("error")' 2>/dev/null)

            if [[ "$has_error" == "true" ]]; then
                COPILOT_JSONRPC_LAST_ERROR=$(echo "$response" | jq -c '.error' 2>/dev/null)
                return 1
            fi

            # Success - COPILOT_JSONRPC_LAST_RESPONSE already set
            return 0
        fi

        # Answer server -> client requests the SDK handles inline (gitHubToken.getToken,
        # hooks.invoke, ...); they can arrive while a request such as session.create is pending.
        if [[ "$has_method" == "true" ]] && [[ -n "$response_id" ]] && \
            declare -f _copilot_handle_server_request > /dev/null 2>&1; then
            _copilot_handle_server_request "$response" || true
        elif [[ "$has_method" == "true" ]] && [[ -z "$response_id" ]]; then
            # Keep session events for copilot_session_send_and_wait (custom tools and
            # permission prompts arrive as events); other notifications are dropped.
            _copilot_jsonrpc_queue_event "$response"
        fi
    done
}

# Queue a session.event notification read while waiting for a response (see
# COPILOT_JSONRPC_PENDING_EVENTS).
#
# Arguments:
#   $1 - The raw JSON-RPC notification
_copilot_jsonrpc_queue_event() {
    local message="$1"
    case "$message" in
        *'"session.event"'*) ;;
        *) return 0 ;;
    esac
    COPILOT_JSONRPC_PENDING_EVENTS+=("$message")
    local excess=$(( ${#COPILOT_JSONRPC_PENDING_EVENTS[@]} - COPILOT_JSONRPC_MAX_PENDING_EVENTS ))
    if (( excess > 0 )); then
        COPILOT_JSONRPC_PENDING_EVENTS=("${COPILOT_JSONRPC_PENDING_EVENTS[@]:excess}")
    fi
    return 0
}

# Send a JSON-RPC 2.0 request without waiting for its response (the response is read and
# ignored later). Used for answers whose replies carry nothing to act on, such as
# session.tools.handlePendingToolCall ({"success": false} is not an error).
#
# Arguments:
#   $1 - Method name (string)
#   $2 - Params JSON object (string)
#
# Returns 0 on success, 1 when the message could not be written.
_copilot_jsonrpc_send_request_nowait() {
    local method="$1"
    local params="${2:-\{\}}"

    _copilot_jsonrpc_next_id
    local request
    request=$(jq -c -n --arg method "$method" --arg id "$COPILOT_JSONRPC_REQUEST_ID" \
        --argjson params "$params" \
        '{"jsonrpc":"2.0","id":($id | tonumber),"method":$method,"params":$params}') || return 1
    copilot_jsonrpc_send_message "$request" 2>/dev/null
}

# Wait up to a timeout for the next message from the CLI.
#
# Arguments:
#   $1 - Timeout in seconds (may be fractional, for example 0.05)
#
# Returns 0 when a message is available (its first byte is kept for
# copilot_jsonrpc_read_message), 1 on timeout, 2 at end of input.
_copilot_jsonrpc_wait_readable() {
    local timeout="$1"
    if [[ -n "$_COPILOT_JSONRPC_PEEKED" ]]; then
        return 0
    fi
    if [[ -z "$COPILOT_JSONRPC_FD_OUT" ]]; then
        return 2
    fi
    local byte="" status=0
    IFS= read -r -t "$timeout" -N 1 byte <&"${COPILOT_JSONRPC_FD_OUT}" || status=$?
    if (( status == 0 )) && [[ -n "$byte" ]]; then
        if [[ "$byte" != $'\n' && "$byte" != $'\r' ]]; then
            _COPILOT_JSONRPC_PEEKED="$byte"
        fi
        return 0
    fi
    if (( status > 128 )); then
        return 1
    fi
    return 2
}

# Send a JSON-RPC 2.0 notification (no response expected).
#
# Arguments:
#   $1 - Method name (string)
#   $2 - Params JSON object (string, default: "{}")
#
# Returns 0 on success, 1 on failure.
copilot_jsonrpc_notify() {
    local method="$1"
    local params="${2:-\{\}}"

    local notification
    notification=$(jq -c -n \
        --arg method "$method" \
        --argjson params "$params" \
        '{"jsonrpc":"2.0","method":$method,"params":$params}')

    copilot_jsonrpc_send_message "$notification"
}

# Extract the result field from the last JSON-RPC response.
#
# Usage: result=$(copilot_jsonrpc_get_result)
copilot_jsonrpc_get_result() {
    if [[ -n "$COPILOT_JSONRPC_LAST_RESPONSE" ]]; then
        echo "$COPILOT_JSONRPC_LAST_RESPONSE" | jq -c '.result'
    fi
}

# Extract a specific field from the result of the last JSON-RPC response.
#
# Arguments:
#   $1 - jq expression to extract from .result (e.g., '.sessionId')
#
# Usage: session_id=$(copilot_jsonrpc_get_result_field '.sessionId')
copilot_jsonrpc_get_result_field() {
    local field="$1"
    if [[ -n "$COPILOT_JSONRPC_LAST_RESPONSE" ]]; then
        echo "$COPILOT_JSONRPC_LAST_RESPONSE" | jq -r ".result${field}"
    fi
}

# Check if the JSON-RPC connection is active.
#
# Returns 0 if connected, 1 if not.
copilot_jsonrpc_is_connected() {
    if [[ -n "$COPILOT_JSONRPC_PID" ]] && kill -0 "$COPILOT_JSONRPC_PID" 2>/dev/null; then
        return 0
    fi
    return 1
}
