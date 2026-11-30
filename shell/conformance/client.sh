#!/usr/bin/env bash
# Conformance client for the Shell SDK: implements every scenario of
# test/conformance/README.md with the SDK's public API. The runner executes it with the shell/
# directory as the working directory. Needs bash 4.1+ and jq.

here="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
scenario="${CONFORMANCE_SCENARIO:-}"
work_dir="${CONFORMANCE_WORK_DIR:-}"
cli_path="${COPILOT_CLI_PATH:-}"

model="claude-sonnet-4.5"
tool_prompt="Use encrypt_string to encrypt this string: Hello"
ask_user_prompt="Ask me to choose between 'Option A' and 'Option B' using the ask_user tool. Wait for my response before continuing."
tool_parameters='{"type":"object","properties":{"input":{"type":"string","description":"String to encrypt"}},"required":["input"]}'

# Tool, permission, and user input handlers run in subshells: they record into these files.
records=$(mktemp -d "${TMPDIR:-/tmp}/copilot-shell-conformance.XXXXXX")
trap 'rm -rf "$records"' EXIT
: > "$records/tool_calls.jsonl"
: > "$records/permissions.jsonl"
: > "$records/user_input.jsonl"

# Collected by the event handler (in this shell); JSON values
final_json='""'
error_json='null'
progress_items=()

# shellcheck source=../lib/copilot_sdk.sh
source "$here/../lib/copilot_sdk.sh"
# copilot_sdk.sh enables errexit and nounset; this script handles failures itself.
set +eu

encrypt_string() {
    local arguments="$1" invocation="$2"
    jq -c -n --argjson args "$arguments" --argjson inv "$invocation" \
        '{"name": $inv.toolName, "arguments": $args}' >> "$records/tool_calls.jsonl"
    if [[ "$scenario" == "tool-progress" ]]; then
        # Best-effort: never fails the call, also on runtimes without the method.
        copilot_tool_report_progress "encrypting"
    fi
    printf 'HELLO'
}

on_permission() {
    jq -c '{"kind": (.kind // "")}' <<< "$1" >> "$records/permissions.jsonl"
    if [[ "$scenario" == "permission-reject" ]]; then
        echo "reject"
    else
        echo "approve-once"
    fi
}

on_user_input() {
    jq -c '{"question": (.question // "")}' <<< "$1" >> "$records/user_input.jsonl"
    echo '{"answer":"Option A","wasFreeform":false}'
}

on_event() {
    local event="$1"
    case "$event" in
        *'"type":"assistant.message"'* | *'"type":"tool.execution_progress"'* | *'"type":"session.error"'*) ;;
        *) return 0 ;;
    esac
    local fields type="" agent="" value=""
    fields=$(jq -r '(.type // ""), ((.agentId // "") | tostring),
        (if .type == "assistant.message" then (.data.content // "")
         elif .type == "tool.execution_progress" then (.data.progressMessage // "")
         else "session.error: " + ((.data.message // "") | tostring) end | tojson)' <<< "$event") \
        || return 0
    { IFS= read -r type; IFS= read -r agent; IFS= read -r value; } <<< "$fields"
    # Sub-agent events never end the main turn
    if [[ -n "$agent" ]]; then
        return 0
    fi
    case "$type" in
        "assistant.message") final_json="$value" ;;
        "tool.execution_progress") progress_items+=("$value") ;;
        "session.error")
            if [[ "$error_json" == "null" ]]; then
                error_json="$value"
            fi
            ;;
    esac
}

set_error() {
    if [[ "$error_json" == "null" ]]; then
        error_json=$(jq -c -n --arg message "$1" '$message')
    fi
}

run_scenario() {
    local limit="${CONFORMANCE_TIMEOUT_SECONDS:-180}"
    # Report our own timeout before the runner's per-scenario limit kills us.
    local wait_seconds=$(( limit - 20 ))
    if (( wait_seconds < 10 )); then
        wait_seconds=10
    fi

    local cli="$cli_path" dir="$work_dir"
    if command -v cygpath > /dev/null 2>&1; then
        cli=$(cygpath -u "$cli_path")
        dir=$(cygpath -u "$work_dir")
    fi
    # The CLI process starts in the work directory and inherits the environment.
    cd "$dir" || { set_error "cannot enter the work directory $work_dir"; return; }

    local prompt="$tool_prompt"
    if [[ "$scenario" == "ask-user" ]]; then
        prompt="$ask_user_prompt"
        COPILOT_USER_INPUT_HANDLER=on_user_input
    else
        copilot_register_tool "encrypt_string" "Encrypts a string" encrypt_string "$tool_parameters" \
            || { set_error "copilot_register_tool failed"; return; }
    fi
    COPILOT_PERMISSION_HANDLER=on_permission
    COPILOT_EVENT_HANDLER=on_event
    COPILOT_WORKING_DIRECTORY="$work_dir"

    if ! copilot_client_start "$cli"; then
        set_error "copilot_client_start failed"
        return
    fi
    if ! copilot_client_create_session "$model"; then
        set_error "copilot_client_create_session failed: ${COPILOT_JSONRPC_LAST_ERROR:-}"
        copilot_client_stop
        return
    fi

    local status=0 message
    copilot_session_send_and_wait "$prompt" "" "$wait_seconds" 1 2> "$records/send.err" || status=$?
    cat "$records/send.err" >&2
    if (( status != 0 )); then
        message=$(sed -n 's/^ERROR: //p' "$records/send.err" | head -n 1)
        case "$message" in
            Timeout*) message="timed out after ${wait_seconds}s waiting for session.idle" ;;
            "") message="copilot_session_send_and_wait failed" ;;
        esac
        set_error "$message"
    fi

    copilot_session_destroy || true
    copilot_client_stop
}

emit_result() {
    local tool_calls permissions user_inputs progress result
    tool_calls=$(jq -c -s '.' "$records/tool_calls.jsonl" 2>/dev/null) || tool_calls='[]'
    permissions=$(jq -c -s '.' "$records/permissions.jsonl" 2>/dev/null) || permissions='[]'
    user_inputs=$(jq -c -s '.' "$records/user_input.jsonl" 2>/dev/null) || user_inputs='[]'
    progress='[]'
    if (( ${#progress_items[@]} > 0 )); then
        progress=$(printf '%s\n' "${progress_items[@]}" | jq -c -s '.' 2>/dev/null) || progress='[]'
    fi
    if result=$(jq -c -n --arg scenario "$scenario" --argjson toolCalls "$tool_calls" \
        --argjson permissionRequests "$permissions" --argjson progressMessages "$progress" \
        --argjson userInputRequests "$user_inputs" --argjson finalMessage "$final_json" \
        --argjson error "$error_json" \
        '{$scenario, $toolCalls, $permissionRequests, $progressMessages, $userInputRequests,
          $finalMessage, $error}'); then
        printf 'CONFORMANCE_RESULT %s\n' "$result"
    else
        printf 'CONFORMANCE_RESULT {"scenario":"","toolCalls":[],"permissionRequests":[],"progressMessages":[],"userInputRequests":[],"finalMessage":"","error":"could not build the result JSON with jq"}\n'
    fi
}

case "$scenario" in
    tools | permission-reject | tool-progress | ask-user)
        run_scenario
        ;;
    *)
        set_error "unknown scenario \"$scenario\"; expected one of tools, permission-reject, tool-progress, ask-user"
        ;;
esac
emit_result
exit 0
