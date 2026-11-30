#!/usr/bin/env bash
# Unit tests for the Shell SDK: SDK protocol 4 event dispatch (custom tools, permissions,
# elicitation, commands, MCP OAuth), server -> client requests, and the v3.2 options, against
# the scripted mock CLI in tests/mock_cli.js.
#
# Requirements: bash 4.1+, jq, node.
# Usage (from the shell/ directory): bash tests/unit_test.sh

set -uo pipefail

here="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
scratch=$(mktemp -d "${TMPDIR:-/tmp}/copilot-shell-test.XXXXXX")
trap 'rm -rf "$scratch"' EXIT

# shellcheck source=../lib/copilot_sdk.sh
source "$here/../lib/copilot_sdk.sh"
# copilot_sdk.sh enables errexit; the tests count failures instead.
set +e

passed=0
failed=0

check() {
    local name="$1" actual="$2" expected="$3"
    if [[ "$actual" == "$expected" ]]; then
        passed=$((passed + 1))
        echo "ok - $name"
    else
        failed=$((failed + 1))
        echo "not ok - $name"
        echo "    expected: $expected"
        echo "    actual:   $actual"
    fi
}

# Native Windows programs (node) need Windows paths
native_path() {
    if command -v cygpath > /dev/null 2>&1; then
        cygpath -w "$1"
    else
        printf '%s\n' "$1"
    fi
}

# Start a mock CLI client for a scenario; its received messages go to $scratch/<scenario>.jsonl.
start_mock() {
    local scenario="$1"
    log="$scratch/$scenario.jsonl"
    : > "$log"
    export MOCK_SCENARIO="$scenario"
    MOCK_LOG="$(native_path "$log")"
    export MOCK_LOG
    copilot_client_start "$here/mock_cli.js" error
}

# The params of every logged request with a method, as a JSON array.
calls() {
    jq -c -s --arg m "$1" '[.[] | select(.method == $m) | .params]' "$log"
}

# The answer params for one request ID.
answer() {
    jq -c -s --arg m "$1" --arg rid "$2" '[.[] | select(.method == $m and .params.requestId == $rid) | .params]' "$log"
}

# The logged response to a server -> client request.
response_to() {
    jq -c -s --arg id "$1" 'map(select(.id == $id and (has("method") | not))) | .[0] | del(.jsonrpc, .id)' "$log"
}

reset_sdk() {
    COPILOT_TOOLS=""
    COPILOT_TOOL_HANDLER_REGISTRY=""
    COPILOT_PERMISSION_HANDLER=""
    COPILOT_ELICITATION_HANDLER=""
    COPILOT_COMMAND_HANDLER=""
    COPILOT_COMMANDS=""
    COPILOT_ON_MCP_AUTH_REQUEST=""
    COPILOT_EVENT_HANDLER=""
    COPILOT_EXIT_PLAN_MODE_HANDLER=""
    COPILOT_HOST_POLICY_PRE_CHECK_HANDLER=""
    COPILOT_HOST_POLICY_PRE_CHECK_REVISION=""
    COPILOT_EXTENSION_SOURCES=""
    COPILOT_EXTENSION_PATHS=""
    COPILOT_WORKING_DIRECTORY=""
    COPILOT_MCP_SERVERS=""
}

# --- Custom tools: external_tool.requested -> background handler -> handlePendingToolCall ---

echo_tool() {
    copilot_tool_report_progress "working"
    printf 'echo:%s|%s' "$(echo "$1" | jq -r '.text')" "$(echo "$2" | jq -r '.requestId')"
}
boom_tool() {
    echo "partial output"
    return 3
}
slow_tool() {
    sleep 3
    echo "late"
}
record_event() {
    local type
    type=$(echo "$1" | jq -r '.type')
    if [[ "$type" == "tool.execution_progress" ]]; then
        progress_seen="$(echo "$1" | jq -r '.data.progressMessage')@$(copilot_event_occurred_at "$1")"
    fi
}

reset_sdk
progress_seen=""
copilot_register_tool echo "Echo text" echo_tool '{"type":"object","properties":{"text":{"type":"string"}}}'
copilot_register_tool boom "Always fails" boom_tool
copilot_register_tool slow "Slow tool" slow_tool
COPILOT_TOOLS=$(echo "$COPILOT_TOOLS" | jq -c '. + [{"name":"declared","description":"Declaration only"}]')
COPILOT_PERMISSION_HANDLER=copilot_approve_all
COPILOT_EVENT_HANDLER=record_event
start_mock tools
copilot_client_create_session "test-model"
copilot_session_send_and_wait "Use the tools" "" 120 1
check "tools: send_and_wait reaches idle" "$?:$COPILOT_SESSION_LAST_RESPONSE" "0:All tools done"
check "tools: definitions declare hasHandler" \
    "$(calls session.create | jq -c '.[0].tools.definitions | map({name, hasHandler})')" \
    '[{"name":"echo","hasHandler":true},{"name":"boom","hasHandler":true},{"name":"slow","hasHandler":true},{"name":"declared","hasHandler":false}]'
check "tools: permission handler registered (permissions.request)" \
    "$(calls session.create | jq -c '.[0].permissions')" '{"request":true}'
check "tools: custom-tool permission approved once" \
    "$(answer session.permissions.handlePendingPermissionRequest p1 | jq -c '.[0].result')" '{"kind":"approve-once"}'
check "tools: result answered once (duplicate ignored)" \
    "$(answer session.tools.handlePendingToolCall r1)" '[{"sessionId":"s1","requestId":"r1","result":"echo:hi|r1"}]'
check "tools: failing handler answers with an error" \
    "$(answer session.tools.handlePendingToolCall r4)" '[{"sessionId":"s1","requestId":"r4","error":"Tool boom failed"}]'
check "tools: tools owned elsewhere or declared without a handler are not answered" \
    "$(answer session.tools.handlePendingToolCall r2)$(answer session.tools.handlePendingToolCall r3)" '[][]'
check "tools: a call completed while its handler runs is not answered" \
    "$(answer session.tools.handlePendingToolCall r5)" '[]'
check "tools: progress is reported with sessionId, requestId, and message" \
    "$(calls session.tools.reportProgress)" '[{"sessionId":"s1","requestId":"r1","message":"working"}]'
check "tools: event handler sees progress and occurredAt" "$progress_seen" "working@2026-11-25T10:00:00Z"
check "tools: no tool calls left running" "$_COPILOT_TOOL_JOBS" ""
check "tools: report_progress outside a handler does nothing" \
    "$(copilot_tool_report_progress "ignored"; echo "$?")" "0"
copilot_client_stop

# --- Permissions: permission.requested -> mapped protocol 4 kinds ---

perm_handler() {
    local request_id
    request_id=$(echo "$2" | jq -r '.requestId')
    if [[ "$request_id" == "p1" ]]; then
        printf '%s\n%s\n' "$1" "$2" > "$scratch/permission_request.txt"
    fi
    case "$request_id" in
        p1) echo "approved" ;;
        p2) echo "denied-interactively-by-user" ;;
        p3) echo '{"kind":"denied-by-rules"}' ;;
        p4) return 1 ;;
        p5) echo '{"kind":"reject","feedback":"Not now"}' ;;
        *) echo "no-result" ;;
    esac
}

reset_sdk
COPILOT_PERMISSION_HANDLER=perm_handler
start_mock permissions
copilot_client_create_session "test-model"
copilot_session_send_and_wait "Ask for permissions" "" 120 1
check "permissions: send_and_wait reaches idle" "$?" "0"
results=""
for id in p1 p2 p3 p4 p5 p6 p7; do
    results+="$id=$(answer session.permissions.handlePendingPermissionRequest "$id" | jq -c 'map(.result)') "
done
check "permissions: legacy and protocol 4 decisions map to protocol 4 kinds" "$results" \
    'p1=[{"kind":"approve-once"}] p2=[{"kind":"reject"}] p3=[{"kind":"reject"}] p4=[{"kind":"user-not-available"}] p5=[{"kind":"reject","feedback":"Not now"}] p6=[] p7=[] '
check "permissions: handler gets the request and the invocation" \
    "$(head -1 "$scratch/permission_request.txt" | jq -c '{kind, toolCallId}') $(tail -1 "$scratch/permission_request.txt" | jq -c '.')" \
    '{"kind":"custom-tool","toolCallId":"tc-p1"} {"sessionId":"s1","requestId":"p1","promptRequest":{"kind":"custom-tool"},"agentMode":"interactive","permissionMode":"manual"}'
check "permissions: decision helper maps legacy kinds" \
    "$(copilot_permission_decision_json denied-no-approval-rule-and-could-not-request-from-user) $(copilot_permission_decision_json approve-for-location) $(copilot_permission_decision_json '{"kind":"approved"}')" \
    '{"kind":"reject"} {"kind":"approve-for-location"} {"kind":"approve-once"}'
copilot_client_stop

# --- Elicitation, commands, and MCP OAuth events ---

elicit() {
    if [[ "$(echo "$1" | jq -r '.requestId')" == "el2" ]]; then
        return 1
    fi
    echo "$1" > "$scratch/elicitation.json"
    echo '{"action":"accept","content":{"name":"Ada"},"_meta":{"k":"v"}}'
}
deploy_command() {
    echo "$1" > "$scratch/command.json"
}
fail_command() {
    echo "deploy failed"
    return 1
}
oauth() {
    echo "$1" > "$scratch/oauth.json"
    echo '{"accessToken":"tok","tokenType":"Bearer","expiresIn":60}'
}

reset_sdk
COPILOT_ELICITATION_HANDLER=elicit
COPILOT_COMMANDS='[{"name":"deploy","description":"Deploy","handler":"deploy_command"},{"name":"fail","description":"Fails","handler":"fail_command"},{"name":"legacy"}]'
COPILOT_ON_MCP_AUTH_REQUEST=oauth
start_mock events
copilot_client_create_session "test-model"
copilot_session_send_and_wait "Run events" "" 120 1
check "events: send_and_wait reaches idle" "$?" "0"
check "events: create requests elicitation and sends name/description commands" \
    "$(calls session.create | jq -S -c '.[0].interaction')" \
    '{"commands":[{"description":"Deploy","name":"deploy"},{"description":"Fails","name":"fail"},{"description":"","name":"legacy"}],"requestElicitation":true}'
check "events: MCP OAuth interest registered after create" \
    "$(calls session.eventLog.registerInterest)" '[{"sessionId":"s1","eventType":"mcp.oauth_required"}]'
check "events: elicitation answered with the handler result" \
    "$(answer session.ui.handlePendingElicitation el1 | jq -c '.[0].result')" \
    '{"action":"accept","content":{"name":"Ada"},"_meta":{"k":"v"}}'
check "events: elicitation context" \
    "$(jq -c '{sessionId, requestId, message, mode, requestedSchema, _meta}' "$scratch/elicitation.json")" \
    '{"sessionId":"s1","requestId":"el1","message":"Name?","mode":"form","requestedSchema":{"type":"object"},"_meta":{"m":1}}'
check "events: failing elicitation handler cancels" \
    "$(answer session.ui.handlePendingElicitation el2 | jq -c '.[0].result')" '{"action":"cancel"}'
check "events: command answers (success, failure, unknown)" \
    "$(answer session.commands.handlePendingCommand c1)$(answer session.commands.handlePendingCommand c2 | jq -c 'map(.error)')$(answer session.commands.handlePendingCommand c3 | jq -c 'map(.error)')" \
    '[{"sessionId":"s1","requestId":"c1"}]["deploy failed"]["Unknown command: legacy"]'
check "events: command context" "$(jq -c '.' "$scratch/command.json")" \
    '{"sessionId":"s1","command":"/deploy prod","commandName":"deploy","args":"prod"}'
check "events: MCP OAuth token answer" \
    "$(answer session.mcp.oauth.handlePendingRequest o1 | jq -c '.[0].result')" \
    '{"kind":"token","accessToken":"tok","tokenType":"Bearer","expiresIn":60}'
check "events: MCP OAuth handler gets the request" "$(jq -c '{serverName, sessionId}' "$scratch/oauth.json")" \
    '{"serverName":"srv","sessionId":"s1"}'
copilot_client_stop

# --- Server -> client requests, host policy pre-check, and the v3.2 options ---

pre_check() {
    echo "$1" > "$scratch/pre_check.json"
    echo '{"decision":"approve","policyRevision":3}'
}
exit_plan() {
    echo '{"approved":false,"feedback":"Not yet"}'
}

reset_sdk
COPILOT_HOST_POLICY_PRE_CHECK_HANDLER=pre_check
COPILOT_HOST_POLICY_PRE_CHECK_REVISION=3
COPILOT_EXIT_PLAN_MODE_HANDLER=exit_plan
COPILOT_EXTENSION_SOURCES='{"plugins":false,"user":null}'
COPILOT_EXTENSION_PATHS='[]'
COPILOT_WORKING_DIRECTORY="work-dir"
COPILOT_MCP_SERVERS=$(jq -c -n --argjson local "$(MCP_DEFER_TOOLS=never copilot_mcp_stdio_config node '["s.js"]')" \
    --argjson remote "$(MCP_DEFER_TOOLS=auto copilot_mcp_http_config https://mcp.example)" \
    --argjson plain "$(copilot_mcp_stdio_config node)" '{"local":$local,"remote":$remote,"plain":$plain}')
export MOCK_HOST_POLICY=1
start_mock requests
copilot_client_create_session "test-model"
check "requests: create, then getCapabilities, then configure" \
    "$(jq -c -s 'map(select(has("method")) | .method)' "$log")" \
    '["ping","session.create","session.permissions.getCapabilities","session.permissions.configure"]'
check "requests: configure enables the pre-check for the declared revision" \
    "$(calls session.permissions.configure)" '[{"hostPolicyPreCheck":{"enabled":true,"policyRevision":3},"sessionId":"s1"}]'
check "requests: create payload carries the v3.2 root options and no pre-check" \
    "$(calls session.create | jq -c '.[0] | {extensionSources, extensionPaths, workingDirectory, hostPolicyPreCheck}')" \
    '{"extensionSources":{"plugins":false},"extensionPaths":[],"workingDirectory":"work-dir","hostPolicyPreCheck":null}'
check "requests: MCP servers carry deferTools only when set" \
    "$(calls session.create | jq -c '.[0].mcp.servers | map_values(.deferTools)')" \
    '{"local":"never","remote":"auto","plain":null}'
copilot_session_send_and_wait "Send requests" "" 120 1
check "requests: send_and_wait reaches idle" "$?" "0"
check "requests: host policy pre-check answered by the session handler" \
    "$(response_to hp1)" '{"result":{"decision":"approve","policyRevision":3}}'
check "requests: pre-check request passed to the handler" \
    "$(jq -c '{sessionId, requestId, permissionRequest, policyRevision}' "$scratch/pre_check.json")" \
    '{"sessionId":"s1","requestId":"hp-s1","permissionRequest":{"kind":"read","path":"/x"},"policyRevision":3}'
check "requests: pre-check for a session without a handler fails with -32600" \
    "$(response_to hp2)" '{"error":{"code":-32600,"message":"Host policy pre-check owner is unavailable"}}'
check "requests: exitPlanMode.request answered by the handler" \
    "$(response_to ep1)" '{"result":{"approved":false,"feedback":"Not yet"}}'
check "requests: unknown server requests fail with -32601" \
    "$(response_to un1 | jq -c '.error.code')" '-32601'
copilot_client_list_commands true
check "requests: commands.list sends includeUnavailable" \
    "$(calls commands.list)|$(echo "$COPILOT_COMMANDS_CATALOG" | jq -r '.[0].name')" '[{"includeUnavailable":true}]|help'
copilot_client_list_commands
check "requests: commands.list without options sends {}" "$(calls commands.list | jq -c '.[1]')" '{}'
copilot_client_get_context_board_consolidation_prompt
check "requests: context board prompt" \
    "$(calls contextBoard.getConsolidationPrompt)|$COPILOT_CONTEXT_BOARD_PROMPT" '[{}]|Consolidate the board'
copilot_client_stop

# Without the runtime capability the pre-check is not configured
reset_sdk
COPILOT_HOST_POLICY_PRE_CHECK_HANDLER=pre_check
COPILOT_HOST_POLICY_PRE_CHECK_REVISION=3
export MOCK_HOST_POLICY=0
start_mock capabilities
copilot_client_resume_session "s9"
check "requests: no configure without the hostPolicyPreCheck capability" \
    "$(jq -c -s 'map(select(has("method")) | .method)' "$log")" \
    '["ping","session.resume","session.permissions.getCapabilities"]'
copilot_client_stop

# --- CLI environment variables that share their name with SDK option variables ---

# A fake CLI that records the variables it inherits
cat > "$scratch/env_cli.sh" <<'EOF'
#!/usr/bin/env bash
printf '%s|%s|%s' "${COPILOT_HOME-unset}" "${COPILOT_GITHUB_TOKEN-unset}" "${COPILOT_AUTO_TIER-unset}" > "$ENV_PROBE_OUT"
EOF
chmod +x "$scratch/env_cli.sh"
export ENV_PROBE_OUT="$scratch/env.txt"
# Sources the SDK in a fresh bash, sets COPILOT_HOME to $2, starts the fake CLI, and prints the
# session token option, then what the CLI inherited.
probe_script='source "$1/../lib/copilot_sdk.sh"; set +e; COPILOT_HOME="$2"
copilot_jsonrpc_start "$3" && wait "$COPILOT_JSONRPC_PID"
printf "%s;" "$COPILOT_GITHUB_TOKEN"; cat "$ENV_PROBE_OUT"'
check "env: exported CLI variables still reach the CLI; the session token option stays empty" \
    "$(env -u COPILOT_AUTO_TIER COPILOT_HOME=/home/probe COPILOT_GITHUB_TOKEN=probe-token \
        bash -c "$probe_script" _ "$here" "" "$scratch/env_cli.sh")" \
    ';/home/probe|probe-token|unset'
check "env: COPILOT_HOME set by the script is passed to the CLI" \
    "$(env -u COPILOT_HOME -u COPILOT_GITHUB_TOKEN -u COPILOT_AUTO_TIER \
        bash -c "$probe_script" _ "$here" "/home/sdk" "$scratch/env_cli.sh")" \
    ';/home/sdk|unset|unset'

echo ""
echo "Passed: $passed, failed: $failed"
if (( failed > 0 )); then
    exit 1
fi
exit 0
