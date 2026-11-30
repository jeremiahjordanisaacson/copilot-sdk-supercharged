--- Conformance client for the Lua SDK. Implements every scenario of
-- test/conformance/README.md using only the SDK's public API; see
-- conformance/README.md for how to run it.

local cjson         = require("cjson")
local CopilotClient = require("copilot.client")
local define_tool   = require("copilot.define_tool")
local types         = require("copilot.types")

local MODEL           = "claude-sonnet-4.5"
local TOOL_PROMPT     = "Use encrypt_string to encrypt this string: Hello"
local ASK_USER_PROMPT = "Ask me to choose between 'Option A' and 'Option B' using the ask_user tool. "
    .. "Wait for my response before continuing."
local SCENARIOS = { ["tools"] = true, ["permission-reject"] = true, ["tool-progress"] = true, ["ask-user"] = true }

-- Empty arrays must encode as [] in the result line.
if not cjson.array_mt and cjson.encode_empty_table_as_object then
    cjson.encode_empty_table_as_object(false)
end
local function array()
    return cjson.array_mt and setmetatable({}, cjson.array_mt) or {}
end

local scenario = os.getenv("CONFORMANCE_SCENARIO") or ""
local result = {
    scenario           = scenario,
    toolCalls          = array(),
    permissionRequests = array(),
    progressMessages   = array(),
    userInputRequests  = array(),
    finalMessage       = "",
    error              = cjson.null,
}

local function set_error(message)
    if result.error == cjson.null then
        result.error = tostring(message)
    end
end

local function run_session(client, work_dir, wait)
    local config = {
        model               = MODEL,
        workingDirectory    = work_dir,
        onPermissionRequest = function(request, invocation)
            table.insert(result.permissionRequests, { kind = request.kind })
            if scenario == "permission-reject" then
                return { kind = types.PermissionDecisionKind.REJECT }
            end
            return { kind = types.PermissionDecisionKind.APPROVE_ONCE }
        end,
    }
    if scenario == "ask-user" then
        config.onUserInputRequest = function(request, invocation)
            table.insert(result.userInputRequests, { question = request.question })
            return { answer = "Option A", wasFreeform = false }
        end
    else
        config.tools = { define_tool("encrypt_string", {
            description = "Encrypts a string",
            parameters  = {
                type       = "object",
                properties = { input = { type = "string", description = "String to encrypt" } },
                required   = { "input" },
            },
            handler = function(args, invocation)
                table.insert(result.toolCalls, { name = invocation.toolName, arguments = args })
                if scenario == "tool-progress" then
                    -- Best-effort: a runtime without progress support ignores it.
                    invocation.reportProgress("encrypting")
                end
                return types.ToolResult({ textResultForLlm = "HELLO", resultType = "success" })
            end,
        }) }
    end

    local session, create_err = client:create_session(config)
    if not session then
        error(create_err, 0)
    end
    local last_message = ""
    session:on(function(event)
        if type(event.agentId) == "string" and event.agentId ~= "" then
            return -- sub-agent events
        end
        local data = type(event.data) == "table" and event.data or {}
        if event.type == "assistant.message" then
            last_message = type(data.content) == "string" and data.content or ""
        elseif event.type == "tool.execution_progress" then
            if type(data.progressMessage) == "string" then
                table.insert(result.progressMessages, data.progressMessage)
            end
        elseif event.type == "session.error" then
            set_error("session.error: " .. tostring(data.message))
        end
    end)

    -- send_and_wait answers the runtime's callbacks while it waits for session.idle.
    local prompt = scenario == "ask-user" and ASK_USER_PROMPT or TOOL_PROMPT
    local _, wait_err = session:send_and_wait({ prompt = prompt }, wait)
    result.finalMessage = last_message
    session:destroy()
    if wait_err then
        set_error(wait_err)
    end
end

local function run()
    local cli_path = os.getenv("COPILOT_CLI_PATH")
    local work_dir = os.getenv("CONFORMANCE_WORK_DIR")
    if not cli_path or cli_path == "" or not work_dir or work_dir == "" then
        error("COPILOT_CLI_PATH and CONFORMANCE_WORK_DIR must be set", 0)
    end
    -- Report our own timeout before the runner's per-scenario limit stops us.
    local wait = math.max(10, (tonumber(os.getenv("CONFORMANCE_TIMEOUT_SECONDS")) or 180) - 20)

    -- The CLI is spawned over stdio and inherits this process's environment (the
    -- runner's proxy settings, fake tokens and isolated COPILOT_HOME).
    local client = CopilotClient.new({ cliPath = cli_path, cwd = work_dir })
    local started, start_err = client:start()
    if not started then
        error(start_err, 0)
    end
    local ok, err = pcall(run_session, client, work_dir, wait)
    client:stop()
    if not ok then
        error(err, 0)
    end
end

if not SCENARIOS[scenario] then
    set_error("unknown scenario '" .. scenario .. "'; expected one of ask-user, permission-reject, tool-progress, tools")
else
    local ok, err = pcall(run)
    if not ok then
        io.stderr:write(tostring(err) .. "\n")
        set_error(err)
    end
end
io.stdout:write("CONFORMANCE_RESULT " .. cjson.encode(result) .. "\n")
io.stdout:flush()
os.exit(0)
