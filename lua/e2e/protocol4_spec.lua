--- Unit tests for the protocol 4 event-path dispatch and the v3.2.0 options.
-- They drive the client through a fake JSON-RPC transport; no CLI or proxy is needed.
--
-- Run with: cd lua && busted e2e/protocol4_spec.lua

local cjson         = require("cjson")
local CopilotClient = require("copilot.client")
local types         = require("copilot.types")
local define_tool   = require("copilot.define_tool")

--- Fake transport: records requests, answers through per-method responders, and
-- delivers session events the way JsonRpcClient does (through the handler
-- registered for "session.event").
local function new_fake_rpc()
    local rpc = { calls = {}, handlers = {}, responders = {} }
    function rpc:request(method, params)
        table.insert(self.calls, { method = method, params = params })
        local responder = self.responders[method]
        if responder then
            return responder(params)
        end
        return {}, nil
    end
    function rpc:set_request_handler(method, handler) self.handlers[method] = handler end
    function rpc:stop() end
    function rpc:calls_for(method)
        local found = {}
        for _, call in ipairs(self.calls) do
            if call.method == method then table.insert(found, call.params) end
        end
        return found
    end
    function rpc:emit(session_id, event_type, data, envelope)
        local event = { type = event_type, data = data }
        for k, v in pairs(envelope or {}) do event[k] = v end
        self.handlers["session.event"]({ sessionId = session_id, event = event })
    end
    rpc.responders["session.create"] = function(params) return { sessionId = params.sessionId }, nil end
    rpc.responders["session.resume"] = function(params) return { sessionId = params.sessionId }, nil end
    return rpc
end

local function new_client(options)
    local client = CopilotClient.new(options or { cliPath = "copilot" })
    local rpc = new_fake_rpc()
    client._rpc_client = rpc
    client._state = types.ConnectionState.CONNECTED
    client:_setup_handlers()
    return client, rpc
end

local SCHEMA = {
    type = "object",
    properties = { input = { type = "string", description = "String to encrypt" } },
    required = { "input" },
}

local function encrypt_tool(handler)
    return types.Tool({
        name        = "encrypt_string",
        description = "Encrypts a string",
        parameters  = SCHEMA,
        handler     = handler or function(invocation) return invocation.arguments.input:upper() end,
    })
end

local function tool_event(extra)
    local data = { requestId = "req-1", toolCallId = "call-1", toolName = "encrypt_string",
                   arguments = { input = "Hello" } }
    for k, v in pairs(extra or {}) do data[k] = v end
    return data
end

-- Silence (and record) the SDK's stderr diagnostics while a test runs.
local stderr_lines
local real_stderr = io.stderr
before_each(function()
    stderr_lines = {}
    io.stderr = { write = function(_, ...) for _, s in ipairs({ ... }) do table.insert(stderr_lines, s) end end }
end)
after_each(function()
    io.stderr = real_stderr
end)

describe("protocol 4 session payloads", function()
    it("declares handled tools, permissions, commands and the v3.2 root options", function()
        local client, rpc = new_client()
        local session = assert(client:create_session({
            tools               = { encrypt_tool() },
            onPermissionRequest = function() return "approved" end,
            commands            = { types.CommandDefinition({ name = "deploy", handler = function() end }) },
            onElicitationRequest = function() return { action = "cancel" } end,
            extensionSources    = { plugins = false, user = true },
            extensionPaths      = {},
            mcpServers          = {
                ["local"] = types.MCPStdioServerConfig({ command = "srv", deferTools = "never" }),
                remote    = types.MCPHTTPServerConfig({ url = "https://x", deferTools = "auto" }),
            },
            hostPolicyPreCheck  = { policyRevision = 3, onRequest = function() return "approve" end },
        }))
        local payload = rpc:calls_for("session.create")[1]

        assert.is_truthy(payload.sessionId:match("^%x%x%x%x%x%x%x%x%-%x%x%x%x%-4%x%x%x%-[89ab]%x%x%x%-%x%x%x%x%x%x%x%x%x%x%x%x$"))
        assert.are.equal(payload.sessionId, session.session_id)
        assert.are.same({ {
            name = "encrypt_string", description = "Encrypts a string", parameters = SCHEMA, hasHandler = true,
        } }, payload.tools.definitions)
        assert.are.same({ request = true }, payload.permissions)
        assert.are.same({ { name = "deploy", description = "" } }, payload.interaction.commands)
        assert.is_true(payload.interaction.requestElicitation)
        assert.are.same({ plugins = false, user = true }, payload.extensionSources)
        assert.are.equal("[]", cjson.encode(payload.extensionPaths))
        assert.are.equal("never", payload.mcp.servers["local"].deferTools)
        assert.are.equal("auto", payload.mcp.servers.remote.deferTools)
        assert.is_nil(payload.hostPolicyPreCheck)
        assert.is_falsy(cjson.encode(payload):find("policyRevision", 1, true))
    end)

    it("sends extensionPaths on resume and omits unset options", function()
        local client, rpc = new_client()
        assert(client:resume_session("sess-1", { extensionPaths = { "ext/a.mjs" } }))
        local resume = rpc:calls_for("session.resume")[1]
        assert.are.same({ "ext/a.mjs" }, resume.extensionPaths)
        assert.is_nil(resume.permissions)

        assert(client:create_session({}))
        local create = rpc:calls_for("session.create")[1]
        assert.is_nil(create.extensionSources)
        assert.is_nil(create.extensionPaths)
        assert.is_nil(create.interaction)
    end)
end)

describe("external_tool.requested", function()
    it("runs the handler and answers session.tools.handlePendingToolCall", function()
        local client, rpc = new_client()
        local seen = {}
        local session = assert(client:create_session({ tools = { define_tool("encrypt_string", {
            description = "Encrypts a string",
            parameters  = SCHEMA,
            handler     = function(args, invocation)
                table.insert(seen, { args = args, invocation = invocation })
                return args.input:upper()
            end,
        }) } }))
        rpc:emit(session.session_id, "external_tool.requested", tool_event())

        assert.are.equal(1, #seen)
        assert.are.equal("Hello", seen[1].args.input)
        assert.are.equal(session.session_id, seen[1].invocation.sessionId)
        assert.are.equal("call-1", seen[1].invocation.toolCallId)
        assert.are.equal("encrypt_string", seen[1].invocation.toolName)
        assert.are.equal("req-1", seen[1].invocation.requestId)
        local answers = rpc:calls_for("session.tools.handlePendingToolCall")
        assert.are.equal(1, #answers)
        assert.are.equal(session.session_id, answers[1].sessionId)
        assert.are.equal("req-1", answers[1].requestId)
        assert.are.equal("HELLO", answers[1].result.textResultForLlm)
        assert.are.equal("success", answers[1].result.resultType)
    end)

    it("answers with an error when the handler fails", function()
        local client, rpc = new_client()
        local session = assert(client:create_session({ tools = {
            encrypt_tool(function() error("disk full") end),
        } }))
        rpc:emit(session.session_id, "external_tool.requested", tool_event())
        local answer = rpc:calls_for("session.tools.handlePendingToolCall")[1]
        assert.are.equal("disk full", answer.error)
        assert.is_nil(answer.result)

        local client2, rpc2 = new_client()
        local session2 = assert(client2:create_session({ tools = {
            encrypt_tool(function() return nil, "quota exceeded" end),
        } }))
        rpc2:emit(session2.session_id, "external_tool.requested", tool_event())
        assert.are.equal("quota exceeded", rpc2:calls_for("session.tools.handlePendingToolCall")[1].error)
    end)

    it("does not answer events for tools this client does not own", function()
        local client, rpc = new_client()
        local ran = 0
        local session = assert(client:create_session({ tools = {
            encrypt_tool(function() ran = ran + 1; return "x" end),
        } }))
        rpc:emit(session.session_id, "external_tool.requested", tool_event({ toolName = "other_tool" }))
        rpc:emit(session.session_id, "external_tool.requested", tool_event({ hasHandler = false }))
        assert.are.equal(0, ran)
        assert.are.equal(0, #rpc:calls_for("session.tools.handlePendingToolCall"))
    end)

    it("keeps its answer when external_tool.completed arrives before the response", function()
        local client, rpc = new_client()
        local ran = 0
        local session = assert(client:create_session({ tools = {
            encrypt_tool(function() ran = ran + 1; return "done" end),
        } }))
        rpc.responders["session.tools.handlePendingToolCall"] = function()
            -- The runtime settles the call before the answer's response arrives, and a
            -- late answer gets { success = false }.
            rpc:emit(session.session_id, "external_tool.completed", { requestId = "req-1" })
            return { success = false }, nil
        end
        rpc:emit(session.session_id, "external_tool.requested", tool_event())
        local answers = rpc:calls_for("session.tools.handlePendingToolCall")
        assert.are.equal(1, #answers)
        assert.is_not_nil(answers[1].result)
        assert.is_nil(answers[1].error)
        assert.are.equal(1, ran)
        assert.are.same({}, stderr_lines)
    end)

    it("ignores a duplicate request while the handler runs", function()
        local client, rpc = new_client()
        local ran, session = 0, nil
        session = assert(client:create_session({ tools = { encrypt_tool(function()
            ran = ran + 1
            if ran == 1 then rpc:emit(session.session_id, "external_tool.requested", tool_event()) end
            return "x"
        end) } }))
        rpc:emit(session.session_id, "external_tool.requested", tool_event())
        assert.are.equal(1, ran)
        assert.are.equal(1, #rpc:calls_for("session.tools.handlePendingToolCall"))
    end)

    it("does not answer a request completed elsewhere while the handler ran", function()
        local client, rpc = new_client()
        local session
        session = assert(client:create_session({ tools = { encrypt_tool(function()
            rpc:emit(session.session_id, "external_tool.completed", { requestId = "req-1" })
            return "late"
        end) } }))
        rpc:emit(session.session_id, "external_tool.requested", tool_event())
        assert.are.equal(0, #rpc:calls_for("session.tools.handlePendingToolCall"))
    end)

    it("reports progress best-effort and stops after the handler returns", function()
        local client, rpc = new_client()
        local kept
        local session = assert(client:create_session({ tools = { define_tool("encrypt_string", {
            description = "Encrypts a string",
            parameters  = SCHEMA,
            handler     = function(args, invocation)
                kept = invocation
                invocation.reportProgress("encrypting")
                return "HELLO"
            end,
        }) } }))
        rpc.responders["session.tools.reportProgress"] = function()
            return nil, "JSON-RPC Error -32601: Unhandled method session.tools.reportProgress",
                { code = -32601, message = "Unhandled method session.tools.reportProgress" }
        end
        rpc:emit(session.session_id, "external_tool.requested", tool_event())

        local reports = rpc:calls_for("session.tools.reportProgress")
        assert.are.equal(1, #reports)
        assert.are.same({ sessionId = session.session_id, requestId = "req-1", message = "encrypting" }, reports[1])
        assert.are.equal("HELLO", rpc:calls_for("session.tools.handlePendingToolCall")[1].result.textResultForLlm)

        kept:reportProgress("too late")
        assert.are.equal(1, #rpc:calls_for("session.tools.reportProgress"))
    end)
end)

describe("permission.requested", function()
    local cases = {
        { "approved",                                                     { kind = "approve-once" } },
        { { kind = "approved" },                                          { kind = "approve-once" } },
        { types.PermissionRequestResult({ kind = "approved", rules = {} }), { kind = "approve-once" } },
        { { kind = "denied-interactively-by-user", feedback = "no" },     { kind = "reject", feedback = "no" } },
        { { kind = "denied-no-approval-rule-and-could-not-request-from-user" }, { kind = "reject" } },
        { "deny",                                                         { kind = "reject" } },
        { { kind = "approve-for-session", approval = { kind = "custom-tool", toolName = "t" } },
          { kind = "approve-for-session", approval = { kind = "custom-tool", toolName = "t" } } },
        { { kind = types.PermissionDecisionKind.REJECT, feedback = "later" }, { kind = "reject", feedback = "later" } },
    }
    for i, case in ipairs(cases) do
        it("maps handler result " .. i .. " to " .. case[2].kind, function()
            local client, rpc = new_client()
            local args
            local session = assert(client:create_session({
                onPermissionRequest = function(request, invocation)
                    args = { request = request, invocation = invocation }
                    return case[1]
                end,
            }))
            rpc:emit(session.session_id, "permission.requested", {
                requestId = "perm-1", permissionRequest = { kind = "custom-tool", toolName = "encrypt_string" },
                promptRequest = { kind = "custom-tool" }, agentMode = "interactive",
            })
            local answers = rpc:calls_for("session.permissions.handlePendingPermissionRequest")
            assert.are.equal(1, #answers)
            assert.are.same({ sessionId = session.session_id, requestId = "perm-1", result = case[2] }, answers[1])
            assert.are.equal("custom-tool", args.request.kind)
            assert.are.equal("perm-1", args.invocation.requestId)
            assert.are.equal("interactive", args.invocation.agentMode)
        end)
    end

    it("answers user-not-available when the handler fails", function()
        local client, rpc = new_client()
        local session = assert(client:create_session({ onPermissionRequest = function() error("nope") end }))
        rpc:emit(session.session_id, "permission.requested", { requestId = "p1", permissionRequest = { kind = "read" } })
        assert.are.same({ kind = "user-not-available" },
            rpc:calls_for("session.permissions.handlePendingPermissionRequest")[1].result)
    end)

    it("skips resolvedByHook requests and leaves no-result unanswered", function()
        local client, rpc = new_client()
        local ran = 0
        local session = assert(client:create_session({ onPermissionRequest = function()
            ran = ran + 1
            return { kind = types.PermissionDecisionKind.NO_RESULT }
        end }))
        rpc:emit(session.session_id, "permission.requested",
            { requestId = "p2", permissionRequest = { kind = "read" }, resolvedByHook = true })
        assert.are.equal(0, ran)
        rpc:emit(session.session_id, "permission.requested", { requestId = "p3", permissionRequest = { kind = "read" } })
        assert.are.equal(1, ran)
        assert.are.equal(0, #rpc:calls_for("session.permissions.handlePendingPermissionRequest"))
    end)
end)

describe("elicitation and commands", function()
    it("answers elicitation.requested with the handler's result, or cancel on failure", function()
        local client, rpc = new_client()
        local context
        local session = assert(client:create_session({ onElicitationRequest = function(ctx)
            context = ctx
            return types.ElicitationResult({ action = "accept", content = { name = "Ada" } })
        end }))
        rpc:emit(session.session_id, "elicitation.requested",
            { requestId = "e1", message = "Your name?", requestedSchema = { type = "object" }, mode = "form" })
        assert.are.equal("Your name?", context.message)
        assert.are.equal("e1", context.requestId)
        assert.are.same({ sessionId = session.session_id, requestId = "e1",
            result = { action = "accept", content = { name = "Ada" } } },
            rpc:calls_for("session.ui.handlePendingElicitation")[1])

        local client2, rpc2 = new_client()
        local session2 = assert(client2:create_session({ onElicitationRequest = function() error("closed") end }))
        rpc2:emit(session2.session_id, "elicitation.requested", { requestId = "e2", message = "x" })
        assert.are.same({ action = "cancel" }, rpc2:calls_for("session.ui.handlePendingElicitation")[1].result)
    end)

    it("answers command.execute with handlePendingCommand", function()
        local client, rpc = new_client()
        local context
        local session = assert(client:create_session({ commands = {
            types.CommandDefinition({ name = "deploy", description = "Deploy", handler = function(ctx) context = ctx end }),
            { name = "fail", handler = function() error("deploy failed", 0) end },
        } }))
        local sid = session.session_id
        rpc:emit(sid, "command.execute", { requestId = "c1", command = "/deploy prod", commandName = "deploy", args = "prod" })
        rpc:emit(sid, "command.execute", { requestId = "c2", command = "/fail", commandName = "fail", args = "" })
        rpc:emit(sid, "command.execute", { requestId = "c3", command = "/nope", commandName = "nope", args = "" })
        local answers = rpc:calls_for("session.commands.handlePendingCommand")
        assert.are.equal("prod", context.args)
        assert.are.same({ sessionId = sid, requestId = "c1" }, answers[1])
        assert.are.same({ sessionId = sid, requestId = "c2", error = "deploy failed" }, answers[2])
        assert.are.same({ sessionId = sid, requestId = "c3", error = "Unknown command: nope" }, answers[3])
    end)

    it("answers mcp.oauth_required with session.mcp.oauth.handlePendingRequest", function()
        local client, rpc = new_client()
        local session = assert(client:create_session({ onMcpAuthRequest = function(request)
            if request.serverName == "good" then return "tok" end
            return { kind = "cancelled" }
        end }))
        assert.are.same({ sessionId = session.session_id, eventType = "mcp.oauth_required" },
            rpc:calls_for("session.eventLog.registerInterest")[1])
        rpc:emit(session.session_id, "mcp.oauth_required", { requestId = "m1", serverName = "good", serverUrl = "https://m" })
        rpc:emit(session.session_id, "mcp.oauth_required", { requestId = "m2", serverName = "bad", serverUrl = "https://m" })
        local answers = rpc:calls_for("session.mcp.oauth.handlePendingRequest")
        assert.are.same({ kind = "token", accessToken = "tok" }, answers[1].result)
        assert.are.same({ kind = "cancelled" }, answers[2].result)
    end)
end)

describe("host policy pre-check", function()
    it("configures the pre-check only when the runtime reports the capability", function()
        local client, rpc = new_client()
        rpc.responders["session.permissions.getCapabilities"] = function()
            return { assistedApproval = true, bypassPermissions = true, hostPolicyPreCheck = true }, nil
        end
        local request
        local session = assert(client:create_session({ hostPolicyPreCheck = types.HostPolicyPreCheckOptions({
            policyRevision = 7,
            onRequest = function(req) request = req; return types.HostPolicyPreCheckDecision.DEFER end,
        }) }))
        local methods = {}
        for _, call in ipairs(rpc.calls) do table.insert(methods, call.method) end
        assert.are.same({ "session.create", "session.permissions.getCapabilities", "session.permissions.configure" }, methods)
        assert.are.same({ sessionId = session.session_id, hostPolicyPreCheck = { enabled = true, policyRevision = 7 } },
            rpc:calls_for("session.permissions.configure")[1])

        local handler = rpc.handlers["hostPolicy.preCheck"]
        local result, err = handler({ sessionId = session.session_id, requestId = "h1",
            permissionRequest = { kind = "read" }, promptRequest = { kind = "read" }, policyRevision = 7 })
        assert.is_nil(err)
        assert.are.same({ decision = "defer", policyRevision = 7 }, result)
        assert.are.equal("read", request.permissionRequest.kind)

        local _, unknown = handler({ sessionId = "unknown", requestId = "h2" })
        assert.are.same({ code = -32600, message = "Host policy pre-check owner is unavailable" }, unknown)
        local other = assert(client:create_session({}))
        local _, missing = handler({ sessionId = other.session_id, requestId = "h3" })
        assert.are.same({ code = -32600, message = "Host policy pre-check owner is unavailable" }, missing)

        local client2, rpc2 = new_client()
        rpc2.responders["session.permissions.getCapabilities"] = function()
            return { assistedApproval = true, bypassPermissions = false }, nil
        end
        assert(client2:create_session({ hostPolicyPreCheck = { policyRevision = 0, onRequest = function() return "approve" end } }))
        assert.are.equal(0, #rpc2:calls_for("session.permissions.configure"))
    end)

    it("rejects an invalid policy revision", function()
        local client = new_client()
        local session, err = client:create_session({ hostPolicyPreCheck = { policyRevision = -1, onRequest = function() end } })
        assert.is_nil(session)
        assert.is_truthy(err:find("policyRevision", 1, true))
    end)
end)

describe("server-scoped RPCs and events", function()
    it("sends commands.list with includeUnavailable and contextBoard.getConsolidationPrompt", function()
        local client, rpc = new_client()
        rpc.responders["commands.list"] = function()
            return { commands = { { name = "help", description = "Help", kind = "runtime" } } }, nil
        end
        rpc.responders["contextBoard.getConsolidationPrompt"] = function() return { prompt = "Consolidate." }, nil end

        local list = assert(client:list_commands({ includeUnavailable = true }))
        assert.are.same({ includeUnavailable = true }, rpc:calls_for("commands.list")[1])
        assert.are.equal("help", list.commands[1].name)
        client:list_commands()
        assert.are.equal("{}", cjson.encode(rpc:calls_for("commands.list")[2]))
        assert.are.equal("Consolidate.", client:get_context_board_consolidation_prompt().prompt)
        assert.are.same({}, rpc:calls_for("contextBoard.getConsolidationPrompt")[1])
    end)

    it("exposes occurredAt on events", function()
        local client, rpc = new_client()
        local session = assert(client:create_session({}))
        local events = {}
        session:on(function(event) table.insert(events, event) end)
        rpc:emit(session.session_id, "assistant.message", { content = "hi" },
            { id = "ev-1", timestamp = "2026-11-25T10:00:01Z", occurredAt = "2026-11-25T10:00:00Z" })
        assert.are.equal("2026-11-25T10:00:00Z", events[1].occurredAt)
        assert.are.equal("2026-11-25T10:00:00Z", types.SessionEvent(events[1]).occurredAt)
    end)

    it("stops answering after the session is destroyed", function()
        local client, rpc = new_client()
        local ran = 0
        local session = assert(client:create_session({ tools = { encrypt_tool(function() ran = ran + 1; return "x" end) } }))
        assert(session:destroy())
        rpc:emit(session.session_id, "external_tool.requested", tool_event())
        assert.are.equal(0, ran)
    end)
end)
