# --------------------------------------------------------------------------------------------
#  Copyright (c) Microsoft Corporation. All rights reserved.
# --------------------------------------------------------------------------------------------

using Test

# Load the package from the parent directory
push!(LOAD_PATH, joinpath(@__DIR__, ".."))
using CopilotSDK

@testset "CopilotSDK" begin

    # -- Types -------------------------------------------------------------------

    @testset "Types" begin
        @testset "CopilotClientOptions defaults" begin
            opts = CopilotClientOptions()
            @test opts.cli_path === nothing
            @test opts.cli_url === nothing
            @test opts.use_stdio == true
            @test opts.auto_start == true
            @test opts.port == 0
            @test opts.log_level == LOG_ERROR
            @test isempty(opts.cli_args)
        end

        @testset "CopilotClientOptions keyword construction" begin
            opts = CopilotClientOptions(cli_path="/bin/cli", port=8080, log_level=LOG_DEBUG)
            @test opts.cli_path == "/bin/cli"
            @test opts.port == 8080
            @test opts.log_level == LOG_DEBUG
        end

        @testset "SessionConfig defaults" begin
            cfg = SessionConfig()
            @test cfg.model == "gpt-4"
            @test cfg.streaming == true
            @test cfg.on_event === nothing
            @test cfg.on_permission_request === nothing
            @test isempty(cfg.tools)
        end

        @testset "MessageOptions" begin
            msg = MessageOptions(prompt="hello")
            @test msg.prompt == "hello"
            @test msg.attachments === nothing
            @test msg.mode === nothing
        end

        @testset "SessionEvent construction" begin
            ev = SessionEvent("assistant.message", Dict{String, Any}("content" => "hi"))
            @test ev.type == "assistant.message"
            @test ev.data["content"] == "hi"

            ev2 = SessionEvent("session.idle")
            @test ev2.type == "session.idle"
            @test isempty(ev2.data)
        end

        @testset "SessionEvent from Dict" begin
            d = Dict{String, Any}("type" => "test.event", "data" => Dict{String, Any}("x" => 1))
            ev = SessionEvent(d)
            @test ev.type == "test.event"
            @test ev.data["x"] == 1
        end

        @testset "ToolResult defaults" begin
            tr = ToolResult()
            @test tr.text_result_for_llm == ""
            @test tr.result_type == TOOL_SUCCESS
            @test tr.error === nothing
        end

        @testset "ToolInvocation" begin
            inv = ToolInvocation(session_id="s1", tool_call_id="tc1",
                                tool_name="my_tool", arguments=Dict("a" => 1))
            @test inv.session_id == "s1"
            @test inv.tool_name == "my_tool"
            @test inv.arguments["a"] == 1
        end

        @testset "ServerStatus" begin
            s = ServerStatus("1.0.0", 3, true)
            @test s.version == "1.0.0"
            @test s.protocol_version == 3
            @test s.authenticated == true

            s2 = ServerStatus()
            @test s2.version == ""
            @test s2.protocol_version == 0
        end

        @testset "PermissionRequest from Dict" begin
            d = Dict{String, Any}(
                "permissionId" => "p1",
                "toolName" => "run_cmd",
                "description" => "Run a command",
                "arguments" => Dict{String, Any}("cmd" => "ls"),
            )
            pr = PermissionRequest(d)
            @test pr.permission_id == "p1"
            @test pr.tool_name == "run_cmd"
            @test pr.description == "Run a command"
            @test pr.arguments["cmd"] == "ls"
        end

        @testset "ConnectionState enum" begin
            @test DISCONNECTED isa ConnectionState
            @test CONNECTING isa ConnectionState
            @test CONNECTED isa ConnectionState
            @test CONNECTION_ERROR isa ConnectionState
        end

        @testset "LogLevel strings" begin
            @test LOG_LEVEL_STRINGS[LOG_NONE] == "none"
            @test LOG_LEVEL_STRINGS[LOG_ERROR] == "error"
            @test LOG_LEVEL_STRINGS[LOG_ALL] == "all"
        end

        @testset "ToolResultType strings" begin
            @test TOOL_RESULT_STRINGS[TOOL_SUCCESS] == "success"
            @test TOOL_RESULT_STRINGS[TOOL_FAILURE] == "failure"
            @test TOOL_RESULT_STRINGS[TOOL_TIMEOUT] == "timeout"
        end

        @testset "ModelInfo" begin
            mi = ModelInfo(id="gpt-4", name="GPT-4", vendor="openai",
                           family="gpt", version="4", is_default=true)
            @test mi.id == "gpt-4"
            @test mi.is_default == true
        end

        @testset "SessionMetadata" begin
            sm = SessionMetadata(session_id="abc", title="Test")
            @test sm.session_id == "abc"
            @test sm.title == "Test"
            @test sm.created_at === nothing
        end
    end

    # -- Tools -------------------------------------------------------------------

    @testset "Tools" begin
        @testset "define_tool do-block" begin
            t = define_tool("greet", "Greets user") do inv
                ToolResult(text_result_for_llm="Hello, $(inv.arguments["name"])!")
            end
            @test t isa Tool
            @test t.name == "greet"
            @test t.description == "Greets user"
            @test t.overrides_built_in_tool == false
            @test t.skip_permission == false
        end

        @testset "define_tool positional" begin
            handler(inv) = ToolResult(text_result_for_llm="ok")
            t = define_tool("test_tool", "A test", handler)
            @test t.name == "test_tool"
            inv = ToolInvocation(session_id="s", tool_call_id="tc", tool_name="test_tool")
            result = t.handler(inv)
            @test result.text_result_for_llm == "ok"
        end

        @testset "define_tool with parameters" begin
            params = Dict{String, Any}(
                "type" => "object",
                "properties" => Dict{String, Any}(
                    "name" => Dict{String, Any}("type" => "string"),
                ),
            )
            t = define_tool("p_tool", "with params"; parameters=params) do inv
                ToolResult()
            end
            @test t.parameters !== nothing
            @test t.parameters["type"] == "object"
        end

        @testset "tool_to_wire" begin
            t = Tool(name="wire_test", description="test",
                     handler=inv -> ToolResult(),
                     overrides_built_in_tool=true,
                     skip_permission=true)
            w = tool_to_wire(t)
            @test w["name"] == "wire_test"
            @test w["description"] == "test"
            @test w["overridesBuiltInTool"] == true
            @test w["skipPermission"] == true
            @test !haskey(w, "parameters")
        end

        @testset "tool_to_wire without optional fields" begin
            t = Tool(name="simple", description="simple tool", handler=inv -> ToolResult())
            w = tool_to_wire(t)
            @test w["name"] == "simple"
            @test !haskey(w, "overridesBuiltInTool")
            @test !haskey(w, "skipPermission")
        end
    end

    # -- Client ------------------------------------------------------------------

    @testset "Client" begin
        @testset "CopilotClient default construction" begin
            c = CopilotClient()
            @test c.state == DISCONNECTED
            @test c.rpc === nothing
            @test c.process === nothing
            @test isempty(c.sessions)
        end

        @testset "CopilotClient keyword construction" begin
            c = CopilotClient(log_level=LOG_DEBUG, auto_start=false)
            @test c.options.log_level == LOG_DEBUG
            @test c.options.auto_start == false
        end

        @testset "approve_all and deny_all" begin
            req = PermissionRequest(permission_id="p1", tool_name="t",
                                    description="d", arguments=Dict{String, Any}())
            @test approve_all(req) == "allow"
            @test deny_all(req) == "deny"
        end

        @testset "_parse_url" begin
            host, port = CopilotSDK._parse_url("localhost:3000")
            @test host == "localhost"
            @test port == 3000

            host2, port2 = CopilotSDK._parse_url("http://127.0.0.1:8080")
            @test host2 == "127.0.0.1"
            @test port2 == 8080

            host3, port3 = CopilotSDK._parse_url("9000")
            @test host3 == "127.0.0.1"
            @test port3 == 9000
        end

        @testset "stop! on fresh client is safe" begin
            c = CopilotClient(auto_start=false)
            stop!(c)
            @test c.state == DISCONNECTED
        end
    end

    # -- JSON-RPC ----------------------------------------------------------------

    @testset "JSON-RPC" begin
        @testset "JsonRpcError display" begin
            e = JsonRpcError(-32600, "Invalid request", nothing)
            buf = IOBuffer()
            showerror(buf, e)
            s = String(take!(buf))
            @test contains(s, "-32600")
            @test contains(s, "Invalid request")
        end

        @testset "JsonRpcError with data" begin
            e = JsonRpcError(-32000, "timeout", Dict("detail" => "slow"))
            buf = IOBuffer()
            showerror(buf, e)
            s = String(take!(buf))
            @test contains(s, "timeout")
            @test contains(s, "data=")
        end

        @testset "ProcessExitedError display" begin
            e = ProcessExitedError("gone")
            buf = IOBuffer()
            showerror(buf, e)
            s = String(take!(buf))
            @test contains(s, "gone")
        end

        @testset "timedwait success" begin
            result = CopilotSDK.timedwait(1.0) do
                true
            end
            @test result === :ok
        end

        @testset "timedwait timeout" begin
            result = CopilotSDK.timedwait(0.05) do
                false
            end
            @test result === :timed_out
        end

        @testset "reader stops at the end of the stream" begin
            output = Base.BufferStream()
            write(output, "Content-Length: 2\r\n\r\n{}Content-Length: 10\r\n\r\n{}")
            close(output)
            rpc = CopilotSDK.JsonRpcClient(CopilotSDK._NullProcess(), IOBuffer(), output)
            @test CopilotSDK._read_message(rpc) == Dict{String, Any}()
            # A truncated body, then the end of the stream (where readline returns "" without
            # waiting): both end the reader instead of spinning
            @test_throws EOFError CopilotSDK._read_message(rpc)
            @test_throws EOFError CopilotSDK._read_message(rpc)
        end
    end

    # -- Session -----------------------------------------------------------------

    @testset "Session" begin
        @testset "session event emission" begin
            # We cannot create a real session without a server, but we can test
            # the emission machinery with a mock.
            events_received = SessionEvent[]

            # Build a minimal mock RPC client
            mock_rpc = nothing  # We just test _emit directly

            cfg = SessionConfig(model="gpt-4")
            # We need a real CopilotSession, but its constructor needs an RPC.
            # Instead, test emission logic via the public on() + _emit pattern:

            # Since we cannot easily construct a CopilotSession without an RPC,
            # test the listener logic at the type level:
            listeners = Function[]
            push!(listeners, ev -> push!(events_received, ev))
            ev = SessionEvent("test.event", Dict{String, Any}("val" => 42))
            for h in listeners
                h(ev)
            end
            @test length(events_received) == 1
            @test events_received[1].type == "test.event"
        end
    end

    # -- SDK protocol 4 -------------------------------------------------------------

    @testset "SDK protocol 4" begin
        @testset "protocol version" begin
            @test CopilotSDK.SDK_PROTOCOL_VERSION == 4
            @test CopilotSDK.MIN_PROTOCOL_VERSION == 4
        end

        @testset "group_session_params" begin
            flat = Dict{String, Any}("model" => "m", "streaming" => true, "requestPermission" => true,
                "tools" => Any[Dict{String, Any}("name" => "t")], "hooks" => true, "disableResume" => true)
            @test group_session_params(flat, true) == Dict{String, Any}(
                "model" => "m",
                "events" => Dict{String, Any}("streaming" => true),
                "permissions" => Dict{String, Any}("request" => true),
                "tools" => Dict{String, Any}("definitions" => Any[Dict{String, Any}("name" => "t")]),
                "hooks" => Dict{String, Any}("hasHandlers" => true),
                "suppressResumeEvent" => true,
            )

            flat = Dict{String, Any}("trustWorkingDirectory" => "session", "openCanvases" => Any[],
                "customKey" => 1, "agent" => nothing, "mcpServers" => Dict{String, Any}(),
                "defaultProvider" => missing)
            created = group_session_params(flat, false)
            @test created["filesystem"] == Dict{String, Any}("trustWorkingDirectory" => "session")
            @test !haskey(created, "canvases")
            @test created["customKey"] == 1
            @test !haskey(created, "agents")
            @test created["mcp"]["envValueMode"] == "direct"
            @test created["inference"]["defaultProvider"] === nothing
            resumed = group_session_params(flat, true)
            @test !haskey(resumed, "filesystem")
            @test resumed["canvases"] == Dict{String, Any}("open" => Any[])
        end

        @testset "legacy provider" begin
            flat = Dict{String, Any}("model" => "m1", "provider" => Dict{String, Any}(
                "type" => "openai", "baseUrl" => "https://b", "maxOutputTokens" => 10))
            p = group_session_params(flat)
            @test p["inference"]["providers"] == Any[Dict{String, Any}(
                "name" => "default", "type" => "openai", "baseUrl" => "https://b")]
            @test p["inference"]["defaultProvider"] == "default"
            @test p["inference"]["models"] == Any[Dict{String, Any}(
                "provider" => "default", "id" => "m1", "maxOutputTokens" => 10)]
            @test p["github"]["capi"] == Dict{String, Any}("enabled" => false)
            @test !haskey(p, "provider")

            flat["providers"] = Any[Dict{String, Any}("name" => "azure", "baseUrl" => "https://x")]
            p = group_session_params(flat)
            @test p["inference"]["providers"] == flat["providers"]
            @test !haskey(p, "github")
        end

        @testset "client mode" begin
            @test CopilotClient().options.mode == CLIENT_MODE_CODING_AGENT
            @test CopilotClient(mode="copilot-cli").options.mode == CLIENT_MODE_CODING_AGENT
            @test_throws ArgumentError CopilotClient(mode="bogus")

            c = CopilotClient(mode=CLIENT_MODE_EMPTY)
            @test_throws ArgumentError CopilotSDK._require_available_tools(c, SessionConfig())
            cfg = SessionConfig(available_tools=["view"], memory=CopilotSDK.MemoryConfiguration(enabled=true))
            p = CopilotSDK._session_wire_params(c,
                CopilotSDK._session_flat_params(c, cfg; resume=false), false)
            @test p["tools"]["availableTools"] == ["view"]
            @test p["state"]["memory"] == Dict{String, Any}("enabled" => true)
            @test p["state"]["enableCrossSessionStore"] == false
            @test p["github"]["telemetryEnabled"] == false
        end

        @testset "server requests" begin
            rpc = CopilotSDK.JsonRpcClient(nothing, IOBuffer(), IOBuffer())
            c = CopilotClient(network=NetworkConfig(
                authenticate_basic = req -> (username="u", password="p", other="x")))
            cfg = SessionConfig(on_shell_authentication_request = req -> (action="accept", value="pw"))
            c.sessions["s1"] = CopilotSession("s1", rpc, cfg)
            request = Dict{String, Any}("sessionId" => "s1", "requestId" => "r1", "program" => "sudo",
                "prompt" => "Password:", "inputKind" => "secret", "command" => "sudo ls", "cwd" => "/")
            @test CopilotSDK._handle_shell_authentication(c, request) ==
                Dict{String, Any}("action" => "accept", "value" => "pw")
            request["inputKind"] = "bogus"
            @test CopilotSDK._handle_shell_authentication(c, request) ==
                Dict{String, Any}("action" => "cancel")
            @test CopilotSDK._handle_network_request(c, :authenticate_basic,
                Dict{String, Any}("proxy" => "p")) == Dict{String, Any}("username" => "u", "password" => "p")

            err = JsonRpcError(-32603, "denied", Dict{String, Any}("policyHelperFailure" =>
                Dict{String, Any}("category" => "c", "failureMode" => "f", "message" => "m",
                    "previousPolicyRetained" => true, "reason" => "r")))
            failure = policy_helper_failure(err)
            @test failure.category == "c" && failure.previous_policy_retained
            @test policy_helper_failure(JsonRpcError(-1, "x", nothing)) === nothing
        end

        @testset "permission requests" begin
            req = CopilotSDK._permission_request_from_event(Dict{String, Any}("requestId" => "r1",
                "permissionRequest" => Dict{String, Any}("kind" => "write", "toolCallId" => "tc1",
                    "intention" => "Edit file")))
            @test (req.permission_id, req.kind, req.tool_call_id) == ("r1", "write", "tc1")
            @test req.tool_name == "write" && req.description == "Edit file"
            @test CopilotSDK._permission_decision_wire(approve_all(req)) == Dict{String, Any}("kind" => "approve-once")
            @test CopilotSDK._permission_decision_wire(false) == Dict{String, Any}("kind" => "reject")
            @test CopilotSDK._permission_decision_wire(nothing) == Dict{String, Any}("kind" => "user-not-available")
            @test CopilotSDK._permission_decision_wire("no-result") === nothing
            @test CopilotSDK._permission_decision_wire((kind="reject", feedback="no")) ==
                Dict{String, Any}("kind" => "reject", "feedback" => "no")
            p = CopilotSDK._session_flat_params(CopilotClient(),
                SessionConfig(on_permission_request=approve_all); resume=false)
            @test group_session_params(p)["permissions"] == Dict{String, Any}("request" => true)
        end

        @testset "user input requests" begin
            rpc = CopilotSDK.JsonRpcClient(nothing, IOBuffer(), IOBuffer())
            c = CopilotClient()
            received = Ref{Any}(nothing)
            cfg = SessionConfig(on_user_input_request = req -> begin
                received[] = req
                UserInputResponse(answer = "", was_freeform = true, attachments = [UserInputImageAttachment(
                    data = "aGk=", mime_type = "image/png", display_name = "shot.png")])
            end)
            c.sessions["s1"] = CopilotSession("s1", rpc, cfg)
            params = Dict{String, Any}("sessionId" => "s1", "question" => "Screenshot?",
                "requestId" => "ui-1", "_meta" => Dict{String, Any}("k" => "v"),
                "imageAttachmentConstraints" => Dict{String, Any}("allowedMimeTypes" => Any["image/png"],
                    "maxBytesPerImage" => 1048576, "maxCount" => 2))
            @test CopilotSDK._handle_user_input_request(c, params) == Dict{String, Any}(
                "answer" => "", "wasFreeform" => true, "attachments" => Any[Dict{String, Any}(
                    "type" => "image", "data" => "aGk=", "mimeType" => "image/png", "displayName" => "shot.png")])
            req = received[]
            @test (req.session_id, req.question, req.request_id, req.allow_freeform) ==
                ("s1", "Screenshot?", "ui-1", true)
            @test req.meta == Dict{String, Any}("k" => "v")
            @test req.image_attachment_constraints.allowed_mime_types == ["image/png"]
            @test req.image_attachment_constraints.max_bytes_per_image == 1048576
            @test CopilotSDK._user_input_response_wire(UserInputResponse(answer = "yes")) ==
                Dict{String, Any}("answer" => "yes", "wasFreeform" => false)
            p = CopilotSDK._session_flat_params(c, cfg; resume=false)
            @test group_session_params(p)["interaction"] == Dict{String, Any}("requestUserInput" => true)
        end

        @testset "MCP secrets and extension approvals" begin
            # Run f(client) against an in-memory transport that answers its single request with
            # `result`; returns f's value and the request's method and params.
            function mock_request(f, result)
                input = IOBuffer()
                rpc = CopilotSDK.JsonRpcClient(nothing, input, IOBuffer())
                c = CopilotClient()
                c.rpc = rpc
                c.state = CONNECTED
                @async begin
                    deadline = time() + 10
                    while isempty(rpc.pending) && time() < deadline
                        sleep(0.01)
                    end
                    isempty(rpc.pending) || put!(first(values(rpc.pending)), result)
                end
                value = f(c)
                body = split(String(take!(input)), "\r\n\r\n"; limit=2)[2]
                msg = CopilotSDK.JSON3.read(String(body), Dict{String, Any})
                return value, msg["method"], msg["params"]
            end

            saved, method, params = mock_request(Dict{String, Any}("usedKeychain" => true)) do c
                mcp_secrets_save(c, "my-token", "s3cret"; config_dir="/cfg")
            end
            @test method == "mcp.secrets.save"
            @test params == Dict{String, Any}("secretId" => "my-token", "value" => "s3cret", "configDir" => "/cfg")
            @test saved.used_keychain

            _, method, params = mock_request(nothing) do c
                mcp_secrets_delete_server(c, "my-server")
            end
            @test (method, params) == ("mcp.secrets.deleteServer", Dict{String, Any}("serverName" => "my-server"))

            revoked, method, params = mock_request(Dict{String, Any}("revoked" => true)) do c
                extension_approvals_revoke(c, "plugin:p:e", "key-1"; session_id="s1")
            end
            @test method == "permissions.extensionApprovals.revoke"
            @test params == Dict{String, Any}("extensionName" => "plugin:p:e",
                "installationKey" => "key-1", "sessionId" => "s1")
            @test revoked.revoked

            approval = Dict{String, Any}("extensionName" => "plugin:p:e", "pluginName" => "p",
                "capabilities" => Any["network"], "grantedAt" => "2026-11-24T00:00:00Z",
                "installationKey" => "key-1")
            listed, method, params = mock_request(Dict{String, Any}("approvals" => Any[approval])) do c
                extension_approvals_list(c)
            end
            @test (method, params) == ("permissions.extensionApprovals.list", Dict{String, Any}())
            @test listed.approvals[1].capabilities == ["network"]
            @test listed.approvals[1].installation_label === nothing
        end
    end

    # -- SDK protocol 4 event dispatch and v3.2 features ---------------------------

    @testset "Protocol 4 event dispatch (v3.2)" begin
        JSON3 = CopilotSDK.JSON3

        write_frame(io, msg) = (body = JSON3.write(msg);
            write(io, "Content-Length: $(sizeof(body))\r\n\r\n", body))
        function read_frame(io)
            len = -1
            while true
                eof(io) && return nothing
                line = readline(io)
                if startswith(line, "Content-Length:")
                    len = parse(Int, strip(line[16:end]))
                elseif isempty(line) && len >= 0
                    break
                end
            end
            return JSON3.read(String(read(io, len)), Dict{String, Any})
        end

        # An in-memory CLI: `responder(method, params, to_client)` answers each client request
        # (a result, a JsonRpcError, or :noreply); every client message is recorded in `sent`.
        function mock_client(responder)
            to_client = Base.BufferStream()
            from_client = Base.BufferStream()
            rpc = CopilotSDK.JsonRpcClient(CopilotSDK._NullProcess(), from_client, to_client)
            sent = Dict{String, Any}[]
            CopilotSDK.start!(rpc)
            @async while true
                msg = read_frame(from_client)
                msg === nothing && break
                push!(sent, msg)
                (haskey(msg, "method") && haskey(msg, "id")) || continue
                reply = responder(msg["method"], get(msg, "params", nothing), to_client)
                reply === :noreply && continue
                frame = Dict{String, Any}("jsonrpc" => "2.0", "id" => msg["id"])
                if reply isa JsonRpcError
                    frame["error"] = Dict{String, Any}("code" => reply.code, "message" => reply.message)
                else
                    frame["result"] = reply
                end
                write_frame(to_client, frame)
            end
            c = CopilotClient()
            c.rpc = rpc
            c.state = CONNECTED
            CopilotSDK._register_client_handlers!(c)
            return c, to_client, sent
        end
        default_responder(method, params, io) = Dict{String, Any}("success" => true)
        emit(io, sid, type, data; extra...) = write_frame(io, Dict{String, Any}("jsonrpc" => "2.0",
            "method" => "session.event", "params" => Dict{String, Any}("sessionId" => sid,
                "event" => merge(Dict{String, Any}("type" => type, "data" => data, "id" => "e1",
                    "timestamp" => "2026-11-25T00:00:00Z"), Dict{String, Any}(String(k) => v for (k, v) in extra)))))
        calls(sent, method) = [m["params"] for m in sent if get(m, "method", nothing) == method]
        # Generous: the first run of each dispatch path includes compilation
        wait_for(cond) = CopilotSDK.timedwait(cond, 60) === :ok
        function add_session!(c, config; sid="s1")
            s = CopilotSession(sid, c.rpc, config)
            c.sessions[sid] = s
            return s
        end

        @testset "custom tools answer external_tool.requested with handlePendingToolCall" begin
            c, io, sent = mock_client(default_responder)
            seen = Ref{Any}(nothing)
            echo = define_tool("echo", "Echo") do inv
                seen[] = inv
                "echo:" * inv.arguments["text"]
            end
            boom = define_tool("boom", "Fails") do inv
                error("kaboom")
            end
            add_session!(c, SessionConfig(tools=[echo, boom]))
            emit(io, "s1", "external_tool.requested", Dict{String, Any}("requestId" => "r1",
                "sessionId" => "s1", "toolCallId" => "tc1", "toolName" => "echo",
                "arguments" => Dict{String, Any}("text" => "hi")))
            @test wait_for(() -> !isempty(calls(sent, "session.tools.handlePendingToolCall")))
            @test calls(sent, "session.tools.handlePendingToolCall")[1] ==
                Dict{String, Any}("sessionId" => "s1", "requestId" => "r1", "result" => "echo:hi")
            @test (seen[].request_id, seen[].tool_call_id, seen[].session_id) == ("r1", "tc1", "s1")

            emit(io, "s1", "external_tool.requested", Dict{String, Any}("requestId" => "r2",
                "toolCallId" => "tc2", "toolName" => "boom", "arguments" => Dict{String, Any}()))
            @test wait_for(() -> length(calls(sent, "session.tools.handlePendingToolCall")) == 2)
            failed = calls(sent, "session.tools.handlePendingToolCall")[2]
            @test failed["requestId"] == "r2" && !haskey(failed, "result")
            @test occursin("kaboom", failed["error"])

            # Tools owned by another connection, or declared without a handler, are not answered
            emit(io, "s1", "external_tool.requested", Dict{String, Any}("requestId" => "r3",
                "toolCallId" => "tc3", "toolName" => "not_mine", "arguments" => Dict{String, Any}()))
            emit(io, "s1", "external_tool.requested", Dict{String, Any}("requestId" => "r4",
                "toolCallId" => "tc4", "toolName" => "echo", "hasHandler" => false,
                "arguments" => Dict{String, Any}("text" => "x")))
            sleep(0.5)
            @test length(calls(sent, "session.tools.handlePendingToolCall")) == 2

            p = group_session_params(CopilotSDK._session_flat_params(c, SessionConfig(tools=[echo]); resume=false))
            @test p["tools"]["definitions"][1]["hasHandler"] == true
            CopilotSDK.stop!(c.rpc)
        end

        @testset "external_tool.completed and success:false" begin
            # The runtime confirms the answer (external_tool.completed) before the RPC response and
            # another connection answered first ({"success": false}): neither breaks the answer.
            responder = function (method, params, io)
                if method == "session.tools.handlePendingToolCall"
                    emit(io, "s1", "external_tool.completed", Dict{String, Any}("requestId" => params["requestId"]))
                    return Dict{String, Any}("success" => false)
                end
                return Dict{String, Any}("success" => true)
            end
            c, io, sent = mock_client(responder)
            runs = Ref(0)
            release = Channel{Nothing}(1)
            slow = define_tool("slow", "Slow") do inv
                runs[] += 1
                inv.request_id == "r2" && take!(release)
                "done"
            end
            s = add_session!(c, SessionConfig(tools=[slow]))
            emit(io, "s1", "external_tool.requested", Dict{String, Any}("requestId" => "r1",
                "toolCallId" => "tc1", "toolName" => "slow", "arguments" => Dict{String, Any}()))
            @test wait_for(() -> length(calls(sent, "session.tools.handlePendingToolCall")) == 1)
            sleep(0.3)
            @test isempty(s.pending_tools)

            # A request completed elsewhere while its handler runs is not answered; a duplicate
            # event for a running request does not run the handler again.
            emit(io, "s1", "external_tool.requested", Dict{String, Any}("requestId" => "r2",
                "toolCallId" => "tc2", "toolName" => "slow", "arguments" => Dict{String, Any}()))
            @test wait_for(() -> runs[] == 2)
            emit(io, "s1", "external_tool.requested", Dict{String, Any}("requestId" => "r2",
                "toolCallId" => "tc2", "toolName" => "slow", "arguments" => Dict{String, Any}()))
            emit(io, "s1", "external_tool.completed", Dict{String, Any}("requestId" => "r2"))
            @test wait_for(() -> isempty(s.pending_tools))
            put!(release, nothing)
            sleep(0.5)
            @test runs[] == 2
            @test length(calls(sent, "session.tools.handlePendingToolCall")) == 1
            CopilotSDK.stop!(c.rpc)
        end

        @testset "tool progress" begin
            responder = function (method, params, io)
                method == "session.tools.reportProgress" &&
                    return JsonRpcError(-32601, "Unhandled method session.tools.reportProgress", nothing)
                return Dict{String, Any}("success" => true)
            end
            c, io, sent = mock_client(responder)
            kept = Ref{Any}(nothing)
            progress = define_tool("progress", "Reports progress") do inv
                kept[] = inv
                report_progress(inv, "encrypting")
                "HELLO"
            end
            add_session!(c, SessionConfig(tools=[progress]))
            emit(io, "s1", "external_tool.requested", Dict{String, Any}("requestId" => "r1",
                "toolCallId" => "tc1", "toolName" => "progress", "arguments" => Dict{String, Any}()))
            @test wait_for(() -> !isempty(calls(sent, "session.tools.handlePendingToolCall")))
            @test calls(sent, "session.tools.reportProgress") == [Dict{String, Any}(
                "sessionId" => "s1", "requestId" => "r1", "message" => "encrypting")]
            # The failing report did not fail the call
            @test calls(sent, "session.tools.handlePendingToolCall")[1]["result"] == "HELLO"
            # A retained invocation reports nothing after the handler returned
            report_progress(kept[], "late")
            sleep(0.3)
            @test length(calls(sent, "session.tools.reportProgress")) == 1
            # Outside a tool call (no reporter) reporting does nothing
            @test report_progress(ToolInvocation(session_id="s1"), "x") === nothing
            CopilotSDK.stop!(c.rpc)
        end

        @testset "permissions answer permission.requested" begin
            c, io, sent = mock_client(default_responder)
            decisions = Dict{String, Any}("p1" => "approved", "p2" => "denied-interactively-by-user",
                "p3" => (kind="denied-by-rules",), "p4" => (kind="reject", feedback="Not now"),
                "p6" => "approve-for-session", "p7" => "no-result")
            seen = PermissionRequest[]
            handler = function (req)
                push!(seen, req)
                req.permission_id == "p5" && error("handler failed")
                return decisions[req.permission_id]
            end
            add_session!(c, SessionConfig(on_permission_request=handler))
            for id in ("p1", "p2", "p3", "p4", "p5", "p6", "p7")
                emit(io, "s1", "permission.requested", Dict{String, Any}("requestId" => id,
                    "permissionRequest" => Dict{String, Any}("kind" => "custom-tool", "toolName" => "t",
                        "toolCallId" => "tc"), "promptRequest" => Dict{String, Any}("kind" => "custom-tool"),
                    "agentMode" => "interactive", "permissionMode" => "manual"))
            end
            emit(io, "s1", "permission.requested", Dict{String, Any}("requestId" => "p8",
                "resolvedByHook" => true, "permissionRequest" => Dict{String, Any}("kind" => "read")))
            @test wait_for(() -> length(calls(sent, "session.permissions.handlePendingPermissionRequest")) == 6)
            sleep(0.3)
            answers = Dict(p["requestId"] => p["result"] for p in
                calls(sent, "session.permissions.handlePendingPermissionRequest"))
            @test answers["p1"] == Dict{String, Any}("kind" => "approve-once")
            @test answers["p2"] == Dict{String, Any}("kind" => "reject")
            @test answers["p3"] == Dict{String, Any}("kind" => "reject")
            @test answers["p4"] == Dict{String, Any}("kind" => "reject", "feedback" => "Not now")
            @test answers["p5"] == Dict{String, Any}("kind" => "user-not-available")
            @test answers["p6"] == Dict{String, Any}("kind" => "approve-for-session")
            @test !haskey(answers, "p7") && !haskey(answers, "p8")
            @test length(seen) == 7
            @test (seen[1].session_id, seen[1].kind, seen[1].agent_mode, seen[1].permission_mode) ==
                ("s1", "custom-tool", "interactive", "manual")
            @test seen[1].prompt_request == Dict{String, Any}("kind" => "custom-tool")
            @test CopilotSDK._permission_decision_wire(CopilotSDK.PermissionResponse(allowed=false, reason="no")) ==
                Dict{String, Any}("kind" => "reject", "feedback" => "no")
            p = group_session_params(CopilotSDK._session_flat_params(c,
                SessionConfig(on_permission_request=approve_all); resume=true))
            @test p["permissions"]["request"] == true
            CopilotSDK.stop!(c.rpc)
        end

        @testset "elicitation, commands, and MCP OAuth events" begin
            c, io, sent = mock_client(default_responder)
            contexts = Any[]
            elicit = function (ctx)
                push!(contexts, ctx)
                ctx.request_id == "el2" && error("no UI")
                ElicitationResult(action="accept", content=Dict{String, Any}("name" => "Ada"),
                    meta=Dict{String, Any}("k" => "v"))
            end
            ran = CommandContext[]
            commands = [
                CommandDefinition(name="deploy", description="Deploy", handler=ctx -> push!(ran, ctx)),
                CommandDefinition(name="fail", description="Fails", handler=ctx -> error("deploy failed")),
                CommandDefinition("legacy", "No handler"),
            ]
            auth = req -> (access_token="tok", token_type="Bearer", expires_in=60)
            cfg = SessionConfig(on_elicitation_request=elicit, commands=commands, on_mcp_auth_request=auth)
            add_session!(c, cfg)
            emit(io, "s1", "elicitation.requested", Dict{String, Any}("requestId" => "el1",
                "message" => "Name?", "requestedSchema" => Dict{String, Any}("type" => "object"),
                "mode" => "form", "_meta" => Dict{String, Any}("m" => 1)))
            emit(io, "s1", "elicitation.requested", Dict{String, Any}("requestId" => "el2", "message" => "x"))
            emit(io, "s1", "command.execute", Dict{String, Any}("requestId" => "c1",
                "command" => "/deploy prod", "commandName" => "deploy", "args" => "prod"))
            emit(io, "s1", "command.execute", Dict{String, Any}("requestId" => "c2",
                "command" => "/fail", "commandName" => "fail", "args" => ""))
            emit(io, "s1", "command.execute", Dict{String, Any}("requestId" => "c3",
                "command" => "/legacy", "commandName" => "legacy", "args" => ""))
            emit(io, "s1", "mcp.oauth_required", Dict{String, Any}("requestId" => "o1",
                "serverName" => "srv", "serverUrl" => "https://mcp.example"))
            @test wait_for(() -> length(calls(sent, "session.ui.handlePendingElicitation")) == 2 &&
                length(calls(sent, "session.commands.handlePendingCommand")) == 3 &&
                length(calls(sent, "session.mcp.oauth.handlePendingRequest")) == 1)
            elicitations = Dict(p["requestId"] => p for p in calls(sent, "session.ui.handlePendingElicitation"))
            @test elicitations["el1"] == Dict{String, Any}("sessionId" => "s1", "requestId" => "el1",
                "result" => Dict{String, Any}("action" => "accept",
                    "content" => Dict{String, Any}("name" => "Ada"), "_meta" => Dict{String, Any}("k" => "v")))
            @test elicitations["el2"]["result"] == Dict{String, Any}("action" => "cancel")
            first_ctx = only(filter(x -> x.request_id == "el1", contexts))
            @test (first_ctx.message, first_ctx.mode, first_ctx.meta) == ("Name?", "form", Dict{String, Any}("m" => 1))
            commands_sent = Dict(p["requestId"] => p for p in calls(sent, "session.commands.handlePendingCommand"))
            @test commands_sent["c1"] == Dict{String, Any}("sessionId" => "s1", "requestId" => "c1")
            @test commands_sent["c2"]["error"] == "deploy failed"
            @test commands_sent["c3"]["error"] == "Unknown command: legacy"
            @test (ran[1].command, ran[1].command_name, ran[1].args) == ("/deploy prod", "deploy", "prod")
            @test calls(sent, "session.mcp.oauth.handlePendingRequest")[1] == Dict{String, Any}(
                "sessionId" => "s1", "requestId" => "o1", "result" => Dict{String, Any}(
                    "kind" => "token", "accessToken" => "tok", "tokenType" => "Bearer", "expiresIn" => 60))
            @test CopilotSDK._mcp_auth_response_wire((kind="runtimeRefresh",), false) ==
                Dict{String, Any}("kind" => "cancelled")
            p = group_session_params(CopilotSDK._session_flat_params(c, cfg; resume=false))
            @test p["interaction"]["requestElicitation"] == true
            @test p["interaction"]["commands"] == Any[
                Dict{String, Any}("name" => "deploy", "description" => "Deploy"),
                Dict{String, Any}("name" => "fail", "description" => "Fails"),
                Dict{String, Any}("name" => "legacy", "description" => "No handler")]
            CopilotSDK.stop!(c.rpc)
        end

        @testset "host policy pre-check" begin
            capability = Ref(true)
            responder = function (method, params, io)
                method == "session.create" && return Dict{String, Any}("sessionId" => "s1")
                method == "session.resume" && return Dict{String, Any}("sessionId" => params["sessionId"])
                method == "session.permissions.getCapabilities" && return Dict{String, Any}(
                    "assistedApproval" => true, "bypassPermissions" => true, "hostPolicyPreCheck" => capability[])
                return Dict{String, Any}("success" => true)
            end
            c, io, sent = mock_client(responder)
            requests = HostPolicyPreCheckRequest[]
            options = HostPolicyPreCheckOptions(policy_revision=3, on_request=req -> begin
                push!(requests, req)
                HostPolicyPreCheckResult(decision=HOST_POLICY_PRE_CHECK_APPROVE, policy_revision=req.policy_revision)
            end)
            session = create_session(c, SessionConfig(host_policy_pre_check=options))
            methods = [m["method"] for m in sent if haskey(m, "method")]
            @test methods == ["session.create", "session.permissions.getCapabilities", "session.permissions.configure"]
            @test calls(sent, "session.permissions.configure")[1] == Dict{String, Any}("sessionId" => "s1",
                "hostPolicyPreCheck" => Dict{String, Any}("enabled" => true, "policyRevision" => 3))
            @test !haskey(calls(sent, "session.create")[1], "hostPolicyPreCheck")

            write_frame(io, Dict{String, Any}("jsonrpc" => "2.0", "id" => "hp1", "method" => "hostPolicy.preCheck",
                "params" => Dict{String, Any}("sessionId" => "s1", "requestId" => "r1",
                    "permissionRequest" => Dict{String, Any}("kind" => "read"),
                    "promptRequest" => Dict{String, Any}("kind" => "read"), "policyRevision" => 3)))
            write_frame(io, Dict{String, Any}("jsonrpc" => "2.0", "id" => "hp2", "method" => "hostPolicy.preCheck",
                "params" => Dict{String, Any}("sessionId" => "other", "requestId" => "r2",
                    "permissionRequest" => Dict{String, Any}(), "promptRequest" => Dict{String, Any}(),
                    "policyRevision" => 3)))
            response(id) = (i = findfirst(m -> get(m, "id", nothing) == id && !haskey(m, "method"), sent);
                i === nothing ? nothing : sent[i])
            @test wait_for(() -> response("hp1") !== nothing && response("hp2") !== nothing)
            @test response("hp1")["result"] == Dict{String, Any}("decision" => "approve", "policyRevision" => 3)
            @test response("hp2")["error"]["code"] == -32600
            @test response("hp2")["error"]["message"] == "Host policy pre-check owner is unavailable"
            @test requests[1].permission_request == Dict{String, Any}("kind" => "read")

            # No configure call when the runtime does not report the capability
            capability[] = false
            empty!(sent)
            resume_session(c, "s2", SessionConfig(host_policy_pre_check=options))
            @test [m["method"] for m in sent if haskey(m, "method")] ==
                ["session.resume", "session.permissions.getCapabilities"]
            # A session without a pre-check handler answers -32600
            add_session!(c, SessionConfig(); sid="s3")
            write_frame(io, Dict{String, Any}("jsonrpc" => "2.0", "id" => "hp3", "method" => "hostPolicy.preCheck",
                "params" => Dict{String, Any}("sessionId" => "s3", "requestId" => "r3",
                    "permissionRequest" => Dict{String, Any}(), "promptRequest" => Dict{String, Any}(),
                    "policyRevision" => 1)))
            @test wait_for(() -> response("hp3") !== nothing)
            @test response("hp3")["error"]["code"] == -32600
            CopilotSDK.stop!(c.rpc)
        end

        @testset "MCP OAuth interest, session payload options, and server RPCs" begin
            responder = function (method, params, io)
                method == "session.create" && return Dict{String, Any}("sessionId" => "s1")
                method == "commands.list" && return Dict{String, Any}("commands" => Any[Dict{String, Any}(
                    "name" => "help", "description" => "Help", "kind" => "builtin",
                    "allowDuringAgentExecution" => true)])
                method == "contextBoard.getConsolidationPrompt" && return Dict{String, Any}("prompt" => "Consolidate")
                return Dict{String, Any}("success" => true)
            end
            c, io, sent = mock_client(responder)
            create_session(c, SessionConfig(on_mcp_auth_request=req -> nothing,
                extension_sources=ExtensionSources(plugins=false), extension_paths=String[]))
            created = calls(sent, "session.create")[1]
            @test created["extensionSources"] == Dict{String, Any}("plugins" => false)
            @test created["extensionPaths"] == Any[]
            @test calls(sent, "session.eventLog.registerInterest")[1] ==
                Dict{String, Any}("sessionId" => "s1", "eventType" => "mcp.oauth_required")
            flat = CopilotSDK._session_flat_params(c, SessionConfig(); resume=true)
            @test !haskey(flat, "extensionSources") && !haskey(flat, "extensionPaths")
            flat = CopilotSDK._session_flat_params(c, SessionConfig(
                extension_sources=ExtensionSources(user=true, project=false),
                extension_paths=["./ext/extension.mjs"]); resume=true)
            @test group_session_params(flat, true)["extensionSources"] ==
                Dict{String, Any}("user" => true, "project" => false)
            @test group_session_params(flat, true)["extensionPaths"] == ["./ext/extension.mjs"]

            local_server = McpServerConfig(command="node", args=["s.js"], defer_tools=MCP_DEFER_TOOLS_NEVER)
            remote = McpServerConfig(type=CopilotSDK.MCP_HTTP, url="https://x", defer_tools=MCP_DEFER_TOOLS_AUTO)
            @test CopilotSDK._mcp_server_wire(local_server)["deferTools"] == "never"
            @test CopilotSDK._mcp_server_wire(remote)["deferTools"] == "auto"
            @test !haskey(CopilotSDK._mcp_server_wire(McpServerConfig(command="n")), "deferTools")
            @test McpServerConfig(CopilotSDK.MCP_STDIO, "n", String[], nothing, nothing, nothing, ["*"]).defer_tools === nothing

            catalog = list_commands(c; include_unavailable=true)
            @test calls(sent, "commands.list")[end] == Dict{String, Any}("includeUnavailable" => true)
            @test catalog["commands"][1]["name"] == "help"
            list_commands(c)
            @test calls(sent, "commands.list")[end] == Dict{String, Any}()
            @test get_context_board_consolidation_prompt(c) == "Consolidate"
            @test calls(sent, "contextBoard.getConsolidationPrompt")[1] == Dict{String, Any}()
            CopilotSDK.stop!(c.rpc)
        end

        @testset "event occurredAt" begin
            event = CopilotSDK._session_event_from_wire(Dict{String, Any}("type" => "assistant.message",
                "data" => Dict{String, Any}(), "id" => "e1", "timestamp" => "2026-11-25T10:00:01Z",
                "occurredAt" => "2026-11-25T10:00:00Z"))
            @test event.occurred_at == "2026-11-25T10:00:00Z"
            @test CopilotSDK._session_event_from_wire(Dict{String, Any}("type" => "x")).occurred_at === nothing
            @test SessionEvent("x", Dict{String, Any}(), "", "", nothing, nothing, nothing).occurred_at === nothing
        end
    end

    # -- Module exports ----------------------------------------------------------

    @testset "Module exports" begin
        @test isdefined(CopilotSDK, :CopilotClient)
        @test isdefined(CopilotSDK, :CopilotSession)
        @test isdefined(CopilotSDK, :SessionConfig)
        @test isdefined(CopilotSDK, :MessageOptions)
        @test isdefined(CopilotSDK, :Tool)
        @test isdefined(CopilotSDK, :ToolResult)
        @test isdefined(CopilotSDK, :define_tool)
        @test isdefined(CopilotSDK, :approve_all)
        @test isdefined(CopilotSDK, :deny_all)
        @test isdefined(CopilotSDK, :start!)
        @test isdefined(CopilotSDK, :stop!)
        @test isdefined(CopilotSDK, :create_session)
        @test isdefined(CopilotSDK, :send)
        @test isdefined(CopilotSDK, :send_and_wait)
        @test isdefined(CopilotSDK, :disconnect)
        @test isdefined(CopilotSDK, :get_status)
        @test isdefined(CopilotSDK, :get_models)
        @test isdefined(CopilotSDK, :tool_to_wire)
    end

end  # top-level testset
