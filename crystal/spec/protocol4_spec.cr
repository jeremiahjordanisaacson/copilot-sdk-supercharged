# Copyright (c) Microsoft Corporation. All rights reserved.

require "./spec_helper"

# Protocol 4 event-path dispatch and the v3.2 RPCs, exercised end to end
# against FakeCli (spec_helper.cr) through the public client API.

ENCRYPT_SCHEMA = JSON.parse(%({"type":"object","properties":{"input":{"type":"string"}},"required":["input"]}))

private def start_client(fake : FakeCli,
                         options : CopilotSDK::CopilotClientOptions = CopilotSDK::CopilotClientOptions.new) : CopilotSDK::CopilotClient
  options.cli_url = fake.url
  options.auto_start = false
  client = CopilotSDK::CopilotClient.new(options)
  client.start
  client
end

private def tool_request(request_id : String, tool_name : String = "encrypt_string",
                         extra : String = "") : String
  %({"requestId":"#{request_id}","sessionId":"s1","toolCallId":"tc-#{request_id}","toolName":"#{tool_name}","arguments":{"input":"Hello"}#{extra}})
end

private def answered_ids(fake : FakeCli, method : String) : Array(String)
  fake.calls(method).map(&.["params"]["requestId"].as_s)
end

private def encrypt_tool(&handler : JSON::Any, CopilotSDK::ToolInvocation -> JSON::Any) : CopilotSDK::ToolDefinition
  CopilotSDK::ToolDefinition.new("encrypt_string", "Encrypts a string", ENCRYPT_SCHEMA, handler: handler)
end

describe "protocol 4 custom tools" do
  it "declares handled tools and answers external_tool.requested with handlePendingToolCall" do
    fake = FakeCli.new { nil }
    client = start_client(fake)
    begin
      seen = Channel(CopilotSDK::ToolInvocation).new(1)
      tool = encrypt_tool do |args, invocation|
        seen.send(invocation)
        JSON::Any.new(args["input"].as_s.upcase)
      end
      declared = CopilotSDK::ToolDefinition.new("lookup", "Declared without a handler")
      client.create_session(CopilotSDK::SessionConfig.new(tools: [tool, declared]))

      definitions = fake.params_of("session.create")["tools"]["definitions"]
      definitions[0]["name"].as_s.should eq("encrypt_string")
      definitions[0]["hasHandler"].as_bool.should be_true
      definitions[0]["parameters"]["required"][0].as_s.should eq("input")
      definitions[1].as_h.has_key?("hasHandler").should be_false

      fake.event("s1", "external_tool.requested", tool_request("r1"))
      invocation = seen.receive
      invocation.request_id.should eq("r1")
      invocation.tool_call_id.should eq("tc-r1")
      invocation.session_id.should eq("s1")

      answer = fake.params_of("session.tools.handlePendingToolCall")
      answer["sessionId"].as_s.should eq("s1")
      answer["requestId"].as_s.should eq("r1")
      answer["result"].as_s.should eq("HELLO")
      answer.as_h.has_key?("error").should be_false
    ensure
      client.stop
      fake.close
    end
  end

  it "sends tool result objects unchanged and answers a raising handler with error" do
    fake = FakeCli.new { nil }
    client = start_client(fake)
    begin
      tool = encrypt_tool do |args, _invocation|
        raise "encryption failed" if args["input"].as_s == "fail"
        JSON.parse(CopilotSDK::ToolResultObject.new("HELLO", "success").to_json)
      end
      client.create_session(CopilotSDK::SessionConfig.new(tools: [tool]))

      fake.event("s1", "external_tool.requested", tool_request("r1"))
      fake.wait_for_calls("session.tools.handlePendingToolCall")
      fake.event("s1", "external_tool.requested",
        %({"requestId":"r2","toolCallId":"tc2","toolName":"encrypt_string","arguments":{"input":"fail"}}))
      answers = fake.wait_for_calls("session.tools.handlePendingToolCall", 2).map(&.["params"])

      answers[0]["result"]["textResultForLlm"].as_s.should eq("HELLO")
      answers[0]["result"]["resultType"].as_s.should eq("success")
      answers[1]["requestId"].as_s.should eq("r2")
      answers[1]["error"].as_s.should eq("encryption failed")
      answers[1].as_h.has_key?("result").should be_false
    ensure
      client.stop
      fake.close
    end
  end

  it "leaves calls for tools it does not own and hasHandler false calls unanswered" do
    fake = FakeCli.new { nil }
    client = start_client(fake)
    begin
      calls = 0
      tool = encrypt_tool do |_args, _invocation|
        calls += 1
        JSON::Any.new("HELLO")
      end
      client.create_session(CopilotSDK::SessionConfig.new(tools: [tool]))

      fake.event("s1", "external_tool.requested", tool_request("r1", "another_clients_tool"))
      fake.event("s1", "external_tool.requested", tool_request("r2", extra: %(,"hasHandler":false)))
      fake.event("s1", "external_tool.requested", tool_request("r3"))
      fake.wait_for_calls("session.tools.handlePendingToolCall")
      sleep 100.milliseconds

      answered_ids(fake, "session.tools.handlePendingToolCall").should eq(["r3"])
      calls.should eq(1)
    ensure
      client.stop
      fake.close
    end
  end

  it "keeps its answer when external_tool.completed arrives before the answer's response" do
    fake : FakeCli? = nil
    fake = FakeCli.new do |method, _params|
      if method == "session.tools.handlePendingToolCall"
        # The runtime broadcasts completion before it answers the RPC.
        fake.not_nil!.event("s1", "external_tool.completed", %({"requestId":"r1"}))
        JSON.parse(%({"success":true}))
      end
    end
    server = fake.not_nil!
    client = start_client(server)
    begin
      tool = encrypt_tool { |_args, _invocation| JSON::Any.new("HELLO") }
      client.create_session(CopilotSDK::SessionConfig.new(tools: [tool]))

      server.event("s1", "external_tool.requested", tool_request("r1"))
      server.wait_for_calls("session.tools.handlePendingToolCall")
      sleep 150.milliseconds

      answers = server.calls("session.tools.handlePendingToolCall")
      answers.size.should eq(1)
      answers[0]["params"]["result"].as_s.should eq("HELLO")
    ensure
      client.stop
      server.close
    end
  end

  it "does not answer a call that completed elsewhere while its handler ran" do
    fake = FakeCli.new { nil }
    client = start_client(fake)
    begin
      started = Channel(Nil).new(1)
      release = Channel(Nil).new(1)
      slow = encrypt_tool do |_args, _invocation|
        started.send(nil)
        release.receive
        JSON::Any.new("too late")
      end
      quick = CopilotSDK::ToolDefinition.new("quick", "Answers at once",
        handler: ->(_args : JSON::Any, _invocation : CopilotSDK::ToolInvocation) { JSON::Any.new("done") })
      client.create_session(CopilotSDK::SessionConfig.new(tools: [slow, quick]))

      fake.event("s1", "external_tool.requested", tool_request("r1"))
      started.receive
      fake.event("s1", "external_tool.completed", %({"requestId":"r1"}))
      # The quick call is dispatched after the completion event.
      fake.event("s1", "external_tool.requested", tool_request("r2", "quick"))
      fake.wait_for_calls("session.tools.handlePendingToolCall")
      release.send(nil)
      sleep 150.milliseconds

      answered_ids(fake, "session.tools.handlePendingToolCall").should eq(["r2"])
    ensure
      client.stop
      fake.close
    end
  end

  it "treats a {success: false} answer as a normal outcome" do
    fake = FakeCli.new do |method, _params|
      JSON.parse(%({"success":false})) if method == "session.tools.handlePendingToolCall"
    end
    client = start_client(fake)
    begin
      tool = encrypt_tool { |_args, _invocation| JSON::Any.new("HELLO") }
      client.create_session(CopilotSDK::SessionConfig.new(tools: [tool]))

      fake.event("s1", "external_tool.requested", tool_request("r1"))
      fake.wait_for_calls("session.tools.handlePendingToolCall")
      sleep 150.milliseconds

      answers = fake.calls("session.tools.handlePendingToolCall")
      answers.size.should eq(1)
      answers[0]["params"]["result"].as_s.should eq("HELLO")
    ensure
      client.stop
      fake.close
    end
  end

  it "reports progress with the event's requestId only while the handler runs" do
    fake = FakeCli.new { nil }
    client = start_client(fake)
    begin
      kept = [] of CopilotSDK::ToolInvocation
      tool = encrypt_tool do |_args, invocation|
        invocation.report_progress("encrypting")
        kept << invocation
        JSON::Any.new("HELLO")
      end
      client.create_session(CopilotSDK::SessionConfig.new(tools: [tool]))

      fake.event("s1", "external_tool.requested", tool_request("r1"))
      fake.wait_for_calls("session.tools.handlePendingToolCall")
      progress = fake.params_of("session.tools.reportProgress")
      progress["sessionId"].as_s.should eq("s1")
      progress["requestId"].as_s.should eq("r1")
      progress["message"].as_s.should eq("encrypting")

      kept[0].report_progress("after return")
      sleep 100.milliseconds
      fake.calls("session.tools.reportProgress").size.should eq(1)
    ensure
      client.stop
      fake.close
    end
  end

  it "ignores a failing progress report" do
    fake = FakeCli.new do |method, _params|
      if method == "session.tools.reportProgress"
        JSON.parse(%({"__error":{"code":-32601,"message":"Unhandled method session.tools.reportProgress"}}))
      end
    end
    client = start_client(fake)
    begin
      tool = encrypt_tool do |_args, invocation|
        invocation.report_progress("encrypting")
        JSON::Any.new("HELLO")
      end
      client.create_session(CopilotSDK::SessionConfig.new(tools: [tool]))

      fake.event("s1", "external_tool.requested", tool_request("r1"))
      answer = fake.params_of("session.tools.handlePendingToolCall")
      answer["result"].as_s.should eq("HELLO")
      fake.calls("session.tools.reportProgress").size.should eq(1)
    ensure
      client.stop
      fake.close
    end
  end
end

describe "protocol 4 permissions" do
  it "sends permissions.request and answers with protocol 4 decision kinds" do
    fake = FakeCli.new { nil }
    client = start_client(fake)
    begin
      kinds = [] of String
      handler = ->(request : CopilotSDK::PermissionRequest, _session_id : String) {
        kinds << "#{request.kind}:#{request.resource}"
        case request.request_id
        when "r1" then CopilotSDK::PermissionRequestResult.new(allowed: true)
        when "r2" then CopilotSDK::PermissionRequestResult.new(allowed: false, reason: "no")
        when "r3" then CopilotSDK::PermissionRequestResult.new(allowed: false, kind: "denied-interactively-by-user")
        when "r4" then CopilotSDK::PermissionRequestResult.reject("not now")
        else           CopilotSDK::PermissionRequestResult.approve_for_session
        end
      }
      client.create_session(CopilotSDK::SessionConfig.new(on_permission_request: handler))
      fake.params_of("session.create")["permissions"]["request"].as_bool.should be_true

      %w(r1 r2 r3 r4 r5).each do |id|
        fake.event("s1", "permission.requested",
          %({"requestId":"#{id}","permissionRequest":{"kind":"custom-tool","toolCallId":"tc1","toolName":"encrypt_string","args":{}},"promptRequest":{"kind":"custom-tool"}}))
      end
      answers = fake.wait_for_calls("session.permissions.handlePendingPermissionRequest", 5).map(&.["params"])
      by_id = answers.to_h { |answer| {answer["requestId"].as_s, answer["result"]} }

      answers.each { |answer| answer["sessionId"].as_s.should eq("s1") }
      by_id["r1"].should eq(JSON.parse(%({"kind":"approve-once"})))
      by_id["r2"].should eq(JSON.parse(%({"kind":"reject"})))
      by_id["r3"].should eq(JSON.parse(%({"kind":"reject"})))
      by_id["r4"].should eq(JSON.parse(%({"kind":"reject","feedback":"not now"})))
      by_id["r5"].should eq(JSON.parse(%({"kind":"approve-for-session"})))
      kinds.uniq.should eq(["custom-tool:encrypt_string"])
    ensure
      client.stop
      fake.close
    end
  end

  it "answers user-not-available when the handler raises and skips hook-resolved and no-result requests" do
    fake = FakeCli.new { nil }
    client = start_client(fake)
    begin
      handler = ->(request : CopilotSDK::PermissionRequest, _session_id : String) {
        raise "handler failed" if request.request_id == "r2"
        request.request_id == "r1" ? CopilotSDK::PermissionRequestResult.no_result : CopilotSDK::PermissionRequestResult.approve_once
      }
      client.create_session(CopilotSDK::SessionConfig.new(on_permission_request: handler))

      fake.event("s1", "permission.requested",
        %({"requestId":"r0","resolvedByHook":true,"permissionRequest":{"kind":"read","path":"/tmp/x"}}))
      fake.event("s1", "permission.requested", %({"requestId":"r1","permissionRequest":{"kind":"read","path":"/a"}}))
      fake.event("s1", "permission.requested", %({"requestId":"r2","permissionRequest":{"kind":"write","fileName":"/b"}}))
      answer = fake.params_of("session.permissions.handlePendingPermissionRequest")
      sleep 100.milliseconds

      answered_ids(fake, "session.permissions.handlePendingPermissionRequest").should eq(["r2"])
      answer["result"].should eq(JSON.parse(%({"kind":"user-not-available"})))
    ensure
      client.stop
      fake.close
    end
  end

  it "does not request permission prompts without a handler" do
    fake = FakeCli.new { nil }
    client = start_client(fake)
    begin
      client.create_session(CopilotSDK::SessionConfig.new(model: "gpt-5"))
      fake.params_of("session.create").as_h.has_key?("permissions").should be_false
    ensure
      client.stop
      fake.close
    end
  end
end

describe "protocol 4 elicitation and commands" do
  it "answers elicitation.requested with handlePendingElicitation" do
    fake = FakeCli.new { nil }
    client = start_client(fake)
    begin
      handler = ->(request : CopilotSDK::ElicitationRequest) {
        raise "no form" if request.message == "fail"
        CopilotSDK::ElicitationResult.new("accept", {"name" => JSON::Any.new("Mona")})
      }
      client.create_session(CopilotSDK::SessionConfig.new(on_elicitation_request: handler))
      fake.params_of("session.create")["interaction"]["requestElicitation"].as_bool.should be_true

      fake.event("s1", "elicitation.requested",
        %({"requestId":"r1","message":"Your name?","mode":"form","requestedSchema":{"type":"object","properties":{"name":{"type":"string"}}}}))
      fake.wait_for_calls("session.ui.handlePendingElicitation")
      fake.event("s1", "elicitation.requested", %({"requestId":"r2","message":"fail"}))
      answers = fake.wait_for_calls("session.ui.handlePendingElicitation", 2).map(&.["params"])

      answers[0]["sessionId"].as_s.should eq("s1")
      answers[0]["requestId"].as_s.should eq("r1")
      answers[0]["result"].should eq(JSON.parse(%({"action":"accept","content":{"name":"Mona"}})))
      answers[1]["requestId"].as_s.should eq("r2")
      answers[1]["result"].should eq(JSON.parse(%({"action":"cancel"})))
    ensure
      client.stop
      fake.close
    end
  end

  it "runs command handlers and answers handlePendingCommand" do
    fake = FakeCli.new { nil }
    client = start_client(fake)
    begin
      ran = [] of String
      deploy = CopilotSDK::CommandDefinition.new("deploy", "Deploy the app",
        handler: ->(context : CopilotSDK::CommandContext) {
          raise "deploy failed" if context.args == "broken"
          ran << "#{context.command_name} #{context.args}"
          nil
        })
      client.create_session(CopilotSDK::SessionConfig.new(commands: [deploy]))
      fake.params_of("session.create")["interaction"]["commands"][0]["name"].as_s.should eq("deploy")

      fake.event("s1", "command.execute", %({"requestId":"r1","command":"/deploy prod","commandName":"deploy","args":"prod"}))
      fake.wait_for_calls("session.commands.handlePendingCommand")
      fake.event("s1", "command.execute", %({"requestId":"r2","command":"/deploy broken","commandName":"deploy","args":"broken"}))
      fake.wait_for_calls("session.commands.handlePendingCommand", 2)
      fake.event("s1", "command.execute", %({"requestId":"r3","command":"/missing","commandName":"missing","args":""}))
      answers = fake.wait_for_calls("session.commands.handlePendingCommand", 3).map(&.["params"])

      ran.should eq(["deploy prod"])
      answers[0].should eq(JSON.parse(%({"sessionId":"s1","requestId":"r1"})))
      answers[1]["error"].as_s.should eq("deploy failed")
      answers[2]["error"].as_s.should eq("Unknown command: missing")
    ensure
      client.stop
      fake.close
    end
  end

  it "answers mcp.oauth_required with the MCP auth handler's token" do
    fake = FakeCli.new { nil }
    options = CopilotSDK::CopilotClientOptions.new(
      on_mcp_auth_request: ->(data : JSON::Any) { data["serverName"].as_s == "github" ? "gho_token" : "" })
    client = start_client(fake, options)
    begin
      client.create_session(CopilotSDK::SessionConfig.new)
      interest = fake.params_of("session.eventLog.registerInterest")
      interest["eventType"].as_s.should eq("mcp.oauth_required")

      fake.event("s1", "mcp.oauth_required", %({"requestId":"r1","serverName":"github","serverUrl":"https://example.test/mcp"}))
      fake.wait_for_calls("session.mcp.oauth.handlePendingRequest")
      fake.event("s1", "mcp.oauth_required", %({"requestId":"r2","serverName":"other","serverUrl":"https://example.test/other"}))
      answers = fake.wait_for_calls("session.mcp.oauth.handlePendingRequest", 2).map(&.["params"])

      answers[0]["result"].should eq(JSON.parse(%({"kind":"token","accessToken":"gho_token"})))
      answers[1]["result"].should eq(JSON.parse(%({"kind":"cancelled"})))
    ensure
      client.stop
      fake.close
    end
  end
end

describe "v3.2 session options" do
  it "sends extensionSources, extensionPaths and MCP deferTools only when set" do
    fake = FakeCli.new { nil }
    client = start_client(fake)
    begin
      servers = {
        "local"  => CopilotSDK::McpServerConfig.new(CopilotSDK::McpServerType::Stdio, command: "srv",
          defer_tools: CopilotSDK::ToolDeferMode::Never),
        "remote" => CopilotSDK::McpServerConfig.new(CopilotSDK::McpServerType::Http, url: "https://example.test/mcp",
          defer_tools: CopilotSDK::ToolDeferMode::Auto),
        "plain"  => CopilotSDK::McpServerConfig.new(CopilotSDK::McpServerType::Stdio, command: "plain"),
      }
      client.create_session(CopilotSDK::SessionConfig.new(
        extension_sources: CopilotSDK::ExtensionSources.new(plugins: false),
        extension_paths: ["./extensions/audit/extension.mjs"],
        mcp_servers: servers))
      create = fake.params_of("session.create")
      create["extensionSources"].should eq(JSON.parse(%({"plugins":false})))
      create["extensionPaths"].should eq(JSON.parse(%(["./extensions/audit/extension.mjs"])))
      create["mcp"]["servers"]["local"]["deferTools"].as_s.should eq("never")
      create["mcp"]["servers"]["remote"]["deferTools"].as_s.should eq("auto")
      create["mcp"]["servers"]["plain"].as_h.has_key?("deferTools").should be_false

      client.resume_session(CopilotSDK::ResumeSessionConfig.new("s1", extension_paths: [] of String))
      resume = fake.params_of("session.resume")
      resume["extensionPaths"].should eq(JSON.parse("[]"))
      resume.as_h.has_key?("extensionSources").should be_false

      client.resume_session(CopilotSDK::ResumeSessionConfig.new("s1"))
      plain = fake.wait_for_calls("session.resume", 2)[1]["params"]
      plain.as_h.has_key?("extensionPaths").should be_false
    ensure
      client.stop
      fake.close
    end
  end
end

describe "host policy pre-check" do
  it "enables the pre-check when supported and routes hostPolicy.preCheck by session" do
    fake = FakeCli.new do |method, _params|
      if method == "session.permissions.getCapabilities"
        JSON.parse(%({"assistedApproval":true,"bypassPermissions":false,"hostPolicyPreCheck":true}))
      end
    end
    client = start_client(fake)
    begin
      seen = [] of CopilotSDK::HostPolicyPreCheckRequest
      options = CopilotSDK::HostPolicyPreCheckOptions.new(7, ->(request : CopilotSDK::HostPolicyPreCheckRequest) {
        seen << request
        CopilotSDK::HostPolicyPreCheckResult.approve(request.policy_revision)
      })
      session = client.create_session(CopilotSDK::SessionConfig.new(host_policy_pre_check: options))

      create = fake.params_of("session.create")
      create["sessionId"].as_s.should eq(session.session_id)
      create.to_json.includes?("hostPolicyPreCheck").should be_false
      methods = fake.messages.compact_map(&.["method"]?.try(&.as_s?))
      capabilities_index = methods.index("session.permissions.getCapabilities").not_nil!
      configure_index = methods.index("session.permissions.configure").not_nil!
      capabilities_index.should be < configure_index
      configure = fake.params_of("session.permissions.configure")
      configure.should eq(JSON.parse(%({"hostPolicyPreCheck":{"enabled":true,"policyRevision":7},"sessionId":"#{session.session_id}"})))

      response = fake.request("hostPolicy.preCheck",
        %({"sessionId":"#{session.session_id}","requestId":"p1","permissionRequest":{"kind":"shell"},"promptRequest":{"kind":"shell"},"agentMode":"interactive","policyRevision":7}))
      response["result"].should eq(JSON.parse(%({"decision":"approve","policyRevision":7})))
      seen[0].request_id.should eq("p1")
      seen[0].agent_mode.should eq("interactive")
      seen[0].permission_request["kind"].as_s.should eq("shell")

      unknown = fake.request("hostPolicy.preCheck",
        %({"sessionId":"unknown","requestId":"p2","permissionRequest":{},"promptRequest":{},"policyRevision":7}))
      unknown["error"]["code"].as_i.should eq(-32600)
      unknown["error"]["message"].as_s.should eq("Host policy pre-check owner is unavailable")

      session.destroy
      gone = fake.request("hostPolicy.preCheck",
        %({"sessionId":"#{session.session_id}","requestId":"p3","permissionRequest":{},"promptRequest":{},"policyRevision":7}))
      gone["error"]["code"].as_i.should eq(-32600)
    ensure
      client.stop
      fake.close
    end
  end

  it "does not configure the pre-check when the runtime lacks it" do
    fake = FakeCli.new do |method, _params|
      if method == "session.permissions.getCapabilities"
        JSON.parse(%({"assistedApproval":true,"bypassPermissions":true}))
      end
    end
    client = start_client(fake)
    begin
      options = CopilotSDK::HostPolicyPreCheckOptions.new(1, ->(request : CopilotSDK::HostPolicyPreCheckRequest) {
        CopilotSDK::HostPolicyPreCheckResult.defer(request.policy_revision)
      })
      client.resume_session(CopilotSDK::ResumeSessionConfig.new("s9", host_policy_pre_check: options))
      fake.wait_for_calls("session.permissions.getCapabilities")
      sleep 50.milliseconds
      fake.calls("session.permissions.configure").should be_empty

      response = fake.request("hostPolicy.preCheck",
        %({"sessionId":"s9","requestId":"p1","permissionRequest":{},"promptRequest":{},"policyRevision":1}))
      response["result"]["decision"].as_s.should eq("defer")
    ensure
      client.stop
      fake.close
    end
  end
end

describe "server-scoped v3.2 RPCs" do
  it "lists runtime commands and gets the context board consolidation prompt" do
    fake = FakeCli.new do |method, _params|
      case method
      when "commands.list"
        JSON.parse(%({"commands":[{"name":"help","description":"Show help","kind":"runtime","allowDuringAgentExecution":true,"aliases":["h"],"input":{"hint":"topic"}}]}))
      when "contextBoard.getConsolidationPrompt"
        JSON.parse(%({"prompt":"Consolidate the board"}))
      end
    end
    client = start_client(fake)
    begin
      list = client.list_commands(include_unavailable: true)
      list.commands.size.should eq(1)
      list.commands[0].name.should eq("help")
      list.commands[0].allow_during_agent_execution.should be_true
      list.commands[0].aliases.should eq(["h"])
      list.commands[0].input.not_nil!["hint"].as_s.should eq("topic")
      client.list_commands

      calls = fake.wait_for_calls("commands.list", 2)
      calls[0]["params"].should eq(JSON.parse(%({"includeUnavailable":true})))
      calls[1]["params"].should eq(JSON.parse("{}"))

      client.get_context_board_consolidation_prompt.should eq("Consolidate the board")
      fake.params_of("contextBoard.getConsolidationPrompt").should eq(JSON.parse("{}"))
    ensure
      client.stop
      fake.close
    end
  end

  it "exposes the permission capability and configure wrappers" do
    fake = FakeCli.new do |method, _params|
      if method == "session.permissions.getCapabilities"
        JSON.parse(%({"assistedApproval":false,"bypassPermissions":true}))
      end
    end
    client = start_client(fake)
    begin
      session = client.create_session(CopilotSDK::SessionConfig.new)
      capabilities = session.get_permission_capabilities
      capabilities.bypass_permissions.should be_true
      capabilities.host_policy_pre_check.should be_nil

      result = session.configure_permissions(CopilotSDK::PermissionsConfigureParams.new(
        approve_all_read_permission_requests: true))
      result.success.should be_true
      fake.params_of("session.permissions.configure").should eq(
        JSON.parse(%({"approveAllReadPermissionRequests":true,"sessionId":"s1"})))
    ensure
      client.stop
      fake.close
    end
  end
end

describe "session event envelope" do
  it "parses occurredAt and tool.execution_progress data" do
    fake = FakeCli.new { nil }
    client = start_client(fake)
    begin
      events = Channel(CopilotSDK::SessionEvent).new(2)
      session = client.create_session(CopilotSDK::SessionConfig.new)
      session.on { |event| events.send(event) }

      fake.event("s1", "assistant.message", %({"content":"hi"}), occurred_at: "2026-11-25T22:00:54.368Z")
      fake.event("s1", "tool.execution_progress", %({"toolCallId":"tc1","progressMessage":"encrypting"}))
      message = events.receive
      progress = events.receive

      message.occurred_at.should eq("2026-11-25T22:00:54.368Z")
      progress.occurred_at.should be_nil
      data = CopilotSDK::ToolExecutionProgressData.from_event(progress).not_nil!
      data.tool_call_id.should eq("tc1")
      data.progress_message.should eq("encrypting")
    ensure
      client.stop
      fake.close
    end
  end
end
