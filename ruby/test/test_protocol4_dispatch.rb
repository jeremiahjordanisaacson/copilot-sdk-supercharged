# frozen_string_literal: true

# Copyright (c) Microsoft Corporation. All rights reserved.

require_relative "fake_cli"

# SDK protocol 4 delivers custom tools, permission prompts, elicitations and slash commands
# as broadcast session events answered with session RPCs (the CLI never sends the legacy
# tool.call / permission.request requests).
class TestProtocol4Dispatch < FakeCliTest
  SESSION = "session-1"

  def encrypt_tool(&block)
    Copilot.define_tool(name: "encrypt_string", description: "Encrypts a string",
                        parameters: { type: "object", properties: { input: { type: "string" } } },
                        &(block || proc { |args, _inv| args["input"].upcase }))
  end

  def tool_request(request_id: "req-1", tool_name: "encrypt_string", **extra)
    { "requestId" => request_id, "sessionId" => SESSION, "toolCallId" => "call-1", "toolName" => tool_name,
      "arguments" => { "input" => "Hello" } }.merge(extra.transform_keys(&:to_s))
  end

  def test_create_payload_declares_tool_handlers_and_permission_requests
    @client.create_session(tools: [encrypt_tool, Copilot::Tool.new(name: "declared_only")],
                           on_permission_request: ->(_req, _ctx) { { kind: "approve-once" } })

    params = @cli.wait_for_request("session.create")
    definitions = params.dig("tools", "definitions")
    assert_equal true, definitions[0]["hasHandler"]
    assert_equal "encrypt_string", definitions[0]["name"]
    assert_equal false, definitions[1]["hasHandler"]
    assert_equal true, params.dig("permissions", "request")
    refute params.key?("requestPermission")
  end

  def test_resume_payload_declares_tool_handlers_and_permission_requests
    @client.resume_session("session-9", tools: [encrypt_tool], on_permission_request: ->(_r, _c) { { kind: "reject" } })

    params = @cli.wait_for_request("session.resume")
    assert_equal true, params.dig("tools", "definitions", 0, "hasHandler")
    assert_equal true, params.dig("permissions", "request")
  end

  def test_external_tool_requested_runs_handler_and_answers_with_result
    seen = Queue.new
    tool = encrypt_tool do |args, invocation|
      seen << invocation
      args["input"].upcase
    end
    @client.create_session(tools: [tool])

    @cli.emit_event(SESSION, "external_tool.requested", tool_request(traceparent: "00-abc-def-01"))
    params = @cli.wait_for_request("session.tools.handlePendingToolCall")

    assert_equal SESSION, params["sessionId"]
    assert_equal "req-1", params["requestId"]
    assert_equal "HELLO", params.dig("result", "textResultForLlm")
    assert_equal "success", params.dig("result", "resultType")
    refute params.key?("error")

    invocation = seen.pop
    assert_equal "req-1", invocation.request_id
    assert_equal "call-1", invocation.tool_call_id
    assert_equal "encrypt_string", invocation.tool_name
    assert_equal SESSION, invocation.session_id
    assert_equal({ "input" => "Hello" }, invocation.arguments)
    assert_equal "00-abc-def-01", invocation.traceparent
  end

  def test_throwing_tool_handler_answers_with_error
    @client.create_session(tools: [encrypt_tool { |_args, _inv| raise "boom" }])

    @cli.emit_event(SESSION, "external_tool.requested", tool_request)
    params = @cli.wait_for_request("session.tools.handlePendingToolCall")

    assert_equal "boom", params["error"]
    assert_equal "req-1", params["requestId"]
    refute params.key?("result")
  end

  def test_error_without_message_still_answers_with_non_empty_error
    @client.create_session(tools: [encrypt_tool { |_args, _inv| raise ArgumentError, "" }])

    @cli.emit_event(SESSION, "external_tool.requested", tool_request)
    params = @cli.wait_for_request("session.tools.handlePendingToolCall")

    assert_equal "ArgumentError", params["error"]
  end

  def test_unowned_tool_events_are_not_answered
    @client.create_session(tools: [encrypt_tool, Copilot::Tool.new(name: "declared_only")])

    @cli.emit_event(SESSION, "external_tool.requested", tool_request(tool_name: "someone_elses_tool"))
    @cli.emit_event(SESSION, "external_tool.requested", tool_request(request_id: "req-2", tool_name: "declared_only"))
    @cli.emit_event(SESSION, "external_tool.requested", tool_request(request_id: "req-3", hasHandler: false))
    @cli.emit_event("other-session", "external_tool.requested", tool_request(request_id: "req-4"))

    refute_request("session.tools.handlePendingToolCall")
  end

  def test_duplicate_request_runs_the_handler_once
    calls = Queue.new
    release = Queue.new
    tool = encrypt_tool do |_args, _inv|
      calls << 1
      release.pop
      "ok"
    end
    @client.create_session(tools: [tool])

    @cli.emit_event(SESSION, "external_tool.requested", tool_request)
    @cli.emit_event(SESSION, "external_tool.requested", tool_request)
    sleep 0.3
    release << true
    release << true
    @cli.wait_for_request("session.tools.handlePendingToolCall")
    sleep 0.3

    assert_equal 1, calls.size
    assert_equal 1, @cli.requests("session.tools.handlePendingToolCall").length
  end

  def test_duplicate_request_while_the_answer_is_in_flight_is_ignored
    calls = Queue.new
    @cli.on("session.tools.handlePendingToolCall") do |_params|
      @cli.emit_event(SESSION, "external_tool.requested", tool_request)
      sleep 0.3
      { "success" => true }
    end
    tool = encrypt_tool do |args, _inv|
      calls << 1
      args["input"].upcase
    end
    @client.create_session(tools: [tool])

    @cli.emit_event(SESSION, "external_tool.requested", tool_request)
    @cli.wait_for_request("session.tools.handlePendingToolCall")
    sleep 0.6

    assert_equal 1, calls.size
    assert_equal 1, @cli.requests("session.tools.handlePendingToolCall").length
  end

  def test_completed_event_before_answer_response_does_not_break_the_answer
    @cli.on("session.tools.handlePendingToolCall") do |params|
      # The runtime settles the call and broadcasts completion before it answers the RPC.
      @cli.emit_event(SESSION, "external_tool.completed", { "requestId" => params["requestId"] })
      sleep 0.2
      { "success" => true }
    end
    @client.create_session(tools: [encrypt_tool])

    @cli.emit_event(SESSION, "external_tool.requested", tool_request)
    params = @cli.wait_for_request("session.tools.handlePendingToolCall")
    sleep 0.5

    assert_equal "HELLO", params.dig("result", "textResultForLlm")
    assert_equal 1, @cli.requests("session.tools.handlePendingToolCall").length, "no error answer may follow"
  end

  def test_completed_event_while_handler_runs_cancels_the_answer
    started = Queue.new
    release = Queue.new
    tool = encrypt_tool do |_args, _inv|
      started << true
      release.pop
      "late"
    end
    @client.create_session(tools: [tool])

    @cli.emit_event(SESSION, "external_tool.requested", tool_request)
    started.pop
    @cli.emit_event(SESSION, "external_tool.completed", { "requestId" => "req-1" })
    sleep 0.2
    release << true

    refute_request("session.tools.handlePendingToolCall")
  end

  def test_success_false_answer_is_not_an_error
    @cli.on("session.tools.handlePendingToolCall", { "success" => false })
    errors = []
    session = @client.create_session(tools: [encrypt_tool])
    session.on { |event| errors << event if event.type == "session.error" }

    @cli.emit_event(SESSION, "external_tool.requested", tool_request)
    @cli.wait_for_request("session.tools.handlePendingToolCall")
    sleep 0.4

    assert_equal 1, @cli.requests("session.tools.handlePendingToolCall").length, "success:false must not trigger a retry"
    assert_empty errors
  end

  def test_failed_result_delivery_answers_with_the_failure
    @cli.on("session.tools.handlePendingToolCall") do |params|
      params.key?("result") ? FakeCli::RpcError.new(-32602, "bad result") : { "success" => true }
    end
    @client.create_session(tools: [encrypt_tool])

    @cli.emit_event(SESSION, "external_tool.requested", tool_request)
    params = @cli.wait_for_request("session.tools.handlePendingToolCall", count: 2)

    assert_equal "bad result", params["error"]
  end

  def permission_event(kind: "custom-tool", **extra)
    { "requestId" => "perm-1",
      "permissionRequest" => { "kind" => kind, "toolCallId" => "call-1", "toolName" => "encrypt_string" },
      "promptRequest" => { "kind" => kind }, "agentMode" => "interactive" }.merge(extra.transform_keys(&:to_s))
  end

  def answer_permission_with(result)
    @client.create_session(on_permission_request: ->(_req, _ctx) { result })
    @cli.emit_event(SESSION, "permission.requested", permission_event)
    @cli.wait_for_request("session.permissions.handlePendingPermissionRequest")
  end

  def test_legacy_approved_maps_to_approve_once
    params = answer_permission_with(Copilot::PermissionRequestResult.new(kind: Copilot::PermissionKind::APPROVED))

    assert_equal SESSION, params["sessionId"]
    assert_equal "perm-1", params["requestId"]
    assert_equal({ "kind" => "approve-once" }, params["result"])
  end

  def test_legacy_denials_map_to_reject
    [Copilot::PermissionKind::DENIED_BY_USER, Copilot::PermissionKind::DENIED_BY_RULES,
     Copilot::PermissionKind::DENIED_NO_APPROVAL, "deny"].each do |kind|
      assert_equal({ "kind" => "reject" }, Copilot.permission_result_to_wire({ kind: kind }).transform_keys(&:to_s), kind)
    end
    params = answer_permission_with({ "kind" => "denied-interactively-by-user", "feedback" => "not now" })

    assert_equal({ "kind" => "reject", "feedback" => "not now" }, params["result"])
  end

  def test_protocol4_decisions_pass_through
    params = answer_permission_with(Copilot::PermissionRequestResult.new(kind: Copilot::PermissionKind::REJECT, feedback: "no"))

    assert_equal({ "kind" => "reject", "feedback" => "no" }, params["result"])
    assert_equal({ "kind" => "approve-for-session" },
                 Copilot.permission_result_to_wire(kind: "approve-for-session").transform_keys(&:to_s))
  end

  def test_permission_handler_receives_request_and_context
    received = Queue.new
    @client.create_session(on_permission_request: lambda { |req, ctx|
      received << [req, ctx]
      { kind: "approve-once" }
    })
    @cli.emit_event(SESSION, "permission.requested", permission_event)
    @cli.wait_for_request("session.permissions.handlePendingPermissionRequest")

    request, context = received.pop
    assert_equal "custom-tool", request.kind
    assert_equal "call-1", request.tool_call_id
    assert_equal "encrypt_string", request.extra["toolName"]
    assert_equal SESSION, context[:session_id]
    assert_equal "perm-1", context[:request_id]
    assert_equal "interactive", context[:agent_mode]
  end

  def test_throwing_permission_handler_answers_user_not_available
    @client.create_session(on_permission_request: ->(_req, _ctx) { raise "no ui" })
    @cli.emit_event(SESSION, "permission.requested", permission_event)
    params = @cli.wait_for_request("session.permissions.handlePendingPermissionRequest")

    assert_equal({ "kind" => "user-not-available" }, params["result"])
  end

  def test_resolved_by_hook_and_no_result_are_not_answered
    @client.create_session(on_permission_request: lambda { |req, _ctx|
      req.kind == "read" ? { kind: Copilot::PermissionKind::NO_RESULT } : { kind: "approve-once" }
    })
    @cli.emit_event(SESSION, "permission.requested", permission_event(resolvedByHook: true))
    @cli.emit_event(SESSION, "permission.requested", permission_event(kind: "read"))

    refute_request("session.permissions.handlePendingPermissionRequest")
  end

  def test_permission_events_without_handler_are_not_answered
    @client.create_session(tools: [encrypt_tool])
    @cli.emit_event(SESSION, "permission.requested", permission_event)

    refute_request("session.permissions.handlePendingPermissionRequest")
  end

  def test_permission_success_false_is_not_retried
    @cli.on("session.permissions.handlePendingPermissionRequest", { "success" => false })
    answer_permission_with({ kind: "approve-once" })
    sleep 0.3

    assert_equal 1, @cli.requests("session.permissions.handlePendingPermissionRequest").length
  end

  def test_elicitation_requested_is_answered
    received = Queue.new
    @client.create_session(on_elicitation_request: lambda { |ctx|
      received << ctx
      Copilot::ElicitationResult.new(action: "accept", content: { "environment" => "staging" })
    })
    assert_equal true, @cli.wait_for_request("session.create").dig("interaction", "requestElicitation")

    @cli.emit_event(SESSION, "elicitation.requested",
                    { "requestId" => "eli-1", "message" => "Pick", "mode" => "form",
                      "requestedSchema" => { "type" => "object", "properties" => {} }, "_meta" => { "k" => 1 } })
    params = @cli.wait_for_request("session.ui.handlePendingElicitation")

    assert_equal({ "sessionId" => SESSION, "requestId" => "eli-1",
                   "result" => { "action" => "accept", "content" => { "environment" => "staging" } } }, params)
    context = received.pop
    assert_equal "Pick", context.message
    assert_equal "eli-1", context.request_id
    assert_equal({ "k" => 1 }, context.meta)
  end

  def test_failing_elicitation_handler_cancels
    @client.create_session(on_elicitation_request: ->(_ctx) { raise "closed" })
    @cli.emit_event(SESSION, "elicitation.requested", { "requestId" => "eli-1", "message" => "Pick" })
    params = @cli.wait_for_request("session.ui.handlePendingElicitation")

    assert_equal({ "action" => "cancel" }, params["result"])
  end

  def test_command_execute_runs_registered_handler
    received = Queue.new
    @client.create_session(commands: [
      Copilot::CommandDefinition.new(name: "deploy", description: "Deploy", handler: ->(ctx) { received << ctx }),
      { name: "fail", handler: ->(_ctx) { raise "deploy failed" } },
    ])
    assert_equal [{ "name" => "deploy", "description" => "Deploy" }, { "name" => "fail", "description" => "" }],
                 @cli.wait_for_request("session.create").dig("interaction", "commands")

    @cli.emit_event(SESSION, "command.execute",
                    { "requestId" => "cmd-1", "command" => "/deploy prod", "commandName" => "deploy", "args" => "prod" })
    params = @cli.wait_for_request("session.commands.handlePendingCommand")
    assert_equal({ "sessionId" => SESSION, "requestId" => "cmd-1" }, params)
    context = received.pop
    assert_equal ["/deploy prod", "deploy", "prod", SESSION],
                 [context.command, context.command_name, context.args, context.session_id]

    @cli.emit_event(SESSION, "command.execute",
                    { "requestId" => "cmd-2", "command" => "/fail", "commandName" => "fail", "args" => "" })
    assert_equal "deploy failed", @cli.wait_for_request("session.commands.handlePendingCommand", count: 2)["error"]

    @cli.emit_event(SESSION, "command.execute",
                    { "requestId" => "cmd-3", "command" => "/nope", "commandName" => "nope", "args" => "" })
    assert_equal "Unknown command: nope", @cli.wait_for_request("session.commands.handlePendingCommand", count: 3)["error"]
  end

  def test_mcp_oauth_required_is_answered_with_the_token
    @client.create_session(on_mcp_auth_request: lambda { |request, ctx|
      { access_token: "tok-#{request.server_name}-#{ctx[:session_id]}", expires_in: 60 }
    })
    interest = @cli.wait_for_request("session.eventLog.registerInterest")
    assert_equal({ "sessionId" => SESSION, "eventType" => "mcp.oauth_required" }, interest)

    @cli.emit_event(SESSION, "mcp.oauth_required",
                    { "requestId" => "oauth-1", "serverName" => "srv", "serverUrl" => "https://x", "reason" => "initial" })
    params = @cli.wait_for_request("session.mcp.oauth.handlePendingRequest")

    assert_equal({ "kind" => "token", "accessToken" => "tok-srv-#{SESSION}", "expiresIn" => 60 }, params["result"])
  end

  def test_legacy_request_methods_are_not_handled
    response = @cli.call("tool.call", { "sessionId" => SESSION, "toolCallId" => "c", "toolName" => "t", "arguments" => {} })
    assert_equal(-32601, response.dig("error", "code"))
    response = @cli.call("permission.request", { "sessionId" => SESSION, "permissionRequest" => { "kind" => "read" } })
    assert_equal(-32601, response.dig("error", "code"))
  end

  def test_auto_mode_switch_and_system_message_transform_get_the_default_answers
    @client.create_session

    response = @cli.call("autoModeSwitch.request", { "sessionId" => SESSION, "errorCode" => "rate_limited" })
    assert_equal({ "response" => "no" }, response["result"])
    response = @cli.call("systemMessage.transform",
                         { "sessionId" => SESSION, "sections" => { "identity" => { "content" => "You are Copilot." } } })
    assert_equal({ "sections" => { "identity" => { "content" => "You are Copilot." } } }, response["result"])
  end

  def test_destroyed_session_stops_answering
    session = @client.create_session(tools: [encrypt_tool])
    session.destroy

    @cli.emit_event(SESSION, "external_tool.requested", tool_request)
    refute_request("session.tools.handlePendingToolCall")
  end
end
