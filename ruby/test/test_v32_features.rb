# frozen_string_literal: true

# Copyright (c) Microsoft Corporation. All rights reserved.

require_relative "fake_cli"

# v3.2.0 features: tool progress, MCP deferTools, extension sources/paths, host policy
# pre-check, the runtime command catalog, the context board prompt and event occurredAt.
class TestV32Features < FakeCliTest
  SESSION = "session-1"

  def tool_request(request_id = "req-1")
    { "requestId" => request_id, "sessionId" => SESSION, "toolCallId" => "call-1",
      "toolName" => "slow_tool", "arguments" => {} }
  end

  def test_report_progress_sends_session_tools_report_progress
    tool = Copilot.define_tool(name: "slow_tool") do |_args, invocation|
      invocation.report_progress("halfway")
      "done"
    end
    @client.create_session(tools: [tool])

    @cli.emit_event(SESSION, "external_tool.requested", tool_request)
    progress = @cli.wait_for_request("session.tools.reportProgress")
    answer = @cli.wait_for_request("session.tools.handlePendingToolCall")

    assert_equal({ "sessionId" => SESSION, "requestId" => "req-1", "message" => "halfway" }, progress)
    assert_equal "done", answer.dig("result", "textResultForLlm")
  end

  def test_failing_report_progress_does_not_fail_the_tool
    @cli.on("session.tools.reportProgress", FakeCli::RpcError.new(-32601, "Unhandled method session.tools.reportProgress"))
    tool = Copilot.define_tool(name: "slow_tool") do |_args, invocation|
      invocation.report_progress("halfway")
      "done"
    end
    @client.create_session(tools: [tool])

    @cli.emit_event(SESSION, "external_tool.requested", tool_request)
    answer = @cli.wait_for_request("session.tools.handlePendingToolCall")

    assert_equal "done", answer.dig("result", "textResultForLlm")
    refute answer.key?("error")
  end

  def test_report_progress_after_the_handler_returned_sends_nothing
    retained = Queue.new
    tool = Copilot.define_tool(name: "slow_tool") do |_args, invocation|
      retained << invocation
      "done"
    end
    @client.create_session(tools: [tool])

    @cli.emit_event(SESSION, "external_tool.requested", tool_request)
    @cli.wait_for_request("session.tools.handlePendingToolCall")
    assert_nil retained.pop.report_progress("too late")

    refute_request("session.tools.reportProgress")
  end

  def test_mcp_defer_tools_is_sent_only_when_set
    @client.create_session(mcp_servers: {
      "local" => Copilot::MCPLocalServerConfig.new(command: "node", args: ["s.js"], tools: ["*"], defer_tools: "never"),
      "remote" => Copilot::MCPRemoteServerConfig.new(type: "http", url: "https://x", tools: ["*"], defer_tools: Copilot::ToolDefer::AUTO),
      "plain" => Copilot::MCPRemoteServerConfig.new(type: "sse", url: "https://y", tools: []),
      "hash" => { type: "http", url: "https://z", tools: ["*"], deferTools: "never" },
    })
    servers = @cli.wait_for_request("session.create").dig("mcp", "servers")

    assert_equal "never", servers.dig("local", "deferTools")
    assert_equal "node", servers.dig("local", "command")
    assert_equal "auto", servers.dig("remote", "deferTools")
    refute servers["plain"].key?("deferTools")
    assert_equal "never", servers.dig("hash", "deferTools")
  end

  def test_extension_sources_and_paths_on_create
    @client.create_session(extension_sources: Copilot::ExtensionSources.new(plugins: false, user: true),
                           extension_paths: ["ext/extension.mjs"])
    params = @cli.wait_for_request("session.create")

    assert_equal({ "user" => true, "plugins" => false }, params["extensionSources"])
    assert_equal ["ext/extension.mjs"], params["extensionPaths"]
    refute params.fetch("extensions", {}).key?("extensionSources")
  end

  def test_extension_paths_empty_list_is_sent_on_resume_and_unset_options_are_omitted
    @client.resume_session("session-9", extension_paths: [], extension_sources: { project: false })
    params = @cli.wait_for_request("session.resume")
    assert_equal [], params["extensionPaths"]
    assert_equal({ "project" => false }, params["extensionSources"])

    @client.resume_session("session-10")
    params = @cli.wait_for_request("session.resume", count: 2)
    refute params.key?("extensionPaths")
    refute params.key?("extensionSources")
  end

  def pre_check_option(revision = 7, &block)
    Copilot::HostPolicyPreCheckOptions.new(
      policy_revision: revision,
      on_request: block || ->(req) { Copilot::HostPolicyPreCheckResult.new(decision: "approve", policy_revision: req.policy_revision) }
    )
  end

  def test_host_policy_pre_check_is_configured_when_the_runtime_supports_it
    @cli.on("session.permissions.getCapabilities",
            { "assistedApproval" => true, "bypassPermissions" => false, "hostPolicyPreCheck" => true })
    received = Queue.new
    option = pre_check_option do |req|
      received << req
      { decision: Copilot::HostPolicyPreCheckDecision::DEFER, policy_revision: req.policy_revision }
    end
    @client.create_session(host_policy_pre_check: option)

    create = @cli.wait_for_request("session.create")
    refute create.key?("hostPolicyPreCheck")
    refute create.fetch("permissions", {}).key?("hostPolicyPreCheck")
    assert_equal({ "sessionId" => SESSION }, @cli.wait_for_request("session.permissions.getCapabilities"))
    assert_equal({ "sessionId" => SESSION, "hostPolicyPreCheck" => { "enabled" => true, "policyRevision" => 7 } },
                 @cli.wait_for_request("session.permissions.configure"))
    methods = @cli.requests.map { |r| r["method"] }
    assert_operator methods.index("session.permissions.getCapabilities"), :<, methods.index("session.permissions.configure")

    response = @cli.call("hostPolicy.preCheck", {
      "sessionId" => SESSION, "requestId" => "hp-1", "permissionRequest" => { "kind" => "read" },
      "promptRequest" => { "kind" => "read" }, "agentMode" => "autopilot", "policyRevision" => 7,
    })
    assert_equal({ "decision" => "defer", "policyRevision" => 7 }, response["result"])
    request = received.pop
    assert_equal ["hp-1", { "kind" => "read" }, "autopilot", 7],
                 [request.request_id, request.permission_request, request.agent_mode, request.policy_revision]
  end

  def test_host_policy_pre_check_is_not_configured_without_the_capability
    @client.resume_session("session-9", host_policy_pre_check: pre_check_option)
    @cli.wait_for_request("session.permissions.getCapabilities")

    refute_request("session.permissions.configure")
  end

  def test_host_policy_pre_check_without_an_owner_answers_invalid_request
    @client.create_session
    [SESSION, "unknown-session"].each do |session_id|
      response = @cli.call("hostPolicy.preCheck", { "sessionId" => session_id, "requestId" => "hp-1",
                                                     "permissionRequest" => {}, "promptRequest" => {},
                                                     "policyRevision" => 1 })
      assert_equal({ "code" => -32600, "message" => "Host policy pre-check owner is unavailable" }, response["error"])
    end
    refute_request("session.permissions.getCapabilities", wait: 0)
  end

  def test_failing_host_policy_configuration_fails_session_creation
    @cli.on("session.permissions.getCapabilities", FakeCli::RpcError.new(-32603, "capabilities unavailable"))

    error = assert_raises(Copilot::JsonRpcError) { @client.create_session(host_policy_pre_check: pre_check_option) }
    assert_includes error.message, "capabilities unavailable"
  end

  def test_host_policy_pre_check_validates_the_revision
    assert_raises(ArgumentError) { @client.create_session(host_policy_pre_check: pre_check_option(-1)) }
    assert_raises(ArgumentError) { @client.create_session(host_policy_pre_check: pre_check_option(2**53)) }
    assert_empty @cli.requests("session.create")
  end

  def test_permission_wrappers
    @cli.on("session.permissions.getCapabilities",
            { "assistedApproval" => true, "bypassPermissions" => false, "hostPolicyPreCheck" => true })
    session = @client.create_session

    capabilities = session.get_permission_capabilities
    assert_equal [true, false, true],
                 [capabilities.assisted_approval, capabilities.bypass_permissions, capabilities.host_policy_pre_check]

    result = session.configure_permissions(
      Copilot::PermissionsConfigureParams.new(approve_all_read_permission_requests: true,
                                              assisted_approval_instructions: "be careful")
    )
    assert_equal({ "success" => true }, result)
    assert_equal({ "sessionId" => SESSION, "approveAllReadPermissionRequests" => true,
                   "assistedApprovalInstructions" => "be careful" },
                 @cli.wait_for_request("session.permissions.configure"))
  end

  def test_list_commands_with_include_unavailable
    @cli.on("commands.list", { "commands" => [{
      "name" => "help", "description" => "Show help", "kind" => "runtime", "allowDuringAgentExecution" => true,
      "aliases" => ["h"], "input" => { "hint" => "[topic]" }, "schedulable" => false,
    }] })

    commands = @client.list_commands(include_unavailable: true)
    assert_equal({ "includeUnavailable" => true }, @cli.wait_for_request("commands.list"))
    assert_equal 1, commands.length
    assert_equal ["help", "Show help", "runtime", true, ["h"], { "hint" => "[topic]" }],
                 [commands[0].name, commands[0].description, commands[0].kind,
                  commands[0].allow_during_agent_execution, commands[0].aliases, commands[0].input]

    @client.list_commands
    assert_equal({}, @cli.wait_for_request("commands.list", count: 2))
  end

  def test_context_board_consolidation_prompt
    @cli.on("contextBoard.getConsolidationPrompt", { "prompt" => "Consolidate the board." })

    assert_equal "Consolidate the board.", @client.get_context_board_consolidation_prompt
    assert_equal({}, @cli.wait_for_request("contextBoard.getConsolidationPrompt"))
  end

  def test_occurred_at_is_parsed
    events = Queue.new
    session = @client.create_session
    session.on { |event| events << event }

    @cli.emit_event(SESSION, "assistant.message", { "content" => "hi" }, occurredAt: "2026-11-25T10:00:00.000Z")
    @cli.emit_event(SESSION, "session.idle", {})

    assert_equal "2026-11-25T10:00:00.000Z", events.pop.occurred_at
    assert_nil events.pop.occurred_at
  end
end
