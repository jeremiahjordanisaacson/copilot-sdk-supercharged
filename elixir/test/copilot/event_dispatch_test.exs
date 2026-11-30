defmodule Copilot.EventDispatchTest.Rpc do
  @moduledoc false
  # The test process stands in for Copilot.JsonRpcClient: the SDK sends each
  # JSON-RPC request as a GenServer call to it.
  import ExUnit.Assertions

  # Receives the next request, checks its method, answers it, and returns its params.
  def answer_request(method, reply \\ {:ok, %{"success" => true}}, timeout \\ 5_000) do
    receive do
      {:"$gen_call", from, {:request, ^method, params}} ->
        GenServer.reply(from, reply)
        params

      {:"$gen_call", _from, {:request, other, params}} ->
        flunk("expected a #{method} request, got #{other}: #{inspect(params)}")
    after
      timeout -> flunk("no #{method} request was sent")
    end
  end

  # Receives the next request without answering it yet.
  def receive_request(method, timeout \\ 5_000) do
    receive do
      {:"$gen_call", from, {:request, ^method, params}} -> {from, params}
    after
      timeout -> flunk("no #{method} request was sent")
    end
  end

  def refute_request(timeout \\ 200) do
    receive do
      {:"$gen_call", _from, {:request, method, params}} ->
        flunk("unexpected #{method} request: #{inspect(params)}")
    after
      timeout -> :ok
    end
  end
end

defmodule Copilot.EventDispatchTest do
  # SDK protocol 4: tool calls, permission prompts, elicitations and commands
  # arrive as broadcast session events, answered with session RPCs.
  use ExUnit.Case, async: true

  import Copilot.EventDispatchTest.Rpc

  alias Copilot.Session
  alias Copilot.Types

  alias Copilot.Types.{
    CommandContext,
    CommandDefinition,
    ElicitationContext,
    ElicitationResult,
    PermissionRequest,
    PermissionRequestResult,
    Tool,
    ToolInvocation
  }

  defp start_session(opts) do
    {:ok, session} = Session.start_link([session_id: "s1", rpc: self()] ++ opts)
    session
  end

  defp dispatch(session, type, data) do
    Session.dispatch_event(session, %{"type" => type, "data" => data, "id" => "e-#{type}"})
    # The session handles casts in order: this call returns once the event was handled.
    "s1" = Session.session_id(session)
    :ok
  end

  defp tool_request(request_id, extra \\ %{}) do
    Map.merge(
      %{
        "requestId" => request_id,
        "sessionId" => "s1",
        "toolCallId" => "tc-#{request_id}",
        "toolName" => "encrypt_string",
        "arguments" => %{"input" => "Hello"}
      },
      extra
    )
  end

  defp encrypt_tool(handler), do: %Tool{name: "encrypt_string", handler: handler}

  defp permission_event(request_id, extra \\ %{}) do
    Map.merge(
      %{
        "requestId" => request_id,
        "permissionRequest" => %{
          "kind" => "custom-tool",
          "toolCallId" => "tc1",
          "toolName" => "encrypt_string"
        },
        "promptRequest" => %{"kind" => "custom-tool"},
        "agentMode" => "interactive"
      },
      extra
    )
  end

  # A tool whose handler reports its worker and waits for :release.
  defp blocking_tool(test_pid) do
    encrypt_tool(fn %{"input" => input}, _invocation ->
      send(test_pid, {:tool_started, self()})

      receive do
        :release -> String.upcase(input)
      end
    end)
  end

  describe "external_tool.requested" do
    test "runs the handler and answers with session.tools.handlePendingToolCall" do
      test_pid = self()

      tool =
        encrypt_tool(fn args, invocation ->
          send(test_pid, {:tool, args, invocation})
          String.upcase(args["input"])
        end)

      session = start_session(tools: [tool])

      dispatch(
        session,
        "external_tool.requested",
        tool_request("r1", %{"traceparent" => "00-abc-01"})
      )

      assert_receive {:tool, %{"input" => "Hello"},
                      %ToolInvocation{
                        session_id: "s1",
                        tool_call_id: "tc-r1",
                        tool_name: "encrypt_string",
                        arguments: %{"input" => "Hello"},
                        request_id: "r1",
                        traceparent: "00-abc-01"
                      }}

      assert answer_request("session.tools.handlePendingToolCall") == %{
               "sessionId" => "s1",
               "requestId" => "r1",
               "result" => %{
                 "textResultForLlm" => "HELLO",
                 "resultType" => "success",
                 "toolTelemetry" => %{}
               }
             }

      refute_request()
    end

    test "a raising handler answers with a non-empty error" do
      session = start_session(tools: [encrypt_tool(fn _args, _inv -> raise "encryption failed" end)])
      dispatch(session, "external_tool.requested", tool_request("r1"))

      assert answer_request("session.tools.handlePendingToolCall") == %{
               "sessionId" => "s1",
               "requestId" => "r1",
               "error" => "encryption failed"
             }

      refute_request()
    end

    test "ignores tools this client does not own, hasHandler false, and duplicates" do
      test_pid = self()
      session = start_session(tools: [blocking_tool(test_pid)])

      dispatch(session, "external_tool.requested", tool_request("r1", %{"toolName" => "other_tool"}))
      dispatch(session, "external_tool.requested", tool_request("r2", %{"hasHandler" => false}))
      refute_received {:tool_started, _}
      refute_request()

      dispatch(session, "external_tool.requested", tool_request("r3"))
      dispatch(session, "external_tool.requested", tool_request("r3"))
      assert_receive {:tool_started, worker}
      refute_receive {:tool_started, _}, 100
      send(worker, :release)

      assert %{"requestId" => "r3", "result" => %{"textResultForLlm" => "HELLO"}} =
               answer_request("session.tools.handlePendingToolCall")

      refute_request()
    end

    test "external_tool.completed after the answer was claimed does not cancel it" do
      session = start_session(tools: [blocking_tool(self())])
      dispatch(session, "external_tool.requested", tool_request("r1"))
      assert_receive {:tool_started, worker}
      send(worker, :release)

      # The answer is in flight when the runtime reports the call completed.
      {from, params} = receive_request("session.tools.handlePendingToolCall")
      assert params["result"]["textResultForLlm"] == "HELLO"
      dispatch(session, "external_tool.completed", %{"requestId" => "r1"})
      GenServer.reply(from, {:ok, %{"success" => true}})

      refute_request()
    end

    test "external_tool.completed before the handler returns drops the answer" do
      session = start_session(tools: [blocking_tool(self())])
      dispatch(session, "external_tool.requested", tool_request("r1"))
      assert_receive {:tool_started, worker}

      dispatch(session, "external_tool.completed", %{"requestId" => "r1"})
      send(worker, :release)

      refute_request()
    end

    test "success false is not an error, and a failed delivery is answered with the error" do
      session = start_session(tools: [encrypt_tool(fn %{"input" => input}, _ -> input end)])

      dispatch(session, "external_tool.requested", tool_request("r1"))
      answer_request("session.tools.handlePendingToolCall", {:ok, %{"success" => false}})
      refute_request()

      dispatch(session, "external_tool.requested", tool_request("r2"))

      assert %{"result" => _} =
               answer_request(
                 "session.tools.handlePendingToolCall",
                 {:error, %{"code" => -32602, "message" => "invalid result"}}
               )

      assert answer_request("session.tools.handlePendingToolCall") == %{
               "sessionId" => "s1",
               "requestId" => "r2",
               "error" => "invalid result"
             }

      refute_request()
    end
  end

  describe "tool progress" do
    test "report_progress sends session.tools.reportProgress and is best-effort" do
      test_pid = self()

      tool =
        encrypt_tool(fn %{"input" => input}, invocation ->
          assert ToolInvocation.report_progress(invocation, "encrypting") == :ok
          send(test_pid, {:invocation, invocation})
          String.upcase(input)
        end)

      session = start_session(tools: [tool])
      dispatch(session, "external_tool.requested", tool_request("r1"))

      # CLI 1.0.113 does not implement the method; the tool call still succeeds.
      assert answer_request(
               "session.tools.reportProgress",
               {:error, %{"code" => -32601, "message" => "Unhandled method session.tools.reportProgress"}}
             ) == %{"sessionId" => "s1", "requestId" => "r1", "message" => "encrypting"}

      assert %{"result" => %{"textResultForLlm" => "HELLO", "resultType" => "success"}} =
               answer_request("session.tools.handlePendingToolCall")

      # A retained invocation reports nothing once the handler has returned.
      assert_receive {:invocation, invocation}
      assert ToolInvocation.report_progress(invocation, "late") == :ok
      refute_request()

      # An invocation without a reporter does nothing.
      assert ToolInvocation.report_progress(%ToolInvocation{}, "ignored") == :ok
    end
  end

  describe "permission.requested" do
    test "answers with the protocol 4 kind, mapping legacy values" do
      test_pid = self()
      context = %{"outcome" => "prompted_user", "source" => "human_response", "surface" => "sdk"}

      handler = fn %PermissionRequest{} = request, invocation ->
        send(test_pid, {:permission, request, invocation})

        case invocation.request_id do
          "approved" -> %PermissionRequestResult{kind: :approved, rules: [%{"kind" => "x"}]}
          "approve-once" -> %PermissionRequestResult{kind: :approve_once}
          "session" -> %PermissionRequestResult{kind: :approve_for_session, decision_context: context}
          "denied" -> %PermissionRequestResult{kind: :denied_interactively_by_user}
          "rules" -> %PermissionRequestResult{kind: :denied_by_rules}
          "no-rule" -> %PermissionRequestResult{kind: :denied_no_approval_rule_and_could_not_request_from_user}
          "reject" -> %PermissionRequestResult{kind: :reject, feedback: "Not now"}
          "wire" -> %{"kind" => "denied-interactively-by-user"}
        end
      end

      session = start_session(on_permission_request: handler)

      expected = [
        {"approved", %{"kind" => "approve-once"}},
        {"approve-once", %{"kind" => "approve-once"}},
        {"session", %{"kind" => "approve-for-session"}},
        {"denied", %{"kind" => "reject"}},
        {"rules", %{"kind" => "reject"}},
        {"no-rule", %{"kind" => "reject"}},
        {"reject", %{"kind" => "reject", "feedback" => "Not now"}},
        {"wire", %{"kind" => "reject"}}
      ]

      for {request_id, result} <- expected do
        dispatch(session, "permission.requested", permission_event(request_id))
        params = answer_request("session.permissions.handlePendingPermissionRequest")
        assert %{"sessionId" => "s1", "requestId" => ^request_id, "result" => ^result} = params

        if request_id == "session" do
          assert params["decisionContext"] == context
        else
          refute Map.has_key?(params, "decisionContext")
        end
      end

      assert_received {:permission,
                       %PermissionRequest{kind: "custom-tool", tool_call_id: "tc1"} = request,
                       %{
                         session_id: "s1",
                         request_id: "approved",
                         prompt_request: %{"kind" => "custom-tool"},
                         agent_mode: "interactive"
                       }}

      assert request.extra == %{"toolName" => "encrypt_string"}
      refute_request()
    end

    test "a raising handler answers user-not-available; no-result answers nothing" do
      handler = fn _request, invocation ->
        case invocation.request_id do
          "raise" -> raise "no one is here"
          "no-result" -> %PermissionRequestResult{kind: :no_result}
        end
      end

      session = start_session(on_permission_request: handler)

      dispatch(session, "permission.requested", permission_event("raise"))

      assert answer_request("session.permissions.handlePendingPermissionRequest") == %{
               "sessionId" => "s1",
               "requestId" => "raise",
               "result" => %{"kind" => "user-not-available"}
             }

      dispatch(session, "permission.requested", permission_event("no-result"))
      refute_request()
    end

    test "ignores requests resolved by a hook and sessions without a handler" do
      test_pid = self()

      session =
        start_session(
          on_permission_request: fn _request, _inv ->
            send(test_pid, :handler_called)
            %PermissionRequestResult{kind: :approve_once}
          end
        )

      dispatch(session, "permission.requested", permission_event("p1", %{"resolvedByHook" => true}))
      refute_request()
      refute_received :handler_called

      bare = start_session([])
      dispatch(bare, "permission.requested", permission_event("p2"))
      refute_request()
    end

    test "success false is not an error" do
      session = start_session(on_permission_request: fn _, _ -> %PermissionRequestResult{kind: :reject} end)
      dispatch(session, "permission.requested", permission_event("p1"))
      answer_request("session.permissions.handlePendingPermissionRequest", {:ok, %{"success" => false}})
      refute_request()
    end
  end

  describe "elicitation.requested" do
    test "answers with session.ui.handlePendingElicitation" do
      test_pid = self()

      handler = fn %ElicitationContext{} = context ->
        send(test_pid, {:elicitation, context})

        case context.request_id do
          "accept" -> %ElicitationResult{action: "accept", content: %{"name" => "x"}, meta: %{"m" => 1}}
          "raise" -> raise "no form"
          "error" -> {:error, :unavailable}
        end
      end

      session = start_session(on_elicitation_request: handler)

      dispatch(session, "elicitation.requested", %{
        "requestId" => "accept",
        "message" => "Pick a name",
        "requestedSchema" => %{"type" => "object"},
        "mode" => "form",
        "_meta" => %{"ext" => 1}
      })

      assert answer_request("session.ui.handlePendingElicitation") == %{
               "sessionId" => "s1",
               "requestId" => "accept",
               "result" => %{"action" => "accept", "content" => %{"name" => "x"}, "_meta" => %{"m" => 1}}
             }

      assert_received {:elicitation,
                       %ElicitationContext{
                         session_id: "s1",
                         message: "Pick a name",
                         requested_schema: %{"type" => "object"},
                         mode: "form",
                         meta: %{"ext" => 1}
                       }}

      for request_id <- ["raise", "error"] do
        dispatch(session, "elicitation.requested", %{"requestId" => request_id, "message" => "m"})

        assert answer_request("session.ui.handlePendingElicitation") == %{
                 "sessionId" => "s1",
                 "requestId" => request_id,
                 "result" => %{"action" => "cancel"}
               }
      end

      bare = start_session([])
      dispatch(bare, "elicitation.requested", %{"requestId" => "e1", "message" => "m"})
      refute_request()
    end
  end

  describe "command.execute" do
    test "answers with session.commands.handlePendingCommand" do
      test_pid = self()

      commands = [
        %CommandDefinition{
          name: "deploy",
          description: "Deploy the app",
          handler: fn context ->
            send(test_pid, {:command, context})
            :ok
          end
        },
        %CommandDefinition{name: "fail", handler: fn _context -> {:error, "deploy target missing"} end},
        %CommandDefinition{name: "crash", handler: fn _context -> raise "crashed" end}
      ]

      session = start_session(commands: commands)

      dispatch(session, "command.execute", %{
        "requestId" => "c1",
        "command" => "/deploy prod",
        "commandName" => "deploy",
        "args" => "prod"
      })

      assert answer_request("session.commands.handlePendingCommand") == %{
               "sessionId" => "s1",
               "requestId" => "c1"
             }

      assert_received {:command,
                       %CommandContext{
                         session_id: "s1",
                         command: "/deploy prod",
                         command_name: "deploy",
                         args: "prod"
                       }}

      for {name, error} <- [
            {"fail", "deploy target missing"},
            {"crash", "crashed"},
            {"unknown", "Unknown command: unknown"}
          ] do
        dispatch(session, "command.execute", %{"requestId" => name, "commandName" => name, "command" => "/#{name}"})

        assert answer_request("session.commands.handlePendingCommand") == %{
                 "sessionId" => "s1",
                 "requestId" => name,
                 "error" => error
               }
      end
    end
  end

  describe "mcp.oauth_required" do
    test "answers with session.mcp.oauth.handlePendingRequest" do
      handler = fn request ->
        case request["requestId"] do
          "token" -> "secret-token"
          "map" -> %{"accessToken" => "t2", "tokenType" => "bearer", "expiresIn" => 60}
          "refresh" -> :runtime_refresh
          "raise" -> raise "no token"
        end
      end

      session = start_session(on_mcp_auth_request: handler)

      expected = [
        {"token", %{}, %{"kind" => "token", "accessToken" => "secret-token"}},
        {"map", %{}, %{"kind" => "token", "accessToken" => "t2", "tokenType" => "bearer", "expiresIn" => 60}},
        {"refresh", %{"runtimeRefreshSupported" => true}, %{"kind" => "runtimeRefresh"}},
        {"refresh", %{}, %{"kind" => "cancelled"}},
        {"raise", %{}, %{"kind" => "cancelled"}}
      ]

      for {request_id, extra, result} <- expected do
        dispatch(
          session,
          "mcp.oauth_required",
          Map.merge(%{"requestId" => request_id, "serverName" => "srv", "serverUrl" => "https://mcp"}, extra)
        )

        assert answer_request("session.mcp.oauth.handlePendingRequest") == %{
                 "sessionId" => "s1",
                 "requestId" => request_id,
                 "result" => result
               }
      end
    end
  end

  describe "session events" do
    test "keep the envelope, including occurredAt" do
      test_pid = self()
      session = start_session([])
      Session.on(session, fn event -> send(test_pid, {:event, event}) end)

      Session.dispatch_event(session, %{
        "type" => "assistant.message",
        "id" => "e1",
        "timestamp" => "2026-11-25T10:00:05.000Z",
        "occurredAt" => "2026-11-25T10:00:00.000Z",
        "data" => %{"content" => "hi"}
      })

      assert_receive {:event, event}
      assert Types.SessionEvent.occurred_at(event) == "2026-11-25T10:00:00.000Z"
      assert Types.SessionEvent.occurred_at(%{"type" => "session.idle"}) == nil
    end

    test "permission capabilities and configure wrappers" do
      session = start_session([])
      task = Task.async(fn -> Session.get_permission_capabilities(session) end)

      assert answer_request(
               "session.permissions.getCapabilities",
               {:ok, %{"assistedApproval" => true, "bypassPermissions" => false, "hostPolicyPreCheck" => true}}
             ) == %{"sessionId" => "s1"}

      assert {:ok,
              %Types.PermissionsCapabilities{
                assisted_approval: true,
                bypass_permissions: false,
                host_policy_pre_check: true
              }} = Task.await(task)

      task = Task.async(fn -> Session.configure_permissions(session, %{"approveAllReadPermissionRequests" => true}) end)

      assert answer_request("session.permissions.configure") == %{
               "sessionId" => "s1",
               "approveAllReadPermissionRequests" => true
             }

      assert {:ok, %{"success" => true}} = Task.await(task)
    end
  end
end

defmodule Copilot.EventDispatchTest.ClientTest do
  # Copilot.Client with the test process standing in for the JSON-RPC client.
  use ExUnit.Case, async: true

  import Copilot.EventDispatchTest.Rpc

  alias Copilot.{Client, JsonRpcClient, Session}

  alias Copilot.Types.{
    CommandDefinition,
    CopilotClientOptions,
    ElicitationResult,
    ExitPlanModeRequest,
    ExitPlanModeResponse,
    ExtensionSources,
    HostPolicyPreCheckOptions,
    HostPolicyPreCheckRequest,
    HostPolicyPreCheckResult,
    MCPLocalServerConfig,
    MCPRemoteServerConfig,
    PermissionRequestResult,
    ResumeSessionConfig,
    SessionConfig,
    Tool
  }

  setup do
    {:ok, client} = Client.start_link(%CopilotClientOptions{auto_start: false})
    test_pid = self()
    :sys.replace_state(client, fn state -> %{state | rpc: test_pid, connection_state: :connected} end)

    on_exit(fn ->
      Process.unlink(client)
      Process.exit(client, :kill)
    end)

    %{client: client}
  end

  defp encrypt_tool do
    %Tool{
      name: "encrypt_string",
      description: "Encrypts a string",
      parameters: %{"type" => "object", "properties" => %{"input" => %{"type" => "string"}}},
      handler: fn %{"input" => input}, _invocation -> String.upcase(input) end
    }
  end

  test "create sends the protocol 4 payload and enables the host policy pre-check", %{client: client} do
    test_pid = self()

    pre_check = %HostPolicyPreCheckOptions{
      policy_revision: 7,
      on_request: fn %HostPolicyPreCheckRequest{} = request ->
        send(test_pid, {:pre_check, request})
        %HostPolicyPreCheckResult{decision: "approve", policy_revision: request.policy_revision}
      end
    }

    config = %SessionConfig{
      tools: [encrypt_tool()],
      on_permission_request: fn _request, _inv -> %PermissionRequestResult{kind: :approve_once} end,
      commands: [%CommandDefinition{name: "deploy", handler: fn _context -> :ok end}],
      on_elicitation_request: fn _context -> %ElicitationResult{action: "cancel"} end,
      extension_sources: %ExtensionSources{plugins: false},
      extension_paths: [],
      mcp_servers: %{
        "local" => %MCPLocalServerConfig{command: "node", args: ["server.js"], defer_tools: "never"},
        "remote" => %MCPRemoteServerConfig{type: "http", url: "https://mcp.example.com", defer_tools: :auto},
        "plain" => %{"command" => "x", "deferTools" => "auto"}
      },
      host_policy_pre_check: pre_check
    }

    task = Task.async(fn -> Client.create_session(client, config) end)
    params = answer_request("session.create", {:ok, %{"sessionId" => "s1"}})

    assert params["permissions"] == %{"request" => true}

    assert params["tools"]["definitions"] == [
             %{
               "name" => "encrypt_string",
               "description" => "Encrypts a string",
               "parameters" => %{"type" => "object", "properties" => %{"input" => %{"type" => "string"}}},
               "hasHandler" => true
             }
           ]

    assert params["extensionSources"] == %{"plugins" => false}
    assert params["extensionPaths"] == []
    assert params["interaction"]["commands"] == [%{"name" => "deploy", "description" => ""}]
    assert params["interaction"]["requestElicitation"] == true
    assert params["interaction"]["requestExitPlanMode"] == false

    assert params["mcp"]["servers"] == %{
             "local" => %{"command" => "node", "args" => ["server.js"], "deferTools" => "never"},
             "remote" => %{"type" => "http", "url" => "https://mcp.example.com", "deferTools" => "auto"},
             "plain" => %{"command" => "x", "deferTools" => "auto"}
           }

    refute inspect(params) =~ "hostPolicyPreCheck"

    assert answer_request(
             "session.permissions.getCapabilities",
             {:ok, %{"assistedApproval" => false, "bypassPermissions" => true, "hostPolicyPreCheck" => true}}
           ) == %{"sessionId" => "s1"}

    assert answer_request("session.permissions.configure") == %{
             "sessionId" => "s1",
             "hostPolicyPreCheck" => %{"enabled" => true, "policyRevision" => 7}
           }

    assert {:ok, session} = Task.await(task)
    refute_request()

    # hostPolicy.preCheck is routed to the session's handler by sessionId.
    table = :sys.get_state(client).host_policy_handlers

    request = %{
      "sessionId" => "s1",
      "requestId" => "p1",
      "permissionRequest" => %{"kind" => "shell"},
      "promptRequest" => %{"kind" => "commands"},
      "agentMode" => "autopilot",
      "policyRevision" => 7
    }

    assert Client.handle_host_policy_pre_check(table, request) == %{
             "decision" => "approve",
             "policyRevision" => 7
           }

    assert_received {:pre_check,
                     %HostPolicyPreCheckRequest{
                       session_id: "s1",
                       request_id: "p1",
                       permission_request: %{"kind" => "shell"},
                       agent_mode: "autopilot",
                       policy_revision: 7
                     }}

    error =
      assert_raise JsonRpcClient.Error, fn ->
        Client.handle_host_policy_pre_check(table, %{request | "sessionId" => "other"})
      end

    assert error.code == -32600
    assert error.message == "Host policy pre-check owner is unavailable"

    # Destroying the session clears its handler.
    task = Task.async(fn -> Session.destroy(session) end)
    answer_request("session.destroy", {:ok, %{}})
    assert Task.await(task) == :ok

    assert_raise JsonRpcClient.Error, fn -> Client.handle_host_policy_pre_check(table, request) end
  end

  test "create without the new options omits them", %{client: client} do
    task = Task.async(fn -> Client.create_session(client, %SessionConfig{}) end)
    params = answer_request("session.create", {:ok, %{"sessionId" => "s2"}})

    refute Map.has_key?(params, "extensionSources")
    refute Map.has_key?(params, "extensionPaths")
    assert params["permissions"] == %{"request" => false}
    refute Map.has_key?(params["interaction"], "commands")
    assert {:ok, _session} = Task.await(task)
    # No host policy option: no capability check.
    refute_request()
  end

  test "resume sends extension options and configures only a supported pre-check", %{client: client} do
    pre_check = %HostPolicyPreCheckOptions{
      policy_revision: 0,
      on_request: fn request -> %{"decision" => "defer", "policyRevision" => request.policy_revision} end
    }

    config = %ResumeSessionConfig{
      extension_sources: %{user: true, project: false},
      extension_paths: [],
      host_policy_pre_check: pre_check
    }

    task = Task.async(fn -> Client.resume_session(client, "s3", config) end)
    params = answer_request("session.resume", {:ok, %{"sessionId" => "s3"}})
    assert params["sessionId"] == "s3"
    assert params["extensionSources"] == %{"user" => true, "project" => false}
    assert params["extensionPaths"] == []

    answer_request(
      "session.permissions.getCapabilities",
      {:ok, %{"assistedApproval" => true, "bypassPermissions" => true}}
    )

    assert {:ok, _session} = Task.await(task)
    # The runtime did not report hostPolicyPreCheck: true, so nothing is configured.
    refute_request()

    table = :sys.get_state(client).host_policy_handlers

    assert Client.handle_host_policy_pre_check(table, %{"sessionId" => "s3", "policyRevision" => 0}) ==
             %{"decision" => "defer", "policyRevision" => 0}
  end

  test "a failing capability check fails the create", %{client: client} do
    config = %SessionConfig{
      host_policy_pre_check: %HostPolicyPreCheckOptions{policy_revision: 1, on_request: fn _ -> nil end}
    }

    task = Task.async(fn -> Client.create_session(client, config) end)
    answer_request("session.create", {:ok, %{"sessionId" => "s4"}})
    error = %{"code" => -32603, "message" => "capabilities unavailable"}
    answer_request("session.permissions.getCapabilities", {:error, error})
    assert Task.await(task) == {:error, error}

    table = :sys.get_state(client).host_policy_handlers
    assert :ets.tab2list(table) == []
    assert :sys.get_state(client).sessions == %{}

    assert {:error, message} =
             Client.create_session(client, %SessionConfig{
               host_policy_pre_check: %HostPolicyPreCheckOptions{policy_revision: -1, on_request: fn _ -> nil end}
             })

    assert message =~ "host_policy_pre_check"
  end

  test "commands.list and contextBoard.getConsolidationPrompt", %{client: client} do
    task = Task.async(fn -> Client.list_commands(client, include_unavailable: true) end)
    commands = [%{"name" => "help", "description" => "Help", "kind" => "runtime", "allowDuringAgentExecution" => true}]
    assert answer_request("commands.list", {:ok, %{"commands" => commands}}) == %{"includeUnavailable" => true}
    assert {:ok, %{"commands" => ^commands}} = Task.await(task)

    task = Task.async(fn -> Client.list_commands(client) end)
    assert answer_request("commands.list", {:ok, %{"commands" => []}}) == %{}
    assert {:ok, %{"commands" => []}} = Task.await(task)

    task = Task.async(fn -> Client.get_context_board_consolidation_prompt(client) end)
    assert answer_request("contextBoard.getConsolidationPrompt", {:ok, %{"prompt" => "Consolidate the board"}}) == %{}
    assert {:ok, %{"prompt" => "Consolidate the board"}} = Task.await(task)
  end

  test "exitPlanMode.request reaches the session handler and returns the result unwrapped",
       %{client: client} do
    test_pid = self()

    handler = fn %ExitPlanModeRequest{} = request, %{session_id: session_id} ->
      send(test_pid, {:exit_plan_mode, request, session_id})
      %ExitPlanModeResponse{approved: true, selected_action: "interactive", feedback: "Looks good"}
    end

    task = Task.async(fn -> Client.create_session(client, %SessionConfig{on_exit_plan_mode_request: handler}) end)
    params = answer_request("session.create", {:ok, %{"sessionId" => "plan"}})
    assert params["interaction"]["requestExitPlanMode"] == true
    assert {:ok, _session} = Task.await(task)

    task = Task.async(fn -> Client.create_session(client, %SessionConfig{}) end)
    answer_request("session.create", {:ok, %{"sessionId" => "no-handler"}})
    assert {:ok, _session} = Task.await(task)

    request = %{
      "sessionId" => "plan",
      "summary" => "Add greeting.txt",
      "planContent" => "1. Create the file",
      "actions" => ["autopilot", "interactive", "exit_only"],
      "recommendedAction" => "interactive",
      "requestId" => "plan-1"
    }

    assert Client.handle_exit_plan_mode_request(client, request) == %{
             "approved" => true,
             "selectedAction" => "interactive",
             "feedback" => "Looks good"
           }

    assert_received {:exit_plan_mode,
                     %ExitPlanModeRequest{
                       summary: "Add greeting.txt",
                       plan_content: "1. Create the file",
                       actions: ["autopilot", "interactive", "exit_only"],
                       recommended_action: "interactive",
                       request_id: "plan-1"
                     }, "plan"}

    assert Client.handle_exit_plan_mode_request(client, %{request | "sessionId" => "no-handler"}) ==
             %{"approved" => true}

    assert_raise RuntimeError, ~r/Session not found/, fn ->
      Client.handle_exit_plan_mode_request(client, %{request | "sessionId" => "missing"})
    end

    assert_raise RuntimeError, ~r/Invalid exit plan mode request/, fn ->
      Client.handle_exit_plan_mode_request(client, Map.delete(request, "actions"))
    end
  end
end

defmodule Copilot.EventDispatchTest.CliPathTest do
  # Changes the COPILOT_CLI_PATH environment variable.
  use ExUnit.Case, async: false

  alias Copilot.Client
  alias Copilot.Types.CopilotClientOptions

  setup do
    previous = System.get_env("COPILOT_CLI_PATH")

    on_exit(fn ->
      if previous,
        do: System.put_env("COPILOT_CLI_PATH", previous),
        else: System.delete_env("COPILOT_CLI_PATH")
    end)
  end

  test "COPILOT_CLI_PATH is used when no cli_path is configured; cli_path wins" do
    System.put_env("COPILOT_CLI_PATH", "/nonexistent/env-copilot")

    {:ok, client} = Client.start_link(%CopilotClientOptions{auto_start: false})
    assert {:error, message} = Client.start(client)
    assert message =~ "/nonexistent/env-copilot"

    {:ok, client} =
      Client.start_link(%CopilotClientOptions{cli_path: "/nonexistent/option-copilot", auto_start: false})

    assert {:error, message} = Client.start(client)
    assert message =~ "/nonexistent/option-copilot"
    refute message =~ "env-copilot"
  end
end
