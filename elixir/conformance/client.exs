# Protocol conformance client for the Elixir SDK (scenarios and result format:
# test/conformance/README.md). It uses only the SDK's public API, so it doubles
# as a usage example: a custom tool with a permission handler, tool progress,
# and an ask_user handler.
#
# Run it through the runner from elixir/ after conformance/build.sh:
#   node ../test/conformance/run.mjs --scenario all -- bash conformance/client.sh

defmodule Copilot.Conformance do
  alias Copilot.{Client, DefineTool, Session}

  alias Copilot.Types.{
    CopilotClientOptions,
    MessageOptions,
    PermissionRequest,
    PermissionRequestResult,
    SessionConfig,
    ToolInvocation,
    UserInputRequest,
    UserInputResponse
  }

  @scenarios ~w(tools permission-reject tool-progress ask-user)
  @model "claude-sonnet-4.5"
  @tool_prompt "Use encrypt_string to encrypt this string: Hello"
  @ask_user_prompt "Ask me to choose between 'Option A' and 'Option B' using the ask_user tool. Wait for my response before continuing."

  def main do
    # A crash of a linked SDK process must still end with a result line.
    Process.flag(:trap_exit, true)
    Logger.configure(level: :warning)

    scenario = System.get_env("CONFORMANCE_SCENARIO", "")
    {:ok, recorder} = Agent.start_link(fn -> empty_result(scenario) end)

    failure =
      if scenario in @scenarios do
        try do
          run(scenario, recorder)
          nil
        rescue
          error -> "#{inspect(error.__struct__)}: #{Exception.message(error)}"
        catch
          kind, reason -> Exception.format_banner(kind, reason)
        end
      else
        "unknown scenario #{inspect(scenario)}; expected one of #{Enum.join(@scenarios, ", ")}"
      end

    result = Agent.get(recorder, & &1)
    result = if failure && result["error"] == nil, do: %{result | "error" => failure}, else: result
    IO.puts("CONFORMANCE_RESULT " <> Jason.encode!(result))
  end

  defp empty_result(scenario) do
    %{
      "scenario" => scenario,
      "toolCalls" => [],
      "permissionRequests" => [],
      "progressMessages" => [],
      "userInputRequests" => [],
      "finalMessage" => "",
      "error" => nil
    }
  end

  defp record(recorder, field, entry) do
    Agent.update(recorder, fn result -> Map.update!(result, field, &(&1 ++ [entry])) end)
  end

  defp record_error(recorder, message) do
    Agent.update(recorder, fn
      %{"error" => nil} = result -> %{result | "error" => message}
      result -> result
    end)
  end

  defp run(scenario, recorder) do
    work_dir = System.fetch_env!("CONFORMANCE_WORK_DIR")
    limit = String.to_integer(System.get_env("CONFORMANCE_TIMEOUT_SECONDS", "180"))
    # Report our own timeout before the runner's per-scenario limit kills us.
    wait_ms = max(10, limit - 20) * 1_000

    # No cli_path: the SDK starts the CLI named by COPILOT_CLI_PATH over stdio,
    # in the work directory, with the inherited environment (no token needed).
    {:ok, client} = Client.start_link(%CopilotClientOptions{cwd: work_dir, auto_start: false})

    try do
      case Client.start(client) do
        :ok -> :ok
        {:error, reason} -> raise "Client.start failed: #{inspect(reason)}"
      end

      config = %SessionConfig{
        model: @model,
        working_directory: work_dir,
        on_permission_request: fn %PermissionRequest{kind: kind}, _invocation ->
          record(recorder, "permissionRequests", %{"kind" => kind})

          if scenario == "permission-reject",
            do: %PermissionRequestResult{kind: :reject},
            else: %PermissionRequestResult{kind: :approve_once}
        end
      }

      config =
        if scenario == "ask-user" do
          %{
            config
            | on_user_input_request: fn %UserInputRequest{question: question}, _invocation ->
                record(recorder, "userInputRequests", %{"question" => question})
                %UserInputResponse{answer: "Option A", was_freeform: false}
              end
          }
        else
          %{config | tools: [encrypt_tool(scenario, recorder)]}
        end

      session =
        case Client.create_session(client, config) do
          {:ok, session} -> session
          {:error, reason} -> raise "create_session failed: #{inspect(reason)}"
        end

      main = self()
      Session.on(session, fn event -> send(main, {:session_event, event}) end)

      prompt = if scenario == "ask-user", do: @ask_user_prompt, else: @tool_prompt

      case Session.send(session, %MessageOptions{prompt: prompt}) do
        {:ok, _message_id} -> :ok
        {:error, reason} -> raise "send failed: #{inspect(reason)}"
      end

      deadline = System.monotonic_time(:millisecond) + wait_ms
      final_message = await_idle(recorder, deadline, "", wait_ms)
      Agent.update(recorder, &Map.put(&1, "finalMessage", final_message))
      Session.detach(session)
    after
      Client.stop(client)
    end
  end

  defp encrypt_tool(scenario, recorder) do
    DefineTool.define("encrypt_string",
      description: "Encrypts a string",
      parameters: %{
        "type" => "object",
        "properties" => %{"input" => %{"type" => "string", "description" => "String to encrypt"}},
        "required" => ["input"]
      },
      handler: fn arguments, %ToolInvocation{} = invocation ->
        arguments = if is_binary(arguments), do: Jason.decode!(arguments), else: arguments
        record(recorder, "toolCalls", %{"name" => invocation.tool_name, "arguments" => arguments})

        if scenario == "tool-progress" do
          # Best-effort by contract: never raises, even on runtimes without the method.
          ToolInvocation.report_progress(invocation, "encrypting")
        end

        String.upcase(arguments["input"])
      end
    )
  end

  # Returns the content of the last assistant.message before session.idle.
  defp await_idle(recorder, deadline, last_message, wait_ms) do
    remaining = max(0, deadline - System.monotonic_time(:millisecond))

    receive do
      # Sub-agent events never end the main turn.
      {:session_event, %{"agentId" => agent_id}} when is_binary(agent_id) and agent_id != "" ->
        await_idle(recorder, deadline, last_message, wait_ms)

      {:session_event, %{"type" => "assistant.message", "data" => data}} ->
        await_idle(recorder, deadline, data["content"] || "", wait_ms)

      {:session_event, %{"type" => "tool.execution_progress", "data" => data}} ->
        record(recorder, "progressMessages", data["progressMessage"])
        await_idle(recorder, deadline, last_message, wait_ms)

      {:session_event, %{"type" => "session.error", "data" => data}} ->
        record_error(recorder, "session.error: #{data["message"]}")
        await_idle(recorder, deadline, last_message, wait_ms)

      {:session_event, %{"type" => "session.idle"}} ->
        last_message

      {:session_event, _event} ->
        await_idle(recorder, deadline, last_message, wait_ms)
    after
      remaining ->
        record_error(recorder, "timed out after #{div(wait_ms, 1_000)}s waiting for session.idle")
        last_message
    end
  end
end

Copilot.Conformance.main()
