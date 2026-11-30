defmodule Copilot.Session do
  @moduledoc """
  Represents a single conversation session with the Copilot CLI.

  A session maintains conversation state, handles events, and manages tool
  execution. Sessions are created via `Copilot.Client.create_session/2` or
  resumed via `Copilot.Client.resume_session/3`.

  ## Event subscriptions

  Use `on/2` (all events) or `on/3` (typed events) to subscribe. The returned
  reference can be passed to `off/2` to unsubscribe.

  ## Tool calls, permissions, elicitation and commands

  The runtime broadcasts these requests as session events
  (`external_tool.requested`, `permission.requested`, `elicitation.requested`,
  `command.execute`, `mcp.oauth_required`). The session runs the matching
  handler in its own process and answers with the session RPC
  (`session.tools.handlePendingToolCall`,
  `session.permissions.handlePendingPermissionRequest`,
  `session.ui.handlePendingElicitation`, `session.commands.handlePendingCommand`,
  `session.mcp.oauth.handlePendingRequest`). Requests for tools this client does
  not own are left to the client that owns them.

  ## Example

      {:ok, session} = Copilot.Client.create_session(client)
      ref = Copilot.Session.on(session, fn event -> IO.inspect(event) end)
      {:ok, response} = Copilot.Session.send_and_wait(session, %MessageOptions{prompt: "Hi"})
      Copilot.Session.off(session, ref)
      Copilot.Session.destroy(session)
  """

  use GenServer
  require Logger

  alias Copilot.JsonRpcClient
  alias Copilot.Types
  alias Copilot.Types.{
    MessageOptions,
    Tool,
    ToolResult,
    ToolInvocation,
    PermissionRequest,
    PermissionRequestResult,
    UserInputRequest,
    UserInputResponse,
    SessionHooks,
    CommandContext,
    ElicitationContext,
    ElicitationResult
  }

  # ---------------------------------------------------------------------------
  # State
  # ---------------------------------------------------------------------------

  defmodule State do
    @moduledoc false
    @type t :: %__MODULE__{
            session_id: String.t(),
            rpc: pid(),
            workspace_path: String.t() | nil,
            tool_handlers: %{String.t() => fun()},
            permission_handler: fun() | nil,
            user_input_handler: fun() | nil,
            exit_plan_mode_handler: fun() | nil,
            hooks: SessionHooks.t() | nil,
            event_handlers: [{reference(), fun()}],
            typed_event_handlers: %{String.t() => [{reference(), fun()}]},
            waiters: [{reference(), pid(), any()}],
            trace_context_provider: fun() | nil,
            shell_authentication_handler: fun() | nil,
            memory_store: fun() | nil,
            github_token_registration: String.t() | nil,
            token_providers: :ets.tid() | nil,
            pending_tools: %{String.t() => pid()},
            command_handlers: %{String.t() => fun()},
            elicitation_handler: fun() | nil,
            mcp_auth_handler: fun() | nil,
            host_policy_handlers: :ets.tid() | nil
          }
    defstruct session_id: "",
              rpc: nil,
              workspace_path: nil,
              tool_handlers: %{},
              permission_handler: nil,
              user_input_handler: nil,
              exit_plan_mode_handler: nil,
              hooks: nil,
              event_handlers: [],
              typed_event_handlers: %{},
              waiters: [],
              trace_context_provider: nil,
              shell_authentication_handler: nil,
              memory_store: nil,
              github_token_registration: nil,
              token_providers: nil,
              # external_tool.requested requests being answered: requestId => worker
              pending_tools: %{},
              command_handlers: %{},
              elicitation_handler: nil,
              mcp_auth_handler: nil,
              # The client's host policy pre-check registry (cleared on destroy)
              host_policy_handlers: nil
  end

  # ---------------------------------------------------------------------------
  # Public API
  # ---------------------------------------------------------------------------

  @doc false
  @spec start_link(keyword()) :: GenServer.on_start()
  def start_link(opts) do
    GenServer.start_link(__MODULE__, opts)
  end

  @doc """
  Send a message to the session (fire-and-forget).

  Returns `{:ok, message_id}` on success.
  """
  @spec send(GenServer.server(), MessageOptions.t()) :: {:ok, String.t()} | {:error, any()}
  def send(session, %MessageOptions{} = options) do
    GenServer.call(session, {:send, options}, 30_000)
  end

  @doc """
  Send a message and wait for the session to become idle.

  Returns `{:ok, assistant_message_event | nil}` when done,
  or `{:error, reason}` on timeout/error.
  """
  @spec send_and_wait(GenServer.server(), MessageOptions.t(), timeout()) ::
          {:ok, map() | nil} | {:error, any()}
  def send_and_wait(session, %MessageOptions{} = options, timeout \\ 60_000) do
    GenServer.call(session, {:send_and_wait, options, timeout}, timeout + 5_000)
  end

  @doc """
  Subscribe to all session events.

  Returns a reference for unsubscribing with `off/2`.
  """
  @spec on(GenServer.server(), (map() -> any())) :: reference()
  def on(session, handler) when is_function(handler, 1) do
    GenServer.call(session, {:subscribe, handler})
  end

  @doc """
  Subscribe to a specific event type (e.g. `"assistant.message"`).

  Returns a reference for unsubscribing with `off/2`.
  """
  @spec on(GenServer.server(), String.t(), (map() -> any())) :: reference()
  def on(session, event_type, handler) when is_binary(event_type) and is_function(handler, 1) do
    GenServer.call(session, {:subscribe_typed, event_type, handler})
  end

  @doc "Unsubscribe an event handler by reference."
  @spec off(GenServer.server(), reference()) :: :ok
  def off(session, ref) do
    GenServer.cast(session, {:unsubscribe, ref})
  end

  @doc "Get metadata for this session."
  @spec get_metadata(GenServer.server()) :: {:ok, map()} | {:error, any()}
  def get_metadata(session) do
    GenServer.call(session, :get_metadata, 30_000)
  end

  @doc "Get all session messages/events from history."
  @spec get_messages(GenServer.server()) :: {:ok, [map()]} | {:error, any()}
  def get_messages(session) do
    GenServer.call(session, :get_messages, 30_000)
  end

  @doc "Get the session ID."
  @spec session_id(GenServer.server()) :: String.t()
  def session_id(session) do
    GenServer.call(session, :session_id)
  end

  @doc "Get the workspace path (when infinite sessions are enabled)."
  @spec workspace_path(GenServer.server()) :: String.t() | nil
  def workspace_path(session) do
    GenServer.call(session, :workspace_path)
  end

  @doc "Abort the currently processing message."
  @spec abort(GenServer.server()) :: :ok | {:error, any()}
  def abort(session) do
    GenServer.call(session, :abort, 10_000)
  end

  @doc "Destroy this session and release all resources."
  @spec destroy(GenServer.server()) :: :ok
  def destroy(session) do
    GenServer.call(session, :destroy, 10_000)
  catch
    :exit, _ -> :ok
  end

  @doc """
  Detach from the session on the server (`session.detach`, falling back to
  `session.destroy` on older CLIs) and stop this process. Session state on
  disk is preserved, so the session can be resumed later.
  """
  @spec detach(GenServer.server()) :: :ok | {:error, any()}
  def detach(session) do
    GenServer.call(session, :detach, 10_000)
  catch
    :exit, _ -> :ok
  end

  @doc """
  Change the Auto routing preference without changing the selected model
  (`session.model.switchAutoTier`). Experimental. `tier` is `"efficiency"`,
  `"balance"`, `"intelligence"`, or `"fast"`; pass `nil` to return to the
  provider's default Auto routing.
  """
  @spec switch_auto_tier(GenServer.server(), String.t() | nil) :: {:ok, map()} | {:error, any()}
  def switch_auto_tier(session, tier) do
    GenServer.call(session, {:switch_auto_tier, tier}, 30_000)
  end

  @doc "Get the managed (enterprise) settings in effect (`session.managedSettings.get`)."
  @spec get_managed_settings(GenServer.server()) :: {:ok, map()} | {:error, any()}
  def get_managed_settings(session) do
    GenServer.call(session, :get_managed_settings, 30_000)
  end

  @doc "Re-run the managed-settings policy helper (`session.managedSettings.recheckPolicyHelper`)."
  @spec recheck_policy_helper(GenServer.server()) :: {:ok, map()} | {:error, any()}
  def recheck_policy_helper(session) do
    GenServer.call(session, :recheck_policy_helper, 30_000)
  end

  @doc """
  Change the permission mode (`session.permissions.setMode`): `"manual"`,
  `"assisted"`, or `"allow-all"`. Experimental. A refused change returns
  `success: false` and, when known, `reason: "managed_policy"`
  (`Copilot.Types.PermissionModeRefusal.managed_policy/0`).
  """
  @spec set_permission_mode(GenServer.server(), String.t()) ::
          {:ok, Types.PermissionsSetModeResult.t()} | {:error, any()}
  def set_permission_mode(session, mode) do
    GenServer.call(session, {:set_permission_mode, mode}, 30_000)
  end

  @doc """
  Read the session's permission capabilities
  (`session.permissions.getCapabilities`): `assisted_approval`,
  `bypass_permissions`, and `host_policy_pre_check` (`nil` when the runtime
  does not report it).
  """
  @spec get_permission_capabilities(GenServer.server()) ::
          {:ok, Types.PermissionsCapabilities.t()} | {:error, any()}
  def get_permission_capabilities(session) do
    GenServer.call(session, :get_permission_capabilities, 30_000)
  end

  @doc """
  Configure the session's permission behavior (`session.permissions.configure`).
  `params` is the wire-shaped `PermissionsConfigureParams` map; every member is
  optional and only the given members change, for example
  `%{"hostPolicyPreCheck" => %{"enabled" => true, "policyRevision" => 3}}`,
  `"approveAllToolPermissionRequests"`, `"approveAllReadPermissionRequests"`,
  `"assistedApprovalInstructions"` or `"hostPolicyPermissionHandler"`.
  Returns `{:ok, %{"success" => boolean}}`.
  """
  @spec configure_permissions(GenServer.server(), map()) :: {:ok, map()} | {:error, any()}
  def configure_permissions(session, params) when is_map(params) do
    GenServer.call(session, {:configure_permissions, params}, 30_000)
  end

  @doc false
  @spec shell_authentication_handler(GenServer.server()) :: fun() | nil
  def shell_authentication_handler(session) do
    GenServer.call(session, :shell_authentication_handler)
  end

  @doc false
  @spec memory_store(GenServer.server()) :: fun() | nil
  def memory_store(session) do
    GenServer.call(session, :memory_store)
  end

  # ---------------------------------------------------------------------------
  # Internal API (called by Client)
  # ---------------------------------------------------------------------------

  @doc false
  @spec dispatch_event(GenServer.server(), map()) :: :ok
  def dispatch_event(session, event) do
    GenServer.cast(session, {:dispatch_event, event})
  end

  @doc false
  @spec handle_user_input_request(GenServer.server(), UserInputRequest.t()) ::
          {:ok, map()} | {:error, String.t()}
  def handle_user_input_request(session, request) do
    GenServer.call(session, {:handle_user_input_request, request}, 120_000)
  end

  @doc false
  @spec handle_hooks_invoke(GenServer.server(), String.t(), any()) ::
          {:ok, any()} | {:error, String.t()}
  def handle_hooks_invoke(session, hook_type, input) do
    GenServer.call(session, {:handle_hooks_invoke, hook_type, input}, 30_000)
  end

  @doc """
  Register a handler for exit plan mode requests (`exitPlanMode.request`),
  replacing the `on_exit_plan_mode_request` session option. The runtime only
  sends these requests to sessions created or resumed with
  `on_exit_plan_mode_request` set (`interaction.requestExitPlanMode`).
  """
  @spec register_exit_plan_mode_handler(GenServer.server(), fun()) :: :ok
  def register_exit_plan_mode_handler(session, handler) do
    GenServer.call(session, {:register_exit_plan_mode_handler, handler})
  end

  @doc false
  @spec exit_plan_mode_handler(GenServer.server()) :: fun() | nil
  def exit_plan_mode_handler(session) do
    GenServer.call(session, :exit_plan_mode_handler)
  end

  # ---------------------------------------------------------------------------
  # GenServer Callbacks
  # ---------------------------------------------------------------------------

  @impl true
  def init(opts) do
    session_id = Keyword.fetch!(opts, :session_id)
    rpc = Keyword.fetch!(opts, :rpc)
    workspace_path = Keyword.get(opts, :workspace_path)
    tools = Keyword.get(opts, :tools)
    on_permission_request = Keyword.get(opts, :on_permission_request)
    on_user_input_request = Keyword.get(opts, :on_user_input_request)
    hooks = Keyword.get(opts, :hooks)
    trace_context_provider = Keyword.get(opts, :trace_context_provider)

    tool_handlers =
      if tools do
        tools
        |> Enum.filter(fn %Tool{handler: handler} -> is_function(handler) end)
        |> Enum.map(fn %Tool{name: name, handler: handler} -> {name, handler} end)
        |> Map.new()
      else
        %{}
      end

    command_handlers =
      (Keyword.get(opts, :commands) || [])
      |> Enum.flat_map(fn
        %{name: name, handler: handler} when is_binary(name) and is_function(handler) ->
          [{name, handler}]

        _ ->
          []
      end)
      |> Map.new()

    {:ok,
     %State{
       session_id: session_id,
       rpc: rpc,
       workspace_path: workspace_path,
       tool_handlers: tool_handlers,
       permission_handler: on_permission_request,
       user_input_handler: on_user_input_request,
       exit_plan_mode_handler: Keyword.get(opts, :on_exit_plan_mode_request),
       hooks: hooks,
       trace_context_provider: trace_context_provider,
       shell_authentication_handler: Keyword.get(opts, :on_shell_authentication_request),
       memory_store: Keyword.get(opts, :store_memory),
       github_token_registration: Keyword.get(opts, :github_token_registration),
       token_providers: Keyword.get(opts, :token_providers),
       command_handlers: command_handlers,
       elicitation_handler: Keyword.get(opts, :on_elicitation_request),
       mcp_auth_handler: Keyword.get(opts, :on_mcp_auth_request),
       host_policy_handlers: Keyword.get(opts, :host_policy_handlers)
     }}
  end

  @impl true
  def handle_call({:send, options}, _from, state) do
    params = send_params(options, state)

    case JsonRpcClient.request(state.rpc, "session.send", params, 30_000) do
      {:ok, %{"messageId" => mid}} -> {:reply, {:ok, mid}, state}
      {:ok, _} -> {:reply, {:ok, nil}, state}
      {:error, _} = err -> {:reply, err, state}
    end
  end

  def handle_call({:send_and_wait, options, timeout}, from, state) do
    # Register a waiter that tracks the idle event
    waiter_ref = make_ref()

    waiter = %{
      ref: waiter_ref,
      from: from,
      last_assistant_message: nil,
      timer_ref: nil
    }

    # Set up a timeout timer
    timer_ref = Process.send_after(self(), {:waiter_timeout, waiter_ref}, timeout)
    waiter = %{waiter | timer_ref: timer_ref}

    state = %{state | waiters: [waiter | state.waiters]}

    # Now send the message
    params = send_params(options, state)

    case JsonRpcClient.request(state.rpc, "session.send", params, 30_000) do
      {:ok, _} ->
        # Don't reply yet -- we wait for session.idle
        {:noreply, state}

      {:error, reason} ->
        # Clean up waiter and reply with error
        Process.cancel_timer(timer_ref)
        state = remove_waiter(state, waiter_ref)
        {:reply, {:error, reason}, state}
    end
  end

  def handle_call({:subscribe, handler}, _from, state) do
    ref = make_ref()
    handlers = [{ref, handler} | state.event_handlers]
    {:reply, ref, %{state | event_handlers: handlers}}
  end

  def handle_call({:subscribe_typed, event_type, handler}, _from, state) do
    ref = make_ref()
    typed = state.typed_event_handlers
    existing = Map.get(typed, event_type, [])
    typed = Map.put(typed, event_type, [{ref, handler} | existing])
    {:reply, ref, %{state | typed_event_handlers: typed}}
  end

  def handle_call(:get_metadata, _from, state) do
    case JsonRpcClient.request(state.rpc, "session.getMetadata", %{"sessionId" => state.session_id}, 30_000) do
      {:ok, result} -> {:reply, {:ok, result}, state}
      {:error, _} = err -> {:reply, err, state}
    end
  end

  def handle_call(:get_messages, _from, state) do
    case JsonRpcClient.request(state.rpc, "session.getMessages", %{"sessionId" => state.session_id}, 30_000) do
      {:ok, %{"events" => events}} -> {:reply, {:ok, events}, state}
      {:error, _} = err -> {:reply, err, state}
    end
  end

  def handle_call(:session_id, _from, state) do
    {:reply, state.session_id, state}
  end

  def handle_call(:workspace_path, _from, state) do
    {:reply, state.workspace_path, state}
  end

  def handle_call(:abort, _from, state) do
    case JsonRpcClient.request(state.rpc, "session.abort", %{"sessionId" => state.session_id}) do
      {:ok, _} -> {:reply, :ok, state}
      {:error, _} = err -> {:reply, err, state}
    end
  end

  def handle_call(:destroy, _from, state) do
    JsonRpcClient.request(state.rpc, "session.destroy", %{"sessionId" => state.session_id})
    {:stop, :normal, :ok, release_resources(state)}
  end

  def handle_call(:detach, _from, state) do
    params = %{"sessionId" => state.session_id}

    result =
      case JsonRpcClient.request(state.rpc, "session.detach", params) do
        # Older CLIs without session.detach
        {:error, %{"code" => -32601}} -> JsonRpcClient.request(state.rpc, "session.destroy", params)
        other -> other
      end

    case result do
      {:error, _} = err -> {:reply, err, state}
      {:ok, _} -> {:stop, :normal, :ok, release_resources(state)}
    end
  end

  def handle_call({:switch_auto_tier, tier}, _from, state) do
    params = %{"sessionId" => state.session_id, "autoTier" => tier}
    {:reply, JsonRpcClient.request(state.rpc, "session.model.switchAutoTier", params, 30_000), state}
  end

  def handle_call(:get_managed_settings, _from, state) do
    params = %{"sessionId" => state.session_id}
    {:reply, JsonRpcClient.request(state.rpc, "session.managedSettings.get", params, 30_000), state}
  end

  def handle_call(:recheck_policy_helper, _from, state) do
    params = %{"sessionId" => state.session_id}

    {:reply,
     JsonRpcClient.request(state.rpc, "session.managedSettings.recheckPolicyHelper", params, 30_000),
     state}
  end

  def handle_call({:set_permission_mode, mode}, _from, state) do
    params = %{"sessionId" => state.session_id, "mode" => mode}

    case JsonRpcClient.request(state.rpc, "session.permissions.setMode", params, 30_000) do
      {:ok, result} when is_map(result) ->
        {:reply, {:ok, Types.PermissionsSetModeResult.from_map(result)}, state}

      other ->
        {:reply, other, state}
    end
  end

  def handle_call(:shell_authentication_handler, _from, state) do
    {:reply, state.shell_authentication_handler, state}
  end

  def handle_call(:memory_store, _from, state) do
    {:reply, state.memory_store, state}
  end

  def handle_call(:get_permission_capabilities, _from, state) do
    params = %{"sessionId" => state.session_id}

    case JsonRpcClient.request(state.rpc, "session.permissions.getCapabilities", params, 30_000) do
      {:ok, result} when is_map(result) ->
        {:reply, {:ok, Types.PermissionsCapabilities.from_map(result)}, state}

      {:ok, other} ->
        {:reply, {:error, {:unexpected_result, other}}, state}

      {:error, _} = err ->
        {:reply, err, state}
    end
  end

  def handle_call({:configure_permissions, params}, _from, state) do
    params = Map.put(params, "sessionId", state.session_id)
    {:reply, JsonRpcClient.request(state.rpc, "session.permissions.configure", params, 30_000), state}
  end

  # ---------------------------------------------------------------------------
  # External tool calls (external_tool.requested)
  # ---------------------------------------------------------------------------

  # A worker that finished its handler claims the request before answering it.
  # A request that external_tool.completed already settled (another client
  # answered, or the call was cancelled) is no longer pending, so its answer is
  # dropped; once claimed, a later external_tool.completed changes nothing.
  def handle_call({:claim_tool_request, request_id, worker}, _from, state) do
    case Map.get(state.pending_tools, request_id) do
      ^worker ->
        {:reply, true, %{state | pending_tools: Map.delete(state.pending_tools, request_id)}}

      _ ->
        {:reply, false, state}
    end
  end

  # ---------------------------------------------------------------------------
  # User input request handling
  # ---------------------------------------------------------------------------

  def handle_call({:handle_user_input_request, request}, _from, state) do
    case state.user_input_handler do
      nil ->
        {:reply, {:error, "User input requested but no handler registered"}, state}

      handler ->
        try do
          result = handler.(request, %{session_id: state.session_id})
          {:reply, {:ok, UserInputResponse.to_map(result)}, state}
        rescue
          e ->
            {:reply, {:error, Exception.message(e)}, state}
        end
    end
  end

  # ---------------------------------------------------------------------------
  # Hooks invocation
  # ---------------------------------------------------------------------------

  def handle_call({:handle_hooks_invoke, hook_type, input}, _from, state) do
    case state.hooks do
      nil ->
        {:reply, {:ok, nil}, state}

      hooks ->
        case SessionHooks.handler_for(hooks, hook_type) do
          nil ->
            {:reply, {:ok, nil}, state}

          handler ->
            try do
              result = handler.(input, %{session_id: state.session_id})
              {:reply, {:ok, result}, state}
            rescue
              e ->
                Logger.warning("Hook handler error: #{inspect(e)}")
                {:reply, {:ok, nil}, state}
            end
        end
    end
  end

  # ---------------------------------------------------------------------------
  # Exit plan mode handling (the handler runs in the request's process)
  # ---------------------------------------------------------------------------

  def handle_call({:register_exit_plan_mode_handler, handler}, _from, state) do
    {:reply, :ok, %{state | exit_plan_mode_handler: handler}}
  end

  def handle_call(:exit_plan_mode_handler, _from, state) do
    {:reply, state.exit_plan_mode_handler, state}
  end

  # ---------------------------------------------------------------------------
  # Event dispatch
  # ---------------------------------------------------------------------------

  @impl true
  def handle_cast({:dispatch_event, event}, state) do
    # Requests that arrive as broadcast events (tool calls, permissions,
    # elicitation, commands, MCP OAuth) start their handler in a worker.
    state = handle_broadcast_event(event, state)
    event_type = event["type"]

    # Dispatch to typed handlers
    typed_handlers = Map.get(state.typed_event_handlers, event_type, [])

    for {_ref, handler} <- typed_handlers do
      try do
        handler.(event)
      rescue
        e -> Logger.warning("Typed event handler error: #{inspect(e)}")
      end
    end

    # Dispatch to wildcard handlers
    for {_ref, handler} <- state.event_handlers do
      try do
        handler.(event)
      rescue
        e -> Logger.warning("Event handler error: #{inspect(e)}")
      end
    end

    # Check waiters
    state = process_waiters(event, state)

    {:noreply, state}
  end

  def handle_cast({:unsubscribe, ref}, state) do
    event_handlers = Enum.reject(state.event_handlers, fn {r, _} -> r == ref end)

    typed_event_handlers =
      Map.new(state.typed_event_handlers, fn {type, handlers} ->
        {type, Enum.reject(handlers, fn {r, _} -> r == ref end)}
      end)

    {:noreply, %{state | event_handlers: event_handlers, typed_event_handlers: typed_event_handlers}}
  end

  # ---------------------------------------------------------------------------
  # Waiter timeout
  # ---------------------------------------------------------------------------

  @impl true
  def handle_info({:waiter_timeout, waiter_ref}, state) do
    case Enum.find(state.waiters, fn w -> w.ref == waiter_ref end) do
      nil ->
        {:noreply, state}

      waiter ->
        GenServer.reply(waiter.from, {:error, :timeout})
        state = remove_waiter(state, waiter_ref)
        {:noreply, state}
    end
  end

  def handle_info(_msg, state) do
    {:noreply, state}
  end

  # ---------------------------------------------------------------------------
  # Internal helpers
  # ---------------------------------------------------------------------------

  defp process_waiters(%{"type" => "assistant.message"} = event, state) do
    waiters =
      Enum.map(state.waiters, fn waiter ->
        %{waiter | last_assistant_message: event}
      end)

    %{state | waiters: waiters}
  end

  defp process_waiters(%{"type" => "session.idle"}, state) do
    for waiter <- state.waiters do
      if waiter.timer_ref, do: Process.cancel_timer(waiter.timer_ref)
      GenServer.reply(waiter.from, {:ok, waiter.last_assistant_message})
    end

    %{state | waiters: []}
  end

  defp process_waiters(%{"type" => "session.error", "data" => %{"message" => msg}}, state) do
    for waiter <- state.waiters do
      if waiter.timer_ref, do: Process.cancel_timer(waiter.timer_ref)
      GenServer.reply(waiter.from, {:error, msg})
    end

    %{state | waiters: []}
  end

  defp process_waiters(_event, state), do: state

  defp remove_waiter(state, ref) do
    waiters = Enum.reject(state.waiters, fn w -> w.ref == ref end)
    %{state | waiters: waiters}
  end

  # `session.send` params for both send/2 and send_and_wait/3.
  defp send_params(%MessageOptions{} = options, state) do
    params = %{"sessionId" => state.session_id, "prompt" => options.prompt}
    params = if options.attachments, do: Map.put(params, "attachments", options.attachments), else: params
    params = if options.mode, do: Map.put(params, "mode", options.mode), else: params
    params = if options.agent_mode, do: Map.put(params, "agentMode", options.agent_mode), else: params
    params = if options.display_prompt, do: Map.put(params, "displayPrompt", options.display_prompt), else: params
    params = if options.request_headers, do: Map.put(params, "requestHeaders", options.request_headers), else: params
    params = if options.response_format, do: Map.put(params, "responseFormat", Types.response_format_to_string(options.response_format)), else: params
    params = if options.image_options, do: Map.put(params, "imageOptions", options.image_options), else: params
    # Message provenance: "user", "system", or "agent-<id>"
    params = if options.source, do: Map.put(params, "source", options.source), else: params
    # Opaque caller-chosen turn identifier
    params = if options.client_turn_id, do: Map.put(params, "clientTurnId", options.client_turn_id), else: params

    # Structured output: a JSON Schema replaces the legacy responseFormat value.
    params =
      if options.response_schema do
        Map.put(params, "responseFormat", %{
          "type" => "json_schema",
          "jsonSchema" => %{"name" => "response", "strict" => true, "schema" => options.response_schema}
        })
      else
        params
      end

    inject_trace_context(params, state)
  end

  # Cancels waiter timers, drops handlers, and removes this session's GitHub
  # token provider and host policy pre-check registrations.
  defp release_resources(state) do
    for waiter <- state.waiters do
      if waiter.timer_ref, do: Process.cancel_timer(waiter.timer_ref)
    end

    if state.token_providers && state.github_token_registration do
      try do
        :ets.delete(state.token_providers, state.github_token_registration)
      rescue
        # The client (and its registry) may already be gone.
        ArgumentError -> :ok
      end
    end

    case state.host_policy_handlers do
      {table, token} ->
        try do
          :ets.match_delete(table, {state.session_id, :_, token})
        rescue
          ArgumentError -> :ok
        end

      _ ->
        :ok
    end

    %{
      state
      | event_handlers: [],
        typed_event_handlers: %{},
        tool_handlers: %{},
        waiters: [],
        shell_authentication_handler: nil,
        memory_store: nil,
        pending_tools: %{},
        permission_handler: nil,
        command_handlers: %{},
        elicitation_handler: nil,
        mcp_auth_handler: nil,
        exit_plan_mode_handler: nil,
        host_policy_handlers: nil
    }
  end

  # ---------------------------------------------------------------------------
  # Broadcast request events (SDK protocol 4)
  #
  # The runtime never sends tool calls, permission prompts, elicitations,
  # commands or MCP OAuth requests as JSON-RPC requests: it broadcasts a
  # session event to every attached client, and the client that owns the
  # handler answers it with a session RPC. Each handler runs in its own process,
  # so a slow handler never blocks this session, and a handler may call this
  # session. A `success: false` answer (another client answered first, or the
  # request is gone) is not an error.
  # ---------------------------------------------------------------------------

  defp handle_broadcast_event(%{"type" => "external_tool.requested", "data" => data}, state)
       when is_map(data) do
    request_id = data["requestId"]
    handler = Map.get(state.tool_handlers, data["toolName"])

    cond do
      # Another client owns the tool, or no handler runs it here.
      data["hasHandler"] == false or not is_function(handler) or not is_binary(request_id) ->
        state

      Map.has_key?(state.pending_tools, request_id) ->
        state

      true ->
        worker = start_tool_call(state, handler, data)
        %{state | pending_tools: Map.put(state.pending_tools, request_id, worker)}
    end
  end

  defp handle_broadcast_event(%{"type" => "external_tool.completed", "data" => data}, state)
       when is_map(data) do
    # The request was settled elsewhere before this client answered it: stop
    # tracking it, so the handler's result is never sent.
    %{state | pending_tools: Map.delete(state.pending_tools, data["requestId"])}
  end

  defp handle_broadcast_event(%{"type" => "permission.requested", "data" => data}, state)
       when is_map(data) do
    if data["resolvedByHook"] != true and is_function(state.permission_handler) and
         is_binary(data["requestId"]) do
      start_worker(fn -> answer_permission(state, data) end)
    end

    state
  end

  defp handle_broadcast_event(%{"type" => "elicitation.requested", "data" => data}, state)
       when is_map(data) do
    if is_function(state.elicitation_handler) and is_binary(data["requestId"]) do
      start_worker(fn -> answer_elicitation(state, data) end)
    end

    state
  end

  defp handle_broadcast_event(%{"type" => "command.execute", "data" => data}, state)
       when is_map(data) do
    if is_binary(data["requestId"]) do
      start_worker(fn -> answer_command(state, data) end)
    end

    state
  end

  defp handle_broadcast_event(%{"type" => "mcp.oauth_required", "data" => data}, state)
       when is_map(data) do
    if is_function(state.mcp_auth_handler) and is_binary(data["requestId"]) do
      start_worker(fn -> answer_mcp_auth(state, data) end)
    end

    state
  end

  defp handle_broadcast_event(_event, state), do: state

  defp start_worker(fun) do
    {:ok, pid} = Task.start(fun)
    pid
  end

  defp start_tool_call(state, handler, data) do
    session = self()
    %State{rpc: rpc, session_id: session_id} = state
    request_id = data["requestId"]
    # Set once the handler returns or raises, which disables its reporter.
    finished = :atomics.new(1, [])

    invocation = %ToolInvocation{
      session_id: session_id,
      tool_call_id: data["toolCallId"],
      tool_name: data["toolName"],
      arguments: data["arguments"],
      request_id: request_id,
      traceparent: data["traceparent"],
      tracestate: data["tracestate"],
      report_progress: fn message ->
        if :atomics.get(finished, 1) == 0 and Process.alive?(session) do
          # Best-effort: errors, including runtimes without the method, are ignored.
          _ =
            JsonRpcClient.request(rpc, "session.tools.reportProgress", %{
              "sessionId" => session_id,
              "requestId" => request_id,
              "message" => message
            })
        end

        :ok
      end
    }

    start_worker(fn ->
      outcome =
        try do
          result = normalize_tool_result(handler.(data["arguments"], invocation))

          case Jason.encode(result) do
            {:ok, _json} -> {:ok, result}
            {:error, error} -> {:error, "failed to serialize the tool result: " <> Exception.message(error)}
          end
        rescue
          error -> {:error, error_message(error)}
        catch
          kind, reason -> {:error, Exception.format_banner(kind, reason)}
        after
          :atomics.put(finished, 1, 1)
        end

      if claim_tool_request(session, request_id) do
        answer_tool_call(rpc, session_id, request_id, outcome)
      end
    end)
  end

  defp claim_tool_request(session, request_id) do
    GenServer.call(session, {:claim_tool_request, request_id, self()}, 30_000)
  catch
    # The session stopped: the request is not answered.
    :exit, _ -> false
  end

  # session.tools.handlePendingToolCall {sessionId, requestId, result | error}.
  # A delivery that fails is answered once more with the error, so the runtime
  # never waits on a call this client owns.
  defp answer_tool_call(rpc, session_id, request_id, outcome) do
    base = %{"sessionId" => session_id, "requestId" => request_id}

    params =
      case outcome do
        {:ok, result} -> Map.put(base, "result", result)
        {:error, message} -> Map.put(base, "error", message)
      end

    case JsonRpcClient.request(rpc, "session.tools.handlePendingToolCall", params) do
      {:ok, _} ->
        :ok

      {:error, reason} ->
        Logger.warning("External tool answer delivery failed: #{inspect(reason)}")
        retry = Map.put(base, "error", rpc_error_message(reason))
        _ = JsonRpcClient.request(rpc, "session.tools.handlePendingToolCall", retry)
        :ok
    end
  end

  # session.permissions.handlePendingPermissionRequest {sessionId, requestId,
  # result, decisionContext?}. A failing handler, or an answer the runtime
  # rejects, is answered with user-not-available; no-result sends nothing.
  defp answer_permission(%State{} = state, data) do
    base = %{"sessionId" => state.session_id, "requestId" => data["requestId"]}

    try do
      request = PermissionRequest.from_map(data["permissionRequest"] || %{})
      result = call_handler(state.permission_handler, [request, permission_invocation(state, data)])

      case PermissionRequestResult.to_wire(result) do
        :no_result ->
          :ok

        {wire_result, decision_context} ->
          params =
            base
            |> Map.put("result", wire_result)
            |> put_present("decisionContext", decision_context)

          case JsonRpcClient.request(state.rpc, "session.permissions.handlePendingPermissionRequest", params) do
            {:ok, _} -> :ok
            {:error, _} -> permission_user_not_available(state.rpc, base)
          end
      end
    rescue
      error ->
        Logger.warning("Permission handler failed: #{error_message(error)}")
        permission_user_not_available(state.rpc, base)
    catch
      _kind, _reason -> permission_user_not_available(state.rpc, base)
    end
  end

  defp permission_invocation(state, data) do
    %{session_id: state.session_id, request_id: data["requestId"]}
    |> put_present(:prompt_request, data["promptRequest"])
    |> put_present(:agent_mode, data["agentMode"])
    |> put_present(:permission_mode, data["permissionMode"])
    |> put_present(:owner_session_id, data["ownerSessionId"])
    |> put_present(:assisted_approval_assessment, data["assistedApprovalAssessment"])
    |> put_present(:program_tool_call_id, data["programToolCallId"])
  end

  defp permission_user_not_available(rpc, base) do
    params = Map.put(base, "result", %{"kind" => "user-not-available"})
    _ = JsonRpcClient.request(rpc, "session.permissions.handlePendingPermissionRequest", params)
    :ok
  end

  # session.ui.handlePendingElicitation {sessionId, requestId, result:
  # {action, content?, _meta?}}; a failing handler answers `cancel`.
  defp answer_elicitation(%State{} = state, data) do
    base = %{"sessionId" => state.session_id, "requestId" => data["requestId"]}

    context = %ElicitationContext{
      session_id: state.session_id,
      message: data["message"],
      requested_schema: data["requestedSchema"],
      mode: data["mode"],
      elicitation_source: data["elicitationSource"],
      url: data["url"],
      request_id: data["requestId"],
      meta: data["_meta"]
    }

    cancel = %{"action" => "cancel"}

    result =
      try do
        case state.elicitation_handler.(context) do
          {:error, _reason} -> cancel
          other -> ElicitationResult.to_wire(other)
        end
      rescue
        _error -> cancel
      catch
        _kind, _reason -> cancel
      end

    {decision_context, result} = Map.pop(result, "decisionContext")
    params = base |> Map.put("result", result) |> put_present("decisionContext", decision_context)

    case JsonRpcClient.request(state.rpc, "session.ui.handlePendingElicitation", params) do
      {:error, _} when result != cancel ->
        _ = JsonRpcClient.request(state.rpc, "session.ui.handlePendingElicitation", Map.put(base, "result", cancel))
        :ok

      _ ->
        :ok
    end
  end

  # session.commands.handlePendingCommand {sessionId, requestId, error?}: no
  # error on success, the failure message, or "Unknown command: <name>".
  defp answer_command(%State{} = state, data) do
    base = %{"sessionId" => state.session_id, "requestId" => data["requestId"]}
    command_name = data["commandName"]

    params =
      case Map.get(state.command_handlers, command_name) do
        nil ->
          Map.put(base, "error", "Unknown command: #{command_name}")

        handler ->
          context = %CommandContext{
            session_id: state.session_id,
            command: data["command"],
            command_name: command_name,
            args: data["args"] || ""
          }

          try do
            case handler.(context) do
              {:error, reason} -> Map.put(base, "error", reason_message(reason))
              _ -> base
            end
          rescue
            error -> Map.put(base, "error", error_message(error))
          catch
            kind, reason -> Map.put(base, "error", Exception.format_banner(kind, reason))
          end
      end

    _ = JsonRpcClient.request(state.rpc, "session.commands.handlePendingCommand", params)
    :ok
  end

  # session.mcp.oauth.handlePendingRequest {sessionId, requestId, result:
  # token | cancelled | runtimeRefresh}; a failing handler answers cancelled.
  defp answer_mcp_auth(%State{} = state, data) do
    base = %{"sessionId" => state.session_id, "requestId" => data["requestId"]}
    cancelled = %{"kind" => "cancelled"}

    result =
      try do
        state.mcp_auth_handler
        |> call_handler([data, %{session_id: state.session_id}])
        |> mcp_auth_result(data)
      rescue
        _error -> cancelled
      catch
        _kind, _reason -> cancelled
      end

    case JsonRpcClient.request(state.rpc, "session.mcp.oauth.handlePendingRequest", Map.put(base, "result", result)) do
      {:error, _} when result != cancelled ->
        _ = JsonRpcClient.request(state.rpc, "session.mcp.oauth.handlePendingRequest", Map.put(base, "result", cancelled))
        :ok

      _ ->
        :ok
    end
  end

  defp mcp_auth_result(token, _request) when is_binary(token) and token != "",
    do: %{"kind" => "token", "accessToken" => token}

  defp mcp_auth_result(:runtime_refresh, %{"runtimeRefreshSupported" => true}),
    do: %{"kind" => "runtimeRefresh"}

  defp mcp_auth_result(%{} = answer, request) do
    kind = answer["kind"] || answer[:kind]
    token = answer["accessToken"] || answer[:access_token]

    cond do
      kind in ["cancelled", :cancelled] ->
        %{"kind" => "cancelled"}

      is_binary(token) and token != "" ->
        Types.compact(%{
          "kind" => "token",
          "accessToken" => token,
          "tokenType" => answer["tokenType"] || answer[:token_type],
          "expiresIn" => answer["expiresIn"] || answer[:expires_in]
        })

      kind in ["runtimeRefresh", :runtime_refresh] and request["runtimeRefreshSupported"] == true ->
        %{"kind" => "runtimeRefresh"}

      true ->
        %{"kind" => "cancelled"}
    end
  end

  defp mcp_auth_result(_other, _request), do: %{"kind" => "cancelled"}

  # Handlers may take the request only, or the request and a context map.
  defp call_handler(handler, [first, _second]) when is_function(handler, 1), do: handler.(first)
  defp call_handler(handler, args), do: apply(handler, args)

  defp put_present(map, _key, nil), do: map
  defp put_present(map, key, value), do: Map.put(map, key, value)

  # A non-empty message: an empty error would read as no error.
  defp error_message(error) do
    case Exception.message(error) do
      "" -> inspect(error.__struct__)
      message -> message
    end
  end

  defp reason_message(reason) when is_binary(reason) and reason != "", do: reason
  defp reason_message(reason), do: inspect(reason)

  defp rpc_error_message(%{"message" => message}) when is_binary(message) and message != "",
    do: message

  defp rpc_error_message(%{message: message}) when is_binary(message) and message != "",
    do: message

  defp rpc_error_message(reason), do: inspect(reason)

  defp normalize_tool_result(%ToolResult{} = r) do
    ToolResult.to_map(r)
  end

  defp normalize_tool_result(result) when is_binary(result) do
    %{
      "textResultForLlm" => result,
      "resultType" => "success",
      "toolTelemetry" => %{}
    }
  end

  defp normalize_tool_result(nil) do
    %{
      "textResultForLlm" => "Tool returned no result",
      "resultType" => "failure",
      "error" => "tool returned no result",
      "toolTelemetry" => %{}
    }
  end

  defp normalize_tool_result(%{"textResultForLlm" => _, "resultType" => _} = result) do
    result
  end

  defp normalize_tool_result(result) when is_map(result) do
    %{
      "textResultForLlm" => Jason.encode!(result),
      "resultType" => "success",
      "toolTelemetry" => %{}
    }
  end

  defp normalize_tool_result(result) do
    %{
      "textResultForLlm" => inspect(result),
      "resultType" => "success",
      "toolTelemetry" => %{}
    }
  end

  defp inject_trace_context(params, %{trace_context_provider: nil}), do: params

  defp inject_trace_context(params, %{trace_context_provider: provider}) do
    try do
      ctx = provider.()
      params = if ctx.traceparent, do: Map.put(params, "traceparent", ctx.traceparent), else: params
      params = if ctx.tracestate, do: Map.put(params, "tracestate", ctx.tracestate), else: params
      params
    rescue
      _ -> params
    end
  end
end
