# frozen_string_literal: true

# Copyright (c) Microsoft Corporation. All rights reserved.

require "json"
require "thread"
require "timeout"

module Copilot
  # Represents a single conversation session with the Copilot CLI.
  #
  # A session maintains conversation state, handles events, and manages tool execution.
  # Sessions are created via {CopilotClient#create_session} or resumed via
  # {CopilotClient#resume_session}.
  #
  # @example Basic usage
  #   session = client.create_session(model: "gpt-4")
  #
  #   # Subscribe to all events
  #   unsub = session.on { |event| puts event.type }
  #
  #   # Send a message and wait for completion
  #   response = session.send_and_wait(prompt: "Hello!")
  #   puts response&.data&.dig("content")
  #
  #   session.destroy
  class CopilotSession
    # @api private
    # JSON-RPC error message for a +hostPolicy.preCheck+ request that no callback owns.
    HOST_POLICY_OWNER_UNAVAILABLE = "Host policy pre-check owner is unavailable"

    # In-flight external_tool.requested call; +claimed+ once its answer is being sent.
    PendingExternalTool = Struct.new(:claimed)
    private_constant :PendingExternalTool

    # @return [String] the unique session identifier
    attr_reader :session_id

    # @return [String, nil] workspace path when infinite sessions are enabled
    attr_reader :workspace_path

    # @api private
    # @param session_id     [String]
    # @param rpc_client     [JsonRpcClient]
    # @param workspace_path [String, nil]
    def initialize(session_id, rpc_client, workspace_path = nil)
      @session_id     = session_id
      @rpc_client     = rpc_client
      @workspace_path = workspace_path

      @event_handlers      = []
      @typed_event_handlers = {} # type => [handler]
      @event_handlers_lock = Mutex.new

      @tool_handlers      = {}
      @tool_handlers_lock = Mutex.new

      @permission_handler      = nil
      @permission_handler_lock = Mutex.new

      @user_input_handler      = nil
      @user_input_handler_lock = Mutex.new

      @hooks      = nil
      @hooks_lock = Mutex.new

      @exit_plan_mode_handler      = nil
      @exit_plan_mode_handler_lock = Mutex.new

      @trace_context_provider = nil

      @shell_authentication_handler  = nil
      @pending_shell_authentications = {} # request id => Queue
      @shell_authentication_lock     = Mutex.new

      @memory_store_handler = nil
      @memory_store_lock    = Mutex.new

      # requestId => token of the external_tool.requested calls this session is running
      @pending_external_tools = {}
      @external_tools_lock    = Mutex.new

      @elicitation_handler = nil
      @command_handlers    = {}
      @mcp_auth_handler    = nil
      @host_policy_pre_check_handler = nil
      @callbacks_lock      = Mutex.new

      @disconnected = false

      @destroy_callbacks = []
    end

    # Send a message to this session.
    #
    # @param prompt          [String]            the message text
    # @param attachments     [Array, nil]        optional file/directory/selection attachments
    # @param mode            [String, nil]       "enqueue" (default) or "immediate"
    # @param response_format [String, nil]       desired response format ("text", "image", "json_object")
    # @param image_options   [ImageOptions, nil] options for image generation
    # @param source          [String, nil]       message provenance: "user", "system", or
    #   "agent-<id>" (see {MessageSource})
    # @param response_schema [Hash, nil]         JSON Schema requesting structured output; sent as
    #   +responseFormat: { type: "json_schema", jsonSchema: { name: "response", strict: true, schema: } }+
    #   and takes precedence over +response_format+
    # @param client_turn_id  [String, nil]       opaque caller-chosen turn identifier, echoed on
    #   the turn's events so you can correlate them with this send
    # @return [String] the message ID
    def send(prompt:, attachments: nil, mode: nil, agent_mode: nil, display_prompt: nil, request_headers: nil, response_format: nil, image_options: nil, source: nil, response_schema: nil, client_turn_id: nil)
      payload = { sessionId: @session_id, prompt: prompt }
      payload[:source] = source if source
      payload[:clientTurnId] = client_turn_id if client_turn_id
      payload[:attachments] = attachments if attachments
      payload[:mode] = mode if mode
      payload[:agentMode] = agent_mode if agent_mode
      payload[:displayPrompt] = display_prompt if display_prompt
      payload[:requestHeaders] = request_headers if request_headers
      if response_schema
        payload[:responseFormat] = {
          type: "json_schema",
          jsonSchema: { name: "response", strict: true, schema: response_schema },
        }
      elsif response_format
        payload[:responseFormat] = response_format
      end
      payload[:imageOptions] = image_options.to_h if image_options

      # Inject trace context if provider is available
      if @trace_context_provider
        begin
          tc = @trace_context_provider.call
          if tc
            tp = tc.respond_to?(:traceparent) ? tc.traceparent : tc[:traceparent]
            ts = tc.respond_to?(:tracestate) ? tc.tracestate : tc[:tracestate]
            payload[:traceparent] = tp if tp
            payload[:tracestate] = ts if ts
          end
        rescue StandardError
          # ignore trace context errors
        end
      end

      response = @rpc_client.request("session.send", payload)
      response["messageId"]
    end

    # Send a message and wait until the session becomes idle.
    #
    # This is a convenience method that combines {#send} with waiting for
    # the +session.idle+ event.
    #
    # @param prompt          [String]            the message text
    # @param attachments     [Array, nil]        optional attachments
    # @param mode            [String, nil]       delivery mode
    # @param response_format [String, nil]       desired response format ("text", "image", "json_object")
    # @param image_options   [ImageOptions, nil] options for image generation
    # @param source          [String, nil]       message provenance (see {MessageSource})
    # @param response_schema [Hash, nil]         JSON Schema requesting structured output
    # @param client_turn_id  [String, nil]       opaque caller-chosen turn identifier
    # @param timeout         [Numeric]           seconds to wait (default 60)
    # @return [SessionEvent, nil] the final assistant.message event, or nil
    # @raise [Timeout::Error] if the timeout expires before session.idle
    # @raise [RuntimeError] if the session emits a session.error event
    def send_and_wait(prompt:, attachments: nil, mode: nil, agent_mode: nil, display_prompt: nil, request_headers: nil, response_format: nil, image_options: nil, source: nil, response_schema: nil, client_turn_id: nil, timeout: 60)
      idle_mutex = Mutex.new
      idle_cv    = ConditionVariable.new
      idle_fired = false

      last_assistant_message = nil
      error_event = nil

      # Register BEFORE send to avoid race condition
      unsub = on do |event|
        case event.type
        when SessionEventType::ASSISTANT_MESSAGE
          last_assistant_message = event
        when SessionEventType::SESSION_IDLE
          idle_mutex.synchronize do
            idle_fired = true
            idle_cv.signal
          end
        when SessionEventType::SESSION_ERROR
          error_event = RuntimeError.new(
            event.data.is_a?(Hash) ? event.data["message"] : event.data.to_s
          )
          idle_mutex.synchronize do
            idle_fired = true
            idle_cv.signal
          end
        end
      end

      begin
        self.send(prompt: prompt, attachments: attachments, mode: mode,
                  agent_mode: agent_mode, display_prompt: display_prompt,
                  request_headers: request_headers,
                  response_format: response_format, image_options: image_options,
                  source: source, response_schema: response_schema,
                  client_turn_id: client_turn_id)

        idle_mutex.synchronize do
          unless idle_fired
            idle_cv.wait(idle_mutex, timeout)
          end
        end

        raise error_event if error_event

        unless idle_fired
          raise Timeout::Error, "Timeout after #{timeout}s waiting for session.idle"
        end

        last_assistant_message
      ensure
        unsub.call
      end
    end

    # Send a message requesting structured output and wait until the session is idle.
    #
    # Sets +response_schema+ on the message, waits via {#send_and_wait}, and returns the
    # final assistant content parsed as JSON.
    #
    # @param prompt_or_options [String, Hash, MessageOptions] the prompt text, or message
    #   options accepted by {#send_and_wait} (e.g. +{ prompt:, attachments: }+)
    # @param schema  [Hash]    JSON Schema the response must satisfy
    # @param timeout [Numeric] seconds to wait (default 60)
    # @return [Object] the parsed JSON value (usually a Hash)
    # @raise [RuntimeError] if the run completed without assistant content
    # @raise [JSON::ParserError] if the content is not valid JSON
    def send_and_wait_structured(prompt_or_options, schema, timeout = 60)
      options =
        case prompt_or_options
        when Hash then prompt_or_options.transform_keys(&:to_sym)
        when Struct then prompt_or_options.to_h.compact
        else { prompt: prompt_or_options.to_s }
        end
      options = options.reject { |key, _| key == :response_schema || key == :timeout }

      event = send_and_wait(**options, response_schema: schema, timeout: timeout)
      data = event&.data
      content = data.is_a?(Hash) ? data["content"] : nil
      if content.nil? || content.to_s.strip.empty?
        raise "The requested run completed without a structured assistant response"
      end

      JSON.parse(content)
    end

    # Subscribe to events from this session.
    #
    # When called with a block only, subscribes to all events.
    # When called with an event type and a block, subscribes to that specific type.
    #
    # @overload on(&handler)
    #   @yield [event] called for every session event
    #   @yieldparam event [SessionEvent]
    #   @return [Proc] unsubscribe function
    #
    # @overload on(event_type, &handler)
    #   @param event_type [String] the specific event type to listen for
    #   @yield [event] called only for events matching the type
    #   @yieldparam event [SessionEvent]
    #   @return [Proc] unsubscribe function
    def on(event_type = nil, &handler)
      raise ArgumentError, "Block required" unless handler

      @event_handlers_lock.synchronize do
        if event_type
          (@typed_event_handlers[event_type] ||= []) << handler
        else
          @event_handlers << handler
        end
      end

      -> {
        @event_handlers_lock.synchronize do
          if event_type
            @typed_event_handlers[event_type]&.delete(handler)
          else
            @event_handlers.delete(handler)
          end
        end
      }
    end

    # Retrieve all events/messages from this session's history.
    #
    # @return [Array<SessionEvent>]
    def get_messages
      response = @rpc_client.request("session.getMessages", { sessionId: @session_id })
      events = response["events"] || []
      events.map { |e| SessionEvent.from_hash(e) }
    end

    # Retrieve metadata for this session.
    #
    # @return [Hash] the session metadata
    def get_metadata
      @rpc_client.request("session.getMetadata", { sessionId: @session_id })
    end

    # Change the Auto routing preference without changing the selected model
    # (experimental). The runtime records the request and commits it on a later
    # turn that uses the "auto" model.
    #
    # @param auto_tier [String, nil] "efficiency", "balance", "intelligence" or "fast"
    #   (see {AutoTier}); nil returns to the provider's default Auto routing
    # @return [Hash] the result (status, effectiveAutoTier, pendingAutoTier,
    #   activatingAutoTier, supersededAutoTier)
    def set_auto_tier(auto_tier)
      @rpc_client.request("session.model.switchAutoTier", { sessionId: @session_id, autoTier: auto_tier })
    end

    # Retrieve the managed (enterprise policy) settings in effect for this session.
    #
    # @return [Hash] the managed settings
    def get_managed_settings
      @rpc_client.request("session.managedSettings.get", { sessionId: @session_id })
    end

    # Ask the runtime to re-run the managed-settings policy helper for this session.
    #
    # @return [Hash] the raw result
    def recheck_policy_helper
      @rpc_client.request("session.managedSettings.recheckPolicyHelper", { sessionId: @session_id })
    end

    # Change the session's permission mode.
    #
    # @param mode [String] "manual", "assisted" or "allow-all" (see {PermissionMode})
    # @return [PermissionModeSetResult] whether the mode was applied, the authoritative
    #   mode afterwards, and the refusal +reason+ when known ("managed_policy")
    def set_permission_mode(mode)
      result = @rpc_client.request("session.permissions.setMode", { sessionId: @session_id, mode: mode })
      PermissionModeSetResult.from_hash(result.is_a?(Hash) ? result : {})
    end

    # Read the session's permission capabilities (+session.permissions.getCapabilities+,
    # experimental).
    #
    # @return [PermissionsCapabilities] +assisted_approval+, +bypass_permissions+ and, when the
    #   runtime reports it, +host_policy_pre_check+ (nil otherwise)
    def get_permission_capabilities
      result = @rpc_client.request("session.permissions.getCapabilities", { sessionId: @session_id })
      PermissionsCapabilities.from_hash(result.is_a?(Hash) ? result : {})
    end

    # Patch the session's permission policy (+session.permissions.configure+, experimental).
    # Omitted fields are left unchanged.
    #
    # @param params [PermissionsConfigureParams, Hash] typed params, or a Hash with wire
    #   (camelCase) keys such as +approveAllToolPermissionRequests+ or
    #   +hostPolicyPreCheck: { enabled: true, policyRevision: 1 }+; nil values are not sent
    # @return [Hash] the raw result (+{ "success" => true }+)
    def configure_permissions(params = {})
      wire = params.respond_to?(:to_wire) ? params.to_wire : params.to_h
      wire = wire.reject { |_, value| value.nil? }
      @rpc_client.request("session.permissions.configure", wire.merge(sessionId: @session_id))
    end

    # Destroy this session and release associated resources.
    #
    # Sends +session.detach+ (falling back to +session.destroy+ on older CLIs), so
    # on-disk session state is preserved and the session can be resumed later.
    def destroy
      begin
        @rpc_client.request("session.detach", { sessionId: @session_id })
      rescue JsonRpcError => e
        raise unless e.code == -32601

        @rpc_client.request("session.destroy", { sessionId: @session_id })
      end
      _mark_disconnected
      @event_handlers_lock.synchronize do
        @event_handlers.clear
        @typed_event_handlers.clear
      end
      @tool_handlers_lock.synchronize { @tool_handlers.clear }
      @permission_handler_lock.synchronize { @permission_handler = nil }
      @user_input_handler_lock.synchronize { @user_input_handler = nil }
      @hooks_lock.synchronize { @hooks = nil }
      @exit_plan_mode_handler_lock.synchronize { @exit_plan_mode_handler = nil }
      @trace_context_provider = nil
      @memory_store_lock.synchronize { @memory_store_handler = nil }
      pending = @shell_authentication_lock.synchronize do
        @shell_authentication_handler = nil
        queues = @pending_shell_authentications.values
        @pending_shell_authentications.clear
        queues
      end
      pending.each { |queue| queue << [:cancelled, nil] }

      callbacks = @destroy_callbacks.dup
      @destroy_callbacks.clear
      callbacks.each do |callback|
        callback.call
      rescue StandardError
        # ignore cleanup errors
      end
    end

    # Abort the currently processing message.
    def abort
      @rpc_client.request("session.abort", { sessionId: @session_id })
    end

    # ---- Internal API (used by CopilotClient) ----

    # @api private
    def _dispatch_event(event)
      _handle_broadcast_event(event)

      handlers = @event_handlers_lock.synchronize do
        typed = @typed_event_handlers[event.type]&.dup || []
        wildcard = @event_handlers.dup
        typed + wildcard
      end

      handlers.each do |handler|
        handler.call(event)
      rescue StandardError => e
        $stderr.puts("[CopilotSDK] Session event handler error: #{e.class}: #{e.message}")
      end
    end

    # @api private
    # Answers the broadcast request events of SDK protocol 4. Custom tools, permission
    # prompts, elicitations, slash commands and MCP OAuth requests reach the client only as
    # session events that are answered with session RPCs. Events arrive on the transport's
    # reader thread, so every handler runs on its own thread: the answer RPC is read by the
    # reader thread and must not wait on it.
    def _handle_broadcast_event(event)
      return if @disconnected

      data = event.data.is_a?(Hash) ? event.data : {}
      case event.type
      when "external_tool.requested" then on_external_tool_requested(data)
      when "external_tool.completed" then on_external_tool_completed(data)
      when "permission.requested" then on_permission_requested(data)
      when "elicitation.requested" then on_elicitation_requested(data)
      when "command.execute" then on_command_execute(data)
      when "mcp.oauth_required" then on_mcp_oauth_required(data)
      end
    rescue StandardError => e
      $stderr.puts("[CopilotSDK] Failed to handle #{event.type} event: #{e.class}: #{e.message}")
    end

    # @api private
    # Stops answering requests for this session: pending tool calls are dropped, progress
    # reports and late answers are not sent.
    def _mark_disconnected
      @disconnected = true
      @external_tools_lock.synchronize { @pending_external_tools.clear }
      @callbacks_lock.synchronize { @host_policy_pre_check_handler = nil }
    end

    # @api private
    def _disconnected?
      @disconnected
    end

    # @api private
    def _register_tools(tools)
      @tool_handlers_lock.synchronize do
        @tool_handlers.clear
        return unless tools

        tools.each do |tool|
          next unless tool.name && tool.handler

          @tool_handlers[tool.name] = tool.handler
        end
      end
    end

    # @api private
    def _get_tool_handler(name)
      @tool_handlers_lock.synchronize { @tool_handlers[name] }
    end

    # @api private
    def _register_permission_handler(handler)
      @permission_handler_lock.synchronize { @permission_handler = handler }
    end

    # @api private
    def _register_elicitation_handler(handler)
      @callbacks_lock.synchronize { @elicitation_handler = handler }
    end

    # @api private
    # @param commands [Array<CommandDefinition, Hash>] commands with optional +handler+ callables
    def _register_commands(commands)
      handlers = {}
      (commands || []).each do |command|
        name = Copilot.command_field(command, :name)
        handler = Copilot.command_field(command, :handler)
        handlers[name.to_s] = handler if name && handler
      end
      @callbacks_lock.synchronize { @command_handlers = handlers }
    end

    # @api private
    def _register_mcp_auth_handler(handler)
      @callbacks_lock.synchronize { @mcp_auth_handler = handler }
    end

    # @api private
    def _register_host_policy_pre_check(handler)
      @callbacks_lock.synchronize { @host_policy_pre_check_handler = handler }
    end

    # @api private
    # @return [Boolean] whether a host policy pre-check callback is registered
    def _host_policy_pre_check?
      !@callbacks_lock.synchronize { @host_policy_pre_check_handler }.nil?
    end

    # @api private
    # Runs the host policy pre-check callback for a +hostPolicy.preCheck+ request.
    #
    # @param params [Hash] the raw request params
    # @return [Hash] +{ decision:, policyRevision: }+
    # @raise [JsonRpcError] -32600 when no callback is registered
    def _handle_host_policy_pre_check(params)
      handler = @callbacks_lock.synchronize { @host_policy_pre_check_handler }
      raise JsonRpcError.new(-32600, HOST_POLICY_OWNER_UNAVAILABLE) if handler.nil? || @disconnected

      request = HostPolicyPreCheckRequest.from_hash(params)
      result = handler.call(request)
      wire = result.respond_to?(:to_wire) ? result.to_wire : result
      raise "Host policy pre-check callback must return a HostPolicyPreCheckResult or a Hash" unless wire.is_a?(Hash)

      wire = wire.transform_keys(&:to_s)
      revision = wire["policyRevision"]
      revision = wire["policy_revision"] if revision.nil?
      revision = request.policy_revision if revision.nil?
      { decision: wire["decision"].to_s, policyRevision: revision }
    end

    # @api private
    def _register_user_input_handler(handler)
      @user_input_handler_lock.synchronize { @user_input_handler = handler }
    end

    # @api private
    def _handle_user_input_request(params)
      handler = @user_input_handler_lock.synchronize { @user_input_handler }
      raise "User input requested but no handler registered" unless handler

      request = UserInputRequest.from_hash(params)
      result = handler.call(request, { session_id: @session_id })
      result.is_a?(UserInputResponse) ? result.to_h : result
    end

    # @api private
    def _register_hooks(hooks)
      @hooks_lock.synchronize { @hooks = hooks }
    end

    # @api private
    def _register_exit_plan_mode_handler(handler)
      @exit_plan_mode_handler_lock.synchronize { @exit_plan_mode_handler = handler }
    end

    # @api private
    def _handle_exit_plan_mode_request(params)
      handler = @exit_plan_mode_handler_lock.synchronize { @exit_plan_mode_handler }
      unless handler
        return { approved: true }
      end

      begin
        request = ExitPlanModeRequest.from_hash(params)
        result = handler.call(request)
        result.is_a?(ExitPlanModeResponse) ? result.to_h : result
      rescue StandardError
        { approved: true }
      end
    end

    # @api private
    def _register_trace_context_provider(provider)
      @trace_context_provider = provider
    end

    # @api private
    def _register_shell_authentication_handler(handler)
      @shell_authentication_lock.synchronize { @shell_authentication_handler = handler }
    end

    # @api private
    # Asks the registered handler for a shell program's credentials. A failure, a
    # malformed answer, or a cancellation (see {#_cancel_shell_authentication_request})
    # answers "cancel" so the program fails instead of receiving a wrong value. The
    # answer is never logged. The handler runs on its own thread so a cancellation
    # answers immediately even while the handler is still prompting.
    #
    # @param request [ShellAuthenticationRequest]
    # @return [Hash] +{ action: "accept", value: }+ or +{ action: "cancel" }+
    def _handle_shell_authentication_request(request)
      handler = nil
      outcome = Queue.new
      @shell_authentication_lock.synchronize do
        handler = @shell_authentication_handler
        return { action: "cancel" } if handler.nil? || @pending_shell_authentications.key?(request.request_id)

        @pending_shell_authentications[request.request_id] = outcome
      end

      Thread.new do
        outcome << [:done, handler.call(request, { session_id: @session_id })]
      rescue StandardError => e
        # The error text could contain the answer, so only its type is logged.
        $stderr.puts("[CopilotSDK] Shell authentication handler failed (#{e.class})")
        outcome << [:done, nil]
      end

      status, result = outcome.pop
      @shell_authentication_lock.synchronize do
        @pending_shell_authentications.delete(request.request_id) if @pending_shell_authentications[request.request_id].equal?(outcome)
      end
      return { action: "cancel" } unless status == :done

      answer = (result.is_a?(Hash) || result.is_a?(Struct)) ? result.to_h : {}
      action = answer[:action] || answer["action"]
      value = answer.key?(:value) ? answer[:value] : answer["value"]
      return { action: "accept", value: value } if action.to_s == "accept" && value.is_a?(String)

      { action: "cancel" }
    end

    # @api private
    # Cancels a pending shell authentication prompt; it then answers "cancel".
    def _cancel_shell_authentication_request(request_id)
      outcome = @shell_authentication_lock.synchronize { @pending_shell_authentications.delete(request_id) }
      outcome&.push([:cancelled, nil])
    end

    # @api private
    def _register_memory_store(handler)
      @memory_store_lock.synchronize { @memory_store_handler = handler }
    end

    # @api private
    # Hands a memory the agent asked to store to the registered +store_memory+ callback.
    #
    # @param memory [StoredMemory]
    # @return [nil]
    def _handle_memory_store(memory)
      handler = @memory_store_lock.synchronize { @memory_store_handler }
      raise "No memory store is registered" unless handler

      begin
        handler.call(memory, { session_id: @session_id })
      rescue StandardError => e
        # The runtime reports a generic failure to the model; keep the cause visible here.
        $stderr.puts("[CopilotSDK] Memory store callback failed: #{e.class}: #{e.message}")
        raise "Memory store callback failed"
      end
      nil
    end

    # @api private
    # Registers a callback run once after {#destroy} releases the session.
    def _on_destroy(&callback)
      @destroy_callbacks << callback if callback
    end

    # @api private
    def _handle_hooks_invoke(hook_type, input_data)
      hooks = @hooks_lock.synchronize { @hooks }
      return nil unless hooks

      handler_map = {
        "preToolUse"          => hooks.on_pre_tool_use,
        "postToolUse"         => hooks.on_post_tool_use,
        "userPromptSubmitted" => hooks.on_user_prompt_submitted,
        "userPromptTransformed" => hooks.on_user_prompt_transformed,
        "sessionStart"        => hooks.on_session_start,
        "sessionEnd"          => hooks.on_session_end,
        "errorOccurred"       => hooks.on_error_occurred,
        "subagentStart"       => hooks.on_subagent_start,
        "subagentStop"        => hooks.on_subagent_stop,
      }

      handler = handler_map[hook_type]
      return nil unless handler

      begin
        handler.call(input_data, { session_id: @session_id })
      rescue StandardError
        nil
      end
    end

    private

    # ---- Broadcast request events (SDK protocol 4) ----

    def on_external_tool_requested(data)
      # hasHandler false: declared without a handler, the consumer answers it.
      return if data["hasHandler"] == false

      request_id = data["requestId"]
      tool_name = data["toolName"]
      return unless request_id.is_a?(String) && tool_name.is_a?(String)

      # Never answer for a tool this session does not own: another connection may own it.
      handler = _get_tool_handler(tool_name)
      return unless handler

      token = PendingExternalTool.new(false)
      @external_tools_lock.synchronize do
        return if @disconnected || @pending_external_tools.key?(request_id)

        @pending_external_tools[request_id] = token
      end
      Thread.new { run_external_tool(request_id, tool_name, data, handler, token) }
    end

    def on_external_tool_completed(data)
      request_id = data["requestId"]
      return unless request_id.is_a?(String)

      # Still running and unclaimed: the runtime settled the call another way, so the result
      # of the running handler must not be sent. A claimed call is being answered already.
      @external_tools_lock.synchronize do
        entry = @pending_external_tools[request_id]
        @pending_external_tools.delete(request_id) if entry && !entry.claimed
      end
    end

    def run_external_tool(request_id, tool_name, data, handler, token)
      arguments = data["arguments"]
      invocation = ToolInvocation.new(
        session_id: @session_id,
        tool_call_id: data["toolCallId"],
        tool_name: tool_name,
        arguments: arguments,
        request_id: request_id,
        traceparent: data["traceparent"],
        tracestate: data["tracestate"]
      )
      invocation._progress_reporter = ->(message) { report_tool_progress(request_id, message) }

      claimed = false
      begin
        begin
          raw = handler.call(arguments, invocation)
        ensure
          # A handler can retain its invocation; progress ends with the handler.
          invocation._progress_reporter = nil
        end
        result = Copilot.normalize_tool_result(raw)
        return unless claim_external_tool(request_id, token)

        claimed = true
        answer_tool_call(request_id, result: result)
      rescue StandardError => e
        if claimed
          # The result never reached the runtime, which is still waiting: answer with the failure.
          return if @disconnected

          $stderr.puts("[CopilotSDK] External tool result delivery failed (#{tool_name}): #{e.class}: #{e.message}")
        elsif !claim_external_tool(request_id, token)
          return
        end
        answer_tool_error(request_id, error_message(e), retry_once: !claimed)
      end
    rescue StandardError => e
      $stderr.puts("[CopilotSDK] External tool #{tool_name} failed: #{e.class}: #{e.message}")
    ensure
      @external_tools_lock.synchronize do
        @pending_external_tools.delete(request_id) if @pending_external_tools[request_id].equal?(token)
      end
    end

    # Claims a running call for answering. Marked before the answer is sent, so an
    # external_tool.completed that overtakes the answer's response is not a cancellation; the
    # request id stays in flight (duplicates are ignored) until the answer completes.
    def claim_external_tool(request_id, token)
      @external_tools_lock.synchronize do
        return false if @disconnected || token.claimed || !@pending_external_tools[request_id].equal?(token)

        token.claimed = true
      end
    end

    # A { success: false } result means another client answered first or the request is
    # gone; it is not an error.
    def answer_tool_call(request_id, result:)
      @rpc_client.request("session.tools.handlePendingToolCall",
                          { sessionId: @session_id, requestId: request_id, result: result })
    end

    def answer_tool_error(request_id, message, retry_once:)
      attempts = retry_once ? 2 : 1
      attempts.times do |attempt|
        return if @disconnected

        begin
          @rpc_client.request("session.tools.handlePendingToolCall",
                              { sessionId: @session_id, requestId: request_id, error: message })
          return
        rescue StandardError => e
          return if attempt == attempts - 1 || @disconnected

          $stderr.puts("[CopilotSDK] External tool error delivery failed: #{e.class}: #{e.message}")
          message = error_message(e)
        end
      end
    end

    def report_tool_progress(request_id, message)
      return if @disconnected

      @rpc_client.request("session.tools.reportProgress",
                          { sessionId: @session_id, requestId: request_id, message: message })
      nil
    rescue StandardError
      # Progress is best-effort and never fails the tool call.
      nil
    end

    def on_permission_requested(data)
      # Already resolved by a permissionRequest hook; no client action needed.
      return if data["resolvedByHook"] == true

      handler = @permission_handler_lock.synchronize { @permission_handler }
      request_id = data["requestId"]
      return unless handler && request_id.is_a?(String)

      Thread.new { run_permission_handler(handler, request_id, data) }
    end

    def run_permission_handler(handler, request_id, data)
      raw_request = data["permissionRequest"].is_a?(Hash) ? data["permissionRequest"] : {}
      context = { session_id: @session_id, request_id: request_id }
      {
        prompt_request: "promptRequest", agent_mode: "agentMode", permission_mode: "permissionMode",
        owner_session_id: "ownerSessionId", assisted_approval_assessment: "assistedApprovalAssessment",
        program_tool_call_id: "programToolCallId"
      }.each { |key, wire_key| context[key] = data[wire_key] if data.key?(wire_key) }

      result = Copilot.permission_result_to_wire(handler.call(PermissionRequest.from_hash(raw_request), context))
      return if result.nil? || @disconnected

      @rpc_client.request("session.permissions.handlePendingPermissionRequest",
                          { sessionId: @session_id, requestId: request_id, result: result })
    rescue StandardError => e
      return if @disconnected

      $stderr.puts("[CopilotSDK] Permission handler or response delivery failed: #{e.class}: #{e.message}")
      begin
        @rpc_client.request("session.permissions.handlePendingPermissionRequest",
                            { sessionId: @session_id, requestId: request_id,
                              result: { kind: PermissionKind::USER_NOT_AVAILABLE } })
      rescue StandardError
        # Connection lost or the request is gone; nothing else to do.
      end
    end

    def on_elicitation_requested(data)
      handler = @callbacks_lock.synchronize { @elicitation_handler }
      request_id = data["requestId"]
      return unless handler && request_id.is_a?(String)

      Thread.new { run_elicitation_handler(handler, request_id, data) }
    end

    def run_elicitation_handler(handler, request_id, data)
      context = ElicitationContext.new(
        session_id: @session_id,
        message: data["message"],
        requested_schema: data["requestedSchema"],
        mode: data["mode"],
        elicitation_source: data["elicitationSource"],
        url: data["url"],
        request_id: request_id,
        meta: data["_meta"]
      )
      result = Copilot.elicitation_result_to_wire(handler.call(context))
      @rpc_client.request("session.ui.handlePendingElicitation",
                          { sessionId: @session_id, requestId: request_id, result: result })
    rescue StandardError
      # The handler failed: cancel so the request does not hang.
      begin
        @rpc_client.request("session.ui.handlePendingElicitation",
                            { sessionId: @session_id, requestId: request_id, result: { action: "cancel" } })
      rescue StandardError
        # Connection lost or the request is gone; nothing else to do.
      end
    end

    def on_command_execute(data)
      request_id = data["requestId"]
      return unless request_id.is_a?(String)

      Thread.new { run_command_handler(request_id, data) }
    end

    def run_command_handler(request_id, data)
      command_name = data["commandName"].to_s
      handler = @callbacks_lock.synchronize { @command_handlers[command_name] }
      unless handler
        answer_command(request_id, "Unknown command: #{command_name}")
        return
      end

      begin
        handler.call(CommandContext.new(session_id: @session_id, command: data["command"].to_s,
                                        command_name: command_name, args: data["args"].to_s))
      rescue StandardError => e
        answer_command(request_id, error_message(e)) unless @disconnected
        return
      end
      answer_command(request_id, nil) unless @disconnected
    end

    def answer_command(request_id, error)
      params = { sessionId: @session_id, requestId: request_id }
      params[:error] = error if error
      @rpc_client.request("session.commands.handlePendingCommand", params)
    rescue StandardError
      # Connection lost or the request is gone; nothing else to do.
    end

    def on_mcp_oauth_required(data)
      request_id = data["requestId"]
      return unless request_id.is_a?(String)

      handler = @callbacks_lock.synchronize { @mcp_auth_handler }
      unless handler
        $stderr.puts("[CopilotSDK] Received MCP OAuth request without a registered MCP auth handler. " \
                     "SessionId=#{@session_id}, RequestId=#{request_id}")
        return
      end
      Thread.new { run_mcp_auth_handler(handler, request_id, data) }
    end

    def run_mcp_auth_handler(handler, request_id, data)
      request = McpAuthRequest.from_hash(data)
      result = Copilot.mcp_auth_result_to_wire(handler.call(request, { session_id: @session_id }), request)
      @rpc_client.request("session.mcp.oauth.handlePendingRequest",
                          { sessionId: @session_id, requestId: request_id, result: result })
    rescue StandardError
      begin
        @rpc_client.request("session.mcp.oauth.handlePendingRequest",
                            { sessionId: @session_id, requestId: request_id, result: { kind: "cancelled" } })
      rescue StandardError
        # Connection lost or the request is gone; nothing else to do.
      end
    end

    # A non-empty message: an empty error reads as no error.
    def error_message(error)
      message = (error.is_a?(JsonRpcError) ? error.rpc_message : error.message).to_s
      message.empty? ? error.class.name : message
    end
  end

  # Legacy permission result kinds mapped to "approve-once" on the wire.
  LEGACY_APPROVE_PERMISSION_KINDS = %w[approved approve allow].freeze
  private_constant :LEGACY_APPROVE_PERMISSION_KINDS

  # @api private
  # Converts a permission handler result (a {PermissionRequestResult}, a Hash with +kind+,
  # or a kind String) into an SDK protocol 4 decision. Legacy values are mapped: "approved"
  # becomes "approve-once" and every denial ("denied-*", "deny") becomes "reject".
  #
  # @return [Hash, nil] the decision, or nil for "no-result" (leave the request unanswered)
  # @raise [ArgumentError] when the result has no kind
  def self.permission_result_to_wire(result)
    h = if result.is_a?(String) || result.is_a?(Symbol)
          { "kind" => result.to_s }
        elsif result.is_a?(Hash) || result.is_a?(Struct)
          result.to_h.transform_keys(&:to_s)
        end
    kind = h && h["kind"]
    raise ArgumentError, "Permission handler must return a PermissionRequestResult or a Hash with :kind" if kind.nil?

    kind = kind.to_s
    return nil if kind == PermissionKind::NO_RESULT
    return { kind: PermissionKind::APPROVE_ONCE } if LEGACY_APPROVE_PERMISSION_KINDS.include?(kind)

    if kind == "deny" || kind.start_with?("denied")
      decision = { kind: PermissionKind::REJECT }
      decision[:feedback] = h["feedback"] if h["feedback"].is_a?(String)
      return decision
    end

    h.reject { |key, value| value.nil? || key == "rules" }.merge("kind" => kind)
  end

  # @api private
  # Converts an elicitation handler result ({ElicitationResult} or a Hash with +action+)
  # into the +session.ui.handlePendingElicitation+ result.
  #
  # @raise [ArgumentError] when the action is not "accept", "decline" or "cancel"
  def self.elicitation_result_to_wire(result)
    h = result.is_a?(Hash) || result.is_a?(Struct) ? result.to_h.transform_keys(&:to_s) : {}
    action = h["action"].to_s
    unless %w[accept decline cancel].include?(action)
      raise ArgumentError, "Elicitation handler must return an ElicitationResult with action accept, decline or cancel"
    end

    wire = { action: action }
    wire[:content] = h["content"] if h["content"]
    meta = h.key?("_meta") ? h["_meta"] : h["meta"]
    wire[:_meta] = meta unless meta.nil?
    wire
  end

  # @api private
  # Converts an MCP auth handler result into the +session.mcp.oauth.handlePendingRequest+
  # result: a Hash (or Struct) with +access_token+ / +accessToken+ (and optional token type
  # and lifetime), a non-empty token String, +{ kind: "cancelled" }+, or
  # +{ kind: "runtimeRefresh" }+ for a refresh request that supports it. Anything else cancels.
  def self.mcp_auth_result_to_wire(result, request)
    return { kind: "token", accessToken: result } if result.is_a?(String) && !result.empty?

    h = result.is_a?(Hash) || result.is_a?(Struct) ? result.to_h.transform_keys(&:to_s) : {}
    return { kind: "cancelled" } if h["kind"].to_s == "cancelled"

    token = h["accessToken"] || h["access_token"]
    if token.is_a?(String) && !token.empty?
      wire = { kind: "token", accessToken: token }
      token_type = h["tokenType"] || h["token_type"]
      expires_in = h.key?("expiresIn") ? h["expiresIn"] : h["expires_in"]
      wire[:tokenType] = token_type if token_type
      wire[:expiresIn] = expires_in unless expires_in.nil?
      return wire
    end
    return { kind: "runtimeRefresh" } if h["kind"].to_s == "runtimeRefresh" && request.runtime_refresh_supported

    { kind: "cancelled" }
  end

  # @api private
  # Reads a field of a command definition given as a {CommandDefinition} or a Hash.
  def self.command_field(command, field)
    return command.public_send(field) if command.respond_to?(field)
    return command[field] || command[field.to_s] if command.is_a?(Hash)

    nil
  end
end
