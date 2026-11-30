# Copyright (c) Microsoft Corporation. All rights reserved.

# CopilotSession - represents a single conversation session with the Copilot CLI.
#
# Sessions are created via `CopilotClient#create_session` or resumed via
# `CopilotClient#resume_session`. They maintain conversation state, handle events,
# and manage tool execution.

require "json"
require "uuid"

module CopilotSDK
  # Represents a single conversation session with the Copilot CLI.
  #
  # Each session maintains its own event handlers, tool registrations,
  # and conversation state. Sessions communicate with the server through
  # the shared `JsonRpcClient` owned by the parent `CopilotClient`.
  class CopilotSession
    getter session_id : String
    getter model : String?
    # Invoked once when the session is detached or destroyed (set by the client).
    property on_close : Proc(Nil)? = nil

    @rpc : JsonRpcClient
    @event_handlers : Hash(String, SessionEventHandler)
    @tool_handlers : Hash(String, ToolHandler)
    @tool_definitions : Array(ToolDefinition)
    @permission_handler : PermissionHandler?
    @exit_plan_mode_handler : ExitPlanModeHandler?
    @trace_context_provider : TraceContextProvider?
    @hooks : SessionHooks?
    @shell_authentication_handler : ShellAuthenticationHandler?
    @user_input_handler : UserInputHandler?
    @memory_store_handler : MemoryStoreHandler?
    @elicitation_handler : ElicitationHandler?
    @mcp_auth_handler : McpAuthHandler?
    @command_handlers : Hash(String, CommandHandler)
    # In-flight `external_tool.requested` calls by request ID. A call leaves the
    # map when it is claimed for answering, or when `external_tool.completed`
    # arrives first (then it is never answered).
    @pending_tool_calls : Hash(String, Bool)
    @pending_shell_authentications : Hash(String, Channel(ShellAuthenticationResponse))
    @mutex : Mutex
    @destroyed : Bool
    @next_handler_id : Int64

    def initialize(@session_id, @rpc, @model = nil, @trace_context_provider = nil)
      @event_handlers = {} of String => SessionEventHandler
      @tool_handlers = {} of String => ToolHandler
      @tool_definitions = [] of ToolDefinition
      @permission_handler = nil
      @exit_plan_mode_handler = nil
      @hooks = nil
      @shell_authentication_handler = nil
      @user_input_handler = nil
      @memory_store_handler = nil
      @elicitation_handler = nil
      @mcp_auth_handler = nil
      @command_handlers = {} of String => CommandHandler
      @pending_tool_calls = {} of String => Bool
      @pending_shell_authentications = {} of String => Channel(ShellAuthenticationResponse)
      @mutex = Mutex.new
      @destroyed = false
      @next_handler_id = 0_i64
    end

    # Register a handler for all session events. Returns a subscription ID
    # that can be passed to `#off` to unsubscribe.
    def on(&handler : SessionEvent -> Nil) : String
      id = @mutex.synchronize do
        @next_handler_id += 1
        "handler_#{@next_handler_id}"
      end
      @mutex.synchronize { @event_handlers[id] = handler }
      id
    end

    # Register a handler that only fires for a specific event type.
    # Returns a subscription ID for unsubscribing.
    def on(event_type : String, &handler : SessionEvent -> Nil) : String
      captured_handler = handler
      wrapped : SessionEventHandler = ->(event : SessionEvent) : Nil {
        captured_handler.call(event) if event.type == event_type
      }
      id = @mutex.synchronize do
        @next_handler_id += 1
        "handler_#{@next_handler_id}"
      end
      @mutex.synchronize { @event_handlers[id] = wrapped }
      id
    end

    # Remove a previously registered event handler by subscription ID.
    def off(subscription_id : String) : Nil
      @mutex.synchronize { @event_handlers.delete(subscription_id) }
    end

    # Register a tool by providing a ToolDefinition and its handler.
    #
    # The runtime only calls tools declared at session creation
    # (`SessionConfig#tools`), so use this to attach a handler to a declared
    # tool; prefer `ToolDefinition#handler`, which also sends `hasHandler: true`.
    def add_tool(definition : ToolDefinition, &handler : JSON::Any, ToolInvocation -> JSON::Any) : Nil
      @mutex.synchronize do
        @tool_definitions << definition
        @tool_handlers[definition.name] = handler
      end
    end

    # Register a tool using the builder DSL (see `#add_tool`: the runtime only
    # calls tools declared in `SessionConfig#tools`).
    def define_tool(name : String, &block : ToolBuilder ->) : Nil
      defn, handler = CopilotSDK.define_tool(name) { |t| yield t }
      @mutex.synchronize do
        @tool_definitions << defn
        @tool_handlers[defn.name] = handler
      end
    end

    # Set the permission handler for this session.
    #
    # The runtime only asks the app when the session was created (or resumed)
    # with `SessionConfig#on_permission_request` (`permissions.request: true`);
    # this replaces that handler.
    def on_permission(&handler : PermissionRequest, String -> PermissionRequestResult) : Nil
      @permission_handler = handler
    end

    # Register the tools of the session configuration (called by
    # CopilotClient): each definition with a `handler` answers its calls.
    def register_tools(tools : Array(ToolDefinition)?) : Nil
      return unless tools
      @mutex.synchronize do
        tools.each do |tool|
          if handler = tool.handler
            @tool_handlers[tool.name] = handler
          end
        end
      end
    end

    # Register the permission handler (called by CopilotClient).
    def register_permission_handler(handler : PermissionHandler?) : Nil
      @permission_handler = handler
    end

    # Register the elicitation handler (called by CopilotClient).
    def register_elicitation_handler(handler : ElicitationHandler?) : Nil
      @elicitation_handler = handler
    end

    # Register the slash command handlers (called by CopilotClient).
    def register_commands(commands : Array(CommandDefinition)?) : Nil
      return unless commands
      @mutex.synchronize do
        commands.each do |command|
          if handler = command.handler
            @command_handlers[command.name] = handler
          end
        end
      end
    end

    # Register the MCP OAuth handler (called by CopilotClient).
    def register_mcp_auth_handler(handler : McpAuthHandler?) : Nil
      @mcp_auth_handler = handler
    end

    # Set the exit plan mode handler for this session.
    def on_exit_plan_mode(&handler : ExitPlanModeRequest, String -> ExitPlanModeResult) : Nil
      @exit_plan_mode_handler = handler
    end

    # Handle an incoming exit-plan-mode request from the server.
    def handle_exit_plan_mode(request : ExitPlanModeRequest) : ExitPlanModeResult
      if handler = @exit_plan_mode_handler
        handler.call(request, @session_id)
      else
        ExitPlanModeResult.new(approved: true)
      end
    end

    # Send a message to the session and return the raw response.
    def send(options : MessageOptions) : JSON::Any
      raise "Session has been destroyed" if @destroyed

      params = JSON.parse(JSON.build { |json|
        json.object do
          json.field "sessionId", @session_id
          json.field "prompt", options.prompt
          json.field "attachments", options.attachments if options.attachments
          json.field "mode", options.mode if options.mode
          json.field "agentMode", options.agent_mode if options.agent_mode
          json.field "displayPrompt", options.display_prompt if options.display_prompt
          json.field "requestHeaders", options.request_headers if options.request_headers
          json.field "source", options.source if options.source
          json.field "clientTurnId", options.client_turn_id if options.client_turn_id
          if schema = options.response_schema
            # Structured output: the final assistant response must match `schema`.
            json.field "responseFormat" do
              json.object do
                json.field "type", "json_schema"
                json.field "jsonSchema" do
                  json.object do
                    json.field "name", "response"
                    json.field "strict", true
                    json.field "schema", schema
                  end
                end
              end
            end
          end

          trace = get_trace_context
          trace.each { |k, v| json.field k, v }
        end
      })

      @rpc.send_request("session.send", params)
    end

    # Send a message and wait for the final assistant.message event.
    # Collects all events and returns the final message content, or nil on
    # timeout. Completes on `session.idle` (or the legacy `turn.end`).
    def send_and_wait(options : MessageOptions, timeout : Int32 = 60) : String?
      result_channel = Channel(String?).new(1)
      collected_content = ""

      sub_id = on("assistant.message") do |event|
        if content = event.assistant_message_content
          collected_content = content
        end
      end

      finish = ->(_event : SessionEvent) do
        select
        when result_channel.send(collected_content.empty? ? nil : collected_content)
        else
        end
        nil
      end
      done_id = on("turn.end") { |event| finish.call(event) }
      idle_id = on("session.idle") { |event| finish.call(event) }

      begin
        send(options)

        select
        when result = result_channel.receive
          result
        when timeout(timeout.seconds)
          nil
        end
      ensure
        off(sub_id)
        off(done_id)
        off(idle_id)
      end
    end

    # Release this session without deleting its on-disk state
    # (`session.detach`), so it can be resumed later with
    # `CopilotClient#resume_session`. Falls back to the legacy
    # `session.destroy` on runtimes without `session.detach`.
    def detach : Nil
      return if @destroyed

      params = JSON::Any.new({"sessionId" => JSON::Any.new(@session_id)})
      response = begin
        @rpc.send_request("session.detach", params)
      rescue ex : JsonRpcError
        raise ex unless ex.method_not_found?
        @rpc.send_request("session.destroy", params)
      end
      if response.as_h?.try(&.["success"]?).try(&.as_bool?) == false
        message = response["error"]?.try(&.as_s?) || "Unknown error"
        raise CopilotError.new("Failed to detach session #{@session_id}: #{message}")
      end
      release
    end

    # Destroy this session, releasing server-side resources. Best-effort
    # `detach`: the on-disk state is kept, so the session can be resumed.
    def destroy : Nil
      return if @destroyed

      begin
        detach
      rescue
        # Best-effort cleanup
      end

      release
    end

    # Returns true if this session has been destroyed.
    def destroyed? : Bool
      @destroyed
    end

    # Change the Auto routing preference without changing the session's model
    # (`session.model.switchAutoTier`). `tier` is one of `AutoTier` (`fast`,
    # `efficiency`, `balance`, `intelligence`), or nil for the provider's
    # default Auto routing. Requires the session model to be `auto`.
    def switch_auto_tier(tier : String?) : JSON::Any
      @rpc.send_request("session.model.switchAutoTier", JSON::Any.new({
        "sessionId" => JSON::Any.new(@session_id),
        "autoTier"  => JSON::Any.new(tier),
      }))
    end

    # Re-run the managed-settings Policy Helper for this session
    # (`session.managedSettings.recheckPolicyHelper`). Returns the managed
    # settings snapshot; when the helper still fails it carries
    # `policyHelperFailure` (parse it with `PolicyHelperFailure.from_json`).
    def recheck_policy_helper : JSON::Any
      @rpc.send_request("session.managedSettings.recheckPolicyHelper",
        JSON::Any.new({"sessionId" => JSON::Any.new(@session_id)}))
    end

    # Set the permission mode (`session.permissions.setMode`), for example
    # `"manual"`, `"assisted"`, or `"allow-all"`. A refused mode returns
    # `success == false` with a `reason` such as
    # `PermissionModeRefusalReason::MANAGED_POLICY`.
    def set_permission_mode(mode : String) : PermissionModeSetResult
      result = @rpc.send_request("session.permissions.setMode", JSON::Any.new({
        "sessionId" => JSON::Any.new(@session_id),
        "mode"      => JSON::Any.new(mode),
      }))
      return PermissionModeSetResult.new(false, mode) unless result.as_h?
      PermissionModeSetResult.from_json(result.to_json)
    end

    # Experimental: the runtime's permission capabilities for this session
    # (`session.permissions.getCapabilities`), including whether it supports the
    # host policy pre-check.
    def get_permission_capabilities : PermissionsCapabilities
      result = @rpc.send_request("session.permissions.getCapabilities",
        JSON::Any.new({"sessionId" => JSON::Any.new(@session_id)}))
      return PermissionsCapabilities.new unless result.as_h?
      PermissionsCapabilities.from_json(result.to_json)
    end

    # Experimental: replaces selected permission settings of this session
    # (`session.permissions.configure`); only the fields you set are sent.
    def configure_permissions(params : PermissionsConfigureParams) : PermissionsConfigureResult
      configure_permissions(JSON.parse(params.to_json).as_h)
    end

    # Experimental: `session.permissions.configure` with raw params (any
    # `PermissionsConfigureParams` field, camelCase).
    def configure_permissions(params : Hash(String, JSON::Any)) : PermissionsConfigureResult
      payload = params.dup
      payload["sessionId"] = JSON::Any.new(@session_id)
      result = @rpc.send_request("session.permissions.configure", JSON::Any.new(payload))
      return PermissionsConfigureResult.new unless result.as_h?
      PermissionsConfigureResult.from_json(result.to_json)
    end

    # Subscribe to live shell output of running tools (`tool.shell_output`
    # events). Returns a subscription ID for `#off`.
    def on_shell_output(&handler : ToolShellOutputData -> Nil) : String
      on(SessionEventTypes::TOOL_SHELL_OUTPUT) do |event|
        if data = ToolShellOutputData.from_event(event)
          handler.call(data)
        end
        nil
      end
    end

    # Register the session hook handlers (called by CopilotClient).
    def register_hooks(hooks : SessionHooks?) : Nil
      @hooks = hooks
    end

    # Answer a `hooks.invoke` request; returns the hook output, or nil.
    def handle_hooks_invoke(hook_type : String, input : JSON::Any) : JSON::Any?
      hooks = @hooks
      return nil unless hooks

      case hook_type
      when "subagentStart"
        if handler = hooks.on_subagent_start
          output = handler.call(SubagentStartHookInput.from_json(input.to_json), @session_id)
          return output ? JSON.parse(output.to_json) : nil
        end
      when "subagentStop"
        if handler = hooks.on_subagent_stop
          output = handler.call(SubagentStopHookInput.from_json(input.to_json), @session_id)
          return output ? JSON.parse(output.to_json) : nil
        end
      end

      if handler = hooks.handlers[hook_type]?
        return handler.call(input, @session_id)
      end
      nil
    end

    # Register the shell authentication handler (called by CopilotClient).
    def register_shell_authentication_handler(handler : ShellAuthenticationHandler?) : Nil
      @shell_authentication_handler = handler
    end

    # Answer a `shellAuthentication.request`. Resolves to cancel when no handler
    # is registered, the handler raises, or the runtime cancels the request first.
    def handle_shell_authentication_request(request : ShellAuthenticationRequest) : ShellAuthenticationResponse
      handler = @shell_authentication_handler
      return ShellAuthenticationResponse.cancel if handler.nil? || @destroyed || request.request_id.empty?

      channel = Channel(ShellAuthenticationResponse).new(1)
      @mutex.synchronize { @pending_shell_authentications[request.request_id] = channel }
      spawn do
        answer = begin
          handler.call(request)
        rescue
          ShellAuthenticationResponse.cancel
        end
        select
        when channel.send(answer)
        else
        end
      end

      response = channel.receive
      @mutex.synchronize do
        if @pending_shell_authentications[request.request_id]? == channel
          @pending_shell_authentications.delete(request.request_id)
        end
      end
      response
    end

    # Handle a `shellAuthentication.cancel`: the pending request resolves to
    # cancel and a later answer from the handler is ignored.
    def cancel_shell_authentication_request(request_id : String) : Nil
      channel = @mutex.synchronize { @pending_shell_authentications.delete(request_id) }
      return unless channel
      select
      when channel.send(ShellAuthenticationResponse.cancel)
      else
      end
    end

    # Register the app-side memory store (called by CopilotClient).
    def register_memory_store(handler : MemoryStoreHandler?) : Nil
      @memory_store_handler = handler
    end

    # Register the ask_user handler (called by CopilotClient).
    def register_user_input_handler(handler : UserInputHandler?) : Nil
      @user_input_handler = handler
    end

    # Answer a `userInput.request` with the registered handler. The request
    # carries `image_attachment_constraints` when the runtime accepts image
    # answers; the response's `attachments` are sent only when set.
    def handle_user_input_request(request : UserInputRequest) : UserInputResponse
      handler = @user_input_handler
      raise CopilotError.new("User input requested but no handler registered") if handler.nil? || @destroyed
      handler.call(request)
    end

    # Store a memory with the registered handler (`memoryStore.store`).
    def handle_memory_store(memory : StoredMemory) : Nil
      handler = @memory_store_handler
      raise CopilotError.new("Memory store owner is unavailable") if handler.nil? || @destroyed
      handler.call(memory)
    end

    # Dispatch an event to all registered handlers.
    # Called internally by CopilotClient when events arrive. Protocol 4
    # broadcast requests (custom tools, permission prompts, elicitation, slash
    # commands, MCP OAuth) are answered first, each in its own fiber.
    def dispatch_event(event : SessionEvent) : Nil
      handle_broadcast_event(event)
      handlers = @mutex.synchronize { @event_handlers.values.dup }
      handlers.each do |handler|
        begin
          handler.call(event)
        rescue ex
          STDERR.puts "Event handler error: #{ex.message}"
        end
      end
    end

    # Run a registered tool handler locally and return its result, or an error
    # if the tool is not registered. The runtime does not call this: protocol 4
    # tool calls arrive as `external_tool.requested` events and are answered
    # with `session.tools.handlePendingToolCall`.
    def handle_tool_call(payload : ToolCallRequestPayload) : JSON::Any
      handler = @mutex.synchronize { @tool_handlers[payload.tool_name]? }

      unless handler
        return JSON.parse(%Q({"error": "Unknown tool: #{payload.tool_name}"}))
      end

      invocation = ToolInvocation.new(
        session_id: payload.session_id,
        tool_call_id: payload.tool_call_id,
        tool_name: payload.tool_name,
        arguments: payload.arguments
      )

      begin
        handler.call(payload.arguments, invocation)
      rescue ex
        JSON.parse(%Q({"error": "Tool execution failed: #{ex.message}"}))
      end
    end

    # Evaluate a permission request with the session's handler locally (deny
    # when none is set). The runtime does not call this: protocol 4 permission
    # prompts arrive as `permission.requested` events.
    def handle_permission_request(request : PermissionRequest) : PermissionRequestResult
      if handler = @permission_handler
        handler.call(request, @session_id)
      else
        CopilotSDK.deny_all_permissions(request, @session_id)
      end
    end

    # Returns the list of currently registered tool definitions.
    def tool_definitions : Array(ToolDefinition)
      @mutex.synchronize { @tool_definitions.dup }
    end

    # Converts a tool handler's return value to the `result` of
    # `session.tools.handlePendingToolCall`: a string or a tool result object
    # (`textResultForLlm` and `resultType`, see `ToolResultObject`) as is, null
    # as an empty string, and any other JSON value serialized to a string.
    def self.wire_tool_result(raw : JSON::Any) : JSON::Any
      value = raw.raw
      case value
      when Nil
        JSON::Any.new("")
      when String
        raw
      when Hash
        if value["textResultForLlm"]?.try(&.as_s?) && value["resultType"]?.try(&.as_s?)
          raw
        else
          JSON::Any.new(raw.to_json)
        end
      else
        JSON::Any.new(raw.to_json)
      end
    end

    # :nodoc:
    # A non-empty message for an exception (an empty one would read as success).
    def self.error_message(ex : Exception) : String
      message = ex.message
      message.nil? || message.empty? ? ex.class.name : message
    end

    # Answers the protocol 4 broadcast requests: the runtime sends custom tool
    # calls, permission prompts, elicitations, slash commands and MCP OAuth
    # requests to every attached client as session events, and the owner
    # answers with a session RPC. Handlers run in their own fibers, so one that
    # waits on the runtime never blocks event dispatch or the JSON-RPC reader.
    private def handle_broadcast_event(event : SessionEvent) : Nil
      return if @destroyed
      data = event.data
      return unless data && data.as_h?
      case event.type
      when "external_tool.requested"
        handle_external_tool_requested(data)
      when "external_tool.completed"
        # Answered elsewhere (or gone) before this session claimed it: stop
        # tracking the call so it is never answered.
        if request_id = data["requestId"]?.try(&.as_s?)
          @mutex.synchronize { @pending_tool_calls.delete(request_id) }
        end
      when "permission.requested"
        # Already resolved by a permissionRequest hook; no answer is expected.
        return if data["resolvedByHook"]?.try(&.as_bool?) == true
        permission_handler = @permission_handler
        permission_request_id = data["requestId"]?.try(&.as_s?)
        return unless permission_handler && permission_request_id
        spawn execute_permission_and_respond(permission_handler, permission_request_id, data)
      when "elicitation.requested"
        elicitation_handler = @elicitation_handler
        elicitation_request_id = data["requestId"]?.try(&.as_s?)
        return unless elicitation_handler && elicitation_request_id
        spawn execute_elicitation_and_respond(elicitation_handler, elicitation_request_id, data)
      when "command.execute"
        command_request_id = data["requestId"]?.try(&.as_s?)
        return unless command_request_id
        spawn execute_command_and_respond(command_request_id, data)
      when "mcp.oauth_required"
        mcp_auth_handler = @mcp_auth_handler
        mcp_request_id = data["requestId"]?.try(&.as_s?)
        return unless mcp_auth_handler && mcp_request_id
        spawn execute_mcp_auth_and_respond(mcp_auth_handler, mcp_request_id, data)
      end
    end

    # Runs the handler of an `external_tool.requested` call this session owns.
    # Calls declared without a handler (`hasHandler: false`), tools without a
    # handler in this session (another client may own them), and duplicates of
    # a call in flight are left alone.
    private def handle_external_tool_requested(data : JSON::Any) : Nil
      return if data["hasHandler"]?.try(&.as_bool?) == false
      request_id = data["requestId"]?.try(&.as_s?)
      tool_name = data["toolName"]?.try(&.as_s?)
      return unless request_id && tool_name
      handler = @mutex.synchronize do
        registered = @tool_handlers[tool_name]?
        if registered && !@pending_tool_calls.has_key?(request_id)
          @pending_tool_calls[request_id] = true
          registered
        end
      end
      return unless handler
      tool_call_id = data["toolCallId"]?.try(&.as_s?) || ""
      arguments = data["arguments"]? || JSON::Any.new({} of String => JSON::Any)
      spawn execute_tool_and_respond(request_id, tool_name, tool_call_id, arguments, handler)
    end

    # Runs a tool handler and answers with `session.tools.handlePendingToolCall`
    # (`result`, or `error` when the handler raises). A `{success: false}`
    # answer (another client answered first) is not an error.
    private def execute_tool_and_respond(request_id : String, tool_name : String,
                                         tool_call_id : String, arguments : JSON::Any,
                                         handler : ToolHandler) : Nil
      invocation = ToolInvocation.new(session_id: @session_id, tool_call_id: tool_call_id,
        tool_name: tool_name, arguments: arguments, request_id: request_id)
      invocation.progress_reporter = ->(message : String) { report_tool_progress(request_id, message); nil }
      result = nil
      error = nil
      begin
        result = CopilotSession.wire_tool_result(handler.call(arguments, invocation))
      rescue ex
        error = CopilotSession.error_message(ex)
      ensure
        # A handler can keep its invocation; reporting stops once it returns.
        invocation.progress_reporter = nil
      end
      # Claim the call before answering: `external_tool.completed` can arrive
      # before the answer's response and must not cancel this answer.
      return unless claim_tool_call(request_id)
      attempts = 2
      if result
        begin
          send_tool_answer(request_id, "result", result)
          return
        rescue ex
          # The result never reached the runtime, which still waits on the call:
          # answer it with the delivery failure instead.
          return if @destroyed
          error = CopilotSession.error_message(ex)
          attempts = 1
        end
      end
      message = error || "Tool execution failed"
      attempts.times do
        begin
          send_tool_answer(request_id, "error", JSON::Any.new(message))
          return
        rescue
          return if @destroyed
        end
      end
    end

    private def send_tool_answer(request_id : String, key : String, value : JSON::Any) : Nil
      @rpc.send_request("session.tools.handlePendingToolCall", JSON::Any.new({
        "sessionId" => JSON::Any.new(@session_id),
        "requestId" => JSON::Any.new(request_id),
        key         => value,
      }))
    end

    # Takes ownership of answering a tool call; false when the call completed
    # elsewhere or the session was released.
    private def claim_tool_call(request_id : String) : Bool
      @mutex.synchronize do
        !@destroyed && !@pending_tool_calls.delete(request_id).nil?
      end
    end

    # Best-effort `session.tools.reportProgress`; never raises.
    private def report_tool_progress(request_id : String, message : String) : Nil
      return if @destroyed || !@rpc.running?
      @rpc.send_request("session.tools.reportProgress", JSON::Any.new({
        "sessionId" => JSON::Any.new(@session_id),
        "requestId" => JSON::Any.new(request_id),
        "message"   => JSON::Any.new(message),
      }))
    rescue
      # Progress is best-effort (older runtimes answer method-not-found).
    end

    # Runs the permission handler and answers with
    # `session.permissions.handlePendingPermissionRequest`. `no-result` sends
    # nothing; a failing handler answers `user-not-available`.
    private def execute_permission_and_respond(handler : PermissionHandler, request_id : String,
                                               data : JSON::Any) : Nil
      request = PermissionRequest.from_event_data(@session_id, data)
      result = handler.call(request, @session_id)
      decision = result.to_wire_decision
      return if decision.nil? || @destroyed
      params = {
        "sessionId" => JSON::Any.new(@session_id),
        "requestId" => JSON::Any.new(request_id),
        "result"    => JSON::Any.new(decision),
      }
      if context = result.decision_context
        params["decisionContext"] = JSON::Any.new(context)
      end
      @rpc.send_request("session.permissions.handlePendingPermissionRequest", JSON::Any.new(params))
    rescue
      return if @destroyed
      begin
        @rpc.send_request("session.permissions.handlePendingPermissionRequest", JSON::Any.new({
          "sessionId" => JSON::Any.new(@session_id),
          "requestId" => JSON::Any.new(request_id),
          "result"    => JSON::Any.new({"kind" => JSON::Any.new(PermissionDecisionKind::USER_NOT_AVAILABLE)}),
        }))
      rescue
        # Connection lost; nothing more to do.
      end
    end

    # Runs the elicitation handler and answers with
    # `session.ui.handlePendingElicitation`; a failing handler cancels.
    private def execute_elicitation_and_respond(handler : ElicitationHandler, request_id : String,
                                                data : JSON::Any) : Nil
      request = ElicitationRequest.new(
        session_id: @session_id,
        message: data["message"]?.try(&.as_s?) || "",
        mode: data["mode"]?.try(&.as_s?),
        requested_schema: data["requestedSchema"]?.try(&.as_h?),
        request_id: request_id,
        elicitation_source: data["elicitationSource"]?.try(&.as_s?),
        url: data["url"]?.try(&.as_s?),
        meta: data["_meta"]?
      )
      result = handler.call(request)
      answer = {"action" => JSON::Any.new(result.action)}
      if content = result.content
        answer["content"] = JSON::Any.new(content)
      end
      unless (meta = result.meta).nil?
        answer["_meta"] = meta
      end
      send_elicitation_answer(request_id, answer)
    rescue
      return if @destroyed
      begin
        send_elicitation_answer(request_id, {"action" => JSON::Any.new("cancel")})
      rescue
        # Connection lost; nothing more to do.
      end
    end

    private def send_elicitation_answer(request_id : String, answer : Hash(String, JSON::Any)) : Nil
      @rpc.send_request("session.ui.handlePendingElicitation", JSON::Any.new({
        "sessionId" => JSON::Any.new(@session_id),
        "requestId" => JSON::Any.new(request_id),
        "result"    => JSON::Any.new(answer),
      }))
    end

    # Runs a slash command handler and answers with
    # `session.commands.handlePendingCommand` (with `error` when it raises or
    # no handler is registered for the command).
    private def execute_command_and_respond(request_id : String, data : JSON::Any) : Nil
      command_name = data["commandName"]?.try(&.as_s?) || ""
      handler = @mutex.synchronize { @command_handlers[command_name]? }
      params = {"sessionId" => JSON::Any.new(@session_id), "requestId" => JSON::Any.new(request_id)}
      if handler
        begin
          handler.call(CommandContext.new(@session_id, data["command"]?.try(&.as_s?) || "",
            command_name, data["args"]?.try(&.as_s?) || ""))
        rescue ex
          params["error"] = JSON::Any.new(CopilotSession.error_message(ex))
        end
        return if @destroyed
      else
        params["error"] = JSON::Any.new("Unknown command: #{command_name}")
      end
      @rpc.send_request("session.commands.handlePendingCommand", JSON::Any.new(params))
    rescue
      # Connection lost or RPC error; nothing more to do.
    end

    # Runs the MCP OAuth handler and answers with
    # `session.mcp.oauth.handlePendingRequest`: a token, or `cancelled` when the
    # handler returns an empty string or raises.
    private def execute_mcp_auth_and_respond(handler : McpAuthHandler, request_id : String,
                                             data : JSON::Any) : Nil
      response = begin
        token = handler.call(data)
        if token.empty?
          {"kind" => JSON::Any.new("cancelled")}
        else
          {"kind" => JSON::Any.new("token"), "accessToken" => JSON::Any.new(token)}
        end
      rescue
        {"kind" => JSON::Any.new("cancelled")}
      end
      @rpc.send_request("session.mcp.oauth.handlePendingRequest", JSON::Any.new({
        "sessionId" => JSON::Any.new(@session_id),
        "requestId" => JSON::Any.new(request_id),
        "result"    => JSON::Any.new(response),
      }))
    rescue
      # Connection lost or RPC error; nothing more to do.
    end

    # Clear local state, resolve pending prompts, and notify the owning client.
    private def release : Nil
      return if @destroyed
      @destroyed = true
      pending = @mutex.synchronize do
        @event_handlers.clear
        @tool_handlers.clear
        @command_handlers.clear
        @pending_tool_calls.clear
        channels = @pending_shell_authentications.values
        @pending_shell_authentications.clear
        channels
      end
      pending.each do |channel|
        select
        when channel.send(ShellAuthenticationResponse.cancel)
        else
        end
      end
      @hooks = nil
      @shell_authentication_handler = nil
      @user_input_handler = nil
      @memory_store_handler = nil
      @permission_handler = nil
      @elicitation_handler = nil
      @mcp_auth_handler = nil
      if close = @on_close
        @on_close = nil
        close.call
      end
    end

    private def get_trace_context : Hash(String, String)
      if provider = @trace_context_provider
        begin
          ctx = provider.call
          result = {} of String => String
          result["traceparent"] = ctx.traceparent.not_nil! if ctx.traceparent
          result["tracestate"] = ctx.tracestate.not_nil! if ctx.tracestate
          result
        rescue
          {} of String => String
        end
      else
        {} of String => String
      end
    end
  end
end
