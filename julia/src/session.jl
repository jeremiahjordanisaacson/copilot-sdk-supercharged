# --------------------------------------------------------------------------------------------
#  Copyright (c) Microsoft Corporation. All rights reserved.
# --------------------------------------------------------------------------------------------

# CopilotSession -- represents a single conversation session with the Copilot CLI.

"""
    CopilotSession

A live conversation session backed by a JSON-RPC connection to the Copilot CLI.

Use `CopilotClient.create_session` to obtain an instance.  The session supports
event subscriptions via `on`, sending messages with `send` / `send_and_wait`,
and graceful teardown with `disconnect`.
"""
mutable struct CopilotSession
    session_id::String
    rpc::JsonRpcClient
    config::SessionConfig
    listeners::Vector{Function}
    tools::Dict{String, Tool}
    connected::Bool
    listener_lock::ReentrantLock
    close_callbacks::Vector{Function}  # run once by `disconnect`
    # requestId => true while a tool handler runs and the request is not yet claimed
    pending_tools::Dict{String, Bool}
    pending_lock::ReentrantLock
end

function CopilotSession(session_id::String, rpc::JsonRpcClient, config::SessionConfig)
    tools = Dict{String, Tool}()
    for t in config.tools
        if t isa Tool
            tools[t.name] = t
        end
    end
    CopilotSession(session_id, rpc, config, Function[], tools, true, ReentrantLock(), Function[],
        Dict{String, Bool}(), ReentrantLock())
end

# -- Event handling ---------------------------------------------------------------

"""
    on(session, handler) -> Nothing

Register `handler(event::SessionEvent)` for all session events.
"""
function on(session::CopilotSession, handler::Function)
    lock(session.listener_lock) do
        push!(session.listeners, handler)
    end
    return nothing
end

"""
    on(handler, session) -> Nothing

Do-block form: `on(session) do event ... end`.
"""
on(handler::Function, session::CopilotSession) = on(session, handler)

"""Fire an event to all registered listeners."""
function _emit(session::CopilotSession, event::SessionEvent)
    handlers = lock(session.listener_lock) do
        copy(session.listeners)
    end
    for h in handlers
        try
            h(event)
        catch e
            @error "Session event handler error" event_type=event.type exception=(e, catch_backtrace())
        end
    end

    # Also call the config-level handler if present
    if session.config.on_event !== nothing
        try
            session.config.on_event(event)
        catch e
            @error "Config on_event handler error" exception=(e, catch_backtrace())
        end
    end
end

# -- Sending messages -------------------------------------------------------------

"""
    send(session, prompt::String; kwargs...)
    send(session, opts::MessageOptions)

Send a message to the session (`session.send`). Returns the message ID (or `nothing`);
listen for events via `on`.
"""
function send(session::CopilotSession, opts::MessageOptions)
    session.connected || throw(ErrorException("Session is disconnected"))
    params = Dict{String, Any}(
        "sessionId" => session.session_id,
        "prompt"    => opts.prompt,
    )
    if opts.attachments !== nothing
        params["attachments"] = opts.attachments
    end
    if opts.mode !== nothing
        params["mode"] = opts.mode
    end
    if opts.agent_mode !== nothing
        params["agentMode"] = opts.agent_mode
    end
    if opts.display_prompt !== nothing
        params["displayPrompt"] = opts.display_prompt
    end
    if opts.request_headers !== nothing
        params["requestHeaders"] = opts.request_headers
    end
    if opts.source !== nothing
        params["source"] = opts.source
    end
    if opts.client_turn_id !== nothing
        params["clientTurnId"] = opts.client_turn_id
    end
    if opts.response_schema !== nothing
        # Structured output: the reply is a JSON document matching the schema.
        params["responseFormat"] = Dict{String, Any}(
            "type" => "json_schema",
            "jsonSchema" => Dict{String, Any}(
                "name" => "response",
                "strict" => true,
                "schema" => opts.response_schema,
            ),
        )
    end
    result = send_request(session.rpc, "session.send", params)
    return result isa AbstractDict ? get(result, "messageId", nothing) : nothing
end

send(session::CopilotSession, prompt::String; kwargs...) =
    send(session, MessageOptions(; prompt, kwargs...))

"""
    send_and_wait(session, opts; timeout=120) -> SessionEvent

Send a message and block until the session becomes idle, returning the final
`session.idle` event. Raises on timeout.
"""
function send_and_wait(session::CopilotSession, opts::MessageOptions; timeout::Real=120)
    ch = Channel{SessionEvent}(1)
    listener = event -> begin
        # Never block the event dispatch: only the first idle event is kept
        if event.type == "session.idle" && !isready(ch)
            try put!(ch, event) catch; end
        end
    end
    on(session, listener)

    try
        send(session, opts)

        result = timedwait(timeout) do
            isready(ch)
        end
        if result === :timed_out
            throw(ErrorException("send_and_wait timed out after $(timeout)s"))
        end
        return take!(ch)
    finally
        lock(session.listener_lock) do
            filter!(h -> h !== listener, session.listeners)
        end
    end
end

send_and_wait(session::CopilotSession, prompt::String; timeout::Real=120, kwargs...) =
    send_and_wait(session, MessageOptions(; prompt, kwargs...); timeout)

# -- Tool handling ----------------------------------------------------------------

# Reports progress for one tool call until its handler returns.
mutable struct _ToolProgressReporter
    session::Any  # CopilotSession
    request_id::String
    active::Bool
end

"""
    report_progress(invocation::ToolInvocation, message) -> Nothing

Experimental: report progress for the running tool call. The runtime turns each report into
a `tool.execution_progress` session event with the call's `toolCallId` and the message in
`progressMessage`. Reporting is best-effort: failures (including runtimes without
`session.tools.reportProgress`) are ignored and never fail the tool call, and calls after the
handler returns or after the session disconnects do nothing.
"""
function report_progress(invocation::ToolInvocation, message::AbstractString)
    reporter = invocation.reporter
    reporter isa _ToolProgressReporter || return nothing
    reporter.active || return nothing
    session = reporter.session
    (session.connected && session.rpc.running) || return nothing
    try
        send_request(session.rpc, "session.tools.reportProgress", Dict{String, Any}(
            "sessionId" => session.session_id,
            "requestId" => reporter.request_id,
            "message"   => String(message),
        ); timeout=30)
    catch
        # Progress is best-effort and must never fail the tool call.
    end
    return nothing
end

# Wire `result` of a tool handler's return value: a string, or a ToolResultObject for a
# `ToolResult` that is not a plain success (or an already-shaped Dict).
function _tool_result_wire(result)
    result === nothing && return ""
    result isa AbstractString && return String(result)
    if result isa ToolResult
        if result.result_type == TOOL_SUCCESS && result.error === nothing && result.session_log === nothing
            return result.text_result_for_llm
        end
        wire = Dict{String, Any}(
            "textResultForLlm" => result.text_result_for_llm,
            "resultType"       => TOOL_RESULT_STRINGS[result.result_type],
        )
        result.error !== nothing && (wire["error"] = result.error)
        result.session_log !== nothing && (wire["sessionLog"] = result.session_log)
        return wire
    end
    if result isa AbstractDict && get(result, "textResultForLlm", nothing) isa AbstractString &&
            get(result, "resultType", nothing) isa AbstractString
        return Dict{String, Any}(String(k) => v for (k, v) in result)
    end
    if result isa AbstractDict || result isa AbstractVector || result isa NamedTuple
        return JSON3.write(result)
    end
    return string(result)
end

# -- Lifecycle --------------------------------------------------------------------

"""
    disconnect(session)

Disconnect from the session and release resources. Sends `session.detach` (falling back to
`session.destroy` on CLIs without it), so the session can be resumed later. Safe to call
multiple times.
"""
function disconnect(session::CopilotSession)
    session.connected || return nothing
    session.connected = false
    # Running tool calls are no longer answered
    lock(session.pending_lock) do
        empty!(session.pending_tools)
    end
    try
        detach_session(session)
    catch; end
    callbacks = copy(session.close_callbacks)
    empty!(session.close_callbacks)
    for callback in callbacks
        try callback() catch; end
    end
    return nothing
end

"""
    detach_session(session) -> Any

Send `session.detach` for the session (keeping its state for a later resume). Falls back to
`session.destroy` when the CLI does not implement `session.detach`.
"""
function detach_session(session::CopilotSession)
    params = Dict{String, Any}("sessionId" => session.session_id)
    try
        return send_request(session.rpc, "session.detach", params; timeout=10)
    catch e
        if e isa JsonRpcError && e.code == -32601
            return send_request(session.rpc, "session.destroy", params; timeout=10)
        end
        rethrow()
    end
end

"""
    switch_auto_tier(session, tier) -> Any

Change the experimental Auto routing preference (`"fast"`, `"efficiency"`, `"balance"`, or
`"intelligence"`) without changing the model; `nothing` restores the provider default.
"""
function switch_auto_tier(session::CopilotSession, tier::Union{AbstractString, Nothing})
    send_request(session.rpc, "session.model.switchAutoTier",
        Dict{String, Any}("sessionId" => session.session_id, "autoTier" => tier); timeout=30)
end

"""
    get_managed_settings(session) -> Any

Managed (enterprise) settings resolved for the session; read a `policyHelperFailure`
member with `policy_helper_failure`.
"""
get_managed_settings(session::CopilotSession) =
    send_request(session.rpc, "session.managedSettings.get",
        Dict{String, Any}("sessionId" => session.session_id); timeout=30)

"""
    recheck_policy_helper(session) -> Any

Re-run the managed-settings policy helper for the session.
"""
recheck_policy_helper(session::CopilotSession) =
    send_request(session.rpc, "session.managedSettings.recheckPolicyHelper",
        Dict{String, Any}("sessionId" => session.session_id); timeout=60)

"""
    set_permission_mode(session, mode) -> PermissionModeSetResult

Change the session's permission mode (`"manual"`, `"assisted"`, or `"allow-all"`). A refused
mode returns `success == false` and, when known, a `reason` such as
`PERMISSION_MODE_REFUSAL_MANAGED_POLICY`.
"""
function set_permission_mode(session::CopilotSession, mode::AbstractString)
    result = send_request(session.rpc, "session.permissions.setMode",
        Dict{String, Any}("sessionId" => session.session_id, "mode" => mode); timeout=30)
    result isa AbstractDict || return PermissionModeSetResult(mode=String(mode))
    reason = get(result, "reason", nothing)
    return PermissionModeSetResult(
        success = get(result, "success", false) === true,
        mode    = string(get(result, "mode", mode)),
        reason  = reason === nothing ? nothing : string(reason),
    )
end

# -- Permission requests (SDK protocol 4) -----------------------------------------

# PermissionRequest for a `permission.requested` event's data.
function _permission_request_from_event(data::AbstractDict; session_id::AbstractString="")
    raw = get(data, "permissionRequest", nothing)
    details = raw isa AbstractDict ? Dict{String, Any}(raw) : Dict{String, Any}()
    kind = _str(get(details, "kind", ""))
    args = get(details, "args", nothing)
    prompt_request = get(data, "promptRequest", nothing)
    return PermissionRequest(
        permission_id   = _str(get(data, "requestId", "")),
        tool_name       = _str(get(details, "toolName", kind)),
        description     = _str(something(get(details, "intention", nothing),
                                         get(details, "toolDescription", nothing), "")),
        arguments       = args isa AbstractDict ? Dict{String, Any}(args) : Dict{String, Any}(),
        kind            = kind,
        tool_call_id    = _str(get(details, "toolCallId", "")),
        details         = details,
        session_id      = String(session_id),
        prompt_request  = prompt_request isa AbstractDict ? Dict{String, Any}(prompt_request) : nothing,
        agent_mode      = _opt_str(get(data, "agentMode", nothing)),
        permission_mode = _opt_str(get(data, "permissionMode", nothing)),
    )
end

# Protocol 4 permission decision kinds, sent as given.
const _PERMISSION_DECISION_KINDS = ("approve-once", "approve-for-session", "approve-for-location",
    "approve-permanently", "approve-read-only-for-session", "reject", "user-not-available")

# Protocol 4 kind for a handler decision kind: legacy approvals ("approved", "allow", ...) approve
# once and every denial ("deny", "denied-interactively-by-user", "denied-by-rules", ...) rejects.
# The runtime fails the tool call for legacy kinds, so they are never sent.
function _permission_decision_kind(kind::AbstractString)
    kind in _PERMISSION_DECISION_KINDS && return String(kind)
    kind in ("allow", "approve", "approved", "yes") && return "approve-once"
    return "reject"
end

# Wire decision (`result`) for a permission handler's return value: `true`/"allow"/"approved"
# approve once, `false`/"deny"/"denied-*" reject, `nothing` reports that no user is available,
# a `PermissionResponse` approves (`allowed`) or rejects (with `reason` as feedback), and a Dict
# or NamedTuple with a `kind` is sent with its kind mapped. "no-result" sends nothing (the
# request stays pending for another client).
function _permission_decision_wire(decision)
    if decision isa PermissionResponse
        decision.allowed && return Dict{String, Any}("kind" => "approve-once")
        wire = Dict{String, Any}("kind" => "reject")
        decision.reason === nothing || (wire["feedback"] = decision.reason)
        return wire
    end
    if decision isa AbstractDict || decision isa NamedTuple
        wire = Dict{String, Any}(String(k) => v for (k, v) in pairs(decision)
            if !(String(k) in ("decision_context", "decisionContext")))
        kind = get(wire, "kind", nothing)
        kind == "no-result" && return nothing
        wire["kind"] = kind isa AbstractString ? _permission_decision_kind(kind) : "reject"
        return wire
    end
    decision isa Bool && return Dict{String, Any}("kind" => decision ? "approve-once" : "reject")
    decision === nothing && return Dict{String, Any}("kind" => "user-not-available")
    choice = string(decision)
    choice == "no-result" && return nothing
    return Dict{String, Any}("kind" => _permission_decision_kind(choice))
end

# Optional `decisionContext` sent next to the decision (PermissionResponse.decision_context or a
# `decision_context` / `decisionContext` member of a Dict or NamedTuple decision).
function _permission_decision_context(decision)
    decision isa PermissionResponse && return decision.decision_context
    if decision isa AbstractDict || decision isa NamedTuple
        return something(_field(decision, :decision_context), _field(decision, :decisionContext), Some(nothing))
    end
    return nothing
end

"""Answer a `permission.requested` event with the session's `on_permission_request` handler
(`session.permissions.handlePendingPermissionRequest`)."""
function _handle_permission_requested(session::CopilotSession, event::SessionEvent)
    data = event.data
    get(data, "resolvedByHook", false) === true && return nothing
    handler = session.config.on_permission_request
    handler === nothing && return nothing
    request_id = get(data, "requestId", nothing)
    request_id isa AbstractString || return nothing

    params = Dict{String, Any}("sessionId" => session.session_id, "requestId" => request_id)
    try
        decision = handler(_permission_request_from_event(data; session_id=session.session_id))
        result = _permission_decision_wire(decision)
        result === nothing && return nothing
        params["result"] = result
        context = _permission_decision_context(decision)
        context === nothing || (params["decisionContext"] = context)
    catch e
        @error "Permission handler error" exception=(e, catch_backtrace())
        params["result"] = Dict{String, Any}("kind" => "user-not-available")
    end
    session.connected || return nothing
    try
        # Permission events reach every attached connection: a late answer gets
        # {"success": false}, which is not an error.
        send_request(session.rpc, "session.permissions.handlePendingPermissionRequest", params; timeout=30)
    catch e
        session.connected && @error "Permission decision delivery failed" exception=(e, catch_backtrace())
    end
    return nothing
end

# -- External tools (SDK protocol 4) ----------------------------------------------

"""Run a registered tool for an `external_tool.requested` event and answer it with
`session.tools.handlePendingToolCall`."""
function _handle_external_tool(session::CopilotSession, event::SessionEvent)
    data = event.data
    get(data, "hasHandler", true) === false && return nothing
    request_id = get(data, "requestId", nothing)
    tool_name = get(data, "toolName", nothing)
    (request_id isa AbstractString && tool_name isa AbstractString) || return nothing
    # Another connection may own the tool: never answer for a tool without a local handler.
    tool = get(session.tools, tool_name, nothing)
    (tool === nothing || !session.connected) && return nothing
    request_id = String(request_id)
    started = lock(session.pending_lock) do
        haskey(session.pending_tools, request_id) && return false  # duplicate of a running call
        session.pending_tools[request_id] = true
        return true
    end
    started || return nothing

    reporter = _ToolProgressReporter(session, request_id, true)
    invocation = ToolInvocation(
        session_id   = session.session_id,
        tool_call_id = _str(get(data, "toolCallId", "")),
        tool_name    = tool_name,
        arguments    = get(data, "arguments", nothing),
        request_id   = request_id,
        reporter     = reporter,
    )
    params = Dict{String, Any}("sessionId" => session.session_id, "requestId" => request_id)
    try
        params["result"] = _tool_result_wire(tool.handler(invocation))
    catch e
        message = sprint(showerror, e)
        params["error"] = "Tool error: " * (isempty(message) ? string(typeof(e)) : message)
    finally
        # A handler can keep its invocation: later reports do nothing.
        reporter.active = false
    end

    # Claim the request before answering: `external_tool.completed` for it can arrive before
    # the answer's response. A request completed while the handler ran is not answered.
    claimed = lock(session.pending_lock) do
        pop!(session.pending_tools, request_id, false)
    end
    (claimed && session.connected) || return nothing
    try
        # {"success": false} (answered by another connection, or gone) is not an error.
        send_request(session.rpc, "session.tools.handlePendingToolCall", params; timeout=30)
    catch e
        session.connected &&
            @error "External tool result delivery failed" tool=tool_name exception=(e, catch_backtrace())
    end
    return nothing
end

"""Stop tracking a running tool call completed elsewhere (`external_tool.completed`); its
handler's result is then not sent."""
function _handle_external_tool_completed(session::CopilotSession, event::SessionEvent)
    request_id = get(event.data, "requestId", nothing)
    request_id isa AbstractString || return nothing
    lock(session.pending_lock) do
        delete!(session.pending_tools, request_id)
    end
    return nothing
end

# -- Elicitation, commands, and MCP OAuth (SDK protocol 4 events) ------------------

# Wire result of an elicitation handler (ElicitationResult, NamedTuple, Dict, or an action string).
function _elicitation_result_wire(result)
    result === nothing && return Dict{String, Any}("action" => "cancel")
    action = result isa AbstractString ? String(result) : _str(_field(result, :action))
    action in ("accept", "decline", "cancel") ||
        throw(ArgumentError("Invalid elicitation action \"$action\""))
    wire = Dict{String, Any}("action" => action)
    result isa AbstractString && return wire
    content = _field(result, :content)
    content === nothing || (wire["content"] = content)
    meta = something(_field(result, :meta), _field(result, :_meta), Some(nothing))
    meta === nothing || (wire["_meta"] = meta)
    return wire
end

"""Answer an `elicitation.requested` event with the session's `on_elicitation_request` handler
(`session.ui.handlePendingElicitation`); a failing handler cancels the request."""
function _handle_elicitation_requested(session::CopilotSession, event::SessionEvent)
    handler = session.config.on_elicitation_request
    handler === nothing && return nothing
    data = event.data
    request_id = get(data, "requestId", nothing)
    request_id isa AbstractString || return nothing
    schema = get(data, "requestedSchema", nothing)
    meta = get(data, "_meta", nothing)
    context = ElicitationContext(
        session_id         = session.session_id,
        request_id         = request_id,
        message            = _str(get(data, "message", "")),
        requested_schema   = schema isa AbstractDict ? Dict{String, Any}(schema) : nothing,
        mode               = _opt_str(get(data, "mode", nothing)),
        elicitation_source = _opt_str(get(data, "elicitationSource", nothing)),
        url                = _opt_str(get(data, "url", nothing)),
        meta               = meta isa AbstractDict ? Dict{String, Any}(meta) : nothing,
    )
    result = try
        _elicitation_result_wire(handler(context))
    catch e
        @error "Elicitation handler error" exception=(e, catch_backtrace())
        Dict{String, Any}("action" => "cancel")
    end
    session.connected || return nothing
    try
        send_request(session.rpc, "session.ui.handlePendingElicitation", Dict{String, Any}(
            "sessionId" => session.session_id, "requestId" => request_id, "result" => result); timeout=30)
    catch e
        session.connected && @error "Elicitation result delivery failed" exception=(e, catch_backtrace())
    end
    return nothing
end

"""Run the handler of a registered command for a `command.execute` event and answer it with
`session.commands.handlePendingCommand` (an `error` when the handler throws or the command
has no handler)."""
function _handle_command_execute(session::CopilotSession, event::SessionEvent)
    data = event.data
    request_id = get(data, "requestId", nothing)
    request_id isa AbstractString || return nothing
    command_name = _str(get(data, "commandName", ""))
    index = findfirst(c -> c.name == command_name && c.handler !== nothing, session.config.commands)
    params = Dict{String, Any}("sessionId" => session.session_id, "requestId" => request_id)
    if index === nothing
        params["error"] = "Unknown command: $command_name"
    else
        try
            session.config.commands[index].handler(CommandContext(
                session_id   = session.session_id,
                command      = _str(get(data, "command", "")),
                command_name = command_name,
                args         = _str(get(data, "args", "")),
            ))
        catch e
            message = sprint(showerror, e)
            params["error"] = isempty(message) ? string(typeof(e)) : message
        end
    end
    session.connected || return nothing
    try
        send_request(session.rpc, "session.commands.handlePendingCommand", params; timeout=30)
    catch e
        session.connected && @error "Command result delivery failed" exception=(e, catch_backtrace())
    end
    return nothing
end

# Wire response for an MCP OAuth handler result: a token (a non-empty string, or a value with
# `access_token` / `accessToken` and optional `token_type` / `expires_in`), `runtimeRefresh`
# (only when the request allows it), or `cancelled` (anything else).
function _mcp_auth_response_wire(result, runtime_refresh_supported::Bool)
    cancelled = Dict{String, Any}("kind" => "cancelled")
    result === nothing && return cancelled
    if result isa AbstractString
        return isempty(result) ? cancelled : Dict{String, Any}("kind" => "token", "accessToken" => String(result))
    end
    kind = _field(result, :kind)
    kind == "cancelled" && return cancelled
    token = something(_field(result, :access_token), _field(result, :accessToken), Some(nothing))
    if token isa AbstractString && !isempty(token)
        wire = Dict{String, Any}("kind" => "token", "accessToken" => String(token))
        token_type = something(_field(result, :token_type), _field(result, :tokenType), Some(nothing))
        token_type === nothing || (wire["tokenType"] = string(token_type))
        expires_in = something(_field(result, :expires_in), _field(result, :expiresIn), Some(nothing))
        expires_in === nothing || (wire["expiresIn"] = expires_in)
        return wire
    end
    kind == "runtimeRefresh" && runtime_refresh_supported && return Dict{String, Any}("kind" => "runtimeRefresh")
    return cancelled
end

"""Answer an `mcp.oauth_required` event with the session's `on_mcp_auth_request` handler
(`session.mcp.oauth.handlePendingRequest`); a failing handler cancels the request. The handler
gets the event data (`requestId`, `serverName`, `serverUrl`, ...) plus `sessionId`."""
function _handle_mcp_oauth_required(session::CopilotSession, event::SessionEvent)
    handler = session.config.on_mcp_auth_request
    handler === nothing && return nothing
    data = event.data
    request_id = get(data, "requestId", nothing)
    request_id isa AbstractString || return nothing
    request = Dict{String, Any}(data)
    request["sessionId"] = session.session_id
    result = try
        _mcp_auth_response_wire(handler(request), get(data, "runtimeRefreshSupported", false) === true)
    catch e
        @error "MCP OAuth handler error" exception=(e, catch_backtrace())
        Dict{String, Any}("kind" => "cancelled")
    end
    session.connected || return nothing
    try
        send_request(session.rpc, "session.mcp.oauth.handlePendingRequest", Dict{String, Any}(
            "sessionId" => session.session_id, "requestId" => request_id, "result" => result); timeout=30)
    catch e
        session.connected && @error "MCP OAuth result delivery failed" exception=(e, catch_backtrace())
    end
    return nothing
end

# Dispatch the protocol 4 request events of a session (each runs in its own task).
function _dispatch_session_event(session::CopilotSession, event::SessionEvent)
    session.connected || return nothing
    if event.type == EVENT_EXTERNAL_TOOL_REQUESTED
        _handle_external_tool(session, event)
    elseif event.type == "external_tool.completed"
        _handle_external_tool_completed(session, event)
    elseif event.type == "permission.requested"
        _handle_permission_requested(session, event)
    elseif event.type == "elicitation.requested"
        _handle_elicitation_requested(session, event)
    elseif event.type == "command.execute"
        _handle_command_execute(session, event)
    elseif event.type == "mcp.oauth_required"
        _handle_mcp_oauth_required(session, event)
    end
    return nothing
end

# -- Permission capabilities and configuration (raw session RPCs) ------------------

"""
    get_permission_capabilities(session) -> Any

`session.permissions.getCapabilities`: a Dict with `assistedApproval`, `bypassPermissions`, and
(on supporting runtimes) `hostPolicyPreCheck` booleans.
"""
get_permission_capabilities(session::CopilotSession) =
    send_request(session.rpc, "session.permissions.getCapabilities",
        Dict{String, Any}("sessionId" => session.session_id); timeout=30)

"""
    configure_permissions(session, params::AbstractDict) -> Any

Experimental `session.permissions.configure`. `params` holds `PermissionsConfigureParams`
members with their camelCase wire names, every one optional (for example
`"hostPolicyPreCheck" => Dict("enabled" => true, "policyRevision" => 3)`,
`"approveAllToolPermissionRequests"`, `"approveAllReadPermissionRequests"`,
`"assistedApprovalInstructions"`, `"hostPolicyPermissionHandler"`); only the given members are
sent. Returns the result Dict (`success`).
"""
function configure_permissions(session::CopilotSession, params::AbstractDict)
    wire = Dict{String, Any}(String(k) => v for (k, v) in params)
    wire["sessionId"] = session.session_id
    return send_request(session.rpc, "session.permissions.configure", wire; timeout=30)
end
