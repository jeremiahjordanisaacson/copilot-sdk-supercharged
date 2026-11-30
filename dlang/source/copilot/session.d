/// Copilot session management.
///
/// A `CopilotSession` wraps a single conversation with the assistant. It
/// holds registered tools, dispatches events, and exposes `send` /
/// `sendAndWait` for the request-response lifecycle.
///
/// Under SDK protocol 4 the runtime delivers custom tool calls, permission
/// prompts, elicitations, slash commands, and MCP OAuth requests as broadcast
/// session events (`external_tool.requested`, `permission.requested`, ...).
/// The session answers them with session RPCs
/// (`session.tools.handlePendingToolCall`, ...). Handlers run on SDK worker
/// threads, never on the transport's reader thread, because answering waits
/// for an RPC response that the reader thread delivers.
module copilot.session;

import std.json;
import std.typecons : Nullable;
import std.algorithm : filter, map;
import std.array : array, split;
import std.exception : enforce;
import std.string : strip;
import core.sync.mutex : Mutex;
import core.sync.condition : Condition;

import copilot.types;
public import copilot.types : ExitPlanModeHandler;
import copilot.jsonrpc : JsonRpcClient, JsonRpcError, methodNotFoundCode, invalidRequestCode;
import copilot.tools : ToolBinding, ToolHandler, ToolInvocation;

/// Callback signature for session event listeners.
alias EventListener = void delegate(SessionEvent event) @safe;

/// A custom tool call that is running and not yet answered.
private final class PendingToolCall
{
    ToolInvocation invocation;
}

/// Represents a single conversation session with the Copilot assistant.
final class CopilotSession
{
    private
    {
        string _sessionId;
        JsonRpcClient _rpc;
        ToolBinding[string] _toolBindings;
        PendingToolCall[string] _pendingTools;
        Mutex _toolsMutex;
        EventListener[] _listeners;
        Mutex _idleMutex;
        Condition _idleCond;
        bool _idle = true;
        bool _stopped = false;
        ExitPlanModeHandler _exitPlanModeHandler;
        SubagentStartHandler _onSubagentStart;
        SubagentStopHandler _onSubagentStop;
        ShellAuthenticationHandler _onShellAuthentication;
        StoreMemoryHandler _onStoreMemory;
        UserInputHandler _onUserInput;
        PermissionHandler _permissionHandler;
        ElicitationHandler _elicitationHandler;
        McpAuthHandler _mcpAuthHandler;
        CommandHandler[string] _commandHandlers;
        HostPolicyPreCheckHandler _hostPolicyPreCheckHandler;
        void delegate(string sessionId) _onRelease;
    }

    /// Construct a session (called internally by CopilotClient).
    package this(string sessionId, JsonRpcClient rpc) @trusted
    {
        _sessionId = sessionId;
        _rpc = rpc;
        _idleMutex = new Mutex();
        _idleCond = new Condition(_idleMutex);
        _toolsMutex = new Mutex();
    }

    // ------------------------------------------------------------------
    // Properties
    // ------------------------------------------------------------------

    /// The unique session identifier.
    @property string sessionId() const @safe pure nothrow { return _sessionId; }

    /// Whether the session is currently idle (not waiting for a response).
    @property bool isIdle() @trusted
    {
        _idleMutex.lock();
        scope(exit) _idleMutex.unlock();
        return _idle;
    }

    // ------------------------------------------------------------------
    // Event handling
    // ------------------------------------------------------------------

    /// Register a listener that will be called for every session event.
    /// Returns an opaque index that can be used to remove the listener.
    size_t addEventListener(EventListener listener) @safe
    {
        _listeners ~= listener;
        return _listeners.length - 1;
    }

    /// Dispatch an event to all registered listeners.
    package void dispatchEvent(SessionEvent event) @safe
    {
        // Track idle state.
        if (event.type == SessionEventType.sessionIdle)
        {
            () @trusted {
                _idleMutex.lock();
                scope(exit) _idleMutex.unlock();
                _idle = true;
                _idleCond.notifyAll();
            }();
        }

        // Answer broadcast requests (tools, permissions, elicitations,
        // commands, MCP OAuth) on worker threads.
        _handleBroadcastEvent(event);

        foreach (listener; _listeners)
        {
            try { listener(event); } catch (Exception) {}
        }
    }

    // ------------------------------------------------------------------
    // Sending messages
    // ------------------------------------------------------------------

    /// Send a user message without waiting for the full response.
    void send(string message, MessageOptions opts = MessageOptions.init) @trusted
    {
        _idleMutex.lock();
        _idle = false;
        _idleMutex.unlock();

        auto params = JSONValue(string[string].init);
        params["sessionId"] = _sessionId;
        params["prompt"] = message;

        if (opts.attachments.length > 0)
            params["attachments"] = JSONValue(opts.attachments);
        // The legacy string `responseFormat` is no longer sent: protocol 4
        // only accepts the structured `responseFormat` built from `responseSchema`.
        if (!opts.agentMode.isNull)
            params["agentMode"] = opts.agentMode.get;
        if (!opts.displayPrompt.isNull)
            params["displayPrompt"] = opts.displayPrompt.get;
        if (opts.requestHeaders.length > 0)
        {
            auto hdrObj = JSONValue(string[string].init);
            foreach (key, val; opts.requestHeaders)
                hdrObj[key] = val;
            params["requestHeaders"] = hdrObj;
        }
        if (!opts.source.isNull)
            params["source"] = opts.source.get;
        if (!opts.clientTurnId.isNull)
            params["clientTurnId"] = opts.clientTurnId.get;
        if (opts.responseSchema.type != JSONType.null_)
        {
            // Structured output: the protocol 4 `responseFormat` object.
            auto jsonSchema = JSONValue(string[string].init);
            jsonSchema["name"] = "response";
            jsonSchema["strict"] = true;
            jsonSchema["schema"] = opts.responseSchema;
            auto structured = JSONValue(string[string].init);
            structured["type"] = "json_schema";
            structured["jsonSchema"] = jsonSchema;
            params["responseFormat"] = structured;
        }

        try
        {
            _rpc.request("session.send", params);
        }
        catch (Exception e)
        {
            _idleMutex.lock();
            _idle = true;
            _idleCond.notifyAll();
            _idleMutex.unlock();
            throw e;
        }
    }

    /// Send a user message and block until the session becomes idle.
    /// Returns all events collected during the exchange.
    SessionEvent[] sendAndWait(string message, MessageOptions opts = MessageOptions.init) @trusted
    {
        SessionEvent[] collected;

        auto idx = addEventListener((SessionEvent ev) @safe {
            collected ~= ev;
        });

        send(message, opts);

        // Block until idle.
        _idleMutex.lock();
        scope(exit) _idleMutex.unlock();
        while (!_idle && !_stopped)
            _idleCond.wait();

        return collected;
    }

    /// Abort the current in-flight request (`session.abort`). A refusal from
    /// the runtime surfaces as a `JsonRpcError`.
    void abort() @safe
    {
        auto params = JSONValue(string[string].init);
        params["sessionId"] = _sessionId;
        _rpc.request("session.abort", params);
    }

    /// Send a message requesting structured output that matches `schema`,
    /// block until the session is idle, and return the final assistant
    /// content parsed as JSON. Throws if no structured content was produced.
    JSONValue sendAndWaitStructured(string message, JSONValue schema,
        MessageOptions opts = MessageOptions.init) @trusted
    {
        opts.responseSchema = schema;
        auto events = sendAndWait(message, opts);

        string content;
        foreach (ref ev; events)
        {
            if (ev.type != SessionEventType.assistantMessage) continue;
            auto c = assistantContent(ev);
            if (c.length > 0) content = c;
        }
        enforce(content.strip.length > 0,
            "The requested run completed without a structured assistant response.");
        return parseJSON(content);
    }

    /// Release this session via `session.detach`, falling back to
    /// `session.destroy` on runtimes without detach support. Session state
    /// on disk is preserved, so the session can be resumed later.
    void disconnect() @trusted
    {
        auto params = JSONValue(string[string].init);
        params["sessionId"] = _sessionId;
        try
        {
            _rpc.request("session.detach", params);
        }
        catch (JsonRpcError e)
        {
            if (e.code != methodNotFoundCode) throw e;
            _rpc.request("session.destroy", params);
        }
        if (_onRelease !is null)
            _onRelease(_sessionId);
        markStopped();
    }

    /// Change the Auto routing preference (experimental) without changing the
    /// model (`session.model.switchAutoTier`). A null tier returns to the
    /// provider's default routing. Returns the runtime's acknowledgement.
    JSONValue setAutoTier(Nullable!string autoTier) @safe
    {
        auto params = JSONValue(string[string].init);
        params["sessionId"] = _sessionId;
        params["autoTier"] = autoTier.isNull ? JSONValue(null) : JSONValue(autoTier.get);
        return _rpc.request("session.model.switchAutoTier", params);
    }

    /// ditto
    JSONValue setAutoTier(string autoTier) @safe
    {
        return setAutoTier(autoTier is null ? Nullable!string.init : Nullable!string(autoTier));
    }

    /// Get the managed settings in effect for this session
    /// (`session.managedSettings.get`).
    JSONValue getManagedSettings() @safe
    {
        auto params = JSONValue(string[string].init);
        params["sessionId"] = _sessionId;
        return _rpc.request("session.managedSettings.get", params);
    }

    /// Re-run the managed-settings policy helper for this session
    /// (`session.managedSettings.recheckPolicyHelper`).
    JSONValue recheckPolicyHelper() @safe
    {
        auto params = JSONValue(string[string].init);
        params["sessionId"] = _sessionId;
        return _rpc.request("session.managedSettings.recheckPolicyHelper", params);
    }

    /// Detach from the session (`session.detach`) without deleting it; the
    /// same as `disconnect`. The session can be resumed later.
    void detach() @trusted
    {
        disconnect();
    }

    /// Set the session permission mode (`session.permissions.setMode`). When
    /// the runtime refuses the mode, `reason` explains why (for example
    /// `permissionModeRefusalManagedPolicy`).
    PermissionModeResult setPermissionMode(string mode) @safe
    {
        auto params = JSONValue(string[string].init);
        params["sessionId"] = _sessionId;
        params["mode"] = mode;
        return PermissionModeResult.fromJson(_rpc.request("session.permissions.setMode", params));
    }

    /// Read the session's permission capabilities
    /// (`session.permissions.getCapabilities`, experimental).
    PermissionsCapabilities getPermissionCapabilities() @safe
    {
        return PermissionsCapabilities.fromJson(
            _rpc.request("session.permissions.getCapabilities", _sessionParams()));
    }

    /// Patch the session's permission policy (`session.permissions.configure`,
    /// experimental). Only the fields that are set are sent. Returns the
    /// runtime's `success`.
    bool configurePermissions(PermissionsConfigureParams params) @safe
    {
        return configurePermissions(params.toJson());
    }

    /// ditto: a raw `PermissionsConfigureParams` object (for fields without a
    /// typed member). `sessionId` is added.
    bool configurePermissions(JSONValue params) @trusted
    {
        auto body_ = JSONValue(string[string].init);
        if (params.type == JSONType.object)
            foreach (string key, value; params.object)
                body_[key] = value;
        body_["sessionId"] = _sessionId;
        auto result = _rpc.request("session.permissions.configure", body_);
        if (result.type != JSONType.object) return false;
        auto p = "success" in result;
        return p !is null && (*p).type == JSONType.true_;
    }

    /// Report progress for a pending custom tool call
    /// (`session.tools.reportProgress`, experimental). `requestId` is the
    /// `external_tool.requested` request id. Unlike
    /// `ToolInvocation.reportProgress`, errors are raised, including the
    /// method-not-found error of runtimes without progress support.
    void reportToolProgress(string requestId, string message) @safe
    {
        auto params = _sessionParams();
        params["requestId"] = requestId;
        params["message"] = message;
        _rpc.request("session.tools.reportProgress", params);
    }

    // ------------------------------------------------------------------
    // Tool registration
    // ------------------------------------------------------------------

    /// Register a tool binding so the session can auto-handle calls.
    void registerTool(ToolBinding binding) @safe
    {
        () @trusted {
            _toolsMutex.lock();
            scope(exit) _toolsMutex.unlock();
            _toolBindings[binding.tool.name] = binding;
        }();
    }

    /// Register a handler for exit-plan-mode requests (`exitPlanMode.request`).
    /// The runtime only sends them when the session was created or resumed
    /// with `onExitPlanModeRequest`; this replaces that handler.
    void registerExitPlanModeHandler(ExitPlanModeHandler handler) @safe
    {
        _exitPlanModeHandler = handler;
    }

    /// Register multiple tool bindings.
    void registerTools(ToolBinding[] bindings) @safe
    {
        foreach (ref b; bindings)
            registerTool(b);
    }

    // ------------------------------------------------------------------
    // Internal
    // ------------------------------------------------------------------

    /// `{ "sessionId": ... }`, the base of every session RPC.
    private JSONValue _sessionParams() const @safe
    {
        auto params = JSONValue(string[string].init);
        params["sessionId"] = _sessionId;
        return params;
    }

    /// Whether the session was stopped (disconnected or client stopped).
    private bool _isStopped() @trusted
    {
        _idleMutex.lock();
        scope(exit) _idleMutex.unlock();
        return _stopped;
    }

    /// Answer the protocol 4 broadcast request events.
    private void _handleBroadcastEvent(SessionEvent event) @trusted
    {
        if (_isStopped()) return;
        if (event.payload.type != JSONType.object) return;
        auto pType = "type" in event.payload;
        if (pType is null || (*pType).type != JSONType.string) return;
        auto data = event.data();
        if (data.type != JSONType.object) return;

        switch ((*pType).str)
        {
            case SessionEventType.externalToolRequested:
                _onExternalToolRequested(data);
                break;
            case SessionEventType.externalToolCompleted:
                _onExternalToolCompleted(data);
                break;
            case SessionEventType.permissionRequested:
                _onPermissionRequested(data);
                break;
            case SessionEventType.elicitationRequested:
                _onElicitationRequested(data);
                break;
            case SessionEventType.commandExecute:
                _onCommandExecute(data);
                break;
            case SessionEventType.mcpOauthRequired:
                _onMcpOauthRequired(data);
                break;
            default:
                break;
        }
    }

    /// `external_tool.requested`: run the registered handler and answer with
    /// `session.tools.handlePendingToolCall`. Requests for tools this session
    /// does not own, declaration-only tools (`hasHandler: false`), and
    /// duplicates of a running request are ignored.
    private void _onExternalToolRequested(JSONValue data) @trusted
    {
        auto pHasHandler = "hasHandler" in data;
        if (pHasHandler !is null && (*pHasHandler).type == JSONType.false_) return;
        auto requestId = eventString(data, "requestId");
        auto toolName = eventString(data, "toolName");
        if (requestId.length == 0 || toolName.length == 0) return;

        ToolBinding binding;
        auto pending = new PendingToolCall();
        {
            _toolsMutex.lock();
            scope(exit) _toolsMutex.unlock();
            auto pBinding = toolName in _toolBindings;
            if (pBinding is null || !(*pBinding).hasHandler) return;
            if ((requestId in _pendingTools) !is null) return;
            binding = *pBinding;
            pending.invocation = new ToolInvocation(_sessionId, eventString(data, "toolCallId"),
                toolName, requestId, eventMember(data, "arguments"),
                (string message) { _reportToolProgress(requestId, message); });
            pending.invocation.workingDirectory = eventOptString(data, "workingDirectory");
            pending.invocation.traceparent = eventOptString(data, "traceparent");
            pending.invocation.tracestate = eventOptString(data, "tracestate");
            _pendingTools[requestId] = pending;
        }
        runAsync({ _executeTool(binding, pending); });
    }

    /// Run a tool handler on a worker thread and answer the call.
    private void _executeTool(ToolBinding binding, PendingToolCall pending) @trusted
    {
        auto invocation = pending.invocation;
        ToolResult result;
        string error;
        bool failed = false;
        try
        {
            if (binding.invocationHandler !is null)
                result = binding.invocationHandler(invocation);
            else
                result = binding.handler(invocation.toolCallId, invocation.arguments);
        }
        catch (Exception e)
        {
            failed = true;
            // An empty error would read as no error.
            error = e.msg.length > 0 ? e.msg : typeid(e).name;
        }
        finally
        {
            // A handler can retain its invocation; stop progress reports now.
            invocation.deactivate();
        }

        // Claim the request before answering: `external_tool.completed` for
        // it can arrive before the answer's RPC response.
        if (!_claimTool(invocation.requestId, pending)) return;

        auto params = _sessionParams();
        params["requestId"] = invocation.requestId;
        if (failed)
            params["error"] = error;
        else
            params["result"] = result.toWire();
        try
        {
            // `{ "success": false }` means another connection answered or the
            // request is gone; it is not an error.
            _rpc.request("session.tools.handlePendingToolCall", params);
        }
        catch (Exception e)
        {
            if (failed || _isStopped()) return;
            // The result never reached the runtime, which is still waiting on
            // the call; answer it with the delivery failure once.
            auto retry = _sessionParams();
            retry["requestId"] = invocation.requestId;
            retry["error"] = e.msg.length > 0 ? e.msg : "Tool result delivery failed";
            try { _rpc.request("session.tools.handlePendingToolCall", retry); }
            catch (Exception) {}
        }
    }

    /// Take ownership of answering a pending tool call. False when the call
    /// was completed elsewhere or the session stopped.
    private bool _claimTool(string requestId, PendingToolCall pending) @trusted
    {
        if (_isStopped()) return false;
        _toolsMutex.lock();
        scope(exit) _toolsMutex.unlock();
        auto p = requestId in _pendingTools;
        if (p is null || *p !is pending) return false;
        _pendingTools.remove(requestId);
        return true;
    }

    /// `external_tool.completed` for a running, unclaimed call: stop tracking
    /// it so its result is never sent.
    private void _onExternalToolCompleted(JSONValue data) @trusted
    {
        auto requestId = eventString(data, "requestId");
        if (requestId.length == 0) return;
        PendingToolCall pending;
        {
            _toolsMutex.lock();
            scope(exit) _toolsMutex.unlock();
            auto p = requestId in _pendingTools;
            if (p is null) return;
            pending = *p;
            _pendingTools.remove(requestId);
        }
        pending.invocation.deactivate();
    }

    /// Send `session.tools.reportProgress` for a running call. Errors reach
    /// `ToolInvocation.reportProgress`, which ignores them.
    private void _reportToolProgress(string requestId, string message) @trusted
    {
        if (_isStopped()) return;
        reportToolProgress(requestId, message);
    }

    /// `permission.requested`: ask the permission handler and answer with
    /// `session.permissions.handlePendingPermissionRequest`. Requests already
    /// resolved by a hook, and every request when no handler is registered,
    /// are left to other clients.
    private void _onPermissionRequested(JSONValue data) @trusted
    {
        auto pResolved = "resolvedByHook" in data;
        if (pResolved !is null && (*pResolved).type == JSONType.true_) return;
        auto handler = _permissionHandler;
        if (handler is null) return;
        auto invocation = PermissionInvocation.fromEventData(data, _sessionId);
        if (invocation.requestId.length == 0) return;
        auto request = PermissionRequest.fromJson(eventMember(data, "permissionRequest"));
        runAsync({ _executePermission(handler, request, invocation); });
    }

    /// Run a permission handler on a worker thread and answer the request.
    private void _executePermission(PermissionHandler handler, PermissionRequest request,
        PermissionInvocation invocation) @trusted
    {
        try
        {
            auto result = handler(request, invocation);
            if (result.wireKind() == PermissionResultKind.noResult) return;
            if (_isStopped()) return;
            auto params = _sessionParams();
            params["requestId"] = invocation.requestId;
            params["result"] = result.toWire();
            if (result.decisionContext.type == JSONType.object)
                params["decisionContext"] = result.decisionContext;
            // `{ "success": false }` (another client answered first) is not an error.
            _rpc.request("session.permissions.handlePendingPermissionRequest", params);
            return;
        }
        catch (Exception)
        {
        }
        if (_isStopped()) return;
        auto fallback = _sessionParams();
        fallback["requestId"] = invocation.requestId;
        auto unavailable = JSONValue(string[string].init);
        unavailable["kind"] = PermissionResultKind.userNotAvailable;
        fallback["result"] = unavailable;
        try { _rpc.request("session.permissions.handlePendingPermissionRequest", fallback); }
        catch (Exception) {}
    }

    /// `elicitation.requested`: ask the elicitation handler and answer with
    /// `session.ui.handlePendingElicitation` ("cancel" when it throws).
    private void _onElicitationRequested(JSONValue data) @trusted
    {
        auto handler = _elicitationHandler;
        if (handler is null) return;
        auto request = ElicitationRequest.fromJson(data, _sessionId);
        if (request.requestId.length == 0) return;
        runAsync({
            JSONValue result;
            try
            {
                result = handler(request).toJson();
            }
            catch (Exception)
            {
                result = JSONValue(string[string].init);
                result["action"] = "cancel";
            }
            if (_isStopped()) return;
            auto params = _sessionParams();
            params["requestId"] = request.requestId;
            params["result"] = result;
            try { _rpc.request("session.ui.handlePendingElicitation", params); }
            catch (Exception) {}
        });
    }

    /// `command.execute`: run the registered command handler and answer with
    /// `session.commands.handlePendingCommand` (with `error` on failure or
    /// for an unknown command).
    private void _onCommandExecute(JSONValue data) @trusted
    {
        auto requestId = eventString(data, "requestId");
        if (requestId.length == 0) return;
        CommandContext context;
        context.sessionId = _sessionId;
        context.command = eventString(data, "command");
        context.commandName = eventString(data, "commandName");
        context.args = eventString(data, "args");
        CommandHandler handler;
        {
            _toolsMutex.lock();
            scope(exit) _toolsMutex.unlock();
            auto p = context.commandName in _commandHandlers;
            if (p !is null) handler = *p;
        }
        runAsync({
            auto params = _sessionParams();
            params["requestId"] = requestId;
            if (handler is null)
            {
                params["error"] = "Unknown command: " ~ context.commandName;
            }
            else
            {
                try
                {
                    handler(context);
                }
                catch (Exception e)
                {
                    params["error"] = e.msg.length > 0 ? e.msg : typeid(e).name;
                }
                if (_isStopped()) return;
            }
            try { _rpc.request("session.commands.handlePendingCommand", params); }
            catch (Exception) {}
        });
    }

    /// `mcp.oauth_required`: ask the MCP auth handler for a token and answer
    /// with `session.mcp.oauth.handlePendingRequest` ("cancelled" when it
    /// returns no token or throws).
    private void _onMcpOauthRequired(JSONValue data) @trusted
    {
        auto handler = _mcpAuthHandler;
        if (handler is null) return;
        auto requestId = eventString(data, "requestId");
        if (requestId.length == 0) return;
        ProviderTokenArgs args;
        args.sessionId = _sessionId;
        args.serverUrl = eventString(data, "serverUrl");
        auto challenge = eventMember(data, "wwwAuthenticateParams");
        if (challenge.type == JSONType.object)
            foreach (scope_; eventString(challenge, "scope").split(" "))
                if (scope_.length > 0) args.scopes ~= scope_;
        runAsync({
            auto result = JSONValue(string[string].init);
            try
            {
                auto token = handler(args);
                if (token.length > 0)
                {
                    result["kind"] = "token";
                    result["accessToken"] = token;
                }
                else
                {
                    result["kind"] = "cancelled";
                }
            }
            catch (Exception)
            {
                result = JSONValue(string[string].init);
                result["kind"] = "cancelled";
            }
            if (_isStopped()) return;
            auto params = _sessionParams();
            params["requestId"] = requestId;
            params["result"] = result;
            try { _rpc.request("session.mcp.oauth.handlePendingRequest", params); }
            catch (Exception) {}
        });
    }

    /// Mark the session as stopped so waiters unblock, pending tool calls are
    /// never answered, and progress reports and host policy checks end.
    package void markStopped() @trusted
    {
        {
            _idleMutex.lock();
            scope(exit) _idleMutex.unlock();
            _stopped = true;
            _idle = true;
            _idleCond.notifyAll();
        }
        PendingToolCall[] pending;
        {
            _toolsMutex.lock();
            scope(exit) _toolsMutex.unlock();
            foreach (p; _pendingTools) pending ~= p;
            _pendingTools = null;
            _hostPolicyPreCheckHandler = null;
        }
        foreach (p; pending)
            p.invocation.deactivate();
    }

    /// Install the sub-agent lifecycle hooks (called by CopilotClient).
    package void configureHooks(SubagentStartHandler onStart, SubagentStopHandler onStop) @safe
    {
        _onSubagentStart = onStart;
        _onSubagentStop = onStop;
    }

    /// Install the shell-authentication, memory-store, and user-input callbacks
    /// (called by CopilotClient).
    package void configureCallbacks(ShellAuthenticationHandler onShellAuthentication,
        StoreMemoryHandler onStoreMemory, UserInputHandler onUserInput = null) @safe
    {
        _onShellAuthentication = onShellAuthentication;
        _onStoreMemory = onStoreMemory;
        _onUserInput = onUserInput;
    }

    /// Install the protocol 4 event-path handlers (called by CopilotClient
    /// before the session becomes routable).
    package void configureEventHandlers(PermissionHandler onPermission,
        ElicitationHandler onElicitation, CommandDefinition[] commands,
        McpAuthHandler onMcpAuth, ExitPlanModeHandler onExitPlanMode,
        HostPolicyPreCheckHandler onHostPolicyPreCheck) @trusted
    {
        _permissionHandler = onPermission;
        _elicitationHandler = onElicitation;
        _mcpAuthHandler = onMcpAuth;
        if (onExitPlanMode !is null)
            _exitPlanModeHandler = onExitPlanMode;
        _toolsMutex.lock();
        scope(exit) _toolsMutex.unlock();
        _commandHandlers = null;
        foreach (ref c; commands)
            if (c.handler !is null)
                _commandHandlers[c.name] = c.handler;
        _hostPolicyPreCheckHandler = onHostPolicyPreCheck;
    }

    /// Answer a `shellAuthentication.request`; cancels when no handler is set
    /// or the handler throws.
    package JSONValue handleShellAuthentication(JSONValue params) @trusted
    {
        if (_onShellAuthentication is null)
            return ShellAuthenticationResponse.cancel().toJson();
        try
        {
            return _onShellAuthentication(ShellAuthenticationRequest.fromJson(params)).toJson();
        }
        catch (Exception)
        {
            return ShellAuthenticationResponse.cancel().toJson();
        }
    }

    /// Deliver a `memoryStore.store` request to the memory-store callback.
    package void handleMemoryStore(JSONValue params) @trusted
    {
        enforce(_onStoreMemory !is null, "Memory store owner is unavailable");
        _onStoreMemory(StoredMemory.fromJson(params));
    }

    /// Answer a `userInput.request` (the ask_user tool) with the user-input
    /// callback. The request carries `imageAttachmentConstraints` when the
    /// runtime accepts image answers; `attachments` are sent only when set.
    package JSONValue handleUserInput(JSONValue params) @trusted
    {
        enforce(_onUserInput !is null, "User input requested but no handler registered");
        return _onUserInput(UserInputRequest.fromJson(params)).toJson();
    }

    /// Answer an `exitPlanMode.request`; approves when no handler is registered.
    package JSONValue handleExitPlanMode(JSONValue params) @trusted
    {
        auto handler = _exitPlanModeHandler;
        if (handler is null)
        {
            ExitPlanModeResponse approved;
            approved.approved = true;
            return approved.toJson();
        }
        return handler(ExitPlanModeRequest.fromJson(params)).toJson();
    }

    /// Whether a host policy pre-check handler is registered.
    package bool hasHostPolicyPreCheck() @trusted
    {
        _toolsMutex.lock();
        scope(exit) _toolsMutex.unlock();
        return _hostPolicyPreCheckHandler !is null;
    }

    /// Answer a `hostPolicy.preCheck` request with the registered handler.
    package JSONValue handleHostPolicyPreCheck(JSONValue params) @trusted
    {
        HostPolicyPreCheckHandler handler;
        {
            _toolsMutex.lock();
            scope(exit) _toolsMutex.unlock();
            handler = _hostPolicyPreCheckHandler;
        }
        if (handler is null)
            throw new JsonRpcError("Host policy pre-check owner is unavailable", invalidRequestCode);
        return handler(HostPolicyPreCheckRequest.fromJson(params)).toJson();
    }

    /// Install the callback run when the session is released (called by CopilotClient).
    package void setReleaseHandler(void delegate(string sessionId) handler) @safe
    {
        _onRelease = handler;
    }

    /// Dispatch a `hooks.invoke` callback. Returns the hook output, or JSON
    /// null when no handler is registered for the hook type or it throws.
    package JSONValue handleHooksInvoke(string hookType, JSONValue input) @trusted
    {
        try
        {
            if (hookType == HookType.subagentStart && _onSubagentStart !is null)
                return _onSubagentStart(SubagentStartHookInput.fromJson(input)).toJson();
            if (hookType == HookType.subagentStop && _onSubagentStop !is null)
                return _onSubagentStop(SubagentStopHookInput.fromJson(input)).toJson();
        }
        catch (Exception) {}
        return JSONValue(null);
    }
}


/// Run `work` on a new daemon thread. Event-path handlers must not run on the
/// transport's reader thread: they wait for RPC responses that it delivers.
private void runAsync(void delegate() work) @trusted
{
    import core.thread : Thread;
    auto thread = new Thread({
        try { work(); }
        catch (Exception) {}
    });
    thread.isDaemon = true;
    thread.start();
}

/// A string member of an event's data object (null when absent).
private string eventString(JSONValue data, string key) @trusted
{
    if (data.type != JSONType.object) return null;
    auto p = key in data;
    return (p !is null && (*p).type == JSONType.string) ? (*p).str : null;
}

/// An optional string member of an event's data object.
private Nullable!string eventOptString(JSONValue data, string key) @trusted
{
    auto value = eventString(data, key);
    return value is null ? Nullable!string.init : Nullable!string(value);
}

/// A member of an event's data object (JSON null when absent).
private JSONValue eventMember(JSONValue data, string key) @trusted
{
    if (data.type != JSONType.object) return JSONValue(null);
    auto p = key in data;
    return p is null ? JSONValue(null) : *p;
}

/// Extract the content of an `assistant.message` event, whether it is carried
/// at the top level of the payload or under `data`.
private string assistantContent(const ref SessionEvent ev) @safe
{
    auto direct = ev.stringField("content");
    if (!direct.isNull) return direct.get;
    if (ev.payload.type != JSONType.object) return null;
    auto pData = "data" in ev.payload;
    if (pData is null || (*pData).type != JSONType.object) return null;
    auto pContent = "content" in *pData;
    return (pContent !is null && (*pContent).type == JSONType.string) ? (*pContent).str : null;
}
