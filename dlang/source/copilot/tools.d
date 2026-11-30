/// Helper utilities for defining tools with D idioms.
///
/// Provides a `defineTool` factory that builds a `Tool` struct from a
/// name, description, JSON Schema string, and a handler delegate.
module copilot.tools;

import std.json;
import std.typecons : Nullable;
import core.sync.mutex : Mutex;
import copilot.types : Tool, ToolResult;

/// Signature for a tool handler: receives the call ID and parsed arguments,
/// returns a ToolResult.
alias ToolHandler = ToolResult delegate(string callId, JSONValue arguments) @safe;

/// Signature for a tool handler that receives the full invocation, including
/// `ToolInvocation.reportProgress`. A thrown exception answers the call with
/// an error.
alias ToolInvocationHandler = ToolResult delegate(ToolInvocation invocation);

/// One custom tool call (`external_tool.requested`), passed to a
/// `ToolInvocationHandler`. Handlers run on an SDK worker thread, so calls to
/// different tools (or the same tool) can run concurrently.
final class ToolInvocation
{
    /// Session that requested the call.
    immutable string sessionId;

    /// Tool call id assigned by the model.
    immutable string toolCallId;

    /// Name of the tool being called.
    immutable string toolName;

    /// The runtime's pending external tool request id.
    immutable string requestId;

    /// The call arguments (usually a JSON object).
    JSONValue arguments;

    /// Active session working directory, when known.
    Nullable!string workingDirectory;

    /// W3C trace context of the execute_tool span, when sent.
    Nullable!string traceparent;

    /// ditto
    Nullable!string tracestate;

    private void delegate(string message) _reporter;
    private bool _active = true;
    private Mutex _mutex;

    package this(string sessionId, string toolCallId, string toolName, string requestId,
        JSONValue arguments, void delegate(string message) reporter) @trusted
    {
        this.sessionId = sessionId;
        this.toolCallId = toolCallId;
        this.toolName = toolName;
        this.requestId = requestId;
        this.arguments = arguments;
        _reporter = reporter;
        _mutex = new Mutex();
    }

    /// Report progress for this call (experimental). The runtime emits each
    /// message verbatim as the `progressMessage` of a `tool.execution_progress`
    /// event. Best-effort: failures (including runtimes without
    /// `session.tools.reportProgress`) are ignored, and calls made after the
    /// handler returned or the session disconnected do nothing.
    void reportProgress(string message) @trusted
    {
        void delegate(string message) reporter;
        {
            _mutex.lock();
            scope (exit) _mutex.unlock();
            if (!_active) return;
            reporter = _reporter;
        }
        if (reporter is null) return;
        try
        {
            reporter(message);
        }
        catch (Exception)
        {
            // Progress is best-effort and must never fail the tool call.
        }
    }

    /// Whether progress reports are still delivered.
    @property bool isActive() @trusted
    {
        _mutex.lock();
        scope (exit) _mutex.unlock();
        return _active;
    }

    /// Stop delivering progress (the handler finished or the call ended).
    package void deactivate() @trusted
    {
        _mutex.lock();
        scope (exit) _mutex.unlock();
        _active = false;
        _reporter = null;
    }
}

/// A tool paired with its runtime handler. Set `handler` (call id and
/// arguments) or `invocationHandler` (the full `ToolInvocation`); when both
/// are set, `invocationHandler` runs.
struct ToolBinding
{
    Tool tool;
    ToolHandler handler;
    ToolInvocationHandler invocationHandler;

    /// Whether the binding can answer calls.
    @property bool hasHandler() const @safe pure nothrow
    {
        return handler !is null || invocationHandler !is null;
    }
}

/// Convenience factory for building a ToolBinding in one call.
///
/// Params:
///   name        = Machine-readable tool name.
///   description = Human-readable description for the model.
///   schemaJson  = JSON Schema string for the parameters object.
///   handler     = Delegate invoked when the assistant calls this tool.
///
/// Returns:
///   A ToolBinding ready to be registered on a session.
ToolBinding defineTool(
    string name,
    string description,
    string schemaJson,
    ToolHandler handler,
) @safe
{
    return ToolBinding(
        Tool(
            name,
            description,
            parseJSON(schemaJson),
        ),
        handler,
    );
}

/// Overload that accepts a pre-built JSONValue schema.
ToolBinding defineTool(
    string name,
    string description,
    JSONValue schema,
    ToolHandler handler,
) @safe pure nothrow
{
    return ToolBinding(
        Tool(name, description, schema),
        handler,
    );
}

/// Overload for a handler that receives the full `ToolInvocation` (for
/// example to call `invocation.reportProgress`).
ToolBinding defineTool(
    string name,
    string description,
    string schemaJson,
    ToolInvocationHandler handler,
) @safe
{
    ToolBinding binding;
    binding.tool = Tool(name, description, parseJSON(schemaJson));
    binding.invocationHandler = handler;
    return binding;
}

/// ditto
ToolBinding defineTool(
    string name,
    string description,
    JSONValue schema,
    ToolInvocationHandler handler,
) @safe pure nothrow
{
    ToolBinding binding;
    binding.tool = Tool(name, description, schema);
    binding.invocationHandler = handler;
    return binding;
}

/// Build a simple string-result ToolResult for a successful invocation.
ToolResult successResult(string callId, string value) @safe pure nothrow
{
    return ToolResult(callId, value, false);
}

/// Build an error ToolResult.
ToolResult errorResult(string callId, string message) @safe pure nothrow
{
    return ToolResult(callId, message, true);
}
