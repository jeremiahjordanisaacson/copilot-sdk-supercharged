// Copyright (c) Microsoft Corporation. All rights reserved.
// V SDK - Tool definition helpers

module copilot

import sync
import x.json2

// ToolHandler runs a tool with its decoded arguments and returns the result text.
// String arguments arrive verbatim; other JSON values arrive as raw JSON text.
pub type ToolHandler = fn (args map[string]string) !string

// ToolInvocationHandler runs a tool with the full invocation (arguments,
// ids, and `report_progress`). An error answers the call with that error.
pub type ToolInvocationHandler = fn (inv &ToolInvocation) !string

// ToolProgressState is shared by every copy of a ToolInvocation so progress
// stops for all of them once the call ends.
@[heap]
struct ToolProgressState {
mut:
	mu     &sync.Mutex = sync.new_mutex()
	active bool        = true
}

// ToolInvocation is one custom tool call (`external_tool.requested`), passed to
// a ToolInvocationHandler. Handlers run on SDK worker threads, so calls can run
// concurrently.
@[heap]
pub struct ToolInvocation {
pub:
	session_id        string
	tool_call_id      string
	tool_name         string
	request_id        string // the runtime's pending external tool request id
	arguments         string // raw JSON arguments (usually an object)
	working_directory string // active session working directory ('' when unknown)
	traceparent       string
	tracestate        string
mut:
	transport &RpcTransport      = unsafe { nil }
	state     &ToolProgressState = unsafe { nil }
}

// report_progress reports progress for this call (experimental). The runtime
// emits each message verbatim as the `progressMessage` of a
// `tool.execution_progress` event. Best-effort: failures (including runtimes
// without `session.tools.reportProgress`) are ignored, and calls made after the
// handler returned or the session disconnected do nothing.
pub fn (inv &ToolInvocation) report_progress(message string) {
	if !inv.is_active() || isnil(inv.transport) {
		return
	}
	mut parts := map[string]string{}
	parts['sessionId'] = json_str(inv.session_id)
	parts['requestId'] = json_str(inv.request_id)
	parts['message'] = json_str(message)
	mut transport := inv.transport
	transport.send_request('session.tools.reportProgress', build_params(parts)) or {}
}

// is_active reports whether progress reports are still delivered.
pub fn (inv &ToolInvocation) is_active() bool {
	if isnil(inv.state) {
		return false
	}
	mut state := inv.state
	state.mu.lock()
	defer {
		state.mu.unlock()
	}
	return state.active
}

// deactivate stops progress reports (the handler finished or the call ended).
fn (inv &ToolInvocation) deactivate() {
	if isnil(inv.state) {
		return
	}
	mut state := inv.state
	state.mu.lock()
	state.active = false
	state.mu.unlock()
}

// Tool describes a function the model can invoke. Set `handler` (decoded
// arguments) or `invocation_handler` (the full ToolInvocation); when both are
// set, `invocation_handler` runs.
pub struct Tool {
pub mut:
	name               string                  @[json: 'name']
	description        string                  @[json: 'description']
	parameters         map[string]ToolParam    @[json: 'parameters']
	handler            ToolHandler = unsafe { nil }
	idempotent         bool                    @[json: 'idempotent'] // safe to retry with the same arguments
	invocation_handler ToolInvocationHandler = unsafe { nil }
}

// ToolParam describes a single parameter for a tool.
pub struct ToolParam {
pub:
	param_type  string @[json: 'type']        // "string", "number", "boolean"
	description string @[json: 'description']
	required    bool   @[json: 'required']
}

// define_tool creates a Tool with the given metadata and handler.
pub fn define_tool(name string, description string, params map[string]ToolParam, handler ToolHandler) Tool {
	return Tool{
		name: name
		description: description
		parameters: params
		handler: handler
	}
}

// define_tool_with_invocation creates a Tool whose handler receives the full
// ToolInvocation, for example to call `inv.report_progress`.
pub fn define_tool_with_invocation(name string, description string, params map[string]ToolParam, handler ToolInvocationHandler) Tool {
	return Tool{
		name:               name
		description:        description
		parameters:         params
		invocation_handler: handler
	}
}

// has_handler reports whether the tool can answer calls.
pub fn (t &Tool) has_handler() bool {
	return !isnil(t.handler) || !isnil(t.invocation_handler)
}

// tool_to_json_schema converts tool parameters to a JSON-schema-style map
// suitable for the wire protocol.
pub fn tool_to_json_schema(t &Tool) map[string]json2.Any {
	mut properties := map[string]json2.Any{}
	mut required_list := []json2.Any{}

	for key, param in t.parameters {
		mut prop := map[string]json2.Any{}
		prop['type'] = json2.Any(param.param_type)
		prop['description'] = json2.Any(param.description)
		properties[key] = json2.Any(prop)
		if param.required {
			required_list << json2.Any(key)
		}
	}

	mut schema := map[string]json2.Any{}
	schema['type'] = json2.Any('object')
	schema['properties'] = json2.Any(properties)
	if required_list.len > 0 {
		schema['required'] = json2.Any(required_list)
	}
	return schema
}

// tool_definition_json renders the wire tool definition (`tools.definitions[]`),
// with `hasHandler` telling the runtime whether this client answers calls.
pub fn tool_definition_json(t &Tool) string {
	mut parts := map[string]string{}
	parts['name'] = json_str(t.name)
	parts['description'] = json_str(t.description)
	parts['parameters'] = json2.Any(tool_to_json_schema(t)).json_str()
	if t.idempotent {
		parts['idempotent'] = 'true'
	}
	parts['hasHandler'] = bool_json(t.has_handler())
	return build_params(parts)
}

// execute_tool runs the handler for a tool and returns the result.
pub fn execute_tool(t &Tool, args map[string]string) !string {
	if isnil(t.handler) {
		return error('tool "${t.name}" has no handler')
	}
	return t.handler(args)!
}

// tool_arguments_map converts raw JSON arguments to the ToolHandler map:
// strings verbatim, other values as raw JSON text.
fn tool_arguments_map(raw string) map[string]string {
	mut args := map[string]string{}
	for key, value in decode_object(raw) {
		args[key] = if value is string { value } else { value.json_str() }
	}
	return args
}
