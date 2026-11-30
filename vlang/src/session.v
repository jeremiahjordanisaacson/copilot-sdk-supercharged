// Copyright (c) Microsoft Corporation. All rights reserved.
// V SDK - Session management
//
// Under SDK protocol 4 the runtime delivers custom tool calls, permission
// prompts, elicitations, slash commands and MCP OAuth requests as broadcast
// session events (`external_tool.requested`, `permission.requested`, ...) that
// the session answers with session RPCs. Handlers run on spawned worker
// threads, never on the transport's reader thread, because answering waits for
// an RPC response that the reader thread delivers.

module copilot

import json
import sync
import time
import x.json2

// EventHandler is a callback invoked for each session event.
pub type EventHandler = fn (SessionEvent)

// PendingToolCall tracks a running custom tool call until it is answered.
@[heap]
struct PendingToolCall {
	invocation &ToolInvocation = unsafe { nil }
}

// CopilotSession represents an active conversation with the Copilot CLI.
@[heap]
pub struct CopilotSession {
mut:
	transport     &RpcTransport = unsafe { nil }
	metadata      SessionMetadata
	config        SessionConfig
	handlers      shared []EventHandler
	running       bool
	stop_ch       chan bool
	tool_map      map[string]&Tool
	mu            &sync.Mutex = sync.new_mutex()
	pending_tools map[string]&PendingToolCall
	stopped       bool
	host_policy   HostPolicyPreCheckHandler = unsafe { nil }
pub mut:
	// on_close runs once when the session is disconnected or detached; the
	// client uses it to unregister per-session callbacks.
	on_close fn () = unsafe { nil }
}

// new_session creates a session bound to the given transport and config.
pub fn new_session(transport &RpcTransport, config SessionConfig, metadata SessionMetadata) &CopilotSession {
	mut tm := map[string]&Tool{}
	for i, t in config.tools {
		tm[t.name] = &config.tools[i]
	}
	mut session := &CopilotSession{
		transport: transport
		metadata:  metadata
		config:    config
		stop_ch:   chan bool{cap: 1}
		tool_map:  tm
		mu:        sync.new_mutex()
	}
	if options := config.host_policy_pre_check {
		session.host_policy = options.on_request
	}
	return session
}

// id returns the server-assigned session ID.
pub fn (s &CopilotSession) id() string {
	return s.metadata.session_id
}

// model returns the model name in use.
pub fn (s &CopilotSession) model() string {
	return s.metadata.model
}

// on registers a callback for session events. Returns an unsubscribe function.
pub fn (mut s CopilotSession) on(handler EventHandler) fn () {
	lock s.handlers {
		s.handlers << handler
	}
	return fn [mut s, handler] () {
		lock s.handlers {
			for i, h in s.handlers {
				if voidptr(h) == voidptr(handler) {
					s.handlers.delete(i)
					break
				}
			}
		}
	}
}

// send sends a message to the session and returns immediately.
pub fn (mut s CopilotSession) send(opts SendOptions) ! {
	params := build_send_params(s.metadata.session_id, opts)
	s.transport.send_request('session.send', params)!
}

// send_and_wait sends a message and blocks until a final assistant.message event
// arrives or the timeout elapses. Returns the assistant content.
pub fn (mut s CopilotSession) send_and_wait(opts SendOptions, timeout_ms int) !string {
	done := chan string{cap: 1}
	unsub := s.on(fn [done] (ev SessionEvent) {
		if ev.event_type == 'assistant.message' {
			data := json.decode(MessageData, ev.raw_data) or { return }
			done <- data.content
		}
	})
	defer {
		unsub()
	}

	s.send(opts)!

	effective_timeout := if timeout_ms > 0 { timeout_ms } else { 60_000 }

	select {
		result := <-done {
			return result
		}
		time.Duration(i64(effective_timeout) * i64(time.millisecond)) {
			return error('send_and_wait timed out after ${effective_timeout}ms')
		}
	}
	return error('send_and_wait ended without a response')
}

// start_event_loop marks the session as running. Events are read by the
// client's background reader and delivered through `dispatch_event`.
pub fn (mut s CopilotSession) start_event_loop() {
	s.running = true
}

// dispatch_event delivers one event to the session: protocol 4 broadcast
// requests (custom tools, permissions, elicitations, commands, MCP OAuth) are
// answered on worker threads, then every registered handler runs. Unknown
// event types are passed through unchanged.
pub fn (mut s CopilotSession) dispatch_event(ev SessionEvent) {
	s.handle_broadcast_event(ev)
	rlock s.handlers {
		for handler in s.handlers {
			handler(ev)
		}
	}
}

fn (mut s CopilotSession) handle_broadcast_event(ev SessionEvent) {
	if s.is_stopped() {
		return
	}
	match ev.event_type {
		'external_tool.requested' { s.on_external_tool_requested(ev.raw_data) }
		'external_tool.completed' { s.on_external_tool_completed(ev.raw_data) }
		'permission.requested' { s.on_permission_requested(ev.raw_data) }
		'elicitation.requested' { s.on_elicitation_requested(ev.raw_data) }
		'command.execute' { s.on_command_execute(ev.raw_data) }
		'mcp.oauth_required' { s.on_mcp_oauth_required(ev.raw_data) }
		else {}
	}
}

// on_external_tool_requested runs the registered tool and answers with
// `session.tools.handlePendingToolCall`. Requests for tools this session does
// not own, declaration-only tools (`hasHandler: false`), and duplicates of a
// running request are ignored.
fn (mut s CopilotSession) on_external_tool_requested(raw string) {
	data := decode_object(raw)
	if has_handler := data['hasHandler'] {
		if has_handler is bool {
			if !has_handler {
				return
			}
		}
	}
	request_id := any_str(data, 'requestId')
	tool_name := any_str(data, 'toolName')
	if request_id.len == 0 || tool_name.len == 0 {
		return
	}
	tool := s.tool_map[tool_name] or { return }
	if !tool.has_handler() {
		return
	}
	arguments := any_raw(data, 'arguments')
	pending := &PendingToolCall{
		invocation: &ToolInvocation{
			session_id:        s.metadata.session_id
			tool_call_id:      any_str(data, 'toolCallId')
			tool_name:         tool_name
			request_id:        request_id
			arguments:         if arguments.len > 0 { arguments } else { '{}' }
			working_directory: any_str(data, 'workingDirectory')
			traceparent:       any_str(data, 'traceparent')
			tracestate:        any_str(data, 'tracestate')
			transport:         s.transport
			state:             &ToolProgressState{}
		}
	}
	s.mu.lock()
	if request_id in s.pending_tools {
		s.mu.unlock()
		return
	}
	s.pending_tools[request_id] = pending
	s.mu.unlock()
	spawn s.execute_tool(tool, pending)
}

// execute_tool runs a tool handler on a worker thread and answers the call.
fn (mut s CopilotSession) execute_tool(tool &Tool, pending &PendingToolCall) {
	invocation := pending.invocation
	mut failed := false
	mut message := ''
	mut result := ''
	if !isnil(tool.invocation_handler) {
		result = tool.invocation_handler(invocation) or {
			failed = true
			message = err.msg()
			''
		}
	} else {
		result = tool.handler(tool_arguments_map(invocation.arguments)) or {
			failed = true
			message = err.msg()
			''
		}
	}
	// A handler can retain its invocation; stop progress reports now.
	invocation.deactivate()

	// Claim the request before answering: `external_tool.completed` for it
	// can arrive before the answer's RPC response.
	if !s.claim_tool(invocation.request_id, pending) {
		return
	}
	mut params := map[string]string{}
	params['sessionId'] = json_str(s.metadata.session_id)
	params['requestId'] = json_str(invocation.request_id)
	if failed {
		// An empty error would read as no error.
		params['error'] = json_str(if message.len > 0 { message } else { 'Tool execution failed' })
	} else {
		params['result'] = json_str(result)
	}
	// `{"success":false}` means another connection answered or the request is
	// gone; it is not an error.
	s.transport.send_request('session.tools.handlePendingToolCall', build_params(params)) or {
		if failed || s.is_stopped() {
			return
		}
		// The result never reached the runtime, which is still waiting on the
		// call; answer it with the delivery failure once.
		params.delete('result')
		delivery := err.msg()
		params['error'] = json_str(if delivery.len > 0 { delivery } else { 'Tool result delivery failed' })
		s.transport.send_request('session.tools.handlePendingToolCall', build_params(params)) or {}
	}
}

// claim_tool takes ownership of answering a pending call. False when the call
// was completed elsewhere or the session stopped.
fn (mut s CopilotSession) claim_tool(request_id string, pending &PendingToolCall) bool {
	if s.is_stopped() {
		return false
	}
	s.mu.lock()
	defer {
		s.mu.unlock()
	}
	current := s.pending_tools[request_id] or { return false }
	if voidptr(current) != voidptr(pending) {
		return false
	}
	s.pending_tools.delete(request_id)
	return true
}

// on_external_tool_completed stops tracking a running, unclaimed call so its
// result is never sent.
fn (mut s CopilotSession) on_external_tool_completed(raw string) {
	request_id := any_str(decode_object(raw), 'requestId')
	if request_id.len == 0 {
		return
	}
	s.mu.lock()
	pending := s.pending_tools[request_id] or {
		s.mu.unlock()
		return
	}
	s.pending_tools.delete(request_id)
	s.mu.unlock()
	pending.invocation.deactivate()
}

// on_permission_requested asks the permission handler and answers with
// `session.permissions.handlePendingPermissionRequest`. Requests resolved by a
// hook, and every request when no handler is registered, are left to other
// clients.
fn (mut s CopilotSession) on_permission_requested(raw string) {
	if isnil(s.config.on_permission_request) {
		return
	}
	data := decode_object(raw)
	if any_bool(data, 'resolvedByHook') {
		return
	}
	request := parse_permission_request(raw, s.metadata.session_id)
	if request.request_id.len == 0 {
		return
	}
	spawn s.execute_permission(request)
}

fn (mut s CopilotSession) execute_permission(request PermissionRequest) {
	response := s.config.on_permission_request(request)
	kind := permission_wire_kind(response)
	if kind == permission_no_result || s.is_stopped() {
		return
	}
	mut params := map[string]string{}
	params['sessionId'] = json_str(s.metadata.session_id)
	params['requestId'] = json_str(request.request_id)
	params['result'] = permission_result_json(response)
	if response.decision_context.len > 0 {
		params['decisionContext'] = json.encode(response.decision_context)
	}
	// `{"success":false}` (another client answered first) is not an error.
	s.transport.send_request('session.permissions.handlePendingPermissionRequest', build_params(params)) or {
		if s.is_stopped() {
			return
		}
		params['result'] = '{"kind":"user-not-available"}'
		params.delete('decisionContext')
		s.transport.send_request('session.permissions.handlePendingPermissionRequest',
			build_params(params)) or {}
	}
}

// on_elicitation_requested asks the elicitation handler and answers with
// `session.ui.handlePendingElicitation` ('cancel' when the handler fails).
fn (mut s CopilotSession) on_elicitation_requested(raw string) {
	if isnil(s.config.on_elicitation_request) {
		return
	}
	request := parse_elicitation_request(raw, s.metadata.session_id)
	if request.request_id.len == 0 {
		return
	}
	spawn s.execute_elicitation(request)
}

fn (mut s CopilotSession) execute_elicitation(request ElicitationRequest) {
	result := s.config.on_elicitation_request(request) or { ElicitationResult{
		action: 'cancel'
	} }
	if s.is_stopped() {
		return
	}
	mut params := map[string]string{}
	params['sessionId'] = json_str(s.metadata.session_id)
	params['requestId'] = json_str(request.request_id)
	params['result'] = result.to_json()
	s.transport.send_request('session.ui.handlePendingElicitation', build_params(params)) or {}
}

// on_command_execute runs the registered command handler and answers with
// `session.commands.handlePendingCommand` (with `error` on failure or for an
// unknown command).
fn (mut s CopilotSession) on_command_execute(raw string) {
	data := decode_object(raw)
	request_id := any_str(data, 'requestId')
	if request_id.len == 0 {
		return
	}
	spawn s.execute_command(request_id, CommandContext{
		session_id:   s.metadata.session_id
		command:      any_str(data, 'command')
		command_name: any_str(data, 'commandName')
		args:         any_str(data, 'args')
	})
}

fn (mut s CopilotSession) execute_command(request_id string, context CommandContext) {
	mut params := map[string]string{}
	params['sessionId'] = json_str(s.metadata.session_id)
	params['requestId'] = json_str(request_id)
	mut found := false
	for command in s.config.commands {
		if command.name == context.command_name && !isnil(command.handler) {
			found = true
			command.handler(context) or {
				message := err.msg()
				params['error'] = json_str(if message.len > 0 { message } else { 'Command failed' })
			}
			break
		}
	}
	if !found {
		params['error'] = json_str('Unknown command: ${context.command_name}')
	} else if s.is_stopped() {
		return
	}
	s.transport.send_request('session.commands.handlePendingCommand', build_params(params)) or {}
}

// on_mcp_oauth_required asks the MCP auth handler for a token and answers with
// `session.mcp.oauth.handlePendingRequest` ('cancelled' without a token).
fn (mut s CopilotSession) on_mcp_oauth_required(raw string) {
	if isnil(s.config.on_mcp_auth_request) {
		return
	}
	data := decode_object(raw)
	request_id := any_str(data, 'requestId')
	if request_id.len == 0 {
		return
	}
	mut scopes := []string{}
	if challenge := data['wwwAuthenticateParams'] {
		if challenge is map[string]json2.Any {
			for scope in any_str(challenge, 'scope').split(' ') {
				if scope.len > 0 {
					scopes << scope
				}
			}
		}
	}
	spawn s.execute_mcp_auth(request_id, McpAuthRequest{
		server_name: any_str(data, 'serverName')
		auth_url:    any_str(data, 'serverUrl')
		scopes:      scopes
	})
}

fn (mut s CopilotSession) execute_mcp_auth(request_id string, request McpAuthRequest) {
	answer := s.config.on_mcp_auth_request(request)
	result := if answer.token.len > 0 {
		'{"kind":"token","accessToken":${json_str(answer.token)}}'
	} else {
		'{"kind":"cancelled"}'
	}
	if s.is_stopped() {
		return
	}
	mut params := map[string]string{}
	params['sessionId'] = json_str(s.metadata.session_id)
	params['requestId'] = json_str(request_id)
	params['result'] = result
	s.transport.send_request('session.mcp.oauth.handlePendingRequest', build_params(params)) or {}
}

// handle_exit_plan_mode answers an `exitPlanMode.request`; approves when no
// handler is registered.
fn (s &CopilotSession) handle_exit_plan_mode(params string) string {
	if isnil(s.config.exit_plan_mode_handler) {
		return '{"approved":true}'
	}
	return exit_plan_mode_response_json(s.config.exit_plan_mode_handler(parse_exit_plan_mode_request(params)))
}

// has_host_policy_pre_check reports whether a pre-check handler is registered.
fn (mut s CopilotSession) has_host_policy_pre_check() bool {
	s.mu.lock()
	defer {
		s.mu.unlock()
	}
	return !isnil(s.host_policy)
}

// handle_host_policy_pre_check answers a `hostPolicy.preCheck` request.
fn (mut s CopilotSession) handle_host_policy_pre_check(params string) !string {
	s.mu.lock()
	handler := s.host_policy
	s.mu.unlock()
	if isnil(handler) {
		return RpcError{
			error_code: -32600
			message:    'Host policy pre-check owner is unavailable'
		}
	}
	result := handler(parse_host_policy_pre_check_request(params))!
	return '{"decision":${json_str(result.decision)},"policyRevision":${result.policy_revision}}'
}

fn (mut s CopilotSession) is_stopped() bool {
	s.mu.lock()
	defer {
		s.mu.unlock()
	}
	return s.stopped
}

// mark_stopped ends the session locally: pending tool calls are never
// answered, progress reports stop, and host policy checks are refused.
fn (mut s CopilotSession) mark_stopped() {
	s.mu.lock()
	s.stopped = true
	s.running = false
	s.host_policy = unsafe { nil }
	pending := s.pending_tools.values()
	s.pending_tools.clear()
	s.mu.unlock()
	for p in pending {
		p.invocation.deactivate()
	}
}

// disconnect releases this session (`session.detach`), the same as
// `detach`; the session keeps its state and can be resumed later.
pub fn (mut s CopilotSession) disconnect() ! {
	s.detach()!
}

// detach releases this client's hold on the session without ending it
// (`session.detach`). The session keeps running and can be resumed later.
pub fn (mut s CopilotSession) detach() ! {
	s.transport.send_request('session.detach', '{"sessionId":${json_str(s.metadata.session_id)}}')!
	s.mark_stopped()
	s.run_on_close()
}

// switch_auto_tier switches the Auto model routing tier
// (`session.model.switchAutoTier`): auto_tier_fast, auto_tier_efficiency,
// auto_tier_balance, or auto_tier_intelligence.
pub fn (mut s CopilotSession) switch_auto_tier(tier string) !string {
	params := '{"sessionId":${json_str(s.metadata.session_id)},"autoTier":${json_str(tier)}}'
	return s.transport.send_request('session.model.switchAutoTier', params)
}

// recheck_policy_helper asks the runtime for a fresh Policy Helper evaluation
// (`session.managedSettings.recheckPolicyHelper`).
pub fn (mut s CopilotSession) recheck_policy_helper() !string {
	params := '{"sessionId":${json_str(s.metadata.session_id)}}'
	return s.transport.send_request('session.managedSettings.recheckPolicyHelper', params)
}

// set_permission_mode sets the permission mode (`session.permissions.setMode`).
// When the mode is refused, `reason` explains why (for example
// permission_mode_refusal_managed_policy).
pub fn (mut s CopilotSession) set_permission_mode(mode string) !PermissionModeResult {
	params := '{"sessionId":${json_str(s.metadata.session_id)},"mode":${json_str(mode)}}'
	raw := s.transport.send_request('session.permissions.setMode', params)!
	return parse_permission_mode_result(raw)
}

// get_permission_capabilities reads the session's permission capabilities
// (`session.permissions.getCapabilities`, experimental).
pub fn (mut s CopilotSession) get_permission_capabilities() !PermissionsCapabilities {
	raw := s.transport.send_request('session.permissions.getCapabilities', '{"sessionId":${json_str(s.metadata.session_id)}}')!
	return parse_permissions_capabilities(raw)
}

// configure_permissions patches the session's permission policy
// (`session.permissions.configure`, experimental). Only the fields that are
// set are sent. Returns the runtime's `success`.
pub fn (mut s CopilotSession) configure_permissions(params PermissionsConfigureParams) !bool {
	mut parts := params.to_parts()
	parts['sessionId'] = json_str(s.metadata.session_id)
	raw := s.transport.send_request('session.permissions.configure', build_params(parts))!
	return any_bool(decode_object(raw), 'success')
}

// report_tool_progress reports progress for a pending custom tool call
// (`session.tools.reportProgress`, experimental); `request_id` is the
// `external_tool.requested` request id. Unlike `ToolInvocation.report_progress`
// it returns errors, including method-not-found from older runtimes.
pub fn (mut s CopilotSession) report_tool_progress(request_id string, message string) ! {
	mut parts := map[string]string{}
	parts['sessionId'] = json_str(s.metadata.session_id)
	parts['requestId'] = json_str(request_id)
	parts['message'] = json_str(message)
	s.transport.send_request('session.tools.reportProgress', build_params(parts))!
}

fn (mut s CopilotSession) run_on_close() {
	if !isnil(s.on_close) {
		callback := s.on_close
		s.on_close = unsafe { nil }
		callback()
	}
}

// --- helpers ---

fn build_send_params(session_id string, opts SendOptions) string {
	mut parts := map[string]string{}
	parts['"sessionId"'] = json_str(session_id)
	parts['"prompt"'] = json_str(opts.prompt)
	if opts.mode.len > 0 {
		parts['"mode"'] = json_str(opts.mode)
	}
	if opts.agent_mode.len > 0 {
		parts['"agentMode"'] = json_str(opts.agent_mode)
	}
	if opts.display_prompt.len > 0 {
		parts['"displayPrompt"'] = json_str(opts.display_prompt)
	}
	if opts.request_headers.len > 0 {
		parts['"requestHeaders"'] = json.encode(opts.request_headers)
	}
	if opts.attachments.len > 0 {
		parts['"attachments"'] = json.encode(opts.attachments)
	}
	if opts.source.len > 0 {
		parts['"source"'] = json_str(opts.source)
	}
	if opts.client_turn_id.len > 0 {
		parts['"clientTurnId"'] = json_str(opts.client_turn_id)
	}
	if opts.response_schema.len > 0 {
		parts['"responseFormat"'] = '{"type":"json_schema","jsonSchema":{"name":"response","strict":true,"schema":${opts.response_schema}}}'
	}
	return build_params(parts)
}
