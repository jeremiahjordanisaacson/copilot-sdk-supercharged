// Copyright (c) Microsoft Corporation. All rights reserved.
// V SDK - Unit tests for client, types, tools, jsonrpc, and session

module copilot

import io
import json
import sync
import time
import x.json2

// --- version tests ---

fn test_sdk_version_is_set() {
	assert sdk_version.len > 0
	assert sdk_version == '3.1.1'
}

fn test_protocol_version_value() {
	assert protocol_version == 4
	assert min_protocol_version == 4
}

fn test_verify_protocol_version() {
	verify_protocol_version('{"protocolVersion":4}') or { assert false, err.msg() }
	verify_protocol_version('{"protocolVersion":3}') or {
		assert err.msg().contains('server reports version 3')
		return
	}
	assert false, 'protocol 3 must be rejected'
}

fn test_verify_protocol_version_missing() {
	verify_protocol_version('{"message":"pong"}') or {
		assert err.msg().contains('does not report a protocol version')
		return
	}
	assert false, 'a missing protocol version must be rejected'
}

// --- protocol 4 session payload tests ---

fn test_group_session_params_resume() {
	mut flat := map[string]string{}
	flat['"model"'] = '"m"'
	flat['streaming'] = 'true'
	flat['requestPermission'] = 'true'
	flat['tools'] = '[{"name":"t","idempotent":true}]'
	flat['hooks'] = 'true'
	flat['disableResume'] = 'true'
	flat['trustWorkingDirectory'] = '"session"'
	flat['mcpServers'] = '{"s":{"command":"x"}}'
	flat['futureKey'] = '1'
	grouped := group_session_params(flat, true)
	assert grouped.root['model'] == '"m"'
	assert grouped.root['suppressResumeEvent'] == 'true'
	assert grouped.root['futureKey'] == '1'
	assert grouped.get('events', 'streaming') == 'true'
	assert grouped.get('permissions', 'request') == 'true'
	assert grouped.get('hooks', 'hasHandlers') == 'true'
	assert grouped.get('tools', 'definitions').contains('"idempotent":true')
	assert grouped.get('mcp', 'envValueMode') == '"direct"'
	assert !grouped.has('filesystem', 'trustWorkingDirectory')
	encoded := grouped.to_json()
	assert encoded.contains('"events":{"streaming":true}')
	assert !encoded.contains('"streaming":true,')
}

fn test_group_session_params_legacy_provider() {
	config := SessionConfig{
		model:                       'gpt'
		provider:                    ProviderConfig{
			provider_type:     'openai'
			base_url:          'https://x'
			api_key_command:   'get-key'
			max_output_tokens: 100
		}
		enable_web_socket_responses: true
	}
	grouped := group_session_params(build_session_params(config), false)
	providers := grouped.get('inference', 'providers')
	assert providers.contains('"name":"default"')
	assert providers.contains('"apiKeyCommand":"get-key"')
	assert !providers.contains('maxOutputTokens')
	assert grouped.get('inference', 'defaultProvider') == '"default"'
	assert grouped.get('inference', 'models').contains('"id":"gpt"')
	capi := grouped.get('github', 'capi')
	assert capi.contains('"enabled":false')
	assert capi.contains('"enableWebSocketResponses":true')
	assert 'provider' !in grouped.root
	assert 'enableWebSocketResponses' !in grouped.root
}

fn test_empty_mode_defaults_keep_user_values() {
	mut flat := map[string]string{}
	flat['memory'] = '{"enabled":true}'
	mut grouped := group_session_params(flat, false)
	grouped.apply_empty_mode_defaults()
	assert grouped.get('state', 'memory') == '{"enabled":true}'
	assert grouped.get('state', 'skipEmbeddingRetrieval') == 'true'
	assert grouped.get('mcp', 'oauthTokenStorage') == '"in-memory"'
	mode := parse_client_mode('copilot-cli') or { panic(err) }
	assert mode == .coding_agent
}

fn test_sdk_name() {
	assert sdk_name == 'copilot-sdk-vlang'
}

// --- types tests ---

fn test_approve_all() {
	req := PermissionRequest{
		resource: '/file'
		action: 'read'
		description: 'read a file'
	}
	resp := approve_all(req)
	assert resp.approved == true
	assert resp.reason == 'auto-approved'
}

fn test_deny_all() {
	req := PermissionRequest{
		resource: '/secret'
		action: 'write'
		description: 'write secret'
	}
	resp := deny_all(req)
	assert resp.approved == false
	assert resp.reason == 'auto-denied'
}

fn test_history_entry_json_roundtrip() {
	entry := HistoryEntry{
		role: 'user'
		content: 'Hello'
	}
	encoded := json.encode(entry)
	assert encoded.contains('"role"')
	assert encoded.contains('"content"')

	decoded := json.decode(HistoryEntry, encoded) or {
		assert false, 'decode failed'
		return
	}
	assert decoded.role == 'user'
	assert decoded.content == 'Hello'
}

fn test_send_options_defaults() {
	opts := SendOptions{}
	assert opts.prompt == ''
	assert opts.attachments.len == 0
	assert opts.mode == ''
}

fn test_session_event_decode() {
	raw := '{"type":"assistant.message","data":"{\\"content\\":\\"hi\\"}"}'
	ev := json.decode(SessionEvent, raw) or {
		assert false, 'decode failed'
		return
	}
	assert ev.event_type == 'assistant.message'
}

fn test_message_data_decode() {
	raw := '{"content":"Hello world","role":"assistant"}'
	data := json.decode(MessageData, raw) or {
		assert false, 'decode failed'
		return
	}
	assert data.content == 'Hello world'
	assert data.role == 'assistant'
}

fn test_copilot_error_message() {
	e := CopilotError{
		kind: .connection_failed
		message: 'cannot reach server'
		source: 'start'
	}
	assert e.msg().contains('connection_failed')
	assert e.msg().contains('cannot reach server')
}

fn test_error_kind_values() {
	assert ErrorKind.connection_failed != ErrorKind.timeout
	assert ErrorKind.protocol_error != ErrorKind.unknown
}

fn test_client_options_defaults() {
	opts := CopilotClientOptions{}
	assert opts.log_level == 'error'
	assert opts.cli_path == ''
	assert opts.cli_url == ''
}

fn test_session_config_defaults() {
	config := SessionConfig{}
	assert config.streaming == true
	assert config.model == ''
	assert config.tools.len == 0
}

// --- tool tests ---

fn test_define_tool() {
	handler := fn (args map[string]string) !string {
		city := args['city'] or { return error('missing city') }
		return '{"temp":"72F","city":"${city}"}'
	}

	mut params := map[string]ToolParam{}
	params['city'] = ToolParam{
		param_type: 'string'
		description: 'City name'
		required: true
	}

	tool := define_tool('get_weather', 'Get the weather', params, handler)
	assert tool.name == 'get_weather'
	assert tool.description == 'Get the weather'
	assert tool.parameters.len == 1
}

fn test_execute_tool_success() {
	handler := fn (args map[string]string) !string {
		return 'result-ok'
	}

	tool := Tool{
		name: 'echo'
		description: 'echo tool'
		handler: handler
	}

	result := execute_tool(&tool, map[string]string{}) or {
		assert false, 'should not fail'
		return
	}
	assert result == 'result-ok'
}

fn test_execute_tool_nil_handler() {
	tool := Tool{
		name: 'broken'
		description: 'no handler'
	}

	execute_tool(&tool, map[string]string{}) or {
		assert err.msg().contains('no handler')
		return
	}
	assert false, 'expected error for nil handler'
}

fn test_tool_to_json_schema() {
	mut params := map[string]ToolParam{}
	params['city'] = ToolParam{
		param_type: 'string'
		description: 'The city'
		required: true
	}
	params['unit'] = ToolParam{
		param_type: 'string'
		description: 'Temperature unit'
		required: false
	}

	tool := Tool{
		name: 'weather'
		description: 'Get weather'
		parameters: params
	}

	schema := tool_to_json_schema(&tool)
	encoded := json2.Any(schema).json_str()
	assert encoded.contains('"type"')
	assert encoded.contains('"properties"')
	assert encoded.contains('"city"')
}

// --- jsonrpc tests ---

fn test_build_params_empty() {
	result := build_params(map[string]string{})
	assert result == '{}'
}

fn test_build_params_single() {
	mut pairs := map[string]string{}
	pairs['"key"'] = '"value"'
	result := build_params(pairs)
	assert result.contains('"key"')
	assert result.contains('"value"')
}

fn test_build_params_multiple() {
	mut pairs := map[string]string{}
	pairs['"a"'] = '1'
	pairs['"b"'] = '"two"'
	result := build_params(pairs)
	assert result.starts_with('{')
	assert result.ends_with('}')
}

fn test_parse_response_result_success() {
	result := parse_response_result('{"ok":true}') or {
		assert false, 'should not fail'
		return
	}
	assert result == '{"ok":true}'
}

fn test_parse_response_result_error() {
	parse_response_result('ERROR:42:something broke') or {
		assert err.msg().contains('42')
		assert err.msg().contains('something broke')
		return
	}
	assert false, 'expected error'
}

fn test_jsonrpc_request_encode() {
	req := JsonRpcRequest{
		jsonrpc: '2.0'
		id: 1
		method: 'test/method'
		params: '{}'
	}
	encoded := json.encode(req)
	assert encoded.contains('"jsonrpc":"2.0"')
	assert encoded.contains('"method":"test/method"')
}

fn test_jsonrpc_notification_encode() {
	notif := JsonRpcNotification{
		jsonrpc: '2.0'
		method: 'session/event'
		params: '{"type":"done"}'
	}
	encoded := json.encode(notif)
	assert encoded.contains('"method":"session/event"')
}

fn test_jsonrpc_error_struct() {
	err_obj := JsonRpcError{
		code: -32600
		message: 'Invalid Request'
		data: ''
	}
	assert err_obj.code == -32600
	assert err_obj.message == 'Invalid Request'
}

// --- client tests (unit-level, no process spawn) ---

fn test_new_client_defaults() {
	client := new_client(CopilotClientOptions{})
	assert client.state() == .disconnected
}

fn test_new_client_with_url() {
	client := new_client(CopilotClientOptions{
		cli_url: 'localhost:3000'
	})
	assert client.options.cli_url == 'localhost:3000'
	assert client.state() == .disconnected
}

fn test_new_client_with_path() {
	client := new_client(CopilotClientOptions{
		cli_path: '/usr/local/bin/copilot-cli'
	})
	assert client.options.cli_path == '/usr/local/bin/copilot-cli'
}

fn test_create_session_before_start() {
	mut client := new_client(CopilotClientOptions{})
	client.create_session(SessionConfig{}) or {
		assert err.msg().contains('not connected')
		return
	}
	assert false, 'expected error when creating session before start'
}

// --- session tests (unit-level) ---

fn test_session_metadata() {
	metadata := SessionMetadata{
		session_id: 'abc-123'
		model: 'gpt-4'
	}
	assert metadata.session_id == 'abc-123'
	assert metadata.model == 'gpt-4'
}

fn test_model_info_decode() {
	raw := '{"name":"gpt-5","version":"2025-01"}'
	info := json.decode(ModelInfo, raw) or {
		assert false, 'decode failed'
		return
	}
	assert info.name == 'gpt-5'
	assert info.version == '2025-01'
}

fn test_tool_call_request_decode() {
	raw := '{"id":"tc-1","name":"get_weather","arguments":"{\\"city\\":\\"Seattle\\"}"}'
	req := json.decode(ToolCallRequest, raw) or {
		assert false, 'decode failed'
		return
	}
	assert req.id == 'tc-1'
	assert req.name == 'get_weather'
}

fn test_tool_call_response_encode() {
	resp := ToolCallResponse{
		id: 'tc-1'
		result: '{"temp":"72F"}'
		error: ''
	}
	encoded := json.encode(resp)
	assert encoded.contains('"id":"tc-1"')
	assert encoded.contains('"result"')
}

fn test_permission_request_decode() {
	raw := '{"resource":"/etc/passwd","action":"read","description":"read system file"}'
	req := json.decode(PermissionRequest, raw) or {
		assert false, 'decode failed'
		return
	}
	assert req.resource == '/etc/passwd'
	assert req.action == 'read'
}

fn test_attachment_json_roundtrip() {
	att := Attachment{
		file_path: 'main.v'
		language: 'vlang'
		content: 'fn main() {}'
	}
	encoded := json.encode(att)
	decoded := json.decode(Attachment, encoded) or {
		assert false, 'decode failed'
		return
	}
	assert decoded.file_path == 'main.v'
	assert decoded.language == 'vlang'
}

fn test_connection_state_enum() {
	s := ConnectionState.disconnected
	assert s == .disconnected

	match s {
		.disconnected { assert true }
		else { assert false, 'unexpected state' }
	}
}

// --- v3.1.0: ask-user image attachments ---

fn test_user_input_request_passes_constraints_and_sends_attachments() {
	config := SessionConfig{
		on_user_input_request: fn (req UserInputRequest) UserInputResponse {
			if constraints := req.image_attachment_constraints {
				assert constraints.allowed_mime_types == ['image/png']
				assert constraints.max_bytes_per_image == 1024
				assert constraints.max_count == 2
				assert req.request_id == 'req-1'
				assert req.meta == '{"ext":"on"}'
				return UserInputResponse{
					was_freeform: true
					attachments:  [
						UserInputImageAttachment{
							data:      'aGVsbG8='
							mime_type: 'image/png'
						},
					]
				}
			}
			return UserInputResponse{
				answer:       'no images'
				was_freeform: true
			}
		}
	}
	flat := build_session_params(config)
	assert flat['requestUserInput'] == 'true'

	mut d := &Dispatcher{}
	d.add_session(new_session(unsafe { nil }, config, SessionMetadata{
		session_id: 's1'
	}))
	with_image := d.handle_request('userInput.request', '{"sessionId":"s1","question":"Attach a screenshot","requestId":"req-1","imageAttachmentConstraints":{"allowedMimeTypes":["image/png"],"maxBytesPerImage":1024,"maxCount":2},"_meta":{"ext":"on"}}') or {
		panic(err)
	}
	assert with_image.contains('"attachments":[{"type":"image","data":"aGVsbG8=","mimeType":"image/png"}]')
	plain := d.handle_request('userInput.request', '{"sessionId":"s1","question":"Name?"}') or {
		panic(err)
	}
	assert plain == '{"answer":"no images","wasFreeform":true}'
}

// --- v3.2.0: protocol 4 event-path dispatch against a scripted runtime ---

// NullReader never yields data; the tests deliver messages directly.
struct NullReader {}

fn (mut r NullReader) read(mut buf []u8) !int {
	return io.Eof{}
}

// MockRuntime is the far end of the transport: it records every message the
// SDK writes and answers SDK requests synchronously (`results` and `errors`
// by method, otherwise `{"success":true}`).
@[heap]
struct MockRuntime {
mut:
	mu           &sync.Mutex   = sync.new_mutex()
	transport    &RpcTransport = unsafe { nil }
	buffer       string
	messages     []IncomingMessage
	results      map[string]string
	errors       map[string]JsonRpcError
	before_reply fn (method string, params string) = unsafe { nil }
}

fn (mut m MockRuntime) write(buf []u8) !int {
	m.mu.lock()
	m.buffer += buf.bytestr()
	mut frames := []string{}
	for {
		header_end := m.buffer.index('\r\n\r\n') or { break }
		length := m.buffer[..header_end].all_after('Content-Length:').trim_space().int()
		start := header_end + 4
		if m.buffer.len < start + length {
			break
		}
		frames << m.buffer[start..start + length]
		m.buffer = m.buffer[start + length..]
	}
	m.mu.unlock()
	for frame in frames {
		msg := decode_incoming(frame) or { continue }
		m.mu.lock()
		m.messages << msg
		m.mu.unlock()
		if !msg.is_request() {
			continue
		}
		if !isnil(m.before_reply) {
			m.before_reply(msg.method, msg.params)
		}
		m.mu.lock()
		mut result := m.results[msg.method] or { '{"success":true}' }
		rpc_err := m.errors[msg.method] or { JsonRpcError{} }
		m.mu.unlock()
		if msg.method == 'session.create' {
			result = '{"sessionId":"s1"}'
		} else if msg.method == 'session.resume' {
			result = '{"sessionId":${json_str(any_str(decode_object(msg.params), 'sessionId'))}}'
		}
		m.transport.dispatch_response(msg.id.int(), result, rpc_err)
	}
	return buf.len
}

// requests returns the params of every SDK request for `method`.
fn (mut m MockRuntime) requests(method string) []map[string]json2.Any {
	m.mu.lock()
	defer {
		m.mu.unlock()
	}
	mut found := []map[string]json2.Any{}
	for msg in m.messages {
		if msg.is_request() && msg.method == method {
			found << decode_object(msg.params)
		}
	}
	return found
}

// wait_request waits up to 5 seconds for an SDK request for `method` whose
// `requestId` is `request_id` ('' matches any) and returns its params.
fn (mut m MockRuntime) wait_request(method string, request_id string) map[string]json2.Any {
	for _ in 0 .. 1000 {
		for params in m.requests(method) {
			if request_id.len == 0 || any_str(params, 'requestId') == request_id {
				return params
			}
		}
		time.sleep(5 * time.millisecond)
	}
	panic('timed out waiting for ${method} ${request_id}')
}

// wait_reply waits for the SDK's reply to the server request `id`.
fn (mut m MockRuntime) wait_reply(id string) IncomingMessage {
	for _ in 0 .. 1000 {
		m.mu.lock()
		for msg in m.messages {
			if msg.is_response() && msg.id == id {
				m.mu.unlock()
				return msg
			}
		}
		m.mu.unlock()
		time.sleep(5 * time.millisecond)
	}
	panic('timed out waiting for the reply to ${id}')
}

// new_mock_client returns a connected client whose transport talks to a MockRuntime.
fn new_mock_client() (&CopilotClient, &MockRuntime) {
	mut mock := &MockRuntime{}
	mut client := new_client(CopilotClientOptions{})
	mut transport := new_rpc_transport(NullReader{}, mock)
	mock.transport = transport
	client.transport = transport
	mut d := client.dispatcher
	transport.request_handler = fn [mut d] (method string, params string) !string {
		return d.handle_request(method, params)
	}
	transport.notification_handler = fn [mut d] (method string, params string) {
		d.handle_notification(method, params)
	}
	client.state = .connected
	return client, mock
}

// event delivers a session event as the reader thread would.
fn (mut c CopilotClient) event(event_type string, data string) {
	c.dispatcher.handle_notification('session.event', '{"sessionId":"s1","event":{"type":${json_str(event_type)},"data":${data},"id":"e1","timestamp":"2026-11-25T10:00:00.000Z"}}')
}

// field returns a member of a decoded object, panicking when it is missing.
fn field(obj map[string]json2.Any, key string) json2.Any {
	return obj[key] or { panic('missing ') }
}

// InvocationBox keeps invocations that handlers retain.
@[heap]
struct InvocationBox {
mut:
	mu    &sync.Mutex = sync.new_mutex()
	items []&ToolInvocation
}

fn (mut b InvocationBox) add(inv &ToolInvocation) {
	b.mu.lock()
	b.items << inv
	b.mu.unlock()
}

fn (mut b InvocationBox) first() &ToolInvocation {
	b.mu.lock()
	defer {
		b.mu.unlock()
	}
	return b.items[0]
}

// settle gives an incorrect answer to an ignored event time to show up.
fn settle() {
	time.sleep(200 * time.millisecond)
}

// Box collects values from handlers that run on worker threads.
@[heap]
struct Box {
mut:
	mu    &sync.Mutex = sync.new_mutex()
	items []string
}

fn (mut b Box) add(item string) {
	b.mu.lock()
	b.items << item
	b.mu.unlock()
}

fn (mut b Box) all() []string {
	b.mu.lock()
	defer {
		b.mu.unlock()
	}
	return b.items.clone()
}

fn encrypt_params() map[string]ToolParam {
	mut params := map[string]ToolParam{}
	params['input'] = ToolParam{
		param_type: 'string'
		required:   true
	}
	return params
}

fn test_external_tool_requested_answers_with_handle_pending_tool_call() {
	mut client, mut mock := new_mock_client()
	mut seen := &Box{}
	client.create_session(SessionConfig{
		on_permission_request: approve_all
		tools:                 [
			define_tool_with_invocation('encrypt_string', 'Encrypts a string', encrypt_params(),
				fn [mut seen] (inv &ToolInvocation) !string {
				seen.add('${inv.session_id}|${inv.request_id}|${inv.tool_call_id}|${inv.arguments}')
				return 'HELLO'
			}),
		]
	}) or { panic(err) }
	create := mock.wait_request('session.create', '')
	assert field(create, 'permissions').json_str() == '{"request":true}'
	definition := field(field(create, 'tools').as_map(), 'definitions').as_array()[0].as_map()
	assert field(definition, 'hasHandler').json_str() == 'true'
	assert any_str(definition, 'name') == 'encrypt_string'

	client.event('external_tool.requested', '{"requestId":"r1","sessionId":"s1","toolCallId":"tc1","toolName":"encrypt_string","arguments":{"input":"Hello"}}')
	answer := mock.wait_request('session.tools.handlePendingToolCall', 'r1')
	assert any_str(answer, 'sessionId') == 's1'
	assert any_str(answer, 'result') == 'HELLO'
	assert 'error' !in answer
	assert seen.all() == ['s1|r1|tc1|{"input":"Hello"}']
}

fn test_external_tool_errors_and_legacy_handlers() {
	mut client, mut mock := new_mock_client()
	client.create_session(SessionConfig{
		tools: [
			define_tool_with_invocation('boom', 'Fails', encrypt_params(), fn (inv &ToolInvocation) !string {
				return error('kaput')
			}),
			define_tool('legacy', 'Legacy', encrypt_params(), fn (args map[string]string) !string {
				return '${args['input'] or { '' }}|${args['count'] or { '' }}'
			}),
		]
	}) or { panic(err) }
	client.event('external_tool.requested', '{"requestId":"r-boom","toolCallId":"t1","toolName":"boom","arguments":{}}')
	failed := mock.wait_request('session.tools.handlePendingToolCall', 'r-boom')
	assert any_str(failed, 'error') == 'kaput'
	assert 'result' !in failed
	client.event('external_tool.requested', '{"requestId":"r-legacy","toolCallId":"t2","toolName":"legacy","arguments":{"input":"Hi","count":2}}')
	assert any_str(mock.wait_request('session.tools.handlePendingToolCall', 'r-legacy'), 'result') == 'Hi|2'
}

fn test_external_tool_ignores_unowned_declared_and_duplicate_requests() {
	mut client, mut mock := new_mock_client()
	mut runs := &Box{}
	client.create_session(SessionConfig{
		tools: [
			define_tool_with_invocation('encrypt_string', 'Encrypts', encrypt_params(),
				fn [mut runs] (inv &ToolInvocation) !string {
				runs.add(inv.request_id)
				time.sleep(100 * time.millisecond)
				return 'ok'
			}),
			Tool{
				name:        'declared_only'
				description: 'No handler'
			},
		]
	}) or { panic(err) }
	create := mock.wait_request('session.create', '')
	declared := field(field(create, 'tools').as_map(), 'definitions').as_array()[1].as_map()
	assert field(declared, 'hasHandler').json_str() == 'false'
	client.event('external_tool.requested', '{"requestId":"other","toolCallId":"t0","toolName":"not_mine","arguments":{}}')
	client.event('external_tool.requested', '{"requestId":"declared","toolCallId":"t1","toolName":"declared_only","arguments":{}}')
	client.event('external_tool.requested', '{"requestId":"flagged","toolCallId":"t2","toolName":"encrypt_string","arguments":{},"hasHandler":false}')
	client.event('external_tool.requested', '{"requestId":"dup","toolCallId":"t3","toolName":"encrypt_string","arguments":{}}')
	client.event('external_tool.requested', '{"requestId":"dup","toolCallId":"t3","toolName":"encrypt_string","arguments":{}}')
	mock.wait_request('session.tools.handlePendingToolCall', 'dup')
	settle()
	assert mock.requests('session.tools.handlePendingToolCall').len == 1
	assert runs.all() == ['dup']
}

fn test_external_tool_completed_before_answer_response_and_success_false() {
	mut client, mut mock := new_mock_client()
	mock.results['session.tools.handlePendingToolCall'] = '{"success":false}'
	mock.before_reply = fn [mut client] (method string, params string) {
		if method == 'session.tools.handlePendingToolCall' {
			client.event('external_tool.completed', '{"requestId":${json_str(any_str(decode_object(params),
				'requestId'))}}')
		}
	}
	client.create_session(SessionConfig{
		tools: [
			define_tool('encrypt_string', 'Encrypts', encrypt_params(), fn (args map[string]string) !string {
				return 'HELLO'
			}),
		]
	}) or { panic(err) }
	client.event('external_tool.requested', '{"requestId":"r1","toolCallId":"t1","toolName":"encrypt_string","arguments":{}}')
	mock.wait_request('session.tools.handlePendingToolCall', 'r1')
	settle()
	answers := mock.requests('session.tools.handlePendingToolCall')
	assert answers.len == 1
	assert any_str(answers[0], 'result') == 'HELLO'
}

fn test_external_tool_completed_while_running_is_not_answered() {
	mut client, mut mock := new_mock_client()
	release := chan bool{cap: 1}
	started := chan bool{cap: 1}
	mut kept := &Box{}
	client.create_session(SessionConfig{
		tools: [
			define_tool_with_invocation('slow', 'Slow', encrypt_params(), fn [release, started, mut kept] (inv &ToolInvocation) !string {
				started <- true
				_ := <-release
				kept.add(if inv.is_active() { 'active' } else { 'inactive' })
				return 'late'
			}),
		]
	}) or { panic(err) }
	client.event('external_tool.requested', '{"requestId":"r1","toolCallId":"t1","toolName":"slow","arguments":{}}')
	_ := <-started
	client.event('external_tool.completed', '{"requestId":"r1"}')
	release <- true
	settle()
	assert mock.requests('session.tools.handlePendingToolCall').len == 0
	assert kept.all() == ['inactive']
}

fn test_tool_progress_is_best_effort() {
	mut client, mut mock := new_mock_client()
	mock.errors['session.tools.reportProgress'] = JsonRpcError{
		code:    -32601
		message: 'Unhandled method session.tools.reportProgress'
	}
	mut kept := &InvocationBox{}
	client.create_session(SessionConfig{
		tools: [
			define_tool_with_invocation('encrypt_string', 'Encrypts', encrypt_params(),
				fn [mut kept] (inv &ToolInvocation) !string {
				kept.add(inv)
				inv.report_progress('encrypting')
				return 'HELLO'
			}),
		]
	}) or { panic(err) }
	client.event('external_tool.requested', '{"requestId":"r1","toolCallId":"t1","toolName":"encrypt_string","arguments":{}}')
	answer := mock.wait_request('session.tools.handlePendingToolCall', 'r1')
	assert any_str(answer, 'result') == 'HELLO'
	progress := mock.requests('session.tools.reportProgress')
	assert progress.len == 1
	assert any_str(progress[0], 'sessionId') == 's1'
	assert any_str(progress[0], 'requestId') == 'r1'
	assert any_str(progress[0], 'message') == 'encrypting'
	kept.first().report_progress('too late')
	settle()
	assert mock.requests('session.tools.reportProgress').len == 1
}

fn test_permission_requested_maps_kinds() {
	mut client, mut mock := new_mock_client()
	client.create_session(SessionConfig{
		on_permission_request: fn (req PermissionRequest) PermissionResponse {
			assert req.session_id == 's1'
			assert req.kind == 'custom-tool' && req.action == 'custom-tool'
			assert req.resource == 'encrypt_string'
			return match req.request_id {
				'p-approved' { PermissionResponse{
					kind: 'approved'
				} }
				'p-denied' { PermissionResponse{
					kind: 'denied-interactively-by-user'
				} }
				'p-rules' { PermissionResponse{
					kind: 'denied-by-rules'
				} }
				'p-bool' { PermissionResponse{
					approved: true
				} }
				'p-feedback' { PermissionResponse{
					kind:     permission_reject
					feedback: 'not today'
				} }
				'p-none' { PermissionResponse{
					kind: permission_no_result
				} }
				else { PermissionResponse{} }
			}
		}
	}) or { panic(err) }
	request := fn (id string, extra string) string {
		return '{"requestId":"${id}","permissionRequest":{"kind":"custom-tool","toolCallId":"tc","toolName":"encrypt_string","args":{}}${extra}}'
	}
	result_of := fn [mut mock] (id string) string {
		answer := mock.wait_request('session.permissions.handlePendingPermissionRequest', id)
		assert any_str(answer, 'sessionId') == 's1'
		return field(answer, 'result').json_str()
	}
	client.event('permission.requested', request('p-approved', ''))
	assert result_of('p-approved') == '{"kind":"approve-once"}'
	client.event('permission.requested', request('p-denied', ''))
	assert result_of('p-denied') == '{"kind":"reject"}'
	client.event('permission.requested', request('p-rules', ''))
	assert result_of('p-rules') == '{"kind":"reject"}'
	client.event('permission.requested', request('p-bool', ''))
	assert result_of('p-bool') == '{"kind":"approve-once"}'
	client.event('permission.requested', request('p-default', ''))
	assert result_of('p-default') == '{"kind":"reject"}'
	client.event('permission.requested', request('p-feedback', ''))
	assert result_of('p-feedback') == '{"kind":"reject","feedback":"not today"}'
	client.event('permission.requested', request('p-hook', ',"resolvedByHook":true'))
	client.event('permission.requested', request('p-none', ''))
	client.event('permission.requested', request('p-last', ''))
	result_of('p-last')
	settle()
	for answer in mock.requests('session.permissions.handlePendingPermissionRequest') {
		assert any_str(answer, 'requestId') !in ['p-hook', 'p-none']
	}

	// A failed delivery answers user-not-available.
	mut failing, mut failing_mock := new_mock_client()
	failing_mock.errors['session.permissions.handlePendingPermissionRequest'] = JsonRpcError{
		code:    -32603
		message: 'boom'
	}
	failing.create_session(SessionConfig{
		on_permission_request: approve_all
	}) or { panic(err) }
	failing.event('permission.requested', request('p-x', ''))
	for _ in 0 .. 1000 {
		if failing_mock.requests('session.permissions.handlePendingPermissionRequest').len >= 2 {
			break
		}
		time.sleep(5 * time.millisecond)
	}
	attempts := failing_mock.requests('session.permissions.handlePendingPermissionRequest')
	assert attempts.len == 2
	assert field(attempts[1], 'result').json_str() == '{"kind":"user-not-available"}'

	// Without a handler nothing is declared or answered.
	mut plain, mut plain_mock := new_mock_client()
	plain.create_session(SessionConfig{}) or { panic(err) }
	assert 'permissions' !in plain_mock.wait_request('session.create', '')
	plain.event('permission.requested', request('p-y', ''))
	settle()
	assert plain_mock.requests('session.permissions.handlePendingPermissionRequest').len == 0
}

fn test_elicitation_and_command_events() {
	mut client, mut mock := new_mock_client()
	mut ran := &Box{}
	client.create_session(SessionConfig{
		on_elicitation_request: fn (req ElicitationRequest) !ElicitationResult {
			if req.message == 'fail' {
				return error('no form')
			}
			assert req.request_id == 'el-1' && req.session_id == 's1'
			assert req.requested_schema.contains('"type":"object"')
			return ElicitationResult{
				action:  'accept'
				content: '{"name":"Ada"}'
			}
		}
		commands:               [
			CommandDefinition{
				name:        'deploy'
				description: 'Deploy it'
				handler:     fn [mut ran] (ctx CommandContext) ! {
					ran.add('${ctx.command}|${ctx.args}')
				}
			},
			CommandDefinition{
				name:        'broken'
				description: 'Fails'
				handler:     fn (ctx CommandContext) ! {
					return error('deploy failed')
				}
			},
		]
	}) or { panic(err) }
	create := mock.wait_request('session.create', '')
	interaction := field(create, 'interaction').as_map()
	assert field(interaction, 'requestElicitation').json_str() == 'true'
	assert field(interaction, 'commands').json_str() == '[{"name":"deploy","description":"Deploy it"},{"name":"broken","description":"Fails"}]'

	client.event('elicitation.requested', '{"requestId":"el-1","message":"Who?","requestedSchema":{"type":"object","properties":{"name":{"type":"string"}}}}')
	accepted := mock.wait_request('session.ui.handlePendingElicitation', 'el-1')
	assert any_str(accepted, 'sessionId') == 's1'
	assert field(accepted, 'result').json_str() == '{"action":"accept","content":{"name":"Ada"}}'
	client.event('elicitation.requested', '{"requestId":"el-2","message":"fail"}')
	assert field(mock.wait_request('session.ui.handlePendingElicitation', 'el-2'), 'result').json_str() == '{"action":"cancel"}'

	client.event('command.execute', '{"requestId":"c-1","command":"/deploy prod","commandName":"deploy","args":"prod"}')
	done := mock.wait_request('session.commands.handlePendingCommand', 'c-1')
	assert any_str(done, 'sessionId') == 's1'
	assert 'error' !in done
	assert ran.all() == ['/deploy prod|prod']
	client.event('command.execute', '{"requestId":"c-2","command":"/broken","commandName":"broken","args":""}')
	assert any_str(mock.wait_request('session.commands.handlePendingCommand', 'c-2'), 'error') == 'deploy failed'
	client.event('command.execute', '{"requestId":"c-3","command":"/nope","commandName":"nope","args":""}')
	assert any_str(mock.wait_request('session.commands.handlePendingCommand', 'c-3'), 'error') == 'Unknown command: nope'
}

fn test_mcp_oauth_required_answers_with_token() {
	mut client, mut mock := new_mock_client()
	client.create_session(SessionConfig{
		on_mcp_auth_request: fn (req McpAuthRequest) McpAuthResponse {
			assert req.auth_url == 'https://mcp.example.com'
			assert req.scopes == ['read', 'write']
			return McpAuthResponse{
				token: 'token-1'
			}
		}
	}) or { panic(err) }
	assert any_str(mock.wait_request('session.eventLog.registerInterest', ''), 'eventType') == 'mcp.oauth_required'
	client.event('mcp.oauth_required', '{"requestId":"o-1","serverName":"m","serverUrl":"https://mcp.example.com","reason":"initial","wwwAuthenticateParams":{"scope":"read write"}}')
	answer := mock.wait_request('session.mcp.oauth.handlePendingRequest', 'o-1')
	assert field(answer, 'result').json_str() == '{"kind":"token","accessToken":"token-1"}'
}

fn test_host_policy_pre_check() {
	mut client, mut mock := new_mock_client()
	mock.results['session.permissions.getCapabilities'] = '{"assistedApproval":true,"bypassPermissions":false,"hostPolicyPreCheck":true}'
	config := SessionConfig{
		host_policy_pre_check: HostPolicyPreCheckOptions{
			policy_revision: 7
			on_request:      fn (req HostPolicyPreCheckRequest) !HostPolicyPreCheckResult {
				assert req.request_id == 'h-1'
				assert req.permission_request == '{"kind":"read"}'
				return HostPolicyPreCheckResult{
					decision:        host_policy_approve
					policy_revision: req.policy_revision
				}
			}
		}
	}
	client.create_session(config) or { panic(err) }
	assert 'hostPolicyPreCheck' !in mock.wait_request('session.create', '')
	assert any_str(mock.wait_request('session.permissions.getCapabilities', ''), 'sessionId') == 's1'
	configure := mock.wait_request('session.permissions.configure', '')
	assert any_str(configure, 'sessionId') == 's1'
	assert field(configure, 'hostPolicyPreCheck').json_str() == '{"enabled":true,"policyRevision":7}'

	mut transport := client.transport
	transport.handle_incoming(IncomingMessage{
		id:     '7'
		method: 'hostPolicy.preCheck'
		params: '{"sessionId":"s1","requestId":"h-1","permissionRequest":{"kind":"read"},"promptRequest":{"kind":"read"},"policyRevision":7}'
	})
	assert mock.wait_reply('7').result == '{"decision":"approve","policyRevision":7}'
	transport.handle_incoming(IncomingMessage{
		id:     '8'
		method: 'hostPolicy.preCheck'
		params: '{"sessionId":"nope","requestId":"h-2","permissionRequest":{},"promptRequest":{},"policyRevision":7}'
	})
	unknown := mock.wait_reply('8')
	assert unknown.has_error
	assert unknown.error.code == -32600
	assert unknown.error.message == 'Host policy pre-check owner is unavailable'

	// Without the capability nothing is configured; a session without a
	// handler rejects pre-checks with -32600.
	mut other, mut other_mock := new_mock_client()
	other_mock.results['session.permissions.getCapabilities'] = '{"assistedApproval":true,"bypassPermissions":false}'
	other.create_session(config) or { panic(err) }
	other_mock.wait_request('session.permissions.getCapabilities', '')
	assert other_mock.requests('session.permissions.configure').len == 0
	mut plain, mut plain_mock := new_mock_client()
	plain.create_session(SessionConfig{}) or { panic(err) }
	mut plain_transport := plain.transport
	plain_transport.handle_incoming(IncomingMessage{
		id:     '9'
		method: 'hostPolicy.preCheck'
		params: '{"sessionId":"s1","requestId":"h-3","permissionRequest":{},"promptRequest":{},"policyRevision":1}'
	})
	rejected := plain_mock.wait_reply('9')
	assert rejected.error.code == -32600
	assert rejected.error.message == 'Host policy pre-check owner is unavailable'
}

fn test_extension_options_defer_tools_exit_plan_mode_catalog_and_occurred_at() {
	mut client, mut mock := new_mock_client()
	mock.results['commands.list'] = '{"commands":[{"name":"help","description":"Show help","kind":"builtin","allowDuringAgentExecution":true,"aliases":["h"],"input":{"hint":"topic"},"availableAtSessionStart":false}]}'
	mock.results['contextBoard.getConsolidationPrompt'] = '{"prompt":"Consolidate the board."}'
	mut servers := map[string]McpServerConfig{}
	servers['local'] = McpServerConfig{
		command:     'mcp-server'
		env:         {
			'TOKEN': 'x'
		}
		defer_tools: mcp_defer_tools_never
	}
	servers['remote'] = McpServerConfig{
		server_type: .http
		url:         'https://mcp.example.com'
		defer_tools: mcp_defer_tools_auto
	}
	servers['plain'] = McpServerConfig{
		command: 'other'
	}
	mut session := client.create_session(SessionConfig{
		extension_sources:      ExtensionSources{
			plugins: false
		}
		extension_paths:        ['ext/extension.mjs']
		mcp_servers:            servers
		exit_plan_mode_handler: fn (req ExitPlanModeRequest) ExitPlanModeResponse {
			return ExitPlanModeResponse{
				approved:        req.actions.len > 0
				selected_action: req.recommended_action
			}
		}
	}) or { panic(err) }
	create := mock.wait_request('session.create', '')
	assert field(create, 'extensionSources').json_str() == '{"plugins":false}'
	assert field(create, 'extensionPaths').json_str() == '["ext/extension.mjs"]'
	mcp := field(field(create, 'mcp').as_map(), 'servers').as_map()
	local := field(mcp, 'local').as_map()
	assert any_str(local, 'deferTools') == 'never'
	assert any_str(local, 'type') == 'stdio'
	assert field(local, 'env').json_str() == '{"TOKEN":"x"}'
	assert any_str(field(mcp, 'remote').as_map(), 'deferTools') == 'auto'
	assert 'deferTools' !in field(mcp, 'plain').as_map()
	assert field(field(create, 'interaction').as_map(), 'requestExitPlanMode').json_str() == 'true'
	assert 'extensions' !in create

	mut transport := client.transport
	transport.handle_incoming(IncomingMessage{
		id:     '5'
		method: 'exitPlanMode.request'
		params: '{"sessionId":"s1","summary":"Plan","actions":["interactive","autopilot"],"recommendedAction":"autopilot"}'
	})
	assert mock.wait_reply('5').result == '{"approved":true,"selectedAction":"autopilot"}'

	client.resume_session_with(ResumeSessionOptions{
		session_id: 's2'
		config:     SessionConfig{
			extension_paths: []string{}
		}
	}) or { panic(err) }
	resumed := mock.wait_request('session.resume', '')
	assert field(resumed, 'extensionPaths').json_str() == '[]'
	assert 'extensionSources' !in resumed
	assert 'extensionPaths' !in build_session_params(SessionConfig{})

	catalog := client.list_commands(RuntimeCommandCatalogRequest{
		include_unavailable: true
	}) or { panic(err) }
	first_list := mock.requests('commands.list')[0]
	assert first_list.len == 1
	assert field(first_list, 'includeUnavailable').json_str() == 'true'
	assert catalog.commands.len == 1
	help := catalog.commands[0]
	assert help.name == 'help' && help.kind == 'builtin' && help.allow_during_agent_execution
	assert help.aliases == ['h']
	input := help.input or { panic('no input') }
	assert input.hint == 'topic'
	start := help.available_at_session_start or { panic('no flag') }
	assert !start
	client.list_commands(RuntimeCommandCatalogRequest{}) or { panic(err) }
	assert mock.requests('commands.list')[1].len == 0
	assert client.get_context_board_consolidation_prompt() or { panic(err) } == 'Consolidate the board.'

	mut seen := &Box{}
	session.on(fn [mut seen] (ev SessionEvent) {
		seen.add('${ev.event_type}|${ev.timestamp}|${ev.occurred_at}')
	})
	client.dispatcher.handle_notification('session.event', '{"sessionId":"s1","event":{"type":"assistant.message","data":{"content":"hi"},"id":"e1","timestamp":"2026-11-25T10:00:05.000Z","occurredAt":"2026-11-25T10:00:01.000Z"}}')
	client.event('tool.execution_progress', '{"toolCallId":"t1","progressMessage":"encrypting"}')
	assert seen.all() == ['assistant.message|2026-11-25T10:00:05.000Z|2026-11-25T10:00:01.000Z',
		'tool.execution_progress|2026-11-25T10:00:00.000Z|']
}

fn test_protocol4_permission_and_configure_shapes() {
	assert permission_result_json(PermissionResponse{}) == '{"kind":"reject"}'
	assert permission_result_json(approve_all(PermissionRequest{})) == '{"kind":"approve-once"}'
	assert permission_result_json(deny_all(PermissionRequest{})) == '{"kind":"reject"}'
	assert permission_result_json(PermissionResponse{
		kind:  permission_approve_for_session
		extra: '{"approval":{"kind":"custom-tool","toolName":"t"}}'
	}) == '{"approval":{"kind":"custom-tool","toolName":"t"},"kind":"approve-for-session"}'
	assert PermissionsConfigureParams{
		approve_all_read_permission_requests: true
	}.to_json() == '{"approveAllReadPermissionRequests":true}'
	capabilities := parse_permissions_capabilities('{"assistedApproval":true,"bypassPermissions":true}')
	assert capabilities.assisted_approval
	if _ := capabilities.host_policy_pre_check {
		assert false, 'host_policy_pre_check must be none when absent'
	}
}