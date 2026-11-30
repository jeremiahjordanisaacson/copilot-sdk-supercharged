// Real-CLI conformance client for the Copilot V SDK.
//
// It uses only the public SDK API (it doubles as a usage example of custom
// tools, tool progress, permission handlers and ask_user answers) and
// implements every scenario of test/conformance/README.md. Build it once with
// `bash conformance/build.sh`, then run it through the shared runner from
// `vlang/`:
//
//     node ../test/conformance/run.mjs --scenario all -- bash conformance/client.sh
//
// It prints exactly one `CONFORMANCE_RESULT <json>` line on stdout.
module main

import copilot
import math
import os
import sync
import time
import x.json2

const model = 'claude-sonnet-4.5'
const tool_name = 'encrypt_string'
const tool_description = 'Encrypts a string'
const tool_result = 'HELLO'
const tool_prompt = 'Use encrypt_string to encrypt this string: Hello'
const progress_message = 'encrypting'
const ask_user_prompt = "Ask me to choose between 'Option A' and 'Option B' using the ask_user tool. Wait for my response before continuing."
const ask_user_answer = 'Option A'
const scenarios = ['tools', 'permission-reject', 'tool-progress', 'ask-user']

// Recorder holds the CONFORMANCE_RESULT fields. SDK handlers run on worker
// threads and event handlers on the reader thread, so every access holds `mu`.
@[heap]
struct Recorder {
	scenario string
mut:
	mu                  &sync.Mutex = sync.new_mutex()
	tool_calls          []string // raw JSON objects
	permission_requests []string
	progress_messages   []string
	user_input_requests []string
	final_message       string
	error               string
	has_error           bool
	sent                bool
	idle                chan bool
}

// fail records the first error only.
fn (mut r Recorder) fail(message string) {
	r.mu.lock()
	if !r.has_error {
		r.has_error = true
		r.error = message
	}
	r.mu.unlock()
}

// on_event observes one session event.
fn (mut r Recorder) on_event(ev copilot.SessionEvent) {
	// Sub-agent events never end the main turn.
	if ev.agent_id.len > 0 {
		return
	}
	data := decode_object(ev.raw_data)
	r.mu.lock()
	defer {
		r.mu.unlock()
	}
	match ev.event_type {
		'assistant.message' {
			r.final_message = text(data, 'content')
		}
		'tool.execution_progress' {
			r.progress_messages << text(data, 'progressMessage')
		}
		'session.error' {
			if !r.has_error {
				r.has_error = true
				r.error = 'session.error: ${text(data, 'message')}'
			}
		}
		'session.idle' {
			if r.sent {
				select {
					r.idle <- true {}
					else {}
				}
			}
		}
		else {}
	}
}

fn (mut r Recorder) to_json() string {
	r.mu.lock()
	defer {
		r.mu.unlock()
	}
	progress := r.progress_messages.map(copilot.json_str(it))
	error_json := if r.has_error { copilot.json_str(r.error) } else { 'null' }
	return '{"scenario":${copilot.json_str(r.scenario)},"toolCalls":[${r.tool_calls.join(',')}],' +
		'"permissionRequests":[${r.permission_requests.join(',')}],' +
		'"progressMessages":[${progress.join(',')}],' +
		'"userInputRequests":[${r.user_input_requests.join(',')}],' +
		'"finalMessage":${copilot.json_str(r.final_message)},"error":${error_json}}'
}

fn decode_object(raw string) map[string]json2.Any {
	value := json2.decode[json2.Any](raw) or { return map[string]json2.Any{} }
	if value is map[string]json2.Any {
		return value
	}
	return map[string]json2.Any{}
}

fn text(obj map[string]json2.Any, key string) string {
	value := obj[key] or { return '' }
	if value is string {
		return value
	}
	return ''
}

fn run(mut rec Recorder) ! {
	work_dir := os.getenv('CONFORMANCE_WORK_DIR')
	// Report our own timeout before the runner's per-scenario limit kills us.
	limit := os.getenv_opt('CONFORMANCE_TIMEOUT_SECONDS') or { '180' }.f64()
	wait_ms := i64(math.max(10.0, limit - 20.0) * 1000)

	// The SDK spawns COPILOT_CLI_PATH over stdio with the inherited environment
	// (the runner's proxy settings and isolated homes); it has no process cwd
	// option, so run it from the work directory.
	os.chdir(work_dir)!
	mut client := copilot.new_client(copilot.CopilotClientOptions{})
	client.start()!
	defer {
		client.stop() or {}
	}

	mut config := copilot.SessionConfig{
		model:                 model
		working_directory:     work_dir
		on_permission_request: fn [mut rec] (request copilot.PermissionRequest) copilot.PermissionResponse {
			rec.mu.lock()
			rec.permission_requests << '{"kind":${copilot.json_str(request.kind)}}'
			rec.mu.unlock()
			if rec.scenario == 'permission-reject' {
				return copilot.PermissionResponse{
					kind: copilot.permission_reject
				}
			}
			return copilot.PermissionResponse{
				kind: copilot.permission_approve_once
			}
		}
	}
	if rec.scenario == 'ask-user' {
		config.on_user_input_request = fn [mut rec] (request copilot.UserInputRequest) copilot.UserInputResponse {
			rec.mu.lock()
			rec.user_input_requests << '{"question":${copilot.json_str(request.question)}}'
			rec.mu.unlock()
			return copilot.UserInputResponse{
				answer:       ask_user_answer
				was_freeform: false
			}
		}
	} else {
		mut params := map[string]copilot.ToolParam{}
		params['input'] = copilot.ToolParam{
			param_type:  'string'
			description: 'String to encrypt'
			required:    true
		}
		config.tools = [
			copilot.define_tool_with_invocation(tool_name, tool_description, params, fn [mut rec] (inv &copilot.ToolInvocation) !string {
				rec.mu.lock()
				rec.tool_calls << '{"name":${copilot.json_str(inv.tool_name)},"arguments":${inv.arguments}}'
				rec.mu.unlock()
				if rec.scenario == 'tool-progress' {
					inv.report_progress(progress_message) // best-effort on older runtimes
				}
				return tool_result
			}),
		]
	}

	mut session := client.create_session(config)!
	session.on(fn [mut rec] (ev copilot.SessionEvent) {
		rec.on_event(ev)
	})
	rec.mu.lock()
	rec.sent = true
	rec.mu.unlock()
	session.send(copilot.SendOptions{
		prompt: if rec.scenario == 'ask-user' { ask_user_prompt } else { tool_prompt }
	})!
	select {
		_ := <-rec.idle {}
		time.Duration(wait_ms * time.millisecond) {
			rec.fail('timed out after ${wait_ms / 1000}s waiting for session.idle')
		}
	}
	session.disconnect()!
}

fn main() {
	scenario := os.getenv('CONFORMANCE_SCENARIO')
	mut rec := &Recorder{
		scenario: scenario
		idle:     chan bool{cap: 1}
	}
	if scenario !in scenarios {
		rec.fail("unknown scenario '${scenario}'; expected one of tools, permission-reject, tool-progress, ask-user")
	} else {
		run(mut rec) or {
			eprintln(err.msg())
			rec.fail(err.msg())
		}
	}
	println('CONFORMANCE_RESULT ${rec.to_json()}')
	flush_stdout()
}
