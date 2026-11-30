# frozen_string_literal: true

# Copyright (c) Microsoft Corporation. All rights reserved.

# Conformance client for the Ruby SDK: implements every scenario in
# test/conformance/README.md with the SDK's public API, and doubles as an end-to-end usage
# example (custom tool, permission handler, tool progress, ask_user).
#
# Run it through the runner from the ruby/ directory:
#   node ../test/conformance/run.mjs --scenario all -- bash conformance/client.sh

require "json"
require "copilot"

MODEL = "claude-sonnet-4.5"
TOOL_PROMPT = "Use encrypt_string to encrypt this string: Hello"
ASK_USER_PROMPT = "Ask me to choose between 'Option A' and 'Option B' using the ask_user tool. " \
                  "Wait for my response before continuing."
SCENARIOS = %w[tools permission-reject tool-progress ask-user].freeze

def run_scenario(scenario, result)
  cli_path = ENV.fetch("COPILOT_CLI_PATH")
  work_dir = ENV.fetch("CONFORMANCE_WORK_DIR")
  # Report our own timeout before the runner's per-scenario limit kills us.
  wait_seconds = [10.0, ENV.fetch("CONFORMANCE_TIMEOUT_SECONDS", "180").to_f - 20.0].max

  encrypt_string = Copilot.define_tool(
    name: "encrypt_string",
    description: "Encrypts a string",
    parameters: {
      type: "object",
      properties: { input: { type: "string", description: "String to encrypt" } },
      required: ["input"],
    }
  ) do |args, invocation|
    result["toolCalls"] << { "name" => invocation.tool_name, "arguments" => args }
    # Best-effort: never raises, also on runtimes without session.tools.reportProgress.
    invocation.report_progress("encrypting") if scenario == "tool-progress"
    "HELLO"
  end

  on_permission_request = lambda do |request, _context|
    result["permissionRequests"] << { "kind" => request.kind }
    kind = scenario == "permission-reject" ? Copilot::PermissionKind::REJECT : Copilot::PermissionKind::APPROVE_ONCE
    Copilot::PermissionRequestResult.new(kind: kind)
  end

  # Spawn the CLI over stdio; it inherits this process's environment (the runner's proxy
  # settings, fake tokens and isolated COPILOT_HOME), so no token is configured.
  client = Copilot::CopilotClient.new(cli_path: cli_path, cwd: work_dir)
  client.start
  begin
    options = { model: MODEL, working_directory: work_dir, on_permission_request: on_permission_request }
    if scenario == "ask-user"
      options[:on_user_input_request] = lambda do |request, _context|
        result["userInputRequests"] << { "question" => request.question }
        Copilot::UserInputResponse.new(answer: "Option A", was_freeform: false)
      end
    else
      options[:tools] = [encrypt_string]
    end
    session = client.create_session(**options)

    lock = Mutex.new
    idle = ConditionVariable.new
    sent = false
    done = false
    last_message = ""
    session.on do |event|
      next if event.agent_id && !event.agent_id.to_s.empty? # sub-agent events never end the main turn

      lock.synchronize do
        case event.type
        when Copilot::SessionEventType::ASSISTANT_MESSAGE
          last_message = event.data["content"].to_s
        when Copilot::SessionEventType::TOOL_EXECUTION_PROGRESS
          result["progressMessages"] << event.data["progressMessage"]
        when Copilot::SessionEventType::SESSION_ERROR
          result["error"] ||= "session.error: #{event.data['message']}"
        when Copilot::SessionEventType::SESSION_IDLE
          if sent
            done = true
            idle.signal
          end
        end
      end
    end

    lock.synchronize { sent = true }
    session.send(prompt: scenario == "ask-user" ? ASK_USER_PROMPT : TOOL_PROMPT)
    lock.synchronize do
      deadline = Time.now + wait_seconds
      until done
        remaining = deadline - Time.now
        break if remaining <= 0

        idle.wait(lock, remaining)
      end
      result["error"] ||= "timed out after #{wait_seconds.round}s waiting for session.idle" unless done
      result["finalMessage"] = last_message
    end
    session.destroy
  ensure
    client.stop
  end
end

scenario = ENV.fetch("CONFORMANCE_SCENARIO", "")
result = {
  "scenario" => scenario,
  "toolCalls" => [],
  "permissionRequests" => [],
  "progressMessages" => [],
  "userInputRequests" => [],
  "finalMessage" => "",
  "error" => nil,
}
if SCENARIOS.include?(scenario)
  begin
    run_scenario(scenario, result)
  rescue StandardError => e
    warn e.full_message
    result["error"] ||= "#{e.class}: #{e.message}"
  end
else
  result["error"] = "unknown scenario #{scenario.inspect}; expected one of #{SCENARIOS.join(', ')}"
end
$stdout.puts("CONFORMANCE_RESULT #{JSON.generate(result)}")
$stdout.flush
