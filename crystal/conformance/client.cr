# Copyright (c) Microsoft Corporation. All rights reserved.

# Protocol conformance client for the Crystal SDK. It implements the scenarios
# of test/conformance/README.md with the SDK's public API only, so it doubles
# as a usage example: a custom tool with a handler, a permission handler, tool
# progress and an ask_user handler on the protocol 4 event path.
#
# Build: bash conformance/build.sh    Run: see conformance/README.md

require "json"
require "../src/copilot_sdk"

MODEL            = "claude-sonnet-4.5"
TOOL_NAME        = "encrypt_string"
TOOL_DESCRIPTION = "Encrypts a string"
TOOL_PARAMETERS  = JSON.parse(%({"type":"object","properties":{"input":{"type":"string","description":"String to encrypt"}},"required":["input"]}))
TOOL_PROMPT      = "Use encrypt_string to encrypt this string: Hello"
PROGRESS_MESSAGE = "encrypting"
ASK_USER_PROMPT  = "Ask me to choose between 'Option A' and 'Option B' using the ask_user tool. Wait for my response before continuing."
ASK_USER_ANSWER  = "Option A"
SCENARIOS        = %w(tools permission-reject tool-progress ask-user)

# What the client saw, printed as the single CONFORMANCE_RESULT line.
class ConformanceResult
  getter scenario : String
  getter tool_calls = [] of JSON::Any
  getter permission_requests = [] of String
  getter progress_messages = [] of String
  getter user_input_requests = [] of String
  property final_message = ""
  property error : String? = nil

  def initialize(@scenario : String)
  end

  def to_line : String
    json = JSON.build do |builder|
      builder.object do
        builder.field "scenario", @scenario
        builder.field "toolCalls", @tool_calls
        builder.field "permissionRequests" do
          builder.array { @permission_requests.each { |kind| builder.object { builder.field "kind", kind } } }
        end
        builder.field "progressMessages", @progress_messages
        builder.field "userInputRequests" do
          builder.array { @user_input_requests.each { |question| builder.object { builder.field "question", question } } }
        end
        builder.field "finalMessage", @final_message
        builder.field "error", @error
      end
    end
    "CONFORMANCE_RESULT #{json}"
  end
end

def run_scenario(scenario : String, result : ConformanceResult) : Nil
  work_dir = ENV["CONFORMANCE_WORK_DIR"]
  # Report a timeout before the runner's per-scenario limit kills the process.
  wait_seconds = {(ENV["CONFORMANCE_TIMEOUT_SECONDS"]?.try(&.to_i?) || 180) - 20, 10}.max

  encrypt_string = CopilotSDK::ToolDefinition.new(TOOL_NAME, TOOL_DESCRIPTION, TOOL_PARAMETERS,
    handler: ->(arguments : JSON::Any, invocation : CopilotSDK::ToolInvocation) {
      result.tool_calls << JSON::Any.new({"name" => JSON::Any.new(invocation.tool_name), "arguments" => arguments})
      # Best-effort: runtimes without session.tools.reportProgress never fail the call.
      invocation.report_progress(PROGRESS_MESSAGE) if scenario == "tool-progress"
      JSON::Any.new(arguments["input"].as_s.upcase)
    })

  on_permission_request = ->(request : CopilotSDK::PermissionRequest, _session_id : String) {
    result.permission_requests << (request.kind || "")
    if scenario == "permission-reject"
      CopilotSDK::PermissionRequestResult.reject
    else
      CopilotSDK::PermissionRequestResult.approve_once
    end
  }

  on_user_input_request = ->(request : CopilotSDK::UserInputRequest) {
    result.user_input_requests << request.question
    CopilotSDK::UserInputResponse.new(ASK_USER_ANSWER, false)
  }

  # Spawns the CLI at COPILOT_CLI_PATH over stdio; it inherits this process's
  # environment. The generous timeout covers the CLI's first start, which
  # unpacks its runtime package.
  client = CopilotSDK::CopilotClient.new(CopilotSDK::CopilotClientOptions.new(
    mode: CopilotSDK::ClientMode::CODING_AGENT, request_timeout: 120))
  client.start
  begin
    config = CopilotSDK::SessionConfig.new(model: MODEL, working_directory: work_dir,
      on_permission_request: on_permission_request)
    if scenario == "ask-user"
      config.on_user_input_request = on_user_input_request
    else
      config.tools = [encrypt_string]
    end
    session = client.create_session(config)

    idle = Channel(Nil).new(1)
    sent = false
    session.on do |event|
      agent_id = event.agent_id
      next unless agent_id.nil? || agent_id.empty? # sub-agent events never end the turn
      case event.type
      when "assistant.message"
        result.final_message = event.data.try(&.["content"]?).try(&.as_s?) || ""
      when CopilotSDK::SessionEventTypes::TOOL_EXECUTION_PROGRESS
        if progress = CopilotSDK::ToolExecutionProgressData.from_event(event)
          result.progress_messages << progress.progress_message
        end
      when "session.error"
        result.error ||= "session.error: #{event.data.try(&.["message"]?).try(&.as_s?)}"
      when "session.idle"
        if sent
          select
          when idle.send(nil)
          else
          end
        end
      end
    end

    sent = true
    session.send(CopilotSDK::MessageOptions.new(prompt: scenario == "ask-user" ? ASK_USER_PROMPT : TOOL_PROMPT))
    select
    when idle.receive
    when timeout(wait_seconds.seconds)
      result.error ||= "timed out after #{wait_seconds}s waiting for session.idle"
    end
    session.destroy
  ensure
    client.stop
  end
end

scenario = ENV["CONFORMANCE_SCENARIO"]? || ""
result = ConformanceResult.new(scenario)
if SCENARIOS.includes?(scenario)
  begin
    run_scenario(scenario, result)
  rescue ex
    STDERR.puts ex.inspect_with_backtrace
    result.error ||= "#{ex.class.name}: #{ex.message}"
  end
else
  result.error = "unknown scenario #{scenario.inspect}; expected one of #{SCENARIOS.join(", ")}"
end
STDOUT.puts result.to_line
STDOUT.flush
exit 0
