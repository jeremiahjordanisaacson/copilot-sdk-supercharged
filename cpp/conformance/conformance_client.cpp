/*---------------------------------------------------------------------------------------------
 *  Copyright (c) Microsoft Corporation. All rights reserved.
 *--------------------------------------------------------------------------------------------*/

// Real-CLI conformance client for the C++ SDK (see test/conformance/README.md and
// conformance/README.md). It uses only the public SDK API, so it doubles as a usage example
// for custom tools, permission decisions, tool progress and user input.
//
// Inputs (environment): CONFORMANCE_SCENARIO, CONFORMANCE_WORK_DIR, COPILOT_CLI_PATH (honored
// by CopilotClient), CONFORMANCE_TIMEOUT_SECONDS (optional).
// Output: exactly one stdout line "CONFORMANCE_RESULT <json>".

#include "copilot/client.h"

#include <algorithm>
#include <chrono>
#include <condition_variable>
#include <cstdlib>
#include <iostream>
#include <mutex>
#include <string>

using nlohmann::json;

namespace {

const char* const kModel = "claude-sonnet-4.5";
const char* const kToolName = "encrypt_string";
const char* const kToolDescription = "Encrypts a string";
const char* const kToolResult = "HELLO";
const char* const kToolPrompt = "Use encrypt_string to encrypt this string: Hello";
const char* const kProgressMessage = "encrypting";
const char* const kAskUserPrompt =
    "Ask me to choose between 'Option A' and 'Option B' using the ask_user tool. "
    "Wait for my response before continuing.";
const char* const kAskUserAnswer = "Option A";

std::string env(const char* name) {
    const char* value = std::getenv(name);
    return value ? std::string(value) : std::string();
}

bool isKnownScenario(const std::string& scenario) {
    return scenario == "tools" || scenario == "permission-reject" || scenario == "tool-progress" ||
           scenario == "ask-user";
}

void run(const std::string& scenario, json& result, std::mutex& resultMutex) {
    const std::string workDir = env("CONFORMANCE_WORK_DIR");
    int timeoutSeconds = 180;
    if (!env("CONFORMANCE_TIMEOUT_SECONDS").empty()) {
        timeoutSeconds = std::atoi(env("CONFORMANCE_TIMEOUT_SECONDS").c_str());
    }
    // Report our own timeout before the runner's per-scenario limit kills us.
    const int waitSeconds = std::max(10, timeoutSeconds - 20);

    // The client spawns COPILOT_CLI_PATH over stdio and the CLI inherits this process's
    // environment (the runner's proxy settings, fake tokens and isolated COPILOT_HOME).
    copilot::CopilotClientOptions options;
    options.cwd = workDir;
    copilot::CopilotClient client(options);
    client.start();

    copilot::SessionConfig config;
    config.model = kModel;
    config.workingDirectory = workDir;
    config.onPermissionRequest = [&](const copilot::PermissionRequest& request, const std::string&) {
        {
            std::lock_guard<std::mutex> lock(resultMutex);
            result["permissionRequests"].push_back({{"kind", request.kind}});
        }
        return copilot::PermissionRequestResult{scenario == "permission-reject"
                                                    ? copilot::PermissionResultKind::Reject
                                                    : copilot::PermissionResultKind::ApproveOnce};
    };
    if (scenario == "ask-user") {
        config.onUserInputRequest = [&](const copilot::UserInputRequest& request, const std::string&) {
            {
                std::lock_guard<std::mutex> lock(resultMutex);
                result["userInputRequests"].push_back({{"question", request.question}});
            }
            copilot::UserInputResponse response;
            response.answer = kAskUserAnswer;
            response.wasFreeform = false;
            return response;
        };
    } else {
        copilot::Tool tool;
        tool.name = kToolName;
        tool.description = kToolDescription;
        tool.parameters = json{
            {"type", "object"},
            {"properties", {{"input", {{"type", "string"}, {"description", "String to encrypt"}}}}},
            {"required", json::array({"input"})},
        };
        tool.handler = [&](const json& arguments, const copilot::ToolInvocation& invocation) {
            {
                std::lock_guard<std::mutex> lock(resultMutex);
                result["toolCalls"].push_back({{"name", invocation.toolName}, {"arguments", arguments}});
            }
            if (scenario == "tool-progress") {
                // Best-effort: never fails the call, even on runtimes without the method.
                invocation.reportProgress(kProgressMessage);
            }
            copilot::ToolResultObject toolResult;
            toolResult.textResultForLlm = kToolResult;
            toolResult.resultType = "success";
            return toolResult;
        };
        config.tools = {tool};
    }

    auto session = client.createSession(config);

    std::mutex eventMutex;
    std::condition_variable idleChanged;
    bool idle = false;
    std::string lastMessage;
    session->on([&](const copilot::SessionEvent& event) {
        if (event.agentId && !event.agentId->empty()) return; // sub-agent events never end the main turn
        std::lock_guard<std::mutex> lock(eventMutex);
        if (event.type == "assistant.message") {
            if (event.data.contains("content") && event.data["content"].is_string()) {
                lastMessage = event.data["content"].get<std::string>();
            }
        } else if (event.type == "tool.execution_progress") {
            if (event.data.contains("progressMessage") && event.data["progressMessage"].is_string()) {
                std::lock_guard<std::mutex> resultLock(resultMutex);
                result["progressMessages"].push_back(event.data["progressMessage"]);
            }
        } else if (event.type == "session.error") {
            std::lock_guard<std::mutex> resultLock(resultMutex);
            if (result["error"].is_null()) {
                const std::string message = event.data.contains("message") && event.data["message"].is_string()
                                                ? event.data["message"].get<std::string>()
                                                : std::string("unknown error");
                result["error"] = "session.error: " + message;
            }
        } else if (event.type == "session.idle") {
            idle = true;
            idleChanged.notify_all();
        }
    });

    copilot::MessageOptions message;
    message.prompt = scenario == "ask-user" ? kAskUserPrompt : kToolPrompt;
    session->send(message);

    {
        std::unique_lock<std::mutex> lock(eventMutex);
        if (!idleChanged.wait_for(lock, std::chrono::seconds(waitSeconds), [&] { return idle; })) {
            std::lock_guard<std::mutex> resultLock(resultMutex);
            if (result["error"].is_null()) {
                result["error"] = "timed out after " + std::to_string(waitSeconds) + "s waiting for session.idle";
            }
        }
        std::lock_guard<std::mutex> resultLock(resultMutex);
        result["finalMessage"] = lastMessage;
    }

    // stop() detaches every session and terminates the CLI.
    client.stop();
}

} // namespace

int main() {
    const std::string scenario = env("CONFORMANCE_SCENARIO");
    std::mutex resultMutex;
    json result = {
        {"scenario", scenario},
        {"toolCalls", json::array()},
        {"permissionRequests", json::array()},
        {"progressMessages", json::array()},
        {"userInputRequests", json::array()},
        {"finalMessage", ""},
        {"error", nullptr},
    };

    if (!isKnownScenario(scenario)) {
        result["error"] = "unknown scenario '" + scenario + "'; expected tools, permission-reject, tool-progress or ask-user";
    } else {
        try {
            run(scenario, result, resultMutex);
        } catch (const std::exception& e) {
            std::cerr << "conformance client failed: " << e.what() << std::endl;
            std::lock_guard<std::mutex> lock(resultMutex);
            if (result["error"].is_null()) result["error"] = std::string("exception: ") + e.what();
        }
    }

    std::lock_guard<std::mutex> lock(resultMutex);
    std::cout << "CONFORMANCE_RESULT " << result.dump() << std::endl;
    return 0;
}
