/*---------------------------------------------------------------------------------------------
 *  Copyright (c) Microsoft Corporation. All rights reserved.
 *--------------------------------------------------------------------------------------------*/

// Unit tests for the SDK protocol 4 event dispatch and the v3.2 features. Each test drives
// the public API against tests/fake_cli.cpp, a scripted stand-in for the Copilot CLI that
// records every JSON-RPC message the SDK sends.
//
// Usage: copilot_unit_tests <path-to-copilot_fake_cli>

#include "copilot/client.h"

#include <atomic>
#include <chrono>
#include <condition_variable>
#include <cstdlib>
#include <functional>
#include <iostream>
#include <memory>
#include <mutex>
#include <set>
#include <stdexcept>
#include <string>
#include <thread>
#include <vector>

using nlohmann::json;
using namespace copilot;

namespace {

std::string g_fakeCliPath;
std::string g_currentTest;
int g_failures = 0;
std::mutex g_reportMutex;

void fail(const std::string& what, int line) {
    std::lock_guard<std::mutex> lock(g_reportMutex);
    ++g_failures;
    std::cerr << "  FAILED [" << g_currentTest << "] line " << line << ": " << what << "\n";
}

#define CHECK(cond)                                    \
    do {                                               \
        if (!(cond)) fail("CHECK(" #cond ")", __LINE__); \
    } while (0)

#define CHECK_EQ(actual, expected)                                                       \
    do {                                                                                 \
        const json actualJson = (actual);                                                \
        const json expectedJson = (expected);                                            \
        if (actualJson != expectedJson) {                                                \
            fail(std::string(#actual) + " == " + expectedJson.dump() + ", got " + actualJson.dump(), \
                 __LINE__);                                                              \
        }                                                                                \
    } while (0)

// ----------------------------------------------------------------------------
// Fake CLI helpers
// ----------------------------------------------------------------------------

std::unique_ptr<CopilotClient> startClient() {
    CopilotClientOptions options;
    options.cliPath = g_fakeCliPath;
    auto client = std::make_unique<CopilotClient>(options);
    client->start();
    return client;
}

/// Everything the SDK sent to the fake CLI so far.
json receivedLog(CopilotClient& client) {
    return client.getSessionMetadata("log")["received"];
}

std::vector<json> requestsFor(const json& log, const std::string& method) {
    std::vector<json> found;
    for (const auto& message : log) {
        if (message.value("method", "") == method) found.push_back(message);
    }
    return found;
}

std::vector<json> answersFor(const json& log, const std::string& method, const std::string& requestId) {
    std::vector<json> found;
    for (const auto& message : requestsFor(log, method)) {
        if (message["params"].value("requestId", "") == requestId) found.push_back(message);
    }
    return found;
}

/// The SDK's response to the fake CLI's server request `serverRequestId` ("srv-N"), or null.
json responseTo(const json& log, const std::string& serverRequestId) {
    for (const auto& message : log) {
        if (!message.contains("method") && message.value("id", "") == serverRequestId) return message;
    }
    return nullptr;
}

json waitFor(CopilotClient& client, const std::function<bool(const json&)>& done, int timeoutMs = 10000) {
    const auto deadline = std::chrono::steady_clock::now() + std::chrono::milliseconds(timeoutMs);
    json log;
    for (;;) {
        log = receivedLog(client);
        if (done(log)) return log;
        if (std::chrono::steady_clock::now() > deadline) break;
        std::this_thread::sleep_for(std::chrono::milliseconds(20));
    }
    fail("timed out waiting for the expected messages", __LINE__);
    return log;
}

/// Gives a wrongly dispatched handler time to answer before checking for silence.
json settle(CopilotClient& client) {
    std::this_thread::sleep_for(std::chrono::milliseconds(300));
    return receivedLog(client);
}

void runScript(CopilotSession& session, const json& steps) {
    MessageOptions options;
    options.prompt = json{{"steps", steps}}.dump();
    session.send(options);
}

json emit(const std::string& type, const json& data) {
    return {{"emit", {{"type", type}, {"data", data}}}};
}

json toolRequest(const std::string& requestId, const std::string& toolName, const json& arguments,
                 const std::string& sessionId) {
    return emit("external_tool.requested", {{"requestId", requestId},
                                            {"sessionId", sessionId},
                                            {"toolCallId", "call-" + requestId},
                                            {"toolName", toolName},
                                            {"arguments", arguments}});
}

ToolResultObject textResult(const std::string& text) {
    ToolResultObject result;
    result.textResultForLlm = text;
    return result;
}

PermissionHandler approveAll() {
    return [](const PermissionRequest&, const std::string&) {
        return PermissionRequestResult{PermissionResultKind::ApproveOnce};
    };
}

// ----------------------------------------------------------------------------
// Tests
// ----------------------------------------------------------------------------

void testToolEventIsAnsweredWithResult() {
    auto client = startClient();
    std::shared_ptr<CopilotSession> sessionRef;

    SessionConfig config;
    Tool echo;
    echo.name = "echo";
    echo.description = "Echoes its input";
    echo.parameters = json{{"type", "object"}, {"properties", {{"text", {{"type", "string"}}}}}};
    echo.handler = [](const json& args, const ToolInvocation& invocation) {
        return textResult("echo:" + args.value("text", "") + ":" + invocation.requestId + ":" +
                          invocation.toolCallId + ":" + invocation.sessionId);
    };
    Tool reentrant;
    reentrant.name = "reentrant";
    // Calls back into the SDK: this deadlocks if handlers run on the reader thread.
    reentrant.handler = [&sessionRef](const json&, const ToolInvocation&) {
        json metadata = sessionRef->getMetadata();
        return textResult(metadata.contains("received") ? "reentrant-ok" : "reentrant-bad");
    };
    Tool declaredOnly;
    declaredOnly.name = "declared_only";
    config.tools = {echo, reentrant, declaredOnly};
    config.onPermissionRequest = approveAll();
    sessionRef = client->createSession(config);
    const std::string sid = sessionRef->sessionId;

    runScript(*sessionRef, json::array({toolRequest("req-1", "echo", {{"text", "hi"}}, sid),
                                        toolRequest("req-2", "reentrant", json::object(), sid)}));
    json log = waitFor(*client, [](const json& l) {
        return !answersFor(l, "session.tools.handlePendingToolCall", "req-1").empty() &&
               !answersFor(l, "session.tools.handlePendingToolCall", "req-2").empty();
    });

    auto answers = answersFor(log, "session.tools.handlePendingToolCall", "req-1");
    CHECK_EQ(answers.size(), 1);
    if (!answers.empty()) {
        const json& params = answers[0]["params"];
        CHECK_EQ(params["sessionId"], sid);
        CHECK_EQ(params["result"]["textResultForLlm"], "echo:hi:req-1:call-req-1:" + sid);
        CHECK_EQ(params["result"]["resultType"], "success");
        CHECK(!params.contains("error"));
    }
    answers = answersFor(log, "session.tools.handlePendingToolCall", "req-2");
    if (!answers.empty()) CHECK_EQ(answers[0]["params"]["result"]["textResultForLlm"], "reentrant-ok");

    auto creates = requestsFor(log, "session.create");
    CHECK_EQ(creates.size(), 1);
    if (!creates.empty()) {
        const json& params = creates[0]["params"];
        const json& definitions = params["tools"]["definitions"];
        CHECK_EQ(definitions[0]["name"], "echo");
        CHECK_EQ(definitions[0]["description"], "Echoes its input");
        CHECK_EQ(definitions[0]["hasHandler"], true);
        CHECK_EQ(definitions[2]["hasHandler"], false);
        CHECK_EQ(params["permissions"]["request"], true);
        CHECK(!params.contains("hostPolicyPreCheck"));
        CHECK(!params.contains("extensionSources"));
        CHECK(!params.contains("extensionPaths"));
    }
}

void testToolErrorsAndIgnoredRequests() {
    auto client = startClient();
    SessionConfig config;
    Tool echo;
    echo.name = "echo";
    echo.handler = [](const json&, const ToolInvocation&) { return textResult("ok"); };
    Tool failing;
    failing.name = "fail";
    failing.handler = [](const json&, const ToolInvocation&) -> ToolResultObject {
        throw std::runtime_error("boom");
    };
    config.tools = {echo, failing};
    auto session = client->createSession(config);
    const std::string sid = session->sessionId;

    json notOwned = toolRequest("req-hasHandler-false", "echo", json::object(), sid);
    notOwned["emit"]["data"]["hasHandler"] = false;
    runScript(*session, json::array({
        toolRequest("req-unknown", "unknown_tool", json::object(), sid),
        notOwned,
        toolRequest("req-fail", "fail", json::object(), sid),
        // The legacy request is never sent by protocol 4 CLIs and must not be handled.
        json{{"request", {{"method", "tool.call"}, {"params", {{"sessionId", sid}, {"toolName", "echo"}}}}}},
    }));
    waitFor(*client, [](const json& l) {
        return !answersFor(l, "session.tools.handlePendingToolCall", "req-fail").empty() &&
               !responseTo(l, "srv-1").is_null();
    });
    json log = settle(*client);

    auto failed = answersFor(log, "session.tools.handlePendingToolCall", "req-fail");
    CHECK_EQ(failed.size(), 1);
    if (!failed.empty()) {
        CHECK_EQ(failed[0]["params"]["error"], "boom");
        CHECK(!failed[0]["params"].contains("result"));
    }
    CHECK(answersFor(log, "session.tools.handlePendingToolCall", "req-unknown").empty());
    CHECK(answersFor(log, "session.tools.handlePendingToolCall", "req-hasHandler-false").empty());
    CHECK_EQ(responseTo(log, "srv-1")["error"]["code"], -32601);
}

void testToolAnswerRaces() {
    auto client = startClient();
    SessionConfig config;

    std::mutex mutex;
    std::condition_variable released;
    bool release = false;
    std::vector<std::string> slowCalls;

    Tool echo;
    echo.name = "echo";
    echo.handler = [](const json&, const ToolInvocation&) { return textResult("ok"); };
    Tool slow;
    slow.name = "slow";
    slow.handler = [&](const json&, const ToolInvocation& invocation) {
        std::unique_lock<std::mutex> lock(mutex);
        slowCalls.push_back(invocation.requestId);
        released.notify_all();
        released.wait_for(lock, std::chrono::seconds(10), [&] { return release; });
        return textResult("late");
    };
    config.tools = {echo, slow};
    auto session = client->createSession(config);
    const std::string sid = session->sessionId;

    // external_tool.completed arrives before the response to the SDK's own answer.
    runScript(*session, json::array({json{{"toolAnswerMode", "completedFirst"}},
                                     toolRequest("req-completed-first", "echo", json::object(), sid)}));
    waitFor(*client, [](const json& l) {
        return !answersFor(l, "session.tools.handlePendingToolCall", "req-completed-first").empty();
    });

    // {"success": false}: another connection answered first. Not an error, no retry.
    runScript(*session, json::array({json{{"toolAnswerMode", "successFalse"}},
                                     toolRequest("req-success-false", "echo", json::object(), sid)}));
    waitFor(*client, [](const json& l) {
        return !answersFor(l, "session.tools.handlePendingToolCall", "req-success-false").empty();
    });

    // While a request is in flight its duplicate is ignored, and a request completed
    // elsewhere while its handler still runs is not answered.
    runScript(*session, json::array({json{{"toolAnswerMode", "normal"}},
                                     toolRequest("req-dup", "slow", json::object(), sid),
                                     toolRequest("req-dup", "slow", json::object(), sid),
                                     toolRequest("req-cancelled", "slow", json::object(), sid)}));
    {
        std::unique_lock<std::mutex> lock(mutex);
        released.wait_for(lock, std::chrono::seconds(10), [&] { return slowCalls.size() >= 2; });
    }
    runScript(*session, json::array({emit("external_tool.completed", {{"requestId", "req-cancelled"}})}));
    receivedLog(*client); // the completed event is dispatched before this round trip returns
    {
        std::lock_guard<std::mutex> lock(mutex);
        release = true;
    }
    released.notify_all();
    waitFor(*client, [](const json& l) {
        return !answersFor(l, "session.tools.handlePendingToolCall", "req-dup").empty();
    });
    json log = settle(*client);

    auto first = answersFor(log, "session.tools.handlePendingToolCall", "req-completed-first");
    CHECK_EQ(first.size(), 1);
    if (!first.empty()) CHECK_EQ(first[0]["params"]["result"]["textResultForLlm"], "ok");
    auto second = answersFor(log, "session.tools.handlePendingToolCall", "req-success-false");
    CHECK_EQ(second.size(), 1);
    if (!second.empty()) CHECK(!second[0]["params"].contains("error"));
    CHECK_EQ(answersFor(log, "session.tools.handlePendingToolCall", "req-dup").size(), 1);
    CHECK(answersFor(log, "session.tools.handlePendingToolCall", "req-cancelled").empty());
    std::lock_guard<std::mutex> lock(mutex);
    std::multiset<std::string> calls(slowCalls.begin(), slowCalls.end());
    CHECK_EQ(calls.count("req-dup"), 1);
    CHECK_EQ(calls.count("req-cancelled"), 1);
}

void testDeletedSessionIsDisconnected() {
    auto client = startClient();
    struct Gate {
        std::mutex mutex;
        std::condition_variable changed;
        bool started = false;
        bool release = false;
        bool finished = false;
    };
    auto gate = std::make_shared<Gate>();

    SessionConfig config;
    Tool slow;
    slow.name = "slow";
    slow.handler = [gate](const json&, const ToolInvocation&) {
        std::unique_lock<std::mutex> lock(gate->mutex);
        gate->started = true;
        gate->changed.notify_all();
        gate->changed.wait_for(lock, std::chrono::seconds(10), [&] { return gate->release; });
        gate->finished = true;
        gate->changed.notify_all();
        return textResult("late");
    };
    config.tools = {slow};
    auto session = client->createSession(config);
    const std::string sid = session->sessionId;

    runScript(*session, json::array({toolRequest("req-deleted", "slow", json::object(), sid)}));
    {
        std::unique_lock<std::mutex> lock(gate->mutex);
        CHECK(gate->changed.wait_for(lock, std::chrono::seconds(10), [&] { return gate->started; }));
    }

    // A handler that finishes after the deletion does not answer for the deleted session.
    client->deleteSession(sid);
    {
        std::unique_lock<std::mutex> lock(gate->mutex);
        gate->release = true;
        gate->changed.notify_all();
        CHECK(gate->changed.wait_for(lock, std::chrono::seconds(10), [&] { return gate->finished; }));
    }
    json log = settle(*client);
    CHECK_EQ(requestsFor(log, "session.delete").size(), 1);
    CHECK(answersFor(log, "session.tools.handlePendingToolCall", "req-deleted").empty());
}

void testToolProgress() {
    auto client = startClient();
    std::mutex mutex;
    std::vector<ToolInvocation> retained;

    SessionConfig config;
    Tool progress;
    progress.name = "progress";
    progress.handler = [&](const json&, const ToolInvocation& invocation) {
        invocation.reportProgress("working");
        std::lock_guard<std::mutex> lock(mutex);
        retained.push_back(invocation);
        return textResult("done");
    };
    config.tools = {progress};
    auto session = client->createSession(config);
    const std::string sid = session->sessionId;

    // The fake CLI answers session.tools.reportProgress with -32601, like CLI 1.0.113.
    runScript(*session, json::array({toolRequest("req-progress", "progress", json::object(), sid)}));
    waitFor(*client, [](const json& l) {
        return !answersFor(l, "session.tools.handlePendingToolCall", "req-progress").empty();
    });

    {
        std::lock_guard<std::mutex> lock(mutex);
        CHECK_EQ(retained.size(), 1);
        // A retained invocation reports nothing once its handler returned.
        if (!retained.empty()) retained[0].reportProgress("after-return");
    }
    ToolInvocation detached;
    detached.reportProgress("not-dispatched-by-the-sdk");
    json log = receivedLog(*client);

    auto reports = requestsFor(log, "session.tools.reportProgress");
    CHECK_EQ(reports.size(), 1);
    if (!reports.empty()) {
        CHECK_EQ(reports[0]["params"], (json{{"sessionId", sid}, {"requestId", "req-progress"}, {"message", "working"}}));
    }
    auto answers = answersFor(log, "session.tools.handlePendingToolCall", "req-progress");
    CHECK_EQ(answers.size(), 1);
    if (!answers.empty()) {
        CHECK_EQ(answers[0]["params"]["result"]["textResultForLlm"], "done");
        CHECK(!answers[0]["params"].contains("error"));
    }
}

void testPermissionEvents() {
    auto client = startClient();
    std::mutex mutex;
    std::vector<PermissionRequest> seen;

    SessionConfig config;
    config.onPermissionRequest = [&](const PermissionRequest& request, const std::string&) {
        {
            std::lock_guard<std::mutex> lock(mutex);
            seen.push_back(request);
        }
        const std::string mode = request.extra.value("toolName", "");
        if (mode == "approve") return PermissionRequestResult{PermissionResultKind::Approved};
        if (mode == "deny") return PermissionRequestResult{PermissionResultKind::DeniedInteractivelyByUser};
        if (mode == "deny-rules") return PermissionRequestResult{PermissionResultKind::DeniedByRules};
        if (mode == "feedback") {
            return PermissionRequestResult{PermissionResultKind::Reject, std::nullopt, std::string("not allowed")};
        }
        if (mode == "session") return PermissionRequestResult{PermissionResultKind::ApproveForSession};
        if (mode == "no-result") return PermissionRequestResult{PermissionResultKind::NoResult};
        throw std::runtime_error("permission handler failed");
    };
    auto session = client->createSession(config);

    auto request = [](const std::string& requestId, const std::string& toolName, bool resolvedByHook = false) {
        json data = {{"requestId", requestId},
                     {"permissionRequest", {{"kind", "custom-tool"}, {"toolCallId", "call-1"}, {"toolName", toolName}}},
                     {"promptRequest", {{"kind", "custom-tool"}, {"toolName", toolName}}}};
        if (resolvedByHook) data["resolvedByHook"] = true;
        return emit("permission.requested", data);
    };
    runScript(*session, json::array({request("perm-approve", "approve"), request("perm-deny", "deny"),
                                     request("perm-deny-rules", "deny-rules"),
                                     request("perm-feedback", "feedback"), request("perm-session", "session"),
                                     request("perm-no-result", "no-result"), request("perm-throw", "throw"),
                                     request("perm-hook", "approve", true)}));
    waitFor(*client, [](const json& l) {
        for (const char* id : {"perm-approve", "perm-deny", "perm-deny-rules", "perm-feedback", "perm-session",
                               "perm-throw"}) {
            if (answersFor(l, "session.permissions.handlePendingPermissionRequest", id).empty()) return false;
        }
        return true;
    });
    json log = settle(*client);

    auto kindOf = [&log](const std::string& requestId) -> json {
        auto answers = answersFor(log, "session.permissions.handlePendingPermissionRequest", requestId);
        if (answers.size() != 1) return answers.size();
        return answers[0]["params"]["result"];
    };
    CHECK_EQ(kindOf("perm-approve"), (json{{"kind", "approve-once"}}));
    CHECK_EQ(kindOf("perm-deny"), (json{{"kind", "reject"}}));
    CHECK_EQ(kindOf("perm-deny-rules"), (json{{"kind", "reject"}}));
    CHECK_EQ(kindOf("perm-feedback"), (json{{"kind", "reject"}, {"feedback", "not allowed"}}));
    CHECK_EQ(kindOf("perm-session"), (json{{"kind", "approve-for-session"}}));
    CHECK_EQ(kindOf("perm-throw"), (json{{"kind", "user-not-available"}}));
    CHECK(answersFor(log, "session.permissions.handlePendingPermissionRequest", "perm-no-result").empty());
    CHECK(answersFor(log, "session.permissions.handlePendingPermissionRequest", "perm-hook").empty());

    auto approve = answersFor(log, "session.permissions.handlePendingPermissionRequest", "perm-approve");
    if (!approve.empty()) CHECK_EQ(approve[0]["params"]["sessionId"], session->sessionId);

    std::lock_guard<std::mutex> lock(mutex);
    CHECK_EQ(seen.size(), 7); // resolvedByHook never reaches the handler
    for (const auto& permission : seen) {
        CHECK_EQ(permission.kind, "custom-tool");
        CHECK(permission.requestId.has_value());
        CHECK(permission.promptRequest.has_value());
    }
}

void testElicitationAndCommandEvents() {
    auto client = startClient();
    std::mutex mutex;
    std::vector<CommandContext> commands;

    SessionConfig config;
    config.onElicitationRequest = [](const ElicitationContext& context) {
        if (context.message == "boom") throw std::runtime_error("elicitation failed");
        return ElicitationResult{"accept", json{{"name", "Mona"}, {"request", context.requestId}},
                                 json{{"echo", context.meta.value_or(json(nullptr))}}};
    };
    config.commands = {
        CommandDefinition{"deploy", std::string("Deploy it"),
                          [&](const CommandContext& context) {
                              std::lock_guard<std::mutex> lock(mutex);
                              commands.push_back(context);
                          }},
        CommandDefinition{"fail", std::nullopt,
                          [](const CommandContext&) { throw std::runtime_error("deploy failed"); }},
    };
    auto session = client->createSession(config);

    runScript(*session, json::array({
        emit("elicitation.requested", {{"requestId", "elic-1"},
                                       {"message", "Your name?"},
                                       {"requestedSchema", {{"type", "object"}}},
                                       {"mode", "form"},
                                       {"_meta", {{"trace", "t1"}}}}),
        emit("elicitation.requested", {{"requestId", "elic-2"}, {"message", "boom"}}),
        emit("command.execute",
             {{"requestId", "cmd-1"}, {"command", "/deploy prod"}, {"commandName", "deploy"}, {"args", "prod"}}),
        emit("command.execute", {{"requestId", "cmd-2"}, {"command", "/fail"}, {"commandName", "fail"}, {"args", ""}}),
        emit("command.execute",
             {{"requestId", "cmd-3"}, {"command", "/unknown"}, {"commandName", "unknown"}, {"args", ""}}),
    }));
    json log = waitFor(*client, [](const json& l) {
        return !answersFor(l, "session.ui.handlePendingElicitation", "elic-1").empty() &&
               !answersFor(l, "session.ui.handlePendingElicitation", "elic-2").empty() &&
               !answersFor(l, "session.commands.handlePendingCommand", "cmd-1").empty() &&
               !answersFor(l, "session.commands.handlePendingCommand", "cmd-2").empty() &&
               !answersFor(l, "session.commands.handlePendingCommand", "cmd-3").empty();
    });

    auto elicitation = answersFor(log, "session.ui.handlePendingElicitation", "elic-1");
    if (!elicitation.empty()) {
        CHECK_EQ(elicitation[0]["params"]["sessionId"], session->sessionId);
        CHECK_EQ(elicitation[0]["params"]["result"],
                 (json{{"action", "accept"},
                       {"content", {{"name", "Mona"}, {"request", "elic-1"}}},
                       {"_meta", {{"echo", {{"trace", "t1"}}}}}}));
    }
    auto cancelled = answersFor(log, "session.ui.handlePendingElicitation", "elic-2");
    if (!cancelled.empty()) CHECK_EQ(cancelled[0]["params"]["result"], (json{{"action", "cancel"}}));

    auto ok = answersFor(log, "session.commands.handlePendingCommand", "cmd-1");
    if (!ok.empty()) {
        CHECK_EQ(ok[0]["params"], (json{{"sessionId", session->sessionId}, {"requestId", "cmd-1"}}));
    }
    auto failed = answersFor(log, "session.commands.handlePendingCommand", "cmd-2");
    if (!failed.empty()) CHECK_EQ(failed[0]["params"]["error"], "deploy failed");
    auto unknown = answersFor(log, "session.commands.handlePendingCommand", "cmd-3");
    if (!unknown.empty()) CHECK_EQ(unknown[0]["params"]["error"], "Unknown command: unknown");

    {
        std::lock_guard<std::mutex> lock(mutex);
        CHECK_EQ(commands.size(), 1);
        if (!commands.empty()) {
            CHECK_EQ(commands[0].args, "prod");
            CHECK_EQ(commands[0].command, "/deploy prod");
        }
    }

    auto creates = requestsFor(log, "session.create");
    if (!creates.empty()) {
        const json& interaction = creates[0]["params"]["interaction"];
        CHECK_EQ(interaction["requestElicitation"], true);
        CHECK_EQ(interaction["commands"], (json::array({{{"name", "deploy"}, {"description", "Deploy it"}},
                                                         {{"name", "fail"}, {"description", ""}}})));
    }
}

void testCreateAndResumePayloads() {
    auto client = startClient();

    SessionConfig config;
    config.extensionSources = ExtensionSources{std::nullopt, std::nullopt, false};
    config.extensionPaths = std::vector<std::string>{};
    MCPStdioServerConfig local;
    local.command = "node";
    local.args = {"server.js"};
    local.tools = {"*"};
    local.deferTools = ToolDefer::Never;
    MCPHTTPServerConfig remote;
    remote.type = "http";
    remote.url = "https://example.com/mcp";
    remote.tools = {"*"};
    remote.deferTools = ToolDefer::Auto;
    MCPStdioServerConfig plain;
    plain.command = "plain";
    config.mcpServers = std::map<std::string, MCPServerConfig>{{"local", local}, {"remote", remote}, {"plain", plain}};
    auto session = client->createSession(config);

    ResumeSessionConfig resume;
    resume.extensionSources = ExtensionSources{true, false, std::nullopt};
    resume.extensionPaths = std::vector<std::string>{"./ext/extension.mjs"};
    client->resumeSession(session->sessionId, resume);
    client->resumeSession(session->sessionId, ResumeSessionConfig{});

    json log = receivedLog(*client);
    auto creates = requestsFor(log, "session.create");
    CHECK_EQ(creates.size(), 1);
    if (!creates.empty()) {
        const json& params = creates[0]["params"];
        CHECK_EQ(params["extensionSources"], (json{{"plugins", false}}));
        CHECK_EQ(params["extensionPaths"], json::array());
        CHECK_EQ(params["mcp"]["servers"]["local"]["deferTools"], "never");
        CHECK_EQ(params["mcp"]["servers"]["remote"]["deferTools"], "auto");
        CHECK(!params["mcp"]["servers"]["plain"].contains("deferTools"));
        CHECK(!params.contains("extensions") || !params["extensions"].contains("extensionPaths"));
    }
    auto resumes = requestsFor(log, "session.resume");
    CHECK_EQ(resumes.size(), 2);
    if (resumes.size() == 2) {
        CHECK_EQ(resumes[0]["params"]["extensionSources"], (json{{"user", true}, {"project", false}}));
        CHECK_EQ(resumes[0]["params"]["extensionPaths"], json::array({"./ext/extension.mjs"}));
        CHECK(!resumes[1]["params"].contains("extensionSources"));
        CHECK(!resumes[1]["params"].contains("extensionPaths"));
    }
}

void testHostPolicyPreCheck() {
    auto client = startClient();
    std::mutex mutex;
    std::vector<HostPolicyPreCheckRequest> seen;

    SessionConfig capable;
    capable.model = "fake-host-policy-capable";
    HostPolicyPreCheckOptions options;
    options.policyRevision = 7;
    options.onRequest = [&](const HostPolicyPreCheckRequest& request) {
        std::lock_guard<std::mutex> lock(mutex);
        seen.push_back(request);
        return HostPolicyPreCheckResult{HostPolicyPreCheckDecision::Approve, request.policyRevision};
    };
    capable.hostPolicyPreCheck = options;
    auto session = client->createSession(capable);

    SessionConfig unsupported; // the runtime does not report the capability
    unsupported.hostPolicyPreCheck = options;
    auto unsupportedSession = client->createSession(unsupported);
    auto plainSession = client->createSession(SessionConfig{});

    json preCheck = {{"permissionRequest", {{"kind", "read"}, {"path", "/tmp/a"}}},
                     {"promptRequest", {{"kind", "read"}}},
                     {"agentMode", "autopilot"},
                     {"policyRevision", 7}};
    json owned = preCheck;
    owned["sessionId"] = session->sessionId;
    owned["requestId"] = "hp-1";
    json unknown = preCheck;
    unknown["sessionId"] = "unknown-session";
    unknown["requestId"] = "hp-2";
    json noHandler = preCheck;
    noHandler["sessionId"] = plainSession->sessionId;
    noHandler["requestId"] = "hp-3";
    runScript(*session, json::array({json{{"request", {{"method", "hostPolicy.preCheck"}, {"params", owned}}}},
                                     json{{"request", {{"method", "hostPolicy.preCheck"}, {"params", unknown}}}},
                                     json{{"request", {{"method", "hostPolicy.preCheck"}, {"params", noHandler}}}}}));
    json log = waitFor(*client, [](const json& l) {
        return !responseTo(l, "srv-1").is_null() && !responseTo(l, "srv-2").is_null() &&
               !responseTo(l, "srv-3").is_null();
    });

    CHECK_EQ(responseTo(log, "srv-1")["result"], (json{{"decision", "approve"}, {"policyRevision", 7}}));
    const json ownerUnavailable = {{"code", -32600}, {"message", "Host policy pre-check owner is unavailable"}};
    CHECK_EQ(responseTo(log, "srv-2")["error"], ownerUnavailable);
    CHECK_EQ(responseTo(log, "srv-3")["error"], ownerUnavailable);
    {
        std::lock_guard<std::mutex> lock(mutex);
        CHECK_EQ(seen.size(), 1);
        if (!seen.empty()) {
            CHECK_EQ(seen[0].requestId, "hp-1");
            CHECK_EQ(seen[0].sessionId, session->sessionId);
            CHECK_EQ(seen[0].agentMode.value_or(""), "autopilot");
            CHECK_EQ(seen[0].permissionRequest["kind"], "read");
        }
    }

    // getCapabilities for both sessions that supplied the option; configure only for the
    // one whose runtime reported hostPolicyPreCheck: true, after its getCapabilities.
    auto sessionOf = [](const json& message) { return message["params"].value("sessionId", ""); };
    std::vector<std::string> capabilityChecks;
    for (const auto& message : requestsFor(log, "session.permissions.getCapabilities")) {
        capabilityChecks.push_back(sessionOf(message));
    }
    CHECK_EQ(capabilityChecks, (json::array({session->sessionId, unsupportedSession->sessionId})));
    auto configures = requestsFor(log, "session.permissions.configure");
    CHECK_EQ(configures.size(), 1);
    if (!configures.empty()) {
        CHECK_EQ(configures[0]["params"],
                 (json{{"sessionId", session->sessionId},
                       {"hostPolicyPreCheck", {{"enabled", true}, {"policyRevision", 7}}}}));
    }
    for (const auto& create : requestsFor(log, "session.create")) {
        const std::string payload = create["params"].dump();
        CHECK(payload.find("hostPolicyPreCheck") == std::string::npos);
        CHECK(payload.find("policyRevision") == std::string::npos);
    }
    int capabilitiesIndex = -1, configureIndex = -1;
    for (int i = 0; i < static_cast<int>(log.size()); ++i) {
        const std::string method = log[i].value("method", "");
        if (method == "session.permissions.getCapabilities" && capabilitiesIndex < 0) capabilitiesIndex = i;
        if (method == "session.permissions.configure") configureIndex = i;
    }
    CHECK(capabilitiesIndex >= 0 && capabilitiesIndex < configureIndex);
}

void testCommandCatalogAndContextBoard() {
    auto client = startClient();

    RuntimeCommandCatalogRequest request;
    request.includeUnavailable = true;
    CommandList list = client->listCommands(request);
    CHECK_EQ(list.commands.size(), 1);
    if (!list.commands.empty()) {
        CHECK_EQ(list.commands[0].name, "help");
        CHECK_EQ(list.commands[0].kind, "runtime");
        CHECK(list.commands[0].allowDuringAgentExecution);
        CHECK_EQ(list.commands[0].aliases.value_or(std::vector<std::string>{}), json::array({"h"}));
    }
    client->listCommands();
    CHECK_EQ(client->getContextBoardConsolidationPrompt(), "Consolidate the board.");

    json log = receivedLog(*client);
    auto lists = requestsFor(log, "commands.list");
    CHECK_EQ(lists.size(), 2);
    if (lists.size() == 2) {
        CHECK_EQ(lists[0]["params"], (json{{"includeUnavailable", true}}));
        CHECK_EQ(lists[1]["params"], json::object());
    }
    auto prompts = requestsFor(log, "contextBoard.getConsolidationPrompt");
    CHECK_EQ(prompts.size(), 1);
    if (!prompts.empty()) CHECK_EQ(prompts[0]["params"], json::object());
}

void testMcpOAuthEvent() {
    auto client = startClient();
    SessionConfig config;
    config.onMcpAuthRequest = [](const ProviderTokenArgs& args) { return "token-for-" + args.sessionId; };
    auto session = client->createSession(config);

    runScript(*session, json::array({emit("mcp.oauth_required", {{"requestId", "oauth-1"},
                                                                 {"serverName", "server"},
                                                                 {"serverUrl", "https://example.com"}})}));
    json log = waitFor(*client, [](const json& l) {
        return !answersFor(l, "session.mcp.oauth.handlePendingRequest", "oauth-1").empty();
    });

    auto answers = answersFor(log, "session.mcp.oauth.handlePendingRequest", "oauth-1");
    if (!answers.empty()) {
        CHECK_EQ(answers[0]["params"]["result"],
                 (json{{"kind", "token"}, {"accessToken", "token-for-" + session->sessionId}}));
    }
    auto interests = requestsFor(log, "session.eventLog.registerInterest");
    CHECK_EQ(interests.size(), 1);
    if (!interests.empty()) {
        CHECK_EQ(interests[0]["params"], (json{{"sessionId", session->sessionId}, {"eventType", "mcp.oauth_required"}}));
    }
    auto creates = requestsFor(log, "session.create");
    if (!creates.empty()) CHECK(!creates[0]["params"].contains("mcpAuthHandler"));
}

void testOccurredAt() {
    SessionEvent copy = json{{"id", "e1"},
                             {"timestamp", "2026-11-25T10:00:01.000Z"},
                             {"type", "assistant.message"},
                             {"data", json::object()},
                             {"occurredAt", "2026-11-25T10:00:00.000Z"}}
                            .get<SessionEvent>();
    CHECK_EQ(copy.occurredAt.value_or(""), "2026-11-25T10:00:00.000Z");
    CHECK_EQ(json(copy)["occurredAt"], "2026-11-25T10:00:00.000Z");
    SessionEvent original =
        json{{"id", "e2"}, {"timestamp", "t"}, {"type", "x"}, {"data", json::object()}}.get<SessionEvent>();
    CHECK(!original.occurredAt.has_value());
    CHECK(!json(original).contains("occurredAt"));

    // The field also survives the transport.
    auto client = startClient();
    auto session = client->createSession(SessionConfig{});
    std::mutex mutex;
    std::condition_variable seen;
    std::optional<SessionEvent> captured;
    session->on("custom.event", [&](const SessionEvent& event) {
        std::lock_guard<std::mutex> lock(mutex);
        captured = event;
        seen.notify_all();
    });
    runScript(*session, json::array({json{{"emit",
                                           {{"type", "custom.event"},
                                            {"occurredAt", "2026-11-25T09:59:59.000Z"},
                                            {"data", json::object()}}}}}));
    std::unique_lock<std::mutex> lock(mutex);
    seen.wait_for(lock, std::chrono::seconds(10), [&] { return captured.has_value(); });
    CHECK(captured.has_value());
    if (captured) CHECK_EQ(captured->occurredAt.value_or(""), "2026-11-25T09:59:59.000Z");
}

void testPermissionKindMapping() {
    CHECK_EQ(detail::toProtocolPermissionKind("approved"), "approve-once");
    CHECK_EQ(detail::toProtocolPermissionKind("denied-interactively-by-user"), "reject");
    CHECK_EQ(detail::toProtocolPermissionKind("denied-by-rules"), "reject");
    CHECK_EQ(detail::toProtocolPermissionKind("denied-no-approval-rule-and-could-not-request-from-user"), "reject");
    CHECK_EQ(detail::toProtocolPermissionKind("approve-for-location"), "approve-for-location");
    CHECK_EQ(detail::toProtocolPermissionKind(""), "user-not-available");
}

struct TestCase {
    const char* name;
    void (*run)();
};

} // namespace

int main(int argc, char** argv) {
    if (argc < 2) {
        std::cerr << "usage: copilot_unit_tests <path-to-copilot_fake_cli>\n";
        return 2;
    }
    g_fakeCliPath = argv[1];

    // A dispatch deadlock would otherwise hang the test run forever.
    std::thread([] {
        std::this_thread::sleep_for(std::chrono::seconds(100));
        std::cerr << "watchdog: the unit tests did not finish within 100 seconds\n";
        std::_Exit(3);
    }).detach();

    const TestCase tests[] = {
        {"tool event is answered with the handler result", testToolEventIsAnsweredWithResult},
        {"tool errors, unknown tools and duplicates", testToolErrorsAndIgnoredRequests},
        {"tool answer races (completed first, success false, cancelled)", testToolAnswerRaces},
        {"deleted session is disconnected", testDeletedSessionIsDisconnected},
        {"tool progress reporting", testToolProgress},
        {"permission events map legacy kinds", testPermissionEvents},
        {"elicitation and command events", testElicitationAndCommandEvents},
        {"create and resume payloads (extensions, deferTools)", testCreateAndResumePayloads},
        {"host policy pre-check", testHostPolicyPreCheck},
        {"command catalog and context board", testCommandCatalogAndContextBoard},
        {"MCP OAuth event", testMcpOAuthEvent},
        {"event occurredAt", testOccurredAt},
        {"permission kind mapping", testPermissionKindMapping},
    };

    int failedTests = 0;
    for (const auto& test : tests) {
        g_currentTest = test.name;
        const int before = g_failures;
        try {
            test.run();
        } catch (const std::exception& e) {
            fail(std::string("unexpected exception: ") + e.what(), __LINE__);
        }
        const bool passed = g_failures == before;
        if (!passed) ++failedTests;
        std::cout << (passed ? "[PASS] " : "[FAIL] ") << test.name << std::endl;
    }
    std::cout << (sizeof(tests) / sizeof(tests[0])) - failedTests << "/" << (sizeof(tests) / sizeof(tests[0]))
              << " tests passed" << std::endl;
    return failedTests == 0 ? 0 : 1;
}
