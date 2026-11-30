/*---------------------------------------------------------------------------------------------
 *  Copyright (c) Microsoft Corporation. All rights reserved.
 *--------------------------------------------------------------------------------------------*/

// A scripted stand-in for the Copilot CLI used by the unit tests. It speaks JSON-RPC
// over stdio (Content-Length framing) like `copilot --stdio`, records every message the
// SDK sends, returns that log from `session.getMetadata` ({"received": [...]}), and runs
// the steps scripted as JSON in each `session.send` prompt:
//
//   {"steps": [
//     {"emit": {"type": "external_tool.requested", "data": {...}}},      // session.event
//     {"request": {"method": "hostPolicy.preCheck", "params": {...}}},  // server request
//     {"toolAnswerMode": "normal" | "successFalse" | "completedFirst"},
//     {"progressMode": "error" | "ok"}
//   ]}
//
// Sessions created with model "fake-host-policy-capable" report hostPolicyPreCheck: true
// from session.permissions.getCapabilities.

#include <cstdio>
#include <map>
#include <string>

#include <nlohmann/json.hpp>

#ifdef _WIN32
#include <fcntl.h>
#include <io.h>
#endif

using nlohmann::json;

namespace {

json g_received = json::array();
std::map<std::string, std::string> g_sessionModels;
std::string g_toolAnswerMode = "normal";
std::string g_progressMode = "error";
int g_nextEventId = 1;
int g_nextServerRequestId = 1;
int g_nextSessionId = 1;

std::string stringParam(const json& params, const char* key) {
    auto it = params.find(key);
    return (it != params.end() && it->is_string()) ? it->get<std::string>() : std::string();
}

bool readMessage(json& out) {
    for (;;) {
        long contentLength = -1;
        for (;;) {
            std::string line;
            int ch = 0;
            while ((ch = std::fgetc(stdin)) != EOF) {
                line.push_back(static_cast<char>(ch));
                if (ch == '\n') break;
            }
            if (ch == EOF) return false;
            if (line == "\r\n" || line == "\n") break;
            long length = 0;
            if (std::sscanf(line.c_str(), "Content-Length: %ld", &length) == 1) contentLength = length;
        }
        if (contentLength < 0) continue;
        std::string body(static_cast<size_t>(contentLength), '\0');
        if (contentLength > 0 && std::fread(&body[0], 1, body.size(), stdin) != body.size()) return false;
        out = json::parse(body, nullptr, false);
        if (!out.is_discarded()) return true;
    }
}

void writeMessage(const json& message) {
    const std::string body = message.dump();
    std::fprintf(stdout, "Content-Length: %zu\r\n\r\n", body.size());
    std::fwrite(body.data(), 1, body.size(), stdout);
    std::fflush(stdout);
}

void respond(const json& id, const json& result) {
    writeMessage({{"jsonrpc", "2.0"}, {"id", id}, {"result", result}});
}

void respondError(const json& id, int code, const std::string& message) {
    writeMessage({{"jsonrpc", "2.0"}, {"id", id}, {"error", {{"code", code}, {"message", message}}}});
}

void emitEvent(const std::string& sessionId, json event) {
    if (!event.contains("id")) event["id"] = "evt-" + std::to_string(g_nextEventId++);
    if (!event.contains("timestamp")) event["timestamp"] = "2026-11-25T00:00:00.000Z";
    if (!event.contains("parentId")) event["parentId"] = nullptr;
    if (!event.contains("data")) event["data"] = json::object();
    writeMessage({{"jsonrpc", "2.0"},
                  {"method", "session.event"},
                  {"params", {{"sessionId", sessionId}, {"event", event}}}});
}

void runScript(const std::string& sessionId, const json& script) {
    if (!script.is_object() || !script.contains("steps") || !script["steps"].is_array()) return;
    for (const auto& step : script["steps"]) {
        if (step.contains("emit")) {
            emitEvent(step.contains("sessionId") ? step["sessionId"].get<std::string>() : sessionId, step["emit"]);
        } else if (step.contains("request")) {
            const json& request = step["request"];
            writeMessage({{"jsonrpc", "2.0"},
                          {"id", "srv-" + std::to_string(g_nextServerRequestId++)},
                          {"method", request["method"]},
                          {"params", request.contains("params") ? request["params"] : json::object()}});
        } else if (step.contains("toolAnswerMode")) {
            g_toolAnswerMode = step["toolAnswerMode"].get<std::string>();
        } else if (step.contains("progressMode")) {
            g_progressMode = step["progressMode"].get<std::string>();
        }
    }
}

void handleRequest(const std::string& method, const json& id, const json& params) {
    if (method == "ping") {
        respond(id, {{"message", "pong"}, {"timestamp", "2026-11-25T00:00:00.000Z"}, {"protocolVersion", 4}});
    } else if (method == "connect") {
        respond(id, {{"ok", true}, {"protocolVersion", 4}, {"version", "fake"}});
    } else if (method == "session.create" || method == "session.resume") {
        std::string sessionId = stringParam(params, "sessionId");
        if (sessionId.empty()) sessionId = "fake-session-" + std::to_string(g_nextSessionId++);
        g_sessionModels[sessionId] = stringParam(params, "model");
        respond(id, {{"sessionId", sessionId}, {"workspacePath", ""}});
    } else if (method == "session.send") {
        respond(id, {{"messageId", "message-1"}});
        const json script = json::parse(stringParam(params, "prompt"), nullptr, false);
        if (!script.is_discarded()) runScript(stringParam(params, "sessionId"), script);
    } else if (method == "session.getMetadata") {
        respond(id, {{"received", g_received}});
    } else if (method == "session.tools.handlePendingToolCall") {
        if (g_toolAnswerMode == "completedFirst") {
            // The runtime may publish external_tool.completed before answering the RPC.
            emitEvent(stringParam(params, "sessionId"),
                      {{"type", "external_tool.completed"},
                       {"data", {{"requestId", stringParam(params, "requestId")}}}});
        }
        respond(id, {{"success", g_toolAnswerMode != "successFalse"}});
    } else if (method == "session.tools.reportProgress") {
        if (g_progressMode == "ok") {
            respond(id, json::object());
        } else {
            respondError(id, -32601, "Unhandled method session.tools.reportProgress");
        }
    } else if (method == "session.permissions.getCapabilities") {
        json capabilities = {{"assistedApproval", false}, {"bypassPermissions", false}};
        if (g_sessionModels[stringParam(params, "sessionId")] == "fake-host-policy-capable") {
            capabilities["hostPolicyPreCheck"] = true;
        }
        respond(id, capabilities);
    } else if (method == "commands.list") {
        respond(id, {{"commands",
                      json::array({{{"name", "help"},
                                    {"description", "Show help"},
                                    {"kind", "runtime"},
                                    {"allowDuringAgentExecution", true},
                                    {"aliases", json::array({"h"})}}})}});
    } else if (method == "contextBoard.getConsolidationPrompt") {
        respond(id, {{"prompt", "Consolidate the board."}});
    } else if (method == "session.permissions.handlePendingPermissionRequest" ||
               method == "session.ui.handlePendingElicitation" ||
               method == "session.commands.handlePendingCommand" ||
               method == "session.mcp.oauth.handlePendingRequest" ||
               method == "session.permissions.configure" || method == "session.delete") {
        respond(id, {{"success", true}});
    } else if (method == "session.eventLog.registerInterest" || method == "session.detach" ||
               method == "session.destroy" || method == "session.abort") {
        respond(id, json::object());
    } else {
        respondError(id, -32601, "Unhandled method " + method);
    }
}

} // namespace

int main() {
#ifdef _WIN32
    _setmode(_fileno(stdin), _O_BINARY);
    _setmode(_fileno(stdout), _O_BINARY);
#endif
    json message;
    while (readMessage(message)) {
        g_received.push_back(message);
        // Responses to our own requests and client notifications are only recorded.
        if (!message.contains("method") || !message["method"].is_string() || !message.contains("id")) continue;
        const json params = message.contains("params") ? message["params"] : json::object();
        handleRequest(message["method"].get<std::string>(), message["id"], params);
    }
    return 0;
}
