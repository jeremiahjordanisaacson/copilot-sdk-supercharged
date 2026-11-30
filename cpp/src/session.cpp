/*---------------------------------------------------------------------------------------------
 *  Copyright (c) Microsoft Corporation. All rights reserved.
 *--------------------------------------------------------------------------------------------*/

#include "copilot/session.h"

#include <algorithm>
#include <stdexcept>
#include <thread>
#include <utility>

namespace copilot {

namespace {

/// obj[key] when it is a string, else an empty string.
std::string jsonString(const nlohmann::json& obj, const char* key) {
    auto it = obj.find(key);
    return (it != obj.end() && it->is_string()) ? it->get<std::string>() : std::string();
}

/// obj[key] when it is a string, else std::nullopt.
std::optional<std::string> optionalJsonString(const nlohmann::json& obj, const char* key) {
    auto it = obj.find(key);
    if (it != obj.end() && it->is_string()) return it->get<std::string>();
    return std::nullopt;
}

/// The message of the in-flight exception, never empty (an empty error reads as success).
std::string currentExceptionMessage(const char* fallback) {
    try {
        throw;
    } catch (const std::exception& e) {
        std::string message = e.what();
        return message.empty() ? std::string(fallback) : message;
    } catch (...) {
        return fallback;
    }
}

/// Runs fn on a detached thread. Handlers never run on the transport's reader thread:
/// they answer with RPCs whose responses that thread reads.
template <typename Fn>
bool runDetached(Fn&& fn) {
    try {
        std::thread(std::forward<Fn>(fn)).detach();
        return true;
    } catch (...) {
        return false;
    }
}

} // namespace

// ============================================================================
// Construction
// ============================================================================

CopilotSession::CopilotSession(const std::string& sessionId, std::shared_ptr<JsonRpcClient> client,
                                const std::string& workspacePath)
    : sessionId(sessionId), client_(std::move(client)), workspacePath_(workspacePath) {}

std::string CopilotSession::workspacePath() const {
    return workspacePath_;
}

// ============================================================================
// Send / SendAndWait
// ============================================================================

std::string CopilotSession::send(const MessageOptions& options) {
    nlohmann::json params = {
        {"sessionId", sessionId},
        {"prompt", options.prompt}
    };
    if (!options.attachments.empty()) {
        params["attachments"] = options.attachments;
    }
    if (options.mode) {
        params["mode"] = *options.mode;
    }
    if (options.agentMode) {
        params["agentMode"] = *options.agentMode;
    }
    if (options.displayPrompt) {
        params["displayPrompt"] = *options.displayPrompt;
    }
    if (options.requestHeaders) {
        params["requestHeaders"] = *options.requestHeaders;
    }
    if (options.responseFormat) {
        params["responseFormat"] = responseFormatToString(*options.responseFormat);
    }
    if (options.responseSchema) {
        // Structured output supersedes the legacy string responseFormat.
        params["responseFormat"] = {
            {"type", "json_schema"},
            {"jsonSchema", {
                {"name", "response"},
                {"strict", true},
                {"schema", *options.responseSchema}
            }}
        };
    }
    if (options.source) {
        params["source"] = *options.source;
    }
    if (options.clientTurnId) {
        params["clientTurnId"] = *options.clientTurnId;
    }
    if (options.imageOptions) {
        params["imageOptions"] = *options.imageOptions;
    }

    auto result = client_->request("session.send", params);
    return result.value("messageId", "");
}

std::optional<SessionEvent> CopilotSession::sendAndWait(const MessageOptions& options, int timeoutMs) {
    std::mutex mtx;
    std::condition_variable cv;
    bool idle = false;
    bool errorOccurred = false;
    std::string errorMessage;
    std::optional<SessionEvent> lastAssistantMessage;

    // Register handler BEFORE sending to avoid race condition
    auto handlerId = on([&](const SessionEvent& event) {
        std::lock_guard<std::mutex> lock(mtx);
        if (event.type == "assistant.message") {
            lastAssistantMessage = event;
        } else if (event.type == "session.idle") {
            idle = true;
            cv.notify_one();
        } else if (event.type == "session.error") {
            errorOccurred = true;
            if (event.data.contains("message")) {
                errorMessage = event.data["message"].get<std::string>();
            } else {
                errorMessage = "session error";
            }
            cv.notify_one();
        }
    });

    try {
        send(options);

        std::unique_lock<std::mutex> lock(mtx);
        bool completed = cv.wait_for(lock, std::chrono::milliseconds(timeoutMs), [&] {
            return idle || errorOccurred;
        });

        off(handlerId);

        if (!completed) {
            throw std::runtime_error("Timeout after " + std::to_string(timeoutMs) +
                                     "ms waiting for session.idle");
        }

        if (errorOccurred) {
            throw std::runtime_error("Session error: " + errorMessage);
        }

        return lastAssistantMessage;
    } catch (...) {
        off(handlerId);
        throw;
    }
}

nlohmann::json CopilotSession::sendAndWaitStructured(const MessageOptions& options,
                                                     const nlohmann::json& responseSchema,
                                                     int timeoutMs) {
    MessageOptions structured = options;
    structured.responseSchema = responseSchema;

    auto response = sendAndWait(structured, timeoutMs);
    if (!response || !response->data.contains("content") || !response->data["content"].is_string()) {
        throw std::runtime_error("The requested run completed without a structured assistant response.");
    }

    const std::string content = response->data["content"].get<std::string>();
    if (content.find_first_not_of(" \t\r\n") == std::string::npos) {
        throw std::runtime_error("The requested run completed without a structured assistant response.");
    }
    return nlohmann::json::parse(content);
}

// ============================================================================
// Event Subscriptions
// ============================================================================

uint64_t CopilotSession::on(SessionEventHandler handler) {
    std::lock_guard<std::mutex> lock(handlerMutex_);
    uint64_t id = nextHandlerId_++;
    handlers_.push_back({id, "", std::move(handler)});
    return id;
}

uint64_t CopilotSession::on(const std::string& eventType, SessionEventHandler handler) {
    std::lock_guard<std::mutex> lock(handlerMutex_);
    uint64_t id = nextHandlerId_++;
    handlers_.push_back({id, eventType, std::move(handler)});
    return id;
}

void CopilotSession::off(uint64_t handlerId) {
    std::lock_guard<std::mutex> lock(handlerMutex_);
    handlers_.erase(
        std::remove_if(handlers_.begin(), handlers_.end(),
            [handlerId](const HandlerEntry& e) { return e.id == handlerId; }),
        handlers_.end());
}

void CopilotSession::dispatchEvent(const SessionEvent& event) {
    // Answer broadcast request events first (handlers run on their own threads).
    try {
        handleBroadcastEvent(event);
    } catch (...) {
        // Malformed event data must not stop the observers below.
    }

    // Take a snapshot of handlers under lock
    std::vector<HandlerEntry> snapshot;
    {
        std::lock_guard<std::mutex> lock(handlerMutex_);
        snapshot = handlers_;
    }

    for (const auto& entry : snapshot) {
        if (entry.eventType.empty() || entry.eventType == event.type) {
            try {
                entry.fn(event);
            } catch (...) {
                // Ignore handler errors
            }
        }
    }
}

// ============================================================================
// Broadcast request events (SDK protocol 4)
// ============================================================================

void CopilotSession::handleBroadcastEvent(const SessionEvent& event) {
    if (disconnected_.load() || !event.data.is_object()) return;
    const nlohmann::json& data = event.data;

    if (event.type == "external_tool.requested") {
        auto hasHandler = data.find("hasHandler");
        if (hasHandler != data.end() && hasHandler->is_boolean() && !hasHandler->get<bool>()) return;
        const std::string requestId = jsonString(data, "requestId");
        const std::string toolName = jsonString(data, "toolName");
        if (requestId.empty() || toolName.empty()) return;
        // Another connection may own the tool: never answer for a tool without a handler here.
        ToolHandler handler = getToolHandler(toolName);
        if (!handler) return;

        auto pending = std::make_shared<PendingExternalTool>();
        {
            std::lock_guard<std::mutex> lock(pendingToolsMutex_);
            if (pendingExternalTools_.count(requestId)) return; // duplicate
            pendingExternalTools_[requestId] = pending;
        }

        ToolInvocation invocation;
        invocation.sessionId = sessionId;
        invocation.toolCallId = jsonString(data, "toolCallId");
        invocation.toolName = toolName;
        invocation.arguments = data.contains("arguments") ? data["arguments"] : nlohmann::json::object();
        invocation.requestId = requestId;
        invocation.traceparent = optionalJsonString(data, "traceparent");
        invocation.tracestate = optionalJsonString(data, "tracestate");

        auto self = shared_from_this();
        if (!runDetached([self, handler, invocation, pending]() {
                self->executeToolAndRespond(handler, invocation, pending);
            })) {
            forgetExternalTool(requestId, pending);
        }
    } else if (event.type == "external_tool.completed") {
        // The request was settled elsewhere (or cancelled) before this session claimed it.
        const std::string requestId = jsonString(data, "requestId");
        if (requestId.empty()) return;
        std::lock_guard<std::mutex> lock(pendingToolsMutex_);
        auto it = pendingExternalTools_.find(requestId);
        if (it != pendingExternalTools_.end()) {
            it->second->cancelled.store(true);
            pendingExternalTools_.erase(it);
        }
    } else if (event.type == "permission.requested") {
        auto resolvedByHook = data.find("resolvedByHook");
        if (resolvedByHook != data.end() && resolvedByHook->is_boolean() && resolvedByHook->get<bool>()) return;
        PermissionHandler handler;
        {
            std::lock_guard<std::mutex> lock(permissionMutex_);
            handler = permissionHandler_;
        }
        if (!handler) return;
        const std::string requestId = jsonString(data, "requestId");
        auto permissionRequest = data.find("permissionRequest");
        if (requestId.empty() || permissionRequest == data.end() || !permissionRequest->is_object()) return;

        PermissionRequest request;
        request.kind = jsonString(*permissionRequest, "kind");
        request.toolCallId = optionalJsonString(*permissionRequest, "toolCallId");
        request.extra = *permissionRequest;
        request.requestId = requestId;
        if (data.contains("promptRequest") && !data["promptRequest"].is_null()) {
            request.promptRequest = data["promptRequest"];
        }

        auto self = shared_from_this();
        runDetached([self, handler, requestId, request]() {
            self->executePermissionAndRespond(handler, requestId, request);
        });
    } else if (event.type == "elicitation.requested") {
        ElicitationHandler handler;
        {
            std::lock_guard<std::mutex> lock(interactionMutex_);
            handler = elicitationHandler_;
        }
        if (!handler) return;
        ElicitationContext context;
        context.sessionId = sessionId;
        context.requestId = jsonString(data, "requestId");
        if (context.requestId.empty()) return;
        context.message = jsonString(data, "message");
        if (data.contains("requestedSchema") && !data["requestedSchema"].is_null()) {
            context.requestedSchema = data["requestedSchema"];
        }
        context.mode = optionalJsonString(data, "mode");
        context.elicitationSource = optionalJsonString(data, "elicitationSource");
        context.url = optionalJsonString(data, "url");
        if (data.contains("_meta") && !data["_meta"].is_null()) context.meta = data["_meta"];

        auto self = shared_from_this();
        runDetached([self, handler, context]() {
            self->executeElicitationAndRespond(handler, context);
        });
    } else if (event.type == "command.execute") {
        const std::string requestId = jsonString(data, "requestId");
        if (requestId.empty()) return;
        CommandContext context;
        context.sessionId = sessionId;
        context.command = jsonString(data, "command");
        context.commandName = jsonString(data, "commandName");
        context.args = jsonString(data, "args");

        auto self = shared_from_this();
        runDetached([self, requestId, context]() {
            self->executeCommandAndRespond(requestId, context);
        });
    } else if (event.type == "mcp.oauth_required") {
        McpAuthHandler handler;
        {
            std::lock_guard<std::mutex> lock(interactionMutex_);
            handler = mcpAuthHandler_;
        }
        const std::string requestId = jsonString(data, "requestId");
        if (!handler || requestId.empty()) return;

        auto self = shared_from_this();
        runDetached([self, handler, requestId]() {
            self->executeMcpAuthAndRespond(handler, requestId);
        });
    }
}

void CopilotSession::executeToolAndRespond(ToolHandler handler, ToolInvocation invocation,
                                           std::shared_ptr<PendingExternalTool> pending) {
    const std::string requestId = invocation.requestId;
    if (pending->cancelled.load() || disconnected_.load()) {
        forgetExternalTool(requestId, pending);
        return;
    }

    // Progress reporting is enabled only while the handler runs.
    auto reporter = std::make_shared<detail::ToolProgressReporter>();
    std::weak_ptr<CopilotSession> weakSelf = shared_from_this();
    reporter->send = [weakSelf, requestId](const std::string& message) {
        if (auto self = weakSelf.lock()) self->sendToolProgress(requestId, message);
    };
    invocation.progressReporter = reporter;

    bool failed = false;
    std::string errorMessage;
    nlohmann::json result;
    try {
        ToolResultObject toolResult = handler(invocation.arguments, invocation);
        result = toolResult;
    } catch (...) {
        failed = true;
        errorMessage = currentExceptionMessage("Tool handler failed");
    }
    reporter->disable();

    // Claim the request before answering: external_tool.completed for this request can
    // arrive before the answer's response and must not cancel the answer.
    if (!claimExternalTool(requestId, pending)) return;

    const nlohmann::json base = {{"sessionId", sessionId}, {"requestId", requestId}};
    if (!failed) {
        try {
            nlohmann::json params = base;
            params["result"] = result;
            // {"success": false} (answered elsewhere, or the request is gone) is not an error.
            client_->request("session.tools.handlePendingToolCall", params);
            return;
        } catch (...) {
            if (disconnected_.load()) return;
            // The result never reached the runtime, which is still waiting: answer with the failure.
            errorMessage = currentExceptionMessage("Failed to deliver the tool result");
        }
        try {
            nlohmann::json params = base;
            params["error"] = errorMessage;
            client_->request("session.tools.handlePendingToolCall", params);
        } catch (...) {
            // Nothing more can be done for this request.
        }
        return;
    }

    // Handler errors are initial replies too: retry a failed delivery once.
    for (int attempt = 0; attempt < 2; ++attempt) {
        try {
            nlohmann::json params = base;
            params["error"] = errorMessage;
            client_->request("session.tools.handlePendingToolCall", params);
            return;
        } catch (...) {
            if (disconnected_.load()) return;
        }
    }
}

bool CopilotSession::claimExternalTool(const std::string& requestId,
                                       const std::shared_ptr<PendingExternalTool>& pending) {
    std::lock_guard<std::mutex> lock(pendingToolsMutex_);
    auto it = pendingExternalTools_.find(requestId);
    if (it == pendingExternalTools_.end() || it->second != pending) return false;
    pendingExternalTools_.erase(it);
    return !disconnected_.load();
}

void CopilotSession::forgetExternalTool(const std::string& requestId,
                                        const std::shared_ptr<PendingExternalTool>& pending) {
    std::lock_guard<std::mutex> lock(pendingToolsMutex_);
    auto it = pendingExternalTools_.find(requestId);
    if (it != pendingExternalTools_.end() && it->second == pending) pendingExternalTools_.erase(it);
}

void CopilotSession::sendToolProgress(const std::string& requestId, const std::string& message) {
    if (disconnected_.load()) return;
    // Fire-and-forget: never blocks the handler, and errors (including -32601 from
    // runtimes without the method) are ignored.
    client_->requestFireAndForget("session.tools.reportProgress",
                                  {{"sessionId", sessionId}, {"requestId", requestId}, {"message", message}});
}

void CopilotSession::executePermissionAndRespond(PermissionHandler handler, std::string requestId,
                                                 PermissionRequest request) {
    nlohmann::json result;
    try {
        PermissionRequestResult decision = handler(request, sessionId);
        const std::string kind = detail::toProtocolPermissionKind(decision.kind);
        if (kind == PermissionResultKind::NoResult) return;
        result = {{"kind", kind}};
        if (decision.feedback && kind == PermissionResultKind::Reject) result["feedback"] = *decision.feedback;
    } catch (...) {
        result = {{"kind", PermissionResultKind::UserNotAvailable}};
    }
    if (disconnected_.load()) return;

    try {
        // Permission events reach every attached connection: {"success": false} means
        // another one answered first and is not an error.
        client_->request("session.permissions.handlePendingPermissionRequest",
                         {{"sessionId", sessionId}, {"requestId", requestId}, {"result", result}});
    } catch (...) {
        if (disconnected_.load() || result["kind"] == PermissionResultKind::UserNotAvailable) return;
        try {
            client_->request("session.permissions.handlePendingPermissionRequest",
                             {{"sessionId", sessionId},
                              {"requestId", requestId},
                              {"result", {{"kind", PermissionResultKind::UserNotAvailable}}}});
        } catch (...) {
            // Connection lost or RPC error: nothing more can be done.
        }
    }
}

void CopilotSession::executeElicitationAndRespond(ElicitationHandler handler, ElicitationContext context) {
    nlohmann::json result;
    try {
        ElicitationResult answer = handler(context);
        result = {{"action", answer.action.empty() ? std::string("cancel") : answer.action}};
        if (answer.content && !answer.content->is_null()) result["content"] = *answer.content;
        if (answer.meta) result["_meta"] = *answer.meta;
    } catch (...) {
        result = {{"action", "cancel"}};
    }
    if (disconnected_.load()) return;

    try {
        client_->request("session.ui.handlePendingElicitation",
                         {{"sessionId", sessionId}, {"requestId", context.requestId}, {"result", result}});
    } catch (...) {
        if (disconnected_.load() || result["action"] == "cancel") return;
        try {
            // Cancel so the request does not hang.
            client_->request("session.ui.handlePendingElicitation",
                             {{"sessionId", sessionId},
                              {"requestId", context.requestId},
                              {"result", {{"action", "cancel"}}}});
        } catch (...) {
            // Connection lost or RPC error: nothing more can be done.
        }
    }
}

void CopilotSession::executeCommandAndRespond(std::string requestId, CommandContext context) {
    CommandHandler handler;
    {
        std::lock_guard<std::mutex> lock(interactionMutex_);
        auto it = commandHandlers_.find(context.commandName);
        if (it != commandHandlers_.end()) handler = it->second;
    }

    nlohmann::json params = {{"sessionId", sessionId}, {"requestId", requestId}};
    if (!handler) {
        params["error"] = "Unknown command: " + context.commandName;
    } else {
        try {
            handler(context);
        } catch (...) {
            params["error"] = currentExceptionMessage("Command handler failed");
        }
    }
    if (disconnected_.load()) return;

    try {
        client_->request("session.commands.handlePendingCommand", params);
    } catch (...) {
        // Connection lost or RPC error: nothing more can be done.
    }
}

void CopilotSession::executeMcpAuthAndRespond(McpAuthHandler handler, std::string requestId) {
    nlohmann::json result = {{"kind", "cancelled"}};
    try {
        std::string token = handler(ProviderTokenArgs{sessionId});
        if (!token.empty()) result = {{"kind", "token"}, {"accessToken", token}};
    } catch (...) {
        // A failing handler cancels the request.
    }
    if (disconnected_.load()) return;

    try {
        client_->request("session.mcp.oauth.handlePendingRequest",
                         {{"sessionId", sessionId}, {"requestId", requestId}, {"result", result}});
    } catch (...) {
        // Connection lost or RPC error: nothing more can be done.
    }
}

void CopilotSession::markDisconnected() {
    disconnected_.store(true);
    std::lock_guard<std::mutex> lock(pendingToolsMutex_);
    for (auto& [requestId, pending] : pendingExternalTools_) {
        pending->cancelled.store(true);
    }
    pendingExternalTools_.clear();
}

// ============================================================================
// Tool Registration
// ============================================================================

void CopilotSession::registerTools(const std::vector<Tool>& tools) {
    std::lock_guard<std::mutex> lock(toolMutex_);
    toolHandlers_.clear();
    for (const auto& tool : tools) {
        if (!tool.name.empty() && tool.handler) {
            toolHandlers_[tool.name] = tool.handler;
        }
    }
}

ToolHandler CopilotSession::getToolHandler(const std::string& name) const {
    std::lock_guard<std::mutex> lock(toolMutex_);
    auto it = toolHandlers_.find(name);
    if (it != toolHandlers_.end()) return it->second;
    return nullptr;
}

// ============================================================================
// Permission Handling
// ============================================================================

void CopilotSession::registerPermissionHandler(PermissionHandler handler) {
    std::lock_guard<std::mutex> lock(permissionMutex_);
    permissionHandler_ = std::move(handler);
}

PermissionRequestResult CopilotSession::handlePermissionRequest(const PermissionRequest& request) {
    PermissionHandler handler;
    {
        std::lock_guard<std::mutex> lock(permissionMutex_);
        handler = permissionHandler_;
    }

    if (!handler) {
        return {"denied-no-approval-rule-and-could-not-request-from-user"};
    }

    try {
        return handler(request, sessionId);
    } catch (...) {
        return {"denied-no-approval-rule-and-could-not-request-from-user"};
    }
}

// ============================================================================
// User Input Handling
// ============================================================================

void CopilotSession::registerUserInputHandler(UserInputHandler handler) {
    std::lock_guard<std::mutex> lock(userInputMutex_);
    userInputHandler_ = std::move(handler);
}

UserInputResponse CopilotSession::handleUserInputRequest(const UserInputRequest& request) {
    UserInputHandler handler;
    {
        std::lock_guard<std::mutex> lock(userInputMutex_);
        handler = userInputHandler_;
    }

    if (!handler) {
        throw std::runtime_error("User input requested but no handler registered");
    }

    return handler(request, sessionId);
}

// ============================================================================
// Exit Plan Mode Handling
// ============================================================================

void CopilotSession::registerExitPlanModeHandler(ExitPlanModeHandler handler) {
    std::lock_guard<std::mutex> lock(exitPlanModeMutex_);
    exitPlanModeHandler_ = std::move(handler);
}

ExitPlanModeResponse CopilotSession::handleExitPlanModeRequest(const ExitPlanModeRequest& request) {
    ExitPlanModeHandler handler;
    {
        std::lock_guard<std::mutex> lock(exitPlanModeMutex_);
        handler = exitPlanModeHandler_;
    }

    if (!handler) {
        return {true}; // Default: approve
    }

    try {
        return handler(request);
    } catch (...) {
        return {true}; // Default: approve on error
    }
}

// ============================================================================
// Shell Authentication / Memory Store
// ============================================================================

void CopilotSession::registerShellAuthenticationHandler(ShellAuthenticationHandler handler) {
    std::lock_guard<std::mutex> lock(shellAuthenticationMutex_);
    shellAuthenticationHandler_ = std::move(handler);
}

ShellAuthenticationResponse CopilotSession::handleShellAuthenticationRequest(
    const ShellAuthenticationRequest& request, std::function<bool()> isCancelled) {
    ShellAuthenticationHandler handler;
    {
        std::lock_guard<std::mutex> lock(shellAuthenticationMutex_);
        handler = shellAuthenticationHandler_;
    }

    if (!handler) {
        return ShellAuthenticationResponse::cancel();
    }

    ShellAuthenticationInvocation invocation{sessionId, std::move(isCancelled)};
    return handler(request, invocation);
}

void CopilotSession::registerMemoryStoreHandler(MemoryStoreHandler handler) {
    std::lock_guard<std::mutex> lock(memoryStoreMutex_);
    memoryStoreHandler_ = std::move(handler);
}

bool CopilotSession::handleMemoryStore(const StoredMemory& memory) {
    MemoryStoreHandler handler;
    {
        std::lock_guard<std::mutex> lock(memoryStoreMutex_);
        handler = memoryStoreHandler_;
    }

    if (!handler) return false;
    handler(memory);
    return true;
}

// ============================================================================
// Elicitation / Commands / MCP OAuth / Host Policy Pre-Check
// ============================================================================

void CopilotSession::registerElicitationHandler(ElicitationHandler handler) {
    std::lock_guard<std::mutex> lock(interactionMutex_);
    elicitationHandler_ = std::move(handler);
}

void CopilotSession::registerCommands(const std::vector<CommandDefinition>& commands) {
    std::lock_guard<std::mutex> lock(interactionMutex_);
    commandHandlers_.clear();
    for (const auto& command : commands) {
        if (!command.name.empty() && command.handler) {
            commandHandlers_[command.name] = command.handler;
        }
    }
}

void CopilotSession::registerMcpAuthHandler(McpAuthHandler handler) {
    std::lock_guard<std::mutex> lock(interactionMutex_);
    mcpAuthHandler_ = std::move(handler);
}

void CopilotSession::registerHostPolicyPreCheckHandler(HostPolicyPreCheckHandler handler) {
    std::lock_guard<std::mutex> lock(interactionMutex_);
    hostPolicyPreCheckHandler_ = std::move(handler);
}

HostPolicyPreCheckHandler CopilotSession::getHostPolicyPreCheckHandler() const {
    if (disconnected_.load()) return nullptr;
    std::lock_guard<std::mutex> lock(interactionMutex_);
    return hostPolicyPreCheckHandler_;
}

// ============================================================================
// Hooks Handling
// ============================================================================

void CopilotSession::registerHooks(const SessionHooks& hooks) {
    std::lock_guard<std::mutex> lock(hooksMutex_);
    hooks_ = hooks;
}

nlohmann::json CopilotSession::handleHooksInvoke(const std::string& hookType,
                                                  const nlohmann::json& input) {
    std::optional<SessionHooks> hooks;
    {
        std::lock_guard<std::mutex> lock(hooksMutex_);
        hooks = hooks_;
    }

    if (!hooks) return nullptr;

    try {
        if (hookType == "preToolUse" && hooks->onPreToolUse) {
            auto hookInput = input.get<PreToolUseHookInput>();
            auto result = hooks->onPreToolUse(hookInput, sessionId);
            if (result) return *result;
        } else if (hookType == "postToolUse" && hooks->onPostToolUse) {
            auto hookInput = input.get<PostToolUseHookInput>();
            auto result = hooks->onPostToolUse(hookInput, sessionId);
            if (result) return *result;
        } else if (hookType == "userPromptSubmitted" && hooks->onUserPromptSubmitted) {
            auto hookInput = input.get<UserPromptSubmittedHookInput>();
            auto result = hooks->onUserPromptSubmitted(hookInput, sessionId);
            if (result) return *result;
        } else if (hookType == "userPromptTransformed" && hooks->onUserPromptTransformed) {
            auto hookInput = input.get<UserPromptSubmittedHookInput>();
            auto result = hooks->onUserPromptTransformed(hookInput, sessionId);
            if (result) return *result;
        } else if (hookType == "sessionStart" && hooks->onSessionStart) {
            auto hookInput = input.get<SessionStartHookInput>();
            auto result = hooks->onSessionStart(hookInput, sessionId);
            if (result) return *result;
        } else if (hookType == "sessionEnd" && hooks->onSessionEnd) {
            auto hookInput = input.get<SessionEndHookInput>();
            auto result = hooks->onSessionEnd(hookInput, sessionId);
            if (result) return *result;
        } else if (hookType == "errorOccurred" && hooks->onErrorOccurred) {
            auto hookInput = input.get<ErrorOccurredHookInput>();
            auto result = hooks->onErrorOccurred(hookInput, sessionId);
            if (result) return *result;
        } else if (hookType == "subagentStart" && hooks->onSubagentStart) {
            auto hookInput = input.get<SubagentStartHookInput>();
            auto result = hooks->onSubagentStart(hookInput, sessionId);
            if (result) return *result;
        } else if (hookType == "subagentStop" && hooks->onSubagentStop) {
            auto hookInput = input.get<SubagentStopHookInput>();
            auto result = hooks->onSubagentStop(hookInput, sessionId);
            if (result) return *result;
        }
    } catch (...) {
        // Hook handler error, return null
    }

    return nullptr;
}

// ============================================================================
// Messages / Destroy / Abort
// ============================================================================

std::vector<SessionEvent> CopilotSession::getMessages() {
    auto result = client_->request("session.getMessages", {{"sessionId", sessionId}});
    std::vector<SessionEvent> events;
    if (result.contains("events")) {
        for (const auto& e : result["events"]) {
            events.push_back(e.get<SessionEvent>());
        }
    }
    return events;
}

nlohmann::json CopilotSession::getMetadata() {
    auto result = client_->request("session.getMetadata", {{"sessionId", sessionId}});
    return result;
}

nlohmann::json CopilotSession::setAutoTier(const std::optional<std::string>& autoTier) {
    nlohmann::json params = {{"sessionId", sessionId}};
    params["autoTier"] = autoTier ? nlohmann::json(*autoTier) : nlohmann::json(nullptr);
    return client_->request("session.model.switchAutoTier", params);
}

nlohmann::json CopilotSession::getManagedSettings() {
    return client_->request("session.managedSettings.get", {{"sessionId", sessionId}});
}

nlohmann::json CopilotSession::recheckPolicyHelper() {
    return client_->request("session.managedSettings.recheckPolicyHelper", {{"sessionId", sessionId}});
}

PermissionModeResult CopilotSession::setPermissionMode(const std::string& mode) {
    auto result = client_->request("session.permissions.setMode",
                                   {{"sessionId", sessionId}, {"mode", mode}});
    return result.is_object() ? result.get<PermissionModeResult>() : PermissionModeResult{};
}

PermissionsCapabilities CopilotSession::getPermissionCapabilities() {
    auto result = client_->request("session.permissions.getCapabilities", {{"sessionId", sessionId}});
    return result.is_object() ? result.get<PermissionsCapabilities>() : PermissionsCapabilities{};
}

nlohmann::json CopilotSession::configurePermissions(const nlohmann::json& params) {
    nlohmann::json payload = params.is_object() ? params : nlohmann::json::object();
    payload["sessionId"] = sessionId;
    return client_->request("session.permissions.configure", payload);
}

void CopilotSession::destroy() {
    try {
        client_->request("session.detach", {{"sessionId", sessionId}});
    } catch (const std::exception& e) {
        // Older CLIs do not implement session.detach; fall back to session.destroy.
        if (!isMethodNotFoundError(e)) throw;
        client_->request("session.destroy", {{"sessionId", sessionId}});
    }

    // Clear all handlers
    markDisconnected();
    std::function<void()> onDisconnected;
    {
        std::lock_guard<std::mutex> lock(handlerMutex_);
        handlers_.clear();
        onDisconnected.swap(onDisconnected_);
    }
    {
        std::lock_guard<std::mutex> lock(interactionMutex_);
        elicitationHandler_ = nullptr;
        commandHandlers_.clear();
        mcpAuthHandler_ = nullptr;
        hostPolicyPreCheckHandler_ = nullptr;
    }
    {
        std::lock_guard<std::mutex> lock(toolMutex_);
        toolHandlers_.clear();
    }
    {
        std::lock_guard<std::mutex> lock(permissionMutex_);
        permissionHandler_ = nullptr;
    }
    {
        std::lock_guard<std::mutex> lock(userInputMutex_);
        userInputHandler_ = nullptr;
    }
    {
        std::lock_guard<std::mutex> lock(exitPlanModeMutex_);
        exitPlanModeHandler_ = nullptr;
    }
    {
        std::lock_guard<std::mutex> lock(shellAuthenticationMutex_);
        shellAuthenticationHandler_ = nullptr;
    }
    {
        std::lock_guard<std::mutex> lock(memoryStoreMutex_);
        memoryStoreHandler_ = nullptr;
    }

    if (onDisconnected) {
        onDisconnected();
    }
}

void CopilotSession::abort() {
    client_->request("session.abort", {{"sessionId", sessionId}});
}

} // namespace copilot
