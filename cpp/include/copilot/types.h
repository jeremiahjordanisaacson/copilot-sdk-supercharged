/*---------------------------------------------------------------------------------------------
 *  Copyright (c) Microsoft Corporation. All rights reserved.
 *--------------------------------------------------------------------------------------------*/

#pragma once

#include <cstdint>
#include <cstdio>
#include <functional>
#include <map>
#include <memory>
#include <mutex>
#include <optional>
#include <string>
#include <utility>
#include <vector>

#include <nlohmann/json.hpp>

namespace copilot {

// ============================================================================
// Connection State
// ============================================================================

enum class ConnectionState {
    Disconnected,
    Connecting,
    Connected,
    Error
};

inline std::string connectionStateToString(ConnectionState state) {
    switch (state) {
        case ConnectionState::Disconnected: return "disconnected";
        case ConnectionState::Connecting:   return "connecting";
        case ConnectionState::Connected:    return "connected";
        case ConnectionState::Error:        return "error";
    }
    return "unknown";
}

// ============================================================================
// Tool Types
// ============================================================================

/// Result type for a tool invocation.
using ToolResultType = std::string; // "success", "failure", "rejected", "denied"

/// Binary result payload from a tool.
struct ToolBinaryResult {
    std::string data;
    std::string mimeType;
    std::string type;
    std::optional<std::string> description;
};

inline void to_json(nlohmann::json& j, const ToolBinaryResult& r) {
    j = {{"data", r.data}, {"mimeType", r.mimeType}, {"type", r.type}};
    if (r.description) j["description"] = *r.description;
}

inline void from_json(const nlohmann::json& j, ToolBinaryResult& r) {
    j.at("data").get_to(r.data);
    j.at("mimeType").get_to(r.mimeType);
    j.at("type").get_to(r.type);
    if (j.contains("description")) r.description = j["description"].get<std::string>();
}

/// Structured result object returned by tools.
struct ToolResultObject {
    std::string textResultForLlm;
    std::vector<ToolBinaryResult> binaryResultsForLlm;
    ToolResultType resultType = "success";
    std::optional<std::string> error;
    std::optional<std::string> sessionLog;
    std::optional<nlohmann::json> toolTelemetry;
};

inline void to_json(nlohmann::json& j, const ToolResultObject& r) {
    j = {{"textResultForLlm", r.textResultForLlm}, {"resultType", r.resultType}};
    if (!r.binaryResultsForLlm.empty()) j["binaryResultsForLlm"] = r.binaryResultsForLlm;
    if (r.error) j["error"] = *r.error;
    if (r.sessionLog) j["sessionLog"] = *r.sessionLog;
    if (r.toolTelemetry) j["toolTelemetry"] = *r.toolTelemetry;
    else j["toolTelemetry"] = nlohmann::json::object();
}

inline void from_json(const nlohmann::json& j, ToolResultObject& r) {
    j.at("textResultForLlm").get_to(r.textResultForLlm);
    j.at("resultType").get_to(r.resultType);
    if (j.contains("binaryResultsForLlm")) j["binaryResultsForLlm"].get_to(r.binaryResultsForLlm);
    if (j.contains("error")) r.error = j["error"].get<std::string>();
    if (j.contains("sessionLog")) r.sessionLog = j["sessionLog"].get<std::string>();
    if (j.contains("toolTelemetry")) r.toolTelemetry = j["toolTelemetry"];
}

namespace detail {

/// Shared state behind ToolInvocation::reportProgress(). The SDK creates one per
/// external tool request and disables it when the handler returns or throws.
struct ToolProgressReporter {
    std::mutex mutex;
    std::function<void(const std::string&)> send; // empty once disabled

    void disable() {
        std::lock_guard<std::mutex> lock(mutex);
        send = nullptr;
    }
};

} // namespace detail

/// Context for a tool invocation, passed to the handler.
struct ToolInvocation {
    std::string sessionId;
    std::string toolCallId;
    std::string toolName;
    nlohmann::json arguments;
    /// The runtime's pending request id for this call (`external_tool.requested` requestId).
    std::string requestId;
    /// W3C trace context of the call, when the runtime sends one.
    std::optional<std::string> traceparent;
    std::optional<std::string> tracestate;
    /// @internal Progress state shared by copies of this invocation (set by the SDK).
    std::shared_ptr<detail::ToolProgressReporter> progressReporter;

    /// Reports progress for this tool call (`session.tools.reportProgress`, experimental).
    /// The runtime publishes each message verbatim as a `tool.execution_progress` event
    /// (data.toolCallId, data.progressMessage). Best-effort: the call returns without
    /// waiting for the runtime, failures (including runtimes without the method) are
    /// ignored and never fail the tool call, and the call does nothing once the handler
    /// has returned or thrown, after the session or client disconnects, or on an
    /// invocation the SDK did not create.
    void reportProgress(const std::string& message) const {
        if (!progressReporter) return;
        std::function<void(const std::string&)> send;
        {
            std::lock_guard<std::mutex> lock(progressReporter->mutex);
            send = progressReporter->send;
        }
        if (!send) return;
        try {
            send(message);
        } catch (...) {
            // Progress is best-effort and must never fail the tool call.
        }
    }
};

/// Handler function type for tool execution.
/// Returns a ToolResultObject.
using ToolHandler = std::function<ToolResultObject(const nlohmann::json& args, const ToolInvocation& invocation)>;

/// Definition of a tool that can be registered with a session.
struct Tool {
    std::string name;
    std::optional<std::string> description;
    std::optional<nlohmann::json> parameters; // JSON Schema
    ToolHandler handler;
    /// Safe to retry: repeated calls with the same arguments have no additional effect.
    std::optional<bool> idempotent;
};

// ============================================================================
// System Message Configuration
// ============================================================================

/// Known system prompt section identifiers for the "customize" mode.
namespace SystemPromptSection {
    inline constexpr const char* Identity = "identity";
    inline constexpr const char* Tone = "tone";
    inline constexpr const char* ToolEfficiency = "tool_efficiency";
    inline constexpr const char* EnvironmentContext = "environment_context";
    inline constexpr const char* CodeChangeRules = "code_change_rules";
    inline constexpr const char* Guidelines = "guidelines";
    inline constexpr const char* Safety = "safety";
    inline constexpr const char* ToolInstructions = "tool_instructions";
    inline constexpr const char* CustomInstructions = "custom_instructions";
    inline constexpr const char* LastInstructions = "last_instructions";
}

/// Override action for a system prompt section.
namespace SectionOverrideAction {
    inline constexpr const char* Replace = "replace";
    inline constexpr const char* Remove = "remove";
    inline constexpr const char* Append = "append";
    inline constexpr const char* Prepend = "prepend";
}

/// Override operation for a single system prompt section.
struct SectionOverride {
    std::string action;
    std::optional<std::string> content;
};

inline void to_json(nlohmann::json& j, const SectionOverride& o) {
    j = {{"action", o.action}};
    if (o.content) j["content"] = *o.content;
}

inline void from_json(const nlohmann::json& j, SectionOverride& o) {
    j.at("action").get_to(o.action);
    if (j.contains("content")) o.content = j["content"].get<std::string>();
}

/// System message configuration for session creation.
///
/// Supports "append" (default), "replace", and "customize" modes.
struct SystemMessageConfig {
    std::string mode;    // "append", "replace", or "customize"
    std::string content;
    std::optional<std::map<std::string, SectionOverride>> sections; // "customize" mode only
};

inline void to_json(nlohmann::json& j, const SystemMessageConfig& c) {
    j = nlohmann::json::object();
    if (!c.mode.empty()) j["mode"] = c.mode;
    if (!c.content.empty()) j["content"] = c.content;
    if (c.sections) j["sections"] = *c.sections;
}

// ============================================================================
// Provider Configuration
// ============================================================================

struct AzureProviderOptions {
    std::optional<std::string> apiVersion;
};

inline void to_json(nlohmann::json& j, const AzureProviderOptions& o) {
    j = nlohmann::json::object();
    if (o.apiVersion) j["apiVersion"] = *o.apiVersion;
}

/// Product serving a BYOK model (`ProviderConfig::modelProvider`), reported in telemetry.
namespace ModelProvider {
    inline constexpr const char* OpenAI = "openai";
    inline constexpr const char* Anthropic = "anthropic";
    inline constexpr const char* AzureOpenAI = "azure_openai";
    inline constexpr const char* Ollama = "ollama";
    inline constexpr const char* LmStudio = "lm_studio";
    inline constexpr const char* FoundryLocal = "foundry_local";
    inline constexpr const char* LlamaCpp = "llama_cpp";
}

struct ProviderConfig {
    std::optional<std::string> type;       // "openai", "azure", "anthropic"
    std::optional<std::string> wireApi;    // "completions", "responses"
    std::string baseUrl;
    std::optional<std::string> apiKey;
    std::optional<std::string> bearerToken;
    std::optional<AzureProviderOptions> azure;
    /// Product serving the model (see ModelProvider), e.g. "ollama" or "azure_openai".
    std::optional<std::string> modelProvider;
    /// Command whose stdout is used as the API key; run by the runtime before each request.
    std::optional<std::string> apiKeyCommand;
};

inline void to_json(nlohmann::json& j, const ProviderConfig& c) {
    j = {{"baseUrl", c.baseUrl}};
    if (c.type) j["type"] = *c.type;
    if (c.wireApi) j["wireApi"] = *c.wireApi;
    if (c.apiKey) j["apiKey"] = *c.apiKey;
    if (c.bearerToken) j["bearerToken"] = *c.bearerToken;
    if (c.azure) j["azure"] = *c.azure;
    if (c.modelProvider) j["modelProvider"] = *c.modelProvider;
    if (c.apiKeyCommand) j["apiKeyCommand"] = *c.apiKeyCommand;
}

// ============================================================================
// MCP Server Configuration
// ============================================================================

/// Configuration for a local/stdio MCP server.
struct MCPStdioServerConfig {
    std::vector<std::string> tools;
    std::optional<std::string> type;     // "local" or "stdio"
    std::optional<int> timeout;          // Tool call timeout in ms
    std::string command;
    std::vector<std::string> args;
    std::optional<std::map<std::string, std::string>> env;
    std::optional<std::string> cwd;
    /// Whether this server's tools may be deferred behind tool search (`deferTools`):
    /// ToolDefer::Auto lets the runtime defer them, ToolDefer::Never keeps them in the
    /// model's initial tool list even when tool search is enabled; unset uses the
    /// runtime default.
    std::optional<std::string> deferTools;
};

inline void to_json(nlohmann::json& j, const MCPStdioServerConfig& c) {
    j = {{"tools", c.tools}, {"command", c.command}, {"args", c.args}};
    if (c.type) j["type"] = *c.type;
    if (c.timeout) j["timeout"] = *c.timeout;
    if (c.env) j["env"] = *c.env;
    if (c.cwd) j["cwd"] = *c.cwd;
    if (c.deferTools) j["deferTools"] = *c.deferTools;
}

inline void from_json(const nlohmann::json& j, MCPStdioServerConfig& c) {
    j.at("tools").get_to(c.tools);
    j.at("command").get_to(c.command);
    if (j.contains("args")) j["args"].get_to(c.args);
    if (j.contains("type")) c.type = j["type"].get<std::string>();
    if (j.contains("timeout")) c.timeout = j["timeout"].get<int>();
    if (j.contains("env")) c.env = j["env"].get<std::map<std::string, std::string>>();
    if (j.contains("cwd")) c.cwd = j["cwd"].get<std::string>();
    if (j.contains("deferTools") && j["deferTools"].is_string()) c.deferTools = j["deferTools"].get<std::string>();
}

/// Configuration for a remote MCP server (HTTP or SSE).
struct MCPHTTPServerConfig {
    std::vector<std::string> tools;
    std::string type;                    // "http" or "sse"
    std::optional<int> timeout;          // Tool call timeout in ms
    std::string url;
    std::optional<std::map<std::string, std::string>> headers;
    /// Whether this server's tools may be deferred behind tool search (`deferTools`):
    /// ToolDefer::Auto or ToolDefer::Never; unset uses the runtime default.
    std::optional<std::string> deferTools;
};

inline void to_json(nlohmann::json& j, const MCPHTTPServerConfig& c) {
    j = {{"tools", c.tools}, {"type", c.type}, {"url", c.url}};
    if (c.timeout) j["timeout"] = *c.timeout;
    if (c.headers) j["headers"] = *c.headers;
    if (c.deferTools) j["deferTools"] = *c.deferTools;
}

inline void from_json(const nlohmann::json& j, MCPHTTPServerConfig& c) {
    j.at("tools").get_to(c.tools);
    j.at("type").get_to(c.type);
    j.at("url").get_to(c.url);
    if (j.contains("timeout")) c.timeout = j["timeout"].get<int>();
    if (j.contains("headers")) c.headers = j["headers"].get<std::map<std::string, std::string>>();
    if (j.contains("deferTools") && j["deferTools"].is_string()) c.deferTools = j["deferTools"].get<std::string>();
}

/// MCP server config stored as JSON to support both stdio and HTTP variants.
using MCPServerConfig = nlohmann::json;

// ============================================================================
// Custom Agent Configuration
// ============================================================================

struct CustomAgentConfig {
    std::string name;
    std::optional<std::string> displayName;
    std::optional<std::string> description;
    std::optional<std::vector<std::string>> tools;
    std::string prompt;
    std::optional<std::map<std::string, MCPServerConfig>> mcpServers;
    std::optional<bool> infer;

    /// List of skill names to preload into this agent's context.
    std::optional<std::vector<std::string>> skills;

    /// JSON schema describing the arguments accepted by an agent factory.
    std::optional<nlohmann::json> argsSchema;
};

inline void to_json(nlohmann::json& j, const CustomAgentConfig& c) {
    j = {{"name", c.name}, {"prompt", c.prompt}};
    if (c.displayName) j["displayName"] = *c.displayName;
    if (c.description) j["description"] = *c.description;
    if (c.tools) j["tools"] = *c.tools;
    if (c.mcpServers) j["mcpServers"] = *c.mcpServers;
    if (c.infer) j["infer"] = *c.infer;
    if (c.skills) j["skills"] = *c.skills;
    if (c.argsSchema) j["argsSchema"] = *c.argsSchema;
}

// ============================================================================
// Infinite Session Configuration
// ============================================================================

struct InfiniteSessionConfig {
    std::optional<bool> enabled;
    std::optional<double> backgroundCompactionThreshold;
    std::optional<double> bufferExhaustionThreshold;
};

inline void to_json(nlohmann::json& j, const InfiniteSessionConfig& c) {
    j = nlohmann::json::object();
    if (c.enabled) j["enabled"] = *c.enabled;
    if (c.backgroundCompactionThreshold) j["backgroundCompactionThreshold"] = *c.backgroundCompactionThreshold;
    if (c.bufferExhaustionThreshold) j["bufferExhaustionThreshold"] = *c.bufferExhaustionThreshold;
}

// ============================================================================
// Permission Types
// ============================================================================

struct PermissionRequest {
    std::string kind; // "custom-tool", "shell", "write", "mcp", "read", "url", ...
    std::optional<std::string> toolCallId;
    nlohmann::json extra; // Additional fields vary by kind
    /// Pending request id from the `permission.requested` event (answered by the SDK).
    std::optional<std::string> requestId;
    /// The user-facing gate (`promptRequest`), when the runtime sends one.
    std::optional<nlohmann::json> promptRequest;
};

inline void from_json(const nlohmann::json& j, PermissionRequest& r) {
    j.at("kind").get_to(r.kind);
    if (j.contains("toolCallId")) r.toolCallId = j["toolCallId"].get<std::string>();
    r.extra = j;
}

/// Permission decision kinds (PermissionRequestResult::kind).
///
/// Protocol 4 answers `permission.requested` with ApproveOnce, ApproveForSession,
/// ApproveForLocation, Reject or UserNotAvailable; NoResult leaves the request
/// unanswered (for example when another client owns the decision). The legacy values
/// stay accepted as aliases: Approved is sent as ApproveOnce and every Denied* value as
/// Reject.
namespace PermissionResultKind {
    inline constexpr const char* ApproveOnce = "approve-once";
    inline constexpr const char* ApproveForSession = "approve-for-session";
    inline constexpr const char* ApproveForLocation = "approve-for-location";
    inline constexpr const char* Reject = "reject";
    inline constexpr const char* UserNotAvailable = "user-not-available";
    inline constexpr const char* NoResult = "no-result";
    /// Legacy alias of ApproveOnce.
    inline constexpr const char* Approved = "approved";
    /// Legacy aliases of Reject.
    inline constexpr const char* DeniedByRules = "denied-by-rules";
    inline constexpr const char* DeniedInteractivelyByUser = "denied-interactively-by-user";
    inline constexpr const char* DeniedNoApprovalRule = "denied-no-approval-rule-and-could-not-request-from-user";
}

struct PermissionRequestResult {
    std::string kind; // see PermissionResultKind ("approve-once", "reject", legacy "approved", ...)
    std::optional<nlohmann::json> rules;
    /// Optional feedback sent with a Reject decision.
    std::optional<std::string> feedback;
};

inline void to_json(nlohmann::json& j, const PermissionRequestResult& r) {
    j = {{"kind", r.kind}};
    if (r.rules) j["rules"] = *r.rules;
    if (r.feedback) j["feedback"] = *r.feedback;
}

namespace detail {

/// Maps a permission result kind onto the protocol 4 decision kinds: "approved" becomes
/// "approve-once", every legacy denial becomes "reject", and an empty kind becomes
/// "user-not-available". Protocol 4 kinds and "no-result" pass through unchanged.
inline std::string toProtocolPermissionKind(const std::string& kind) {
    if (kind.empty()) return PermissionResultKind::UserNotAvailable;
    if (kind == PermissionResultKind::Approved) return PermissionResultKind::ApproveOnce;
    if (kind.rfind("denied", 0) == 0) return PermissionResultKind::Reject;
    return kind;
}

} // namespace detail

/// Handler for permission requests.
using PermissionHandler = std::function<PermissionRequestResult(
    const PermissionRequest& request, const std::string& sessionId)>;

// ============================================================================
// User Input Types
// ============================================================================

/// Image support advertised by a `userInput.request` (UserInputRequest::imageAttachmentConstraints).
/// Absent when the runtime does not accept images in the answer.
struct UserInputImageAttachmentConstraints {
    /// MIME types the runtime accepts, such as "image/png".
    std::vector<std::string> allowedMimeTypes;
    /// Maximum size of one image, in bytes.
    int64_t maxBytesPerImage = 0;
    /// Maximum number of images in one answer.
    int64_t maxCount = 0;
};

inline void from_json(const nlohmann::json& j, UserInputImageAttachmentConstraints& c) {
    c.allowedMimeTypes.clear();
    if (j.contains("allowedMimeTypes") && j["allowedMimeTypes"].is_array()) {
        for (const auto& t : j["allowedMimeTypes"]) {
            if (t.is_string()) c.allowedMimeTypes.push_back(t.get<std::string>());
        }
    }
    c.maxBytesPerImage = j.contains("maxBytesPerImage") && j["maxBytesPerImage"].is_number()
        ? j["maxBytesPerImage"].get<int64_t>() : 0;
    c.maxCount = j.contains("maxCount") && j["maxCount"].is_number() ? j["maxCount"].get<int64_t>() : 0;
}

/// An inline image attached to an ask_user answer (UserInputResponse::attachments).
/// The wire `type` is always "image". The runtime enforces the advertised MIME types,
/// size and count limits.
struct UserInputImageAttachment {
    /// Base64-encoded image bytes.
    std::string data;
    /// MIME type of the image, such as "image/png".
    std::string mimeType;
    std::optional<std::string> description;
    std::optional<std::string> displayName;
};

inline void to_json(nlohmann::json& j, const UserInputImageAttachment& a) {
    j = {{"type", "image"}, {"data", a.data}, {"mimeType", a.mimeType}};
    if (a.description) j["description"] = *a.description;
    if (a.displayName) j["displayName"] = *a.displayName;
}

struct UserInputRequest {
    std::string question;
    std::optional<std::vector<std::string>> choices;
    std::optional<bool> allowFreeform;
    /// Pending request id, when the runtime sends one.
    std::optional<std::string> requestId;
    /// Image support for the answer; std::nullopt when the runtime does not accept images.
    std::optional<UserInputImageAttachmentConstraints> imageAttachmentConstraints;
    /// The request's opaque `_meta` object, when the runtime sends one.
    std::optional<nlohmann::json> meta;
};

inline void from_json(const nlohmann::json& j, UserInputRequest& r) {
    j.at("question").get_to(r.question);
    if (j.contains("choices")) r.choices = j["choices"].get<std::vector<std::string>>();
    if (j.contains("allowFreeform")) r.allowFreeform = j["allowFreeform"].get<bool>();
    if (j.contains("requestId") && j["requestId"].is_string()) r.requestId = j["requestId"].get<std::string>();
    if (j.contains("imageAttachmentConstraints") && j["imageAttachmentConstraints"].is_object()) {
        r.imageAttachmentConstraints = j["imageAttachmentConstraints"].get<UserInputImageAttachmentConstraints>();
    }
    if (j.contains("_meta") && j["_meta"].is_object()) r.meta = j["_meta"];
}

struct UserInputResponse {
    std::string answer;
    bool wasFreeform = false;
    /// Images attached to the answer, only valid when the request advertised
    /// imageAttachmentConstraints. Sent only when set. Image-only answers use an
    /// empty answer and wasFreeform = true.
    std::optional<std::vector<UserInputImageAttachment>> attachments;
};

inline void to_json(nlohmann::json& j, const UserInputResponse& r) {
    j = {{"answer", r.answer}, {"wasFreeform", r.wasFreeform}};
    if (r.attachments) j["attachments"] = *r.attachments;
}

/// Handler for user input requests.
using UserInputHandler = std::function<UserInputResponse(
    const UserInputRequest& request, const std::string& sessionId)>;

/// Request passed to the exit-plan-mode handler.
struct ExitPlanModeRequest {
    std::string sessionId;
    std::string summary;
    std::optional<std::string> planContent;
    std::vector<std::string> actions;
    std::string recommendedAction;
};

inline void from_json(const nlohmann::json& j, ExitPlanModeRequest& r) {
    if (j.contains("sessionId")) j.at("sessionId").get_to(r.sessionId);
    if (j.contains("summary")) j.at("summary").get_to(r.summary);
    if (j.contains("planContent")) r.planContent = j["planContent"].get<std::string>();
    if (j.contains("actions")) r.actions = j["actions"].get<std::vector<std::string>>();
    if (j.contains("recommendedAction")) j.at("recommendedAction").get_to(r.recommendedAction);
}

/// Response returned from the exit-plan-mode handler.
struct ExitPlanModeResponse {
    bool approved = false;
    std::optional<std::string> selectedAction;
    std::optional<std::string> feedback;
};

inline void to_json(nlohmann::json& j, const ExitPlanModeResponse& r) {
    j = {{"approved", r.approved}};
    if (r.selectedAction) j["selectedAction"] = *r.selectedAction;
    if (r.feedback) j["feedback"] = *r.feedback;
}

/// Handler for exit-plan-mode requests.
using ExitPlanModeHandler = std::function<ExitPlanModeResponse(
    const ExitPlanModeRequest& request)>;

// ============================================================================
// Hook Types
// ============================================================================

struct PreToolUseHookInput {
    int64_t timestamp = 0;
    std::string cwd;
    std::string toolName;
    nlohmann::json toolArgs;
};

inline void from_json(const nlohmann::json& j, PreToolUseHookInput& i) {
    if (j.contains("timestamp")) j["timestamp"].get_to(i.timestamp);
    if (j.contains("cwd")) j["cwd"].get_to(i.cwd);
    if (j.contains("toolName")) j["toolName"].get_to(i.toolName);
    if (j.contains("toolArgs")) i.toolArgs = j["toolArgs"];
}

struct PreToolUseHookOutput {
    std::optional<std::string> permissionDecision; // "allow", "deny", "ask"
    std::optional<std::string> permissionDecisionReason;
    std::optional<nlohmann::json> modifiedArgs;
    std::optional<std::string> additionalContext;
    std::optional<bool> suppressOutput;
    /// Opaque decision context returned with the permission reply.
    std::optional<nlohmann::json> decisionContext;
};

inline void to_json(nlohmann::json& j, const PreToolUseHookOutput& o) {
    j = nlohmann::json::object();
    if (o.permissionDecision) j["permissionDecision"] = *o.permissionDecision;
    if (o.permissionDecisionReason) j["permissionDecisionReason"] = *o.permissionDecisionReason;
    if (o.modifiedArgs) j["modifiedArgs"] = *o.modifiedArgs;
    if (o.additionalContext) j["additionalContext"] = *o.additionalContext;
    if (o.suppressOutput) j["suppressOutput"] = *o.suppressOutput;
    if (o.decisionContext) j["decisionContext"] = *o.decisionContext;
}

using PreToolUseHandler = std::function<std::optional<PreToolUseHookOutput>(
    const PreToolUseHookInput& input, const std::string& sessionId)>;

struct PostToolUseHookInput {
    int64_t timestamp = 0;
    std::string cwd;
    std::string toolName;
    nlohmann::json toolArgs;
    nlohmann::json toolResult;
};

inline void from_json(const nlohmann::json& j, PostToolUseHookInput& i) {
    if (j.contains("timestamp")) j["timestamp"].get_to(i.timestamp);
    if (j.contains("cwd")) j["cwd"].get_to(i.cwd);
    if (j.contains("toolName")) j["toolName"].get_to(i.toolName);
    if (j.contains("toolArgs")) i.toolArgs = j["toolArgs"];
    if (j.contains("toolResult")) i.toolResult = j["toolResult"];
}

struct PostToolUseHookOutput {
    std::optional<nlohmann::json> modifiedResult;
    std::optional<std::string> additionalContext;
    std::optional<bool> suppressOutput;
};

inline void to_json(nlohmann::json& j, const PostToolUseHookOutput& o) {
    j = nlohmann::json::object();
    if (o.modifiedResult) j["modifiedResult"] = *o.modifiedResult;
    if (o.additionalContext) j["additionalContext"] = *o.additionalContext;
    if (o.suppressOutput) j["suppressOutput"] = *o.suppressOutput;
}

using PostToolUseHandler = std::function<std::optional<PostToolUseHookOutput>(
    const PostToolUseHookInput& input, const std::string& sessionId)>;

struct UserPromptSubmittedHookInput {
    int64_t timestamp = 0;
    std::string cwd;
    std::string prompt;
};

inline void from_json(const nlohmann::json& j, UserPromptSubmittedHookInput& i) {
    if (j.contains("timestamp")) j["timestamp"].get_to(i.timestamp);
    if (j.contains("cwd")) j["cwd"].get_to(i.cwd);
    if (j.contains("prompt")) j["prompt"].get_to(i.prompt);
}

struct UserPromptSubmittedHookOutput {
    std::optional<std::string> modifiedPrompt;
    std::optional<std::string> additionalContext;
    std::optional<bool> suppressOutput;
};

inline void to_json(nlohmann::json& j, const UserPromptSubmittedHookOutput& o) {
    j = nlohmann::json::object();
    if (o.modifiedPrompt) j["modifiedPrompt"] = *o.modifiedPrompt;
    if (o.additionalContext) j["additionalContext"] = *o.additionalContext;
    if (o.suppressOutput) j["suppressOutput"] = *o.suppressOutput;
}

using UserPromptSubmittedHandler = std::function<std::optional<UserPromptSubmittedHookOutput>(
    const UserPromptSubmittedHookInput& input, const std::string& sessionId)>;

struct SessionStartHookInput {
    int64_t timestamp = 0;
    std::string cwd;
    std::string source; // "startup", "resume", "new"
    std::optional<std::string> initialPrompt;
};

inline void from_json(const nlohmann::json& j, SessionStartHookInput& i) {
    if (j.contains("timestamp")) j["timestamp"].get_to(i.timestamp);
    if (j.contains("cwd")) j["cwd"].get_to(i.cwd);
    if (j.contains("source")) j["source"].get_to(i.source);
    if (j.contains("initialPrompt")) i.initialPrompt = j["initialPrompt"].get<std::string>();
}

struct SessionStartHookOutput {
    std::optional<std::string> additionalContext;
    std::optional<nlohmann::json> modifiedConfig;
};

inline void to_json(nlohmann::json& j, const SessionStartHookOutput& o) {
    j = nlohmann::json::object();
    if (o.additionalContext) j["additionalContext"] = *o.additionalContext;
    if (o.modifiedConfig) j["modifiedConfig"] = *o.modifiedConfig;
}

using SessionStartHandler = std::function<std::optional<SessionStartHookOutput>(
    const SessionStartHookInput& input, const std::string& sessionId)>;

struct SessionEndHookInput {
    int64_t timestamp = 0;
    std::string cwd;
    std::string reason; // "complete", "error", "abort", "timeout", "user_exit"
    std::optional<std::string> finalMessage;
    std::optional<std::string> error;
};

inline void from_json(const nlohmann::json& j, SessionEndHookInput& i) {
    if (j.contains("timestamp")) j["timestamp"].get_to(i.timestamp);
    if (j.contains("cwd")) j["cwd"].get_to(i.cwd);
    if (j.contains("reason")) j["reason"].get_to(i.reason);
    if (j.contains("finalMessage")) i.finalMessage = j["finalMessage"].get<std::string>();
    if (j.contains("error")) i.error = j["error"].get<std::string>();
}

struct SessionEndHookOutput {
    std::optional<bool> suppressOutput;
    std::optional<std::vector<std::string>> cleanupActions;
    std::optional<std::string> sessionSummary;
};

inline void to_json(nlohmann::json& j, const SessionEndHookOutput& o) {
    j = nlohmann::json::object();
    if (o.suppressOutput) j["suppressOutput"] = *o.suppressOutput;
    if (o.cleanupActions) j["cleanupActions"] = *o.cleanupActions;
    if (o.sessionSummary) j["sessionSummary"] = *o.sessionSummary;
}

using SessionEndHandler = std::function<std::optional<SessionEndHookOutput>(
    const SessionEndHookInput& input, const std::string& sessionId)>;

struct ErrorOccurredHookInput {
    int64_t timestamp = 0;
    std::string cwd;
    std::string error;
    std::string errorContext; // "model_call", "tool_execution", "system", "user_input"
    bool recoverable = false;
};

inline void from_json(const nlohmann::json& j, ErrorOccurredHookInput& i) {
    if (j.contains("timestamp")) j["timestamp"].get_to(i.timestamp);
    if (j.contains("cwd")) j["cwd"].get_to(i.cwd);
    if (j.contains("error")) j["error"].get_to(i.error);
    if (j.contains("errorContext")) j["errorContext"].get_to(i.errorContext);
    if (j.contains("recoverable")) j["recoverable"].get_to(i.recoverable);
}

struct ErrorOccurredHookOutput {
    std::optional<bool> suppressOutput;
    std::optional<std::string> errorHandling; // "retry", "skip", "abort"
    std::optional<int> retryCount;
    std::optional<std::string> userNotification;
};

inline void to_json(nlohmann::json& j, const ErrorOccurredHookOutput& o) {
    j = nlohmann::json::object();
    if (o.suppressOutput) j["suppressOutput"] = *o.suppressOutput;
    if (o.errorHandling) j["errorHandling"] = *o.errorHandling;
    if (o.retryCount) j["retryCount"] = *o.retryCount;
    if (o.userNotification) j["userNotification"] = *o.userNotification;
}

using ErrorOccurredHandler = std::function<std::optional<ErrorOccurredHookOutput>(
    const ErrorOccurredHookInput& input, const std::string& sessionId)>;

/// Input for the pre-MCP-tool-call hook, invoked before an MCP-server tool runs.
struct PreMcpToolCallHookInput {
    int64_t timestamp = 0;
    std::string cwd;
    std::string serverName;
    std::string toolName;
    nlohmann::json toolArgs;
};

inline void from_json(const nlohmann::json& j, PreMcpToolCallHookInput& i) {
    if (j.contains("timestamp")) j["timestamp"].get_to(i.timestamp);
    if (j.contains("cwd")) j["cwd"].get_to(i.cwd);
    if (j.contains("serverName")) j["serverName"].get_to(i.serverName);
    if (j.contains("toolName")) j["toolName"].get_to(i.toolName);
    if (j.contains("toolArgs")) i.toolArgs = j["toolArgs"];
}

using PreMcpToolCallHandler = std::function<void(
    const PreMcpToolCallHookInput& input, const std::string& sessionId)>;

/// Input for the hook fired before a sub-agent's first turn ("subagentStart").
/// The session metadata belongs to the parent session, not the child.
struct SubagentStartHookInput {
    int64_t timestamp = 0;
    std::string cwd;
    std::string transcriptPath;
    std::string agentName;
    std::optional<std::string> agentDisplayName;
    std::optional<std::string> agentDescription;
};

inline void from_json(const nlohmann::json& j, SubagentStartHookInput& i) {
    if (j.contains("timestamp") && j["timestamp"].is_number()) j["timestamp"].get_to(i.timestamp);
    if (j.contains("cwd") && j["cwd"].is_string()) j["cwd"].get_to(i.cwd);
    else if (j.contains("workingDirectory") && j["workingDirectory"].is_string()) j["workingDirectory"].get_to(i.cwd);
    if (j.contains("transcriptPath") && j["transcriptPath"].is_string()) j["transcriptPath"].get_to(i.transcriptPath);
    if (j.contains("agentName") && j["agentName"].is_string()) j["agentName"].get_to(i.agentName);
    if (j.contains("agentDisplayName") && j["agentDisplayName"].is_string())
        i.agentDisplayName = j["agentDisplayName"].get<std::string>();
    if (j.contains("agentDescription") && j["agentDescription"].is_string())
        i.agentDescription = j["agentDescription"].get<std::string>();
}

/// Output for the sub-agent start hook. Context is prepended to the child's initial prompt.
struct SubagentStartHookOutput {
    std::optional<std::string> additionalContext;
};

inline void to_json(nlohmann::json& j, const SubagentStartHookOutput& o) {
    j = nlohmann::json::object();
    if (o.additionalContext) j["additionalContext"] = *o.additionalContext;
}

using SubagentStartHandler = std::function<std::optional<SubagentStartHookOutput>(
    const SubagentStartHookInput& input, const std::string& sessionId)>;

/// Input for the hook fired after a sub-agent completes a turn ("subagentStop").
/// `response` is the child's last assistant message before any hook rewrite.
struct SubagentStopHookInput {
    int64_t timestamp = 0;
    std::string cwd;
    std::string transcriptPath;
    std::string agentName;
    std::optional<std::string> agentDisplayName;
    std::optional<std::string> agentDescription;
    std::optional<std::string> agentId;
    std::string agentType;
    std::string stopReason; // "end_turn"
    std::string response;
};

inline void from_json(const nlohmann::json& j, SubagentStopHookInput& i) {
    SubagentStartHookInput start = j.get<SubagentStartHookInput>();
    i.timestamp = start.timestamp;
    i.cwd = start.cwd;
    i.transcriptPath = start.transcriptPath;
    i.agentName = start.agentName;
    i.agentDisplayName = start.agentDisplayName;
    i.agentDescription = start.agentDescription;
    if (j.contains("agentId") && j["agentId"].is_string()) i.agentId = j["agentId"].get<std::string>();
    if (j.contains("agentType") && j["agentType"].is_string()) j["agentType"].get_to(i.agentType);
    if (j.contains("stopReason") && j["stopReason"].is_string()) j["stopReason"].get_to(i.stopReason);
    if (j.contains("response") && j["response"].is_string()) j["response"].get_to(i.response);
}

/// Output for the sub-agent stop hook. decision "block" with a non-empty reason
/// continues the child; otherwise modifiedResponse replaces the reported response.
struct SubagentStopHookOutput {
    std::optional<std::string> decision; // "block" or "allow"
    std::optional<std::string> reason;
    std::optional<std::string> modifiedResponse;
};

inline void to_json(nlohmann::json& j, const SubagentStopHookOutput& o) {
    j = nlohmann::json::object();
    if (o.decision) j["decision"] = *o.decision;
    if (o.reason) j["reason"] = *o.reason;
    if (o.modifiedResponse) j["modifiedResponse"] = *o.modifiedResponse;
}

using SubagentStopHandler = std::function<std::optional<SubagentStopHookOutput>(
    const SubagentStopHookInput& input, const std::string& sessionId)>;

/// Hook handlers for intercepting session lifecycle events.
struct SessionHooks {
    PreToolUseHandler onPreToolUse;
    PostToolUseHandler onPostToolUse;
    UserPromptSubmittedHandler onUserPromptSubmitted;
    /// Invoked after the user prompt has been transformed, before submission.
    UserPromptSubmittedHandler onUserPromptTransformed;
    SessionStartHandler onSessionStart;
    SessionEndHandler onSessionEnd;
    ErrorOccurredHandler onErrorOccurred;
    /// Invoked before an MCP-server tool call is executed.
    PreMcpToolCallHandler onPreMcpToolCall;
    /// Invoked before a sub-agent's first turn ("subagentStart").
    SubagentStartHandler onSubagentStart;
    /// Invoked after a sub-agent completes a turn ("subagentStop").
    SubagentStopHandler onSubagentStop;

    /// Returns true if any hook handler is registered.
    bool hasAny() const {
        return onPreToolUse || onPostToolUse || onUserPromptSubmitted ||
               onUserPromptTransformed || onSessionStart || onSessionEnd ||
               onErrorOccurred || onPreMcpToolCall || onSubagentStart ||
               onSubagentStop;
    }
};

// ============================================================================
// Attachment Types
// ============================================================================

struct Attachment {
    std::string type; // "file", "directory", "selection"
    std::optional<std::string> path;
    std::optional<std::string> displayName;
    std::optional<std::string> filePath;
    std::optional<std::string> text;
    std::optional<nlohmann::json> selection;
};

inline void to_json(nlohmann::json& j, const Attachment& a) {
    j = {{"type", a.type}};
    if (a.path) j["path"] = *a.path;
    if (a.displayName) j["displayName"] = *a.displayName;
    if (a.filePath) j["filePath"] = *a.filePath;
    if (a.text) j["text"] = *a.text;
    if (a.selection) j["selection"] = *a.selection;
}

// ============================================================================
// Session Event
// ============================================================================

/// Well-known session event types.
namespace SessionEventType {
    /// Live, append-only shell output (not persisted or replayed). See ToolShellOutputData.
    inline constexpr const char* ToolShellOutput = "tool.shell_output";
}

/// Shell output streams reported by "tool.shell_output" events.
namespace ShellOutputStream {
    inline constexpr const char* Stdout = "stdout";
    inline constexpr const char* Stderr = "stderr";
}

/// Data of a "tool.shell_output" event.
struct ToolShellOutputData {
    /// Tool call that owns this output.
    std::string toolCallId;
    /// New output to append (chunks need not contain complete lines).
    std::string text;
    /// Zero-based publication sequence across all streams for this tool call.
    int64_t sequence = 0;
    /// "stdout", "stderr", or std::nullopt (omitted means stdout).
    std::optional<std::string> stream;
};

inline void from_json(const nlohmann::json& j, ToolShellOutputData& d) {
    d.toolCallId = j.value("toolCallId", "");
    d.text = j.value("text", "");
    d.sequence = j.contains("sequence") && j["sequence"].is_number() ? j["sequence"].get<int64_t>() : 0;
    if (j.contains("stream") && j["stream"].is_string()) d.stream = j["stream"].get<std::string>();
}

/// A session event received from the CLI server.
/// The 'type' field indicates the event kind (e.g., "assistant.message", "session.idle").
/// The 'data' field contains event-specific payload as JSON.
struct SessionEvent {
    std::string id;
    std::string timestamp;
    std::optional<std::string> parentId;
    std::optional<bool> ephemeral;
    std::string type;
    nlohmann::json data;
    /// When the event originally happened (ISO 8601), if different from `timestamp`.
    /// For copies recorded later, such as a sub-agent's event forwarded to its parent,
    /// `timestamp` is when the copy was recorded and `occurredAt` when the event happened.
    std::optional<std::string> occurredAt;
    /// The sub-agent that produced the event; unset (or empty) for the main agent.
    std::optional<std::string> agentId;

    /// Parsed data of a "tool.shell_output" event; std::nullopt for other event types.
    std::optional<ToolShellOutputData> shellOutput() const {
        if (type != SessionEventType::ToolShellOutput || !data.is_object()) return std::nullopt;
        return data.get<ToolShellOutputData>();
    }
};

inline void from_json(const nlohmann::json& j, SessionEvent& e) {
    j.at("id").get_to(e.id);
    j.at("timestamp").get_to(e.timestamp);
    if (j.contains("parentId") && !j["parentId"].is_null())
        e.parentId = j["parentId"].get<std::string>();
    if (j.contains("ephemeral"))
        e.ephemeral = j["ephemeral"].get<bool>();
    j.at("type").get_to(e.type);
    if (j.contains("data"))
        e.data = j["data"];
    if (j.contains("occurredAt") && j["occurredAt"].is_string())
        e.occurredAt = j["occurredAt"].get<std::string>();
    if (j.contains("agentId") && j["agentId"].is_string())
        e.agentId = j["agentId"].get<std::string>();
}

inline void to_json(nlohmann::json& j, const SessionEvent& e) {
    j = {{"id", e.id}, {"timestamp", e.timestamp}, {"type", e.type}, {"data", e.data}};
    if (e.parentId) j["parentId"] = *e.parentId; else j["parentId"] = nullptr;
    if (e.ephemeral) j["ephemeral"] = *e.ephemeral;
    if (e.occurredAt) j["occurredAt"] = *e.occurredAt;
    if (e.agentId) j["agentId"] = *e.agentId;
}

/// Handler for session events.
using SessionEventHandler = std::function<void(const SessionEvent&)>;

// ============================================================================
// Commands
// ============================================================================

/// Context for a slash-command invocation.
struct CommandContext {
    std::string sessionId;
    std::string command;
    std::string commandName;
    std::string args;
};

/// Handler invoked when a registered slash-command is executed.
using CommandHandler = std::function<void(const CommandContext&)>;

/// Definition of a slash command registered with the session.
struct CommandDefinition {
    /// Command name (without leading /).
    std::string name;
    /// Human-readable description shown in command completion UI.
    std::optional<std::string> description;
    /// Handler invoked when the command is executed.
    CommandHandler handler;
};

// ============================================================================
// UI Elicitation
// ============================================================================

/// Context for an elicitation request from the server.
struct ElicitationContext {
    std::string sessionId;
    std::string message;
    std::optional<nlohmann::json> requestedSchema;
    std::optional<std::string> mode;
    std::optional<std::string> elicitationSource;
    std::optional<std::string> url;
    /// Pending request id from the `elicitation.requested` event (answered by the SDK).
    std::string requestId;
    /// The request's opaque `_meta` object, when the runtime sends one.
    std::optional<nlohmann::json> meta;
};

/// Result returned from an elicitation handler.
struct ElicitationResult {
    /// User action: "accept", "decline", or "cancel".
    std::string action;
    /// Form values submitted by the user (present when action is "accept").
    std::optional<nlohmann::json> content;
    /// Opaque `_meta` object returned to the runtime, when set.
    std::optional<nlohmann::json> meta;
};

/// Handler for elicitation requests from the server.
using ElicitationHandler = std::function<ElicitationResult(const ElicitationContext&)>;

// ============================================================================
// v3.2.0 feature types (parity with @github/copilot-sdk 2.0.3-preview.5)
// ============================================================================

/// Extension discovery sources for a session (`extensionSources`). Only the members
/// that are set are sent; for example plugins = false excludes plugin extension processes.
struct ExtensionSources {
    std::optional<bool> user;
    std::optional<bool> project;
    std::optional<bool> plugins;
};

inline void to_json(nlohmann::json& j, const ExtensionSources& s) {
    j = nlohmann::json::object();
    if (s.user) j["user"] = *s.user;
    if (s.project) j["project"] = *s.project;
    if (s.plugins) j["plugins"] = *s.plugins;
}

/// Decisions of a host policy pre-check (HostPolicyPreCheckResult::decision).
namespace HostPolicyPreCheckDecision {
    /// Host policy approves the request; it proceeds without prompting.
    inline constexpr const char* Approve = "approve";
    /// Hands the request to the normal Assisted Permissions flow.
    inline constexpr const char* Defer = "defer";
}

/// A non-prompting host policy decision requested by the runtime (`hostPolicy.preCheck`).
struct HostPolicyPreCheckRequest {
    std::string sessionId;
    std::string requestId;
    /// Same shape as `permission.requested` data.permissionRequest.
    nlohmann::json permissionRequest;
    /// Same shape as `permission.requested` data.promptRequest.
    nlohmann::json promptRequest;
    std::optional<std::string> agentMode;
    /// Live host policy revision whose decision the runtime accepts.
    int64_t policyRevision = 0;
};

inline void from_json(const nlohmann::json& j, HostPolicyPreCheckRequest& r) {
    if (j.contains("sessionId") && j["sessionId"].is_string()) r.sessionId = j["sessionId"].get<std::string>();
    if (j.contains("requestId") && j["requestId"].is_string()) r.requestId = j["requestId"].get<std::string>();
    if (j.contains("permissionRequest")) r.permissionRequest = j["permissionRequest"];
    if (j.contains("promptRequest")) r.promptRequest = j["promptRequest"];
    if (j.contains("agentMode") && j["agentMode"].is_string()) r.agentMode = j["agentMode"].get<std::string>();
    if (j.contains("policyRevision") && j["policyRevision"].is_number_integer())
        r.policyRevision = j["policyRevision"].get<int64_t>();
}

/// The host policy decision and the policy revision used to make it.
struct HostPolicyPreCheckResult {
    /// HostPolicyPreCheckDecision::Approve or HostPolicyPreCheckDecision::Defer.
    std::string decision = HostPolicyPreCheckDecision::Defer;
    int64_t policyRevision = 0;
};

inline void to_json(nlohmann::json& j, const HostPolicyPreCheckResult& r) {
    j = {{"decision", r.decision}, {"policyRevision", r.policyRevision}};
}

/// Decides a host policy pre-check. It must decide without prompting or side effects;
/// an exception answers the runtime with a JSON-RPC error.
using HostPolicyPreCheckHandler = std::function<HostPolicyPreCheckResult(const HostPolicyPreCheckRequest&)>;

/// Client-side host policy pre-check option (experimental). Never sent in the
/// session.create / session.resume payload: after the session is created or resumed the
/// SDK checks `session.permissions.getCapabilities` and, only when the runtime reports
/// hostPolicyPreCheck = true, declares it with `session.permissions.configure`.
/// Re-supply it on resume; unsupported and remote runtimes ignore it.
struct HostPolicyPreCheckOptions {
    /// Host policy revision (0 to 2^53-1).
    int64_t policyRevision = 0;
    /// Called for each `hostPolicy.preCheck` request of the session.
    HostPolicyPreCheckHandler onRequest;
};

/// Permission capabilities of a session (`session.permissions.getCapabilities`).
struct PermissionsCapabilities {
    bool assistedApproval = false;
    bool bypassPermissions = false;
    /// Whether the session supports the `hostPolicy.preCheck` callback.
    std::optional<bool> hostPolicyPreCheck;
};

inline void from_json(const nlohmann::json& j, PermissionsCapabilities& c) {
    if (j.contains("assistedApproval") && j["assistedApproval"].is_boolean())
        c.assistedApproval = j["assistedApproval"].get<bool>();
    if (j.contains("bypassPermissions") && j["bypassPermissions"].is_boolean())
        c.bypassPermissions = j["bypassPermissions"].get<bool>();
    if (j.contains("hostPolicyPreCheck") && j["hostPolicyPreCheck"].is_boolean())
        c.hostPolicyPreCheck = j["hostPolicyPreCheck"].get<bool>();
}

/// Options of the runtime command catalog (`commands.list`, RuntimeCommandCatalogRequest).
struct RuntimeCommandCatalogRequest {
    /// Include commands unavailable before session creation (runtime default: false).
    std::optional<bool> includeUnavailable;
    /// Show Forge chronicle choices (metadata only).
    std::optional<bool> forgeAgentEnabled;
};

inline void to_json(nlohmann::json& j, const RuntimeCommandCatalogRequest& r) {
    j = nlohmann::json::object();
    if (r.includeUnavailable) j["includeUnavailable"] = *r.includeUnavailable;
    if (r.forgeAgentEnabled) j["forgeAgentEnabled"] = *r.forgeAgentEnabled;
}

/// Slash-command metadata from the runtime command catalog.
struct SlashCommandInfo {
    /// Canonical command name without a leading slash.
    std::string name;
    std::string description;
    /// "runtime" built-in, skill-backed, or client-owned command.
    std::string kind;
    /// Whether the command may run while an agent turn is active.
    bool allowDuringAgentExecution = false;
    std::optional<std::string> displayName;
    std::optional<std::string> source;
    std::optional<std::vector<std::string>> aliases;
    /// Input hint: {hint, choices?, required?, completion?, preserveMultilineInput?}.
    std::optional<nlohmann::json> input;
    std::optional<bool> stopsQueueProcessing;
    std::optional<bool> availableAtSessionStart;
    std::optional<std::string> cliArgsJson;
    std::optional<std::string> skillName;
    std::optional<std::string> pluginName;
    std::optional<bool> experimental;
    std::optional<bool> schedulable;
};

inline void from_json(const nlohmann::json& j, SlashCommandInfo& c) {
    auto str = [&j](const char* key, std::optional<std::string>& out) {
        if (j.contains(key) && j[key].is_string()) out = j[key].get<std::string>();
    };
    auto flag = [&j](const char* key, std::optional<bool>& out) {
        if (j.contains(key) && j[key].is_boolean()) out = j[key].get<bool>();
    };
    if (j.contains("name") && j["name"].is_string()) c.name = j["name"].get<std::string>();
    if (j.contains("description") && j["description"].is_string()) c.description = j["description"].get<std::string>();
    if (j.contains("kind") && j["kind"].is_string()) c.kind = j["kind"].get<std::string>();
    if (j.contains("allowDuringAgentExecution") && j["allowDuringAgentExecution"].is_boolean())
        c.allowDuringAgentExecution = j["allowDuringAgentExecution"].get<bool>();
    str("displayName", c.displayName);
    str("source", c.source);
    if (j.contains("aliases") && j["aliases"].is_array()) {
        std::vector<std::string> aliases;
        for (const auto& alias : j["aliases"]) {
            if (alias.is_string()) aliases.push_back(alias.get<std::string>());
        }
        c.aliases = std::move(aliases);
    }
    if (j.contains("input") && j["input"].is_object()) c.input = j["input"];
    flag("stopsQueueProcessing", c.stopsQueueProcessing);
    flag("availableAtSessionStart", c.availableAtSessionStart);
    str("cliArgsJson", c.cliArgsJson);
    str("skillName", c.skillName);
    str("pluginName", c.pluginName);
    flag("experimental", c.experimental);
    flag("schedulable", c.schedulable);
}

/// The runtime command catalog (`commands.list` result).
struct CommandList {
    std::vector<SlashCommandInfo> commands;
};

inline void from_json(const nlohmann::json& j, CommandList& l) {
    if (j.contains("commands") && j["commands"].is_array()) {
        for (const auto& command : j["commands"]) {
            if (command.is_object()) l.commands.push_back(command.get<SlashCommandInfo>());
        }
    }
}

// ============================================================================
// Upstream-sync feature types (parity with @github/copilot-sdk)
// ============================================================================

/// Per-session AI-credit budget; set maxAiCredits to cap spend.
struct SessionLimitsConfig {
    std::optional<double> maxAiCredits;
};

inline void to_json(nlohmann::json& j, const SessionLimitsConfig& c) {
    j = nlohmann::json::object();
    if (c.maxAiCredits) j["maxAiCredits"] = *c.maxAiCredits;
}

/// Opt-in persistent session memory configuration.
struct MemoryConfiguration {
    std::optional<bool> enabled;
};

inline void to_json(nlohmann::json& j, const MemoryConfiguration& c) {
    j = nlohmann::json::object();
    if (c.enabled) j["enabled"] = *c.enabled;
}

/// Arguments passed to a BYOK bearer-token provider / MCP auth handler (per-session scoping).
struct ProviderTokenArgs {
    std::string sessionId;
};

/// Handler invoked when an MCP server requests an OAuth host token.
/// Returns the token string to use for the given session.
using McpAuthHandler = std::function<std::string(const ProviderTokenArgs&)>;

/// BYOK bearer-token provider: mints a fresh token for outbound model requests.
using BearerTokenProvider = std::function<std::string(const ProviderTokenArgs&)>;

/// Interceptor for outbound LLM inference HTTP/WebSocket requests.
using CopilotRequestHandler = std::function<nlohmann::json(const nlohmann::json&)>;

/// Tool "defer" loading policy: eager pre-load ("never") or lazy via search ("auto").
namespace ToolDefer {
    inline constexpr const char* Auto = "auto";
    inline constexpr const char* Never = "never";
}

/// System-message section identifiers used with section overrides.
/// "preamble" targets only the identity preamble; "preserve" protects an
/// individually-addressable section from a group-level remove.
namespace SystemMessageSection {
    inline constexpr const char* Preamble = "preamble";
    inline constexpr const char* Identity = "identity";
    inline constexpr const char* ToolInstructions = "tool_instructions";
    inline constexpr const char* Preserve = "preserve";
}

/// GitHub-anchored attachment type identifiers.
namespace GitHubAttachment {
    inline constexpr const char* GitHubCommit = "GitHubCommit";
    inline constexpr const char* GitHubRelease = "GitHubRelease";
    inline constexpr const char* GitHubActionsJob = "GitHubActionsJob";
    inline constexpr const char* GitHubRepository = "GitHubRepository";
    inline constexpr const char* GitHubFileDiff = "GitHubFileDiff";
    inline constexpr const char* GitHubTreeComparison = "GitHubTreeComparison";
    inline constexpr const char* GitHubUrl = "GitHubUrl";
    inline constexpr const char* GitHubFile = "GitHubFile";
    inline constexpr const char* GitHubSnippet = "GitHubSnippet";
}

// ============================================================================
// v2.6.0 upstream-sync feature types (parity with @github/copilot-sdk)
// ============================================================================

/// Auto routing preference for the `auto` model (`autoTier`; experimental).
namespace AutoTier {
    inline constexpr const char* Efficiency = "efficiency";
    inline constexpr const char* Balance = "balance";
    inline constexpr const char* Intelligence = "intelligence";
    inline constexpr const char* Fast = "fast";
}

/// Ask-user tool variant (`askUserVariant`).
namespace AskUserVariant {
    inline constexpr const char* Legacy = "legacy";
    inline constexpr const char* Elicitation = "elicitation";
}

/// Working-directory trust scope (`trustWorkingDirectory`, session.create only).
namespace TrustWorkingDirectory {
    inline constexpr const char* Session = "session";
    inline constexpr const char* User = "user";
}

/// Arguments passed to a GitHubTokenProvider.
struct GitHubTokenProviderArgs {
    /// Effective GitHub host the token is requested for.
    std::string host;
    /// Session receiving the token (absent only before a cloud session has an ID).
    std::optional<std::string> sessionId;
    /// Why the runtime is requesting a credential: "initial" or "refresh".
    std::string reason;
};

/// Result of a GitHubTokenProvider: a token (kind "token") or a cancellation (kind "cancelled").
struct GitHubTokenProviderResult {
    std::string kind = "token";
    std::string accessToken;
    /// OAuth token type; defaults to bearer when omitted.
    std::optional<std::string> tokenType;
    /// Remaining token lifetime in seconds when the callback completes.
    int64_t expiresIn = 0;

    static GitHubTokenProviderResult token(std::string accessToken, int64_t expiresIn,
                                           std::optional<std::string> tokenType = std::nullopt) {
        GitHubTokenProviderResult r;
        r.kind = "token";
        r.accessToken = std::move(accessToken);
        r.expiresIn = expiresIn;
        r.tokenType = std::move(tokenType);
        return r;
    }

    static GitHubTokenProviderResult cancelled() {
        GitHubTokenProviderResult r;
        r.kind = "cancelled";
        return r;
    }
};

inline void to_json(nlohmann::json& j, const GitHubTokenProviderResult& r) {
    if (r.kind == "cancelled") {
        j = {{"kind", "cancelled"}};
        return;
    }
    j = {{"kind", "token"}, {"accessToken", r.accessToken}, {"expiresIn", r.expiresIn}};
    if (r.tokenType) j["tokenType"] = *r.tokenType;
}

/// Acquires a GitHub token for one session (answers `gitHubToken.getToken`).
/// Mutually exclusive with the per-session `gitHubToken` option.
using GitHubTokenProvider = std::function<GitHubTokenProviderResult(const GitHubTokenProviderArgs&)>;

/// Sandbox configuration for a session (`sandboxConfig`; experimental).
struct SandboxConfig {
    /// Whether sandboxing is enabled for the session.
    bool enabled = false;
    /// User-managed sandbox policy fragment merged into the auto-discovered base policy.
    std::optional<nlohmann::json> userPolicy;
    /// Auto-add the current working directory to readwritePaths (default: true).
    std::optional<bool> addCurrentWorkingDirectory;
    /// Confine MCP servers the session launches (default: true).
    std::optional<bool> sandboxMcpServers;
    /// Confine language servers the session launches (default: true).
    std::optional<bool> sandboxLspServers;
    /// Confine extension processes the session launches (default: true).
    std::optional<bool> sandboxExtensions;
    /// Opt-in: let the agent request that an individual command run outside the
    /// sandbox, approved or denied through the normal permission flow (default: false).
    std::optional<bool> allowBypass;
};

inline void to_json(nlohmann::json& j, const SandboxConfig& c) {
    j = {{"enabled", c.enabled}};
    if (c.userPolicy) j["userPolicy"] = *c.userPolicy;
    if (c.addCurrentWorkingDirectory) j["addCurrentWorkingDirectory"] = *c.addCurrentWorkingDirectory;
    if (c.sandboxMcpServers) j["sandboxMcpServers"] = *c.sandboxMcpServers;
    if (c.sandboxLspServers) j["sandboxLspServers"] = *c.sandboxLspServers;
    if (c.sandboxExtensions) j["sandboxExtensions"] = *c.sandboxExtensions;
    if (c.allowBypass) j["allowBypass"] = *c.allowBypass;
}

/// Session-level image generation configuration (`imageGeneration`).
struct ImageGenerationConfig {
    std::optional<bool> enabled;
    std::optional<bool> watermark;
    std::optional<bool> saveToDisk;
};

inline void to_json(nlohmann::json& j, const ImageGenerationConfig& c) {
    j = nlohmann::json::object();
    if (c.enabled) j["enabled"] = *c.enabled;
    if (c.watermark) j["watermark"] = *c.watermark;
    if (c.saveToDisk) j["saveToDisk"] = *c.saveToDisk;
}

/// Autopilot continuation options (`autopilot`).
struct AutopilotOptions {
    /// Enable runtime-owned automatic continuation while in Autopilot mode.
    std::optional<bool> continuationEnabled;
    /// Maximum automatic continuations outside an active objective (0 allows none).
    std::optional<int> maxContinues;
};

inline void to_json(nlohmann::json& j, const AutopilotOptions& o) {
    j = nlohmann::json::object();
    if (o.continuationEnabled) j["continuationEnabled"] = *o.continuationEnabled;
    if (o.maxContinues) j["maxContinues"] = *o.maxContinues;
}

/// Limits section of a model capabilities override (snake_case wire keys).
struct ModelLimitsOverride {
    std::optional<int> maxPromptTokens;
    std::optional<int> maxOutputTokens;
    std::optional<int> maxContextWindowTokens;
};

inline void to_json(nlohmann::json& j, const ModelLimitsOverride& l) {
    j = nlohmann::json::object();
    if (l.maxPromptTokens) j["max_prompt_tokens"] = *l.maxPromptTokens;
    if (l.maxOutputTokens) j["max_output_tokens"] = *l.maxOutputTokens;
    if (l.maxContextWindowTokens) j["max_context_window_tokens"] = *l.maxContextWindowTokens;
}

/// Typed builder for `SessionConfig::modelCapabilities` (deep-merged over runtime defaults).
/// Example: config.modelCapabilities = nlohmann::json(ModelCapabilitiesOverride{...});
struct ModelCapabilitiesOverride {
    /// Free-form `supports` overrides (e.g. {"vision": true}).
    std::optional<nlohmann::json> supports;
    std::optional<ModelLimitsOverride> limits;
};

inline void to_json(nlohmann::json& j, const ModelCapabilitiesOverride& c) {
    j = nlohmann::json::object();
    if (c.supports) j["supports"] = *c.supports;
    if (c.limits) j["limits"] = *c.limits;
}

// ============================================================================
// v3.0.0 feature types (SDK protocol 4 parity with @github/copilot-sdk 2.0)
// ============================================================================

/// Client modes (`CopilotClientOptions::mode`). The legacy value "copilot-cli" is
/// accepted as an alias of CodingAgent.
namespace ClientMode {
    /// Full coding-agent defaults (identical to earlier releases).
    inline constexpr const char* CodingAgent = "coding-agent";
    /// Minimal defaults; every create/resume must specify availableTools.
    inline constexpr const char* Empty = "empty";
}

/// Session permission modes (`permissionMode`, CopilotSession::setPermissionMode()).
namespace PermissionMode {
    inline constexpr const char* Manual = "manual";
    inline constexpr const char* Assisted = "assisted";
    inline constexpr const char* AllowAll = "allow-all";
}

/// Known reasons a permission mode change was refused (PermissionModeResult::reason).
namespace PermissionModeRefusalReason {
    inline constexpr const char* ManagedPolicy = "managed_policy";
}

/// Result of CopilotSession::setPermissionMode() (`session.permissions.setMode`).
struct PermissionModeResult {
    /// Whether the requested mode was applied.
    bool success = false;
    /// Authoritative permission mode after the request.
    std::string mode;
    /// Why the mode was refused (see PermissionModeRefusalReason), when known.
    std::optional<std::string> reason;
};

inline void from_json(const nlohmann::json& j, PermissionModeResult& r) {
    r.success = j.value("success", false);
    r.mode = j.value("mode", "");
    if (j.contains("reason") && j["reason"].is_string()) r.reason = j["reason"].get<std::string>();
}

/// Named BYOK provider connection (`inference.providers[]`).
struct NamedProviderConfig {
    /// Provider name referenced by ProviderModelConfig::provider (must not contain '/').
    std::string name;
    std::optional<std::string> type;       // "openai", "azure", "anthropic"
    std::string baseUrl;
    std::optional<std::string> apiKey;
    /// Command whose stdout is used as the API key; run by the runtime before each request.
    std::optional<std::string> apiKeyCommand;
    std::optional<std::string> bearerToken;
    std::optional<std::string> wireApi;    // "completions", "responses"
    std::optional<std::string> transport;  // "http", "websockets"
    std::optional<AzureProviderOptions> azure;
    std::optional<std::map<std::string, std::string>> headers;
    /// Product serving the models (see ModelProvider).
    std::optional<std::string> modelProvider;
};

inline void to_json(nlohmann::json& j, const NamedProviderConfig& c) {
    j = {{"name", c.name}, {"baseUrl", c.baseUrl}};
    if (c.type) j["type"] = *c.type;
    if (c.apiKey) j["apiKey"] = *c.apiKey;
    if (c.apiKeyCommand) j["apiKeyCommand"] = *c.apiKeyCommand;
    if (c.bearerToken) j["bearerToken"] = *c.bearerToken;
    if (c.wireApi) j["wireApi"] = *c.wireApi;
    if (c.transport) j["transport"] = *c.transport;
    if (c.azure) j["azure"] = *c.azure;
    if (c.headers) j["headers"] = *c.headers;
    if (c.modelProvider) j["modelProvider"] = *c.modelProvider;
}

/// BYOK model definition (`inference.models[]`). Select it with model "<provider>/<id>".
struct ProviderModelConfig {
    /// Name of the NamedProviderConfig serving this model.
    std::string provider;
    /// Provider-local model id.
    std::string id;
    std::optional<std::string> modelId;
    std::optional<std::string> wireModel;
    std::optional<std::string> name;
    std::optional<int> maxPromptTokens;
    std::optional<int> maxContextWindowTokens;
    std::optional<int> maxOutputTokens;
    std::optional<nlohmann::json> capabilities;
};

inline void to_json(nlohmann::json& j, const ProviderModelConfig& c) {
    j = {{"provider", c.provider}, {"id", c.id}};
    if (c.modelId) j["modelId"] = *c.modelId;
    if (c.wireModel) j["wireModel"] = *c.wireModel;
    if (c.name) j["name"] = *c.name;
    if (c.maxPromptTokens) j["maxPromptTokens"] = *c.maxPromptTokens;
    if (c.maxContextWindowTokens) j["maxContextWindowTokens"] = *c.maxContextWindowTokens;
    if (c.maxOutputTokens) j["maxOutputTokens"] = *c.maxOutputTokens;
    if (c.capabilities) j["capabilities"] = *c.capabilities;
}

/// Copilot API options (`github.capi`).
struct CapiConfig {
    /// Enables Copilot API models alongside or instead of BYOK providers.
    std::optional<bool> enabled;
};

/// Input kinds of a shell authentication request.
namespace ShellAuthenticationInputKind {
    inline constexpr const char* Secret = "secret";
    inline constexpr const char* Text = "text";
    inline constexpr const char* Confirm = "confirm";
}

/// A password or other answer a shell command run by the agent asks for
/// (`shellAuthentication.request`). The answer goes only to the program that asked.
struct ShellAuthenticationRequest {
    std::string requestId;
    /// Program that asked, such as "sudo", "ssh", or "git".
    std::string program;
    std::string prompt;
    /// See ShellAuthenticationInputKind; "secret" input must be masked.
    std::string inputKind;
    std::string command;
    std::string cwd;
};

/// Answer to a ShellAuthenticationRequest. Answer "confirm" requests with "yes".
struct ShellAuthenticationResponse {
    std::string action = "cancel"; // "accept" or "cancel"
    std::string value;

    static ShellAuthenticationResponse accept(std::string value) {
        ShellAuthenticationResponse r;
        r.action = "accept";
        r.value = std::move(value);
        return r;
    }

    static ShellAuthenticationResponse cancel() { return ShellAuthenticationResponse{}; }
};

/// Context passed to a ShellAuthenticationHandler.
struct ShellAuthenticationInvocation {
    std::string sessionId;
    /// Returns true once the runtime cancelled the prompt (`shellAuthentication.cancel`);
    /// the SDK then answers "cancel" regardless of the handler's result.
    std::function<bool()> isCancelled;
};

using ShellAuthenticationHandler = std::function<ShellAuthenticationResponse(
    const ShellAuthenticationRequest& request, const ShellAuthenticationInvocation& invocation)>;

/// A memory the agent asked to store, after validation, secret filtering and approval
/// (`memoryStore.store`).
struct StoredMemory {
    std::string sessionId;
    std::string subject;
    std::string fact;
    std::string citations;
    std::string reason;
};

/// Persists a stored memory. Throw to fail the store request.
using MemoryStoreHandler = std::function<void(const StoredMemory& memory)>;

/// Traffic network callbacks serve (NetworkOptions::scope).
namespace NetworkScope {
    inline constexpr const char* Connection = "connection";
    inline constexpr const char* Runtime = "runtime";
}

/// A proxy's Basic authentication challenge (`network.authenticateBasic`).
struct NetworkBasicAuthRequest {
    std::string proxy;
    /// Realm named by the proxy (untrusted text), when present.
    std::optional<std::string> realm;
    /// True when the proxy rejected the credentials sent last.
    bool previousRejected = false;
};

/// Basic credentials; leave username empty to supply none.
struct NetworkBasicCredentials {
    std::string username;
    std::string password;
};

/// Network callbacks registered with `network.setProvider` after the client connects.
/// The SDK never logs tokens or passwords.
struct NetworkOptions {
    /// See NetworkScope; the runtime defaults to "connection".
    std::optional<std::string> scope;
    /// Returns a PAC-style proxy list such as "PROXY host:8080; DIRECT", or std::nullopt
    /// to leave the request to the runtime's own proxy resolution.
    std::function<std::optional<std::string>(const std::string& url)> resolveProxy;
    /// Returns a base64 SPNEGO token for a Kerberos service principal, or std::nullopt.
    std::function<std::optional<std::string>(const std::string& spn)> authenticateNegotiate;
    /// Answers a proxy Basic challenge.
    std::function<NetworkBasicCredentials(const NetworkBasicAuthRequest& request)> authenticateBasic;
};

/// One field-specific finding of a Policy Helper failure.
struct PolicyHelperFailureDetail {
    std::string message;
    std::optional<std::string> path;
};

/// Validated help link of a Policy Helper failure.
struct PolicyHelperHelpLink {
    std::string url;
    std::optional<std::string> label;
};

/// Structured Policy Helper failure. Reported in the JSON-RPC error data of a failed
/// session.create/session.resume (see JsonRpcException::policyHelperFailure()) and on
/// managed-settings snapshots. Helper-authored text is untrusted: render it as plain text.
struct PolicyHelperFailure {
    std::string category;
    std::string failureMode;  // "ignore" or "failClosed"
    std::string message;
    bool previousPolicyRetained = false;
    std::string reason;
    std::optional<std::string> severity;
    std::optional<std::string> authority;
    std::optional<std::string> code;
    std::vector<PolicyHelperFailureDetail> details;
    std::optional<std::string> diagnostic;
    std::optional<PolicyHelperHelpLink> helpLink;
    std::optional<std::string> remediation;

    /// Reads a failure from the failure object itself or from any object carrying it
    /// under "policyHelperFailure" (JSON-RPC error data, managed-settings snapshots).
    static std::optional<PolicyHelperFailure> from(const nlohmann::json& j);
};

inline void from_json(const nlohmann::json& j, PolicyHelperFailure& f) {
    auto optString = [&j](const char* key) -> std::optional<std::string> {
        if (j.contains(key) && j[key].is_string()) return j[key].get<std::string>();
        return std::nullopt;
    };
    f.category = j.value("category", "");
    f.failureMode = j.value("failureMode", "");
    f.message = j.value("message", "");
    f.previousPolicyRetained = j.value("previousPolicyRetained", false);
    f.reason = j.value("reason", "");
    f.severity = optString("severity");
    f.authority = optString("authority");
    f.code = optString("code");
    f.diagnostic = optString("diagnostic");
    f.remediation = optString("remediation");
    f.details.clear();
    if (j.contains("details") && j["details"].is_array()) {
        for (const auto& d : j["details"]) {
            if (!d.is_object()) continue;
            PolicyHelperFailureDetail detail;
            detail.message = d.value("message", "");
            if (d.contains("path") && d["path"].is_string()) detail.path = d["path"].get<std::string>();
            f.details.push_back(std::move(detail));
        }
    }
    if (j.contains("helpLink") && j["helpLink"].is_object()) {
        PolicyHelperHelpLink link;
        link.url = j["helpLink"].value("url", "");
        if (j["helpLink"].contains("label") && j["helpLink"]["label"].is_string()) {
            link.label = j["helpLink"]["label"].get<std::string>();
        }
        f.helpLink = std::move(link);
    }
}

inline std::optional<PolicyHelperFailure> PolicyHelperFailure::from(const nlohmann::json& j) {
    if (!j.is_object()) return std::nullopt;
    const nlohmann::json& failure =
        j.contains("policyHelperFailure") ? j["policyHelperFailure"] : j;
    if (!failure.is_object() || !failure.contains("category") || !failure["category"].is_string() ||
        !failure.contains("message") || !failure["message"].is_string()) {
        return std::nullopt;
    }
    return failure.get<PolicyHelperFailure>();
}

// ============================================================================
// v3.1.0 feature types (parity with the Microsoft Copilot SDK 2.0.3-preview.0)
// ============================================================================

/// Result of CopilotClient::mcpSecretsSave() (`mcp.secrets.save`).
struct McpSecretsSaveResult {
    /// True when the OS keychain stored the credential, false for the file backend.
    bool usedKeychain = false;
};

inline void from_json(const nlohmann::json& j, McpSecretsSaveResult& r) {
    r.usedKeychain = j.value("usedKeychain", false);
}

/// A user-scoped approval for one installed plugin extension.
struct PermissionsExtensionApproval {
    /// Stable identity, for example "plugin:plugin-name:extension-name".
    std::string extensionName;
    std::string pluginName;
    /// Exact privileged capabilities the user approved.
    std::vector<std::string> capabilities;
    /// When the approval was granted (RFC 3339 timestamp).
    std::string grantedAt;
    /// Opaque key; pass it back unchanged to CopilotClient::extensionApprovalsRevoke().
    std::string installationKey;
    std::optional<std::string> installationLabel;
};

inline void from_json(const nlohmann::json& j, PermissionsExtensionApproval& a) {
    a.extensionName = j.value("extensionName", "");
    a.pluginName = j.value("pluginName", "");
    a.capabilities.clear();
    if (j.contains("capabilities") && j["capabilities"].is_array()) {
        for (const auto& c : j["capabilities"]) {
            if (c.is_string()) a.capabilities.push_back(c.get<std::string>());
        }
    }
    a.grantedAt = j.value("grantedAt", "");
    a.installationKey = j.value("installationKey", "");
    if (j.contains("installationLabel") && j["installationLabel"].is_string()) {
        a.installationLabel = j["installationLabel"].get<std::string>();
    }
}

/// Result of CopilotClient::extensionApprovalsGrant() (`permissions.extensionApprovals.grant`).
struct PermissionsExtensionApprovalsGrantResult {
    /// Whether the pending request was eligible and persisted.
    bool granted = false;
    /// The stored approval, when granted.
    std::optional<PermissionsExtensionApproval> approval;
};

inline void from_json(const nlohmann::json& j, PermissionsExtensionApprovalsGrantResult& r) {
    r.granted = j.value("granted", false);
    if (j.contains("approval") && j["approval"].is_object()) {
        r.approval = j["approval"].get<PermissionsExtensionApproval>();
    }
}

/// Result of CopilotClient::extensionApprovalsList() (`permissions.extensionApprovals.list`).
struct PermissionsExtensionApprovalsListResult {
    std::vector<PermissionsExtensionApproval> approvals;
};

inline void from_json(const nlohmann::json& j, PermissionsExtensionApprovalsListResult& r) {
    r.approvals.clear();
    if (j.contains("approvals") && j["approvals"].is_array()) {
        for (const auto& a : j["approvals"]) {
            if (a.is_object()) r.approvals.push_back(a.get<PermissionsExtensionApproval>());
        }
    }
}

/// Result of CopilotClient::extensionApprovalsRevoke() (`permissions.extensionApprovals.revoke`).
struct PermissionsExtensionApprovalsRevokeResult {
    /// Whether a matching approval was revoked.
    bool revoked = false;
};

inline void from_json(const nlohmann::json& j, PermissionsExtensionApprovalsRevokeResult& r) {
    r.revoked = j.value("revoked", false);
}

// ============================================================================
// Session Configuration
// ============================================================================

struct SessionConfig {
    std::optional<std::string> sessionId;
    std::optional<std::string> model;
    std::optional<std::string> reasoningEffort; // "low", "medium", "high", "xhigh"
    std::optional<std::string> configDir;
    std::vector<Tool> tools;
    std::optional<SystemMessageConfig> systemMessage;
    std::optional<std::vector<std::string>> availableTools;
    std::optional<std::vector<std::string>> excludedTools;
    std::optional<ProviderConfig> provider;
    PermissionHandler onPermissionRequest;
    UserInputHandler onUserInputRequest;
    ExitPlanModeHandler onExitPlanMode;
    std::optional<SessionHooks> hooks;
    std::optional<std::string> workingDirectory;
    bool streaming = false;

    /// Include sub-agent streaming events in the event stream. Default: true.
    std::optional<bool> includeSubAgentStreamingEvents;

    std::optional<std::map<std::string, MCPServerConfig>> mcpServers;
    std::optional<std::vector<CustomAgentConfig>> customAgents;
    std::optional<std::vector<std::string>> skillDirectories;
    std::optional<std::vector<std::string>> disabledSkills;
    std::optional<InfiniteSessionConfig> infiniteSessions;

    /// Per-property overrides for model capabilities, deep-merged over runtime defaults.
    std::optional<nlohmann::json> modelCapabilities;

    /// When true, auto-discovers MCP server configs from working directory. Default: false.
    std::optional<bool> enableConfigDiscovery;

    /// GitHub token for authentication. When set on session config, overrides the client-level token for this session only.
    std::optional<std::string> gitHubToken;

    /// Directories containing instruction files for the session.
    std::optional<std::vector<std::string>> instructionDirectories;

    /// Slash commands registered for this session.
    std::vector<CommandDefinition> commands;
    /// Handler for elicitation requests from the server.
    ElicitationHandler onElicitationRequest;

    // --- Upstream-sync session options (parity with @github/copilot-sdk) ---
    /// Enable inline source citations in assistant responses.
    std::optional<bool> enableCitations;
    /// Built-in agents to exclude from this session.
    std::optional<std::vector<std::string>> excludedBuiltinAgents;
    /// Per-session spending limits (e.g. AI-credit budget).
    std::optional<SessionLimitsConfig> sessionLimits;
    /// Opt-in persistent session memory configuration.
    std::optional<MemoryConfiguration> memory;
    /// OTLP telemetry export protocol (e.g. "grpc" or "http/protobuf").
    std::optional<std::string> otlpProtocol;
    /// Enable the WebSocket transport for streamed responses.
    std::optional<bool> enableWebSocketResponses;
    /// Experiment (feature-flag) assignment overrides.
    std::optional<nlohmann::json> expAssignments;
    /// Handler invoked when an MCP server requests an OAuth host token (`mcp.oauth_required`).
    /// Return the access token, or an empty string to cancel. When set, the SDK registers
    /// interest in `mcp.oauth_required` events after session.create and answers each one
    /// with `session.mcp.oauth.handlePendingRequest`.
    McpAuthHandler onMcpAuthRequest;

    // --- 2026-08 upstream-sync session options (parity with @github/copilot-sdk) ---
    /// Enable session rewind so the conversation can be rolled back.
    std::optional<bool> rewindEnabled;
    /// Extra workspace directories the session may access.
    std::optional<std::vector<std::string>> additionalDirectories;
    /// Names of MCP servers to disable for this session.
    std::optional<std::vector<std::string>> disabledMcpServers;
    /// GitHub MCP tool configuration.
    std::optional<nlohmann::json> githubMcpToolConfig;
    /// Canvas provider configuration.
    std::optional<nlohmann::json> canvasProvider;
    /// Restrict custom agents to locally-defined ones only.
    std::optional<bool> customAgentsLocalOnly;
    /// Tool-search configuration.
    std::optional<nlohmann::json> toolSearch;
    /// Enable experimental mode for this session.
    std::optional<bool> experimentalMode;
    /// Enable content-exclusion enforcement.
    std::optional<bool> contentExclusion;

    // --- v2.6.0 upstream-sync session options (parity with @github/copilot-sdk) ---
    /// Session name (session.create only).
    std::optional<std::string> name;
    /// Auto routing preference for the `auto` model (see AutoTier); sent under `capi`. Experimental.
    std::optional<std::string> autoTier;
    /// Ask-user tool variant (see AskUserVariant): "legacy" or "elicitation".
    std::optional<std::string> askUserVariant;
    /// GitHub token provider answering `gitHubToken.getToken`. Mutually exclusive with gitHubToken.
    GitHubTokenProvider gitHubTokenProvider;
    /// Sandbox configuration (experimental).
    std::optional<SandboxConfig> sandboxConfig;
    /// Runtime feature-flag overrides (sent whenever set, even if empty).
    std::optional<std::map<std::string, bool>> featureFlags;
    /// Model allowlist for this session.
    std::optional<std::vector<std::string>> allowedModels;
    /// OAuth client ID metadata document URL used for MCP OAuth.
    std::optional<std::string> authClientIdMetadataUrl;
    /// Directories containing custom agent definitions.
    std::optional<std::vector<std::string>> agentDirectories;
    /// Directories containing hook definitions.
    std::optional<std::vector<std::string>> hookDirectories;
    /// Whether an interactive user is present.
    std::optional<bool> interactiveUser;
    /// Managed settings to exclude from enforcement.
    std::optional<std::vector<std::string>> excludedManagedSettings;
    /// Enforce managed model defaults.
    std::optional<bool> enforceManagedModelDefaults;
    /// Trust the working directory for "session" or "user" (see TrustWorkingDirectory).
    std::optional<std::string> trustWorkingDirectory;
    /// Re-read custom instructions when the session is created.
    std::optional<bool> refreshCustomInstructions;
    /// Session-level image generation configuration.
    std::optional<ImageGenerationConfig> imageGeneration;
    /// Autopilot continuation options.
    std::optional<AutopilotOptions> autopilot;

    // --- v3.0.0 session options (SDK protocol 4 parity with @github/copilot-sdk 2.0) ---
    /// Named BYOK provider connections (`inference.providers`).
    std::optional<std::vector<NamedProviderConfig>> providers;
    /// BYOK model definitions (`inference.models`); select one as "<provider>/<id>".
    std::optional<std::vector<ProviderModelConfig>> models;
    /// Provider used for unqualified model IDs (`inference.defaultProvider`).
    std::optional<std::string> defaultProvider;
    /// Copilot API options (`github.capi`), for example {enabled: false} for BYOK-only sessions.
    std::optional<CapiConfig> capi;
    /// Initial permission mode (see PermissionMode).
    std::optional<std::string> permissionMode;
    /// Answers password and confirmation prompts from shell commands (`shellAuthentication.request`).
    ShellAuthenticationHandler onShellAuthenticationRequest;
    /// Persists memories the agent stores (`memoryStore.store`).
    MemoryStoreHandler storeMemory;

    // --- v3.2.0 session options (parity with @github/copilot-sdk 2.0.3-preview.5) ---
    /// Extension discovery sources (`extensionSources`); only the members that are set are sent.
    std::optional<ExtensionSources> extensionSources;
    /// Standalone extension.mjs/.cjs/.js modules trusted by the host (`extensionPaths`).
    /// Sent whenever set, including an empty list; relative paths resolve against the
    /// session working directory.
    std::optional<std::vector<std::string>> extensionPaths;
    /// Host policy pre-check (experimental, client-side; never sent in the payload).
    std::optional<HostPolicyPreCheckOptions> hostPolicyPreCheck;
};

struct ResumeSessionConfig {
    std::optional<std::string> model;
    std::optional<std::string> reasoningEffort;
    std::vector<Tool> tools;
    std::optional<SystemMessageConfig> systemMessage;
    std::optional<std::vector<std::string>> availableTools;
    std::optional<std::vector<std::string>> excludedTools;
    std::optional<ProviderConfig> provider;
    bool streaming = false;
    PermissionHandler onPermissionRequest;
    UserInputHandler onUserInputRequest;
    ExitPlanModeHandler onExitPlanMode;
    std::optional<SessionHooks> hooks;
    std::optional<std::string> workingDirectory;
    std::optional<std::string> configDir;
    std::optional<std::map<std::string, MCPServerConfig>> mcpServers;
    std::optional<std::vector<CustomAgentConfig>> customAgents;
    std::optional<std::vector<std::string>> skillDirectories;
    std::optional<std::vector<std::string>> disabledSkills;
    std::optional<InfiniteSessionConfig> infiniteSessions;
    bool disableResume = false;

    /// Include sub-agent streaming events in the event stream. Default: true.
    std::optional<bool> includeSubAgentStreamingEvents;

    /// Per-property overrides for model capabilities, deep-merged over runtime defaults.
    std::optional<nlohmann::json> modelCapabilities;

    /// When true, auto-discovers MCP server configs from working directory. Default: false.
    std::optional<bool> enableConfigDiscovery;

    /// GitHub token for authentication. When set on session config, overrides the client-level token for this session only.
    std::optional<std::string> gitHubToken;

    /// Directories containing instruction files for the session.
    std::optional<std::vector<std::string>> instructionDirectories;

    /// Slash commands registered for this session.
    std::vector<CommandDefinition> commands;
    /// Handler for elicitation requests from the server.
    ElicitationHandler onElicitationRequest;

    // --- v2.6.0 upstream-sync session options (parity with @github/copilot-sdk) ---
    /// Enable the WebSocket transport for streamed responses (sent under `capi`).
    std::optional<bool> enableWebSocketResponses;
    /// Auto routing preference for the `auto` model (see AutoTier); sent under `capi`. Experimental.
    std::optional<std::string> autoTier;
    /// Ask-user tool variant (see AskUserVariant): "legacy" or "elicitation".
    std::optional<std::string> askUserVariant;
    /// GitHub token provider answering `gitHubToken.getToken`. Mutually exclusive with gitHubToken.
    GitHubTokenProvider gitHubTokenProvider;
    /// Sandbox configuration (experimental).
    std::optional<SandboxConfig> sandboxConfig;
    /// Runtime feature-flag overrides (sent whenever set, even if empty).
    std::optional<std::map<std::string, bool>> featureFlags;
    /// Model allowlist for this session.
    std::optional<std::vector<std::string>> allowedModels;
    /// OAuth client ID metadata document URL used for MCP OAuth.
    std::optional<std::string> authClientIdMetadataUrl;
    /// Directories containing custom agent definitions.
    std::optional<std::vector<std::string>> agentDirectories;
    /// Directories containing hook definitions.
    std::optional<std::vector<std::string>> hookDirectories;
    /// Whether an interactive user is present.
    std::optional<bool> interactiveUser;
    /// Managed settings to exclude from enforcement.
    std::optional<std::vector<std::string>> excludedManagedSettings;
    /// Enforce managed model defaults.
    std::optional<bool> enforceManagedModelDefaults;
    /// Allow recovering the conversation from the transcript (session.resume only).
    std::optional<bool> allowTranscriptRecovery;
    /// Session-level image generation configuration.
    std::optional<ImageGenerationConfig> imageGeneration;
    /// Autopilot continuation options.
    std::optional<AutopilotOptions> autopilot;

    // --- v3.0.0 session options (SDK protocol 4 parity with @github/copilot-sdk 2.0) ---
    /// Skip the session.resume event and its side effects (`suppressResumeEvent`).
    /// `disableResume` remains supported as a legacy alias.
    bool suppressResumeEvent = false;
    /// Named BYOK provider connections (`inference.providers`); re-supply them on cold resume.
    std::optional<std::vector<NamedProviderConfig>> providers;
    /// BYOK model definitions (`inference.models`); select one as "<provider>/<id>".
    std::optional<std::vector<ProviderModelConfig>> models;
    /// Provider used for unqualified model IDs (`inference.defaultProvider`).
    std::optional<std::string> defaultProvider;
    /// Send defaultProvider: null to clear the default provider (ignored when defaultProvider is set).
    bool clearDefaultProvider = false;
    /// Copilot API options (`github.capi`).
    std::optional<CapiConfig> capi;
    /// Permission mode (see PermissionMode).
    std::optional<std::string> permissionMode;
    /// Answers password and confirmation prompts from shell commands (`shellAuthentication.request`).
    ShellAuthenticationHandler onShellAuthenticationRequest;
    /// Persists memories the agent stores (`memoryStore.store`).
    MemoryStoreHandler storeMemory;

    // --- v3.2.0 session options (parity with @github/copilot-sdk 2.0.3-preview.5) ---
    /// Extension discovery sources (`extensionSources`); only the members that are set
    /// are sent. Warm resumes cannot change source overrides.
    std::optional<ExtensionSources> extensionSources;
    /// Standalone extension modules trusted by the host (`extensionPaths`). Sent whenever
    /// set; an empty list removes previously supplied entries.
    std::optional<std::vector<std::string>> extensionPaths;
    /// Host policy pre-check (experimental, client-side); re-supply it on every resume.
    std::optional<HostPolicyPreCheckOptions> hostPolicyPreCheck;
};

// ============================================================================
// Response Format & Image Types
// ============================================================================

/** Response format for message responses. */
enum class ResponseFormat {
    Text,
    Image,
    JsonObject
};

/** Convert ResponseFormat to string for JSON serialization. */
inline std::string responseFormatToString(ResponseFormat format) {
    switch (format) {
        case ResponseFormat::Text: return "text";
        case ResponseFormat::Image: return "image";
        case ResponseFormat::JsonObject: return "json_object";
        default: return "text";
    }
}

/** Options for image generation. */
struct ImageOptions {
    std::string size;       // e.g. "1024x1024"
    std::string quality;    // "hd" or "standard"
    std::string style;      // "natural" or "vivid"
};

inline void to_json(nlohmann::json& j, const ImageOptions& o) {
    j = nlohmann::json::object();
    if (!o.size.empty()) j["size"] = o.size;
    if (!o.quality.empty()) j["quality"] = o.quality;
    if (!o.style.empty()) j["style"] = o.style;
}

inline void from_json(const nlohmann::json& j, ImageOptions& o) {
    if (j.contains("size")) j["size"].get_to(o.size);
    if (j.contains("quality")) j["quality"].get_to(o.quality);
    if (j.contains("style")) j["style"].get_to(o.style);
}

/** Image data from an assistant image response. */
struct AssistantImageData {
    std::string format;          // "png", "jpeg", "webp"
    std::string base64;          // Base64-encoded image bytes
    std::string url;             // Optional temporary URL
    std::string revisedPrompt;   // The prompt the model actually used
    int width = 0;
    int height = 0;
};

inline void to_json(nlohmann::json& j, const AssistantImageData& d) {
    j = nlohmann::json::object();
    if (!d.format.empty()) j["format"] = d.format;
    if (!d.base64.empty()) j["base64"] = d.base64;
    if (!d.url.empty()) j["url"] = d.url;
    if (!d.revisedPrompt.empty()) j["revisedPrompt"] = d.revisedPrompt;
    if (d.width > 0) j["width"] = d.width;
    if (d.height > 0) j["height"] = d.height;
}

inline void from_json(const nlohmann::json& j, AssistantImageData& d) {
    if (j.contains("format")) j["format"].get_to(d.format);
    if (j.contains("base64")) j["base64"].get_to(d.base64);
    if (j.contains("url")) j["url"].get_to(d.url);
    if (j.contains("revisedPrompt")) j["revisedPrompt"].get_to(d.revisedPrompt);
    if (j.contains("width")) j["width"].get_to(d.width);
    if (j.contains("height")) j["height"].get_to(d.height);
}

/** A content block in a mixed text+image response. */
struct ContentBlock {
    std::string type;            // "text" or "image"
    std::string text;            // Text content (when type is "text")
    AssistantImageData image;    // Image data (when type is "image")
};

inline void to_json(nlohmann::json& j, const ContentBlock& b) {
    j = {{"type", b.type}};
    if (b.type == "text" && !b.text.empty()) j["text"] = b.text;
    if (b.type == "image") j["image"] = b.image;
}

inline void from_json(const nlohmann::json& j, ContentBlock& b) {
    j.at("type").get_to(b.type);
    if (j.contains("text")) j["text"].get_to(b.text);
    if (j.contains("image")) b.image = j["image"].get<AssistantImageData>();
}

// ============================================================================
// Message Options
// ============================================================================

/// Message provenance for MessageOptions::source: "user", "system", or "agent-<id>".
namespace MessageSource {
    inline constexpr const char* User = "user";
    inline constexpr const char* System = "system";

    /// Builds the source value for a message originating from an identified agent.
    inline std::string agent(const std::string& agentId) {
        return "agent-" + agentId;
    }
}

struct MessageOptions {
    std::string prompt;
    std::vector<Attachment> attachments;
    std::optional<std::string> mode;              // "enqueue" or "immediate"
    std::optional<ResponseFormat> responseFormat;  // Desired response format
    std::optional<ImageOptions> imageOptions;      // Options for image generation

    /// Custom HTTP headers to include in outbound model requests for this turn.
    std::optional<std::map<std::string, std::string>> requestHeaders;

    /// Agent mode to run this turn under (e.g. a custom agent name).
    std::optional<std::string> agentMode;
    /// Alternate prompt text to show in the transcript in place of `prompt`.
    std::optional<std::string> displayPrompt;

    /// Message provenance (see MessageSource). Omitted by default.
    std::optional<std::string> source;
    /// JSON Schema for structured output. When set, the request carries
    /// responseFormat {"type": "json_schema", ...} instead of the legacy responseFormat.
    std::optional<nlohmann::json> responseSchema;
    /// Opaque client-generated turn ID echoed on this turn's events (`clientTurnId`).
    std::optional<std::string> clientTurnId;
};

// ============================================================================
// Ping Response
// ============================================================================

namespace detail {

/// Parses an ISO 8601 UTC timestamp ("2026-11-22T21:29:43.527Z") into Unix epoch
/// milliseconds; returns 0 when the text is malformed.
inline int64_t parseIso8601UtcMillis(const std::string& text) {
    int year = 0, month = 0, day = 0, hour = 0, minute = 0, second = 0;
    if (std::sscanf(text.c_str(), "%4d-%2d-%2dT%2d:%2d:%2d",
                    &year, &month, &day, &hour, &minute, &second) != 6 ||
        month < 1 || month > 12) {
        return 0;
    }
    int64_t millis = 0;
    auto dot = text.find('.');
    if (dot != std::string::npos) {
        int64_t scale = 100;
        for (std::size_t i = dot + 1; i < text.size() && scale > 0; ++i, scale /= 10) {
            if (text[i] < '0' || text[i] > '9') break;
            millis += static_cast<int64_t>(text[i] - '0') * scale;
        }
    }
    // Days since 1970-01-01 for the proleptic Gregorian calendar.
    const int64_t y = static_cast<int64_t>(year) - (month <= 2 ? 1 : 0);
    const int64_t era = (y >= 0 ? y : y - 399) / 400;
    const int64_t yoe = y - era * 400;
    const int64_t doy = (153 * static_cast<int64_t>(month > 2 ? month - 3 : month + 9) + 2) / 5 + day - 1;
    const int64_t doe = yoe * 365 + yoe / 4 - yoe / 100 + doy;
    const int64_t days = era * 146097 + doe - 719468;
    return ((days * 24 + hour) * 60 + minute) * 60000 + static_cast<int64_t>(second) * 1000 + millis;
}

} // namespace detail

struct PingResponse {
    std::string message;
    /// Server time in Unix epoch milliseconds (the CLI reports an ISO 8601 string).
    int64_t timestamp = 0;
    std::optional<int> protocolVersion;
};

inline void from_json(const nlohmann::json& j, PingResponse& r) {
    if (j.contains("message") && j["message"].is_string()) j["message"].get_to(r.message);
    if (j.contains("timestamp")) {
        const auto& ts = j["timestamp"];
        if (ts.is_number()) {
            r.timestamp = ts.get<int64_t>();
        } else if (ts.is_string()) {
            r.timestamp = detail::parseIso8601UtcMillis(ts.get<std::string>());
        }
    }
    if (j.contains("protocolVersion") && j["protocolVersion"].is_number_integer())
        r.protocolVersion = j["protocolVersion"].get<int>();
}

// ============================================================================
// Status Responses
// ============================================================================

struct GetStatusResponse {
    std::string version;
    int protocolVersion = 0;
};

inline void from_json(const nlohmann::json& j, GetStatusResponse& r) {
    if (j.contains("version")) j["version"].get_to(r.version);
    if (j.contains("protocolVersion")) j["protocolVersion"].get_to(r.protocolVersion);
}

struct GetAuthStatusResponse {
    bool isAuthenticated = false;
    std::optional<std::string> authType;
    std::optional<std::string> host;
    std::optional<std::string> login;
    std::optional<std::string> statusMessage;
};

inline void from_json(const nlohmann::json& j, GetAuthStatusResponse& r) {
    if (j.contains("isAuthenticated")) j["isAuthenticated"].get_to(r.isAuthenticated);
    if (j.contains("authType")) r.authType = j["authType"].get<std::string>();
    if (j.contains("host")) r.host = j["host"].get<std::string>();
    if (j.contains("login")) r.login = j["login"].get<std::string>();
    if (j.contains("statusMessage")) r.statusMessage = j["statusMessage"].get<std::string>();
}

// ============================================================================
// Model Types
// ============================================================================

struct ModelSupports {
    bool vision = false;
    bool reasoningEffort = false;
};

inline void from_json(const nlohmann::json& j, ModelSupports& s) {
    if (j.contains("vision")) j["vision"].get_to(s.vision);
    if (j.contains("reasoningEffort")) j["reasoningEffort"].get_to(s.reasoningEffort);
}

struct ModelVisionLimits {
    std::vector<std::string> supportedMediaTypes;
    int maxPromptImages = 0;
    int maxPromptImageSize = 0;
};

inline void from_json(const nlohmann::json& j, ModelVisionLimits& l) {
    if (j.contains("supported_media_types")) j["supported_media_types"].get_to(l.supportedMediaTypes);
    if (j.contains("max_prompt_images")) j["max_prompt_images"].get_to(l.maxPromptImages);
    if (j.contains("max_prompt_image_size")) j["max_prompt_image_size"].get_to(l.maxPromptImageSize);
}

struct ModelLimits {
    std::optional<int> maxPromptTokens;
    int maxContextWindowTokens = 0;
    std::optional<ModelVisionLimits> vision;
    std::optional<int> maxOutputTokens;
};

inline void from_json(const nlohmann::json& j, ModelLimits& l) {
    if (j.contains("max_prompt_tokens") && !j["max_prompt_tokens"].is_null())
        l.maxPromptTokens = j["max_prompt_tokens"].get<int>();
    if (j.contains("max_context_window_tokens"))
        j["max_context_window_tokens"].get_to(l.maxContextWindowTokens);
    if (j.contains("vision") && !j["vision"].is_null())
        l.vision = j["vision"].get<ModelVisionLimits>();
    if (j.contains("max_output_tokens") && !j["max_output_tokens"].is_null())
        l.maxOutputTokens = j["max_output_tokens"].get<int>();
}

struct ModelCapabilities {
    ModelSupports supports;
    ModelLimits limits;
};

inline void from_json(const nlohmann::json& j, ModelCapabilities& c) {
    if (j.contains("supports")) j["supports"].get_to(c.supports);
    if (j.contains("limits")) j["limits"].get_to(c.limits);
}

struct ModelPolicy {
    std::string state; // "enabled", "disabled", "unconfigured"
    std::string terms;
};

inline void from_json(const nlohmann::json& j, ModelPolicy& p) {
    if (j.contains("state")) j["state"].get_to(p.state);
    if (j.contains("terms")) j["terms"].get_to(p.terms);
}

struct ModelBilling {
    double multiplier = 0.0;
};

inline void from_json(const nlohmann::json& j, ModelBilling& b) {
    if (j.contains("multiplier")) j["multiplier"].get_to(b.multiplier);
}

struct ModelInfo {
    std::string id;
    std::string name;
    ModelCapabilities capabilities;
    std::optional<ModelPolicy> policy;
    std::optional<ModelBilling> billing;
    std::optional<std::vector<std::string>> supportedReasoningEfforts;
    std::optional<std::string> defaultReasoningEffort;
};

inline void from_json(const nlohmann::json& j, ModelInfo& m) {
    j.at("id").get_to(m.id);
    j.at("name").get_to(m.name);
    if (j.contains("capabilities")) j["capabilities"].get_to(m.capabilities);
    if (j.contains("policy") && !j["policy"].is_null()) m.policy = j["policy"].get<ModelPolicy>();
    if (j.contains("billing") && !j["billing"].is_null()) m.billing = j["billing"].get<ModelBilling>();
    if (j.contains("supportedReasoningEfforts"))
        m.supportedReasoningEfforts = j["supportedReasoningEfforts"].get<std::vector<std::string>>();
    if (j.contains("defaultReasoningEffort"))
        m.defaultReasoningEffort = j["defaultReasoningEffort"].get<std::string>();
}

// ============================================================================
// Session Metadata
// ============================================================================

struct SessionMetadata {
    std::string sessionId;
    std::string startTime;
    std::string modifiedTime;
    std::optional<std::string> summary;
    bool isRemote = false;
};

inline void from_json(const nlohmann::json& j, SessionMetadata& m) {
    j.at("sessionId").get_to(m.sessionId);
    j.at("startTime").get_to(m.startTime);
    j.at("modifiedTime").get_to(m.modifiedTime);
    if (j.contains("summary") && !j["summary"].is_null())
        m.summary = j["summary"].get<std::string>();
    if (j.contains("isRemote")) j["isRemote"].get_to(m.isRemote);
}

// ============================================================================
// Session Lifecycle Events
// ============================================================================

struct SessionLifecycleEventMetadata {
    std::string startTime;
    std::string modifiedTime;
    std::optional<std::string> summary;
};

inline void from_json(const nlohmann::json& j, SessionLifecycleEventMetadata& m) {
    j.at("startTime").get_to(m.startTime);
    j.at("modifiedTime").get_to(m.modifiedTime);
    if (j.contains("summary") && !j["summary"].is_null())
        m.summary = j["summary"].get<std::string>();
}

struct SessionLifecycleEvent {
    std::string type; // "session.created", "session.deleted", "session.updated", etc.
    std::string sessionId;
    std::optional<SessionLifecycleEventMetadata> metadata;
};

inline void from_json(const nlohmann::json& j, SessionLifecycleEvent& e) {
    j.at("type").get_to(e.type);
    j.at("sessionId").get_to(e.sessionId);
    if (j.contains("metadata") && !j["metadata"].is_null())
        e.metadata = j["metadata"].get<SessionLifecycleEventMetadata>();
}

/// Handler for session lifecycle events.
using SessionLifecycleHandler = std::function<void(const SessionLifecycleEvent&)>;

// ============================================================================
// Session Filesystem Types
// ============================================================================

/// Configuration for a custom session filesystem provider.
struct SessionFsConfig {
    std::string initialCwd;
    std::string sessionStatePath;
    std::string conventions;
};

inline void to_json(nlohmann::json& j, const SessionFsConfig& c) {
    j = {{"initialCwd", c.initialCwd}, {"sessionStatePath", c.sessionStatePath}, {"conventions", c.conventions}};
}

inline void from_json(const nlohmann::json& j, SessionFsConfig& c) {
    j.at("initialCwd").get_to(c.initialCwd);
    j.at("sessionStatePath").get_to(c.sessionStatePath);
    j.at("conventions").get_to(c.conventions);
}

/// File metadata returned by session filesystem operations.
struct SessionFsFileInfo {
    std::string name;
    int64_t size = 0;
    bool isDirectory = false;
    bool isFile = false;
    std::optional<std::string> createdAt;
    std::optional<std::string> modifiedAt;
};

/// Abstract base class for session filesystem providers.
/// Implementors provide file operations scoped to a session.
class SessionFsProvider {
public:
    virtual ~SessionFsProvider() = default;
    virtual std::string readFile(const std::string& sessionId, const std::string& path) = 0;
    virtual void writeFile(const std::string& sessionId, const std::string& path, const std::string& content) = 0;
    virtual void appendFile(const std::string& sessionId, const std::string& path, const std::string& content) = 0;
    virtual bool exists(const std::string& sessionId, const std::string& path) = 0;
    virtual SessionFsFileInfo stat(const std::string& sessionId, const std::string& path) = 0;
    virtual void mkdir(const std::string& sessionId, const std::string& path, bool recursive) = 0;
    virtual std::vector<std::string> readdir(const std::string& sessionId, const std::string& path) = 0;
    virtual std::vector<SessionFsFileInfo> readdirWithTypes(const std::string& sessionId, const std::string& path) = 0;
    virtual void rm(const std::string& sessionId, const std::string& path, bool recursive) = 0;
    virtual void rename(const std::string& sessionId, const std::string& oldPath, const std::string& newPath) = 0;
};

// ============================================================================
// Client Options
// ============================================================================

/// Identity of the integrating application, sent on the `connect` handshake as
/// clientInfo {editorName, editorVersion, extensionName, extensionVersion}.
/// Empty fields are dropped; an all-empty identity skips `connect` entirely.
struct CopilotClientInfo {
    std::optional<std::string> applicationName;     // editorName
    std::optional<std::string> applicationVersion;  // editorVersion
    std::optional<std::string> integrationName;     // extensionName
    std::optional<std::string> integrationVersion;  // extensionVersion
};

struct CopilotClientOptions {
    /// Path to the CLI executable (default: "copilot").
    std::string cliPath = "copilot";

    /// Extra arguments to pass to the CLI executable (inserted before SDK-managed args).
    std::vector<std::string> cliArgs;

    /// Working directory for the CLI process.
    std::string cwd;

    /// Port for TCP transport (default: 0 = random port).
    int port = 0;

    /// Use stdio transport instead of TCP (default: true).
    bool useStdio = true;

    /// URL of an existing Copilot CLI server. Mutually exclusive with cliPath/useStdio.
    std::optional<std::string> cliUrl;

    /// Log level for the CLI server.
    std::string logLevel = "info";

    /// Auto-start the CLI server on first use (default: true).
    bool autoStart = true;

    /// Auto-restart the CLI server if it crashes (default: true).
    bool autoRestart = true;

    /// GitHub token for authentication.
    std::optional<std::string> githubToken;

    /// Whether to use the logged-in user for authentication (default: true, false when githubToken is set).
    std::optional<bool> useLoggedInUser;

    /// Server-wide idle timeout for sessions in seconds.
    std::optional<int> sessionIdleTimeoutSeconds;

    /// Configuration for a custom session filesystem provider.
    std::optional<SessionFsConfig> sessionFs;

    /// Override the Copilot home directory.
    std::optional<std::string> copilotHome;

    /// Token for TCP connection authentication.
    std::optional<std::string> tcpConnectionToken;

    /// Interceptor for outbound LLM inference HTTP/WebSocket requests.
    CopilotRequestHandler requestHandler;

    /// BYOK bearer-token provider used to mint fresh tokens for outbound model requests.
    BearerTokenProvider bearerTokenProvider;

    /// Built-in plugin directories to load.
    std::optional<std::vector<std::string>> builtinPluginDirectories;

    /// Use the in-process FFI transport instead of spawning a CLI.
    bool inProcess = false;

    /// Integrating application identity sent on the `connect` handshake (clientInfo).
    std::optional<CopilotClientInfo> clientInfo;

    /// Client mode (see ClientMode): "coding-agent" (default) or "empty". Empty mode
    /// requires availableTools on every create/resume and applies minimal defaults.
    std::string mode = ClientMode::CodingAgent;

    /// Network callbacks registered with `network.setProvider` after connecting.
    std::optional<NetworkOptions> network;
};

} // namespace copilot
