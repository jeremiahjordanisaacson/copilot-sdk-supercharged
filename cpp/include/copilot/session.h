/*---------------------------------------------------------------------------------------------
 *  Copyright (c) Microsoft Corporation. All rights reserved.
 *--------------------------------------------------------------------------------------------*/

#pragma once

#include <atomic>
#include <condition_variable>
#include <functional>
#include <map>
#include <memory>
#include <mutex>
#include <optional>
#include <string>
#include <vector>

#include "copilot/json_rpc_client.h"
#include "copilot/types.h"

namespace copilot {

/// Represents a single conversation session with the Copilot CLI.
///
/// A session maintains conversation state, handles events, and manages tool execution.
/// Sessions are created via CopilotClient::createSession() or resumed via
/// CopilotClient::resumeSession().
///
/// Custom tools, permission requests, elicitations, slash commands and MCP OAuth
/// requests arrive as broadcast session events (`external_tool.requested`,
/// `permission.requested`, `elicitation.requested`, `command.execute`,
/// `mcp.oauth_required`). The session runs the registered handler on a separate
/// thread and answers with the matching session RPC, so handlers may block and may
/// call back into the SDK.
///
/// Thread-safe: all public methods can be called from any thread.
class CopilotSession : public std::enable_shared_from_this<CopilotSession> {
public:
    /// The unique identifier for this session.
    const std::string sessionId;

    /// Path to the session workspace directory when infinite sessions are enabled.
    /// Empty if infinite sessions are disabled.
    std::string workspacePath() const;

    /// Sends a message to this session.
    /// @return The message ID of the queued message.
    std::string send(const MessageOptions& options);

    /// Sends a message and waits until the session becomes idle.
    /// Returns the last assistant.message event received, or std::nullopt if none.
    /// @param options  The message to send.
    /// @param timeoutMs  Timeout in milliseconds (default: 60000).
    /// @throws std::runtime_error on timeout or session error.
    std::optional<SessionEvent> sendAndWait(const MessageOptions& options, int timeoutMs = 60000);

    /// Sends a message requesting structured output that conforms to `responseSchema`
    /// (a JSON Schema), waits via sendAndWait(), and returns the final assistant
    /// content parsed as JSON.
    /// @throws std::runtime_error if the run completes without assistant content,
    ///         nlohmann::json::parse_error if the content is not valid JSON.
    nlohmann::json sendAndWaitStructured(const MessageOptions& options,
                                         const nlohmann::json& responseSchema,
                                         int timeoutMs = 60000);

    /// Changes the Auto routing preference without changing the selected model
    /// (`session.model.switchAutoTier`). Pass std::nullopt to return to the
    /// provider's default Auto routing. Returns the runtime's acknowledgement
    /// (status, effectiveAutoTier, pendingAutoTier, ...). Experimental.
    nlohmann::json setAutoTier(const std::optional<std::string>& autoTier);

    /// Returns the effective managed settings for this session (`session.managedSettings.get`).
    nlohmann::json getManagedSettings();

    /// Re-runs the managed-settings policy helper for this session
    /// (`session.managedSettings.recheckPolicyHelper`).
    nlohmann::json recheckPolicyHelper();

    /// Requests a permission mode (see PermissionMode) via `session.permissions.setMode`.
    /// When managed policy refuses the change, `success` is false and `reason` is
    /// PermissionModeRefusalReason::ManagedPolicy.
    PermissionModeResult setPermissionMode(const std::string& mode);

    /// Returns the session's permission capabilities (`session.permissions.getCapabilities`).
    /// Experimental.
    PermissionsCapabilities getPermissionCapabilities();

    /// Applies a permission policy patch (`session.permissions.configure`, experimental).
    /// `params` is a PermissionsConfigureParams object; every member is optional, for
    /// example {"hostPolicyPreCheck": {"enabled": true, "policyRevision": 1}},
    /// approveAllToolPermissionRequests, approveAllReadPermissionRequests,
    /// assistedApprovalInstructions or hostPolicyPermissionHandler. The session id is
    /// added by the SDK. Returns the runtime's result ({"success": bool}).
    nlohmann::json configurePermissions(const nlohmann::json& params);

    /// Subscribe to all events from this session.
    /// @return An ID that can be passed to off() to unsubscribe.
    uint64_t on(SessionEventHandler handler);

    /// Subscribe to events of a specific type from this session.
    /// @return An ID that can be passed to off() to unsubscribe.
    uint64_t on(const std::string& eventType, SessionEventHandler handler);

    /// Unsubscribe a previously registered event handler.
    void off(uint64_t handlerId);

    /// Get all events/messages from this session's history.
    std::vector<SessionEvent> getMessages();

    /// Get metadata for this session.
    nlohmann::json getMetadata();

    /// Destroy this session and release resources.
    /// Sends `session.detach` (falling back to `session.destroy` on older CLIs);
    /// on-disk session state is preserved so the session can be resumed later.
    void destroy();

    /// Abort the currently processing message.
    void abort();

    // -- Internal methods called by CopilotClient --

    /// @internal Dispatch an event to all registered handlers. Broadcast request events
    /// (`external_tool.requested`, `permission.requested`, ...) are answered first.
    void dispatchEvent(const SessionEvent& event);

    /// @internal Register tools for this session.
    void registerTools(const std::vector<Tool>& tools);

    /// @internal Get a tool handler by name.
    ToolHandler getToolHandler(const std::string& name) const;

    /// @internal Register a permission handler.
    void registerPermissionHandler(PermissionHandler handler);

    /// @internal Runs the permission handler and returns its raw result (the SDK answers
    /// `permission.requested` events itself; this helper is kept for compatibility).
    PermissionRequestResult handlePermissionRequest(const PermissionRequest& request);

    /// @internal Register a user input handler.
    void registerUserInputHandler(UserInputHandler handler);

    /// @internal Handle a user input request from the CLI.
    UserInputResponse handleUserInputRequest(const UserInputRequest& request);

    /// @internal Register hook handlers.
    void registerHooks(const SessionHooks& hooks);

    /// @internal Handle a hook invocation from the CLI.
    nlohmann::json handleHooksInvoke(const std::string& hookType, const nlohmann::json& input);

    /// @internal Register an exit plan mode handler.
    void registerExitPlanModeHandler(ExitPlanModeHandler handler);

    /// @internal Handle an exit plan mode request from the CLI.
    ExitPlanModeResponse handleExitPlanModeRequest(const ExitPlanModeRequest& request);

    /// @internal Register a shell authentication handler.
    void registerShellAuthenticationHandler(ShellAuthenticationHandler handler);

    /// @internal Handle a shell authentication request from the CLI (cancel when no handler).
    ShellAuthenticationResponse handleShellAuthenticationRequest(const ShellAuthenticationRequest& request,
                                                                 std::function<bool()> isCancelled);

    /// @internal Register a memory store callback.
    void registerMemoryStoreHandler(MemoryStoreHandler handler);

    /// @internal Hand a stored memory to the callback; returns false when none is registered.
    bool handleMemoryStore(const StoredMemory& memory);

    /// @internal Register the elicitation handler (`elicitation.requested`).
    void registerElicitationHandler(ElicitationHandler handler);

    /// @internal Register slash command handlers (`command.execute`).
    void registerCommands(const std::vector<CommandDefinition>& commands);

    /// @internal Register the MCP OAuth handler (`mcp.oauth_required`).
    void registerMcpAuthHandler(McpAuthHandler handler);

    /// @internal Register the host policy pre-check handler (`hostPolicy.preCheck`).
    void registerHostPolicyPreCheckHandler(HostPolicyPreCheckHandler handler);

    /// @internal The host policy pre-check handler, or nullptr when none is registered.
    HostPolicyPreCheckHandler getHostPolicyPreCheckHandler() const;

private:
    friend class CopilotClient;

    // Tracks one in-flight external tool request (see handleBroadcastEvent()).
    struct PendingExternalTool {
        std::atomic<bool> cancelled{false};
    };

    CopilotSession(const std::string& sessionId, std::shared_ptr<JsonRpcClient> client,
                   const std::string& workspacePath);

    // Answers broadcast request events (tools, permissions, elicitation, commands,
    // MCP OAuth) on handler threads; called first by dispatchEvent().
    void handleBroadcastEvent(const SessionEvent& event);
    void executeToolAndRespond(ToolHandler handler, ToolInvocation invocation,
                               std::shared_ptr<PendingExternalTool> pending);
    bool claimExternalTool(const std::string& requestId, const std::shared_ptr<PendingExternalTool>& pending);
    void forgetExternalTool(const std::string& requestId, const std::shared_ptr<PendingExternalTool>& pending);
    void executePermissionAndRespond(PermissionHandler handler, std::string requestId, PermissionRequest request);
    void executeElicitationAndRespond(ElicitationHandler handler, ElicitationContext context);
    void executeCommandAndRespond(std::string requestId, CommandContext context);
    void executeMcpAuthAndRespond(McpAuthHandler handler, std::string requestId);
    void sendToolProgress(const std::string& requestId, const std::string& message);
    // Marks the session disconnected: broadcast events are ignored and late answers dropped.
    void markDisconnected();
    bool isDisconnected() const { return disconnected_.load(); }

    std::shared_ptr<JsonRpcClient> client_;
    std::string workspacePath_;
    std::atomic<bool> disconnected_{false};

    // Event handlers
    struct HandlerEntry {
        uint64_t id;
        std::string eventType; // empty = wildcard
        SessionEventHandler fn;
    };
    mutable std::mutex handlerMutex_;
    std::vector<HandlerEntry> handlers_;
    uint64_t nextHandlerId_ = 0;

    // Tool handlers
    mutable std::mutex toolMutex_;
    std::map<std::string, ToolHandler> toolHandlers_;

    // Permission handler
    mutable std::mutex permissionMutex_;
    PermissionHandler permissionHandler_;

    // User input handler
    mutable std::mutex userInputMutex_;
    UserInputHandler userInputHandler_;

    // Hooks
    mutable std::mutex hooksMutex_;
    std::optional<SessionHooks> hooks_;

    // Exit plan mode handler
    mutable std::mutex exitPlanModeMutex_;
    ExitPlanModeHandler exitPlanModeHandler_;

    // Shell authentication handler
    mutable std::mutex shellAuthenticationMutex_;
    ShellAuthenticationHandler shellAuthenticationHandler_;

    // Memory store callback
    mutable std::mutex memoryStoreMutex_;
    MemoryStoreHandler memoryStoreHandler_;

    // In-flight external tool requests keyed by requestId
    std::mutex pendingToolsMutex_;
    std::map<std::string, std::shared_ptr<PendingExternalTool>> pendingExternalTools_;

    // Elicitation, slash command, MCP OAuth and host policy pre-check handlers
    mutable std::mutex interactionMutex_;
    ElicitationHandler elicitationHandler_;
    std::map<std::string, CommandHandler> commandHandlers_;
    McpAuthHandler mcpAuthHandler_;
    HostPolicyPreCheckHandler hostPolicyPreCheckHandler_;

    // Invoked once after a successful destroy() (e.g. to drop a GitHub token
    // provider registration). Guarded by handlerMutex_.
    std::function<void()> onDisconnected_;
};

} // namespace copilot
