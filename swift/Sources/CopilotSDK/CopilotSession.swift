// ----------------------------------------------------------------------------------------------------
//  Copyright (c) Microsoft Corporation. All rights reserved.
// ----------------------------------------------------------------------------------------------------

import Foundation

/// Represents a single conversation session with the Copilot CLI.
///
/// A session maintains conversation state, handles events, and manages tool execution.
/// Sessions are created via `CopilotClient.createSession()` or resumed via
/// `CopilotClient.resumeSession()`.
///
/// Example:
/// ```swift
/// let session = try await client.createSession()
///
/// session.on { event in
///     if event.type == "assistant.message" {
///         print(event.data["content"] as? String ?? "")
///     }
/// }
///
/// let response = try await session.sendAndWait(MessageOptions(prompt: "Hello!"))
/// try await session.destroy()
/// ```
public actor CopilotSession {
    // MARK: - Properties

    /// The unique identifier for this session.
    public let sessionId: String

    /// Path to the session workspace directory when infinite sessions are enabled.
    public private(set) var workspacePath: String?

    private let rpcClient: JsonRpcClient
    private var eventHandlers: [UUID: SessionEventHandler] = [:]
    private var typedEventHandlers: [String: [UUID: SessionEventHandler]] = [:]
    private var toolHandlers: [String: ToolHandler] = [:]
    private var permissionHandler: PermissionHandler?
    private var userInputHandler: UserInputHandler?
    private var hooks: SessionHooks?
    private var exitPlanModeHandler: ExitPlanModeHandler?
    private var shellAuthenticationHandler: ShellAuthenticationHandler?
    private var memoryStoreHandler: MemoryStoreHandler?
    private var elicitationHandler: ElicitationHandler?
    private var commandHandlers: [String: CommandHandler] = [:]
    private var mcpAuthHandler: McpAuthHandler?
    private var hostPolicyPreCheckHandler: HostPolicyPreCheckHandler?
    private var pendingShellAuthentications: [String: ShellAuthenticationGate] = [:]
    /// External tool calls this session is running, keyed by request id, until answered.
    private var pendingExternalTools: [String: PendingExternalTool] = [:]
    private var pendingHostPolicyPreChecks: [UUID: Task<HostPolicyPreCheckResult, Error>] = [:]
    /// Delivers events to `dispatchEvent` one at a time, in arrival order.
    private nonisolated let eventContinuation: AsyncStream<SessionEvent>.Continuation
    private var onClose: (@Sendable () async -> Void)?
    private var isClosed = false

    // MARK: - Init

    /// Creates a new CopilotSession.
    /// - Parameters:
    ///   - sessionId: The unique session identifier.
    ///   - rpcClient: The JSON-RPC client for communication.
    ///   - workspacePath: Optional workspace path for infinite sessions.
    init(sessionId: String, rpcClient: JsonRpcClient, workspacePath: String? = nil) {
        self.sessionId = sessionId
        self.rpcClient = rpcClient
        self.workspacePath = workspacePath
        var continuation: AsyncStream<SessionEvent>.Continuation?
        let events = AsyncStream<SessionEvent> { continuation = $0 }
        self.eventContinuation = continuation!
        Task { [weak self] in
            for await event in events {
                guard let session = self else { break }
                await session.dispatchEvent(event)
            }
        }
    }

    deinit {
        eventContinuation.finish()
    }

    /// Sets the callback invoked once when the session is detached or destroyed.
    func setOnClose(_ handler: @escaping @Sendable () async -> Void) {
        onClose = handler
    }

    /// Records the workspace path reported by `session.create` / `session.resume`.
    func setWorkspacePath(_ path: String?) {
        workspacePath = path
    }

    // MARK: - Send Message

    /// Sends a message to this session.
    ///
    /// - Parameter options: The message options including prompt and optional attachments.
    /// - Returns: The message ID of the sent message.
    @discardableResult
    public func send(_ options: MessageOptions) async throws -> String {
        var params: [String: Any] = [
            "sessionId": sessionId,
            "prompt": options.prompt,
        ]

        if let attachments = options.attachments {
            params["attachments"] = attachments.map { $0.toDict() }
        }
        if let mode = options.mode {
            params["mode"] = mode
        }
        // The legacy `responseFormat` string is not accepted by SDK protocol 4 runtimes;
        // structured output is requested with `responseSchema`.
        if let schema = options.responseSchema {
            params["responseFormat"] = [
                "type": "json_schema",
                "jsonSchema": ["name": "response", "strict": true, "schema": schema] as [String: Any],
            ] as [String: Any]
        }
        if let source = options.source {
            params["source"] = source.rawValue
        }
        if let clientTurnId = options.clientTurnId {
            params["clientTurnId"] = clientTurnId
        }
        if let imageOptions = options.imageOptions {
            var imageDict: [String: Any] = [:]
            if let size = imageOptions.size { imageDict["size"] = size }
            if let quality = imageOptions.quality { imageDict["quality"] = quality }
            if let style = imageOptions.style { imageDict["style"] = style }
            params["imageOptions"] = imageDict
        }
        if let requestHeaders = options.requestHeaders {
            params["requestHeaders"] = requestHeaders
        }
        if let agentMode = options.agentMode {
            params["agentMode"] = agentMode
        }
        if let displayPrompt = options.displayPrompt {
            params["displayPrompt"] = displayPrompt
        }

        let response = try await rpcClient.sendRequest(method: "session.send", params: params)
        guard let messageId = response["messageId"] as? String else {
            throw CopilotError.invalidResponse("Missing messageId in session.send response")
        }
        return messageId
    }

    /// Sends a message and waits until the session becomes idle.
    ///
    /// This is a convenience method that combines `send` with waiting for the
    /// `session.idle` event. Events are still delivered to handlers while waiting.
    ///
    /// - Parameters:
    ///   - options: The message options.
    ///   - timeout: Timeout in seconds. Defaults to 60 seconds.
    /// - Returns: The final assistant message event, or nil if none was received.
    public func sendAndWait(
        _ options: MessageOptions,
        timeout: TimeInterval = 60
    ) async throws -> SessionEvent? {
        let state = SendAndWaitState()
        let handlerId = UUID()

        return try await withCheckedThrowingContinuation { continuation in
            // Set up a timeout task
            let timeoutTask = Task {
                try await Task.sleep(nanoseconds: UInt64(timeout * 1_000_000_000))
                if state.tryResume() {
                    Task { await self.removeEventHandler(handlerId) }
                    continuation.resume(
                        throwing: CopilotError.timeout(
                            "Timeout after \(timeout)s waiting for session.idle"))
                }
            }

            // Register event handler BEFORE sending to avoid race conditions
            let handler: SessionEventHandler = { event in
                if event.type == "assistant.message" {
                    state.setLastAssistantMessage(event)
                } else if event.type == "session.idle" {
                    if state.tryResume() {
                        timeoutTask.cancel()
                        Task { await self.removeEventHandler(handlerId) }
                        continuation.resume(returning: state.getLastAssistantMessage())
                    }
                } else if event.type == "session.error" {
                    if state.tryResume() {
                        timeoutTask.cancel()
                        Task { await self.removeEventHandler(handlerId) }
                        let msg = event.data["message"] as? String ?? "Unknown session error"
                        continuation.resume(throwing: CopilotError.operationFailed(msg))
                    }
                }
            }

            eventHandlers[handlerId] = handler

            // Now send the message
            Task {
                do {
                    try await self.send(options)
                } catch {
                    if state.tryResume() {
                        timeoutTask.cancel()
                        await self.removeEventHandler(handlerId)
                        continuation.resume(throwing: error)
                    }
                }
            }
        }
    }

    // MARK: - Event Subscription

    /// Subscribes to all events from this session.
    ///
    /// - Parameter handler: A callback function that receives all session events.
    /// - Returns: An ID that can be used to unsubscribe via `removeEventHandler`.
    @discardableResult
    public func on(_ handler: @escaping SessionEventHandler) -> UUID {
        let id = UUID()
        eventHandlers[id] = handler
        return id
    }

    /// Subscribes to a specific event type from this session.
    ///
    /// - Parameters:
    ///   - eventType: The event type string (e.g., "assistant.message", "session.idle").
    ///   - handler: A callback function that receives events of that type.
    /// - Returns: An ID that can be used to unsubscribe.
    @discardableResult
    public func on(_ eventType: String, handler: @escaping SessionEventHandler) -> UUID {
        let id = UUID()
        if typedEventHandlers[eventType] == nil {
            typedEventHandlers[eventType] = [:]
        }
        typedEventHandlers[eventType]![id] = handler
        return id
    }

    /// Removes an event handler by its ID.
    public func removeEventHandler(_ id: UUID) {
        eventHandlers.removeValue(forKey: id)
        for key in typedEventHandlers.keys {
            typedEventHandlers[key]?.removeValue(forKey: id)
        }
    }

    /// Subscribes to live shell output of running tools (`tool.shell_output` events).
    ///
    /// - Parameter handler: Receives each output chunk in publication order.
    /// - Returns: An ID that can be used to unsubscribe via `removeEventHandler`.
    @discardableResult
    public func onShellOutput(_ handler: @escaping @Sendable (ToolShellOutputData) -> Void) -> UUID {
        return on(SessionEventTypes.toolShellOutput) { event in
            if let data = ToolShellOutputData.from(event) {
                handler(data)
            }
        }
    }

    /// Subscribes to tool progress (`tool.execution_progress` events), which the runtime
    /// emits for each `ToolInvocation.reportProgress(_:)` call. Experimental.
    ///
    /// - Parameter handler: Receives each progress report in order.
    /// - Returns: An ID that can be used to unsubscribe via `removeEventHandler`.
    @discardableResult
    public func onToolProgress(
        _ handler: @escaping @Sendable (ToolExecutionProgressData) -> Void
    ) -> UUID {
        return on(SessionEventTypes.toolExecutionProgress) { event in
            if let data = ToolExecutionProgressData.from(event) {
                handler(data)
            }
        }
    }

    // MARK: - Event Dispatch (Internal)

    /// Queues an event for in-order dispatch without waiting for the handlers, so the
    /// transport keeps reading while they run.
    nonisolated func enqueueEvent(_ event: SessionEvent) {
        eventContinuation.yield(event)
    }

    /// Dispatches an event to all registered handlers. Requests the runtime broadcasts as
    /// events (external tools, permissions, elicitation, commands, MCP OAuth) are answered
    /// first, on tasks of their own.
    func dispatchEvent(_ event: SessionEvent) {
        handleBroadcastEvent(event)

        // Dispatch to typed handlers
        if let typed = typedEventHandlers[event.type] {
            for handler in typed.values {
                handler(event)
            }
        }

        // Dispatch to wildcard handlers
        for handler in eventHandlers.values {
            handler(event)
        }
    }

    // MARK: - Broadcast Requests (Internal)
    //
    // SDK protocol 4 runtimes never send `tool.call` or `permission.request` requests: tool
    // calls, permission prompts, elicitations, slash commands and MCP OAuth prompts reach
    // every attached client as session events, and the client that owns the handler answers
    // with the matching `session.*.handlePending*` RPC.

    private func handleBroadcastEvent(_ event: SessionEvent) {
        if isClosed { return }
        let data = event.data
        switch event.type {
        case "external_tool.requested":
            // Tools this client does not own belong to another connection: never answer them.
            if let hasHandler = data["hasHandler"] as? Bool, !hasHandler { return }
            guard let requestId = data["requestId"] as? String,
                let toolName = data["toolName"] as? String,
                let handler = toolHandlers[toolName],
                pendingExternalTools[requestId] == nil
            else { return }
            let call = ExternalToolCall(
                requestId: requestId,
                toolName: toolName,
                toolCallId: data["toolCallId"] as? String ?? "",
                arguments: data["arguments"]
            )
            let pending = PendingExternalTool()
            pendingExternalTools[requestId] = pending
            pending.task = Task { await self.runExternalTool(call, handler: handler, pending: pending) }

        case "external_tool.completed":
            // The runtime settled a call this client has not answered yet: stop it.
            guard let requestId = data["requestId"] as? String,
                let pending = pendingExternalTools.removeValue(forKey: requestId)
            else { return }
            pending.task?.cancel()

        case "permission.requested":
            if data["resolvedByHook"] as? Bool == true { return }
            guard let handler = permissionHandler, let requestId = data["requestId"] as? String
            else { return }
            let permissionRequest = data["permissionRequest"] as? [String: Any] ?? [:]
            let request = PermissionRequest(
                kind: permissionRequest["kind"] as? String ?? "unknown",
                toolCallId: permissionRequest["toolCallId"] as? String,
                rawData: permissionRequest,
                requestId: requestId,
                promptRequest: data["promptRequest"] as? [String: Any],
                agentMode: data["agentMode"] as? String,
                permissionMode: data["permissionMode"] as? String,
                ownerSessionId: data["ownerSessionId"] as? String,
                programToolCallId: data["programToolCallId"] as? String,
                assistedApprovalAssessment: data["assistedApprovalAssessment"] as? [String: Any]
            )
            Task { await self.runPermissionHandler(handler, request: request, requestId: requestId) }

        case "elicitation.requested":
            guard let handler = elicitationHandler, let requestId = data["requestId"] as? String
            else { return }
            let context = ElicitationContext(
                sessionId: sessionId,
                message: data["message"] as? String ?? "",
                requestedSchema: (data["requestedSchema"] as? [String: Any])?.mapValues {
                    AnyCodable($0)
                },
                mode: data["mode"] as? String,
                elicitationSource: data["elicitationSource"] as? String,
                url: data["url"] as? String,
                requestId: requestId,
                meta: (data["_meta"] as? [String: Any])?.mapValues { AnyCodable($0) }
            )
            Task { await self.runElicitationHandler(handler, context: context, requestId: requestId) }

        case "command.execute":
            guard let requestId = data["requestId"] as? String else { return }
            let context = CommandContext(
                sessionId: sessionId,
                command: data["command"] as? String ?? "",
                commandName: data["commandName"] as? String ?? "",
                args: data["args"] as? String ?? ""
            )
            let handler = commandHandlers[context.commandName]
            Task { await self.runCommandHandler(handler, context: context, requestId: requestId) }

        case "mcp.oauth_required":
            guard let handler = mcpAuthHandler, let requestId = data["requestId"] as? String
            else { return }
            Task { await self.runMcpAuthHandler(handler, requestId: requestId) }

        default:
            break
        }
    }

    /// Takes ownership of an external tool call so this invocation alone answers it. Done
    /// before the answer is sent: the runtime can broadcast `external_tool.completed` for the
    /// request before the answer's own response arrives.
    private func claimExternalTool(_ requestId: String, _ pending: PendingExternalTool) -> Bool {
        guard !isClosed, pendingExternalTools[requestId] === pending else { return false }
        pendingExternalTools.removeValue(forKey: requestId)
        return true
    }

    /// Runs a tool handler for `external_tool.requested` and answers with
    /// `session.tools.handlePendingToolCall` (`result`, or `error` when the handler throws).
    /// A `{success: false}` answer (another client answered first) is not an error.
    private func runExternalTool(
        _ call: ExternalToolCall, handler: ToolHandler, pending: PendingExternalTool
    ) async {
        let requestId = call.requestId
        defer {
            if pendingExternalTools[requestId] === pending {
                pendingExternalTools.removeValue(forKey: requestId)
            }
        }
        let reporter = ToolProgressReporter { [weak self] message in
            await self?.sendToolProgress(requestId: requestId, message: message)
        }
        let invocation = ToolInvocation(
            sessionId: sessionId,
            toolCallId: call.toolCallId,
            toolName: call.toolName,
            arguments: call.arguments,
            requestId: requestId,
            progressReporter: reporter
        )

        var claimed = false
        var errorMessage: String
        do {
            let rawResult: Any?
            do {
                rawResult = try await handler(call.arguments, invocation)
            } catch {
                reporter.disable()
                throw error
            }
            reporter.disable()
            guard let result = encodeToDictionary(Self.normalizeToolResult(rawResult)) else {
                throw CopilotError.operationFailed("failed to serialize the tool result")
            }
            guard claimExternalTool(requestId, pending) else { return }
            claimed = true
            _ = try await rpcClient.sendRequest(
                method: "session.tools.handlePendingToolCall",
                params: ["sessionId": sessionId, "requestId": requestId, "result": result])
            return
        } catch {
            errorMessage = Self.errorMessage(error)
        }

        if claimed {
            // The result never reached the runtime, which still waits on the call.
            if isClosed { return }
        } else if !claimExternalTool(requestId, pending) {
            return
        }
        // Handler errors are initial answers: retry a failed delivery once, but never retry
        // the fallback after a failed result delivery.
        for attempt in 0..<(claimed ? 1 : 2) {
            do {
                _ = try await rpcClient.sendRequest(
                    method: "session.tools.handlePendingToolCall",
                    params: ["sessionId": sessionId, "requestId": requestId, "error": errorMessage])
                return
            } catch {
                if claimed || attempt > 0 || isClosed { return }
                errorMessage = Self.errorMessage(error)
            }
        }
    }

    /// Best-effort `session.tools.reportProgress`; failures never reach the tool handler.
    private func sendToolProgress(requestId: String, message: String) async {
        if isClosed { return }
        _ = try? await rpcClient.sendRequest(
            method: "session.tools.reportProgress",
            params: ["sessionId": sessionId, "requestId": requestId, "message": message])
    }

    /// Runs the permission handler for `permission.requested` and answers with
    /// `session.permissions.handlePendingPermissionRequest`. A handler error answers
    /// `user-not-available`; `no-result` leaves the request unanswered.
    private func runPermissionHandler(
        _ handler: PermissionHandler, request: PermissionRequest, requestId: String
    ) async {
        do {
            let decision = try await handler(request, sessionId)
            guard let result = decision.toWireResult(), !isClosed else { return }
            _ = try await rpcClient.sendRequest(
                method: "session.permissions.handlePendingPermissionRequest",
                params: ["sessionId": sessionId, "requestId": requestId, "result": result])
        } catch {
            if isClosed { return }
            _ = try? await rpcClient.sendRequest(
                method: "session.permissions.handlePendingPermissionRequest",
                params: [
                    "sessionId": sessionId, "requestId": requestId,
                    "result": ["kind": "user-not-available"],
                ])
        }
    }

    /// Runs the elicitation handler for `elicitation.requested` and answers with
    /// `session.ui.handlePendingElicitation`; a handler error answers `cancel`.
    private func runElicitationHandler(
        _ handler: ElicitationHandler, context: ElicitationContext, requestId: String
    ) async {
        do {
            let answer = try await handler(context)
            var result: [String: Any] = ["action": answer.action]
            if let content = answer.content { result["content"] = content.mapValues { $0.value } }
            if let meta = answer.meta { result["_meta"] = meta.mapValues { $0.value } }
            if isClosed { return }
            _ = try await rpcClient.sendRequest(
                method: "session.ui.handlePendingElicitation",
                params: ["sessionId": sessionId, "requestId": requestId, "result": result])
        } catch {
            if isClosed { return }
            _ = try? await rpcClient.sendRequest(
                method: "session.ui.handlePendingElicitation",
                params: [
                    "sessionId": sessionId, "requestId": requestId,
                    "result": ["action": "cancel"],
                ])
        }
    }

    /// Runs the slash command handler for `command.execute` and answers with
    /// `session.commands.handlePendingCommand` (with `error` when it fails or is unknown).
    private func runCommandHandler(
        _ handler: CommandHandler?, context: CommandContext, requestId: String
    ) async {
        guard let handler = handler else {
            _ = try? await rpcClient.sendRequest(
                method: "session.commands.handlePendingCommand",
                params: [
                    "sessionId": sessionId, "requestId": requestId,
                    "error": "Unknown command: \(context.commandName)",
                ])
            return
        }
        do {
            try await handler(context)
            if isClosed { return }
            _ = try await rpcClient.sendRequest(
                method: "session.commands.handlePendingCommand",
                params: ["sessionId": sessionId, "requestId": requestId])
        } catch {
            if isClosed { return }
            _ = try? await rpcClient.sendRequest(
                method: "session.commands.handlePendingCommand",
                params: [
                    "sessionId": sessionId, "requestId": requestId,
                    "error": Self.errorMessage(error),
                ])
        }
    }

    /// Runs `SessionConfig.onMcpAuthRequest` for `mcp.oauth_required` and answers with
    /// `session.mcp.oauth.handlePendingRequest`: the token, or `cancelled` when the handler
    /// throws or returns an empty token.
    private func runMcpAuthHandler(_ handler: McpAuthHandler, requestId: String) async {
        var result: [String: Any] = ["kind": "cancelled"]
        if let token = try? await handler(ProviderTokenArgs(sessionId: sessionId)), !token.isEmpty {
            result = ["kind": "token", "accessToken": token]
        }
        if isClosed { return }
        _ = try? await rpcClient.sendRequest(
            method: "session.mcp.oauth.handlePendingRequest",
            params: ["sessionId": sessionId, "requestId": requestId, "result": result])
    }

    /// A non-empty description of `error` for `error` answers.
    static func errorMessage(_ error: Error) -> String {
        let message: String
        if let rpcError = error as? JsonRpcError {
            message = rpcError.message
        } else {
            message = error.localizedDescription
        }
        return message.isEmpty ? "Error" : message
    }

    /// Converts a tool handler's return value to the tool result object sent to the runtime.
    static func normalizeToolResult(_ result: Any?) -> ToolResultObject {
        guard let result = result else {
            return ToolResultObject(
                textResultForLlm: "Tool returned no result",
                resultType: .failure,
                error: "tool returned no result"
            )
        }
        if let resultObj = result as? ToolResultObject {
            return resultObj
        }
        if let toolResult = result as? ToolResult {
            return toolResult.toResultObject()
        }
        if let str = result as? String {
            return ToolResultObject(textResultForLlm: str, resultType: .success)
        }
        if JSONSerialization.isValidJSONObject(result),
            let data = try? JSONSerialization.data(withJSONObject: result, options: []),
            let str = String(data: data, encoding: .utf8)
        {
            return ToolResultObject(textResultForLlm: str, resultType: .success)
        }
        return ToolResultObject(textResultForLlm: String(describing: result), resultType: .success)
    }

    // MARK: - Tool Registration (Internal)

    /// Registers tool handlers for this session.
    func registerTools(_ tools: [Tool]) {
        toolHandlers.removeAll()
        for tool in tools {
            toolHandlers[tool.name] = tool.handler
        }
    }

    /// Gets a tool handler by name.
    func getToolHandler(_ name: String) -> ToolHandler? {
        return toolHandlers[name]
    }

    // MARK: - Permission Handler (Internal)

    /// Registers a permission handler.
    func registerPermissionHandler(_ handler: @escaping PermissionHandler) {
        permissionHandler = handler
    }

    // MARK: - Elicitation, Commands and MCP OAuth (Internal)

    /// Registers the elicitation handler (`elicitation.requested`).
    func registerElicitationHandler(_ handler: ElicitationHandler?) {
        elicitationHandler = handler
    }

    /// Registers slash command handlers keyed by command name (`command.execute`).
    func registerCommands(_ commands: [CommandDefinition]) {
        commandHandlers.removeAll()
        for command in commands {
            commandHandlers[command.name] = command.handler
        }
    }

    /// Registers the MCP OAuth handler (`mcp.oauth_required`).
    func registerMcpAuthHandler(_ handler: McpAuthHandler?) {
        mcpAuthHandler = handler
    }

    // MARK: - Host Policy Pre-Check (Internal)

    /// Registers the `hostPolicy.preCheck` callback.
    func registerHostPolicyPreCheck(_ handler: HostPolicyPreCheckHandler?) {
        hostPolicyPreCheckHandler = handler
    }

    /// Whether a `hostPolicy.preCheck` callback is registered.
    func hasHostPolicyPreCheck() -> Bool {
        hostPolicyPreCheckHandler != nil && !isClosed
    }

    /// Answers a `hostPolicy.preCheck` request with the registered callback. Closing the
    /// session cancels the callback.
    func handleHostPolicyPreCheck(_ request: HostPolicyPreCheckRequest) async throws
        -> HostPolicyPreCheckResult
    {
        guard let handler = hostPolicyPreCheckHandler, !isClosed else {
            throw JsonRpcError(code: -32600, message: "Host policy pre-check owner is unavailable")
        }
        let id = UUID()
        let task = Task { try await handler(request) }
        pendingHostPolicyPreChecks[id] = task
        defer { pendingHostPolicyPreChecks.removeValue(forKey: id) }
        return try await task.value
    }

    // MARK: - User Input Handler (Internal)

    /// Registers a user input handler.
    func registerUserInputHandler(_ handler: @escaping UserInputHandler) {
        userInputHandler = handler
    }

    /// Handles a user input request from the server.
    func handleUserInputRequest(_ request: UserInputRequest) async throws -> UserInputResponse {
        guard let handler = userInputHandler else {
            throw CopilotError.operationFailed(
                "User input requested but no handler registered")
        }
        return try await handler(request, sessionId)
    }

    // MARK: - Hooks (Internal)

    /// Registers hook handlers.
    func registerHooks(_ hooks: SessionHooks) {
        self.hooks = hooks
    }

    // MARK: - Exit Plan Mode Handler (Internal)

    /// Registers an exit plan mode handler.
    func registerExitPlanModeHandler(_ handler: @escaping ExitPlanModeHandler) {
        exitPlanModeHandler = handler
    }

    /// Handles an exit plan mode request from the server.
    func handleExitPlanModeRequest(_ request: ExitPlanModeRequest) async throws -> ExitPlanModeResponse {
        guard let handler = exitPlanModeHandler else {
            return ExitPlanModeResponse(approved: true)
        }
        do {
            return try await handler(request)
        } catch {
            return ExitPlanModeResponse(approved: true)
        }
    }

    // MARK: - Shell Authentication (Internal)

    /// Registers the shell authentication handler.
    func registerShellAuthenticationHandler(_ handler: ShellAuthenticationHandler?) {
        shellAuthenticationHandler = handler
    }

    /// Answers a `shellAuthentication.request`. Resolves to `.cancel` when no handler is
    /// registered, the handler throws, or the runtime cancels the request first.
    func handleShellAuthenticationRequest(_ request: ShellAuthenticationRequest) async
        -> ShellAuthenticationResponse
    {
        guard let handler = shellAuthenticationHandler, !isClosed, !request.requestId.isEmpty
        else {
            return .cancel
        }
        let requestId = request.requestId
        let gate = ShellAuthenticationGate()
        pendingShellAuthentications[requestId]?.cancel()
        pendingShellAuthentications[requestId] = gate
        let response = await withCheckedContinuation {
            (continuation: CheckedContinuation<ShellAuthenticationResponse, Never>) in
            gate.bind(continuation)
            gate.attach(
                Task {
                    let answer = (try? await handler(request)) ?? .cancel
                    gate.resume(answer)
                })
        }
        if pendingShellAuthentications[requestId] === gate {
            pendingShellAuthentications.removeValue(forKey: requestId)
        }
        return response
    }

    /// Handles a `shellAuthentication.cancel`: the pending request resolves to `.cancel`
    /// and any later answer from the handler is ignored.
    func cancelShellAuthenticationRequest(_ requestId: String) {
        pendingShellAuthentications.removeValue(forKey: requestId)?.cancel()
    }

    // MARK: - Memory Store (Internal)

    /// Registers the app-side memory store.
    func registerMemoryStore(_ handler: MemoryStoreHandler?) {
        memoryStoreHandler = handler
    }

    /// Stores a memory with the registered handler (`memoryStore.store`).
    func handleMemoryStore(_ memory: StoredMemory) async throws {
        guard let handler = memoryStoreHandler, !isClosed else {
            throw JsonRpcError(code: -32000, message: "Memory store owner is unavailable")
        }
        try await handler(memory)
    }

    /// Handles a hook invocation from the server.
    func handleHooksInvoke(hookType: String, input: Any?) async throws -> Any? {
        guard let hooks = hooks else {
            return nil
        }

        switch hookType {
        case "preToolUse":
            guard let handler = hooks.onPreToolUse else { return nil }
            if let inputDict = input as? [String: Any] {
                let data = try JSONSerialization.data(withJSONObject: inputDict, options: [])
                let hookInput = try JSONDecoder().decode(PreToolUseHookInput.self, from: data)
                let output = try await handler(hookInput, sessionId)
                if let output = output {
                    return encodeToDictionary(output)
                }
            }
            return nil

        case "postToolUse":
            guard let handler = hooks.onPostToolUse else { return nil }
            if let inputDict = input as? [String: Any] {
                let data = try JSONSerialization.data(withJSONObject: inputDict, options: [])
                let hookInput = try JSONDecoder().decode(PostToolUseHookInput.self, from: data)
                let output = try await handler(hookInput, sessionId)
                if let output = output {
                    return encodeToDictionary(output)
                }
            }
            return nil

        case "userPromptSubmitted":
            guard let handler = hooks.onUserPromptSubmitted else { return nil }
            if let inputDict = input as? [String: Any] {
                let data = try JSONSerialization.data(withJSONObject: inputDict, options: [])
                let hookInput = try JSONDecoder().decode(
                    UserPromptSubmittedHookInput.self, from: data)
                let output = try await handler(hookInput, sessionId)
                if let output = output {
                    return encodeToDictionary(output)
                }
            }
            return nil

        case "userPromptTransformed":
            guard let handler = hooks.onUserPromptTransformed else { return nil }
            if let inputDict = input as? [String: Any] {
                let data = try JSONSerialization.data(withJSONObject: inputDict, options: [])
                let hookInput = try JSONDecoder().decode(
                    UserPromptSubmittedHookInput.self, from: data)
                let output = try await handler(hookInput, sessionId)
                if let output = output {
                    return encodeToDictionary(output)
                }
            }
            return nil

        case "sessionStart":
            guard let handler = hooks.onSessionStart else { return nil }
            if let inputDict = input as? [String: Any] {
                let data = try JSONSerialization.data(withJSONObject: inputDict, options: [])
                let hookInput = try JSONDecoder().decode(SessionStartHookInput.self, from: data)
                let output = try await handler(hookInput, sessionId)
                if let output = output {
                    return encodeToDictionary(output)
                }
            }
            return nil

        case "sessionEnd":
            guard let handler = hooks.onSessionEnd else { return nil }
            if let inputDict = input as? [String: Any] {
                let data = try JSONSerialization.data(withJSONObject: inputDict, options: [])
                let hookInput = try JSONDecoder().decode(SessionEndHookInput.self, from: data)
                let output = try await handler(hookInput, sessionId)
                if let output = output {
                    return encodeToDictionary(output)
                }
            }
            return nil

        case "errorOccurred":
            guard let handler = hooks.onErrorOccurred else { return nil }
            if let inputDict = input as? [String: Any] {
                let data = try JSONSerialization.data(withJSONObject: inputDict, options: [])
                let hookInput = try JSONDecoder().decode(ErrorOccurredHookInput.self, from: data)
                let output = try await handler(hookInput, sessionId)
                if let output = output {
                    return encodeToDictionary(output)
                }
            }
            return nil

        case "subagentStart":
            guard let handler = hooks.onSubagentStart else { return nil }
            if let inputDict = input as? [String: Any] {
                let data = try JSONSerialization.data(withJSONObject: inputDict, options: [])
                let hookInput = try JSONDecoder().decode(SubagentStartHookInput.self, from: data)
                let output = try await handler(hookInput, sessionId)
                if let output = output {
                    return encodeToDictionary(output)
                }
            }
            return nil

        case "subagentStop":
            guard let handler = hooks.onSubagentStop else { return nil }
            if let inputDict = input as? [String: Any] {
                let data = try JSONSerialization.data(withJSONObject: inputDict, options: [])
                let hookInput = try JSONDecoder().decode(SubagentStopHookInput.self, from: data)
                let output = try await handler(hookInput, sessionId)
                if let output = output {
                    return encodeToDictionary(output)
                }
            }
            return nil

        default:
            return nil
        }
    }

    // MARK: - Get Metadata

    /// Retrieves metadata for this session.
    ///
    /// - Returns: A dictionary containing the session metadata.
    public func getMetadata() async throws -> [String: Any] {
        return try await rpcClient.sendRequest(
            method: "session.getMetadata",
            params: ["sessionId": sessionId]
        )
    }

    // MARK: - Get Messages

    /// Retrieves all events and messages from this session's history.
    ///
    /// - Returns: An array of all session events.
    public func getMessages() async throws -> [SessionEvent] {
        let response = try await rpcClient.sendRequest(
            method: "session.getMessages",
            params: ["sessionId": sessionId]
        )

        guard let events = response["events"] as? [[String: Any]] else {
            throw CopilotError.invalidResponse("Invalid getMessages response")
        }

        return events.compactMap { SessionEvent.from(dict: $0) }
    }

    // MARK: - Destroy

    /// Releases this session without deleting its on-disk state (`session.detach`), so it
    /// can be resumed later with `CopilotClient.resumeSession`. Falls back to the legacy
    /// `session.destroy` on runtimes without `session.detach`.
    ///
    /// After calling this method, the session can no longer be used. All event handlers
    /// and tool handlers are cleared.
    public func detach() async throws {
        if isClosed { return }
        var response: [String: Any] = [:]
        do {
            response = try await rpcClient.sendRequest(
                method: "session.detach", params: ["sessionId": sessionId])
            if response["success"] as? Bool == false {
                response = try await rpcClient.sendRequest(
                    method: "session.detach", params: ["sessionId": sessionId])
            }
        } catch let error as JsonRpcError where error.isMethodNotFound {
            response = try await rpcClient.sendRequest(
                method: "session.destroy", params: ["sessionId": sessionId])
        }
        if response["success"] as? Bool == false {
            let message = response["error"] as? String ?? "Unknown error"
            throw CopilotError.operationFailed("Failed to detach session \(sessionId): \(message)")
        }
        await releaseResources()
    }

    /// Destroys this session and releases all associated resources.
    ///
    /// Equivalent to `detach()`: the on-disk state is kept, so the conversation can be
    /// resumed with `CopilotClient.resumeSession`. To delete it, use
    /// `CopilotClient.deleteSession`.
    public func destroy() async throws {
        try await detach()
    }

    /// Clears local state, resolves pending prompts, and notifies the owning client.
    private func releaseResources() async {
        if isClosed { return }
        clearLocalState()
        let close = onClose
        onClose = nil
        await close?()
    }

    /// Closes the session locally without notifying the client, for a session whose
    /// `session.create` / `session.resume` failed.
    func discard() {
        if isClosed { return }
        clearLocalState()
        onClose = nil
    }

    /// Marks the session closed, drops every handler, and stops pending callbacks: running
    /// tool handlers are cancelled and never answered, and progress reports stop.
    private func clearLocalState() {
        isClosed = true
        eventHandlers.removeAll()
        typedEventHandlers.removeAll()
        toolHandlers.removeAll()
        permissionHandler = nil
        userInputHandler = nil
        hooks = nil
        exitPlanModeHandler = nil
        shellAuthenticationHandler = nil
        memoryStoreHandler = nil
        elicitationHandler = nil
        commandHandlers.removeAll()
        mcpAuthHandler = nil
        hostPolicyPreCheckHandler = nil
        for gate in pendingShellAuthentications.values {
            gate.cancel()
        }
        pendingShellAuthentications.removeAll()
        for pending in pendingExternalTools.values {
            pending.task?.cancel()
        }
        pendingExternalTools.removeAll()
        for task in pendingHostPolicyPreChecks.values {
            task.cancel()
        }
        pendingHostPolicyPreChecks.removeAll()
        eventContinuation.finish()
    }

    // MARK: - Abort

    /// Aborts the currently processing message in this session.
    ///
    /// The session remains valid and can continue to be used for new messages. Failures
    /// arrive as a `JsonRpcError`.
    public func abort() async throws {
        let _ = try await rpcClient.sendRequest(
            method: "session.abort",
            params: ["sessionId": sessionId]
        )
    }

    // MARK: - Tools, Permissions and Commands RPCs

    /// Reports progress for a pending external tool call (`session.tools.reportProgress`).
    /// Tool handlers normally use `ToolInvocation.reportProgress(_:)`, which never throws;
    /// this raw wrapper reports failures, including `JsonRpcError.isMethodNotFound` on
    /// runtimes without the method. Experimental.
    ///
    /// - Parameters:
    ///   - requestId: The `requestId` of the `external_tool.requested` event.
    ///   - message: Progress text, emitted verbatim as `tool.execution_progress`.
    public func reportToolProgress(requestId: String, message: String) async throws {
        _ = try await rpcClient.sendRequest(
            method: "session.tools.reportProgress",
            params: ["sessionId": sessionId, "requestId": requestId, "message": message])
    }

    /// Returns the session's permission capabilities (`session.permissions.getCapabilities`).
    /// Experimental.
    public func getPermissionCapabilities() async throws -> PermissionsCapabilities {
        let result = try await rpcClient.sendRequest(
            method: "session.permissions.getCapabilities", params: ["sessionId": sessionId])
        return PermissionsCapabilities.from(result)
    }

    /// Applies a patch of permission policy fields (`session.permissions.configure`); unset
    /// fields stay unchanged. Experimental.
    ///
    /// - Returns: The runtime's `success` flag.
    @discardableResult
    public func configurePermissions(_ params: PermissionsConfigureParams) async throws -> Bool {
        return try await configurePermissions(params.toWireFormat())
    }

    /// Applies raw `session.permissions.configure` parameters (any `PermissionsConfigureParams`
    /// field of the runtime schema, for example `rules`, `paths`, or `urls`). Experimental.
    ///
    /// - Returns: The runtime's `success` flag.
    @discardableResult
    public func configurePermissions(_ params: [String: Any]) async throws -> Bool {
        var wire = params
        wire["sessionId"] = sessionId
        let result = try await rpcClient.sendRequest(
            method: "session.permissions.configure", params: wire)
        return result["success"] as? Bool ?? false
    }

    // MARK: - Model, Policy, and Permission Controls

    /// Changes the Auto routing preference without changing the session's model
    /// (`session.model.switchAutoTier`). Pass nil to return to the provider's default Auto
    /// routing. Requires the session model to be `auto`. Experimental.
    ///
    /// - Returns: The raw result dictionary from the runtime.
    @discardableResult
    public func switchAutoTier(_ tier: AutoTier?) async throws -> [String: Any] {
        var params: [String: Any] = ["sessionId": sessionId]
        if let tier = tier {
            params["autoTier"] = tier.rawValue
        } else {
            params["autoTier"] = NSNull()
        }
        return try await rpcClient.sendRequest(
            method: "session.model.switchAutoTier", params: params)
    }

    /// Re-runs the managed-settings Policy Helper for this session
    /// (`session.managedSettings.recheckPolicyHelper`).
    ///
    /// - Returns: The managed settings snapshot; when the helper still fails it carries
    ///   `policyHelperFailure` (parse it with `PolicyHelperFailure.from(_:)`).
    @discardableResult
    public func recheckPolicyHelper() async throws -> [String: Any] {
        return try await rpcClient.sendRequest(
            method: "session.managedSettings.recheckPolicyHelper",
            params: ["sessionId": sessionId]
        )
    }

    /// Sets the permission mode (`session.permissions.setMode`), for example `"manual"`,
    /// `"assisted"`, or `"allow-all"`. A refused mode returns `success == false` with a
    /// `reason` such as `PermissionModeRefusalReason.managedPolicy`.
    public func setPermissionMode(_ mode: String) async throws -> PermissionModeSetResult {
        let result = try await rpcClient.sendRequest(
            method: "session.permissions.setMode",
            params: ["sessionId": sessionId, "mode": mode]
        )
        return PermissionModeSetResult(
            success: result["success"] as? Bool ?? false,
            mode: result["mode"] as? String ?? mode,
            reason: result["reason"] as? String
        )
    }
}

/// An external tool call this session is running; the task is cancelled when the runtime
/// settles the call first or the session closes.
private final class PendingExternalTool: @unchecked Sendable {
    var task: Task<Void, Never>?
}

/// The `external_tool.requested` fields a tool handler needs.
private struct ExternalToolCall: @unchecked Sendable {
    let requestId: String
    let toolName: String
    let toolCallId: String
    let arguments: Any?
}

/// Resolves a pending shell authentication request exactly once, whether the handler
/// answers or the runtime cancels the request first.
private final class ShellAuthenticationGate: @unchecked Sendable {
    private let lock = NSLock()
    private var continuation: CheckedContinuation<ShellAuthenticationResponse, Never>?
    private var task: Task<Void, Never>?
    private var cancelled = false

    /// Binds the continuation that receives the answer (or `.cancel`).
    func bind(_ continuation: CheckedContinuation<ShellAuthenticationResponse, Never>) {
        lock.lock()
        let alreadyCancelled = cancelled
        if !alreadyCancelled { self.continuation = continuation }
        lock.unlock()
        if alreadyCancelled { continuation.resume(returning: .cancel) }
    }

    /// Tracks the task running the handler so a cancel can stop it.
    func attach(_ task: Task<Void, Never>) {
        lock.lock()
        let finished = cancelled || continuation == nil
        if !finished { self.task = task }
        lock.unlock()
        if finished { task.cancel() }
    }

    func resume(_ response: ShellAuthenticationResponse) {
        lock.lock()
        let continuation = self.continuation
        self.continuation = nil
        task = nil
        lock.unlock()
        continuation?.resume(returning: response)
    }

    func cancel() {
        lock.lock()
        cancelled = true
        let continuation = self.continuation
        self.continuation = nil
        let task = self.task
        self.task = nil
        lock.unlock()
        task?.cancel()
        continuation?.resume(returning: .cancel)
    }
}

/// Thread-safe state container for `sendAndWait` to avoid mutating captured vars
/// in concurrently-executing closures.
private final class SendAndWaitState: @unchecked Sendable {
    private let lock = NSLock()
    private var _resumed = false
    private var _lastAssistantMessage: SessionEvent?

    /// Atomically attempts to mark as resumed. Returns true if this call was the one
    /// that flipped the flag (i.e., first caller wins).
    func tryResume() -> Bool {
        lock.lock()
        defer { lock.unlock() }
        if _resumed { return false }
        _resumed = true
        return true
    }

    func setLastAssistantMessage(_ event: SessionEvent) {
        lock.lock()
        defer { lock.unlock() }
        _lastAssistantMessage = event
    }

    func getLastAssistantMessage() -> SessionEvent? {
        lock.lock()
        defer { lock.unlock() }
        return _lastAssistantMessage
    }
}
