// ----------------------------------------------------------------------------------------------------
//  Copyright (c) Microsoft Corporation. All rights reserved.
// ----------------------------------------------------------------------------------------------------

import Foundation
import XCTest

@testable import CopilotSDK

/// SDK protocol 4 dispatch tests against a scripted JSON-RPC runtime (no CLI or proxy needed).
///
/// Tool calls, permission prompts, elicitations and slash commands arrive as broadcast
/// session events and are answered with `session.*.handlePending*` RPCs; the runtime never
/// sends `tool.call` or `permission.request` requests.
final class ProtocolDispatchTests: XCTestCase {
    private var runtime: MockRuntime!
    private var client: CopilotClient!

    override func setUp() async throws {
        try await super.setUp()
        runtime = MockRuntime()
        runtime.start()
        client = CopilotClient()
        await client.connectForTesting(
            readHandle: runtime.toClient.fileHandleForReading,
            writeHandle: runtime.toRuntime.fileHandleForWriting)
    }

    override func tearDown() async throws {
        await client.forceStop()
        runtime.stop()
        try await super.tearDown()
    }

    private func encryptTool(
        _ body: @escaping @Sendable (ToolInvocation) async throws -> Any? = { _ in "HELLO" }
    ) -> Tool {
        defineTool(
            name: "encrypt_string",
            description: "Encrypts a string",
            parameters: [
                "type": "object",
                "properties": ["input": ["type": "string", "description": "String to encrypt"]],
                "required": ["input"],
            ]
        ) { _, invocation in
            try await body(invocation)
        }
    }

    private func toolRequested(
        _ sessionId: String, requestId: String, toolName: String = "encrypt_string",
        hasHandler: Bool? = nil
    ) -> [String: Any] {
        var data: [String: Any] = [
            "requestId": requestId, "sessionId": sessionId, "toolCallId": "toolcall_0",
            "toolName": toolName, "arguments": ["input": "Hello"],
        ]
        if let hasHandler = hasHandler { data["hasHandler"] = hasHandler }
        return data
    }

    // MARK: - Session payloads

    func testCreatePayloadDeclaresEventPathHandlersAndV32Options() async throws {
        let session = try await client.createSession(
            SessionConfig(
                model: "claude-sonnet-4.5",
                tools: [encryptTool()],
                onPermissionRequest: { _, _ in .approveOnce },
                mcpServers: [
                    "deferred": .local(command: "srv", deferTools: ToolDefer.never),
                    "plain": .http(url: "https://example.test/mcp"),
                ],
                commands: [CommandDefinition(name: "deploy", description: "Deploy") { _ in }],
                onElicitationRequest: { _ in ElicitationResult(action: "cancel") },
                extensionSources: ExtensionSources(plugins: false),
                extensionPaths: []
            ))
        let create = try await runtime.waitForRequest("session.create")
        let sessionId = await session.sessionId

        XCTAssertEqual(create["sessionId"] as? String, sessionId)
        let definition = ((create["tools"] as? [String: Any])?["definitions"] as? [[String: Any]])?.first
        XCTAssertEqual(definition?["name"] as? String, "encrypt_string")
        XCTAssertEqual(definition?["hasHandler"] as? Bool, true)
        XCTAssertEqual((create["permissions"] as? [String: Any])?["request"] as? Bool, true)
        let interaction = create["interaction"] as? [String: Any]
        XCTAssertEqual(interaction?["requestElicitation"] as? Bool, true)
        let commands = interaction?["commands"] as? [[String: Any]]
        XCTAssertEqual(commands?.first?["name"] as? String, "deploy")
        XCTAssertEqual(commands?.first?["description"] as? String, "Deploy")
        XCTAssertEqual(create["extensionSources"] as? [String: Bool], ["plugins": false])
        XCTAssertEqual(create["extensionPaths"] as? [String], [])
        let servers = (create["mcp"] as? [String: Any])?["servers"] as? [String: Any]
        XCTAssertEqual((servers?["deferred"] as? [String: Any])?["deferTools"] as? String, "never")
        XCTAssertNil((servers?["plain"] as? [String: Any])?["deferTools"])
        XCTAssertNil(create["hostPolicyPreCheck"])
    }

    func testResumePayloadSendsExtensionPathsOnlyWhenSupplied() async throws {
        _ = try await client.resumeSession(
            "resumed-1", config: ResumeSessionConfig(extensionPaths: []))
        let first = try await runtime.waitForRequest("session.resume")
        XCTAssertEqual(first["extensionPaths"] as? [String], [])
        XCTAssertNil(first["extensionSources"])
        XCTAssertEqual((first["permissions"] as? [String: Any])?["request"] as? Bool, false)

        _ = try await client.resumeSession(
            "resumed-2",
            config: ResumeSessionConfig(
                extensionSources: ExtensionSources(user: true, project: false)))
        let second = try await runtime.waitForRequest("session.resume")
        XCTAssertNil(second["extensionPaths"])
        XCTAssertEqual(
            second["extensionSources"] as? [String: Bool], ["user": true, "project": false])
    }

    // MARK: - External tools

    func testExternalToolRequestedRunsHandlerAndAnswersWithResult() async throws {
        let arguments = ArgumentsBox()
        let tool = defineTool(name: "encrypt_string", parameters: ["type": "object"]) {
            args, invocation in
            arguments.set(args as? [String: Any], requestId: invocation.requestId)
            return "HELLO"
        }
        let session = try await client.createSession(SessionConfig(tools: [tool]))
        let sessionId = await session.sessionId

        runtime.sendEvent(sessionId, type: "external_tool.requested", data: toolRequested(sessionId, requestId: "req-1"))

        let answer = try await runtime.waitForRequest("session.tools.handlePendingToolCall")
        XCTAssertEqual(answer["sessionId"] as? String, sessionId)
        XCTAssertEqual(answer["requestId"] as? String, "req-1")
        XCTAssertNil(answer["error"])
        let result = answer["result"] as? [String: Any]
        XCTAssertEqual(result?["textResultForLlm"] as? String, "HELLO")
        XCTAssertEqual(result?["resultType"] as? String, "success")
        XCTAssertEqual(arguments.arguments?["input"] as? String, "Hello")
        XCTAssertEqual(arguments.requestId, "req-1")
    }

    func testThrowingToolHandlerAnswersWithError() async throws {
        struct Boom: Error, LocalizedError {
            var errorDescription: String? { "boom" }
        }
        let session = try await client.createSession(
            SessionConfig(tools: [encryptTool { _ in throw Boom() }]))
        let sessionId = await session.sessionId

        runtime.sendEvent(sessionId, type: "external_tool.requested", data: toolRequested(sessionId, requestId: "req-err"))

        let answer = try await runtime.waitForRequest("session.tools.handlePendingToolCall")
        XCTAssertEqual(answer["requestId"] as? String, "req-err")
        XCTAssertEqual(answer["error"] as? String, "boom")
        XCTAssertNil(answer["result"])
    }

    func testToolEventsThisClientDoesNotOwnAreNotAnswered() async throws {
        let session = try await client.createSession(SessionConfig(tools: [encryptTool()]))
        let sessionId = await session.sessionId

        runtime.sendEvent(sessionId, type: "external_tool.requested", data: toolRequested(sessionId, requestId: "other-tool", toolName: "not_mine"))
        runtime.sendEvent(sessionId, type: "external_tool.requested", data: toolRequested(sessionId, requestId: "no-handler", hasHandler: false))
        // A request this client does own proves the earlier events were processed.
        runtime.sendEvent(sessionId, type: "external_tool.requested", data: toolRequested(sessionId, requestId: "mine"))

        let answer = try await runtime.waitForRequest("session.tools.handlePendingToolCall")
        XCTAssertEqual(answer["requestId"] as? String, "mine")
        try await Task.sleep(nanoseconds: 200_000_000)
        XCTAssertEqual(runtime.requests("session.tools.handlePendingToolCall").count, 1)
    }

    func testCompletedEventBeforeAnswerResponseDoesNotBreakTheAnswer() async throws {
        runtime.onRequest = { runtime, method, params in
            if method == "session.tools.handlePendingToolCall" {
                // The runtime settles the call (and broadcasts it) before answering the RPC,
                // and another client already answered: success false.
                runtime.sendEvent(
                    params["sessionId"] as? String ?? "", type: "external_tool.completed",
                    data: ["requestId": params["requestId"] ?? ""])
                return .result(["success": false])
            }
            return nil
        }
        let session = try await client.createSession(SessionConfig(tools: [encryptTool()]))
        let sessionId = await session.sessionId

        runtime.sendEvent(sessionId, type: "external_tool.requested", data: toolRequested(sessionId, requestId: "req-race"))

        let answer = try await runtime.waitForRequest("session.tools.handlePendingToolCall")
        XCTAssertNotNil(answer["result"])
        try await Task.sleep(nanoseconds: 300_000_000)
        // `success: false` is not an error: no fallback error answer follows.
        XCTAssertEqual(runtime.requests("session.tools.handlePendingToolCall").count, 1)
    }

    func testCompletedEventCancelsARunningHandlerWithoutAnswering() async throws {
        let started = Flag()
        let cancelled = Flag()
        let session = try await client.createSession(
            SessionConfig(tools: [
                encryptTool { _ in
                    started.set()
                    while !Task.isCancelled {
                        try? await Task.sleep(nanoseconds: 10_000_000)
                    }
                    cancelled.set()
                    return "TOO LATE"
                }
            ]))
        let sessionId = await session.sessionId

        runtime.sendEvent(sessionId, type: "external_tool.requested", data: toolRequested(sessionId, requestId: "req-cancel"))
        try await started.wait()
        runtime.sendEvent(sessionId, type: "external_tool.completed", data: ["requestId": "req-cancel"])

        try await cancelled.wait()
        try await Task.sleep(nanoseconds: 200_000_000)
        XCTAssertTrue(runtime.requests("session.tools.handlePendingToolCall").isEmpty)
    }

    func testDuplicateRequestIdRunsTheHandlerOnce() async throws {
        let calls = Counter()
        let release = Flag()
        let session = try await client.createSession(
            SessionConfig(tools: [
                encryptTool { _ in
                    calls.increment()
                    try await release.wait()
                    return "HELLO"
                }
            ]))
        let sessionId = await session.sessionId

        runtime.sendEvent(sessionId, type: "external_tool.requested", data: toolRequested(sessionId, requestId: "dup"))
        runtime.sendEvent(sessionId, type: "external_tool.requested", data: toolRequested(sessionId, requestId: "dup"))
        try await Task.sleep(nanoseconds: 200_000_000)
        release.set()

        _ = try await runtime.waitForRequest("session.tools.handlePendingToolCall")
        try await Task.sleep(nanoseconds: 200_000_000)
        XCTAssertEqual(calls.value, 1)
        XCTAssertEqual(runtime.requests("session.tools.handlePendingToolCall").count, 1)
    }

    // MARK: - Tool progress

    func testReportProgressIsBestEffortAndStopsAfterTheHandlerReturns() async throws {
        runtime.onRequest = { _, method, _ in
            method == "session.tools.reportProgress"
                ? .error(code: -32601, message: "Unhandled method session.tools.reportProgress")
                : nil
        }
        let retained = InvocationBox()
        let session = try await client.createSession(
            SessionConfig(tools: [
                encryptTool { invocation in
                    retained.invocation = invocation
                    await invocation.reportProgress("encrypting")
                    return "HELLO"
                }
            ]))
        let sessionId = await session.sessionId

        runtime.sendEvent(sessionId, type: "external_tool.requested", data: toolRequested(sessionId, requestId: "req-progress"))

        let progress = try await runtime.waitForRequest("session.tools.reportProgress")
        XCTAssertEqual(progress["sessionId"] as? String, sessionId)
        XCTAssertEqual(progress["requestId"] as? String, "req-progress")
        XCTAssertEqual(progress["message"] as? String, "encrypting")
        // A failing progress RPC never fails the tool call.
        let answer = try await runtime.waitForRequest("session.tools.handlePendingToolCall")
        XCTAssertEqual((answer["result"] as? [String: Any])?["textResultForLlm"] as? String, "HELLO")

        await retained.invocation?.reportProgress("after return")
        try await Task.sleep(nanoseconds: 200_000_000)
        XCTAssertEqual(runtime.requests("session.tools.reportProgress").count, 1)
        // Invocations created outside the SDK report nothing.
        await ToolInvocation(sessionId: "s", toolCallId: "t", toolName: "n", arguments: nil)
            .reportProgress("ignored")
    }

    // MARK: - Permissions

    func testPermissionRequestedAnswersWithProtocol4Kinds() async throws {
        let decisions: [String: PermissionRequestResult] = [
            "approve": .approved,
            "deny": .deniedByUser,
            "rules": .deniedByRules,
            "feedback": PermissionRequestResult(kind: "reject", feedback: "not now"),
            "session": .approveForSession,
            "skip": .noResult,
        ]
        let seen = RequestLog()
        let session = try await client.createSession(
            SessionConfig(onPermissionRequest: { request, _ in
                seen.append(request)
                if request.requestId == "throws" {
                    throw CopilotError.operationFailed("handler failed")
                }
                return decisions[request.requestId ?? ""] ?? .reject
            }))
        let sessionId = await session.sessionId
        let create = try await runtime.waitForRequest("session.create")
        XCTAssertEqual((create["permissions"] as? [String: Any])?["request"] as? Bool, true)

        let expected: [(String, [String: String])] = [
            ("approve", ["kind": "approve-once"]),
            ("deny", ["kind": "reject"]),
            ("rules", ["kind": "reject"]),
            ("feedback", ["kind": "reject", "feedback": "not now"]),
            ("session", ["kind": "approve-for-session"]),
            ("throws", ["kind": "user-not-available"]),
        ]
        for (requestId, result) in expected {
            runtime.sendEvent(
                sessionId, type: "permission.requested",
                data: [
                    "requestId": requestId,
                    "permissionRequest": ["kind": "custom-tool", "toolCallId": "tc", "toolName": "encrypt_string"],
                    "promptRequest": ["kind": "custom-tool"],
                    "agentMode": "interactive",
                ])
            let answer = try await runtime.waitForRequest("session.permissions.handlePendingPermissionRequest")
            XCTAssertEqual(answer["sessionId"] as? String, sessionId)
            XCTAssertEqual(answer["requestId"] as? String, requestId)
            XCTAssertEqual(answer["result"] as? [String: String], result, requestId)
        }

        runtime.sendEvent(sessionId, type: "permission.requested", data: ["requestId": "skip", "permissionRequest": ["kind": "read"]])
        runtime.sendEvent(sessionId, type: "permission.requested", data: ["requestId": "hook", "permissionRequest": ["kind": "read"], "resolvedByHook": true])
        try await Task.sleep(nanoseconds: 300_000_000)
        XCTAssertEqual(runtime.requests("session.permissions.handlePendingPermissionRequest").count, expected.count)
        XCTAssertFalse(seen.requestIds.contains("hook"))
        let first = seen.requests.first { $0.requestId == "approve" }
        XCTAssertEqual(first?.kind, "custom-tool")
        XCTAssertEqual(first?.toolCallId, "tc")
        XCTAssertEqual(first?.agentMode, "interactive")
        XCTAssertEqual(first?.promptRequest?["kind"] as? String, "custom-tool")
    }

    // MARK: - Elicitation and commands

    func testElicitationRequestedAnswersWithTheHandlerResult() async throws {
        let session = try await client.createSession(
            SessionConfig(onElicitationRequest: { context in
                if context.message == "fail" { throw CopilotError.operationFailed("no") }
                return ElicitationResult(action: "accept", content: ["name": AnyCodable("Ada")])
            }))
        let sessionId = await session.sessionId

        runtime.sendEvent(sessionId, type: "elicitation.requested", data: ["requestId": "e1", "message": "Who?", "mode": "form", "requestedSchema": ["type": "object"]])
        let accepted = try await runtime.waitForRequest("session.ui.handlePendingElicitation")
        XCTAssertEqual(accepted["sessionId"] as? String, sessionId)
        XCTAssertEqual(accepted["requestId"] as? String, "e1")
        let result = accepted["result"] as? [String: Any]
        XCTAssertEqual(result?["action"] as? String, "accept")
        XCTAssertEqual((result?["content"] as? [String: Any])?["name"] as? String, "Ada")

        runtime.sendEvent(sessionId, type: "elicitation.requested", data: ["requestId": "e2", "message": "fail"])
        let cancelled = try await runtime.waitForRequest("session.ui.handlePendingElicitation")
        XCTAssertEqual(cancelled["requestId"] as? String, "e2")
        XCTAssertEqual(cancelled["result"] as? [String: String], ["action": "cancel"])
    }

    func testCommandExecuteAnswersSuccessFailureAndUnknownCommands() async throws {
        let ran = RequestLog()
        let session = try await client.createSession(
            SessionConfig(commands: [
                CommandDefinition(name: "deploy") { context in ran.append(context.args) },
                CommandDefinition(name: "broken") { _ in throw CopilotError.operationFailed("deploy failed") },
            ]))
        let sessionId = await session.sessionId

        runtime.sendEvent(sessionId, type: "command.execute", data: ["requestId": "c1", "command": "/deploy prod", "commandName": "deploy", "args": "prod"])
        let ok = try await runtime.waitForRequest("session.commands.handlePendingCommand")
        XCTAssertEqual(ok["sessionId"] as? String, sessionId)
        XCTAssertEqual(ok["requestId"] as? String, "c1")
        XCTAssertNil(ok["error"])
        XCTAssertEqual(ran.args, ["prod"])

        runtime.sendEvent(sessionId, type: "command.execute", data: ["requestId": "c2", "command": "/broken", "commandName": "broken", "args": ""])
        let failed = try await runtime.waitForRequest("session.commands.handlePendingCommand")
        XCTAssertEqual(failed["requestId"] as? String, "c2")
        XCTAssertEqual(failed["error"] as? String, "Operation failed: deploy failed")

        runtime.sendEvent(sessionId, type: "command.execute", data: ["requestId": "c3", "command": "/nope", "commandName": "nope", "args": ""])
        let unknown = try await runtime.waitForRequest("session.commands.handlePendingCommand")
        XCTAssertEqual(unknown["requestId"] as? String, "c3")
        XCTAssertEqual(unknown["error"] as? String, "Unknown command: nope")
    }

    // MARK: - Host policy pre-check

    func testHostPolicyPreCheckIsConfiguredOnlyWhenSupportedAndRoutesRequests() async throws {
        let capabilitySupported = Flag()
        runtime.onRequest = { _, method, _ in
            guard method == "session.permissions.getCapabilities" else { return nil }
            var result: [String: Any] = ["assistedApproval": true, "bypassPermissions": false]
            if capabilitySupported.isSet { result["hostPolicyPreCheck"] = true }
            return .result(result)
        }
        let options = HostPolicyPreCheckOptions(policyRevision: 7) { request in
            HostPolicyPreCheckResult(
                decision: request.requestId == "approve-me" ? .approve : .defer,
                policyRevision: request.policyRevision)
        }

        _ = try await client.createSession(SessionConfig(hostPolicyPreCheck: options))
        _ = try await runtime.waitForRequest("session.permissions.getCapabilities")
        try await Task.sleep(nanoseconds: 100_000_000)
        XCTAssertTrue(runtime.requests("session.permissions.configure").isEmpty)

        capabilitySupported.set()
        let session = try await client.createSession(SessionConfig(hostPolicyPreCheck: options))
        let sessionId = await session.sessionId
        let configure = try await runtime.waitForRequest("session.permissions.configure")
        XCTAssertEqual(configure["sessionId"] as? String, sessionId)
        let declared = configure["hostPolicyPreCheck"] as? [String: Any]
        XCTAssertEqual(declared?["enabled"] as? Bool, true)
        XCTAssertEqual(jsonInt64(declared?["policyRevision"]), 7)
        XCTAssertNil(runtime.requests("session.create").last?["hostPolicyPreCheck"])

        let approved = try await runtime.request(
            "hostPolicy.preCheck",
            params: [
                "sessionId": sessionId, "requestId": "approve-me", "policyRevision": 7,
                "permissionRequest": ["kind": "read"], "promptRequest": ["kind": "read"],
            ])
        XCTAssertEqual(approved.result?["decision"] as? String, "approve")
        XCTAssertEqual(jsonInt64(approved.result?["policyRevision"]), 7)

        let unknown = try await runtime.request(
            "hostPolicy.preCheck",
            params: ["sessionId": "missing", "requestId": "r", "policyRevision": 7, "permissionRequest": [:], "promptRequest": [:]])
        XCTAssertEqual(unknown.errorCode, -32600)
        XCTAssertEqual(unknown.errorMessage, "Host policy pre-check owner is unavailable")

        let plain = try await client.createSession(SessionConfig())
        let plainId = await plain.sessionId
        let noHandler = try await runtime.request(
            "hostPolicy.preCheck",
            params: ["sessionId": plainId, "requestId": "r", "policyRevision": 7, "permissionRequest": [:], "promptRequest": [:]])
        XCTAssertEqual(noHandler.errorCode, -32600)
        XCTAssertEqual(noHandler.errorMessage, "Host policy pre-check owner is unavailable")
    }

    // MARK: - Server-scoped RPCs and events

    func testRuntimeCommandCatalogAndContextBoardPrompt() async throws {
        runtime.onRequest = { _, method, _ in
            switch method {
            case "commands.list":
                return .result([
                    "commands": [[
                        "name": "add-dir", "description": "Add a directory", "kind": "builtin",
                        "allowDuringAgentExecution": true, "aliases": ["ad"],
                        "input": ["hint": "directory", "required": true, "completion": "directory"],
                    ]]
                ])
            case "contextBoard.getConsolidationPrompt":
                return .result(["prompt": "Consolidate the board."])
            default:
                return nil
            }
        }

        let catalog = try await client.listCommands(includeUnavailable: true)
        let request = try await runtime.waitForRequest("commands.list")
        XCTAssertEqual(request as? [String: Bool], ["includeUnavailable": true])
        XCTAssertEqual(catalog.commands.first?.name, "add-dir")
        XCTAssertEqual(catalog.commands.first?.kind, "builtin")
        XCTAssertEqual(catalog.commands.first?.allowDuringAgentExecution, true)
        XCTAssertEqual(catalog.commands.first?.aliases, ["ad"])
        XCTAssertEqual(catalog.commands.first?.input?.hint, "directory")
        XCTAssertEqual(catalog.commands.first?.input?.required, true)

        _ = try await client.listCommands()
        let unset = try await runtime.waitForRequest("commands.list")
        XCTAssertTrue(unset.isEmpty)

        let prompt = try await client.getContextBoardConsolidationPrompt()
        XCTAssertEqual(prompt, "Consolidate the board.")
        let promptRequest = try await runtime.waitForRequest("contextBoard.getConsolidationPrompt")
        XCTAssertTrue(promptRequest.isEmpty)
    }

    func testOccurredAtIsParsedFromTheEnvelope() {
        let forwarded = SessionEvent.from(dict: [
            "id": "e1", "timestamp": "2026-11-25T10:00:01Z", "occurredAt": "2026-11-25T10:00:00Z",
            "type": "assistant.message", "data": ["content": "hi"],
        ])
        XCTAssertEqual(forwarded?.occurredAt, "2026-11-25T10:00:00Z")
        let live = SessionEvent.from(dict: [
            "id": "e2", "timestamp": "2026-11-25T10:00:01Z", "type": "session.idle", "data": [:],
        ])
        XCTAssertNotNil(live)
        XCTAssertNil(live?.occurredAt)
    }

    func testToolExecutionProgressEventExposesToolCallIdAndMessage() async throws {
        let session = try await client.createSession(SessionConfig())
        let sessionId = await session.sessionId
        let received = Flag()
        let progress = ProgressBox()
        await session.onToolProgress { data in
            progress.data = data
            received.set()
        }

        runtime.sendEvent(sessionId, type: "tool.execution_progress", data: ["toolCallId": "toolcall_0", "progressMessage": "encrypting"])

        try await received.wait()
        XCTAssertEqual(progress.data?.toolCallId, "toolcall_0")
        XCTAssertEqual(progress.data?.progressMessage, "encrypting")
    }
}

// MARK: - Scripted runtime

enum MockResponse {
    case result([String: Any])
    case error(code: Int, message: String)
}

/// The answer to a request the mock runtime sent to the client.
struct MockReply {
    let result: [String: Any]?
    let errorCode: Int?
    let errorMessage: String?
}

/// A JSON-RPC peer standing in for the Copilot CLI: it records the client's requests,
/// answers them (session lifecycle and `handlePending*` calls succeed by default), and
/// sends events and requests to the client.
final class MockRuntime: @unchecked Sendable {
    let toClient = Pipe()
    let toRuntime = Pipe()
    /// Answers a client request first; nil falls back to the default answer.
    var onRequest: ((MockRuntime, String, [String: Any]) -> MockResponse?)? {
        get { lock.lock(); defer { lock.unlock() }; return _onRequest }
        set { lock.lock(); _onRequest = newValue; lock.unlock() }
    }

    private let lock = NSLock()
    private var _onRequest: ((MockRuntime, String, [String: Any]) -> MockResponse?)?
    private var received: [(method: String, params: [String: Any])] = []
    private var consumed: [String: Int] = [:]
    private var replies: [Int: MockReply] = [:]
    private var nextId = 1000
    private var buffer = Data()

    func start() {
        let handle = toRuntime.fileHandleForReading
        let thread = Thread { [weak self] in
            while true {
                let chunk = handle.availableData
                if chunk.isEmpty { return }
                guard let self = self else { return }
                self.consume(chunk)
            }
        }
        thread.start()
    }

    func stop() {
        try? toClient.fileHandleForWriting.close()
    }

    /// Requests the client sent with `method`, in order.
    func requests(_ method: String) -> [[String: Any]] {
        lock.lock()
        defer { lock.unlock() }
        return received.filter { $0.method == method }.map { $0.params }
    }

    /// Waits for the next request with `method` that was not returned before.
    func waitForRequest(_ method: String, timeout: TimeInterval = 10) async throws -> [String: Any] {
        let deadline = Date().addingTimeInterval(timeout)
        while Date() < deadline {
            if let params = takeNext(method) { return params }
            try await Task.sleep(nanoseconds: 10_000_000)
        }
        throw MockRuntimeError.timeout("no \(method) request within \(timeout)s")
    }

    /// Sends a `session.event` notification.
    func sendEvent(_ sessionId: String, type: String, data: [String: Any]) {
        write([
            "jsonrpc": "2.0", "method": "session.event",
            "params": [
                "sessionId": sessionId,
                "event": [
                    "id": UUID().uuidString, "timestamp": "2026-11-25T00:00:00Z",
                    "parentId": NSNull(), "type": type, "data": data,
                ] as [String: Any],
            ] as [String: Any],
        ])
    }

    /// Sends a request to the client and waits for its answer.
    func request(_ method: String, params: [String: Any], timeout: TimeInterval = 10) async throws
        -> MockReply
    {
        let id: Int = {
            lock.lock()
            defer { lock.unlock() }
            nextId += 1
            return nextId
        }()
        write(["jsonrpc": "2.0", "id": id, "method": method, "params": params])
        let deadline = Date().addingTimeInterval(timeout)
        while Date() < deadline {
            if let reply = takeReply(id) { return reply }
            try await Task.sleep(nanoseconds: 10_000_000)
        }
        throw MockRuntimeError.timeout("no answer to \(method) within \(timeout)s")
    }

    private func takeNext(_ method: String) -> [String: Any]? {
        lock.lock()
        defer { lock.unlock() }
        let matching = received.filter { $0.method == method }
        let index = consumed[method, default: 0]
        guard index < matching.count else { return nil }
        consumed[method] = index + 1
        return matching[index].params
    }

    private func takeReply(_ id: Int) -> MockReply? {
        lock.lock()
        defer { lock.unlock() }
        return replies.removeValue(forKey: id)
    }

    private func consume(_ chunk: Data) {
        var messages: [[String: Any]] = []
        lock.lock()
        buffer.append(chunk)
        while let (message, length) = Self.parseFrame(buffer) {
            buffer = Data(buffer.dropFirst(length))
            messages.append(message)
        }
        lock.unlock()
        for message in messages { handle(message) }
    }

    private func handle(_ message: [String: Any]) {
        if let method = message["method"] as? String {
            let params = message["params"] as? [String: Any] ?? [:]
            lock.lock()
            received.append((method, params))
            lock.unlock()
            guard let id = message["id"] else { return }
            switch onRequest?(self, method, params) ?? Self.defaultResponse(method, params) {
            case .result(let result):
                write(["jsonrpc": "2.0", "id": id, "result": result])
            case .error(let code, let errorMessage):
                write(["jsonrpc": "2.0", "id": id, "error": ["code": code, "message": errorMessage] as [String: Any]])
            }
        } else if let id = jsonInt64(message["id"]) {
            let error = message["error"] as? [String: Any]
            let reply = MockReply(
                result: message["result"] as? [String: Any],
                errorCode: (jsonInt64(error?["code"])).map { Int($0) },
                errorMessage: error?["message"] as? String)
            lock.lock()
            replies[Int(id)] = reply
            lock.unlock()
        }
    }

    private static func defaultResponse(_ method: String, _ params: [String: Any]) -> MockResponse {
        switch method {
        case "session.create", "session.resume":
            return .result(["sessionId": params["sessionId"] ?? "session-1"])
        case "session.permissions.getCapabilities":
            return .result(["assistedApproval": false, "bypassPermissions": false])
        default:
            return .result(["success": true])
        }
    }

    private func write(_ message: [String: Any]) {
        guard let body = try? JSONSerialization.data(withJSONObject: message, options: []) else {
            return
        }
        var frame = Data("Content-Length: \(body.count)\r\n\r\n".utf8)
        frame.append(body)
        lock.lock()
        defer { lock.unlock() }
        toClient.fileHandleForWriting.write(frame)
    }

    private static func parseFrame(_ buffer: Data) -> ([String: Any], Int)? {
        guard let separator = buffer.range(of: Data("\r\n\r\n".utf8)) else { return nil }
        let header = String(decoding: buffer[buffer.startIndex..<separator.lowerBound], as: UTF8.self)
        guard let lengthLine = header.split(separator: "\r\n").first(where: {
            $0.lowercased().hasPrefix("content-length:")
        }),
            let length = Int(lengthLine.dropFirst("content-length:".count).trimmingCharacters(in: .whitespaces))
        else { return nil }
        let bodyStart = separator.upperBound
        guard buffer.distance(from: bodyStart, to: buffer.endIndex) >= length else { return nil }
        let bodyEnd = buffer.index(bodyStart, offsetBy: length)
        let message =
            (try? JSONSerialization.jsonObject(with: buffer[bodyStart..<bodyEnd], options: []))
            as? [String: Any] ?? [:]
        return (message, buffer.distance(from: buffer.startIndex, to: bodyEnd))
    }
}

enum MockRuntimeError: Error {
    case timeout(String)
}

// MARK: - Thread-safe test helpers

final class Flag: @unchecked Sendable {
    private let lock = NSLock()
    private var value = false

    var isSet: Bool {
        lock.lock()
        defer { lock.unlock() }
        return value
    }

    func set() {
        lock.lock()
        value = true
        lock.unlock()
    }

    func wait(timeout: TimeInterval = 10) async throws {
        let deadline = Date().addingTimeInterval(timeout)
        while !isSet {
            if Date() >= deadline { throw MockRuntimeError.timeout("flag not set within \(timeout)s") }
            try await Task.sleep(nanoseconds: 10_000_000)
        }
    }
}

final class Counter: @unchecked Sendable {
    private let lock = NSLock()
    private var count = 0

    var value: Int {
        lock.lock()
        defer { lock.unlock() }
        return count
    }

    func increment() {
        lock.lock()
        count += 1
        lock.unlock()
    }
}

final class ArgumentsBox: @unchecked Sendable {
    private let lock = NSLock()
    private var storedArguments: [String: Any]?
    private var storedRequestId: String?

    var arguments: [String: Any]? {
        lock.lock()
        defer { lock.unlock() }
        return storedArguments
    }

    var requestId: String? {
        lock.lock()
        defer { lock.unlock() }
        return storedRequestId
    }

    func set(_ arguments: [String: Any]?, requestId: String?) {
        lock.lock()
        storedArguments = arguments
        storedRequestId = requestId
        lock.unlock()
    }
}

final class InvocationBox: @unchecked Sendable {
    private let lock = NSLock()
    private var stored: ToolInvocation?

    var invocation: ToolInvocation? {
        get {
            lock.lock()
            defer { lock.unlock() }
            return stored
        }
        set {
            lock.lock()
            stored = newValue
            lock.unlock()
        }
    }
}

final class ProgressBox: @unchecked Sendable {
    private let lock = NSLock()
    private var stored: ToolExecutionProgressData?

    var data: ToolExecutionProgressData? {
        get {
            lock.lock()
            defer { lock.unlock() }
            return stored
        }
        set {
            lock.lock()
            stored = newValue
            lock.unlock()
        }
    }
}

final class RequestLog: @unchecked Sendable {
    private let lock = NSLock()
    private var storedRequests: [PermissionRequest] = []
    private var storedArgs: [String] = []

    var requests: [PermissionRequest] {
        lock.lock()
        defer { lock.unlock() }
        return storedRequests
    }

    var requestIds: [String] { requests.compactMap { $0.requestId } }

    var args: [String] {
        lock.lock()
        defer { lock.unlock() }
        return storedArgs
    }

    func append(_ request: PermissionRequest) {
        lock.lock()
        storedRequests.append(request)
        lock.unlock()
    }

    func append(_ args: String) {
        lock.lock()
        storedArgs.append(args)
        lock.unlock()
    }
}
