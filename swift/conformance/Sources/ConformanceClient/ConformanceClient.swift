// ----------------------------------------------------------------------------------------------------
//  Copyright (c) Microsoft Corporation. All rights reserved.
// ----------------------------------------------------------------------------------------------------

import CopilotSDK
import Foundation

/// Protocol conformance client for the Swift SDK. Implements every scenario of
/// test/conformance/README.md with the SDK's public API and prints one
/// `CONFORMANCE_RESULT <json>` line. Run it through the runner:
///
///     node ../test/conformance/run.mjs --scenario all -- bash conformance/client.sh
@main
struct ConformanceClient {
    static let model = "claude-sonnet-4.5"
    static let toolPrompt = "Use encrypt_string to encrypt this string: Hello"
    static let askUserPrompt =
        "Ask me to choose between 'Option A' and 'Option B' using the ask_user tool. Wait for my response before continuing."
    static let scenarios = ["tools", "permission-reject", "tool-progress", "ask-user"]

    static func main() async {
        let environment = ProcessInfo.processInfo.environment
        let scenario = environment["CONFORMANCE_SCENARIO"] ?? ""
        let recorder = Recorder(scenario: scenario)
        if scenarios.contains(scenario) {
            do {
                try await run(scenario: scenario, environment: environment, recorder: recorder)
            } catch {
                recorder.fail(describe(error))
            }
        } else {
            recorder.fail(
                "unknown scenario \"\(scenario)\"; expected one of \(scenarios.joined(separator: ", "))")
        }
        FileHandle.standardOutput.write(Data(("CONFORMANCE_RESULT " + recorder.json() + "\n").utf8))
        exit(0)
    }

    static func run(scenario: String, environment: [String: String], recorder: Recorder) async throws {
        guard let cliPath = environment["COPILOT_CLI_PATH"], !cliPath.isEmpty else {
            throw ConformanceError("COPILOT_CLI_PATH is not set")
        }
        guard let workDir = environment["CONFORMANCE_WORK_DIR"], !workDir.isEmpty else {
            throw ConformanceError("CONFORMANCE_WORK_DIR is not set")
        }
        // Report our own timeout before the runner's per-scenario limit kills the process.
        let limit = Double(environment["CONFORMANCE_TIMEOUT_SECONDS"] ?? "") ?? 180
        let waitSeconds = max(10, limit - 20)

        // Spawn the CLI over stdio with the inherited environment (the runner's proxy settings,
        // fake tokens and isolated COPILOT_HOME): no token, no environment override.
        let client = CopilotClient(options: CopilotClientOptions(cliPath: cliPath, cwd: workDir))
        do {
            try await client.start()

            var config = SessionConfig(
                model: model,
                onPermissionRequest: { request, _ in
                    recorder.permissionRequested(kind: request.kind)
                    return scenario == "permission-reject" ? .reject : .approveOnce
                },
                workingDirectory: workDir
            )
            if scenario == "ask-user" {
                config.onUserInputRequest = { request, _ in
                    recorder.userInputRequested(question: request.question)
                    return UserInputResponse(answer: "Option A", wasFreeform: false)
                }
            } else {
                config.tools = [encryptTool(scenario: scenario, recorder: recorder)]
            }

            let session = try await client.createSession(config)
            await session.on { event in recorder.record(event) }
            recorder.markSent()
            try await session.send(
                MessageOptions(prompt: scenario == "ask-user" ? askUserPrompt : toolPrompt))
            if !(await recorder.waitForIdle(timeout: waitSeconds)) {
                recorder.fail("timed out after \(Int(waitSeconds))s waiting for session.idle")
            }
            try? await session.destroy()
        } catch {
            await stop(client)
            throw error
        }
        await stop(client)
    }

    /// The `encrypt_string` tool of the tool scenarios: records the call and returns `HELLO`.
    static func encryptTool(scenario: String, recorder: Recorder) -> Tool {
        defineTool(
            name: "encrypt_string",
            description: "Encrypts a string",
            parameters: [
                "type": "object",
                "properties": ["input": ["type": "string", "description": "String to encrypt"]],
                "required": ["input"],
            ]
        ) { arguments, invocation in
            var parsed = arguments as? [String: Any] ?? [:]
            if let text = arguments as? String, let data = text.data(using: .utf8),
                let object = try? JSONSerialization.jsonObject(with: data) as? [String: Any]
            {
                parsed = object
            }
            recorder.toolCalled(name: invocation.toolName, arguments: parsed)
            if scenario == "tool-progress" {
                // Best effort: never throws, also on runtimes without session.tools.reportProgress.
                await invocation.reportProgress("encrypting")
            }
            return "HELLO"
        }
    }

    /// Stops the client (and the CLI it spawned); falls back to a forced stop after 30 seconds.
    static func stop(_ client: CopilotClient) async {
        let stopped = Flag()
        Task {
            _ = await client.stop()
            stopped.set()
        }
        let deadline = Date().addingTimeInterval(30)
        while !stopped.isSet && Date() < deadline {
            try? await Task.sleep(nanoseconds: 50_000_000)
        }
        if !stopped.isSet {
            await client.forceStop()
        }
    }

    static func describe(_ error: Error) -> String {
        if let rpcError = error as? JsonRpcError {
            return "JSON-RPC error \(rpcError.code): \(rpcError.message)"
        }
        if let conformanceError = error as? ConformanceError {
            return conformanceError.message
        }
        return error.localizedDescription
    }
}

struct ConformanceError: Error {
    let message: String

    init(_ message: String) {
        self.message = message
    }
}

/// Thread-safe record of what the scenario observed, serialized as the result JSON.
final class Recorder: @unchecked Sendable {
    private let lock = NSLock()
    private let scenario: String
    private var toolCalls: [[String: Any]] = []
    private var permissionRequests: [[String: Any]] = []
    private var progressMessages: [String] = []
    private var userInputRequests: [[String: Any]] = []
    private var finalMessage = ""
    private var error: String?
    private var sent = false
    private var idle = false

    init(scenario: String) {
        self.scenario = scenario
    }

    func toolCalled(name: String, arguments: [String: Any]) {
        locked { toolCalls.append(["name": name, "arguments": arguments]) }
    }

    func permissionRequested(kind: String) {
        locked { permissionRequests.append(["kind": kind]) }
    }

    func userInputRequested(question: String) {
        locked { userInputRequests.append(["question": question]) }
    }

    /// Keeps the first error.
    func fail(_ message: String) {
        locked {
            if error == nil { error = message }
        }
    }

    func markSent() {
        locked { sent = true }
    }

    func record(_ event: SessionEvent) {
        // Sub-agent events never end the main turn.
        if let agentId = event.agentId, !agentId.isEmpty { return }
        locked {
            switch event.type {
            case "assistant.message":
                finalMessage = event.data["content"] as? String ?? ""
            case "tool.execution_progress":
                if let message = event.data["progressMessage"] as? String {
                    progressMessages.append(message)
                }
            case "session.error":
                if error == nil {
                    error = "session.error: \(event.data["message"] as? String ?? "")"
                }
            case "session.idle":
                if sent { idle = true }
            default:
                break
            }
        }
    }

    /// Waits until the turn's `session.idle`; false on timeout.
    func waitForIdle(timeout: TimeInterval) async -> Bool {
        let deadline = Date().addingTimeInterval(timeout)
        while Date() < deadline {
            if locked({ idle }) { return true }
            try? await Task.sleep(nanoseconds: 50_000_000)
        }
        return locked { idle }
    }

    func json() -> String {
        let result: [String: Any] = locked {
            [
                "scenario": scenario,
                "toolCalls": toolCalls,
                "permissionRequests": permissionRequests,
                "progressMessages": progressMessages,
                "userInputRequests": userInputRequests,
                "finalMessage": finalMessage,
                "error": error.map { $0 as Any } ?? NSNull(),
            ]
        }
        guard JSONSerialization.isValidJSONObject(result),
            let data = try? JSONSerialization.data(withJSONObject: result, options: []),
            let text = String(data: data, encoding: .utf8)
        else {
            return "{\"scenario\":\"\(scenario)\",\"toolCalls\":[],\"permissionRequests\":[],"
                + "\"progressMessages\":[],\"userInputRequests\":[],\"finalMessage\":\"\","
                + "\"error\":\"could not encode the result\"}"
        }
        return text
    }

    private func locked<T>(_ body: () -> T) -> T {
        lock.lock()
        defer { lock.unlock() }
        return body()
    }
}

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
}
