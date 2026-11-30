#!/usr/bin/env node
// Scripted stand-in for the Copilot CLI used by shell/tests/unit_test.sh.
//
// Speaks Content-Length framed JSON-RPC over stdio like `copilot --stdio`, answers the SDK's
// requests, and after session.send plays the scenario named by MOCK_SCENARIO (session events
// and server -> client requests). Every message received from the SDK is appended to the
// JSON Lines file MOCK_LOG.
"use strict";

const fs = require("fs");

const scenario = process.env.MOCK_SCENARIO || "none";
const logFile = process.env.MOCK_LOG;
const sessionId = "s1";

let buffer = Buffer.alloc(0);
const received = [];
const waiters = [];

function log(message) {
    if (logFile) fs.appendFileSync(logFile, JSON.stringify(message) + "\n");
}

function write(message) {
    const body = Buffer.from(JSON.stringify(message), "utf8");
    process.stdout.write(`Content-Length: ${body.length}\r\n\r\n`);
    process.stdout.write(body);
}

function respond(id, result) {
    write({ jsonrpc: "2.0", id, result });
}

function respondError(id, code, message) {
    write({ jsonrpc: "2.0", id, error: { code, message } });
}

let eventCounter = 0;
function emit(type, data, extra = {}) {
    eventCounter += 1;
    write({
        jsonrpc: "2.0",
        method: "session.event",
        params: {
            sessionId,
            event: { id: `e${eventCounter}`, timestamp: new Date().toISOString(), type, data, ...extra },
        },
    });
}

function request(id, method, params) {
    write({ jsonrpc: "2.0", id, method, params });
}

function sleep(ms) {
    return new Promise((resolve) => setTimeout(resolve, ms));
}

// Resolve with the first received message matching predicate (also checks past messages).
// The limit is generous: on slow machines (for example Git Bash on Windows) every jq call of
// the SDK starts a process.
function waitFor(predicate, timeoutMs = 120000) {
    const found = received.find(predicate);
    if (found) return Promise.resolve(found);
    return new Promise((resolve, reject) => {
        const waiter = { predicate, resolve };
        waiters.push(waiter);
        setTimeout(() => {
            const index = waiters.indexOf(waiter);
            if (index >= 0) {
                waiters.splice(index, 1);
                reject(new Error(`mock CLI timed out waiting (${scenario})`));
            }
        }, timeoutMs);
    });
}

const answered = (method, requestId) => (m) => m.method === method && m.params && m.params.requestId === requestId;
const responseTo = (id) => (m) => m.id === id && !m.method;

const scenarios = {
    async tools() {
        emit("permission.requested", {
            requestId: "p1",
            permissionRequest: { kind: "custom-tool", toolCallId: "tc1", toolName: "echo", args: { text: "hi" } },
            promptRequest: { kind: "custom-tool", toolName: "echo" },
        });
        await waitFor(answered("session.permissions.handlePendingPermissionRequest", "p1"));
        emit("external_tool.requested", {
            requestId: "r1", sessionId, toolCallId: "tc1", toolName: "echo", arguments: { text: "hi" },
        });
        // A duplicate of a running call, a tool owned elsewhere, and a declaration-only tool
        emit("external_tool.requested", {
            requestId: "r1", sessionId, toolCallId: "tc1", toolName: "echo", arguments: { text: "hi" },
        });
        emit("external_tool.requested", {
            requestId: "r2", sessionId, toolCallId: "tc2", toolName: "not_mine", arguments: {},
        });
        emit("external_tool.requested", {
            requestId: "r3", sessionId, toolCallId: "tc3", toolName: "echo", hasHandler: false, arguments: { text: "x" },
        });
        emit("external_tool.requested", { requestId: "r4", sessionId, toolCallId: "tc4", toolName: "boom", arguments: {} });
        // Completed elsewhere while the handler runs: it must not be answered
        emit("external_tool.requested", { requestId: "r5", sessionId, toolCallId: "tc5", toolName: "slow", arguments: {} });
        await sleep(300);
        emit("external_tool.completed", { requestId: "r5" });
        await waitFor(answered("session.tools.handlePendingToolCall", "r1"));
        await waitFor(answered("session.tools.handlePendingToolCall", "r4"));
        await sleep(2500);
        emit("tool.execution_progress", { toolCallId: "tc1", progressMessage: "working" }, { occurredAt: "2026-11-25T10:00:00Z" });
        emit("assistant.message", { content: "All tools done" });
        emit("session.idle", {});
    },

    async permissions() {
        const ids = ["p1", "p2", "p3", "p4", "p5", "p6"];
        for (const requestId of ids) {
            emit("permission.requested", {
                requestId,
                permissionRequest: { kind: "custom-tool", toolCallId: `tc-${requestId}`, toolName: "echo" },
                promptRequest: { kind: "custom-tool" },
                agentMode: "interactive",
                permissionMode: "manual",
            });
        }
        emit("permission.requested", { requestId: "p7", resolvedByHook: true, permissionRequest: { kind: "read" } });
        for (const requestId of ["p1", "p2", "p3", "p4", "p5"]) {
            await waitFor(answered("session.permissions.handlePendingPermissionRequest", requestId));
        }
        await sleep(500);
        emit("assistant.message", { content: "permissions done" });
        emit("session.idle", {});
    },

    async events() {
        emit("elicitation.requested", {
            requestId: "el1", message: "Name?", mode: "form", requestedSchema: { type: "object" }, _meta: { m: 1 },
        });
        emit("elicitation.requested", { requestId: "el2", message: "fail" });
        emit("command.execute", { requestId: "c1", command: "/deploy prod", commandName: "deploy", args: "prod" });
        emit("command.execute", { requestId: "c2", command: "/fail", commandName: "fail", args: "" });
        emit("command.execute", { requestId: "c3", command: "/legacy", commandName: "legacy", args: "" });
        emit("mcp.oauth_required", { requestId: "o1", serverName: "srv", serverUrl: "https://mcp.example" });
        for (const id of ["el1", "el2"]) await waitFor(answered("session.ui.handlePendingElicitation", id));
        for (const id of ["c1", "c2", "c3"]) await waitFor(answered("session.commands.handlePendingCommand", id));
        await waitFor(answered("session.mcp.oauth.handlePendingRequest", "o1"));
        emit("assistant.message", { content: "events done" });
        emit("session.idle", {});
    },

    async requests() {
        const params = (sid, revision) => ({
            sessionId: sid, requestId: `hp-${sid}`, permissionRequest: { kind: "read", path: "/x" },
            promptRequest: { kind: "read" }, policyRevision: revision,
        });
        request("hp1", "hostPolicy.preCheck", params(sessionId, 3));
        request("hp2", "hostPolicy.preCheck", params("other", 3));
        request("ep1", "exitPlanMode.request", {
            sessionId, summary: "Plan", actions: ["autopilot", "interactive"], recommendedAction: "autopilot",
        });
        request("un1", "bogus.method", { sessionId });
        for (const id of ["hp1", "hp2", "ep1", "un1"]) await waitFor(responseTo(id));
        emit("assistant.message", { content: "requests done" });
        emit("session.idle", {});
    },
};

function handleRequest(message) {
    const { id, method, params } = message;
    switch (method) {
        case "ping":
            return respond(id, { message: "pong", protocolVersion: 4 });
        case "session.create":
            return respond(id, { sessionId });
        case "session.resume":
            return respond(id, { sessionId: params.sessionId });
        case "session.permissions.getCapabilities":
            return respond(id, {
                assistedApproval: true,
                bypassPermissions: true,
                ...(process.env.MOCK_HOST_POLICY === "1" ? { hostPolicyPreCheck: true } : {}),
            });
        case "session.tools.reportProgress":
            return respondError(id, -32601, "Unhandled method session.tools.reportProgress");
        case "session.tools.handlePendingToolCall":
            if (params.requestId === "r1") {
                // The runtime confirms the call before the answer's response, and another
                // connection answered first.
                emit("external_tool.completed", { requestId: "r1" });
                return respond(id, { success: false });
            }
            return respond(id, { success: true });
        case "commands.list":
            return respond(id, {
                commands: [{ name: "help", description: "Show help", kind: "builtin", allowDuringAgentExecution: true }],
            });
        case "contextBoard.getConsolidationPrompt":
            return respond(id, { prompt: "Consolidate the board" });
        case "session.send":
            respond(id, { messageId: "m1" });
            if (scenarios[scenario]) {
                scenarios[scenario]().catch((error) => {
                    process.stderr.write(`${error.message}\n`);
                    emit("session.error", { message: error.message });
                });
            }
            return undefined;
        default:
            return respond(id, {});
    }
}

process.stdin.on("data", (chunk) => {
    buffer = Buffer.concat([buffer, chunk]);
    for (;;) {
        const headerEnd = buffer.indexOf("\r\n\r\n");
        if (headerEnd < 0) return;
        const match = /Content-Length: *(\d+)/i.exec(buffer.subarray(0, headerEnd).toString("ascii"));
        const length = match ? Number(match[1]) : 0;
        if (buffer.length < headerEnd + 4 + length) return;
        const body = buffer.subarray(headerEnd + 4, headerEnd + 4 + length).toString("utf8");
        buffer = buffer.subarray(headerEnd + 4 + length);
        const message = JSON.parse(body);
        received.push(message);
        log(message);
        for (const waiter of [...waiters]) {
            if (waiter.predicate(message)) {
                waiters.splice(waiters.indexOf(waiter), 1);
                waiter.resolve(message);
            }
        }
        if (message.method && message.id !== undefined) handleRequest(message);
    }
});
process.stdin.on("end", () => process.exit(0));
