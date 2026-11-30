/**
 * SDK protocol 4 dispatch and v3.2 features of the Solidity client, driven
 * through its public API against a fake CLI (no Copilot CLI needed). Sessions
 * run on the base `CopilotClient`, which answers the runtime's broadcast
 * request events; these tests pin the wire behavior Solidity users get.
 */

import { afterEach, beforeEach, describe, expect, it } from "vitest";
import { defineTool, type ToolInvocation } from "copilot-sdk-supercharged";
import { CopilotSolidityClient, type SessionEventEnvelope } from "../src/index.js";
import { FakeCli, FakeRpcError } from "./fakeCli.js";

const SCHEMA = {
    type: "object",
    properties: { input: { type: "string", description: "String to encrypt" } },
    required: ["input"],
};

// eslint-disable-next-line @typescript-eslint/no-explicit-any
type Any = any;

let cli: FakeCli;
let client: CopilotSolidityClient;

beforeEach(async () => {
    cli = await FakeCli.start();
    client = new CopilotSolidityClient({ cliUrl: cli.cliUrl });
    await client.start();
});

afterEach(async () => {
    await client.client.forceStop();
    await cli.close();
});

function encryptTool(handler: (args: { input: string }, invocation: ToolInvocation) => unknown) {
    return defineTool<{ input: string }>("encrypt_string", {
        description: "Encrypts a string",
        parameters: SCHEMA,
        handler,
    });
}

function requestTool(sessionId: string, requestId: string, toolName = "encrypt_string"): void {
    cli.sendEvent(sessionId, "external_tool.requested", {
        requestId,
        sessionId,
        toolCallId: `call-${requestId}`,
        toolName,
        arguments: { input: "Hello" },
    });
}

function requestPermission(sessionId: string, requestId: string, kind: string, extra: Any = {}): void {
    cli.sendEvent(sessionId, "permission.requested", {
        requestId,
        permissionRequest: { kind, toolCallId: "call-1" },
        ...extra,
    });
}

/** A request/response round trip: everything the client sent before it has arrived. */
async function roundTrip(): Promise<void> {
    await client.ping("sync");
}

describe("custom tools (external_tool.requested)", () => {
    it("declares tools with hasHandler and permissions.request on session.create", async () => {
        await client.createSession({ tools: [encryptTool(() => "x")] });
        const create = await cli.waitFor("session.create");
        const definitions = create.tools.definitions as Any[];
        expect(definitions.find((t) => t.name === "encrypt_string")).toMatchObject({
            name: "encrypt_string",
            description: "Encrypts a string",
            parameters: SCHEMA,
            hasHandler: true,
        });
        expect(definitions.find((t) => t.name === "solidity_audit")?.hasHandler).toBe(true);
        expect(create.permissions.request).toBe(true);
        expect(create).not.toHaveProperty("extensionSources");
        expect(create).not.toHaveProperty("extensionPaths");
    });

    it("runs the handler and answers session.tools.handlePendingToolCall", async () => {
        let seen: ToolInvocation | undefined;
        const session = await client.createSession({
            tools: [
                encryptTool((args, invocation) => {
                    seen = invocation;
                    return args.input.toUpperCase();
                }),
            ],
        });
        requestTool(session.sessionId, "r1");
        expect(await cli.waitFor("session.tools.handlePendingToolCall")).toEqual({
            sessionId: session.sessionId,
            requestId: "r1",
            result: "HELLO",
        });
        expect(seen).toMatchObject({ toolCallId: "call-r1", requestId: "r1", toolName: "encrypt_string" });
    });

    it("answers a throwing handler with error and ignores tools it does not own", async () => {
        const session = await client.createSession({
            tools: [
                encryptTool(() => {
                    throw new Error("boom");
                }),
            ],
        });
        requestTool(session.sessionId, "other", "not_mine");
        requestTool(session.sessionId, "r1");
        const answer = await cli.waitFor("session.tools.handlePendingToolCall");
        expect(answer).toEqual({ sessionId: session.sessionId, requestId: "r1", error: "boom" });
        await roundTrip();
        expect(cli.requests("session.tools.handlePendingToolCall")).toHaveLength(1);
    });

    it("keeps the answer when external_tool.completed arrives before its response", async () => {
        const session = await client.createSession({ tools: [encryptTool(() => "HELLO")] });
        cli.responders.set("session.tools.handlePendingToolCall", (p) => {
            cli.sendEvent(session.sessionId, "external_tool.completed", { requestId: p.requestId });
            return { success: false };
        });
        requestTool(session.sessionId, "r1");
        await cli.waitFor("session.tools.handlePendingToolCall");
        await roundTrip();
        expect(cli.requests("session.tools.handlePendingToolCall")).toEqual([
            { sessionId: session.sessionId, requestId: "r1", result: "HELLO" },
        ]);
    });
});

describe("permissions (permission.requested)", () => {
    it("sends legacy result kinds as protocol 4 decisions", async () => {
        const session = await client.createSession({
            onPermissionRequest: (request) => {
                if (request.kind === "read") return { kind: "approved" };
                if (request.kind === "write")
                    return { kind: "denied-interactively-by-user", feedback: "no writes" };
                if (request.kind === "shell") return { kind: "denied-by-rules", rules: [] };
                return { kind: "approve-for-session" };
            },
        });
        for (const [id, kind] of [
            ["p1", "read"],
            ["p2", "write"],
            ["p3", "shell"],
            ["p4", "custom-tool"],
        ]) {
            requestPermission(session.sessionId, id!, kind!);
        }
        await cli.waitFor("session.permissions.handlePendingPermissionRequest", 4);
        const answers = Object.fromEntries(
            cli
                .requests("session.permissions.handlePendingPermissionRequest")
                .map((a) => [a.requestId, a.result]),
        );
        expect(answers).toEqual({
            p1: { kind: "approve-once" },
            p2: { kind: "reject", feedback: "no writes" },
            p3: { kind: "reject" },
            p4: { kind: "approve-for-session" },
        });
    });

    it("answers user-not-available when the handler throws and skips resolvedByHook", async () => {
        const session = await client.createSession({
            onPermissionRequest: () => {
                throw new Error("handler failed");
            },
        });
        requestPermission(session.sessionId, "hooked", "custom-tool", { resolvedByHook: true });
        requestPermission(session.sessionId, "p1", "custom-tool");
        expect(await cli.waitFor("session.permissions.handlePendingPermissionRequest")).toEqual({
            sessionId: session.sessionId,
            requestId: "p1",
            result: { kind: "user-not-available" },
        });
        await roundTrip();
        expect(cli.requests("session.permissions.handlePendingPermissionRequest")).toHaveLength(1);
    });
});

describe("elicitation, commands and MCP OAuth", () => {
    it("answers elicitation.requested and command.execute", async () => {
        const ran: string[] = [];
        const session = await client.createSession({
            onElicitationRequest: async (context) => ({ action: "accept", content: { name: context.message } }),
            commands: [{ name: "deploy", description: "Deploy", handler: async (c) => void ran.push(c.args) }],
        });
        cli.sendEvent(session.sessionId, "elicitation.requested", {
            requestId: "e1",
            message: "Ada",
            requestedSchema: { type: "object", properties: {} },
        });
        expect(await cli.waitFor("session.ui.handlePendingElicitation")).toEqual({
            sessionId: session.sessionId,
            requestId: "e1",
            result: { action: "accept", content: { name: "Ada" } },
        });

        cli.sendEvent(session.sessionId, "command.execute", {
            requestId: "c1",
            command: "/deploy prod",
            commandName: "deploy",
            args: "prod",
        });
        expect(await cli.waitFor("session.commands.handlePendingCommand")).toEqual({
            sessionId: session.sessionId,
            requestId: "c1",
        });
        cli.sendEvent(session.sessionId, "command.execute", {
            requestId: "c2",
            command: "/missing",
            commandName: "missing",
            args: "",
        });
        expect((await cli.waitFor("session.commands.handlePendingCommand", 2)).error).toBe(
            "Unknown command: missing",
        );
        expect(ran).toEqual(["prod"]);
    });

    it("sends a string MCP OAuth token as a token result", async () => {
        const session = await client.createSession({
            onMcpAuthRequest: async (request) => (request.serverName === "github" ? "tok-123" : undefined),
        });
        expect(await cli.waitFor("session.eventLog.registerInterest")).toEqual({
            sessionId: session.sessionId,
            eventType: "mcp.oauth_required",
        });
        cli.sendEvent(session.sessionId, "mcp.oauth_required", {
            requestId: "m1",
            serverName: "github",
            serverUrl: "https://api.githubcopilot.com/mcp/",
            reason: "initial",
        });
        expect(await cli.waitFor("session.mcp.oauth.handlePendingRequest")).toEqual({
            sessionId: session.sessionId,
            requestId: "m1",
            result: { kind: "token", accessToken: "tok-123" },
        });
    });
});

describe("v3.2 options", () => {
    it("sends extensionSources and extensionPaths at the root on create and resume", async () => {
        await client.createSession({
            extensionSources: { plugins: false },
            extensionPaths: ["ext/extension.mjs"],
        });
        const create = await cli.waitFor("session.create");
        expect(create.extensionSources).toEqual({ plugins: false });
        expect(create.extensionPaths).toEqual(["ext/extension.mjs"]);

        await client.resumeSession("resumed-id", { extensionPaths: [] });
        const resume = await cli.waitFor("session.resume");
        expect(resume.extensionPaths).toEqual([]);
        expect(resume).not.toHaveProperty("extensionSources");
    });

    it("sends MCP deferTools only when set", async () => {
        await client.createSession({
            mcpServers: {
                local: { type: "stdio", command: "server", args: [], tools: ["*"], deferTools: "never" },
                remote: { type: "http", url: "https://example.com/mcp", tools: ["*"], deferTools: "auto" },
                plain: { type: "stdio", command: "x", args: [], tools: ["*"] },
            } as Any,
        });
        const servers = (await cli.waitFor("session.create")).mcp.servers;
        expect(servers.local.deferTools).toBe("never");
        expect(servers.remote.deferTools).toBe("auto");
        expect(servers.plain).not.toHaveProperty("deferTools");
    });

    it("declares the host policy pre-check only when supported and routes hostPolicy.preCheck", async () => {
        cli.responders.set("session.permissions.getCapabilities", () => ({
            assistedApproval: true,
            bypassPermissions: false,
            hostPolicyPreCheck: true,
        }));
        cli.responders.set("session.permissions.configure", () => ({ success: true }));
        const session = await client.createSession({
            hostPolicyPreCheck: {
                policyRevision: 7,
                onRequest: async (request) => ({ decision: "approve", policyRevision: request.policyRevision }),
            },
        });
        expect(await cli.waitFor("session.create")).not.toHaveProperty("hostPolicyPreCheck");
        expect(cli.requests("session.permissions.configure")).toEqual([
            { sessionId: session.sessionId, hostPolicyPreCheck: { enabled: true, policyRevision: 7 } },
        ]);
        const response = await cli.call("hostPolicy.preCheck", {
            sessionId: session.sessionId,
            requestId: "h1",
            permissionRequest: { kind: "read" },
            promptRequest: { kind: "read" },
            policyRevision: 7,
        });
        expect(response.result).toEqual({ decision: "approve", policyRevision: 7 });

        const unknown = await cli.call("hostPolicy.preCheck", {
            sessionId: "unknown-session",
            requestId: "h2",
            permissionRequest: {},
            promptRequest: {},
            policyRevision: 7,
        });
        expect(unknown.error).toMatchObject({
            code: -32600,
            message: "Host policy pre-check owner is unavailable",
        });
    });

    it("skips session.permissions.configure without the capability", async () => {
        cli.responders.set("session.permissions.getCapabilities", () => ({
            assistedApproval: true,
            bypassPermissions: true,
        }));
        const session = await client.createSession({
            hostPolicyPreCheck: {
                policyRevision: 1,
                onRequest: async () => ({ decision: "defer", policyRevision: 1 }),
            },
        });
        expect(await client.getPermissionCapabilities(session)).toEqual({
            assistedApproval: true,
            bypassPermissions: true,
        });
        expect(cli.requests("session.permissions.configure")).toEqual([]);
    });

    it("reports tool progress best-effort and not after the handler returns", async () => {
        let retained: ToolInvocation | undefined;
        cli.responders.set("session.tools.reportProgress", () => {
            throw new FakeRpcError(-32601, "Unhandled method session.tools.reportProgress");
        });
        const session = await client.createSession({
            tools: [
                encryptTool(async (_args, invocation) => {
                    retained = invocation;
                    await invocation.reportProgress?.("encrypting");
                    return "HELLO";
                }),
            ],
        });
        requestTool(session.sessionId, "r1");
        expect((await cli.waitFor("session.tools.handlePendingToolCall")).result).toBe("HELLO");
        expect(cli.requests("session.tools.reportProgress")).toEqual([
            { sessionId: session.sessionId, requestId: "r1", message: "encrypting" },
        ]);
        await retained!.reportProgress?.("too late");
        await roundTrip();
        expect(cli.requests("session.tools.reportProgress")).toHaveLength(1);
    });

    it("surfaces tool.execution_progress and occurredAt to subscribers", async () => {
        const session = await client.createSession();
        const progress: unknown[] = [];
        const events: SessionEventEnvelope[] = [];
        client.onToolProgress(session, (p) => progress.push(p));
        session.on((event) => events.push(event as unknown as SessionEventEnvelope));
        cli.sendEvent(
            session.sessionId,
            "tool.execution_progress",
            { toolCallId: "call-1", progressMessage: "encrypting" },
            { occurredAt: "2026-11-25T01:02:03.000Z" },
        );
        await roundTrip();
        expect(progress).toEqual([{ toolCallId: "call-1", progressMessage: "encrypting" }]);
        expect(events.at(-1)?.occurredAt).toBe("2026-11-25T01:02:03.000Z");
    });

    it("lists the command catalog and reads the context board prompt", async () => {
        cli.responders.set("commands.list", () => ({
            commands: [{ name: "help", description: "Help", kind: "builtin", allowDuringAgentExecution: true }],
        }));
        cli.responders.set("contextBoard.getConsolidationPrompt", () => ({ prompt: "Consolidate." }));
        const catalog = await client.listCommands({ includeUnavailable: true });
        await client.listCommands();
        expect(cli.requests("commands.list")).toEqual([{ includeUnavailable: true }, {}]);
        expect(catalog.commands[0]?.name).toBe("help");
        expect(await client.getContextBoardConsolidationPrompt()).toBe("Consolidate.");
    });
});
