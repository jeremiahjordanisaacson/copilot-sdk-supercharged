/**
 * Conformance client for the Solidity SDK: runs one scenario of
 * test/conformance/README.md against the real Copilot CLI and prints a single
 * `CONFORMANCE_RESULT <json>` line. It uses only the public APIs of
 * `copilot-sdk-supercharged-solidity` (and `defineTool` from the base SDK, as
 * the README does), so it doubles as a usage example for custom tools,
 * permission handlers, tool progress and user input.
 *
 * Inputs (environment): CONFORMANCE_SCENARIO, CONFORMANCE_WORK_DIR,
 * COPILOT_CLI_PATH (spawned over stdio by the SDK) and, optionally,
 * CONFORMANCE_TIMEOUT_SECONDS.
 */

import { defineTool } from "copilot-sdk-supercharged";
import { CopilotSolidityClient } from "copilot-sdk-supercharged-solidity";

// The SDK avoids a dependency on Node type definitions; declare what this file uses.
declare const process: {
    env: Record<string, string | undefined>;
    stdout: { write(chunk: string, callback?: () => void): boolean };
    stderr: { write(chunk: string): boolean };
    exit(code?: number): never;
};
declare function setTimeout(callback: () => void, ms: number): unknown;
declare function clearTimeout(handle: unknown): void;

const MODEL = "claude-sonnet-4.5";
const TOOL_NAME = "encrypt_string";
const TOOL_DESCRIPTION = "Encrypts a string";
const TOOL_PARAMETERS = {
    type: "object",
    properties: { input: { type: "string", description: "String to encrypt" } },
    required: ["input"],
};
const TOOL_RESULT = "HELLO";
const TOOL_PROMPT = "Use encrypt_string to encrypt this string: Hello";
const PROGRESS_MESSAGE = "encrypting";
const ASK_USER_PROMPT =
    "Ask me to choose between 'Option A' and 'Option B' using the ask_user tool. " +
    "Wait for my response before continuing.";
const ASK_USER_ANSWER = "Option A";
const SCENARIOS = ["tools", "permission-reject", "tool-progress", "ask-user"];

interface ConformanceResult {
    scenario: string;
    toolCalls: Array<{ name: string; arguments: unknown }>;
    permissionRequests: Array<{ kind: string }>;
    progressMessages: string[];
    userInputRequests: Array<{ question: string }>;
    finalMessage: string;
    error: string | null;
}

async function run(scenario: string, result: ConformanceResult): Promise<void> {
    const workDir = process.env.CONFORMANCE_WORK_DIR!;
    // Report our own timeout before the runner's per-scenario limit kills us.
    const limitSeconds = Number(process.env.CONFORMANCE_TIMEOUT_SECONDS) || 180;
    const waitMs = Math.max(10, limitSeconds - 20) * 1000;

    const encryptString = defineTool<{ input: string }>(TOOL_NAME, {
        description: TOOL_DESCRIPTION,
        parameters: TOOL_PARAMETERS,
        handler: async (args, invocation) => {
            const parsed: unknown = typeof args === "string" ? JSON.parse(args) : args;
            result.toolCalls.push({ name: invocation.toolName, arguments: parsed });
            if (scenario === "tool-progress") {
                // Best-effort: never fails the call, even on runtimes without it.
                await invocation.reportProgress?.(PROGRESS_MESSAGE);
            }
            return TOOL_RESULT;
        },
    });

    // The client spawns COPILOT_CLI_PATH over stdio with the inherited environment
    // (the runner's proxy settings, fake tokens and isolated homes).
    const client = new CopilotSolidityClient({ cwd: workDir });
    await client.start();
    try {
        const session = await client.createSession({
            model: MODEL,
            workingDirectory: workDir,
            tools: scenario === "ask-user" ? [] : [encryptString],
            onPermissionRequest: (request) => {
                result.permissionRequests.push({ kind: request.kind });
                return scenario === "permission-reject" ? { kind: "reject" } : { kind: "approve-once" };
            },
            ...(scenario === "ask-user"
                ? {
                      onUserInputRequest: (request: { question: string }) => {
                          result.userInputRequests.push({ question: request.question });
                          return { answer: ASK_USER_ANSWER, wasFreeform: false };
                      },
                  }
                : {}),
        });

        let lastMessage = "";
        let sent = false;
        let finish: () => void = () => undefined;
        const done = new Promise<void>((resolve) => (finish = resolve));
        const stopProgress = client.onToolProgress(session, ({ progressMessage }) =>
            result.progressMessages.push(progressMessage),
        );
        const stopEvents = session.on((event) => {
            // Sub-agent events never end the main turn.
            if (event.agentId) return;
            if (event.type === "assistant.message") {
                lastMessage = event.data.content ?? "";
            } else if (event.type === "session.error") {
                result.error ??= `session.error: ${event.data.message}`;
            } else if (event.type === "session.idle" && sent) {
                finish();
            }
        });

        sent = true;
        await session.send({ prompt: scenario === "ask-user" ? ASK_USER_PROMPT : TOOL_PROMPT });
        let timer: unknown;
        const timedOut = await Promise.race([
            done.then(() => false),
            new Promise<boolean>((resolve) => (timer = setTimeout(() => resolve(true), waitMs))),
        ]);
        clearTimeout(timer);
        if (timedOut) {
            result.error ??= `timed out after ${Math.round(waitMs / 1000)}s waiting for session.idle`;
        }
        result.finalMessage = lastMessage;
        stopProgress();
        stopEvents();
        await session.disconnect();
    } finally {
        let timer: unknown;
        const stopped = await Promise.race([
            client.stop().then(
                () => true,
                () => false,
            ),
            new Promise<boolean>((resolve) => (timer = setTimeout(() => resolve(false), 30_000))),
        ]);
        clearTimeout(timer);
        if (!stopped) {
            await client.client.forceStop();
        }
    }
}

async function main(): Promise<void> {
    const scenario = process.env.CONFORMANCE_SCENARIO ?? "";
    const result: ConformanceResult = {
        scenario,
        toolCalls: [],
        permissionRequests: [],
        progressMessages: [],
        userInputRequests: [],
        finalMessage: "",
        error: null,
    };
    if (!SCENARIOS.includes(scenario)) {
        result.error = `unknown scenario '${scenario}'; expected one of ${SCENARIOS.join(", ")}`;
    } else {
        try {
            await run(scenario, result);
        } catch (error) {
            process.stderr.write(`${(error as Error)?.stack ?? String(error)}\n`);
            result.error ??= `${(error as Error)?.name ?? "Error"}: ${(error as Error)?.message ?? String(error)}`;
        }
    }
    process.stdout.write(`CONFORMANCE_RESULT ${JSON.stringify(result)}\n`, () => process.exit(0));
}

void main();
