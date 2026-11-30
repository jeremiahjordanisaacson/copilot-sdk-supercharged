// Conformance scenarios: what each client must do (documented in ../README.md) and how the
// runner judges its CONFORMANCE_RESULT line. Keep the constants here and the README in sync.

export const MODEL = "claude-sonnet-4.5";

export const TOOL = {
    name: "encrypt_string",
    description: "Encrypts a string",
    parameters: {
        type: "object",
        properties: { input: { type: "string", description: "String to encrypt" } },
        required: ["input"],
    },
};
export const TOOL_PROMPT = "Use encrypt_string to encrypt this string: Hello";
export const TOOL_ARGUMENTS = { input: "Hello" };
export const TOOL_RESULT = "HELLO";
export const TOOL_FINAL = "The encrypted string is: **HELLO**";

export const PROGRESS_MESSAGE = "encrypting";

// After a rejection the runtime ends the turn without another model call, so the turn's last
// assistant.message is the tool-call message itself, whose content is empty.
export const REJECT_FINAL = "";

export const ASK_USER_PROMPT =
    "Ask me to choose between 'Option A' and 'Option B' using the ask_user tool. Wait for my response before continuing.";
export const ASK_USER_QUESTION = "Please choose between the following options:";
export const ASK_USER_ANSWER = "Option A";
export const ASK_USER_FINAL = "You selected **Option A**";

const RESULT_FIELDS = {
    scenario: "string",
    toolCalls: "array",
    permissionRequests: "array",
    progressMessages: "array",
    userInputRequests: "array",
    finalMessage: "string",
    error: "string|null",
};

function typeOf(value) {
    if (value === null) return "null";
    return Array.isArray(value) ? "array" : typeof value;
}

function isPlainObject(value) {
    return typeOf(value) === "object";
}

/** JSON with sorted keys, for order-insensitive deep comparison. */
function canonical(value) {
    if (Array.isArray(value)) return `[${value.map(canonical).join(",")}]`;
    if (isPlainObject(value)) {
        return `{${Object.keys(value)
            .sort()
            .map((k) => `${JSON.stringify(k)}:${canonical(value[k])}`)
            .join(",")}}`;
    }
    return JSON.stringify(value);
}

/** Problems with the result's shape (every field present, correctly typed). */
export function validateShape(result, scenarioName) {
    if (!isPlainObject(result)) return [`the result is ${typeOf(result)}, expected a JSON object`];
    const problems = [];
    for (const [field, expected] of Object.entries(RESULT_FIELDS)) {
        if (!(field in result)) {
            problems.push(`result lacks the "${field}" field`);
        } else if (!expected.split("|").includes(typeOf(result[field]))) {
            problems.push(`result field "${field}" is ${typeOf(result[field])}, expected ${expected}`);
        }
    }
    if (typeof result.scenario === "string" && result.scenario !== scenarioName) {
        problems.push(`result.scenario is ${JSON.stringify(result.scenario)}, expected ${JSON.stringify(scenarioName)}`);
    }
    const each = (field, check) => Array.isArray(result[field]) && result[field].forEach(check);
    each("toolCalls", (call, i) => {
        if (!isPlainObject(call) || typeof call.name !== "string" || !isPlainObject(call.arguments)) {
            problems.push(`toolCalls[${i}] must be {"name": string, "arguments": object}, got ${JSON.stringify(call)}`);
        }
    });
    each("permissionRequests", (request, i) => {
        if (!isPlainObject(request) || typeof request.kind !== "string") {
            problems.push(`permissionRequests[${i}] must be {"kind": string}, got ${JSON.stringify(request)}`);
        }
    });
    each("progressMessages", (message, i) => {
        if (typeof message !== "string") problems.push(`progressMessages[${i}] must be a string, got ${JSON.stringify(message)}`);
    });
    each("userInputRequests", (request, i) => {
        if (!isPlainObject(request) || typeof request.question !== "string") {
            problems.push(`userInputRequests[${i}] must be {"question": string}, got ${JSON.stringify(request)}`);
        }
    });
    return problems;
}

const expectNoError = (r) => (r.error === null ? [] : [`client reported error: ${r.error}`]);

const expectFinal = (r, expected) =>
    r.finalMessage.includes(expected)
        ? []
        : [`finalMessage ${JSON.stringify(r.finalMessage)} does not contain ${JSON.stringify(expected)}`];

function expectToolCalls(r, expected) {
    if (canonical(r.toolCalls) === canonical(expected)) return [];
    if (expected.length === 0) return [`expected no toolCalls (the tool must not run), got ${JSON.stringify(r.toolCalls)}`];
    return [`expected toolCalls ${JSON.stringify(expected)}, got ${JSON.stringify(r.toolCalls)}`];
}

const expectPermissionKind = (r, kind) =>
    r.permissionRequests.some((p) => p.kind === kind)
        ? []
        : [`expected a permissionRequests entry with kind "${kind}", got ${JSON.stringify(r.permissionRequests)}`];

const ENCRYPT_CALL = [{ name: TOOL.name, arguments: TOOL_ARGUMENTS }];

/**
 * name, snapshot (file in ../snapshots), summary, and evaluate(result, runtime) returning
 * {failures: string[], skip?: string}. `runtime` is the direct probe of the CLI (or an error).
 */
export const SCENARIOS = [
    {
        name: "tools",
        snapshot: "tools.yaml",
        summary: "custom tool encrypt_string, permission handler approves (approve-once)",
        evaluate: (r) => ({
            failures: [
                ...expectNoError(r),
                ...expectToolCalls(r, ENCRYPT_CALL),
                ...expectPermissionKind(r, "custom-tool"),
                ...expectFinal(r, TOOL_FINAL),
            ],
        }),
    },
    {
        name: "permission-reject",
        snapshot: "permission-reject.yaml",
        summary: "same tool, permission handler rejects (reject); the tool must not run",
        evaluate: (r) => ({
            failures: [
                ...expectNoError(r),
                ...expectToolCalls(r, []),
                ...expectPermissionKind(r, "custom-tool"),
                ...(r.finalMessage === REJECT_FINAL
                    ? []
                    : [
                          `finalMessage must be ${JSON.stringify(REJECT_FINAL)} (the runtime ends the turn after a rejection), got ${JSON.stringify(r.finalMessage)}`,
                      ]),
            ],
        }),
    },
    {
        name: "tool-progress",
        snapshot: "tools.yaml",
        summary: `tool handler reports progress "${PROGRESS_MESSAGE}" before returning`,
        needsRuntimeProbe: true,
        evaluate: (r, runtime) => {
            const failures = [
                ...expectNoError(r),
                ...expectToolCalls(r, ENCRYPT_CALL),
                ...expectPermissionKind(r, "custom-tool"),
                ...expectFinal(r, TOOL_FINAL),
            ];
            if (!runtime || runtime.error) {
                failures.push(`could not determine whether the runtime supports session.tools.reportProgress: ${runtime?.error ?? "not probed"}`);
                return { failures };
            }
            if (!runtime.reportProgress) {
                return {
                    failures,
                    skip: `runtime lacks session.tools.reportProgress (CLI ${runtime.version} answered ${runtime.reportProgressAnswer}); the tool call itself was verified`,
                };
            }
            if (!r.progressMessages.includes(PROGRESS_MESSAGE)) {
                failures.push(
                    `expected progressMessages to contain ${JSON.stringify(PROGRESS_MESSAGE)} (a tool.execution_progress event), got ${JSON.stringify(r.progressMessages)}`
                );
            }
            return { failures };
        },
    },
    {
        name: "ask-user",
        snapshot: "ask-user.yaml",
        summary: `model calls ask_user; user input handler answers "${ASK_USER_ANSWER}"`,
        evaluate: (r) => {
            const failures = [...expectNoError(r), ...expectFinal(r, ASK_USER_FINAL)];
            const expected = [{ question: ASK_USER_QUESTION }];
            if (canonical(r.userInputRequests) !== canonical(expected)) {
                failures.push(`expected userInputRequests ${JSON.stringify(expected)}, got ${JSON.stringify(r.userInputRequests)}`);
            }
            return { failures };
        },
    },
];

export function findScenarios(selector) {
    if (!selector || selector === "all") return SCENARIOS;
    const names = selector.split(",").map((s) => s.trim()).filter(Boolean);
    const unknown = names.filter((n) => !SCENARIOS.some((s) => s.name === n));
    if (unknown.length) {
        throw new Error(`unknown scenario ${unknown.join(", ")}; known: ${SCENARIOS.map((s) => s.name).join(", ")}, all`);
    }
    return names.map((n) => SCENARIOS.find((s) => s.name === n));
}
