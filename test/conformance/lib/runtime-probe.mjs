// Asks the CLI directly, over its own JSON-RPC stdio transport and without creating a session,
// which version it is and whether it implements session.tools.reportProgress.
//
// A session-scoped method that exists answers a call for an unknown session with
// "Session not found" (-32603); a method the runtime lacks answers -32601 (method not found).
import { spawn } from "node:child_process";
import { forEachLine, isWindows, killTree, LineTail, resolveLaunch, waitForExit } from "./processes.mjs";

const UNKNOWN_SESSION = "00000000-0000-4000-8000-000000000000";
export const METHOD_NOT_FOUND = -32601;

/** Content-Length framed JSON-RPC 2.0 over a child's stdio. Answers server requests with -32601. */
class StdioJsonRpc {
    constructor(writable, readable) {
        this.writable = writable;
        this.nextId = 1;
        this.pending = new Map();
        this.buffer = Buffer.alloc(0);
        readable.on("data", (chunk) => this.onData(chunk));
    }

    onData(chunk) {
        this.buffer = Buffer.concat([this.buffer, chunk]);
        for (;;) {
            const headerEnd = this.buffer.indexOf("\r\n\r\n");
            if (headerEnd < 0) return;
            const length = /Content-Length:\s*(\d+)/i.exec(this.buffer.subarray(0, headerEnd).toString("ascii"));
            if (!length) {
                this.buffer = this.buffer.subarray(headerEnd + 4);
                continue;
            }
            const end = headerEnd + 4 + Number(length[1]);
            if (this.buffer.length < end) return;
            const body = this.buffer.subarray(headerEnd + 4, end).toString("utf8");
            this.buffer = this.buffer.subarray(end);
            let message;
            try {
                message = JSON.parse(body);
            } catch {
                continue;
            }
            if (message.method !== undefined && message.id !== undefined) {
                this.send({ jsonrpc: "2.0", id: message.id, error: { code: METHOD_NOT_FOUND, message: `Unhandled method ${message.method}` } });
            } else if (message.id !== undefined && this.pending.has(message.id)) {
                const settle = this.pending.get(message.id);
                this.pending.delete(message.id);
                settle(message);
            }
        }
    }

    send(message) {
        const body = JSON.stringify(message);
        this.writable.write(`Content-Length: ${Buffer.byteLength(body)}\r\n\r\n${body}`);
    }

    /** Resolves {result} or {error}; rejects only on timeout. */
    call(method, params, timeoutMs) {
        const id = this.nextId++;
        return new Promise((resolve, reject) => {
            const timer = setTimeout(() => {
                this.pending.delete(id);
                reject(new Error(`${method} got no response within ${Math.round(timeoutMs / 1000)}s`));
            }, timeoutMs);
            this.pending.set(id, (message) => {
                clearTimeout(timer);
                resolve(message.error ? { error: message.error } : { result: message.result });
            });
            this.send({ jsonrpc: "2.0", id, method, params });
        });
    }
}

/**
 * Starts the CLI once with `env` and returns
 * {version, protocolVersion, reportProgress: boolean, reportProgressAnswer: string}.
 * Throws (with the CLI's stderr tail) when the CLI cannot be started or does not answer.
 */
export async function probeRuntime({ cliPath, env, cwd, startupTimeoutMs = 150000, onChild }) {
    const args = ["--headless", "--no-auto-update", "--stdio", "--auth-token-env", "COPILOT_SDK_AUTH_TOKEN", "--no-auto-login"];
    const launch = resolveLaunch(cliPath, args);
    const child = spawn(launch.file, launch.args, {
        cwd,
        env,
        stdio: ["pipe", "pipe", "pipe"],
        shell: launch.shell,
        windowsHide: true,
        detached: !isWindows,
    });
    onChild?.(child);
    const stderr = new LineTail(40);
    forEachLine(child.stderr, (line) => stderr.push(line));
    const failed = new Promise((_, reject) => {
        child.once("error", (e) => reject(new Error(`could not start ${cliPath}: ${e.message}`)));
        child.once("exit", (code, signal) =>
            reject(new Error(`the CLI exited before answering (code ${code}, signal ${signal})`))
        );
    });
    failed.catch(() => {});
    const rpc = new StdioJsonRpc(child.stdin, child.stdout);
    child.stdin.on("error", () => {});
    try {
        const ping = await Promise.race([rpc.call("ping", { message: null }, startupTimeoutMs), failed]);
        if (ping.error) throw new Error(`ping failed: ${ping.error.message}`);
        const status = await Promise.race([rpc.call("status.get", {}, 30000), failed]);
        const progress = await Promise.race([
            rpc.call(
                "session.tools.reportProgress",
                { sessionId: UNKNOWN_SESSION, requestId: "conformance-probe", message: "conformance-probe" },
                30000
            ),
            failed,
        ]);
        const missing = progress.error && progress.error.code === METHOD_NOT_FOUND;
        return {
            version: status.result?.version ?? "unknown",
            protocolVersion: ping.result?.protocolVersion ?? status.result?.protocolVersion,
            reportProgress: !missing,
            reportProgressAnswer: progress.error
                ? `${progress.error.code} ${progress.error.message}`
                : `result ${JSON.stringify(progress.result)}`,
        };
    } catch (e) {
        e.message += stderr.lines.length ? `\n  CLI stderr:\n    ${stderr.tail(15).join("\n    ")}` : "";
        throw e;
    } finally {
        try {
            child.stdin.end();
        } catch {
            // Already closed.
        }
        if (!(await waitForExit(child, 5000))) killTree(child.pid);
    }
}
