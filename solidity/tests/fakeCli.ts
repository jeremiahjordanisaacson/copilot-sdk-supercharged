/**
 * A fake Copilot CLI for unit tests: a TCP JSON-RPC peer (Content-Length
 * framing) that a client reaches through `cliUrl`. It records the client's
 * requests, answers them with per-method responders, and sends
 * `session.event` notifications and server-to-client requests.
 */

import net from "node:net";

/** Thrown by a responder to answer with a JSON-RPC error. */
export class FakeRpcError extends Error {
    constructor(
        readonly code: number,
        message: string,
    ) {
        super(message);
    }
}

// eslint-disable-next-line @typescript-eslint/no-explicit-any
type Params = Record<string, any>;
type Responder = (params: Params) => unknown;

export class FakeCli {
    /** Answers for the client's requests by method; unknown methods get `{}`. */
    readonly responders = new Map<string, Responder>();

    private socket?: net.Socket;
    private buffer = Buffer.alloc(0);
    private readonly received: Array<{ method: string; params: Params }> = [];
    private readonly listeners = new Set<() => void>();
    private readonly pendingCalls = new Map<number, (message: Params) => void>();
    private nextId = 1;
    private nextEventId = 1;

    private constructor(private readonly server: net.Server) {
        this.responders.set("connect", () => ({ ok: true, protocolVersion: 4, version: "1.0.113" }));
        this.responders.set("ping", (p) => ({
            message: p.message ?? "pong",
            timestamp: "2026-11-25T00:00:00.000Z",
            protocolVersion: 4,
        }));
        this.responders.set("session.create", (p) => ({ sessionId: p.sessionId }));
        this.responders.set("session.resume", (p) => ({ sessionId: p.sessionId }));
        server.on("connection", (socket) => {
            this.socket = socket;
            socket.on("data", (chunk) => this.onData(chunk));
            socket.on("error", () => undefined);
        });
    }

    static async start(): Promise<FakeCli> {
        const server = net.createServer();
        const cli = new FakeCli(server);
        await new Promise<void>((resolve) => server.listen(0, "127.0.0.1", resolve));
        return cli;
    }

    /** The `cliUrl` a client connects to. */
    get cliUrl(): string {
        return `127.0.0.1:${(this.server.address() as net.AddressInfo).port}`;
    }

    async close(): Promise<void> {
        this.socket?.destroy();
        await new Promise<void>((resolve) => this.server.close(() => resolve()));
    }

    /** Params of every request received for `method`, in order. */
    requests(method: string): Params[] {
        return this.received.filter((r) => r.method === method).map((r) => r.params);
    }

    /** Waits until `count` requests for `method` arrived; returns the `count`th one's params. */
    async waitFor(method: string, count = 1): Promise<Params> {
        if (this.requests(method).length < count) {
            await new Promise<void>((resolve, reject) => {
                const timer = setTimeout(() => {
                    this.listeners.delete(check);
                    reject(new Error(`timed out waiting for ${count} x ${method}`));
                }, 10_000);
                const check = () => {
                    if (this.requests(method).length >= count) {
                        clearTimeout(timer);
                        this.listeners.delete(check);
                        resolve();
                    }
                };
                this.listeners.add(check);
            });
        }
        return this.requests(method)[count - 1]!;
    }

    /** Sends a `session.event` notification. */
    sendEvent(sessionId: string, type: string, data: Params, envelope: Params = {}): void {
        this.write({
            jsonrpc: "2.0",
            method: "session.event",
            params: {
                sessionId,
                event: {
                    id: `event-${this.nextEventId++}`,
                    timestamp: "2026-11-25T00:00:00.000Z",
                    parentId: null,
                    ...envelope,
                    type,
                    data,
                },
            },
        });
    }

    /** Sends a server-to-client request; resolves with the response message (`result` or `error`). */
    call(method: string, params: Params): Promise<Params> {
        const id = this.nextId++;
        const response = new Promise<Params>((resolve) => this.pendingCalls.set(id, resolve));
        this.write({ jsonrpc: "2.0", id, method, params });
        return response;
    }

    private write(message: unknown): void {
        const body = Buffer.from(JSON.stringify(message), "utf8");
        this.socket!.write(`Content-Length: ${body.length}\r\n\r\n`);
        this.socket!.write(body);
    }

    private onData(chunk: Buffer): void {
        this.buffer = Buffer.concat([this.buffer, chunk]);
        for (;;) {
            const separator = this.buffer.indexOf("\r\n\r\n");
            if (separator < 0) return;
            const header = this.buffer.subarray(0, separator).toString("ascii");
            const length = Number(/Content-Length:\s*(\d+)/i.exec(header)![1]);
            const start = separator + 4;
            if (this.buffer.length < start + length) return;
            const body = this.buffer.subarray(start, start + length).toString("utf8");
            this.buffer = this.buffer.subarray(start + length);
            this.handle(JSON.parse(body) as Params);
        }
    }

    private handle(message: Params): void {
        if (message.method !== undefined && message.id !== undefined) {
            this.received.push({ method: message.method, params: message.params ?? {} });
            for (const listener of [...this.listeners]) listener();
            void this.respond(message);
        } else if (message.id !== undefined) {
            this.pendingCalls.get(message.id)?.(message);
            this.pendingCalls.delete(message.id);
        }
    }

    private async respond(message: Params): Promise<void> {
        const responder = this.responders.get(message.method);
        try {
            const result = responder ? await responder(message.params ?? {}) : {};
            this.write({ jsonrpc: "2.0", id: message.id, result: result ?? null });
        } catch (error) {
            const code = error instanceof FakeRpcError ? error.code : -32603;
            this.write({
                jsonrpc: "2.0",
                id: message.id,
                error: { code, message: (error as Error).message },
            });
        }
    }
}
