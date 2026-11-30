// Fake Copilot CLI for the Delphi SDK tests (ProtocolTests.dpr).
//
// Reads fake_cli_script.json next to this file:
//   { "log": "<file>",
//     "rules": { "<method>": [step, ...] },
//     "responses": { "<id of a request sent to the SDK>": step } }
// A step is {"result": <json>} or {"error": {"code", "message"}}, with
// optional "before" and "then" lists of JSON-RPC messages sent before and
// after the reply. The steps of a method are used in order; the last one
// repeats. Unscripted requests answer {} (connect answers protocol 4).
// Every message the SDK writes is appended to the log, one JSON per line.
"use strict";
const fs = require("fs");
const path = require("path");

const script = JSON.parse(
    fs.readFileSync(path.join(__dirname, "fake_cli_script.json"), "utf8")
);
const counters = {};

function send(message) {
    const body = Buffer.from(JSON.stringify(message), "utf8");
    process.stdout.write(`Content-Length: ${body.length}\r\n\r\n`);
    process.stdout.write(body);
}

function sendAll(messages) {
    for (const message of messages || []) send(message);
}

function handle(message) {
    fs.appendFileSync(script.log, JSON.stringify(message) + "\n");
    if (message.method && message.id !== undefined) {
        const steps = (script.rules || {})[message.method];
        let step;
        if (steps && steps.length) {
            const index = counters[message.method] || 0;
            step = steps[Math.min(index, steps.length - 1)];
            counters[message.method] = index + 1;
        } else if (message.method === "connect") {
            step = { result: { ok: true, protocolVersion: 4, version: "fake" } };
        } else {
            step = { result: {} };
        }
        sendAll(step.before);
        if (step.error) {
            send({ jsonrpc: "2.0", id: message.id, error: step.error });
        } else {
            send({ jsonrpc: "2.0", id: message.id, result: step.result === undefined ? {} : step.result });
        }
        sendAll(step.then);
    } else if (message.id !== undefined && !message.method) {
        const step = (script.responses || {})[String(message.id)];
        if (step) sendAll(step.then);
    }
}

let buffer = Buffer.alloc(0);
process.stdin.on("data", (chunk) => {
    buffer = Buffer.concat([buffer, chunk]);
    for (;;) {
        const headerEnd = buffer.indexOf("\r\n\r\n");
        if (headerEnd < 0) return;
        const header = buffer.subarray(0, headerEnd).toString("ascii");
        const match = /Content-Length:\s*(\d+)/i.exec(header);
        const length = match ? Number(match[1]) : 0;
        if (buffer.length < headerEnd + 4 + length) return;
        const body = buffer.subarray(headerEnd + 4, headerEnd + 4 + length).toString("utf8");
        buffer = buffer.subarray(headerEnd + 4 + length);
        handle(JSON.parse(body));
    }
});
process.stdin.on("end", () => process.exit(0));
