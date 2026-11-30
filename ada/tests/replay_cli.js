// Fake Copilot CLI for the Ada unit tests (test_client.adb).
//
// Writes the pre-framed JSON-RPC messages of the file named by
// ADA_TEST_REPLAY to stdout and appends everything the SDK writes to stdin to
// the file named by ADA_TEST_LOG. The Ada SDK reads synchronously and its
// request ids are deterministic, so a fixed reply script is enough.
"use strict";
const fs = require("fs");

const log = process.env.ADA_TEST_LOG;
fs.writeFileSync(log, "");
process.stdin.on("data", (chunk) => fs.appendFileSync(log, chunk));
process.stdin.on("end", () => process.exit(0));
process.stdout.write(fs.readFileSync(process.env.ADA_TEST_REPLAY));
