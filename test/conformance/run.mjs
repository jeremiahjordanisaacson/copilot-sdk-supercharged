#!/usr/bin/env node
// Copilot SDK protocol conformance runner. The client contract and every scenario are
// specified in README.md next to this file.
//
//   node test/conformance/run.mjs --scenario <name|all> [--timeout <seconds>] [--cli <path>] -- <command> [args...]
//
// For each scenario: start the replaying proxy (test/harness/server.ts, replay-only), create an
// isolated work dir and COPILOT_HOME, run the client command with the proxy environment, read
// its single `CONFORMANCE_RESULT <json>` stdout line, judge it, and clean up every process.
import crypto from "node:crypto";
import fs from "node:fs";
import os from "node:os";
import path from "node:path";
import { fileURLToPath } from "node:url";
import {
    forEachLine,
    isWindows,
    killTree,
    LineTail,
    resolveClientCommand,
    spawnTree,
    sweepLeftovers,
    terminateTree,
} from "./lib/processes.mjs";
import { configureProxy, FAKE_TOKENS, startProxy, stopProxy } from "./lib/proxy.mjs";
import { probeRuntime } from "./lib/runtime-probe.mjs";
import { findScenarios, SCENARIOS, validateShape } from "./lib/scenarios.mjs";

const HERE = path.dirname(fileURLToPath(import.meta.url));
const REPO_ROOT = path.resolve(HERE, "..", "..");
const HARNESS_DIR = path.join(REPO_ROOT, "test", "harness");
const SNAPSHOT_DIR = path.join(HERE, "snapshots");
const RESULT_PREFIX = "CONFORMANCE_RESULT ";
const CLIENT_TAIL_LINES = 60;
const PROXY_TAIL_LINES = 40;

const USAGE = `usage: node test/conformance/run.mjs --scenario <name|all> [options] -- <command> [args...]

options:
  --scenario <name|all>  scenario to run (comma-separated list allowed); default all
  --timeout <seconds>    per-scenario limit for the client process; default 180
  --cli <path>           Copilot CLI to test; default $COPILOT_CLI_PATH
  --keep                 keep the temporary work/home directories and logs
  --pkg-cache <dir>      reuse this directory for the CLI's extracted package (faster local reruns)
  --verbose              stream client and proxy output while running
  --list                 list the scenarios and exit

The client command runs with the runner's working directory. See test/conformance/README.md.`;

class UsageError extends Error {}

function parseArgs(argv) {
    const opts = { scenario: "all", timeout: 180, keep: false, verbose: false, list: false, help: false };
    const separator = argv.indexOf("--");
    const own = separator >= 0 ? argv.slice(0, separator) : argv;
    opts.command = separator >= 0 ? argv.slice(separator + 1) : [];
    for (let i = 0; i < own.length; i++) {
        let [flag, inline] = own[i].split(/=(.*)/s, 2);
        const value = () => {
            if (inline !== undefined) return inline;
            if (i + 1 >= own.length) throw new UsageError(`${flag} needs a value`);
            return own[++i];
        };
        switch (flag) {
            case "--scenario":
                opts.scenario = value();
                break;
            case "--timeout":
                opts.timeout = Number(value());
                if (!(opts.timeout > 0)) throw new UsageError("--timeout must be a positive number of seconds");
                break;
            case "--cli":
                opts.cli = value();
                break;
            case "--pkg-cache":
                opts.pkgCache = value();
                break;
            case "--keep":
                opts.keep = true;
                break;
            case "--verbose":
                opts.verbose = true;
                break;
            case "--list":
                opts.list = true;
                break;
            case "-h":
            case "--help":
                opts.help = true;
                break;
            default:
                throw new UsageError(`unknown option ${own[i]}`);
        }
    }
    return opts;
}

const seconds = (ms) => `${(ms / 1000).toFixed(1)}s`;
const sleep = (ms) => new Promise((resolve) => setTimeout(resolve, ms));

/** Every symlink/junction the runner created, unlinked before any recursive delete. */
const createdLinks = new Set();

/** Removes a symlink or junction without touching its target. */
function unlinkLink(p) {
    createdLinks.delete(p);
    try {
        if (!fs.lstatSync(p).isSymbolicLink()) return;
    } catch {
        return;
    }
    try {
        fs.unlinkSync(p);
    } catch {
        fs.rmdirSync(p);
    }
}

/** Deletes `dir` after unlinking every link the runner made inside it; returns success. */
function removeDir(dir) {
    const prefix = path.resolve(dir) + path.sep;
    for (const link of [...createdLinks]) if (link.startsWith(prefix)) unlinkLink(link);
    try {
        fs.rmSync(dir, { recursive: true, force: true, maxRetries: 8, retryDelay: 250 });
        return true;
    } catch {
        return false;
    }
}

/**
 * Creates <dir>/{work,home,cache}. The CLI extracts its ~270 MB runtime package into
 * $COPILOT_CACHE_HOME/pkg on first start, so every scenario shares one extraction through a link.
 */
function makeIsolatedDirs(dir, pkgCache) {
    const dirs = { work: path.join(dir, "work"), home: path.join(dir, "home"), cache: path.join(dir, "cache") };
    for (const d of Object.values(dirs)) fs.mkdirSync(d, { recursive: true });
    fs.mkdirSync(pkgCache, { recursive: true });
    const link = path.resolve(dirs.cache, "pkg");
    fs.symlinkSync(pkgCache, link, isWindows ? "junction" : "dir");
    createdLinks.add(link);
    return dirs;
}

/**
 * The client environment: the runner's own minus every inherited COPILOT_* variable, plus the
 * replay proxy settings (the same set the Python E2E harness uses), fake tokens, isolated
 * homes and the CONFORMANCE_* variables.
 */
function buildEnv({ proxy, dirs, scenario, cliPath, timeoutSeconds, runId }) {
    const env = {};
    for (const [key, value] of Object.entries(process.env)) {
        if (!/^COPILOT_/i.test(key)) env[key] = value;
    }
    const set = (key, value) => {
        if (isWindows) {
            for (const existing of Object.keys(env)) if (existing.toUpperCase() === key.toUpperCase()) delete env[existing];
        }
        env[key] = value;
    };
    // Windows environment names are case-insensitive, so only the upper-case spellings there.
    const both = (key, value) => {
        set(key, value);
        if (!isWindows) set(key.toLowerCase(), value);
    };
    both("HTTP_PROXY", proxy.connectProxyUrl);
    both("HTTPS_PROXY", proxy.connectProxyUrl);
    both("NO_PROXY", "127.0.0.1,localhost,::1");
    for (const key of ["NODE_EXTRA_CA_CERTS", "SSL_CERT_FILE", "REQUESTS_CA_BUNDLE", "CURL_CA_BUNDLE", "GIT_SSL_CAINFO"]) {
        set(key, proxy.caFilePath);
    }
    set("GH_ENTERPRISE_TOKEN", "");
    set("GITHUB_ENTERPRISE_TOKEN", "");
    set("COPILOT_API_URL", proxy.url);
    set("COPILOT_DEBUG_GITHUB_API_URL", proxy.url);
    set("COPILOT_HOME", dirs.home);
    set("COPILOT_CACHE_HOME", dirs.cache);
    set("COPILOT_CLI_PATH", cliPath);
    set("COPILOT_HMAC_KEY", "");
    set("CAPI_HMAC_KEY", "");
    for (const key of ["COPILOT_SDK_AUTH_TOKEN", "COPILOT_GITHUB_TOKEN", "GH_TOKEN", "GITHUB_TOKEN"]) set(key, FAKE_TOKENS[0]);
    set("GH_CONFIG_DIR", dirs.home);
    set("XDG_CONFIG_HOME", dirs.home);
    set("XDG_STATE_HOME", dirs.home);
    set("COPILOT_MCP_APPS", "true");
    set("MCP_APPS", "true");
    set("CONFORMANCE_SCENARIO", scenario);
    set("CONFORMANCE_WORK_DIR", dirs.work);
    set("CONFORMANCE_TIMEOUT_SECONDS", String(timeoutSeconds));
    set("CONFORMANCE_RUN_ID", runId);
    return env;
}

/** Live child processes, so a Ctrl+C or crash can still clean up. */
const live = { client: undefined, proxy: undefined, probe: undefined };

function emergencyCleanup() {
    for (const child of [live.client, live.probe, live.proxy?.child]) {
        if (child?.pid && child.exitCode === null && child.signalCode === null) killTree(child.pid);
    }
}

async function runClient({ command, args, env, timeoutMs, verbose, logFile, marker }) {
    const output = new LineTail(400);
    const log = fs.createWriteStream(logFile);
    log.on("error", () => {});
    const resultLines = [];
    const startedAt = Date.now();
    const child = spawnTree(command, args, { cwd: process.cwd(), env, stdio: ["ignore", "pipe", "pipe"] });
    live.client = child;
    const record = (stream) => (line) => {
        output.push(`[${stream}] ${line}`);
        if (log.writable) log.write(`[${stream}] ${line}\n`);
        if (verbose) process.stderr.write(`    [client ${stream}] ${line}\n`);
        if (stream === "stdout" && line.startsWith(RESULT_PREFIX)) resultLines.push(line.slice(RESULT_PREFIX.length));
    };
    forEachLine(child.stdout, record("stdout"));
    forEachLine(child.stderr, record("stderr"));
    const exited = new Promise((resolve) => child.once("exit", (code, signal) => resolve({ code, signal })));
    const closed = new Promise((resolve) => child.once("close", resolve));
    const spawnFailed = new Promise((resolve) => child.once("error", (error) => resolve({ error })));
    let timer;
    const timedOut = new Promise((resolve) => {
        timer = setTimeout(() => resolve({ timeout: true }), timeoutMs);
    });

    const first = await Promise.race([exited, spawnFailed, timedOut]);
    clearTimeout(timer);
    let exit = first;
    let timeout = false;
    if (first.timeout) {
        timeout = true;
        await terminateTree(child);
        exit = (await Promise.race([exited, sleep(10000).then(() => ({ code: null, signal: "unkillable" }))])) ?? {};
    }
    const clientMs = Date.now() - startedAt;
    // stdout/stderr stay open after the client exits only while a descendant still holds them.
    const stdioClosed = await Promise.race([closed.then(() => true), sleep(3000).then(() => false)]);
    const sweep = { done: false, killed: [], error: undefined };
    if (child.pid !== undefined && (!isWindows || !stdioClosed)) {
        Object.assign(sweep, sweepLeftovers({ rootPid: child.pid, startedAtMs: startedAt, marker }), { done: true });
        await Promise.race([closed, sleep(3000)]);
    }
    live.client = undefined;
    await new Promise((resolve) => log.end(resolve));
    return { exit, timeout, clientMs, output, resultLines, sweep, root: { pid: child.pid, startedAt } };
}

function judge({ scenario, client, runtime, timeoutSeconds }) {
    const failures = [];
    const notes = [];
    const { exit, timeout, resultLines, sweep } = client;
    if (exit.error) {
        failures.push(`could not start the client command: ${exit.error.message}`);
        return { status: "FAIL", failures, notes };
    }
    if (sweep.killed.length && !timeout) {
        notes.push(
            `the client left ${sweep.killed.length} process(es) running after it exited; the runner killed them: ` +
                sweep.killed.map((p) => `${p.name || "?"} (pid ${p.pid})`).join(", ")
        );
    }
    if (sweep.error) notes.push(`leftover-process check failed: ${sweep.error}`);
    if (timeout) {
        failures.push(
            resultLines.length
                ? `the client printed CONFORMANCE_RESULT but did not exit within ${timeoutSeconds}s (killed)`
                : `timed out after ${timeoutSeconds}s without a CONFORMANCE_RESULT line (client process tree killed)`
        );
    }
    if (resultLines.length === 0) {
        if (!timeout) {
            failures.push(`no CONFORMANCE_RESULT line on stdout (client exited with ${exit.signal ? `signal ${exit.signal}` : `code ${exit.code}`})`);
        }
        return { status: "FAIL", failures, notes };
    }
    if (resultLines.length > 1) failures.push(`expected exactly one CONFORMANCE_RESULT line, got ${resultLines.length}`);
    let result;
    try {
        result = JSON.parse(resultLines[resultLines.length - 1]);
    } catch (e) {
        failures.push(`CONFORMANCE_RESULT is not valid JSON (${e.message})`);
        return { status: "FAIL", failures, notes };
    }
    const shape = validateShape(result, scenario.name);
    if (shape.length) return { status: "FAIL", failures: [...failures, ...shape], notes, result };
    if (!timeout && (exit.code !== 0 || exit.signal)) {
        failures.push(`the client exited with ${exit.signal ? `signal ${exit.signal}` : `code ${exit.code}`} after printing its result`);
    }
    const verdict = scenario.evaluate(result, runtime);
    failures.push(...verdict.failures);
    if (failures.length) return { status: "FAIL", failures, notes, result };
    if (verdict.skip) return { status: "SKIP", failures, notes: [verdict.skip, ...notes], result };
    return { status: "PASS", failures, notes, result };
}

async function runScenario({ scenario, position, opts, cliPath, clientCommand, runRoot, pkgCache, state }) {
    const started = Date.now();
    console.log(`\n[${position}] ${scenario.name}: ${scenario.summary}`);
    const dir = path.join(runRoot, scenario.name);
    const timings = {};
    let proxy;
    let client;
    let runnerError;
    let cleanupStarted = Date.now();
    let proxyLog;
    try {
        const dirs = makeIsolatedDirs(dir, pkgCache);
        proxyLog = fs.createWriteStream(path.join(dir, "proxy.log"));
        proxyLog.on("error", () => {});
        let t = Date.now();
        proxy = await startProxy({
            harnessDir: HARNESS_DIR,
            verbose: opts.verbose,
            onLine: (l) => proxyLog.writable && proxyLog.write(l + "\n"),
        });
        live.proxy = proxy;
        await configureProxy(proxy, path.join(SNAPSHOT_DIR, scenario.snapshot), dirs.work);
        timings.proxy = Date.now() - t;

        if (scenario.needsRuntimeProbe && state.runtime === undefined) {
            t = Date.now();
            const probeDirs = makeIsolatedDirs(path.join(runRoot, "runtime-probe"), pkgCache);
            const env = buildEnv({ proxy, dirs: probeDirs, scenario: "runtime-probe", cliPath, timeoutSeconds: opts.timeout, runId: state.runId });
            try {
                state.runtime = await probeRuntime({
                    cliPath,
                    env,
                    cwd: probeDirs.work,
                    startupTimeoutMs: Math.max(150, opts.timeout) * 1000,
                    onChild: (child) => (live.probe = child),
                });
                console.log(
                    `    runtime: Copilot CLI ${state.runtime.version}, protocol ${state.runtime.protocolVersion}, ` +
                        `session.tools.reportProgress ${state.runtime.reportProgress ? "supported" : "missing"} (${seconds(Date.now() - t)})`
                );
            } catch (e) {
                state.runtime = { error: e.message };
                console.log(`    runtime probe failed: ${e.message}`);
            }
            live.probe = undefined;
            removeDir(path.join(runRoot, "runtime-probe"));
            timings.probe = Date.now() - t;
        }

        const env = buildEnv({ proxy, dirs, scenario: scenario.name, cliPath, timeoutSeconds: opts.timeout, runId: state.runId });
        client = await runClient({
            command: clientCommand,
            args: opts.command.slice(1),
            env,
            timeoutMs: opts.timeout * 1000,
            verbose: opts.verbose,
            logFile: path.join(dir, "client.log"),
            marker: `CONFORMANCE_RUN_ID=${state.runId}`,
        });
        timings.client = client.clientMs;
    } catch (e) {
        runnerError = e;
    } finally {
        cleanupStarted = Date.now();
        await stopProxy(proxy);
        live.proxy = undefined;
        if (proxyLog) await new Promise((resolve) => proxyLog.end(resolve));
    }

    if (!opts.keep && !removeDir(dir)) {
        // On Windows a file still locked in the scenario's home means a leftover process.
        if (isWindows && client?.root.pid !== undefined && !client.sweep.done) {
            Object.assign(
                client.sweep,
                sweepLeftovers({ rootPid: client.root.pid, startedAtMs: client.root.startedAt, marker: `CONFORMANCE_RUN_ID=${state.runId}` }),
                { done: true }
            );
        }
        if (!removeDir(dir)) console.log(`    warning: could not remove ${dir}`);
    }
    timings.cleanup = Date.now() - cleanupStarted;

    const outcome = runnerError
        ? { status: "FAIL", failures: [`runner error: ${runnerError.message}`], notes: [] }
        : judge({ scenario, client, runtime: state.runtime, timeoutSeconds: opts.timeout });
    outcome.name = scenario.name;
    outcome.timings = { ...timings, total: Date.now() - started };
    if (outcome.status === "FAIL") {
        outcome.clientTail = client ? client.output.tail(CLIENT_TAIL_LINES) : [];
        outcome.proxyTail = (proxy?.log ?? runnerError?.proxyLog)?.tail(PROXY_TAIL_LINES) ?? [];
    }
    const parts = [`proxy ${seconds(timings.proxy ?? 0)}`];
    if (timings.probe !== undefined) parts.push(`runtime probe ${seconds(timings.probe)}`);
    if (timings.client !== undefined) parts.push(`client ${seconds(timings.client)}`);
    parts.push(`cleanup ${seconds(timings.cleanup)}`);
    console.log(`    ${outcome.status} in ${seconds(outcome.timings.total)} (${parts.join(", ")})`);
    for (const f of outcome.failures) console.log(`      - ${f}`);
    for (const n of outcome.notes) console.log(`      note: ${n}`);
    return outcome;
}

function printReport(outcomes, header) {
    console.log(`\n${header}\n`);
    const width = Math.max(8, ...outcomes.map((o) => o.name.length)) + 2;
    console.log(`${"SCENARIO".padEnd(width)}${"RESULT".padEnd(8)}${"TIME".padStart(7)}   DETAILS`);
    for (const o of outcomes) {
        const detail = o.status === "FAIL" ? o.failures[0] : (o.notes[0] ?? "");
        console.log(`${o.name.padEnd(width)}${o.status.padEnd(8)}${seconds(o.timings.total).padStart(7)}   ${detail}`);
    }
    const count = (s) => outcomes.filter((o) => o.status === s).length;
    console.log(`\n${outcomes.length} scenario(s): ${count("PASS")} passed, ${count("SKIP")} skipped, ${count("FAIL")} failed`);
    for (const o of outcomes.filter((x) => x.status === "FAIL")) {
        console.log(`\n==== ${o.name}: FAIL ====`);
        for (const f of o.failures) console.log(`- ${f}`);
        for (const n of o.notes) console.log(`- note: ${n}`);
        console.log(`---- client output (last ${CLIENT_TAIL_LINES} lines) ----`);
        console.log(o.clientTail.length ? o.clientTail.join("\n") : "(no output)");
        console.log(`---- replay proxy log (last ${PROXY_TAIL_LINES} lines) ----`);
        console.log(o.proxyTail.length ? o.proxyTail.join("\n") : "(no output)");
    }
}

async function main() {
    let opts;
    let scenarios;
    try {
        opts = parseArgs(process.argv.slice(2));
        if (opts.help) {
            console.log(USAGE);
            return 0;
        }
        if (opts.list) {
            for (const s of SCENARIOS) console.log(`${s.name.padEnd(20)}${s.summary}`);
            return 0;
        }
        scenarios = findScenarios(opts.scenario);
        if (opts.command.length === 0) throw new UsageError("missing the client command after --");
    } catch (e) {
        console.error(`error: ${e.message}\n\n${USAGE}`);
        return 2;
    }

    const cliSetting = opts.cli ?? process.env.COPILOT_CLI_PATH;
    if (!cliSetting) {
        console.error(
            "error: no Copilot CLI to test. Set COPILOT_CLI_PATH or pass --cli <path> (for example " +
                (isWindows ? "nodejs\\node_modules\\@github\\copilot-win32-x64\\copilot.exe" : "nodejs/node_modules/.bin/copilot") +
                ")."
        );
        return 2;
    }
    const cliPath = path.resolve(cliSetting);
    if (!fs.existsSync(cliPath)) {
        console.error(`error: the Copilot CLI ${cliPath} does not exist (from ${opts.cli ? "--cli" : "COPILOT_CLI_PATH"}).`);
        return 2;
    }
    if (!fs.existsSync(path.join(HARNESS_DIR, "node_modules", "tsx"))) {
        console.error(`error: the replay proxy's dependencies are missing. Run: cd test/harness && npm install --ignore-scripts`);
        return 2;
    }
    let clientCommand;
    try {
        clientCommand = resolveClientCommand(opts.command[0]);
    } catch (e) {
        console.error(`error: ${e.message}`);
        return 2;
    }

    const runRoot = fs.mkdtempSync(path.join(os.tmpdir(), "copilot-conformance-"));
    const pkgCache = opts.pkgCache ? path.resolve(opts.pkgCache) : path.join(runRoot, "pkg-cache");
    const state = { runtime: undefined, runId: crypto.randomUUID() };
    const onSignal = (signal) => {
        console.error(`\nreceived ${signal}; stopping the client and the replay proxy`);
        emergencyCleanup();
        if (!opts.keep) removeDir(runRoot);
        process.exit(130);
    };
    process.on("SIGINT", onSignal);
    process.on("SIGTERM", onSignal);

    const shownCommand = [clientCommand, ...opts.command.slice(1)].join(" ");
    console.log("Copilot SDK protocol conformance");
    console.log(`  CLI:       ${cliPath}`);
    console.log(`  client:    ${shownCommand}`);
    console.log(`  cwd:       ${process.cwd()}`);
    console.log(`  scenarios: ${scenarios.map((s) => s.name).join(", ")} (timeout ${opts.timeout}s each)`);

    const outcomes = [];
    try {
        for (const [i, scenario] of scenarios.entries()) {
            outcomes.push(
                await runScenario({
                    scenario,
                    position: `${i + 1}/${scenarios.length}`,
                    opts,
                    cliPath,
                    clientCommand,
                    runRoot,
                    pkgCache,
                    state,
                })
            );
        }
    } finally {
        emergencyCleanup();
        if (opts.keep) {
            // Kept directories hold no links, so deleting them later never reaches the package cache.
            for (const link of [...createdLinks]) unlinkLink(link);
            console.log(`\nkept the scenario directories and logs under ${runRoot}`);
        } else if (!removeDir(runRoot)) {
            console.log(`\nwarning: could not remove ${runRoot}`);
        }
    }
    const runtime =
        state.runtime === undefined
            ? "CLI version not probed"
            : state.runtime.error
              ? "runtime probe failed"
              : `CLI ${state.runtime.version}, protocol ${state.runtime.protocolVersion}`;
    printReport(outcomes, `Conformance results (${runtime}; client: ${shownCommand})`);
    return outcomes.some((o) => o.status === "FAIL") ? 1 : 0;
}

main().then(
    (code) => process.exit(code),
    (e) => {
        console.error(e);
        emergencyCleanup();
        process.exit(1);
    }
);
