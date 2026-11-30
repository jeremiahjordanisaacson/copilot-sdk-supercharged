// Starts and stops the shared replaying CAPI proxy (test/harness/server.ts) in replay-only
// mode: GITHUB_ACTIONS=true plus `replayOnly` mean a request without a recorded answer fails
// instead of reaching the real API, and snapshots are never written.
import { spawn } from "node:child_process";
import http from "node:http";
import path from "node:path";
import { forEachLine, isWindows, killTree, LineTail, waitForExit } from "./processes.mjs";

/** Tokens the CLI might present; the proxy answers /copilot_internal/user for each of them. */
export const FAKE_TOKENS = ["fake-token-for-e2e-tests", "fake-test-token"];

function request(method, url, body, timeoutMs = 30000) {
    return new Promise((resolve, reject) => {
        const u = new URL(url);
        const data = body === undefined ? "" : JSON.stringify(body);
        const req = http.request(
            {
                hostname: u.hostname,
                port: u.port,
                path: u.pathname + u.search,
                method,
                headers: { "content-type": "application/json", "content-length": Buffer.byteLength(data) },
                timeout: timeoutMs,
            },
            (res) => {
                let text = "";
                res.setEncoding("utf8");
                res.on("data", (d) => (text += d));
                res.on("end", () => resolve({ status: res.statusCode, body: text }));
            }
        );
        req.on("timeout", () => req.destroy(new Error(`${method} ${url} timed out`)));
        req.on("error", reject);
        req.end(data);
    });
}

/**
 * Launches the proxy with this Node and the harness's tsx loader (one process, no npx/shell).
 * Resolves {child, url, connectProxyUrl, caFilePath, log} once it prints its Listening line.
 */
export async function startProxy({ harnessDir, verbose = false, onLine: tee, startupTimeoutMs = 90000 }) {
    const log = new LineTail(300);
    const child = spawn(process.execPath, ["--import", "tsx", path.join(harnessDir, "server.ts")], {
        cwd: harnessDir,
        env: { ...process.env, GITHUB_ACTIONS: "true" },
        stdio: ["ignore", "pipe", "pipe"],
        windowsHide: true,
        detached: !isWindows,
    });
    const listening = new Promise((resolve, reject) => {
        const timer = setTimeout(
            () => reject(new Error(`replay proxy did not start within ${startupTimeoutMs / 1000}s`)),
            startupTimeoutMs
        );
        const onLine = (stream) => (line) => {
            log.push(`[${stream}] ${line}`);
            tee?.(`[${stream}] ${line}`);
            if (verbose) process.stderr.write(`    [proxy] ${line}\n`);
            const m = /Listening: (http:\/\/\S+)\s+(\{.*\})\s*$/.exec(line);
            if (m) {
                clearTimeout(timer);
                try {
                    resolve({ url: m[1], ...JSON.parse(m[2]) });
                } catch (e) {
                    reject(new Error(`unparseable proxy startup line: ${line} (${e.message})`));
                }
            }
        };
        forEachLine(child.stdout, onLine("stdout"));
        forEachLine(child.stderr, onLine("stderr"));
        child.once("error", (e) => {
            clearTimeout(timer);
            reject(new Error(`could not launch the replay proxy: ${e.message}`));
        });
        child.once("exit", (code, signal) => {
            clearTimeout(timer);
            reject(new Error(`replay proxy exited during startup (code ${code}, signal ${signal})`));
        });
    });
    let info;
    try {
        info = await listening;
    } catch (e) {
        if (child.exitCode === null && child.signalCode === null) killTree(child.pid);
        e.proxyLog = log;
        throw e;
    }
    if (!info.connectProxyUrl || !info.caFilePath) {
        killTree(child.pid);
        throw new Error("replay proxy startup line lacks connectProxyUrl/caFilePath");
    }
    const proxy = { child, log, url: info.url, connectProxyUrl: info.connectProxyUrl, caFilePath: info.caFilePath };
    for (const token of FAKE_TOKENS) {
        const res = await request("POST", `${proxy.url}/copilot-user-config`, {
            token,
            response: {
                login: "e2e-test-user",
                id: 12345,
                copilot_plan: "individual_pro",
                endpoints: { api: proxy.url, telemetry: "https://sdk-hydro-collector.example.com" },
                analytics_tracking_id: "e2e-test-tracking-id",
            },
        });
        if (res.status !== 200) {
            await stopProxy(proxy);
            throw new Error(`proxy /copilot-user-config returned HTTP ${res.status}`);
        }
    }
    return proxy;
}

/** Points the proxy at one snapshot; `workDir` is substituted for ${workdir} in it. */
export async function configureProxy(proxy, snapshotPath, workDir) {
    const res = await request("POST", `${proxy.url}/config`, { filePath: snapshotPath, workDir, replayOnly: true });
    if (res.status !== 200) throw new Error(`proxy /config returned HTTP ${res.status}: ${res.body}`);
}

/** Asks the proxy to stop without writing captures, then kills it if it lingers. */
export async function stopProxy(proxy) {
    if (!proxy || !proxy.child) return;
    if (proxy.child.exitCode === null && proxy.child.signalCode === null) {
        try {
            await request("POST", `${proxy.url}/stop?skipWritingCache=true`, undefined, 10000);
        } catch {
            // The proxy exits while answering /stop.
        }
        if (!(await waitForExit(proxy.child, 10000))) killTree(proxy.child.pid);
    }
    if (!isWindows) {
        try {
            // Reap helpers (for example esbuild) left in the proxy's process group.
            process.kill(-proxy.child.pid, "SIGKILL");
        } catch {
            // Group already gone.
        }
    }
}
