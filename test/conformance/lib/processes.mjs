// Process helpers for the conformance runner: launching commands on every OS, killing whole
// process trees, and sweeping up processes a client left behind.
import { spawn, spawnSync } from "node:child_process";
import fs from "node:fs";
import path from "node:path";

export const isWindows = process.platform === "win32";

const DEFAULT_GIT_BASH = "C:\\Program Files\\Git\\bin\\bash.exe";
const SIMPLE_CMD_ARG = /^[A-Za-z0-9_\-+=.,:/\\@]+$/;

function quoteForCmd(arg) {
    return SIMPLE_CMD_ARG.test(arg) ? arg : `"${String(arg).replace(/"/g, '""')}"`;
}

function isFile(p) {
    try {
        return fs.statSync(p).isFile();
    } catch {
        return false;
    }
}

/** Finds `command` the way cmd.exe would (PATH plus PATHEXT); undefined when not found. */
function resolveOnWindows(command) {
    const exts = (process.env.PATHEXT || ".COM;.EXE;.BAT;.CMD").split(";").filter(Boolean);
    const candidates = (base) => (path.extname(base) ? [base] : [base, ...exts.map((e) => base + e.toLowerCase())]);
    if (command.includes("/") || command.includes("\\") || path.isAbsolute(command)) {
        return candidates(path.resolve(command)).find(isFile);
    }
    for (const dir of (process.env.PATH || "").split(path.delimiter).filter(Boolean)) {
        const hit = candidates(path.join(dir, command)).find(isFile);
        if (hit) return hit;
    }
    return undefined;
}

/**
 * Maps the client command for this OS. On Windows a bare `bash` would resolve to the WSL
 * launcher (C:\Windows\System32\bash.exe) and run the client inside WSL, so it becomes Git
 * Bash: the GIT_BASH environment variable when set, else C:\Program Files\Git\bin\bash.exe.
 * Throws with a clear message when Git Bash is missing.
 */
export function resolveClientCommand(command) {
    if (!isWindows || !/^bash(\.exe)?$/i.test(command)) return command;
    const gitBash = process.env.GIT_BASH || DEFAULT_GIT_BASH;
    if (!isFile(gitBash)) {
        throw new Error(
            `the client command is "bash", which on Windows must run with Git Bash, but ${gitBash} does not exist. ` +
                "Install Git for Windows or set GIT_BASH to the full path of Git Bash's bash.exe."
        );
    }
    return gitBash;
}

/**
 * Returns {file, args, shell} to launch `command args`: `.js` files run with this Node,
 * and Windows `.cmd`/`.bat` shims run through cmd.exe with quoted arguments.
 */
export function resolveLaunch(command, args = []) {
    if (/\.[cm]?js$/i.test(command)) return { file: process.execPath, args: [command, ...args], shell: false };
    if (!isWindows) return { file: command, args, shell: false };
    let resolved = resolveOnWindows(command);
    // An npm `.bin/<name>` POSIX shim is not runnable on Windows; its `.cmd` sibling is.
    if (resolved && !path.extname(resolved) && isFile(resolved + ".cmd")) resolved += ".cmd";
    if (resolved && /\.(cmd|bat)$/i.test(resolved)) {
        return { file: quoteForCmd(resolved), args: args.map(quoteForCmd), shell: true };
    }
    return { file: resolved ?? command, args, shell: false };
}

/** Spawns a command as the root of a killable tree (its own process group on POSIX). */
export function spawnTree(command, args, options) {
    const launch = resolveLaunch(command, args);
    return spawn(launch.file, launch.args, {
        ...options,
        shell: launch.shell,
        windowsHide: true,
        detached: !isWindows,
    });
}

/** Immediately kills `pid` and all of its descendants. */
export function killTree(pid) {
    if (!pid) return;
    if (isWindows) {
        const result = spawnSync("taskkill", ["/PID", String(pid), "/T", "/F"], {
            stdio: "ignore",
            windowsHide: true,
            timeout: 60000,
        });
        if (result.error) {
            // taskkill itself hung or is missing: at least terminate the root.
            try {
                process.kill(pid, "SIGKILL");
            } catch {
                // Already gone.
            }
        }
        return;
    }
    for (const target of [-pid, pid]) {
        try {
            process.kill(target, "SIGKILL");
        } catch {
            // Already gone.
        }
    }
}

/**
 * Sends SIGTERM to a POSIX process group, waits `graceMs`, then SIGKILLs the group (which also
 * reaches descendants after the leader exited); kills the tree at once on Windows.
 */
export async function terminateTree(child, graceMs = 3000) {
    if (!child || child.pid === undefined) return;
    const alive = () => child.exitCode === null && child.signalCode === null;
    if (isWindows) {
        if (alive()) killTree(child.pid);
        return;
    }
    if (alive()) {
        try {
            process.kill(-child.pid, "SIGTERM");
        } catch {
            // Already gone.
        }
        await waitForExit(child, graceMs);
    }
    try {
        process.kill(-child.pid, "SIGKILL");
    } catch {
        // Group already gone.
    }
    if (alive()) {
        try {
            process.kill(child.pid, "SIGKILL");
        } catch {
            // Already gone.
        }
    }
}

/** Resolves true when `child` exits within `ms`, false otherwise. */
export function waitForExit(child, ms) {
    return new Promise((resolve) => {
        if (child.exitCode !== null || child.signalCode !== null) return resolve(true);
        const timer = setTimeout(() => resolve(false), ms);
        child.once("exit", () => {
            clearTimeout(timer);
            resolve(true);
        });
    });
}

function windowsProcessTable() {
    // Get-CimInstance is the only built-in source of parent PIDs; it can be slow on a busy
    // machine, so the runner calls this only when it has evidence of a leftover process.
    const script =
        "Get-CimInstance Win32_Process -Property ProcessId,ParentProcessId,CreationDate,Name | ForEach-Object { " +
        "$c = if ($_.CreationDate) { $_.CreationDate.ToUniversalTime().ToString('o') } else { '' }; " +
        "'{0}|{1}|{2}|{3}' -f $_.ProcessId, $_.ParentProcessId, $c, $_.Name }";
    const out = spawnSync("powershell.exe", ["-NoProfile", "-NonInteractive", "-Command", script], {
        encoding: "utf8",
        windowsHide: true,
        timeout: 120000,
    });
    if (out.status !== 0 || !out.stdout) return undefined;
    return out.stdout
        .split(/\r?\n/)
        .filter(Boolean)
        .map((line) => {
            const [pid, ppid, created, name] = line.split("|");
            return { pid: Number(pid), ppid: Number(ppid), created: created ? Date.parse(created) : NaN, name };
        });
}

function linuxProcessesWithMarker(marker) {
    const hits = [];
    let entries = [];
    try {
        entries = fs.readdirSync("/proc").filter((d) => /^\d+$/.test(d));
    } catch {
        return hits;
    }
    for (const d of entries) {
        const pid = Number(d);
        if (pid === process.pid) continue;
        try {
            if (fs.readFileSync(`/proc/${d}/environ`).includes(marker)) {
                let name = "";
                try {
                    name = fs.readFileSync(`/proc/${d}/comm`, "utf8").trim();
                } catch {
                    // Exited meanwhile.
                }
                hits.push({ pid, name });
            }
        } catch {
            // Not ours, or exited meanwhile.
        }
    }
    return hits;
}

function macProcessesWithMarker(marker) {
    const out = spawnSync("ps", ["-axwwE", "-o", "pid=", "-o", "command="], { encoding: "utf8", timeout: 30000 });
    if (out.status !== 0 || !out.stdout) return [];
    return out.stdout
        .split("\n")
        .filter((line) => line.includes(marker))
        .map((line) => {
            const m = /^\s*(\d+)\s+(\S+)/.exec(line);
            return m ? { pid: Number(m[1]), name: path.basename(m[2]) } : undefined;
        })
        .filter((p) => p && p.pid !== process.pid);
}

/**
 * Finds and kills processes left behind by a finished client. Windows walks the recorded parent
 * chain from `rootPid` (only processes created after `startedAtMs`); this is slow on a busy
 * machine, so call it only when something points at a leftover. POSIX kills the client's process
 * group and every process whose environment carries `marker`, which is cheap.
 * Returns {killed: [{pid, name}], error?: string}.
 */
export function sweepLeftovers({ rootPid, startedAtMs, marker }) {
    const killed = [];
    if (isWindows) {
        const table = windowsProcessTable();
        if (!table) return { killed, error: "could not list processes (powershell Get-CimInstance failed or timed out)" };
        const tree = new Set([rootPid]);
        let grew = true;
        while (grew) {
            grew = false;
            for (const p of table) {
                if (!tree.has(p.pid) && tree.has(p.ppid) && p.created >= startedAtMs - 5000) {
                    tree.add(p.pid);
                    grew = true;
                }
            }
        }
        tree.delete(rootPid);
        for (const p of table.filter((x) => tree.has(x.pid))) {
            spawnSync("taskkill", ["/PID", String(p.pid), "/F"], { stdio: "ignore", windowsHide: true, timeout: 60000 });
            killed.push({ pid: p.pid, name: p.name });
        }
        return { killed };
    }
    const marked = process.platform === "linux" ? linuxProcessesWithMarker(marker) : macProcessesWithMarker(marker);
    for (const p of marked) {
        try {
            process.kill(p.pid, "SIGKILL");
            killed.push(p);
        } catch {
            // Exited meanwhile.
        }
    }
    try {
        // Anything else still in the client's process group (scanned first so leftovers are reported).
        process.kill(-rootPid, "SIGKILL");
    } catch {
        // Group already gone.
    }
    return { killed };
}

/** Keeps the last `max` lines of a stream and counts the rest. */
export class LineTail {
    constructor(max = 400) {
        this.max = max;
        this.lines = [];
        this.dropped = 0;
    }

    push(line) {
        this.lines.push(line);
        if (this.lines.length > this.max) {
            this.lines.shift();
            this.dropped++;
        }
    }

    tail(n) {
        const lines = this.lines.slice(-n);
        const hidden = this.dropped + this.lines.length - lines.length;
        return hidden > 0 ? [`... (${hidden} earlier lines omitted)`, ...lines] : lines;
    }
}

/** Calls `onLine(line)` for every complete line of `stream` (UTF-8, CR stripped). */
export function forEachLine(stream, onLine) {
    let buffered = "";
    stream.setEncoding("utf8");
    stream.on("data", (chunk) => {
        buffered += chunk;
        let newline;
        while ((newline = buffered.indexOf("\n")) >= 0) {
            onLine(buffered.slice(0, newline).replace(/\r$/, ""));
            buffered = buffered.slice(newline + 1);
        }
    });
    stream.on("end", () => {
        if (buffered) onLine(buffered.replace(/\r$/, ""));
        buffered = "";
    });
}
