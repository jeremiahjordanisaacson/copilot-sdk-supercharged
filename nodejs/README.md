# Copilot SDK for Node.js/TypeScript

TypeScript SDK for programmatic control of GitHub Copilot CLI via JSON-RPC.

## Prerequisites

To use the SDK, you'll need:

- Node.js ^20.19.0 or >=22.12.0

The SDK uses an optional `@microsoft/copilot-sdk-<platform>` package containing the
Copilot CLI runtime for the host platform. These packages contain the verified
runtime artifacts for that SDK release, so
starting the SDK performs no runtime download. Set `COPILOT_CLI_PATH` to use an
existing installation instead.

The checked-in `copilotCliVersion` in `package.json` and compiled metadata in
`src/cliVersion.ts` use a development placeholder. The public SDK snapshot
replaces both with the CLI version published for that snapshot.

## Installation

```bash
npm install copilot-sdk-supercharged
```

## Model provider metadata

`client.listModels()` and `client.rpc.models.list()` preserve the runtime's optional
`provider` reference on each model: `{ id, kind, label }`. The existing `Model`
and `ModelProviderRef` types are available from the package root.
Native kinds remain `copilot` and `loki`; `id` is opaque and `label` is display text.
Configured BYOK and older, unattributed rows omit `provider`; do not infer Copilot
branding from a model ID or fill it from the active account. This metadata identifies
the model source, not the agent harness, an account, or a new routing/selection API.

## Network callbacks (experimental)

Provide `network` in `CopilotClientOptions` when the SDK host should take over parts of the runtime's networking, for example when the runtime runs in WSL or a container and should use VS Code's proxy settings, proxy credentials and the host's Kerberos tickets. Registration happens during `start()`, before sessions can be created. Without this option, or for a callback you leave out, the runtime handles that part itself.

- `resolveProxy({ url }, signal)` decides the proxies for every request the runtime would otherwise route by ambient proxy settings: proxy environment variables, `NO_PROXY` and operating-system proxy settings are not consulted unless it returns `undefined`. `url` is the request target as a PAC script sees it: without credentials or fragment, and for `https` and `wss` also without path and query. Return a PAC-style list such as `PROXY proxy.example:8080; HTTPS proxy.example:443; DIRECT` (the format of Electron's `session.resolveProxy`); return `DIRECT` for a direct connection, or `undefined` to let the runtime resolve the proxy itself, as if no callback were registered. Entry types the runtime doesn't support, such as SOCKS and QUIC, are skipped. If the callback fails, the request fails rather than connecting directly. Requests to loopback targets, and requests with an explicitly configured proxy, never consult it. The runtime caches answers, including `undefined`, for 5 seconds and waits at most 10 seconds for the callback.
- `authenticateNegotiate({ spn }, signal)` supplies the Kerberos token for a proxy's Negotiate challenge instead of the runtime's native credential lookup. `spn` is a service principal in the platform-independent `service/host[@REALM]` form; validate it before issuing credentials. Return a fresh base64 SPNEGO token without the `Negotiate ` prefix, or `undefined` when credentials are unavailable, which fails the request unless the proxy also offers Basic and `authenticateBasic` supplies credentials. The runtime waits at most 30 seconds for the callback (less when the request's own deadline is sooner). Tokens are not cached and must not be logged or persisted. The callback supplies the initial SPNEGO token only; exchanges requiring continuation tokens are not supported. Proxies chosen by `resolveProxy` are authenticated the same way.
- `authenticateBasic({ proxy, realm, previousRejected }, signal)` supplies the credentials for a proxy's Basic challenge on requests the runtime tunnels through the proxy (`https` and `wss`). `proxy` is the proxy as `http://host:port` or `https://host:port`; `realm` comes from the proxy, so treat it as untrusted text. Return `{ username, password }`, or `undefined` when credentials are unavailable, which fails the request with the proxy's challenge; an empty user name counts as unavailable, the user name must not contain a colon, neither the user name nor the password may contain control characters, and an omitted password means an empty one. The runtime remembers the answer for that proxy and uses it for later connections, until the proxy rejects it; then it calls again with `previousRejected` set, so return different credentials, for example by asking the user, or `undefined`. A later connection sends the answer without waiting for a challenge, unless the runtime may try Negotiate with that proxy first. A connection submits at most three sets of credentials. While a call is pending, other requests through that proxy wait for its answer. When a proxy offers both Negotiate and Basic, the runtime prefers Negotiate and answers with Basic when Negotiate is unavailable or the proxy rejects it. The runtime does not time the callback out: a request whose own deadline passes stops waiting, but the answer is still remembered. Credentials must not be logged or persisted.

Each callback's `signal` aborts when the runtime stops waiting (it cancels the request, for example after its timeout, or the connection closes); the SDK then stops awaiting the callback and ignores any later result.

By default the callbacks serve only requests made for sessions this client creates or resumes. With `scope: "runtime"` they also serve the runtime's shared traffic, such as catalog refreshes, telemetry and remote MCP server connections; only one connection at a time can hold that scope, so startup fails if another client holds it. The registration ends when the connection closes.

```ts
const client = new CopilotClient({
    mode: "coding-agent",
    network: {
        scope: "runtime",
        resolveProxy: async ({ url }) => session.resolveProxy(url),
        authenticateNegotiate: async ({ spn }, signal) => acquireToken(spn, signal),
        authenticateBasic: async ({ proxy, realm }, signal) =>
            promptForCredentials(proxy, realm, signal),
    },
});
```

## Runtime-supervised AHP host (experimental)

`startAhpHost()` requires `authentication`: `github`, or direct-only `none` / `custom`
(`requireIdentity` and a validator returning `{identity,expiresAt}` or `null`):

<!-- docs-validate: strict -->

```typescript
import { CopilotClient } from "copilot-sdk-supercharged";

await using client = new CopilotClient({ mode: "coding-agent" });
await client.start();
const host = await client.startAhpHost({
    localServer: {},
    authentication: { mode: "github" },
    onExit: (exit) => {
        if (exit.error) console.error(exit.error);
    },
});

// Connect an AHP client using host.url and host.token.
// Treat host.token as a secret; do not log it.

// Existing SDK sessions and AHP sessions share this runtime.
// Keep client alive while the listener is needed. Leaving this scope disposes
// client, and the runtime stops its listener without a separate host.dispose().
```

The runtime hosts the complete AHP server in-process; the SDK does not launch a
second runtime or relay the host's traffic. The host has its own SDK connection
and belongs to the client connection that started it. Explicit disposal,
connection loss, and runtime shutdown stop the listener and its hosting task
without deleting underlying sessions. Reconnecting does not reclaim a host.
The optional `onExit` callback reports exits at most once. If the owner connection
is lost, it reports that loss rather than claiming that listener cleanup was
acknowledged.
Call `const { sessions } = await host.listSessions()` to read the complete catalog
of live and dormant sessions advertised by the host. The method returns a
`HostListSessionsResult` containing `sessions`, not a session array directly.

`host.pid` is absent for in-process listeners. The optional field is retained
for separate host process IDs returned by legacy runtimes, never the runtime PID.
Use `dispose()` to stop the listener. `reason: "exited"` reports hosting-task
failure, not runtime process death, and `exitCode` is absent. Hosting no longer
provides process isolation from the runtime.

Select at least one transport explicitly: `localServer: {}` enables the local
listener, `githubEnvironment: { name: "My app", computeId: "stable-installation-id" }`
registers a Mission Control environment and enables remote WPS connections, and
both enables both transports. GitHub-only hosting opens no local listener;
`host.url` and `host.token` are undefined, while `host.environmentId` identifies
the environment. The application supplies a stable compute ID and configures
transports only at startup. Dispose and recreate the host to change them.

The runtime validates options inside `localServer` and applies their defaults:

- `hostname` defaults to `127.0.0.1`. Set it explicitly to request a non-loopback
  listener, such as `hostname: "0.0.0.0"`, and restrict network access appropriately.
- `port` defaults to `0`, which selects an available port.
- `requireConnectionToken` defaults to `true`. The runtime generates a random
  token unless you supply a nonempty `token`.
- Set `requireConnectionToken: false` to disable token authentication;
  `host.token` is then undefined. A supplied `token` cannot be combined with
  `requireConnectionToken: false`.

The listener follows the owning client's lifetime. Call `await host.dispose()`
only when you want to stop it earlier; `await using host` also supports a shorter
scope. Each disposal call forwards to the runtime, which owns idempotent cleanup.
The AHP transport remains owned by the host.
Set top-level `computeId` to reuse the same durable catalog for local and Mission
Control hosting; it must agree with `githubEnvironment.computeId` when both are
supplied. Omitted local-only identities are persisted by the runtime, not generated
by the SDK. Published sessions remain discoverable after hosting stops.

### Application-owned sessions

Supply `createSession` to materialize fresh AHP sessions in your application:

<!-- docs-validate: strict -->

```typescript
import { approveAll, CopilotClient, defineTool } from "copilot-sdk-supercharged";

await using client = new CopilotClient({ mode: "coding-agent" });
await using host = await client.startAhpHost({
    localServer: {},
    authentication: { mode: "github" },
    createSession: ({ config, signal }) => {
        signal.throwIfAborted();
        return client.createSession({
            ...config,
            permissions: {
                ...config.permissions,
                onRequest: approveAll,
            },
            systemMessage: { mode: "append", content: "Use the app's greeting tool." },
            tools: {
                ...config.tools?.definitions,
                definitions: [
                    defineTool("greeting", {
                        description: "Get the application's greeting",
                        parameters: { type: "object", properties: {} },
                        handler: () => "Hello from the application!",
                    }),
                ],
            },
        });
    },
    onSessionReleased: async (originalSession) => {
        // Optional: the app decides whether to disconnect, keep, or destroy it.
        await originalSession.disconnect();
    },
});
```

Preserve the supplied `config`, including its fresh session identity, workspace,
and selected host settings. Add your prompt and tools where the host has not
explicitly selected those settings; conflicting settings fail rather than
silently advertising configuration that was not applied. Return a normal session
created by this same client. The creation factory does not adopt an arbitrary existing
session or expose unrelated application sessions in the AHP catalog.

Only the session ID returns through ordinary SDK RPC. The host attaches to **that same
resident session**, adding its own callback/tool registrations without replacing
the application's prompt, tool filters, hooks, or tools. Application tool functions
continue running in the app while their results stream through the existing AHP
projector. No second application connection or function serialization is involved.

The SDK retains the original returned object until participation ends and invokes
`onSessionReleased` at most once per handoff, including attach failure, hosting-task exit,
and owner disconnection. The SDK never automatically disconnects or destroys the
app object. The creation callback receives an abort signal; materialization
is bounded to 30 seconds and cancellation also releases objects returned late.
Graceful host disposal waits for AHP detach before reporting release. Omitting
`createSession` preserves copilotd-owned creation.

To restore durable application-owned sessions, also supply `resumeSession`.
It receives `{ sessionId, config, signal }` (`AhpSessionResumeRequest`).
Return the object from this client's `resumeSession(sessionId, { ...config,
onPermissionRequest, ... })`, restoring your tools, hooks, and handlers.
Alternatively, return a retained original session from this client when it
still matches the requested identity and workspace.
Only catalog entries marked as application-owned invoke this callback.
If the callback is missing, restoring such an entry fails instead of falling
back to host-owned creation.
Currently resident published sessions attach directly, without invoking it or replacing
their current registrations. Dormant published application sessions require this
resume callback to restore their tools and handlers. Resumed sessions follow the same original-object
retention, cancellation, late-result release, and `onSessionReleased` rules.

The `copilotd-hosting` library runs inside the runtime provider.
Development integrations require a
source-built launcher and provider (`COPILOT_RUNTIME_PROVIDER_LIB`). Older
runtimes without these RPC operations cannot start a host.

## Quick Start

<!-- docs-validate: strict -->

```typescript
import { CopilotClient, approveAll } from "copilot-sdk-supercharged";

// Create and start client
const client = new CopilotClient({ mode: "coding-agent" });
await client.start();

// approveAll is only valid when managed settings are disabled.
const session = await client.createSession({
    model: "gpt-5",
    permissions: {
        onRequest: approveAll,
    },
});

// Wait for the response using typed event handlers
const done = new Promise<void>((resolve) => {
    session.on("assistant.message", (event) => {
        console.log(event.data.content);
    });
    session.on("session.idle", () => {
        resolve();
    });
});

// Send a message and wait for completion
await session.send({ prompt: "What is 2+2?" });
await done;

// Clean up
await session.disconnect();
await client.stop();
```

Sessions also support `Symbol.asyncDispose` for use with [`await using`](https://github.com/tc39/proposal-explicit-resource-management) (TypeScript 5.2+ / Node.js 20+):

<!-- docs-validate: strict -->

```typescript
import { approveAll } from "copilot-sdk-supercharged";

await using session = await client.createSession({
    model: "gpt-5",
    permissions: {
        onRequest: approveAll,
    },
});
// session is automatically disconnected when leaving scope
```

When targeting MCP tools configured through `mcp.servers`, remember the runtime
tool name is `<server-key>-<tool-name>`. For `tools.availableTools` and
`tools.excludedTools`, prefer `new ToolSet().addMcp("<server-key>-<tool-name>")` or
the raw `mcp:<server-key>-<tool-name>` form. For `agents.definitions[].tools` and
`agents.default.excludedTools`, use `<server-key>-<tool-name>` directly.

## API Reference

### HTTP requests (experimental)

Use `client.rpc.fetch.create()` to allocate a handle. Call `fetch.send()` with a required `responseMode`:

- `"text"` returns HTTP metadata and complete UTF-8 text, with a default 1 MiB decoded body limit.
- `"stream"` returns headers immediately. Call `fetch.read()` for base64 chunks until `done`, or `fetch.cancel()` for headers only.
- `"file"` writes to `destinationPath` on the runtime host. It returns metadata, path, and size; an existing destination fails.

Streaming chunks cross JSON-RPC. Prefer file mode for large bodies. Stream and file modes have no default limit; `bodyLimitBytes` accepts zero.

All four methods are public to SDK clients, including extension connections. They do not require CLI admission.

Only the connection that creates a handle can use it. Use `fetch.cancel()` to cancel a pending request or abandon a stream.
Completed files survive cancellation and disconnect; the caller deletes them. Failures remove only incomplete request-created files. Remote clients cannot read host paths locally.
Optional credential contexts retain their original connection and credential authority. Public fetch access does not grant access to another caller's credentials.

The [runnable fetch example](examples/fetch.mjs) demonstrates all modes, file survival after disconnect, and caller cleanup against a local fixture.

Import `FetchSendParams`, `FetchSendResult`, `FetchTransportErrorData`, `FetchFileErrorData`, and `CredentialContextErrorData` from `copilot-sdk-supercharged`.

### CopilotClient

#### Constructor

```typescript
new CopilotClient(options: CopilotClientOptions)
```

**Options:**

- `runtime?: RuntimeConnection` - How to connect to the Copilot runtime. Construct via the factory functions on `RuntimeConnection`:
    - `RuntimeConnection.forDefault({ baseDirectory?, sessionIdleTimeoutSeconds? })` — synchronously resolve the deployment default at call time, honoring `COPILOT_SDK_DEFAULT_CONNECTION` (`stdio` or `inprocess`, case-insensitive; empty uses in-process).
    - `RuntimeConnection.forSpawnedStdio({ path?, args?, env?, workingDirectory?, baseDirectory?, sessionIdleTimeoutSeconds? })` — spawn the runtime and communicate over its stdin/stdout.
    - `RuntimeConnection.forSpawnedTcp({ port?, connectionToken?, path?, args?, env?, workingDirectory?, baseDirectory?, sessionIdleTimeoutSeconds? })` — spawn the runtime as a TCP server.
    - `RuntimeConnection.forTcp(host, port, { connectionToken? })` — connect to an already-running runtime (mutually exclusive with `github.token`/`github.useLoggedInUser`). There is no top-level `cliUrl` shortcut; use this factory for plaintext TCP connections.
    - `RuntimeConnection.forInProcess({ baseDirectory?, sessionIdleTimeoutSeconds?, runOnUiThread? })` — host the runtime in-process over its native C ABI (FFI). Typed `observability.telemetry` is host-scoped; process `env` and `workingDirectory` are unsupported. Configure working directories per session.
    - Only spawned transports accept `env` and `workingDirectory`; `env` replaces inheritance (`{}` clears it). Owned transports accept `baseDirectory` and `sessionIdleTimeoutSeconds`.
    - Managed child-process connections materialize the bundled `copilot-runtime` and adjacent `runtime.node`, then launch the wrapper by default. An explicit connection `path` or `COPILOT_CLI_PATH` overrides the bundled runtime.
- `mode: "empty" | "coding-agent"` - Required defaulting strategy. Use `"empty"` for multi-user server mode or explicitly select `"coding-agent"` for CLI-like behavior.
- `runtime.workingDirectory?: string` - Working directory for the runtime process (default: current process cwd).
- `runtime.baseDirectory?: string` - Base directory for Copilot data (session state, config, etc.). Sets `COPILOT_HOME` on the spawned runtime. When not set, the runtime defaults to `~/.copilot`. Available only on owned runtime connections, not `RuntimeConnection.forTcp`.
- `extensions.launchProvider?: ExtensionLaunchProvider` - Experimental connection-level resolver for extension launch profiles. The client installs the reverse-RPC handler and registers the provider during startup before sessions can be created.
- `installations.confirmationHandler?: InstallationConfirmationHandler` - Experimental connection-global human review for `installations.confirm`. Receives the typed request and independent request/connection cancellation signals, and returns an explicit decision. Does not enable installation capabilities.
- `observability.logLevel?: "none" | "error" | "warning" | "info" | "debug" | "all"` - Log level. When omitted, the runtime uses its own default (currently `"info"`).
- `runtime.env?: Record<string, string | undefined>` - Environment variables for the runtime process. When omitted, inherits `process.env`.

    Set `COPILOT_TELEMETRY_DISABLED=true` before startup to disable Copilot-owned
    GitHub and Entra authentication telemetry process-wide, including sessionless
    events. Authentication, SDK `github.onTelemetry` forwarding, and user-configured
    OpenTelemetry remain unchanged. The value must be exactly `"true"`; restart
    the process to change it. With `RuntimeConnection.forInProcess()`, set the host
    process environment. `github.telemetryEnabled: false`
    affects only the session pipeline. The existing native-runtime-only
    `COPILOT_GITHUB_TELEMETRY_DISABLED=true` remains GitHub-only; the Node CLI host
    uses the general variable or `--disable-client-telemetry` instead.

- `github.token?: string` - GitHub token for authentication. When provided, takes priority over other auth methods.
- `github.useLoggedInUser?: boolean` - Whether to use logged-in user for authentication (default: true, but false when `github.token` is provided). Cannot be used with `RuntimeConnection.forTcp`.
- `models.onListModels?: () => Promise<Model[]> | Model[]` - Optional model-list provider, useful when using a custom provider.
- `observability.telemetry?: TelemetryConfig` - OpenTelemetry configuration for the runtime process. Providing this object enables telemetry — no separate flag needed. See [Telemetry](#telemetry) below.
- `observability.onGetTraceContext?: TraceContextProvider` - Advanced: callback for linking your application's own OpenTelemetry spans into the same distributed trace as the runtime's spans. Not needed for normal telemetry collection. See [Telemetry](#telemetry) below.
- `sessionFs?: SessionFsConfig` - Custom session filesystem provider.

For a custom provider to serve images to the `view` tool, declare
`sessionFs.capabilities.binary: true` and implement
`readFileBytes(path): Promise<Uint8Array>` and
`writeFileBytes(path, content: Uint8Array, mode?: number): Promise<void>` on each session's provider. The
adapter transmits exact bytes as standard base64; text-only providers still
support text operations, but image reads fail rather than falling back to the
runtime machine's filesystem. A missing binary implementation is rejected
when a session is created.

Binary reads and writes are limited to 50,330,880 raw bytes (approximately 48 MiB);
larger results return a filesystem error before encoding or decoding.

- `runtime.sessionIdleTimeoutSeconds?: number` - Server-wide idle timeout for sessions in seconds. Available only on owned runtime connections, not `RuntimeConnection.forTcp`.

#### Installation confirmation (experimental)

All six SDKs (Node.js, Python, Go, .NET, Java and Rust) provide this receiver with the
same semantics: each review gets one cancellation token, concurrent reviews are
independent, and a decision returned after cancellation is never sent. Without a
configured handler, an `installations.confirm` request is refused, which the
runtime treats as no consent.

The installation confirmation handler receives the generated
`InstallationConfirmationRequest` and a `CancellationToken`. Match `operationId`
and `policySessionId` against the exact original action on this connection
before presenting the complete review. Refuse unknown operations or incomplete
reviews; missing legacy session metadata is not permission to use the current
session. Return `"confirm"`, `"decline"` or `"cancel"` only after an explicit
human decision. The SDK echoes the original challenge and fingerprint.

Concurrent reviews remain independent. The token is cancelled when the runtime
retires the request, including runtime-enforced expiry, or when the original
connection closes. Observe it to close pending UI. Late handler results cannot
approve a retired request. This incoming signal does not cancel outbound
installation or OAuth RPCs, and dropping those promises is not cancellation.

Use `client.rpc.mcp.prepareInstall` before `applyInstall`: preparation returns an
inert runtime-issued `operationId` and original expiry. Register that ID with its
captured session on this exact client before applying. Removal uses
`planUninstall` then `applyUninstall`; the returned `operationId` identifies the
operation, while `planHandle` is the one-use removal input. Never interchange them.
Use `client.rpc.mcp.installations.list` and `recover` for owned inventory.
Inspect or cancel uncertain work through `status` and `cancel` on the original
connection and operation ID, without selecting a replacement session or replaying apply.

Owned OAuth similarly uses `session.rpc.mcp.oauth.prepareLogin` to obtain
`loginId` before browser, network or cached-reconnect work. Retain that ID with
the original session and `expectedInstallationId` for `login` and `cancelLogin`.
Prepare freezes reauthentication and display options. Cancelling an incoming
confirmation or abandoning a login promise is not a substitute for `cancelLogin`.
Manual MCP OAuth retains its direct `login` path.

A matching runtime contract and available owned-lifecycle support are required.
Capability negotiation does not promise availability; preserve typed refusals
instead of falling back to raw configuration writes. Generated presence and
transport tests do not establish a working installer, live OAuth or restart safety.

#### Methods

##### `start(): Promise<void>`

Start the runtime host and establish a connection.

##### `stop(): Promise<Error[]>`

Stop the server and close all sessions. Returns a list of any errors encountered during cleanup.
For an owned stdio runtime, closes stdin and waits up to 10 seconds for host cleanup
(including telemetry export) and process exit before falling back to termination.
This graceful-exit timeout is separate from the shutdown RPC and post-termination wait.

##### `forceStop(): Promise<void>`

Force stop the CLI server without graceful cleanup. Use when `stop()` takes too long.
Retained sessions are disconnected locally, and pending `sendAndWait()` calls reject
without waiting for `session.idle` or their response timeout.
Retirement releases session-owned tool, hook, auth/input, provider, workflow, canvas,
and transform registrations without changing caller-owned configuration. Late
registration and callback dispatch are rejected; callbacks already admitted may finish.

##### `createSession(config: CreateSessionOptions): Promise<CopilotSession>`

Create a new conversation session.

**Config:**

- `sessionId?: string` - Custom session ID.
- `model?: string` - Model to use ("gpt-5", "claude-sonnet-4.5", etc.). **Required when using custom provider.**
- `github.capi?: CapiSessionOptions` - Copilot API options. With `model: "auto"`, set `autoTier` to `"efficiency"`, `"balance"`, `"intelligence"`, or `"fast"` to choose a routing preference. `"fast"` is an integrator-only latency preset, not a first-party GitHub Copilot product preference. Requires a runtime with Auto tier support and V2 Auto routing. Omission preserves default behavior. See [Auto tier persistence](../docs/features/session-persistence.md#auto-tier-persistence) for resume semantics. For Copilot Fusion, use `model: "fusion"` and set `fusionTier` to `"standard"`, `"high"`, or `"max"`, like the CLI's `--model fusion --fusion-tier <tier>`; the `autoTier` values `"balance"`, `"hydrafusion"`, and `"hydrafusion-max"` that these replace are deprecated. See [Copilot Fusion names](../docs/features/session-persistence.md#copilot-fusion-names).
- `inference.reasoningEffort?: "low" | "medium" | "high" | "xhigh" | "max"` - Reasoning effort level for models that support it. Use `listModels()` to check which models support this option.
- `tools.definitions?: Tool[]` - Custom tools exposed to the CLI. Tools without `handler` are declaration-only and must be resolved via pending tool-call RPCs.
- `systemMessage?: SystemMessageConfig` - System message customization (see below)
- `state.infiniteSessions?: InfiniteSessionConfig` - Configure automatic context compaction (see below)
- `workingDirectory?: string` - Working directory for the session (default: runtime process cwd).
- `filesystem.trustWorkingDirectory?: "session" | "user"` - Grant trust to the canonical working directory during session creation. `"session"` trusts it only for this session; `"user"` persists trust for later sessions. Omit to leave trust unchanged. Not available on resume.
- `instructions.refreshCustomInstructions?: boolean` - Invalidates the process-wide custom-instruction discovery cache before creating this session, so instruction-file edits made in the same runtime are read again. Defaults to `false` (cache reuse). Other sessions in this runtime may observe updated instructions on later turns or discovery. This does not watch files or enable disabled instruction loading. Available on `CreateSessionOptions`, not `ResumeSessionOptions`.
- `state.enableCrossSessionStore?: boolean` - Enables the cross-session store for search and retrieval across sessions. When unset in `"coding-agent"` mode, the runtime default applies (enabled). In `"empty"` mode, defaults to disabled.
- `github.telemetryEnabled?: boolean` - Disables internal session telemetry only when set to `false`. Omission or `true` enables it for eligible GitHub-authenticated sessions, including custom-provider (BYOK) sessions. Host and account policies still control uploads; this is separate from OpenTelemetry configuration.
- `github.tokenProvider?: GitHubTokenProvider` - Acquires rotating, session-scoped GitHub tokens. Token results require an `expiresIn` value in seconds remaining when the callback completes, of which more than one hour must still remain after the runtime validates the token; production tokens typically last eight hours. Cannot be combined with `github.token`.
- `inference.providers?: NamedProviderConfig[]` - Custom API provider configuration (BYOK - Bring Your Own Key). See [Custom Providers](#custom-providers) section.
- `permissions.onRequest?: PermissionHandler` - Optional handler called before each tool execution to approve or deny it. When omitted, permission requests are emitted as events and left pending for manual resolution. `approveAll` approves requests when managed settings are disabled and throws when `github.fetchManagedSettings` is true. Custom handlers can inspect `managedApprovalRequired` for human-facing confirmation logic. See [Permission Handling](#permission-handling) section.
- `interaction.onUserInputRequest?: UserInputHandler` - Handler for legacy question-and-answer requests from the agent. Enables the legacy `ask_user` tool. See [User Input Requests](#user-input-requests) section.
- `interaction.onShellAuthenticationRequest?: ShellAuthenticationHandler` - Handler for passwords and other answers that shell commands run by the agent ask for, such as `sudo -A`, `ssh`, and `git` over HTTPS. The answer goes only to the program that asked; the model never sees it. Without a handler, those commands fail as they do without a terminal. See [Shell password prompts](../docs/features/shell-password-prompts.md).
- `interaction.askUserVariant?: "legacy" | "elicitation"` - Selects the model-facing `ask_user` tool shape when creating or cold-resuming a session. Defaults to `"legacy"`; use `"elicitation"` with `interaction.onElicitationRequest`.
- `github.interactiveUser?: boolean` - Declares that a person types this session's messages, as in an editor chat panel. Enables the runtime's user-message analysis telemetry for user-authored messages; automated messages stay excluded. Defaults to `false`. Ignored for cloud sessions. Re-supply it when cold-resuming a session; it is ignored when resuming a session that is already active.
- `permissions.mode?: PermissionMode` - Applies `"manual"`, `"assisted"`, or `"allow-all"` before the session's first turn: before `createSession` returns, and before a resume continues pending work. Uses the same checks as `session.rpc.permissions.setMode`; `session.permissionModeResult` reports whether it was applied and the authoritative mode. Not supported for cloud sessions.
- `interaction.onElicitationRequest?: ElicitationHandler` - Handler for elicitation requests dispatched by the server. Enables this client to present form-based UI dialogs on behalf of the agent or other session participants. See [Elicitation Requests](#elicitation-requests) section.
- `hooks.handlers?: SessionHooks` - Hook handlers for session lifecycle events. See [Session Hooks](#session-hooks) section.
- `skills.provider?: SkillProvider` - **Experimental.** Serves skills from host storage instead of skill directories. Not persisted; pass it again on resume. See [Skill providers](#skill-providers-experimental).

<!-- docs-validate: strict -->
<!-- docs-validate: hidden -->

```typescript
declare function acquireTokenForHost(host: string): Promise<string>;

const session = await client.createSession({
    github: {
        tokenProvider: async ({ host }) => ({
            kind: "token",
            accessToken: await acquireTokenForHost(host),
            expiresIn: 8 * 60 * 60,
        }),
    },
});
```

<!-- /docs-validate: hidden -->

```typescript
const session = await client.createSession({
    github: {
        tokenProvider: async ({ host }) => ({
            kind: "token",
            accessToken: await acquireTokenForHost(host),
            expiresIn: 8 * 60 * 60,
        }),
    },
});
```

Initial acquisition runs during session creation or resume. Cancellation, provider errors, and invalid token responses reject that operation instead of falling back to ambient authentication. Idle sessions refresh only before their next credential-consuming operation; there is no background refresh timer.

##### `resumeSession(sessionId: string, config: ResumeSessionOptions): Promise<CopilotSession>`

Both create and resume accept experimental `execution.autopilot: AutopilotOptions`, and
`session.rpc.options.update({ execution: { autopilot: ... } })` patches the same policy.
`continuationEnabled` controls runtime-owned continuation, not the session mode;
it defaults to `true`. `maxContinues` limits continuations outside an active
objective: a non-negative integer, default five, with zero allowing none.
Updates and warm resumes preserve
omitted fields; `{}` changes nothing. The policy is not persisted, so re-supply
it on cold resume. Pause state, prompt overrides, and no-progress detection are
internal runtime controls, not SDK options.

Resume an existing session. Returns the session with `workspacePath` populated if infinite sessions were enabled.
`allowTranscriptRecovery` controls whether the runtime may repair a damaged transcript during
resume. It defaults to `true` in all modes; set it to `false` to reject recovery.
When repair occurs, inspect `session.transcriptRecovery` for the planned backup path,
invalid line numbers, and whether `session.start` was moved. The backup
is written when the repaired transcript is next appended, not during resume. Disabling recovery
still permits adding a missing newline after an intact final record; it rejects torn tails.

##### `ping(message?: string): Promise<{ message: string; timestamp: string }>`

Ping the server to check connectivity.

##### `listSessions(filter?: SessionListFilter): Promise<SessionMetadata[]>`

List all available sessions. Optionally filter by working directory context.

**SessionMetadata:**

- `sessionId: string` - Unique session identifier
- `startTime: Date` - When the session was created
- `modifiedTime: Date` - When the session was last modified
- `summary?: string` - Optional session summary
- `isRemote: boolean` - Whether the session is remote
- `context?: SessionContext` - Working directory context from session creation
- `clientName?: string` - Client that created the session (for example `github/cli`)
- `lastClientName?: string` - Client that most recently ran the session: the client that created it, or a client that resumed it and then ran it. Resuming a session only to observe it does not change it. Omitted when unknown, such as for sessions persisted before this field existed.

**SessionContext:**

- `cwd: string` - Working directory where the session was created
- `gitRoot?: string` - Git repository root (if in a git repo)
- `repository?: string` - GitHub repository in "owner/repo" format
- `branch?: string` - Current git branch

##### `deleteSession(sessionId: string): Promise<void>`

Delete a session and its data from disk.

##### `getForegroundSessionId(): Promise<string | undefined>`

Get the ID of the session currently displayed in the TUI. Only available when connecting to a server running in TUI+server mode (`--ui-server`).

##### `setForegroundSessionId(sessionId: string): Promise<void>`

Request the TUI to switch to displaying the specified session. Only available in TUI+server mode.

##### `onLifecycle(eventType: SessionLifecycleEventType, handler): () => void`

Subscribe to a specific session lifecycle event type. Returns an unsubscribe function.

<!-- docs-validate: strict -->

```typescript
const unsubscribe = client.onLifecycle("session.foreground", (event) => {
    console.log(`Session ${event.sessionId} is now in foreground`);
});
```

##### `onLifecycle(handler: SessionLifecycleHandler): () => void`

Subscribe to all session lifecycle events. Returns an unsubscribe function.

<!-- docs-validate: strict -->

```typescript
const unsubscribe = client.onLifecycle((event) => {
    console.log(`${event.type}: ${event.sessionId}`);
});
```

**Lifecycle Event Types:**

- `session.created` - A new session was created
- `session.deleted` - A session was deleted
- `session.updated` - A session was updated (e.g., new messages)
- `session.foreground` - A session became the foreground session in TUI
- `session.background` - A session is no longer the foreground session

---

### CopilotSession

Represents a single conversation session.

#### Properties

##### `sessionId: string`

The unique identifier for this session.

##### `workspacePath?: string`

Path to the session workspace directory when infinite sessions are enabled. Contains `checkpoints/`, `plan.md`, and `files/` subdirectories. Undefined if infinite sessions are disabled.

#### Methods

##### `send(options: MessageOptions): Promise<string>`

Send a message to the session. Returns immediately after the message is queued; use event handlers or `sendAndWait()` to wait for completion.

**Options:**

- `prompt: string` - The message/prompt to send
- `source?: MessageSource` - `"user"`, `"system"`, `` `agent-${string}` ``, or `` `automation-${string}` `` provenance; omitted by default. An automation turn defines the session's task like a user message but carries no human authority; see [Message provenance](../docs/features/steering-and-queueing.md#message-provenance).
- `attachments?: Array<{type, path, displayName}>` - File attachments
- `mode?: "enqueue" | "immediate"` - Delivery mode
- `clientTurnId?: string` - Opaque turn ID the runtime adds to MCP `tools/call` requests in this turn as `_meta["com.github.copilot/turnId"]` and echoes on this message's `user.message` event as `clientTurnId` (see [Tool call and turn IDs in `_meta`](../docs/hooks/pre-mcp-tool-call.md#tool-call-and-turn-ids-in-_meta))

Returns the message ID.

Use `source: "system"` for automated messages from your application:

<!-- docs-validate: strict -->
<!-- docs-validate: hidden -->

```typescript
import type { CopilotSession } from "copilot-sdk-supercharged";

declare const session: CopilotSession;

await session.send({ prompt: "Context updated", source: "system" });
```

<!-- /docs-validate: hidden -->

```typescript
await session.send({ prompt: "Context updated", source: "system" });
```

For a message from another agent, use its trusted sender ID:

<!-- docs-validate: strict -->
<!-- docs-validate: hidden -->

```typescript
import type { CopilotSession } from "copilot-sdk-supercharged";

declare const session: CopilotSession;

await session.send({ prompt: "Review complete", source: "agent-reviewer-id" });
```

<!-- /docs-validate: hidden -->

```typescript
await session.send({ prompt: "Review complete", source: "agent-reviewer-id" });
```

Source is independent of delivery mode. Leaving it unset preserves the existing human-message payload; it does not set billing flags or use the notification API.

##### `sendAndWait(options: MessageOptions, timeout?: number): Promise<AssistantMessageEvent | undefined>`

Send a message and wait for its request-owned response completion.
Remote sessions retain the legacy non-Autopilot `session.idle` or correlated
`session.autopilot_stopped` wait. Autopilot completion does not wait for or stop
attached shells. Neither `assistant.idle` nor `session.task_complete` alone
completes the wait.
Sub-agent events are still delivered to listeners, but do not complete the wait or supply its reply.

**Options:**

- `prompt: string` - The message/prompt to send
- `source?: MessageSource` - Same optional provenance as `send`
- `attachments?: Array<{type, path, displayName}>` - File attachments
- `mode?: "enqueue" | "immediate"` - Delivery mode
- `clientTurnId?: string` - Same optional turn ID as `send`
- `timeout?: number` - Optional timeout in milliseconds

Returns the final assistant message event, or undefined if none was received.

##### Structured output (preview)

Requires a runtime build with `responseFormat` and `originatingMessageId` support.
Pass a raw JSON Schema or a Zod schema as `responseSchema` to `send` or
`sendAndWait`. As with custom tool parameters, the SDK converts Zod schemas to
JSON Schema before sending them:

<!-- docs-validate: strict -->
<!-- docs-validate: hidden -->

```typescript
import type { CopilotSession } from "copilot-sdk-supercharged";

declare const session: CopilotSession;

import { z } from "zod";

const answerSchema = z.object({ answer: z.number() });
const message = await session.sendAndWait({
    prompt: "What is 19 + 23?",
    responseSchema: answerSchema,
});
console.log(message?.data.content); // JSON text
```

<!-- /docs-validate: hidden -->

```typescript
import { z } from "zod";

const answerSchema = z.object({ answer: z.number() });
const message = await session.sendAndWait({
    prompt: "What is 19 + 23?",
    responseSchema: answerSchema,
});
console.log(message?.data.content); // JSON text
```

For a typed result, pass the Zod schema as the **second argument** instead:

<!-- docs-validate: strict -->
<!-- docs-validate: hidden -->

```typescript
import type { CopilotSession } from "copilot-sdk-supercharged";

declare const session: CopilotSession;
import { z } from "zod";

const answerSchema = z.object({ answer: z.number() });

const answer = await session.sendAndWait("What is 19 + 23?", answerSchema);
console.log(answer.answer); // number; TResult is inferred from answerSchema
```

<!-- /docs-validate: hidden -->

```typescript
const answer = await session.sendAndWait("What is 19 + 23?", answerSchema);
console.log(answer.answer); // number; TResult is inferred from answerSchema
```

`sendAndWait<TResult>(options, schema, timeout?)` generates the JSON Schema from
the schema value, parses the final JSON, and validates it with the schema's
`parse` method. TypeScript cannot derive a runtime schema from an erased type
parameter alone. Invalid JSON, a schema mismatch, or a completed run without a
matching assistant message throws. Do not also set `options.responseSchema` when
using the typed overload.

The schema belongs to the submitted run, including its tool-call iterations.
Internally generated stop-hook corrections retain the schema and originating
message ID, so the wait returns the corrected answer. Independent subsequent
sends do not inherit it. Ordinary immediate steering inherits the active schema
and originating message ID, even when it arrives too late for the current model
request and is promoted into a follow-up run. Specifying a schema with
`mode: "immediate"` is rejected, even while idle.
Provider schema restrictions still apply, and schemas are not rewritten. Strict
OpenAI output needs an object root with every property listed in `required`.
Zod leaves `.optional()` properties out of `required`, so use `.nullable()` for a
field the model may leave empty.
The generated `session.rpc.send` and `session.rpc.sendMessages` wrappers expose
the full `responseFormat` contract when you need to set its name, description,
or strict option rather than using the convenience defaults (`name: "response"`,
`strict: true`).
Each batch starts one run: the final returned message ID is its origin, preceding
messages are context, and an empty batch has no origin. An immediate batch
steers the active run instead and retains its origin.
The schema is not a persisted session default: autonomous resume-pending work
after a restart does not restore it. A terminal tool that clears context ends
the old run; its fresh seed does not inherit the schema or origin. Such a run
can finish without a structured result, in which case the typed wait throws.
After a successful terminal tool, the runtime disables tools while the model
produces the structured result. Stop-hook corrections remain supported.
Remote sessions and known HydraFusion routes reject response formats before
admission. Schemas larger than 32 MiB when JSON-encoded are also rejected before
admission, using the runtime's existing request-size ceiling. This does not
guarantee the schema plus conversation and tools fits the provider's budget.

Structured and unformatted waits return their request's root-agent response when
its execution completes. Remote sessions retain event-based completion, selecting
the response and Autopilot terminal by originating request ID. Automatic
continuation messages do not change ownership. Child-agent events cannot supply
the result. Legacy errors without an ID cannot provide concurrent request-error
isolation.
`turnId` identifies an individual model/tool iteration, not the whole
run; telemetry interaction IDs are not unique run identifiers.

For event-driven consumption with `send`, subscribe before sending and collect
root `assistant.message` events whose `data.originatingMessageId` matches the ID
returned by `send`; events may arrive before that acknowledgement. Wait for
non-autopilot `session.idle`, or the matching `session.autopilot_stopped`, then
parse the last matching message without tool requests.
An earlier response may be superseded by a stop-hook correction. Handle
`session.error` and aborted idle events rather than returning a partial result.

Streaming still delivers ordinary text events, including intermediate messages
and tool calls. Only the final selected message is parsed by the typed overload;
not every event is necessarily a complete schema-conforming JSON document.
Provider errors, refusals, cancellation, truncation, session errors, and timeouts
can prevent a typed result. A timeout stops waiting, not the runtime's work.
Use a model and endpoint that support native structured output. An API-compatible
gateway may ignore format fields even when it accepts the request; for example,
the Claude Chat-completions compatibility route is not equivalent to Anthropic's
native `output_config.format` endpoint.

##### `on(eventType: string, handler: TypedSessionEventHandler): () => void`

Subscribe to a specific event type. The handler receives properly typed events.

<!-- docs-validate: strict -->
<!-- docs-validate: hidden -->

```typescript
import type { CopilotSession } from "copilot-sdk-supercharged";

declare const session: CopilotSession;

// Listen for specific event types with full type inference
session.on("assistant.message", (event) => {
    console.log(event.data.content); // TypeScript knows about event.data.content
});

session.on("session.idle", () => {
    console.log("Session is idle");
});

// Listen to streaming events
session.on("assistant.message_delta", (event) => {
    process.stdout.write(event.data.deltaContent);
});
```

<!-- /docs-validate: hidden -->

```typescript
// Listen for specific event types with full type inference
session.on("assistant.message", (event) => {
    console.log(event.data.content); // TypeScript knows about event.data.content
});

session.on("session.idle", () => {
    console.log("Session is idle");
});

// Listen to streaming events
session.on("assistant.message_delta", (event) => {
    process.stdout.write(event.data.deltaContent);
});
```

##### `on(handler: SessionEventHandler): () => void`

Subscribe to all session events. Returns an unsubscribe function.

<!-- docs-validate: strict -->
<!-- docs-validate: hidden -->

```typescript
import type { CopilotSession } from "copilot-sdk-supercharged";

declare const session: CopilotSession;

const unsubscribe = session.on((event) => {
    // Handle any event type
    console.log(event.type, event);
});

// Later...
unsubscribe();
```

<!-- /docs-validate: hidden -->

```typescript
const unsubscribe = session.on((event) => {
    // Handle any event type
    console.log(event.type, event);
});

// Later...
unsubscribe();
```

##### `setModel(model: string, options?): Promise<void>`

Change the model for this session. The new model takes effect for the next message; conversation history is preserved.

**Options:**

- `inference.reasoningEffort?: string` - Reasoning effort level
- `autoTier?: AutoTier | null` - Auto routing preference to stage together with selecting `auto`. Pass `null` to return to the provider's default Auto routing; omit it to leave the current preference unchanged.
- `fusionTier?: FusionTier` - Copilot Fusion tier (`"standard"`, `"high"`, or `"max"`) to stage together with selecting `fusion` or `auto`, for example `setModel("fusion", { fusionTier: "high" })`. Cannot be combined with `autoTier`.

##### `setAutoTier(autoTier: AutoTier | null): Promise<ModelSwitchAutoTierResult>`

Change the Auto routing preference without changing the selected model. Pass `null` to return to the provider's default Auto routing.

The runtime does not apply the preference immediately. It records the request and commits it only when a later user turn using the `auto` model successfully obtains a usable model from the provider, so a `pending` status confirms acceptance rather than effect. Only the most recent request survives.

Watch for the outcome through the `session.model_change` event on success or the ephemeral `session.auto_tier_switch_failed` event on failure. A failed activation leaves the incumbent effective tier unchanged. Read the authoritative state at any time with `session.rpc.model.getCurrent()`.

<!-- docs-validate: strict -->
<!-- docs-validate: hidden -->

```typescript
import type { CopilotSession } from "copilot-sdk-supercharged";

declare const session: CopilotSession;

const result = await session.setAutoTier("intelligence");
if (result.status === "pending") {
    // Accepted, but not yet in effect.
}
```

<!-- /docs-validate: hidden -->

```typescript
const result = await session.setAutoTier("intelligence");
if (result.status === "pending") {
    // Accepted, but not yet in effect.
}
```

See [Auto tier persistence](../docs/features/session-persistence.md#auto-tier-persistence) for the full lifecycle rules.

##### `setFusionTier(fusionTier: FusionTier): Promise<ModelSwitchAutoTierResult>`

Change the Copilot Fusion tier without changing the selected model, naming the tier as the CLI's `--fusion-tier` does: `"standard"`, `"high"`, or `"max"`. The runtime resolves the tier to the Auto routing preference it stands for and then handles the request exactly like `setAutoTier`. Use `setAutoTier(null)` to return to the provider's default routing.

```typescript
const result = await session.setFusionTier("max");
```

##### `rpc.model.getReasoningSummaries(params)` (experimental)

Read the current model's reasoning-summary presentation policy without changing session state. Call `session.rpc.model.list()` first to load the model catalog; otherwise the result may have `ready: false`. The request and result types are exported from `copilot-sdk-supercharged`.

<!-- docs-validate: strict -->
<!-- docs-validate: hidden -->

```typescript
import type { CopilotSession } from "copilot-sdk-supercharged";

declare const session: CopilotSession;

import type {
    ModelGetReasoningSummariesRequest,
    ModelGetReasoningSummariesResult,
} from "copilot-sdk-supercharged";

const presentation: ModelGetReasoningSummariesRequest = { summariesVisible: false };
const policy: ModelGetReasoningSummariesResult =
    await session.rpc.model.getReasoningSummaries(presentation);
```

<!-- /docs-validate: hidden -->

```typescript
import type {
    ModelGetReasoningSummariesRequest,
    ModelGetReasoningSummariesResult,
} from "copilot-sdk-supercharged";

const presentation: ModelGetReasoningSummariesRequest = { summariesVisible: false };
const policy: ModelGetReasoningSummariesResult =
    await session.rpc.model.getReasoningSummaries(presentation);
```

Omit `persistedShowReasoning` when no visibility setting is saved. `visibility` can remain unset while experiment assignment is pending; `clearRedundantSetting` tells the host when its persisted setting matches the model default.

##### `setTools(tools: Tool[]): Promise<void>`

Replace the tools this client supplies to the session, together with the handlers that serve them (experimental). `tools` takes the same definitions as `createSession` and becomes this client's complete tool set; pass `[]` to remove all of this client's tools. Built-in, MCP, and plugin tools, and tools other connected clients supply, are unaffected.

Once the runtime accepts the replacement, every tool call this session dispatches uses the new handlers; calls already running finish on their original handlers. If the runtime rejects it, the promise rejects and the previous tools and handlers stay in place. Concurrent calls are applied one at a time, in call order.

<!-- docs-validate: strict -->
<!-- docs-validate: hidden -->

```typescript
import type { CopilotSession } from "copilot-sdk-supercharged";

declare const session: CopilotSession;
import { defineTool } from "copilot-sdk-supercharged";
import { z } from "zod";

declare function searchIssues(query: string): Promise<string>;

await session.setTools([
    defineTool("search_issues", {
        description: "Search the issues shown on the current page",
        parameters: z.object({ query: z.string() }),
        handler: async ({ query }) => searchIssues(query),
    }),
]);
```

<!-- /docs-validate: hidden -->

```typescript
await session.setTools([
    defineTool("search_issues", {
        description: "Search the issues shown on the current page",
        parameters: z.object({ query: z.string() }),
        handler: async ({ query }) => searchIssues(query),
    }),
]);
```

The agent sees the new tools from its next model request, which can fall within a turn in progress, so a model request already in flight can still call a tool you removed. See [Changing tools during a session](../docs/features/changing-tools.md) for the details.

##### `abort(): Promise<void>`

Abort the currently processing message in this session.

##### `getEvents(): Promise<SessionEvent[]>`

Get all events/messages from this session.

##### `disconnect(): Promise<void>`

Disconnect the session and free resources. Session data on disk is preserved for later resumption.

##### `capabilities: SessionCapabilities`

Host capabilities reported when the session was created or resumed. Use this to check feature support before calling capability-gated APIs.

<!-- docs-validate: strict -->
<!-- docs-validate: hidden -->

```typescript
import type { CopilotSession } from "copilot-sdk-supercharged";

declare const session: CopilotSession;

if (session.capabilities.ui?.elicitation) {
    const ok = await session.ui.confirm("Deploy?");
}
```

<!-- /docs-validate: hidden -->

```typescript
if (session.capabilities.ui?.elicitation) {
    const ok = await session.ui.confirm("Deploy?");
}
```

Capabilities may update during the session. For example, when another client joins or disconnects with an elicitation handler. The SDK automatically applies `capabilities.changed` events, so this property always reflects the current state.

##### `ui: SessionUiApi`

Interactive UI methods for showing dialogs to the user. Only available when the CLI host supports elicitation (`session.capabilities.ui?.elicitation === true`). See [UI Elicitation](#ui-elicitation) for full details.

---

## Event Types

Sessions emit various events during processing:

- `user.message` - User message added
- `assistant.message` - Assistant response
- `assistant.message_delta` - Streaming response chunk
- `tool.execution_start` - Tool execution started
- `tool.execution_complete` - Tool execution completed
- `command.execute` - Command dispatch request (handled internally by the SDK)
- `commands.changed` - Command registration changed
- And more...

See `SessionEvent` type in the source for full details.

## Image Support

The SDK supports image attachments via the `attachments` parameter. You can attach images by providing their file path, or by passing base64-encoded data directly using a blob attachment:

<!-- docs-validate: strict -->
<!-- docs-validate: hidden -->

```typescript
import type { CopilotSession } from "copilot-sdk-supercharged";

declare const session: CopilotSession;
declare const base64ImageData: string;

// File attachment — runtime reads from disk
await session.send({
    prompt: "What's in this image?",
    attachments: [
        {
            type: "file",
            path: "/path/to/image.jpg",
        },
    ],
});

// Blob attachment — provide base64 data directly
await session.send({
    prompt: "What's in this image?",
    attachments: [
        {
            type: "blob",
            data: base64ImageData,
            mimeType: "image/png",
        },
    ],
});
```

<!-- /docs-validate: hidden -->

```typescript
// File attachment — runtime reads from disk
await session.send({
    prompt: "What's in this image?",
    attachments: [
        {
            type: "file",
            path: "/path/to/image.jpg",
        },
    ],
});

// Blob attachment — provide base64 data directly
await session.send({
    prompt: "What's in this image?",
    attachments: [
        {
            type: "blob",
            data: base64ImageData,
            mimeType: "image/png",
        },
    ],
});
```

Supported image formats are PNG, JPEG, WebP, and GIF. Images in other formats, such as BMP or TIFF, are not sent to the model. The agent's `view` tool can also read images directly from the filesystem, so you can also ask questions like:

<!-- docs-validate: strict -->
<!-- docs-validate: hidden -->

```typescript
import type { CopilotSession } from "copilot-sdk-supercharged";

declare const session: CopilotSession;

await session.send({ prompt: "What does the most recent jpg in this directory portray?" });
```

<!-- /docs-validate: hidden -->

```typescript
await session.send({ prompt: "What does the most recent jpg in this directory portray?" });
```

## Streaming

Enable streaming to receive assistant response chunks as they're generated:

<!-- docs-validate: strict -->

```typescript
const session = await client.createSession({
    model: "gpt-5",
    events: {
        streaming: true,
    },
});

// Wait for completion using typed event handlers
const done = new Promise<void>((resolve) => {
    session.on("assistant.message_delta", (event) => {
        // Streaming message chunk - print incrementally
        process.stdout.write(event.data.deltaContent);
    });

    session.on("assistant.reasoning_delta", (event) => {
        // Streaming reasoning chunk (if model supports reasoning)
        process.stdout.write(event.data.deltaContent);
    });

    session.on("assistant.message", (event) => {
        // Final message - complete content
        console.log("\n--- Final message ---");
        console.log(event.data.content);
    });

    session.on("assistant.reasoning", (event) => {
        // Final reasoning content (if model supports reasoning)
        console.log("--- Reasoning ---");
        console.log(event.data.content);
    });

    session.on("session.idle", () => {
        // Session finished processing
        resolve();
    });
});

await session.send({ prompt: "Tell me a short story" });
await done; // Wait for streaming to complete
```

When `events.streaming: true`:

- `assistant.message_delta` events are sent with `deltaContent` containing incremental text
- `assistant.reasoning_delta` events are sent with `deltaContent` for reasoning/chain-of-thought (model-dependent)
- Accumulate `deltaContent` values to build the full response progressively
- The final `assistant.message` and `assistant.reasoning` events contain the complete content

Note: `assistant.message` and `assistant.reasoning` (final events) are always sent regardless of streaming setting.

## Advanced Usage

### Manual Server Control

<!-- docs-validate: strict -->

```typescript
import { CopilotClient } from "copilot-sdk-supercharged";

const client = new CopilotClient({ mode: "coding-agent" });

// Start manually
await client.start();

// Use client...

// Stop manually
await client.stop();
```

### Tools

You can let the CLI call back into your process when the model needs capabilities you own. Use `defineTool` with Zod schemas for type-safe tool definitions:

<!-- docs-validate: strict -->
<!-- docs-validate: hidden -->

```ts
import { z } from "zod";
import { defineTool } from "copilot-sdk-supercharged";

declare function fetchIssue(id: string): Promise<string>;

const session = await client.createSession({
    model: "gpt-5",
    tools: {
        definitions: [
            defineTool("lookup_issue", {
                description: "Fetch issue details from our tracker",
                parameters: z.object({
                    id: z.string().describe("Issue identifier"),
                }),
                handler: async ({ id }) => {
                    const issue = await fetchIssue(id);
                    return issue;
                },
            }),
        ],
    },
});
```

<!-- /docs-validate: hidden -->

```ts
import { z } from "zod";
import { defineTool } from "copilot-sdk-supercharged";

const session = await client.createSession({
    model: "gpt-5",
    tools: {
        definitions: [
            defineTool("lookup_issue", {
                description: "Fetch issue details from our tracker",
                parameters: z.object({
                    id: z.string().describe("Issue identifier"),
                }),
                handler: async ({ id }) => {
                    const issue = await fetchIssue(id);
                    return issue;
                },
            }),
        ],
    },
});
```

When Copilot invokes `lookup_issue`, the client automatically runs your handler and responds to the CLI. Handlers can return any JSON-serializable value (automatically wrapped), a simple string, or a `ToolResultObject` for full control over result metadata. Raw JSON schemas are also supported if Zod isn't desired.

#### Reporting tool failures

If a handler throws, the call fails and the model sees only the generic message `Tool execution failed`. The thrown message is logged by the runtime but never sent to the model, since exceptions can contain secrets, connection strings, or other internal details. When the model should know why a call failed (for example, to fix its arguments or report an error code), return a failure result with the text you want it to read:

<!-- docs-validate: strict -->
<!-- docs-validate: hidden -->

```ts
import { z } from "zod";
import { defineTool } from "copilot-sdk-supercharged";

declare function findIssue(id: string): Promise<string | undefined>;

const lookupIssue = defineTool("lookup_issue", {
    description: "Fetch issue details from our tracker",
    parameters: z.object({ id: z.string() }),
    handler: async ({ id }) => {
        const issue = await findIssue(id);
        if (!issue) {
            return {
                textResultForLlm: `Issue ${id} was not found. Check the identifier and try again.`,
                resultType: "failure",
            };
        }
        return issue;
    },
});
```

<!-- /docs-validate: hidden -->

```ts
import { z } from "zod";
import { defineTool } from "copilot-sdk-supercharged";

const lookupIssue = defineTool("lookup_issue", {
    description: "Fetch issue details from our tracker",
    parameters: z.object({ id: z.string() }),
    handler: async ({ id }) => {
        const issue = await findIssue(id);
        if (!issue) {
            return {
                textResultForLlm: `Issue ${id} was not found. Check the identifier and try again.`,
                resultType: "failure",
            };
        }
        return issue;
    },
});
```

#### Overriding Built-in Tools

If you register a tool with the same name as a built-in CLI tool (e.g. `edit_file`, `read_file`), the SDK will throw an error unless you explicitly opt in by setting `overridesBuiltInTool: true`. This flag signals that you intend to replace the built-in tool with your custom implementation.

<!-- docs-validate: strict -->
<!-- docs-validate: hidden -->

```ts
import { z } from "zod";
import { defineTool } from "copilot-sdk-supercharged";

defineTool("edit_file", {
    description: "Custom file editor with project-specific validation",
    parameters: z.object({ path: z.string(), content: z.string() }),
    overridesBuiltInTool: true,
    handler: async ({ path, content }) => {
        /* your logic */
    },
});
```

<!-- /docs-validate: hidden -->

```ts
defineTool("edit_file", {
    description: "Custom file editor with project-specific validation",
    parameters: z.object({ path: z.string(), content: z.string() }),
    overridesBuiltInTool: true,
    handler: async ({ path, content }) => {
        /* your logic */
    },
});
```

An `apply_patch` override can declare a string schema. The model sees a required
`input` property, but the runtime restores the declared scalar shape before
dispatching to any SDK. Both a Zod-inferred Node handler and
`invocation.arguments` receive the patch text as a string:

<!-- docs-validate: strict -->
<!-- docs-validate: hidden -->

```ts
import { z } from "zod";
import { defineTool } from "copilot-sdk-supercharged";

defineTool("apply_patch", {
    parameters: z.string(),
    overridesBuiltInTool: true,
    handler: (patch) => patch.trim(),
});
```

<!-- /docs-validate: hidden -->

```ts
defineTool("apply_patch", {
    parameters: z.string(),
    overridesBuiltInTool: true,
    handler: (patch) => patch.trim(),
});
```

String-schema `apply_patch` overrides cannot contain JSON Schema references;
use an object schema if references are needed.

#### Skipping Permission Prompts

Set `skipPermission: true` on a tool definition to allow it to execute without triggering a permission prompt:

<!-- docs-validate: strict -->
<!-- docs-validate: hidden -->

```ts
import { z } from "zod";
import { defineTool } from "copilot-sdk-supercharged";

defineTool("safe_lookup", {
    description: "A read-only lookup that needs no confirmation",
    parameters: z.object({ id: z.string() }),
    skipPermission: true,
    handler: async ({ id }) => {
        /* your logic */
    },
});
```

<!-- /docs-validate: hidden -->

```ts
defineTool("safe_lookup", {
    description: "A read-only lookup that needs no confirmation",
    parameters: z.object({ id: z.string() }),
    skipPermission: true,
    handler: async ({ id }) => {
        /* your logic */
    },
});
```

#### Deferring Tools

Set `defer` to control whether a tool may be loaded lazily via tool search rather than always pre-loaded. Use `"auto"` to allow the tool to be deferred and surfaced through tool search, or `"never"` to force it to always be pre-loaded. Defaults to `"auto"`.

<!-- docs-validate: strict -->
<!-- docs-validate: hidden -->

```ts
import { z } from "zod";
import { defineTool } from "copilot-sdk-supercharged";

defineTool("lookup_issue", {
    description: "Fetch issue details",
    parameters: z.object({ id: z.string() }),
    defer: "auto",
    handler: async ({ id }) => {
        /* your logic */
    },
});
```

<!-- /docs-validate: hidden -->

```ts
defineTool("lookup_issue", {
    description: "Fetch issue details",
    parameters: z.object({ id: z.string() }),
    defer: "auto",
    handler: async ({ id }) => {
        /* your logic */
    },
});
```

### Commands

Register slash commands so that users of the CLI's TUI can invoke custom actions via `/commandName`. Each command has a `name`, optional `description`, and a `handler` called when the user executes it.

<!-- docs-validate: strict -->
<!-- docs-validate: hidden -->

```ts
import { approveAll } from "copilot-sdk-supercharged";

const session = await client.createSession({
    permissions: {
        onRequest: approveAll,
    },
    interaction: {
        commands: [
            {
                name: "deploy",
                description: "Deploy the app to production",
                handler: async ({ commandName, args }) => {
                    console.log(`Deploying with args: ${args}`);
                    // Do work here — any thrown error is reported back to the CLI
                },
            },
        ],
    },
});
```

<!-- /docs-validate: hidden -->

```ts
const session = await client.createSession({
    permissions: {
        onRequest: approveAll,
    },
    interaction: {
        commands: [
            {
                name: "deploy",
                description: "Deploy the app to production",
                handler: async ({ commandName, args }) => {
                    console.log(`Deploying with args: ${args}`);
                    // Do work here — any thrown error is reported back to the CLI
                },
            },
        ],
    },
});
```

When the user types `/deploy staging` in the CLI, the SDK receives a `command.execute` event, routes it to your handler, and automatically responds to the CLI. If the handler throws, the error message is forwarded.

Commands are sent to the CLI on both `createSession` and `resumeSession`, so you can update the command set when resuming.

### UI Elicitation

When the session has elicitation support — either from the CLI's TUI or from another client that registered an `interaction.onElicitationRequest` handler (see [Elicitation Requests](#elicitation-requests)) — the SDK can request interactive form dialogs from the user. The `session.ui` object provides convenience methods built on a single generic `elicitation` RPC.

> **Capability check:** Elicitation is only available when at least one connected participant advertises support. Always check `session.capabilities.ui?.elicitation` before calling UI methods — this property updates automatically as participants join and leave.

<!-- docs-validate: strict -->
<!-- docs-validate: hidden -->

```ts
import { approveAll } from "copilot-sdk-supercharged";

const session = await client.createSession({
    permissions: {
        onRequest: approveAll,
    },
});

if (session.capabilities.ui?.elicitation) {
    // Confirm dialog — returns boolean
    const ok = await session.ui.confirm("Deploy to production?");

    // Selection dialog — returns selected value or null
    const env = await session.ui.select("Pick environment", ["production", "staging", "dev"]);

    // Text input — returns string or null
    const name = await session.ui.input("Project name:", {
        title: "Name",
        minLength: 1,
        maxLength: 50,
    });

    // Generic elicitation with full schema control
    const result = await session.ui.elicitation({
        message: "Configure deployment",
        requestedSchema: {
            type: "object",
            properties: {
                region: { type: "string", enum: ["us-east", "eu-west"] },
                dryRun: { type: "boolean", default: true },
            },
            required: ["region"],
        },
    });
    // result.action: "accept" | "decline" | "cancel"
    // result.content: { region: "us-east", dryRun: true } (when accepted)
}
```

<!-- /docs-validate: hidden -->

```ts
const session = await client.createSession({
    permissions: {
        onRequest: approveAll,
    },
});

if (session.capabilities.ui?.elicitation) {
    // Confirm dialog — returns boolean
    const ok = await session.ui.confirm("Deploy to production?");

    // Selection dialog — returns selected value or null
    const env = await session.ui.select("Pick environment", ["production", "staging", "dev"]);

    // Text input — returns string or null
    const name = await session.ui.input("Project name:", {
        title: "Name",
        minLength: 1,
        maxLength: 50,
    });

    // Generic elicitation with full schema control
    const result = await session.ui.elicitation({
        message: "Configure deployment",
        requestedSchema: {
            type: "object",
            properties: {
                region: { type: "string", enum: ["us-east", "eu-west"] },
                dryRun: { type: "boolean", default: true },
            },
            required: ["region"],
        },
    });
    // result.action: "accept" | "decline" | "cancel"
    // result.content: { region: "us-east", dryRun: true } (when accepted)
}
```

All UI methods throw if elicitation is not supported by the host.

### System Message Customization

Control the system prompt using `systemMessage` in session config:

<!-- docs-validate: strict -->

```typescript
const session = await client.createSession({
    model: "gpt-5",
    systemMessage: {
        content: `
<workflow_rules>
- Always check for security vulnerabilities
- Suggest performance improvements when applicable
</workflow_rules>
`,
    },
});
```

The SDK auto-injects environment context, tool instructions, and security guardrails. The default CLI persona is preserved, and your `content` is appended after SDK-managed sections. To change the persona or fully redefine the prompt, use `mode: "replace"` or `mode: "customize"`.

#### Customize Mode

Use `mode: "customize"` to selectively override individual sections of the prompt while preserving the rest:

<!-- docs-validate: strict -->

```typescript
import { SYSTEM_MESSAGE_SECTIONS } from "copilot-sdk-supercharged";
import type { SectionOverride, SystemMessageSection } from "copilot-sdk-supercharged";

const session = await client.createSession({
    model: "gpt-5",
    systemMessage: {
        mode: "customize",
        sections: {
            // Replace the tone/style section
            tone: {
                action: "replace",
                content: "Respond in a warm, professional tone. Be thorough in explanations.",
            },
            // Remove coding-specific rules
            code_change_rules: { action: "remove" },
            // Append to existing guidelines
            guidelines: { action: "append", content: "\n* Always cite data sources" },
        },
        // Additional instructions appended after all sections
        content: "Focus on financial analysis and reporting.",
    },
});
```

Available section IDs: `preamble`, `identity`, `tone`, `tool_efficiency`, `environment_context`, `code_change_rules`, `guidelines`, `safety`, `tool_instructions`, `custom_instructions`, `runtime_instructions`, `last_instructions`. Use the `SYSTEM_MESSAGE_SECTIONS` constant for descriptions of each section.

`identity` and `tool_instructions` are section _groups_ that target a collection of related sub-sections as a unit. Use `preamble` to target just the identity preamble without affecting its sibling sub-sections.

`last_instructions` includes configured subagent-model guidance when the `task` tool is available. Removing or replacing this section also removes that guidance; a transform callback receives the complete section, including the guidance, and its returned content is authoritative. Append, prepend, and preserve retain their usual section semantics. These overrides change prompt prose only, not configured subagent models, tool availability, or runtime dispatch policy. `runtime_instructions` is a separate section: removing it does not remove `last_instructions`.

Each section override supports five actions:

- **`replace`** — Replace the section content entirely
- **`remove`** — Remove the section from the prompt
- **`append`** — Add content after the existing section
- **`prepend`** — Add content before the existing section
- **`preserve`** — No-op that opts an individually-addressable section out of a group-level `remove`

An `action` can also be a callback that receives the current section content and returns the replacement content, synchronously or asynchronously.

Unknown section IDs are handled gracefully: content from `replace`/`append`/`prepend` overrides is appended to additional instructions, and `remove` overrides are silently ignored.

#### Replace Mode

For full control (removes all guardrails), use `mode: "replace"`:

<!-- docs-validate: strict -->

```typescript
const session = await client.createSession({
    model: "gpt-5",
    systemMessage: {
        mode: "replace",
        content: "You are a helpful assistant.",
    },
});
```

### Infinite Sessions

By default, sessions use **infinite sessions** which automatically manage context window limits through background compaction and persist state to a workspace directory.

<!-- docs-validate: strict -->
<!-- docs-validate: hidden -->

```typescript
// Default: infinite sessions enabled with default thresholds
const session = await client.createSession({ model: "gpt-5" });

// Access the workspace path for checkpoints and files
console.log(session.workspacePath);
// => ~/.copilot/session-state/{sessionId}/

// Custom thresholds
const tuned = await client.createSession({
    model: "gpt-5",
    state: {
        infiniteSessions: {
            enabled: true,
            backgroundCompactionThreshold: 0.8, // Start compacting at 80% context usage
            bufferExhaustionThreshold: 0.95, // Block at 95% until compaction completes
        },
    },
});

// Disable infinite sessions
const disabled = await client.createSession({
    model: "gpt-5",
    state: {
        infiniteSessions: { enabled: false },
    },
});
```

<!-- /docs-validate: hidden -->

```typescript
// Default: infinite sessions enabled with default thresholds
const session = await client.createSession({ model: "gpt-5" });

// Access the workspace path for checkpoints and files
console.log(session.workspacePath);
// => ~/.copilot/session-state/{sessionId}/

// Custom thresholds
const tuned = await client.createSession({
    model: "gpt-5",
    state: {
        infiniteSessions: {
            enabled: true,
            backgroundCompactionThreshold: 0.8, // Start compacting at 80% context usage
            bufferExhaustionThreshold: 0.95, // Block at 95% until compaction completes
        },
    },
});

// Disable infinite sessions
const disabled = await client.createSession({
    model: "gpt-5",
    state: {
        infiniteSessions: { enabled: false },
    },
});
```

When enabled, sessions emit compaction events:

- `session.compaction_start` - Background compaction started
- `session.compaction_complete` - Compaction finished (includes token counts)

Models that use context-management tools (for example `mai-code-2`) replace compaction with
Session Memory rollover: the agent checkpoints its work and the context window is cleared
(`session.context_cleared`) instead of summarized. For these models,
`backgroundCompactionThreshold` (or `COPILOT_BACKGROUND_COMPACTION_THRESHOLD`) sets the usage at
which the agent is told to roll over, clamped so the fresh window can still hold the recovered
checkpoint. `bufferExhaustionThreshold` does not apply. Without a configured threshold, rollover
starts when about 10% of the window remains.

### Memory

Sessions can opt in to the memory feature, which lets the agent persist and recall
information across turns. Provide a `memory` configuration on session create or resume;
when omitted, the runtime default applies. In `"coding-agent"` client mode the
SDK leaves `memory` unset so the runtime applies its own default, while `"empty"` mode
defaults `memory` to disabled unless you set it explicitly.
For more background, see [About GitHub Copilot Memory](https://docs.github.com/en/copilot/concepts/agents/copilot-memory).

<!-- docs-validate: strict -->
<!-- docs-validate: hidden -->

```typescript
// Enable memory for a session
const enabled = await client.createSession({
    model: "gpt-5",
    state: {
        memory: { enabled: true },
    },
});

// Disable memory for a session
const disabled = await client.createSession({
    model: "gpt-5",
    state: {
        memory: { enabled: false },
    },
});
```

<!-- /docs-validate: hidden -->

```typescript
// Enable memory for a session
const enabled = await client.createSession({
    model: "gpt-5",
    state: {
        memory: { enabled: true },
    },
});

// Disable memory for a session
const disabled = await client.createSession({
    model: "gpt-5",
    state: {
        memory: { enabled: false },
    },
});
```

### Skill providers (experimental)

A skill provider serves skills from your own storage, such as a database, instead of `SKILL.md`
files on disk. Provider skills join the session's skill catalog and load on demand through the
`skill` tool, just like file-based skills.

<!-- docs-validate: strict -->
<!-- docs-validate: hidden -->

```typescript
import { approveAll } from "copilot-sdk-supercharged";
import type { SkillProvider } from "copilot-sdk-supercharged";

declare const db: {
    findSkill(
        name: string,
        options: { signal: AbortSignal }
    ): Promise<{ markdown: string } | undefined>;
};

const skillProvider: SkillProvider = {
    listSkills: async () => [
        { name: "release-notes", description: "Writes release notes in the team's format." },
    ],
    readSkill: async (name, { signal }) => (await db.findSkill(name, { signal }))?.markdown ?? null,
};

const session = await client.createSession({
    permissions: {
        onRequest: approveAll,
    },
    skills: {
        provider: skillProvider,
    },
});
```

<!-- /docs-validate: hidden -->

```typescript
import type { SkillProvider } from "copilot-sdk-supercharged";

const skillProvider: SkillProvider = {
    listSkills: async () => [
        { name: "release-notes", description: "Writes release notes in the team's format." },
    ],
    readSkill: async (name, { signal }) => (await db.findSkill(name, { signal }))?.markdown ?? null,
};

const session = await client.createSession({
    permissions: {
        onRequest: approveAll,
    },
    skills: {
        provider: skillProvider,
    },
});
```

- `listSkills()` returns the catalog metadata. `readSkill(name)` returns the skill's markdown, or
  `null`/`undefined` if the skill no longer exists. The markdown may omit YAML frontmatter; when
  frontmatter is present, its fields must agree with the listed metadata, and `allowed-tools` is
  read only from frontmatter.
- Each call receives `{ signal }`, an `AbortSignal` that fires when the runtime cancels the call,
  for example after its 30-second limit or when the session disconnects. It doesn't fire when the
  connection closes or the client is force-stopped; a running call then continues until it returns.
- The provider is never persisted. Pass it again to `resumeSession`; resuming without it unbinds
  the provider.
- A provider enables skills unless you set `skills.enabled: false`, which keeps it bound but unused.
  In `mode: "empty"`, skills stay disabled until you set `skills.enabled: true`.
- Errors thrown by the provider are reported to the model as a generic load failure; their
  messages are not forwarded.
- The runtime may call the provider concurrently, so both methods must be safe for concurrent use.
- Skill providers are not supported for cloud sessions.

See [Custom skills](../docs/features/skills.md#skill-providers-experimental) for limits and details.

#### Supporting files (experimental)

To give a provider skill supporting files, such as scripts, references,
templates, and assets, set its descriptor's `directory` to the absolute path of
the folder that holds them:

```typescript
{
    name: "release-notes",
    description: "Writes release notes in the team's format.",
    directory: "/srv/skills/release-notes",
}
```

When the skill is activated, the runtime lists the folder's files for the model.
See [Supporting files](../docs/features/skills.md#supporting-files-experimental) for details.

### Multiple Sessions

<!-- docs-validate: strict -->

```typescript
const session1 = await client.createSession({ model: "gpt-5" });
const session2 = await client.createSession({ model: "claude-sonnet-4.5" });

// Both sessions are independent
await session1.sendAndWait({ prompt: "Hello from session 1" });
await session2.sendAndWait({ prompt: "Hello from session 2" });
```

### Custom Session IDs

<!-- docs-validate: strict -->

```typescript
const session = await client.createSession({
    sessionId: "my-custom-session-id",
    model: "gpt-5",
});
```

### File Attachments

<!-- docs-validate: strict -->
<!-- docs-validate: hidden -->

```typescript
import { approveAll } from "copilot-sdk-supercharged";

const session = await client.createSession({
    permissions: {
        onRequest: approveAll,
    },
});

await session.send({
    prompt: "Analyze this file",
    attachments: [
        {
            type: "file",
            path: "/path/to/file.js",
            displayName: "My File",
        },
    ],
});
```

<!-- /docs-validate: hidden -->

```typescript
await session.send({
    prompt: "Analyze this file",
    attachments: [
        {
            type: "file",
            path: "/path/to/file.js",
            displayName: "My File",
        },
    ],
});
```

### Custom Providers

The SDK supports custom OpenAI-compatible API providers (BYOK - Bring Your Own Key), including local providers like Ollama. When using a custom provider, you must specify the `model` explicitly.

**NamedProviderConfig:**

- `type?: "openai" | "azure" | "anthropic" | "google"` - Provider type (default: "openai"). `"google"` (experimental) uses Google's native Gemini Interactions API.
- `baseUrl: string` - API endpoint URL (required)
- `apiKey?: string` - API key (optional for local providers like Ollama)
- `bearerToken?: string` - Bearer token for authentication (takes precedence over apiKey)
- `wireApi?: "completions" | "responses"` - API format for OpenAI/Azure (default: "completions")
- `azure?.apiVersion?: string` - Azure API version; when omitted, the runtime uses the GA versionless `v1` route

**Example with Ollama:**

<!-- docs-validate: strict -->

```typescript
const session = await client.createSession({
    model: "deepseek-coder-v2:16b",
    github: { capi: { enabled: false } },
    inference: {
        // Required when using custom provider
        defaultProvider: "byok",
        providers: [
            {
                name: "byok",
                type: "openai",
                baseUrl: "http://localhost:11434/v1", // Ollama endpoint
                // apiKey not required for Ollama
            },
        ],
    },
});

await session.sendAndWait({ prompt: "Hello!" });
```

**Example with custom OpenAI-compatible API:**

<!-- docs-validate: strict -->

```typescript
const session = await client.createSession({
    model: "gpt-4",
    github: { capi: { enabled: false } },
    inference: {
        defaultProvider: "byok",
        providers: [
            {
                name: "byok",
                type: "openai",
                baseUrl: "https://my-api.example.com/v1",
                apiKey: process.env.MY_API_KEY,
            },
        ],
    },
});
```

**Example with Azure OpenAI:**

<!-- docs-validate: strict -->

```typescript
const session = await client.createSession({
    model: "gpt-4",
    github: { capi: { enabled: false } },
    inference: {
        defaultProvider: "byok",
        providers: [
            {
                name: "byok",
                type: "azure", // Must be "azure" for Azure endpoints, NOT "openai"
                baseUrl: "https://my-resource.openai.azure.com", // Just the host, no path
                apiKey: process.env.AZURE_OPENAI_KEY,
                azure: {
                    apiVersion: "2024-10-21",
                },
            },
        ],
    },
});
```

> **Important notes:**
>
> - When using a custom provider, the `model` parameter is **required**. The SDK will throw an error if no model is specified.
> - For Azure OpenAI endpoints (`*.openai.azure.com`), you **must** use `type: "azure"`, not `type: "openai"`.
> - The `baseUrl` should be just the host (e.g., `https://my-resource.openai.azure.com`). Do **not** include `/openai/v1` in the URL - the SDK handles path construction automatically.

## What's New in v3.0.0

v3.0.0 is a major release. The core SDK now tracks Microsoft Copilot SDK 2.0, which negotiates **SDK protocol 4** and requires **Copilot CLI runtime 1.0.113 or newer** (v2.5.3 used protocol 3). Upgrade the SDK and the runtime together: an older runtime fails connection negotiation.

### Breaking changes

Code written for v2.5.x needs a migration pass. The [v2 breaking changes guide](../docs/v2-breaking-changes.md) lists every rename; these are the main ones:

- **Explicit client mode:** `mode` is required. Pass `"coding-agent"` for CLI-like tools and defaults, or `"empty"` for multi-user services that enable each capability explicitly. Replace any `"copilot-cli"` value with `"coding-agent"`.
- **Runtime connections, in-process by default:** the `connection` option is now `runtime`. `RuntimeConnection.forStdio()` becomes `forSpawnedStdio()`, the old spawning `forTcp()` becomes `forSpawnedTcp()`, `forUri(url)` becomes the attached `forTcp(host, port)`, and `forInProcess()` plus the new `forDefault()` complete the set. Without `runtime`, the SDK loads the native runtime into your process; pass `RuntimeConnection.forSpawnedStdio()` or set `COPILOT_SDK_DEFAULT_CONNECTION=stdio` to keep a child process. The client-level `env` and `workingDirectory` move onto spawned connections, next to `path` and `args`.
- **Grouped client options:** `logLevel`, `telemetry`, and `onGetTraceContext` move under `observability`; `gitHubToken`, `useLoggedInUser`, and `onGitHubTelemetry` become `github.token`, `github.useLoggedInUser`, and `github.onTelemetry`; `onListModels` (now returning the generated `Model` type instead of `ModelInfo`) and `requestHandler` move under `models`; `builtinPluginDirectories` becomes `plugins.builtinDirectories`; `baseDirectory` and `sessionIdleTimeoutSeconds` move onto owned `runtime` connections; `enableRemoteSessions` is removed. New `extensions` and `installations` groups hold the extension launch provider and the installation confirmation handler.
- **Grouped session options:** `SessionConfig`, `ResumeSessionConfig`, and `SessionConfigBase` become `CreateSessionOptions`, `ResumeSessionOptions`, and `SessionOptionsBase`. Flat settings move under `inference`, `tools`, `permissions`, `interaction`, `events`, `agents`, `skills`, `mcp`, `github`, `filesystem`, `execution`, `instructions`, `hooks`, `git`, `state`, `plugins`, `canvases`, `extensions`, `experiments`, and `policy`. `model`, `workingDirectory`, `systemMessage`, `configDirectory`, and `enableConfigDiscovery` stay at the root.
- **Named BYOK providers:** the singular `provider` option is removed. Declare connections in `inference.providers`, optional model definitions in `inference.models` (selected as `provider/id`), and an optional pass-through connection in `inference.defaultProvider`. Set `github: { capi: { enabled: false } }` for a BYOK-only catalog; adding a provider no longer turns off Copilot API models.

A v3.0.0 client and session with the restructured options:

```typescript
import { approveAll, CopilotClient, RuntimeConnection } from "copilot-sdk-supercharged";

const client = new CopilotClient({
    mode: "coding-agent",
    runtime: RuntimeConnection.forSpawnedStdio(), // omit to host the runtime in-process
    observability: { logLevel: "debug" },
    github: { token: process.env.COPILOT_GITHUB_TOKEN },
});

const session = await client.createSession({
    model: "gateway/chat",
    permissions: { onRequest: approveAll },
    inference: {
        reasoningEffort: "medium",
        providers: [
            {
                name: "gateway",
                type: "openai",
                baseUrl: "https://models.example.com/v1",
                apiKey: process.env.MODEL_API_KEY,
            },
        ],
        models: [{ provider: "gateway", id: "chat", wireModel: "my-deployment" }],
    },
    github: { capi: { enabled: false } },
    events: { streaming: true },
});
```

### Package identity

- The npm package keeps its name: install `copilot-sdk-supercharged@3` and keep importing from `"copilot-sdk-supercharged"` (extensions use `"copilot-sdk-supercharged/extension"`). Code ported from the upstream Microsoft Copilot SDK only needs its import specifier changed to `copilot-sdk-supercharged`.
- The runtime ships in the optional `@microsoft/copilot-sdk-<platform>` package for your platform, so installing the SDK brings a verified runtime and startup downloads nothing. Set `COPILOT_CLI_PATH` to use an existing installation instead.

### New Microsoft Copilot SDK 2.0 features

**Idempotent tool definitions:** declare that repeating a call with the same arguments has no further effect, so the runtime can safely repeat a call whose outcome was lost. Permission checks are unchanged.

```typescript
import { defineTool } from "copilot-sdk-supercharged";
import { z } from "zod";

const lookupIssue = defineTool("lookup_issue", {
    description: "Fetch issue details",
    parameters: z.object({ id: z.string() }),
    idempotent: true,
    handler: async ({ id }) => fetchIssue(id),
});
```

**Client turn IDs:** `clientTurnId` on `send` and `sendAndWait` labels the turn. The runtime copies it into `_meta["com.github.copilot/turnId"]` on every MCP `tools/call` made for that turn (including sub-agents) and echoes it on the turn's `user.message` event.

```typescript
await session.send({ prompt: "Triage the new issues", clientTurnId: "turn-42" });
```

**Shell authentication handler:** `interaction.onShellAuthenticationRequest` answers `sudo -A`, `ssh`, and `git` prompts from commands the agent runs. The answer goes only to the program that asked; the model never sees it. See [Shell password prompts](../docs/features/shell-password-prompts.md).

```typescript
const session = await client.createSession({
    interaction: {
        onShellAuthenticationRequest: async (request, { signal }) => {
            const value = await promptUser(`${request.program} asks: ${request.prompt}`, {
                masked: request.inputKind === "secret",
                signal,
            });
            return value === undefined ? { action: "cancel" } : { action: "accept", value };
        },
    },
});
```

**Memory store callback (experimental):** `state.memory.storeMemory` keeps the memories the agent saves in your own storage instead of the built-in backends. While it is set, the runtime retrieves no memories, so supply recall yourself (for example through `systemMessage`) and pass the callback again on every resume.

```typescript
const session = await client.createSession({
    state: {
        memory: {
            enabled: true,
            storeMemory: async ({ subject, fact, citations, reason }) => {
                await memories.insert({ subject, fact, citations, reason });
            },
        },
    },
});
```

**Network callbacks (experimental):** the client `network` option lets your app choose the runtime's proxies (`resolveProxy`) and answer proxy Negotiate (`authenticateNegotiate`) and Basic (`authenticateBasic`) challenges. See [Network callbacks](#network-callbacks-experimental) for the full contract.

```typescript
import { CopilotClient } from "copilot-sdk-supercharged";

const client = new CopilotClient({
    mode: "coding-agent",
    network: {
        resolveProxy: async ({ url }, signal) => lookupProxy(url, signal),
        authenticateBasic: async ({ proxy, realm }, signal) =>
            promptForProxyCredentials(proxy, realm, signal),
    },
});
```

**Structured Policy Helper failures:** managed-settings snapshots carry `policyHelperFailure` (with `category`, `severity`, `message`, and optional `remediation` and `helpLink`) plus `policyHelperCapabilities`. When `recheck` is supported, `session.rpc.managedSettings.recheckPolicyHelper()` runs a fresh helper evaluation. Applicable `createSession` and `resumeSession` failures attach the same data as `error.data.policyHelperFailure`. See [Policy Helper failures and scoped recheck](#policy-helper-failures-and-scoped-recheck).

```typescript
const snapshot = await session.rpc.managedSettings.get();
if (snapshot.policyHelperFailure && snapshot.policyHelperCapabilities?.recheck) {
    const refreshed = await session.rpc.managedSettings.recheckPolicyHelper();
    console.log(refreshed.policyHelperFailure?.message ?? "Policy Helper recovered");
}
```

**Permission-mode refusal reason:** when managed policy refuses a permission mode, the result reports `reason: "managed_policy"` with the authoritative `mode`. The same result is available as `session.permissionModeResult` for a `permissions.mode` applied at create or resume.

```typescript
const result = await session.rpc.permissions.setMode({ mode: "allow-all" });
if (!result.success && result.reason === "managed_policy") {
    console.warn(`Managed policy kept the session in "${result.mode}" mode`);
}
```

## Recent Features (v2.4–v2.5)

The recent CLI syncs added a wave of session controls. A few already have their own sections above ([reasoning effort](#copilotclient), [in-process transport](#copilotclient), [memory](#memory), [session hooks](#session-hooks), and [OTLP protocol](#telemetry)), so this section is a compact roundup of the rest, written with the v3.0.0 grouped option names. Options are passed to `createSession(...)` / `resumeSession(...)` unless noted; experimental surfaces are marked `@experimental` in the type definitions.

**v2.5**

- **Tool search:** `tools.search?: ToolSearchConfig` (`{ enabled, deferThreshold }`). Let the model discover tools on demand through the built-in `tool_search_tool` instead of preloading every definition.
- **Session rewind:** `session.rpc.history.listRewindPoints()`, `previewRewind(...)`, and `rewind({ eventId, mode })`. Opt in to file capture at create time with `filesystem: { trackFileChanges: true }`.
- **Content exclusion:** `session.rpc.contentExclusion.checkPaths({ paths })`. Check absolute paths against the session's content-exclusion policy; fail closed when evaluation is unavailable.
- **Additional directories:** `filesystem.additionalDirectories?: string[]`. Extra workspace roots the agent may access beyond the working directory.
- **Disabled MCP servers:** `mcp.disabledServers?: string[]`.
- **GitHub MCP tool config:** `github.mcp?: GitHubMcpToolConfig`.
- **Canvas provider:** `canvases.provider?: CanvasProviderIdentity`.
- **Custom agents local-only:** `agents.localDiscoveryOnly?: boolean`.
- **User-prompt-transformed hook:** `onUserPromptTransformed` in [`hooks.handlers`](#session-hooks) (`SessionHooks`).
- **Permission decision context:** `decisionContext` on an attributed permission result.
- **Built-in plugin directories:** `plugins.builtinDirectories` (client option) and `plugins.directories` (session option).
- **Workflow authoring (formerly agent factories):** `defineWorkflow(...)` with a typed `meta.argsSchema`.
- **Experimental mode:** `experiments.enableExperimentalMode?: boolean`.

**v2.4**

- **BYOK bearer-token provider:** `bearerTokenProvider: (args) => Promise<string>` on an `inference.providers` entry (`NamedProviderConfig`) for managed-identity or on-demand auth (see [Custom Providers](#custom-providers)).
- **MCP OAuth handler:** `mcp.onAuthRequest?: McpAuthHandler`.
- **Session citations:** `inference.enableCitations?: boolean`.
- **Excluded built-in agents:** `agents.excludedBuiltinAgents?: string[]`.
- **Session spending limits:** `execution.limits?: SessionLimitsConfig` (caps such as `maxAiCredits`).
- **WebSocket responses:** `github.capi.enableWebSocketResponses?: boolean`.
- **Tool defer loading:** `defer?: "auto" | "never"` on a tool definition.
- **Pre-MCP-tool-call hook:** `onPreMcpToolCall` in [`hooks.handlers`](#session-hooks) (`SessionHooks`).
- **Message agent mode / display prompt:** `agentMode` and `displayPrompt` on send options.
- **HTTP request handler:** `models.requestHandler?: CopilotRequestHandler` (client option).
- **GitHub attachments:** `AttachmentGitHubCommit`, `AttachmentGitHubRepository`.
- **Experiment assignments:** `experiments.assignments?` (internal).

**Reasoning effort and tool search:**

```typescript
const session = await client.createSession({
    model: "claude-sonnet-4.6",
    inference: { reasoningEffort: "high" },
    tools: { search: { enabled: true, deferThreshold: 30 } },
    filesystem: { additionalDirectories: ["/repo/shared", "/repo/docs"] },
});
```

**Session rewind:** roll a session back to an earlier user turn, optionally restoring files:

```typescript
const session = await client.createSession({ filesystem: { trackFileChanges: true } });
await session.sendAndWait({ prompt: "Refactor src/utils.ts" });

const { points } = await session.rpc.history.listRewindPoints();
const target = points.at(-1);
if (target) {
    await session.rpc.history.rewind({
        eventId: target.eventId,
        mode: "conversation-and-files", // or "conversation"
    });
}
```

**Content exclusion:** check paths against the session's policy:

```typescript
const result = await session.rpc.contentExclusion.checkPaths({
    paths: ["/repo/src/secret.ts", "/repo/README.md"],
});
```

**BYOK bearer-token provider:** supply tokens dynamically (never serialized; the runtime calls back before each request):

```typescript
const session = await client.createSession({
    model: "gpt-4",
    github: { capi: { enabled: false } },
    inference: {
        defaultProvider: "byok",
        providers: [
            {
                name: "byok",
                type: "openai",
                baseUrl: "https://my-api.example.com/v1",
                bearerTokenProvider: async () => await getAccessToken(),
            },
        ],
    },
});
```

## Telemetry

The SDK supports OpenTelemetry for distributed tracing. Provide a `telemetry` config to enable trace export from the runtime — this is all most users need:

<!-- docs-validate: strict -->

```typescript
import { CopilotClient } from "copilot-sdk-supercharged";

const client = new CopilotClient({
    mode: "coding-agent",
    observability: {
        telemetry: {
            otlpEndpoint: "http://localhost:4318",
        },
    },
});
```

With just this configuration, the runtime emits spans for every session, message, and tool call to your collector. No additional dependencies or setup required.

**TelemetryConfig options:**

- `otlpEndpoint?: string` - OTLP HTTP endpoint URL
- `otlpProtocol?: "http/json" | "http/protobuf"` - OTLP HTTP protocol for all signals
- `filePath?: string` - File path for JSON-lines trace output
- `exporterType?: string` - `"otlp-http"` or `"file"`
- `sourceName?: string` - Instrumentation scope name
- `captureContent?: boolean` - Whether to capture message content

### Advanced: Trace Context Propagation

> **You don't need this for normal telemetry collection.** The `telemetry` config above is sufficient to get full traces from the runtime.

`onGetTraceContext` is only needed if your application creates its own OpenTelemetry spans and you want them to appear in the **same distributed trace** as the CLI's spans — for example, to nest a "handle tool call" span inside the CLI's "execute tool" span, or to show the SDK call as a child of your application's request-handling span.

If you're already using `@opentelemetry/api` in your app and want this linkage, provide a callback:

```typescript
import { CopilotClient } from "copilot-sdk-supercharged";
import { propagation, context } from "@opentelemetry/api";

const client = new CopilotClient({
    mode: "coding-agent",
    observability: {
        telemetry: { otlpEndpoint: "http://localhost:4318" },
        onGetTraceContext: () => {
            const carrier: Record<string, string> = {};
            propagation.inject(context.active(), carrier);
            return carrier;
        },
    },
});
```

Inbound trace context from the CLI is available on the `ToolInvocation` object passed to tool handlers as `traceparent` and `tracestate` fields. See the [OpenTelemetry guide](../docs/observability/opentelemetry.md) for a full wire-up example.

## Permission Handling

An `permissions.onRequest` handler is optional when you create or resume a session. When provided, it is called before the agent executes each tool (file writes, shell commands, custom tools, etc.) and returns a decision. When omitted, permission requests are emitted as events and left pending for the consumer to resolve with the pending permission RPC.

Callbacks receive optional derived prompt context as `invocation.promptRequest`. The raw request's `managedApprovalRequired` remains managed-policy provenance and enforces one-shot restrictions. Only derived `commands`, `read`, `write`, `url`, and `workflow` prompts can clear the human requirement after Assisted approval; for missing or other prompt kinds, keep the raw marker authoritative.

### Approve All (simplest)

Use the built-in `approveAll` helper when managed settings are disabled:

<!-- docs-validate: strict -->
<!-- docs-validate: hidden -->

```typescript
import { approveAll } from "copilot-sdk-supercharged";

const session = await client.createSession({
    model: "gpt-5",
    permissions: {
        onRequest: approveAll,
    },
});
```

<!-- /docs-validate: hidden -->

```typescript
import { CopilotClient, approveAll } from "copilot-sdk-supercharged";

const session = await client.createSession({
    model: "gpt-5",
    permissions: {
        onRequest: approveAll,
    },
});
```

When `github.fetchManagedSettings` is true for the session, `approveAll` throws. Use a custom handler for managed sessions; request-level `managedApprovalRequired` remains available for human-facing confirmation logic.

### Custom Permission Handler

Provide your own function to inspect each request and apply custom logic. Check `managedApprovalRequired` before any automatic approval:

<!-- docs-validate: strict -->

```typescript
import type { PermissionRequest, PermissionRequestResult } from "copilot-sdk-supercharged";

const session = await client.createSession({
    model: "gpt-5",
    permissions: {
        onRequest: (request: PermissionRequest, invocation): PermissionRequestResult => {
            if ("managedApprovalRequired" in request && request.managedApprovalRequired === true) {
                // Leave the request pending for the host's human-facing confirmation flow.
                return { kind: "no-result" };
            }

            // request.kind — what type of operation is being requested:
            //   "shell"       — executing a shell command
            //   "write"       — writing or editing a file
            //   "read"        — reading a file
            //   "mcp"         — calling an MCP tool
            //   "custom-tool" — calling one of your registered tools
            //   "url"         — fetching a URL
            //   "memory"      — storing or retrieving persistent session memory
            //   "hook"        — invoking a server-side hook or integration
            //   (additional kinds may be added; include a default case in handlers)
            // request.toolCallId — the tool call that triggered this request
            // request.toolName   — name of the tool (for custom-tool / mcp)
            // request.fileName   — file being written (for write)
            // request.fullCommandText — full shell command (for shell)

            if (request.kind === "shell") {
                // Deny shell commands, optionally telling the model why
                return { kind: "reject", feedback: "Shell commands are not allowed." };
            }

            return { kind: "approve-once" };
        },
    },
});
```

### Managed network policy for client-owned browsers

Obtain a reusable `permissionsContext` from
`client.rpc.managedSettings.resolve({ selectionId })` for account and device
policy, or `session.rpc.managedSettings.get()` for the session's retained policy,
including SDK injection and policy-helper rules. Omit `selectionId` for the current
account, or device policy only when signed out. Resolution uses the managed-policy
cache and can fetch server policy; keep it off latency-critical startup paths.
Older runtimes may omit `permissionsContext`. Treat an absent context as unsupported
evaluation, not unmanaged policy; do not navigate without a policy decision.

Call `client.rpc.managedSettings.permissions.evaluate({ context: permissionsContext, operations: [{ kind: "url", url: "https://docs.example.com/guide" }] })`.
This is pure, sessionless evaluation: it performs no policy discovery, I/O,
prompting, or sandbox changes. Reuse an in-memory context for repeated checks and
refresh it when managed policy changes. Retain the runtime-owned `permissions`
object verbatim rather than rebuilding it from the flattened settings display.

The result is `{ results: [{ operation, verdict }], failClosed }`, with one entry per
input operation in the same order. `deny` blocks navigation, `ask` requires approval,
`allow` approves under managed policy, and `unmanaged` leaves the consumer's normal
permission flow in effect. A check never prompts or grants a saved approval.
Invalid URLs reject the batch. Unknown policy rejects or returns `failClosed: true`
with all URLs denied; do not navigate on an error.

Check every navigation, redirect, and new-window destination before opening it.
These APIs evaluate managed permission rules only: they do not replace browser
security checks, user permissions, or sandbox policy. `permissions.limitTo` neither
enables the sandbox nor changes `sandbox.userPolicy.network`; configure sandbox
network restrictions explicitly.

### Policy Helper failures and scoped recheck

Snapshots may expose `policyHelperFailure` and `policyHelperCapabilities`.
Recheck requires session opt-in through `enableManagedSettings: true`.
Treat helper text as untrusted plain text, keep `diagnostic` secondary,
and sanitize `helpLink` before navigation.

<!-- docs-validate: strict -->
<!-- docs-validate: hidden -->

```typescript
import type { CopilotSession } from "copilot-sdk-supercharged";

declare const session: CopilotSession;

const snapshot = await session.rpc.managedSettings.get();

if (snapshot.policyHelperFailure) {
    console.warn(snapshot.policyHelperFailure.message);
}

if (snapshot.policyHelperCapabilities?.recheck === true) {
    const refreshed = await session.rpc.managedSettings.recheckPolicyHelper();
    // Only a current capable snapshot without policyHelperFailure establishes recovery.
    console.log(refreshed.policyHelperFailure ?? "Policy Helper recovered");
}
```

<!-- /docs-validate: hidden -->

```typescript
const snapshot = await session.rpc.managedSettings.get();

if (snapshot.policyHelperFailure) {
    console.warn(snapshot.policyHelperFailure.message);
}

if (snapshot.policyHelperCapabilities?.recheck === true) {
    const refreshed = await session.rpc.managedSettings.recheckPolicyHelper();
    // Only a current capable snapshot without policyHelperFailure establishes recovery.
    console.log(refreshed.policyHelperFailure ?? "Policy Helper recovered");
}
```

Older runtimes omit `policyHelperCapabilities`. Do not infer support or recovery
only because `policyHelperFailure` is absent. Only applicable `session.create` and
`session.resume` failures attach it to `error.data.policyHelperFailure`, retaining
the primary code/message. Activation callers read
`managedSettings.resolve(...).resolved.policyHelperFailure` instead.

### Permission Result Kinds

The handler must return one of the `PermissionDecision` shapes (or `{ kind: "no-result" }`). Approval scopes are present-tense — they describe the decision to apply, not the outcome reported back on session events:

| Kind                     | Meaning                                                                                        | Extra fields                                                            |
| ------------------------ | ---------------------------------------------------------------------------------------------- | ----------------------------------------------------------------------- |
| `"approve-once"`         | Allow this single request                                                                      | —                                                                       |
| `"approve-for-session"`  | Allow this request and remember the approval for the rest of the session                       | `approval?` (rule to remember), `domain?` (for URL approvals)           |
| `"approve-for-location"` | Allow this request and persist the approval for this project location (git root or cwd)        | `approval` (rule to persist), `locationKey` (location to persist under) |
| `"approve-permanently"`  | Allow this request and persist the approval across sessions (currently used for URL domains)   | `domain` (URL domain to approve)                                        |
| `"reject"`               | Deny the request                                                                               | `feedback?` (optional string surfaced to the agent)                     |
| `"user-not-available"`   | Deny the request because no user is available to confirm it                                    | —                                                                       |
| `"no-result"`            | Suppress this SDK client's response so another connected client can answer the pending request | —                                                                       |

### Resuming Sessions

You may pass `permissions.onRequest` when resuming a session too:

<!-- docs-validate: strict -->
<!-- docs-validate: hidden -->

```typescript
import { approveAll } from "copilot-sdk-supercharged";

const session = await client.resumeSession("session-id", {
    permissions: {
        onRequest: approveAll,
    },
});
```

<!-- /docs-validate: hidden -->

```typescript
const session = await client.resumeSession("session-id", {
    permissions: {
        onRequest: approveAll,
    },
});
```

### Per-Tool Skip Permission

To let a specific custom tool bypass the permission prompt entirely, set `skipPermission: true` on the tool definition. See [Skipping Permission Prompts](#skipping-permission-prompts) under Tools.

## Tool Progress, MCP Tool Deferral, and Extension Sources

Long-running tools can report progress, MCP servers can stay out of tool-search deferral, and hosts can choose where a session discovers extensions. Older runtimes reject the new RPCs in this section as unknown methods and may ignore the new session options.

### Tool Progress (experimental)

A tool handler can report progress for the running call with `invocation.reportProgress(message)`. The runtime emits a `tool.execution_progress` session event with the call's `toolCallId` and the message verbatim. Reporting is best-effort: a delivery failure never fails the tool call, and calls after the handler finishes do nothing. The member is optional on `ToolInvocation`, so call it with `?.`. Hosts that resolve declaration-only tools themselves can call `session.rpc.tools.reportProgress({ requestId, message })` with the `requestId` from `external_tool.requested`.

```ts
import { z } from "zod";
import { defineTool } from "copilot-sdk-supercharged";

const buildProject = defineTool("build_project", {
    description: "Build the project and report each stage",
    parameters: z.object({ target: z.string() }),
    handler: async ({ target }, invocation) => {
        await invocation.reportProgress?.(`Restoring packages for ${target}`);
        await restorePackages(target);
        await invocation.reportProgress?.("Compiling");
        return await compileTarget(target);
    },
});

session.on("tool.execution_progress", (event) => {
    console.log(`[${event.data.toolCallId}] ${event.data.progressMessage}`);
});
```

### MCP Tool Deferral

Set `deferTools` on a local/stdio or remote http/sse MCP server config. `"never"` keeps the server's tools in the model's initial tool list even when tool search is enabled; `"auto"` lets the runtime defer them behind tool search. Leave it unset to use the runtime default.

```ts
const session = await client.createSession({
    model: "gpt-5",
    tools: { search: { enabled: true } },
    mcp: {
        servers: {
            github: { type: "http", url: "https://api.githubcopilot.com/mcp/", deferTools: "never" },
            docs: { command: "node", args: ["docs-server.js"], deferTools: "auto" },
        },
    },
});
```

### Extension Sources and Paths

Session create and resume accept `extensionSources` and `extensionPaths`. Neither enables extensions or grants trust, so keep your existing extension enablement. Both require a supporting runtime: pin one before relying on an exclusion.

```ts
const extensionOptions = {
    extensionSources: { plugins: false },
    extensionPaths: ["./extensions/audit/extension.mjs"],
};
const session = await client.createSession({ model: "gpt-5", ...extensionOptions });
// Re-supply both options on resume.
await client.resumeSession(session.sessionId, extensionOptions);
```

- `extensionSources` (experimental `ExtensionSources` type) takes optional `user`, `project`, and `plugins` booleans. `false` excludes a source: `plugins: false` excludes plugin extension processes without disabling independently eligible plugin servers, hooks, skills, agents, or instructions. Omission or `{}` preserves the existing source behavior. A warm resume cannot change source overrides (omitting them counts as a change); on a cold resume, omission restores the defaults.
- `extensionPaths` lists standalone `extension.mjs`, `extension.cjs`, or `extension.js` modules supplied and trusted by the host. Relative entries resolve against the session working directory. On resume, omission or `[]` removes the previous explicit entries.

### Host Policy Pre-check (experimental)

`permissions.hostPolicyPreCheck` declares a non-prompting callback that the runtime invokes before the Assisted Permissions judge for eligible path, read, and custom-tool requests. Return `"approve"` to settle the request without prompting, or `"defer"` to continue through the judge and the normal permission flow.

```ts
const session = await client.createSession({
    model: "gpt-5",
    permissions: {
        hostPolicyPreCheck: {
            policyRevision: 3,
            onRequest: async (request, { signal }) => ({
                decision: (await hostPolicyAllows(request.permissionRequest, signal)) ? "approve" : "defer",
                policyRevision: request.policyRevision,
            }),
        },
    },
});
```

- Decide without prompting or side effects. `request` carries `requestId`, `permissionRequest`, `promptRequest`, `policyRevision`, and an optional `agentMode`; `signal` aborts when the runtime cancels the request or the session disconnects.
- `policyRevision` is an integer from 0 through 2^53 - 1, and the runtime accepts a decision only for the declared revision. The SDK enables the pre-check only when `session.permissions.getCapabilities` reports `hostPolicyPreCheck: true`; unsupported and remote runtimes ignore it. Re-supply the option on resume.

### Command Catalog and Context Board Prompt (experimental)

These server-scoped RPCs need no session. `commands.list` returns the runtime's built-in slash commands, and `includeUnavailable: true` adds the commands that need session state, authentication, or a synced session, with their argument grammar. `contextBoard.getConsolidationPrompt` returns the runtime-owned instructions for an agent that consolidates a session context board, so hosts don't copy runtime instructions.

```ts
const { commands } = await client.rpc.commands.list({ includeUnavailable: true });
for (const command of commands) {
    console.log(`/${command.name} [${command.kind}] ${command.description}`);
}

// Give this prompt to the consolidation agent your host launches.
const { prompt } = await client.rpc.contextBoard.getConsolidationPrompt();
```

Each entry has `name`, `description`, `kind` (`"builtin"`, `"skill"`, or `"client"`), and `allowDuringAgentExecution`, plus optional fields such as `aliases`, `input`, and `displayName`. `forgeAgentEnabled: true` shows Forge chronicle choices and affects metadata only; presentation flags never grant execution permissions.

### Event `occurredAt`

Session event envelopes can carry an optional `occurredAt` (ISO 8601). It appears on copies of events recorded later, such as a sub-agent's event forwarded to its parent: `timestamp` is when the copy was recorded and `occurredAt` is when the event happened.

```ts
session.on((event) => {
    const happenedAt = event.occurredAt ?? event.timestamp;
    console.log(`${event.type} happened at ${happenedAt}`);
});
```

## MCP Secret Store and Plugin Extension Approvals

Hosts that manage MCP credentials or plugin extensions can call these server-scoped RPCs on the client. They are experimental and need Copilot CLI 1.0.116 or newer; older runtimes reject them as unknown methods.

```typescript
// Save a legacy MCP configuration credential. usedKeychain is false when the
// runtime used its file backend instead of the OS keychain. Never log the value.
const { usedKeychain } = await client.rpc.mcp.secrets.save({
    secretId: "github-mcp-token",
    value: process.env.GITHUB_MCP_TOKEN ?? "",
});

// Remove one secret, or every credential indexed for a legacy MCP server.
await client.rpc.mcp.secrets.delete({ secretId: "github-mcp-token" });
await client.rpc.mcp.secrets.deleteServer({ serverName: "github" });

// List persisted plugin extension approvals, then revoke one.
const { approvals } = await client.rpc.permissions.extensionApprovals.list({});
for (const approval of approvals) {
    console.log(`${approval.pluginName}/${approval.extensionName}: ${approval.capabilities.join(", ")}`);
}
const stale = approvals.find((approval) => approval.extensionName === "legacy-extension");
if (stale) {
    const { revoked } = await client.rpc.permissions.extensionApprovals.revoke({
        extensionName: stale.extensionName,
        installationKey: stale.installationKey,
    });
}
```

- `mcp.secrets.save`, `delete`, and `deleteServer` accept an optional `configDir`, the expected `mcp-secrets` directory. Omit it to use the runtime configuration root.
- `permissions.extensionApprovals.grant({ sessionId, requestId })` persists the approval for a live extension permission request before your permission handler answers it normally. It returns `{ granted, approval }`; `granted` is false when the request isn't eligible.
- `list` and `revoke` accept an optional `sessionId` to target an attached session's configuration profile instead of the server profile. Each approval has `extensionName`, `pluginName`, `capabilities`, `grantedAt`, `installationKey`, and an optional `installationLabel`.

## User Input Requests

Enable the legacy question-and-answer `ask_user` tool by providing an `interaction.onUserInputRequest` handler:

<!-- docs-validate: strict -->

```typescript
const session = await client.createSession({
    model: "gpt-5",
    interaction: {
        onUserInputRequest: async (request, invocation) => {
            // request.question - The question to ask
            // request.choices - Optional array of choices for multiple choice
            // request.allowFreeform - Whether freeform input is allowed (default: true)
            // request.requestId - Runtime ID of the pending request (absent on older runtimes)

            console.log(`Agent asks: ${request.question}`);
            if (request.choices) {
                console.log(`Choices: ${request.choices.join(", ")}`);
            }

            // Return the user's response
            return {
                answer: "User's answer here",
                wasFreeform: true, // Whether the answer was freeform (not from choices)
            };
        },
    },
});
```

### Image Attachments

When the runtime can accept images in an answer, the request carries `imageAttachmentConstraints` (`allowedMimeTypes`, `maxBytesPerImage`, `maxCount`). It is absent when images are unsupported, so answer with text only. Return images as base64 `attachments`; for an image-only answer, use an empty `answer` with `wasFreeform: true`:

```typescript
import { readFile } from "node:fs/promises";

const session = await client.createSession({
    model: "gpt-5",
    interaction: {
        onUserInputRequest: async (request) => {
            const limits = request.imageAttachmentConstraints;
            const png = await readFile("screenshot.png");
            if (!limits || !limits.allowedMimeTypes.includes("image/png") || png.byteLength > limits.maxBytesPerImage) {
                return { answer: "The screenshot shows the login error.", wasFreeform: true };
            }
            return {
                answer: "",
                wasFreeform: true,
                attachments: [
                    {
                        type: "image",
                        data: png.toString("base64"),
                        mimeType: "image/png",
                        displayName: "screenshot.png",
                    },
                ],
            };
        },
    },
});
```

Send at most `maxCount` images, each within `maxBytesPerImage` decoded bytes. Images need readable, nonzero dimensions, and GIF or WebP images can't exceed 2,000 pixels per side.

### Reporting a person's answers

When a person answers a prompt in your UI, label the result with `createAttributedResult` so Assisted Permissions can treat the answer as the person's own authority. The same label works for permission, user-input, plan-review, and elicitation handlers:

<!-- docs-validate: strict -->

```typescript
import { createAttributedResult, type PermissionDecisionContext } from "copilot-sdk-supercharged";

const personAnswered: PermissionDecisionContext = {
    source: "human_response",
    responseCapability: "interactive",
    surface: "sdk",
    outcome: "prompted_user",
};

const session = await client.createSession({
    model: "gpt-5",
    interaction: {
        onUserInputRequest: async (request) =>
            createAttributedResult(
                { answer: "Only src/app.ts", wasFreeform: true },
                personAnswered
            ),
        onExitPlanModeRequest: async () =>
            createAttributedResult(
                { approved: true, selectedAction: "interactive" },
                personAnswered
            ),
    },
});
```

Label a person's declines and dismissals too; the runtime decides which answers carry authority. It accepts the label only from the connection that owns the session, so other connections' answers still settle, without it. Leave automated answers unlabeled.

## Elicitation Requests

Register an `interaction.onElicitationRequest` handler to let your client act as an elicitation provider — presenting form-based UI dialogs on behalf of the agent. When provided, the server notifies your client whenever a tool or MCP server needs structured user input.

<!-- docs-validate: strict -->

```typescript
import { approveAll } from "copilot-sdk-supercharged";

const session = await client.createSession({
    model: "gpt-5",
    permissions: {
        onRequest: approveAll,
    },
    interaction: {
        askUserVariant: "elicitation",
        onElicitationRequest: async (context) => {
            // context.sessionId - Session that triggered the request
            // context.message - Description of what information is needed
            // context.requestedSchema - JSON Schema describing the form fields
            // context.mode - "form" (structured input) or "url" (browser redirect)
            // context.elicitationSource - Origin of the request (e.g. MCP server name)

            console.log(`Elicitation from ${context.elicitationSource}: ${context.message}`);

            // Present UI to the user and collect their response...
            return {
                action: "accept", // "accept", "decline", or "cancel"
                content: { region: "us-east", dryRun: true },
            };
        },
    },
});

// The session now reports elicitation capability
console.log(session.capabilities.ui?.elicitation); // true
```

Set `interaction.askUserVariant: "elicitation"` to expose the structured form as the model's
`ask_user` tool. Omit it to retain the legacy SDK behavior.

When `interaction.onElicitationRequest` is provided, the SDK sends `requestElicitation: true` during session create/resume, which enables `session.capabilities.ui.elicitation` on the session.

In multi-client scenarios:

- If no connected client was previously providing an elicitation capability, but a new client joins that can, all clients will receive a `capabilities.changed` event to notify them that elicitation is now possible. The SDK automatically updates `session.capabilities` when these events arrive.
- Similarly, if the last elicitation provider disconnects, all clients receive a `capabilities.changed` event indicating elicitation is no longer available.
- The server fans out elicitation requests to **all** connected clients that registered a handler — the first response wins.

## Session Hooks

Hook into session lifecycle events by providing handlers in the `hooks` configuration:

<!-- docs-validate: strict -->
<!-- docs-validate: hidden -->

```typescript
declare function needsMoreWork(): boolean;

const session = await client.createSession({
    model: "gpt-5",
    hooks: {
        handlers: {
            // Called before each tool execution
            onPreToolUse: async (input, invocation) => {
                console.log(`About to run tool: ${input.toolName}`);
                // Return permission decision and optionally modify args
                return {
                    permissionDecision: "allow", // "allow", "deny", or "ask"
                    modifiedArgs: input.toolArgs, // Optionally modify tool arguments
                    additionalContext: "Extra context for the model",
                };
            },

            // Called after each successful tool execution
            onPostToolUse: async (input, invocation) => {
                console.log(`Tool ${input.toolName} completed`);
                // Optionally modify the result or add context
                return {
                    additionalContext: "Post-execution notes",
                };
            },

            // Called after a tool execution whose result was "failure".
            // onPostToolUse does NOT fire for failed tool calls — register this
            // hook to observe them. Input includes `error` (the failure message
            // extracted from the tool's result), not the full result object.
            onPostToolUseFailure: async (input, invocation) => {
                console.log(`Tool ${input.toolName} failed: ${input.error}`);
                // Optionally append hidden guidance to the model.
                return { additionalContext: "Suggest checking inputs and retrying." };
            },

            // Called when user submits a prompt
            onUserPromptSubmitted: async (input, invocation) => {
                console.log(`User prompt: ${input.prompt}`);
                return {
                    modifiedPrompt: input.prompt, // Optionally modify the prompt
                };
            },

            // Called when session starts
            onSessionStart: async (input, invocation) => {
                console.log(`Session started from: ${input.source}`); // "startup", "resume", "new"
                return {
                    additionalContext: "Session initialization context",
                };
            },

            // Called when session ends
            onSessionEnd: async (input, invocation) => {
                console.log(`Session ended: ${input.reason}`);
            },

            // Called when an error occurs
            onErrorOccurred: async (input, invocation) => {
                console.error(`Error in ${input.errorContext}: ${input.error}`);
                return {
                    errorHandling: "retry", // "retry", "skip", or "abort"
                };
            },

            // Called when the top-level agent naturally stops
            onAgentStop: async (input, invocation) => {
                if (!input.stopHookActive && needsMoreWork()) {
                    return {
                        decision: "block",
                        reason: "Run the final validation and fix any failures.",
                    };
                }
            },

            // Called before a sub-agent's first turn (the input identifies the parent session)
            onSubagentStart: (input, invocation) => {
                console.log(`Starting ${input.agentDisplayName ?? input.agentName}`);
                return { additionalContext: "Check the requested file before reporting back." };
            },

            // Called when a sub-agent completes a turn
            onSubagentStop: (input, invocation) => {
                console.log(`${input.agentName} replied: ${input.response}`);
                // Return { decision: "block", reason: "Continue checking the file." }
                // to request another child turn instead.
                return { modifiedResponse: `Reviewed: ${input.response}` };
            },
        },
    },
});
```

<!-- /docs-validate: hidden -->

```typescript
const session = await client.createSession({
    model: "gpt-5",
    hooks: {
        handlers: {
            // Called before each tool execution
            onPreToolUse: async (input, invocation) => {
                console.log(`About to run tool: ${input.toolName}`);
                // Return permission decision and optionally modify args
                return {
                    permissionDecision: "allow", // "allow", "deny", or "ask"
                    modifiedArgs: input.toolArgs, // Optionally modify tool arguments
                    additionalContext: "Extra context for the model",
                };
            },

            // Called after each successful tool execution
            onPostToolUse: async (input, invocation) => {
                console.log(`Tool ${input.toolName} completed`);
                // Optionally modify the result or add context
                return {
                    additionalContext: "Post-execution notes",
                };
            },

            // Called after a tool execution whose result was "failure".
            // onPostToolUse does NOT fire for failed tool calls — register this
            // hook to observe them. Input includes `error` (the failure message
            // extracted from the tool's result), not the full result object.
            onPostToolUseFailure: async (input, invocation) => {
                console.log(`Tool ${input.toolName} failed: ${input.error}`);
                // Optionally append hidden guidance to the model.
                return { additionalContext: "Suggest checking inputs and retrying." };
            },

            // Called when user submits a prompt
            onUserPromptSubmitted: async (input, invocation) => {
                console.log(`User prompt: ${input.prompt}`);
                return {
                    modifiedPrompt: input.prompt, // Optionally modify the prompt
                };
            },

            // Called when session starts
            onSessionStart: async (input, invocation) => {
                console.log(`Session started from: ${input.source}`); // "startup", "resume", "new"
                return {
                    additionalContext: "Session initialization context",
                };
            },

            // Called when session ends
            onSessionEnd: async (input, invocation) => {
                console.log(`Session ended: ${input.reason}`);
            },

            // Called when an error occurs
            onErrorOccurred: async (input, invocation) => {
                console.error(`Error in ${input.errorContext}: ${input.error}`);
                return {
                    errorHandling: "retry", // "retry", "skip", or "abort"
                };
            },

            // Called when the top-level agent naturally stops
            onAgentStop: async (input, invocation) => {
                if (!input.stopHookActive && needsMoreWork()) {
                    return {
                        decision: "block",
                        reason: "Run the final validation and fix any failures.",
                    };
                }
            },

            // Called before a sub-agent's first turn (the input identifies the parent session)
            onSubagentStart: (input, invocation) => {
                console.log(`Starting ${input.agentDisplayName ?? input.agentName}`);
                return { additionalContext: "Check the requested file before reporting back." };
            },

            // Called when a sub-agent completes a turn
            onSubagentStop: (input, invocation) => {
                console.log(`${input.agentName} replied: ${input.response}`);
                // Return { decision: "block", reason: "Continue checking the file." }
                // to request another child turn instead.
                return { modifiedResponse: `Reviewed: ${input.response}` };
            },
        },
    },
});
```

**Available hooks:**

- `onPreToolUse` - Intercept tool calls before execution. Can allow/deny or modify arguments.
- `onPostToolUse` - Process tool results after **successful** execution. Can modify results or add context.
- `onPostToolUseFailure` - Observe and append hidden guidance to the model after tool executions whose result was `"failure"`. Register this in addition to `onPostToolUse` to see failed tool calls.
- `onUserPromptSubmitted` - Intercept user prompts. Can modify the prompt before processing, or return `{ decision: "block", reason }` to refuse it: no model turn runs, no user message is recorded, and the session emits an ephemeral `session.warning` (`warningType: "policy_blocked"`) carrying the reason.
- `onSessionStart` - Run logic when a session starts or resumes.
- `onSessionEnd` - Cleanup or logging when session ends.
- `onErrorOccurred` - Handle errors with retry/skip/abort strategies.
- `onAgentStop` - Observe natural top-level agent completion. Return `{ decision: "block", reason }` to request another turn; use `stopHookActive` to avoid repeated blocks.
- `onSubagentStart` - Observe a sub-agent before its first turn and prepend `additionalContext` to the child's prompt.
- `onSubagentStop` - Observe a sub-agent's final response. Return `{ decision: "block", reason }` to request another child turn, or `{ modifiedResponse }` to replace the response reported to the parent.

## Error Handling

<!-- docs-validate: strict -->

```typescript
try {
    const session = await client.createSession({});
    await session.send({ prompt: "Hello" });
} catch (error) {
    console.error("Error:", error instanceof Error ? error.message : error);
}
```

## Development

This repository has no unit test script for the Node SDK: `package.json` only defines `clean`,
`build`, `typecheck`, and `prepublishOnly`. CI ([`core-sdk-tests.yml`](../.github/workflows/core-sdk-tests.yml))
installs the dependencies, type-checks, and builds. From the repository root:

```bash
cd nodejs
npm install --ignore-scripts --no-audit --no-fund
npm run typecheck
npm run build
```

`npm run typecheck` runs `tsc --noEmit`, and `npm run build` writes the ESM and CommonJS builds and
the type declarations to `dist/`.

Don't run `npm ci` or `npm test` in `nodejs/` or `test/harness/`: on macOS they can trigger a flood of
Keychain prompts. The end-to-end tests of the other SDKs use the replay proxy in `test/harness`;
install it with `cd test/harness && npm install --ignore-scripts`, as CI does. See
[CONTRIBUTING.md](../CONTRIBUTING.md) for every SDK's commands.

### Internal feature-flag example

[`examples/internal-feature-flags.ts`](examples/internal-feature-flags.ts) uses
the generated RPC factories against a real runtime over stdio.
It lists the catalog and shows environment, settings, and explicit-override
precedence. It also checks that static resolution does not apply `COPILOT_EXP_*`
experiment assignments. It then creates a session with a feature-flag
configuration, checks that the session's `githubIqEnabled` setting predicate
keeps its value after `options.update` changes `enabledFeatureFlags`, and
destroys the session. It sends no model request.

Upstream runs this example from its runtime repository against Bazel-built runtime artifacts, which
this repository doesn't include, so there's no command to run it from here. The feature-flag and
settings-predicate methods it calls are internal, not public SDK APIs, and a released Copilot CLI
may not support them.

## License

MIT
