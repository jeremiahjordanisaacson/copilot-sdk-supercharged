# Copilot Python SDK

Python SDK for programmatic control of GitHub Copilot CLI via JSON-RPC.

## Prerequisites

To use the SDK, you'll need:

- Python 3.11+

## Installation

```bash
pip install copilot-sdk-supercharged
```

To include OpenTelemetry support:

```bash
pip install "copilot-sdk-supercharged[telemetry]"
```

## Runtime

Published wheels pin the runtime version; after installing, pre-download the
matching native bundle:

```bash
python -m copilot download-runtime --in-process
```

This downloads the platform release package, verifies it against the release's
`SHA256SUMS.txt`, and directly stages `copilot-runtime`, its adjacent `runtime.node`,
and the filtered hostless runtime assets locally without retaining the downloaded
archive. If you skip this step, the SDK performs the same staging automatically on
first use.

The `--in-process` option also creates a `copilot` compatibility entrypoint from `copilot-runtime`
inside the complete materialized bundle. Its adjacent `runtime.node` can then be
used for in-process hosting. That canonical staged library is reused, so this does
not download a second runtime artifact.

| Platform | Cache path                                                         |
| -------- | ------------------------------------------------------------------ |
| Linux    | `~/.cache/copilot-sdk/cli/<version>/prebuilds/<platform>/`         |
| macOS    | `~/Library/Caches/copilot-sdk/cli/<version>/prebuilds/<platform>/` |
| Windows  | `%LOCALAPPDATA%\copilot-sdk\cli\<version>\prebuilds\<platform>\`   |

### Environment variables

| Variable                        | Description                                                                          |
| ------------------------------- | ------------------------------------------------------------------------------------ |
| `COPILOT_CLI_PATH`              | Use this specific binary instead of downloading                                      |
| `COPILOT_CLI_EXTRACT_DIR`       | Override the version-specific cache directory                                        |
| `COPILOT_SKIP_CLI_DOWNLOAD`     | Set to `1` to disable auto-download                                                  |
| `COPILOT_CLI_DOWNLOAD_BASE_URL` | Override the GitHub Releases download URL used for the runtime package and checksums |

## Run the Sample

Try the interactive chat sample (from the repo root):

```bash
cd python/samples
python chat.py
```

## Quick Start

For experimental in-process AHP hosting, use `client.start_ahp_host(AhpHostOptions(...))`.
Set `authentication=AhpHostAuthentication(mode)` with `"github"`, `"none"`, or
`"custom"` in every client mode. Custom policies require a stable nonempty `require_identity`
and async `authenticate(request)`: return `AhpAuthenticationResult(identity, expires_at)`
with that exact identity and a future RFC3339 expiration, or `None` to reject.
The request contains the decrypted admission `token` and an `asyncio.Event`
(`cancellation_event`) set when validation ends. Exceptions reject access.
Import these handwritten types from `copilot`. Admission tokens never configure
GitHub authentication or inference. Factories receive trusted `request.authentication`
beside `request.config`, never inside it. Select `local_server=HostLocalServerOptions()`,
`github_environment=HostGitHubEnvironmentOptions(name="My app", compute_id="stable-installation-id")`
for Mission Control/WPS (GitHub authentication only), or both; import transports
from `copilot.rpc`. At least one transport is required. GitHub-only hosts have no
`url` or `token`; `host.environment_id` identifies their environment.
`await host.list_sessions()` lists live and dormant sessions. Top-level `compute_id`
reuses the durable catalog across transports and must match `github_environment.compute_id`.
Omitted local identities persist. Dormant application publications need a resume callback.
See [runtime-supervised AHP hosting](../docs/runtime-supervised-host.md) for creation
and resume callbacks, resident-session publication, ownership, and shared-snapshot E2Es.

```python
import asyncio

from copilot import CopilotClient
from copilot.session_events import (
    AssistantMessageData,
    SessionAutopilotStoppedData,
    SessionIdleData,
    SessionMode,
)
from copilot.session import PermissionHandler


async def main():
    # Client automatically starts on enter and cleans up on exit
    async with CopilotClient(mode="coding-agent") as client:
        # Create a session with automatic cleanup
        async with await client.create_session(
            model="gpt-5", permissions={"on_request": PermissionHandler.approve_all}
        ) as session:
            # Wait for non-Autopilot idle or this request's Autopilot stop
            request_id = None
            pending = []
            done = asyncio.Event()

            def observe(event):
                match event.data:
                    case AssistantMessageData() as data:
                        print(data.content)
                    case SessionIdleData() as data if data.mode != SessionMode.AUTOPILOT:
                        done.set()
                    case SessionAutopilotStoppedData() as data if (
                        request_id and data.request_id == request_id
                    ):
                        done.set()

            def on_event(event):
                if event.agent_id:
                    return
                if request_id is None and isinstance(
                    event.data, (SessionIdleData, SessionAutopilotStoppedData)
                ):
                    pending.append(event)
                else:
                    observe(event)

            session.on(on_event)
            request_id = await session.send("What is 2+2?")
            for event in pending:
                observe(event)
            pending.clear()
            await done.wait()


asyncio.run(main())
```

### Message source

Use `AgentMessageSource(agent_id)` for messages from an identified agent.
Use `source="system"` for application-internal context, not as a substitute for
agent provenance. Both `send` and `send_and_wait` accept the optional
`MessageSource` type:

```python
from copilot import AgentMessageSource, MessageSource

source: MessageSource = AgentMessageSource("reviewer")
await session.send("Review complete", source=source)
await session.send_and_wait("Review findings attached", source=source)
await session.send("Workspace context updated", source="system")
```

`AgentMessageSource` is immutable and requires a string ID. The SDK sends the ID
unchanged after the `agent-` prefix, so `"reviewer"` becomes `"agent-reviewer"`.
It does not trim whitespace, change case, or remove an existing prefix.

Use `AutomationMessageSource(automation_id)` for a turn sent on behalf of an
automation the user configured, such as a recurring check-in; it becomes
`automation-<id>`. An automation turn defines the session's task like a user message but carries no human authority; see [Message provenance](../docs/features/steering-and-queueing.md#message-provenance).

Leave source unset (or `None`) for ordinary human sends so the field stays omitted.
Use `"user"` when you need to set it explicitly. Source is independent of delivery
mode and does not replace the session's `system_message` configuration, set billing
flags, or use the notification API. `send_and_wait` can return `None` when the
request completes without an assistant message, at non-Autopilot idle or its
matching Autopilot stop; errors still propagate.
Sub-agent events remain visible to listeners but do not complete the wait
or supply its reply.

### Manual Resource Management

If you need more control over the lifecycle, you can call `start()`, `stop()`, and `disconnect()` manually:

For an SDK-owned stdio runtime, `stop()` and async context-manager exit request
shutdown, close stdin, and wait up to 10 seconds for the process to finish host
cleanup, including telemetry flushing. A process that does not exit is terminated,
then killed if necessary, with bounded waits. `force_stop()` skips graceful cleanup;
externally managed runtimes are not shut down.
It disconnects retained sessions locally, releases their registered callbacks, and
fails pending `send_and_wait()` calls without waiting for idle or their response timeout.
Disconnected sessions reject new event subscriptions.

```python
import asyncio

from copilot import CopilotClient
from copilot.session_events import (
    AssistantMessageData,
    SessionAutopilotStoppedData,
    SessionIdleData,
    SessionMode,
)
from copilot.session import PermissionHandler


async def main():
    client = CopilotClient(mode="coding-agent")
    await client.start()

    # approve_all is only valid when managed settings are disabled.
    session = await client.create_session(
        model="gpt-5", permissions={"on_request": PermissionHandler.approve_all}
    )

    request_id = None
    pending = []
    done = asyncio.Event()

    def observe(event):
        match event.data:
            case AssistantMessageData() as data:
                print(data.content)
            case SessionIdleData() as data if data.mode != SessionMode.AUTOPILOT:
                done.set()
            case SessionAutopilotStoppedData() as data if (
                request_id and data.request_id == request_id
            ):
                done.set()

    def on_event(event):
        if event.agent_id:
            return
        if request_id is None and isinstance(
            event.data, (SessionIdleData, SessionAutopilotStoppedData)
        ):
            pending.append(event)
        else:
            observe(event)

    session.on(on_event)
    request_id = await session.send("What is 2+2?")
    for event in pending:
        observe(event)
    pending.clear()
    await done.wait()

    # Clean up manually
    await session.disconnect()
    await client.stop()


asyncio.run(main())
```

## Features

- ✅ Full JSON-RPC protocol support
- ✅ stdio, TCP, and in-process (FFI) transports
- ✅ Real-time streaming events
- ✅ Session history with `get_events()`
- ✅ Type hints throughout
- ✅ Async/await native
- ✅ Async context manager support for automatic resource cleanup

### Skill providers (experimental)

Skill providers let a session serve skills from SDK-owned storage instead of
`SKILL.md` files on disk. Implement `SkillProvider`, return generated
`SkillProviderDescriptor` values from `list_skills()`, and return the skill
markdown from `read_skill(name)`. Both methods can be sync or async; keep sync
providers fast because they run on the event loop.

```python
import asyncio

from copilot import CopilotClient, RuntimeConnection, SkillProvider, SkillProviderDescriptor


class MemorySkills(SkillProvider):
    def list_skills(self):
        return [
            SkillProviderDescriptor(
                name="release-notes",
                description="Draft release notes from recent changes",
            )
        ]

    async def read_skill(self, name: str) -> str | None:
        if name != "release-notes":
            return None
        return "Draft concise release notes with highlights and migration notes."


async def main():
    async with CopilotClient(
        mode="empty", runtime=RuntimeConnection.for_default(base_directory="./.copilot-empty")
    ) as client:
        async with await client.create_session(
            tools={"available_tools": []}, skills={"enabled": True, "provider": MemorySkills()}
        ) as session:
            await session.send("Use /release-notes for this change set")


asyncio.run(main())
```

In `"empty"` mode, set `skills={"enabled": True}`; otherwise the provider is bound but
dormant. Providers are ephemeral and are not persisted, so pass `skills={"provider": ...}`
again to `resume_session()`. Cloud sessions do not support skill providers.
Providers must be safe for concurrent calls because the runtime may list or read
skills from multiple agent paths at the same time. When the runtime cancels a
call, for example after its 30-second limit or when the session disconnects, an
async provider's task is cancelled and receives `asyncio.CancelledError`. The
same happens when the connection closes or the client is force-stopped.

#### Supporting files (experimental)

To give a provider skill supporting files, such as scripts, references,
templates, and assets, set its descriptor's `directory` to the absolute path of
the folder that holds them:

```python
from copilot import SkillProviderDescriptor

SkillProviderDescriptor(
    name="release-notes",
    description="Writes release notes in the team's format.",
    directory="/srv/skills/release-notes",
)
```

When the skill is activated, the runtime lists the folder's files for the model.
See [Supporting files](../docs/features/skills.md#supporting-files-experimental) for details.

## API Reference

### CopilotClient

```python
from copilot import CopilotClient
from copilot.session import PermissionHandler

async with CopilotClient(mode="coding-agent") as client:
    async with await client.create_session(
        model="gpt-5", permissions={"on_request": PermissionHandler.approve_all}
    ) as session:

        def on_event(event):
            print(f"Event: {event.type}")

        session.on(on_event)
        await session.send("Hello!")

        # ... wait for events ...
```

> **Note:** For manual lifecycle management, see [Manual Resource Management](#manual-resource-management) above.

```python
from copilot import CopilotClient, RuntimeConnection

# Connect to an existing CLI server
client = CopilotClient(mode="coding-agent", runtime=RuntimeConnection.for_tcp("localhost", 3000))
```

**CopilotClient Constructor:**

<!-- docs-validate: hidden -->

```python
from copilot import CopilotClient

CopilotClient(mode="coding-agent")
CopilotClient(
    mode="coding-agent",
    observability={"log_level": "debug"},
    github={"token": "token"},
)
```

<!-- /docs-validate: hidden -->

```python
CopilotClient(mode="coding-agent")  # resolve the deployment's current runtime default
CopilotClient(mode="coding-agent", observability={"log_level": "debug"}, github={"token": "token"})
```

All options are keyword-only. Feature settings use nested dictionaries;
`CreateSessionOptions` and `ResumeSessionOptions` type those session dictionaries.
Dotted names below identify group leaves, not flat keywords.
Grouped create/resume RPC payloads require protocol 4 runtimes.

- `runtime` (RuntimeConnection | None): How to reach the runtime. Use
  `RuntimeConnection.for_spawned_stdio(...)`, `RuntimeConnection.for_spawned_tcp(...)`,
  `RuntimeConnection.for_tcp(...)`, or `RuntimeConnection.for_inprocess(...)`.
  Defaults to `RuntimeConnection.for_default()` at construction time (in-process unless the environment overrides it).
- `runtime.working_directory` (str | None): Child-process working directory (default: current dir).
- `observability.log_level` (str | None): Runtime log level; `None` preserves the default. Attached runtimes reject explicit values.
- Spawned `runtime.env` (dict | None): Child environment; `None` inherits, `{}` clears inherited variables.

    For the native standalone runtime, include
    `{"COPILOT_TELEMETRY_DISABLED": "true"}` in `runtime.env` before startup to
    disable Copilot-owned GitHub and Entra authentication telemetry process-wide, including
    sessionless events. Authentication, `github.on_telemetry` forwarding, and
    user-configured OpenTelemetry export remain unchanged. This is separate from
    `github={"telemetry_enabled": False}`, which disables only a session's pipeline.
    The value must be exactly `"true"`; changing it requires a process restart.
    `COPILOT_GITHUB_TELEMETRY_DISABLED` remains native-runtime/GitHub-only. In-process connections reject
    process options; set the variable in the host process environment before
    starting the runtime instead.

- `github.token` (str | None): GitHub token for authentication. When provided, takes priority over other auth methods.
- `runtime.base_directory` (str | None): Base directory for Copilot data (session state, config, etc.) on owned runtimes. Sets `COPILOT_HOME` on child processes. When `None`, the runtime defaults to `~/.copilot`. Not available on attached `TcpRuntimeConnection`.
- `extensions.launch_provider` (ExtensionLaunchProviderHandler | None): Experimental connection-level resolver for extension launch profiles. The client installs the reverse-RPC handler and registers the provider during startup before sessions can be created.
- `installations.confirmation_handler` (InstallationConfirmationHandler | None): Experimental connection-global human review for `installations.confirm`. Receives the typed request and one cancellation signal, and returns an explicit decision. Does not enable installation capabilities.
- `network` (NetworkConfig | None): Experimental. Network callbacks through which the SDK host decides the runtime's proxies and supplies its Kerberos tokens and proxy credentials. The client installs the `network.resolveProxy`, `network.authenticateNegotiate` and `network.authenticateBasic` handlers and registers the configured callbacks and `scope` during startup before sessions can be created. See [Network callbacks](#network-callbacks-experimental).
- `github.use_logged_in_user` (bool | None): Whether to use logged-in user for authentication (default: True, but False when `github.token` is provided).
- `observability.telemetry` (dict | None): OpenTelemetry configuration for the CLI process. Providing this enables telemetry — no separate flag needed. See [Telemetry](#telemetry) below.
- `session_fs` (dict | None): Connection-level session filesystem provider configuration. To let `view` read provider-only images, set `capabilities.binary` to `True` and return a provider implementing `SessionFsBinaryProvider` (`read_file_bytes(path)` and `write_file_bytes(path, content, mode=None)`) from `state.create_session_fs_provider`; image reads do not fall back to local files. Binary reads and writes are limited to 50,330,880 raw bytes (approximately 48 MiB); larger results return a filesystem error before encoding or decoding.
- `runtime.session_idle_timeout_seconds` (int | None): Server-wide session idle timeout in seconds. Set to `None` or `0` to disable.
- `models.on_list_models` (callable | None): Custom handler for `list_models()`. When provided, the handler is called instead of querying the runtime.
- `mode` (str, required): Select `"coding-agent"` for CLI-like behavior or `"empty"` to opt into features explicitly.

**RuntimeConnection variants:**

- `RuntimeConnection.for_spawned_stdio(path=None, args=(), env=None, working_directory=None)` — spawn a local CLI process and talk over stdio.
- `RuntimeConnection.for_spawned_tcp(port=0, connection_token=None, path=None, args=(), env=None, working_directory=None)` — spawn a local CLI in TCP mode.
- `RuntimeConnection.for_tcp(host, port, connection_token=None)` — connect to an existing CLI server at `host` and `port`.
- `RuntimeConnection.for_inprocess()` — host the runtime in-process via its native C ABI (FFI). See [In-process (FFI) transport](#in-process-ffi-transport).
- `RuntimeConnection.for_default(...)` — synchronously resolve `COPILOT_SDK_DEFAULT_CONNECTION` at invocation (`inprocess` when unset, or `stdio`), without starting a runtime. Owned variants accept `base_directory` and `session_idle_timeout_seconds`.

Managed stdio and TCP connections use the downloaded `copilot-runtime`
executable with adjacent `runtime.node` by default. An explicit connection
path or `COPILOT_CLI_PATH` overrides the downloaded runtime.

Child-process connections (`for_spawned_stdio`/`for_spawned_tcp`) expose `env` and
`working_directory` only on the runtime. The mapping replaces the child's
entire environment rather than adding to it, so start from `os.environ` to keep
the variables the runtime needs, such as `PATH`:

```python
import os

from copilot import CopilotClient, RuntimeConnection

conn = RuntimeConnection.for_spawned_stdio(env={**os.environ, "MY_VAR": "value"})
client = CopilotClient(mode="coding-agent", runtime=conn)
```

### Installation confirmation (experimental)

Set `installations.confirmation_handler` on `CopilotClient` to receive the
runtime's `installations.confirm` callback through
`InstallationConfirmationHandler`. The handler receives the generated
`InstallationConfirmationRequest` and an `InstallationConfirmationContext`, and
returns only an explicit `InstallationDecision` (or `"confirm"`, `"decline"` or
`"cancel"`). The SDK echoes the original challenge and review fingerprint; it
never infers approval.

Match `operation_id` and `policy_session_id` against the original action on this
exact connection before presenting the complete review. Missing legacy session
metadata does not select a default session. Refuse unknown operations or
incomplete reviews. Concurrent reviews are independent and do not block the
request router.

`context.cancelled` is an `asyncio.Event` set when this review is retired,
whether by the runtime's numeric `$/cancelRequest`, runtime-enforced expiry, or
loss of the original connection. Separately spawned UI work must observe this
signal and close itself when it is set. A late handler result cannot approve a
retired request. Dropping an outbound installation or OAuth future does not
cancel that operation.

Call `client.rpc.mcp.prepare_install(...)` before `apply_install(...)`. Register
its inert runtime-issued `operation_id`, original expiry and captured session on
this client before applying. Removal uses `plan_uninstall(...)` then
`apply_uninstall(...)`; its `operation_id` identifies the operation, while
`plan_handle` is the one-use removal input. Never interchange them. The
`installations` namespace exposes `list`, `recover`, `status` and `cancel`.
Control uncertain work using its original connection and operation ID, without
selecting a replacement session or replaying apply.

Owned OAuth uses `session.rpc.mcp.oauth.prepare_login(...)` to return `login_id`
before browser, network or cached-reconnect work. Keep that ID with the original
session and `expected_installation_id` for `login(...)` and `cancel_login(...)`.
Preparation freezes reauthentication and display options. Dropping the login
future is not a substitute for `cancel_login(...)`. Manual MCP OAuth retains its
direct `login(...)` path.

These methods require a matching runtime and available owned-lifecycle support.
Capability negotiation does not promise availability; preserve typed refusals
instead of falling back to raw configuration writes. Generated presence and
transport tests do not establish a working installer, live OAuth or restart
safety.

### Network callbacks (experimental)

Provide `network` (a `NetworkConfig`) to `CopilotClient` when the SDK host should take over parts of the runtime's networking, for example when the runtime runs in WSL or a container and should use VS Code's proxy settings and the host's Kerberos tickets. Registration happens during `start()`, before sessions can be created; if it fails, `start()` fails. Without this option, or for a callback you leave out, the runtime handles that part itself.

- `resolve_proxy` receives a `NetworkResolveProxyRequest` and decides the proxies for every request the runtime would otherwise route by ambient proxy settings: proxy environment variables, `NO_PROXY` and operating-system proxy settings are not consulted unless it returns `None`. `request.url` is the request target as a PAC script sees it: without credentials or fragment, and for `https` and `wss` also without path and query. Return a PAC-style list such as `PROXY proxy.example:8080; HTTPS proxy.example:443; DIRECT` (the format of Electron's `session.resolveProxy`); return `DIRECT` for a direct connection, or `None` to let the runtime resolve the proxy itself, as if no callback were registered. Entry types the runtime doesn't support, such as SOCKS and QUIC, are skipped. If the callback fails, the request fails rather than connecting directly. Requests to loopback targets, and requests with an explicitly configured proxy, never consult it. The runtime caches answers, including `None`, for 5 seconds and waits at most 10 seconds for the callback.
- `authenticate_negotiate` receives a `NetworkAuthenticateNegotiateRequest` and supplies the Kerberos token for a proxy's Negotiate challenge instead of the runtime's native credential lookup. `request.spn` is a service principal in the platform-independent `service/host[@REALM]` form; validate it before issuing credentials. Return a fresh base64 SPNEGO token without the `Negotiate ` prefix, or `None` when credentials are unavailable, which fails the request unless the proxy also offers Basic and `authenticate_basic` supplies credentials. The runtime waits at most 30 seconds for the callback (less when the request's own deadline is sooner). Tokens are not cached and must not be logged or persisted. The callback supplies the initial SPNEGO token only; exchanges requiring continuation tokens are not supported. Proxies chosen by `resolve_proxy` are authenticated the same way.
- `authenticate_basic` receives a `NetworkAuthenticateBasicRequest` and supplies the credentials for a proxy's Basic challenge on requests the runtime tunnels through the proxy (`https` and `wss`). `request.proxy` is `http://host:port` or `https://host:port`; `request.realm` comes from the proxy, so treat it as untrusted text. Return a `NetworkAuthenticateBasicResult(username=..., password=...)`, or `None` when credentials are unavailable, which fails the request with the proxy's challenge, as does an empty user name. The user name must not contain a colon, and neither the user name nor the password may contain control characters; an omitted password means an empty password. The runtime remembers the answer for that proxy and uses it for later connections, until the proxy rejects it; then it calls again with `request.previous_rejected` set, so return different credentials, for example by asking the user, or `None`. A later connection sends the answer without waiting for a challenge, unless the runtime may try Negotiate with that proxy first. A connection submits at most three sets of credentials. While a call is pending, other requests through that proxy wait for its answer. When a proxy offers both Negotiate and Basic, the runtime prefers Negotiate and answers with Basic when Negotiate is unavailable or the proxy rejects it. The runtime does not time the callback out: a request whose own deadline passes stops waiting, but the answer is still remembered. Credentials must not be logged or persisted.

The callbacks may be sync or async. When the runtime stops waiting (it cancels the request, for example after its timeout, or the connection closes), an awaitable a callback returned is cancelled with `asyncio.CancelledError` and any later result is ignored; if that awaitable is cancelled otherwise, the runtime receives a callback failure. Like other client callbacks, the callbacks run on the client's event loop, so keep a sync callback fast and offload a blocking lookup, for example with `await asyncio.to_thread(lookup, request.url)`.

By default the callbacks serve only requests made for sessions this client creates or resumes. With `"scope": "runtime"` they also serve the runtime's shared background traffic, such as catalog refreshes and telemetry; only one connection at a time can hold that scope, so `start()` fails if another client holds it. The registration ends when the connection closes; a `start()` that fails or is cancelled closes it.

<!-- docs-validate: hidden -->

```python
from copilot import (
    CopilotClient,
    NetworkAuthenticateNegotiateRequest,
    NetworkResolveProxyRequest,
)


async def lookup_proxy(url: str) -> str | None:
    return None


async def get_spnego_token(spn: str) -> str:
    return ""


async def resolve_proxy(request: NetworkResolveProxyRequest) -> str | None:
    return await lookup_proxy(request.url)  # For example, from VS Code's proxy settings.


async def authenticate_negotiate(request: NetworkAuthenticateNegotiateRequest) -> str | None:
    if request.spn != "HTTP/proxy.example.com":
        return None
    return await get_spnego_token(request.spn)  # Your Kerberos/SSPI integration.


client = CopilotClient(
    mode="coding-agent",
    network={
        "scope": "runtime",
        "resolve_proxy": resolve_proxy,
        "authenticate_negotiate": authenticate_negotiate,
    },
)
```

<!-- /docs-validate: hidden -->

```python
from copilot import (
    CopilotClient,
    NetworkAuthenticateNegotiateRequest,
    NetworkResolveProxyRequest,
)


async def resolve_proxy(request: NetworkResolveProxyRequest) -> str | None:
    return await lookup_proxy(request.url)  # For example, from VS Code's proxy settings.


async def authenticate_negotiate(request: NetworkAuthenticateNegotiateRequest) -> str | None:
    if request.spn != "HTTP/proxy.example.com":
        return None
    return await get_spnego_token(request.spn)  # Your Kerberos/SSPI integration.


client = CopilotClient(
    mode="coding-agent",
    network={
        "scope": "runtime",
        "resolve_proxy": resolve_proxy,
        "authenticate_negotiate": authenticate_negotiate,
    },
)
```

### In-process (FFI) transport

The default transport loads the runtime's native shared library into your process
and drives JSON-RPC over its C ABI (via stdlib `ctypes`), instead of spawning a
child process. This does not provide crash isolation or a sandbox.

```python
from copilot import CopilotClient, RuntimeConnection

client = CopilotClient(mode="coding-agent", runtime=RuntimeConnection.for_inprocess())
await client.start()
try:
    pong = await client.ping("hello")
    print(pong.message)
finally:
    await client.stop()
```

**Requirements & behavior:**

- Pre-provision the native runtime with
  `python -m copilot download-runtime --in-process`, or let the SDK download it
  lazily on first use of this transport.
- Set `COPILOT_CLI_PATH` only when using an externally provisioned compatible
  runtime package. In-process connections do not accept per-connection paths
  or raw process arguments.
- Process options belong only on spawned runtimes;
  typed `observability.telemetry` is scoped to this runtime. Set working
  directories on individual sessions.
- Set `COPILOT_SDK_DEFAULT_CONNECTION=stdio` to retain the subprocess default,
  or pass `runtime=RuntimeConnection.for_spawned_stdio()` explicitly. Explicit
  connections take precedence. See [v2 migration](../docs/setup/in-process-runtime.md#migrate-to-the-v2-default).

**`CopilotClient.create_session()`:**

These are passed as keyword arguments to `create_session()`:

- `model` (str): Model to use ("gpt-5", "claude-sonnet-4.5", etc.). **Required when using custom provider.**
- `github.capi` (CapiSessionOptions): Copilot API options. With `model="auto"`, set `auto_tier` to `"efficiency"`, `"balance"`, `"intelligence"`, or `"fast"` to choose a routing preference. `"fast"` is an integrator-only latency preset, not a first-party GitHub Copilot product preference. Requires a runtime with Auto tier support and V2 Auto routing. Omission preserves default behavior. See [Auto tier persistence](../docs/features/session-persistence.md#auto-tier-persistence) for resume semantics. For Copilot Fusion, use `model="fusion"` and set `fusion_tier` to `"standard"`, `"high"`, or `"max"`; see [Copilot Fusion names](../docs/features/session-persistence.md#copilot-fusion-names).
- `inference.reasoning_effort` (str): Reasoning effort level for models that support it ("low", "medium", "high", "xhigh", "max"). Use `list_models()` to check which models support this option.
- `session_id` (str): Custom session ID
- `tools.definitions` (list): Custom tools exposed to the CLI. Tools with `handler=None` are declaration-only and must be resolved via pending tool-call RPCs.
- `system_message` (SystemMessageConfig): System message configuration
- `events.streaming` (bool): Enable streaming delta events
- `inference.providers` (list[NamedProviderConfig]): Custom API provider configuration (BYOK). See [Custom Providers](#custom-providers) section.
- `state.infinite_sessions` (InfiniteSessionConfig): Automatic context compaction configuration
- `execution.autopilot` (AutopilotOptions, experimental): Autopilot policy, also accepted by `resume_session()`. `continuation_enabled` defaults to `True` and does not change session mode; `max_continues` limits continuations outside an active objective (non-negative integer, default five, zero allows none). Omitted fields preserve resident values on warm resume. Re-supply on cold resume.
- `working_directory` (str | None): Working directory for the session (default: runtime process working directory).
- `state.enable_cross_session_store` (bool): Enables the cross-session store for search and retrieval across sessions. When unset in `"coding-agent"` mode, the runtime default applies (enabled). In `"empty"` mode, defaults to disabled.
- `github.token_provider` (callable): Acquires rotating, session-scoped GitHub tokens. Token results require an `expiresIn` value in seconds remaining when the callback completes, of which more than one hour must still remain after the runtime validates the token; production tokens typically last eight hours. Cannot be combined with `github.token`.
- `permissions.on_request` (callable): Optional handler called before each tool execution to approve or deny it. When omitted, permission requests are emitted as events and left pending for manual resolution. `PermissionHandler.approve_all` approves requests when managed settings are disabled and raises an error when `github.fetch_managed_settings` is true. Custom handlers can inspect `managed_approval_required` for human-facing confirmation logic. See [Permission Handling](#permission-handling) section.
- `interaction.on_user_input_request` (callable): Handler for legacy question-and-answer requests from the agent. Enables the legacy `ask_user` tool. See [User Input Requests](#user-input-requests) section.
- `interaction.on_shell_authentication_request` (callable): Handler for passwords and other answers that shell commands run by the agent ask for, such as `sudo -A`, `ssh`, and `git` over HTTPS. The answer goes only to the program that asked; the model never sees it. Without a handler, those commands fail as they do without a terminal. See [Shell password prompts](../docs/features/shell-password-prompts.md).
- `interaction.ask_user_variant` (`"legacy"` | `"elicitation"`): Selects the model-facing shape of the `ask_user` tool. Defaults to `"legacy"`; use `"elicitation"` with `interaction.on_elicitation_request`. Re-supply this option when cold-resuming a session.
- `github.interactive_user` (bool): Declares that a person types this session's messages, as in an editor chat panel. Enables the runtime's user-message analysis telemetry for user-authored messages; automated messages stay excluded. Defaults to `False`. Ignored for cloud sessions. Re-supply it when cold-resuming a session; it is ignored when resuming a session that is already active.
- `permissions.mode` (PermissionMode): Applies `manual`, `assisted`, or `allow-all` before the session's first turn: before `create_session` returns, and before a resume continues pending work. Uses the same checks as `session.rpc.permissions.set_mode`; `session.permission_mode_result` reports whether it was applied and the authoritative mode. Not supported for cloud sessions.
- `hooks.handlers` (SessionHooks): Hook handlers for session lifecycle events. See [Session Hooks](#session-hooks) section.

<!-- docs-validate: hidden -->

```python
async def acquire_token_for_host(host: str) -> str:
    return ""


async def provide_github_token(args):
    return {
        "kind": "token",
        "accessToken": await acquire_token_for_host(args["host"]),
        "expiresIn": 8 * 60 * 60,
    }


session = await client.create_session(github={"token_provider": provide_github_token})
```

<!-- /docs-validate: hidden -->

```python
async def provide_github_token(args):
    return {
        "kind": "token",
        "accessToken": await acquire_token_for_host(args["host"]),
        "expiresIn": 8 * 60 * 60,
    }


session = await client.create_session(github={"token_provider": provide_github_token})
```

Initial acquisition runs during session creation or resume. Cancellation, provider errors, and invalid token responses reject that operation instead of falling back to ambient authentication. Idle sessions refresh only before their next credential-consuming operation; there is no background refresh timer.

- `tools.available_tools` / `tools.excluded_tools` / `agents.default.excluded_tools` / `agents.definitions[].tools`: MCP tools registered from `mcp.servers` are exposed to the runtime as `<server-key>-<tool-name>`. For `tools.available_tools` and `tools.excluded_tools`, prefer `ToolSet().add_mcp("<server-key>-<tool-name>")` or the raw `mcp:<server-key>-<tool-name>` form. For `agents.definitions[].tools` and `agents.default.excluded_tools`, use `<server-key>-<tool-name>` directly.

**Session Lifecycle Methods:**

```python
# Get the session currently displayed in TUI (TUI+server mode only)
session_id = await client.get_foreground_session_id()

# Request TUI to display a specific session (TUI+server mode only)
await client.set_foreground_session_id("session-123")


# Subscribe to all lifecycle events
def on_lifecycle(event):
    print(f"{event.type}: {event.session_id}")


unsubscribe = client.on_lifecycle(on_lifecycle)

# Subscribe to specific event type
unsubscribe = client.on_lifecycle(
    "session.foreground", lambda e: print(f"Foreground: {e.session_id}")
)

# Later, to stop receiving events:
unsubscribe()
```

**Lifecycle Event Types:**

- `session.created` - A new session was created
- `session.deleted` - A session was deleted
- `session.updated` - A session was updated
- `session.foreground` - A session became the foreground session in TUI
- `session.background` - A session is no longer the foreground session

### Agent usage metrics

Call `await session.rpc.usage.get_metrics()` to read accumulated usage. Its
`agent_metrics` dictionary aggregates invocations by configured agent name, not
invocation ID. Plugin namespace separators `/` normalize to `:` first:
`plugin/helper` is looked up as `plugin:helper`. The aggregate's `agent_name`
uses that normalized spelling too.

The `main` key is reserved for the parent conversation, and `unknown` for unnamed
subagents. Configured names equal to either reserved key or beginning with
`agent:` receive an additional `agent:` prefix: an agent named `main` uses
`agent:main`, `unknown` uses `agent:unknown`, and `agent:reviewer` uses
`agent:agent:reviewer`. Escaping follows normalization, so `agent/main` also uses
`agent:agent:main`. Looking up `main` returns the parent, not an agent configured
with that name.

Each aggregate's `invocation_count` counts distinct launches, not model API
requests. It is omitted for `main` and may be absent from legacy metrics, appearing
as `None` in Python. `agent_display_name` remains readable for legacy data but is
omitted from new aggregates because invocation task descriptions can differ.

### Tools

Define tools with automatic JSON schema generation using the `@define_tool` decorator and Pydantic models:

<!-- docs-validate: hidden -->
<!--
```python
from typing import Any

from pydantic import BaseModel, Field
from copilot import CopilotClient, define_tool


async def fetch_issue(issue_id: str) -> Any: ...


class LookupIssueParams(BaseModel):
    id: str = Field(description="Issue identifier")


@define_tool(description="Fetch issue details from our tracker")
async def lookup_issue(params: LookupIssueParams) -> str:
    issue = await fetch_issue(params.id)
    return issue.summary


async with await client.create_session(
    model="gpt-5",
    permissions={"on_request": PermissionHandler.approve_all},
    tools={"definitions": [lookup_issue]},
) as session:
    ...
```
-->
<!-- /docs-validate: hidden -->

```python
from pydantic import BaseModel, Field
from copilot import CopilotClient, define_tool


class LookupIssueParams(BaseModel):
    id: str = Field(description="Issue identifier")


@define_tool(description="Fetch issue details from our tracker")
async def lookup_issue(params: LookupIssueParams) -> str:
    issue = await fetch_issue(params.id)
    return issue.summary


async with await client.create_session(
    model="gpt-5",
    permissions={"on_request": PermissionHandler.approve_all},
    tools={"definitions": [lookup_issue]},
) as session:
    ...
```

> **Note:** When using `from __future__ import annotations`, define Pydantic models at module level (not inside functions).

#### Low-level API (without Pydantic)

For users who prefer manual schema definition:

<!-- docs-validate: hidden -->
<!--
```python
from typing import Any

from copilot import CopilotClient
from copilot.tools import Tool, ToolInvocation, ToolResult
from copilot.session import PermissionHandler


async def fetch_issue(issue_id: str) -> Any: ...


async def lookup_issue(invocation: ToolInvocation) -> ToolResult:
    issue_id = invocation.arguments["id"]
    issue = await fetch_issue(issue_id)
    return ToolResult(
        text_result_for_llm=issue.summary,
        result_type="success",
        session_log=f"Fetched issue {issue_id}",
    )


async with await client.create_session(
    model="gpt-5",
    permissions={"on_request": PermissionHandler.approve_all},
    tools={
        "definitions": [
            Tool(
                name="lookup_issue",
                description="Fetch issue details from our tracker",
                parameters={
                    "type": "object",
                    "properties": {
                        "id": {"type": "string", "description": "Issue identifier"},
                    },
                    "required": ["id"],
                },
                handler=lookup_issue,
            )
        ]
    },
) as session:
    ...
```
-->
<!-- /docs-validate: hidden -->

```python
from copilot import CopilotClient
from copilot.tools import Tool, ToolInvocation, ToolResult
from copilot.session import PermissionHandler


async def lookup_issue(invocation: ToolInvocation) -> ToolResult:
    issue_id = invocation.arguments["id"]
    issue = await fetch_issue(issue_id)
    return ToolResult(
        text_result_for_llm=issue.summary,
        result_type="success",
        session_log=f"Fetched issue {issue_id}",
    )


async with await client.create_session(
    model="gpt-5",
    permissions={"on_request": PermissionHandler.approve_all},
    tools={
        "definitions": [
            Tool(
                name="lookup_issue",
                description="Fetch issue details from our tracker",
                parameters={
                    "type": "object",
                    "properties": {
                        "id": {"type": "string", "description": "Issue identifier"},
                    },
                    "required": ["id"],
                },
                handler=lookup_issue,
            )
        ]
    },
) as session:
    ...
```

The SDK automatically handles `tool.call`, executes your handler (sync or async), and responds with the final result when the tool completes. If a tool has no handler, it is exposed as a declaration only; observe `external_tool.requested` events and resolve the call with the pending tool RPC.

You can also create a declaration-only tool with generated Pydantic parameters:

<!-- docs-validate: hidden -->
<!--
```python
from pydantic import BaseModel, Field
from copilot import define_tool


class LookupIssueParams(BaseModel):
    id: str = Field(description="Issue identifier")


tool = define_tool(
    "lookup_issue",
    description="Fetch issue details from our tracker",
    params_type=LookupIssueParams,
)
```
-->
<!-- /docs-validate: hidden -->

```python
tool = define_tool(
    "lookup_issue",
    description="Fetch issue details from our tracker",
    params_type=LookupIssueParams,
)
```

#### Changing Tools on a Live Session (experimental)

Use `await session.set_tools(tools)` to replace the complete set of custom tools
supplied by this SDK client connection. The method accepts the same `Tool`
definitions used with `create_session()` and `resume_session()`; built-in tools,
MCP/plugin tools, and tools supplied by other client connections are unaffected.
Passing an empty list removes this client's custom tools.

Handlers switch after the runtime accepts the replacement. Running tool calls
finish on the handler they already captured, a rejected replacement leaves the
previous handlers in place, and concurrent `set_tools()` calls on the same
session are applied in order.

<!-- docs-validate: hidden -->
<!--
```python
from pydantic import BaseModel, Field
from copilot import define_tool


class LookupParams(BaseModel):
    id: str = Field(description="Record identifier")


@define_tool(description="Fetch issue details from our tracker")
async def lookup_issue(params: LookupParams) -> str:
    return params.id


@define_tool(description="Fetch customer details from our CRM")
async def lookup_customer(params: LookupParams) -> str:
    return params.id


await session.set_tools([lookup_issue, lookup_customer])
await session.set_tools([])  # remove this client's custom tools
```
-->
<!-- /docs-validate: hidden -->

```python
await session.set_tools([lookup_issue, lookup_customer])
await session.set_tools([])  # remove this client's custom tools
```

See [Changing tools on a live session](../docs/features/changing-tools.md) for
the shared behavior and active-turn limitations.

#### Overriding Built-in Tools

If you register a tool with the same name as a built-in CLI tool (e.g. `edit_file`, `read_file`), the SDK will throw an error unless you explicitly opt in by setting `overrides_built_in_tool=True`. This flag signals that you intend to replace the built-in tool with your custom implementation.

```python
from pydantic import BaseModel, Field
from copilot import define_tool


class EditFileParams(BaseModel):
    path: str = Field(description="File path")
    content: str = Field(description="New file content")


@define_tool(
    name="edit_file",
    description="Custom file editor with project-specific validation",
    overrides_built_in_tool=True,
)
async def edit_file(params: EditFileParams) -> str:
    # your logic
    return ""
```

An explicit `apply_patch` override can declare a root string schema with
`RootModel[str]`. The model sees a required `input` property, but the runtime
restores the scalar patch text before dispatch. Access it through `params.root`;
`ToolInvocation.arguments` also contains the string, not an `{"input": ...}`
object. This example returns trimmed patch text; replace the handler body with
your own patch implementation:

```python
from pydantic import RootModel
from copilot import define_tool


@define_tool(
    "apply_patch",
    description="Apply a patch",
    overrides_built_in_tool=True,
)
def apply_patch(params: RootModel[str]) -> str:
    return params.root.strip()
```

String-schema `apply_patch` overrides cannot contain JSON Schema references;
use an object schema if references are needed.

#### Skipping Permission Prompts

Set `skip_permission=True` on a tool definition to allow it to execute without triggering a permission prompt:

<!-- docs-validate: hidden -->
<!--
```python
from pydantic import BaseModel, Field
from copilot import define_tool


class LookupParams(BaseModel):
    id: str = Field(description="Record identifier")


@define_tool(
    name="safe_lookup",
    description="A read-only lookup that needs no confirmation",
    skip_permission=True,
)
async def safe_lookup(params: LookupParams) -> str:
    # your logic
    return ""
```
-->
<!-- /docs-validate: hidden -->

```python
@define_tool(name="safe_lookup", description="A read-only lookup that needs no confirmation", skip_permission=True)
async def safe_lookup(params: LookupParams) -> str:
    # your logic
```

#### Deferring Tools

Set `defer` to control whether a tool may be loaded lazily via tool search rather than always pre-loaded. Use `"auto"` to allow the tool to be deferred and surfaced through tool search, or `"never"` to force it to always be pre-loaded. Defaults to `"auto"`.

```python
from pydantic import BaseModel, Field
from copilot import define_tool


class LookupParams(BaseModel):
    id: str = Field(description="Record identifier")


@define_tool(name="lookup_issue", description="Fetch issue details", defer="auto")
async def lookup_issue(params: LookupParams) -> str:
    # your logic
    return ""
```

## Auto routing tiers

Change the Auto routing preference without changing the selected model. The runtime does not apply the preference immediately: it records the request and commits it only when a later user turn using the `auto` model successfully obtains a usable model from the provider, so a `pending` status confirms acceptance rather than effect. Only the most recent request survives.

Watch for the outcome through the `session.model_change` event on success or the ephemeral `session.auto_tier_switch_failed` event on failure. A failed activation leaves the incumbent effective tier unchanged. Read the authoritative committed, pending, and activating preferences at any time through the session's `model.getCurrent` RPC method.

```python
from copilot import ModelSwitchAutoTierStatus

result = await session.set_auto_tier("intelligence")
if result.status == ModelSwitchAutoTierStatus.PENDING:
    ...  # Accepted, but not yet in effect.

# Return to the provider's default Auto routing.
await session.set_auto_tier(None)
```

`set_model()` accepts the same preference through its `auto_tier` argument, which stages the tier atomically with selecting `auto`. Pass `None` to return to provider-default routing, or omit the argument to leave the current preference unchanged.

For Copilot Fusion, use the CLI's names: `model="fusion"` with `github={"capi": {"fusion_tier": "high"}}` on create or resume, `set_model("fusion", fusion_tier="high")`, or `set_fusion_tier("high")`. The tiers are `"standard"`, `"high"`, and `"max"`. The routing identifiers these replace (`balance`, `hydrafusion`, and `hydrafusion-max`, and the `hydrafusion` and `hydrafusion-max` model IDs) remain accepted but are deprecated. See [Copilot Fusion names](../docs/features/session-persistence.md#copilot-fusion-names).

See [Auto tier persistence](../docs/features/session-persistence.md#auto-tier-persistence) for the full lifecycle rules.

## Image Support

The SDK supports image attachments via the `attachments` parameter. You can attach images by providing their file path, or by passing base64-encoded data directly using a blob attachment:

<!-- docs-validate: hidden -->
<!--
```python
import base64
from pathlib import Path

base64_image_data = base64.b64encode(Path("/path/to/image.png").read_bytes()).decode("ascii")

# File attachment — runtime reads from disk
await session.send(
    "What's in this image?",
    attachments=[
        {
            "type": "file",
            "path": "/path/to/image.jpg",
        }
    ],
)

# Blob attachment — provide base64 data directly
await session.send(
    "What's in this image?",
    attachments=[
        {
            "type": "blob",
            "data": base64_image_data,
            "mimeType": "image/png",
        }
    ],
)
```
-->
<!-- /docs-validate: hidden -->

```python
# File attachment — runtime reads from disk
await session.send(
    "What's in this image?",
    attachments=[
        {
            "type": "file",
            "path": "/path/to/image.jpg",
        }
    ],
)

# Blob attachment — provide base64 data directly
await session.send(
    "What's in this image?",
    attachments=[
        {
            "type": "blob",
            "data": base64_image_data,
            "mimeType": "image/png",
        }
    ],
)
```

Supported image formats are PNG, JPEG, WebP, and GIF. Images in other formats, such as BMP or TIFF, are not sent to the model. The agent's `view` tool can also read images directly from the filesystem, so you can also ask questions like:

```python
await session.send("What does the most recent jpg in this directory portray?")
```

## Structured output (experimental)

Use a Pydantic model, just like custom-tool parameter schemas:

```python
from pydantic import BaseModel, ConfigDict


class Inventory(BaseModel):
    model_config = ConfigDict(extra="forbid")
    count: int
    color: str


inventory = await session.send_and_wait_typed(
    "Call get_inventory, then report the widget count and color.",
    Inventory,
)
print(inventory.count, inventory.color)
```

The helper derives a JSON Schema using `model_json_schema()` and validates the
final JSON with `model_validate_json(by_alias=True, by_name=False)` so validation
uses the schema's alias names, including in nested models, regardless of
model-level alias settings. This requires Pydantic 2.11 or newer.
For explicit schemas, use
`send(prompt, response_schema=schema)` or `send_and_wait(prompt,
response_schema=schema)`; the latter returns the ordinary message event.
`response_schema` also accepts a Pydantic model class without parsing the result.

The schema applies to one run, including tools, steering, and stop-hook
corrections, not subsequent independent sends or subagents. Streaming remains
text. Structured waits select the last root message without tool requests whose
`originating_message_id` matches the admitted message, at non-autopilot idle
or the matching root `session.autopilot_stopped` event.
All `send_and_wait` variants accept this authoritative Autopilot terminal without
waiting for or stopping attached shells. Its `request_id` must match the original
send ID; continuation messages do not change ownership. Missing, unrelated, or
subagent terminals cannot complete the wait. `session.idle` remains whole-session
quiescence; `assistant.idle` and `session.task_complete` alone are not completion.
Concurrent structured waits keep their own results; later queued work can delay
idle. Aborts, session errors after the run starts, or missing final output fail
the wait. Timeout/cancellation only stops waiting, not agent work. Immediate
steering cannot specify a schema.

Provider schema restrictions still apply: use closed objects (as above) and
required fields for strict OpenAI output. Schemas are not rewritten; unsupported
models/schemas produce errors. Low-level `session.rpc.send` and
`session.rpc.send_messages` expose the full `ResponseFormat` options.

## Streaming

Enable streaming to receive assistant response chunks as they're generated:

```python
import asyncio

from copilot import CopilotClient
from copilot.session_events import (
    AssistantMessageData,
    AssistantMessageDeltaData,
    AssistantReasoningData,
    AssistantReasoningDeltaData,
    SessionAutopilotStoppedData,
    SessionIdleData,
    SessionMode,
)
from copilot.session import PermissionHandler


async def main():
    async with CopilotClient(mode="coding-agent") as client:
        async with await client.create_session(
            model="gpt-5",
            permissions={"on_request": PermissionHandler.approve_all},
            events={"streaming": True},
        ) as session:
            # Wait for non-Autopilot idle or this request's Autopilot stop
            request_id = None
            pending = []
            done = asyncio.Event()

            def observe(event):
                match event.data:
                    case AssistantMessageDeltaData() as data:
                        # Streaming message chunk - print incrementally
                        delta = data.delta_content or ""
                        print(delta, end="", flush=True)
                    case AssistantReasoningDeltaData() as data:
                        # Streaming reasoning chunk (if model supports reasoning)
                        delta = data.delta_content or ""
                        print(delta, end="", flush=True)
                    case AssistantMessageData() as data:
                        # Final message - complete content
                        print("\n--- Final message ---")
                        print(data.content)
                    case AssistantReasoningData() as data:
                        # Final reasoning content (if model supports reasoning)
                        print("--- Reasoning ---")
                        print(data.content)
                    case SessionIdleData() as data if data.mode != SessionMode.AUTOPILOT:
                        # Non-Autopilot request finished processing
                        done.set()
                    case SessionAutopilotStoppedData() as data if (
                        request_id and data.request_id == request_id
                    ):
                        # This Autopilot request settled; attached shells may continue
                        done.set()

            def on_event(event):
                if event.agent_id:
                    return
                if request_id is None and isinstance(
                    event.data, (SessionIdleData, SessionAutopilotStoppedData)
                ):
                    pending.append(event)
                else:
                    observe(event)

            session.on(on_event)
            request_id = await session.send("Tell me a short story")
            for event in pending:
                observe(event)
            pending.clear()
            await done.wait()  # Wait for streaming to complete


asyncio.run(main())
```

When `events={"streaming": True}`:

- `assistant.message_delta` events are sent with `delta_content` containing incremental text
- `assistant.reasoning_delta` events are sent with `delta_content` for reasoning/chain-of-thought (model-dependent)
- Accumulate `delta_content` values to build the full response progressively
- The final `assistant.message` and `assistant.reasoning` events contain the complete content

Note: `assistant.message` and `assistant.reasoning` (final events) are always sent regardless of streaming setting.

## Infinite Sessions

By default, sessions use **infinite sessions** which automatically manage context window limits through background compaction and persist state to a workspace directory.

```python
# Default: infinite sessions enabled with default thresholds
async with await client.create_session(
    model="gpt-5", permissions={"on_request": PermissionHandler.approve_all}
) as session:
    # Access the workspace path for checkpoints and files
    print(session.workspace_path)
    # => ~/.copilot/session-state/{session_id}/

# Custom thresholds
async with await client.create_session(
    model="gpt-5",
    permissions={"on_request": PermissionHandler.approve_all},
    state={
        "infinite_sessions": {
            "enabled": True,
            "background_compaction_threshold": 0.80,  # Start compacting at 80% context usage
            "buffer_exhaustion_threshold": 0.95,  # Block at 95% until compaction completes
        }
    },
) as session:
    ...

# Disable infinite sessions
async with await client.create_session(
    model="gpt-5",
    permissions={"on_request": PermissionHandler.approve_all},
    state={"infinite_sessions": {"enabled": False}},
) as session:
    ...
```

When enabled, sessions emit compaction events:

- `session.compaction_start` - Background compaction started
- `session.compaction_complete` - Compaction finished (includes token counts)

## Memory

Sessions can opt into persistent memory, allowing the agent to read and write memory across turns. Memory is configured per session and applies to both `create_session` and `resume_session`.
For more background, see [About GitHub Copilot Memory](https://docs.github.com/en/copilot/concepts/agents/copilot-memory).

```python
async with await client.create_session(
    model="gpt-5",
    permissions={"on_request": PermissionHandler.approve_all},
    state={"memory": {"enabled": True}},
) as session:
    ...
```

When `state.memory` is omitted, no memory configuration is sent and the runtime default applies. In `"coding-agent"` client mode the SDK leaves `state.memory` unset so the runtime applies its own default, while `"empty"` mode defaults `state.memory` to disabled unless you set it explicitly.

## Custom Providers

The SDK supports custom OpenAI-compatible API providers (BYOK - Bring Your Own Key), including local providers like Ollama. When using a custom provider, you must specify the `model` explicitly.

**NamedProviderConfig fields:**

- `type` (str): Provider type - `"openai"`, `"azure"`, `"anthropic"`, or `"google"` (default: `"openai"`). `"google"` (experimental) uses Google's native Gemini Interactions API.
- `base_url` (str): API endpoint URL (required)
- `api_key` (str): API key (optional for local providers like Ollama)
- `bearer_token` (str): Bearer token for authentication (takes precedence over `api_key`)
- `wire_api` (str): API format for OpenAI/Azure - `"completions"` or `"responses"` (default: `"completions"`)
- `azure` (dict): Azure-specific options with `api_version`; when omitted, the runtime uses the GA versionless `v1` route

**Example with Ollama:**

```python
async with await client.create_session(
    model="deepseek-coder-v2:16b",
    permissions={"on_request": PermissionHandler.approve_all},
    github={"capi": {"enabled": False}},
    inference={
        "default_provider": "byok",
        "providers": [
            {
                "name": "byok",
                "type": "openai",
                "base_url": "http://localhost:11434/v1",  # Ollama endpoint
                # api_key not required for Ollama
            }
        ],
    },
) as session:
    await session.send("Hello!")
```

**Example with custom OpenAI-compatible API:**

```python
import os

async with await client.create_session(
    model="gpt-4",
    permissions={"on_request": PermissionHandler.approve_all},
    github={"capi": {"enabled": False}},
    inference={
        "default_provider": "byok",
        "providers": [
            {
                "name": "byok",
                "type": "openai",
                "base_url": "https://my-api.example.com/v1",
                "api_key": os.environ["MY_API_KEY"],
            }
        ],
    },
) as session:
    ...
```

**Example with Azure OpenAI:**

```python
import os

async with await client.create_session(
    model="gpt-4",
    permissions={"on_request": PermissionHandler.approve_all},
    github={"capi": {"enabled": False}},
    inference={
        "default_provider": "byok",
        "providers": [
            {
                "name": "byok",
                "type": "azure",  # Must be "azure" for Azure endpoints, NOT "openai"
                "base_url": "https://my-resource.openai.azure.com",  # Just the host, no path
                "api_key": os.environ["AZURE_OPENAI_KEY"],
                "azure": {
                    "api_version": "2024-10-21",
                },
            }
        ],
    },
) as session:
    ...
```

> **Important notes:**
>
> - When using a custom provider, the `model` parameter is **required**. The SDK will throw an error if no model is specified.
> - For Azure OpenAI endpoints (`*.openai.azure.com`), you **must** use `type: "azure"`, not `type: "openai"`.
> - The `base_url` should be just the host (e.g., `https://my-resource.openai.azure.com`). Do **not** include `/openai/v1` in the URL - the SDK handles path construction automatically.

## System Message Customization

Control the system prompt using `system_message` in session config:

```python
async with await client.create_session(
    model="gpt-5",
    system_message={
        "mode": "append",
        "content": """
<workflow_rules>
- Always check for security vulnerabilities
- Suggest performance improvements when applicable
</workflow_rules>
""",
    },
    permissions={"on_request": PermissionHandler.approve_all},
) as session:
    ...
```

### Customize Mode

Use `mode: "customize"` to selectively override individual sections of the prompt while preserving the rest:

```python
async with await client.create_session(
    model="gpt-5",
    system_message={
        "mode": "customize",
        "sections": {
            "tone": {
                "action": "replace",
                "content": "Respond in a warm, professional tone. Be thorough in explanations.",
            },
            "code_change_rules": {"action": "remove"},
            "guidelines": {"action": "append", "content": "\n* Always cite data sources"},
        },
        "content": "Focus on financial analysis and reporting.",
    },
    permissions={"on_request": PermissionHandler.approve_all},
) as session:
    ...
```

Available section IDs: `"preamble"`, `"identity"`, `"tone"`, `"tool_efficiency"`, `"environment_context"`, `"code_change_rules"`, `"guidelines"`, `"safety"`, `"tool_instructions"`, `"custom_instructions"`, `"runtime_instructions"`, `"last_instructions"`. `"identity"` and `"tool_instructions"` are section groups that target a collection of related sub-sections as a unit; use `"preamble"` to target just the identity preamble.

`last_instructions` includes configured subagent-model guidance when the `task` tool is available. Removing or replacing this section also removes that guidance; a transform callback receives the complete section, including the guidance, and its returned content is authoritative. Append, prepend, and preserve retain their usual section semantics. These overrides change prompt prose only, not configured subagent models, tool availability, or runtime dispatch policy. `runtime_instructions` is a separate section: removing it does not remove `last_instructions`.

Each section override supports five string actions: `"replace"`, `"remove"`, `"append"`, `"prepend"`, and `"preserve"` (a no-op that opts an individually-addressable section out of a group-level `"remove"`). Unknown section IDs are handled gracefully: content from `"replace"`/`"append"`/`"prepend"` overrides is appended to additional instructions, and `"remove"` overrides are silently ignored.

You can also pass a transform callback as the `action` instead of a string. The callback receives the current section content and returns the new content (sync or async):

```python
def redact_paths(content: str) -> str:
    return content.replace("/home/user", "/***")


async with await client.create_session(
    model="gpt-5",
    system_message={
        "mode": "customize",
        "sections": {
            "environment_context": {"action": redact_paths},
        },
    },
    permissions={"on_request": PermissionHandler.approve_all},
) as session:
    ...
```

### Replace Mode

For full control (removes all SDK guardrails including security restrictions), use `mode: "replace"`:

```python
async with await client.create_session(
    model="gpt-5",
    system_message={
        "mode": "replace",
        "content": "You are a helpful assistant.",
    },
    permissions={"on_request": PermissionHandler.approve_all},
) as session:
    ...
```

## What's New in v3.0.0

v3.0.0 is a major release. The core SDK now tracks Microsoft Copilot SDK 2.0, which negotiates **SDK protocol 4** and requires **Copilot CLI runtime 1.0.113 or newer** (v2.5.3 used protocol 3). Upgrade the SDK and the runtime together: an older runtime fails connection negotiation.

### Breaking changes

Code written for v2.5.x needs a migration pass. The [v2 breaking changes guide](../docs/v2-breaking-changes.md) lists every rename; these are the main ones:

- **Explicit client mode:** `CopilotClient(mode=...)` no longer has a default. Pass `mode="coding-agent"` for CLI-like tools and defaults, or `mode="empty"` for multi-user services that enable each capability explicitly. Replace any `"copilot-cli"` value with `"coding-agent"`.
- **Runtime connections, in-process by default:** the `connection=` keyword is now `runtime=`. `RuntimeConnection.for_stdio()` becomes `for_spawned_stdio()`, the old spawning `for_tcp()` becomes `for_spawned_tcp()`, `for_uri(url)` becomes the attached `for_tcp(host, port)`, and `for_inprocess()` plus the new `for_default()` complete the set. Without `runtime`, the SDK loads the native runtime into your process; pass `RuntimeConnection.for_spawned_stdio()` or set `COPILOT_SDK_DEFAULT_CONNECTION=stdio` to keep a child process. The client-level `env` and `working_directory` move onto spawned connections, next to `path` and `args`.
- **Grouped client options:** `log_level` and `telemetry` move into `observability={...}` (`log_level` now defaults to `None`, leaving the runtime default in place); `github_token`, `use_logged_in_user`, and `on_github_telemetry` become `github={"token": ..., "use_logged_in_user": ..., "on_telemetry": ...}`; `on_list_models` (now returning the generated `Model` type instead of `ModelInfo`) and `request_handler` move into `models={...}`; `builtin_plugin_directories` becomes `plugins={"builtin_directories": [...]}`; `base_directory` and `session_idle_timeout_seconds` move onto owned `runtime` connections; `enable_remote_sessions` is removed. New `extensions` and `installations` groups hold the extension launch provider and the installation confirmation handler.
- **Grouped session options:** `create_session()` and `resume_session()` take nested keyword dictionaries: `inference`, `tools`, `permissions`, `interaction`, `events`, `agents`, `skills`, `mcp`, `github`, `filesystem`, `execution`, `instructions`, `hooks`, `git`, `state`, `plugins`, `canvases`, `extensions`, `experiments`, and `policy`. `CreateSessionOptions` and `ResumeSessionOptions` type them for reuse with `**options`. `model`, `working_directory`, `system_message`, `config_directory`, and `enable_config_discovery` stay at the root.
- **Named BYOK providers:** the singular `provider` option is removed. Declare connections in `inference["providers"]`, optional model definitions in `inference["models"]` (selected as `provider/id`), and an optional pass-through connection in `inference["default_provider"]`. Set `github={"capi": {"enabled": False}}` for a BYOK-only catalog; adding a provider no longer turns off Copilot API models.
- **Python-specific:** `copilot.generated` moved to the private `copilot._generated` package, so import generated types from `copilot`, `copilot.rpc`, or `copilot.session_events`, and construct generated dataclasses with keyword arguments. `ping()` returns a `PingResult` (read `result.message`), and `GetAuthStatusResponse` uses `is_authenticated`, `auth_type`, and `status_message`.

A v3.0.0 client and session with the restructured options:

```python
import os

from copilot import CopilotClient, RuntimeConnection
from copilot.session import PermissionHandler

client = CopilotClient(
    mode="coding-agent",
    runtime=RuntimeConnection.for_spawned_stdio(),  # omit to host the runtime in-process
    observability={"log_level": "debug"},
    github={"token": os.environ["COPILOT_GITHUB_TOKEN"]},
)

session = await client.create_session(
    model="gateway/chat",
    permissions={"on_request": PermissionHandler.approve_all},
    inference={
        "reasoning_effort": "medium",
        "providers": [
            {
                "name": "gateway",
                "type": "openai",
                "base_url": "https://models.example.com/v1",
                "api_key": os.environ["MODEL_API_KEY"],
            }
        ],
        "models": [{"provider": "gateway", "id": "chat", "wire_model": "my-deployment"}],
    },
    github={"capi": {"enabled": False}},
    events={"streaming": True},
)
```

### Package identity

- The PyPI distribution keeps its name: install `copilot-sdk-supercharged>=3`, and the import package is still `copilot`. Code ported from the upstream Microsoft Copilot SDK keeps its `import copilot` statements unchanged; only the distribution you install differs.
- Published wheels pin the runtime version they were built against; `python -m copilot download-runtime --in-process` pre-stages it (see [Runtime](#runtime)).

### New Microsoft Copilot SDK 2.0 features

**Idempotent tool definitions:** declare that repeating a call with the same arguments has no further effect, so the runtime can safely repeat a call whose outcome was lost. Permission checks are unchanged.

```python
from pydantic import BaseModel, Field

from copilot import define_tool


class LookupIssueParams(BaseModel):
    id: str = Field(description="Issue identifier")


@define_tool(description="Fetch issue details", idempotent=True)
async def lookup_issue(params: LookupIssueParams) -> str:
    return await fetch_issue(params.id)
```

**Client turn IDs:** `client_turn_id` on `send()` and `send_and_wait()` labels the turn. The runtime copies it into `_meta["com.github.copilot/turnId"]` on every MCP `tools/call` made for that turn (including sub-agents) and echoes it on the turn's `user.message` event.

```python
await session.send("Triage the new issues", client_turn_id="turn-42")
```

**Shell authentication handler:** `interaction["on_shell_authentication_request"]` answers `sudo -A`, `ssh`, and `git` prompts from commands the agent runs. The answer goes only to the program that asked; the model never sees it. See [Shell password prompts](../docs/features/shell-password-prompts.md).

```python
from copilot import (
    ShellAuthenticationInvocation,
    ShellAuthenticationRequest,
    ShellAuthenticationResponse,
)
from copilot.session import PermissionHandler


async def on_shell_authentication_request(
    request: ShellAuthenticationRequest, invocation: ShellAuthenticationInvocation
) -> ShellAuthenticationResponse:
    value = await prompt_user(
        f"{request['program']} asks: {request['prompt']}",
        masked=request["inputKind"] == "secret",
        cancelled=invocation["cancelled"],
    )
    if value is None:
        return {"action": "cancel"}
    return {"action": "accept", "value": value}


session = await client.create_session(
    permissions={"on_request": PermissionHandler.approve_all},
    interaction={"on_shell_authentication_request": on_shell_authentication_request},
)
```

**Memory store callback (experimental):** `state["memory"]["store_memory"]` keeps the memories the agent saves in your own storage instead of the built-in backends. While it is set, the runtime retrieves no memories, so supply recall yourself (for example through `system_message`) and pass the callback again on every resume.

```python
from copilot import StoredMemory
from copilot.session import PermissionHandler


async def store_memory(memory: StoredMemory) -> None:
    await memories.insert(memory["subject"], memory["fact"], memory["citations"])


session = await client.create_session(
    permissions={"on_request": PermissionHandler.approve_all},
    state={"memory": {"enabled": True, "store_memory": store_memory}},
)
```

**Network callbacks (experimental):** the client `network` option lets your app choose the runtime's proxies (`resolve_proxy`) and answer proxy Negotiate (`authenticate_negotiate`) and Basic (`authenticate_basic`) challenges. See [Network callbacks](#network-callbacks-experimental) for the full contract.

```python
from copilot import (
    CopilotClient,
    NetworkAuthenticateBasicRequest,
    NetworkAuthenticateBasicResult,
    NetworkResolveProxyRequest,
)


async def resolve_proxy(request: NetworkResolveProxyRequest) -> str | None:
    return await lookup_proxy(request.url)


async def authenticate_basic(
    request: NetworkAuthenticateBasicRequest,
) -> NetworkAuthenticateBasicResult | None:
    credentials = await ask_for_proxy_credentials(request.proxy, request.realm)
    if credentials is None:
        return None
    username, password = credentials
    return NetworkAuthenticateBasicResult(username=username, password=password)


client = CopilotClient(
    mode="coding-agent",
    network={"resolve_proxy": resolve_proxy, "authenticate_basic": authenticate_basic},
)
```

**Structured Policy Helper failures:** managed-settings snapshots carry `policy_helper_failure` (with `category`, `severity`, `message`, and optional `remediation` and `help_link`) plus `policy_helper_capabilities`. When `recheck` is supported, `session.rpc.managed_settings.recheck_policy_helper()` runs a fresh helper evaluation. Applicable create and resume failures report the same failure in their JSON-RPC error data.

```python
snapshot = await session.rpc.managed_settings.get()
capabilities = snapshot.policy_helper_capabilities
if snapshot.policy_helper_failure and capabilities and capabilities.recheck:
    refreshed = await session.rpc.managed_settings.recheck_policy_helper()
    failure = refreshed.policy_helper_failure
    print(failure.message if failure else "Policy Helper recovered")
```

**Permission-mode refusal reason:** when managed policy refuses a permission mode, the result reports `reason == "managed_policy"` with the authoritative `mode`. The same result is available as `session.permission_mode_result` for a `permissions["mode"]` applied at create or resume.

```python
from copilot.rpc import PermissionsSetModeRequest
from copilot.session_events import PermissionMode

result = await session.rpc.permissions.set_mode(
    PermissionsSetModeRequest(mode=PermissionMode.ALLOW_ALL)
)
if not result.success and result.reason == "managed_policy":
    print(f"Managed policy kept the session in {result.mode.value} mode")
```

## Recent Features (v2.4–v2.5)

The recent CLI syncs added a wave of session controls. A few already have their own sections above ([reasoning effort](#api-reference), [in-process (FFI) transport](#in-process-ffi-transport), [memory](#memory), [session hooks](#session-hooks), and [OTLP protocol](#telemetry)), so this section is a compact roundup of the rest, written with the v3.0.0 grouped option names. Options are keyword arguments to `create_session(...)` unless noted; a dotted name such as `tools.search` is the `"search"` key of the `tools=` dictionary.

**v2.5**

- **Tool search:** `tools.search: ToolSearchConfig` (`{"enabled": ..., "defer_threshold": ...}`). Let the model discover tools on demand via the built-in `tool_search_tool` instead of preloading every definition.
- **Session rewind:** `session.rpc.history.list_rewind_points()`, `preview_rewind(...)`, and `rewind(...)`. Opt in to file capture with `filesystem={"track_file_changes": True}`.
- **Content exclusion:** `session.rpc.content_exclusion.check_paths(...)`. Check absolute paths against the session's content-exclusion policy; fail closed when evaluation is unavailable.
- **Additional directories:** `filesystem.additional_directories: list[str]`. Extra workspace roots the agent may access beyond the working directory.
- **Disabled MCP servers:** `mcp.disabled_servers: list[str]`.
- **GitHub MCP tool config:** `github.mcp: GitHubMcpToolConfig`.
- **Canvas provider:** `canvases.provider: CanvasProviderIdentity`.
- **Custom agents local-only:** `agents.local_discovery_only: bool`.
- **User-prompt-transformed hook:** `on_user_prompt_transformed` in the `hooks={"handlers": ...}` mapping.
- **Permission decision context:** `decision_context` on an attributed permission result.
- **Plugin directories:** `plugins.directories: list[str]`.
- **Experimental mode:** `experiments.enable_experimental_mode: bool`.

**v2.4**

- **BYOK bearer-token provider:** `"bearer_token_provider"` on an `inference["providers"]` entry (`NamedProviderConfig`), a sync or async callable returning a token (see [Custom Providers](#custom-providers)).
- **MCP OAuth handler:** `mcp.on_auth_request: McpAuthHandler`.
- **Session citations:** `inference.enable_citations: bool`.
- **Excluded built-in agents:** `agents.excluded_builtin_agents: list[str]`.
- **Session spending limits:** `execution.limits: SessionLimitsConfig` (caps such as `max_ai_credits`).
- **Pre-MCP-tool-call hook:** `on_pre_mcp_tool_call` in the `hooks={"handlers": ...}` mapping.
- **HTTP request handler:** `models={"request_handler": ...}` on `CopilotClient` (a `CopilotRequestHandler`).
- **GitHub attachments:** `AttachmentGitHubCommit`, `AttachmentGitHubRepository` (from `copilot.session_events`).
- **Experiment assignments:** `experiments.assignments`.

**Reasoning effort and tool search:**

```python
async with await client.create_session(
    model="claude-sonnet-4.6",
    inference={"reasoning_effort": "high"},
    tools={"search": {"enabled": True, "defer_threshold": 30}},
    filesystem={"additional_directories": ["/repo/shared", "/repo/docs"]},
) as session:
    ...
```

**Session rewind:** roll a session back to an earlier user turn, optionally restoring files:

```python
from copilot import rpc

async with await client.create_session(filesystem={"track_file_changes": True}) as session:
    await session.send_and_wait("Refactor utils.py")

    result = await session.rpc.history.list_rewind_points()
    if result.points:
        await session.rpc.history.rewind(
            rpc.HistoryRewindRequest(
                event_id=result.points[-1].event_id,
                mode=rpc.HistoryRewindMode.CONVERSATION_AND_FILES,  # or CONVERSATION
            )
        )
```

**Content exclusion:** check paths against the session's policy:

```python
from copilot import rpc

result = await session.rpc.content_exclusion.check_paths(
    rpc.ContentExclusionCheckPathsRequest(
        paths=["/repo/src/secret.py", "/repo/README.md"],
    )
)
```

**BYOK bearer-token provider:** supply tokens dynamically (never serialized; the runtime calls back before each request):

```python
from copilot import ProviderTokenArgs


async def get_token(args: ProviderTokenArgs) -> str:
    return await acquire_access_token()


async with await client.create_session(
    model="gpt-4",
    github={"capi": {"enabled": False}},
    inference={
        "default_provider": "byok",
        "providers": [
            {
                "name": "byok",
                "type": "openai",
                "base_url": "https://my-api.example.com/v1",
                "bearer_token_provider": get_token,
            }
        ],
    },
) as session:
    ...
```

## Telemetry

The SDK supports OpenTelemetry for distributed tracing. Provide a `observability.telemetry` config to enable trace export and automatic W3C Trace Context propagation.

```python
from copilot import CopilotClient

client = CopilotClient(
    mode="coding-agent",
    observability={
        "telemetry": {
            "otlp_endpoint": "http://localhost:4318",
        }
    },
)
```

**TelemetryConfig options:**

- `otlp_endpoint` (str): OTLP HTTP endpoint URL
- `otlp_protocol` (str): OTLP HTTP protocol for all signals (`"http/json"` or `"http/protobuf"`)
- `file_path` (str): File path for JSON-lines trace output
- `exporter_type` (str): `"otlp-http"` or `"file"`
- `source_name` (str): Instrumentation scope name
- `capture_content` (bool): Whether to capture message content

Trace context (`traceparent`/`tracestate`) is automatically propagated between the SDK and CLI on `create_session`, `resume_session`, and `send` calls, and inbound when the CLI invokes tool handlers.

Install with telemetry extras: `pip install "copilot-sdk-supercharged[telemetry]"` (provides `opentelemetry-api`)

## Permission Handling

An `permissions.on_request` handler is optional when you create or resume a session. When provided, it is called before the agent executes each tool (file writes, shell commands, custom tools, etc.) and returns a decision. When omitted, permission requests are emitted as events and left pending for the consumer to resolve with the pending permission RPC.

Callbacks receive optional derived prompt context as `invocation["prompt_request"]`, matching `PermissionRequestedData.prompt_request`. The raw request's `managed_approval_required` remains managed-policy provenance and enforces one-shot restrictions. Only derived `interaction.commands`, `read`, `write`, `url`, and `workflow` prompts can clear the human requirement after Assisted approval; for missing or other prompt kinds, keep the raw marker authoritative.

### Approve All (simplest)

Use the built-in `PermissionHandler.approve_all` helper to approve ordinary permission requests automatically:

```python
from copilot import CopilotClient
from copilot.session import PermissionHandler

session = await client.create_session(
    model="gpt-5", permissions={"on_request": PermissionHandler.approve_all}
)
```

When `github.fetch_managed_settings` is true for the session, `approve_all` raises an error. Use a custom handler for managed sessions; request-level `managed_approval_required` remains available for human-facing confirmation logic.

### Custom Permission Handler

Provide your own function to inspect each request and apply custom logic (sync or async). Check `managed_approval_required` before any automatic approval:

```python
from copilot import (
    CopilotClient,
    PermissionNoResult,
    PermissionRequest,
    PermissionRequestResult,
)
from copilot.rpc import (
    PermissionDecisionApproveOnce,
    PermissionDecisionReject,
)
from copilot.session import PermissionInvocation
from copilot.session_events import PermissionRequestShell


def on_permission_request(
    request: PermissionRequest, invocation: PermissionInvocation
) -> PermissionRequestResult:
    if getattr(request, "managed_approval_required", False) is True:
        return PermissionNoResult()

    # ``PermissionRequest`` is a discriminated union — pattern-match on
    # the variant class to access the per-kind fields.
    match request:
        case PermissionRequestShell(full_command_text=cmd):
            # Deny shell commands
            return PermissionDecisionReject(feedback=f"Shell denied: {cmd}")
        case _:
            return PermissionDecisionApproveOnce()


async with CopilotClient(mode="coding-agent") as client:
    session = await client.create_session(
        model="gpt-5", permissions={"on_request": on_permission_request}
    )
```

Async handlers are also supported:

```python
import asyncio

from copilot import PermissionNoResult, PermissionRequest, PermissionRequestResult
from copilot.rpc import PermissionDecisionApproveOnce
from copilot.session import PermissionInvocation


async def on_permission_request(
    request: PermissionRequest, invocation: PermissionInvocation
) -> PermissionRequestResult:
    if getattr(request, "managed_approval_required", False) is True:
        return PermissionNoResult()

    # Simulate an async approval check (e.g., prompting a user over a network)
    await asyncio.sleep(0)
    return PermissionDecisionApproveOnce()
```

### Permission Result Kinds

The handler returns a `PermissionRequestResult`, which is an alias for
`PermissionDecision | PermissionNoResult` (the generated wire-level
union of every decision variant, plus a sentinel that suppresses this SDK
client's response).
Approval decisions are present-tense — they describe the decision to
apply, not the past-tense outcome reported back on `permission.completed`
session events.

| Variant                                  | Meaning                                                                                                                                                             |
| ---------------------------------------- | ------------------------------------------------------------------------------------------------------------------------------------------------------------------- |
| `PermissionDecisionApproveOnce()`        | Allow this single request                                                                                                                                           |
| `PermissionDecisionReject(feedback="…")` | Deny the request (optional feedback string forwarded to the LLM)                                                                                                    |
| `PermissionDecisionUserNotAvailable()`   | Deny the request because no user is available to confirm it (the default)                                                                                           |
| `PermissionNoResult()`                   | During event-based dispatch, suppress this SDK client's response so another connected client can answer the pending request; legacy direct callbacks cannot abstain |

Several richer variants (`PermissionDecisionApproveForSession`,
`PermissionDecisionApproveForLocation`, `PermissionDecisionApprovePermanently`,
…) are available for granting longer-lived approvals; see the generated
`copilot.rpc` module for the full list.

### Resuming Sessions

You may pass `permissions.on_request` when resuming a session too:

```python
session = await client.resume_session(
    "session-id", permissions={"on_request": PermissionHandler.approve_all}
)
```

`allow_transcript_recovery` controls repair of a damaged transcript on resume.
It defaults to `True` in all modes; set it to `False` to reject recovery. If repaired,
`session.transcript_recovery` reports `planned_backup_path`,
`invalid_line_numbers` (including discarded torn-tail lines), and
`session_start_moved`; otherwise it is `None`. If repair is rejected, the
public `copilot.JsonRpcError` exposes the server's `code` and `data` (with
`invalidLineNumbers` and `sessionStartMoved`) alongside its message.
Disabling recovery still permits adding a missing newline after an intact final
record; it rejects torn tails.

### Per-Tool Skip Permission

To let a specific custom tool bypass the permission prompt entirely, set `skip_permission=True` on the tool definition. See [Skipping Permission Prompts](#skipping-permission-prompts) under Tools.

## Tool Progress, MCP Tool Deferral, and Extension Sources

Long-running tools can report progress, MCP servers can stay out of tool-search deferral, and hosts can choose where a session discovers extensions. Older runtimes reject the new RPCs in this section as unknown methods and may ignore the new session options.

### Tool Progress (experimental)

A tool handler can report progress for the running call with `await invocation.report_progress(message)`. The runtime emits a `tool.execution_progress` session event with the call's `tool_call_id` and the message verbatim. Reporting is best-effort: a delivery failure never fails the tool call, and calls after the handler finishes do nothing.

```python
from pydantic import BaseModel
from copilot import ToolInvocation, define_tool
from copilot.session_events import ToolExecutionProgressData


class BuildParams(BaseModel):
    target: str


@define_tool(description="Build the project and report each stage")
async def build_project(params: BuildParams, invocation: ToolInvocation) -> str:
    await invocation.report_progress(f"Restoring packages for {params.target}")
    await restore_packages(params.target)
    await invocation.report_progress("Compiling")
    return await compile_target(params.target)


def on_event(event):
    match event.data:
        case ToolExecutionProgressData() as data:
            print(f"[{data.tool_call_id}] {data.progress_message}")


session.on(on_event)
```

Synchronous handlers run on the client's event loop, so their reports cannot be sent until they return: make a handler that reports progress `async` and offload blocking work, for example with `asyncio.to_thread`. Hosts that resolve declaration-only tools themselves can call `session.rpc.tools.report_progress(ToolsReportProgressRequest(request_id=..., message=...))` (from `copilot.rpc`) with the `request_id` of the `external_tool.requested` event.

### MCP Tool Deferral

Set `defer_tools` on a local/stdio or remote http/sse MCP server config; the SDK sends it as `deferTools`. `"never"` keeps the server's tools in the model's initial tool list even when tool search is enabled; `"auto"` lets the runtime defer them behind tool search. Leave it unset to use the runtime default.

```python
session = await client.create_session(
    model="gpt-5",
    tools={"search": {"enabled": True}},
    mcp={
        "servers": {
            "github": {"type": "http", "url": "https://api.githubcopilot.com/mcp/", "defer_tools": "never"},
            "docs": {"command": "node", "args": ["docs-server.js"], "defer_tools": "auto"},
        }
    },
)
```

### Extension Sources and Paths

`create_session` and `resume_session` accept `extension_sources` and `extension_paths`. Neither enables extensions or grants trust, so keep your existing extension enablement. Both require a supporting runtime: pin one before relying on an exclusion.

```python
from copilot import ExtensionSources

sources: ExtensionSources = {"plugins": False}
paths = ["./extensions/audit/extension.mjs"]
session = await client.create_session(model="gpt-5", extension_sources=sources, extension_paths=paths)
# Re-supply both options on resume.
await client.resume_session(session.session_id, extension_sources=sources, extension_paths=paths)
```

- `extension_sources` takes optional `user`, `project`, and `plugins` booleans. `False` excludes a source: `"plugins": False` excludes plugin extension processes without disabling independently eligible plugin servers, hooks, skills, agents, or instructions. Omission or `{}` preserves the existing source behavior. A warm resume cannot change source overrides (omitting them counts as a change); on a cold resume, omission restores the defaults.
- `extension_paths` lists standalone `extension.mjs`, `extension.cjs`, or `extension.js` modules supplied and trusted by the host. Relative entries resolve against the session working directory. The SDK sends the list whenever it is not `None`; on resume, omission or `[]` removes the previous explicit entries.

### Command Catalog and Context Board Prompt (experimental)

These server-scoped RPCs need no session. `commands.list` returns the runtime's built-in slash commands, and `include_unavailable=True` adds the commands that need session state, authentication, or a synced session, with their argument grammar. `context_board.get_consolidation_prompt` returns the runtime-owned instructions for an agent that consolidates a session context board, so hosts don't copy runtime instructions.

```python
from copilot.rpc import RuntimeCommandCatalogRequest

catalog = await client.rpc.commands.list(RuntimeCommandCatalogRequest(include_unavailable=True))
for command in catalog.commands:
    print(f"/{command.name} [{command.kind.value}] {command.description}")

# Give this prompt to the consolidation agent your host launches.
board = await client.rpc.context_board.get_consolidation_prompt()
print(board.prompt)
```

Each `SlashCommandInfo` has `name`, `description`, `kind` (`SlashCommandKind.BUILTIN`, `SKILL`, or `CLIENT`), and `allow_during_agent_execution`, plus optional fields such as `aliases`, `input`, and `display_name`. `RuntimeCommandCatalogRequest(forge_agent_enabled=True)` shows Forge chronicle choices and affects metadata only; presentation flags never grant execution permissions. Call `list()` without a request for the default catalog.

### Event `occurred_at`

`SessionEvent.occurred_at` is an optional `datetime` parsed from the envelope's `occurredAt`. It appears on copies of events recorded later, such as a sub-agent's event forwarded to its parent: `timestamp` is when the copy was recorded and `occurred_at` is when the event happened.

```python
def log_event_time(event):
    happened_at = event.occurred_at or event.timestamp
    print(f"{event.type.value} happened at {happened_at.isoformat()}")


session.on(log_event_time)
```

## MCP Secret Store and Plugin Extension Approvals

Hosts that manage MCP credentials or plugin extensions can call these server-scoped RPCs on the client. They are experimental and need Copilot CLI 1.0.116 or newer; older runtimes reject them as unknown methods.

```python
import os

from copilot.rpc import (
    MCPSecretDeleteRequest,
    MCPSecretDeleteServerRequest,
    MCPSecretSaveRequest,
    PermissionsExtensionApprovalsListRequest,
    PermissionsExtensionApprovalsRevokeRequest,
)

# Save a legacy MCP configuration credential. used_keychain is False when the
# runtime used its file backend instead of the OS keychain. Never log the value.
saved = await client.rpc.mcp.secrets.save(
    MCPSecretSaveRequest(secret_id="github-mcp-token", value=os.environ["GITHUB_MCP_TOKEN"])
)
print(f"Stored in keychain: {saved.used_keychain}")

# Remove one secret, or every credential indexed for a legacy MCP server.
await client.rpc.mcp.secrets.delete(MCPSecretDeleteRequest(secret_id="github-mcp-token"))
await client.rpc.mcp.secrets.delete_server(MCPSecretDeleteServerRequest(server_name="github"))

# List persisted plugin extension approvals, then revoke one.
listed = await client.rpc.permissions.extension_approvals.list(
    PermissionsExtensionApprovalsListRequest()
)
for approval in listed.approvals:
    print(f"{approval.plugin_name}/{approval.extension_name}: {', '.join(approval.capabilities)}")
    if approval.extension_name == "legacy-extension":
        result = await client.rpc.permissions.extension_approvals.revoke(
            PermissionsExtensionApprovalsRevokeRequest(
                extension_name=approval.extension_name,
                installation_key=approval.installation_key,
            )
        )
        print(f"Revoked: {result.revoked}")
```

- `MCPSecretSaveRequest`, `MCPSecretDeleteRequest`, and `MCPSecretDeleteServerRequest` accept an optional `config_dir`, the expected `mcp-secrets` directory. Omit it to use the runtime configuration root.
- `client.rpc.permissions.extension_approvals.grant(PermissionsExtensionApprovalsGrantRequest(session_id=..., request_id=...))` persists the approval for a live extension permission request before your permission handler answers it normally. The result has `granted` (False when the request isn't eligible) and `approval`.
- The list and revoke requests accept an optional `session_id` to target an attached session's configuration profile instead of the server profile. Each approval has `extension_name`, `plugin_name`, `capabilities`, `granted_at`, `installation_key`, and an optional `installation_label`.

## User Input Requests

Enable the legacy question-and-answer `ask_user` tool by providing an `interaction.on_user_input_request` handler:

```python
async def handle_user_input(request, invocation):
    # request["question"] - The question to ask
    # request.get("choices") - Optional list of choices for multiple choice
    # request.get("allowFreeform", True) - Whether freeform input is allowed
    # request.get("requestId") - Runtime ID of the pending request (absent on older runtimes);
    #   pass it as request_id to session.rpc.ui.handle_pending_user_input to answer out of band

    print(f"Agent asks: {request['question']}")
    if request.get("choices"):
        print(f"Choices: {', '.join(request['choices'])}")

    # Return the user's response
    return {
        "answer": "User's answer here",
        "wasFreeform": True,  # Whether the answer was freeform (not from choices)
    }


async with await client.create_session(
    model="gpt-5",
    permissions={"on_request": PermissionHandler.approve_all},
    interaction={"on_user_input_request": handle_user_input},
) as session:
    ...
```

### Image Attachments

When the runtime can accept images in an answer, `request.get("imageAttachmentConstraints")` returns a `UserInputImageAttachmentConstraints` with `allowed_mime_types`, `max_bytes_per_image`, and `max_count`. It is absent when images are unsupported, so answer with text only. Return images as `UserInputImageAttachment` objects under `"attachments"`; for an image-only answer, use an empty `"answer"` with `"wasFreeform": True`:

```python
import base64
from pathlib import Path

from copilot import UserInputImageAttachment


async def handle_user_input(request, invocation):
    limits = request.get("imageAttachmentConstraints")
    png = Path("screenshot.png").read_bytes()
    if (
        limits is None
        or "image/png" not in limits.allowed_mime_types
        or len(png) > limits.max_bytes_per_image
    ):
        return {"answer": "The screenshot shows the login error.", "wasFreeform": True}
    return {
        "answer": "",
        "wasFreeform": True,
        "attachments": [
            UserInputImageAttachment(
                type="image",
                data=base64.b64encode(png).decode("ascii"),
                mime_type="image/png",
                display_name="screenshot.png",
            )
        ],
    }
```

Send at most `max_count` images, each within `max_bytes_per_image` decoded bytes. Images need readable, nonzero dimensions, and GIF or WebP images can't exceed 2,000 pixels per side.

### Reporting a person's answers

When a person answers a prompt in your UI, label the result with `create_attributed_result` so Assisted Permissions can treat the answer as the person's own authority. The same label works for permission, user-input, plan-review, and elicitation handlers:

```python
from copilot import create_attributed_result
from copilot.rpc import (
    PermissionDecisionContext,
    PermissionDecisionOutcome,
    PermissionDecisionSource,
    PermissionDecisionSurface,
    PermissionResponseCapability,
)

person_answered = PermissionDecisionContext(
    source=PermissionDecisionSource.HUMAN_RESPONSE,
    response_capability=PermissionResponseCapability.INTERACTIVE,
    surface=PermissionDecisionSurface.SDK,
    outcome=PermissionDecisionOutcome.PROMPTED_USER,
)

session = await client.create_session(
    permissions={"on_request": PermissionHandler.approve_all},
    model="gpt-5",
    interaction={
        "on_user_input_request": lambda request, invocation: create_attributed_result(
            {"answer": "Only src/app.ts", "wasFreeform": True}, person_answered
        ),
        "on_exit_plan_mode_request": lambda request, invocation: create_attributed_result(
            {"approved": True, "selectedAction": "interactive"}, person_answered
        ),
    },
)
```

Label a person's declines and dismissals too; the runtime decides which answers carry authority. It accepts the label only from the connection that owns the session, so other connections' answers still settle, without it. Leave automated answers unlabeled.

## Session Hooks

Hook into session lifecycle events by providing handlers in the `hooks.handlers` configuration:

```python
from copilot import (
    SubagentStartHookInput,
    SubagentStartHookOutput,
    SubagentStopHookInput,
    SubagentStopHookOutput,
)


async def on_pre_tool_use(input, invocation):
    print(f"About to run tool: {input['toolName']}")
    # Return permission decision and optionally modify args
    return {
        "permissionDecision": "allow",  # "allow", "deny", or "ask"
        "modifiedArgs": input.get("toolArgs"),  # Optionally modify tool arguments
        "additionalContext": "Extra context for the model",
    }


async def on_post_tool_use(input, invocation):
    print(f"Tool {input['toolName']} completed")
    return {
        "additionalContext": "Post-execution notes",
    }


async def on_post_tool_use_failure(input, invocation):
    # Fires when a tool's result was a failure. `on_post_tool_use` only fires
    # on success, so register this handler to observe failed tool calls. The
    # CLI extracts the failure message and passes it as the `error` field.
    print(f"Tool {input['toolName']} failed: {input['error']}")
    return {
        "additionalContext": f"Retry guidance for {input['toolName']}",
    }


async def on_user_prompt_submitted(input, invocation):
    print(f"User prompt: {input['prompt']}")
    return {
        "modifiedPrompt": input["prompt"],  # Optionally modify the prompt
    }


async def on_session_start(input, invocation):
    print(f"Session started from: {input['source']}")  # "startup", "resume", "new"
    return {
        "additionalContext": "Session initialization context",
    }


async def on_session_end(input, invocation):
    print(f"Session ended: {input['reason']}")


async def on_subagent_start(
    input: SubagentStartHookInput, invocation: dict[str, str]
) -> SubagentStartHookOutput:
    print(f"Starting {input['agentName']}")
    return {"additionalContext": "Report the complete result of your work."}


async def on_subagent_stop(
    input: SubagentStopHookInput, invocation: dict[str, str]
) -> SubagentStopHookOutput:
    print(f"{input['agentName']} finished: {input['stopReason']}")
    # To ask for another subagent turn instead, return
    # {"decision": "block", "reason": "Finish the remaining work"}.
    return {"modifiedResponse": f"Verified result: {input['response']}"}


async def on_error_occurred(input, invocation):
    print(f"Error in {input['errorContext']}: {input['error']}")
    return {
        "errorHandling": "retry",  # "retry", "skip", or "abort"
    }


async with await client.create_session(
    model="gpt-5",
    permissions={"on_request": PermissionHandler.approve_all},
    hooks={
        "handlers": {
            "on_pre_tool_use": on_pre_tool_use,
            "on_post_tool_use": on_post_tool_use,
            "on_post_tool_use_failure": on_post_tool_use_failure,
            "on_user_prompt_submitted": on_user_prompt_submitted,
            "on_session_start": on_session_start,
            "on_session_end": on_session_end,
            "on_subagent_start": on_subagent_start,
            "on_subagent_stop": on_subagent_stop,
            "on_error_occurred": on_error_occurred,
        }
    },
) as session:
    ...
```

**Available hooks:**

- `on_pre_tool_use` - Intercept tool calls before execution. Can allow/deny or modify arguments.
- `on_post_tool_use` - Process tool results after successful execution. Can modify results or add context.
- `on_post_tool_use_failure` - Observe failed tool executions and inject extra context to guide the model's next step.
- `on_user_prompt_submitted` - Intercept user prompts. Can modify the prompt before processing, or return `{"decision": "block", "reason": "..."}` to refuse it: no model turn runs, no user message is recorded, and the session emits an ephemeral `session.warning` (`warningType: "policy_blocked"`) carrying the reason.
- `on_session_start` - Run logic when a session starts or resumes.
- `on_session_end` - Cleanup or logging when session ends.
- `on_subagent_start` - Inspect a subagent launch and optionally prepend `additionalContext` to its prompt.
- `on_subagent_stop` - Inspect a completed subagent turn and optionally replace its `response` with `modifiedResponse` (with or without `"decision": "allow"`), or return `{"decision": "block", "reason": "..."}` to ask it to continue.
- `on_error_occurred` - Handle errors with retry/skip/abort strategies.

Subagent hook inputs carry the **parent** `sessionId`, a timezone-aware `datetime`
`timestamp`, `workingDirectory` (normalized from the runtime's `cwd`),
`transcriptPath`, and `agentName`. The start hook may include
`agentDisplayName` and `agentDescription`. The stop hook also carries
`agentType`, `stopReason` (`"end_turn"`), the subagent's final `response`, and
optional `agentId`, `agentDisplayName`, and `agentDescription`. Handlers may
be synchronous or asynchronous and may return `None`. For typed handlers,
import `SubagentStartHookInput`, `SubagentStartHookOutput`,
`SubagentStartHandler`, `SubagentStopHookInput`, `SubagentStopHookOutput`,
and `SubagentStopHandler` from `copilot`.

## Commands

Register slash commands that users can invoke from the CLI TUI. When the user types `/commandName`, the SDK dispatches the event to your handler.

```python
from copilot.session import CommandDefinition, CommandContext, PermissionHandler


async def handle_deploy(ctx: CommandContext) -> None:
    print(f"Deploying with args: {ctx.args}")
    # ctx.session_id  — the session where the command was invoked
    # ctx.command      — full command text (e.g. "/deploy production")
    # ctx.command_name — command name without leading / (e.g. "deploy")
    # ctx.args         — raw argument string (e.g. "production")


async with await client.create_session(
    permissions={"on_request": PermissionHandler.approve_all},
    interaction={
        "commands": [
            CommandDefinition(
                name="deploy",
                description="Deploy the app",
                handler=handle_deploy,
            ),
            CommandDefinition(
                name="rollback",
                description="Rollback to previous version",
                handler=lambda ctx: print("Rolling back..."),
            ),
        ]
    },
) as session:
    ...
```

Commands can also be provided when resuming a session via `resume_session(session_id, interaction={"commands": [...]})`.

## UI Elicitation

The `session.ui` API provides convenience methods for asking the user questions through interactive dialogs. These methods are only available when the CLI host supports elicitation — check `session.capabilities` before calling.

### Capability Check

```python
ui_caps = session.capabilities.get("ui", {})
if ui_caps.get("elicitation"):
    # Safe to call session.ui methods
    ...
```

### Confirm

Shows a yes/no confirmation dialog:

```python
ok = await session.ui.confirm("Deploy to production?")
if ok:
    print("Deploying...")
```

### Select

Shows a selection dialog with a list of options:

```python
env = await session.ui.select("Choose environment:", ["staging", "production", "dev"])
if env:
    print(f"Selected: {env}")
```

### Input

Shows a text input dialog with optional constraints:

```python
name = await session.ui.input("Enter your name:")

# With options
email = await session.ui.input(
    "Enter email:",
    {
        "title": "Email Address",
        "description": "We'll use this for notifications",
        "format": "email",
    },
)
```

### Custom Elicitation

For full control, use the `elicitation()` method with a custom JSON schema:

```python
result = await session.ui.elicitation(
    {
        "message": "Configure deployment",
        "requestedSchema": {
            "type": "object",
            "properties": {
                "region": {"type": "string", "enum": ["us-east-1", "eu-west-1"]},
                "replicas": {"type": "number", "minimum": 1, "maximum": 10},
            },
            "required": ["region"],
        },
    }
)

if result["action"] == "accept":
    region = result["content"]["region"]
    replicas = result["content"].get("replicas", 1)
```

## Elicitation Request Handler

When the server (or an MCP tool) needs to ask the end-user a question, it sends an `elicitation.requested` event. Provide an `interaction.on_elicitation_request` handler to respond:

```python
from copilot.session import ElicitationContext, ElicitationResult, PermissionHandler


async def handle_elicitation(
    context: ElicitationContext,
) -> ElicitationResult:
    # context["session_id"]           — the session ID
    # context["message"]              — what the server is asking
    # context.get("requestedSchema")  — optional JSON schema for form fields
    # context.get("mode")             — "form" or "url"

    print(f"Server asks: {context['message']}")

    # Return the user's response
    return {
        "action": "accept",  # or "decline" or "cancel"
        "content": {"answer": "yes"},
    }


async with await client.create_session(
    permissions={"on_request": PermissionHandler.approve_all},
    interaction={"on_elicitation_request": handle_elicitation},
) as session:
    ...
```

When `interaction.on_elicitation_request` is provided, the SDK automatically:

- Sends `requestElicitation: true` to the server during session creation/resumption
- Reports the `elicitation` capability on the session
- Dispatches `elicitation.requested` events to your handler
- Auto-cancels if your handler throws an error (so the server doesn't hang)

## Development

Install [uv](https://docs.astral.sh/uv/) and a supported [Node.js version](../nodejs/README.md#prerequisites), then from the repository root:

```bash
cd nodejs
npm install --ignore-scripts
```

```bash
cd test/harness
npm install --ignore-scripts
```

```bash
cd python
uv sync
uv run pytest
```

Signal-based E2E failures from `pytest-timeout` include an **Async timeout diagnostics** report
section with suspended coroutine await chains, pending JSON-RPC request IDs and
methods, session/transport state, and Python thread stacks. The same report is
saved under `python/.pytest-diagnostics/`. macOS in-process timeouts also capture a
one-second native thread sample there. RPC payloads and arbitrary frame locals
are not included. After recording the timeout, the harness cancels only the
abandoned test coroutine so it does not retain locks needed by later fixture
cleanup. The original timeout failure is retained; this does not abort native
runtime work or repair a missing RPC response.
