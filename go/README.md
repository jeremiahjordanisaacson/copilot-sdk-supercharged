# Copilot CLI SDK for Go

A Go SDK for programmatic access to the GitHub Copilot CLI.

## Prerequisites

To use the SDK, you'll need:

- Go 1.26.0 or later
- A matching native runtime package, embedded with the bundler below or supplied through `COPILOT_CLI_PATH`

## Installation

```bash
go get github.com/microsoft/copilot-sdk/go/v2
go get -tool github.com/microsoft/copilot-sdk/go/v2/cmd/bundler
go tool bundler
```

The SDK does not find the Copilot CLI on `PATH`. Before running your application, either embed the CLI with the bundler (from your `main` package directory):

```bash
go get -tool github.com/microsoft/copilot-sdk/go/v2/cmd/bundler   # once per module
go tool bundler                                                   # before each build
```

or point `COPILOT_CLI_PATH` at an installed Copilot CLI. Without either, `client.Start` fails with `managed Copilot runtime unavailable: the embedded bundle does not contain copilot-runtime ...`. See [Distributing your application with an embedded GitHub Copilot CLI](#distributing-your-application-with-an-embedded-github-copilot-cli) for details.

## Run the Sample

Try the interactive chat sample (from the repo root):

```bash
cd nodejs
npm install --ignore-scripts
export COPILOT_CLI_PATH="$PWD/node_modules/.bin/copilot"
cd ../go/samples
go run chat.go
```

The manual permission/tool-result resume sample can be run from the same directory:

```bash
go run ./manual_tool_resume
```

Print an edited permission request without starting the CLI:

```bash
go run chat.go --permission-envelope
```

The output retains unknown fields, explicit nulls, and large integers.

Run both permission-envelope and MCP refresh callbacks on an isolated JSON-RPC session, without the CLI:

```bash
go run chat.go --permission-envelope-mcp-refresh
```

The output contains the original `futureDetails` value and the correlated `runtimeRefresh` response.

## Quick Start

For experimental in-process AHP hosting, use `client.StartAhpHost(ctx, &copilot.AhpHostOptions{...})`.
Select at least one explicit transport: `LocalServer: &rpc.HostLocalServerOptions{}`
enables a local listener; `GitHubEnvironment: &rpc.HostGitHubEnvironmentOptions{Name: "My host", ComputeID: "my-compute"}`
registers a Mission Control environment. Both can be enabled. Import `rpc` from
`github.com/microsoft/copilot-sdk/go/v2/rpc`. No transport is enabled by default.
Local hostname, port, and WebSocket connection-token settings belong inside `LocalServer`.
Set top-level `Authentication: copilot.AhpHostAuthentication{Mode: "github"}`,
`{Mode: "none"}`, or `{Mode: "custom", RequireIdentity: "owner", Authenticate: validator}`
in every client mode. Mission Control requires `github`; `none` does not disable
the independent WebSocket connection token.
The custom validator takes `(context.Context, string)` (the decrypted admission
token) and returns `(*copilot.AhpAuthenticationResult, error)`: return nil to reject,
or the exact configured `Identity` and a mandatory future RFC3339 `ExpiresAt`.
Its context is cancelled when validation ends; late results cannot grant access.
Create/resume requests expose trusted, tagged `Authentication` alongside `Config`,
never inside it. Admission tokens are not GitHub or inference credentials; use
`Config.Inference.Providers` for BYOK inference independently of host admission.
The returned handle's `URL`, `Token`, `PID`, and `EnvironmentID` are optional pointers;
Mission Control-only hosting has no local URL. These APIs are experimental.
Call `host.ListSessions(ctx)` to read the complete advertised catalog of live and
dormant sessions.
Set top-level `ComputeID` to reuse the durable catalog across local and Mission
Control hosting; it must agree with `GitHubEnvironment.ComputeID` when both are
supplied. The runtime persists an omitted local-only identity. Publication
survives host shutdown; dormant application sessions require your resume callback.
Use the generated `client.RPC.Environments` namespace for environment list/get/delete operations.
See [runtime-supervised AHP hosting](../docs/runtime-supervised-host.md) for creation
and resume callbacks, resident-session publication, ownership, and shared-snapshot E2Es.

```go
package main

import (
	"context"
	"fmt"
	"log"

	copilot "github.com/microsoft/copilot-sdk/go/v2"
)

func main() {
	// Create client
	client := copilot.NewClient(&copilot.ClientOptions{Mode: copilot.ModeCodingAgent, Observability: copilot.ClientObservabilityOptions{

		// Start the client
		LogLevel: "error"},
	})

	if err := client.Start(context.Background()); err != nil {
		log.Fatal(err)
	}
	defer client.Stop()

	session, err := client.CreateSession(context.Background(), &copilot.CreateSessionOptions{Model: "gpt-5", Permissions: copilot.SessionPermissionOptions{OnRequest: copilot.PermissionHandler.ApproveAll}})
	if err != nil {
		log.Fatal(err)
	}
	defer session.Disconnect()

	// Set up event handler
	done := make(chan bool)
	session.On(func(event copilot.SessionEvent) {
		switch d := event.Data.(type) {
		case *copilot.AssistantMessageData:
			fmt.Println(d.Content)
		case *copilot.SessionIdleData:
			close(done)
		}
	})

	// Send a message
	_, err = session.Send(context.Background(), copilot.MessageOptions{
		Prompt: "What is 2+2?",
	})
	if err != nil {
		log.Fatal(err)
	}

	// Wait for completion
	<-done
}
```

When targeting MCP tools configured through `MCP.Servers`, remember the runtime
tool name is `<server-key>-<tool-name>`. For `Tools.AvailableTools` and
`Tools.ExcludedTools`, prefer the source-qualified form
`mcp:<server-key>-<tool-name>`. For `Agents.Definitions[].Tools` and
`Agents.Default.ExcludedTools`, use `<server-key>-<tool-name>` directly.

## Untyped JSON numbers

Only `ContentExclusionValidatePoliciesResult` decodes untyped JSON numbers as `json.Number` to preserve policy values without precision loss.
Existing RPC results, requests, callbacks, and session events keep their existing numeric representation, including `float64` for untyped numbers.
Typed numeric fields keep their declared Go types.
Use `json.Number.Int64()` or `json.Number.Float64()` when you need a numeric conversion, and handle the returned error.

## JSON-RPC errors

Use `errors.As` to inspect a runtime error without parsing its message, including
errors wrapped by SDK operations:

```go
var rpcErr *copilot.RPCError
if errors.As(err, &rpcErr) {
    fmt.Printf("RPC error %d: %s\n", rpcErr.Code, rpcErr.Message)
    if rpcErr.Data != nil {
        // Decode into an application-specific type when the payload schema is known.
        var details map[string]json.RawMessage
        if err := json.Unmarshal(rpcErr.Data, &details); err != nil {
            // The payload may be an array or scalar rather than an object.
            log.Printf("Error data is not an object: %v", err)
        }
    }
}
```

This example uses the standard `errors`, `encoding/json`, `fmt`, and `log` packages.
`RPCError.Data` is a `json.RawMessage` containing the original JSON value:
objects, arrays, strings, numbers, and booleans are preserved. Omitted `data`
is `nil`; explicit JSON null is the non-nil JSON text `null`. Empty values,
zero, and false are not treated as absent. Ordinary connection and local
precondition failures do not match `*copilot.RPCError`. The transport also uses
this type for locally synthesized inline-response callback failures, so matching
it does not prove that the runtime sent an error response.

`RPCError` aliases the existing transport error, so error identity, wrapping,
and `Error()` messages are unchanged. The error string does not include the
payload; accessing or logging it is an explicit application choice.
Avoid logging it indiscriminately: server-provided data may contain sensitive
information. Its fields and data bytes are shared with the wrapped error; copy
them before mutation.

## Skill providers (experimental)

Use `CreateSessionOptions.Skills.Provider` or `ResumeSessionOptions.Skills.Provider` to
serve session-scoped skills from your application instead of from `SKILL.md`
files on disk. The provider is ephemeral: it is not serialized or persisted, so
re-supply it on every resume. Resuming without a provider unbinds any previous
provider for that session.

<!-- docs-validate: hidden -->
<!--
```go
package main

import (
	"context"

	copilot "github.com/microsoft/copilot-sdk/go/v2"
	"github.com/microsoft/copilot-sdk/go/v2/rpc"
)

type memorySkillProvider struct{}

func (memorySkillProvider) ListSkills(ctx context.Context) ([]rpc.SkillProviderDescriptor, error) {
	return []rpc.SkillProviderDescriptor{{
		Name:        "review",
		Description: "Review code using the host application's policy",
	}}, nil
}

func (memorySkillProvider) ReadSkill(ctx context.Context, name string) (string, error) {
	if name != "review" {
		return "", copilot.ErrSkillNotFound
	}
	return "Review the changes and call out policy violations.", nil
}

func main() {
	ctx := context.Background()
	client := copilot.NewClient(&copilot.ClientOptions{Mode: copilot.ModeCodingAgent})

	session, err := client.CreateSession(ctx, &copilot.CreateSessionOptions{
		Skills: copilot.SessionSkillOptions{
			Provider: memorySkillProvider{},
			// Required only when ClientOptions.Mode is ModeEmpty.
			// Enabled: copilot.Bool(true),
		},
	})

	_, _ = session, err
}
```
-->
<!-- /docs-validate: hidden -->

```go
type memorySkillProvider struct{}

func (memorySkillProvider) ListSkills(ctx context.Context) ([]rpc.SkillProviderDescriptor, error) {
    return []rpc.SkillProviderDescriptor{{
        Name:        "review",
        Description: "Review code using the host application's policy",
    }}, nil
}

func (memorySkillProvider) ReadSkill(ctx context.Context, name string) (string, error) {
    if name != "review" {
        return "", copilot.ErrSkillNotFound
    }
    return "Review the changes and call out policy violations.", nil
}

session, err := client.CreateSession(ctx, &copilot.CreateSessionOptions{
	Skills: copilot.SessionSkillOptions{
		Provider: memorySkillProvider{},
		// Required only when ClientOptions.Mode is ModeEmpty.
		// Enabled: copilot.Bool(true),
	},
})
```

`ReadSkill` returns an error for which
`errors.Is(err, copilot.ErrSkillNotFound)` is true when a listed skill no
longer exists. Other errors are reported to the runtime as generic provider
failures so provider error text is not exposed to the model.

Skill providers are not supported for cloud sessions. Creating a cloud session
with a provider fails before the client connects with:
`Skill providers are not supported for cloud sessions.`

Provider methods can be called concurrently by the runtime, including from
sub-agents that inherit the root session binding. Implementations must be safe
for concurrent calls and should observe the `context.Context`. The context is
cancelled when the runtime abandons the request: the call times out, the
session disconnects or is deleted, or a resume replaces the provider. It is also
cancelled when the connection closes or the client is force-stopped.

### Supporting files (experimental)

To give a provider skill supporting files, such as scripts, references,
templates, and assets, set its descriptor's `Directory` to the absolute path of
the folder that holds them:

<!-- docs-validate: hidden -->
<!--
```go
package main

import (
	copilot "github.com/microsoft/copilot-sdk/go/v2"
	"github.com/microsoft/copilot-sdk/go/v2/rpc"
)

var _ = rpc.SkillProviderDescriptor{
	Name:        "release-notes",
	Description: "Writes release notes in the team's format.",
	Directory:   copilot.String("/srv/skills/release-notes"),
}

func main() {}
```
-->
<!-- /docs-validate: hidden -->

```go
var _ = rpc.SkillProviderDescriptor{
	Name:        "release-notes",
	Description: "Writes release notes in the team's format.",
	Directory:   copilot.String("/srv/skills/release-notes"),
}

```

When the skill is activated, the runtime lists the folder's files for the model.
See [Supporting files](../docs/features/skills.md#supporting-files-experimental) for details.

## Installation confirmation (experimental)

Set `ClientOptions.Installations.ConfirmationHandler` to receive the runtime's
`installations.confirm` callback through `Installations.ConfirmationHandler`. The
handler receives the generated `InstallationConfirmationRequest` and an
`InstallationConfirmationContext`, a `context.Context` cancelled when the review
is retired or the original connection closes. It returns only an explicit
`InstallationConfirmationDecision`: `confirm`, `decline` or `cancel`. The SDK
echoes the original challenge and review fingerprint; it never infers approval.

Match `OperationID` and `PolicySessionID` against the original action on this
exact connection before presenting the complete review. Missing legacy session
metadata does not select a default session. Refuse unknown operations or
incomplete reviews. Concurrent reviews are independent and do not block other
RPCs on the connection.

The callback context follows the runtime's numeric `$/cancelRequest`, including
runtime-enforced expiry, and is also cancelled for loss of the original
connection or client stop. Any separately spawned UI work must observe that
single context. Dropping an outbound installation or OAuth future does not
cancel that operation.

Call `client.RPC.MCP.PrepareInstall(...)` before `ApplyInstall(...)`. Register
its inert runtime-issued `OperationID`, original expiry and captured session on
this client before applying. Removal uses `PlanUninstall(...)` then
`ApplyUninstall(...)`; its `OperationID` identifies the operation, while
`PlanHandle` is the one-use removal input. Never interchange them. The
`Installations` namespace exposes `List`, `Recover`, `Status` and `Cancel`.
Control uncertain work using its original connection and operation ID, without
selecting a replacement session or replaying apply.

Owned OAuth uses `session.RPC.MCP.Oauth().PrepareLogin(...)` to return `LoginID`
before browser, network or cached-reconnect work. Keep that ID with the original
session and `ExpectedInstallationID` for `Login(...)` and `CancelLogin(...)`.
Preparation freezes reauthentication and display options. Dropping the login
future is not a substitute for `CancelLogin(...)`. Manual MCP OAuth retains its
direct `Login(...)` path.

These methods require a matching runtime and available owned-lifecycle support.
Capability negotiation does not promise availability; preserve typed refusals
instead of falling back to raw configuration writes. Generated presence and
transport tests do not establish live OAuth, activation or cross-process
recovery.

## Network callbacks (experimental)

Set `ClientOptions.Network` to a `NetworkConfig` when the SDK host should take over parts of the runtime's networking, for example when the runtime runs in WSL or a container and should use VS Code's proxy settings and the host's Kerberos tickets. Registration happens during `Start` (including the auto-start in `CreateSession` and `ResumeSession`), before sessions can be created. Without this option, or for a callback you leave nil, the runtime handles that part itself.

- `ResolveProxy(ctx, request)` decides the proxies for every request the runtime would otherwise route by ambient proxy settings: proxy environment variables, `NO_PROXY` and operating-system proxy settings are not consulted unless it returns `""`. The `NetworkResolveProxyRequest`'s `URL` is the request target as a PAC script sees it: without credentials or fragment, and for `https` and `wss` also without path and query. Return a PAC-style list such as `PROXY proxy.example:8080; HTTPS proxy.example:443; DIRECT` (the format of Electron's `session.resolveProxy`); return `"DIRECT"` for a direct connection, or `""` to let the runtime resolve the proxy itself, as if no callback were registered. Entry types the runtime doesn't support, such as SOCKS and QUIC, are skipped. If the callback returns an error, the request fails rather than connecting directly. Requests to loopback targets, and requests with an explicitly configured proxy, never consult it. The runtime caches answers, including `""`, for 5 seconds and waits at most 10 seconds for the callback.
- `AuthenticateNegotiate(ctx, request)` supplies the Kerberos token for a proxy's Negotiate challenge instead of the runtime's native credential lookup. The `NetworkAuthenticateNegotiateRequest`'s `Spn` is a service principal in the platform-independent `service/host[@REALM]` form; validate it before issuing credentials. Return a fresh base64 SPNEGO token without the `Negotiate ` prefix, or `""` when credentials are unavailable, which fails the request unless the proxy also offers Basic and `AuthenticateBasic` supplies credentials. The runtime waits at most 30 seconds for the callback (less when the request's own deadline is sooner). Tokens are not cached and must not be logged or persisted. The callback supplies the initial SPNEGO token only; exchanges requiring continuation tokens are not supported. Proxies chosen by `ResolveProxy` are authenticated the same way.
- `AuthenticateBasic(ctx, request)` supplies credentials for a proxy's Basic challenge on requests the runtime tunnels through the proxy (`https` and `wss` targets). The `NetworkAuthenticateBasicRequest` names the challenging `Proxy` (`http://host:port` or `https://host:port`), the proxy's optional `Realm`, which is untrusted text, and `PreviousRejected`, which is true when the proxy rejected the credentials the connection sent last. Return a `NetworkAuthenticateBasicResult` with `Username` and `Password` (nil means an empty password), or `nil` when credentials are unavailable, which fails the request with the proxy's challenge, as does an empty user name. The user name must not contain a colon, and neither the user name nor the password may contain control characters; the runtime fails the request otherwise. The runtime remembers the answer for that proxy and uses it for later connections, until the proxy rejects it; then it calls again with `PreviousRejected` set, so return different credentials, for example by asking the user, or `nil`. A later connection sends the answer without waiting for a challenge, unless the runtime may try Negotiate with that proxy first. A connection submits at most three sets of credentials. While a call is pending, other requests through that proxy wait for its answer. When a proxy offers both Negotiate and Basic, the runtime prefers Negotiate and answers with Basic when Negotiate is unavailable or the proxy rejects it. The runtime does not time the callback out: a request whose own deadline passes stops waiting, but the answer is still remembered. Credentials must not be logged or persisted.

A returned error, or a panic, is reported to the runtime as a callback failure. Each callback's `ctx` is cancelled when the runtime stops waiting (it cancels the request, for example after its timeout, or the connection closes); the SDK then stops waiting for the callback and ignores any later result, so a lookup that can hang should abandon its work once the context is done. If that happens before the callback starts, the callback is not called at all.

By default the callbacks serve only requests made for sessions this client creates or resumes. With `Scope: copilot.NetworkScopeRuntime` they also serve the runtime's shared background traffic, such as catalog refreshes and telemetry; only one connection at a time can hold that scope, so startup fails if another client holds it. The registration ends when the connection closes; a failed `Start`, including one whose context is cancelled, closes it.

<!-- docs-validate: hidden -->
<!--
```go
package main

import (
	"context"

	copilot "github.com/microsoft/copilot-sdk/go/v2"
)

func lookUpProxy(ctx context.Context, url string) (string, error) {
	return "", nil
}

func acquireSPNEGOToken(ctx context.Context, spn string) (string, error) {
	return "", nil
}

func lookUpProxyCredentials(ctx context.Context, proxy string, previousRejected bool) (*copilot.NetworkAuthenticateBasicResult, error) {
	return nil, nil
}

func main() {
	client := copilot.NewClient(&copilot.ClientOptions{ Mode: copilot.ModeCodingAgent,
		Network: &copilot.NetworkConfig{
			Scope: copilot.NetworkScopeRuntime,
			ResolveProxy: func(ctx context.Context, request copilot.NetworkResolveProxyRequest) (string, error) {
				return lookUpProxy(ctx, request.URL) // for example "PROXY proxy.example:8080; DIRECT"
			},
			AuthenticateNegotiate: func(ctx context.Context, request copilot.NetworkAuthenticateNegotiateRequest) (string, error) {
				return acquireSPNEGOToken(ctx, request.Spn) // host-side credential lookup
			},
			AuthenticateBasic: func(ctx context.Context, request copilot.NetworkAuthenticateBasicRequest) (*copilot.NetworkAuthenticateBasicResult, error) {
				return lookUpProxyCredentials(ctx, request.Proxy, request.PreviousRejected) // nil when unavailable
			},
		},
	})
	_ = client
}
```
-->
<!-- /docs-validate: hidden -->

```go
client := copilot.NewClient(&copilot.ClientOptions{ Mode: copilot.ModeCodingAgent,
    Network: &copilot.NetworkConfig{
        Scope: copilot.NetworkScopeRuntime,
        ResolveProxy: func(ctx context.Context, request copilot.NetworkResolveProxyRequest) (string, error) {
            return lookUpProxy(ctx, request.URL) // for example "PROXY proxy.example:8080; DIRECT"
        },
        AuthenticateNegotiate: func(ctx context.Context, request copilot.NetworkAuthenticateNegotiateRequest) (string, error) {
            return acquireSPNEGOToken(ctx, request.Spn) // host-side credential lookup
        },
        AuthenticateBasic: func(ctx context.Context, request copilot.NetworkAuthenticateBasicRequest) (*copilot.NetworkAuthenticateBasicResult, error) {
            return lookUpProxyCredentials(ctx, request.Proxy, request.PreviousRejected) // nil when unavailable
        },
    },
})

```

## Distributing your application with an embedded GitHub Copilot CLI

The SDK supports bundling, using Go's `embed` package, the Copilot CLI binary within your application's distribution.
This allows you to bundle a specific CLI version and avoid external dependencies on the user's system.
The bundler downloads the matching `github-copilot-<version>-<platform>.tgz`
asset from `github/copilot-cli` for stable/prerelease runtimes or `microsoft/copilot-sdk`
for unstable runtimes, verifying it against the release's `SHA256SUMS.txt`.

Follow these steps to embed the CLI:

1. Run `go get -tool github.com/microsoft/copilot-sdk/go/v2/cmd/bundler`. This is a one-time setup step per project.
2. Run `go tool bundler` in your build environment just before building your application.

When your application calls `copilot.NewClient`, the SDK extracts and loads the embedded runtime.

If the user cache cannot be determined, Unix uses
`<temp>/copilot-sdk-cache-<uid>` with owner-only permissions (`0700`), checking
ownership and permissions before reuse. No `HOME` is required. The selected
temporary base is trusted, like `COPILOT_HOME` or `embeddedcli.Config.Directory`;
the application must keep these locations protected from replacement by other
users. Other platforms retain the existing temporary-directory fallback.
Legacy shared Unix caches are not reused, so the first fallback install is cold.

The bundler includes the native runtime library for the [in-process transport](#in-process-transport) without a build tag.

## In-process transport

SDK v2 defaults to loading the native runtime into the application process. It keeps framed JSON-RPC over the C ABI, but provides no crash isolation or sandbox.

Build normally:

```sh
go build
```

```go
client := copilot.NewClient(&copilot.ClientOptions{Mode: copilot.ModeCodingAgent, Runtime: copilot.InProcessConnection{},
})
if err := client.Start(context.Background()); err != nil {
	log.Fatal(err)
}
defer client.Stop()

```

Resolution and requirements:

- Supported native hosts are macOS, Linux, and Windows on amd64 or arm64.
- For native-free subprocess or external-server applications, build with
  `go build -tags copilot_no_inprocess` to exclude FFI and its native dependencies.
  Then explicitly select `SpawnedStdioConnection`, `SpawnedTCPConnection`, or `TCPConnection`,
  or set `COPILOT_SDK_DEFAULT_CONNECTION=stdio`. In-process selection, including
  the omitted connection's default, fails with this tag; there is no automatic
  fallback. Without it, Linux builds can require glibc even with `CGO_ENABLED=0`,
  preventing startup in glibc-free images such as `scratch` or Alpine.
- With no override, `ClientOptions.Runtime == nil` selects in-process.
  Set `COPILOT_SDK_DEFAULT_CONNECTION=stdio` or use `SpawnedStdioConnection{}` to
  retain a subprocess. An explicit connection always takes precedence.
- Set `COPILOT_CLI_PATH` only when using an externally provisioned compatible runtime package; otherwise the bundled runtime is used. No `PATH` lookup is performed.
- Embedded runtime versions are isolated in separate cache directories. Start fails loudly if the native runtime is unavailable.
- Managed child-process start fails if the embedded `copilot-runtime` and
  `runtime.node` pair is unavailable; explicit paths and `COPILOT_CLI_PATH`
  remain direct overrides.
- Linux in-process bundles include both glibc and musl runtime packages and select the matching package automatically at startup.
- Only one native runtime version may be loaded per process.

`Observability.Telemetry` configures per-runtime startup, including in-process. Omitted settings inherit the environment; policy takes precedence. In-process runtimes do not expose child-process settings:

- `Env` — set variables in the host process environment instead.
- `WorkingDirectory` — the runtime shares the host process's working directory. Set `CreateSessionOptions.WorkingDirectory` instead.

FFI uses [purego](https://github.com/ebitengine/purego). Linux `CGO_ENABLED=0` builds require glibc; Alpine/musl in-process builds require `CGO_ENABLED=1` with a musl C toolchain.

## API Reference

### Client

- `NewClient(options *ClientOptions) *Client` - Create a new client
- `Start(ctx context.Context) error` - Start the CLI server
- `Stop() error` - Gracefully stop the CLI server. For an owned stdio process, requests runtime shutdown, closes stdin, and waits up to 10 seconds for host cleanup (including telemetry) and natural exit before falling back to a forced termination.
- `ForceStop()` - Forcefully stop without graceful RPC cleanup. Retires local event subscriptions and session callbacks, including entries held by dispatch snapshots or unsubscribe handles. Pending response waits fail without waiting for idle or their context deadlines; already-dispatched handlers are not joined. Late event registration is logged and returns a no-op unsubscribe, and a late tool-replacement acknowledgment cannot restore retired handlers.
- A plain `SendAndWait` that has already received its terminal idle or error preserves that result when local session retirement races the wait. An earlier event handler may also call `Disconnect` on the terminal event without losing that result. Without retirement, the wait still lets earlier synchronous handlers finish; a forced stop does not join those handlers or complete waits whose terminal dispatch they are still blocking.
- `CreateSession(ctx context.Context, config *CreateSessionOptions) (*Session, error)` - Create a new session
- `ResumeSession(ctx context.Context, sessionID string, config *ResumeSessionOptions) (*Session, error)` - Resume an existing session
- `ListSessions(ctx context.Context, filter *SessionListFilter) ([]SessionMetadata, error)` - List sessions (with optional filter)
- `DeleteSession(ctx context.Context, sessionID string) error` - Delete a session permanently
- `GetLastSessionID(ctx context.Context) (*string, error)` - Get the ID of the most recently updated session
- `Ping(ctx context.Context, message string) (*PingResponse, error)` - Ping the server
- `RuntimePort() int` - TCP port the runtime is listening on (0 if stdio)
- `GetForegroundSessionID(ctx context.Context) (*string, error)` - Get the session ID currently displayed in TUI (TUI+server mode only)
- `SetForegroundSessionID(ctx context.Context, sessionID string) error` - Request TUI to display a specific session (TUI+server mode only)
- `On(handler SessionLifecycleHandler) func()` - Subscribe to all lifecycle events; returns unsubscribe function
- `OnEventType(eventType SessionLifecycleEventType, handler SessionLifecycleHandler) func()` - Subscribe to specific lifecycle event type

**Session Lifecycle Events:**

```go
// Subscribe to all lifecycle events
unsubscribe := client.On(func(event copilot.SessionLifecycleEvent) {
	fmt.Printf("Session %s: %s\n", event.SessionID, event.Type)
})
defer unsubscribe()

// Subscribe to specific event type
unsubscribeForeground := client.OnEventType(copilot.SessionLifecycleForeground, func(event copilot.SessionLifecycleEvent) {
	fmt.Printf("Session %s is now in foreground\n", event.SessionID)
})
defer unsubscribeForeground()

```

Event types: `SessionLifecycleCreated`, `SessionLifecycleDeleted`, `SessionLifecycleUpdated`, `SessionLifecycleForeground`, `SessionLifecycleBackground`

**ClientOptions:**

- `Mode` (ClientMode, required): Select `ModeCodingAgent` for CLI-like behavior or `ModeEmpty` to opt into features explicitly. `NewClient` panics if options or mode are omitted.
  Feature settings live in typed groups on `ClientOptions`, `CreateSessionOptions`,
  and `ResumeSessionOptions`; dotted names below identify those fields. This API
  uses grouped create/resume RPC payloads and requires protocol 4 runtimes.

- `Runtime` (RuntimeConnection): How the SDK connects to the runtime. Construct via one of:
    - `SpawnedStdioConnection{Path, Args, Env, WorkingDirectory}` — spawn a runtime over stdio
    - `SpawnedTCPConnection{Port, ConnectionToken, Path, Args, Env, WorkingDirectory}` — spawn a runtime that listens on TCP
    - `TCPConnection{Host, Port, ConnectionToken}` — connect to an already-running runtime (no process spawned)
    - `InProcessConnection{}` — the default if `Connection` is nil. Host the runtime in-process via the native FFI library. See [In-process transport](#in-process-transport).

    When `Path` is empty for stdio/tcp, the SDK uses `COPILOT_CLI_PATH` when set, then the bundled `copilot-runtime` and adjacent `runtime.node`.

    `ForDefault(&OwnedRuntimeOptions{...})` synchronously resolves `COPILOT_SDK_DEFAULT_CONNECTION` at invocation (`inprocess` when unset, or `stdio`) without starting a runtime. A nil `Runtime` uses the same default at construction.
    `SpawnedStdioConnection` and `SpawnedTCPConnection` alone accept `Env` and `WorkingDirectory`.

- Owned runtimes accept `BaseDirectory` and `SessionIdleTimeoutSeconds`. `BaseDirectory` selects Copilot data and sets child-process `COPILOT_HOME`; empty uses `~/.copilot`. `TCPConnection` omits both settings and rejects non-default `GitHub.Token`, `GitHub.UseLoggedInUser`, `Observability.LogLevel` and `Observability.Telemetry`. Embedded CLI extraction remains controlled by `embeddedcli.Config.Dir`.
- `Extensions.LaunchProvider` (ExtensionLaunchProvider): Experimental connection-level resolver for extension launch profiles. `Start` installs the reverse-RPC handler and registers the provider before sessions can be created.
- `Network` (\*NetworkConfig): **Experimental.** Network callbacks through which the SDK host resolves the runtime's proxies (`ResolveProxy`), supplies Kerberos tokens for proxies' Negotiate challenges (`AuthenticateNegotiate`) and supplies credentials for proxies' Basic challenges (`AuthenticateBasic`). `Start` installs the `network.resolveProxy`, `network.authenticateNegotiate` and `network.authenticateBasic` handlers for the configured callbacks and registers them with the optional `Scope` (`NetworkScopeConnection` by default, or `NetworkScopeRuntime`) before sessions can be created. See [Network callbacks](#network-callbacks-experimental).
- `Installations.ConfirmationHandler` (InstallationConfirmationHandler): Experimental connection-global human review for `installations.confirm`. Receives the typed request, a per-request cancellation context and a separate connection-closed signal, then returns an explicit decision. Does not enable installation capabilities.
- `Observability.LogLevel` (string): Log level. When empty (default), the runtime uses its own default level (the SDK does not pass `--log-level`).
- Child-process `Env` ([]string): Environment variables (nil inherits from the process; an empty slice supplies an empty environment).

    For the native standalone runtime, include
    `"COPILOT_TELEMETRY_DISABLED=true"` in child-process `Env` before startup to disable
    Copilot-owned GitHub and Entra authentication telemetry process-wide, including sessionless
    events. Authentication, `GitHub.OnTelemetry` forwarding, and user-configured
    OpenTelemetry export remain unchanged. This is separate from
    `GitHub.TelemetryEnabled: copilot.Bool(false)`, which disables only a session's
    pipeline. The value must be exactly `"true"`; changing it requires a process
    restart. `COPILOT_GITHUB_TELEMETRY_DISABLED` remains native-runtime/GitHub-only. In-process connections
    have no `Env` setting; set the variable in the host process environment
    before starting the runtime instead.

- `GitHub.Token` (string): GitHub token for authentication. When provided, takes priority over other auth methods.
- `GitHub.UseLoggedInUser` (\*bool): Whether to use logged-in user for authentication (default: true, but false when `GitHub.Token` is provided). Cannot be used with `TCPConnection`.
- `Observability.Telemetry` (\*TelemetryConfig): OpenTelemetry configuration for the runtime. Providing this enables telemetry — no separate flag needed. See [Telemetry](#telemetry) below.
- `SessionFS` (\*SessionFSConfig): Custom session filesystem provider configuration. For the `view` tool to read provider-only images, set `Capabilities.Binary` and return a provider implementing `SessionFSBinaryProvider` (`ReadFileBytes` and `WriteFileBytes`) from `State.CreateSessionFSProvider`. Image reads do not fall back to local files. Binary reads and writes are limited to 50,330,880 bytes before encoding or decoding.

**CreateSessionOptions:**

- `Model` (string): Model to use ("gpt-5", "claude-sonnet-4.5", etc.). **Required when using custom provider.**
- `Inference.ReasoningEffort` (string): Reasoning effort level for models that support it ("low", "medium", "high", "xhigh", "max"). Use `ListModels()` to check which models support this option.
- `SessionID` (string): Custom session ID
- `Tools.Definitions` ([]Tool): Custom tools exposed to the CLI
- `SystemMessage` (\*SystemMessageConfig): System message configuration. Supports three modes:
    - **append** (default): Appends `Content` after the SDK-managed prompt
    - **replace**: Replaces the entire prompt with `Content`
    - **customize**: Selectively override individual sections via `Sections` map (keys: `SectionPreamble`, `SectionIdentity`, `SectionTone`, `SectionToolEfficiency`, `SectionEnvironmentContext`, `SectionCodeChangeRules`, `SectionGuidelines`, `SectionSafety`, `SectionToolInstructions`, `SectionCustomInstructions`, `SectionRuntimeInstructions`, `SectionLastInstructions`; values: `SectionOverride` with `Action` and optional `Content`)
- `Inference.Providers` ([]NamedProviderConfig): Named BYOK connections. See [Custom Providers](#custom-providers).
- `Events.Streaming` (\*bool): Enable streaming delta events (nil = runtime default)
- `State.InfiniteSessions` (\*InfiniteSessionConfig): Automatic context compaction configuration
- `Execution.Autopilot` (\*rpc.AutopilotOptions, experimental): Autopilot policy, also accepted by `ResumeSessionOptions` and options update. `ContinuationEnabled` defaults to true and does not change session mode; `MaxContinues` limits continuations outside an active objective (non-negative integer, default five, zero allows none). Updates and warm resumes preserve omitted fields; an empty object changes nothing. Re-supply on cold resume.
- `WorkingDirectory` (string): Working directory for the session (default: runtime process working directory)
- `State.EnableCrossSessionStore` (\*bool): Enables the cross-session store for search and retrieval across sessions. When unset in `ModeCodingAgent`, the runtime default applies (enabled). In `ModeEmpty`, defaults to disabled.
- `GitHub.TokenProvider` (GitHubTokenProvider): Acquires session-scoped GitHub tokens on demand. Return `GitHubTokenResult` with an `ExpiresIn` value that leaves more than one hour after the runtime validates the token (production GitHub tokens typically use `8 * 60 * 60` seconds), or `GitHubTokenCancelled`. Cannot be combined with `GitHub.Token`.
- `Permissions.OnRequest` (PermissionHandlerFunc): Optional handler called before each tool execution to approve or deny it. When nil, permission requests are emitted as events and left pending for manual resolution. `copilot.PermissionHandler.ApproveAll` approves requests when managed settings are disabled and returns an error when `GitHub.FetchManagedSettings` is true. Custom handlers can inspect `RequiresManagedApproval()` for human-facing confirmation logic. See [Permission Handling](#permission-handling) section.
- `Permissions.OnRequestWithPrompt` (PermissionHandlerWithPromptFunc): Optional compatibility-preserving alternative that also receives the derived user-facing prompt. Takes precedence when both permission handlers are set. See [Permission Handling](#permission-handling) section.
- `Interaction.OnUserInputRequest` (UserInputHandler): Handler for legacy question-and-answer requests from the agent. Enables the legacy `ask_user` tool. See [User Input Requests](#user-input-requests) section.
- `Interaction.OnAttributedUserInputRequest` (AttributedUserInputHandler): Same as `Interaction.OnUserInputRequest`, but its result can say a person answered. Takes precedence when both are set. See [Reporting a person's answers](#reporting-a-persons-answers).
- `Interaction.OnShellAuthenticationRequest` (ShellAuthenticationHandler): Handler for passwords and other answers that shell commands run by the agent ask for, such as `sudo -A`, `ssh`, and `git` over HTTPS. The answer goes only to the program that asked; the model never sees it. Without a handler, those commands fail as they do without a terminal. See [Shell password prompts](../docs/features/shell-password-prompts.md).
- `Interaction.AskUserVariant` (AskUserVariant): Selects the model-facing shape of the `ask_user` tool. The zero value preserves legacy behavior; use `AskUserVariantElicitation` with `Interaction.OnElicitationRequest` or `Interaction.OnAttributedElicitationRequest`.
- `GitHub.InteractiveUser` (\*bool): Declares that a person types this session's messages, as in an editor chat panel. Enables the runtime's user-message analysis telemetry for user-authored messages; automated messages stay excluded. Nil or false keeps the SDK default of off. Ignored for cloud sessions.
- `Permissions.Mode` (rpc.PermissionMode): Applies `manual`, `assisted`, or `allow-all` before the session's first turn, before `CreateSession` returns. Uses the same checks as `session.RPC.Permissions.SetMode`; `Session.PermissionModeResult()` reports whether it was applied and the authoritative mode. Not supported for cloud sessions.
- `Hooks.Handlers` (\*SessionHooks): Hook handlers for session lifecycle events. See [Session Hooks](#session-hooks) section.
- `Interaction.Commands` ([]CommandDefinition): Slash-commands registered for this session. See [Commands](#commands) section.
- `Interaction.OnElicitationRequest` (ElicitationHandler): Handler for elicitation requests from the server. See [Elicitation Requests](#elicitation-requests-serverclient) section.
- `Interaction.OnAttributedElicitationRequest` (AttributedElicitationHandler) and `Interaction.OnAttributedExitPlanModeRequest` (AttributedExitPlanModeRequestHandler): Same as `Interaction.OnElicitationRequest` and `Interaction.OnExitPlanModeRequest`, but their results can say a person answered. Each takes precedence over its plain handler when both are set. See [Reporting a person's answers](#reporting-a-persons-answers).

**ResumeSessionOptions:**

- `Permissions.OnRequest` (PermissionHandlerFunc): Optional handler called before each tool execution to approve or deny it. See [Permission Handling](#permission-handling) section.
- `Permissions.OnRequestWithPrompt` (PermissionHandlerWithPromptFunc): Optional alternative that also receives the derived user-facing prompt. Takes precedence when both permission handlers are set.
- `Tools.Definitions` ([]Tool): Tools to expose when resuming
- `Inference.ReasoningEffort` (string): Reasoning effort level for models that support it
- `Inference.Providers` ([]NamedProviderConfig): Named BYOK connections. See [Custom Providers](#custom-providers).
- `Events.Streaming` (\*bool): Enable streaming delta events (nil = runtime default)
- `Interaction.Commands` ([]CommandDefinition): Slash-commands. See [Commands](#commands) section.
- `Interaction.OnElicitationRequest` (ElicitationHandler): Elicitation handler. See [Elicitation Requests](#elicitation-requests-serverclient) section.
- `Interaction.OnAttributedUserInputRequest`, `Interaction.OnAttributedExitPlanModeRequest`, and `Interaction.OnAttributedElicitationRequest`: Re-supply the attributed prompt handlers on resume. See `CreateSessionOptions`.
- `Interaction.AskUserVariant` (AskUserVariant): Selects the model-facing shape of the `ask_user` tool on cold resume. Re-supply `AskUserVariantElicitation` with `Interaction.OnElicitationRequest` or `Interaction.OnAttributedElicitationRequest`; the zero value preserves legacy behavior.
- `GitHub.InteractiveUser` (\*bool): Re-supplies the interactive-user declaration on cold resume. It is ignored when resuming a session that is already active.
- `Permissions.Mode` (rpc.PermissionMode): Applied before resumed pending work continues. If it is refused (for example by managed policy), continued work runs under the mode `session.PermissionModeResult()` reports. See `CreateSessionOptions.Permissions.Mode`.
- `GitHub.TokenProvider` (GitHubTokenProvider): Replaces the session-scoped token provider when resuming. Cannot be combined with `GitHub.Token`.

<!-- docs-validate: hidden -->
<!--
```go
package main

import (
	"context"

	copilot "github.com/microsoft/copilot-sdk/go/v2"
)

func acquireToken(host string) (string, error) {
	return "", nil
}

func main() {
	ctx := context.Background()
	client := copilot.NewClient(&copilot.ClientOptions{Mode: copilot.ModeCodingAgent})

	session, err := client.CreateSession(ctx, &copilot.CreateSessionOptions{GitHub: copilot.SessionGitHubOptions{TokenProvider: func(args copilot.GitHubTokenProviderArgs) (*copilot.GitHubTokenProviderResult, error) {
		token, err := acquireToken(args.Host)
		if err != nil {
			return nil, err
		}
		return copilot.GitHubTokenResult(&copilot.GitHubToken{
			AccessToken: token,
			ExpiresIn:   8 * 60 * 60,
		}), nil
	}},
	})
	_, _ = session, err
}
```
-->
<!-- /docs-validate: hidden -->

```go
session, err := client.CreateSession(ctx, &copilot.CreateSessionOptions{GitHub: copilot.SessionGitHubOptions{TokenProvider: func(args copilot.GitHubTokenProviderArgs) (*copilot.GitHubTokenProviderResult, error) {
	token, err := acquireToken(args.Host)
	if err != nil {
		return nil, err
	}
	return copilot.GitHubTokenResult(&copilot.GitHubToken{
		AccessToken: token,
		ExpiresIn:   8 * 60 * 60,
	}), nil
}},
})

```

Initial acquisition runs during session creation or resume. Cancellation, provider errors, and invalid token responses reject that operation instead of falling back to ambient authentication. Idle sessions refresh only before their next credential-consuming operation; there is no background refresh timer.

### Session

- `Send(ctx context.Context, options MessageOptions) (string, error)` - Send a message
- `On(handler SessionEventHandler) func()` - Subscribe to events (returns unsubscribe function)
- `Abort(ctx context.Context) error` - Abort the currently processing message
- `SetTools(ctx context.Context, tools []Tool) error` - Replace this client's live custom tools and handlers for the session. See [changing tools](../docs/features/changing-tools.md) for shared behavior and active-turn limitations.
- `GetEvents(ctx context.Context) ([]SessionEvent, error)` - Get event history
- `Disconnect() error` - Disconnect the session (releases in-memory resources, preserves disk state)
- `UI() *SessionUI` - Interactive UI API for elicitation dialogs
- `Capabilities() SessionCapabilities` - Host capabilities (e.g. elicitation support)

#### Message source

Set `MessageOptions.Source` to `copilot.MessageSourceAgent(id)` for messages from
an identified agent. Use `copilot.MessageSourceSystem` for application-internal
context, not as a substitute for agent provenance. Use `copilot.MessageSourceUser`
for explicit user provenance, or leave it empty to omit `source` from the request
and preserve the runtime's default behavior.

```go
_, err := session.Send(ctx, copilot.MessageOptions{
	Prompt: "Review complete. The build passed.",
	Source: copilot.MessageSourceAgent("reviewer"),
	Mode:   "enqueue",
})

```

`MessageSourceAgent` returns a `MessageSource` containing `agent-` followed by the
unchanged ID, so `"reviewer"` becomes `"agent-reviewer"`. It does not trim
whitespace, change case, or remove an existing prefix.

Use `copilot.MessageSourceAutomation(id)` for a turn sent on behalf of an automation
the user configured, such as a recurring check-in; it becomes `automation-<id>`.
An automation turn defines the session's task like a user message but carries no human authority; see [Message provenance](../docs/features/steering-and-queueing.md#message-provenance).

Source is independent of delivery `Mode` and `AgentMode`; it does not replace the
session's `SystemMessage` configuration. `SendAndWait` accepts the same options
and waits for response completion, returning `nil` if no assistant message arrives.
Sub-agent events remain visible to listeners but do not complete the wait or
supply its reply.

### Helper Functions

- `Bool(v bool) *bool` - Helper to create bool pointers (e.g. for `Events.Streaming`)
- `Int(v int) *int` - Helper to create int pointers for `MinLength`, `MaxLength`
- `String(v string) *string` - Helper to create string pointers
- `Float64(v float64) *float64` - Helper to create float64 pointers

### System Message Customization

Control the system prompt using `SystemMessage` in session config:

```go
session, err := client.CreateSession(ctx, &copilot.CreateSessionOptions{SystemMessage: &copilot.SystemMessageConfig{
	Content: "Always check for security vulnerabilities before suggesting changes.",
},
})

```

The SDK auto-injects environment context, tool instructions, and security guardrails. The default CLI persona is preserved, and your `Content` is appended after SDK-managed sections. To change the persona or fully redefine the prompt, use `Mode: "replace"` or `Mode: "customize"`.

#### Customize Mode

Use `Mode: "customize"` to selectively override individual sections of the prompt while preserving the rest:

```go
session, err := client.CreateSession(ctx, &copilot.CreateSessionOptions{SystemMessage: &copilot.SystemMessageConfig{
	Mode: "customize",
	Sections: map[string]copilot.SectionOverride{
		// Replace the tone/style section
		copilot.SectionTone: {Action: "replace", Content: "Respond in a warm, professional tone. Be thorough in explanations."},
		// Remove coding-specific rules
		copilot.SectionCodeChangeRules: {Action: "remove"},
		// Append to existing guidelines
		copilot.SectionGuidelines: {Action: "append", Content: "\n* Always cite data sources"},
	},
	// Additional instructions appended after all sections
	Content: "Focus on financial analysis and reporting.",
},
})

```

Available section constants: `SectionPreamble`, `SectionIdentity`, `SectionTone`, `SectionToolEfficiency`, `SectionEnvironmentContext`, `SectionCodeChangeRules`, `SectionGuidelines`, `SectionSafety`, `SectionToolInstructions`, `SectionCustomInstructions`, `SectionRuntimeInstructions`, `SectionLastInstructions`.

`SectionIdentity` and `SectionToolInstructions` are section _groups_ that target a collection of related sub-sections as a unit. Use `SectionPreamble` to target just the identity preamble without affecting its sibling sub-sections.

`SectionLastInstructions` (`last_instructions`) includes configured subagent-model guidance when the `task` tool is available. Removing or replacing this section also removes that guidance; a `SectionOverride.Transform` callback receives the complete section, including the guidance, and its returned content is authoritative. Append, prepend, and preserve retain their usual section semantics. These overrides change prompt prose only, not configured subagent models, tool availability, or runtime dispatch policy. `SectionRuntimeInstructions` is a separate section: removing it does not remove `SectionLastInstructions`.

Each section override supports five static actions:

- **`replace`** — Replace the section content entirely
- **`remove`** — Remove the section from the prompt
- **`append`** — Add content after the existing section
- **`prepend`** — Add content before the existing section
- **`preserve`** — No-op that opts an individually-addressable section out of a group-level `remove`

A sixth operation, `transform`, computes the new content from the current content. Set the `Transform` callback on a `SectionOverride` instead of `Action`; it takes precedence over `Action` and `Content`. The SDK calls it with the section's current content and uses the string it returns. Transform callbacks apply in `customize` mode only. If the callback returns an error, the section keeps its current content.

```go
session, err := client.CreateSession(ctx, &copilot.CreateSessionOptions{SystemMessage: &copilot.SystemMessageConfig{
	Mode: "customize",
	Sections: map[string]copilot.SectionOverride{
		copilot.SectionGuidelines: {
			Transform: func(current string) (string, error) {
				return current + "\n* Always cite data sources", nil
			},
		},
	},
},
})

```

Unknown section IDs are handled gracefully: content from `replace`/`append`/`prepend` overrides is appended to additional instructions, and `remove` overrides are silently ignored.

## Auto routing tiers

The canonical values are `AutoTierEfficiency`, `AutoTierBalance`, `AutoTierIntelligence`, and `AutoTierFast`, which send `efficiency`, `balance`, `intelligence`, and `fast` on the wire. Fast is an integrator-only latency preset, not a fourth first-party GitHub Copilot preference. The SDK forwards the requested value without deciding eligibility or inspecting client identity. An externally supplied older runtime returns its native runtime or JSON-RPC error; the SDK does not downgrade or silently ignore the request.

Omitting the tier on create uses the runtime default rather than Balance. A cold resume restores the persisted tier unless the resume request supplies an explicit override.

Change the Auto routing preference without changing the selected model. The runtime does not apply the preference immediately: it records the request and commits it only when a later user turn using the `auto` model successfully obtains a usable model from the provider, so a `pending` status confirms acceptance rather than effect. Only the most recent request survives.

Watch for the outcome through the `session.model_change` event on success or the ephemeral `session.auto_tier_switch_failed` event on failure. A failed activation leaves the incumbent effective tier unchanged. Read the authoritative committed, pending, and activating preferences at any time through the session's `model.getCurrent` RPC method.

```go
tier := copilot.AutoTierIntelligence
result, err := session.SetAutoTier(ctx, &tier)
if err != nil {
	return err
}
if result.Status == rpc.ModelSwitchAutoTierStatusPending {
	// Accepted, but not yet in effect.
}

// Return to the provider's default Auto routing.
_, err = session.SetAutoTier(ctx, nil)

```

`SetModel` accepts the same preference through `SetModelOptions.AutoTier`, which stages the tier atomically with selecting `auto`. Set `ResetAutoTier` instead to return to provider-default routing; the two options are mutually exclusive.

For Copilot Fusion, use the CLI's names: model `"fusion"` with `CapiSessionOptions.FusionTier` on create or resume, `SetModelOptions.FusionTier` on `SetModel`, or `session.SetFusionTier`. The tiers are `FusionTierStandard`, `FusionTierHigh`, and `FusionTierMax`. The routing identifiers these replace (`balance`, `hydrafusion`, and `hydrafusion-max`, and the `hydrafusion` and `hydrafusion-max` model IDs) remain accepted but are deprecated. See [Copilot Fusion names](../docs/features/session-persistence.md#copilot-fusion-names).

See [Auto tier persistence](../docs/features/session-persistence.md#auto-tier-persistence) for the full lifecycle rules.

## Image Support

The SDK supports image attachments via the `Attachments` field in `MessageOptions`. You can attach images by providing their file path, or by passing base64-encoded data directly using a blob attachment:

<!-- docs-validate: hidden -->
<!--
```go
package main

import (
	"context"

	copilot "github.com/microsoft/copilot-sdk/go/v2"
)

func main() {
	var session *copilot.Session
	var err error
	base64ImageData := "iVBORw0KGgo="

	// File attachment — runtime reads from disk
	_, err = session.Send(context.Background(), copilot.MessageOptions{
		Prompt: "What's in this image?",
		Attachments: []copilot.Attachment{
			&copilot.AttachmentFile{
				DisplayName: "image.jpg",
				Path:        "/path/to/image.jpg",
			},
		},
	})

	// Blob attachment — provide base64 data directly
	mimeType := "image/png"
	_, err = session.Send(context.Background(), copilot.MessageOptions{
		Prompt: "What's in this image?",
		Attachments: []copilot.Attachment{
			&copilot.AttachmentBlob{
				Data:     &base64ImageData,
				MIMEType: mimeType,
			},
		},
	})
	_ = err
}
```
-->
<!-- /docs-validate: hidden -->

```go
// File attachment — runtime reads from disk
_, err = session.Send(context.Background(), copilot.MessageOptions{
	Prompt: "What's in this image?",
	Attachments: []copilot.Attachment{
		&copilot.AttachmentFile{
			DisplayName: "image.jpg",
			Path:        "/path/to/image.jpg",
		},
	},
})

// Blob attachment — provide base64 data directly
mimeType := "image/png"
_, err = session.Send(context.Background(), copilot.MessageOptions{
	Prompt: "What's in this image?",
	Attachments: []copilot.Attachment{
		&copilot.AttachmentBlob{
			Data:     &base64ImageData,
			MIMEType: mimeType,
		},
	},
})

```

Supported image formats are PNG, JPEG, WebP, and GIF. Images in other formats, such as BMP or TIFF, are not sent to the model. The agent's `view` tool can also read images directly from the filesystem, so you can also ask questions like:

```go
_, err = session.Send(context.Background(), copilot.MessageOptions{
	Prompt: "What does the most recent jpg in this directory portray?",
})

```

### Tools

Expose your own functionality to Copilot by attaching tools to a session.

#### Using DefineTool (Recommended)

Use `DefineTool` for type-safe tools with automatic JSON schema generation:

<!-- docs-validate: hidden -->
<!--
```go
package main

import (
	"context"

	copilot "github.com/microsoft/copilot-sdk/go/v2"
)

type Issue struct {
	ID      string
	Summary string
}

func fetchIssue(id string) (Issue, error) { return Issue{ID: id}, nil }

func main() {
	client := copilot.NewClient(&copilot.ClientOptions{Mode: copilot.ModeCodingAgent})

	type LookupIssueParams struct {
		ID string `json:"id" jsonschema:"Issue identifier"`
	}

	lookupIssue := copilot.DefineTool("lookup_issue", "Fetch issue details from our tracker",
		func(params LookupIssueParams, inv copilot.ToolInvocation) (any, error) {
			// params is automatically unmarshaled from the LLM's arguments
			issue, err := fetchIssue(params.ID)
			if err != nil {
				return nil, err
			}
			return issue.Summary, nil
		})

	session, _ := client.CreateSession(context.Background(), &copilot.CreateSessionOptions{Model: "gpt-5", Tools: copilot.SessionToolOptions{Definitions: []copilot.Tool{lookupIssue}}})
	_ = session
}
```
-->
<!-- /docs-validate: hidden -->

```go
type LookupIssueParams struct {
    ID string `json:"id" jsonschema:"Issue identifier"`
}

lookupIssue := copilot.DefineTool("lookup_issue", "Fetch issue details from our tracker",
    func(params LookupIssueParams, inv copilot.ToolInvocation) (any, error) {
        // params is automatically unmarshaled from the LLM's arguments
        issue, err := fetchIssue(params.ID)
        if err != nil {
            return nil, err
        }
        return issue.Summary, nil
    })

session, _ := client.CreateSession(context.Background(), &copilot.CreateSessionOptions{Model: "gpt-5", Tools: copilot.SessionToolOptions{Definitions: []copilot.Tool{lookupIssue}}})
```

#### Using Tool struct directly

For more control over the JSON schema, use the `Tool` struct directly:

<!-- docs-validate: hidden -->
<!--
```go
package main

import (
	"context"
	"fmt"

	copilot "github.com/microsoft/copilot-sdk/go/v2"
)

type Issue struct {
	ID      string
	Summary string
}

func fetchIssue(id string) (Issue, error) { return Issue{ID: id}, nil }

func main() {
	client := copilot.NewClient(&copilot.ClientOptions{Mode: copilot.ModeCodingAgent})

	lookupIssue := copilot.Tool{
		Name:        "lookup_issue",
		Description: "Fetch issue details from our tracker",
		Parameters: map[string]any{
			"type": "object",
			"properties": map[string]any{
				"id": map[string]any{
					"type":        "string",
					"description": "Issue identifier",
				},
			},
			"required": []string{"id"},
		},
		Handler: func(invocation copilot.ToolInvocation) (copilot.ToolResult, error) {
			args := invocation.Arguments.(map[string]any)
			issue, err := fetchIssue(args["id"].(string))
			if err != nil {
				return copilot.ToolResult{}, err
			}
			return copilot.ToolResult{
				TextResultForLLM: issue.Summary,
				ResultType:       "success",
				SessionLog:       fmt.Sprintf("Fetched issue %s", issue.ID),
			}, nil
		},
	}

	session, _ := client.CreateSession(context.Background(), &copilot.CreateSessionOptions{Model: "gpt-5", Tools: copilot.SessionToolOptions{Definitions: []copilot.Tool{lookupIssue}}})
	_ = session
}
```
-->
<!-- /docs-validate: hidden -->

```go
lookupIssue := copilot.Tool{
	Name:        "lookup_issue",
	Description: "Fetch issue details from our tracker",
	Parameters: map[string]any{
		"type": "object",
		"properties": map[string]any{
			"id": map[string]any{
				"type":        "string",
				"description": "Issue identifier",
			},
		},
		"required": []string{"id"},
	},
	Handler: func(invocation copilot.ToolInvocation) (copilot.ToolResult, error) {
		args := invocation.Arguments.(map[string]any)
		issue, err := fetchIssue(args["id"].(string))
		if err != nil {
			return copilot.ToolResult{}, err
		}
		return copilot.ToolResult{
			TextResultForLLM: issue.Summary,
			ResultType:       "success",
			SessionLog:       fmt.Sprintf("Fetched issue %s", issue.ID),
		}, nil
	},
}

session, _ := client.CreateSession(context.Background(), &copilot.CreateSessionOptions{Model: "gpt-5", Tools: copilot.SessionToolOptions{Definitions: []copilot.Tool{lookupIssue}}})

```

When the model selects a tool, the SDK automatically runs your handler (in parallel with other calls) and responds to the CLI's `tool.call` with the handler's result.

#### Overriding Built-in Tools

If you register a tool with the same name as a built-in CLI tool (e.g. `edit_file`, `read_file`), the SDK will throw an error unless you explicitly opt in by setting `OverridesBuiltInTool = true`. This flag signals that you intend to replace the built-in tool with your custom implementation.

<!-- docs-validate: hidden -->
<!--
```go
package main

import (
	copilot "github.com/microsoft/copilot-sdk/go/v2"
)

type EditFileParams struct {
	Path string `json:"path"`
}

func main() {
	editFile := copilot.DefineTool("edit_file", "Custom file editor with project-specific validation",
		func(params EditFileParams, inv copilot.ToolInvocation) (any, error) {
			// your logic
			return nil, nil
		})
	editFile.OverridesBuiltInTool = true
}
```
-->
<!-- /docs-validate: hidden -->

```go
editFile := copilot.DefineTool("edit_file", "Custom file editor with project-specific validation",
	func(params EditFileParams, inv copilot.ToolInvocation) (any, error) {
		// your logic
		return nil, nil
	})
editFile.OverridesBuiltInTool = true

```

An explicit `apply_patch` override can declare a root string schema by using a
`string` parameter with `DefineTool`. The model sees a required `input` property,
but the runtime restores the scalar patch text before dispatch. Both the typed
parameter and `ToolInvocation.Arguments` receive a string, not an
`{"input": ...}` object. This example returns trimmed patch text; replace the
handler body with your own patch implementation:

```go
import "strings"

applyPatch := copilot.DefineTool("apply_patch", "Apply a patch",
    func(patch string, inv copilot.ToolInvocation) (string, error) {
        return strings.TrimSpace(patch), nil
    })
applyPatch.OverridesBuiltInTool = true
```

String-schema `apply_patch` overrides cannot contain JSON Schema references;
use an object schema if references are needed.

#### Skipping Permission Prompts

Set `SkipPermission = true` on a tool to allow it to execute without triggering a permission prompt:

<!-- docs-validate: hidden -->
<!--
```go
package main

import copilot "github.com/microsoft/copilot-sdk/go/v2"

type LookupParams struct {
	ID string `json:"id" jsonschema:"Issue identifier"`
}

func main() {
	safeLookup := copilot.DefineTool("safe_lookup", "A read-only lookup that needs no confirmation",
		func(params LookupParams, inv copilot.ToolInvocation) (any, error) {
			// your logic
			return nil, nil
		})
	safeLookup.SkipPermission = true
}
```
-->
<!-- /docs-validate: hidden -->

```go
safeLookup := copilot.DefineTool("safe_lookup", "A read-only lookup that needs no confirmation",
	func(params LookupParams, inv copilot.ToolInvocation) (any, error) {
		// your logic
	})
safeLookup.SkipPermission = true

```

#### Deferring Tools

Set `Defer` to control whether a tool may be loaded lazily via tool search rather than always pre-loaded. Use `copilot.ToolDeferAuto` to allow the tool to be deferred and surfaced through tool search, or `copilot.ToolDeferNever` to force it to always be pre-loaded. Defaults to `copilot.ToolDeferAuto`.

<!-- docs-validate: hidden -->
<!--
```go
package main

import copilot "github.com/microsoft/copilot-sdk/go/v2"

type LookupParams struct {
	ID string `json:"id" jsonschema:"Issue identifier"`
}

func main() {
	lookupIssue := copilot.DefineTool("lookup_issue", "Fetch issue details",
		func(params LookupParams, inv copilot.ToolInvocation) (any, error) {
			// your logic
			return nil, nil
		})
	lookupIssue.Defer = copilot.ToolDeferAuto
}
```
-->
<!-- /docs-validate: hidden -->

```go
lookupIssue := copilot.DefineTool("lookup_issue", "Fetch issue details",
	func(params LookupParams, inv copilot.ToolInvocation) (any, error) {
		// your logic
		return nil, nil
	})
lookupIssue.Defer = copilot.ToolDeferAuto

```

## Structured output (experimental)

Use the package-level generic helper (Go does not support generic methods):

<!-- docs-validate: hidden -->
<!--
```go
package main

import (
	"context"

	copilot "github.com/microsoft/copilot-sdk/go/v2"
)

func main() {
	ctx := context.Background()
	var session *copilot.Session

	type Inventory struct {
		Count int    `json:"count"`
		Color string `json:"color"`
	}

	inventory, err := copilot.SendAndWait[Inventory](ctx, session, copilot.MessageOptions{
		Prompt: "Call get_inventory, then report the widget count and color.",
	})
	_, _ = inventory, err
}
```
-->
<!-- /docs-validate: hidden -->

```go
type Inventory struct {
    Count int    `json:"count"`
    Color string `json:"color"`
}

inventory, err := copilot.SendAndWait[Inventory](ctx, session, copilot.MessageOptions{
    Prompt: "Call get_inventory, then report the widget count and color.",
})
```

This derives the schema using the same `jsonschema-go` generator as `DefineTool`
and unmarshals the final JSON into `Inventory`. Unmarshaling is not full JSON
Schema validation. For an explicit schema, set `MessageOptions.ResponseSchema`
on `session.Send` or `session.SendAndWait`; the latter returns the message event.
The generic helper rejects an explicit schema or immediate delivery.

The schema lasts for one run, including tools, steering, and stop-hook corrections.
Independent sends and subagents do not inherit it; streaming stays text.
Structured waits select the last correlated root assistant message without tool
requests at non-autopilot idle or the matching root `session.autopilot_stopped`.
All `SendAndWait` variants accept this authoritative Autopilot terminal without
waiting for or stopping attached shells. Its `RequestID` must match the original
send ID; continuation messages do not change ownership. Missing, unrelated, or
subagent terminals cannot complete the wait. `session.idle` remains whole-session
quiescence; `assistant.idle` and `session.task_complete` alone are not completion.
Concurrent waits retain their own results, though
queued work can delay idle. Aborted runs, session errors after the run starts,
and missing final output fail. Context cancellation stops waiting, not agent work.

Provider schema restrictions apply, and supplied schemas are forwarded unchanged.
Low-level `session.RPC.Send` and `session.RPC.SendMessages` expose the full
`rpc.ResponseFormat` options, including name, description, and strictness.

## Streaming

Enable streaming to receive assistant response chunks as they're generated:

```go
package main

import (
	"context"
	"fmt"
	"log"

	copilot "github.com/microsoft/copilot-sdk/go/v2"
)

func main() {
	client := copilot.NewClient(&copilot.ClientOptions{Mode: copilot.ModeCodingAgent})

	if err := client.Start(context.Background()); err != nil {
		log.Fatal(err)
	}
	defer client.Stop()

	session, err := client.CreateSession(context.Background(), &copilot.CreateSessionOptions{Model: "gpt-5", Events: copilot.SessionEventOptions{Streaming: copilot.Bool(true)}})
	if err != nil {
		log.Fatal(err)
	}
	defer session.Disconnect()

	done := make(chan bool)

	session.On(func(event copilot.SessionEvent) {
		switch d := event.Data.(type) {
		case *copilot.AssistantMessageDeltaData:
			// Streaming message chunk - print incrementally
			fmt.Print(d.DeltaContent)
		case *copilot.AssistantReasoningDeltaData:
			// Streaming reasoning chunk (if model supports reasoning)
			fmt.Print(d.DeltaContent)
		case *copilot.AssistantMessageData:
			// Final message - complete content
			fmt.Println("\n--- Final message ---")
			fmt.Println(d.Content)
		case *copilot.AssistantReasoningData:
			// Final reasoning content (if model supports reasoning)
			fmt.Println("--- Reasoning ---")
			fmt.Println(d.Content)
		case *copilot.SessionIdleData:
			close(done)
		}
	})

	_, err = session.Send(context.Background(), copilot.MessageOptions{
		Prompt: "Tell me a short story",
	})
	if err != nil {
		log.Fatal(err)
	}

	<-done
}
```

When `Events.Streaming` is `copilot.Bool(true)`:

- `assistant.message_delta` events are sent with `DeltaContent` containing incremental text
- `assistant.reasoning_delta` events are sent with `DeltaContent` for reasoning/chain-of-thought (model-dependent)
- Accumulate `DeltaContent` values to build the full response progressively
- The final `assistant.message` and `assistant.reasoning` events contain the complete content

Note: `assistant.message` and `assistant.reasoning` (final events) are always sent regardless of streaming setting.

## Infinite Sessions

By default, sessions use **infinite sessions** which automatically manage context window limits through background compaction and persist state to a workspace directory.

<!-- docs-validate: hidden -->
<!--
```go
package main

import (
	"context"
	"fmt"

	copilot "github.com/microsoft/copilot-sdk/go/v2"
)

func main() {
	client := copilot.NewClient(&copilot.ClientOptions{Mode: copilot.ModeCodingAgent})

	session, _ := client.CreateSession(context.Background(), &copilot.CreateSessionOptions{Model: "gpt-5"})

	fmt.Println(session.WorkspacePath())

	customSession, _ := client.CreateSession(context.Background(), &copilot.CreateSessionOptions{Model: "gpt-5", State: copilot.SessionStateOptions{InfiniteSessions: &copilot.InfiniteSessionConfig{
		Enabled:                       copilot.Bool(true),
		BackgroundCompactionThreshold: copilot.Float64(0.80),
		BufferExhaustionThreshold:     copilot.Float64(0.95),
	}},
	})

	disabledSession, _ := client.CreateSession(context.Background(), &copilot.CreateSessionOptions{Model: "gpt-5", State: copilot.SessionStateOptions{InfiniteSessions: &copilot.InfiniteSessionConfig{
		Enabled: copilot.Bool(false),
	}},
	})
	_, _ = customSession, disabledSession
}
```
-->
<!-- /docs-validate: hidden -->

```go
// Default: infinite sessions enabled with default thresholds
session, _ := client.CreateSession(context.Background(), &copilot.CreateSessionOptions{Model: "gpt-5"})

// Access the workspace path for checkpoints and files
fmt.Println(session.WorkspacePath())
// => ~/.copilot/session-state/{sessionId}/

// Custom thresholds
customSession, _ := client.CreateSession(context.Background(), &copilot.CreateSessionOptions{Model: "gpt-5", State: copilot.SessionStateOptions{InfiniteSessions: &copilot.InfiniteSessionConfig{
	Enabled:                       copilot.Bool(true),
	BackgroundCompactionThreshold: copilot.Float64(0.80), // Start compacting at 80% context usage
	BufferExhaustionThreshold:     copilot.Float64(0.95), // Block at 95% until compaction completes
}},
})

// Disable infinite sessions
disabledSession, _ := client.CreateSession(context.Background(), &copilot.CreateSessionOptions{Model: "gpt-5", State: copilot.SessionStateOptions{InfiniteSessions: &copilot.InfiniteSessionConfig{
	Enabled: copilot.Bool(false),
}},
})

```

When enabled, sessions emit compaction events:

- `session.compaction_start` - Background compaction started
- `session.compaction_complete` - Compaction finished (includes token counts)

## Memory

Sessions can opt in to the memory feature, which lets the agent persist and recall
information across turns. Provide a `MemoryConfiguration` on session create or resume;
when omitted, the runtime default applies. In `ModeCodingAgent` client mode the
SDK leaves `State.Memory` unset so the runtime applies its own default, while `ModeEmpty`
defaults `State.Memory` to disabled unless you set it explicitly.
For more background, see [About GitHub Copilot Memory](https://docs.github.com/en/copilot/concepts/agents/copilot-memory).

<!-- docs-validate: hidden -->
<!--
```go
package main

import (
	"context"

	copilot "github.com/microsoft/copilot-sdk/go/v2"
)

func main() {
	client := copilot.NewClient(&copilot.ClientOptions{Mode: copilot.ModeCodingAgent})

	session, _ := client.CreateSession(context.Background(), &copilot.CreateSessionOptions{Model: "gpt-5", State: copilot.SessionStateOptions{Memory: &copilot.MemoryConfiguration{
		Enabled: true,
	}},
	})

	memoryOffSession, _ := client.CreateSession(context.Background(), &copilot.CreateSessionOptions{Model: "gpt-5", State: copilot.SessionStateOptions{Memory: &copilot.MemoryConfiguration{
		Enabled: false,
	}},
	})
	_, _ = session, memoryOffSession
}
```
-->
<!-- /docs-validate: hidden -->

```go
// Enable memory for a session
session, _ := client.CreateSession(context.Background(), &copilot.CreateSessionOptions{Model: "gpt-5", State: copilot.SessionStateOptions{Memory: &copilot.MemoryConfiguration{
	Enabled: true,
}},
})

// Disable memory for a session
memoryOffSession, _ := client.CreateSession(context.Background(), &copilot.CreateSessionOptions{Model: "gpt-5", State: copilot.SessionStateOptions{Memory: &copilot.MemoryConfiguration{
	Enabled: false,
}},
})

```

## Custom Providers

The SDK supports custom OpenAI-compatible API providers (BYOK - Bring Your Own Key), including local providers like Ollama. When using a custom provider, you must specify the `Model` explicitly.

**NamedProviderConfig:**

- `Type` (string): Provider type - "openai", "azure", "anthropic", or "google" (default: "openai"). "google" (experimental) uses Google's native Gemini Interactions API.
- `BaseURL` (string): API endpoint URL (required)
- `APIKey` (string): API key (optional for local providers like Ollama)
- `BearerToken` (string): Bearer token for authentication (takes precedence over APIKey)
- `WireAPI` (string): API format for OpenAI/Azure - "completions" or "responses" (default: "completions")
- `Azure.APIVersion` (string): Azure API version; when empty, the runtime uses the GA versionless `v1` route

**Example with Ollama:**

```go
defaultProvider := copilot.String("byok")
session, err := client.CreateSession(context.Background(), &copilot.CreateSessionOptions{GitHub: copilot.SessionGitHubOptions{Capi: &copilot.CapiSessionOptions{Enabled: copilot.Bool(false)}}, Model: "deepseek-coder-v2:16b", Inference: // Required when using custom provider
copilot.SessionInferenceOptions{DefaultProvider: &defaultProvider, Providers: []copilot.NamedProviderConfig{{Name: "byok",
	Type:    "openai",
	BaseURL: "http://localhost:11434/v1", // Ollama endpoint
	// APIKey not required for Ollama
}}},
})
```

**Example with custom OpenAI-compatible API:**

```go
defaultProvider := copilot.String("byok")
session, err := client.CreateSession(context.Background(), &copilot.CreateSessionOptions{GitHub: copilot.SessionGitHubOptions{Capi: &copilot.CapiSessionOptions{Enabled: copilot.Bool(false)}}, Model: "gpt-4", Inference: copilot.SessionInferenceOptions{DefaultProvider: &defaultProvider, Providers: []copilot.NamedProviderConfig{{Name: "byok",
	Type:    "openai",
	BaseURL: "https://my-api.example.com/v1",
	APIKey:  os.Getenv("MY_API_KEY"),
}}},
})
```

**Example with Azure OpenAI:**

```go
defaultProvider := copilot.String("byok")
session, err := client.CreateSession(context.Background(), &copilot.CreateSessionOptions{GitHub: copilot.SessionGitHubOptions{Capi: &copilot.CapiSessionOptions{Enabled: copilot.Bool(false)}}, Model: "gpt-4", Inference: copilot.SessionInferenceOptions{DefaultProvider: &defaultProvider, Providers: []copilot.NamedProviderConfig{{Name: "byok",
	Type:    "azure",                                // Must be "azure" for Azure endpoints, NOT "openai"
	BaseURL: "https://my-resource.openai.azure.com", // Just the host, no path
	APIKey:  os.Getenv("AZURE_OPENAI_KEY"),
	Azure: &copilot.AzureProviderOptions{
		APIVersion: "2024-10-21",
	},
}}},
})
```

> **Important notes:**
>
> - When using a custom provider, the `Model` parameter is **required**. The SDK will return an error if no model is specified.
> - For Azure OpenAI endpoints (`*.openai.azure.com`), you **must** use `Type: "azure"`, not `Type: "openai"`.
> - The `BaseURL` should be just the host (e.g., `https://my-resource.openai.azure.com`). Do **not** include `/openai/v1` in the URL - the SDK handles path construction automatically.

## What's New in v3.0.0

v3.0.0 is a major release. The core SDK now tracks Microsoft Copilot SDK 2.0, which negotiates **SDK protocol 4** and requires **Copilot CLI runtime 1.0.113 or newer** (v2.5.3 used protocol 3). Upgrade the SDK and the runtime together: an older runtime fails connection negotiation.

### Breaking changes

Code written for v2.5.x needs a migration pass. The [v2 breaking changes guide](../docs/v2-breaking-changes.md) lists every rename; these are the main ones:

- **Explicit client mode:** `ClientOptions.Mode` is required, and `NewClient` panics on nil options or an unknown mode. Use `copilot.ModeCodingAgent` (formerly `ModeCopilotCli`) for CLI-like tools and defaults, or `copilot.ModeEmpty` for multi-user services that enable each capability explicitly.
- **Runtime connections, in-process by default:** `ClientOptions.Connection` is now `Runtime`. Use `copilot.SpawnedStdioConnection{}`, `copilot.SpawnedTCPConnection{}`, `copilot.TCPConnection{Host: ..., Port: ...}`, `copilot.InProcessConnection{}`, or `copilot.ForDefault(...)`. `StdioConnection` became `SpawnedStdioConnection`, the old spawning `TCPConnection` became `SpawnedTCPConnection`, and `URIConnection` became the attached `TCPConnection`. With `Runtime` nil, the SDK hosts the runtime in your process; use `SpawnedStdioConnection{}` or `COPILOT_SDK_DEFAULT_CONNECTION=stdio` to keep a child process, and build with `-tags copilot_no_inprocess` for native-free binaries (see [In-process transport](#in-process-transport)). The client-level `Env` and `WorkingDirectory` move onto spawned connections, next to `Path` and `Args`.
- **Grouped client options:** `LogLevel` and `Telemetry` move into `Observability`; `GitHubToken`, `UseLoggedInUser`, and `OnGitHubTelemetry` become `GitHub.Token`, `GitHub.UseLoggedInUser`, and `GitHub.OnTelemetry`; `OnListModels` and `RequestHandler` move into `Models`; `BuiltinPluginDirectories` becomes `Plugins.BuiltinDirectories`; `BaseDirectory` and `SessionIdleTimeoutSeconds` move onto the owned connection structs; `EnableRemoteSessions` is removed. New `Extensions` and `Installations` groups hold the extension launch provider and the installation confirmation handler.
- **Grouped session options:** `SessionConfig` and `ResumeSessionConfig` become `CreateSessionOptions` and `ResumeSessionOptions`, with nested `Inference`, `Tools`, `Permissions`, `Interaction`, `Events`, `Agents`, `Skills`, `MCP`, `GitHub`, `Filesystem`, `Execution`, `Instructions`, `Hooks`, `Git`, `State`, `Plugins`, `Canvases`, `Extensions`, `Experiments`, and `Policy` structs. `Model`, `WorkingDirectory`, `SystemMessage`, `ConfigDirectory`, and `EnableConfigDiscovery` stay at the top level. `ResumeSessionWithOptions` and the other method variants are removed: use one `CreateSession(ctx, options)` and one `ResumeSession(ctx, sessionID, options)`.
- **Named BYOK providers:** `Provider` is removed. Declare connections in `Inference.Providers`, optional model definitions in `Inference.Models` (selected as `provider/id`), and an optional pass-through connection in `Inference.DefaultProvider`. Set `GitHub.Capi.Enabled` to `copilot.Bool(false)` for a BYOK-only catalog; adding a provider no longer turns off Copilot API models.
- **Go-specific:** generated RPC methods that take request parameters accept one explicit argument (pass `nil` for an all-optional request), generated types need keyed struct literals, and `Models.OnListModels` returns `[]copilot.Model` instead of `[]ModelInfo`.

A v3.0.0 client and session with the restructured options:

```go
ctx := context.Background()
client := copilot.NewClient(&copilot.ClientOptions{
	Mode:          copilot.ModeCodingAgent,
	Runtime:       copilot.SpawnedStdioConnection{}, // omit to host the runtime in-process
	Observability: copilot.ClientObservabilityOptions{LogLevel: "debug"},
	GitHub:        copilot.ClientGitHubOptions{Token: os.Getenv("COPILOT_GITHUB_TOKEN")},
})
defer client.Stop()

session, err := client.CreateSession(ctx, &copilot.CreateSessionOptions{
	Model:       "gateway/chat",
	Permissions: copilot.SessionPermissionOptions{OnRequest: copilot.PermissionHandler.ApproveAll},
	Inference: copilot.SessionInferenceOptions{
		ReasoningEffort: "medium",
		Providers: []copilot.NamedProviderConfig{{
			Name:    "gateway",
			Type:    "openai",
			BaseURL: "https://models.example.com/v1",
			APIKey:  os.Getenv("MODEL_API_KEY"),
		}},
		Models: []copilot.ProviderModelConfig{{Provider: "gateway", ID: "chat", WireModel: "my-deployment"}},
	},
	GitHub: copilot.SessionGitHubOptions{Capi: &copilot.CapiSessionOptions{Enabled: copilot.Bool(false)}},
	Events: copilot.SessionEventOptions{Streaming: copilot.Bool(true)},
})
if err != nil {
	log.Fatal(err)
}
defer session.Disconnect()
```

### Module identity

- The Go module path changes from `github.com/github/copilot-sdk/go` to `github.com/microsoft/copilot-sdk/go/v2`, adopted from upstream. Update imports to `copilot "github.com/microsoft/copilot-sdk/go/v2"` (and `github.com/microsoft/copilot-sdk/go/v2/rpc`), then run `go get github.com/microsoft/copilot-sdk/go/v2`.
- Re-register the bundler tool under the new path with `go get -tool github.com/microsoft/copilot-sdk/go/v2/cmd/bundler`. `embeddedcli.Config.Dir` is now `embeddedcli.Config.Directory`.

### New Microsoft Copilot SDK 2.0 features

**Idempotent tool definitions:** declare that repeating a call with the same arguments has no further effect, so the runtime can safely repeat a call whose outcome was lost. Permission checks are unchanged.

```go
type LookupIssueParams struct {
	ID string `json:"id" jsonschema:"Issue identifier"`
}

lookupIssue := copilot.DefineTool("lookup_issue", "Fetch issue details",
	func(params LookupIssueParams, inv copilot.ToolInvocation) (string, error) {
		return fetchIssue(params.ID)
	})
lookupIssue.Idempotent = true
```

**Client turn IDs:** `MessageOptions.ClientTurnID` labels the turn. The runtime copies it into `_meta["com.github.copilot/turnId"]` on every MCP `tools/call` made for that turn (including sub-agents) and echoes it on the turn's `user.message` event.

```go
_, err := session.Send(ctx, copilot.MessageOptions{
	Prompt:       "Triage the new issues",
	ClientTurnID: copilot.String("turn-42"),
})
```

**Shell authentication handler:** `Interaction.OnShellAuthenticationRequest` answers `sudo -A`, `ssh`, and `git` prompts from commands the agent runs. The answer goes only to the program that asked; the model never sees it. See [Shell password prompts](../docs/features/shell-password-prompts.md).

```go
session, err := client.CreateSession(ctx, &copilot.CreateSessionOptions{
	Interaction: copilot.SessionInteractionOptions{
		OnShellAuthenticationRequest: func(request copilot.ShellAuthenticationRequest, invocation copilot.ShellAuthenticationInvocation) (copilot.ShellAuthenticationResponse, error) {
			masked := request.InputKind == copilot.ShellAuthenticationInputKindSecret
			value, ok := promptUser(invocation.Context, request.Program+" asks: "+request.Prompt, masked)
			if !ok {
				return copilot.ShellAuthenticationResponse{Action: copilot.ShellAuthenticationActionCancel}, nil
			}
			return copilot.ShellAuthenticationResponse{Action: copilot.ShellAuthenticationActionAccept, Value: value}, nil
		},
	},
})
```

**Memory store callback (experimental):** `State.StoreMemory` keeps the memories the agent saves in your own storage instead of the built-in backends. It requires `State.Memory.Enabled`. While it is set, the runtime retrieves no memories, so supply recall yourself (for example through `SystemMessage`) and set the callback again on every resume.

```go
session, err := client.CreateSession(ctx, &copilot.CreateSessionOptions{
	State: copilot.SessionStateOptions{
		Memory: &copilot.MemoryConfiguration{Enabled: true},
		StoreMemory: func(ctx context.Context, memory copilot.StoredMemory) error {
			return memories.Insert(ctx, memory.Subject, memory.Fact, memory.Citations)
		},
	},
})
```

**Network callbacks (experimental):** `ClientOptions.Network` lets your app choose the runtime's proxies (`ResolveProxy`) and answer proxy Negotiate (`AuthenticateNegotiate`) and Basic (`AuthenticateBasic`) challenges. See [Network callbacks](#network-callbacks-experimental) for the full contract.

```go
client := copilot.NewClient(&copilot.ClientOptions{
	Mode: copilot.ModeCodingAgent,
	Network: &copilot.NetworkConfig{
		ResolveProxy: func(ctx context.Context, request copilot.NetworkResolveProxyRequest) (string, error) {
			return lookupProxy(ctx, request.URL) // "" lets the runtime decide
		},
		AuthenticateBasic: func(ctx context.Context, request copilot.NetworkAuthenticateBasicRequest) (*copilot.NetworkAuthenticateBasicResult, error) {
			return lookupProxyCredentials(ctx, request.Proxy, request.PreviousRejected) // nil when unavailable
		},
	},
})
```

**Structured Policy Helper failures:** managed-settings snapshots carry `PolicyHelperFailure` (with `Category`, `Severity`, `Message`, and optional `Remediation` and `HelpLink`) plus `PolicyHelperCapabilities`. When `Recheck` is supported, `session.RPC.ManagedSettings.RecheckPolicyHelper(ctx)` runs a fresh helper evaluation. Applicable `CreateSession` and `ResumeSession` failures include the same object as `policyHelperFailure` in the `*copilot.RPCError` data (see [JSON-RPC errors](#json-rpc-errors)).

```go
snapshot, err := session.RPC.ManagedSettings.Get(ctx)
if err == nil && snapshot.PolicyHelperFailure != nil &&
	snapshot.PolicyHelperCapabilities != nil && snapshot.PolicyHelperCapabilities.Recheck {
	refreshed, err := session.RPC.ManagedSettings.RecheckPolicyHelper(ctx)
	if err == nil && refreshed.PolicyHelperFailure == nil {
		log.Println("Policy Helper recovered")
	}
}
```

**Permission-mode refusal reason:** when managed policy refuses a permission mode, the result's `Reason` is set to `"managed_policy"` and `Mode` reports the authoritative mode. The same result is available from `session.PermissionModeResult()` for a `Permissions.Mode` applied at create or resume.

```go
result, err := session.RPC.Permissions.SetMode(ctx, &rpc.PermissionsSetModeRequest{Mode: rpc.PermissionModeAllowAll})
if err == nil && !result.Success && result.Reason != nil && *result.Reason == "managed_policy" {
	log.Printf("managed policy kept the session in %q mode", result.Mode)
}
```

## Recent Features (v2.4–v2.5)

The recent CLI syncs added a wave of session controls. A few already have their own sections above ([reasoning effort](#session), [in-process transport](#in-process-transport), [memory](#memory), [session hooks](#session-hooks), and [OTLP protocol](#telemetry)), so this section is a compact roundup of the rest, written with the v3.0.0 grouped option names. Fields are set on `copilot.CreateSessionOptions` (and `copilot.ResumeSessionOptions`) unless noted. Optional scalars use the `copilot.Bool`/`copilot.String`/`copilot.Int` helpers.

**v2.5**

- **Tool search:** `Tools.Search *copilot.ToolSearchConfig` (`Enabled`, `DeferThreshold`). Let the model discover tools on demand via the built-in tool-search tool instead of preloading every definition.
- **Session rewind:** `session.RPC.History.ListRewindPoints(ctx)`, `PreviewRewind(...)`, and `Rewind(...)`. Opt in to file capture with `Filesystem.TrackFileChanges: copilot.Bool(true)`.
- **Content exclusion:** `session.RPC.ContentExclusion.CheckPaths(ctx, ...)`. Check absolute paths against the session's content-exclusion policy; fail closed when evaluation is unavailable.
- **Additional directories:** `Filesystem.AdditionalDirectories []string`. Extra workspace roots the agent may access beyond `WorkingDirectory`.
- **Disabled MCP servers:** `MCP.DisabledServers []string`.
- **GitHub MCP tool config:** `GitHub.MCP *copilot.GitHubMCPToolConfig`.
- **Canvas provider:** `Canvases.Provider *copilot.CanvasProviderIdentity`.
- **Custom agents local-only:** `Agents.LocalDiscoveryOnly *bool`.
- **User-prompt-transformed hook:** `OnUserPromptTransformed` in `copilot.SessionHooks` (set through `Hooks.Handlers`).
- **Permission decision context:** `DecisionContext` via `copilot.NewAttributedPermissionResult(...)`.
- **Built-in plugin directories:** `Plugins.BuiltinDirectories` (client option) and `Plugins.Directories` (session option).
- **Experimental mode:** `Experiments.EnableExperimentalMode *bool`.

**v2.4**

- **BYOK bearer-token provider:** `BearerTokenProvider` (`func(copilot.ProviderTokenArgs) (string, error)`) on an `Inference.Providers` entry (`copilot.NamedProviderConfig`); see [Custom Providers](#custom-providers).
- **MCP OAuth handler:** `MCP.OnAuthRequest copilot.MCPAuthHandler`.
- **Session citations:** `Inference.EnableCitations *bool`.
- **Excluded built-in agents:** `Agents.ExcludedBuiltinAgents []string`.
- **Session spending limits:** `Execution.Limits *rpc.SessionLimitsConfig` (caps such as `MaxAiCredits`).
- **Pre-MCP-tool-call hook:** `OnPreMCPToolCall` in `copilot.SessionHooks` (set through `Hooks.Handlers`).
- **HTTP request handler:** `Models.RequestHandler *copilot.CopilotRequestHandler` (client option).
- **GitHub attachments:** `copilot.AttachmentGitHubCommit`, `copilot.AttachmentGitHubRepository`.

**Reasoning effort and tool search:**

```go
session, err := client.CreateSession(context.Background(), &copilot.CreateSessionOptions{
	Model:      "claude-sonnet-4.6",
	Inference:  copilot.SessionInferenceOptions{ReasoningEffort: "high"},
	Tools:      copilot.SessionToolOptions{Search: &copilot.ToolSearchConfig{Enabled: copilot.Bool(true), DeferThreshold: copilot.Int(30)}},
	Filesystem: copilot.CreateSessionFilesystemOptions{AdditionalDirectories: []string{"/repo/shared", "/repo/docs"}},
})
```

**Session rewind:** roll a session back to an earlier user turn, optionally restoring files:

```go
session, err := client.CreateSession(context.Background(), &copilot.CreateSessionOptions{
	Filesystem: copilot.CreateSessionFilesystemOptions{TrackFileChanges: copilot.Bool(true)},
})
// ... send a turn, then rewind it ...

points, err := session.RPC.History.ListRewindPoints(context.Background())
if err == nil && len(points.Points) > 0 {
	last := points.Points[len(points.Points)-1]
	_, err = session.RPC.History.Rewind(context.Background(), &rpc.HistoryRewindRequest{
		EventID: last.EventID,
		Mode:    rpc.HistoryRewindModeConversationAndFiles, // or rpc.HistoryRewindModeConversation
	})
}
```

**Content exclusion:** check paths against the session's policy:

```go
result, err := session.RPC.ContentExclusion.CheckPaths(context.Background(), &rpc.ContentExclusionCheckPathsRequest{
	Paths: []string{"/repo/src/secret.go", "/repo/README.md"},
})
```

**BYOK bearer-token provider:** supply tokens dynamically (never serialized; the runtime calls back before each request):

```go
defaultProvider := copilot.String("byok")
session, err := client.CreateSession(context.Background(), &copilot.CreateSessionOptions{
	Model:  "gpt-4",
	GitHub: copilot.SessionGitHubOptions{Capi: &copilot.CapiSessionOptions{Enabled: copilot.Bool(false)}},
	Inference: copilot.SessionInferenceOptions{
		DefaultProvider: &defaultProvider,
		Providers: []copilot.NamedProviderConfig{{
			Name:    "byok",
			Type:    "openai",
			BaseURL: "https://my-api.example.com/v1",
			BearerTokenProvider: func(args copilot.ProviderTokenArgs) (string, error) {
				return acquireAccessToken()
			},
		}},
	},
})
```

## Telemetry

The SDK supports OpenTelemetry for distributed tracing. Provide a `Observability.Telemetry` config to enable trace export and W3C Trace Context propagation.

```go
client := copilot.NewClient(&copilot.ClientOptions{Mode: copilot.ModeCodingAgent, Observability: copilot.ClientObservabilityOptions{Telemetry: &copilot.TelemetryConfig{
	OTLPEndpoint: "http://localhost:4318",
}},
})

```

**TelemetryConfig fields:**

- `OTLPEndpoint` (string): OTLP HTTP endpoint URL
- `OTLPProtocol` (string): OTLP HTTP protocol for all signals (`"http/json"` or `"http/protobuf"`)
- `FilePath` (string): File path for JSON-lines trace output
- `ExporterType` (string): `"otlp-http"` or `"file"`
- `SourceName` (string): Instrumentation scope name
- `CaptureContent` (bool): Whether to capture message content

Trace context (`traceparent`/`tracestate`) is propagated between the SDK and CLI on `CreateSession`, `ResumeSession`, and `Send` calls, and inbound when the CLI invokes tool handlers. The SDK injects and extracts it with the global OpenTelemetry propagator, which drops trace context until your application installs one, so set a W3C Trace Context propagator at startup:

```go
import (
    "go.opentelemetry.io/otel"
    "go.opentelemetry.io/otel/propagation"
)

otel.SetTextMapPropagator(propagation.TraceContext{})
```

In a tool handler, `ToolInvocation.TraceContext` is a `context.Context` with the CLI's `execute_tool` span restored. Start your spans from it, for example with `otel.Tracer("my-app").Start(inv.TraceContext, "my-tool")`, so they are parented to that span.

Dependency: `go.opentelemetry.io/otel`

## Permission Handling

Permission handlers are optional when you create or resume a session. The selected handler returns a decision before each tool executes. With no handler, permission requests remain pending as events for manual resolution.

Use `Permissions.OnRequestWithPrompt` when the callback needs optional derived prompt context as `invocation.PromptRequest`, matching `PermissionRequestedData.PromptRequest`. Both callbacks expose `ProgramToolCallID` (nil for ordinary requests); positional `PermissionInvocation` literals need updating. The raw request's managed-approval marker remains managed-policy provenance and enforces one-shot restrictions. Only derived `commands`, `read`, `write`, `url`, and `workflow` prompts can clear the human requirement after Assisted approval; for missing or other prompt kinds, keep the raw marker authoritative.

Set `config.Permissions.OnRequestWithEnvelope` before `CreateSession` or `ResumeSession` for lossless forwarding.
The handler receives a `*copilot.PermissionRequestEnvelope` and `PermissionHandlerInvocation`; `envelope.Request` retains the concrete typed variant.
It overrides the config's permission handlers; a nil handler retains their existing behavior without changing the config.

Set `config.MCP.OnAuthRuntimeRefresh` alongside the permission handler to compose both callbacks.
Enable `config.Interaction.AutoModeRecovery` with `config.Interaction.OnAutoModeSwitchRequest` for recovery-aware decisions.
Each nil handler retains the corresponding config callbacks without changing the config.

Pass the envelope itself as `rpc.SessionPermissionsManagedReviewRequiredRequest.Request`, not `envelope.Request`.
The envelope owns the original JSON and initial typed state, so it remains usable after the callback returns.

Typed edits preserve untouched unknown fields, nulls, and numeric precision in objects and same-length arrays (by index).
Nil optional fields are removed; resized arrays and scalars replace originals.
Call `envelope.Replace(request)` to replace the entire payload and discard original unknown fields.

Legacy callbacks and plain typed values keep their original field layout and encoding; they do not retain unknown JSON.

### Approve All (simplest)

Use the built-in `PermissionHandler.ApproveAll` helper when managed settings are disabled:

```go
session, err := client.CreateSession(context.Background(), &copilot.CreateSessionOptions{Model: "gpt-5", Permissions: copilot.SessionPermissionOptions{OnRequest: copilot.PermissionHandler.ApproveAll},
})

```

When `GitHub.FetchManagedSettings` is true for the session, `ApproveAll` returns an error. Use a custom handler for managed sessions; request-level `RequiresManagedApproval()` remains available for human-facing confirmation logic.

### Custom Permission Handler

Provide your own `PermissionHandlerWithPromptFunc` to inspect each request and the optional derived prompt. Check the raw managed requirement before any automatic approval, and clear it only from a supported derived prompt:

```go
import (
    "fmt"

    copilot "github.com/microsoft/copilot-sdk/go/v2"
    "github.com/microsoft/copilot-sdk/go/v2/rpc"
)

session, err := client.CreateSession(context.Background(), &copilot.CreateSessionOptions{Model: "gpt-5", Permissions: copilot.SessionPermissionOptions{OnRequestWithPrompt: func(request copilot.PermissionRequest, invocation copilot.PermissionHandlerInvocation) (rpc.PermissionDecision, error) {
	assistedApprovalClearsManagedRequirement := false
	switch prompt := invocation.PromptRequest.(type) {
	case *rpc.PermissionPromptRequestCommands:
		assistedApprovalClearsManagedRequirement = prompt.ManagedApprovalRequired == nil || !*prompt.ManagedApprovalRequired
	case *rpc.PermissionPromptRequestRead:
		assistedApprovalClearsManagedRequirement = prompt.ManagedApprovalRequired == nil || !*prompt.ManagedApprovalRequired
	case *rpc.PermissionPromptRequestWrite:
		assistedApprovalClearsManagedRequirement = prompt.ManagedApprovalRequired == nil || !*prompt.ManagedApprovalRequired
	case *rpc.PermissionPromptRequestURL:
		assistedApprovalClearsManagedRequirement = prompt.ManagedApprovalRequired == nil || !*prompt.ManagedApprovalRequired
	case *rpc.PermissionPromptRequestWorkflow:
		assistedApprovalClearsManagedRequirement = prompt.ManagedApprovalRequired == nil || !*prompt.ManagedApprovalRequired
	}
	if request.RequiresManagedApproval() && !assistedApprovalClearsManagedRequirement {
		return &rpc.PermissionDecisionNoResult{}, nil
	}

	// Type-switch on the discriminated PermissionRequest variants to
	// access per-kind fields:
	if shell, ok := request.(*copilot.PermissionRequestShell); ok {
		feedback := fmt.Sprintf("Refusing shell: %s", shell.FullCommandText)
		return &rpc.PermissionDecisionReject{Feedback: &feedback}, nil
	}
	return &rpc.PermissionDecisionApproveOnce{}, nil
}},
})
```

### Permission Decisions

The handler returns an `rpc.PermissionDecision` — a sealed interface implemented by every decision variant:

| Variant                                     | Meaning                                                                 |
| ------------------------------------------- | ----------------------------------------------------------------------- |
| `&rpc.PermissionDecisionApproveOnce{}`      | Allow this single request                                               |
| `&rpc.PermissionDecisionReject{...}`        | Deny the request (set `Feedback` to forward a message to the LLM)       |
| `&rpc.PermissionDecisionUserNotAvailable{}` | Deny because no user is available to confirm                            |
| `&rpc.PermissionDecisionNoResult{}`         | Decline to respond, allowing another connected client to answer instead |

Richer decisions (`PermissionDecisionApproveForSession`, `PermissionDecisionApproveForLocation`, `PermissionDecisionApprovePermanently`) carry per-kind approval payloads — instantiate the variant struct directly.

### Resuming Sessions

You may pass either config permission handler when resuming a session:

```go
session, err := client.ResumeSession(context.Background(), sessionID, &copilot.ResumeSessionOptions{Permissions: copilot.SessionPermissionOptions{OnRequest: copilot.PermissionHandler.ApproveAll},
})

```

`AllowTranscriptRecovery` controls transcript repair on resume. A nil value omits
the wire field and uses the runtime default (true) in all modes.
Set `copilot.Bool(false)` to reject recovery.
`session.TranscriptRecovery()` returns repair details or nil. The report's
`InvalidLineNumbers` includes any discarded torn-tail lines. On rejection,
use `errors.As(err, &rpcErr)` with `var rpcErr *copilot.RPCError` to inspect
`rpcErr.Code` and `rpcErr.Data` (`invalidLineNumbers`, `sessionStartMoved`);
the original error message remains available.
Disabling recovery still permits adding a missing newline after an intact final
record; it rejects torn tails.

### Per-Tool Skip Permission

To let a specific custom tool bypass the permission prompt entirely, set `SkipPermission = true` on the tool. See [Skipping Permission Prompts](#skipping-permission-prompts) under Tools.

## Tool Progress, MCP Tool Deferral, and Extension Sources

Long-running tools can report progress, MCP servers can stay out of tool-search deferral, and hosts can choose where a session discovers extensions. Older runtimes reject the new RPCs in this section as unknown methods and may ignore the new session options. Snippets assume `ctx` and a started `client` are in scope; the event snippet uses an existing `session`.

### Tool Progress (experimental)

A tool handler can report progress for the running call with `inv.ReportProgress(ctx, message)`. The runtime emits a `tool.execution_progress` session event with the call's `ToolCallID` and the message verbatim. Reporting is best-effort: the method returns nothing, a delivery failure never fails the tool call, and calls after the handler returns do nothing. `inv.TraceContext` is canceled when the tool request completes or the session disconnects, which suits progress calls. Hosts that resolve declaration-only tools themselves can call `session.RPC.Tools.ReportProgress(ctx, &rpc.ToolsReportProgressRequest{RequestID: requestID, Message: message})` with the `RequestID` of the `external_tool.requested` event.

```go
type BuildParams struct {
	Target string `json:"target" jsonschema:"Build target"`
}

buildProject := copilot.DefineTool("build_project", "Build the project and report each stage",
	func(params BuildParams, inv copilot.ToolInvocation) (string, error) {
		inv.ReportProgress(inv.TraceContext, "Restoring packages for "+params.Target)
		if err := restorePackages(inv.TraceContext, params.Target); err != nil {
			return "", err
		}
		inv.ReportProgress(inv.TraceContext, "Compiling")
		return compileTarget(inv.TraceContext, params.Target)
	})

tools := copilot.SessionToolOptions{Definitions: []copilot.Tool{buildProject}}
session, err := client.CreateSession(ctx, &copilot.CreateSessionOptions{Model: "gpt-5", Tools: tools})
if err != nil {
	log.Fatal(err)
}
session.On(func(event copilot.SessionEvent) {
	if progress, ok := event.Data.(*copilot.ToolExecutionProgressData); ok {
		fmt.Printf("[%s] %s\n", progress.ToolCallID, progress.ProgressMessage)
	}
})
```

### MCP Tool Deferral

Set `DeferTools` on `MCPStdioServerConfig` or `MCPHTTPServerConfig`. `copilot.ToolDeferNever` keeps the server's tools in the model's initial tool list even when tool search is enabled; `copilot.ToolDeferAuto` lets the runtime defer them behind tool search. Leave it empty to use the runtime default.

```go
session, err := client.CreateSession(ctx, &copilot.CreateSessionOptions{
	Model: "gpt-5",
	Tools: copilot.SessionToolOptions{Search: &copilot.ToolSearchConfig{Enabled: copilot.Bool(true)}},
	MCP: copilot.SessionMCPOptions{Servers: map[string]copilot.MCPServerConfig{
		"github": copilot.MCPHTTPServerConfig{URL: "https://api.githubcopilot.com/mcp/", DeferTools: copilot.ToolDeferNever},
		"docs":   copilot.MCPStdioServerConfig{Command: "node", Args: []string{"docs-server.js"}, DeferTools: copilot.ToolDeferAuto},
	}},
})
if err != nil {
	log.Fatal(err)
}
defer session.Disconnect()
```

### Extension Sources and Paths

`CreateSessionOptions` and `ResumeSessionOptions` have `ExtensionSources` and `ExtensionPaths`. Neither enables extensions or grants trust, so keep your existing extension enablement. Both require a supporting runtime: pin one before relying on an exclusion.

```go
sources := &copilot.ExtensionSources{Plugins: copilot.Bool(false)}
paths := []string{"./extensions/audit/extension.mjs"}
createOptions := &copilot.CreateSessionOptions{Model: "gpt-5", ExtensionSources: sources, ExtensionPaths: paths}
session, err := client.CreateSession(ctx, createOptions)
if err != nil {
	log.Fatal(err)
}
// Re-supply both options on resume.
resumeOptions := &copilot.ResumeSessionOptions{ExtensionSources: sources, ExtensionPaths: paths}
if _, err := client.ResumeSession(ctx, session.SessionID, resumeOptions); err != nil {
	log.Fatal(err)
}
```

- `copilot.ExtensionSources` (an alias of the experimental `rpc.ExtensionSources`) has optional `User`, `Project`, and `Plugins` `*bool` fields. `false` excludes a source: `Plugins: copilot.Bool(false)` excludes plugin extension processes without disabling independently eligible plugin servers, hooks, skills, agents, or instructions. A nil pointer or an empty struct preserves the existing source behavior. A warm resume cannot change source overrides (omitting them counts as a change); on a cold resume, omission restores the defaults.
- `ExtensionPaths` lists standalone `extension.mjs`, `extension.cjs`, or `extension.js` modules supplied and trusted by the host. Relative entries resolve against the session working directory. A nil slice is omitted from the request and an empty non-nil slice is sent as `[]`; on resume, both remove the previous explicit entries.

### Command Catalog and Context Board Prompt (experimental)

These server-scoped RPCs need no session. `Commands.ListWithOptions` returns the runtime's built-in slash commands, and `IncludeUnavailable` adds the commands that need session state, authentication, or a synced session, with their argument grammar. `ContextBoard.GetConsolidationPrompt` returns the runtime-owned instructions for an agent that consolidates a session context board, so hosts don't copy runtime instructions.

```go
catalog, err := client.RPC.Commands.ListWithOptions(ctx, &rpc.RuntimeCommandCatalogRequest{IncludeUnavailable: copilot.Bool(true)})
if err != nil {
	log.Fatal(err)
}
for _, command := range catalog.Commands {
	fmt.Printf("/%s [%s] %s\n", command.Name, command.Kind, command.Description)
}

// Give this prompt to the consolidation agent your host launches.
board, err := client.RPC.ContextBoard.GetConsolidationPrompt(ctx)
if err != nil {
	log.Fatal(err)
}
fmt.Println(board.Prompt)
```

`Commands.List(ctx)` returns the default catalog as a `CommandList`. `ListWithOptions` returns a `CommandListWithMetadata` whose entries have `Name`, `Description`, `Kind` (`rpc.SlashCommandKindBuiltin`, `SlashCommandKindSkill`, or `SlashCommandKindClient`), and `AllowDuringAgentExecution`, plus optional fields such as `Aliases`, `Input`, `DisplayName`, `Source`, `SkillName`, `PluginName`, and `CLIArgsJSON`. `ForgeAgentEnabled` shows Forge chronicle choices and affects metadata only; presentation flags never grant execution permissions.

### Event `OccurredAt`

`SessionEvent.OccurredAt` is a `*time.Time`, nil when the envelope has no `occurredAt`. It appears on copies of events recorded later, such as a sub-agent's event forwarded to its parent: `Timestamp` is when the copy was recorded and `OccurredAt` is when the event happened.

```go
session.On(func(event copilot.SessionEvent) {
	happenedAt := event.Timestamp
	if event.OccurredAt != nil {
		happenedAt = *event.OccurredAt
	}
	fmt.Printf("%s happened at %s\n", event.Type(), happenedAt.Format(time.RFC3339Nano))
})
```

## MCP Secret Store and Plugin Extension Approvals

Hosts that manage MCP credentials or plugin extensions can call these server-scoped RPCs on the client. They are experimental and need Copilot CLI 1.0.116 or newer; older runtimes reject them as unknown methods.

```go
ctx := context.Background()

// Save a legacy MCP configuration credential. UsedKeychain is false when the
// runtime used its file backend instead of the OS keychain. Never log the value.
saved, err := client.RPC.MCP.Secrets().Save(ctx, &rpc.MCPSecretSaveRequest{
	SecretID: "github-mcp-token",
	Value:    os.Getenv("GITHUB_MCP_TOKEN"),
})
if err != nil {
	log.Fatal(err)
}
fmt.Println("Stored in keychain:", saved.UsedKeychain)

// Remove one secret, or every credential indexed for a legacy MCP server.
if _, err := client.RPC.MCP.Secrets().Delete(ctx, &rpc.MCPSecretDeleteRequest{SecretID: "github-mcp-token"}); err != nil {
	log.Fatal(err)
}
if _, err := client.RPC.MCP.Secrets().DeleteServer(ctx, &rpc.MCPSecretDeleteServerRequest{ServerName: "github"}); err != nil {
	log.Fatal(err)
}

// List persisted plugin extension approvals, then revoke one.
listed, err := client.RPC.Permissions.ExtensionApprovals().List(ctx, &rpc.PermissionsExtensionApprovalsListRequest{})
if err != nil {
	log.Fatal(err)
}
for _, approval := range listed.Approvals {
	fmt.Printf("%s/%s: %v\n", approval.PluginName, approval.ExtensionName, approval.Capabilities)
	if approval.ExtensionName == "legacy-extension" {
		result, err := client.RPC.Permissions.ExtensionApprovals().Revoke(ctx, &rpc.PermissionsExtensionApprovalsRevokeRequest{
			ExtensionName:   approval.ExtensionName,
			InstallationKey: approval.InstallationKey,
		})
		if err != nil {
			log.Fatal(err)
		}
		fmt.Println("Revoked:", result.Revoked)
	}
}
```

- `MCPSecretSaveRequest`, `MCPSecretDeleteRequest`, and `MCPSecretDeleteServerRequest` accept an optional `ConfigDir`, the expected `mcp-secrets` directory. Leave it nil to use the runtime configuration root.
- `client.RPC.Permissions.ExtensionApprovals().Grant(ctx, &rpc.PermissionsExtensionApprovalsGrantRequest{SessionID: ..., RequestID: ...})` persists the approval for a live extension permission request before your permission handler answers it normally. The result has `Granted` (false when the request isn't eligible) and `Approval`.
- The list and revoke requests accept an optional `SessionID` to target an attached session's configuration profile instead of the server profile. Each approval has `ExtensionName`, `PluginName`, `Capabilities`, `GrantedAt`, `InstallationKey`, and an optional `InstallationLabel`.

## User Input Requests

Enable the legacy question-and-answer `ask_user` tool by providing an `Interaction.OnUserInputRequest` handler:

```go
session, err := client.CreateSession(context.Background(), &copilot.CreateSessionOptions{Model: "gpt-5", Interaction: copilot.SessionInteractionOptions{OnUserInputRequest: func(request copilot.UserInputRequest, invocation copilot.UserInputInvocation) (copilot.UserInputResponse, error) {
	// request.Question - The question to ask
	// request.Choices - Optional slice of choices for multiple choice
	// request.AllowFreeform - Whether freeform input is allowed (default: true)
	// request.RequestID - Runtime ID of the pending request, for RPC.UI.HandlePendingUserInput (empty on older runtimes)

	fmt.Printf("Agent asks: %s\n", request.Question)
	if len(request.Choices) > 0 {
		fmt.Printf("Choices: %v\n", request.Choices)
	}

	// Return the user's response
	return copilot.UserInputResponse{
		Answer:      "User's answer here",
		WasFreeform: true, // Whether the answer was freeform (not from choices)
	}, nil
}},
})

```

### Image Attachments

When the runtime can accept images in an answer, `request.ImageAttachmentConstraints` is non-nil and carries `AllowedMIMETypes`, `MaxBytesPerImage`, and `MaxCount`. It is nil when images are unsupported, so answer with text only. `UserInputResponse` is text-only: to return images, register `OnAttributedUserInputRequest` and set `AttributedUserInputResponse.Attachments`. For an image-only answer, leave `Answer` empty and set `WasFreeform: true`:

```go
session, err := client.CreateSession(context.Background(), &copilot.CreateSessionOptions{Model: "gpt-5", Interaction: copilot.SessionInteractionOptions{OnAttributedUserInputRequest: func(request copilot.UserInputRequest, invocation copilot.UserInputInvocation) (copilot.AttributedUserInputResponse, error) {
	limits := request.ImageAttachmentConstraints
	png, err := os.ReadFile("screenshot.png")
	if err != nil {
		return copilot.AttributedUserInputResponse{}, err
	}
	if limits == nil || !slices.Contains(limits.AllowedMIMETypes, "image/png") || int64(len(png)) > limits.MaxBytesPerImage {
		return copilot.AttributedUserInputResponse{
			UserInputResponse: copilot.UserInputResponse{Answer: "The screenshot shows the login error.", WasFreeform: true},
		}, nil
	}
	name := "screenshot.png"
	return copilot.AttributedUserInputResponse{
		UserInputResponse: copilot.UserInputResponse{WasFreeform: true},
		Attachments: []rpc.UserInputImageAttachment{{
			Type:        rpc.UserInputImageAttachmentTypeImage,
			Data:        base64.StdEncoding.EncodeToString(png),
			MIMEType:    "image/png",
			DisplayName: &name,
		}},
	}, nil
}},
})
```

Send at most `MaxCount` images, each within `MaxBytesPerImage` decoded bytes. Images need readable, nonzero dimensions, and GIF or WebP images can't exceed 2,000 pixels per side.

### Reporting a person's answers

When a person answers a prompt in your UI, register the attributed handler for that prompt and set `DecisionContext` on its result so Assisted Permissions can treat the answer as the person's own authority. Use `OnAttributedUserInputRequest` (`AttributedUserInputResponse`), `OnAttributedExitPlanModeRequest` (`AttributedExitPlanModeResult`), and `OnAttributedElicitationRequest` (`AttributedElicitationResult`); each result embeds the plain result. For permission handlers, use `copilot.NewAttributedPermissionResult`:

```go
interactive := copilot.PermissionResponseCapabilityInteractive
personAnswered := &copilot.PermissionDecisionContext{
    Source:             copilot.PermissionDecisionSourceHumanResponse,
    ResponseCapability: &interactive,
    Surface:            copilot.PermissionDecisionSurfaceSDK,
    Outcome:            copilot.PermissionDecisionOutcomePromptedUser,
}

session, err := client.CreateSession(context.Background(), &copilot.CreateSessionOptions{
    Model: "gpt-5", Interaction: copilot.SessionInteractionOptions{
    OnAttributedUserInputRequest: func(request copilot.UserInputRequest, invocation copilot.UserInputInvocation) (copilot.AttributedUserInputResponse, error) {
        return copilot.AttributedUserInputResponse{
            UserInputResponse: copilot.UserInputResponse{Answer: "Only src/app.ts", WasFreeform: true},
            DecisionContext:   personAnswered,
        }, nil
    },
    OnAttributedExitPlanModeRequest: func(request copilot.ExitPlanModeRequest, invocation copilot.ExitPlanModeInvocation) (copilot.AttributedExitPlanModeResult, error) {
        return copilot.AttributedExitPlanModeResult{
            ExitPlanModeResult: copilot.ExitPlanModeResult{Approved: true, SelectedAction: "interactive"},
            DecisionContext:    personAnswered,
        }, nil
    },
    OnAttributedElicitationRequest: func(ctx copilot.ElicitationContext) (copilot.AttributedElicitationResult, error) {
        return copilot.AttributedElicitationResult{
            ElicitationResult: copilot.ElicitationResult{Action: copilot.ElicitationActionDecline},
            DecisionContext:   personAnswered,
        }, nil
    },
}})
```

Label a person's declines and dismissals too; the runtime decides which answers carry authority. It accepts the label only from the connection that owns the session, so other connections' answers still settle, without it. Leave automated answers unlabeled: a nil `DecisionContext` sends no label. Each attributed handler enables its prompt just like the plain one. When a config sets both, the attributed handler answers and the plain one is not called.

## Session Hooks

Hook into session lifecycle events by providing handlers in the `Hooks.Handlers` configuration:

```go
session, err := client.CreateSession(context.Background(), &copilot.CreateSessionOptions{Model: "gpt-5", Hooks: copilot.SessionHookOptions{Handlers: &copilot.SessionHooks{
	// Called before each tool execution
	OnPreToolUse: func(input copilot.PreToolUseHookInput, invocation copilot.HookInvocation) (*copilot.PreToolUseHookOutput, error) {
		fmt.Printf("About to run tool: %s\n", input.ToolName)
		// Return permission decision and optionally modify args
		return &copilot.PreToolUseHookOutput{
			PermissionDecision: "allow",        // "allow", "deny", or "ask"
			ModifiedArgs:       input.ToolArgs, // Optionally modify tool arguments
			AdditionalContext:  "Extra context for the model",
		}, nil
	},

	// Called after each tool execution
	OnPostToolUse: func(input copilot.PostToolUseHookInput, invocation copilot.HookInvocation) (*copilot.PostToolUseHookOutput, error) {
		fmt.Printf("Tool %s completed\n", input.ToolName)
		return &copilot.PostToolUseHookOutput{
			AdditionalContext: "Post-execution notes",
		}, nil
	},

	// Called when a tool execution result was a failure. OnPostToolUse only
	// fires on success, so register OnPostToolUseFailure to observe failed
	// tool calls. The CLI extracts the failure message and passes it as
	// input.Error.
	OnPostToolUseFailure: func(input copilot.PostToolUseFailureHookInput, invocation copilot.HookInvocation) (*copilot.PostToolUseFailureHookOutput, error) {
		fmt.Printf("Tool %s failed: %s\n", input.ToolName, input.Error)
		return &copilot.PostToolUseFailureHookOutput{
			AdditionalContext: fmt.Sprintf("Retry guidance for %s", input.ToolName),
		}, nil
	},

	// Called when user submits a prompt
	OnUserPromptSubmitted: func(input copilot.UserPromptSubmittedHookInput, invocation copilot.HookInvocation) (*copilot.UserPromptSubmittedHookOutput, error) {
		fmt.Printf("User prompt: %s\n", input.Prompt)
		return &copilot.UserPromptSubmittedHookOutput{
			ModifiedPrompt: input.Prompt, // Optionally modify the prompt
		}, nil
	},

	// Called when session starts
	OnSessionStart: func(input copilot.SessionStartHookInput, invocation copilot.HookInvocation) (*copilot.SessionStartHookOutput, error) {
		fmt.Printf("Session started from: %s\n", input.Source) // "startup", "resume", "new"
		return &copilot.SessionStartHookOutput{
			AdditionalContext: "Session initialization context",
		}, nil
	},

	// Called when session ends
	OnSessionEnd: func(input copilot.SessionEndHookInput, invocation copilot.HookInvocation) (*copilot.SessionEndHookOutput, error) {
		fmt.Printf("Session ended: %s\n", input.Reason)
		return nil, nil
	},

	// Called before a subagent's first turn; context is prepended to its prompt
	OnSubagentStart: func(input copilot.SubagentStartHookInput, invocation copilot.HookInvocation) (*copilot.SubagentStartHookOutput, error) {
		fmt.Printf("Starting subagent %s\n", input.AgentName)
		return &copilot.SubagentStartHookOutput{
			AdditionalContext: "Focus on the requested file.",
		}, nil
	},

	// Called after a subagent finishes a turn
	OnSubagentStop: func(input copilot.SubagentStopHookInput, invocation copilot.HookInvocation) (*copilot.SubagentStopHookOutput, error) {
		fmt.Printf("Subagent %s finished: %s\n", input.AgentType, input.StopReason)
		return &copilot.SubagentStopHookOutput{
			ModifiedResponse: copilot.String("Verified: " + input.Response),
		}, nil
	},

	// Called when an error occurs
	OnErrorOccurred: func(input copilot.ErrorOccurredHookInput, invocation copilot.HookInvocation) (*copilot.ErrorOccurredHookOutput, error) {
		fmt.Printf("Error in %s: %s\n", input.ErrorContext, input.Error)
		return &copilot.ErrorOccurredHookOutput{
			ErrorHandling: "retry", // "retry", "skip", or "abort"
		}, nil
	},
}},
})

```

**Available hooks:**

- `OnPreToolUse` - Intercept tool calls before execution. Can allow/deny or modify arguments.
- `OnPostToolUse` - Process tool results after successful execution. Can modify results or add context.
- `OnPostToolUseFailure` - Observe failed tool executions and inject extra context to guide the model's next step.
- `OnUserPromptSubmitted` - Intercept user prompts. Can modify the prompt before processing, or return `Decision: "block"` with a non-empty `Reason` to refuse it: no model turn runs, no user message is recorded, and the session emits an ephemeral `session.warning` (`warningType: "policy_blocked"`) carrying the reason.
- `OnSessionStart` - Run logic when a session starts or resumes.
- `OnSessionEnd` - Cleanup or logging when session ends.
- `OnSubagentStart` - Observe a subagent before its first turn and optionally prepend `AdditionalContext` to its prompt.
- `OnSubagentStop` - Observe a completed subagent turn. Return `Decision: "block"` with a non-empty `Reason` to request another turn, **or** `ModifiedResponse: copilot.String("replacement")` to replace its response (including an intentional empty string).
- `OnAgentStop` - Intercept the parent agent's stop; distinct from `OnSubagentStop`.
- `OnErrorOccurred` - Handle errors with retry/skip/abort strategies.

Subagent hook inputs identify the **parent** session in `SessionID` and `HookInvocation.SessionID`. Both include a `time.Time` timestamp, `WorkingDirectory` (`cwd`), `TranscriptPath`, and `AgentName`. `AgentDisplayName` and `AgentDescription` may be empty. Stop inputs additionally include an optional `AgentID`, `AgentType`, `StopReason` (`"end_turn"`), and the subagent's `Response`. Registering either hook alone enables hook callbacks for both new and resumed sessions.

## Commands

Register slash-commands that users can invoke from the CLI TUI. When a user types `/deploy production`, the SDK dispatches to your handler and responds via the RPC layer.

```go
session, err := client.CreateSession(ctx, &copilot.CreateSessionOptions{Permissions: copilot.SessionPermissionOptions{OnRequest: copilot.PermissionHandler.ApproveAll}, Interaction: copilot.SessionInteractionOptions{Commands: []copilot.CommandDefinition{
	{
		Name:        "deploy",
		Description: "Deploy the app to production",
		Handler: func(ctx copilot.CommandContext) error {
			fmt.Printf("Deploying with args: %s\n", ctx.Args)
			// ctx.SessionID, ctx.Command, ctx.CommandName, ctx.Args
			return nil
		},
	},
	{
		Name:        "rollback",
		Description: "Rollback the last deployment",
		Handler: func(ctx copilot.CommandContext) error {
			return nil
		},
	},
}},
})

```

Commands are also available when resuming sessions:

<!-- docs-validate: hidden -->
<!--
```go
package main

import (
	"context"

	copilot "github.com/microsoft/copilot-sdk/go/v2"
)

func statusHandler(ctx copilot.CommandContext) error {
	return nil
}

func main() {
	ctx := context.Background()
	client := copilot.NewClient(&copilot.ClientOptions{Mode: copilot.ModeCodingAgent})
	sessionID := "session-id"

	session, err := client.ResumeSession(ctx, sessionID, &copilot.ResumeSessionOptions{Permissions: copilot.SessionPermissionOptions{OnRequest: copilot.PermissionHandler.ApproveAll}, Interaction: copilot.SessionInteractionOptions{Commands: []copilot.CommandDefinition{
		{Name: "status", Description: "Show status", Handler: statusHandler},
	}},
	})
	_, _ = session, err
}
```
-->
<!-- /docs-validate: hidden -->

```go
session, err := client.ResumeSession(ctx, sessionID, &copilot.ResumeSessionOptions{Permissions: copilot.SessionPermissionOptions{OnRequest: copilot.PermissionHandler.ApproveAll}, Interaction: copilot.SessionInteractionOptions{Commands: []copilot.CommandDefinition{
	{Name: "status", Description: "Show status", Handler: statusHandler},
}},
})

```

If a handler returns an error, the SDK sends the error message back to the server. Unknown commands automatically receive an error response.

## UI Elicitation

The SDK provides convenience methods to ask the user questions via elicitation dialogs. These are gated by host capabilities — check `session.Capabilities().UI.Elicitation` before calling.

<!-- docs-validate: hidden -->
<!--
```go
package main

import (
	"context"

	copilot "github.com/microsoft/copilot-sdk/go/v2"
)

func main() {
	ctx := context.Background()
	var session *copilot.Session

	ui := session.UI()

	// Confirmation dialog — returns bool
	confirmed, err := ui.Confirm(ctx, "Deploy to production?")

	// Selection dialog — returns (selected string, ok bool, error)
	choice, ok, err := ui.Select(ctx, "Pick an environment", []string{"staging", "production"})

	// Text input — returns (text, ok bool, error)
	name, ok, err := ui.Input(ctx, "Enter the release name", &copilot.UIInputOptions{
		Title:       "Release Name",
		Description: "A short name for the release",
		MinLength:   copilot.Int(1),
		MaxLength:   copilot.Int(50),
	})

	// Full custom elicitation with a schema
	result, err := ui.Elicitation(ctx, "Configure deployment", copilot.ElicitationSchema{
		Properties: map[string]any{
			"target": map[string]any{"type": "string", "enum": []string{"staging", "production"}},
			"force":  map[string]any{"type": "boolean"},
		},
		Required: []string{"target"},
	})
	// result.Action is "accept", "decline", or "cancel"
	// result.Content has the form values when Action is "accept"
	_, _, _, _, _, _ = confirmed, choice, name, ok, result, err
}
```
-->
<!-- /docs-validate: hidden -->

```go
ui := session.UI()

// Confirmation dialog — returns bool
confirmed, err := ui.Confirm(ctx, "Deploy to production?")

// Selection dialog — returns (selected string, ok bool, error)
choice, ok, err := ui.Select(ctx, "Pick an environment", []string{"staging", "production"})

// Text input — returns (text, ok bool, error)
name, ok, err := ui.Input(ctx, "Enter the release name", &copilot.UIInputOptions{
	Title:       "Release Name",
	Description: "A short name for the release",
	MinLength:   copilot.Int(1),
	MaxLength:   copilot.Int(50),
})

// Full custom elicitation with a schema
result, err := ui.Elicitation(ctx, "Configure deployment", copilot.ElicitationSchema{
	Properties: map[string]any{
		"target": map[string]any{"type": "string", "enum": []string{"staging", "production"}},
		"force":  map[string]any{"type": "boolean"},
	},
	Required: []string{"target"},
})
// result.Action is "accept", "decline", or "cancel"
// result.Content has the form values when Action is "accept"

```

## Elicitation Requests (Server→Client)

When the server (or an MCP tool) needs to ask the end-user a question, it sends an `elicitation.requested` event. Register a handler to respond:

```go
session, err := client.CreateSession(ctx, &copilot.CreateSessionOptions{Permissions: copilot.SessionPermissionOptions{OnRequest: copilot.PermissionHandler.ApproveAll}, Interaction: copilot.SessionInteractionOptions{OnElicitationRequest: func(ctx copilot.ElicitationContext) (copilot.ElicitationResult, error) {
	// ctx.SessionID — session that triggered the request
	// ctx.Message — what's being asked
	// ctx.RequestedSchema — form schema (if mode is "form")
	// ctx.Mode — "form" or "url"
	// ctx.ElicitationSource — e.g. MCP server name
	// ctx.URL — browser URL (if mode is "url")

	// Return the user's response
	return copilot.ElicitationResult{
		Action:  copilot.ElicitationActionAccept,
		Content: map[string]any{"confirmed": true},
	}, nil
}},
})

```

When `Interaction.OnElicitationRequest` is provided, the SDK automatically:

- Sends `requestElicitation: true` in the create/resume payload
- Routes `elicitation.requested` events to your handler
- Auto-cancels the request if your handler returns an error (so the server doesn't hang)

## Transport Modes

### In-process (default)

Loads the native Rust runtime into the application process. See [in-process transport](#in-process-transport) for requirements and shared-process limitations.

```go
client := copilot.NewClient(&copilot.ClientOptions{Mode: copilot.ModeCodingAgent}) // Hosts the runtime in-process by default
```

### stdio

Select `copilot.SpawnedStdioConnection{}` to run a subprocess communicating over stdin/stdout pipes.

### TCP

Communicates with CLI via TCP socket. Useful for distributed scenarios.

## Environment Variables

- `COPILOT_CLI_PATH` - Path to the Copilot CLI executable

## Development

Tests require a supported [Node.js version](../nodejs/README.md#prerequisites). From the repository root:

```bash
cd nodejs
npm install --ignore-scripts
```

```bash
cd test/harness
npm install --ignore-scripts
```

```bash
cd go
./test.sh
```

## License

MIT
