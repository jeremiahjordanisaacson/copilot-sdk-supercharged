# Copilot Supercharged R SDK

R SDK for programmatic control of GitHub Copilot CLI via JSON-RPC 2.0 over stdio.

> **Note:** This SDK is in technical preview and may change in breaking ways.

## Installation

Install from source (requires R 4.1+):

```r
# Install dependencies
install.packages(c("jsonlite", "R6", "processx", "uuid"))

# Install from local source
install.packages("path/to/copilot-sdk-supercharged/r", repos = NULL, type = "source")
```

Or using `devtools`:

```r
devtools::install_local("path/to/copilot-sdk-supercharged/r")
```

## Quick Start

```r
library(copilot.sdk.supercharged)

# Create and start client
client <- CopilotClient$new()
client$start()

# Create a session
session <- client$create_session(model = "gpt-5")

# Subscribe to events
unsubscribe <- session$on(function(event) {
  if (event$type == "assistant.message") {
    cat(event$data$content, "\n")
  }
})

# Send a message and wait for the response
result <- session$send_and_wait(prompt = "What is 2+2?")
cat("Response:", result$data$content, "\n")

# Clean up
unsubscribe()
session$destroy()
client$stop()
```

## Features

- Full JSON-RPC 2.0 protocol support over stdio
- Content-Length header framing (Language Server Protocol style)
- Real-time streaming events via polling
- Custom tool registration with automatic result normalization
- Permission request handling
- User input request handling (ask_user tool)
- Session hooks for lifecycle interception
- Session history with `get_messages()`
- Protocol version verification
- R6 class-based API throughout

## Tool Progress, MCP Tool Deferral, and Extension Sources

v3.2 brings parity with the Microsoft Copilot SDK 2.0.3-preview.1 to preview.5 and completes the
SDK protocol 4 event path. Custom tools, permission prompts, elicitations
(`on_elicitation_request`), slash commands (`commands` with a `handler`) and MCP OAuth
(`on_mcp_auth_request`) arrive as session events that the SDK answers with session RPCs
(`session.tools.handlePendingToolCall`, `session.permissions.handlePendingPermissionRequest`,
`session.ui.handlePendingElicitation`, `session.commands.handlePendingCommand`,
`session.mcp.oauth.handlePendingRequest`). Tools are declared with `hasHandler = TRUE`, and the
session is registered before `session.create` so early requests reach it. A handler may call SDK
methods: nested requests keep the message loop running.

Handler shapes: `on_elicitation_request = function(context)` (context: `request_id`, `message`,
`requested_schema`, `mode`, ...) returns `ElicitationResult$new("accept", content)` or
`list(action = "decline")` (a failing handler cancels); a command is
`CommandDefinition$new(name, description, handler = function(context))` (or a list with `name`
and `handler`; context: `session_id`, `command`, `command_name`, `args`; an error is reported to
the runtime, and unknown commands are answered `Unknown command: <name>`);
`on_mcp_auth_request = function(request, context)` returns an access token string or
`list(accessToken = ..., expiresIn = ...)`, or `NULL` to cancel.

**Tool progress (experimental).** Call `invocation$report_progress(message)` from a tool handler.
The SDK sends `session.tools.reportProgress` with the call's `request_id`; the runtime emits a
`tool.execution_progress` event (`data$toolCallId`, `data$progressMessage`). It is best-effort:
failures (including CLIs without the method, such as 1.0.113) are ignored, and calls made after
the handler returned or the session was destroyed do nothing.

```r
encrypt <- define_tool(
  name = "encrypt_string", description = "Encrypts a string",
  parameters = list(type = "object", properties = list(input = list(type = "string"))),
  handler = function(invocation) {
    invocation$report_progress("encrypting")
    toupper(invocation$arguments$input)
  }
)
```

**MCP tool deferral.** `MCPLocalServerConfig$new(..., defer_tools = MCP_DEFER_TOOLS_NEVER)` and
`MCPRemoteServerConfig$new(..., defer_tools = MCP_DEFER_TOOLS_AUTO)` (or `defer_tools` /
`deferTools` in a plain list) send `deferTools`: `"never"` keeps the server's tools in the model's
initial tool list even when tool search is enabled, `"auto"` lets the runtime defer them behind
tool search, and `NULL` uses the runtime default.

```r
session <- client$create_session(mcp_servers = list(
  docs = MCPLocalServerConfig$new(command = "node", args = "docs-server.js",
                                  defer_tools = MCP_DEFER_TOOLS_NEVER)
))
```

**Extension sources and host extension paths.** `extension_sources = list(plugins = FALSE)`
(wire `extensionSources`; `user`, `project` and `plugins`, only the members you set are sent)
selects extension discovery sources, for example excluding plugin extension processes.
`extension_paths` (wire `extensionPaths`) lists standalone `extension.mjs` / `extension.cjs` /
`extension.js` modules trusted by the host; relative paths resolve against the session working
directory. It is sent whenever supplied, including `character(0)` (on resume an empty vector
removes earlier entries). Neither option enables extensions or grants trust, warm resumes cannot
change source overrides, and both require a supporting runtime. Both are parameters of
`create_session()` and `resume_session()`.

**Host policy pre-check (experimental).** `host_policy_pre_check = list(policy_revision = 3,
on_request = function(request) "defer")` on `create_session()` / `resume_session()`. It is never
sent in the payload: after the session opens the SDK calls `session.permissions.getCapabilities`
and, only when it reports `hostPolicyPreCheck: true`, `session.permissions.configure` with
`hostPolicyPreCheck = list(enabled = TRUE, policyRevision = ...)`. The runtime then sends
`hostPolicy.preCheck` requests: the callback receives a list (`session_id`, `request_id`,
`permission_request`, `prompt_request`, `agent_mode`, `policy_revision`) and returns `"approve"`
(the request proceeds) or `"defer"` (it goes to the normal Assisted Permissions flow), or
`list(decision = ..., policy_revision = ...)`, without prompting or side effects. Re-supply it on
resume; unsupported and remote runtimes ignore it. The raw wrappers are
`session$get_permission_capabilities()` and `session$configure_permissions(params)` (any
`PermissionsConfigureParams` members, all optional).

**Runtime command catalog (experimental).** `client$list_commands(include_unavailable = TRUE)`
calls the server-scoped `commands.list` (no session; not `session.commands.list`) and returns
`list(commands = ...)` of SlashCommandInfo lists (`name`, `description`, `kind`,
`allowDuringAgentExecution`, optional `aliases`, `input`, ...). Without `include_unavailable`,
commands that need session state, authentication or a synced session are omitted;
`forge_agent_enabled` is also accepted.

**Context board consolidation prompt (experimental).**
`client$get_context_board_consolidation_prompt()` returns the runtime-owned instructions for an
agent that consolidates a session context board (`contextBoard.getConsolidationPrompt`).

**Event `occurredAt`.** `SessionEvent` gains `occurred_at` (wire `occurredAt`, ISO 8601) and
`agent_id` (wire `agentId`). On copies recorded later, such as a sub-agent's event forwarded to its
parent, `timestamp` is when the copy was recorded and `occurred_at` is when the event happened;
it is `NULL` when the runtime does not send it.

## Running Tests

```bash
cd r
Rscript -e "devtools::test()"      # unit tests (tests/testthat, fake CLI, no network)
R CMD build . && R CMD check copilot.sdk.supercharged_*.tar.gz --as-cran --no-manual
```

The real-CLI conformance client is described in [`conformance/README.md`](./conformance/README.md).

## What's New in v3.1.0

This release adds parity with Microsoft Copilot SDK 2.0.3-preview.0. The MCP secret store and
plugin extension approval methods are server-scoped `CopilotClient` methods that require Copilot
CLI **1.0.116 or newer**; older CLIs answer them with a JSON-RPC method-not-found error, raised
as a `json_rpc_error` like any other RPC failure.

- **MCP secret store**: `client$mcp_secrets_save(secret_id, value, config_dir = NULL)` returns an `McpSecretsSaveResult` whose `used_keychain` is `TRUE` when the OS keychain stored the credential (`FALSE` for the file backend). `client$mcp_secrets_delete(secret_id, config_dir = NULL)` and `client$mcp_secrets_delete_server(server_name, config_dir = NULL)` remove credentials. The value is a credential: the SDK never logs it.
- **Plugin extension approvals**: `client$extension_approvals_grant(session_id, request_id)` persists a pending extension permission request before you answer it and returns a `PermissionsExtensionApprovalsGrantResult` (`granted`, `approval`). `client$extension_approvals_list(session_id = NULL)` returns a list of `PermissionsExtensionApproval` objects (`extension_name`, `plugin_name`, `capabilities`, `granted_at`, `installation_key`, `installation_label`). `client$extension_approvals_revoke(extension_name, installation_key, session_id = NULL)` returns a `PermissionsExtensionApprovalsRevokeResult` (`revoked`).
- **Ask-user image attachments**: the `UserInputRequest` passed to `on_user_input_request` has `image_attachment_constraints`, a `UserInputImageAttachmentConstraints` (`allowed_mime_types`, `max_bytes_per_image`, `max_count`) that is `NULL` when the runtime does not accept images, plus `request_id` and `meta` (the request's opaque `_meta`). Answer with `UserInputResponse$new(answer, was_freeform, attachments = list(UserInputImageAttachment$new(data, mime_type, description, display_name)))`; `attachments` is sent only when set.
- **Elicitation metadata**: the `on_elicitation_request` context now includes `request_id` and `meta` (the request's opaque `_meta`). A `meta` (or `_meta`) member of the result, or `ElicitationResult$new(action, content, meta)`, is sent back as `_meta` unchanged.

### MCP secrets and extension approvals

```r
saved <- client$mcp_secrets_save("example-mcp/api-key", Sys.getenv("EXAMPLE_API_KEY"))
if (!saved$used_keychain) message("Stored with the file backend")
client$mcp_secrets_delete("example-mcp/api-key")
client$mcp_secrets_delete_server("example-mcp")

# request_id is the requestId of a pending extension permission request (from its
# permission.requested event); persist it, then answer the request as usual.
grant <- client$extension_approvals_grant(session$session_id, request_id)
if (grant$granted) cat("Saved approval for", grant$approval$extension_name, "\n")

approvals <- client$extension_approvals_list()
for (approval in approvals) {
  cat(approval$extension_name, ":", paste(approval$capabilities, collapse = ", "), "\n")
}
if (length(approvals) > 0) {
  result <- client$extension_approvals_revoke(
    approvals[[1]]$extension_name, approvals[[1]]$installation_key
  )
  cat("Revoked:", result$revoked, "\n")
}
```

### Ask-user image attachments

```r
session <- client$create_session(
  on_user_input_request = function(request, context) {
    limits <- request$image_attachment_constraints
    if (is.null(limits) || !("image/png" %in% limits$allowed_mime_types)) {
      return(UserInputResponse$new(answer = "No screenshot available", was_freeform = TRUE))
    }
    png <- readBin("screenshot.png", "raw", file.info("screenshot.png")$size)
    UserInputResponse$new(
      answer = "Screenshot attached",
      was_freeform = TRUE,
      attachments = list(UserInputImageAttachment$new(
        data = jsonlite::base64_enc(png), mime_type = "image/png", display_name = "screenshot.png"
      ))
    )
  }
)
```

## What's New in v3.0.0

This release speaks **SDK protocol v4**, so it requires Copilot CLI **1.0.113 or newer**; older
CLIs are rejected at `client$start()` with a protocol version mismatch error. Every existing
option keeps working: you still pass the same flat parameters to `create_session()` and
`resume_session()`, and the SDK translates them to the grouped v4 `session.create` /
`session.resume` payload (for example `streaming` becomes `events.streaming`, `hooks` becomes
`hooks.hasHandlers`, and `disable_resume` becomes `suppressResumeEvent`). A legacy single
`provider` is sent as a named `"default"` connection with Copilot API models disabled, which
preserves the v1 BYOK behavior.

New in this release:

- **Named BYOK providers**: `providers`, `models`, `default_provider` (`NA` clears a saved default on resume), and `capi` on `create_session()` / `resume_session()`.
- **Idempotent tools**: `define_tool(..., idempotent = TRUE)`.
- **Client turn ID**: `client_turn_id` on `send()`, `send_and_wait()`, and `send_and_wait_structured()`.
- **Client mode**: `CopilotClient$new(mode = "coding-agent")` (default) or `mode = "empty"`.
- **Shell output events**: `SessionEventType$TOOL_SHELL_OUTPUT` and `shell_output_event_data(event)`.
- **Shell authentication**: `on_shell_authentication_request` session option.
- **Memory store**: `store_memory` session option.
- **Network callbacks**: `CopilotClient$new(network = list(...))`.
- **Policy helper failure**: `e$policy_helper_failure` on a failed create/resume, plus `policy_helper_failure_from_list()`.
- **Permission mode refusal reason**: `session$set_permission_mode(mode)` returns a `PermissionModeSetResult` whose `reason` can be `PermissionModeRefusalReason$MANAGED_POLICY`.
- **Protocol 4 tool calls and permission prompts**: custom tools and `on_permission_request` are now answered through the protocol 4 `external_tool.requested` and `permission.requested` events. Permission handlers may return protocol 4 kinds (`"approve-once"`, `"approve-for-session"`, `"approve-for-location"`, `"reject"`, `"user-not-available"`), and existing results such as `list(kind = "approved")` keep working (v3.2 sends every legacy `"denied-*"` kind as `"reject"`). Without `on_permission_request` the runtime denies operations that need approval, including custom tools, unless a tool is defined with `skip_permission = TRUE`.

```r
lookup <- define_tool(
  name = "lookup_order", description = "Look up an order by ID",
  parameters = list(type = "object", properties = list(id = list(type = "string"))),
  handler = function(invocation) paste("Order", invocation$arguments$id, "shipped")
)
session <- client$create_session(
  tools = list(lookup),
  on_permission_request = function(request, context) {
    if (identical(request$kind, "custom-tool")) list(kind = "approve-once") else list(kind = "reject")
  }
)
```

### Named BYOK providers

```r
session <- client$create_session(
  model = "gateway/chat",
  providers = list(NamedProviderConfig$new(
    name = "gateway",
    base_url = "https://models.example.com/v1",
    api_key = Sys.getenv("MODEL_API_KEY")
  )),
  models = list(ProviderModelConfig$new(
    provider = "gateway", id = "chat", model_id = "gpt-4o", wire_model = "deployment"
  )),
  capi = list(enabled = FALSE)
)

# Re-enable Copilot API models and clear the saved default connection on resume.
resumed <- client$resume_session(
  session$session_id,
  model = "gpt-5", capi = list(enabled = TRUE), default_provider = NA
)
```

### Idempotent tools and client turn IDs

```r
lookup <- define_tool(
  name = "lookup_order",
  description = "Look up an order by ID",
  parameters = list(type = "object", properties = list(id = list(type = "string"))),
  handler = function(invocation) paste("Order", invocation$arguments$id, "shipped"),
  idempotent = TRUE
)
session <- client$create_session(tools = list(lookup))
session$send("Where is order 42?", client_turn_id = "turn-42")
```

### Client mode

```r
# Empty mode: no ambient tools; every session must declare its tool allowlist.
client <- CopilotClient$new(mode = "empty")
session <- client$create_session(available_tools = c("view", "grep"))
```

### Shell output, shell authentication, and memory store

```r
session <- client$create_session(
  on_shell_authentication_request = function(request, context) {
    if (request$input_kind == "confirm") return(list(action = "cancel"))
    list(action = "accept", value = Sys.getenv("SUDO_PASSWORD"))
  },
  store_memory = function(memory, context) {
    cat(memory$subject, ": ", memory$fact, "\n", sep = "", file = "memories.txt", append = TRUE)
  }
)
session$on(function(event) {
  chunk <- shell_output_event_data(event)
  if (!is.null(chunk)) cat(chunk$text)
})
```

### Network callbacks

```r
client <- CopilotClient$new(network = list(
  scope = "connection",
  resolve_proxy = function(request) "PROXY proxy.example:8080; DIRECT",
  authenticate_basic = function(request) {
    list(username = "svc-build", password = Sys.getenv("PROXY_PASSWORD"))
  }
))
```

### Policy helper failures and permission modes

```r
session <- tryCatch(
  client$create_session(),
  json_rpc_error = function(e) {
    if (!is.null(e$policy_helper_failure)) message(e$policy_helper_failure$message)
    stop(e)
  }
)

result <- session$set_permission_mode("allow-all")
if (!result$success && identical(result$reason, PermissionModeRefusalReason$MANAGED_POLICY)) {
  message("Blocked by managed policy; mode stays ", result$mode)
}
```

### Known limitations

- The runtime-supervised AHP host (`startAhpHost` and the `ahp.*` / `host.*` RPC families) is not available: it is an experimental upstream surface that depends on the runtime's in-process hosting library.
- In-process native runtime hosting is not the default connection: this SDK keeps spawning the CLI over stdio. The existing `in_process` option is unchanged.
- R handlers run synchronously on the polling loop, so a `shellAuthentication.cancel` can only arrive after the handler for that request has returned; it is acknowledged without further action.

## API Reference

### CopilotClient

```r
client <- CopilotClient$new(
  cli_path = NULL,         # Path to CLI executable (default: searches PATH)
  cwd = getwd(),           # Working directory for CLI process
  log_level = "info",      # Log level ("none","error","warning","info","debug","all")
  auto_start = TRUE,       # Auto-start server on first use
  github_token = NULL,     # GitHub token for authentication
  use_logged_in_user = NULL, # Use stored OAuth / gh CLI auth (default: TRUE)
  env = NULL               # Additional environment variables (named list)
)

# Start the CLI server
client$start()

# Create a new session
session <- client$create_session(
  model = "gpt-5",
  tools = list(my_tool),
  streaming = TRUE
)

# Resume an existing session
session <- client$resume_session("session-id-here")

# Ping the server
ping <- client$ping()
cat(ping$message, ping$protocol_version)

# List available models
models <- client$list_models()
for (m in models) cat(m$id, m$name, "\n")

# List all sessions
sessions <- client$list_sessions()

# Delete a session
client$delete_session("session-id")

# Get connection state
state <- client$get_state()  # "disconnected", "connecting", "connected", "error"

# Subscribe to lifecycle events
unsub <- client$on(function(event) {
  cat(event$type, event$session_id, "\n")
})
unsub()  # Unsubscribe

# Stop the client
errors <- client$stop()

# Force stop (no graceful cleanup)
client$force_stop()
```

### CopilotSession

```r
# Send a message (non-blocking, returns message ID)
msg_id <- session$send(prompt = "Hello!")

# Send and wait for completion (blocking)
result <- session$send_and_wait(
  prompt = "Tell me a joke",
  timeout = 60  # seconds
)
cat(result$data$content)

# Subscribe to events
unsub <- session$on(function(event) {
  cat(sprintf("[%s] %s\n", event$type,
    if (!is.null(event$data$content)) event$data$content else ""))
})

# Get message history
events <- session$get_messages()

# Abort current processing
session$abort()

# Destroy session
session$destroy()
```

### Event Types

Events are `SessionEvent` R6 objects with these key types:

| Type | Description |
|------|-------------|
| `session.start` | Session started |
| `session.idle` | Session finished processing |
| `session.error` | Error occurred |
| `session.resume` | Session resumed |
| `session.shutdown` | Session shutting down |
| `user.message` | User message sent |
| `assistant.message` | Assistant response (final) |
| `assistant.message_delta` | Streaming message chunk |
| `assistant.reasoning` | Reasoning content (final) |
| `assistant.reasoning_delta` | Streaming reasoning chunk |
| `tool.execution_start` | Tool execution started |
| `tool.execution_complete` | Tool execution completed |
| `session.compaction_start` | Context compaction started |
| `session.compaction_complete` | Context compaction completed |

### Tools

Define custom tools using `define_tool()`:

```r
library(copilot.sdk.supercharged)

my_tool <- define_tool(
  name = "lookup_issue",
  description = "Fetch issue details from our tracker",
  parameters = list(
    type = "object",
    properties = list(
      id = list(type = "string", description = "Issue identifier")
    ),
    required = list("id")
  ),
  handler = function(invocation) {
    issue_id <- invocation$arguments$id
    # ... fetch the issue ...
    paste0("Issue ", issue_id, ": Fixed the login bug")
  }
)

session <- client$create_session(tools = list(my_tool))
```

**Handler return values:**

The handler function receives a `ToolInvocation` R6 object (`session_id`, `tool_call_id`,
`tool_name`, `arguments`, `request_id`, and the experimental `report_progress()`) and can return:

- A character string (automatically wrapped as a success result)
- A `ToolResultObject` R6 object (for full control)
- A named list with `textResultForLlm` and `resultType` fields
- Any other value (JSON-serialized as a success result)

The SDK answers the runtime's `external_tool.requested` event with
`session.tools.handlePendingToolCall`. `define_tool()` turns a handler error into a failure
result; a `Tool$new()` handler that raises an error is answered with the error message. Custom
tools need permission: pass `on_permission_request` (or `skip_permission = TRUE`), otherwise the
runtime denies the call.

**Low-level Tool API:**

```r
my_tool <- Tool$new(
  name = "search",
  description = "Search the database",
  handler = function(invocation) {
    query <- invocation$arguments$query
    ToolResultObject$new(
      text_result_for_llm = paste0("Results for: ", query),
      result_type = "success",
      session_log = paste0("Searched: ", query)
    )
  },
  parameters = list(
    type = "object",
    properties = list(
      query = list(type = "string", description = "Search query")
    ),
    required = list("query")
  )
)
```

### Streaming

Enable streaming to receive response chunks as they are generated:

```r
session <- client$create_session(model = "gpt-5", streaming = TRUE)

session$on(function(event) {
  if (event$type == "assistant.message_delta") {
    cat(event$data$deltaContent %||% "", sep = "")
  } else if (event$type == "assistant.message") {
    cat("\n--- Final ---\n", event$data$content, "\n")
  }
})

session$send_and_wait(prompt = "Tell me a short story")
```

### Permission Requests

Handle permission requests from the agent. The runtime broadcasts a `permission.requested`
session event; the SDK calls your handler with the request (`kind`, such as `"custom-tool"`,
`"read"`, `"write"`, `"shell"`, `"url"` or `"mcp"`, plus kind-specific fields) and a context list
(`session_id`, `request_id`, and when sent `prompt_request`, `agent_mode`, `permission_mode`,
`owner_session_id`, `assisted_approval_assessment`, `program_tool_call_id`), then answers with
`session.permissions.handlePendingPermissionRequest`:

```r
session <- client$create_session(
  on_permission_request = function(request, context) {
    cat(sprintf("Permission requested: %s\n", request$kind))
    if (identical(request$kind, "custom-tool")) list(kind = "approve-once") else list(kind = "reject")
  }
)
```

Return a protocol 4 decision: `list(kind = "approve-once")`, `"approve-for-session"`,
`"approve-for-location"`, `"reject"` (with an optional `feedback` string) or
`"user-not-available"`; a single string or `TRUE` / `FALSE` (approve once / reject) also work.
`list(kind = "no-result")` leaves the request unanswered for another client. Legacy results are
aliases: `"approved"` is sent as `"approve-once"` and every `"denied-*"` kind as `"reject"`. A
handler that raises an error answers `"user-not-available"`.

### User Input Requests

Enable the agent to ask questions to the user:

```r
session <- client$create_session(
  on_user_input_request = function(request, context) {
    cat(sprintf("Agent asks: %s\n", request$question))
    UserInputResponse$new(answer = "Yes", was_freeform = TRUE)
  }
)
```

### Session Hooks

Intercept session lifecycle events:

```r
session <- client$create_session(
  hooks = list(
    on_pre_tool_use = function(input, context) {
      cat(sprintf("About to run: %s\n", input$toolName))
      list(permissionDecision = "allow")
    },
    on_post_tool_use = function(input, context) {
      cat(sprintf("Tool %s completed\n", input$toolName))
      NULL
    },
    on_session_start = function(input, context) {
      cat(sprintf("Session started from: %s\n", input$source))
      NULL
    },
    on_session_end = function(input, context) {
      cat(sprintf("Session ended: %s\n", input$reason))
      NULL
    }
  )
)
```

### Custom Providers

Use custom OpenAI-compatible API providers (BYOK):

```r
# Ollama (local)
session <- client$create_session(
  model = "deepseek-coder-v2:16b",
  provider = list(
    type = "openai",
    base_url = "http://localhost:11434/v1"
  )
)

# Azure OpenAI
session <- client$create_session(
  model = "gpt-4",
  provider = list(
    type = "azure",
    base_url = "https://my-resource.openai.azure.com",
    api_key = Sys.getenv("AZURE_OPENAI_KEY"),
    azure = list(api_version = "2024-10-21")
  )
)
```

### Infinite Sessions

Sessions use infinite sessions by default with automatic context compaction:

```r
# Default: infinite sessions enabled
session <- client$create_session(model = "gpt-5")
cat(session$workspace_path)

# Custom thresholds
session <- client$create_session(
  model = "gpt-5",
  infinite_sessions = list(
    enabled = TRUE,
    background_compaction_threshold = 0.80,
    buffer_exhaustion_threshold = 0.95
  )
)

# Disable infinite sessions
session <- client$create_session(
  model = "gpt-5",
  infinite_sessions = list(enabled = FALSE)
)
```

### Session Idle Timeout

Configure automatic session cleanup after a period of inactivity:

```r
client <- copilot_client(session_idle_timeout_seconds = 300)
```

### SessionFs (Persistent Session Filesystem)

SessionFs provides a virtual filesystem scoped to each session, enabling persistent state across compaction boundaries and session resumes.

```r
client <- copilot_client(session_fs = list(
  initial_cwd = "/repo",
  session_state_path = "/state",
  conventions = "posix"
))
```

### Session Metadata

Retrieve metadata about a session (model, creation time, status):

```r
meta <- get_session_metadata(client, "session-123")
```

### Skills and Sub-Agent Orchestration

Register skill directories and control sub-agent behavior:

```r
session <- create_session(client,
  skill_directories = c("./skills"),
  disabled_skills = c("test-skill"),
  include_sub_agent_streaming_events = TRUE
)
```

- `skill_directories` - character vector of directories containing skill definitions to register with the session
- `disabled_skills` - character vector of skill names to explicitly disable
- `include_sub_agent_streaming_events` - when TRUE, surfaces streaming events from sub-agents in the event stream

## Polling Model

R is single-threaded, so the SDK uses a **polling model** rather than true async/await.
The key methods that do blocking I/O are:

- `client$start()` -- connects and verifies protocol version
- `session$send_and_wait()` -- sends a message and polls until `session.idle`
- `client$request()` / `session$send()` -- sends a JSON-RPC request and polls for the response

For integrations that need non-blocking event processing (e.g. Shiny apps),
use `client$poll(timeout_ms)` in a reactive timer:

```r
# In a Shiny app
observe({
  invalidateLater(100)  # Poll every 100ms
  client$poll(timeout_ms = 50)
})
```

## Image Generation

Request image responses using `response_format` and `image_options`:

```r
response <- session$send_and_wait(
  prompt = "Generate a sunset over mountains",
  response_format = "image",
  image_options = image_options(size = "1024x1024", quality = "hd", style = "natural")
)
```

## What's New in v2.6.0

The v2.6.0 upstream sync adds the options below. Session options are named parameters of
`client$create_session()` and, unless marked *create only*, `client$resume_session()`.
Every new option defaults to `NULL` and is left off the wire when unset.

- **Client info** — `CopilotClient$new(client_info = ClientInfo$new(...))`; sent on the `connect` handshake before `ping` (older CLIs without `connect` are tolerated).
- **Auto routing tier (experimental)** — `auto_tier` (`"efficiency"`, `"balance"`, `"intelligence"`, `"fast"`), sent with `enable_web_socket_responses` inside `capi`; switch later with `session$set_auto_tier(tier)` (`NULL` restores default routing).
- **Ask-user variant** — `ask_user_variant` (`"legacy"` or `"elicitation"`).
- **GitHub token provider** — `github_token_provider = function(args)` answers `gitHubToken.getToken` requests (`args$host`, `args$session_id`, `args$reason`); mutually exclusive with `github_token`.
- **Sandbox config** — `sandbox_config = SandboxConfig$new(...)`, including the opt-in `allow_bypass`.
- **Feature flags** — `feature_flags = list(my_flag = TRUE)` (sent whenever provided, even when empty).
- **Session detach** — `session$destroy()` now sends `session.detach` (falling back to `session.destroy` on older CLIs), so the session can still be resumed.
- **Message source** — `source` on `session$send()` / `send_and_wait()`: `MessageSource$USER`, `MessageSource$SYSTEM`, or `MessageSource$agent("id")`.
- **Managed settings** — `client$clear_managed_settings_cache()`, `session$get_managed_settings()`, `session$recheck_policy_helper()`.
- **Model allowlist** — `allowed_models`.
- **OAuth client metadata URL** — `auth_client_id_metadata_url`.
- **Max output tokens override** — `model_capabilities = list(limits = list(max_output_tokens = 4096))`; `ModelLimits` gains `max_output_tokens`.
- **Structured output** — `response_schema` on `send()` / `send_and_wait()`, plus `session$send_and_wait_structured(prompt, schema)`.
- **Session name & directories** — `name` (*create only*), `agent_directories`, `hook_directories`.
- **Runtime toggles** — `interactive_user`, `excluded_managed_settings`, `enforce_managed_model_defaults`; `trust_working_directory` (`"session"`/`"user"`) and `refresh_custom_instructions` (*create only*); `allow_transcript_recovery` (*resume only*).
- **Image generation config** — `image_generation = ImageGenerationConfig$new(enabled, watermark, save_to_disk)`.
- **Autopilot options** — `autopilot = AutopilotOptions$new(continuation_enabled, max_continues)`.
- **Sub-agent lifecycle hooks** — `hooks$on_subagent_start`, `hooks$on_subagent_stop`.
- **BYOK provider** — `provider` gains `model_provider` and `api_key_command`.

### Client info & auto routing

```r
client <- CopilotClient$new(
  client_info = ClientInfo$new(application_name = "my-app", application_version = "1.2.0")
)
session <- client$create_session(model = "auto", auto_tier = "balance")
result <- session$set_auto_tier("intelligence")
cat(result$status)
session$set_auto_tier(NULL)  # back to default Auto routing
```

### GitHub token provider

```r
session <- client$create_session(
  github_token_provider = function(args) {
    list(kind = "token", accessToken = fetch_github_token(args$host), expiresIn = 3600)
  }
)
```

### Sandbox, feature flags & runtime toggles

```r
session <- client$create_session(
  name = "nightly-triage",
  sandbox_config = SandboxConfig$new(enabled = TRUE, allow_bypass = TRUE),
  feature_flags = list(my_flag = TRUE),
  allowed_models = c("gpt-5", "claude-sonnet-4.6"),
  ask_user_variant = "elicitation",
  trust_working_directory = "session",
  interactive_user = FALSE,
  agent_directories = c("./agents"),
  hook_directories = c("./hooks"),
  image_generation = ImageGenerationConfig$new(enabled = TRUE, save_to_disk = FALSE),
  autopilot = AutopilotOptions$new(continuation_enabled = TRUE, max_continues = 5)
)
session$destroy()  # sends session.detach; the session can be resumed later
resumed <- client$resume_session(session$session_id, allow_transcript_recovery = TRUE)
```

### Structured output & message source

```r
schema <- list(
  type = "object",
  properties = list(answer = list(type = "integer")),
  required = list("answer"),
  additionalProperties = FALSE
)
result <- session$send_and_wait_structured("What is 2+2?", schema)
cat(result$answer)

session$send("Nightly build finished", source = MessageSource$agent("build-bot"))
```

### Sub-agent hooks

```r
session <- client$create_session(hooks = list(
  on_subagent_start = function(input, context) {
    list(additionalContext = paste("You are running as", input$agentName))
  },
  on_subagent_stop = function(input, context) {
    if (!nzchar(input$response)) list(decision = "block", reason = "Summarize your findings.")
  }
))
```

### Managed settings & BYOK provider

```r
client$clear_managed_settings_cache()
settings <- session$get_managed_settings()
session$recheck_policy_helper()

session <- client$create_session(
  model = "llama3",
  provider = list(
    type = "openai",
    base_url = "http://localhost:11434/v1",
    model_provider = "ollama",
    api_key_command = "cat ~/.config/ollama-key"
  ),
  model_capabilities = list(limits = list(max_output_tokens = 4096))
)
```

### Parity notes

- Custom tools run on the protocol 4 event path (`external_tool.requested`). A call that the
  runtime completes elsewhere (`external_tool.completed`) while its handler runs is not answered;
  R handlers run synchronously, so they are not interrupted.
- Experimental host-integration callbacks (skill provider, installation confirmation, extension launch provider, Entra/Kerberos auth callbacks) are not yet available in this SDK.

## Recent Features (v2.4–v2.5)

Recent upstream syncs added session options for parity with `@github/copilot-sdk`. All of the following are named parameters of `client$create_session()` (lifecycle hooks are passed inside the `hooks = list(...)` argument).

**v2.5 wave (`create_session()` parameters unless noted):**

- **Reasoning effort** — `reasoning_effort` (e.g. `"minimal"`, `"low"`, `"medium"`, `"high"`, `"max"`).
- **Tool search** — `tool_search`; discover tools on demand.
- **Session rewind** — `rewind_enabled`; roll the conversation back to an earlier turn.
- **Content exclusion** — `content_exclusion`; honor rules that hide files from the agent.
- **Additional directories** — `additional_directories`.
- **Disabled MCP servers** — `disabled_mcp_servers`.
- **GitHub MCP tool config** — `github_mcp_tool_config`.
- **Canvas provider** — `canvas_provider`.
- **Custom agents local-only** — `custom_agents_local_only`.
- **Experimental mode** — `experimental_mode`.
- **User-prompt-transformed hook** — `hooks$on_user_prompt_transformed`.
- **Permission decision context** — `decision_context`.
- **Agent factory args** — `args_schema`.
- **Built-in plugin directories** — `builtin_plugin_directories`.
- **In-process FFI transport** — `in_process`.

**v2.4 wave:**

- **BYOK bearer token provider** — `bearer_token_provider` (a function receiving `ProviderTokenArgs`, e.g. `args$session_id`).
- **MCP OAuth token handler** — `on_mcp_auth_request`.
- **Session citations** — `enable_citations`.
- **Excluded built-in agents** — `excluded_builtin_agents`.
- **Session spending limits** — `session_limits` (e.g. `list(maxAiCredits = ...)`).
- **OTLP telemetry protocol** — `otlp_protocol` (`"grpc"` or `"http/protobuf"`).
- **WebSocket transport** — `enable_web_socket_responses`.
- **Session memory** — `memory`.
- **Experiment assignments** — `exp_assignments`.
- **Post-tool-use / pre-MCP-tool-call hooks** — `hooks$on_post_tool_use`, `hooks$on_pre_mcp_tool_call`.
- **Message agent mode / display prompt** — `agent_mode`, `display_prompt` (defaults here; also per-message on `session$send()`).
- **Tool defer loading** — `"auto"` / `"never"`.
- **System-message sections** — `"preamble"` / `"preserve"`.
- **GitHub attachments** — `"GitHubCommit"` / `"GitHubRepository"`.

### Reasoning effort & tool search

```r
session <- client$create_session(
  model = "gpt-5",
  reasoning_effort = "high",
  tool_search = list(enabled = TRUE)
)
```

### Session rewind & additional directories

```r
session <- client$create_session(
  rewind_enabled = TRUE,
  additional_directories = c("/repo/docs", "/repo/vendor")
)
```

### Content exclusion

```r
session <- client$create_session(content_exclusion = TRUE)
```

### BYOK bearer token provider

```r
session <- client$create_session(
  bearer_token_provider = function(args) fetch_token(args$session_id)
)
```

### Spending limits & citations

```r
session <- client$create_session(
  session_limits = list(maxAiCredits = 5),
  enable_citations = TRUE
)
```

### In-process transport

```r
session <- client$create_session(
  in_process = TRUE,
  builtin_plugin_directories = c("./plugins")
)
```

## Requirements

- R 4.1+
- GitHub Copilot CLI installed and accessible in PATH
- R packages: jsonlite, R6, processx, uuid