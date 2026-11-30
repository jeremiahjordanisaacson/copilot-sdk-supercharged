# GitHub Copilot Supercharged SDK for C

A C11 SDK for interacting with the GitHub Copilot CLI server via JSON-RPC 2.0 over stdio. This SDK follows the same architecture and patterns as all other SDKs in this repository (see the [full list of 40 supported languages](../README.md#available-sdks)).

## Requirements

- **C11 compiler** (GCC, Clang, or MSVC)
- **CMake** 3.14 or later
- **pthreads** (POSIX threads; included on Linux/macOS, via pthreads-win32 or native on Windows with MSVC)
- **Copilot CLI** 1.0.113 or newer, installed and on PATH (or specify `cli_path`, or set the `COPILOT_CLI_PATH` environment variable, which is used when `cli_path` is NULL; `.js` entry points such as `npm-loader.js` run under `node`)
- **GitHub authentication** (OAuth token, `gh` CLI auth, or `GITHUB_TOKEN` environment variable)

### Dependencies (automatically fetched)

- **[cJSON](https://github.com/DaveGamble/cJSON)** - Lightweight JSON parser for C (fetched via CMake FetchContent)

## Building

```bash
mkdir build && cd build
cmake ..
cmake --build .
```

To build without examples:

```bash
cmake -DCOPILOT_SDK_BUILD_EXAMPLES=OFF ..
```

A top-level build also builds the unit tests (`COPILOT_SDK_BUILD_TESTS`, which run against a fake CLI process). From `c/`:

```bash
cmake -B build && cmake --build build && ctest --test-dir build --output-on-failure
```

[conformance/README.md](conformance/README.md) explains how to run the conformance client against the real Copilot CLI.

## Quick Start

```c
#include "copilot/copilot.h"
#include <stdio.h>
#include <stdlib.h>

int main(void)
{
    /* Create and start client */
    copilot_client_options_t opts = copilot_client_options_default();
    copilot_client_t *client = copilot_client_create(&opts);
    copilot_client_start(client);

    /* Create a session */
    copilot_session_t *session = NULL;
    copilot_client_create_session(client, NULL, &session);

    /* Send a message and wait for the response */
    copilot_message_options_t msg = { .prompt = "What is 2 + 2?" };
    char *response = NULL;
    copilot_error_t err = copilot_session_send_and_wait(session, &msg, 60000, &response);

    if (err == COPILOT_OK && response) {
        printf("Assistant: %s\n", response);
        free(response);
    }

    /* Clean up */
    copilot_session_destroy(session);
    copilot_session_free(session);
    copilot_client_stop(client);
    copilot_client_free(client);
    return 0;
}
```

## Tool Progress, MCP Tool Deferral, and Extension Sources

New in v3.2.0 (parity with the Microsoft Copilot SDK 2.0.3-preview.5). This release also fixes custom tools and permission prompts: protocol 4 CLIs deliver them only as session events, which the SDK now answers (see [Tools](#tools) and [Permission Handling](#permission-handling)). APIs marked experimental follow upstream experimental APIs and may change. The new client and session functions block until the runtime answers; call them from your own thread or from a tool, permission, elicitation or command handler, not from an event handler or another callback that runs on the reader thread (see [Thread Safety](#thread-safety)).

### Tool progress (experimental)

A tool handler can report progress while it runs. The runtime publishes each message as a `tool.execution_progress` session event (`data.toolCallId`, `data.progressMessage`):

```c
static copilot_error_t fetch_handler(const copilot_tool_invocation_t *invocation,
                                     void *user_data, copilot_tool_result_t *out_result)
{
    (void)user_data;
    copilot_tool_invocation_report_progress(invocation, "Downloading the dataset");
    /* ... long-running work ... */
    out_result->text_result_for_llm = "done";
    out_result->result_type = COPILOT_TOOL_RESULT_SUCCESS;
    return COPILOT_OK;
}

static void on_progress(const copilot_session_event_t *event, void *user_data)
{
    (void)user_data;
    printf("%s\n", event->raw_json);  /* the whole event; the message is data.progressMessage */
}

copilot_session_on_type(session, "tool.execution_progress", on_progress, NULL);
```

`copilot_tool_invocation_report_progress()` sends `session.tools.reportProgress {sessionId, requestId, message}` for the call (its `requestId` is also in `invocation->request_id`) and returns without waiting for the runtime. It is best-effort: failures, including runtimes without the method (Copilot CLI 1.0.113 answers `-32601`), are ignored and never fail the tool call, and calls do nothing once the handler has returned, after the session or client disconnects, or for an invocation the SDK did not create. Call it from the handler (or from a thread the handler waits for): like every callback argument, the invocation is valid only until the handler returns.

### MCP tool deferral

`copilot_session_config_t.mcp_servers` (an array of `copilot_mcp_server_config_t`, each keyed by its `name`, with `mcp_servers_count`) configures MCP servers. Their `defer_tools` member (sent as `deferTools` only when non-NULL) chooses whether a server's tools may be deferred behind tool search: `COPILOT_TOOL_DEFER_NEVER` keeps them in the model's initial tool list even when tool search is enabled, `COPILOT_TOOL_DEFER_AUTO` lets the runtime defer them, and NULL uses the runtime default.

```c
const char *github_tools[] = {"*", NULL};
copilot_mcp_server_config_t servers[1] = {0};
servers[0].name = "github";
servers[0].type = COPILOT_MCP_SERVER_STDIO;
servers[0].command = "github-mcp-server";
servers[0].tools = github_tools;
servers[0].tools_count = 1;
servers[0].defer_tools = COPILOT_TOOL_DEFER_NEVER;
config.mcp_servers = servers;
config.mcp_servers_count = 1;
```

### Extension sources and host extension paths

`copilot_session_config_t` (used by create and resume) has two optional root-level options:

- `extension_sources` (`copilot_extension_sources_t`: `user`, `project`, `plugins`, each sent only when its `has_*` flag is set) selects the extension discovery sources; for example `plugins = false` excludes plugin extension processes.
- `extension_paths` (a NULL-terminated array) lists standalone `extension.mjs`, `extension.cjs` or `extension.js` modules trusted by the host. It is sent whenever it is non-NULL, including an empty list (`{NULL}`), which on resume removes previously supplied entries. Relative paths resolve against the session working directory.

Neither option enables extensions or grants trust, warm resumes cannot change source overrides, and both require a runtime that supports them.

```c
copilot_extension_sources_t sources = {0};
sources.plugins = false;
sources.has_plugins = true;
const char *extension_paths[] = {"./tools/extension.mjs", NULL};
config.extension_sources = &sources;
config.extension_paths = extension_paths;
```

### Host policy pre-check (experimental)

`host_policy_pre_check` lets the host approve eligible permission requests (path, read and custom-tool) from its own policy before the Assisted Permissions judge runs. It is client-side only and never sent in the create/resume payload: after the session is created or resumed, the SDK calls `session.permissions.getCapabilities` and, only when the runtime reports `hostPolicyPreCheck: true`, declares the option with `session.permissions.configure`. The runtime then sends `hostPolicy.preCheck` requests, which the SDK routes to your callback:

```c
static copilot_error_t pre_check(const copilot_host_policy_pre_check_request_t *request,
                                 void *user_data,
                                 copilot_host_policy_pre_check_result_t *out_result)
{
    (void)user_data;
    /* out_result is prefilled with COPILOT_HOST_POLICY_DEFER and request->policy_revision */
    if (is_allowed_by_policy(request->permission_request_json)) {
        out_result->decision = COPILOT_HOST_POLICY_APPROVE;
    }
    return COPILOT_OK;
}

copilot_host_policy_pre_check_options_t pre_check_options = {0};
pre_check_options.policy_revision = 3;  /* 0 to 2^53-1 */
pre_check_options.on_request = pre_check;
config.host_policy_pre_check = &pre_check_options;
```

The callback runs on the reader thread and must decide without prompting, side effects or calls into the SDK. `COPILOT_HOST_POLICY_APPROVE` lets the request proceed; `COPILOT_HOST_POLICY_DEFER` hands it to the normal Assisted Permissions flow. Returning an error code answers the runtime with a JSON-RPC error, and a request for a session without a callback gets error `-32600` (`Host policy pre-check owner is unavailable`). Re-supply the option on every resume; unsupported and remote runtimes ignore it. `copilot_session_get_permission_capabilities()` and `copilot_session_configure_permissions()` expose the two underlying RPCs (`params_json` is a `PermissionsConfigureParams` JSON object; the SDK adds the session ID).

### Runtime command catalog (experimental)

```c
copilot_runtime_command_catalog_request_t request = {0};
request.include_unavailable = true;  /* include commands unavailable before session creation */
request.has_include_unavailable = true;
char *catalog_json = NULL;
if (copilot_client_list_commands(client, &request, &catalog_json) == COPILOT_OK) {
    printf("%s\n", catalog_json);  /* {"commands":[{"name":..., "description":..., "kind":...}, ...]} */
    free(catalog_json);
}
```

`copilot_client_list_commands()` calls the server-scoped `commands.list` (not the session-scoped `session.commands.list`) and returns the `CommandList` JSON: `SlashCommandInfo` entries with `name`, `description`, `kind` (runtime built-in, skill-backed or client-owned), `allowDuringAgentExecution` and optional metadata such as `aliases`, `input` and `availableAtSessionStart`. Pass NULL as the request for the runtime defaults; `forge_agent_enabled` / `has_forge_agent_enabled` is also available.

### Context board consolidation prompt (experimental)

`copilot_client_get_context_board_consolidation_prompt(client, &prompt)` returns (in a string you must `free()`) the runtime-owned instructions for an agent that consolidates a session context board (`contextBoard.getConsolidationPrompt`).

### Event `occurredAt`

`copilot_session_event_t.occurred_at` holds the event's optional `occurredAt` timestamp (ISO 8601, NULL when absent). For copies recorded later, such as a sub-agent's event forwarded to its parent, the envelope `timestamp` is when the copy was recorded and `occurred_at` is when the event originally happened. `copilot_session_event_t.agent_id` names the sub-agent that produced an event (NULL for the main agent).

## What's New in v3.1.0

Parity with the Microsoft Copilot SDK 2.0.3-preview.0. The new client functions below call server-scoped RPCs that require **Copilot CLI 1.0.116 or newer**; older CLIs answer with a JSON-RPC method-not-found error, returned as `COPILOT_ERROR_RPC` like any other RPC error. Each call blocks until the runtime answers, and event handlers and server callbacks run on the reader thread, so call these functions from your own thread (or from a tool, permission, elicitation or command handler) rather than from inside those callbacks.

### MCP secret store

Save and delete legacy MCP configuration credentials in the runtime-owned secret store (`mcp.secrets.save`, `mcp.secrets.delete`, `mcp.secrets.deleteServer`). Pass a configuration directory as `config_dir`, or `NULL` for the runtime's default. The secret value is never logged:

```c
copilot_mcp_secrets_save_result_t saved;
if (copilot_client_mcp_secrets_save(client, "my-server-token", token, NULL, &saved) == COPILOT_OK) {
    printf("%s\n", saved.used_keychain ? "Stored in the OS keychain" : "Stored in the file backend");
}

copilot_client_mcp_secrets_delete(client, "my-server-token", NULL);
copilot_client_mcp_secrets_delete_server(client, "my-server", NULL);  /* every legacy credential indexed for the server */
```

### Plugin extension approvals

Persist, list, and revoke user-scoped approvals for installed plugin extensions (`permissions.extensionApprovals.grant`, `.list`, `.revoke`). `copilot_client_extension_approvals_grant()` persists a pending extension permission request before the host answers it normally. The list and revoke functions take an optional `session_id` (or `NULL`) to use an attached session's configuration profile. Free grant and list results with their `*_free()` functions:

```c
copilot_permissions_extension_approvals_grant_result_t grant;
if (copilot_client_extension_approvals_grant(client, session_id, request_id, &grant) == COPILOT_OK &&
    grant.granted && grant.approval) {
    printf("Approved %s\n", grant.approval->extension_name);
}
copilot_permissions_extension_approvals_grant_result_free(&grant);

copilot_permissions_extension_approvals_list_result_t list;
if (copilot_client_extension_approvals_list(client, NULL, &list) == COPILOT_OK) {
    for (size_t i = 0; i < list.count; i++) {
        /* extension_name, plugin_name, capabilities, granted_at, installation_key, installation_label */
        copilot_permissions_extension_approval_t *approval = &list.approvals[i];
        copilot_client_extension_approvals_revoke(client, approval->extension_name,
                                                  approval->installation_key, NULL, NULL);
    }
    copilot_permissions_extension_approvals_list_result_free(&list);
}
```

### Ask-user image attachments

When the runtime accepts images in an answer, `request->image_attachment_constraints` points to the limits (`allowed_mime_types`, a NULL-terminated array with `allowed_mime_types_count` entries, `max_bytes_per_image`, and `max_count`); it is `NULL` otherwise. The request also carries `request_id` and `meta_json` (the opaque `_meta` object as JSON) when the runtime sends them; all of these are valid only during the callback. Answer with `attachments`, a `malloc`'d array of `copilot_user_input_image_attachment_t` (base64 `data`, `mime_type`, optional `description` and `display_name`, all heap strings; the wire `type` is always `"image"`) and set `attachments_count`. The SDK sends attachments only when set and frees the array and its strings. Image-only answers use `answer = strdup("")` and `was_freeform = true`; the runtime enforces the limits:

```c
static copilot_error_t on_user_input(const copilot_user_input_request_t *request, const char *session_id,
                                     void *user_data, copilot_user_input_response_t *out)
{
    (void)session_id;
    (void)user_data;
    out->was_freeform = true;
    if (!request->image_attachment_constraints) {
        out->answer = strdup("No screenshot available");
        return COPILOT_OK;
    }
    out->answer = strdup("");
    out->attachments = calloc(1, sizeof(copilot_user_input_image_attachment_t));
    out->attachments[0].data = read_file_base64("screenshot.png");  /* heap string */
    out->attachments[0].mime_type = strdup("image/png");
    out->attachments[0].display_name = strdup("screenshot.png");
    out->attachments_count = 1;
    return COPILOT_OK;
}

config.on_user_input_request = on_user_input;
```

## What's New in v3.0.0

The SDK now speaks **SDK protocol 4** (the protocol of the Microsoft Copilot SDK 2.0 runtime) and requires **Copilot CLI 1.0.113 or newer**. Older CLIs are rejected by `copilot_client_start()` with `COPILOT_ERROR_PROTOCOL_MISMATCH`.

Existing code keeps working unchanged. You still fill the same flat `copilot_session_config_t` fields; the SDK translates them into the grouped protocol 4 `session.create` / `session.resume` payload internally (for example `streaming` is sent as `events.streaming` and `on_permission_request` as `permissions.request`). A legacy single `provider` is sent as a named provider called `default` with Copilot API models disabled, which preserves the v1 BYOK behavior.

### Named BYOK providers

Register provider connections and model definitions, then select a model as `<provider>/<id>`:

```c
copilot_named_provider_config_t providers[] = {
    { .name = "gateway", .type = "openai", .base_url = "https://models.example.com/v1",
      .api_key_command = "get-model-key" },
};
copilot_provider_model_config_t models[] = {
    { .provider = "gateway", .id = "chat", .wire_model = "org/chat-large", .max_output_tokens = 8192 },
};
copilot_capi_config_t capi = { .enabled = false, .has_enabled = true };

copilot_session_config_t config = copilot_session_config_default();
config.model = "gateway/chat";
config.providers = providers;
config.providers_count = 1;
config.models = models;
config.models_count = 1;
config.default_provider = "gateway";
config.capi = &capi;
```

On resume, set `clear_default_provider = true` (with `default_provider` left NULL) to clear the default provider.

### Idempotent tools and client turn IDs

```c
copilot_tool_t tools[] = {
    { .name = "lookup_order", .description = "Looks up an order", .handler = lookup_order,
      .idempotent = true },  /* safe to retry */
};

copilot_message_options_t msg = { .prompt = "Summarize the diff", .client_turn_id = "turn-42" };
copilot_session_send(session, &msg, NULL);
```

### Client mode

`COPILOT_CLIENT_MODE_CODING_AGENT` (the default, identical to earlier releases) or `COPILOT_CLIENT_MODE_EMPTY`. Empty mode requires `available_tools` on every create and resume, and applies minimal defaults (experimental mode, telemetry, cross-session store, memory, on-demand instructions, repository hooks, and host git operations off; in-memory OAuth and embedding storage) underneath your own values:

```c
copilot_client_options_t opts = copilot_client_options_default();
opts.mode = COPILOT_CLIENT_MODE_EMPTY;
copilot_client_t *client = copilot_client_create(&opts);

const char *available[] = { "view", NULL };
copilot_session_config_t config = copilot_session_config_default();
config.available_tools = available;  /* required in empty mode */
```

### Live shell output

`tool.shell_output` events carry parsed data in `event->shell_output`:

```c
static void on_shell_output(const copilot_session_event_t *event, void *user_data)
{
    (void)user_data;
    const copilot_shell_output_data_t *out = event->shell_output;
    fprintf(stderr, "[%s #%lld] %s", out->stream ? out->stream : COPILOT_SHELL_OUTPUT_STREAM_STDOUT,
            (long long)out->sequence, out->text);
}

copilot_session_on_type(session, COPILOT_EVENT_TOOL_SHELL_OUTPUT, on_shell_output, NULL);
```

### Shell authentication

Answer password and confirmation prompts from commands such as `sudo`, `ssh`, or `git`. The answer goes only to the program that asked:

```c
static copilot_error_t on_shell_auth(const copilot_shell_authentication_request_t *request,
                                     void *user_data,
                                     copilot_shell_authentication_response_t *out)
{
    (void)user_data;
    if (strcmp(request->program, "sudo") != 0) {
        out->action = COPILOT_SHELL_AUTH_CANCEL;
        return COPILOT_OK;
    }
    out->action = COPILOT_SHELL_AUTH_ACCEPT;
    out->value = read_secret(request->prompt);  /* heap string; the SDK wipes and frees it */
    return COPILOT_OK;
}

config.on_shell_authentication_request = on_shell_auth;
```

### Memory store

```c
static copilot_error_t store_memory(const copilot_stored_memory_t *memory, void *user_data)
{
    FILE *log = (FILE *)user_data;
    fprintf(log, "%s: %s (%s)\n", memory->subject, memory->fact, memory->citations);
    return COPILOT_OK;
}

config.on_memory_store = store_memory;
config.memory_store_user_data = memory_log;
```

### Network callbacks

Callbacks are registered with `network.setProvider` when the client starts. The SDK never logs tokens or passwords:

```c
static char *resolve_proxy(const char *url, void *user_data)
{
    (void)url;
    (void)user_data;
    return strdup("PROXY proxy.corp.example:8080; DIRECT");  /* the SDK frees it */
}

copilot_network_options_t network = {
    .scope = COPILOT_NETWORK_SCOPE_CONNECTION,
    .resolve_proxy = resolve_proxy,
};
copilot_client_options_t opts = copilot_client_options_default();
opts.network = &network;
```

`authenticate_negotiate` (Kerberos SPNEGO tokens) and `authenticate_basic` (proxy Basic credentials) work the same way.

### Policy Helper failures and permission mode refusals

```c
if (copilot_client_create_session(client, &config, &session) != COPILOT_OK) {
    copilot_policy_helper_failure_t failure;
    if (copilot_client_get_last_policy_helper_failure(client, &failure)) {
        fprintf(stderr, "Policy Helper (%s): %s\n", failure.category, failure.message);
        copilot_policy_helper_failure_free(&failure);
    }
}

copilot_permission_mode_result_t result;
if (copilot_session_set_permission_mode(session, COPILOT_PERMISSION_MODE_ALLOW_ALL, &result) == COPILOT_OK &&
    !result.success && result.reason &&
    strcmp(result.reason, COPILOT_PERMISSION_MODE_REASON_MANAGED_POLICY) == 0) {
    fprintf(stderr, "Managed policy keeps the permission mode at %s\n", result.mode);
}
copilot_permission_mode_result_free(&result);
```

`copilot_policy_helper_failure_parse()` reads the same structure from the JSON returned by `copilot_session_get_managed_settings()`. Set `config.permission_mode` to request a mode when the session is created.

### Resume without side effects

```c
copilot_session_config_t resume = copilot_session_config_default();
resume.suppress_resume_event = true;
resume.has_suppress_resume_event = true;
resume.allow_transcript_recovery = true;
resume.has_allow_transcript_recovery = true;
copilot_client_resume_session(client, session_id, &resume, &session);
```

### Also included (upstream v2.6.0 parity)

```c
/* Client identity on the connect handshake */
copilot_client_info_t info = { .application_name = "my-editor", .application_version = "1.2.0" };
opts.client_info = &info;

/* GitHub token provider (gitHubToken.getToken); mutually exclusive with config.github_token */
static copilot_error_t provide_github_token(const copilot_github_token_provider_args_t *args,
                                            void *user_data, copilot_github_token_result_t *out)
{
    (void)user_data;
    out->kind = COPILOT_GITHUB_TOKEN_RESULT_TOKEN;
    out->access_token = fetch_token_for_host(args->host);  /* heap string; the SDK frees it */
    out->expires_in = 3600;
    return COPILOT_OK;
}
config.github_token_provider = provide_github_token;

/* Session options */
config.ask_user_variant = COPILOT_ASK_USER_VARIANT_ELICITATION;
config.feature_flags_json = "{\"newPlanner\":true}";
const char *allowed[] = { "claude-sonnet-4.5", NULL };
config.allowed_models = allowed;
config.auth_client_id_metadata_url = "https://example.com/oauth/client-metadata.json";
const char *agent_dirs[] = { "./agents", NULL };
const char *hook_dirs[] = { "./hooks", NULL };
config.agent_directories = agent_dirs;
config.hook_directories = hook_dirs;
config.trust_working_directory = COPILOT_TRUST_WORKING_DIRECTORY_SESSION;  /* create only */
config.max_output_tokens = 4096;
config.has_max_output_tokens = true;
copilot_sandbox_config_t sandbox = { .enabled = true, .allow_bypass = true, .has_allow_bypass = true };
config.sandbox_config = &sandbox;
copilot_image_generation_config_t images = { .save_to_disk = true, .has_save_to_disk = true };
config.image_generation = &images;
copilot_autopilot_options_t autopilot = { .continuation_enabled = true, .has_continuation_enabled = true,
                                          .max_continues = 3, .has_max_continues = true };
config.autopilot = &autopilot;
copilot_provider_config_t provider = { .base_url = "https://models.example.com/v1",
                                       .api_key_command = "get-model-key" };

/* Sub-agent lifecycle hooks arrive through on_hook with COPILOT_HOOK_SUBAGENT_START / _STOP */

/* Message source and structured output */
copilot_message_options_t msg = { .prompt = "List three colors", .source = COPILOT_MESSAGE_SOURCE_SYSTEM };
char *json = NULL;
copilot_session_send_and_wait_structured(session, &msg,
    "{\"type\":\"array\",\"items\":{\"type\":\"string\"}}", 60000, &json);

/* Session and client RPCs */
copilot_session_set_auto_tier(session, COPILOT_AUTO_TIER_FAST, NULL);  /* session.model.switchAutoTier */
copilot_session_recheck_policy_helper(session, NULL);
copilot_client_clear_managed_settings_cache(client);
copilot_session_destroy(session);  /* session.detach: the session can be resumed later */
```

### Known limitations

* The runtime-supervised AHP host (`startAhpHost` and the `ahp.*` / `host.*` RPC families) is not implemented. It is an experimental upstream surface that depends on the runtime's in-process hosting library.
* In-process native runtime hosting is not the default connection. The C SDK keeps spawning the CLI over stdio.
* Server requests (user input, hooks, exit plan mode, GitHub token, shell authentication, memory store, network and host policy pre-check callbacks) run synchronously on the SDK's reader thread, so they must not call SDK functions that wait for a response. A `shellAuthentication.cancel` therefore always arrives after its request was answered, and the SDK acknowledges it without further action.

## Architecture

```
copilot_client_create()
    |
copilot_client_start()
    |-- Spawns CLI process with --headless --no-auto-update --log-level info --stdio
    |-- Creates JSON-RPC 2.0 connection over stdin/stdout pipes
    |-- Starts background reader thread for incoming messages
    |-- Verifies protocol version via ping
    |
copilot_client_create_session()
    |-- Sends session.create RPC request
    |-- Returns opaque session handle
    |
copilot_session_send() / copilot_session_send_and_wait()
    |-- Sends session.send RPC request
    |-- Events delivered via registered callbacks
    |-- Tool, permission, elicitation, command and MCP OAuth request events
    |   answered from handlers running on their own threads
    |-- send_and_wait blocks on pthread_cond_wait until session.idle
    |
copilot_session_destroy() + copilot_session_free()
copilot_client_stop() + copilot_client_free()
```

## API Reference

### Client

| Function | Description |
|----------|-------------|
| `copilot_client_options_default()` | Returns default client options |
| `copilot_client_create(opts)` | Creates a new client |
| `copilot_client_start(client)` | Starts CLI server and connects |
| `copilot_client_stop(client)` | Stops client and kills CLI process |
| `copilot_client_free(client)` | Frees client memory |
| `copilot_client_get_state(client)` | Returns connection state |
| `copilot_client_ping(client, msg, out)` | Pings server |
| `copilot_client_list_models(client, out)` | Lists available models |
| `copilot_client_list_sessions(client, out)` | Lists server sessions |
| `copilot_client_delete_session(client, id)` | Deletes a session |
| `copilot_client_create_session(client, cfg, out)` | Creates a session |
| `copilot_client_resume_session(client, id, cfg, out)` | Resumes a session |
| `copilot_client_clear_managed_settings_cache(client)` | Clears the managed-settings cache |
| `copilot_client_mcp_secrets_save(client, id, value, dir, out)` | Saves an MCP credential (`mcp.secrets.save`) |
| `copilot_client_mcp_secrets_delete(client, id, dir)` | Deletes an MCP credential |
| `copilot_client_mcp_secrets_delete_server(client, server, dir)` | Deletes the MCP credentials indexed for a server |
| `copilot_client_extension_approvals_grant(client, sid, rid, out)` | Persists a pending plugin extension approval |
| `copilot_client_extension_approvals_list(client, sid, out)` | Lists plugin extension approvals |
| `copilot_client_extension_approvals_revoke(client, name, key, sid, out)` | Revokes a plugin extension approval |
| `copilot_client_get_last_policy_helper_failure(client, out)` | Policy Helper failure of the last failed create/resume |
| `copilot_policy_helper_failure_parse(json, out)` | Parses a Policy Helper failure from JSON |
| `copilot_client_list_commands(client, request, out)` | Runtime command catalog (`commands.list`, experimental) |
| `copilot_client_get_context_board_consolidation_prompt(client, out)` | Context board consolidation prompt (experimental) |

### Session

| Function | Description |
|----------|-------------|
| `copilot_session_get_id(session)` | Returns session ID |
| `copilot_session_get_workspace_path(session)` | Returns workspace path |
| `copilot_session_send(session, opts, out_mid)` | Sends a message (async) |
| `copilot_session_send_and_wait(session, opts, timeout, out)` | Sends and waits for idle |
| `copilot_session_on(session, handler, data)` | Registers event handler |
| `copilot_session_on_type(session, type, handler, data)` | Registers typed event handler |
| `copilot_session_off(session, handler_id)` | Unregisters event handler |
| `copilot_session_destroy(session)` | Releases the session server-side (`session.detach`) |
| `copilot_session_free(session)` | Frees session memory |
| `copilot_session_abort(session)` | Aborts current processing |
| `copilot_session_set_auto_tier(session, tier, out)` | Switches the Auto routing tier |
| `copilot_session_set_permission_mode(session, mode, out)` | Requests a permission mode |
| `copilot_session_recheck_policy_helper(session, out)` | Re-runs the managed-settings Policy Helper |
| `copilot_session_get_permission_capabilities(session, out)` | Permission capabilities (`session.permissions.getCapabilities`) |
| `copilot_session_configure_permissions(session, params, out)` | Applies a permission policy patch (`session.permissions.configure`) |
| `copilot_tool_invocation_report_progress(invocation, msg)` | Reports tool progress from a tool handler (experimental) |

### Tools

Define tools that the Copilot assistant can invoke:

```c
static copilot_error_t my_tool_handler(
    const copilot_tool_invocation_t *invocation,
    void *user_data,
    copilot_tool_result_t *out_result)
{
    /* Parse invocation->arguments_json, do work, fill out_result */
    out_result->text_result_for_llm = "Result text";
    out_result->result_type = COPILOT_TOOL_RESULT_SUCCESS;
    return COPILOT_OK;
}

copilot_tool_t tools[] = {
    {
        .name = "my_tool",
        .description = "Does something useful",
        .parameters_json = "{\"type\":\"object\",\"properties\":{}}",
        .handler = my_tool_handler,
        .user_data = NULL,
    },
};

copilot_session_config_t config = copilot_session_config_default();
config.tools = tools;
config.tools_count = 1;
```

The CLI announces a call with the `external_tool.requested` session event. The session runs the handler on its own thread (so it may block and may call other SDK functions) and answers with `session.tools.handlePendingToolCall`. Returning an error code, or no `text_result_for_llm`, answers the call with an error (the result's `error` text when set). Tools are declared with `hasHandler` set from `handler`, and a session answers only the tools it registered, so a tool declared without a handler is left to another client. `invocation->request_id` identifies the pending call, and `copilot_tool_invocation_report_progress()` reports progress (see [Tool progress](#tool-progress-experimental)). The invocation and its strings are valid only until the handler returns.

### Permission Handling

The CLI announces permission prompts with the `permission.requested` session event; the session runs the handler on its own thread and answers with `session.permissions.handlePendingPermissionRequest`:

```c
static copilot_error_t on_permission(
    const copilot_permission_request_t *request,
    const char *session_id,
    void *user_data,
    copilot_permission_result_t *out_result)
{
    /* Decide based on request->kind: "shell", "write", "read", "custom-tool", etc. */
    if (strcmp(request->kind, "read") == 0 || strcmp(request->kind, "custom-tool") == 0) {
        out_result->kind = COPILOT_PERMISSION_APPROVE_ONCE;
    } else {
        out_result->kind = COPILOT_PERMISSION_REJECT;
        out_result->feedback = "Not allowed here";
    }
    return COPILOT_OK;
}

config.on_permission_request = on_permission;
```

Decision kinds: `COPILOT_PERMISSION_APPROVE_ONCE`, `COPILOT_PERMISSION_APPROVE_FOR_SESSION`, `COPILOT_PERMISSION_APPROVE_FOR_LOCATION`, `COPILOT_PERMISSION_REJECT` (with optional `feedback`), `COPILOT_PERMISSION_USER_NOT_AVAILABLE`, and `COPILOT_PERMISSION_NO_RESULT` (do not answer, for example when another client owns the decision). The legacy values remain accepted as aliases: `COPILOT_PERMISSION_APPROVED` is sent as `approve-once` and `COPILOT_PERMISSION_DENIED_BY_RULES`, `COPILOT_PERMISSION_DENIED_NO_RULE` and `COPILOT_PERMISSION_DENIED_BY_USER` as `reject`. A handler that returns an error code answers `user-not-available`. `request->request_id` and `request->prompt_request_json` carry the event's request ID and user-facing gate; requests already resolved by a hook (`resolvedByHook`) never reach the handler.

### Elicitation and Slash Commands

```c
static copilot_elicitation_result_t on_elicitation(const copilot_elicitation_context_t *ctx,
                                                   void *user_data)
{
    (void)user_data;
    /* ctx->message, ctx->requested_schema_json, ctx->mode, ctx->request_id, ctx->meta_json */
    copilot_elicitation_result_t result = { .action = "accept", .content_json = "{\"name\":\"Mona\"}" };
    return result;
}

static void on_deploy(const copilot_command_context_t *ctx, void *user_data)
{
    (void)user_data;
    printf("deploying %s\n", ctx->args);
}

copilot_command_definition_t commands[] = {
    { .name = "deploy", .description = "Deploy the app", .handler = on_deploy },
};
config.on_elicitation_request = on_elicitation;
config.commands = commands;
config.commands_count = 1;
```

Setting `on_elicitation_request` sends `interaction.requestElicitation`; the session answers `elicitation.requested` with `session.ui.handlePendingElicitation` (`action`, `content` and `_meta` from `meta_json`), and a NULL or empty action, or unparsable JSON, answers `cancel`. `commands` are declared under `interaction.commands`; each `command.execute` event is answered with `session.commands.handlePendingCommand`, with the error `Unknown command: <name>` when no handler matches. Both handlers run on their own threads.

### Event Handling

```c
static void on_event(const copilot_session_event_t *event, void *user_data)
{
    if (strcmp(event->type, "assistant.message") == 0) {
        printf("Assistant: %s\n", event->content);
    }
}

int handler_id = copilot_session_on(session, on_event, NULL);
/* ... */
copilot_session_off(session, handler_id);
```

### Streaming

Enable streaming to receive incremental content deltas:

```c
copilot_session_config_t config = copilot_session_config_default();
config.streaming = true;

/* In your event handler: */
if (strcmp(event->type, "assistant.message_delta") == 0) {
    printf("%s", event->delta_content);  /* Print incrementally */
    fflush(stdout);
}
```

### Session Idle Timeout

Configure automatic session cleanup after a period of inactivity:

```c
copilot_client_options_t opts = copilot_client_options_default();
opts.session_idle_timeout_seconds = 300;
```

### SessionFs (Persistent Session Filesystem)

SessionFs provides a virtual filesystem scoped to each session, enabling persistent state across compaction boundaries and session resumes.

```c
copilot_client_options_t opts = copilot_client_options_default();
opts.session_fs.initial_cwd = "/repo";
opts.session_fs.session_state_path = "/state";
opts.session_fs.conventions = "posix";
```

### Session Metadata

Retrieve metadata about a session (model, creation time, status):

```c
copilot_session_metadata_t *meta = copilot_get_session_metadata(client, "session-123");
```

### Skills and Sub-Agent Orchestration

Register skill directories and control sub-agent behavior:

```c
copilot_session_config_t config = copilot_session_config_default();
const char *skills[] = {"./skills"};
config.skill_directories = skills;
config.skill_directory_count = 1;
const char *disabled[] = {"test-skill"};
config.disabled_skills = disabled;
config.disabled_skill_count = 1;
config.include_sub_agent_streaming_events = true;
```

- `skill_directories` - array of directories containing skill definitions to register with the session
- `disabled_skills` - array of skill names to explicitly disable
- `include_sub_agent_streaming_events` - when true, surfaces streaming events from sub-agents in the event stream

### Custom Provider (BYOK)

```c
copilot_provider_config_t provider = {
    .type = "openai",
    .base_url = "http://localhost:11434/v1",
    .api_key = NULL,  /* Ollama doesn't need a key */
};

copilot_session_config_t config = copilot_session_config_default();
config.model = "llama3";
config.provider = &provider;
```

## Protocol

The SDK communicates with the Copilot CLI server using:

- **Transport**: stdin/stdout pipes (stdio mode)
- **Protocol**: JSON-RPC 2.0
- **Framing**: Content-Length headers (same as LSP)
- **Threading**: Background pthread for reading incoming messages

### Message Flow

```
SDK                             CLI Server
 |                                   |
 |--- session.create --------------->|
 |<-- {sessionId} ------------------|
 |                                   |
 |--- session.send ----------------->|
 |<-- {messageId} ------------------|
 |                                   |
 |<-- session.event (tool.executing)|
 |<-- session.event (external_tool.requested)|
 |--- session.tools.handlePendingToolCall -->|
 |<-- {success} --------------------|
 |<-- session.event (tool.executed) |
 |<-- session.event (assistant.message)|
 |<-- session.event (session.idle)  |
 |                                   |
 |--- session.detach --------------->|
```

## Memory Management

The SDK uses a create/destroy/free pattern:

- `*_create()` allocates and initializes
- `*_destroy()` releases server-side resources
- `*_free()` releases client-side memory
- Always call `destroy` before `free`
- Strings returned via output parameters must be freed with `free()`
- List results (models, sessions) must be freed with their respective `*_free()` functions
- Extension approval grant and list results must be freed with `copilot_permissions_extension_approvals_grant_result_free()` and `copilot_permissions_extension_approvals_list_result_free()`

## Thread Safety

- The JSON-RPC client uses a background reader thread (pthread)
- Event handlers are called from the reader thread context; do not call SDK functions that wait for a response (such as `copilot_session_send_and_wait`) from them
- `send_and_wait` uses pthread_cond_wait for blocking synchronization
- The session and client structures use mutexes for handler registration
- Tool, permission, elicitation, command and MCP OAuth handlers each run on their own detached thread, so they may block and may call other SDK functions; make them thread-safe
- Server request callbacks (user input, hooks, exit plan mode, GitHub token, shell authentication, memory store, network, host policy pre-check) are called synchronously from the reader thread; avoid blocking for extended periods and do not call SDK functions that wait for a response from them

## Error Handling

All functions that can fail return `copilot_error_t`. Use `copilot_error_string()` for human-readable descriptions:

```c
copilot_error_t err = copilot_client_start(client);
if (err != COPILOT_OK) {
    fprintf(stderr, "Error: %s\n", copilot_error_string(err));
}
```

## Image Generation

Request image responses using `response_format` and `image_options`:

```c
copilot_image_options_t img_opts = { .size = "1024x1024", .quality = "hd", .style = "natural" };
copilot_message_options_t opts = {
    .prompt = "Generate a sunset over mountains",
    .response_format = COPILOT_RESPONSE_FORMAT_IMAGE,
    .image_options = &img_opts,
};
copilot_session_send_and_wait(session, &opts, 60000, &content);
```

## Recent Features (v2.4–v2.5)

The SDK tracks upstream `@github/copilot-sdk` v2.4–v2.5. Unless noted, fields live on `copilot_session_config_t`; boolean options pair with a `has_*` flag so a zero-initialized config stays unset.

### v2.5.0

- **Reasoning effort** — `config.reasoning_effort` (`"low"`/`"medium"`/`"high"`/`"xhigh"`).
- **Session rewind** — `config.rewind_enabled` (+ `has_rewind_enabled`).
- **Additional directories** — `config.additional_directories` (NULL-terminated).
- **Content exclusion** — `config.content_exclusion` (+ `has_content_exclusion`).
- **Tool search** — `config.tool_search_json`.
- **Disabled MCP servers** — `config.disabled_mcp_servers` (NULL-terminated).
- **GitHub MCP tool config** — `config.github_mcp_tool_config_json`.
- **Canvas provider** — `config.canvas_provider_json`.
- **Custom agents local-only** — `config.custom_agents_local_only`.
- **Experimental mode** — `config.experimental_mode`.
- **Agent factory args schema** — `config.args_schema_json`.
- **Permission decision context** — `decision_context_json` on the permission result.
- **Built-in plugin directories** — `copilot_client_options_t::builtin_plugin_directories`.
- **In-process FFI transport** — `copilot_client_options_t::in_process`.

### v2.4.0

- **BYOK bearer token provider** — `copilot_client_options_t::bearer_token_provider` (`copilot_bearer_token_provider_fn`).
- **MCP OAuth token handler** — `config.on_mcp_auth_request` (`copilot_mcp_auth_handler_fn`).
- **HTTP request handler** — `copilot_client_options_t::request_handler` (`copilot_request_handler_fn`).
- **Session citations** — `config.enable_citations`.
- **Excluded built-in agents** — `config.excluded_builtin_agents`.
- **Session spending limits** — `config.session_limits` (`copilot_session_limits_config_t::max_ai_credits`).
- **Session memory** — `config.memory` (`copilot_memory_config_t`).
- **OTLP telemetry protocol** — `config.otlp_protocol`.
- **WebSocket transport** — `config.enable_web_socket_responses`.
- **Experiment assignments** — `config.exp_assignments_json`.
- **Per-message agent mode** — `copilot_message_options_t::agent_mode` and `display_prompt`.
- **Hook identifiers** — `COPILOT_HOOK_POST_TOOL_USE`, `COPILOT_HOOK_PRE_MCP_TOOL_CALL`, `COPILOT_HOOK_USER_PROMPT_TRANSFORMED`.
- **Tool defer loading** — `COPILOT_TOOL_DEFER_AUTO` / `COPILOT_TOOL_DEFER_NEVER`.
- **GitHub attachments** — `COPILOT_GITHUB_COMMIT` / `COPILOT_GITHUB_REPOSITORY`.

Configure reasoning effort, rewind, extra directories, content exclusion, and tool search:

```c
copilot_session_config_t config = copilot_session_config_default();
config.reasoning_effort = "high";
config.rewind_enabled = true;
config.has_rewind_enabled = true;
const char *dirs[] = { "../shared", "/data/corpus", NULL };
config.additional_directories = dirs;
config.content_exclusion = true;
config.has_content_exclusion = true;
config.tool_search_json = "{\"enabled\":true}";
```

Supply bring-your-own-key bearer tokens, minted per session:

```c
static char *provide_token(const copilot_provider_token_args_t *args, void *user_data)
{
    (void)user_data;
    return mint_token_for(args->session_id);  /* newly-allocated; the SDK frees it */
}

copilot_client_options_t opts = copilot_client_options_default();
opts.bearer_token_provider = provide_token;
```

Cap spend and turn on citations:

```c
copilot_session_limits_config_t limits = { .max_ai_credits = 5.0, .has_max_ai_credits = true };
copilot_session_config_t config = copilot_session_config_default();
config.session_limits = &limits;
config.enable_citations = true;
config.has_enable_citations = true;
```

Choose an agent mode and display prompt for a single turn:

```c
copilot_message_options_t opts = {
    .prompt = "Refactor the auth module",
    .agent_mode = "plan",
    .display_prompt = "Refactor auth (planning)",
};
```

## License

See the [LICENSE](../LICENSE) file in the repository root.
