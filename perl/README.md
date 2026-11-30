# GitHub Copilot Supercharged Perl SDK

Perl SDK for the GitHub Copilot CLI. Communicates with the Copilot CLI server
via JSON-RPC 2.0 over stdio, following the same patterns as all other SDKs
in this repository (see the [full list of 40 supported languages](../README.md#available-sdks)).

## Requirements

- Perl 5.20 or later
- [GitHub Copilot CLI](https://github.com/github/copilot) installed and authenticated
- CPAN modules: `Moo`, `Types::Standard` (from Type::Tiny), `JSON::PP`, `File::Which`, `Thread::Queue`

## Installation

The distribution (`GitHub-Copilot`) is not on CPAN yet, so install it from a clone of this repository:

```bash
git clone https://github.com/jeremiahjordanisaacson/copilot-sdk-supercharged.git
cd copilot-sdk-supercharged/perl

# Install the dependencies declared in Makefile.PL (add --notest to skip their test suites)
cpanm --installdeps .

perl Makefile.PL
make
make test
make install
```

## Quick Start

```perl
use GitHub::Copilot::Client;
use GitHub::Copilot::Types;

# Create and start the client
my $client = GitHub::Copilot::Client->new();
$client->start();

# Create a session
my $session = $client->create_session();

# Subscribe to events
$session->on(sub {
    my ($event) = @_;
    if ($event->type eq 'assistant.message') {
        print "Assistant: " . $event->data->{content} . "\n";
    }
});

# Send a message and wait for the response
my $response = $session->send_and_wait(
    { prompt => 'What is 2+2?' },
);

# Clean up
$session->destroy();
$client->stop();
```

## Tool Progress, MCP Tool Deferral, and Extension Sources

Custom tools, permission prompts, elicitations and slash commands reach the client as protocol 4 session events (`external_tool.requested`, `permission.requested`, `elicitation.requested`, `command.execute`); the SDK runs your handler and answers with the matching session RPC. Tool handlers receive the `GitHub::Copilot::Types::ToolInvocation` with `sessionId`, `toolCallId`, `toolName`, `arguments`, `requestId`, `traceparent` and `tracestate`. A handler that dies answers the call with the error message.

### Tool progress (experimental)

Call `$invocation->report_progress($message)` from a tool handler to show progress while it runs. The runtime turns each report into a `tool.execution_progress` session event (`data->{toolCallId}`, `data->{progressMessage}`). Reporting is best-effort: failures, including runtimes without `session.tools.reportProgress` (Copilot CLI 1.0.113 answers method-not-found), are ignored and never fail the tool, and calls made after the handler returned or the session was destroyed do nothing.

```perl
my $tool = define_tool(
    name        => 'index_repository',
    description => 'Index the repository',
    parameters  => { type => 'object', properties => {} },
    handler     => sub {
        my ($args, $invocation) = @_;
        $invocation->report_progress('scanning files');
        my $count = index_files();
        $invocation->report_progress("indexed $count files");
        return "Indexed $count files";
    },
);

$session->on(sub {
    my ($event) = @_;
    print 'progress: ' . $event->data->{progressMessage} . "\n" if $event->type eq 'tool.execution_progress';
});
```

### MCP tool deferral

`GitHub::Copilot::Types::MCPLocalServerConfig` and `MCPRemoteServerConfig` accept `defer_tools` (sent as `deferTools`): `'never'` keeps the server's tools in the model's initial tool list even when tool search is enabled, `'auto'` lets the runtime defer them behind tool search, and leaving it unset uses the runtime default. `GitHub::Copilot::Types::ToolDefer::NEVER` and `::AUTO` hold the values. Plain hashref server configs take the wire key `deferTools`.

```perl
mcp_servers => {
    github => GitHub::Copilot::Types::MCPRemoteServerConfig->new(
        type => 'http', url => 'https://api.githubcopilot.com/mcp/', defer_tools => 'never',
    ),
},
```

### Extension sources and host extension paths

`SessionConfig` accepts `extension_sources` (a hashref with optional booleans `user`, `project` and `plugins`; only the keys you set are sent) to select extension discovery sources, for example `{ plugins => 0 }` excludes plugin extension processes, and `extension_paths` (an arrayref of standalone `extension.mjs` / `extension.cjs` / `extension.js` modules trusted by the host). `extension_paths` is sent whenever you supply it, including `[]`: on resume an empty arrayref removes previously supplied entries. Neither option enables extensions or grants trust; relative paths resolve against the session working directory; warm resumes cannot change source overrides; both require a supporting runtime.

```perl
my $session = $client->create_session(
    GitHub::Copilot::Types::SessionConfig->new(
        extension_sources => { plugins => 0 },
        extension_paths   => ['tools/extension.mjs'],
    ),
);
```

### Host policy pre-check (experimental)

`host_policy_pre_check` (a `GitHub::Copilot::Types::HostPolicyPreCheckOptions` or a hashref with `policy_revision` and `on_request`) lets the host settle eligible path, read and custom-tool permission requests before the Assisted Permissions judge runs. It is never sent in the session payload: after `session.create` / `session.resume` the SDK calls `session.permissions.getCapabilities` and, only when the runtime reports `hostPolicyPreCheck`, `session.permissions.configure`. The callback receives a `GitHub::Copilot::Types::HostPolicyPreCheckRequest` (`request_id`, `permission_request`, `prompt_request`, `agent_mode`, `policy_revision`) and returns `'approve'` (the request proceeds) or `'defer'` (the normal Assisted Permissions flow handles it), or `{ decision => ..., policyRevision => ... }` (`GitHub::Copilot::Types::HostPolicyPreCheckDecision` holds the values; `policyRevision` defaults to `policy_revision`). It must decide without prompting or side effects. Re-supply the option on resume; unsupported and remote runtimes ignore it. `$session->get_permission_capabilities` and `$session->configure_permissions(\%params)` expose the two session RPCs directly.

```perl
host_policy_pre_check => {
    policy_revision => 3,
    on_request      => sub {
        my ($request) = @_;
        return $request->permission_request->{kind} eq 'read' ? 'approve' : 'defer';
    },
},
```

### Runtime command catalog (experimental)

`$client->list_commands(include_unavailable => 1)` lists the runtime's built-in slash commands without a session (`commands.list`). By default commands that need session state, authentication or a synced session are omitted; `include_unavailable` also returns them with their argument grammar (`forge_agent_enabled` is the other optional flag). The result is `{ commands => [ { name, description, kind, allowDuringAgentExecution, aliases, input, ... } ] }`. This server-scoped catalog is separate from a session's command list.

### Context board consolidation prompt (experimental)

`$client->get_context_board_consolidation_prompt` returns `{ prompt => ... }`, the runtime-owned instructions for an agent that consolidates a session context board (`contextBoard.getConsolidationPrompt`). Older runtimes answer method-not-found, raised as a `GitHub::Copilot::JsonRpcError`.

### Event `occurredAt`

`GitHub::Copilot::Types::SessionEvent` exposes `occurred_at` (the envelope's `occurredAt`, ISO 8601) next to `id`, `timestamp`, `parent_id`, `agent_id` and `ephemeral`. For copies of events recorded later, such as a sub-agent's event forwarded to its parent, `timestamp` is when the copy was recorded and `occurred_at` is when the event originally happened; it is `undef` otherwise.

### Slash commands, elicitation and MCP OAuth

```perl
my $session = $client->create_session(
    GitHub::Copilot::Types::SessionConfig->new(
        # Declared in interaction.commands; a command.execute event runs the handler
        commands => [
            GitHub::Copilot::Types::CommandDefinition->new(
                name        => 'deploy',
                description => 'Deploy the current project',
                handler     => sub {
                    my ($ctx) = @_;   # CommandContext: session_id, command, command_name, args
                    deploy($ctx->args);
                },
            ),
        ],
        # Declares requestElicitation; answers elicitation.requested events
        on_elicitation_request => sub {
            my ($ctx) = @_;   # ElicitationContext: message, requested_schema, mode, request_id, ...
            return GitHub::Copilot::Types::ElicitationResult->new(
                action  => 'accept',            # 'accept', 'decline' or 'cancel'
                content => { environment => 'staging' },
            );
        },
        # Answers mcp.oauth_required events with an access token (or { kind => 'cancelled' })
        on_mcp_auth_request => sub {
            my ($request, $ctx) = @_;           # serverName, serverUrl, reason, ...
            return { accessToken => fetch_token($request->{serverUrl}), expiresIn => 3600 };
        },
    ),
);
```

A command handler that dies answers with its error, and a command without a handler answers `Unknown command: <name>`. An elicitation handler that dies answers `cancel`; an MCP OAuth handler that dies answers `cancelled`.

## What's New in v3.1.0

Parity with the Microsoft Copilot SDK 2.0.3-preview.0. The new client methods below call server-scoped RPCs that require **Copilot CLI 1.0.116 or newer**; older CLIs answer with a JSON-RPC method-not-found error, raised as a `GitHub::Copilot::JsonRpcError` like any other RPC error.

### MCP secret store

Save and delete legacy MCP configuration credentials in the runtime-owned secret store. The secret value is never logged.

```perl
my $result = $client->mcp_secrets_save('my-server-token', $ENV{MY_SERVER_TOKEN});  # optional config_dir => $dir
print $result->used_keychain ? "Stored in the OS keychain\n" : "Stored in the file backend\n";

$client->mcp_secrets_delete('my-server-token');
$client->mcp_secrets_delete_server('my-server');  # every legacy credential indexed for the server
```

### Plugin extension approvals

Persist, list and revoke user-scoped approvals for installed plugin extensions. `extension_approvals_list` and `extension_approvals_revoke` take an optional `session_id => $id` to use an attached session's configuration profile.

```perl
# Persist a pending extension permission request before answering it normally
my $grant = $client->extension_approvals_grant($session->session_id, $request_id);
print 'Approved ' . $grant->approval->extension_name . "\n" if $grant->granted;

for my $approval (@{ $client->extension_approvals_list->approvals }) {
    # extension_name, plugin_name, capabilities, granted_at, installation_key, installation_label
    $client->extension_approvals_revoke($approval->extension_name, $approval->installation_key);
}
```

### Ask-user image attachments

When the runtime accepts images in an answer, the user input request carries `image_attachment_constraints` (a `GitHub::Copilot::Types::UserInputImageAttachmentConstraints` with `allowed_mime_types`, `max_bytes_per_image` and `max_count`); it is `undef` otherwise. The request also exposes `request_id` and `meta` (the opaque `_meta` hashref) when sent. Answer with `attachments`, an arrayref of `GitHub::Copilot::Types::UserInputImageAttachment` (base64 `data`, `mime_type`, optional `description` and `display_name`; the wire `type` is always `image`). Image-only answers use `answer => ''` and `wasFreeform => 1`; the runtime enforces the limits.

```perl
use MIME::Base64 qw(encode_base64);

my $session = $client->create_session(
    GitHub::Copilot::Types::SessionConfig->new(
        on_user_input_request => sub {
            my ($request, $ctx) = @_;
            my $constraints = $request->image_attachment_constraints;
            if ($constraints && grep { $_ eq 'image/png' } @{ $constraints->allowed_mime_types }) {
                my $image = GitHub::Copilot::Types::UserInputImageAttachment->new(
                    data         => encode_base64(read_file_bytes('screenshot.png'), ''),
                    mime_type    => 'image/png',
                    display_name => 'screenshot.png',
                );
                return { answer => '', wasFreeform => 1, attachments => [$image] };
            }
            return { answer => 'No screenshot available', wasFreeform => 1 };
        },
    ),
);
```

## What's New in v3.0.0

This release speaks **SDK protocol v4**, the protocol of the Microsoft Copilot SDK 2.0 runtime. It requires **Copilot CLI 1.0.113 or newer**; older CLIs are rejected by `start()` with an `SDK protocol version mismatch` error.

Existing options keep working: you keep passing the same `SessionConfig` attributes, and the SDK translates them into the grouped v4 wire payload (for example `streaming` becomes `events.streaming` and `on_permission_request` becomes `permissions.request`). A legacy single `provider` (BYOK) is translated into a named `default` provider with Copilot API models disabled, matching v1 behavior.

### Named BYOK providers

```perl
my $gateway = GitHub::Copilot::Types::NamedProviderConfig->new(
    name            => 'gateway',
    type            => 'openai',
    base_url        => 'https://models.example.com/v1',
    api_key_command => 'print-model-key',
);

my $session = $client->create_session(
    GitHub::Copilot::Types::SessionConfig->new(
        model     => 'gateway/chat',
        providers => [$gateway],
        models    => [
            GitHub::Copilot::Types::ProviderModelConfig->new(
                provider => 'gateway', id => 'chat', model_id => 'gpt-4o', max_output_tokens => 4096,
            ),
        ],
        capi => GitHub::Copilot::Types::CapiConfig->new(enabled => 0),  # BYOK-only catalog
    ),
);

# Clear the default provider on resume by passing default_provider => undef explicitly
$client->resume_session($session->session_id,
    GitHub::Copilot::Types::SessionConfig->new(
        model            => 'gpt-5.4',
        capi             => { enabled => 1 },
        default_provider => undef,
    ),
);
```

### Idempotent tools

```perl
my $tool = define_tool(
    name        => 'lookup_order',
    description => 'Look up an order',
    idempotent  => 1,
    handler     => sub { my ($args) = @_; return "Order $args->{id} shipped"; },
);
```

### Client turn IDs

```perl
$session->send_and_wait({ prompt => 'Summarize the diff', client_turn_id => 'turn-42' });
```

### Client mode

`mode => 'coding-agent'` (the default) keeps today's behavior. `mode => 'empty'` requires every session to set `available_tools` and applies conservative defaults (no telemetry, in-memory OAuth and embedding storage, no cross-session store or memory, no on-demand instruction discovery, repository hooks or host git operations). Values you pass win. `'copilot-cli'` is accepted as an alias of `'coding-agent'`.

```perl
my $client = GitHub::Copilot::Client->new(mode => GitHub::Copilot::Types::ClientMode::EMPTY);
my $session = $client->create_session(
    GitHub::Copilot::Types::SessionConfig->new(model => 'gpt-5.4', available_tools => ['view']),
);
```

### Shell output events

```perl
$session->on(sub {
    my ($event) = @_;
    return unless $event->type eq GitHub::Copilot::Types::ShellOutputData::EVENT_TYPE;
    my $chunk = GitHub::Copilot::Types::ShellOutputData->from_hashref($event->data);
    print $chunk->text;  # $chunk->stream is 'stdout', 'stderr' or undef (stdout)
});
```

### Shell authentication

Answer credential prompts from shell programs (for example `git` asking for a password). Failures and malformed answers cancel; the answer is never logged.

```perl
my $session = $client->create_session(
    GitHub::Copilot::Types::SessionConfig->new(
        on_shell_authentication_request => sub {
            my ($request, $ctx) = @_;
            # $request->program, ->prompt, ->input_kind ('secret', 'text' or 'confirm'), ->command, ->cwd
            return GitHub::Copilot::Types::ShellAuthenticationResponse->accept(fetch_secret($request->program));
        },
    ),
);
```

### Memory store

```perl
my $session = $client->create_session(
    GitHub::Copilot::Types::SessionConfig->new(
        store_memory => sub {
            my ($memory, $ctx) = @_;   # GitHub::Copilot::Types::StoredMemory
            save_memory($memory->subject, $memory->fact);
        },
    ),
);
```

### Network callbacks

Resolve proxies and answer proxy authentication challenges from your application. Tokens and passwords are never logged.

```perl
my $client = GitHub::Copilot::Client->new(
    network => {
        scope              => 'runtime',
        resolve_proxy      => sub { my ($req) = @_; $req->url =~ m{^https://internal} ? 'DIRECT' : 'PROXY proxy.example:8080' },
        authenticate_basic => sub {
            my ($req) = @_;
            return undef if $req->previous_rejected;
            return { username => 'svc', password => $ENV{PROXY_PASSWORD} };
        },
    },
);
```

### Policy helper failures

```perl
my $session = eval { $client->create_session() };
if (my $err = $@) {
    if (ref $err && $err->can('policy_helper_failure') && (my $failure = $err->policy_helper_failure)) {
        warn sprintf "Policy helper failed (%s, %s): %s\n",
            $failure->category, $failure->failure_mode, $failure->message;
    }
    die $err;
}
```

### Permission mode refusal reason

```perl
my $result = $session->set_permission_mode(GitHub::Copilot::Types::PermissionMode::ALLOW_ALL);
warn "Blocked by managed policy\n" if $result->refused_by_managed_policy;
```

The v2.6.0 features (client info, Auto routing tier, ask-user variant, GitHub token provider, sandbox bypass, feature flags, session detach, message source, managed settings cache clear, policy helper recheck, model allowlist, OAuth client metadata URL, max output tokens override, structured output, agent and hook directories, working directory trust, transcript recovery, image generation config, Autopilot options, subagent lifecycle hooks and BYOK `api_key_command`) are unchanged and are sent in their v4 groups.

### Known limitations

* The runtime-supervised AHP host (`startAhpHost`, `ahp.*` / `host.*` RPC families) is not available: it is an experimental upstream surface that depends on the runtime's in-process hosting library.
* In-process runtime hosting is not the default connection: the Perl SDK keeps spawning the CLI.
* The client is single-threaded, so server callbacks (tools, permissions, shell authentication, memory store and network callbacks) are answered only while the client processes messages: while it waits for a request's response or inside `send_and_wait`. A `shellAuthentication.cancel` that arrives while your handler runs is applied when the handler returns, and the prompt then answers `cancel`.
* The fork-specific `skills` attribute (a list of skill names) has no SDK protocol 4 equivalent and is no longer sent; use `skill_directories` and `disabled_skills`.

## Architecture

The SDK consists of the following modules:

| Module | Description |
|--------|-------------|
| `GitHub::Copilot::Client` | Main entry point. Spawns the CLI process and manages sessions. |
| `GitHub::Copilot::Session` | Represents a conversation session. Send messages, subscribe to events. |
| `GitHub::Copilot::JsonRpcClient` | JSON-RPC 2.0 client using Content-Length header framing over stdio. |
| `GitHub::Copilot::Types` | Moo-based data classes for all SDK types. |
| `GitHub::Copilot::DefineTool` | Helper function for defining custom tools. |
| `GitHub::Copilot::SessionParams` | Translates session options into the grouped SDK protocol 4 payload. |
| `GitHub::Copilot::SdkProtocolVersion` | Protocol version constant (must match the CLI server). |

## Client Options

```perl
my $client = GitHub::Copilot::Client->new(
    cli_path           => '/usr/local/bin/copilot',  # Auto-detected if omitted
    cli_args           => ['--extra-flag'],           # Extra CLI arguments
    cwd                => '/path/to/workspace',       # Working directory
    log_level          => 'debug',                    # none|error|warning|info|debug|all
    auto_start         => 1,                          # Auto-start on first use
    github_token       => $ENV{GITHUB_TOKEN},         # GitHub auth token
    use_logged_in_user => 1,                          # Use stored OAuth/gh CLI auth
    env                => { PATH => '/usr/bin' },     # Custom environment
);
```

## Session Configuration

```perl
use GitHub::Copilot::Types;
use GitHub::Copilot::DefineTool qw(define_tool);

my $session = $client->create_session(
    GitHub::Copilot::Types::SessionConfig->new(
        model             => 'gpt-4o',
        working_directory => '/path/to/project',
        tools             => [$my_tool],
        streaming         => 1,
        system_message    => { mode => 'append', content => 'Be concise.' },
        available_tools   => ['read_file', 'write_file', 'get_weather'],
        on_permission_request => sub {
            my ($request, $ctx) = @_;   # permission request hashref; $ctx->{session_id}, $ctx->{request_id}
            return { kind => 'approve-once' };
        },
        on_user_input_request => sub {
            my ($request, $ctx) = @_;
            print "Agent asks: " . $request->question . "\n";
            print "> ";
            my $answer = <STDIN>;
            chomp $answer;
            return { answer => $answer, wasFreeform => 1 };
        },
        hooks => {
            on_pre_tool_use => sub {
                my ($input, $ctx) = @_;
                print "About to use tool: $input->{toolName}\n";
                return { permissionDecision => 'allow' };
            },
        },
    ),
);
```

### Permission results

The permission handler receives the request hashref (`kind` such as `custom-tool`, `read`, `write`, `shell`, `url` or `mcp`, plus kind-specific fields) and a context hashref with `session_id`, `request_id` and, when the runtime sends them, `prompt_request`, `agent_mode`, `permission_mode`, `owner_session_id`, `assisted_approval_assessment` and `program_tool_call_id`. Return a hashref (or a `GitHub::Copilot::Types::PermissionRequestResult`) whose `kind` is one of the protocol 4 decisions, or just the kind string (`GitHub::Copilot::Types::PermissionDecisionKind` holds the values):

| `kind` | Meaning |
|--------|---------|
| `approve-once` | Approve this request |
| `approve-for-session` | Approve and remember for the session (optional `approval`) |
| `approve-for-location` | Approve and persist for the project location (`approval`, `locationKey`) |
| `reject` | Reject (optional `feedback` string) |
| `user-not-available` | No user can answer |
| `no-result` | Leave the request unanswered (another client answers it) |

The legacy values stay accepted as aliases: `approved` (and `approve` / `allow`) is sent as `approve-once`, and every denied kind (`denied-interactively-by-user`, `denied-by-rules`, `denied-no-approval-rule-and-could-not-request-from-user`, `deny`) is sent as `reject` with its `feedback`. A handler that dies answers `user-not-available`. Requests already resolved by a permission hook are not passed to the handler.

## Defining Tools

```perl
use GitHub::Copilot::DefineTool qw(define_tool);

my $tool = define_tool(
    name        => 'search_codebase',
    description => 'Search the codebase for a pattern',
    parameters  => {
        type       => 'object',
        properties => {
            pattern => {
                type        => 'string',
                description => 'Regex pattern to search for',
            },
        },
        required => ['pattern'],
    },
    handler => sub {
        my ($args, $invocation) = @_;
        # $args->{pattern} contains the search pattern
        # $invocation->sessionId, ->toolCallId, ->toolName, ->requestId available
        my @results = search($args->{pattern});
        return join("\n", @results);
    },
);
```

Tool handlers receive:

1. `$args` - Parsed arguments hashref
2. `$invocation` - A `GitHub::Copilot::Types::ToolInvocation` object (with `report_progress`, see [Tool progress](#tool-progress-experimental))

Handlers can return:
- A plain string (wrapped as success)
- A hashref (JSON-encoded as success)
- A `GitHub::Copilot::Types::ToolResultObject` (passed through)
- `undef` (treated as failure)

A handler that dies answers the tool call with the error message. Tools are declared with `hasHandler`, so the runtime sends their calls to this client as `external_tool.requested` events.

## Event Handling

```perl
# Subscribe to all events
my $unsub = $session->on(sub {
    my ($event) = @_;
    my $type = $event->type;
    my $data = $event->data;

    if ($type eq 'assistant.message') {
        print "Final: $data->{content}\n";
    }
    elsif ($type eq 'assistant.message_delta') {
        print $data->{deltaContent};  # Streaming
    }
    elsif ($type eq 'tool.executing') {
        print "Tool: $data->{toolName}\n";
    }
    elsif ($type eq 'session.idle') {
        print "Session is idle.\n";
    }
    elsif ($type eq 'session.error') {
        warn "Error: $data->{message}\n";
    }
});

# Unsubscribe when done
$unsub->();
```

## Session Lifecycle

```perl
# Send without waiting
my $msg_id = $session->send({ prompt => 'Hello' });

# Send and wait for completion (blocking)
my $response = $session->send_and_wait(
    { prompt => 'Explain this code' },
    120,  # timeout in seconds
);

# Retrieve conversation history
my $events = $session->get_messages();

# Abort a long-running request
$session->abort();

# Resume a previous session
my $session = $client->resume_session($session_id);

# Delete a session permanently
$client->delete_session($session_id);

# List all sessions
my $sessions = $client->list_sessions();
```

## Session Idle Timeout

Configure automatic session cleanup after a period of inactivity:

```perl
my $client = GitHub::Copilot::Client->new(
    session_idle_timeout_seconds => 300,
);
```

## SessionFs (Persistent Session Filesystem)

SessionFs provides a virtual filesystem scoped to each session, enabling persistent state across compaction boundaries and session resumes.

```perl
my $client = GitHub::Copilot::Client->new(
    session_fs => {
        initial_cwd        => '/repo',
        session_state_path => '/state',
        conventions        => 'posix',
    },
);
```

## Session Metadata

Retrieve metadata about a session (model, creation time, status):

```perl
my $meta = $client->get_session_metadata('session-123');
```

## Skills and Sub-Agent Orchestration

Register skill directories and control sub-agent behavior:

```perl
my $session = $client->create_session(
    skill_directories                  => ['./skills'],
    disabled_skills                    => ['test-skill'],
    include_sub_agent_streaming_events => 1,
);
```

- `skill_directories` - arrayref of directories containing skill definitions to register with the session
- `disabled_skills` - arrayref of skill names to explicitly disable
- `include_sub_agent_streaming_events` - when true (1), surfaces streaming events from sub-agents in the event stream

## Recent Features (v2.4–v2.5)

Recent upstream syncs added a range of session and client options. Session options are attributes on `GitHub::Copilot::Types::SessionConfig`; BYOK transport options are arguments to `GitHub::Copilot::Client->new`.

### New in v2.5

- **Reasoning effort** — `reasoning_effort` — set the model's reasoning budget (e.g. `'high'`).
- **Tool search** — `tool_search` — discover tools on demand.
- **Content exclusion** — `content_exclusion` — honor content-exclusion rules.
- **Session rewind** — `rewind_enabled` — allow rolling back to an earlier snapshot.
- **Additional directories** — `additional_directories` — extra workspace directories.
- **Disabled MCP servers** — `disabled_mcp_servers`.
- **GitHub MCP tool config** — `github_mcp_tool_config`.
- **Canvas provider** — `canvas_provider`.
- **Custom agents local-only** — `custom_agents_local_only`.
- **Built-in plugin directories** — `builtin_plugin_directories`.
- **Agent-factory authoring** — `args_schema`.
- **Permission decision context** — `decision_context`.
- **In-process transport** — `in_process`.
- **Experimental mode** — `experimental_mode`.
- **MCP OAuth handler** — `on_mcp_auth_request`.

### New in v2.4

- **Session citations** — `enable_citations`.
- **Excluded built-in agents** — `excluded_builtin_agents`.
- **Spending limits** — `session_limits` (a `GitHub::Copilot::Types::SessionLimitsConfig` with `max_ai_credits`, or a hashref).
- **Session memory** — `memory` (a `GitHub::Copilot::Types::MemoryConfiguration` with `enabled`, or a hashref).
- **OTLP protocol** — `otlp_protocol`.
- **WebSocket responses** — `enable_web_socket_responses`.
- **Experiment assignments** — `exp_assignments`.
- **Post-tool-use / pre-MCP hooks** — `on_post_tool_use`, `on_pre_mcp_tool_call`.
- **BYOK request handler / bearer token** — `request_handler`, `bearer_token_provider` on `Client->new`.
- **Tool defer loading** — `GitHub::Copilot::Types::ToolDefer` (`DEFER`).
- **System-message sections** — `GitHub::Copilot::Types::SystemMessageSection` (`PREAMBLE` / `PRESERVE`).
- **GitHub attachments** — `GitHub::Copilot::Types::GitHubAttachment` (`GITHUB_COMMIT`, `GITHUB_REPOSITORY`).
- **Per-message overrides** — `agent_mode`, `display_prompt` on `MessageOptions`.

### Examples

```perl
use GitHub::Copilot::Types;

# Reasoning effort + content exclusion + session rewind
my $session = $client->create_session(
    GitHub::Copilot::Types::SessionConfig->new(
        reasoning_effort  => 'high',
        content_exclusion => 1,
        rewind_enabled    => 1,
    ),
);
```

```perl
# Grant extra workspace directories and disable an MCP server
my $session = $client->create_session(
    GitHub::Copilot::Types::SessionConfig->new(
        additional_directories => ['../shared-lib', '../docs'],
        disabled_mcp_servers   => ['playwright'],
    ),
);
```

```perl
# Per-message agent mode and a display-only prompt
my $response = $session->send_and_wait(
    GitHub::Copilot::Types::MessageOptions->new(
        prompt         => 'Summarize the diff',
        agent_mode     => 'plan',
        display_prompt => 'Summarize the staged changes',
    ),
);
```

```perl
# BYOK: supply bearer tokens dynamically
my $client = GitHub::Copilot::Client->new(
    bearer_token_provider => sub {
        my ($args) = @_;   # ProviderTokenArgs (session_id)
        return fetch_token();
    },
);
```

## Wire Protocol

The SDK communicates with the Copilot CLI using JSON-RPC 2.0 over stdio with
Content-Length header framing (the same format used by LSP):

```
Content-Length: 123\r\n
\r\n
{"jsonrpc":"2.0","id":"uuid","method":"ping","params":{"message":"hello"}}
```

The CLI is spawned with flags:
```
copilot --headless --no-auto-update --log-level info --stdio
```

Key JSON-RPC methods:
- `ping` - Health check, returns protocol version (4)
- `session.create` / `session.resume` / `session.detach` - Session lifecycle (grouped protocol 4 options)
- `session.send` - Send a message
- `session.getMessages` - Retrieve history
- `models.list` - List available models

Server-initiated requests handled by the SDK:
- `userInput.request` - Request user input (ask_user)
- `exitPlanMode.request` - Exit plan mode
- `hooks.invoke` - Invoke a session hook
- `gitHubToken.getToken` - GitHub token provider
- `hostPolicy.preCheck` - Host policy pre-check (experimental)
- `shellAuthentication.request` / `shellAuthentication.cancel` - Shell credential prompts
- `memoryStore.store` - Store a memory through `store_memory`
- `network.resolveProxy` / `network.authenticateNegotiate` / `network.authenticateBasic` - Network callbacks
- `sessionFs.*` - Session filesystem provider

Server-initiated notifications:
- `session.event` - Session events (assistant.message, session.idle, etc.). Custom tool calls, permission prompts, elicitations, slash commands and MCP OAuth requests arrive as the broadcast events `external_tool.requested`, `permission.requested`, `elicitation.requested`, `command.execute` and `mcp.oauth_required`; the SDK answers them with `session.tools.handlePendingToolCall`, `session.permissions.handlePendingPermissionRequest`, `session.ui.handlePendingElicitation`, `session.commands.handlePendingCommand` and `session.mcp.oauth.handlePendingRequest`.

## Examples

See `examples/basic_example.pl` for a complete working example.

## Image Generation

Request image responses using `response_format` and `image_options`:

```perl
my $response = $session->send_and_wait(
    GitHub::Copilot::Types::MessageOptions->new(
        prompt          => 'Generate a sunset over mountains',
        response_format => 'image',
        image_options   => { size => '1024x1024', quality => 'hd', style => 'natural' },
    )
);
```

## License

MIT License. Copyright (c) Microsoft Corporation.
