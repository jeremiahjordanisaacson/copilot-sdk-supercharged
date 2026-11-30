package GitHub::Copilot::Client;
# Copyright (c) Microsoft Corporation. All rights reserved.

use strict;
use warnings;
use Carp qw(croak);
use IPC::Open3;
use Symbol 'gensym';
use File::Which qw(which);
use File::Spec;
use File::Basename;
use Cwd qw(abs_path);
use JSON::PP;
use Scalar::Util qw(blessed weaken);
use POSIX ();
use File::Path qw(make_path remove_tree);
use Errno ();

use GitHub::Copilot::JsonRpcClient;
use GitHub::Copilot::Session;
use GitHub::Copilot::SdkProtocolVersion qw(get_sdk_protocol_version);
use GitHub::Copilot::SessionParams qw(group_session_params apply_empty_mode_defaults);
use GitHub::Copilot::Types;

our $VERSION = '3.1.1';

=head1 NAME

GitHub::Copilot::Client - Main client for interacting with the Copilot CLI

=head1 DESCRIPTION

The CopilotClient manages the connection to the Copilot CLI server and provides
methods to create and manage conversation sessions. It spawns a CLI server
process and communicates via JSON-RPC 2.0 over stdio.

=head1 SYNOPSIS

    use GitHub::Copilot::Client;

    my $client = GitHub::Copilot::Client->new(
        cli_path => '/usr/local/bin/copilot',
    );
    $client->start();

    my $session = $client->create_session(
        GitHub::Copilot::Types::SessionConfig->new(
            model => 'gpt-4o',
        )
    );

    my $response = $session->send_and_wait(
        GitHub::Copilot::Types::MessageOptions->new(
            prompt => 'What is 2+2?',
        )
    );

    print "Assistant: " . $response->data->{content} . "\n" if $response;

    $session->destroy();
    $client->stop();

=cut

my $json = JSON::PP->new->utf8->canonical->allow_blessed->convert_blessed;

sub new {
    my ($class, %args) = @_;

    my $cli_path   = $args{cli_path};
    my $cli_url    = $args{cli_url};
    my $cli_args   = $args{cli_args}   // [];
    my $cwd        = $args{cwd};
    my $log_level  = $args{log_level}  // 'info';
    my $auto_start = exists $args{auto_start} ? $args{auto_start} : 1;
    my $github_token      = $args{github_token};
    my $use_logged_in_user = $args{use_logged_in_user};
    my $session_fs = $args{session_fs};  # SessionFsConfig object
    # Custom outbound HTTP handler (CopilotRequestHandler) for BYOK transports
    my $request_handler       = $args{request_handler};
    # BYOK: code ref returning a bearer token (receives ProviderTokenArgs)
    my $bearer_token_provider = $args{bearer_token_provider};
    # Identity of the integrating application (ClientInfo object or hashref with
    # application_name / application_version / integration_name / integration_version)
    my $client_info = $args{client_info};
    if (ref($client_info) eq 'HASH') {
        $client_info = GitHub::Copilot::Types::ClientInfo->new(%$client_info);
    }

    # Client mode: 'coding-agent' (default) or 'empty'; 'copilot-cli' is a legacy alias.
    my $mode = $args{mode} // 'coding-agent';
    $mode = 'coding-agent' if $mode eq 'copilot-cli';
    croak "mode must be 'coding-agent' or 'empty'"
        unless $mode eq 'coding-agent' || $mode eq 'empty';

    # Host network callbacks (NetworkConfig object or hashref with scope /
    # resolve_proxy / authenticate_negotiate / authenticate_basic)
    my $network = $args{network};
    if (ref($network) eq 'HASH') {
        $network = GitHub::Copilot::Types::NetworkConfig->new(%$network);
    }
    if ($network && defined $network->scope) {
        croak "network scope must be 'connection' or 'runtime'"
            unless $network->scope eq 'connection' || $network->scope eq 'runtime';
    }

    # Default use_logged_in_user: false when github_token provided, true otherwise
    if (!defined $use_logged_in_user) {
        $use_logged_in_user = defined $github_token ? 0 : 1;
    }

    # When cli_url is provided, skip CLI binary detection (connect to external server)
    if (!defined $cli_url) {
        # Try to find CLI if not specified
        if (!defined $cli_path) {
            $cli_path = $ENV{COPILOT_CLI_PATH};
            $cli_path = undef if defined $cli_path && !length $cli_path;
            if (!defined $cli_path || !-e $cli_path) {
                # Try repo-relative paths
                my $script_dir = dirname(abs_path(__FILE__));
                my $nodejs_github = File::Spec->catdir($script_dir, '..', '..', '..', '..', 'nodejs', 'node_modules', '@github');
                # CLI >= 1.0.10x ships @github/copilot/npm-loader.js, which launches the
                # native binary from the platform package (there is no index.js anymore);
                # .js paths run with node. From CLI 1.0.64-1 until then, the runnable
                # index.js shipped in a platform-specific package (e.g. @github/copilot-linux-x64).
                my @candidates = (
                    File::Spec->catfile($nodejs_github, 'copilot', 'npm-loader.js'),
                    (grep { $_ !~ /language-server/ } glob(File::Spec->catfile($nodejs_github, 'copilot-*', 'index.js'))),
                    File::Spec->catfile($nodejs_github, 'copilot', 'index.js'),
                    File::Spec->catfile($script_dir, '..', '..', '..', '..', 'test', 'harness', 'node_modules', '@github', 'copilot', 'npm-loader.js'),
                );
                $cli_path = undef;
                for my $candidate (@candidates) {
                    if (-e $candidate) {
                        $cli_path = abs_path($candidate);
                        last;
                    }
                }
            }
            if (!defined $cli_path) {
                $cli_path = which('copilot') // which('github-copilot');
            }
            croak "Copilot CLI not found. Provide cli_path, cli_url, or install copilot on PATH."
                unless defined $cli_path;
        }

        croak "Copilot CLI not found at '$cli_path'" unless -e $cli_path;
    }

    my $self = bless {
        cli_path           => $cli_path,
        cli_url            => $cli_url,
        cli_args           => $cli_args,
        cwd                => $cwd,
        log_level          => $log_level,
        auto_start         => $auto_start,
        github_token       => $github_token,
        use_logged_in_user => $use_logged_in_user,
        session_fs         => $session_fs,
        request_handler       => $request_handler,
        bearer_token_provider => $bearer_token_provider,
        client_info        => $client_info,
        mode               => $mode,
        network            => $network,
        env                => $args{env},
        _process_pid       => undef,
        _client            => undef,
        _state             => 'disconnected',
        _sessions          => {},
        _models_cache      => undef,
        # registration id => { provider => CODE, session_id => ... }
        _github_token_providers => {},
        on_get_trace_context => $args{on_get_trace_context},
    }, $class;

    return $self;
}

# --------------------------------------------------------------------------
# Connection lifecycle
# --------------------------------------------------------------------------

sub start {
    my ($self) = @_;
    return if $self->{_state} eq 'connected';

    $self->{_state} = 'connecting';

    eval {
        $self->_start_cli_server();
        $self->_setup_handlers();
        $self->_send_client_info();
        $self->_verify_protocol_version();
        $self->_register_network_provider();

        # Register session filesystem provider if configured
        if ($self->{session_fs}) {
            $self->_set_session_fs_provider($self->{session_fs});
        }

        $self->{_state} = 'connected';
    };
    if ($@) {
        $self->{_state} = 'error';
        die $@;
    }
}

sub stop {
    my ($self) = @_;
    my @errors;

    # Destroy all sessions
    for my $session (values %{ $self->{_sessions} }) {
        eval { $session->destroy() };
        if ($@) {
            push @errors, "Failed to destroy session " . $session->session_id . ": $@";
        }
    }
    $self->{_sessions} = {};
    $self->{_github_token_providers} = {};

    # Stop JSON-RPC client
    if ($self->{_client}) {
        eval { $self->{_client}->stop() };
        $self->{_client} = undef;
    }

    # Kill CLI process
    if ($self->{_process_pid}) {
        kill('TERM', $self->{_process_pid});
        waitpid($self->{_process_pid}, 0);
        $self->{_process_pid} = undef;
    }

    # Kill stderr reader
    if ($self->{_stderr_pid}) {
        kill('TERM', $self->{_stderr_pid});
        waitpid($self->{_stderr_pid}, 0);
        $self->{_stderr_pid} = undef;
    }

    # Close filehandles
    for my $fh_key (qw(_stdin_fh _stdout_fh _stderr_fh)) {
        if ($self->{$fh_key}) {
            eval { close($self->{$fh_key}) };
            $self->{$fh_key} = undef;
        }
    }

    $self->{_state} = 'disconnected';
    $self->{_models_cache} = undef;

    return \@errors;
}

sub DESTROY {
    my ($self) = @_;
    # Safety net: terminate the CLI subprocess even if stop() was never called
    # (e.g. a test died before reaching cleanup). Otherwise the CLI keeps its
    # stdout pipe open and the stderr-reader child stays blocked, which can keep
    # the interpreter alive at exit and hang the test runner.
    if ($self->{_process_pid}) {
        eval { kill('TERM', $self->{_process_pid}) };
        $self->{_process_pid} = undef;
    }
}

sub get_state {
    my ($self) = @_;
    return $self->{_state};
}

# --------------------------------------------------------------------------
# Session management
# --------------------------------------------------------------------------

sub create_session {
    my ($self, $config) = @_;
    $config //= GitHub::Copilot::Types::SessionConfig->new();

    $self->_ensure_connected();
    $self->_validate_session_config_for_mode($config);
    my $host_policy = _host_policy_pre_check_options($config);

    my $payload = $config->to_wire();

    # Advertise client-level BYOK / custom-transport capabilities to the server.
    # request_handler is a CopilotRequestHandler; bearer_token_provider is a
    # code ref invoked with ProviderTokenArgs to mint a bearer token.
    $payload->{requestHandler}       = \1 if defined $self->{request_handler};
    $payload->{bearerTokenProvider}  = \1 if defined $self->{bearer_token_provider};

    # Choose the session id up front (like the reference SDKs) so the session can
    # answer callbacks and events the runtime sends while session.create runs.
    my $session_id = $payload->{sessionId} //= _generate_session_id();

    my $registration_id = $self->_register_github_token_provider($config, $session_id);
    $payload->{gitHubTokenProviderRegistrationId} = $registration_id if defined $registration_id;

    # SDK protocol 4: move the flat options into their option groups.
    $payload = group_session_params($payload, resume => 0);
    apply_empty_mode_defaults($payload) if $self->{mode} eq 'empty';

    my $session = $self->_open_session('session.create', $session_id, $payload, $config,
        $host_policy, $registration_id);

    # Session supports: idleTimeout, elicitation (requestElicitation),
    # systemMessage / system_prompt, skills / skillDirectories,
    # excludedTools, requestHeaders, modelCapabilities,
    # configDiscovery (enableConfigDiscovery), subAgentStreaming
    # (includeSubAgentStreamingEvents), mcpServers / mcp_server,
    # imageGeneration / responseFormat / image_generation
    #
    # Upstream sync adds the following SessionConfig passthroughs (serialized
    # by GitHub::Copilot::Types::SessionConfig->to_wire) and per-message
    # overrides (serialized by MessageOptions in Session->send):
    #   enableCitations (enable_citations), excludedBuiltinAgents
    #   (excluded_builtin_agents), sessionLimits (SessionLimitsConfig /
    #   maxAiCredits), memory (MemoryConfiguration), otlpProtocol
    #   (otlp_protocol), enableWebSocketResponses, expAssignments
    #   (exp_assignments), mcpAuthHandler (on_mcp_auth_request), onPostToolUse
    #   (on_post_tool_use), onPreMcpToolCall (on_pre_mcp_tool_call).
    #   Per-message: agentMode (agent_mode), displayPrompt (display_prompt).
    #   Constants: ToolDefer (defer), SystemMessageSection (preamble /
    #   preserve), GitHubAttachment (GitHubCommit / github_commit),
    #   ProviderTokenArgs. Client options: request_handler
    #   (CopilotRequestHandler), bearer_token_provider.
    #
    # v2.6.0 upstream sync adds: capi (auto_tier + enable_web_socket_responses),
    # askUserVariant, gitHubTokenProviderRegistrationId (github_token_provider),
    # sandboxConfig (allow_bypass), featureFlags, allowedModels,
    # authClientIdMetadataUrl, name, agentDirectories, hookDirectories,
    # interactiveUser, excludedManagedSettings, enforceManagedModelDefaults,
    # trustWorkingDirectory, refreshCustomInstructions, imageGeneration
    # (save_to_disk) and autopilot (max_continues).
    #
    # v3.2.0 adds: extensionSources (extension_sources), extensionPaths
    # (extension_paths), interaction.commands (commands), tool hasHandler, and the
    # client-side host_policy_pre_check option (never sent in the payload).

    $self->_attach_github_token_provider($session, $registration_id);
    return $session;
}

sub resume_session {
    my ($self, $session_id, $config) = @_;
    $config //= GitHub::Copilot::Types::SessionConfig->new();

    $self->_ensure_connected();
    $self->_validate_session_config_for_mode($config);
    my $host_policy = _host_policy_pre_check_options($config);

    my $payload = $config->to_wire(resume => 1);
    $payload->{sessionId} = $session_id;

    my $registration_id = $self->_register_github_token_provider($config, $session_id);
    $payload->{gitHubTokenProviderRegistrationId} = $registration_id if defined $registration_id;

    # SDK protocol 4: move the flat options into their option groups.
    $payload = group_session_params($payload, resume => 1);
    apply_empty_mode_defaults($payload) if $self->{mode} eq 'empty';

    my $session = $self->_open_session('session.resume', $session_id, $payload, $config,
        $host_policy, $registration_id);

    $self->_attach_github_token_provider($session, $registration_id);
    return $session;
}

# Internal: send session.create / session.resume for a session that is registered
# (with all of its handlers) before the request is sent, then finish the setup.
# On failure the session is unregistered (restoring a session it replaced) and the
# error is rethrown.
sub _open_session {
    my ($self, $method, $session_id, $payload, $config, $host_policy, $registration_id) = @_;

    my $session = GitHub::Copilot::Session->new(
        session_id => $session_id,
        client     => $self->{_client},
    );
    $self->_register_session_handlers($session, $config, $host_policy);

    my $previous = $self->{_sessions}{$session_id};
    $self->{_sessions}{$session_id} = $session;

    my $ok = eval {
        my $response = $self->{_client}->request($method, $payload);
        my $returned_id = ref($response) eq 'HASH' ? $response->{sessionId} : undef;
        croak "$method response did not include a sessionId" unless defined $returned_id && length $returned_id;
        if ($returned_id ne $session_id) {
            # The runtime chose another id: route the session under that id.
            $self->_unroute_session($session, $session_id, $previous);
            $previous = $self->{_sessions}{$returned_id};
            $session->{session_id} = $returned_id;
            $self->{_sessions}{$returned_id} = $session;
            $session_id = $returned_id;
        }
        $session->{workspace_path} = $response->{workspacePath};

        $self->_configure_host_policy_pre_check($session, $host_policy) if $host_policy;
        if (defined $config->on_mcp_auth_request) {
            # MCP OAuth requests reach clients that registered interest in them.
            $self->{_client}->request('session.eventLog.registerInterest',
                { sessionId => $session_id, eventType => 'mcp.oauth_required' });
        }
        1;
    };
    if (!$ok) {
        my $err = $@;
        delete $self->{_github_token_providers}{$registration_id} if defined $registration_id;
        $self->_unroute_session($session, $session_id, $previous);
        $session->_mark_disconnected();
        die $err;
    }
    return $session;
}

# Internal: remove $session from the registry, restoring the session it replaced.
sub _unroute_session {
    my ($self, $session, $session_id, $previous) = @_;
    return unless ($self->{_sessions}{$session_id} // 0) == $session;
    if ($previous) {
        $self->{_sessions}{$session_id} = $previous;
    } else {
        delete $self->{_sessions}{$session_id};
    }
    return;
}

# Internal: register every per-session handler of $config on $session.
sub _register_session_handlers {
    my ($self, $session, $config, $host_policy) = @_;

    $session->register_tools($config->tools) if $config->tools && @{ $config->tools };
    $session->register_permission_handler($config->on_permission_request)
        if $config->on_permission_request;
    $session->register_user_input_handler($config->on_user_input_request)
        if $config->on_user_input_request;
    $session->register_hooks($config->hooks) if $config->hooks;
    $session->register_exit_plan_mode_handler($config->on_exit_plan_mode)
        if $config->on_exit_plan_mode;
    $session->register_elicitation_handler($config->on_elicitation_request)
        if $config->on_elicitation_request;
    $session->register_commands($config->commands) if $config->commands;
    $session->register_mcp_auth_handler($config->on_mcp_auth_request)
        if ref($config->on_mcp_auth_request) eq 'CODE';
    $session->register_host_policy_pre_check($host_policy) if $host_policy;

    # Register shell authentication handler and memory store callback
    $self->_register_session_v3_handlers($session, $config);

    $session->register_trace_context_provider($self->{on_get_trace_context})
        if $self->{on_get_trace_context};
    return;
}

# Internal: declare the host policy pre-check when the runtime supports it.
sub _configure_host_policy_pre_check {
    my ($self, $session, $host_policy) = @_;
    my $capabilities = $session->get_permission_capabilities();
    my $supported = ref($capabilities) eq 'HASH' ? $capabilities->{hostPolicyPreCheck} : undef;
    return unless JSON::PP::is_bool($supported) && $supported;
    $session->configure_permissions({
        hostPolicyPreCheck => { enabled => JSON::PP::true, policyRevision => $host_policy->{policy_revision} },
    });
    return;
}

# Internal: validate and normalize SessionConfig->host_policy_pre_check into
# { on_request => CODE, policy_revision => N }, or undef when unset.
sub _host_policy_pre_check_options {
    my ($config) = @_;
    my $option = $config->can('host_policy_pre_check') ? $config->host_policy_pre_check : undef;
    return undef unless defined $option;

    my ($on_request, $revision);
    if (blessed($option) && $option->can('on_request')) {
        ($on_request, $revision) = ($option->on_request, $option->policy_revision);
    } elsif (ref($option) eq 'HASH') {
        $on_request = $option->{on_request}      // $option->{onRequest};
        $revision   = $option->{policy_revision} // $option->{policyRevision};
    } else {
        croak "host_policy_pre_check must be a HostPolicyPreCheckOptions object or a hashref";
    }
    croak "host_policy_pre_check on_request must be a code reference" unless ref($on_request) eq 'CODE';
    croak "host_policy_pre_check policy_revision must be an integer from 0 through 2**53 - 1"
        unless defined $revision && !ref $revision && $revision =~ /\A\d{1,16}\z/
            && $revision <= 9007199254740991;
    return { on_request => $on_request, policy_revision => 0 + $revision };
}

# Random RFC 4122 version 4 UUID for client-chosen session ids.
sub _generate_session_id {
    my $bytes = '';
    if (open my $fh, '<:raw', '/dev/urandom') {
        read($fh, $bytes, 16);
        close $fh;
    }
    $bytes .= chr(int(rand(256))) while length($bytes) < 16;
    my @b = unpack('C16', $bytes);
    $b[6] = ($b[6] & 0x0f) | 0x40;
    $b[8] = ($b[8] & 0x3f) | 0x80;
    return sprintf('%02x%02x%02x%02x-%02x%02x-%02x%02x-%02x%02x-%02x%02x%02x%02x%02x%02x', @b);
}

sub delete_session {
    my ($self, $session_id) = @_;
    $self->_ensure_connected();

    my $response = $self->{_client}->request('session.delete', { sessionId => $session_id });

    if (!$response->{success}) {
        my $error = $response->{error} // 'Unknown error';
        croak "Failed to delete session $session_id: $error";
    }

    delete $self->{_sessions}{$session_id};
}

sub list_sessions {
    my ($self) = @_;
    $self->_ensure_connected();

    my $response = $self->{_client}->request('session.list', {});
    my @sessions;
    for my $s (@{ $response->{sessions} // [] }) {
        push @sessions, GitHub::Copilot::Types::SessionMetadata->from_hashref($s);
    }
    return \@sessions;
}

sub get_foreground_session_id {
    my ($self) = @_;
    $self->_ensure_connected();

    my $response = $self->{_client}->request('session.getForeground', {});
    return $response->{sessionId};
}

sub set_foreground_session_id {
    my ($self, $session_id) = @_;
    $self->_ensure_connected();

    my $response = $self->{_client}->request('session.setForeground', { sessionId => $session_id });
    if (!$response->{success}) {
        my $error = $response->{error} // 'Unknown error';
        croak "Failed to set foreground session: $error";
    }
}

# --------------------------------------------------------------------------
# Ping and status
# --------------------------------------------------------------------------

sub ping {
    my ($self, $message) = @_;
    $self->_ensure_connected();

    my $result = $self->{_client}->request('ping', { message => $message });
    return GitHub::Copilot::Types::PingResponse->from_hashref($result);
}

sub get_status {
    my ($self) = @_;
    $self->_ensure_connected();
    return $self->{_client}->request('status.get', {});
}

sub get_auth_status {
    my ($self) = @_;
    $self->_ensure_connected();
    return $self->{_client}->request('auth.getStatus', {});
}

sub list_models {
    my ($self) = @_;
    $self->_ensure_connected();

    if ($self->{_models_cache}) {
        return [ @{ $self->{_models_cache} } ];
    }

    my $response = $self->{_client}->request('models.list', {});
    my @models;
    for my $m (@{ $response->{models} // [] }) {
        push @models, GitHub::Copilot::Types::ModelInfo->from_hashref($m);
    }

    $self->{_models_cache} = \@models;
    return [ @models ];
}

sub get_last_session_id {
    my ($self) = @_;
    $self->_ensure_connected();
    my $result = $self->{_client}->request('session.getLastId', {});
    return $result->{sessionId};
}

sub get_session_metadata {
    my ($self, $session_id) = @_;
    $self->_ensure_connected();
    return $self->{_client}->request('session.getMetadata', { sessionId => $session_id });
}

# Clear the runtime's cached managed (enterprise policy) settings so they are re-read.
sub clear_managed_settings_cache {
    my ($self) = @_;
    $self->_ensure_connected();
    return $self->{_client}->request('managedSettings.clearCache', {});
}

# List the runtime's built-in slash commands without a session (commands.list,
# experimental). Options: include_unavailable (also list commands that need session
# state, authentication or a synced session, with their argument grammar) and
# forge_agent_enabled. Returns the result hashref: { commands => [ { name,
# description, kind, allowDuringAgentExecution, aliases, input, ... } ] }.
sub list_commands {
    my ($self, %opts) = @_;
    $self->_ensure_connected();

    my %params;
    $params{includeUnavailable} = $opts{include_unavailable} ? \1 : \0 if defined $opts{include_unavailable};
    $params{forgeAgentEnabled}  = $opts{forge_agent_enabled} ? \1 : \0 if defined $opts{forge_agent_enabled};
    return $self->{_client}->request('commands.list', \%params);
}

# Return the runtime-owned instructions for an agent that consolidates a session
# context board (contextBoard.getConsolidationPrompt, experimental): { prompt => '...' }.
sub get_context_board_consolidation_prompt {
    my ($self) = @_;
    $self->_ensure_connected();
    return $self->{_client}->request('contextBoard.getConsolidationPrompt', {});
}

# --------------------------------------------------------------------------
# MCP secret store and plugin extension approvals (Copilot CLI 1.0.116+)
# --------------------------------------------------------------------------

# Save a legacy MCP configuration credential in the runtime-owned secret store
# (mcp.secrets.save). The value is never logged. Options: config_dir. Returns a
# McpSecretsSaveResult (used_keychain is true for the OS keychain, false for the
# file backend).
sub mcp_secrets_save {
    my ($self, $secret_id, $value, %opts) = @_;
    $self->_ensure_connected();

    my %params = (secretId => $secret_id, value => $value);
    $params{configDir} = $opts{config_dir} if defined $opts{config_dir};
    my $result = $self->{_client}->request('mcp.secrets.save', \%params);
    return GitHub::Copilot::Types::McpSecretsSaveResult->from_hashref(
        ref($result) eq 'HASH' ? $result : {},
    );
}

# Delete a legacy MCP configuration credential from the runtime-owned secret store
# (mcp.secrets.delete). Options: config_dir.
sub mcp_secrets_delete {
    my ($self, $secret_id, %opts) = @_;
    $self->_ensure_connected();

    my %params = (secretId => $secret_id);
    $params{configDir} = $opts{config_dir} if defined $opts{config_dir};
    $self->{_client}->request('mcp.secrets.delete', \%params);
    return;
}

# Delete the legacy credentials indexed for an MCP server (mcp.secrets.deleteServer).
# Options: config_dir.
sub mcp_secrets_delete_server {
    my ($self, $server_name, %opts) = @_;
    $self->_ensure_connected();

    my %params = (serverName => $server_name);
    $params{configDir} = $opts{config_dir} if defined $opts{config_dir};
    $self->{_client}->request('mcp.secrets.deleteServer', \%params);
    return;
}

# Persist a pending plugin extension permission request as a user-scoped approval,
# before the host answers that request normally (permissions.extensionApprovals.grant).
# Returns a PermissionsExtensionApprovalsGrantResult.
sub extension_approvals_grant {
    my ($self, $session_id, $request_id) = @_;
    $self->_ensure_connected();

    my $result = $self->{_client}->request(
        'permissions.extensionApprovals.grant',
        { sessionId => $session_id, requestId => $request_id },
    );
    return GitHub::Copilot::Types::PermissionsExtensionApprovalsGrantResult->from_hashref(
        ref($result) eq 'HASH' ? $result : {},
    );
}

# List the user-scoped plugin extension approvals (permissions.extensionApprovals.list).
# Options: session_id (attached session whose configuration profile to list). Returns a
# PermissionsExtensionApprovalsListResult.
sub extension_approvals_list {
    my ($self, %opts) = @_;
    $self->_ensure_connected();

    my %params;
    $params{sessionId} = $opts{session_id} if defined $opts{session_id};
    my $result = $self->{_client}->request('permissions.extensionApprovals.list', \%params);
    return GitHub::Copilot::Types::PermissionsExtensionApprovalsListResult->from_hashref(
        ref($result) eq 'HASH' ? $result : {},
    );
}

# Revoke one user-scoped plugin extension approval (permissions.extensionApprovals.revoke).
# Options: session_id. Returns a PermissionsExtensionApprovalsRevokeResult.
sub extension_approvals_revoke {
    my ($self, $extension_name, $installation_key, %opts) = @_;
    $self->_ensure_connected();

    my %params = (extensionName => $extension_name, installationKey => $installation_key);
    $params{sessionId} = $opts{session_id} if defined $opts{session_id};
    my $result = $self->{_client}->request('permissions.extensionApprovals.revoke', \%params);
    return GitHub::Copilot::Types::PermissionsExtensionApprovalsRevokeResult->from_hashref(
        ref($result) eq 'HASH' ? $result : {},
    );
}

# --------------------------------------------------------------------------
# Internal: start CLI server process
# --------------------------------------------------------------------------

sub _start_cli_server {
    my ($self) = @_;

    my @args = (
        @{ $self->{cli_args} },
        '--headless',
        '--no-auto-update',
        '--log-level', $self->{log_level},
        '--stdio',
    );

    # Auth flags
    if (defined $self->{github_token}) {
        push @args, '--auth-token-env', 'COPILOT_SDK_AUTH_TOKEN';
    }
    if (!$self->{use_logged_in_user}) {
        push @args, '--no-auto-login';
    }

    # Set up environment
    my %env;
    if ($self->{env}) {
        %env = %{ $self->{env} };
    } else {
        %env = %ENV;
    }
    if (defined $self->{github_token}) {
        $env{COPILOT_SDK_AUTH_TOKEN} = $self->{github_token};
    }
    delete $env{NODE_DEBUG};

    # Build command
    my @cmd;
    if ($self->{cli_path} =~ /\.js$/) {
        my $node = $ENV{NODE_PATH} ? "$ENV{NODE_PATH}/node" : 'node';
        @cmd = ($node, $self->{cli_path}, @args);
    } else {
        @cmd = ($self->{cli_path}, @args);
    }

    # Save current dir and environment, spawn process
    my $stderr_fh = gensym();
    local %ENV = %env;

    # Start the CLI in the requested working directory (the cwd option).
    my $original_cwd;
    if (defined $self->{cwd}) {
        $original_cwd = Cwd::getcwd();
        chdir $self->{cwd} or croak "Cannot use '$self->{cwd}' as the CLI working directory: $!";
    }
    my ($stdin_fh, $stdout_fh);
    my $pid = eval { open3($stdin_fh, $stdout_fh, $stderr_fh, @cmd) };
    my $spawn_error = $@;
    chdir $original_cwd if defined $original_cwd;
    die $spawn_error unless $pid;

    $self->{_process_pid} = $pid;
    $self->{_stdin_fh}    = $stdin_fh;
    $self->{_stdout_fh}   = $stdout_fh;
    $self->{_stderr_fh}   = $stderr_fh;

    # Create JSON-RPC client over the stdio pipes
    $self->{_client} = GitHub::Copilot::JsonRpcClient->new(
        stdin  => $stdin_fh,
        stdout => $stdout_fh,
    );
    $self->{_client}->start();

    # Fork a child process to read stderr and forward it
    my $stderr_pid = fork();
    if (defined $stderr_pid && $stderr_pid == 0) {
        # Child: read stderr lines until EOF
        while (my $line = <$stderr_fh>) {
            chomp $line;
            print STDERR "[CLI subprocess] $line\n" if $line;
        }
        POSIX::_exit(0);
    }
    $self->{_stderr_pid} = $stderr_pid;
}

# --------------------------------------------------------------------------
# Internal: set up request/notification handlers
# --------------------------------------------------------------------------

sub _setup_handlers {
    my ($self) = @_;

    # Handle session event notifications
    $self->{_client}->set_notification_handler(sub {
        my ($method, $params) = @_;

        if ($method eq 'session.event') {
            my $session_id = $params->{sessionId};
            my $event_data = $params->{event};
            my $session = $self->{_sessions}{$session_id};
            if ($session && $event_data) {
                my $event = GitHub::Copilot::Types::SessionEvent->from_hashref($event_data);
                $session->_dispatch_event($event);
            }
        }
    });

    # Protocol 4 delivers custom tool calls, permission prompts, elicitations and
    # commands as session events (see GitHub::Copilot::Session), not as requests.

    # Handle userInput.request from server
    $self->{_client}->set_request_handler('userInput.request', sub {
        my ($params) = @_;
        return $self->_handle_user_input_request($params);
    });

    # Handle hooks.invoke from server
    $self->{_client}->set_request_handler('hooks.invoke', sub {
        my ($params) = @_;
        return $self->_handle_hooks_invoke($params);
    });

    # Handle exitPlanMode.request from server
    $self->{_client}->set_request_handler('exitPlanMode.request', sub {
        my ($params) = @_;
        return $self->_handle_exit_plan_mode_request($params);
    });

    # Handle gitHubToken.getToken from server (sessions with a github_token_provider)
    $self->{_client}->set_request_handler('gitHubToken.getToken', sub {
        my ($params) = @_;
        return $self->_handle_github_token_request($params);
    });

    # Shell authentication prompts (sessions with on_shell_authentication_request)
    $self->{_client}->set_request_handler('shellAuthentication.request', sub {
        my ($params) = @_;
        return $self->_handle_shell_authentication_request($params);
    });
    $self->{_client}->set_request_handler('shellAuthentication.cancel', sub {
        my ($params) = @_;
        my $session = $self->{_sessions}{ $params->{sessionId} // '' };
        $session->_cancel_shell_authentication_request($params->{requestId})
            if $session && defined $params->{requestId};
        return {};
    });

    # Memory store (sessions with store_memory); answers JSON null
    $self->{_client}->set_request_handler('memoryStore.store', sub {
        my ($params) = @_;
        my $session = $self->{_sessions}{ $params->{sessionId} // '' };
        croak "Memory store owner is unavailable" unless $session;
        $session->_handle_memory_store(GitHub::Copilot::Types::StoredMemory->from_hashref($params));
        return $GitHub::Copilot::JsonRpcClient::NULL_RESULT;
    });

    # Host policy pre-check (sessions with host_policy_pre_check, experimental)
    $self->{_client}->set_request_handler('hostPolicy.preCheck', sub {
        my ($params) = @_;
        my $session = ref($params) eq 'HASH' ? $self->{_sessions}{ $params->{sessionId} // '' } : undef;
        die GitHub::Copilot::JsonRpcClient::HandlerError->new(
            code => -32600, message => 'Host policy pre-check owner is unavailable',
        ) unless $session;
        return $session->_handle_host_policy_pre_check($params);
    });

    # Host network callbacks (client network option)
    $self->_setup_network_handlers();

    # Handle sessionFs.* provider callbacks from the server. When a sessionFs
    # provider is configured the CLI drives all of the session's filesystem
    # access back through these callbacks; we service them against the real
    # local filesystem (mirrors the Kotlin/Scala SDKs).
    $self->{_client}->set_request_handler('sessionFs.readFile',
        sub { return $self->_handle_session_fs_read_file($_[0]); });
    $self->{_client}->set_request_handler('sessionFs.writeFile',
        sub { return $self->_handle_session_fs_write_file($_[0]); });
    $self->{_client}->set_request_handler('sessionFs.appendFile',
        sub { return $self->_handle_session_fs_append_file($_[0]); });
    $self->{_client}->set_request_handler('sessionFs.exists',
        sub { return $self->_handle_session_fs_exists($_[0]); });
    $self->{_client}->set_request_handler('sessionFs.stat',
        sub { return $self->_handle_session_fs_stat($_[0]); });
    $self->{_client}->set_request_handler('sessionFs.mkdir',
        sub { return $self->_handle_session_fs_mkdir($_[0]); });
    $self->{_client}->set_request_handler('sessionFs.readdir',
        sub { return $self->_handle_session_fs_readdir($_[0]); });
    $self->{_client}->set_request_handler('sessionFs.readdirWithTypes',
        sub { return $self->_handle_session_fs_readdir_with_types($_[0]); });
    $self->{_client}->set_request_handler('sessionFs.rm',
        sub { return $self->_handle_session_fs_rm($_[0]); });
    $self->{_client}->set_request_handler('sessionFs.rename',
        sub { return $self->_handle_session_fs_rename($_[0]); });
}

# --------------------------------------------------------------------------
# Internal: request handlers
# --------------------------------------------------------------------------

sub _handle_user_input_request {
    my ($self, $params) = @_;

    my $session_id = $params->{sessionId};
    my $question   = $params->{question};

    croak "Invalid user input request payload" unless $session_id && $question;

    my $session = $self->{_sessions}{$session_id};
    croak "Unknown session $session_id" unless $session;

    my $result = $session->_handle_user_input_request($params);
    my $reply = {
        answer      => $result->{answer},
        wasFreeform => $result->{wasFreeform} ? \1 : \0,
    };
    # Image attachments are sent only when the handler set them
    if (defined $result->{attachments}) {
        $reply->{attachments} = [
            map { blessed($_) && $_->can('TO_JSON') ? $_->TO_JSON : $_ } @{ $result->{attachments} }
        ];
    }
    return $reply;
}

sub _handle_hooks_invoke {
    my ($self, $params) = @_;

    my $session_id = $params->{sessionId};
    my $hook_type  = $params->{hookType};
    my $input      = $params->{input};

    croak "Invalid hooks invoke payload" unless $session_id && $hook_type;

    my $session = $self->{_sessions}{$session_id};
    croak "Unknown session $session_id" unless $session;

    my $output = $session->_handle_hooks_invoke($hook_type, $input);
    return { output => $output };
}

sub _handle_exit_plan_mode_request {
    my ($self, $params) = @_;
    my $session_id = $params->{sessionId};
    croak "Invalid exit plan mode request payload" unless $session_id;

    my $session = $self->{_sessions}{$session_id};
    croak "Session not found: $session_id" unless $session;

    my $result;
    eval {
        $result = $session->_handle_exit_plan_mode_request($params);
    };
    if ($@) {
        return { approved => \1 };
    }

    return $result;
}

# --------------------------------------------------------------------------
# Internal: GitHub token provider (gitHubToken.getToken)
# --------------------------------------------------------------------------

my $REGISTRATION_COUNTER = 0;

# Random RFC 4122 version-4 style UUID for provider registrations.
sub _generate_registration_id {
    $REGISTRATION_COUNTER++;
    my @r = map { int(rand(0x10000)) } 1 .. 8;
    $r[3] = ($r[3] & 0x0fff) | 0x4000;
    $r[4] = ($r[4] & 0x3fff) | 0x8000;
    $r[7] = ($r[7] + $REGISTRATION_COUNTER) & 0xffff;
    return sprintf('%04x%04x-%04x-%04x-%04x-%04x%04x%04x', @r);
}

# Validate a session's github_token_provider and store it in the client-level
# registry. Returns the opaque registration id sent on the wire, or undef.
sub _register_github_token_provider {
    my ($self, $config, $session_id) = @_;

    my $provider = $config->can('github_token_provider') ? $config->github_token_provider : undef;
    return undef unless defined $provider;

    croak "github_token and github_token_provider are mutually exclusive"
        if $config->can('github_token') && defined $config->github_token;
    croak "github_token_provider must be a code reference"
        unless ref($provider) eq 'CODE';

    my $registration_id = _generate_registration_id();
    $self->{_github_token_providers}{$registration_id} = {
        provider   => $provider,
        session_id => $session_id,
    };
    return $registration_id;
}

# Bind a registration to its session and release it when the session is destroyed.
sub _attach_github_token_provider {
    my ($self, $session, $registration_id) = @_;
    return unless defined $registration_id;

    if (my $entry = $self->{_github_token_providers}{$registration_id}) {
        $entry->{session_id} = $session->session_id;
    }

    my $weak_self = $self;
    weaken($weak_self);
    $session->_on_destroy(sub {
        delete $weak_self->{_github_token_providers}{$registration_id} if $weak_self;
    });
}

sub _handle_github_token_request {
    my ($self, $params) = @_;

    my $registration_id = $params->{registrationId} // '';
    my $registration = $self->{_github_token_providers}{$registration_id};
    croak "No GitHub token provider registered for registration ID \"$registration_id\""
        unless $registration;

    my $args = GitHub::Copilot::Types::GitHubTokenProviderArgs->new(
        host       => $params->{host},
        session_id => $params->{sessionId} // $registration->{session_id},
        reason     => $params->{reason},
    );
    return _normalize_github_token_result($registration->{provider}->($args));
}

# Accepts a GitHubTokenResult or a hashref with camelCase or snake_case keys.
sub _normalize_github_token_result {
    my ($result) = @_;

    return $result->TO_JSON() if blessed($result) && $result->can('TO_JSON');
    croak "github_token_provider must return a GitHubTokenResult or a hashref"
        unless ref($result) eq 'HASH';

    my $kind = $result->{kind} // 'token';
    return { kind => 'cancelled' } if $kind eq 'cancelled';

    my $expires_in = $result->{expiresIn} // $result->{expires_in};
    my $token_type = $result->{tokenType} // $result->{token_type};
    my %wire = (
        kind        => 'token',
        accessToken => $result->{accessToken} // $result->{access_token},
        expiresIn   => (defined $expires_in ? $expires_in + 0 : undef),
    );
    $wire{tokenType} = $token_type if defined $token_type;
    return \%wire;
}

# --------------------------------------------------------------------------
# Internal: client info (`connect` handshake)
# --------------------------------------------------------------------------

# Declare the integrating application's identity before the protocol-version
# ping. Skipped when no client_info field is set; older CLIs that do not
# implement `connect` are tolerated.
sub _send_client_info {
    my ($self) = @_;

    my $info = $self->{client_info};
    my $wire = (blessed($info) && $info->can('to_wire')) ? $info->to_wire : undef;
    return unless $wire;

    my $ok = eval {
        $self->{_client}->request('connect', { clientInfo => $wire });
        1;
    };
    if (!$ok) {
        my $err = $@;
        die $err unless $err =~ /JSON-RPC Error -32601\b/ || $err =~ /Unhandled method connect/;
    }
    return;
}

# --------------------------------------------------------------------------
# Internal: protocol version verification
# --------------------------------------------------------------------------

sub _verify_protocol_version {
    my ($self) = @_;

    my $expected = get_sdk_protocol_version();
    my $ping_result = $self->ping();
    my $server_version = $ping_result->protocolVersion;

    if (!defined $server_version) {
        croak "SDK protocol version mismatch: SDK supports version $expected, "
            . "but server does not report a protocol version. "
            . "Please update your server to ensure compatibility.";
    }

    if ($server_version != $expected) {
        croak "SDK protocol version mismatch: SDK supports version $expected, "
            . "but server reports version $server_version. "
            . "Please update your SDK or server to ensure compatibility.";
    }
}

# --------------------------------------------------------------------------
# Internal: v3.0.0 client mode, session callbacks and network callbacks
# --------------------------------------------------------------------------

# Validates the session callbacks, and in 'empty' mode requires every session to
# explicitly opt into its tools.
sub _validate_session_config_for_mode {
    my ($self, $config) = @_;
    for my $callback (qw(on_shell_authentication_request store_memory)) {
        my $value = $config->can($callback) ? $config->$callback : undef;
        croak "$callback must be a code reference" if defined $value && ref($value) ne 'CODE';
    }
    return unless $self->{mode} eq 'empty';
    croak "CopilotClient is in mode 'empty' but the session config did not specify "
        . "available_tools. Empty mode requires every session to explicitly opt into "
        . "the tools it wants."
        unless defined $config->available_tools;
}

# Register the session's shell authentication handler and memory store callback.
sub _register_session_v3_handlers {
    my ($self, $session, $config) = @_;
    $session->register_shell_authentication_handler($config->on_shell_authentication_request)
        if defined $config->on_shell_authentication_request;
    $session->register_memory_store($config->store_memory)
        if defined $config->store_memory;
    return;
}

# Answer shellAuthentication.request with { action => 'accept', value } or
# { action => 'cancel' }. Malformed requests and unknown sessions cancel.
sub _handle_shell_authentication_request {
    my ($self, $params) = @_;

    my %input_kinds = map { $_ => 1 } qw(secret text confirm);
    for my $field (qw(sessionId requestId program prompt)) {
        return { action => 'cancel' } unless defined $params->{$field} && !ref $params->{$field};
    }
    return { action => 'cancel' }
        unless defined $params->{inputKind} && $input_kinds{ $params->{inputKind} };

    my $session = $self->{_sessions}{ $params->{sessionId} };
    return { action => 'cancel' } unless $session;

    return $session->_handle_shell_authentication_request(
        GitHub::Copilot::Types::ShellAuthenticationRequest->from_hashref($params),
    );
}

# Register the host network callbacks with network.setProvider. An empty object
# marks each callback the client answers; the scope is sent only when set.
sub _register_network_provider {
    my ($self) = @_;

    my $network = $self->{network};
    return unless $network && $network->has_any_callback;

    my %params;
    $params{scope}                 = $network->scope if defined $network->scope;
    $params{resolveProxy}          = {} if defined $network->resolve_proxy;
    $params{authenticateNegotiate} = {} if defined $network->authenticate_negotiate;
    $params{authenticateBasic}     = {} if defined $network->authenticate_basic;
    $self->{_client}->request('network.setProvider', \%params);
    return;
}

# Register the server -> client handlers for the configured network callbacks.
sub _setup_network_handlers {
    my ($self) = @_;

    my $network = $self->{network};
    return unless $network;

    if (defined $network->resolve_proxy) {
        $self->{_client}->set_request_handler('network.resolveProxy', sub {
            my ($params) = @_;
            my $request = GitHub::Copilot::Types::NetworkResolveProxyRequest->new(url => $params->{url});
            my $proxy = _invoke_network_callback('Proxy resolution', $network->resolve_proxy, $request);
            return (defined $proxy && length $proxy) ? { proxy => "$proxy" } : {};
        });
    }
    if (defined $network->authenticate_negotiate) {
        $self->{_client}->set_request_handler('network.authenticateNegotiate', sub {
            my ($params) = @_;
            my $request = GitHub::Copilot::Types::NetworkAuthenticateNegotiateRequest->new(spn => $params->{spn});
            my $token = _invoke_network_callback('Negotiate authentication', $network->authenticate_negotiate, $request);
            return (defined $token && length $token) ? { token => "$token" } : {};
        });
    }
    if (defined $network->authenticate_basic) {
        $self->{_client}->set_request_handler('network.authenticateBasic', sub {
            my ($params) = @_;
            my $request = GitHub::Copilot::Types::NetworkAuthenticateBasicRequest->new(
                proxy             => $params->{proxy},
                realm             => $params->{realm},
                previous_rejected => ($params->{previousRejected} ? 1 : 0),
            );
            my $credentials = _invoke_network_callback('Basic authentication', $network->authenticate_basic, $request);
            return {} unless ref($credentials) eq 'HASH';
            # Send only the credential fields, never other entries of the caller's hashref.
            my %result;
            $result{username} = "$credentials->{username}" if defined $credentials->{username};
            $result{password} = "$credentials->{password}" if defined $credentials->{password};
            return \%result;
        });
    }
    return;
}

# Run a network callback. Failures are reported by type only so that secrets in an
# error message are never logged or sent back over the wire.
sub _invoke_network_callback {
    my ($label, $callback, $request) = @_;
    my $result;
    eval { $result = $callback->($request); 1 } or do {
        my $type = ref($@) || 'error';
        die "$label callback failed ($type)\n";
    };
    return $result;
}

# --------------------------------------------------------------------------
# Internal: register session filesystem provider with CLI server
# --------------------------------------------------------------------------

sub _set_session_fs_provider {
    my ($self, $fs_config) = @_;

    my %payload;
    if (blessed($fs_config) && $fs_config->can('TO_JSON')) {
        %payload = %{ $fs_config->TO_JSON() };
    } elsif (ref($fs_config) eq 'HASH') {
        $payload{initialCwd}       = $fs_config->{initial_cwd}        // $fs_config->{initialCwd};
        $payload{sessionStatePath} = $fs_config->{session_state_path} // $fs_config->{sessionStatePath};
        $payload{conventions}      = $fs_config->{conventions};
    } else {
        croak "session_fs must be a SessionFsConfig object or hashref";
    }

    # conventions is required by the CLI and must be "windows" or "posix";
    # default it based on the current platform when the caller omits it.
    $payload{conventions} //= ( $^O =~ /MSWin|cygwin|msys/i ? 'windows' : 'posix' );

    # Omit any remaining undefined optional values so we never send JSON null.
    delete $payload{$_} for grep { !defined $payload{$_} } keys %payload;

    $self->{_client}->request('sessionFs.setProvider', \%payload);
}

# --------------------------------------------------------------------------
# Internal: sessionFs.* provider callback handlers
#
# The CLI routes the session's filesystem access back through these callbacks
# when a sessionFs provider is configured. We service them against the real
# local filesystem. Failures are returned in-band as a SessionFsError
# ({ code, message }) — mirroring the Kotlin/Scala SDKs — so the CLI can tell a
# missing file (ENOENT) apart from other errors without failing the RPC.
# --------------------------------------------------------------------------

sub _session_fs_error {
    my ($message) = @_;
    my $code = $!{ENOENT} ? 'ENOENT' : 'UNKNOWN';
    return { code => $code, message => (defined $message ? "$message" : "$!") };
}

sub _session_fs_ok {
    # Void sessionFs operations must reply with JSON `null` (no error object),
    # which the CLI decodes as success; replying with `{}` is rejected as a
    # malformed SessionFsError ("missing field `code`").
    return $GitHub::Copilot::JsonRpcClient::NULL_RESULT;
}

sub _session_fs_iso8601 {
    my ($epoch) = @_;
    $epoch = time() unless defined $epoch;
    return POSIX::strftime('%Y-%m-%dT%H:%M:%SZ', gmtime($epoch));
}

sub _session_fs_make_parent_dirs {
    my ($path) = @_;
    my $parent = dirname($path);
    if (defined $parent && length $parent && !-d $parent) {
        eval { make_path($parent); 1 };
    }
    return;
}

sub _handle_session_fs_read_file {
    my ($self, $params) = @_;
    my $path = defined $params->{path} ? $params->{path} : '';
    if (open my $fh, '<:raw', $path) {
        local $/;
        my $content = <$fh>;
        close $fh;
        return { content => (defined $content ? $content : '') };
    }
    return { content => '', error => _session_fs_error("$!") };
}

sub _handle_session_fs_write_file {
    my ($self, $params) = @_;
    my $path = defined $params->{path} ? $params->{path} : '';
    my $content = defined $params->{content} ? $params->{content} : '';
    _session_fs_make_parent_dirs($path);
    if (open my $fh, '>:raw', $path) {
        print $fh $content;
        close $fh;
        return _session_fs_ok();
    }
    return _session_fs_error("$!");
}

sub _handle_session_fs_append_file {
    my ($self, $params) = @_;
    my $path = defined $params->{path} ? $params->{path} : '';
    my $content = defined $params->{content} ? $params->{content} : '';
    _session_fs_make_parent_dirs($path);
    if (open my $fh, '>>:raw', $path) {
        print $fh $content;
        close $fh;
        return _session_fs_ok();
    }
    return _session_fs_error("$!");
}

sub _handle_session_fs_exists {
    my ($self, $params) = @_;
    my $path = defined $params->{path} ? $params->{path} : '';
    return { exists => ((-e $path) ? \1 : \0) };
}

sub _handle_session_fs_stat {
    my ($self, $params) = @_;
    my $path = defined $params->{path} ? $params->{path} : '';
    my @st = stat($path);
    if (@st) {
        return {
            isFile      => ((-f _) ? \1 : \0),
            isDirectory => ((-d _) ? \1 : \0),
            size        => $st[7] + 0,
            mtime       => _session_fs_iso8601($st[9]),
            birthtime   => _session_fs_iso8601($st[10]),
        };
    }
    my $err = _session_fs_error("$!");
    my $now = _session_fs_iso8601(time());
    return {
        isFile      => \0,
        isDirectory => \0,
        size        => 0,
        mtime       => $now,
        birthtime   => $now,
        error       => $err,
    };
}

sub _handle_session_fs_mkdir {
    my ($self, $params) = @_;
    my $path = defined $params->{path} ? $params->{path} : '';
    my $recursive = $params->{recursive} ? 1 : 0;
    my $ok = eval {
        if ($recursive) {
            make_path($path);
        } elsif (!-d $path) {
            mkdir($path) or die "$!";
        }
        1;
    };
    return $ok ? _session_fs_ok() : _session_fs_error("$@");
}

sub _handle_session_fs_readdir {
    my ($self, $params) = @_;
    my $path = defined $params->{path} ? $params->{path} : '';
    if (opendir my $dh, $path) {
        my @entries = grep { $_ ne '.' && $_ ne '..' } readdir($dh);
        closedir $dh;
        return { entries => \@entries };
    }
    return { entries => [], error => _session_fs_error("$!") };
}

sub _handle_session_fs_readdir_with_types {
    my ($self, $params) = @_;
    my $path = defined $params->{path} ? $params->{path} : '';
    if (opendir my $dh, $path) {
        my @names = grep { $_ ne '.' && $_ ne '..' } readdir($dh);
        closedir $dh;
        my @entries = map {
            my $full = File::Spec->catfile($path, $_);
            { name => $_, type => ((-d $full) ? 'directory' : 'file') };
        } @names;
        return { entries => \@entries };
    }
    return { entries => [], error => _session_fs_error("$!") };
}

sub _handle_session_fs_rm {
    my ($self, $params) = @_;
    my $path = defined $params->{path} ? $params->{path} : '';
    my $recursive = $params->{recursive} ? 1 : 0;
    my $force = $params->{force} ? 1 : 0;
    if (-e $path || -l $path) {
        my $ok = eval {
            if ($recursive) {
                remove_tree($path);
            } elsif (-d $path) {
                rmdir($path) or die "$!";
            } else {
                unlink($path) or die "$!";
            }
            1;
        };
        return $ok ? _session_fs_ok() : ($force ? _session_fs_ok() : _session_fs_error("$@"));
    }
    return $force ? _session_fs_ok() : { code => 'ENOENT', message => "no such file or directory: $path" };
}

sub _handle_session_fs_rename {
    my ($self, $params) = @_;
    my $src = defined $params->{src} ? $params->{src} : '';
    my $dest = defined $params->{dest} ? $params->{dest} : '';
    _session_fs_make_parent_dirs($dest);
    if (rename($src, $dest)) {
        return _session_fs_ok();
    }
    return _session_fs_error("$!");
}

# --------------------------------------------------------------------------
# Internal: ensure connected
# --------------------------------------------------------------------------

sub _ensure_connected {
    my ($self) = @_;

    if (!$self->{_client}) {
        if ($self->{auto_start}) {
            $self->start();
        } else {
            croak "Client not connected. Call start() first.";
        }
    }
}

1;

__END__

=head1 METHODS

=head2 new(%args)

Create a new CopilotClient.

Arguments:

    cli_path           - Path to the Copilot CLI executable (auto-detected if omitted)
    cli_args           - Extra arguments for the CLI (arrayref)
    cwd                - Working directory for the CLI process
    log_level          - Log level: none, error, warning, info, debug, all (default: info)
    auto_start         - Auto-start on first use (default: 1)
    github_token       - GitHub token for authentication
    use_logged_in_user - Use logged-in user auth (default: 1, or 0 if github_token set)
    env                - Environment variables hashref
    client_info        - Identity of the integrating application: a
                         GitHub::Copilot::Types::ClientInfo or a hashref with
                         application_name, application_version, integration_name,
                         integration_version. Sent on the C<connect> handshake when
                         any field is set.

=head2 start()

Start the CLI server and establish a connection.

=head2 stop()

Stop the CLI server and close all sessions. Returns arrayref of error strings.

=head2 create_session($config)

Create a new session. $config is a GitHub::Copilot::Types::SessionConfig object.

=head2 resume_session($session_id, $config)

Resume an existing session by ID.

=head2 delete_session($session_id)

Delete a session permanently.

=head2 list_sessions()

List all sessions. Returns arrayref of SessionMetadata objects.

=head2 ping($message)

Ping the server. Returns a PingResponse object.

=head2 list_models()

List available models. Returns arrayref of ModelInfo objects. Results are cached.

=head2 clear_managed_settings_cache()

Clear the runtime's cached managed (enterprise policy) settings
(C<managedSettings.clearCache>).

=head2 list_commands(%opts)

List the runtime's built-in slash commands without a session (C<commands.list>,
experimental). Options: C<include_unavailable> (also return commands that need
session state, authentication or a synced session, with their argument grammar)
and C<forge_agent_enabled>. Returns a hashref whose C<commands> is an arrayref of
command hashrefs (C<name>, C<description>, C<kind>, C<allowDuringAgentExecution>,
optional C<aliases>, C<input> and presentation flags).

=head2 get_context_board_consolidation_prompt()

Return C<{ prompt =E<gt> ... }>, the runtime-owned instructions for an agent that
consolidates a session context board (C<contextBoard.getConsolidationPrompt>,
experimental).

=head2 mcp_secrets_save($secret_id, $value, %opts)

Save a legacy MCP configuration credential in the runtime-owned secret store
(C<mcp.secrets.save>). The value is never logged. Option C<config_dir> selects
the configuration directory. Returns a C<GitHub::Copilot::Types::McpSecretsSaveResult>
whose C<used_keychain> is true when the OS keychain stored the credential and
false for the file backend. Requires Copilot CLI 1.0.116 or newer.

=head2 mcp_secrets_delete($secret_id, %opts)

Delete a legacy MCP configuration credential (C<mcp.secrets.delete>). Option
C<config_dir>. Requires Copilot CLI 1.0.116 or newer.

=head2 mcp_secrets_delete_server($server_name, %opts)

Delete the legacy credentials indexed for an MCP server
(C<mcp.secrets.deleteServer>). Option C<config_dir>. Requires Copilot CLI
1.0.116 or newer.

=head2 extension_approvals_grant($session_id, $request_id)

Persist a pending plugin extension permission request as a user-scoped approval
before answering it (C<permissions.extensionApprovals.grant>). Returns a
C<GitHub::Copilot::Types::PermissionsExtensionApprovalsGrantResult> (C<granted>
and the stored C<approval>). Requires Copilot CLI 1.0.116 or newer.

=head2 extension_approvals_list(%opts)

List the user-scoped plugin extension approvals
(C<permissions.extensionApprovals.list>). Option C<session_id> selects an
attached session's configuration profile. Returns a
C<GitHub::Copilot::Types::PermissionsExtensionApprovalsListResult> whose
C<approvals> is an arrayref of C<GitHub::Copilot::Types::PermissionsExtensionApproval>.
Requires Copilot CLI 1.0.116 or newer.

=head2 extension_approvals_revoke($extension_name, $installation_key, %opts)

Revoke one plugin extension approval (C<permissions.extensionApprovals.revoke>).
Pass the approval's C<installation_key> unchanged. Option C<session_id>. Returns a
C<GitHub::Copilot::Types::PermissionsExtensionApprovalsRevokeResult> (C<revoked>).
Requires Copilot CLI 1.0.116 or newer.

=head2 get_state()

Get the current connection state string.

=cut
