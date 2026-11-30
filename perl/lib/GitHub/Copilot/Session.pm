package GitHub::Copilot::Session;
# Copyright (c) Microsoft Corporation. All rights reserved.

use strict;
use warnings;
use Carp qw(croak);
use JSON::PP;
use Scalar::Util qw(blessed);
use Time::HiRes qw(time sleep);

use GitHub::Copilot::Types;
use GitHub::Copilot::JsonRpcClient ();

=head1 NAME

GitHub::Copilot::Session - A single conversation session with the Copilot CLI

=head1 DESCRIPTION

Represents a single conversation session. Sessions maintain conversation state,
handle events, manage tool execution, and support permission and hook handlers.

Sessions are created via C<< GitHub::Copilot::Client->create_session() >> or
resumed via C<< GitHub::Copilot::Client->resume_session() >>.

=cut

my $json = JSON::PP->new->utf8->canonical->allow_blessed->convert_blessed;

sub new {
    my ($class, %args) = @_;

    my $self = bless {
        session_id         => $args{session_id} // croak("session_id required"),
        _client            => $args{client}     // croak("client required"),
        workspace_path     => $args{workspace_path},
        _event_handlers    => [],
        _tool_handlers     => {},
        _permission_handler => undef,
        _user_input_handler => undef,
        _hooks             => undef,
        _exit_plan_mode_handler => undef,
        _trace_context_provider => undef,
        _shell_authentication_handler => undef,
        # request id => 1 once cancelled (0 while the handler runs)
        _pending_shell_authentications => {},
        _memory_store_handler => undef,
        _destroy_callbacks => [],
        _elicitation_handler => undef,
        # command name => code ref (SessionConfig->commands)
        _command_handlers  => {},
        _mcp_auth_handler  => undef,
        # { on_request => CODE, policy_revision => N } (host_policy_pre_check)
        _host_policy_pre_check => undef,
        # external tool request id => token while its handler runs and has not answered
        _pending_external_tools => {},
        _disconnected      => 0,
    }, $class;

    return $self;
}

# --------------------------------------------------------------------------
# Accessors
# --------------------------------------------------------------------------

sub session_id     { return $_[0]->{session_id} }
sub id             { return $_[0]->{session_id} }
sub workspace_path { return $_[0]->{workspace_path} }

# --------------------------------------------------------------------------
# Sending messages
# --------------------------------------------------------------------------

sub send {
    my ($self, $options) = @_;

    my $prompt = ref($options) && blessed($options) ? $options->prompt : $options->{prompt};
    my $attachments;
    my $mode;
    my $response_format;
    my $image_options;
    my $agent_mode;
    my $display_prompt;
    my $request_headers;
    my $source;
    my $response_schema;
    my $client_turn_id;

    if (ref($options) && blessed($options)) {
        $attachments     = $options->attachments;
        $mode            = $options->mode;
        $response_format = $options->response_format if $options->can('response_format');
        $image_options   = $options->image_options   if $options->can('image_options');
        $agent_mode      = $options->agent_mode      if $options->can('agent_mode');
        $display_prompt  = $options->display_prompt   if $options->can('display_prompt');
        $request_headers = $options->request_headers  if $options->can('request_headers');
        $source          = $options->source           if $options->can('source');
        $response_schema = $options->response_schema  if $options->can('response_schema');
        $client_turn_id  = $options->client_turn_id   if $options->can('client_turn_id');
    } else {
        $attachments     = $options->{attachments};
        $mode            = $options->{mode};
        $response_format = $options->{response_format};
        $image_options   = $options->{image_options};
        $agent_mode      = $options->{agent_mode};
        $display_prompt  = $options->{display_prompt};
        $request_headers = $options->{request_headers};
        $source          = $options->{source};
        $response_schema = $options->{response_schema};
        $client_turn_id  = $options->{client_turn_id};
    }

    my %payload = (
        sessionId => $self->{session_id},
        prompt    => $prompt,
    );
    # Message provenance: 'user', 'system' or 'agent-<id>' (see MessageSource)
    $payload{source}         = $source          if defined $source;
    # Opaque caller-chosen turn identifier, echoed on the turn's events
    $payload{clientTurnId}   = $client_turn_id  if defined $client_turn_id;
    $payload{attachments}    = $attachments     if defined $attachments;
    $payload{mode}           = $mode            if defined $mode;
    if (defined $response_schema) {
        # Structured output takes precedence over the legacy string response format.
        $payload{responseFormat} = {
            type       => 'json_schema',
            jsonSchema => { name => 'response', strict => \1, schema => $response_schema },
        };
    } elsif (defined $response_format) {
        $payload{responseFormat} = $response_format;
    }
    $payload{imageOptions}   = $image_options   if defined $image_options;
    # Per-message overrides (upstream sync)
    $payload{agentMode}      = $agent_mode      if defined $agent_mode;
    $payload{displayPrompt}  = $display_prompt  if defined $display_prompt;
    $payload{requestHeaders} = $request_headers if defined $request_headers;

    # Inject trace context if provider is available
    if ($self->{_trace_context_provider}) {
        eval {
            my $tc = $self->{_trace_context_provider}->();
            if ($tc) {
                my $tp = ref($tc) && $tc->can('traceparent') ? $tc->traceparent : $tc->{traceparent};
                my $ts = ref($tc) && $tc->can('tracestate') ? $tc->tracestate : $tc->{tracestate};
                $payload{traceparent} = $tp if defined $tp;
                $payload{tracestate}  = $ts if defined $ts;
            }
        };
    }

    my $response = $self->{_client}->request('session.send', \%payload);
    return $response->{messageId};
}

sub send_and_wait {
    my ($self, $options, $timeout) = @_;
    $timeout //= 60;

    my $idle_received = 0;
    my $error_event;
    my $last_assistant_message;

    # Register event handler BEFORE sending to avoid race condition
    my $unsubscribe = $self->on(sub {
        my ($event) = @_;
        if ($event->type eq 'assistant.message') {
            $last_assistant_message = $event;
        } elsif ($event->type eq 'session.idle') {
            $idle_received = 1;
        } elsif ($event->type eq 'session.error') {
            $error_event = $event;
            $idle_received = 1;  # Also unblock on error
        }
    });

    eval {
        $self->send($options);

        my $deadline = time() + $timeout;

        while (!$idle_received) {
            # Process incoming messages from the JSON-RPC client
            $self->{_client}->process_incoming();

            if (time() > $deadline) {
                croak "Timeout after ${timeout}s waiting for session.idle";
            }

            # Small sleep to avoid busy-waiting
            sleep(0.01);
        }
    };
    my $err = $@;

    # Always unsubscribe
    $unsubscribe->();

    if ($err) {
        die $err;
    }

    if ($error_event) {
        my $msg = $error_event->data->{message} // 'Unknown session error';
        croak "Session error: $msg";
    }

    return $last_assistant_message;
}

# Send a message requesting structured output and wait until the session is idle.
# Sets response_schema, waits via send_and_wait, and returns the final assistant
# content decoded from JSON. $options may be a MessageOptions object, an options
# hashref, or a prompt string.
sub send_and_wait_structured {
    my ($self, $options, $schema, $timeout) = @_;
    croak "schema is required" unless defined $schema;

    my %opts;
    if (blessed($options)) {
        for my $field (qw(prompt attachments mode response_format image_options
                          request_headers agent_mode display_prompt source client_turn_id)) {
            next unless $options->can($field);
            my $value = $options->$field;
            $opts{$field} = $value if defined $value;
        }
    } elsif (ref($options) eq 'HASH') {
        %opts = %$options;
    } else {
        %opts = (prompt => $options);
    }
    $opts{response_schema} = $schema;

    my $event = $self->send_and_wait(\%opts, $timeout);
    my $content = $event ? $event->data->{content} : undef;
    croak "The requested run completed without a structured assistant response"
        unless defined $content && $content =~ /\S/;

    return JSON::PP->new->allow_nonref->decode($content);
}

# --------------------------------------------------------------------------
# Event subscription
# --------------------------------------------------------------------------

sub on {
    my ($self, $handler) = @_;
    croak "handler must be a code reference" unless ref($handler) eq 'CODE';

    push @{ $self->{_event_handlers} }, $handler;

    # Return unsubscribe function
    return sub {
        $self->{_event_handlers} = [
            grep { $_ != $handler } @{ $self->{_event_handlers} }
        ];
    };
}

sub _dispatch_event {
    my ($self, $event) = @_;

    for my $handler (@{ $self->{_event_handlers} }) {
        eval { $handler->($event) };
        if ($@) {
            warn "Error in session event handler: $@";
        }
    }

    # Protocol 4 delivers tool calls, permission prompts, elicitations, commands and
    # MCP OAuth requests as broadcast events that this client answers with session
    # RPCs. Run them after the observers so they see the request before its outcome.
    eval { $self->_handle_broadcast_event($event); 1 }
        or warn "[CopilotSDK] Failed to handle " . $event->type . " event: $@";
}

# Internal: answer the broadcast request events this session owns.
sub _handle_broadcast_event {
    my ($self, $event) = @_;
    return if $self->{_disconnected};

    my $type = $event->type;
    my $data = ref($event->data) eq 'HASH' ? $event->data : {};

    if ($type eq 'external_tool.requested') {
        # Another connection owns tools declared without a handler.
        return if defined $data->{hasHandler} && !$data->{hasHandler};
        my ($request_id, $tool_name) = @{$data}{qw(requestId toolName)};
        return unless _is_string($request_id) && _is_string($tool_name);
        my $handler = $self->{_tool_handlers}{$tool_name} or return;
        $self->_execute_tool_and_respond($data, $handler);
    } elsif ($type eq 'external_tool.completed') {
        # Settled elsewhere (another connection answered first): stop tracking it.
        my $request_id = $data->{requestId};
        delete $self->{_pending_external_tools}{$request_id} if _is_string($request_id);
    } elsif ($type eq 'permission.requested') {
        return if $data->{resolvedByHook};
        return unless $self->{_permission_handler} && _is_string($data->{requestId});
        $self->_execute_permission_and_respond($data);
    } elsif ($type eq 'elicitation.requested') {
        return unless $self->{_elicitation_handler} && _is_string($data->{requestId});
        $self->_handle_elicitation_request($data);
    } elsif ($type eq 'command.execute') {
        return unless _is_string($data->{requestId});
        $self->_execute_command_and_respond($data);
    } elsif ($type eq 'mcp.oauth_required') {
        return unless $self->{_mcp_auth_handler} && _is_string($data->{requestId}) && length $data->{requestId};
        $self->_execute_mcp_auth_and_respond($data);
    }
    return;
}

sub _is_string { return defined $_[0] && !ref $_[0] }

# Message of an error for the wire: the text without Perl's " at FILE line N."
# suffix, never empty.
sub _error_text {
    my ($err) = @_;
    my $text = (blessed($err) && $err->can('message')) ? $err->message : $err;
    $text = defined $text ? "$text" : '';
    $text =~ s/\s+\z//;
    $text =~ s/^(.*) at \S.*? line \d+(?:, <[^>]*> (?:line|chunk) \d+)?\.\z/$1/s;
    return length $text ? $text : 'Error';
}

# Internal: claim an external tool request for answering. False when the request
# completed elsewhere, the session was destroyed, or another run owns it.
sub _claim_external_tool {
    my ($self, $request_id, $token) = @_;
    my $pending = $self->{_pending_external_tools}{$request_id};
    return 0 if $self->{_disconnected} || !$pending || $pending != $token;
    delete $self->{_pending_external_tools}{$request_id};
    return 1;
}

# Internal: run a tool handler for an external_tool.requested event and answer
# with session.tools.handlePendingToolCall.
sub _execute_tool_and_respond {
    my ($self, $data, $handler) = @_;
    my $request_id = $data->{requestId};
    return if $self->{_disconnected} || $self->{_pending_external_tools}{$request_id};
    my $token = {};
    $self->{_pending_external_tools}{$request_id} = $token;

    my $client = $self->{_client};
    my $session_id = $self->{session_id};
    my $invocation = GitHub::Copilot::Types::ToolInvocation->new(
        sessionId   => $session_id,
        toolCallId  => $data->{toolCallId} // '',
        toolName    => $data->{toolName},
        arguments   => $data->{arguments},
        requestId   => $request_id,
        traceparent => $data->{traceparent},
        tracestate  => $data->{tracestate},
    );
    $invocation->_progress_reporter(sub {
        my ($message) = @_;
        return if $self->{_disconnected};
        # Best-effort: older runtimes answer method-not-found, which is ignored.
        eval {
            $client->request('session.tools.reportProgress',
                { sessionId => $session_id, requestId => $request_id, message => $message });
            1;
        };
        return;
    });

    my $result;
    my $ok = eval { $result = $handler->($data->{arguments}, $invocation); 1 };
    my $handler_error = $@;
    # A handler can keep its invocation; reporting ends when the handler returns.
    $invocation->_progress_reporter(undef);

    my $claimed = 0;
    my $message;
    if ($ok) {
        my $wire = _normalize_tool_result($result);
        if (!eval { $json->encode($wire); 1 }) {
            # An unencodable result would leave the call unanswered; answer the error instead.
            $ok = 0;
            $handler_error = "failed to serialize tool result: " . _error_text($@);
        } elsif ($self->_claim_external_tool($request_id, $token)) {
            $claimed = 1;
            my $sent = eval {
                $client->request('session.tools.handlePendingToolCall',
                    { sessionId => $session_id, requestId => $request_id, result => $wire });
                1;
            };
            # A { success => false } answer means another connection answered first.
            return if $sent;
            return if $self->{_disconnected};
            $message = _error_text($@);
            warn "[CopilotSDK] External tool result delivery failed (session $session_id, "
                . "request $request_id): $message\n";
        } else {
            return;
        }
    }
    if (!$ok) {
        return unless $self->_claim_external_tool($request_id, $token);
        $message = _error_text($handler_error);
    }

    # Handler errors are initial replies, so a failed delivery is retried once; a
    # fallback after a failed result delivery is sent once.
    for my $attempt (0 .. ($claimed ? 0 : 1)) {
        my $sent = eval {
            $client->request('session.tools.handlePendingToolCall',
                { sessionId => $session_id, requestId => $request_id, error => $message });
            1;
        };
        return if $sent;
        return if $claimed || $attempt > 0 || $self->{_disconnected};
        $message = _error_text($@);
        warn "[CopilotSDK] External tool error delivery failed (session $session_id, "
            . "request $request_id): $message\n";
    }
    return;
}

# Internal: the wire result for a tool handler's return value. A string becomes a
# success result, a ToolResultObject (or a hashref with textResultForLlm and
# resultType) passes through, undef is a failure, anything else is JSON-encoded.
sub _normalize_tool_result {
    my ($result) = @_;

    if (!defined $result) {
        return {
            textResultForLlm => 'Tool returned no result',
            resultType       => 'failure',
            error            => 'tool returned no result',
            toolTelemetry    => {},
        };
    }
    if (blessed($result) && $result->can('textResultForLlm')) {
        return $result->TO_JSON();
    }
    if (ref($result) eq 'HASH' && exists $result->{textResultForLlm} && exists $result->{resultType}) {
        return $result;
    }
    if (!ref($result)) {
        return { textResultForLlm => "$result", resultType => 'success', toolTelemetry => {} };
    }
    my $text = eval { $json->encode($result) } // "$result";
    return { textResultForLlm => $text, resultType => 'success', toolTelemetry => {} };
}

# --------------------------------------------------------------------------
# Tool registration
# --------------------------------------------------------------------------

sub register_tools {
    my ($self, $tools) = @_;
    $self->{_tool_handlers} = {};
    return unless $tools && ref($tools) eq 'ARRAY';

    for my $tool (@$tools) {
        next unless $tool->name && $tool->handler;
        $self->{_tool_handlers}{ $tool->name } = $tool->handler;
    }
}

sub get_tool_handler {
    my ($self, $name) = @_;
    return $self->{_tool_handlers}{$name};
}

# --------------------------------------------------------------------------
# Permission handling
# --------------------------------------------------------------------------

sub register_permission_handler {
    my ($self, $handler) = @_;
    $self->{_permission_handler} = $handler;
}

# Legacy and alias permission result kinds mapped to the protocol 4 decision kinds.
# Any other 'denied...' kind maps to 'reject'.
my %PERMISSION_KIND_ALIASES = (
    'approved'              => 'approve-once',
    'Approved'              => 'approve-once',
    'approve'               => 'approve-once',
    'allow'                 => 'approve-once',
    'approved-for-session'  => 'approve-for-session',
    'approved-for-location' => 'approve-for-location',
    'deny'                  => 'reject',
);

# Internal: the protocol 4 wire decision for a permission handler result (a
# hashref or PermissionRequestResult with a kind, or a kind string). Returns undef
# for 'no-result' (leave the request unanswered); dies on a result without a kind.
sub _permission_result_to_wire {
    my ($result) = @_;
    $result = $result->TO_JSON if blessed($result) && $result->can('TO_JSON');
    my %wire = ref($result) eq 'HASH' ? %$result : (defined $result && !ref $result ? (kind => $result) : ());
    my $kind = $wire{kind};
    die "permission handler returned no result kind\n" unless defined $kind && !ref $kind && length $kind;
    return undef if $kind eq 'no-result';

    my $mapped = $PERMISSION_KIND_ALIASES{$kind} // ($kind =~ /^denied/ ? 'reject' : undef);
    return \%wire unless $mapped;

    # The runtime rejects legacy kinds, so send only the fields of the mapped decision.
    my %decision = (kind => $mapped);
    if ($mapped eq 'reject') {
        $decision{feedback} = $wire{feedback} if defined $wire{feedback} && !ref $wire{feedback};
    } elsif ($mapped eq 'approve-for-session' || $mapped eq 'approve-for-location') {
        $decision{approval}    = $wire{approval}    if defined $wire{approval};
        $decision{locationKey} = $wire{locationKey} if $mapped eq 'approve-for-location' && defined $wire{locationKey};
    }
    return \%decision;
}

# Internal: run the permission handler for a permission.requested event and answer
# with session.permissions.handlePendingPermissionRequest. A failing handler
# answers 'user-not-available'.
sub _execute_permission_and_respond {
    my ($self, $data) = @_;
    my $client     = $self->{_client};
    my $session_id = $self->{session_id};
    my $request_id = $data->{requestId};

    my %context = (session_id => $session_id, request_id => $request_id);
    for my $field ([promptRequest => 'prompt_request'], [agentMode => 'agent_mode'],
                   [permissionMode => 'permission_mode'], [ownerSessionId => 'owner_session_id'],
                   [assistedApprovalAssessment => 'assisted_approval_assessment'],
                   [programToolCallId => 'program_tool_call_id']) {
        $context{ $field->[1] } = $data->{ $field->[0] } if defined $data->{ $field->[0] };
    }

    my $ok = eval {
        my $wire = _permission_result_to_wire(
            $self->{_permission_handler}->($data->{permissionRequest} // {}, \%context)
        );
        if (defined $wire && !$self->{_disconnected}) {
            # A { success => false } answer means the request was already settled.
            $client->request('session.permissions.handlePendingPermissionRequest',
                { sessionId => $session_id, requestId => $request_id, result => $wire });
        }
        1;
    };
    return if $ok || $self->{_disconnected};

    warn "[CopilotSDK] Permission handler or response delivery failed (session $session_id, "
        . "request $request_id): " . _error_text($@) . "\n";
    eval {
        $client->request('session.permissions.handlePendingPermissionRequest',
            { sessionId => $session_id, requestId => $request_id, result => { kind => 'user-not-available' } });
        1;
    };
    return;
}

# --------------------------------------------------------------------------
# Elicitation, commands and MCP OAuth (protocol 4 broadcast events)
# --------------------------------------------------------------------------

sub register_elicitation_handler {
    my ($self, $handler) = @_;
    $self->{_elicitation_handler} = $handler;
}

# Register slash command handlers: an arrayref of CommandDefinition objects or
# hashrefs with name and handler.
sub register_commands {
    my ($self, $commands) = @_;
    $self->{_command_handlers} = {};
    return unless ref($commands) eq 'ARRAY';
    for my $command (@$commands) {
        my ($name, $handler) = blessed($command)
            ? ($command->name, $command->handler)
            : (ref($command) eq 'HASH' ? @{$command}{qw(name handler)} : ());
        $self->{_command_handlers}{$name} = $handler
            if defined $name && ref($handler) eq 'CODE';
    }
}

sub register_mcp_auth_handler {
    my ($self, $handler) = @_;
    $self->{_mcp_auth_handler} = $handler;
}

# Internal: the wire result of an elicitation handler (ElicitationResult, hashref
# with action / content / _meta, or an action string).
sub _elicitation_result_to_wire {
    my ($result) = @_;
    $result = $result->TO_JSON if blessed($result) && $result->can('TO_JSON');
    $result = { action => $result } if defined $result && !ref $result;
    die "elicitation handler returned no action\n"
        unless ref($result) eq 'HASH' && defined $result->{action} && !ref $result->{action};
    my %wire = (action => $result->{action});
    $wire{content} = $result->{content} if defined $result->{content};
    my $meta = $result->{_meta} // $result->{meta};
    $wire{_meta} = $meta if defined $meta;
    return \%wire;
}

# Internal: answer an elicitation.requested event with the handler's result
# (session.ui.handlePendingElicitation); a failure answers 'cancel'.
sub _handle_elicitation_request {
    my ($self, $data) = @_;
    my $client     = $self->{_client};
    my $session_id = $self->{session_id};
    my $request_id = $data->{requestId};

    my $ok = eval {
        my $context = GitHub::Copilot::Types::ElicitationContext->new(
            session_id         => $session_id,
            message            => $data->{message} // '',
            requested_schema   => $data->{requestedSchema},
            mode               => $data->{mode},
            elicitation_source => $data->{elicitationSource},
            url                => $data->{url},
            request_id         => $request_id,
            meta               => $data->{_meta},
        );
        my $wire = _elicitation_result_to_wire($self->{_elicitation_handler}->($context));
        $client->request('session.ui.handlePendingElicitation',
            { sessionId => $session_id, requestId => $request_id, result => $wire });
        1;
    };
    return if $ok || $self->{_disconnected};
    eval {
        $client->request('session.ui.handlePendingElicitation',
            { sessionId => $session_id, requestId => $request_id, result => { action => 'cancel' } });
        1;
    };
    return;
}

# Internal: run the registered handler for a command.execute event and answer with
# session.commands.handlePendingCommand (error on failure or for unknown commands).
sub _execute_command_and_respond {
    my ($self, $data) = @_;
    my $client     = $self->{_client};
    my $session_id = $self->{session_id};
    my $request_id = $data->{requestId};
    my $name       = $data->{commandName} // '';

    my $handler = $self->{_command_handlers}{$name};
    if (!$handler) {
        eval {
            $client->request('session.commands.handlePendingCommand',
                { sessionId => $session_id, requestId => $request_id, error => "Unknown command: $name" });
            1;
        };
        return;
    }

    my $ok = eval {
        $handler->(GitHub::Copilot::Types::CommandContext->new(
            session_id   => $session_id,
            command      => $data->{command} // '',
            command_name => $name,
            args         => $data->{args} // '',
        ));
        return 1 if $self->{_disconnected};
        $client->request('session.commands.handlePendingCommand',
            { sessionId => $session_id, requestId => $request_id });
        1;
    };
    return if $ok || $self->{_disconnected};
    my $message = _error_text($@);
    eval {
        $client->request('session.commands.handlePendingCommand',
            { sessionId => $session_id, requestId => $request_id, error => $message });
        1;
    };
    return;
}

# Internal: the wire answer for an MCP OAuth handler result: a token (an access
# token string, or a hashref with accessToken and optional tokenType / expiresIn),
# { kind => 'cancelled' }, or { kind => 'runtimeRefresh' } when the request
# supports it. Anything else cancels.
sub _mcp_auth_result_to_wire {
    my ($result, $request) = @_;
    $result = $result->TO_JSON if blessed($result) && $result->can('TO_JSON');
    return { kind => 'token', accessToken => $result } if defined $result && !ref $result && length $result;
    return { kind => 'cancelled' } unless ref($result) eq 'HASH';

    my $kind  = $result->{kind} // '';
    my $token = $result->{accessToken} // $result->{access_token};
    return { kind => 'cancelled' } if $kind eq 'cancelled';
    if (defined $token && !ref $token && length $token) {
        my %wire = (kind => 'token', accessToken => $token);
        my $token_type = $result->{tokenType} // $result->{token_type};
        my $expires_in = $result->{expiresIn} // $result->{expires_in};
        $wire{tokenType} = $token_type      if defined $token_type;
        $wire{expiresIn} = $expires_in + 0  if defined $expires_in;
        return \%wire;
    }
    return { kind => 'runtimeRefresh' } if $kind eq 'runtimeRefresh' && $request->{runtimeRefreshSupported};
    return { kind => 'cancelled' };
}

# Internal: answer an mcp.oauth_required event with session.mcp.oauth.handlePendingRequest;
# a failing handler answers 'cancelled'.
sub _execute_mcp_auth_and_respond {
    my ($self, $data) = @_;
    my $client     = $self->{_client};
    my $session_id = $self->{session_id};
    my $request_id = $data->{requestId};

    my $ok = eval {
        my $wire = _mcp_auth_result_to_wire(
            $self->{_mcp_auth_handler}->($data, { session_id => $session_id }), $data,
        );
        $client->request('session.mcp.oauth.handlePendingRequest',
            { sessionId => $session_id, requestId => $request_id, result => $wire });
        1;
    };
    return if $ok || $self->{_disconnected};
    eval {
        $client->request('session.mcp.oauth.handlePendingRequest',
            { sessionId => $session_id, requestId => $request_id, result => { kind => 'cancelled' } });
        1;
    };
    return;
}

# --------------------------------------------------------------------------
# Host policy pre-check and permission RPCs (experimental)
# --------------------------------------------------------------------------

# Internal: register the normalized host_policy_pre_check option
# ({ on_request => CODE, policy_revision => N }).
sub register_host_policy_pre_check {
    my ($self, $options) = @_;
    $self->{_host_policy_pre_check} = $options;
}

# Internal: answer a hostPolicy.preCheck request with
# { decision => 'approve' | 'defer', policyRevision }.
sub _handle_host_policy_pre_check {
    my ($self, $params) = @_;
    my $options = $self->{_host_policy_pre_check};
    die GitHub::Copilot::JsonRpcClient::HandlerError->new(
        code => -32600, message => 'Host policy pre-check owner is unavailable',
    ) if !$options || $self->{_disconnected};

    my $result = $options->{on_request}->(
        GitHub::Copilot::Types::HostPolicyPreCheckRequest->from_hashref($params),
        { session_id => $self->{session_id} },
    );
    $result = $result->TO_JSON if blessed($result) && $result->can('TO_JSON');
    my ($decision, $revision) = ref($result) eq 'HASH'
        ? ($result->{decision}, $result->{policyRevision} // $result->{policy_revision})
        : ($result, undef);
    die "host policy pre-check handler returned no decision\n" unless defined $decision && !ref $decision;
    return { decision => "$decision", policyRevision => 0 + ($revision // $options->{policy_revision}) };
}

# Permission capabilities of this session (session.permissions.getCapabilities):
# a hashref with assistedApproval, bypassPermissions and, on runtimes that
# support it, hostPolicyPreCheck (JSON booleans).
sub get_permission_capabilities {
    my ($self) = @_;
    return $self->{_client}->request(
        'session.permissions.getCapabilities',
        { sessionId => $self->{session_id} },
    );
}

# Apply a patch of permission policy fields (session.permissions.configure), for
# example { approveAllReadPermissionRequests => 1, assistedApprovalInstructions => '...',
# hostPolicyPermissionHandler => 1, hostPolicyPreCheck => { enabled => 1, policyRevision => 3 } }.
# Wire (camelCase) keys; undefined values are omitted and the known boolean fields
# are sent as JSON booleans. Returns the result hashref ({ success }).
sub configure_permissions {
    my ($self, $params) = @_;
    croak "configure_permissions expects a hashref" unless ref($params) eq 'HASH';

    my %wire = (sessionId => $self->{session_id});
    for my $key (keys %$params) {
        my $value = $params->{$key};
        next unless defined $value;
        if ($key =~ /^(?:approveAllToolPermissionRequests|approveAllReadPermissionRequests|hostPolicyPermissionHandler)\z/) {
            $value = _json_bool($value);
        } elsif ($key eq 'hostPolicyPreCheck' && ref($value) eq 'HASH') {
            $value = { %$value };
            $value->{enabled} = _json_bool($value->{enabled}) if defined $value->{enabled};
            $value->{policyRevision} += 0 if defined $value->{policyRevision};
            delete $value->{$_} for grep { !defined $value->{$_} } keys %$value;
        }
        $wire{$key} = $value;
    }
    return $self->{_client}->request('session.permissions.configure', \%wire);
}

sub _json_bool {
    my ($value) = @_;
    return $value if JSON::PP::is_bool($value) || ref($value) eq 'SCALAR';
    return $value ? \1 : \0;
}

# --------------------------------------------------------------------------
# User input handling
# --------------------------------------------------------------------------

sub register_user_input_handler {
    my ($self, $handler) = @_;
    $self->{_user_input_handler} = $handler;
}

sub _handle_user_input_request {
    my ($self, $request) = @_;

    croak "User input requested but no handler registered"
        unless $self->{_user_input_handler};

    my $input_request = GitHub::Copilot::Types::UserInputRequest->from_hashref($request);

    my $result = $self->{_user_input_handler}->(
        $input_request,
        { session_id => $self->{session_id} },
    );

    return $result;
}

# --------------------------------------------------------------------------
# Hooks handling
# --------------------------------------------------------------------------

sub register_hooks {
    my ($self, $hooks) = @_;
    $self->{_hooks} = $hooks;
}

sub _handle_hooks_invoke {
    my ($self, $hook_type, $input) = @_;

    return undef unless $self->{_hooks};

    my %handler_map = (
        preToolUse           => $self->{_hooks}{on_pre_tool_use},
        postToolUse          => $self->{_hooks}{on_post_tool_use},
        userPromptSubmitted  => $self->{_hooks}{on_user_prompt_submitted},
        userPromptTransformed => $self->{_hooks}{on_user_prompt_transformed},
        sessionStart         => $self->{_hooks}{on_session_start},
        sessionEnd           => $self->{_hooks}{on_session_end},
        errorOccurred        => $self->{_hooks}{on_error_occurred},
        subagentStart        => $self->{_hooks}{on_subagent_start},
        subagentStop         => $self->{_hooks}{on_subagent_stop},
    );

    my $handler = $handler_map{$hook_type};
    return undef unless $handler;

    my $result;
    eval {
        $result = $handler->($input, { session_id => $self->{session_id} });
    };
    if ($@) {
        warn "Hook handler error ($hook_type): $@";
        return undef;
    }

    return $result;
}

# --------------------------------------------------------------------------
# Exit plan mode handling
# --------------------------------------------------------------------------

sub register_exit_plan_mode_handler {
    my ($self, $handler) = @_;
    $self->{_exit_plan_mode_handler} = $handler;
}

sub _handle_exit_plan_mode_request {
    my ($self, $request) = @_;

    if (!$self->{_exit_plan_mode_handler}) {
        return { approved => \1 };
    }

    my $result;
    eval {
        my $req = GitHub::Copilot::Types::ExitPlanModeRequest->from_hashref($request);
        $result = $self->{_exit_plan_mode_handler}->($req);
    };
    if ($@) {
        return { approved => \1 };
    }

    return $result;
}

# --------------------------------------------------------------------------
# Trace context provider
# --------------------------------------------------------------------------

sub register_trace_context_provider {
    my ($self, $provider) = @_;
    $self->{_trace_context_provider} = $provider;
}

# Internal: register a callback run once after destroy() releases the session.
sub _on_destroy {
    my ($self, $callback) = @_;
    push @{ $self->{_destroy_callbacks} }, $callback if ref($callback) eq 'CODE';
}

# --------------------------------------------------------------------------
# Shell authentication and memory store (v3.0.0)
# --------------------------------------------------------------------------

sub register_shell_authentication_handler {
    my ($self, $handler) = @_;
    $self->{_shell_authentication_handler} = $handler;
}

# Internal: ask the registered handler for a shell program's credentials. A
# failure, a malformed answer, or a cancellation answers 'cancel' so the program
# fails instead of receiving a wrong value. The answer is never logged.
sub _handle_shell_authentication_request {
    my ($self, $request) = @_;

    my $handler = $self->{_shell_authentication_handler};
    my $request_id = $request->request_id;
    return { action => 'cancel' }
        if !$handler || exists $self->{_pending_shell_authentications}{$request_id};

    $self->{_pending_shell_authentications}{$request_id} = 0;
    my $result = eval { $handler->($request, { session_id => $self->{session_id} }) };
    if ($@) {
        # The error text could contain the answer, so only its type is logged.
        my $type = ref($@) || 'string';
        warn "[CopilotSDK] Shell authentication handler failed ($type)\n";
        $result = undef;
    }
    my $cancelled = delete $self->{_pending_shell_authentications}{$request_id};
    return { action => 'cancel' } if $cancelled;

    $result = $result->TO_JSON if blessed($result) && $result->can('TO_JSON');
    if (ref($result) eq 'HASH'
        && defined $result->{action} && $result->{action} eq 'accept'
        && defined $result->{value} && !ref $result->{value}) {
        return { action => 'accept', value => "$result->{value}" };
    }
    return { action => 'cancel' };
}

# Internal: cancel a pending shell authentication prompt; it then answers 'cancel'.
sub _cancel_shell_authentication_request {
    my ($self, $request_id) = @_;
    $self->{_pending_shell_authentications}{$request_id} = 1
        if exists $self->{_pending_shell_authentications}{$request_id};
}

sub register_memory_store {
    my ($self, $handler) = @_;
    $self->{_memory_store_handler} = $handler;
}

# Internal: hand a memory the agent asked to store to the registered callback.
sub _handle_memory_store {
    my ($self, $memory) = @_;

    my $handler = $self->{_memory_store_handler};
    croak "No memory store is registered" unless $handler;

    eval { $handler->($memory, { session_id => $self->{session_id} }); 1 } or do {
        my $err = $@;
        # The runtime reports a generic failure to the model; keep the cause visible here.
        warn "[CopilotSDK] Memory store callback failed: $err";
        croak "Memory store callback failed";
    };
    return;
}

# Change the session's permission mode ('manual', 'assisted' or 'allow-all'; see
# PermissionMode). Returns a PermissionModeSetResult whose reason explains a
# refusal when known ('managed_policy').
sub set_permission_mode {
    my ($self, $mode) = @_;

    my $result = $self->{_client}->request(
        'session.permissions.setMode',
        { sessionId => $self->{session_id}, mode => $mode },
    );
    return GitHub::Copilot::Types::PermissionModeSetResult->from_hashref(
        ref($result) eq 'HASH' ? $result : {},
    );
}

sub get_metadata {
    my ($self) = @_;

    my $response = $self->{_client}->request(
        'session.getMetadata',
        { sessionId => $self->{session_id} },
    );

    return $response;
}

# --------------------------------------------------------------------------
# Auto routing tier and managed settings
# --------------------------------------------------------------------------

# Change the Auto routing preference without changing the selected model
# (experimental). Pass undef to return to the provider's default routing.
# Returns the result hashref (status, effectiveAutoTier, pendingAutoTier,
# activatingAutoTier, supersededAutoTier).
sub set_auto_tier {
    my ($self, $auto_tier) = @_;

    return $self->{_client}->request(
        'session.model.switchAutoTier',
        { sessionId => $self->{session_id}, autoTier => $auto_tier },
    );
}

# Managed (enterprise policy) settings in effect for this session.
sub get_managed_settings {
    my ($self) = @_;

    return $self->{_client}->request(
        'session.managedSettings.get',
        { sessionId => $self->{session_id} },
    );
}

# Ask the runtime to re-run the managed-settings policy helper for this session.
sub recheck_policy_helper {
    my ($self) = @_;

    return $self->{_client}->request(
        'session.managedSettings.recheckPolicyHelper',
        { sessionId => $self->{session_id} },
    );
}

# --------------------------------------------------------------------------
# Session history
# --------------------------------------------------------------------------

sub get_messages {
    my ($self) = @_;

    my $response = $self->{_client}->request(
        'session.getMessages',
        { sessionId => $self->{session_id} },
    );

    my @events;
    for my $e (@{ $response->{events} // [] }) {
        push @events, GitHub::Copilot::Types::SessionEvent->from_hashref($e);
    }
    return \@events;
}

# --------------------------------------------------------------------------
# Session lifecycle
# --------------------------------------------------------------------------

sub destroy {
    my ($self) = @_;

    # Detach (preserving on-disk state); fall back to session.destroy on CLIs
    # that do not implement session.detach.
    my $detached = eval {
        $self->{_client}->request(
            'session.detach',
            { sessionId => $self->{session_id} },
        );
        1;
    };
    if (!$detached) {
        my $err = $@;
        die $err unless $err =~ /JSON-RPC Error -32601\b/;
        $self->{_client}->request(
            'session.destroy',
            { sessionId => $self->{session_id} },
        );
    }

    $self->{_event_handlers}     = [];
    $self->{_tool_handlers}      = {};
    $self->{_permission_handler} = undef;
    $self->{_user_input_handler} = undef;
    $self->{_hooks}              = undef;
    $self->{_exit_plan_mode_handler} = undef;
    $self->{_trace_context_provider} = undef;
    $self->{_shell_authentication_handler} = undef;
    $self->{_memory_store_handler} = undef;
    $self->{_pending_shell_authentications}{$_} = 1
        for keys %{ $self->{_pending_shell_authentications} };
    $self->_mark_disconnected();

    my @callbacks = @{ $self->{_destroy_callbacks} || [] };
    $self->{_destroy_callbacks} = [];
    for my $callback (@callbacks) {
        eval { $callback->() };
    }
}

# Internal: stop answering runtime requests for this session. In-flight tool calls
# are no longer answered and progress reports become no-ops.
sub _mark_disconnected {
    my ($self) = @_;
    $self->{_disconnected}           = 1;
    $self->{_pending_external_tools} = {};
    $self->{_elicitation_handler}    = undef;
    $self->{_command_handlers}       = {};
    $self->{_mcp_auth_handler}       = undef;
    $self->{_host_policy_pre_check}  = undef;
    return;
}

sub abort {
    my ($self) = @_;

    $self->{_client}->request(
        'session.abort',
        { sessionId => $self->{session_id} },
    );
}

1;

__END__

=head1 METHODS

=head2 new(%args)

Internal constructor. Use C<< $client->create_session() >> instead.

=head2 session_id()

Returns the session ID string.

=head2 workspace_path()

Returns the workspace path (undef if infinite sessions disabled).

=head2 send($options)

Send a message. $options is a MessageOptions object or hashref with 'prompt' key.
Optional keys include C<source> ('user', 'system' or 'agent-<id>'; see
GitHub::Copilot::Types::MessageSource) and C<response_schema> (a JSON Schema
hashref, sent as a C<json_schema> responseFormat).
Returns the messageId string.

=head2 send_and_wait($options, $timeout)

Send a message and block until the session becomes idle. Returns the last
assistant.message SessionEvent, or undef if none received.

$timeout is in seconds (default: 60).

=head2 send_and_wait_structured($options, $schema, $timeout)

Send a message with C<response_schema> set to $schema, wait via send_and_wait,
and return the final assistant content decoded from JSON. Dies if the run
completed without assistant content.

=head2 set_auto_tier($auto_tier)

Change the Auto routing preference (C<session.model.switchAutoTier>);
undef returns to the default routing. Returns the result hashref.

=head2 get_managed_settings()

Return the managed settings in effect for this session.

=head2 recheck_policy_helper()

Re-run the managed-settings policy helper for this session.

=head2 set_permission_mode($mode)

Change the permission mode (C<session.permissions.setMode>) to C<manual>,
C<assisted> or C<allow-all>. Returns a
C<GitHub::Copilot::Types::PermissionModeSetResult>; its C<reason> is
C<managed_policy> when enterprise policy refused the mode.

=head2 on($handler)

Subscribe to session events. $handler is a coderef receiving a SessionEvent.
Returns an unsubscribe coderef.

=head2 register_tools($tools)

Register tool handlers. $tools is an arrayref of Tool objects. Calls arrive as
C<external_tool.requested> session events; the SDK runs the handler and answers
with C<session.tools.handlePendingToolCall> (a C<die> answers with the error).

=head2 get_tool_handler($name)

Get a registered tool handler by name.

=head2 get_permission_capabilities()

Return the session's permission capabilities
(C<session.permissions.getCapabilities>): a hashref with C<assistedApproval>,
C<bypassPermissions> and, on runtimes that support it, C<hostPolicyPreCheck>.

=head2 configure_permissions(\%params)

Apply a patch of permission policy fields (C<session.permissions.configure>,
experimental). Keys are wire names (C<approveAllToolPermissionRequests>,
C<approveAllReadPermissionRequests>, C<assistedApprovalInstructions>,
C<hostPolicyPermissionHandler>, C<hostPolicyPreCheck =E<gt> { enabled, policyRevision }>, ...);
undefined values are omitted. Returns the result hashref (C<success>).

=head2 get_messages()

Retrieve conversation history. Returns arrayref of SessionEvent objects.

=head2 get_metadata()

Retrieve session metadata. Returns a hashref of session metadata.

=head2 destroy()

Detach the session (C<session.detach>, falling back to C<session.destroy> on
older CLIs) and release resources. On-disk state is preserved for resume.

=head2 abort()

Abort the currently processing message.

=cut
