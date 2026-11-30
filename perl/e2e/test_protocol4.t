#!/usr/bin/env perl
# Unit tests for the protocol 4 event-path dispatch and the v3.2.0 options. They
# drive the client through a fake JSON-RPC transport; no CLI or proxy is needed.
use strict;
use warnings;
use Test::More;
use File::Spec;
use File::Basename;
use JSON::PP;

use lib File::Spec->catdir(dirname(__FILE__), '..', 'lib');

use GitHub::Copilot::Client;
use GitHub::Copilot::JsonRpcClient;
use GitHub::Copilot::Types;
use GitHub::Copilot::DefineTool qw(define_tool);

my $json = JSON::PP->new->canonical->allow_nonref->allow_blessed->convert_blessed;
sub wire { return $json->encode($_[0]) }

# Fake transport: records requests, answers through per-method responders, and
# delivers session events the way JsonRpcClient does (to the notification handler).
package FakeRpc {
    sub new { return bless { calls => [], handlers => {}, responders => {} }, shift }
    sub request {
        my ($self, $method, $params) = @_;
        push @{ $self->{calls} }, [$method, $params];
        my $responder = $self->{responders}{$method};
        return $responder ? $responder->($params) : {};
    }
    sub set_request_handler      { $_[0]{handlers}{ $_[1] } = $_[2] }
    sub set_notification_handler { $_[0]{notification} = $_[1] }
    sub process_incoming {}
    sub stop {}
    sub calls { my ($self, $method) = @_; return [ grep { $_->[0] eq $method } @{ $self->{calls} } ] }
    sub emit {
        my ($self, $session_id, $type, $data, %envelope) = @_;
        $self->{notification}->('session.event',
            { sessionId => $session_id, event => { type => $type, data => $data, %envelope } });
    }
}

sub new_client {
    my $client = GitHub::Copilot::Client->new(cli_url => 'localhost:0', @_);
    my $rpc = FakeRpc->new;
    $rpc->{responders}{'session.create'} = sub { { sessionId => $_[0]{sessionId} } };
    $rpc->{responders}{'session.resume'} = sub { { sessionId => $_[0]{sessionId} } };
    $client->{_client} = $rpc;
    $client->{_state}  = 'connected';
    $client->_setup_handlers();
    return ($client, $rpc);
}

sub config { return GitHub::Copilot::Types::SessionConfig->new(@_) }

my $schema = {
    type       => 'object',
    properties => { input => { type => 'string', description => 'String to encrypt' } },
    required   => ['input'],
};

sub encrypt_tool {
    my ($handler) = @_;
    return define_tool(
        name        => 'encrypt_string',
        description => 'Encrypts a string',
        parameters  => $schema,
        handler     => $handler // sub { uc $_[0]{input} },
    );
}

sub tool_event {
    my (%data) = @_;
    return { requestId => 'req-1', toolCallId => 'call-1', toolName => 'encrypt_string',
             arguments => { input => 'Hello' }, %data };
}

my @warnings;
$SIG{__WARN__} = sub { push @warnings, $_[0] };

subtest 'create payload declares handled tools, permissions and v3.2 root options' => sub {
    my ($client, $rpc) = new_client();
    my $session = $client->create_session(config(
        tools                 => [encrypt_tool()],
        on_permission_request => sub { 'approved' },
        commands              => [GitHub::Copilot::Types::CommandDefinition->new(name => 'deploy', handler => sub {})],
        extension_sources     => { plugins => 0, user => 1 },
        extension_paths       => [],
        mcp_servers           => {
            local  => GitHub::Copilot::Types::MCPLocalServerConfig->new(command => 'srv', defer_tools => 'never'),
            remote => GitHub::Copilot::Types::MCPRemoteServerConfig->new(type => 'http', url => 'https://x', defer_tools => 'auto'),
            plain  => GitHub::Copilot::Types::MCPLocalServerConfig->new(command => 'srv2'),
        },
        host_policy_pre_check => { policy_revision => 3, on_request => sub { 'approve' } },
    ));
    my $payload = $rpc->calls('session.create')->[0][1];

    like($payload->{sessionId}, qr/\A[0-9a-f]{8}-[0-9a-f]{4}-4[0-9a-f]{3}-[89ab][0-9a-f]{3}-[0-9a-f]{12}\z/,
        'client-chosen v4 session id');
    is($session->session_id, $payload->{sessionId}, 'session uses the requested id');
    is(wire($payload->{tools}{definitions}),
        wire([{ name => 'encrypt_string', description => 'Encrypts a string', parameters => $schema, hasHandler => \1 }]),
        'tools.definitions with hasHandler');
    is(wire($payload->{permissions}), wire({ request => \1 }), 'permissions.request is true with a handler');
    is(wire($payload->{interaction}{commands}), wire([{ name => 'deploy', description => '' }]), 'commands declared');
    is(wire($payload->{extensionSources}), wire({ plugins => \0, user => \1 }), 'extensionSources sends only set keys');
    is(wire($payload->{extensionPaths}), '[]', 'an explicitly empty extensionPaths is sent');
    is($payload->{mcp}{servers}{local}->TO_JSON->{deferTools}, 'never', 'local MCP deferTools');
    is($payload->{mcp}{servers}{remote}->TO_JSON->{deferTools}, 'auto', 'remote MCP deferTools');
    ok(!exists $payload->{mcp}{servers}{plain}->TO_JSON->{deferTools}, 'deferTools omitted when unset');
    unlike(wire($payload), qr/hostPolicyPreCheck|policy_revision|on_request/, 'host policy option never sent');
};

subtest 'payload omits unset v3.2 options and permissions.request without a handler' => sub {
    my ($client, $rpc) = new_client();
    $client->resume_session('sess-1', config(extension_paths => ['ext/a.mjs'], extension_sources => {}));
    my $payload = $rpc->calls('session.resume')->[0][1];
    is(wire($payload->{extensionPaths}), '["ext/a.mjs"]', 'resume sends extensionPaths');
    is(wire($payload->{extensionSources}), '{}', 'empty extensionSources object');
    ok(!exists $payload->{permissions}, 'no permissions group without a handler');

    $client->create_session(config());
    my $create = $rpc->calls('session.create')->[0][1];
    ok(!exists $create->{$_}, "$_ omitted when unset") for qw(extensionSources extensionPaths);
};

subtest 'external_tool.requested runs the handler and answers handlePendingToolCall' => sub {
    my ($client, $rpc) = new_client();
    my @seen;
    my $session = $client->create_session(config(tools => [encrypt_tool(sub {
        my ($args, $invocation) = @_;
        push @seen, [$args, $invocation];
        return uc $args->{input};
    })]));
    $rpc->emit($session->session_id, 'external_tool.requested', tool_event(sessionId => $session->session_id));

    is(scalar @seen, 1, 'handler ran once');
    is($seen[0][0]{input}, 'Hello', 'handler received the arguments');
    my $invocation = $seen[0][1];
    is($invocation->sessionId, $session->session_id, 'invocation sessionId');
    is($invocation->toolCallId, 'call-1', 'invocation toolCallId');
    is($invocation->toolName, 'encrypt_string', 'invocation toolName');
    is($invocation->requestId, 'req-1', 'invocation requestId');
    my $answers = $rpc->calls('session.tools.handlePendingToolCall');
    is(scalar @$answers, 1, 'one answer');
    is(wire($answers->[0][1]), wire({
        sessionId => $session->session_id, requestId => 'req-1',
        result    => { textResultForLlm => 'HELLO', resultType => 'success', toolTelemetry => {} },
    }), 'answer carries sessionId, requestId and result');
};

subtest 'a failing tool handler answers with an error message' => sub {
    my ($client, $rpc) = new_client();
    my $session = $client->create_session(config(tools => [encrypt_tool(sub { die "disk full\n" })]));
    $rpc->emit($session->session_id, 'external_tool.requested', tool_event());
    my $answer = $rpc->calls('session.tools.handlePendingToolCall')->[0][1];
    is($answer->{error}, 'disk full', 'error message');
    ok(!exists $answer->{result}, 'no result with an error');

    my ($client2, $rpc2) = new_client();
    my $session2 = $client2->create_session(config(tools => [encrypt_tool(sub { die 'boom' })]));
    $rpc2->emit($session2->session_id, 'external_tool.requested', tool_event());
    is($rpc2->calls('session.tools.handlePendingToolCall')->[0][1]{error}, 'boom',
        'the " at FILE line N." suffix is not sent');
};

subtest 'tool events this client does not own are not answered' => sub {
    my ($client, $rpc) = new_client();
    my $ran = 0;
    my $session = $client->create_session(config(tools => [encrypt_tool(sub { $ran++; 'x' })]));
    $rpc->emit($session->session_id, 'external_tool.requested', tool_event(toolName => 'other_tool'));
    $rpc->emit($session->session_id, 'external_tool.requested', tool_event(hasHandler => JSON::PP::false));
    is($ran, 0, 'handler not run');
    is(scalar @{ $rpc->calls('session.tools.handlePendingToolCall') }, 0, 'no answer');
};

subtest 'external_tool.completed before the answer response does not break the answer' => sub {
    my ($client, $rpc) = new_client();
    my $ran = 0;
    my $session = $client->create_session(config(tools => [encrypt_tool(sub { $ran++; 'done' })]));
    my $sid = $session->session_id;
    $rpc->{responders}{'session.tools.handlePendingToolCall'} = sub {
        # The runtime settles the call before the answer's response arrives, and a
        # late answer gets { success: false }.
        $rpc->emit($sid, 'external_tool.completed', { requestId => 'req-1' });
        return { success => JSON::PP::false };
    };
    @warnings = ();
    $rpc->emit($sid, 'external_tool.requested', tool_event());
    my $answers = $rpc->calls('session.tools.handlePendingToolCall');
    is(scalar @$answers, 1, 'answered once');
    ok(exists $answers->[0][1]{result} && !exists $answers->[0][1]{error}, 'the answer is the result, not an error');
    is($ran, 1, 'handler ran once');
    is(scalar @warnings, 0, 'success:false is not reported as an error') or diag explain \@warnings;
};

subtest 'a request already in flight is not run twice' => sub {
    my ($client, $rpc) = new_client();
    my ($ran, $sid) = (0);
    my $session = $client->create_session(config(tools => [encrypt_tool(sub {
        $ran++;
        $rpc->emit($sid, 'external_tool.requested', tool_event()) if $ran == 1;
        return 'x';
    })]));
    $sid = $session->session_id;
    $rpc->emit($sid, 'external_tool.requested', tool_event());
    is($ran, 1, 'duplicate ignored while running');
    is(scalar @{ $rpc->calls('session.tools.handlePendingToolCall') }, 1, 'answered once');
};

subtest 'external_tool.completed while the handler runs cancels the answer' => sub {
    my ($client, $rpc) = new_client();
    my $sid;
    my $session = $client->create_session(config(tools => [encrypt_tool(sub {
        $rpc->emit($sid, 'external_tool.completed', { requestId => 'req-1' });
        return 'late';
    })]));
    $sid = $session->session_id;
    $rpc->emit($sid, 'external_tool.requested', tool_event());
    is(scalar @{ $rpc->calls('session.tools.handlePendingToolCall') }, 0, 'not answered');
};

subtest 'tool progress reporting is best-effort and ends with the handler' => sub {
    my ($client, $rpc) = new_client();
    my $kept;
    my $session = $client->create_session(config(tools => [encrypt_tool(sub {
        my ($args, $invocation) = @_;
        $kept = $invocation;
        $invocation->report_progress('encrypting');
        return 'HELLO';
    })]));
    $rpc->{responders}{'session.tools.reportProgress'} = sub {
        die GitHub::Copilot::JsonRpcError->new(code => -32601, message => 'Unhandled method session.tools.reportProgress');
    };
    $rpc->emit($session->session_id, 'external_tool.requested', tool_event());

    my $reports = $rpc->calls('session.tools.reportProgress');
    is(scalar @$reports, 1, 'one progress report');
    is(wire($reports->[0][1]), wire({ sessionId => $session->session_id, requestId => 'req-1', message => 'encrypting' }),
        'reportProgress params');
    my $answers = $rpc->calls('session.tools.handlePendingToolCall');
    is($answers->[0][1]{result}{textResultForLlm}, 'HELLO', 'a failing report does not fail the tool');

    $kept->report_progress('too late');
    is(scalar @{ $rpc->calls('session.tools.reportProgress') }, 1, 'a report after the handler returned sends nothing');
};

subtest 'permission.requested maps handler results to protocol 4 decisions' => sub {
    my @cases = (
        [ 'approved'                                                      => { kind => 'approve-once' } ],
        [ { kind => 'approved' }                                          => { kind => 'approve-once' } ],
        [ GitHub::Copilot::Types::PermissionRequestResult->new(kind => 'approved', rules => []) => { kind => 'approve-once' } ],
        [ { kind => 'denied-interactively-by-user', feedback => 'no' }   => { kind => 'reject', feedback => 'no' } ],
        [ { kind => 'denied-no-approval-rule-and-could-not-request-from-user' } => { kind => 'reject' } ],
        [ 'deny'                                                          => { kind => 'reject' } ],
        [ { kind => 'approve-for-session', approval => { kind => 'custom-tool', toolName => 't' } }
                                                                          => { kind => 'approve-for-session', approval => { kind => 'custom-tool', toolName => 't' } } ],
        [ { kind => 'reject', feedback => 'later' }                       => { kind => 'reject', feedback => 'later' } ],
    );
    for my $case (@cases) {
        my ($client, $rpc) = new_client();
        my @args;
        my $session = $client->create_session(config(on_permission_request => sub { @args = @_; $case->[0] }));
        $rpc->emit($session->session_id, 'permission.requested', {
            requestId => 'perm-1', permissionRequest => { kind => 'custom-tool', toolName => 'encrypt_string' },
            promptRequest => { kind => 'custom-tool' }, agentMode => 'interactive',
        });
        my $answers = $rpc->calls('session.permissions.handlePendingPermissionRequest');
        is(scalar @$answers, 1, 'answered once');
        is(wire($answers->[0][1]), wire({ sessionId => $session->session_id, requestId => 'perm-1', result => $case->[1] }),
            'decision ' . wire($case->[1]));
        is($args[0]{kind}, 'custom-tool', 'handler received the permission request');
        is($args[1]{request_id}, 'perm-1', 'context carries the request id');
        is($args[1]{agent_mode}, 'interactive', 'context carries optional fields');
    }
};

subtest 'permission edge cases' => sub {
    my ($client, $rpc) = new_client();
    my $session = $client->create_session(config(on_permission_request => sub { die "nope\n" }));
    @warnings = ();
    $rpc->emit($session->session_id, 'permission.requested', { requestId => 'p1', permissionRequest => { kind => 'read' } });
    is(wire($rpc->calls('session.permissions.handlePendingPermissionRequest')->[0][1]{result}),
        wire({ kind => 'user-not-available' }), 'a throwing handler answers user-not-available');

    my ($client2, $rpc2) = new_client();
    my $ran = 0;
    my $session2 = $client2->create_session(config(on_permission_request => sub { $ran++; { kind => 'no-result' } }));
    $rpc2->emit($session2->session_id, 'permission.requested',
        { requestId => 'p2', permissionRequest => { kind => 'read' }, resolvedByHook => JSON::PP::true });
    is($ran, 0, 'resolvedByHook requests are not passed to the handler');
    $rpc2->emit($session2->session_id, 'permission.requested', { requestId => 'p3', permissionRequest => { kind => 'read' } });
    is($ran, 1, 'handler ran');
    is(scalar @{ $rpc2->calls('session.permissions.handlePendingPermissionRequest') }, 0, 'no-result leaves it unanswered');

    my ($client3, $rpc3) = new_client();
    my $session3 = $client3->create_session(config());
    $rpc3->emit($session3->session_id, 'permission.requested', { requestId => 'p4', permissionRequest => { kind => 'read' } });
    is(scalar @{ $rpc3->calls('session.permissions.handlePendingPermissionRequest') }, 0, 'no handler: not answered');
};

subtest 'elicitation.requested answers handlePendingElicitation' => sub {
    my ($client, $rpc) = new_client();
    my $context;
    my $session = $client->create_session(config(on_elicitation_request => sub {
        $context = shift;
        return GitHub::Copilot::Types::ElicitationResult->new(action => 'accept', content => { name => 'Ada' });
    }));
    is(wire($rpc->calls('session.create')->[0][1]{interaction}{requestElicitation}), 'true', 'requestElicitation declared');
    $rpc->emit($session->session_id, 'elicitation.requested',
        { requestId => 'e1', message => 'Your name?', requestedSchema => { type => 'object' }, mode => 'form' });
    is($context->message, 'Your name?', 'handler received the message');
    is($context->request_id, 'e1', 'context request id');
    is(wire($rpc->calls('session.ui.handlePendingElicitation')->[0][1]),
        wire({ sessionId => $session->session_id, requestId => 'e1', result => { action => 'accept', content => { name => 'Ada' } } }),
        'accept answer');

    my ($client2, $rpc2) = new_client();
    my $session2 = $client2->create_session(config(on_elicitation_request => sub { die "closed\n" }));
    $rpc2->emit($session2->session_id, 'elicitation.requested', { requestId => 'e2', message => 'x' });
    is(wire($rpc2->calls('session.ui.handlePendingElicitation')->[0][1]{result}), wire({ action => 'cancel' }),
        'a failing handler cancels');
};

subtest 'command.execute answers handlePendingCommand' => sub {
    my ($client, $rpc) = new_client();
    my $context;
    my $session = $client->create_session(config(commands => [
        GitHub::Copilot::Types::CommandDefinition->new(name => 'deploy', description => 'Deploy', handler => sub { $context = shift }),
        { name => 'fail', handler => sub { die "deploy failed\n" } },
    ]));
    my $sid = $session->session_id;
    $rpc->emit($sid, 'command.execute', { requestId => 'c1', command => '/deploy prod', commandName => 'deploy', args => 'prod' });
    $rpc->emit($sid, 'command.execute', { requestId => 'c2', command => '/fail', commandName => 'fail', args => '' });
    $rpc->emit($sid, 'command.execute', { requestId => 'c3', command => '/nope', commandName => 'nope', args => '' });
    my $answers = $rpc->calls('session.commands.handlePendingCommand');
    is($context->args, 'prod', 'handler received the args');
    is(wire($answers->[0][1]), wire({ sessionId => $sid, requestId => 'c1' }), 'success answer');
    is(wire($answers->[1][1]), wire({ sessionId => $sid, requestId => 'c2', error => 'deploy failed' }), 'failure answer');
    is(wire($answers->[2][1]), wire({ sessionId => $sid, requestId => 'c3', error => 'Unknown command: nope' }), 'unknown command');
};

subtest 'mcp.oauth_required answers session.mcp.oauth.handlePendingRequest' => sub {
    my ($client, $rpc) = new_client();
    my $session = $client->create_session(config(on_mcp_auth_request => sub {
        my ($request) = @_;
        return $request->{serverName} eq 'good' ? { accessToken => 'tok', expiresIn => 60 } : { kind => 'cancelled' };
    }));
    is(wire($rpc->calls('session.eventLog.registerInterest')->[0][1]),
        wire({ sessionId => $session->session_id, eventType => 'mcp.oauth_required' }), 'interest registered');
    $rpc->emit($session->session_id, 'mcp.oauth_required', { requestId => 'm1', serverName => 'good', serverUrl => 'https://m' });
    $rpc->emit($session->session_id, 'mcp.oauth_required', { requestId => 'm2', serverName => 'bad', serverUrl => 'https://m' });
    my $answers = $rpc->calls('session.mcp.oauth.handlePendingRequest');
    is(wire($answers->[0][1]{result}), wire({ kind => 'token', accessToken => 'tok', expiresIn => 60 }), 'token answer');
    is(wire($answers->[1][1]{result}), wire({ kind => 'cancelled' }), 'cancelled answer');
};

subtest 'host policy pre-check' => sub {
    my ($client, $rpc) = new_client();
    $rpc->{responders}{'session.permissions.getCapabilities'} = sub {
        { assistedApproval => JSON::PP::true, bypassPermissions => JSON::PP::true, hostPolicyPreCheck => JSON::PP::true };
    };
    my $request;
    my $session = $client->create_session(config(host_policy_pre_check => GitHub::Copilot::Types::HostPolicyPreCheckOptions->new(
        policy_revision => 7,
        on_request      => sub { $request = shift; return 'defer' },
    )));
    my @methods = map { $_->[0] } @{ $rpc->{calls} };
    is_deeply(\@methods, ['session.create', 'session.permissions.getCapabilities', 'session.permissions.configure'],
        'getCapabilities then configure after create');
    is(wire($rpc->calls('session.permissions.configure')->[0][1]),
        wire({ sessionId => $session->session_id, hostPolicyPreCheck => { enabled => \1, policyRevision => 7 } }),
        'configure enables the pre-check with the policy revision');

    my $result = $rpc->{handlers}{'hostPolicy.preCheck'}->({
        sessionId => $session->session_id, requestId => 'h1', permissionRequest => { kind => 'read' },
        promptRequest => { kind => 'read' }, policyRevision => 7,
    });
    is(wire($result), wire({ decision => 'defer', policyRevision => 7 }), 'handler result');
    is($request->permission_request->{kind}, 'read', 'handler received the request');

    my $err = eval { $rpc->{handlers}{'hostPolicy.preCheck'}->({ sessionId => 'unknown', requestId => 'h2' }); 1 } ? undef : $@;
    isa_ok($err, 'GitHub::Copilot::JsonRpcClient::HandlerError');
    is($err->code, -32600, 'unknown session: InvalidRequest');
    is($err->message, 'Host policy pre-check owner is unavailable', 'exact message');

    my $other = $client->create_session(config());
    $err = eval { $rpc->{handlers}{'hostPolicy.preCheck'}->({ sessionId => $other->session_id, requestId => 'h3' }); 1 } ? undef : $@;
    is($err && $err->code, -32600, 'session without a pre-check handler: InvalidRequest');

    my ($client2, $rpc2) = new_client();
    $rpc2->{responders}{'session.permissions.getCapabilities'} = sub { { assistedApproval => JSON::PP::true, bypassPermissions => JSON::PP::false } };
    $client2->create_session(config(host_policy_pre_check => { policy_revision => 0, on_request => sub { 'approve' } }));
    is(scalar @{ $rpc2->calls('session.permissions.configure') }, 0, 'no configure without the capability');
};

subtest 'handler errors reach the wire with their JSON-RPC code' => sub {
    my $buffer = '';
    open my $in, '>', \$buffer or die;
    open my $out, '<', \'' or die;
    my $rpc = GitHub::Copilot::JsonRpcClient->new(stdin => $in, stdout => $out);
    $rpc->set_request_handler('hostPolicy.preCheck', sub {
        die GitHub::Copilot::JsonRpcClient::HandlerError->new(code => -32600, message => 'Host policy pre-check owner is unavailable');
    });
    $rpc->set_request_handler('other', sub { die "plain failure\n" });
    $rpc->_dispatch_incoming({ jsonrpc => '2.0', id => 5, method => 'hostPolicy.preCheck', params => {} });
    $rpc->_dispatch_incoming({ jsonrpc => '2.0', id => 6, method => 'other', params => {} });
    my @bodies = map { decode_json($_) } grep { length } split /Content-Length: \d+\r\n\r\n/, $buffer;
    is($bodies[0]{error}{code}, -32600, 'HandlerError code');
    is($bodies[0]{error}{message}, 'Host policy pre-check owner is unavailable', 'HandlerError message');
    is($bodies[1]{error}{code}, -32603, 'other errors answer -32603');
};

subtest 'commands.list and contextBoard.getConsolidationPrompt' => sub {
    my ($client, $rpc) = new_client();
    $rpc->{responders}{'commands.list'} = sub { { commands => [{ name => 'help', description => 'Help', kind => 'runtime' }] } };
    $rpc->{responders}{'contextBoard.getConsolidationPrompt'} = sub { { prompt => 'Consolidate the board.' } };

    my $list = $client->list_commands(include_unavailable => 1);
    is(wire($rpc->calls('commands.list')->[0][1]), wire({ includeUnavailable => \1 }), 'includeUnavailable sent');
    is($list->{commands}[0]{name}, 'help', 'commands returned');
    $client->list_commands();
    is(wire($rpc->calls('commands.list')->[1][1]), '{}', 'no options: empty params');
    is($client->get_context_board_consolidation_prompt->{prompt}, 'Consolidate the board.', 'consolidation prompt');
    is(wire($rpc->calls('contextBoard.getConsolidationPrompt')->[0][1]), '{}', 'empty params');
};

subtest 'event envelope occurredAt' => sub {
    my ($client, $rpc) = new_client();
    my @events;
    my $session = $client->create_session(config());
    $session->on(sub { push @events, shift });
    $rpc->emit($session->session_id, 'assistant.message', { content => 'hi' },
        id => 'ev-1', timestamp => '2026-11-25T10:00:01Z', occurredAt => '2026-11-25T10:00:00Z', agentId => 'sub-1');
    is($events[0]->occurred_at, '2026-11-25T10:00:00Z', 'occurred_at parsed');
    is($events[0]->timestamp, '2026-11-25T10:00:01Z', 'timestamp parsed');
    is($events[0]->agent_id, 'sub-1', 'agent_id parsed');
    is($events[0]->TO_JSON->{occurredAt}, '2026-11-25T10:00:00Z', 'occurredAt survives TO_JSON');
    ok(!defined GitHub::Copilot::Types::SessionEvent->from_hashref({ type => 'x', data => {} })->occurred_at,
        'occurred_at is undef when absent');
};

subtest 'destroyed sessions stop answering' => sub {
    my ($client, $rpc) = new_client();
    my $ran = 0;
    my $session = $client->create_session(config(tools => [encrypt_tool(sub { $ran++; 'x' })]));
    $session->destroy();
    $rpc->emit($session->session_id, 'external_tool.requested', tool_event());
    is($ran, 0, 'handler not run after destroy');
};

done_testing();
