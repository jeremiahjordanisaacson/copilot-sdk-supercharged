#!/usr/bin/env perl
# Conformance client for the Perl SDK. Implements every scenario of
# test/conformance/README.md using only the SDK's public API; see
# conformance/README.md for how to run it.
use strict;
use warnings;
use FindBin;
use lib "$FindBin::Bin/../lib";
use JSON::PP;

use GitHub::Copilot::Client;
use GitHub::Copilot::Types;
use GitHub::Copilot::DefineTool qw(define_tool);

my $MODEL           = 'claude-sonnet-4.5';
my $TOOL_PROMPT     = 'Use encrypt_string to encrypt this string: Hello';
my $ASK_USER_PROMPT = "Ask me to choose between 'Option A' and 'Option B' using the ask_user tool. "
                    . 'Wait for my response before continuing.';
my %SCENARIOS = map { $_ => 1 } qw(tools permission-reject tool-progress ask-user);

my $scenario = $ENV{CONFORMANCE_SCENARIO} // '';
my %result = (
    scenario           => $scenario,
    toolCalls          => [],
    permissionRequests => [],
    progressMessages   => [],
    userInputRequests  => [],
    finalMessage       => '',
    error              => undef,
);

if (!$SCENARIOS{$scenario}) {
    $result{error} = "unknown scenario '$scenario'; expected one of " . join(', ', sort keys %SCENARIOS);
} elsif (!eval { run(); 1 }) {
    my $err = "$@";
    $err =~ s/\s+\z//;
    print STDERR "$err\n";
    $result{error} //= $err;
}
print 'CONFORMANCE_RESULT ' . JSON::PP->new->canonical->encode(\%result) . "\n";
exit 0;

sub run {
    my $cli_path = $ENV{COPILOT_CLI_PATH};
    my $work_dir = $ENV{CONFORMANCE_WORK_DIR};
    die "COPILOT_CLI_PATH and CONFORMANCE_WORK_DIR must be set\n" unless $cli_path && $work_dir;
    # Report our own timeout before the runner's per-scenario limit stops us.
    my $wait = ($ENV{CONFORMANCE_TIMEOUT_SECONDS} // 180) - 20;
    $wait = 10 if $wait < 10;

    # The CLI is spawned over stdio and inherits this process's environment (the
    # runner's proxy settings, fake tokens and isolated COPILOT_HOME).
    my $client = GitHub::Copilot::Client->new(cli_path => $cli_path, cwd => $work_dir);
    $client->start();
    my $ok = eval { run_session($client, $work_dir, $wait); 1 };
    my $err = $@;
    eval { $client->stop(); 1 };
    die $err unless $ok;
}

sub run_session {
    my ($client, $work_dir, $wait) = @_;

    my %config = (
        model                 => $MODEL,
        working_directory     => $work_dir,
        on_permission_request => sub {
            my ($request, $context) = @_;
            push @{ $result{permissionRequests} }, { kind => $request->{kind} };
            return { kind => $scenario eq 'permission-reject' ? 'reject' : 'approve-once' };
        },
    );
    if ($scenario eq 'ask-user') {
        $config{on_user_input_request} = sub {
            my ($request, $context) = @_;
            push @{ $result{userInputRequests} }, { question => $request->question };
            return { answer => 'Option A', wasFreeform => 0 };
        };
    } else {
        $config{tools} = [define_tool(
            name        => 'encrypt_string',
            description => 'Encrypts a string',
            parameters  => {
                type       => 'object',
                properties => { input => { type => 'string', description => 'String to encrypt' } },
                required   => ['input'],
            },
            handler => sub {
                my ($args, $invocation) = @_;
                push @{ $result{toolCalls} }, { name => $invocation->toolName, arguments => $args };
                # Best-effort: a runtime without progress support ignores it.
                $invocation->report_progress('encrypting') if $scenario eq 'tool-progress';
                return GitHub::Copilot::Types::ToolResultObject->new(
                    textResultForLlm => 'HELLO',
                    resultType       => 'success',
                );
            },
        )];
    }

    my $session = $client->create_session(GitHub::Copilot::Types::SessionConfig->new(%config));
    my $last_message = '';
    $session->on(sub {
        my ($event) = @_;
        return if defined $event->agent_id && length $event->agent_id;  # sub-agent events
        my $data = $event->data;
        if ($event->type eq 'assistant.message') {
            $last_message = $data->{content} // '';
        } elsif ($event->type eq 'tool.execution_progress') {
            push @{ $result{progressMessages} }, $data->{progressMessage} if defined $data->{progressMessage};
        } elsif ($event->type eq 'session.error') {
            $result{error} //= 'session.error: ' . ($data->{message} // '');
        }
    });

    # send_and_wait answers the runtime's callbacks while it waits for session.idle.
    my $prompt = $scenario eq 'ask-user' ? $ASK_USER_PROMPT : $TOOL_PROMPT;
    my $ok = eval { $session->send_and_wait({ prompt => $prompt }, $wait); 1 };
    my $err = $@;
    $result{finalMessage} = $last_message;
    eval { $session->destroy(); 1 };
    die $err unless $ok;
}
