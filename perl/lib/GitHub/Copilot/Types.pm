package GitHub::Copilot::Types;
# Copyright (c) Microsoft Corporation. All rights reserved.

use strict;
use warnings;

# Response format constants
use constant RESPONSE_FORMAT_TEXT        => 'text';
use constant RESPONSE_FORMAT_IMAGE       => 'image';
use constant RESPONSE_FORMAT_JSON_OBJECT => 'json_object';

=head1 NAME

GitHub::Copilot::Types - Type definitions for the GitHub Copilot Perl SDK

=head1 DESCRIPTION

All Moo-based data classes used across the Copilot SDK, including session events,
permission requests, user input, tool definitions, model info, session metadata,
hooks, and configuration types.

=cut

# ============================================================================
# SessionEvent - A generic session event from the server
# ============================================================================
package GitHub::Copilot::Types::SessionEvent;
use Moo;
use Types::Standard qw(Str HashRef Any Maybe);

has type => (is => 'ro', required => 1);
has data => (is => 'ro', default => sub { {} });
# Envelope fields; undef when the runtime did not send them.
has id          => (is => 'ro', default => sub { undef });
# When this copy of the event was recorded (ISO 8601)
has timestamp   => (is => 'ro', default => sub { undef });
# When the event originally happened (ISO 8601). Set on copies recorded later, such
# as a sub-agent's event forwarded to its parent; undef otherwise.
has occurred_at => (is => 'ro', default => sub { undef });
has parent_id   => (is => 'ro', default => sub { undef });
# Sub-agent that produced the event; undef for the main agent
has agent_id    => (is => 'ro', default => sub { undef });
has ephemeral   => (is => 'ro', default => sub { undef });

sub from_hashref {
    my ($class, $hr) = @_;
    return $class->new(
        type        => $hr->{type} // 'unknown',
        data        => $hr->{data} // {},
        id          => $hr->{id},
        timestamp   => $hr->{timestamp},
        occurred_at => $hr->{occurredAt},
        parent_id   => $hr->{parentId},
        agent_id    => $hr->{agentId},
        ephemeral   => $hr->{ephemeral},
    );
}

sub TO_JSON {
    my ($self) = @_;
    my %h = (type => $self->type, data => $self->data);
    $h{id}         = $self->id          if defined $self->id;
    $h{timestamp}  = $self->timestamp   if defined $self->timestamp;
    $h{occurredAt} = $self->occurred_at if defined $self->occurred_at;
    $h{parentId}   = $self->parent_id   if defined $self->parent_id;
    $h{agentId}    = $self->agent_id    if defined $self->agent_id;
    $h{ephemeral}  = $self->ephemeral   if defined $self->ephemeral;
    return \%h;
}

# ============================================================================
# PermissionRequest
# ============================================================================
package GitHub::Copilot::Types::PermissionRequest;
use Moo;

has kind        => (is => 'ro', required => 1);
has toolCallId  => (is => 'ro', default => sub { undef });
has extra       => (is => 'ro', default => sub { {} });

sub from_hashref {
    my ($class, $hr) = @_;
    my %extra = %{ $hr // {} };
    my $kind       = delete $extra{kind}       // 'unknown';
    my $toolCallId = delete $extra{toolCallId};
    return $class->new(
        kind       => $kind,
        toolCallId => $toolCallId,
        extra      => \%extra,
    );
}

sub TO_JSON {
    my ($self) = @_;
    my %h = %{ $self->extra // {} };
    $h{kind}       = $self->kind;
    $h{toolCallId} = $self->toolCallId if defined $self->toolCallId;
    return \%h;
}

# ============================================================================
# PermissionRequestResult
# ============================================================================
package GitHub::Copilot::Types::PermissionRequestResult;
use Moo;

has kind  => (is => 'ro', required => 1);
has rules => (is => 'ro', default => sub { undef });

sub from_hashref {
    my ($class, $hr) = @_;
    return $class->new(
        kind  => $hr->{kind} // 'denied-no-approval-rule-and-could-not-request-from-user',
        rules => $hr->{rules},
    );
}

sub TO_JSON {
    my ($self) = @_;
    my %h = (kind => $self->kind);
    $h{rules} = $self->rules if defined $self->rules;
    return \%h;
}

# ============================================================================
# UserInputRequest
# ============================================================================
package GitHub::Copilot::Types::UserInputRequest;
use Moo;

has question      => (is => 'ro', required => 1);
has choices       => (is => 'ro', default => sub { [] });
has allowFreeform => (is => 'ro', default => sub { 1 });
# Pending request id, when the runtime sends it
has request_id    => (is => 'ro', default => sub { undef });
# UserInputImageAttachmentConstraints when the runtime accepts image attachments
# in the answer, undef otherwise
has image_attachment_constraints => (is => 'ro', default => sub { undef });
# The request's opaque _meta hashref, when the runtime sends it
has meta          => (is => 'ro', default => sub { undef });

sub from_hashref {
    my ($class, $hr) = @_;
    my $constraints = $hr->{imageAttachmentConstraints};
    return $class->new(
        question      => $hr->{question}      // '',
        choices       => $hr->{choices}        // [],
        allowFreeform => $hr->{allowFreeform}  // 1,
        request_id    => $hr->{requestId},
        image_attachment_constraints => (ref($constraints) eq 'HASH'
            ? GitHub::Copilot::Types::UserInputImageAttachmentConstraints->from_hashref($constraints)
            : undef),
        meta          => (ref($hr->{_meta}) eq 'HASH' ? $hr->{_meta} : undef),
    );
}

sub TO_JSON {
    my ($self) = @_;
    my %h = (
        question      => $self->question,
        choices       => $self->choices,
        allowFreeform => $self->allowFreeform ? \1 : \0,
    );
    $h{requestId}                  = $self->request_id                   if defined $self->request_id;
    $h{imageAttachmentConstraints} = $self->image_attachment_constraints if defined $self->image_attachment_constraints;
    $h{_meta}                      = $self->meta                         if defined $self->meta;
    return \%h;
}

# ============================================================================
# UserInputResponse
# ============================================================================
package GitHub::Copilot::Types::UserInputResponse;
use Moo;

has answer      => (is => 'ro', required => 1);
has wasFreeform => (is => 'ro', default => sub { 0 });
# Optional arrayref of UserInputImageAttachment (or wire hashrefs), only valid when
# the request advertised image_attachment_constraints; sent only when set
has attachments => (is => 'ro', default => sub { undef });

sub from_hashref {
    my ($class, $hr) = @_;
    return $class->new(
        answer      => $hr->{answer}      // '',
        wasFreeform => $hr->{wasFreeform} // 0,
        attachments => $hr->{attachments},
    );
}

sub TO_JSON {
    my ($self) = @_;
    my %h = (
        answer      => $self->answer,
        wasFreeform => $self->wasFreeform ? \1 : \0,
    );
    $h{attachments} = [ @{ $self->attachments } ] if defined $self->attachments;
    return \%h;
}

# ============================================================================
# PingResponse
# ============================================================================
package GitHub::Copilot::Types::PingResponse;
use Moo;

has message         => (is => 'ro', required => 1);
has timestamp       => (is => 'ro', required => 1);
has protocolVersion => (is => 'ro', default => sub { undef });

sub from_hashref {
    my ($class, $hr) = @_;
    return $class->new(
        message         => $hr->{message}         // '',
        timestamp       => $hr->{timestamp}       // 0,
        protocolVersion => $hr->{protocolVersion},
    );
}

sub TO_JSON {
    my ($self) = @_;
    my %h = (
        message   => $self->message,
        timestamp => $self->timestamp,
    );
    $h{protocolVersion} = $self->protocolVersion if defined $self->protocolVersion;
    return \%h;
}

# ============================================================================
# ModelInfo
# ============================================================================
package GitHub::Copilot::Types::ModelInfo;
use Moo;

has id                        => (is => 'ro', required => 1);
has name                      => (is => 'ro', required => 1);
has capabilities              => (is => 'ro', default => sub { {} });
has policy                    => (is => 'ro', default => sub { undef });
has billing                   => (is => 'ro', default => sub { undef });
has supportedReasoningEfforts => (is => 'ro', default => sub { undef });
has defaultReasoningEffort    => (is => 'ro', default => sub { undef });

sub from_hashref {
    my ($class, $hr) = @_;
    return $class->new(
        id                        => $hr->{id}           // '',
        name                      => $hr->{name}         // '',
        capabilities              => $hr->{capabilities}  // {},
        policy                    => $hr->{policy},
        billing                   => $hr->{billing},
        supportedReasoningEfforts => $hr->{supportedReasoningEfforts},
        defaultReasoningEffort    => $hr->{defaultReasoningEffort},
    );
}

sub TO_JSON {
    my ($self) = @_;
    my %h = (
        id           => $self->id,
        name         => $self->name,
        capabilities => $self->capabilities,
    );
    $h{policy}                    = $self->policy                    if defined $self->policy;
    $h{billing}                   = $self->billing                   if defined $self->billing;
    $h{supportedReasoningEfforts} = $self->supportedReasoningEfforts if defined $self->supportedReasoningEfforts;
    $h{defaultReasoningEffort}    = $self->defaultReasoningEffort    if defined $self->defaultReasoningEffort;
    return \%h;
}

# ============================================================================
# SessionMetadata
# ============================================================================
package GitHub::Copilot::Types::SessionMetadata;
use Moo;

has sessionId    => (is => 'ro', required => 1);
has startTime    => (is => 'ro', required => 1);
has modifiedTime => (is => 'ro', required => 1);
has isRemote     => (is => 'ro', default => sub { 0 });
has summary      => (is => 'ro', default => sub { undef });

sub from_hashref {
    my ($class, $hr) = @_;
    return $class->new(
        sessionId    => $hr->{sessionId}    // '',
        startTime    => $hr->{startTime}    // '',
        modifiedTime => $hr->{modifiedTime} // '',
        isRemote     => $hr->{isRemote}     // 0,
        summary      => $hr->{summary},
    );
}

sub TO_JSON {
    my ($self) = @_;
    my %h = (
        sessionId    => $self->sessionId,
        startTime    => $self->startTime,
        modifiedTime => $self->modifiedTime,
        isRemote     => $self->isRemote ? \1 : \0,
    );
    $h{summary} = $self->summary if defined $self->summary;
    return \%h;
}

# ============================================================================
# Tool - definition of a tool exposed to the CLI server
# ============================================================================
package GitHub::Copilot::Types::Tool;
use Moo;

has name        => (is => 'ro', required => 1);
has description => (is => 'ro', default => sub { '' });
has parameters  => (is => 'ro', default => sub { undef });
has handler     => (is => 'ro', required => 1);
# True when repeating a call with the same arguments has no additional effect
has idempotent  => (is => 'ro', default => sub { undef });

sub to_wire {
    my ($self) = @_;
    my %h = (
        name        => $self->name,
        description => $self->description,
        # The runtime routes calls of tools with a handler to this client
        # (external_tool.requested); declaration-only tools are left pending.
        hasHandler  => (defined $self->handler ? \1 : \0),
    );
    $h{parameters} = $self->parameters if defined $self->parameters;
    $h{idempotent} = $self->idempotent ? \1 : \0 if defined $self->idempotent;
    return \%h;
}

# ============================================================================
# ToolInvocation - context passed to tool handlers
# ============================================================================
package GitHub::Copilot::Types::ToolInvocation;
use Moo;

has sessionId  => (is => 'ro', required => 1);
has toolCallId => (is => 'ro', required => 1);
has toolName   => (is => 'ro', required => 1);
has arguments  => (is => 'ro', default => sub { undef });
# The runtime's pending external tool request id for this call
has requestId   => (is => 'ro', default => sub { undef });
# W3C trace context of the tool call, when the runtime sends it
has traceparent => (is => 'ro', default => sub { undef });
has tracestate  => (is => 'ro', default => sub { undef });
# Internal: sends session.tools.reportProgress while the handler runs
has _progress_reporter => (is => 'rw', default => sub { undef });

sub from_hashref {
    my ($class, $hr) = @_;
    return $class->new(
        sessionId   => $hr->{sessionId}  // '',
        toolCallId  => $hr->{toolCallId} // '',
        toolName    => $hr->{toolName}   // '',
        arguments   => $hr->{arguments},
        requestId   => $hr->{requestId},
        traceparent => $hr->{traceparent},
        tracestate  => $hr->{tracestate},
    );
}

# Report progress for this tool call (experimental). The runtime shows the message
# as a tool.execution_progress session event. Best-effort: failures (including
# runtimes without session.tools.reportProgress) are ignored, and calls made after
# the handler returned or the session was destroyed do nothing.
sub report_progress {
    my ($self, $message) = @_;
    my $reporter = $self->_progress_reporter;
    return unless $reporter && defined $message;
    eval { $reporter->("$message"); 1 };
    return;
}

# ============================================================================
# ToolResultObject - structured tool result
# ============================================================================
package GitHub::Copilot::Types::ToolResultObject;
use Moo;

has textResultForLlm     => (is => 'ro', required => 1);
has resultType           => (is => 'ro', default => sub { 'success' });
has binaryResultsForLlm  => (is => 'ro', default => sub { undef });
has error                => (is => 'ro', default => sub { undef });
has sessionLog           => (is => 'ro', default => sub { undef });
has toolTelemetry        => (is => 'ro', default => sub { {} });

sub TO_JSON {
    my ($self) = @_;
    my %h = (
        textResultForLlm => $self->textResultForLlm,
        resultType       => $self->resultType,
    );
    $h{binaryResultsForLlm} = $self->binaryResultsForLlm if defined $self->binaryResultsForLlm;
    $h{error}               = $self->error                if defined $self->error;
    $h{sessionLog}          = $self->sessionLog           if defined $self->sessionLog;
    $h{toolTelemetry}       = $self->toolTelemetry        if defined $self->toolTelemetry;
    return \%h;
}

# ============================================================================
# ImageOptions - configuration for image generation
# ============================================================================
package GitHub::Copilot::Types::ImageOptions;
use Moo;

has size    => (is => 'ro', default => sub { undef });
has quality => (is => 'ro', default => sub { undef });
has style   => (is => 'ro', default => sub { undef });

sub from_hashref {
    my ($class, $hr) = @_;
    return $class->new(
        size    => $hr->{size},
        quality => $hr->{quality},
        style   => $hr->{style},
    );
}

sub TO_JSON {
    my ($self) = @_;
    my %h;
    $h{size}    = $self->size    if defined $self->size;
    $h{quality} = $self->quality if defined $self->quality;
    $h{style}   = $self->style   if defined $self->style;
    return \%h;
}

# ============================================================================
# AssistantImageData - image data returned by the assistant
# ============================================================================
package GitHub::Copilot::Types::AssistantImageData;
use Moo;

has format        => (is => 'ro', default => sub { undef });
has base64        => (is => 'ro', default => sub { undef });
has url           => (is => 'ro', default => sub { undef });
has revisedPrompt => (is => 'ro', default => sub { undef });
has width         => (is => 'ro', default => sub { undef });
has height        => (is => 'ro', default => sub { undef });

sub from_hashref {
    my ($class, $hr) = @_;
    return $class->new(
        format        => $hr->{format},
        base64        => $hr->{base64},
        url           => $hr->{url},
        revisedPrompt => $hr->{revisedPrompt},
        width         => $hr->{width},
        height        => $hr->{height},
    );
}

sub TO_JSON {
    my ($self) = @_;
    my %h;
    $h{format}        = $self->format        if defined $self->format;
    $h{base64}        = $self->base64        if defined $self->base64;
    $h{url}           = $self->url           if defined $self->url;
    $h{revisedPrompt} = $self->revisedPrompt if defined $self->revisedPrompt;
    $h{width}         = $self->width         if defined $self->width;
    $h{height}        = $self->height        if defined $self->height;
    return \%h;
}

# ============================================================================
# ContentBlock - a block of content (text or image) in an assistant response
# ============================================================================
package GitHub::Copilot::Types::ContentBlock;
use Moo;

has type  => (is => 'ro', required => 1);
has text  => (is => 'ro', default => sub { undef });
has image => (is => 'ro', default => sub { undef });

sub from_hashref {
    my ($class, $hr) = @_;
    my $image;
    if (defined $hr->{image}) {
        $image = GitHub::Copilot::Types::AssistantImageData->from_hashref($hr->{image});
    }
    return $class->new(
        type  => $hr->{type} // 'text',
        text  => $hr->{text},
        image => $image,
    );
}

sub TO_JSON {
    my ($self) = @_;
    my %h = (type => $self->type);
    $h{text}  = $self->text  if defined $self->text;
    $h{image} = $self->image if defined $self->image;
    return \%h;
}

# ============================================================================
# MessageOptions
# ============================================================================
package GitHub::Copilot::Types::MessageOptions;
use Moo;

has prompt          => (is => 'ro', required => 1);
has attachments     => (is => 'ro', default => sub { undef });
has mode            => (is => 'ro', default => sub { undef });
has response_format => (is => 'ro', default => sub { undef });
has image_options   => (is => 'ro', default => sub { undef });
# Custom HTTP headers for outbound model requests
has request_headers => (is => 'ro', default => sub { undef });
# Per-message agent mode override (maps to agentMode on wire)
has agent_mode      => (is => 'ro', default => sub { undef });
# Display-only prompt shown to the user, distinct from the model prompt
has display_prompt  => (is => 'ro', default => sub { undef });
# Message provenance: 'user', 'system' or 'agent-<id>' (see MessageSource)
has source          => (is => 'ro', default => sub { undef });
# JSON Schema hashref requesting structured output (takes precedence over response_format)
has response_schema => (is => 'ro', default => sub { undef });
# Opaque caller-chosen turn identifier, echoed on the turn's events (maps to clientTurnId)
has client_turn_id  => (is => 'ro', default => sub { undef });

sub TO_JSON {
    my ($self) = @_;
    my %h = (prompt => $self->prompt);
    $h{source}         = $self->source          if defined $self->source;
    $h{clientTurnId}   = $self->client_turn_id  if defined $self->client_turn_id;
    $h{attachments}    = $self->attachments     if defined $self->attachments;
    $h{mode}           = $self->mode            if defined $self->mode;
    if (defined $self->response_schema) {
        $h{responseFormat} = {
            type       => 'json_schema',
            jsonSchema => { name => 'response', strict => \1, schema => $self->response_schema },
        };
    } elsif (defined $self->response_format) {
        $h{responseFormat} = $self->response_format;
    }
    $h{imageOptions}   = $self->image_options   if defined $self->image_options;
    $h{requestHeaders} = $self->request_headers if defined $self->request_headers;
    $h{agentMode}      = $self->agent_mode      if defined $self->agent_mode;
    $h{displayPrompt}  = $self->display_prompt  if defined $self->display_prompt;
    return \%h;
}

# ============================================================================
# MCPLocalServerConfig - local/stdio MCP server configuration
# ============================================================================
package GitHub::Copilot::Types::MCPLocalServerConfig;
use Moo;

has tools   => (is => 'ro', default => sub { ['*'] });
has type    => (is => 'ro', default => sub { undef });
has timeout => (is => 'ro', default => sub { undef });
has command => (is => 'ro', required => 1);
has args    => (is => 'ro', default => sub { [] });
has env     => (is => 'ro', default => sub { undef });
has cwd     => (is => 'ro', default => sub { undef });
# Tool search deferral: 'auto' or 'never' (see ToolDefer); undef uses the runtime default
has defer_tools => (is => 'ro', default => sub { undef });

sub TO_JSON {
    my ($self) = @_;
    my %h = (
        tools   => $self->tools,
        command => $self->command,
        args    => $self->args,
    );
    $h{type}    = $self->type    if defined $self->type;
    $h{timeout} = $self->timeout if defined $self->timeout;
    $h{env}     = $self->env     if defined $self->env;
    $h{cwd}     = $self->cwd     if defined $self->cwd;
    $h{deferTools} = $self->defer_tools if defined $self->defer_tools;
    return \%h;
}

# ============================================================================
# MCPRemoteServerConfig - remote HTTP/SSE MCP server configuration
# ============================================================================
package GitHub::Copilot::Types::MCPRemoteServerConfig;
use Moo;

has tools   => (is => 'ro', default => sub { ['*'] });
has type    => (is => 'ro', required => 1);
has timeout => (is => 'ro', default => sub { undef });
has url     => (is => 'ro', required => 1);
has headers => (is => 'ro', default => sub { undef });
# Tool search deferral: 'auto' or 'never' (see ToolDefer); undef uses the runtime default
has defer_tools => (is => 'ro', default => sub { undef });

sub TO_JSON {
    my ($self) = @_;
    my %h = (
        tools => $self->tools,
        type  => $self->type,
        url   => $self->url,
    );
    $h{timeout} = $self->timeout if defined $self->timeout;
    $h{headers} = $self->headers if defined $self->headers;
    $h{deferTools} = $self->defer_tools if defined $self->defer_tools;
    return \%h;
}

# ============================================================================
# Commands
# ============================================================================
package GitHub::Copilot::Types::CommandContext;
use Moo;

has session_id    => (is => 'ro', required => 1);
has command       => (is => 'ro', required => 1);
has command_name  => (is => 'ro', required => 1);
has args          => (is => 'ro', default => sub { '' });

# Definition of a slash command registered with the session.
package GitHub::Copilot::Types::CommandDefinition;
use Moo;

has name        => (is => 'ro', required => 1);
has description => (is => 'ro', default => sub { undef });
has handler     => (is => 'ro', required => 1);

# ============================================================================
# UI Elicitation
# ============================================================================
package GitHub::Copilot::Types::ElicitationContext;
use Moo;

has session_id         => (is => 'ro', required => 1);
has message            => (is => 'ro', required => 1);
has requested_schema   => (is => 'ro', default => sub { undef });
has mode               => (is => 'ro', default => sub { undef });
has elicitation_source => (is => 'ro', default => sub { undef });
has url                => (is => 'ro', default => sub { undef });
# Pending elicitation request id, and the request's opaque _meta hashref when sent
has request_id         => (is => 'ro', default => sub { undef });
has meta               => (is => 'ro', default => sub { undef });

# Result returned from an elicitation handler.
package GitHub::Copilot::Types::ElicitationResult;
use Moo;

# 'accept', 'decline' or 'cancel'
has action  => (is => 'ro', required => 1);
has content => (is => 'ro', default => sub { undef });
# Opaque _meta hashref sent back with the answer
has meta    => (is => 'ro', default => sub { undef });

sub TO_JSON {
    my ($self) = @_;
    my %h = (action => $self->action);
    $h{content} = $self->content if defined $self->content;
    $h{_meta}   = $self->meta    if defined $self->meta;
    return \%h;
}

# ============================================================================
# Host policy pre-check (experimental)
# ============================================================================

# HostPolicyPreCheckOptions - SessionConfig->host_policy_pre_check. on_request is
# a code ref receiving (HostPolicyPreCheckRequest, { session_id }) and returning
# 'approve' or 'defer', or a hashref { decision, policyRevision } (policyRevision
# defaults to policy_revision). It must decide without prompting or side effects.
package GitHub::Copilot::Types::HostPolicyPreCheckOptions;
use Moo;

# Host policy revision, an integer from 0 through 2**53 - 1
has policy_revision => (is => 'ro', required => 1);
has on_request      => (is => 'ro', required => 1);

# HostPolicyPreCheckRequest - one non-prompting host-policy decision the runtime
# requests before it invokes the Assisted Permissions judge.
package GitHub::Copilot::Types::HostPolicyPreCheckRequest;
use Moo;

has session_id         => (is => 'ro', default => sub { undef });
has request_id         => (is => 'ro', default => sub { undef });
# Same shape as permission.requested data.permissionRequest (hashref)
has permission_request => (is => 'ro', default => sub { undef });
# Same shape as permission.requested data.promptRequest (hashref)
has prompt_request     => (is => 'ro', default => sub { undef });
has agent_mode         => (is => 'ro', default => sub { undef });
# Live host policy revision whose decision the runtime will accept
has policy_revision    => (is => 'ro', default => sub { undef });

sub from_hashref {
    my ($class, $h) = @_;
    $h //= {};
    return $class->new(
        session_id         => $h->{sessionId},
        request_id         => $h->{requestId},
        permission_request => $h->{permissionRequest},
        prompt_request     => $h->{promptRequest},
        agent_mode         => $h->{agentMode},
        policy_revision    => $h->{policyRevision},
    );
}

# ============================================================================
# SessionConfig - configuration for creating a session
# ============================================================================
package GitHub::Copilot::Types::SessionConfig;
use Moo;
use Scalar::Util ();

has session_id             => (is => 'ro', default => sub { undef });
has model                  => (is => 'ro', default => sub { undef });
has reasoning_effort       => (is => 'ro', default => sub { undef });
has tools                  => (is => 'ro', default => sub { [] });
has system_message         => (is => 'ro', default => sub { undef });
has available_tools        => (is => 'ro', default => sub { undef });
has excluded_tools         => (is => 'ro', default => sub { undef });
has provider               => (is => 'ro', default => sub { undef });
has on_permission_request  => (is => 'ro', default => sub { undef });
has on_user_input_request  => (is => 'ro', default => sub { undef });
has on_exit_plan_mode      => (is => 'ro', default => sub { undef });
has hooks                  => (is => 'ro', default => sub { undef });
has working_directory      => (is => 'ro', default => sub { undef });
has streaming              => (is => 'ro', default => sub { undef });
has mcp_servers            => (is => 'ro', default => sub { undef });
has custom_agents          => (is => 'ro', default => sub { undef });
has config_dir             => (is => 'ro', default => sub { undef });
has skill_directories      => (is => 'ro', default => sub { undef });
has disabled_skills        => (is => 'ro', default => sub { undef });
has infinite_sessions      => (is => 'ro', default => sub { undef });
# Model capabilities overrides
has model_capabilities     => (is => 'ro', default => sub { undef });
# Auto-discover MCP server configs (default: false)
has enable_config_discovery => (is => 'ro', default => sub { undef });
# Include sub-agent streaming events (default: true)
has include_sub_agent_streaming_events => (is => 'ro', default => sub { undef });
# GitHub token for authentication. Overrides client-level token for this session only.
has github_token              => (is => 'ro', default => sub { undef });
has commands                => (is => 'ro', default => sub { undef });
has on_elicitation_request  => (is => 'ro', default => sub { undef });
# Instruction directories for prompt customization
has instruction_directories => (is => 'ro', default => sub { undef });
# System prompt text (alias for system_message, maps to systemPrompt on wire)
has system_prompt           => (is => 'ro', default => sub { undef });
# List of skill names to enable
has skills                  => (is => 'ro', default => sub { undef });
# Request headers to forward with each request
has request_headers         => (is => 'ro', default => sub { undef });
# Response format override (e.g. 'text', 'json_object')
has response_format         => (is => 'ro', default => sub { undef });
# Idle timeout in seconds for this session
has idle_timeout            => (is => 'ro', default => sub { undef });
# --- Upstream sync: additional session configuration ---------------------
# Enable inline citations in assistant responses
has enable_citations        => (is => 'ro', default => sub { undef });
# List of builtin agent names to exclude from this session
has excluded_builtin_agents => (is => 'ro', default => sub { undef });
# Spending / usage limits (SessionLimitsConfig object or hashref)
has session_limits          => (is => 'ro', default => sub { undef });
# Persistent memory configuration (MemoryConfiguration object or hashref)
has memory                  => (is => 'ro', default => sub { undef });
# OpenTelemetry export protocol (e.g. 'grpc', 'http/protobuf')
has otlp_protocol           => (is => 'ro', default => sub { undef });
# Stream responses over a WebSocket transport when true
has enable_web_socket_responses => (is => 'ro', default => sub { undef });
# Experiment assignment overrides (hashref)
has exp_assignments         => (is => 'ro', default => sub { undef });
# --- Second upstream-sync batch (2026-08 parity with @github/copilot-sdk) ---
# Enable session rewind
has rewind_enabled          => (is => 'ro', default => sub { undef });
# Additional session working directories (arrayref of strings)
has additional_directories  => (is => 'ro', default => sub { undef });
# MCP server names to disable (arrayref of strings)
has disabled_mcp_servers    => (is => 'ro', default => sub { undef });
# GitHub MCP tool configuration (hashref)
has github_mcp_tool_config  => (is => 'ro', default => sub { undef });
# Canvas provider config (hashref or provider-name string)
has canvas_provider         => (is => 'ro', default => sub { undef });
# Restrict custom agents to locally-defined agents only
has custom_agents_local_only => (is => 'ro', default => sub { undef });
# Built-in plugin directories (arrayref of strings)
has builtin_plugin_directories => (is => 'ro', default => sub { undef });
# Agent-factory authoring args schema (hashref)
has args_schema             => (is => 'ro', default => sub { undef });
# Permission decision context (hashref)
has decision_context        => (is => 'ro', default => sub { undef });
# Tool search configuration (hashref or boolean)
has tool_search             => (is => 'ro', default => sub { undef });
# Use the in-process FFI transport
has in_process              => (is => 'ro', default => sub { undef });
# Enable experimental mode
has experimental_mode       => (is => 'ro', default => sub { undef });
# Enable content exclusion
has content_exclusion       => (is => 'ro', default => sub { undef });
# MCP OAuth authorization handler (code ref); sets mcpAuthHandler flag on wire
has on_mcp_auth_request     => (is => 'ro', default => sub { undef });
# Post-tool-use hook (code ref)
has on_post_tool_use        => (is => 'ro', default => sub { undef });
# Pre-MCP-tool-call hook (code ref)
has on_pre_mcp_tool_call    => (is => 'ro', default => sub { undef });
# --- v2.6.0 upstream-sync options (parity with @github/copilot-sdk) ---
# Auto routing preference when the model is 'auto' (experimental; see AutoTier).
# Sent inside the capi object together with enable_web_socket_responses.
has auto_tier               => (is => 'ro', default => sub { undef });
# Ask-user prompt variant: 'legacy' or 'elicitation' (see AskUserVariant)
has ask_user_variant        => (is => 'ro', default => sub { undef });
# GitHub token provider (code ref receiving GitHubTokenProviderArgs); mutually
# exclusive with github_token
has github_token_provider   => (is => 'ro', default => sub { undef });
# Sandbox configuration (SandboxConfig object or wire hashref)
has sandbox_config          => (is => 'ro', default => sub { undef });
# Runtime feature flags (hashref of name => boolean); sent even when empty
has feature_flags           => (is => 'ro', default => sub { undef });
# Model allowlist (arrayref of model ids)
has allowed_models          => (is => 'ro', default => sub { undef });
# OAuth client ID metadata document URL
has auth_client_id_metadata_url => (is => 'ro', default => sub { undef });
# Human-readable session name (create only)
has name                    => (is => 'ro', default => sub { undef });
# Directories to load custom agents from (arrayref of strings)
has agent_directories       => (is => 'ro', default => sub { undef });
# Directories to load hooks from (arrayref of strings)
has hook_directories        => (is => 'ro', default => sub { undef });
# Whether an interactive user is present
has interactive_user        => (is => 'ro', default => sub { undef });
# Managed settings to ignore (arrayref of strings)
has excluded_managed_settings => (is => 'ro', default => sub { undef });
# Enforce managed model defaults
has enforce_managed_model_defaults => (is => 'ro', default => sub { undef });
# Working-directory trust: 'session' or 'user' (create only)
has trust_working_directory => (is => 'ro', default => sub { undef });
# Refresh custom instructions on session start (create only)
has refresh_custom_instructions => (is => 'ro', default => sub { undef });
# Allow recovering the conversation from the transcript (resume only)
has allow_transcript_recovery => (is => 'ro', default => sub { undef });
# Session-level image generation config (ImageGenerationConfig object or hashref)
has image_generation        => (is => 'ro', default => sub { undef });
# Autopilot continuation options (AutopilotOptions object or hashref)
has autopilot               => (is => 'ro', default => sub { undef });
# --- v3.0.0 (SDK protocol 4) options ---
# Named BYOK provider connections (arrayref of NamedProviderConfig objects or hashrefs)
has providers               => (is => 'ro', default => sub { undef });
# Models registered under named providers (arrayref of ProviderModelConfig objects or
# hashrefs); select one with 'provider/id'
has models                  => (is => 'ro', default => sub { undef });
# Named provider that serves unqualified model names. On resume, passing
# default_provider => undef explicitly clears the session's default provider.
has default_provider        => (is => 'ro', predicate => 'has_default_provider');
# Copilot API routing policy (CapiConfig object or hashref such as { enabled => 0 })
has capi                    => (is => 'ro', default => sub { undef });
# Shell authentication handler: code ref receiving (ShellAuthenticationRequest, { session_id })
# and returning a ShellAuthenticationResponse, a hashref or undef (cancel)
has on_shell_authentication_request => (is => 'ro', default => sub { undef });
# Memory store callback: code ref receiving (StoredMemory, { session_id })
has store_memory            => (is => 'ro', default => sub { undef });
# Permission mode: 'manual', 'assisted' or 'allow-all' (see PermissionMode)
has permission_mode         => (is => 'ro', default => sub { undef });
# --- v3.2.0 options ---
# Extension discovery sources: hashref with optional booleans user, project and
# plugins (for example { plugins => 0 } excludes plugin extension processes)
has extension_sources       => (is => 'ro', default => sub { undef });
# Standalone extension.mjs / extension.cjs / extension.js modules trusted by the
# host (arrayref of paths). Sent whenever supplied, including []; on resume an
# empty arrayref removes previously supplied entries.
has extension_paths         => (is => 'ro', default => sub { undef });
# Host policy pre-check (experimental): a HostPolicyPreCheckOptions object or a
# hashref { policy_revision, on_request }. Never sent in the session payload.
has host_policy_pre_check   => (is => 'ro', default => sub { undef });

# Serialize to session.create params; pass (resume => 1) for session.resume, which
# omits create-only fields (name, trustWorkingDirectory, refreshCustomInstructions)
# and adds resume-only ones (allowTranscriptRecovery).
sub to_wire {
    my ($self, %opts) = @_;
    my %payload;

    $payload{sessionId}       = $self->session_id       if defined $self->session_id;
    $payload{model}           = $self->model             if defined $self->model;
    $payload{reasoningEffort} = $self->reasoning_effort  if defined $self->reasoning_effort;

    if ($self->tools && @{ $self->tools }) {
        $payload{tools} = [ map { $_->to_wire } @{ $self->tools } ];
    }

    $payload{systemMessage}    = $self->system_message    if defined $self->system_message;
    $payload{availableTools}   = $self->available_tools   if defined $self->available_tools;
    $payload{excludedTools}    = $self->excluded_tools    if defined $self->excluded_tools;
    $payload{provider}         = $self->provider          if defined $self->provider;
    $payload{workingDirectory} = $self->working_directory if defined $self->working_directory;
    $payload{configDir}        = $self->config_dir        if defined $self->config_dir;
    $payload{mcpServers}       = $self->mcp_servers       if defined $self->mcp_servers;
    $payload{customAgents}     = $self->custom_agents     if defined $self->custom_agents;
    $payload{skillDirectories} = $self->skill_directories if defined $self->skill_directories;
    $payload{disabledSkills}   = $self->disabled_skills   if defined $self->disabled_skills;
    $payload{infiniteSessions} = $self->infinite_sessions if defined $self->infinite_sessions;
    $payload{modelCapabilities} = $self->model_capabilities if defined $self->model_capabilities;
    if (defined $self->enable_config_discovery) {
        $payload{enableConfigDiscovery} = $self->enable_config_discovery ? \1 : \0;
    }
    if (defined $self->include_sub_agent_streaming_events) {
        $payload{includeSubAgentStreamingEvents} = $self->include_sub_agent_streaming_events ? \1 : \0;
    }
    if (defined $self->github_token) {
        $payload{gitHubToken} = $self->github_token;
    }

    if (defined $self->system_prompt) {
        $payload{systemPrompt} = $self->system_prompt;
    }
    if (defined $self->skills) {
        $payload{skills} = $self->skills;
    }
    if (defined $self->request_headers) {
        $payload{requestHeaders} = $self->request_headers;
    }
    if (defined $self->response_format) {
        $payload{responseFormat} = $self->response_format;
    }
    if (defined $self->idle_timeout) {
        $payload{idleTimeout} = $self->idle_timeout;
    }
    if (defined $self->instruction_directories) {
        $payload{instructionDirectories} = $self->instruction_directories;
    }

    # --- Upstream sync: additional session configuration passthroughs ------
    if (defined $self->enable_citations) {
        $payload{enableCitations} = $self->enable_citations ? \1 : \0;
    }
    if (defined $self->excluded_builtin_agents) {
        $payload{excludedBuiltinAgents} = $self->excluded_builtin_agents;
    }
    if (defined $self->session_limits) {
        $payload{sessionLimits} = $self->session_limits;
    }
    if (defined $self->memory) {
        $payload{memory} = $self->memory;
    }
    if (defined $self->otlp_protocol) {
        $payload{otlpProtocol} = $self->otlp_protocol;
    }
    # enable_web_socket_responses is sent inside the capi object (see below).
    if (defined $self->exp_assignments) {
        $payload{expAssignments} = $self->exp_assignments;
    }
    # --- Second upstream-sync batch (2026-08 parity with @github/copilot-sdk) ---
    $payload{rewindEnabled}            = $self->rewind_enabled ? \1 : \0 if defined $self->rewind_enabled;
    $payload{additionalDirectories}    = $self->additional_directories    if defined $self->additional_directories;
    $payload{disabledMcpServers}       = $self->disabled_mcp_servers       if defined $self->disabled_mcp_servers;
    $payload{githubMcpToolConfig}      = $self->github_mcp_tool_config      if defined $self->github_mcp_tool_config;
    $payload{canvasProvider}           = $self->canvas_provider            if defined $self->canvas_provider;
    $payload{customAgentsLocalOnly}    = $self->custom_agents_local_only ? \1 : \0 if defined $self->custom_agents_local_only;
    $payload{builtinPluginDirectories} = $self->builtin_plugin_directories if defined $self->builtin_plugin_directories;
    $payload{argsSchema}               = $self->args_schema                if defined $self->args_schema;
    $payload{decisionContext}          = $self->decision_context           if defined $self->decision_context;
    $payload{toolSearch}               = $self->tool_search                if defined $self->tool_search;
    $payload{inProcess}                = $self->in_process ? \1 : \0        if defined $self->in_process;
    $payload{experimentalMode}         = $self->experimental_mode ? \1 : \0 if defined $self->experimental_mode;
    $payload{contentExclusion}         = $self->content_exclusion ? \1 : \0 if defined $self->content_exclusion;
    $payload{mcpAuthHandler} = \1 if defined $self->on_mcp_auth_request;
    $payload{onPostToolUse}  = \1 if defined $self->on_post_tool_use;
    $payload{onPreMcpToolCall} = \1 if defined $self->on_pre_mcp_tool_call;

    # --- v2.6.0 upstream-sync options (parity with @github/copilot-sdk) ---
    # An explicit capi ({ enabled => ... }) is merged with the Auto tier / WebSocket options.
    my %capi;
    if (defined $self->capi) {
        my $c = $self->capi;
        $c = $c->TO_JSON if Scalar::Util::blessed($c) && $c->can('TO_JSON');
        %capi = %$c if ref($c) eq 'HASH';
        $capi{enabled} = $capi{enabled} ? \1 : \0 if defined $capi{enabled} && !ref $capi{enabled};
    }
    $capi{autoTier} = $self->auto_tier if defined $self->auto_tier;
    $capi{enableWebSocketResponses} = $self->enable_web_socket_responses ? \1 : \0
        if defined $self->enable_web_socket_responses;
    $payload{capi} = \%capi if %capi;
    $payload{askUserVariant}          = $self->ask_user_variant            if defined $self->ask_user_variant;
    $payload{sandboxConfig}           = $self->sandbox_config              if defined $self->sandbox_config;
    if (defined $self->feature_flags) {
        my $flags = $self->feature_flags;
        $payload{featureFlags} = { map { $_ => ($flags->{$_} ? \1 : \0) } keys %$flags };
    }
    $payload{allowedModels}           = $self->allowed_models              if defined $self->allowed_models;
    $payload{authClientIdMetadataUrl} = $self->auth_client_id_metadata_url if defined $self->auth_client_id_metadata_url;
    $payload{agentDirectories}        = $self->agent_directories           if defined $self->agent_directories;
    $payload{hookDirectories}         = $self->hook_directories            if defined $self->hook_directories;
    $payload{interactiveUser}         = $self->interactive_user ? \1 : \0  if defined $self->interactive_user;
    $payload{excludedManagedSettings} = $self->excluded_managed_settings   if defined $self->excluded_managed_settings;
    $payload{enforceManagedModelDefaults} = $self->enforce_managed_model_defaults ? \1 : \0
        if defined $self->enforce_managed_model_defaults;
    $payload{imageGeneration}         = $self->image_generation            if defined $self->image_generation;
    $payload{autopilot}               = $self->autopilot                   if defined $self->autopilot;
    if ($opts{resume}) {
        $payload{allowTranscriptRecovery} = $self->allow_transcript_recovery ? \1 : \0
            if defined $self->allow_transcript_recovery;
    } else {
        $payload{name}                  = $self->name                    if defined $self->name;
        $payload{trustWorkingDirectory} = $self->trust_working_directory if defined $self->trust_working_directory;
        $payload{refreshCustomInstructions} = $self->refresh_custom_instructions ? \1 : \0
            if defined $self->refresh_custom_instructions;
    }

    $payload{requestPermission} = \1 if defined $self->on_permission_request;
    $payload{requestUserInput}  = \1 if defined $self->on_user_input_request;
    $payload{requestElicitation} = \1 if defined $self->on_elicitation_request;

    if (defined $self->hooks) {
        my $hooks = $self->hooks;
        my $has_hooks = 0;
        for my $key (keys %$hooks) {
            if (defined $hooks->{$key}) {
                $has_hooks = 1;
                last;
            }
        }
        $payload{hooks} = \1 if $has_hooks;
    }

    if (defined $self->streaming) {
        $payload{streaming} = $self->streaming ? \1 : \0;
    }

    # --- v3.0.0 (SDK protocol 4) options ---
    $payload{providers} = $self->providers if defined $self->providers;
    $payload{models}    = $self->models    if defined $self->models;
    # On resume an explicit default_provider => undef clears the default provider.
    if ($opts{resume} ? $self->has_default_provider : defined $self->default_provider) {
        $payload{defaultProvider} = $self->default_provider;
    }
    $payload{requestShellAuthentication} = \1 if defined $self->on_shell_authentication_request;
    $payload{hasMemoryStore}             = \1 if defined $self->store_memory;
    $payload{permissionMode} = $self->permission_mode if defined $self->permission_mode;

    # Slash commands the session answers through command.execute events.
    if (defined $self->commands) {
        $payload{commands} = [
            map {
                my $command = $_;
                my ($name, $description) = Scalar::Util::blessed($command)
                    ? ($command->name, $command->description)
                    : ($command->{name}, $command->{description});
                { name => $name, description => $description // '' };
            } @{ $self->commands }
        ];
    }

    # --- v3.2.0 options (root-level keys) ---
    if (defined $self->extension_sources) {
        my $sources = $self->extension_sources;
        $sources = $sources->TO_JSON if Scalar::Util::blessed($sources) && $sources->can('TO_JSON');
        my %wire;
        for my $key (qw(user project plugins)) {
            $wire{$key} = $sources->{$key} ? \1 : \0
                if ref($sources) eq 'HASH' && defined $sources->{$key};
        }
        $payload{extensionSources} = \%wire;
    }
    if (defined $self->extension_paths) {
        my $paths = $self->extension_paths;
        $payload{extensionPaths} = ref($paths) eq 'ARRAY' ? [ @$paths ] : [ $paths ];
    }

    return \%payload;
}

# ============================================================================
# System message configuration types
# ============================================================================

# Known system prompt section identifiers for "customize" mode.
package GitHub::Copilot::Types::SystemPromptSection;

use constant {
    IDENTITY            => 'identity',
    TONE                => 'tone',
    TOOL_EFFICIENCY     => 'tool_efficiency',
    ENVIRONMENT_CONTEXT => 'environment_context',
    CODE_CHANGE_RULES   => 'code_change_rules',
    GUIDELINES          => 'guidelines',
    SAFETY              => 'safety',
    TOOL_INSTRUCTIONS   => 'tool_instructions',
    CUSTOM_INSTRUCTIONS => 'custom_instructions',
    LAST_INSTRUCTIONS   => 'last_instructions',
};

# Override action for a system prompt section.
package GitHub::Copilot::Types::SectionOverrideAction;

use constant {
    REPLACE => 'replace',
    REMOVE  => 'remove',
    APPEND  => 'append',
    PREPEND => 'prepend',
};

# Override operation for a single system prompt section.
package GitHub::Copilot::Types::SectionOverride;
use Moo;

has action  => (is => 'ro', required => 1);
has content => (is => 'ro', default => sub { undef });

sub TO_JSON {
    my ($self) = @_;
    my %h = (action => $self->action);
    $h{content} = $self->content if defined $self->content;
    return \%h;
}

# System message configuration.
# Supports "append" (default), "replace", and "customize" modes.
package GitHub::Copilot::Types::SystemMessageConfig;
use Moo;

has mode     => (is => 'ro', default => sub { undef });
has content  => (is => 'ro', default => sub { undef });
has sections => (is => 'ro', default => sub { undef }); # hashref of section => SectionOverride

sub TO_JSON {
    my ($self) = @_;
    my %h;
    $h{mode}    = $self->mode    if defined $self->mode;
    $h{content} = $self->content if defined $self->content;
    if (defined $self->sections) {
        my %sec;
        for my $key (keys %{ $self->sections }) {
            $sec{$key} = $self->sections->{$key}->TO_JSON;
        }
        $h{sections} = \%sec;
    }
    return \%h;
}

# ============================================================================
# ClientConfig - client/connection configuration
# ============================================================================
package GitHub::Copilot::Types::ClientConfig;
use Moo;

# Server-wide idle timeout for sessions in seconds
has session_idle_timeout_seconds => (is => 'ro', default => sub { undef });
# Session filesystem provider (hashref of code references)
has session_fs => (is => 'ro', default => sub { undef });
# GitHub token for authentication.
has github_token => (is => 'ro', default => sub { undef });
# Copilot home directory path
has copilot_home => (is => 'ro', default => sub { undef });
# TCP connection token for authentication
has tcp_connection_token => (is => 'ro', default => sub { undef });

sub TO_JSON {
    my ($self) = @_;
    my %h;
    $h{sessionIdleTimeoutSeconds} = $self->session_idle_timeout_seconds
        if defined $self->session_idle_timeout_seconds;
    $h{gitHubToken} = $self->github_token
        if defined $self->github_token;
    $h{copilotHome} = $self->copilot_home
        if defined $self->copilot_home;
    $h{tcpConnectionToken} = $self->tcp_connection_token
        if defined $self->tcp_connection_token;
    return \%h;
}

# ============================================================================
# CustomAgentConfig - configuration for a custom agent
# ============================================================================
package GitHub::Copilot::Types::CustomAgentConfig;
use Moo;

has name        => (is => 'ro', required => 1);
has description => (is => 'ro', default => sub { undef });
has prompt      => (is => 'ro', default => sub { undef });
# List of skill names to preload
has skills      => (is => 'ro', default => sub { undef });

sub TO_JSON {
    my ($self) = @_;
    my %h = (name => $self->name);
    $h{description} = $self->description if defined $self->description;
    $h{prompt}      = $self->prompt      if defined $self->prompt;
    $h{skills}      = $self->skills      if defined $self->skills;
    return \%h;
}

# ============================================================================
# SessionHooks - configuration for session hooks (hashref-based)
# ============================================================================
# Hooks are passed as a simple hashref with keys:
#   on_pre_tool_use         => sub { ... }
#   on_post_tool_use        => sub { ... }
#   on_user_prompt_submitted => sub { ... }
#   on_session_start        => sub { ... }
#   on_session_end          => sub { ... }
#   on_error_occurred       => sub { ... }
#   on_subagent_start       => sub { ... }
#   on_subagent_stop        => sub { ... }
#
# The mapping to wire hookType strings is:
#   preToolUse           => on_pre_tool_use
#   postToolUse          => on_post_tool_use
#   userPromptSubmitted  => on_user_prompt_submitted
#   userPromptTransformed => on_user_prompt_transformed
#   sessionStart         => on_session_start
#   sessionEnd           => on_session_end
#   errorOccurred        => on_error_occurred
#   subagentStart        => on_subagent_start
#   subagentStop         => on_subagent_stop
#
# subagentStart input: base hook fields plus transcriptPath, agentName,
# agentDisplayName, agentDescription; output: { additionalContext => ... }.
# subagentStop input: the start fields plus agentId, agentType, stopReason
# ('end_turn') and response; output: { decision => 'block'|'allow', reason => ...,
# modifiedResponse => ... }.

# ============================================================================
# SessionFsConfig - configuration for a session filesystem provider
# ============================================================================
package GitHub::Copilot::Types::SessionFsConfig;
use Moo;

has initial_cwd        => (is => 'ro', required => 1);
has session_state_path => (is => 'ro', required => 1);
has conventions        => (is => 'ro', required => 1);

sub TO_JSON {
    my ($self) = @_;
    return {
        initialCwd       => $self->initial_cwd,
        sessionStatePath => $self->session_state_path,
        conventions      => $self->conventions,
    };
}

# ============================================================================
# SessionFsFileInfo - file metadata from session filesystem operations
# ============================================================================
package GitHub::Copilot::Types::SessionFsFileInfo;
use Moo;

has name         => (is => 'ro', required => 1);
has size         => (is => 'ro', default => sub { 0 });
has isDirectory  => (is => 'ro', default => sub { 0 });
has isFile       => (is => 'ro', default => sub { 0 });
has createdAt    => (is => 'ro', default => sub { undef });
has modifiedAt   => (is => 'ro', default => sub { undef });

sub from_hashref {
    my ($class, $hr) = @_;
    return $class->new(
        name        => $hr->{name}        // '',
        size        => $hr->{size}        // 0,
        isDirectory => $hr->{isDirectory} // 0,
        isFile      => $hr->{isFile}      // 0,
        createdAt   => $hr->{createdAt},
        modifiedAt  => $hr->{modifiedAt},
    );
}

sub TO_JSON {
    my ($self) = @_;
    my %h = (
        name        => $self->name,
        size        => $self->size,
        isDirectory => $self->isDirectory ? \1 : \0,
        isFile      => $self->isFile      ? \1 : \0,
    );
    $h{createdAt}  = $self->createdAt  if defined $self->createdAt;
    $h{modifiedAt} = $self->modifiedAt if defined $self->modifiedAt;
    return \%h;
}

# ============================================================================
# SessionFsProvider convention
# ============================================================================
# To implement a session filesystem provider in Perl, supply a hashref with
# the following code references:
#
#   read_file         => sub { my ($session_id, $path) = @_; ... }
#   write_file        => sub { my ($session_id, $path, $content) = @_; ... }
#   append_file       => sub { my ($session_id, $path, $content) = @_; ... }
#   exists            => sub { my ($session_id, $path) = @_; ... }
#   stat              => sub { my ($session_id, $path) = @_; ... }
#   mkdir             => sub { my ($session_id, $path, $recursive) = @_; ... }
#   readdir           => sub { my ($session_id, $path) = @_; ... }
#   readdir_with_types => sub { my ($session_id, $path) = @_; ... }
#   rm                => sub { my ($session_id, $path, $recursive) = @_; ... }
#   rename            => sub { my ($session_id, $old_path, $new_path) = @_; ... }

# ============================================================================
# Upstream sync: additional configuration types & constants
# ============================================================================

# SessionLimitsConfig - spending / usage limits for a session.
package GitHub::Copilot::Types::SessionLimitsConfig;
use Moo;

# Maximum AI credits this session may consume before it is halted.
has max_ai_credits => (is => 'ro', default => sub { undef });
# Maximum number of model requests permitted for this session.
has max_requests   => (is => 'ro', default => sub { undef });

sub TO_JSON {
    my ($self) = @_;
    my %h;
    $h{maxAiCredits} = $self->max_ai_credits if defined $self->max_ai_credits;
    $h{maxRequests}  = $self->max_requests   if defined $self->max_requests;
    return \%h;
}

# MemoryConfiguration - persistent memory settings for a session.
package GitHub::Copilot::Types::MemoryConfiguration;
use Moo;

# Enable persistent memory for this session.
has enabled => (is => 'ro', default => sub { undef });
# Filesystem path used to store memory state.
has path    => (is => 'ro', default => sub { undef });

sub TO_JSON {
    my ($self) = @_;
    my %h;
    $h{enabled} = $self->enabled ? \1 : \0 if defined $self->enabled;
    $h{path}    = $self->path              if defined $self->path;
    return \%h;
}

# ProviderTokenArgs - arguments passed to a bearer-token provider callback.
package GitHub::Copilot::Types::ProviderTokenArgs;
use Moo;

# Model provider identifier requesting the token (e.g. 'openai').
has provider => (is => 'ro', default => sub { undef });
# Target request URL the token will authorize.
has url      => (is => 'ro', default => sub { undef });

sub TO_JSON {
    my ($self) = @_;
    my %h;
    $h{provider} = $self->provider if defined $self->provider;
    $h{url}      = $self->url      if defined $self->url;
    return \%h;
}

# CopilotRequestHandler - base class for custom outbound HTTP handling (BYOK).
# Subclass and override send_request to intercept model requests.
package GitHub::Copilot::Types::CopilotRequestHandler;
use Moo;
use Carp qw(croak);

sub send_request {
    my ($self, $request) = @_;
    croak "CopilotRequestHandler->send_request must be implemented by a subclass";
}

# ToolDefer - tool permission deferral modes.
package GitHub::Copilot::Types::ToolDefer;

use constant {
    DEFER => 'defer',
    AUTO  => 'auto',
    NEVER => 'never',
};

# SystemMessageSection - known system message section identifiers.
package GitHub::Copilot::Types::SystemMessageSection;

use constant {
    PREAMBLE          => 'preamble',
    IDENTITY          => 'identity',
    TOOL_INSTRUCTIONS => 'tool_instructions',
    PRESERVE          => 'preserve',
};

# GitHubAttachment - GitHub attachment reference kinds.
package GitHub::Copilot::Types::GitHubAttachment;

use constant {
    GITHUB_COMMIT       => 'github_commit',
    GITHUB_REPOSITORY   => 'github_repository',
    GITHUB_PULL_REQUEST => 'github_pull_request',
    GITHUB_ISSUE        => 'github_issue',
    GITHUB_FILE         => 'github_file',
};

# ============================================================================
# v2.6.0 upstream-sync types & constants (parity with @github/copilot-sdk)
# ============================================================================

# ClientInfo - identity of the integrating application. When any field is set,
# the client sends it on the `connect` handshake (as editorName / editorVersion /
# extensionName / extensionVersion) so the runtime attributes its telemetry to it.
package GitHub::Copilot::Types::ClientInfo;
use Moo;

has application_name    => (is => 'ro', default => sub { undef });
has application_version => (is => 'ro', default => sub { undef });
has integration_name    => (is => 'ro', default => sub { undef });
has integration_version => (is => 'ro', default => sub { undef });

# Returns the wire hashref with only non-empty fields, or undef when all are empty.
sub to_wire {
    my ($self) = @_;
    my %h;
    $h{editorName}       = $self->application_name    if defined $self->application_name    && length $self->application_name;
    $h{editorVersion}    = $self->application_version if defined $self->application_version && length $self->application_version;
    $h{extensionName}    = $self->integration_name    if defined $self->integration_name    && length $self->integration_name;
    $h{extensionVersion} = $self->integration_version if defined $self->integration_version && length $self->integration_version;
    return %h ? \%h : undef;
}

# AutoTier - Auto routing preference when the session model is 'auto' (experimental).
package GitHub::Copilot::Types::AutoTier;

use constant {
    EFFICIENCY   => 'efficiency',
    BALANCE      => 'balance',
    INTELLIGENCE => 'intelligence',
    FAST         => 'fast',
};

# AskUserVariant - wire shape used for ask-user prompts.
package GitHub::Copilot::Types::AskUserVariant;

use constant {
    LEGACY      => 'legacy',
    ELICITATION => 'elicitation',
};

# WorkingDirectoryTrust - scope of the trust granted at session creation.
package GitHub::Copilot::Types::WorkingDirectoryTrust;

use constant {
    SESSION => 'session',
    USER    => 'user',
};

# ModelProvider - BYOK provider families for ProviderConfig->model_provider.
package GitHub::Copilot::Types::ModelProvider;

use constant {
    OPENAI        => 'openai',
    ANTHROPIC     => 'anthropic',
    AZURE_OPENAI  => 'azure_openai',
    OLLAMA        => 'ollama',
    LM_STUDIO     => 'lm_studio',
    FOUNDRY_LOCAL => 'foundry_local',
    LLAMA_CPP     => 'llama_cpp',
};

# MessageSource - message provenance for MessageOptions->source.
package GitHub::Copilot::Types::MessageSource;

use constant {
    USER   => 'user',
    SYSTEM => 'system',
};

# Build the 'agent-<id>' source. Callable as MessageSource->agent($id) or
# GitHub::Copilot::Types::MessageSource::agent($id).
sub agent {
    my $agent_id = @_ > 1 ? $_[1] : $_[0];
    return 'agent-' . $agent_id;
}

# ProviderConfig - custom API provider configuration (BYOK).
package GitHub::Copilot::Types::ProviderConfig;
use Moo;

has type            => (is => 'ro', default => sub { undef });
has wire_api        => (is => 'ro', default => sub { undef });
has base_url        => (is => 'ro', default => sub { undef });
has api_key         => (is => 'ro', default => sub { undef });
has bearer_token    => (is => 'ro', default => sub { undef });
# Azure options hashref, e.g. { apiVersion => '2024-10-21' }
has azure           => (is => 'ro', default => sub { undef });
# Provider family (see ModelProvider): openai, anthropic, azure_openai, ollama,
# lm_studio, foundry_local, llama_cpp
has model_provider  => (is => 'ro', default => sub { undef });
# Command whose stdout is used as the API key
has api_key_command => (is => 'ro', default => sub { undef });

sub TO_JSON {
    my ($self) = @_;
    my %h;
    $h{type}          = $self->type            if defined $self->type;
    $h{wireApi}       = $self->wire_api        if defined $self->wire_api;
    $h{baseUrl}       = $self->base_url        if defined $self->base_url;
    $h{apiKey}        = $self->api_key         if defined $self->api_key;
    $h{bearerToken}   = $self->bearer_token    if defined $self->bearer_token;
    $h{azure}         = $self->azure           if defined $self->azure;
    $h{modelProvider} = $self->model_provider  if defined $self->model_provider;
    $h{apiKeyCommand} = $self->api_key_command if defined $self->api_key_command;
    return \%h;
}

# GitHubTokenProviderArgs - arguments passed to a github_token_provider code ref.
package GitHub::Copilot::Types::GitHubTokenProviderArgs;
use Moo;

# Effective GitHub host the token is for
has host       => (is => 'ro', default => sub { undef });
# Session receiving the token (undef before a cloud session has an id)
has session_id => (is => 'ro', default => sub { undef });
# 'initial' or 'refresh'
has reason     => (is => 'ro', default => sub { undef });

# GitHubTokenResult - value returned by a github_token_provider: a token or a
# cancellation. Providers may also return a plain hashref.
package GitHub::Copilot::Types::GitHubTokenResult;
use Moo;

has kind         => (is => 'ro', default => sub { 'token' });
has access_token => (is => 'ro', default => sub { undef });
has token_type   => (is => 'ro', default => sub { undef });
# Remaining token lifetime in seconds
has expires_in   => (is => 'ro', default => sub { undef });

sub token {
    my ($class, %args) = @_;
    return $class->new(%args, kind => 'token');
}

sub cancelled {
    my ($class) = @_;
    return $class->new(kind => 'cancelled');
}

sub TO_JSON {
    my ($self) = @_;
    return { kind => 'cancelled' } if $self->kind eq 'cancelled';
    my %h = (
        kind        => 'token',
        accessToken => $self->access_token,
        expiresIn   => (defined $self->expires_in ? $self->expires_in + 0 : undef),
    );
    $h{tokenType} = $self->token_type if defined $self->token_type;
    return \%h;
}

# SandboxConfig - session sandbox configuration. allow_bypass opts in to letting
# the agent request that an individual command run outside the sandbox through
# the normal permission flow.
package GitHub::Copilot::Types::SandboxConfig;
use Moo;

has enabled                       => (is => 'ro', default => sub { 0 });
# User-managed policy fragment (hashref) merged into the base policy
has user_policy                   => (is => 'ro', default => sub { undef });
has add_current_working_directory => (is => 'ro', default => sub { undef });
has sandbox_mcp_servers           => (is => 'ro', default => sub { undef });
has sandbox_lsp_servers           => (is => 'ro', default => sub { undef });
has sandbox_extensions            => (is => 'ro', default => sub { undef });
has allow_bypass                  => (is => 'ro', default => sub { undef });

sub TO_JSON {
    my ($self) = @_;
    my %h = (enabled => $self->enabled ? \1 : \0);
    $h{userPolicy}                 = $self->user_policy if defined $self->user_policy;
    $h{addCurrentWorkingDirectory} = $self->add_current_working_directory ? \1 : \0
        if defined $self->add_current_working_directory;
    $h{sandboxMcpServers} = $self->sandbox_mcp_servers ? \1 : \0 if defined $self->sandbox_mcp_servers;
    $h{sandboxLspServers} = $self->sandbox_lsp_servers ? \1 : \0 if defined $self->sandbox_lsp_servers;
    $h{sandboxExtensions} = $self->sandbox_extensions  ? \1 : \0 if defined $self->sandbox_extensions;
    $h{allowBypass}       = $self->allow_bypass        ? \1 : \0 if defined $self->allow_bypass;
    return \%h;
}

# ImageGenerationConfig - session-level image generation configuration.
package GitHub::Copilot::Types::ImageGenerationConfig;
use Moo;

has enabled      => (is => 'ro', default => sub { undef });
has watermark    => (is => 'ro', default => sub { undef });
has save_to_disk => (is => 'ro', default => sub { undef });

sub TO_JSON {
    my ($self) = @_;
    my %h;
    $h{enabled}    = $self->enabled      ? \1 : \0 if defined $self->enabled;
    $h{watermark}  = $self->watermark    ? \1 : \0 if defined $self->watermark;
    $h{saveToDisk} = $self->save_to_disk ? \1 : \0 if defined $self->save_to_disk;
    return \%h;
}

# AutopilotOptions - runtime-owned Autopilot continuation options.
package GitHub::Copilot::Types::AutopilotOptions;
use Moo;

has continuation_enabled => (is => 'ro', default => sub { undef });
has max_continues        => (is => 'ro', default => sub { undef });

sub TO_JSON {
    my ($self) = @_;
    my %h;
    $h{continuationEnabled} = $self->continuation_enabled ? \1 : \0 if defined $self->continuation_enabled;
    $h{maxContinues}        = $self->max_continues + 0              if defined $self->max_continues;
    return \%h;
}

# ModelLimitsOverride - limit overrides for SessionConfig->model_capabilities.
# Wire keys are snake_case (max_prompt_tokens, max_output_tokens, max_context_window_tokens).
package GitHub::Copilot::Types::ModelLimitsOverride;
use Moo;

has max_prompt_tokens         => (is => 'ro', default => sub { undef });
has max_output_tokens         => (is => 'ro', default => sub { undef });
has max_context_window_tokens => (is => 'ro', default => sub { undef });

sub TO_JSON {
    my ($self) = @_;
    my %h;
    $h{max_prompt_tokens}         = $self->max_prompt_tokens + 0         if defined $self->max_prompt_tokens;
    $h{max_output_tokens}         = $self->max_output_tokens + 0         if defined $self->max_output_tokens;
    $h{max_context_window_tokens} = $self->max_context_window_tokens + 0 if defined $self->max_context_window_tokens;
    return \%h;
}

# ModelCapabilitiesOverride - per-property model capability overrides
# (SessionConfig->model_capabilities). limits may be a ModelLimitsOverride or hashref.
package GitHub::Copilot::Types::ModelCapabilitiesOverride;
use Moo;

has supports => (is => 'ro', default => sub { undef });
has limits   => (is => 'ro', default => sub { undef });

sub TO_JSON {
    my ($self) = @_;
    my %h;
    $h{supports} = $self->supports if defined $self->supports;
    $h{limits}   = $self->limits   if defined $self->limits;
    return \%h;
}

# ============================================================================
# v3.0.0 types & constants (SDK protocol 4, parity with the Microsoft Copilot SDK 2.0)
# ============================================================================

# ClientMode - client `mode` option. 'coding-agent' (the default) keeps the CLI-like
# coding tools and defaults. 'empty' requires every session to set available_tools
# and applies conservative session defaults (no telemetry, in-memory OAuth and
# embedding storage, no cross-session store or memory, no on-demand instruction
# discovery, repository hooks or host git operations). 'copilot-cli' is a legacy
# alias of 'coding-agent'.
package GitHub::Copilot::Types::ClientMode;

use constant {
    CODING_AGENT => 'coding-agent',
    EMPTY        => 'empty',
    COPILOT_CLI  => 'copilot-cli',
};

# NamedProviderConfig - a named BYOK provider connection (SessionConfig->providers).
# Select a registered model with 'provider/id' (see ProviderModelConfig) or set
# default_provider to route unqualified model names through this connection.
package GitHub::Copilot::Types::NamedProviderConfig;
use Moo;

has name              => (is => 'ro', required => 1);
has type              => (is => 'ro', default => sub { undef });
has base_url          => (is => 'ro', default => sub { undef });
has api_key           => (is => 'ro', default => sub { undef });
has api_key_command   => (is => 'ro', default => sub { undef });
has bearer_token      => (is => 'ro', default => sub { undef });
has wire_api          => (is => 'ro', default => sub { undef });
has transport         => (is => 'ro', default => sub { undef });
# Azure options hashref, e.g. { apiVersion => '2024-10-21' }
has azure             => (is => 'ro', default => sub { undef });
# Extra HTTP headers hashref
has headers           => (is => 'ro', default => sub { undef });
has model_provider    => (is => 'ro', default => sub { undef });

sub TO_JSON {
    my ($self) = @_;
    my %h = (name => $self->name);
    $h{type}          = $self->type            if defined $self->type;
    $h{baseUrl}       = $self->base_url        if defined $self->base_url;
    $h{apiKey}        = $self->api_key         if defined $self->api_key;
    $h{apiKeyCommand} = $self->api_key_command if defined $self->api_key_command;
    $h{bearerToken}   = $self->bearer_token    if defined $self->bearer_token;
    $h{wireApi}       = $self->wire_api        if defined $self->wire_api;
    $h{transport}     = $self->transport       if defined $self->transport;
    $h{azure}         = $self->azure           if defined $self->azure;
    $h{headers}       = $self->headers         if defined $self->headers;
    $h{modelProvider} = $self->model_provider  if defined $self->model_provider;
    return \%h;
}

# ProviderModelConfig - a model registered under a named provider
# (SessionConfig->models). The canonical selection id is 'provider/id'; model_id is
# the known base model and wire_model the name sent to the provider API (both
# default to id).
package GitHub::Copilot::Types::ProviderModelConfig;
use Moo;

has provider                  => (is => 'ro', required => 1);
has id                        => (is => 'ro', required => 1);
has model_id                  => (is => 'ro', default => sub { undef });
has wire_model                => (is => 'ro', default => sub { undef });
has name                      => (is => 'ro', default => sub { undef });
has max_prompt_tokens         => (is => 'ro', default => sub { undef });
has max_context_window_tokens => (is => 'ro', default => sub { undef });
has max_output_tokens         => (is => 'ro', default => sub { undef });
# Capability overrides (ModelCapabilitiesOverride or hashref)
has capabilities              => (is => 'ro', default => sub { undef });

sub TO_JSON {
    my ($self) = @_;
    my %h = (provider => $self->provider, id => $self->id);
    $h{modelId}                = $self->model_id                       if defined $self->model_id;
    $h{wireModel}              = $self->wire_model                     if defined $self->wire_model;
    $h{name}                   = $self->name                           if defined $self->name;
    $h{maxPromptTokens}        = $self->max_prompt_tokens + 0          if defined $self->max_prompt_tokens;
    $h{maxContextWindowTokens} = $self->max_context_window_tokens + 0  if defined $self->max_context_window_tokens;
    $h{maxOutputTokens}        = $self->max_output_tokens + 0          if defined $self->max_output_tokens;
    $h{capabilities}           = $self->capabilities                   if defined $self->capabilities;
    return \%h;
}

# CapiConfig - Copilot API (CAPI) routing policy (SessionConfig->capi). Set
# enabled => 0 for a BYOK-only model catalog.
package GitHub::Copilot::Types::CapiConfig;
use Moo;

has enabled => (is => 'ro', default => sub { undef });

sub TO_JSON {
    my ($self) = @_;
    return defined $self->enabled ? { enabled => ($self->enabled ? \1 : \0) } : {};
}

# ShellOutputData - data of a live 'tool.shell_output' session event.
package GitHub::Copilot::Types::ShellOutputData;
use Moo;

use constant {
    EVENT_TYPE    => 'tool.shell_output',
    STREAM_STDOUT => 'stdout',
    STREAM_STDERR => 'stderr',
};

has tool_call_id => (is => 'ro', default => sub { undef });
has text         => (is => 'ro', default => sub { '' });
# Zero-based publication order across both streams of the tool call
has sequence     => (is => 'ro', default => sub { 0 });
# 'stdout', 'stderr' or undef (stdout)
has stream       => (is => 'ro', default => sub { undef });

sub from_hashref {
    my ($class, $h) = @_;
    return $class->new(
        tool_call_id => $h->{toolCallId},
        text         => $h->{text} // '',
        sequence     => $h->{sequence} // 0,
        stream       => $h->{stream},
    );
}

# ShellAuthenticationRequest - a shell program asking for credentials
# (SessionConfig->on_shell_authentication_request).
package GitHub::Copilot::Types::ShellAuthenticationRequest;
use Moo;

use constant {
    INPUT_SECRET  => 'secret',
    INPUT_TEXT    => 'text',
    INPUT_CONFIRM => 'confirm',
};

has session_id => (is => 'ro', default => sub { undef });
has request_id => (is => 'ro', default => sub { undef });
has program    => (is => 'ro', default => sub { undef });
has prompt     => (is => 'ro', default => sub { undef });
# 'secret', 'text' or 'confirm'
has input_kind => (is => 'ro', default => sub { undef });
has command    => (is => 'ro', default => sub { '' });
has cwd        => (is => 'ro', default => sub { '' });

sub from_hashref {
    my ($class, $h) = @_;
    return $class->new(
        session_id => $h->{sessionId},
        request_id => $h->{requestId},
        program    => $h->{program},
        prompt     => $h->{prompt},
        input_kind => $h->{inputKind},
        command    => (defined $h->{command} && !ref $h->{command} ? $h->{command} : ''),
        cwd        => (defined $h->{cwd} && !ref $h->{cwd} ? $h->{cwd} : ''),
    );
}

# ShellAuthenticationResponse - answer to a ShellAuthenticationRequest: 'accept'
# with a value, or 'cancel'. Handlers may also return a hashref or undef (cancel).
package GitHub::Copilot::Types::ShellAuthenticationResponse;
use Moo;

has action => (is => 'ro', required => 1);
has value  => (is => 'ro', default => sub { undef });

sub accept {
    my ($class, $value) = @_;
    return $class->new(action => 'accept', value => $value);
}

sub cancel {
    my ($class) = @_;
    return $class->new(action => 'cancel');
}

sub TO_JSON {
    my ($self) = @_;
    return { action => 'accept', value => $self->value }
        if $self->action eq 'accept' && defined $self->value;
    return { action => 'cancel' };
}

# StoredMemory - a memory the agent asked to store (SessionConfig->store_memory).
package GitHub::Copilot::Types::StoredMemory;
use Moo;

has session_id => (is => 'ro', default => sub { undef });
has subject    => (is => 'ro', default => sub { undef });
has fact       => (is => 'ro', default => sub { undef });
has citations  => (is => 'ro', default => sub { undef });
has reason     => (is => 'ro', default => sub { undef });

sub from_hashref {
    my ($class, $h) = @_;
    return $class->new(
        session_id => $h->{sessionId},
        subject    => $h->{subject},
        fact       => $h->{fact},
        citations  => $h->{citations},
        reason     => $h->{reason},
    );
}

# NetworkScope - traffic served by the NetworkConfig callbacks.
package GitHub::Copilot::Types::NetworkScope;

use constant {
    CONNECTION => 'connection',
    RUNTIME    => 'runtime',
};

# NetworkConfig - host network callbacks (client `network` option). Each callback
# is an optional code ref: resolve_proxy receives a NetworkResolveProxyRequest and
# returns a PAC-style proxy list string (or undef to keep the runtime's own
# resolution); authenticate_negotiate receives a NetworkAuthenticateNegotiateRequest
# and returns a base64 SPNEGO token or undef; authenticate_basic receives a
# NetworkAuthenticateBasicRequest and returns { username, password } or undef.
# Tokens and passwords are never logged.
package GitHub::Copilot::Types::NetworkConfig;
use Moo;

# 'connection' (default) or 'runtime' (see NetworkScope)
has scope                  => (is => 'ro', default => sub { undef });
has resolve_proxy          => (is => 'ro', default => sub { undef });
has authenticate_negotiate => (is => 'ro', default => sub { undef });
has authenticate_basic     => (is => 'ro', default => sub { undef });

sub has_any_callback {
    my ($self) = @_;
    return defined $self->resolve_proxy || defined $self->authenticate_negotiate
        || defined $self->authenticate_basic;
}

# NetworkResolveProxyRequest - request target passed to resolve_proxy.
package GitHub::Copilot::Types::NetworkResolveProxyRequest;
use Moo;

has url => (is => 'ro', default => sub { undef });

# NetworkAuthenticateNegotiateRequest - Kerberos service principal passed to
# authenticate_negotiate.
package GitHub::Copilot::Types::NetworkAuthenticateNegotiateRequest;
use Moo;

has spn => (is => 'ro', default => sub { undef });

# NetworkAuthenticateBasicRequest - proxy Basic challenge passed to authenticate_basic.
package GitHub::Copilot::Types::NetworkAuthenticateBasicRequest;
use Moo;

has proxy             => (is => 'ro', default => sub { undef });
has realm             => (is => 'ro', default => sub { undef });
has previous_rejected => (is => 'ro', default => sub { 0 });

# PolicyHelperFailure - structured Policy Helper failure attached to a failed
# session.create / session.resume as error.data.policyHelperFailure (see
# GitHub::Copilot::JsonRpcError->policy_helper_failure). Helper-authored text is
# untrusted: render it as plain text and never execute it.
package GitHub::Copilot::Types::PolicyHelperFailure;
use Moo;

has category                 => (is => 'ro', default => sub { undef });
has failure_mode             => (is => 'ro', default => sub { undef });
has message                  => (is => 'ro', default => sub { undef });
has previous_policy_retained => (is => 'ro', default => sub { 0 });
has reason                   => (is => 'ro', default => sub { undef });
has authority                => (is => 'ro', default => sub { undef });
has code                     => (is => 'ro', default => sub { undef });
has details                  => (is => 'ro', default => sub { undef });
has diagnostic               => (is => 'ro', default => sub { undef });
has help_link                => (is => 'ro', default => sub { undef });
has remediation              => (is => 'ro', default => sub { undef });
has severity                 => (is => 'ro', default => sub { undef });

sub from_hashref {
    my ($class, $h) = @_;
    return $class->new(
        category                 => $h->{category},
        failure_mode             => $h->{failureMode},
        message                  => $h->{message},
        previous_policy_retained => ($h->{previousPolicyRetained} ? 1 : 0),
        reason                   => $h->{reason},
        authority                => $h->{authority},
        code                     => $h->{code},
        details                  => $h->{details},
        diagnostic               => $h->{diagnostic},
        help_link                => $h->{helpLink},
        remediation              => $h->{remediation},
        severity                 => $h->{severity},
    );
}

# PermissionMode - session permission modes (SessionConfig->permission_mode,
# Session->set_permission_mode).
package GitHub::Copilot::Types::PermissionMode;

use constant {
    MANUAL    => 'manual',
    ASSISTED  => 'assisted',
    ALLOW_ALL => 'allow-all',
};

# PermissionModeRefusalReason - known reasons a permission-mode change was refused.
package GitHub::Copilot::Types::PermissionModeRefusalReason;

use constant {
    MANAGED_POLICY => 'managed_policy',
};

# PermissionDecisionKind - protocol 4 permission handler result kinds. The legacy
# 'approved' and 'denied-*' kinds stay accepted and are sent as APPROVE_ONCE and
# REJECT. NO_RESULT leaves the request unanswered.
package GitHub::Copilot::Types::PermissionDecisionKind;

use constant {
    APPROVE_ONCE         => 'approve-once',
    APPROVE_FOR_SESSION  => 'approve-for-session',
    APPROVE_FOR_LOCATION => 'approve-for-location',
    REJECT               => 'reject',
    USER_NOT_AVAILABLE   => 'user-not-available',
    NO_RESULT            => 'no-result',
};

# HostPolicyPreCheckDecision - host policy pre-check decisions (experimental).
package GitHub::Copilot::Types::HostPolicyPreCheckDecision;

use constant {
    APPROVE => 'approve',
    DEFER   => 'defer',
};

# PermissionModeSetResult - result of Session->set_permission_mode. reason explains
# a refusal when known (currently 'managed_policy').
package GitHub::Copilot::Types::PermissionModeSetResult;
use Moo;

has success => (is => 'ro', default => sub { 0 });
has mode    => (is => 'ro', default => sub { undef });
has reason  => (is => 'ro', default => sub { undef });

sub from_hashref {
    my ($class, $h) = @_;
    $h //= {};
    return $class->new(
        success => ($h->{success} ? 1 : 0),
        mode    => $h->{mode},
        reason  => $h->{reason},
    );
}

sub refused_by_managed_policy {
    my ($self) = @_;
    return defined $self->reason
        && $self->reason eq GitHub::Copilot::Types::PermissionModeRefusalReason::MANAGED_POLICY;
}

# ============================================================================
# v3.1.0 types (parity with the Microsoft Copilot SDK 2.0.3-preview.0)
# ============================================================================

# UserInputImageAttachmentConstraints - image support advertised by a
# userInput.request (UserInputRequest->image_attachment_constraints). Absent
# (undef) when the runtime does not accept images in the answer.
package GitHub::Copilot::Types::UserInputImageAttachmentConstraints;
use Moo;

# Arrayref of MIME types accepted for this request
has allowed_mime_types  => (is => 'ro', default => sub { [] });
# Maximum decoded byte length of each image
has max_bytes_per_image => (is => 'ro', default => sub { 0 });
# Maximum number of images in one answer
has max_count           => (is => 'ro', default => sub { 0 });

sub from_hashref {
    my ($class, $h) = @_;
    $h //= {};
    return $class->new(
        allowed_mime_types  => (ref($h->{allowedMimeTypes}) eq 'ARRAY' ? [ @{ $h->{allowedMimeTypes} } ] : []),
        max_bytes_per_image => $h->{maxBytesPerImage} // 0,
        max_count           => $h->{maxCount} // 0,
    );
}

sub TO_JSON {
    my ($self) = @_;
    return {
        allowedMimeTypes => $self->allowed_mime_types,
        maxBytesPerImage => $self->max_bytes_per_image + 0,
        maxCount         => $self->max_count + 0,
    };
}

# UserInputImageAttachment - an inline image attached to an ask_user answer (the
# attachments of a user input response). data is the base64-encoded image (no data
# URL prefix); the wire type is always 'image'. The runtime enforces the advertised
# MIME types, size and count limits. Image-only answers use answer => '' and
# wasFreeform => 1.
package GitHub::Copilot::Types::UserInputImageAttachment;
use Moo;

has data         => (is => 'ro', required => 1);
has mime_type    => (is => 'ro', required => 1);
has description  => (is => 'ro', default => sub { undef });
has display_name => (is => 'ro', default => sub { undef });

# Always 'image'
sub type { return 'image' }

sub TO_JSON {
    my ($self) = @_;
    my %h = (type => 'image', data => $self->data, mimeType => $self->mime_type);
    $h{description} = $self->description  if defined $self->description;
    $h{displayName} = $self->display_name if defined $self->display_name;
    return \%h;
}

# McpSecretsSaveResult - result of Client->mcp_secrets_save. used_keychain is true
# when the OS keychain stored the credential and false when the runtime used its
# file backend.
package GitHub::Copilot::Types::McpSecretsSaveResult;
use Moo;

has used_keychain => (is => 'ro', default => sub { 0 });

sub from_hashref {
    my ($class, $h) = @_;
    $h //= {};
    return $class->new(used_keychain => ($h->{usedKeychain} ? 1 : 0));
}

# PermissionsExtensionApproval - a user-scoped approval for one installed plugin
# extension. extension_name is the stable identity (for example
# 'plugin:plugin-name:extension-name'), capabilities the exact privileged
# capabilities the user approved and granted_at an RFC 3339 timestamp. Pass
# installation_key back unchanged to Client->extension_approvals_revoke.
package GitHub::Copilot::Types::PermissionsExtensionApproval;
use Moo;

has extension_name     => (is => 'ro', default => sub { undef });
has plugin_name        => (is => 'ro', default => sub { undef });
has capabilities       => (is => 'ro', default => sub { [] });
has granted_at         => (is => 'ro', default => sub { undef });
has installation_key   => (is => 'ro', default => sub { undef });
has installation_label => (is => 'ro', default => sub { undef });

sub from_hashref {
    my ($class, $h) = @_;
    $h //= {};
    return $class->new(
        extension_name     => $h->{extensionName},
        plugin_name        => $h->{pluginName},
        capabilities       => (ref($h->{capabilities}) eq 'ARRAY' ? [ @{ $h->{capabilities} } ] : []),
        granted_at         => $h->{grantedAt},
        installation_key   => $h->{installationKey},
        installation_label => $h->{installationLabel},
    );
}

# PermissionsExtensionApprovalsGrantResult - result of
# Client->extension_approvals_grant: whether the pending request was eligible and
# persisted, and the stored approval (a PermissionsExtensionApproval) when it was.
package GitHub::Copilot::Types::PermissionsExtensionApprovalsGrantResult;
use Moo;

has granted  => (is => 'ro', default => sub { 0 });
has approval => (is => 'ro', default => sub { undef });

sub from_hashref {
    my ($class, $h) = @_;
    $h //= {};
    return $class->new(
        granted  => ($h->{granted} ? 1 : 0),
        approval => (ref($h->{approval}) eq 'HASH'
            ? GitHub::Copilot::Types::PermissionsExtensionApproval->from_hashref($h->{approval})
            : undef),
    );
}

# PermissionsExtensionApprovalsListResult - result of
# Client->extension_approvals_list: an arrayref of PermissionsExtensionApproval.
package GitHub::Copilot::Types::PermissionsExtensionApprovalsListResult;
use Moo;

has approvals => (is => 'ro', default => sub { [] });

sub from_hashref {
    my ($class, $h) = @_;
    $h //= {};
    my $approvals = ref($h->{approvals}) eq 'ARRAY' ? $h->{approvals} : [];
    return $class->new(
        approvals => [
            map { GitHub::Copilot::Types::PermissionsExtensionApproval->from_hashref($_) }
            grep { ref($_) eq 'HASH' } @$approvals
        ],
    );
}

# PermissionsExtensionApprovalsRevokeResult - result of
# Client->extension_approvals_revoke: whether a matching approval was revoked.
package GitHub::Copilot::Types::PermissionsExtensionApprovalsRevokeResult;
use Moo;

has revoked => (is => 'ro', default => sub { 0 });

sub from_hashref {
    my ($class, $h) = @_;
    $h //= {};
    return $class->new(revoked => ($h->{revoked} ? 1 : 0));
}

1;

__END__

=head1 NAME

GitHub::Copilot::Types - Type definitions for the Copilot Perl SDK

=head1 SYNOPSIS

    use GitHub::Copilot::Types;

    my $event = GitHub::Copilot::Types::SessionEvent->new(
        type => 'assistant.message',
        data => { content => 'Hello!' },
    );

    my $tool = GitHub::Copilot::Types::Tool->new(
        name        => 'get_weather',
        description => 'Get weather for a city',
        parameters  => { type => 'object', properties => { city => { type => 'string' } } },
        handler     => sub { my ($args, $invocation) = @_; return "72F in $args->{city}"; },
    );

=head1 DESCRIPTION

This module defines all Moo-based data classes used by the Copilot Perl SDK,
mirroring the types used in the Node.js and Python SDKs.

=cut
