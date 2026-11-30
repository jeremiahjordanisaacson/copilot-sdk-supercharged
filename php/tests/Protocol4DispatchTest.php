<?php

declare(strict_types=1);

/*---------------------------------------------------------------------------------------------
 *  Copyright (c) Microsoft Corporation. All rights reserved.
 *--------------------------------------------------------------------------------------------*/

namespace GitHub\Copilot\Tests;

use GitHub\Copilot\CommandContext;
use GitHub\Copilot\CommandDefinition;
use GitHub\Copilot\DefineTool;
use GitHub\Copilot\ElicitationContext;
use GitHub\Copilot\ElicitationResult;
use GitHub\Copilot\McpAuthRequest;
use GitHub\Copilot\PermissionKind;
use GitHub\Copilot\PermissionRequest;
use GitHub\Copilot\PermissionRequestResult;
use GitHub\Copilot\ResumeSessionConfig;
use GitHub\Copilot\SessionConfig;
use GitHub\Copilot\Tool;
use GitHub\Copilot\ToolInvocation;

/**
 * SDK protocol 4 delivers custom tools, permission prompts, elicitations and slash commands
 * as broadcast session events answered with session RPCs (the CLI never sends the legacy
 * tool.call / permission.request requests).
 */
final class Protocol4DispatchTest extends FakeCliTestCase
{
    private function encryptTool(?callable $handler = null): Tool
    {
        return new Tool(
            name: 'encrypt_string',
            description: 'Encrypts a string',
            parameters: ['type' => 'object', 'properties' => ['input' => ['type' => 'string']]],
            handler: $handler ?? fn (array $args, ToolInvocation $invocation): string => strtoupper($args['input']),
        );
    }

    /** @return array<string,mixed> */
    private function toolRequest(string $requestId = 'req-1', string $toolName = 'encrypt_string', array $extra = []): array
    {
        return array_merge([
            'requestId' => $requestId,
            'sessionId' => self::SESSION,
            'toolCallId' => 'call-1',
            'toolName' => $toolName,
            'arguments' => ['input' => 'Hello'],
        ], $extra);
    }

    public function testCreatePayloadDeclaresToolHandlersAndPermissionRequests(): void
    {
        $this->client->createSession(new SessionConfig(
            tools: [$this->encryptTool(), new Tool(name: 'declared_only')],
            onPermissionRequest: fn () => new PermissionRequestResult(kind: PermissionKind::APPROVE_ONCE),
        ));

        $params = $this->cli->requests('session.create')[0];
        $this->assertSame('encrypt_string', $params['tools']['definitions'][0]['name']);
        $this->assertTrue($params['tools']['definitions'][0]['hasHandler']);
        $this->assertFalse($params['tools']['definitions'][1]['hasHandler']);
        $this->assertTrue($params['permissions']['request']);
        $this->assertArrayNotHasKey('requestPermission', $params);
    }

    public function testResumePayloadDeclaresToolHandlersAndPermissionRequests(): void
    {
        $this->client->resumeSession('session-9', new ResumeSessionConfig(
            tools: [$this->encryptTool()],
            onPermissionRequest: fn () => ['kind' => 'reject'],
        ));

        $params = $this->cli->requests('session.resume')[0];
        $this->assertTrue($params['tools']['definitions'][0]['hasHandler']);
        $this->assertTrue($params['permissions']['request']);
    }

    public function testExternalToolRequestedRunsHandlerAndAnswersWithResult(): void
    {
        $seen = null;
        $tool = $this->encryptTool(function (array $args, ToolInvocation $invocation) use (&$seen): string {
            $seen = $invocation;
            return strtoupper($args['input']);
        });
        $this->client->createSession(new SessionConfig(tools: [$tool]));

        $this->cli->emitEvent(self::SESSION, 'external_tool.requested', $this->toolRequest(extra: ['traceparent' => '00-abc-def-01']));
        $params = $this->cli->waitForRequest($this->client, 'session.tools.handlePendingToolCall');

        $this->assertSame(self::SESSION, $params['sessionId']);
        $this->assertSame('req-1', $params['requestId']);
        $this->assertSame('HELLO', $params['result']['textResultForLlm']);
        $this->assertSame('success', $params['result']['resultType']);
        $this->assertArrayNotHasKey('error', $params);
        $this->assertStringContainsString('"toolTelemetry":{}', $this->cli->rawRequests('session.tools.handlePendingToolCall')[0]);

        $this->assertInstanceOf(ToolInvocation::class, $seen);
        $this->assertSame('req-1', $seen->requestId);
        $this->assertSame('call-1', $seen->toolCallId);
        $this->assertSame('encrypt_string', $seen->toolName);
        $this->assertSame(self::SESSION, $seen->sessionId);
        $this->assertSame(['input' => 'Hello'], $seen->arguments);
        $this->assertSame('00-abc-def-01', $seen->traceparent);
    }

    public function testDefineToolResultsKeepToolTelemetryAnObject(): void
    {
        $tool = DefineTool::create('encrypt_string')->handler(fn (array $args) => strtoupper($args['input']))->build();
        $this->client->createSession(new SessionConfig(tools: [$tool]));

        $this->cli->emitEvent(self::SESSION, 'external_tool.requested', $this->toolRequest());
        $params = $this->cli->waitForRequest($this->client, 'session.tools.handlePendingToolCall');

        $this->assertSame('HELLO', $params['result']['textResultForLlm']);
        $this->assertStringContainsString('"toolTelemetry":{}', $this->cli->rawRequests('session.tools.handlePendingToolCall')[0]);
    }

    public function testThrowingToolHandlerAnswersWithError(): void
    {
        $this->client->createSession(new SessionConfig(tools: [$this->encryptTool(function (): never {
            throw new \RuntimeException('boom');
        })]));

        $this->cli->emitEvent(self::SESSION, 'external_tool.requested', $this->toolRequest());
        $params = $this->cli->waitForRequest($this->client, 'session.tools.handlePendingToolCall');

        $this->assertSame('boom', $params['error']);
        $this->assertSame('req-1', $params['requestId']);
        $this->assertArrayNotHasKey('result', $params);
    }

    public function testErrorWithoutMessageStillAnswersWithNonEmptyError(): void
    {
        $this->client->createSession(new SessionConfig(tools: [$this->encryptTool(function (): never {
            throw new \LogicException('');
        })]));

        $this->cli->emitEvent(self::SESSION, 'external_tool.requested', $this->toolRequest());
        $params = $this->cli->waitForRequest($this->client, 'session.tools.handlePendingToolCall');

        $this->assertSame('LogicException', $params['error']);
    }

    public function testUnownedToolEventsAreNotAnswered(): void
    {
        $this->client->createSession(new SessionConfig(tools: [$this->encryptTool(), new Tool(name: 'declared_only')]));

        $this->cli->emitEvent(self::SESSION, 'external_tool.requested', $this->toolRequest(toolName: 'someone_elses_tool'));
        $this->cli->emitEvent(self::SESSION, 'external_tool.requested', $this->toolRequest('req-2', 'declared_only'));
        $this->cli->emitEvent(self::SESSION, 'external_tool.requested', $this->toolRequest('req-3', extra: ['hasHandler' => false]));
        $this->cli->emitEvent('other-session', 'external_tool.requested', $this->toolRequest('req-4'));

        $this->assertNoRequest('session.tools.handlePendingToolCall');
    }

    public function testCompletedEventBeforeAnswerResponseDoesNotBreakTheAnswer(): void
    {
        $this->client->createSession(new SessionConfig(tools: [$this->encryptTool()]));
        // The runtime settles the call and broadcasts completion before it answers the RPC.
        $this->cli->emitBefore('session.tools.handlePendingToolCall', self::SESSION, 'external_tool.completed', ['requestId' => 'req-1']);

        $this->cli->emitEvent(self::SESSION, 'external_tool.requested', $this->toolRequest());
        $params = $this->cli->waitForRequest($this->client, 'session.tools.handlePendingToolCall');
        $this->cli->pump($this->client, 0.3);

        $this->assertSame('HELLO', $params['result']['textResultForLlm']);
        $this->assertCount(1, $this->cli->requests('session.tools.handlePendingToolCall'), 'no error answer may follow');
    }

    public function testCompletedEventWhileHandlerRunsCancelsTheAnswer(): void
    {
        $tool = $this->encryptTool(function (array $args, ToolInvocation $invocation): string {
            // Reporting progress processes incoming messages, including the completion.
            $invocation->reportProgress('working');
            return 'late';
        });
        $this->client->createSession(new SessionConfig(tools: [$tool]));
        $this->cli->emitBefore('session.tools.reportProgress', self::SESSION, 'external_tool.completed', ['requestId' => 'req-1']);

        $this->cli->emitEvent(self::SESSION, 'external_tool.requested', $this->toolRequest());
        $this->cli->waitForRequest($this->client, 'session.tools.reportProgress');

        $this->assertNoRequest('session.tools.handlePendingToolCall');
    }

    public function testDuplicateRequestWhileTheAnswerIsInFlightIsIgnored(): void
    {
        $calls = 0;
        $tool = $this->encryptTool(function (array $args) use (&$calls): string {
            $calls++;
            return strtoupper($args['input']);
        });
        $this->client->createSession(new SessionConfig(tools: [$tool]));
        $this->cli->emitBefore('session.tools.handlePendingToolCall', self::SESSION, 'external_tool.requested', $this->toolRequest());

        $this->cli->emitEvent(self::SESSION, 'external_tool.requested', $this->toolRequest());
        $this->cli->waitForRequest($this->client, 'session.tools.handlePendingToolCall');
        $this->cli->pump($this->client, 0.3);

        $this->assertSame(1, $calls);
        $this->assertCount(1, $this->cli->requests('session.tools.handlePendingToolCall'));
    }

    public function testSuccessFalseAnswerIsNotAnError(): void
    {
        $this->cli->setResponse('session.tools.handlePendingToolCall', ['success' => false]);
        $this->client->createSession(new SessionConfig(tools: [$this->encryptTool()]));

        $this->cli->emitEvent(self::SESSION, 'external_tool.requested', $this->toolRequest());
        $this->cli->waitForRequest($this->client, 'session.tools.handlePendingToolCall');
        $this->cli->pump($this->client, 0.3);

        $this->assertCount(1, $this->cli->requests('session.tools.handlePendingToolCall'), 'success:false must not trigger a retry');
    }

    public function testFailedResultDeliveryAnswersWithTheFailure(): void
    {
        $this->cli->setError('session.tools.handlePendingToolCall', -32602, 'bad result');
        $this->client->createSession(new SessionConfig(tools: [$this->encryptTool()]));

        $this->cli->emitEvent(self::SESSION, 'external_tool.requested', $this->toolRequest());
        $params = $this->cli->waitForRequest($this->client, 'session.tools.handlePendingToolCall', 2);

        $this->assertSame('bad result', $params['error']);
    }

    /** @return array<string,mixed> */
    private function permissionEvent(string $kind = 'custom-tool', array $extra = []): array
    {
        return array_merge([
            'requestId' => 'perm-1',
            'permissionRequest' => ['kind' => $kind, 'toolCallId' => 'call-1', 'toolName' => 'encrypt_string'],
            'promptRequest' => ['kind' => $kind],
            'agentMode' => 'interactive',
        ], $extra);
    }

    /** @return array<string,mixed> */
    private function answerPermissionWith(mixed $result): array
    {
        $this->client->createSession(new SessionConfig(onPermissionRequest: fn () => $result));
        $this->cli->emitEvent(self::SESSION, 'permission.requested', $this->permissionEvent());
        return $this->cli->waitForRequest($this->client, 'session.permissions.handlePendingPermissionRequest');
    }

    public function testLegacyApprovedMapsToApproveOnce(): void
    {
        $params = $this->answerPermissionWith(new PermissionRequestResult(kind: PermissionKind::APPROVED));

        $this->assertSame(self::SESSION, $params['sessionId']);
        $this->assertSame('perm-1', $params['requestId']);
        $this->assertSame(['kind' => 'approve-once'], $params['result']);
    }

    public function testLegacyDenialsMapToReject(): void
    {
        foreach ([PermissionKind::DENIED_BY_USER, PermissionKind::DENIED_BY_RULES, PermissionKind::DENIED_NO_APPROVAL, 'deny'] as $kind) {
            $this->assertSame(['kind' => 'reject'], \GitHub\Copilot\CopilotSession::permissionResultToWire(['kind' => $kind]), $kind);
        }
        $params = $this->answerPermissionWith(['kind' => 'denied-interactively-by-user', 'feedback' => 'not now']);

        $this->assertSame(['kind' => 'reject', 'feedback' => 'not now'], $params['result']);
    }

    public function testProtocol4DecisionsPassThrough(): void
    {
        $params = $this->answerPermissionWith(new PermissionRequestResult(kind: PermissionKind::REJECT, feedback: 'no'));

        $this->assertSame(['kind' => 'reject', 'feedback' => 'no'], $params['result']);
        $this->assertSame(['kind' => 'approve-for-session'], \GitHub\Copilot\CopilotSession::permissionResultToWire(
            new PermissionRequestResult(kind: PermissionKind::APPROVE_FOR_SESSION),
        ));
    }

    public function testPermissionHandlerReceivesRequestAndContext(): void
    {
        $received = null;
        $this->client->createSession(new SessionConfig(
            onPermissionRequest: function (PermissionRequest $request, array $context) use (&$received): PermissionRequestResult {
                $received = [$request, $context];
                return new PermissionRequestResult(kind: PermissionKind::APPROVE_ONCE);
            },
        ));
        $this->cli->emitEvent(self::SESSION, 'permission.requested', $this->permissionEvent());
        $this->cli->waitForRequest($this->client, 'session.permissions.handlePendingPermissionRequest');

        [$request, $context] = $received;
        $this->assertSame('custom-tool', $request->kind);
        $this->assertSame('call-1', $request->toolCallId);
        $this->assertSame('encrypt_string', $request->extra['toolName']);
        $this->assertSame(self::SESSION, $context['sessionId']);
        $this->assertSame('perm-1', $context['requestId']);
        $this->assertSame('interactive', $context['agentMode']);
    }

    public function testThrowingPermissionHandlerAnswersUserNotAvailable(): void
    {
        $this->client->createSession(new SessionConfig(onPermissionRequest: function (): never {
            throw new \RuntimeException('no ui');
        }));
        $this->cli->emitEvent(self::SESSION, 'permission.requested', $this->permissionEvent());
        $params = $this->cli->waitForRequest($this->client, 'session.permissions.handlePendingPermissionRequest');

        $this->assertSame(['kind' => 'user-not-available'], $params['result']);
    }

    public function testInvalidPermissionResultAnswersUserNotAvailable(): void
    {
        $params = $this->answerPermissionWith(null);
        $this->assertSame(['kind' => 'user-not-available'], $params['result']);
    }

    public function testResolvedByHookAndNoResultAreNotAnswered(): void
    {
        $this->client->createSession(new SessionConfig(
            onPermissionRequest: fn (PermissionRequest $request) => $request->kind === 'read'
                ? new PermissionRequestResult(kind: PermissionKind::NO_RESULT)
                : new PermissionRequestResult(kind: PermissionKind::APPROVE_ONCE),
        ));
        $this->cli->emitEvent(self::SESSION, 'permission.requested', $this->permissionEvent(extra: ['resolvedByHook' => true]));
        $this->cli->emitEvent(self::SESSION, 'permission.requested', $this->permissionEvent('read'));

        $this->assertNoRequest('session.permissions.handlePendingPermissionRequest');
    }

    public function testPermissionEventsWithoutHandlerAreNotAnswered(): void
    {
        $this->client->createSession(new SessionConfig(tools: [$this->encryptTool()]));
        $this->cli->emitEvent(self::SESSION, 'permission.requested', $this->permissionEvent());

        $this->assertNoRequest('session.permissions.handlePendingPermissionRequest');
    }

    public function testPermissionSuccessFalseIsNotRetried(): void
    {
        $this->cli->setResponse('session.permissions.handlePendingPermissionRequest', ['success' => false]);
        $this->answerPermissionWith(['kind' => 'approve-once']);
        $this->cli->pump($this->client, 0.3);

        $this->assertCount(1, $this->cli->requests('session.permissions.handlePendingPermissionRequest'));
    }

    public function testElicitationRequestedIsAnswered(): void
    {
        $received = null;
        $this->client->createSession(new SessionConfig(onElicitationRequest: function (ElicitationContext $context) use (&$received): ElicitationResult {
            $received = $context;
            return new ElicitationResult(action: 'accept', content: ['environment' => 'staging']);
        }));
        $this->assertTrue($this->cli->requests('session.create')[0]['interaction']['requestElicitation']);

        $this->cli->emitEvent(self::SESSION, 'elicitation.requested', [
            'requestId' => 'eli-1', 'message' => 'Pick', 'mode' => 'form',
            'requestedSchema' => ['type' => 'object', 'properties' => ['environment' => ['type' => 'string']]],
            '_meta' => ['k' => 1],
        ]);
        $params = $this->cli->waitForRequest($this->client, 'session.ui.handlePendingElicitation');

        $this->assertSame(['sessionId' => self::SESSION, 'requestId' => 'eli-1',
            'result' => ['action' => 'accept', 'content' => ['environment' => 'staging']]], $params);
        $this->assertSame('Pick', $received->message);
        $this->assertSame('eli-1', $received->requestId);
        $this->assertSame(['k' => 1], $received->meta);
    }

    public function testFailingElicitationHandlerCancels(): void
    {
        $this->client->createSession(new SessionConfig(onElicitationRequest: function (): never {
            throw new \RuntimeException('closed');
        }));
        $this->cli->emitEvent(self::SESSION, 'elicitation.requested', ['requestId' => 'eli-1', 'message' => 'Pick']);
        $params = $this->cli->waitForRequest($this->client, 'session.ui.handlePendingElicitation');

        $this->assertSame(['action' => 'cancel'], $params['result']);
    }

    public function testCommandExecuteRunsRegisteredHandler(): void
    {
        $received = null;
        $this->client->createSession(new SessionConfig(commands: [
            new CommandDefinition(name: 'deploy', description: 'Deploy', handler: function (CommandContext $context) use (&$received): void {
                $received = $context;
            }),
            ['name' => 'fail', 'handler' => function (): never {
                throw new \RuntimeException('deploy failed');
            }],
        ]));
        $this->assertSame(
            [['name' => 'deploy', 'description' => 'Deploy'], ['name' => 'fail', 'description' => '']],
            $this->cli->requests('session.create')[0]['interaction']['commands'],
        );

        $this->cli->emitEvent(self::SESSION, 'command.execute', ['requestId' => 'cmd-1', 'command' => '/deploy prod', 'commandName' => 'deploy', 'args' => 'prod']);
        $this->assertSame(['sessionId' => self::SESSION, 'requestId' => 'cmd-1'],
            $this->cli->waitForRequest($this->client, 'session.commands.handlePendingCommand'));
        $this->assertSame(['/deploy prod', 'deploy', 'prod', self::SESSION],
            [$received->command, $received->commandName, $received->args, $received->sessionId]);

        $this->cli->emitEvent(self::SESSION, 'command.execute', ['requestId' => 'cmd-2', 'command' => '/fail', 'commandName' => 'fail', 'args' => '']);
        $this->assertSame('deploy failed', $this->cli->waitForRequest($this->client, 'session.commands.handlePendingCommand', 2)['error']);

        $this->cli->emitEvent(self::SESSION, 'command.execute', ['requestId' => 'cmd-3', 'command' => '/nope', 'commandName' => 'nope', 'args' => '']);
        $this->assertSame('Unknown command: nope', $this->cli->waitForRequest($this->client, 'session.commands.handlePendingCommand', 3)['error']);
    }

    public function testMcpOauthRequiredIsAnsweredWithTheToken(): void
    {
        $this->client->createSession(new SessionConfig(
            onMcpAuthRequest: fn (McpAuthRequest $request, array $context) => [
                'accessToken' => "tok-{$request->serverName}-{$context['sessionId']}",
                'expiresIn' => 60,
            ],
        ));
        $this->assertSame(['sessionId' => self::SESSION, 'eventType' => 'mcp.oauth_required'],
            $this->cli->requests('session.eventLog.registerInterest')[0]);

        $this->cli->emitEvent(self::SESSION, 'mcp.oauth_required', [
            'requestId' => 'oauth-1', 'serverName' => 'srv', 'serverUrl' => 'https://x', 'reason' => 'initial',
        ]);
        $params = $this->cli->waitForRequest($this->client, 'session.mcp.oauth.handlePendingRequest');

        $this->assertSame(['kind' => 'token', 'accessToken' => 'tok-srv-' . self::SESSION, 'expiresIn' => 60], $params['result']);
    }

    public function testLegacyRequestMethodsAreNotHandled(): void
    {
        $id = $this->cli->call('tool.call', ['sessionId' => self::SESSION, 'toolCallId' => 'c', 'toolName' => 't']);
        $this->assertSame(-32601, $this->cli->waitForResponse($this->client, $id)['error']['code']);
        $id = $this->cli->call('permission.request', ['sessionId' => self::SESSION, 'permissionRequest' => ['kind' => 'read']]);
        $this->assertSame(-32601, $this->cli->waitForResponse($this->client, $id)['error']['code']);
    }

    public function testAutoModeSwitchAndSystemMessageTransformGetTheDefaultAnswers(): void
    {
        $this->client->createSession(new SessionConfig());

        $id = $this->cli->call('autoModeSwitch.request', ['sessionId' => self::SESSION, 'errorCode' => 'rate_limited']);
        $this->assertSame(['response' => 'no'], $this->cli->waitForResponse($this->client, $id)['result']);
        $id = $this->cli->call('systemMessage.transform', [
            'sessionId' => self::SESSION,
            'sections' => ['identity' => ['content' => 'You are Copilot.']],
        ]);
        $this->assertSame(['sections' => ['identity' => ['content' => 'You are Copilot.']]],
            $this->cli->waitForResponse($this->client, $id)['result']);
    }

    public function testDestroyedSessionStopsAnswering(): void
    {
        $session = $this->client->createSession(new SessionConfig(tools: [$this->encryptTool()]));
        $session->destroy();

        $this->cli->emitEvent(self::SESSION, 'external_tool.requested', $this->toolRequest());
        $this->assertNoRequest('session.tools.handlePendingToolCall');
    }
}
