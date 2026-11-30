<?php

declare(strict_types=1);

/*---------------------------------------------------------------------------------------------
 *  Copyright (c) Microsoft Corporation. All rights reserved.
 *--------------------------------------------------------------------------------------------*/

namespace GitHub\Copilot\Tests;

use GitHub\Copilot\ExtensionSources;
use GitHub\Copilot\HostPolicyPreCheckDecision;
use GitHub\Copilot\HostPolicyPreCheckOptions;
use GitHub\Copilot\HostPolicyPreCheckRequest;
use GitHub\Copilot\HostPolicyPreCheckResult;
use GitHub\Copilot\JsonRpcException;
use GitHub\Copilot\MCPLocalServerConfig;
use GitHub\Copilot\MCPRemoteServerConfig;
use GitHub\Copilot\PermissionsConfigureParams;
use GitHub\Copilot\ResumeSessionConfig;
use GitHub\Copilot\SessionConfig;
use GitHub\Copilot\SessionEvent;
use GitHub\Copilot\Tool;
use GitHub\Copilot\ToolDefer;
use GitHub\Copilot\ToolInvocation;

/**
 * v3.2.0 features: tool progress, MCP deferTools, extension sources/paths, host policy
 * pre-check, the runtime command catalog, the context board prompt and event occurredAt.
 */
final class V32FeaturesTest extends FakeCliTestCase
{
    /** @return array<string,mixed> */
    private function toolRequest(): array
    {
        return ['requestId' => 'req-1', 'sessionId' => self::SESSION, 'toolCallId' => 'call-1',
            'toolName' => 'slow_tool', 'arguments' => ['input' => 'x']];
    }

    private function progressTool(?ToolInvocation &$retained = null): Tool
    {
        return new Tool(name: 'slow_tool', handler: function (array $args, ToolInvocation $invocation) use (&$retained): string {
            $retained = $invocation;
            $invocation->reportProgress('halfway');
            return 'done';
        });
    }

    public function testReportProgressSendsSessionToolsReportProgress(): void
    {
        $this->client->createSession(new SessionConfig(tools: [$this->progressTool()]));

        $this->cli->emitEvent(self::SESSION, 'external_tool.requested', $this->toolRequest());
        $answer = $this->cli->waitForRequest($this->client, 'session.tools.handlePendingToolCall');

        $this->assertSame(['sessionId' => self::SESSION, 'requestId' => 'req-1', 'message' => 'halfway'],
            $this->cli->requests('session.tools.reportProgress')[0]);
        $this->assertSame('done', $answer['result']['textResultForLlm']);
    }

    public function testFailingReportProgressDoesNotFailTheTool(): void
    {
        $this->cli->setError('session.tools.reportProgress', -32601, 'Unhandled method session.tools.reportProgress');
        $this->client->createSession(new SessionConfig(tools: [$this->progressTool()]));

        $this->cli->emitEvent(self::SESSION, 'external_tool.requested', $this->toolRequest());
        $answer = $this->cli->waitForRequest($this->client, 'session.tools.handlePendingToolCall');

        $this->assertSame('done', $answer['result']['textResultForLlm']);
        $this->assertArrayNotHasKey('error', $answer);
    }

    public function testReportProgressAfterTheHandlerReturnedSendsNothing(): void
    {
        $retained = null;
        $this->client->createSession(new SessionConfig(tools: [$this->progressTool($retained)]));

        $this->cli->emitEvent(self::SESSION, 'external_tool.requested', $this->toolRequest());
        $this->cli->waitForRequest($this->client, 'session.tools.handlePendingToolCall');
        $retained->reportProgress('too late');
        $this->cli->pump($this->client, 0.3);

        $this->assertCount(1, $this->cli->requests('session.tools.reportProgress'));
    }

    public function testMcpDeferToolsIsSentOnlyWhenSet(): void
    {
        $this->client->createSession(new SessionConfig(mcpServers: [
            'local' => new MCPLocalServerConfig(tools: ['*'], command: 'node', args: ['s.js'], deferTools: 'never'),
            'remote' => new MCPRemoteServerConfig(tools: ['*'], type: 'http', url: 'https://x', deferTools: ToolDefer::AUTO),
            'plain' => new MCPRemoteServerConfig(tools: [], type: 'sse', url: 'https://y'),
        ]));
        $servers = $this->cli->requests('session.create')[0]['mcp']['servers'];

        $this->assertSame('never', $servers['local']['deferTools']);
        $this->assertSame('node', $servers['local']['command']);
        $this->assertSame('auto', $servers['remote']['deferTools']);
        $this->assertArrayNotHasKey('deferTools', $servers['plain']);
    }

    public function testExtensionSourcesAndPathsOnCreate(): void
    {
        $this->client->createSession(new SessionConfig(
            extensionSources: new ExtensionSources(user: true, plugins: false),
            extensionPaths: ['ext/extension.mjs'],
        ));
        $params = $this->cli->requests('session.create')[0];

        $this->assertSame(['user' => true, 'plugins' => false], $params['extensionSources']);
        $this->assertSame(['ext/extension.mjs'], $params['extensionPaths']);
        $this->assertArrayNotHasKey('extensionSources', $params['extensions'] ?? []);
    }

    public function testEmptyExtensionPathsIsSentOnResumeAndUnsetOptionsAreOmitted(): void
    {
        $this->client->resumeSession('session-9', new ResumeSessionConfig(
            extensionSources: ['project' => false],
            extensionPaths: [],
        ));
        $params = $this->cli->requests('session.resume')[0];
        $this->assertSame([], $params['extensionPaths']);
        $this->assertSame(['project' => false], $params['extensionSources']);
        $this->assertStringContainsString('"extensionPaths":[]', $this->cli->rawRequests('session.resume')[0]);

        $this->client->resumeSession('session-10');
        $params = $this->cli->requests('session.resume')[1];
        $this->assertArrayNotHasKey('extensionPaths', $params);
        $this->assertArrayNotHasKey('extensionSources', $params);
    }

    public function testHostPolicyPreCheckIsConfiguredWhenTheRuntimeSupportsIt(): void
    {
        $this->cli->setResponse('session.permissions.getCapabilities',
            ['assistedApproval' => true, 'bypassPermissions' => false, 'hostPolicyPreCheck' => true]);
        $received = null;
        $this->client->createSession(new SessionConfig(hostPolicyPreCheck: new HostPolicyPreCheckOptions(
            policyRevision: 7,
            onRequest: function (HostPolicyPreCheckRequest $request) use (&$received): HostPolicyPreCheckResult {
                $received = $request;
                return new HostPolicyPreCheckResult(HostPolicyPreCheckDecision::DEFER, $request->policyRevision);
            },
        )));

        $create = $this->cli->requests('session.create')[0];
        $this->assertArrayNotHasKey('hostPolicyPreCheck', $create);
        $this->assertArrayNotHasKey('hostPolicyPreCheck', $create['permissions'] ?? []);
        $this->assertSame(['sessionId' => self::SESSION], $this->cli->requests('session.permissions.getCapabilities')[0]);
        $this->assertSame(['sessionId' => self::SESSION, 'hostPolicyPreCheck' => ['enabled' => true, 'policyRevision' => 7]],
            $this->cli->requests('session.permissions.configure')[0]);
        $methods = $this->cli->methods();
        $this->assertLessThan(array_search('session.permissions.configure', $methods, true),
            array_search('session.permissions.getCapabilities', $methods, true));

        $id = $this->cli->call('hostPolicy.preCheck', [
            'sessionId' => self::SESSION, 'requestId' => 'hp-1', 'permissionRequest' => ['kind' => 'read'],
            'promptRequest' => ['kind' => 'read'], 'agentMode' => 'autopilot', 'policyRevision' => 7,
        ]);
        $response = $this->cli->waitForResponse($this->client, $id);
        $this->assertSame(['decision' => 'defer', 'policyRevision' => 7], $response['result']);
        $this->assertSame(['hp-1', ['kind' => 'read'], 'autopilot', 7],
            [$received->requestId, $received->permissionRequest, $received->agentMode, $received->policyRevision]);
    }

    public function testHostPolicyPreCheckIsNotConfiguredWithoutTheCapability(): void
    {
        $this->client->resumeSession('session-9', new ResumeSessionConfig(hostPolicyPreCheck: new HostPolicyPreCheckOptions(
            policyRevision: 1,
            onRequest: fn () => ['decision' => 'approve', 'policyRevision' => 1],
        )));

        $this->assertCount(1, $this->cli->requests('session.permissions.getCapabilities'));
        $this->assertNoRequest('session.permissions.configure');
    }

    public function testHostPolicyPreCheckWithoutAnOwnerAnswersInvalidRequest(): void
    {
        $this->client->createSession(new SessionConfig());
        foreach ([self::SESSION, 'unknown-session'] as $sessionId) {
            $id = $this->cli->call('hostPolicy.preCheck', ['sessionId' => $sessionId, 'requestId' => 'hp-1',
                'permissionRequest' => ['kind' => 'read'], 'promptRequest' => ['kind' => 'read'], 'policyRevision' => 1]);
            $this->assertSame(['code' => -32600, 'message' => 'Host policy pre-check owner is unavailable'],
                $this->cli->waitForResponse($this->client, $id)['error']);
        }
        $this->assertSame([], $this->cli->requests('session.permissions.getCapabilities'));
    }

    public function testFailingHostPolicyConfigurationFailsSessionCreation(): void
    {
        $this->cli->setError('session.permissions.getCapabilities', -32603, 'capabilities unavailable');

        try {
            $this->client->createSession(new SessionConfig(hostPolicyPreCheck: new HostPolicyPreCheckOptions(
                policyRevision: 1,
                onRequest: fn () => ['decision' => 'approve', 'policyRevision' => 1],
            )));
            $this->fail('createSession must fail');
        } catch (JsonRpcException $e) {
            $this->assertSame('capabilities unavailable', $e->getRpcMessage());
        }
    }

    public function testHostPolicyPreCheckValidatesTheRevision(): void
    {
        $this->expectException(\InvalidArgumentException::class);
        new HostPolicyPreCheckOptions(policyRevision: -1, onRequest: fn () => null);
    }

    public function testPermissionWrappers(): void
    {
        $this->cli->setResponse('session.permissions.getCapabilities',
            ['assistedApproval' => true, 'bypassPermissions' => false, 'hostPolicyPreCheck' => true]);
        $session = $this->client->createSession(new SessionConfig());

        $capabilities = $session->getPermissionCapabilities();
        $this->assertSame([true, false, true],
            [$capabilities->assistedApproval, $capabilities->bypassPermissions, $capabilities->hostPolicyPreCheck]);

        $result = $session->configurePermissions(new PermissionsConfigureParams(
            approveAllReadPermissionRequests: true,
            assistedApprovalInstructions: 'be careful',
        ));
        $this->assertSame(['success' => true], $result);
        $this->assertSame(['approveAllReadPermissionRequests' => true, 'assistedApprovalInstructions' => 'be careful',
            'sessionId' => self::SESSION], $this->cli->requests('session.permissions.configure')[0]);
    }

    public function testListCommandsWithIncludeUnavailable(): void
    {
        $this->cli->setResponse('commands.list', ['commands' => [[
            'name' => 'help', 'description' => 'Show help', 'kind' => 'runtime', 'allowDuringAgentExecution' => true,
            'aliases' => ['h'], 'input' => ['hint' => '[topic]'], 'schedulable' => false,
        ]]]);

        $commands = $this->client->listCommands(includeUnavailable: true);
        $this->assertSame(['includeUnavailable' => true], $this->cli->requests('commands.list')[0]);
        $this->assertCount(1, $commands);
        $this->assertSame(['help', 'Show help', 'runtime', true, ['h'], ['hint' => '[topic]'], false],
            [$commands[0]->name, $commands[0]->description, $commands[0]->kind,
                $commands[0]->allowDuringAgentExecution, $commands[0]->aliases, $commands[0]->input, $commands[0]->schedulable]);

        $this->client->listCommands();
        $this->assertSame([], $this->cli->requests('commands.list')[1]);
        $this->assertStringContainsString('"params":{}', $this->cli->rawRequests('commands.list')[1]);
    }

    public function testContextBoardConsolidationPrompt(): void
    {
        $this->cli->setResponse('contextBoard.getConsolidationPrompt', ['prompt' => 'Consolidate the board.']);

        $this->assertSame('Consolidate the board.', $this->client->getContextBoardConsolidationPrompt());
        $this->assertStringContainsString('"params":{}', $this->cli->rawRequests('contextBoard.getConsolidationPrompt')[0]);
    }

    public function testOccurredAtIsParsed(): void
    {
        $events = [];
        $session = $this->client->createSession(new SessionConfig());
        $session->on(function (SessionEvent $event) use (&$events): void {
            $events[] = $event;
        });

        $this->cli->emitEvent(self::SESSION, 'assistant.message', ['content' => 'hi'], ['occurredAt' => '2026-11-25T10:00:00.000Z']);
        $this->cli->emitEvent(self::SESSION, 'session.idle', ['x' => 1]);
        $this->cli->pump($this->client, 0.3);

        $this->assertCount(2, $events);
        $this->assertSame('2026-11-25T10:00:00.000Z', $events[0]->occurredAt);
        $this->assertNull($events[1]->occurredAt);
        $this->assertSame('2026-11-25T10:00:00.000Z', SessionEvent::fromArray(['type' => 'x', 'occurredAt' => '2026-11-25T10:00:00.000Z'])->occurredAt);
    }
}
