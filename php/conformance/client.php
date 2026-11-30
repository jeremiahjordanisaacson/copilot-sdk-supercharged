<?php

declare(strict_types=1);

/*---------------------------------------------------------------------------------------------
 *  Copyright (c) Microsoft Corporation. All rights reserved.
 *--------------------------------------------------------------------------------------------*/

// Conformance client for the PHP SDK: implements every scenario in
// test/conformance/README.md with the SDK's public API, and doubles as an end-to-end usage
// example (custom tool, permission handler, tool progress, ask_user).
//
// Run it through the runner from the php/ directory:
//   node ../test/conformance/run.mjs --scenario all -- bash conformance/client.sh

use GitHub\Copilot\CopilotClient;
use GitHub\Copilot\CopilotClientOptions;
use GitHub\Copilot\MessageOptions;
use GitHub\Copilot\PermissionKind;
use GitHub\Copilot\PermissionRequest;
use GitHub\Copilot\PermissionRequestResult;
use GitHub\Copilot\SessionConfig;
use GitHub\Copilot\SessionEvent;
use GitHub\Copilot\Tool;
use GitHub\Copilot\ToolInvocation;
use GitHub\Copilot\UserInputRequest;
use GitHub\Copilot\UserInputResponse;

// Composer's autoloader when the package is installed; the SDK has no runtime dependencies,
// so loading its sources directly works as well.
$autoload = __DIR__ . '/../vendor/autoload.php';
if (is_file($autoload)) {
    require $autoload;
} else {
    require_once __DIR__ . '/../src/Types.php';
    spl_autoload_register(static function (string $class): void {
        $prefix = 'GitHub\\Copilot\\';
        if (str_starts_with($class, $prefix)) {
            $file = __DIR__ . '/../src/' . substr($class, strlen($prefix)) . '.php';
            if (is_file($file)) {
                require_once $file;
            }
        }
    });
    require_once __DIR__ . '/../src/JsonRpcClient.php';
}

const MODEL = 'claude-sonnet-4.5';
const TOOL_PROMPT = 'Use encrypt_string to encrypt this string: Hello';
const ASK_USER_PROMPT = "Ask me to choose between 'Option A' and 'Option B' using the ask_user tool. "
    . 'Wait for my response before continuing.';
const SCENARIOS = ['tools', 'permission-reject', 'tool-progress', 'ask-user'];

/**
 * @param array<string,mixed> $result
 */
function runScenario(string $scenario, array &$result): void
{
    $workDir = (string) getenv('CONFORMANCE_WORK_DIR');
    // Report our own timeout before the runner's per-scenario limit kills us.
    $waitSeconds = max(10.0, (float) (getenv('CONFORMANCE_TIMEOUT_SECONDS') ?: 180) - 20.0);

    $encryptString = new Tool(
        name: 'encrypt_string',
        description: 'Encrypts a string',
        parameters: [
            'type' => 'object',
            'properties' => ['input' => ['type' => 'string', 'description' => 'String to encrypt']],
            'required' => ['input'],
        ],
        handler: function (mixed $args, ToolInvocation $invocation) use ($scenario, &$result): string {
            $result['toolCalls'][] = ['name' => $invocation->toolName, 'arguments' => (object) ($args ?? [])];
            if ($scenario === 'tool-progress') {
                // Best-effort: never throws, also on runtimes without session.tools.reportProgress.
                $invocation->reportProgress('encrypting');
            }
            return 'HELLO';
        },
    );

    $onPermissionRequest = function (PermissionRequest $request, array $context) use ($scenario, &$result): PermissionRequestResult {
        $result['permissionRequests'][] = ['kind' => $request->kind];
        return new PermissionRequestResult(
            kind: $scenario === 'permission-reject' ? PermissionKind::REJECT : PermissionKind::APPROVE_ONCE,
        );
    };

    $onUserInputRequest = function (UserInputRequest $request, array $context) use (&$result): UserInputResponse {
        $result['userInputRequests'][] = ['question' => $request->question];
        return new UserInputResponse(answer: 'Option A', wasFreeform: false);
    };

    // Spawn the CLI; it inherits this process's environment (the runner's proxy settings, fake
    // tokens and isolated COPILOT_HOME), so no token is configured. The stdio transport is the
    // default; on Windows PHP cannot poll proc_open() pipes, so the client uses TCP there.
    $client = new CopilotClient(new CopilotClientOptions(
        cliPath: (string) getenv('COPILOT_CLI_PATH'),
        cwd: $workDir,
        useStdio: PHP_OS_FAMILY !== 'Windows',
    ));
    $client->start();
    try {
        $askUser = $scenario === 'ask-user';
        $session = $client->createSession(new SessionConfig(
            model: MODEL,
            tools: $askUser ? null : [$encryptString],
            onPermissionRequest: $onPermissionRequest,
            onUserInputRequest: $askUser ? $onUserInputRequest : null,
            workingDirectory: $workDir,
        ));

        $sent = false;
        $done = false;
        $lastMessage = '';
        $session->on(function (SessionEvent $event) use (&$sent, &$done, &$lastMessage, &$result): void {
            if ($event->agentId !== null && $event->agentId !== '') {
                return; // sub-agent events never end the main turn
            }
            switch ($event->type) {
                case 'assistant.message':
                    $lastMessage = (string) ($event->data['content'] ?? '');
                    break;
                case 'tool.execution_progress':
                    $result['progressMessages'][] = $event->data['progressMessage'] ?? null;
                    break;
                case 'session.error':
                    $result['error'] ??= 'session.error: ' . ($event->data['message'] ?? '');
                    break;
                case 'session.idle':
                    if ($sent) {
                        $done = true;
                    }
                    break;
            }
        });

        $sent = true;
        $session->send(new MessageOptions(prompt: $askUser ? ASK_USER_PROMPT : TOOL_PROMPT));
        // PHP is single-threaded: callbacks and events are processed while the client pumps messages.
        $deadline = microtime(true) + $waitSeconds;
        while (!$done && microtime(true) < $deadline) {
            $client->processMessages(0.1);
        }
        if (!$done) {
            $result['error'] ??= sprintf('timed out after %ds waiting for session.idle', (int) $waitSeconds);
        }
        $result['finalMessage'] = $lastMessage;
        $session->destroy();
    } finally {
        $client->stop();
    }
}

$scenario = (string) getenv('CONFORMANCE_SCENARIO');
$result = [
    'scenario' => $scenario,
    'toolCalls' => [],
    'permissionRequests' => [],
    'progressMessages' => [],
    'userInputRequests' => [],
    'finalMessage' => '',
    'error' => null,
];
if (in_array($scenario, SCENARIOS, true)) {
    try {
        runScenario($scenario, $result);
    } catch (\Throwable $e) {
        fwrite(STDERR, (string) $e . "\n");
        $result['error'] ??= get_class($e) . ': ' . $e->getMessage();
    }
} else {
    $result['error'] = "unknown scenario \"{$scenario}\"; expected one of " . implode(', ', SCENARIOS);
}
fwrite(STDOUT, 'CONFORMANCE_RESULT ' . json_encode($result, JSON_UNESCAPED_SLASHES | JSON_UNESCAPED_UNICODE) . "\n");
fflush(STDOUT);
