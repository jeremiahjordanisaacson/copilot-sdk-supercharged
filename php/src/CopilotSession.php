<?php

declare(strict_types=1);

/*---------------------------------------------------------------------------------------------
 *  Copyright (c) Microsoft Corporation. All rights reserved.
 *--------------------------------------------------------------------------------------------*/

namespace GitHub\Copilot;

/**
 * Represents a single conversation session with the Copilot CLI.
 *
 * A session maintains conversation state, handles events, and manages tool execution.
 * Sessions are created via CopilotClient::createSession() or resumed via
 * CopilotClient::resumeSession().
 *
 * Usage:
 *
 *     $session = $client->createSession();
 *
 *     $session->on(function (SessionEvent $event) {
 *         if ($event->type === 'assistant.message') {
 *             echo $event->data['content'] ?? '';
 *         }
 *     });
 *
 *     $response = $session->sendAndWait(new MessageOptions(prompt: 'Hello!'));
 *     echo $response?->data['content'] ?? 'No response';
 *
 *     $session->destroy();
 */
class CopilotSession
{
    /** @var callable[] Wildcard event handlers */
    private array $eventHandlers = [];

    /** @var array<string, callable[]> Typed event handlers keyed by event type */
    private array $typedEventHandlers = [];

    /** @var array<string, callable> Tool handlers keyed by tool name */
    private array $toolHandlers = [];

    /** @var callable|null Permission request handler */
    private $permissionHandler = null;

    /** @var callable|null User input request handler */
    private $userInputHandler = null;

    /** @var SessionHooks|null Hook handlers */
    private ?SessionHooks $hooks = null;

    /** @var callable|null Exit plan mode handler */
    private $exitPlanModeHandler = null;

    /** @var callable|null Trace context provider */
    private $traceContextProvider = null;

    /** @var callable[] Callbacks run once after destroy() releases the session */
    private array $destroyCallbacks = [];

    /** @var callable|null Shell authentication handler */
    private $shellAuthenticationHandler = null;

    /** @var array<string, bool> Pending shell authentication request IDs (true once cancelled) */
    private array $pendingShellAuthentications = [];

    /** @var callable|null Memory store callback */
    private $memoryStoreHandler = null;

    /** @var array<string, \stdClass> In-flight external_tool.requested calls keyed by requestId ({claimed: bool}) */
    private array $pendingExternalTools = [];

    /** @var callable|null Elicitation handler */
    private $elicitationHandler = null;

    /** @var array<string, callable> Slash command handlers keyed by command name */
    private array $commandHandlers = [];

    /** @var callable|null MCP OAuth handler */
    private $mcpAuthHandler = null;

    /** @var callable|null Host policy pre-check callback (experimental) */
    private $hostPolicyPreCheckHandler = null;

    /** True once the session was destroyed or its client stopped */
    private bool $disconnected = false;

    /** JSON-RPC error message for a hostPolicy.preCheck request that no callback owns. */
    public const HOST_POLICY_OWNER_UNAVAILABLE = 'Host policy pre-check owner is unavailable';

    /**
     * Creates a new CopilotSession instance.
     *
     * @param string $sessionId The unique session identifier
     * @param JsonRpcClient $connection The JSON-RPC client connection
     * @param string|null $workspacePath Path to session workspace directory
     * @internal Use CopilotClient::createSession() to create sessions.
     */
    public function __construct(
        public readonly string $sessionId,
        private readonly JsonRpcClient $connection,
        private readonly ?string $workspacePath = null,
    ) {}

    /**
     * Path to the session workspace directory when infinite sessions are enabled.
     */
    public function getWorkspacePath(): ?string
    {
        return $this->workspacePath;
    }

    /**
     * Sends a message to this session.
     *
     * @param MessageOptions $options The message options
     * @return string The message ID
     * @throws \RuntimeException If sending fails
     */
    public function send(MessageOptions $options): string
    {
        $params = array_merge(
            ['sessionId' => $this->sessionId],
            $options->toArray(),
        );

        if ($this->traceContextProvider !== null) {
            try {
                $tc = ($this->traceContextProvider)();
                if ($tc instanceof TraceContext) {
                    $tcArr = $tc->toArray();
                } elseif (is_array($tc)) {
                    $tcArr = $tc;
                } else {
                    $tcArr = [];
                }
                if (!empty($tcArr['traceparent'])) {
                    $params['traceparent'] = $tcArr['traceparent'];
                }
                if (!empty($tcArr['tracestate'])) {
                    $params['tracestate'] = $tcArr['tracestate'];
                }
            } catch (\Throwable) {
                // Ignore trace context errors
            }
        }

        $response = $this->connection->request('session.send', $params);
        return $response['messageId'] ?? '';
    }

    /**
     * Sends a message and waits until the session becomes idle.
     *
     * Events are still delivered to handlers while waiting.
     *
     * @param MessageOptions $options The message options
     * @param float $timeout Timeout in seconds (default: 60)
     * @return SessionEvent|null The final assistant message event, or null
     * @throws \RuntimeException On timeout or error
     */
    public function sendAndWait(MessageOptions $options, float $timeout = 60.0): ?SessionEvent
    {
        $idle = false;
        $error = null;
        $lastAssistantMessage = null;

        // Register handler BEFORE sending to avoid race conditions
        $unsubscribe = $this->on(function (SessionEvent $event) use (&$idle, &$error, &$lastAssistantMessage) {
            if ($event->type === 'assistant.message') {
                $lastAssistantMessage = $event;
            } elseif ($event->type === 'session.idle') {
                $idle = true;
            } elseif ($event->type === 'session.error') {
                $error = new \RuntimeException($event->data['message'] ?? 'Session error');
            }
        });

        try {
            $this->send($options);

            $deadline = microtime(true) + $timeout;

            while (!$idle && $error === null) {
                $remaining = $deadline - microtime(true);
                if ($remaining <= 0) {
                    throw new \RuntimeException(
                        "Timeout after {$timeout}s waiting for session.idle"
                    );
                }

                // Process messages from the server, which triggers event dispatch
                $this->connection->processNextMessage(min($remaining, 0.1));
            }

            if ($error !== null) {
                throw $error;
            }

            return $lastAssistantMessage;
        } finally {
            $unsubscribe();
        }
    }

    /**
     * Sends a message requesting structured output and waits until the session is idle.
     *
     * Sets the message's responseSchema, waits via sendAndWait(), and returns the final
     * assistant content decoded as JSON (objects become associative arrays).
     *
     * @param MessageOptions|string $options The message options or prompt text
     * @param array<string,mixed>|object $schema JSON Schema the response must satisfy
     * @param float $timeout Timeout in seconds (default: 60)
     * @return mixed The decoded JSON value
     * @throws \RuntimeException If the run completes without assistant content
     * @throws \JsonException If the content is not valid JSON
     */
    public function sendAndWaitStructured(MessageOptions|string $options, array|object $schema, float $timeout = 60.0): mixed
    {
        if (is_string($options)) {
            $options = new MessageOptions(prompt: $options);
        }

        $structured = new MessageOptions(
            prompt: $options->prompt,
            attachments: $options->attachments,
            mode: $options->mode,
            responseFormat: $options->responseFormat,
            imageOptions: $options->imageOptions,
            requestHeaders: $options->requestHeaders,
            agentMode: $options->agentMode,
            displayPrompt: $options->displayPrompt,
            source: $options->source,
            responseSchema: $schema,
            clientTurnId: $options->clientTurnId,
        );

        $event = $this->sendAndWait($structured, $timeout);
        $content = $event?->data['content'] ?? null;
        if (!is_string($content) || trim($content) === '') {
            throw new \RuntimeException('The requested run completed without a structured assistant response');
        }

        return json_decode($content, true, 512, JSON_THROW_ON_ERROR);
    }

    /**
     * Subscribe to all events from this session.
     *
     * @param callable $handler fn(SessionEvent): void
     * @return callable Unsubscribe function
     */
    public function on(callable $handler): callable
    {
        $this->eventHandlers[] = $handler;
        return function () use ($handler) {
            $this->eventHandlers = array_values(array_filter(
                $this->eventHandlers,
                fn($h) => $h !== $handler,
            ));
        };
    }

    /**
     * Subscribe to a specific event type from this session.
     *
     * @param string $eventType e.g. "assistant.message", "session.idle"
     * @param callable $handler fn(SessionEvent): void
     * @return callable Unsubscribe function
     */
    public function onEvent(string $eventType, callable $handler): callable
    {
        if (!isset($this->typedEventHandlers[$eventType])) {
            $this->typedEventHandlers[$eventType] = [];
        }
        $this->typedEventHandlers[$eventType][] = $handler;

        return function () use ($eventType, $handler) {
            $this->typedEventHandlers[$eventType] = array_values(array_filter(
                $this->typedEventHandlers[$eventType] ?? [],
                fn($h) => $h !== $handler,
            ));
        };
    }

    /**
     * Dispatches an event to all registered handlers, then answers it when it is one of the
     * SDK protocol 4 broadcast requests (custom tools, permission prompts, elicitations,
     * slash commands, MCP OAuth). Those arrive as session events answered with session RPCs.
     * The answering handlers run synchronously and their RPCs keep processing incoming
     * messages, so event handlers see each event before the events that follow it.
     *
     * @internal Called by CopilotClient when server sends session.event notification.
     */
    public function dispatchEvent(SessionEvent $event): void
    {
        // Dispatch to typed handlers
        foreach ($this->typedEventHandlers[$event->type] ?? [] as $handler) {
            try {
                $handler($event);
            } catch (\Throwable) {
                // Ignore handler errors
            }
        }

        // Dispatch to wildcard handlers
        foreach ($this->eventHandlers as $handler) {
            try {
                $handler($event);
            } catch (\Throwable) {
                // Ignore handler errors
            }
        }

        $this->handleBroadcastEvent($event);
    }

    /**
     * Registers custom tool handlers for this session.
     *
     * @param Tool[]|null $tools Tool definitions with handlers
     * @internal
     */
    public function registerTools(?array $tools): void
    {
        $this->toolHandlers = [];
        if ($tools === null) {
            return;
        }
        foreach ($tools as $tool) {
            if ($tool->handler !== null) {
                $this->toolHandlers[$tool->name] = $tool->handler;
            }
        }
    }

    /**
     * Retrieves a registered tool handler by name.
     *
     * @internal
     */
    public function getToolHandler(string $name): ?callable
    {
        return $this->toolHandlers[$name] ?? null;
    }

    /**
     * Registers a handler for permission requests.
     *
     * @param callable|null $handler fn(PermissionRequest, array{sessionId:string}): PermissionRequestResult
     * @internal
     */
    public function registerPermissionHandler(?callable $handler): void
    {
        $this->permissionHandler = $handler;
    }

    /**
     * Registers a handler for user input requests.
     *
     * @param callable|null $handler fn(UserInputRequest, array{sessionId:string}): UserInputResponse
     * @internal
     */
    public function registerUserInputHandler(?callable $handler): void
    {
        $this->userInputHandler = $handler;
    }

    /**
     * Registers hook handlers.
     *
     * @internal
     */
    public function registerHooks(?SessionHooks $hooks): void
    {
        $this->hooks = $hooks;
    }

    /**
     * Registers a handler for exit plan mode requests.
     * @internal
     */
    public function registerExitPlanModeHandler(?callable $handler): void
    {
        $this->exitPlanModeHandler = $handler;
    }

    /**
     * Handle an exit plan mode request from the server.
     * @internal
     */
    public function handleExitPlanModeRequestInternal(array $request): array
    {
        if ($this->exitPlanModeHandler === null) {
            return ['approved' => true];
        }

        try {
            $exitRequest = ExitPlanModeRequest::fromArray($request);
            $result = ($this->exitPlanModeHandler)($exitRequest);
            if ($result instanceof ExitPlanModeResponse) {
                return $result->toArray();
            }
            return $result;
        } catch (\Throwable) {
            return ['approved' => true];
        }
    }

    /**
     * Registers a trace context provider.
     * @internal
     */
    public function registerTraceContextProvider(?callable $provider): void
    {
        $this->traceContextProvider = $provider;
    }

    /**
     * Registers a callback run once after destroy() releases this session.
     * @internal
     */
    public function registerDestroyCallback(callable $callback): void
    {
        $this->destroyCallbacks[] = $callback;
    }

    /**
     * Registers the shell authentication handler.
     *
     * @param callable|null $handler fn(ShellAuthenticationRequest, array{sessionId:string}): ShellAuthenticationResponse|array|null
     * @internal
     */
    public function registerShellAuthenticationHandler(?callable $handler): void
    {
        $this->shellAuthenticationHandler = $handler;
    }

    /**
     * Asks the registered handler for a shell program's credentials. A failure, a
     * malformed answer, or a cancellation answers "cancel" so the program fails
     * instead of receiving a wrong value. The answer is never logged.
     *
     * @internal
     * @return array{action:string,value?:string}
     */
    public function handleShellAuthenticationRequestInternal(ShellAuthenticationRequest $request): array
    {
        $handler = $this->shellAuthenticationHandler;
        if ($handler === null || isset($this->pendingShellAuthentications[$request->requestId])) {
            return ['action' => 'cancel'];
        }

        $this->pendingShellAuthentications[$request->requestId] = false;
        try {
            $result = $handler($request, ['sessionId' => $this->sessionId]);
        } catch (\Throwable $e) {
            // The error text could contain the answer, so only its type is logged.
            fwrite(STDERR, '[CopilotSDK] Shell authentication handler failed (' . get_class($e) . ")\n");
            $result = null;
        } finally {
            $cancelled = $this->pendingShellAuthentications[$request->requestId] ?? true;
            unset($this->pendingShellAuthentications[$request->requestId]);
        }

        if ($cancelled) {
            return ['action' => 'cancel'];
        }
        if ($result instanceof ShellAuthenticationResponse) {
            $result = $result->toArray();
        }
        if (is_array($result) && ($result['action'] ?? null) === 'accept' && is_string($result['value'] ?? null)) {
            return ['action' => 'accept', 'value' => $result['value']];
        }
        return ['action' => 'cancel'];
    }

    /**
     * Cancels a pending shell authentication prompt; it then answers "cancel".
     * @internal
     */
    public function cancelShellAuthenticationRequestInternal(string $requestId): void
    {
        if (array_key_exists($requestId, $this->pendingShellAuthentications)) {
            $this->pendingShellAuthentications[$requestId] = true;
        }
    }

    /**
     * Registers the memory store callback.
     *
     * @param callable|null $handler fn(StoredMemory, array{sessionId:string}): void
     * @internal
     */
    public function registerMemoryStore(?callable $handler): void
    {
        $this->memoryStoreHandler = $handler;
    }

    /**
     * Hands a memory the agent asked to store to the registered callback.
     * @internal
     */
    public function handleMemoryStoreInternal(StoredMemory $memory): void
    {
        if ($this->memoryStoreHandler === null) {
            throw new \RuntimeException('No memory store is registered');
        }
        try {
            ($this->memoryStoreHandler)($memory, ['sessionId' => $this->sessionId]);
        } catch (\Throwable $e) {
            // The runtime reports a generic failure to the model; keep the cause visible here.
            fwrite(STDERR, "[CopilotSDK] Memory store callback failed: {$e->getMessage()}\n");
            throw new \RuntimeException('Memory store callback failed');
        }
    }

    /**
     * Registers the elicitation handler.
     *
     * @param callable|null $handler fn(ElicitationContext): ElicitationResult|array
     * @internal
     */
    public function registerElicitationHandler(?callable $handler): void
    {
        $this->elicitationHandler = $handler;
    }

    /**
     * Registers the slash command handlers.
     *
     * @param array<CommandDefinition|array<string,mixed>>|null $commands
     * @internal
     */
    public function registerCommands(?array $commands): void
    {
        $this->commandHandlers = [];
        foreach ($commands ?? [] as $command) {
            $name = WireFormat::commandField($command, 'name');
            $handler = WireFormat::commandField($command, 'handler');
            if (is_string($name) && is_callable($handler)) {
                $this->commandHandlers[$name] = $handler;
            }
        }
    }

    /**
     * Registers the MCP OAuth handler.
     *
     * @param callable|null $handler fn(McpAuthRequest, array{sessionId:string}): array|string|null
     * @internal
     */
    public function registerMcpAuthHandler(?callable $handler): void
    {
        $this->mcpAuthHandler = $handler;
    }

    /**
     * Registers the host policy pre-check callback (experimental).
     *
     * @param callable|null $handler fn(HostPolicyPreCheckRequest): HostPolicyPreCheckResult|array
     * @internal
     */
    public function registerHostPolicyPreCheck(?callable $handler): void
    {
        $this->hostPolicyPreCheckHandler = $handler;
    }

    /**
     * Whether a host policy pre-check callback is registered.
     *
     * @internal
     */
    public function hasHostPolicyPreCheck(): bool
    {
        return $this->hostPolicyPreCheckHandler !== null && !$this->disconnected;
    }

    /**
     * Runs the host policy pre-check callback for a `hostPolicy.preCheck` request.
     *
     * @internal
     * @return array{decision:string,policyRevision:int}
     * @throws JsonRpcException -32600 when no callback is registered
     */
    public function handleHostPolicyPreCheckInternal(array $params): array
    {
        $handler = $this->hostPolicyPreCheckHandler;
        if ($handler === null || $this->disconnected) {
            throw new JsonRpcException(-32600, self::HOST_POLICY_OWNER_UNAVAILABLE);
        }

        $request = HostPolicyPreCheckRequest::fromArray($params);
        $result = $handler($request);
        if ($result instanceof HostPolicyPreCheckResult) {
            return $result->toArray();
        }
        if (!is_array($result)) {
            throw new \UnexpectedValueException('Host policy pre-check callback must return a HostPolicyPreCheckResult or an array');
        }
        return [
            'decision' => (string) ($result['decision'] ?? ''),
            'policyRevision' => (int) ($result['policyRevision'] ?? $request->policyRevision),
        ];
    }

    /**
     * Stops answering requests for this session: pending tool calls are dropped, progress
     * reports and late answers are not sent.
     *
     * @internal
     */
    public function markDisconnected(): void
    {
        $this->disconnected = true;
        $this->pendingExternalTools = [];
        $this->hostPolicyPreCheckHandler = null;
    }

    /**
     * Converts a permission handler result (a PermissionRequestResult, an array with `kind`,
     * or a kind string) into an SDK protocol 4 decision. Legacy values are mapped:
     * "approved" becomes "approve-once" and every denial ("denied-*", "deny") becomes "reject".
     *
     * @internal
     * @return array<string,mixed>|null The decision, or null for "no-result" (leave unanswered)
     * @throws \UnexpectedValueException When the result has no kind
     */
    public static function permissionResultToWire(mixed $result): ?array
    {
        if ($result instanceof PermissionRequestResult) {
            $decision = $result->toArray();
        } elseif (is_string($result)) {
            $decision = ['kind' => $result];
        } else {
            $decision = is_array($result) ? $result : [];
        }
        $kind = $decision['kind'] ?? null;
        if (!is_string($kind) || $kind === '') {
            throw new \UnexpectedValueException('Permission handler must return a PermissionRequestResult or an array with kind');
        }

        if ($kind === PermissionKind::NO_RESULT) {
            return null;
        }
        if (in_array($kind, [PermissionKind::APPROVED, 'approve', 'allow'], true)) {
            return ['kind' => PermissionKind::APPROVE_ONCE];
        }
        if ($kind === 'deny' || str_starts_with($kind, 'denied')) {
            $reject = ['kind' => PermissionKind::REJECT];
            if (is_string($decision['feedback'] ?? null)) {
                $reject['feedback'] = $decision['feedback'];
            }
            return $reject;
        }
        unset($decision['rules']);
        return array_filter($decision, fn ($value) => $value !== null);
    }

    /**
     * Handle a user input request from the server.
     *
     * @internal
     */
    public function handleUserInputRequestInternal(UserInputRequest $request): UserInputResponse
    {
        if ($this->userInputHandler === null) {
            throw new \RuntimeException('User input requested but no handler registered');
        }

        $result = ($this->userInputHandler)($request, ['sessionId' => $this->sessionId]);

        if ($result instanceof UserInputResponse) {
            return $result;
        }

        throw new \RuntimeException('User input handler must return UserInputResponse');
    }

    /**
     * Handle a hooks invocation from the server.
     *
     * @internal
     * @return mixed The hook output or null
     */
    public function handleHooksInvokeInternal(string $hookType, mixed $input): mixed
    {
        if ($this->hooks === null) {
            return null;
        }

        $handlerMap = [
            'preToolUse' => $this->hooks->onPreToolUse,
            'postToolUse' => $this->hooks->onPostToolUse,
            'userPromptSubmitted' => $this->hooks->onUserPromptSubmitted,
            'userPromptTransformed' => $this->hooks->onUserPromptTransformed,
            'sessionStart' => $this->hooks->onSessionStart,
            'sessionEnd' => $this->hooks->onSessionEnd,
            'errorOccurred' => $this->hooks->onErrorOccurred,
            'subagentStart' => $this->hooks->onSubagentStart,
            'subagentStop' => $this->hooks->onSubagentStop,
        ];

        $handler = $handlerMap[$hookType] ?? null;
        if ($handler === null) {
            return null;
        }

        try {
            $result = $handler($input, ['sessionId' => $this->sessionId]);
            if ($result === null) {
                return null;
            }
            // If result has a toArray method, use it
            if (is_object($result) && method_exists($result, 'toArray')) {
                return $result->toArray();
            }
            return $result;
        } catch (\Throwable) {
            return null;
        }
    }

    /**
     * Retrieves all events and messages from this session's history.
     *
     * @return SessionEvent[]
     * @throws \RuntimeException If the connection fails
     */
    public function getMessages(): array
    {
        $response = $this->connection->request('session.getMessages', [
            'sessionId' => $this->sessionId,
        ]);

        return array_map(
            fn(array $e) => SessionEvent::fromArray($e),
            $response['events'] ?? [],
        );
    }

    /**
     * Retrieves metadata for this session.
     *
     * @return array The session metadata
     * @throws \RuntimeException If the connection fails
     */
    public function getMetadata(): array
    {
        return $this->connection->request('session.getMetadata', [
            'sessionId' => $this->sessionId,
        ]);
    }

    /**
     * Changes the Auto routing preference without changing the selected model (experimental).
     *
     * The runtime records the request and commits it on a later turn that uses the "auto" model.
     *
     * @param string|null $autoTier "efficiency", "balance", "intelligence" or "fast" (see AutoTier);
     *        null returns to the provider's default Auto routing
     * @return array Result with status, effectiveAutoTier, pendingAutoTier, activatingAutoTier, supersededAutoTier
     */
    public function setAutoTier(?string $autoTier): array
    {
        $result = $this->connection->request('session.model.switchAutoTier', [
            'sessionId' => $this->sessionId,
            'autoTier' => $autoTier,
        ]);
        return is_array($result) ? $result : [];
    }

    /**
     * Retrieves the managed (enterprise policy) settings in effect for this session.
     *
     * @return array The managed settings
     */
    public function getManagedSettings(): array
    {
        $result = $this->connection->request('session.managedSettings.get', [
            'sessionId' => $this->sessionId,
        ]);
        return is_array($result) ? $result : [];
    }

    /**
     * Asks the runtime to re-run the managed-settings policy helper for this session.
     *
     * @return array The raw result
     */
    public function recheckPolicyHelper(): array
    {
        $result = $this->connection->request('session.managedSettings.recheckPolicyHelper', [
            'sessionId' => $this->sessionId,
        ]);
        return is_array($result) ? $result : [];
    }

    /**
     * Changes the session's permission mode.
     *
     * @param string $mode "manual", "assisted" or "allow-all" (see PermissionMode)
     * @return PermissionModeSetResult Whether the mode was applied, the authoritative mode
     *         afterwards, and the refusal reason when known ("managed_policy")
     */
    public function setPermissionMode(string $mode): PermissionModeSetResult
    {
        $result = $this->connection->request('session.permissions.setMode', [
            'sessionId' => $this->sessionId,
            'mode' => $mode,
        ]);
        return PermissionModeSetResult::fromArray(is_array($result) ? $result : []);
    }

    /**
     * Reads the session's permission capabilities (`session.permissions.getCapabilities`,
     * experimental).
     */
    public function getPermissionCapabilities(): PermissionsCapabilities
    {
        $result = $this->connection->request('session.permissions.getCapabilities', [
            'sessionId' => $this->sessionId,
        ]);
        return PermissionsCapabilities::fromArray(is_array($result) ? $result : []);
    }

    /**
     * Patches the session's permission policy (`session.permissions.configure`,
     * experimental). Omitted fields are left unchanged.
     *
     * @param PermissionsConfigureParams|array<string,mixed> $params Typed params, or an array
     *        with wire keys such as 'approveAllToolPermissionRequests' or
     *        'hostPolicyPreCheck' => ['enabled' => true, 'policyRevision' => 1]; null values are not sent
     * @return array The raw result (['success' => true])
     */
    public function configurePermissions(PermissionsConfigureParams|array $params = []): array
    {
        $wire = $params instanceof PermissionsConfigureParams ? $params->toArray() : $params;
        $wire = array_filter($wire, fn ($value) => $value !== null);
        $result = $this->connection->request(
            'session.permissions.configure',
            array_merge($wire, ['sessionId' => $this->sessionId]),
        );
        return is_array($result) ? $result : [];
    }

    /**
     * Destroys this session and releases all associated resources.
     *
     * Sends `session.detach` (falling back to `session.destroy` on older CLIs), so
     * on-disk session state is preserved and the session can be resumed later.
     */
    public function destroy(): void
    {
        try {
            $this->connection->request('session.detach', [
                'sessionId' => $this->sessionId,
            ]);
        } catch (JsonRpcException $e) {
            if ($e->getCode() !== -32601) {
                throw $e;
            }
            $this->connection->request('session.destroy', [
                'sessionId' => $this->sessionId,
            ]);
        }
        $this->markDisconnected();
        $this->eventHandlers = [];
        $this->typedEventHandlers = [];
        $this->toolHandlers = [];
        $this->permissionHandler = null;
        $this->userInputHandler = null;
        $this->hooks = null;
        $this->exitPlanModeHandler = null;
        $this->traceContextProvider = null;
        $this->memoryStoreHandler = null;
        $this->shellAuthenticationHandler = null;
        $this->elicitationHandler = null;
        $this->commandHandlers = [];
        $this->mcpAuthHandler = null;
        foreach (array_keys($this->pendingShellAuthentications) as $requestId) {
            $this->pendingShellAuthentications[$requestId] = true;
        }

        $callbacks = $this->destroyCallbacks;
        $this->destroyCallbacks = [];
        foreach ($callbacks as $callback) {
            try {
                $callback();
            } catch (\Throwable) {
                // Ignore cleanup errors
            }
        }
    }

    /**
     * Aborts the currently processing message.
     */
    public function abort(): void
    {
        $this->connection->request('session.abort', [
            'sessionId' => $this->sessionId,
        ]);
    }

    // ========================================================================
    // Broadcast request events (SDK protocol 4)
    // ========================================================================

    private function handleBroadcastEvent(SessionEvent $event): void
    {
        if ($this->disconnected) {
            return;
        }
        $data = $event->data;
        try {
            match ($event->type) {
                'external_tool.requested' => $this->onExternalToolRequested($data),
                'external_tool.completed' => $this->onExternalToolCompleted($data),
                'permission.requested' => $this->onPermissionRequested($data),
                'elicitation.requested' => $this->onElicitationRequested($data),
                'command.execute' => $this->onCommandExecute($data),
                'mcp.oauth_required' => $this->onMcpOauthRequired($data),
                default => null,
            };
        } catch (\Throwable $e) {
            fwrite(STDERR, "[CopilotSDK] Failed to handle {$event->type} event: {$e->getMessage()}\n");
        }
    }

    private function onExternalToolRequested(array $data): void
    {
        // hasHandler false: declared without a handler, the consumer answers it.
        if (($data['hasHandler'] ?? null) === false) {
            return;
        }
        $requestId = $data['requestId'] ?? null;
        $toolName = $data['toolName'] ?? null;
        if (!is_string($requestId) || !is_string($toolName)) {
            return;
        }
        // Never answer for a tool this session does not own: another connection may own it.
        $handler = $this->toolHandlers[$toolName] ?? null;
        if ($handler === null || isset($this->pendingExternalTools[$requestId])) {
            return;
        }

        $token = new \stdClass();
        $token->claimed = false;
        $this->pendingExternalTools[$requestId] = $token;
        try {
            $this->runExternalTool($requestId, $toolName, $data, $handler, $token);
        } finally {
            if (($this->pendingExternalTools[$requestId] ?? null) === $token) {
                unset($this->pendingExternalTools[$requestId]);
            }
        }
    }

    private function onExternalToolCompleted(array $data): void
    {
        // Still running and unclaimed: the runtime settled the call another way, so the result
        // of the running handler must not be sent. A claimed call is being answered already.
        $requestId = $data['requestId'] ?? null;
        if (is_string($requestId) && isset($this->pendingExternalTools[$requestId])
            && !$this->pendingExternalTools[$requestId]->claimed) {
            unset($this->pendingExternalTools[$requestId]);
        }
    }

    private function runExternalTool(string $requestId, string $toolName, array $data, callable $handler, \stdClass $token): void
    {
        $arguments = $data['arguments'] ?? null;
        $invocation = new ToolInvocation(
            sessionId: $this->sessionId,
            toolCallId: (string) ($data['toolCallId'] ?? ''),
            toolName: $toolName,
            arguments: $arguments,
            requestId: $requestId,
            traceparent: is_string($data['traceparent'] ?? null) ? $data['traceparent'] : null,
            tracestate: is_string($data['tracestate'] ?? null) ? $data['tracestate'] : null,
        );
        $invocation->setProgressReporter(fn (string $message) => $this->reportToolProgress($requestId, $message));

        $claimed = false;
        try {
            try {
                $raw = $handler($arguments, $invocation);
            } finally {
                // A handler can retain its invocation; progress ends with the handler.
                $invocation->setProgressReporter(null);
            }
            $result = self::normalizeToolResult($raw);
            if (!$this->claimExternalTool($requestId, $token)) {
                return;
            }
            $claimed = true;
            // A ['success' => false] result means another client answered first or the request
            // is gone; it is not an error.
            $this->connection->request('session.tools.handlePendingToolCall', [
                'sessionId' => $this->sessionId,
                'requestId' => $requestId,
                'result' => $result,
            ]);
        } catch (\Throwable $e) {
            if ($claimed) {
                // The result never reached the runtime, which is still waiting: answer with the failure.
                if ($this->disconnected) {
                    return;
                }
                fwrite(STDERR, "[CopilotSDK] External tool result delivery failed ({$toolName}): {$e->getMessage()}\n");
            } elseif (!$this->claimExternalTool($requestId, $token)) {
                return;
            }
            $this->answerToolError($requestId, self::errorMessage($e), !$claimed);
        }
    }

    /**
     * Claims a running call for answering. Marked before the answer is sent, so an
     * external_tool.completed that overtakes the answer's response is not a cancellation; the
     * request id stays in flight (duplicates are ignored) until the answer completes.
     */
    private function claimExternalTool(string $requestId, \stdClass $token): bool
    {
        if ($this->disconnected || $token->claimed || ($this->pendingExternalTools[$requestId] ?? null) !== $token) {
            return false;
        }
        $token->claimed = true;
        return true;
    }

    private function answerToolError(string $requestId, string $message, bool $retryOnce): void
    {
        $attempts = $retryOnce ? 2 : 1;
        for ($attempt = 0; $attempt < $attempts; $attempt++) {
            if ($this->disconnected) {
                return;
            }
            try {
                $this->connection->request('session.tools.handlePendingToolCall', [
                    'sessionId' => $this->sessionId,
                    'requestId' => $requestId,
                    'error' => $message,
                ]);
                return;
            } catch (\Throwable $e) {
                if ($attempt === $attempts - 1 || $this->disconnected) {
                    return;
                }
                fwrite(STDERR, "[CopilotSDK] External tool error delivery failed: {$e->getMessage()}\n");
                $message = self::errorMessage($e);
            }
        }
    }

    private function reportToolProgress(string $requestId, string $message): void
    {
        if ($this->disconnected) {
            return;
        }
        try {
            $this->connection->request('session.tools.reportProgress', [
                'sessionId' => $this->sessionId,
                'requestId' => $requestId,
                'message' => $message,
            ]);
        } catch (\Throwable) {
            // Progress is best-effort and never fails the tool call.
        }
    }

    /**
     * Normalize a tool handler's return value into the wire result (a ToolResultObject array).
     */
    private static function normalizeToolResult(mixed $result): array
    {
        if ($result === null) {
            return [
                'textResultForLlm' => 'Tool returned no result',
                'resultType' => 'failure',
                'error' => 'tool returned no result',
                'toolTelemetry' => new \stdClass(),
            ];
        }

        if ($result instanceof ToolResultObject) {
            $wire = $result->toArray();
        } elseif (is_array($result) && isset($result['textResultForLlm'], $result['resultType'])) {
            $wire = $result;
        } else {
            $text = is_string($result) ? $result : json_encode($result, JSON_UNESCAPED_SLASHES | JSON_UNESCAPED_UNICODE);
            if ($text === false) {
                throw new \RuntimeException('Failed to serialize tool result: ' . json_last_error_msg());
            }
            $wire = [
                'textResultForLlm' => $text,
                'resultType' => 'success',
                'toolTelemetry' => new \stdClass(),
            ];
        }
        // toolTelemetry is a JSON object; an empty PHP array would encode as [].
        if (array_key_exists('toolTelemetry', $wire) && $wire['toolTelemetry'] === []) {
            $wire['toolTelemetry'] = new \stdClass();
        }
        return $wire;
    }

    /** A non-empty message: an empty error reads as no error. */
    private static function errorMessage(\Throwable $e): string
    {
        $message = $e instanceof JsonRpcException ? $e->getRpcMessage() : $e->getMessage();
        return $message !== '' ? $message : get_class($e);
    }

    private function onPermissionRequested(array $data): void
    {
        // Already resolved by a permissionRequest hook; no client action needed.
        if (($data['resolvedByHook'] ?? null) === true) {
            return;
        }
        $requestId = $data['requestId'] ?? null;
        $handler = $this->permissionHandler;
        if ($handler === null || !is_string($requestId)) {
            return;
        }

        try {
            $raw = is_array($data['permissionRequest'] ?? null) ? $data['permissionRequest'] : [];
            $context = ['sessionId' => $this->sessionId, 'requestId' => $requestId];
            foreach (['promptRequest', 'agentMode', 'permissionMode', 'ownerSessionId',
                      'assistedApprovalAssessment', 'programToolCallId'] as $key) {
                if (array_key_exists($key, $data)) {
                    $context[$key] = $data[$key];
                }
            }
            $result = self::permissionResultToWire($handler(PermissionRequest::fromArray($raw), $context));
            if ($result === null || $this->disconnected) {
                return;
            }
            $this->connection->request('session.permissions.handlePendingPermissionRequest', [
                'sessionId' => $this->sessionId,
                'requestId' => $requestId,
                'result' => $result,
            ]);
        } catch (\Throwable $e) {
            if ($this->disconnected) {
                return;
            }
            fwrite(STDERR, "[CopilotSDK] Permission handler or response delivery failed: {$e->getMessage()}\n");
            try {
                $this->connection->request('session.permissions.handlePendingPermissionRequest', [
                    'sessionId' => $this->sessionId,
                    'requestId' => $requestId,
                    'result' => ['kind' => PermissionKind::USER_NOT_AVAILABLE],
                ]);
            } catch (\Throwable) {
                // Connection lost or the request is gone; nothing else to do.
            }
        }
    }

    private function onElicitationRequested(array $data): void
    {
        $requestId = $data['requestId'] ?? null;
        $handler = $this->elicitationHandler;
        if ($handler === null || !is_string($requestId)) {
            return;
        }

        try {
            $string = fn (string $key): ?string => is_string($data[$key] ?? null) ? $data[$key] : null;
            $context = new ElicitationContext(
                sessionId: $this->sessionId,
                message: (string) ($data['message'] ?? ''),
                requestedSchema: is_array($data['requestedSchema'] ?? null) ? $data['requestedSchema'] : null,
                mode: $string('mode'),
                elicitationSource: $string('elicitationSource'),
                url: $string('url'),
                requestId: $requestId,
                meta: is_array($data['_meta'] ?? null) ? $data['_meta'] : null,
            );
            $result = self::elicitationResultToWire($handler($context));
            $this->connection->request('session.ui.handlePendingElicitation', [
                'sessionId' => $this->sessionId,
                'requestId' => $requestId,
                'result' => $result,
            ]);
        } catch (\Throwable) {
            // The handler failed: cancel so the request does not hang.
            try {
                $this->connection->request('session.ui.handlePendingElicitation', [
                    'sessionId' => $this->sessionId,
                    'requestId' => $requestId,
                    'result' => ['action' => 'cancel'],
                ]);
            } catch (\Throwable) {
                // Connection lost or the request is gone; nothing else to do.
            }
        }
    }

    /**
     * @return array<string,mixed>
     * @throws \UnexpectedValueException When the action is not accept, decline or cancel
     */
    private static function elicitationResultToWire(mixed $result): array
    {
        if ($result instanceof ElicitationResult) {
            [$action, $content, $meta] = [$result->action, $result->content, $result->meta];
        } elseif (is_array($result)) {
            [$action, $content, $meta] = [$result['action'] ?? null, $result['content'] ?? null, $result['_meta'] ?? ($result['meta'] ?? null)];
        } else {
            [$action, $content, $meta] = [null, null, null];
        }
        if (!in_array($action, ['accept', 'decline', 'cancel'], true)) {
            throw new \UnexpectedValueException('Elicitation handler must return an ElicitationResult with action accept, decline or cancel');
        }

        $wire = ['action' => $action];
        if ($content !== null) {
            $wire['content'] = is_array($content) ? (object) $content : $content;
        }
        if ($meta !== null) {
            $wire['_meta'] = is_array($meta) ? (object) $meta : $meta;
        }
        return $wire;
    }

    private function onCommandExecute(array $data): void
    {
        $requestId = $data['requestId'] ?? null;
        if (!is_string($requestId)) {
            return;
        }
        $commandName = (string) ($data['commandName'] ?? '');
        $handler = $this->commandHandlers[$commandName] ?? null;
        if ($handler === null) {
            $this->answerCommand($requestId, "Unknown command: {$commandName}");
            return;
        }

        try {
            $handler(new CommandContext(
                sessionId: $this->sessionId,
                command: (string) ($data['command'] ?? ''),
                commandName: $commandName,
                args: (string) ($data['args'] ?? ''),
            ));
        } catch (\Throwable $e) {
            if (!$this->disconnected) {
                $this->answerCommand($requestId, self::errorMessage($e));
            }
            return;
        }
        if (!$this->disconnected) {
            $this->answerCommand($requestId, null);
        }
    }

    private function answerCommand(string $requestId, ?string $error): void
    {
        $params = ['sessionId' => $this->sessionId, 'requestId' => $requestId];
        if ($error !== null) {
            $params['error'] = $error;
        }
        try {
            $this->connection->request('session.commands.handlePendingCommand', $params);
        } catch (\Throwable) {
            // Connection lost or the request is gone; nothing else to do.
        }
    }

    private function onMcpOauthRequired(array $data): void
    {
        $requestId = $data['requestId'] ?? null;
        if (!is_string($requestId)) {
            return;
        }
        $handler = $this->mcpAuthHandler;
        if ($handler === null) {
            fwrite(STDERR, "[CopilotSDK] Received MCP OAuth request without a registered MCP auth handler. "
                . "SessionId={$this->sessionId}, RequestId={$requestId}\n");
            return;
        }

        try {
            $request = McpAuthRequest::fromArray($data);
            $result = self::mcpAuthResultToWire($handler($request, ['sessionId' => $this->sessionId]), $request);
            $this->connection->request('session.mcp.oauth.handlePendingRequest', [
                'sessionId' => $this->sessionId,
                'requestId' => $requestId,
                'result' => $result,
            ]);
        } catch (\Throwable) {
            try {
                $this->connection->request('session.mcp.oauth.handlePendingRequest', [
                    'sessionId' => $this->sessionId,
                    'requestId' => $requestId,
                    'result' => ['kind' => 'cancelled'],
                ]);
            } catch (\Throwable) {
                // Connection lost or the request is gone; nothing else to do.
            }
        }
    }

    /**
     * Converts an MCP auth handler result into the `session.mcp.oauth.handlePendingRequest`
     * result: a non-empty token string, an array with `accessToken` (and optional `tokenType`
     * and `expiresIn`), ['kind' => 'cancelled'], or ['kind' => 'runtimeRefresh'] for a refresh
     * request that supports it. Anything else cancels.
     *
     * @return array<string,mixed>
     */
    private static function mcpAuthResultToWire(mixed $result, McpAuthRequest $request): array
    {
        if (is_string($result) && $result !== '') {
            return ['kind' => 'token', 'accessToken' => $result];
        }
        $result = is_array($result) ? $result : [];
        if (($result['kind'] ?? null) === 'cancelled') {
            return ['kind' => 'cancelled'];
        }
        $token = $result['accessToken'] ?? null;
        if (is_string($token) && $token !== '') {
            $wire = ['kind' => 'token', 'accessToken' => $token];
            if (isset($result['tokenType'])) {
                $wire['tokenType'] = $result['tokenType'];
            }
            if (isset($result['expiresIn'])) {
                $wire['expiresIn'] = $result['expiresIn'];
            }
            return $wire;
        }
        if (($result['kind'] ?? null) === 'runtimeRefresh' && $request->runtimeRefreshSupported) {
            return ['kind' => 'runtimeRefresh'];
        }
        return ['kind' => 'cancelled'];
    }
}
