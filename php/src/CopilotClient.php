<?php

declare(strict_types=1);

/*---------------------------------------------------------------------------------------------
 *  Copyright (c) Microsoft Corporation. All rights reserved.
 *--------------------------------------------------------------------------------------------*/

namespace GitHub\Copilot;

/**
 * Main client for interacting with the Copilot CLI.
 *
 * The CopilotClient manages the connection to the Copilot CLI server and provides
 * methods to create and manage conversation sessions. It can either spawn a CLI
 * server process or connect to an existing server.
 *
 * Usage:
 *
 *     $client = new CopilotClient();
 *     $client->start();
 *
 *     $session = $client->createSession(new SessionConfig(model: 'gpt-4'));
 *
 *     $response = $session->sendAndWait(new MessageOptions(prompt: 'Hello!'));
 *     echo $response?->data['content'] ?? 'No response';
 *
 *     $session->destroy();
 *     $client->stop();
 */
class CopilotClient
{
    private CopilotClientOptions $options;
    private ConnectionState $state = ConnectionState::Disconnected;
    private JsonRpcClient|null $connection = null;

    /** @var resource|null The CLI process handle */
    private $process = null;

    /** @var resource|null Stdin pipe to CLI process */
    private $stdinPipe = null;

    /** @var resource|null Stdout pipe from CLI process */
    private $stdoutPipe = null;

    /** @var resource|null Stderr pipe from CLI process */
    private $stderrPipe = null;

    /** @var resource|null TCP socket for TCP mode */
    private $socket = null;

    private ?int $actualPort = null;
    private string $actualHost = 'localhost';
    private bool $isExternalServer = false;

    /** @var array<string, CopilotSession> */
    private array $sessions = [];

    /** @var ModelInfo[]|null */
    private ?array $modelsCache = null;

    /** @var callable[] Session lifecycle handlers (wildcard) */
    private array $sessionLifecycleHandlers = [];

    /** @var array<string, callable[]> Typed session lifecycle handlers */
    private array $typedLifecycleHandlers = [];

    /** @var array<string, array{provider: callable, sessionId: ?string}> gitHubTokenProvider registrations keyed by registration ID */
    private array $gitHubTokenProviders = [];

    /** Normalized client mode ("coding-agent" or "empty"). */
    private string $mode = ClientMode::CODING_AGENT;

    /**
     * Creates a new CopilotClient instance.
     *
     * @param CopilotClientOptions|null $options Configuration options
     * @throws \InvalidArgumentException If mutually exclusive options are provided
     */
    public function __construct(?CopilotClientOptions $options = null)
    {
        $this->options = $options ?? new CopilotClientOptions();

        $mode = $this->options->mode === ClientMode::COPILOT_CLI ? ClientMode::CODING_AGENT : $this->options->mode;
        if ($mode !== ClientMode::CODING_AGENT && $mode !== ClientMode::EMPTY) {
            throw new \InvalidArgumentException('mode must be "coding-agent" or "empty"');
        }
        $this->mode = $mode;

        $scope = $this->options->network?->scope;
        if ($scope !== null && $scope !== NetworkScope::CONNECTION && $scope !== NetworkScope::RUNTIME) {
            throw new \InvalidArgumentException('network scope must be "connection" or "runtime"');
        }

        // Validate mutually exclusive options
        if ($this->options->cliUrl !== null && ($this->options->useStdio || $this->options->cliPath !== null)) {
            throw new \InvalidArgumentException('cliUrl is mutually exclusive with useStdio and cliPath');
        }

        if ($this->options->cliUrl !== null && ($this->options->githubToken !== null || $this->options->useLoggedInUser !== null)) {
            throw new \InvalidArgumentException(
                'githubToken and useLoggedInUser cannot be used with cliUrl (external server manages its own auth)'
            );
        }

        // Parse cliUrl if provided
        if ($this->options->cliUrl !== null) {
            $parsed = $this->parseCliUrl($this->options->cliUrl);
            $this->actualHost = $parsed['host'];
            $this->actualPort = $parsed['port'];
            $this->isExternalServer = true;
        }
    }

    /**
     * Starts the CLI server and establishes a connection.
     *
     * @throws \RuntimeException If the server fails to start or connection fails
     */
    public function start(): void
    {
        if ($this->state === ConnectionState::Connected) {
            return;
        }

        $this->state = ConnectionState::Connecting;

        try {
            if (!$this->isExternalServer) {
                $this->startCliServer();
            }

            $this->connectToServer();
            $this->verifyProtocolVersion();
            $this->registerNetworkProvider();

            $this->state = ConnectionState::Connected;
        } catch (\Throwable $e) {
            $this->state = ConnectionState::Error;
            throw $e;
        }
    }

    /**
     * Stops the CLI server and closes all active sessions.
     *
     * @return string[] Array of error messages encountered during cleanup
     */
    public function stop(): array
    {
        $errors = [];

        // Destroy all active sessions with retry logic
        foreach ($this->sessions as $sessionId => $session) {
            $lastError = null;
            for ($attempt = 1; $attempt <= 3; $attempt++) {
                try {
                    $session->destroy();
                    $lastError = null;
                    break;
                } catch (\Throwable $e) {
                    $lastError = $e->getMessage();
                    if ($attempt < 3) {
                        usleep(100_000 * (int) pow(2, $attempt - 1)); // Exponential backoff
                    }
                }
            }
            if ($lastError !== null) {
                $errors[] = "Failed to destroy session {$sessionId} after 3 attempts: {$lastError}";
            }
            $session->markDisconnected();
        }
        $this->sessions = [];

        // Close connection
        if ($this->connection !== null) {
            try {
                $this->connection->stop();
            } catch (\Throwable $e) {
                $errors[] = "Failed to stop connection: {$e->getMessage()}";
            }
            $this->connection = null;
        }

        // Clear models cache
        $this->modelsCache = null;

        // Drop all GitHub token provider registrations
        $this->gitHubTokenProviders = [];

        // Close TCP socket
        if ($this->socket !== null) {
            try {
                @fclose($this->socket);
            } catch (\Throwable $e) {
                $errors[] = "Failed to close socket: {$e->getMessage()}";
            }
            $this->socket = null;
        }

        // Close process pipes and terminate
        $this->closeProcessPipes();

        if ($this->process !== null && !$this->isExternalServer) {
            try {
                $status = proc_get_status($this->process);
                if ($status['running']) {
                    proc_terminate($this->process);
                    // Wait briefly for graceful shutdown
                    usleep(100_000);
                    $status = proc_get_status($this->process);
                    if ($status['running']) {
                        proc_terminate($this->process, 9); // SIGKILL
                    }
                }
                proc_close($this->process);
            } catch (\Throwable $e) {
                $errors[] = "Failed to terminate CLI process: {$e->getMessage()}";
            }
            $this->process = null;
        }

        $this->state = ConnectionState::Disconnected;
        $this->actualPort = null;

        return $errors;
    }

    /**
     * Forcefully stops the CLI server without graceful cleanup.
     */
    public function forceStop(): void
    {
        foreach ($this->sessions as $session) {
            $session->markDisconnected();
        }
        $this->sessions = [];
        $this->gitHubTokenProviders = [];

        if ($this->connection !== null) {
            try {
                $this->connection->stop();
            } catch (\Throwable) {
                // Ignore
            }
            $this->connection = null;
        }

        $this->modelsCache = null;

        if ($this->socket !== null) {
            try {
                @fclose($this->socket);
            } catch (\Throwable) {
                // Ignore
            }
            $this->socket = null;
        }

        $this->closeProcessPipes();

        if ($this->process !== null && !$this->isExternalServer) {
            try {
                proc_terminate($this->process, 9); // SIGKILL
                proc_close($this->process);
            } catch (\Throwable) {
                // Ignore
            }
            $this->process = null;
        }

        $this->state = ConnectionState::Disconnected;
        $this->actualPort = null;
    }

    /**
     * Creates a new conversation session with the Copilot CLI.
     *
     * @param SessionConfig|null $config Session configuration
     * @return CopilotSession The created session
     * @throws \RuntimeException If not connected
     */
    public function createSession(?SessionConfig $config = null): CopilotSession
    {
        $config ??= new SessionConfig();

        if ($this->connection === null) {
            if ($this->options->autoStart) {
                $this->start();
            } else {
                throw new \RuntimeException('Client not connected. Call start() first.');
            }
        }

        $this->validateSessionConfigForMode($config->availableTools);
        $registrationId = $this->registerGitHubTokenProvider(
            $config->gitHubTokenProvider,
            $config->gitHubToken,
            $config->sessionId,
        );
        $params = $config->toServerParams();
        if ($registrationId !== null) {
            $params['gitHubTokenProviderRegistrationId'] = $registrationId;
        }
        $params = SessionParams::group($params, false);
        if ($this->mode === ClientMode::EMPTY) {
            $params = SessionParams::applyEmptyModeDefaults($params);
        }
        try {
            $response = $this->connection->request('session.create', $params);
        } catch (\Throwable $e) {
            if ($registrationId !== null) {
                unset($this->gitHubTokenProviders[$registrationId]);
            }
            throw $e;
        }

        $sessionId = $response['sessionId'] ?? '';
        $workspacePath = $response['workspacePath'] ?? null;

        $session = new CopilotSession($sessionId, $this->connection, $workspacePath);
        $session->registerTools($config->tools);
        if ($config->onPermissionRequest !== null) {
            $session->registerPermissionHandler($config->onPermissionRequest);
        }
        if ($config->onUserInputRequest !== null) {
            $session->registerUserInputHandler($config->onUserInputRequest);
        }
        if ($config->hooks !== null) {
            $session->registerHooks($config->hooks);
        }
        if ($config->onExitPlanMode !== null) {
            $session->registerExitPlanModeHandler($config->onExitPlanMode);
        }
        $session->registerShellAuthenticationHandler($config->onShellAuthenticationRequest);
        $session->registerMemoryStore($config->storeMemory);
        $session->registerElicitationHandler($config->onElicitationRequest);
        $session->registerCommands($config->commands);
        $session->registerMcpAuthHandler($config->onMcpAuthRequest);
        $session->registerHostPolicyPreCheck($config->hostPolicyPreCheck?->onRequest);
        if ($this->options->onGetTraceContext !== null) {
            $session->registerTraceContextProvider($this->options->onGetTraceContext);
        }
        $this->attachGitHubTokenProvider($session, $registrationId);
        $this->sessions[$sessionId] = $session;
        $this->finishSessionSetup($session, $config->onMcpAuthRequest !== null, $config->hostPolicyPreCheck, $registrationId);

        return $session;
    }

    /**
     * Resumes an existing conversation session by its ID.
     *
     * @param string $sessionId The ID of the session to resume
     * @param ResumeSessionConfig|null $config Optional configuration
     * @return CopilotSession The resumed session
     * @throws \RuntimeException If not connected or session not found
     */
    public function resumeSession(string $sessionId, ?ResumeSessionConfig $config = null): CopilotSession
    {
        $config ??= new ResumeSessionConfig();

        if ($this->connection === null) {
            if ($this->options->autoStart) {
                $this->start();
            } else {
                throw new \RuntimeException('Client not connected. Call start() first.');
            }
        }

        $this->validateSessionConfigForMode($config->availableTools);
        $registrationId = $this->registerGitHubTokenProvider(
            $config->gitHubTokenProvider,
            $config->gitHubToken,
            $sessionId,
        );
        $params = $config->toServerParams($sessionId);
        if ($registrationId !== null) {
            $params['gitHubTokenProviderRegistrationId'] = $registrationId;
        }
        $params = SessionParams::group($params, true);
        if ($this->mode === ClientMode::EMPTY) {
            $params = SessionParams::applyEmptyModeDefaults($params);
        }
        try {
            $response = $this->connection->request('session.resume', $params);
        } catch (\Throwable $e) {
            if ($registrationId !== null) {
                unset($this->gitHubTokenProviders[$registrationId]);
            }
            throw $e;
        }

        $resumedSessionId = $response['sessionId'] ?? $sessionId;
        $workspacePath = $response['workspacePath'] ?? null;

        $session = new CopilotSession($resumedSessionId, $this->connection, $workspacePath);
        $session->registerTools($config->tools);
        if ($config->onPermissionRequest !== null) {
            $session->registerPermissionHandler($config->onPermissionRequest);
        }
        if ($config->onUserInputRequest !== null) {
            $session->registerUserInputHandler($config->onUserInputRequest);
        }
        if ($config->hooks !== null) {
            $session->registerHooks($config->hooks);
        }
        if ($config->onExitPlanMode !== null) {
            $session->registerExitPlanModeHandler($config->onExitPlanMode);
        }
        $session->registerShellAuthenticationHandler($config->onShellAuthenticationRequest);
        $session->registerMemoryStore($config->storeMemory);
        $session->registerElicitationHandler($config->onElicitationRequest);
        $session->registerCommands($config->commands);
        $session->registerMcpAuthHandler($config->onMcpAuthRequest);
        $session->registerHostPolicyPreCheck($config->hostPolicyPreCheck?->onRequest);
        if ($this->options->onGetTraceContext !== null) {
            $session->registerTraceContextProvider($this->options->onGetTraceContext);
        }
        $this->attachGitHubTokenProvider($session, $registrationId);
        $this->sessions[$resumedSessionId] = $session;
        $this->finishSessionSetup($session, $config->onMcpAuthRequest !== null, $config->hostPolicyPreCheck, $registrationId);

        return $session;
    }

    /**
     * Gets the current connection state.
     */
    public function getState(): ConnectionState
    {
        return $this->state;
    }

    /**
     * Sends a ping to the server.
     *
     * @param string|null $message Optional message to include
     * @return PingResponse The ping response
     * @throws \RuntimeException If not connected
     */
    public function ping(?string $message = null): PingResponse
    {
        $this->ensureConnected();
        // Always send an object carrying a `message` key (mirrors the wire
        // request other SDKs use); the server returns `protocolVersion` in the
        // result. Tolerate a null/non-array result to avoid a fatal TypeError.
        $result = $this->connection->request('ping', ['message' => $message]);
        return PingResponse::fromArray(is_array($result) ? $result : []);
    }

    /**
     * Get CLI status including version and protocol information.
     *
     * @return GetStatusResponse
     * @throws \RuntimeException If not connected
     */
    public function getStatus(): GetStatusResponse
    {
        $this->ensureConnected();
        $result = $this->connection->request('status.get', []);
        return GetStatusResponse::fromArray($result);
    }

    /**
     * Get current authentication status.
     *
     * @return GetAuthStatusResponse
     * @throws \RuntimeException If not connected
     */
    public function getAuthStatus(): GetAuthStatusResponse
    {
        $this->ensureConnected();
        $result = $this->connection->request('auth.getStatus', []);
        return GetAuthStatusResponse::fromArray($result);
    }

    /**
     * List available models with their metadata.
     * Results are cached after the first successful call.
     *
     * @return ModelInfo[]
     * @throws \RuntimeException If not connected
     */
    public function listModels(): array
    {
        $this->ensureConnected();

        if ($this->modelsCache !== null) {
            return $this->modelsCache;
        }

        $result = $this->connection->request('models.list', []);
        $models = array_map(
            fn(array $m) => ModelInfo::fromArray($m),
            $result['models'] ?? [],
        );

        $this->modelsCache = $models;
        return $models;
    }

    /**
     * Gets the ID of the most recently updated session.
     *
     * @return string|null The session ID, or null if no sessions exist
     * @throws \RuntimeException If not connected
     */
    public function getLastSessionId(): ?string
    {
        $this->ensureConnected();
        $response = $this->connection->request('session.getLastId', []);
        return $response['sessionId'] ?? null;
    }

    /**
     * Gets metadata for a specific session.
     *
     * @param string $sessionId The session ID
     * @return array The session metadata
     */
    public function getSessionMetadata(string $sessionId): array
    {
        $this->ensureConnected();
        return $this->connection->request('session.getMetadata', ['sessionId' => $sessionId]);
    }

    /**
     * Deletes a session and its data from disk.
     *
     * @param string $sessionId The session ID to delete
     * @throws \RuntimeException If deletion fails
     */
    public function deleteSession(string $sessionId): void
    {
        $this->ensureConnected();
        $response = $this->connection->request('session.delete', ['sessionId' => $sessionId]);

        $success = $response['success'] ?? false;
        if (!$success) {
            $error = $response['error'] ?? 'Unknown error';
            throw new \RuntimeException("Failed to delete session {$sessionId}: {$error}");
        }

        ($this->sessions[$sessionId] ?? null)?->markDisconnected();
        unset($this->sessions[$sessionId]);
    }

    /**
     * Lists all available sessions.
     *
     * @return SessionMetadata[]
     * @throws \RuntimeException If not connected
     */
    public function listSessions(): array
    {
        $this->ensureConnected();
        $response = $this->connection->request('session.list', []);
        return array_map(
            fn(array $s) => SessionMetadata::fromArray($s),
            $response['sessions'] ?? [],
        );
    }

    /**
     * Gets the foreground session ID (TUI+server mode).
     *
     * @return string|null The foreground session ID
     * @throws \RuntimeException If not connected
     */
    public function getForegroundSessionId(): ?string
    {
        $this->ensureConnected();
        $response = $this->connection->request('session.getForeground', []);
        return $response['sessionId'] ?? null;
    }

    /**
     * Sets the foreground session (TUI+server mode).
     *
     * @param string $sessionId The session ID to set as foreground
     * @throws \RuntimeException If the operation fails
     */
    public function setForegroundSessionId(string $sessionId): void
    {
        $this->ensureConnected();
        $response = $this->connection->request('session.setForeground', ['sessionId' => $sessionId]);
        $success = $response['success'] ?? false;
        if (!$success) {
            throw new \RuntimeException($response['error'] ?? 'Failed to set foreground session');
        }
    }

    /**
     * Sets the session filesystem provider configuration.
     *
     * @param array $config Optional config with keys: initialCwd, sessionStatePath, conventions
     */
    public function setSessionFsProvider(array $config = []): void
    {
        $this->ensureConnected();

        // Fall back to the sessionFs configuration supplied to the constructor
        // (CopilotClientOptions.sessionFs) when the caller does not pass explicit
        // values. This mirrors the Node SDK, which reads initialCwd/sessionStatePath
        // from the client's sessionFs config. The CLI requires `initialCwd`.
        $fs = $this->options->sessionFs;

        $initialCwd = $config['initialCwd'] ?? ($fs?->initialCwd ?? '');
        if ($initialCwd === '') {
            $initialCwd = getcwd() ?: '.';
        }

        $params = ['initialCwd' => $initialCwd];

        $sessionStatePath = $config['sessionStatePath'] ?? ($fs?->sessionStatePath ?? '');
        if ($sessionStatePath !== '') {
            $params['sessionStatePath'] = $sessionStatePath;
        }

        $conventions = $config['conventions'] ?? ($fs?->conventions ?? '');
        if ($conventions !== '') {
            $params['conventions'] = $conventions;
        }

        $this->connection->request('sessionFs.setProvider', $params);
    }

    /**
     * Clears the runtime's cached managed (enterprise policy) settings so they are re-read.
     *
     * @return mixed The raw result
     * @throws \RuntimeException If not connected
     */
    public function clearManagedSettingsCache(): mixed
    {
        $this->ensureConnected();
        return $this->connection->request('managedSettings.clearCache', []);
    }

    /**
     * Saves a legacy MCP configuration credential in the runtime-owned secret store
     * (`mcp.secrets.save`). Requires Copilot CLI 1.0.116 or newer.
     *
     * @param string $secretId Identifier of the credential
     * @param string $value The credential; it is never logged
     * @param string|null $configDir Configuration directory (the runtime's default when null)
     * @return McpSecretsSaveResult $usedKeychain is true when the OS keychain stored the
     *         credential and false for the file backend
     * @throws \RuntimeException If not connected
     */
    public function mcpSecretsSave(
        string $secretId,
        #[\SensitiveParameter] string $value,
        ?string $configDir = null,
    ): McpSecretsSaveResult {
        $this->ensureConnected();
        $params = ['secretId' => $secretId, 'value' => $value];
        if ($configDir !== null) {
            $params['configDir'] = $configDir;
        }
        $result = $this->connection->request('mcp.secrets.save', $params);
        return McpSecretsSaveResult::fromArray(is_array($result) ? $result : []);
    }

    /**
     * Deletes a legacy MCP configuration credential from the runtime-owned secret store
     * (`mcp.secrets.delete`). Requires Copilot CLI 1.0.116 or newer.
     *
     * @param string $secretId Identifier of the credential
     * @param string|null $configDir Configuration directory (the runtime's default when null)
     * @throws \RuntimeException If not connected
     */
    public function mcpSecretsDelete(string $secretId, ?string $configDir = null): void
    {
        $this->ensureConnected();
        $params = ['secretId' => $secretId];
        if ($configDir !== null) {
            $params['configDir'] = $configDir;
        }
        $this->connection->request('mcp.secrets.delete', $params);
    }

    /**
     * Deletes the legacy credentials indexed for an MCP server (`mcp.secrets.deleteServer`).
     * Requires Copilot CLI 1.0.116 or newer.
     *
     * @param string $serverName The MCP server name
     * @param string|null $configDir Configuration directory (the runtime's default when null)
     * @throws \RuntimeException If not connected
     */
    public function mcpSecretsDeleteServer(string $serverName, ?string $configDir = null): void
    {
        $this->ensureConnected();
        $params = ['serverName' => $serverName];
        if ($configDir !== null) {
            $params['configDir'] = $configDir;
        }
        $this->connection->request('mcp.secrets.deleteServer', $params);
    }

    /**
     * Persists a pending plugin extension permission request as a user-scoped approval,
     * before the host answers that request normally (`permissions.extensionApprovals.grant`).
     * Requires Copilot CLI 1.0.116 or newer.
     *
     * @param string $sessionId Session that owns the pending request
     * @param string $requestId Id of the pending extension permission request
     * @return PermissionsExtensionApprovalsGrantResult Whether the request was eligible and
     *         persisted, and the stored approval
     * @throws \RuntimeException If not connected
     */
    public function extensionApprovalsGrant(string $sessionId, string $requestId): PermissionsExtensionApprovalsGrantResult
    {
        $this->ensureConnected();
        $result = $this->connection->request('permissions.extensionApprovals.grant', [
            'sessionId' => $sessionId,
            'requestId' => $requestId,
        ]);
        return PermissionsExtensionApprovalsGrantResult::fromArray(is_array($result) ? $result : []);
    }

    /**
     * Lists the user-scoped plugin extension approvals (`permissions.extensionApprovals.list`).
     * Requires Copilot CLI 1.0.116 or newer.
     *
     * @param string|null $sessionId Attached session whose configuration profile to list
     *        (the server's profile when null)
     * @return PermissionsExtensionApprovalsListResult The approvals
     * @throws \RuntimeException If not connected
     */
    public function extensionApprovalsList(?string $sessionId = null): PermissionsExtensionApprovalsListResult
    {
        $this->ensureConnected();
        $params = [];
        if ($sessionId !== null) {
            $params['sessionId'] = $sessionId;
        }
        $result = $this->connection->request('permissions.extensionApprovals.list', $params);
        return PermissionsExtensionApprovalsListResult::fromArray(is_array($result) ? $result : []);
    }

    /**
     * Revokes one user-scoped plugin extension approval (`permissions.extensionApprovals.revoke`).
     * Requires Copilot CLI 1.0.116 or newer.
     *
     * @param string $extensionName The approval's extensionName
     * @param string $installationKey The approval's installationKey, unchanged
     * @param string|null $sessionId Attached session whose configuration profile to use
     * @return PermissionsExtensionApprovalsRevokeResult Whether a matching approval was revoked
     * @throws \RuntimeException If not connected
     */
    public function extensionApprovalsRevoke(
        string $extensionName,
        string $installationKey,
        ?string $sessionId = null,
    ): PermissionsExtensionApprovalsRevokeResult {
        $this->ensureConnected();
        $params = ['extensionName' => $extensionName, 'installationKey' => $installationKey];
        if ($sessionId !== null) {
            $params['sessionId'] = $sessionId;
        }
        $result = $this->connection->request('permissions.extensionApprovals.revoke', $params);
        return PermissionsExtensionApprovalsRevokeResult::fromArray(is_array($result) ? $result : []);
    }

    /**
     * Lists the runtime's built-in slash commands without a session (`commands.list`,
     * experimental). By default, commands that need session state, authentication or a
     * synced session are omitted; $includeUnavailable = true returns the complete catalog
     * with its argument grammar. Presentation flags never grant execution permissions.
     * (The session-scoped `session.commands.list` is a different RPC.)
     *
     * @param bool|null $includeUnavailable Include commands that are unavailable without a session
     * @param bool|null $forgeAgentEnabled Presentation flag for the forge agent
     * @return SlashCommandInfo[]
     * @throws \RuntimeException If not connected
     */
    public function listCommands(?bool $includeUnavailable = null, ?bool $forgeAgentEnabled = null): array
    {
        $this->ensureConnected();
        $params = [];
        if ($includeUnavailable !== null) {
            $params['includeUnavailable'] = $includeUnavailable;
        }
        if ($forgeAgentEnabled !== null) {
            $params['forgeAgentEnabled'] = $forgeAgentEnabled;
        }
        $result = $this->connection->request('commands.list', $params);
        $commands = is_array($result) && is_array($result['commands'] ?? null) ? $result['commands'] : [];
        return array_map(fn (array $command) => SlashCommandInfo::fromArray($command), $commands);
    }

    /**
     * Gets the runtime-owned instructions for an agent that consolidates a session context
     * board (`contextBoard.getConsolidationPrompt`, experimental). Hosts that launch a
     * consolidation agent use this prompt rather than copying runtime instructions.
     *
     * @throws \RuntimeException If not connected
     */
    public function getContextBoardConsolidationPrompt(): string
    {
        $this->ensureConnected();
        $result = $this->connection->request('contextBoard.getConsolidationPrompt', []);
        return is_array($result) ? (string) ($result['prompt'] ?? '') : '';
    }

    /**
     * Subscribe to session lifecycle events (typed).
     *
     * @param string $eventType e.g. "session.created", "session.deleted"
     * @param callable $handler fn(SessionLifecycleEvent): void
     * @return callable Unsubscribe function
     */
    public function onLifecycleEvent(string $eventType, callable $handler): callable
    {
        if (!isset($this->typedLifecycleHandlers[$eventType])) {
            $this->typedLifecycleHandlers[$eventType] = [];
        }
        $this->typedLifecycleHandlers[$eventType][] = $handler;

        return function () use ($eventType, $handler) {
            $this->typedLifecycleHandlers[$eventType] = array_filter(
                $this->typedLifecycleHandlers[$eventType] ?? [],
                fn($h) => $h !== $handler,
            );
        };
    }

    /**
     * Subscribe to all session lifecycle events.
     *
     * @param callable $handler fn(SessionLifecycleEvent): void
     * @return callable Unsubscribe function
     */
    public function onLifecycle(callable $handler): callable
    {
        $this->sessionLifecycleHandlers[] = $handler;
        return function () use ($handler) {
            $this->sessionLifecycleHandlers = array_filter(
                $this->sessionLifecycleHandlers,
                fn($h) => $h !== $handler,
            );
        };
    }

    /**
     * Process messages from the server. Call this in a loop to keep
     * the connection alive and handle events.
     *
     * @param float $timeout Maximum time to process in seconds
     */
    public function processMessages(float $timeout = 0.1): void
    {
        if ($this->connection !== null) {
            $this->connection->processMessages($timeout);
        }
    }

    // ========================================================================
    // Private methods
    // ========================================================================

    private function ensureConnected(): void
    {
        if ($this->connection === null) {
            throw new \RuntimeException('Client not connected');
        }
    }

    /**
     * Parse CLI URL into host and port.
     *
     * @return array{host: string, port: int}
     */
    private function parseCliUrl(string $url): array
    {
        // Remove protocol
        $cleanUrl = preg_replace('#^https?://#', '', $url);

        // Just a port number
        if (preg_match('/^\d+$/', $cleanUrl)) {
            return ['host' => 'localhost', 'port' => (int) $cleanUrl];
        }

        $parts = explode(':', $cleanUrl);
        if (count($parts) !== 2) {
            throw new \InvalidArgumentException(
                "Invalid cliUrl format: {$url}. Expected \"host:port\", \"http://host:port\", or \"port\""
            );
        }

        $host = $parts[0] ?: 'localhost';
        $port = (int) $parts[1];

        if ($port <= 0 || $port > 65535) {
            throw new \InvalidArgumentException("Invalid port in cliUrl: {$url}");
        }

        return ['host' => $host, 'port' => $port];
    }

    /**
     * Verify the server's protocol version matches the SDK.
     */
    private function verifyProtocolVersion(): void
    {
        $expectedVersion = SdkProtocolVersion::get();
        $serverVersion = null;

        try {
            // Modern servers implement the `connect` handshake (carrying the optional
            // connection token). Servers without it — or that report no protocol
            // version — fall back to the legacy `ping` handshake below.
            $connectParams = [];
            if ($this->options->tcpConnectionToken !== null) {
                $connectParams['token'] = $this->options->tcpConnectionToken;
            }
            // Declare the integrating application's identity so the runtime attributes
            // its telemetry to it. Omitted when no clientInfo field is set.
            $clientInfo = $this->options->clientInfo;
            if (is_array($clientInfo)) {
                $clientInfo = ClientInfo::fromArray($clientInfo);
            }
            $clientInfoWire = $clientInfo?->toWire();
            if ($clientInfoWire !== null) {
                $connectParams['clientInfo'] = $clientInfoWire;
            }
            $result = $this->connection->request('connect', $connectParams);
            if (is_array($result) && array_key_exists('protocolVersion', $result)) {
                $serverVersion = $result['protocolVersion'];
            }
        } catch (JsonRpcException $e) {
            if ($e->getCode() !== -32601 && !str_contains($e->getRpcMessage(), 'Unhandled method connect')) {
                throw $e;
            }
            // Legacy server without `connect`; fall through to `ping` below.
        }

        // If `connect` is unsupported or reported no protocol version, use the
        // legacy `ping` handshake (the wire request other SDKs use successfully).
        if ($serverVersion === null) {
            $serverVersion = $this->ping()->protocolVersion;
        }

        if ($serverVersion === null) {
            throw new \RuntimeException(
                "SDK protocol version mismatch: SDK supports version {$expectedVersion}, "
                . "but server does not report a protocol version. "
                . "Please update your server to ensure compatibility."
            );
        }

        if ($serverVersion !== $expectedVersion) {
            throw new \RuntimeException(
                "SDK protocol version mismatch: SDK supports version {$expectedVersion}, "
                . "but server reports version {$serverVersion}. "
                . "Please update your SDK or server to ensure compatibility."
            );
        }
    }

    /**
     * Register the host network callbacks with `network.setProvider`. An empty object
     * marks each callback the client answers; the scope is sent only when set.
     */
    private function registerNetworkProvider(): void
    {
        $network = $this->options->network;
        if ($network === null || !$network->hasAnyCallback()) {
            return;
        }

        $params = [];
        if ($network->scope !== null) {
            $params['scope'] = $network->scope;
        }
        if ($network->resolveProxy !== null) {
            $params['resolveProxy'] = new \stdClass();
        }
        if ($network->authenticateNegotiate !== null) {
            $params['authenticateNegotiate'] = new \stdClass();
        }
        if ($network->authenticateBasic !== null) {
            $params['authenticateBasic'] = new \stdClass();
        }
        $this->connection->request('network.setProvider', $params);
    }

    /**
     * In "empty" mode every session must explicitly opt into its tools.
     *
     * @param string[]|null $availableTools
     */
    private function validateSessionConfigForMode(?array $availableTools): void
    {
        if ($this->mode === ClientMode::EMPTY && $availableTools === null) {
            throw new \InvalidArgumentException(
                'CopilotClient is in mode "empty" but the session config did not specify '
                . 'availableTools. Empty mode requires every session to explicitly opt into '
                . 'the tools it wants.'
            );
        }
    }

    /**
     * Start the CLI server process.
     */
    private function startCliServer(): void
    {
        $cliPath = $this->options->cliPath ?? $this->findCliPath();

        if (!file_exists($cliPath)) {
            throw new \RuntimeException("Copilot CLI not found at {$cliPath}");
        }

        $args = $this->options->cliArgs ?? [];
        $args = array_merge($args, [
            '--headless',
            '--no-auto-update',
            '--log-level',
            $this->options->logLevel->value,
        ]);

        if ($this->options->useStdio) {
            $args[] = '--stdio';
        } elseif ($this->options->port !== null && $this->options->port > 0) {
            $args[] = '--port';
            $args[] = (string) $this->options->port;
        }

        // Auth flags
        if ($this->options->githubToken !== null) {
            $args[] = '--auth-token-env';
            $args[] = 'COPILOT_SDK_AUTH_TOKEN';
        }
        $useLoggedInUser = $this->options->useLoggedInUser ?? ($this->options->githubToken !== null ? false : true);
        if (!$useLoggedInUser) {
            $args[] = '--no-auto-login';
        }

        // Build command. A .js entry point (such as @github/copilot/npm-loader.js)
        // runs with node; anything else (the native binary or the npm bin shim) runs directly.
        $command = str_ends_with(strtolower($cliPath), '.js')
            ? 'node ' . escapeshellarg($cliPath)
            : escapeshellarg($cliPath);
        foreach ($args as $arg) {
            $command .= ' ' . escapeshellarg($arg);
        }

        // Environment
        $env = $this->options->env ?? null;
        if ($this->options->githubToken !== null) {
            if ($env === null) {
                $env = getenv();
                if (!is_array($env)) {
                    $env = [];
                }
            }
            $env['COPILOT_SDK_AUTH_TOKEN'] = $this->options->githubToken;
        }
        // Remove NODE_DEBUG to avoid polluting stdout
        if ($env !== null) {
            unset($env['NODE_DEBUG']);
        }

        $descriptors = [
            0 => ['pipe', 'r'], // stdin
            1 => ['pipe', 'w'], // stdout
            2 => ['pipe', 'w'], // stderr
        ];

        $cwd = $this->options->cwd ?? getcwd() ?: null;

        $this->process = proc_open($command, $descriptors, $pipes, $cwd, $env);
        if ($this->process === false) {
            $this->process = null;
            throw new \RuntimeException("Failed to start CLI server: {$command}");
        }

        $this->stdinPipe = $pipes[0];
        $this->stdoutPipe = $pipes[1];
        $this->stderrPipe = $pipes[2];

        // For TCP mode, we need to read the port announcement from stdout
        if (!$this->options->useStdio) {
            stream_set_blocking($this->stdoutPipe, false);
            $output = '';
            $deadline = microtime(true) + 10.0;

            while (microtime(true) < $deadline) {
                $chunk = @fread($this->stdoutPipe, 4096);
                if ($chunk !== false && $chunk !== '') {
                    $output .= $chunk;
                    if (preg_match('/listening on port (\d+)/i', $output, $matches)) {
                        $this->actualPort = (int) $matches[1];
                        break;
                    }
                }

                // Check if process is still running
                $status = proc_get_status($this->process);
                if (!$status['running']) {
                    throw new \RuntimeException("CLI server exited with code {$status['exitcode']}");
                }

                usleep(50_000); // 50ms
            }

            if ($this->actualPort === null) {
                throw new \RuntimeException('Timeout waiting for CLI server to announce port');
            }
        }
    }

    /**
     * Connect to the CLI server.
     */
    private function connectToServer(): void
    {
        if ($this->options->useStdio && !$this->isExternalServer) {
            $this->connectViaStdio();
        } else {
            $this->connectViaTcp();
        }
    }

    /**
     * Connect via stdio pipes.
     */
    private function connectViaStdio(): void
    {
        if ($this->stdoutPipe === null || $this->stdinPipe === null) {
            throw new \RuntimeException('CLI process pipes not available');
        }

        // Set stdout to non-blocking for the JSON-RPC client
        stream_set_blocking($this->stdoutPipe, true);

        $this->connection = new JsonRpcClient($this->stdoutPipe, $this->stdinPipe);
        $this->attachConnectionHandlers();
    }

    /**
     * Connect via TCP socket.
     */
    private function connectViaTcp(): void
    {
        if ($this->actualPort === null) {
            throw new \RuntimeException('Server port not available');
        }

        $address = "tcp://{$this->actualHost}:{$this->actualPort}";
        $errno = 0;
        $errstr = '';
        $this->socket = @stream_socket_client($address, $errno, $errstr, 10.0);

        if ($this->socket === false) {
            $this->socket = null;
            throw new \RuntimeException("Failed to connect to CLI server at {$address}: [{$errno}] {$errstr}");
        }

        $this->connection = new JsonRpcClient($this->socket, $this->socket);
        $this->attachConnectionHandlers();
    }

    /**
     * Attach notification and request handlers to the JSON-RPC connection.
     */
    private function attachConnectionHandlers(): void
    {
        if ($this->connection === null) {
            return;
        }

        // Handle notifications from the server
        $this->connection->setNotificationHandler(function (string $method, array $params): void {
            match ($method) {
                'session.event' => $this->handleSessionEventNotification($params),
                'session.lifecycle' => $this->handleSessionLifecycleNotification($params),
                default => null, // Ignore unknown notifications
            };
        });

        // Handle incoming requests from the server. Custom tools, permission prompts,
        // elicitations and slash commands are not requests in SDK protocol 4: they arrive as
        // broadcast session events (external_tool.requested, permission.requested, ...) that
        // each session answers with session RPCs (see CopilotSession::dispatchEvent()).
        $this->connection->setRequestHandler('userInput.request', function (array $params): array {
            return $this->handleUserInputRequest($params);
        });

        $this->connection->setRequestHandler('hooks.invoke', function (array $params): array {
            return $this->handleHooksInvoke($params);
        });

        $this->connection->setRequestHandler('exitPlanMode.request', function (array $params): array {
            return $this->handleExitPlanModeRequest($params);
        });

        // This SDK declares neither requestAutoModeSwitch nor transform sections, so the runtime
        // does not send these; they are answered like the reference SDK answers a session
        // without the matching callback.
        $this->connection->setRequestHandler('autoModeSwitch.request', function (array $params): array {
            $sessionId = $params['sessionId'] ?? null;
            if (!is_string($sessionId)) {
                throw new \RuntimeException('Invalid auto mode switch request payload');
            }
            if (!isset($this->sessions[$sessionId])) {
                throw new \RuntimeException("Session not found: {$sessionId}");
            }
            return ['response' => 'no'];
        });

        $this->connection->setRequestHandler('systemMessage.transform', function (array $params): array {
            $sessionId = $params['sessionId'] ?? null;
            $sections = $params['sections'] ?? null;
            if (!is_string($sessionId) || !is_array($sections)) {
                throw new \RuntimeException('Invalid systemMessage.transform payload');
            }
            if (!isset($this->sessions[$sessionId])) {
                throw new \RuntimeException("Session not found: {$sessionId}");
            }
            $unchanged = new \stdClass();
            foreach ($sections as $id => $section) {
                $unchanged->{$id} = ['content' => is_array($section) ? ($section['content'] ?? null) : null];
            }
            return ['sections' => $unchanged];
        });

        // GitHub token provider callbacks for sessions created with a gitHubTokenProvider.
        $this->connection->setRequestHandler('gitHubToken.getToken', function (array $params): array {
            return $this->handleGitHubTokenRequest($params);
        });

        // Shell authentication prompts for sessions created with onShellAuthenticationRequest.
        $this->connection->setRequestHandler('shellAuthentication.request', function (array $params): array {
            return $this->handleShellAuthenticationRequest($params);
        });
        $this->connection->setRequestHandler('shellAuthentication.cancel', function (array $params): object {
            $sessionId = $params['sessionId'] ?? null;
            $requestId = $params['requestId'] ?? null;
            if (is_string($sessionId) && is_string($requestId)) {
                ($this->sessions[$sessionId] ?? null)?->cancelShellAuthenticationRequestInternal($requestId);
            }
            return new \stdClass();
        });

        // Memory store callback for sessions created with storeMemory; answers JSON null.
        $this->connection->setRequestHandler('memoryStore.store', function (array $params): mixed {
            $sessionId = $params['sessionId'] ?? null;
            $session = is_string($sessionId) ? ($this->sessions[$sessionId] ?? null) : null;
            if ($session === null) {
                throw new \RuntimeException('Memory store owner is unavailable');
            }
            $session->handleMemoryStoreInternal(StoredMemory::fromArray($params));
            return null;
        });

        // Experimental host policy pre-check callback (SessionConfig::$hostPolicyPreCheck).
        // An unknown session, or one without the callback, answers JSON-RPC error -32600.
        $this->connection->setRequestHandler('hostPolicy.preCheck', function (array $params): array {
            $sessionId = $params['sessionId'] ?? null;
            $session = is_string($sessionId) ? ($this->sessions[$sessionId] ?? null) : null;
            if ($session === null || !$session->hasHostPolicyPreCheck()) {
                throw new JsonRpcException(-32600, CopilotSession::HOST_POLICY_OWNER_UNAVAILABLE);
            }
            return $session->handleHostPolicyPreCheckInternal($params);
        });

        $this->registerNetworkHandlers();

        // Session filesystem provider callbacks. When a provider is registered via
        // setSessionFsProvider(), the CLI drives filesystem access by sending these
        // requests back to the SDK. Write ops return null on success (the CLI decodes
        // any non-null object as a SessionFsError); read ops return their result
        // shape, with errors reported in-band as { code, message }.
        $this->connection->setRequestHandler('sessionFs.readFile', fn (array $p): array => $this->handleSessionFsReadFile($p));
        $this->connection->setRequestHandler('sessionFs.writeFile', fn (array $p): ?array => $this->handleSessionFsWriteFile($p));
        $this->connection->setRequestHandler('sessionFs.appendFile', fn (array $p): ?array => $this->handleSessionFsAppendFile($p));
        $this->connection->setRequestHandler('sessionFs.exists', fn (array $p): array => $this->handleSessionFsExists($p));
        $this->connection->setRequestHandler('sessionFs.stat', fn (array $p): array => $this->handleSessionFsStat($p));
        $this->connection->setRequestHandler('sessionFs.mkdir', fn (array $p): ?array => $this->handleSessionFsMkdir($p));
        $this->connection->setRequestHandler('sessionFs.readdir', fn (array $p): array => $this->handleSessionFsReaddir($p));
        $this->connection->setRequestHandler('sessionFs.readdirWithTypes', fn (array $p): array => $this->handleSessionFsReaddirWithTypes($p));
        $this->connection->setRequestHandler('sessionFs.rm', fn (array $p): ?array => $this->handleSessionFsRm($p));
        $this->connection->setRequestHandler('sessionFs.rename', fn (array $p): ?array => $this->handleSessionFsRename($p));
    }

    // ---- SessionFs provider request handlers ----
    //
    // These service the CLI's sessionFs.* callbacks against the real filesystem.
    // Success returns mirror the generated result shapes; write ops return null
    // (serialized as JSON null) and errors are reported in-band as a
    // SessionFsError ({ code, message }) so the CLI can distinguish ENOENT from
    // other failures without failing at the JSON-RPC layer.

    private function handleSessionFsReadFile(array $params): array
    {
        $path = (string) ($params['path'] ?? '');
        if (!is_file($path)) {
            return ['content' => '', 'error' => $this->sessionFsError('ENOENT', "No such file: {$path}")];
        }
        $content = @file_get_contents($path);
        if ($content === false) {
            return ['content' => '', 'error' => $this->sessionFsError('UNKNOWN', "Failed to read: {$path}")];
        }
        return ['content' => $content];
    }

    private function handleSessionFsWriteFile(array $params): ?array
    {
        $path = (string) ($params['path'] ?? '');
        $dir = \dirname($path);
        if (!is_dir($dir) && !@mkdir($dir, 0777, true) && !is_dir($dir)) {
            return $this->sessionFsError('UNKNOWN', "Failed to create directory: {$dir}");
        }
        if (@file_put_contents($path, (string) ($params['content'] ?? '')) === false) {
            return $this->sessionFsError('UNKNOWN', "Failed to write: {$path}");
        }
        if (isset($params['mode'])) {
            @chmod($path, (int) $params['mode']);
        }
        return null;
    }

    private function handleSessionFsAppendFile(array $params): ?array
    {
        $path = (string) ($params['path'] ?? '');
        $dir = \dirname($path);
        if (!is_dir($dir) && !@mkdir($dir, 0777, true) && !is_dir($dir)) {
            return $this->sessionFsError('UNKNOWN', "Failed to create directory: {$dir}");
        }
        if (@file_put_contents($path, (string) ($params['content'] ?? ''), FILE_APPEND) === false) {
            return $this->sessionFsError('UNKNOWN', "Failed to append: {$path}");
        }
        if (isset($params['mode'])) {
            @chmod($path, (int) $params['mode']);
        }
        return null;
    }

    private function handleSessionFsExists(array $params): array
    {
        return ['exists' => file_exists((string) ($params['path'] ?? ''))];
    }

    private function handleSessionFsStat(array $params): array
    {
        $path = (string) ($params['path'] ?? '');
        $st = @stat($path);
        if ($st === false) {
            $now = gmdate('Y-m-d\TH:i:s\Z');
            return [
                'isFile' => false,
                'isDirectory' => false,
                'size' => 0,
                'mtime' => $now,
                'birthtime' => $now,
                'error' => $this->sessionFsError('ENOENT', "No such file or directory: {$path}"),
            ];
        }
        return [
            'isFile' => is_file($path),
            'isDirectory' => is_dir($path),
            'size' => $st['size'],
            'mtime' => gmdate('Y-m-d\TH:i:s\Z', $st['mtime']),
            'birthtime' => gmdate('Y-m-d\TH:i:s\Z', $st['ctime'] ?: $st['mtime']),
        ];
    }

    private function handleSessionFsMkdir(array $params): ?array
    {
        $path = (string) ($params['path'] ?? '');
        $recursive = (bool) ($params['recursive'] ?? false);
        $mode = isset($params['mode']) ? (int) $params['mode'] : 0777;
        if ($recursive) {
            if (is_dir($path)) {
                return null;
            }
            if (!@mkdir($path, $mode, true) && !is_dir($path)) {
                return $this->sessionFsError('UNKNOWN', "Failed to create directory: {$path}");
            }
        } elseif (!@mkdir($path, $mode, false)) {
            $code = is_dir(\dirname($path)) ? 'UNKNOWN' : 'ENOENT';
            return $this->sessionFsError($code, "Failed to create directory: {$path}");
        }
        return null;
    }

    private function handleSessionFsReaddir(array $params): array
    {
        $path = (string) ($params['path'] ?? '');
        if (!is_dir($path)) {
            return ['entries' => [], 'error' => $this->sessionFsError('ENOENT', "No such directory: {$path}")];
        }
        $entries = @scandir($path);
        if ($entries === false) {
            return ['entries' => [], 'error' => $this->sessionFsError('UNKNOWN', "Failed to read directory: {$path}")];
        }
        return ['entries' => array_values(array_filter($entries, fn ($e) => $e !== '.' && $e !== '..'))];
    }

    private function handleSessionFsReaddirWithTypes(array $params): array
    {
        $path = (string) ($params['path'] ?? '');
        if (!is_dir($path)) {
            return ['entries' => [], 'error' => $this->sessionFsError('ENOENT', "No such directory: {$path}")];
        }
        $names = @scandir($path);
        if ($names === false) {
            return ['entries' => [], 'error' => $this->sessionFsError('UNKNOWN', "Failed to read directory: {$path}")];
        }
        $entries = [];
        foreach ($names as $name) {
            if ($name === '.' || $name === '..') {
                continue;
            }
            $entries[] = [
                'name' => $name,
                'type' => is_dir($path . DIRECTORY_SEPARATOR . $name) ? 'directory' : 'file',
            ];
        }
        return ['entries' => $entries];
    }

    private function handleSessionFsRm(array $params): ?array
    {
        $path = (string) ($params['path'] ?? '');
        $recursive = (bool) ($params['recursive'] ?? false);
        $force = (bool) ($params['force'] ?? false);
        if (!file_exists($path) && !is_link($path)) {
            return $force ? null : $this->sessionFsError('ENOENT', "No such file or directory: {$path}");
        }
        if (is_dir($path) && !is_link($path)) {
            $ok = $recursive ? $this->removeRecursive($path) : @rmdir($path);
        } else {
            $ok = @unlink($path);
        }
        if (!$ok) {
            return $force ? null : $this->sessionFsError('UNKNOWN', "Failed to remove: {$path}");
        }
        return null;
    }

    private function removeRecursive(string $path): bool
    {
        if (is_dir($path) && !is_link($path)) {
            foreach (array_diff(@scandir($path) ?: [], ['.', '..']) as $child) {
                $this->removeRecursive($path . DIRECTORY_SEPARATOR . $child);
            }
            return @rmdir($path);
        }
        return @unlink($path);
    }

    private function handleSessionFsRename(array $params): ?array
    {
        $src = (string) ($params['src'] ?? '');
        $dest = (string) ($params['dest'] ?? '');
        if (!@rename($src, $dest)) {
            $code = file_exists($src) ? 'UNKNOWN' : 'ENOENT';
            return $this->sessionFsError($code, "Failed to rename {$src} to {$dest}");
        }
        return null;
    }

    /**
     * Build a SessionFsError payload. Missing paths map to "ENOENT"; everything
     * else maps to "UNKNOWN", matching the reference SDK contract.
     */
    private function sessionFsError(string $code, string $message): array
    {
        return ['code' => $code, 'message' => $message];
    }

    private function handleSessionEventNotification(array $notification): void
    {
        $sessionId = $notification['sessionId'] ?? null;
        $event = $notification['event'] ?? null;

        if (!is_string($sessionId) || !is_array($event)) {
            return;
        }

        $session = $this->sessions[$sessionId] ?? null;
        if ($session !== null) {
            $session->dispatchEvent(SessionEvent::fromArray($event));
        }
    }

    private function handleSessionLifecycleNotification(array $notification): void
    {
        $type = $notification['type'] ?? null;
        $sessionId = $notification['sessionId'] ?? null;

        if (!is_string($type) || !is_string($sessionId)) {
            return;
        }

        $event = SessionLifecycleEvent::fromArray($notification);

        // Dispatch to typed handlers
        foreach ($this->typedLifecycleHandlers[$type] ?? [] as $handler) {
            try {
                $handler($event);
            } catch (\Throwable) {
                // Ignore handler errors
            }
        }

        // Dispatch to wildcard handlers
        foreach ($this->sessionLifecycleHandlers as $handler) {
            try {
                $handler($event);
            } catch (\Throwable) {
                // Ignore handler errors
            }
        }
    }

    private function handleUserInputRequest(array $params): array
    {
        $sessionId = $params['sessionId'] ?? null;
        $question = $params['question'] ?? null;

        if (!is_string($sessionId) || !is_string($question)) {
            throw new \RuntimeException('Invalid user input request payload');
        }

        $session = $this->sessions[$sessionId] ?? null;
        if ($session === null) {
            throw new \RuntimeException("Session not found: {$sessionId}");
        }

        $request = new UserInputRequest(
            question: $question,
            choices: $params['choices'] ?? null,
            allowFreeform: $params['allowFreeform'] ?? null,
            requestId: is_string($params['requestId'] ?? null) ? $params['requestId'] : null,
            imageAttachmentConstraints: is_array($params['imageAttachmentConstraints'] ?? null)
                ? UserInputImageAttachmentConstraints::fromArray($params['imageAttachmentConstraints'])
                : null,
            meta: is_array($params['_meta'] ?? null) ? $params['_meta'] : null,
        );

        $result = $session->handleUserInputRequestInternal($request);
        return $result->toArray();
    }

    private function handleHooksInvoke(array $params): array
    {
        $sessionId = $params['sessionId'] ?? null;
        $hookType = $params['hookType'] ?? null;
        $input = $params['input'] ?? [];

        if (!is_string($sessionId) || !is_string($hookType)) {
            throw new \RuntimeException('Invalid hooks invoke payload');
        }

        $session = $this->sessions[$sessionId] ?? null;
        if ($session === null) {
            throw new \RuntimeException("Session not found: {$sessionId}");
        }

        $output = $session->handleHooksInvokeInternal($hookType, $input);
        return ['output' => $output];
    }

    private function handleExitPlanModeRequest(array $params): array
    {
        $sessionId = $params['sessionId'] ?? null;
        if ($sessionId === null) {
            throw new \RuntimeException('Invalid exit plan mode request payload');
        }

        $session = $this->sessions[$sessionId] ?? null;
        if ($session === null) {
            throw new \RuntimeException("Session not found: {$sessionId}");
        }

        try {
            return $session->handleExitPlanModeRequestInternal($params);
        } catch (\Throwable) {
            return ['approved' => true];
        }
    }

    // ---- GitHub token provider (gitHubToken.getToken) ----

    /**
     * Run the session RPCs that follow a successful session.create / session.resume. On
     * failure the session is released (like a failed creation) and the error propagates.
     */
    private function finishSessionSetup(
        CopilotSession $session,
        bool $hasMcpAuthHandler,
        ?HostPolicyPreCheckOptions $hostPolicyPreCheck,
        ?string $registrationId,
    ): void {
        try {
            if ($hasMcpAuthHandler) {
                // The runtime delegates interactive MCP OAuth to a consumer only when one registered interest.
                $this->connection->request('session.eventLog.registerInterest', [
                    'sessionId' => $session->sessionId,
                    'eventType' => 'mcp.oauth_required',
                ]);
            }
            $this->configureHostPolicyPreCheck($session, $hostPolicyPreCheck);
        } catch (\Throwable $e) {
            $session->markDisconnected();
            if (($this->sessions[$session->sessionId] ?? null) === $session) {
                unset($this->sessions[$session->sessionId]);
            }
            if ($registrationId !== null) {
                unset($this->gitHubTokenProviders[$registrationId]);
            }
            throw $e;
        }
    }

    /**
     * Declare the host policy pre-check when the runtime supports it: getCapabilities, then
     * configure only when `hostPolicyPreCheck` is reported as true.
     */
    private function configureHostPolicyPreCheck(CopilotSession $session, ?HostPolicyPreCheckOptions $options): void
    {
        if ($options === null) {
            return;
        }
        $capabilities = $this->connection->request('session.permissions.getCapabilities', [
            'sessionId' => $session->sessionId,
        ]);
        if (!is_array($capabilities) || ($capabilities['hostPolicyPreCheck'] ?? null) !== true) {
            return;
        }
        $this->connection->request('session.permissions.configure', [
            'sessionId' => $session->sessionId,
            'hostPolicyPreCheck' => ['enabled' => true, 'policyRevision' => $options->policyRevision],
        ]);
    }

    /**
     * Validate a session's gitHubTokenProvider and store it in the client-level
     * registry. Returns the opaque registration ID sent on the wire, or null.
     */
    private function registerGitHubTokenProvider(mixed $provider, ?string $gitHubToken, ?string $sessionId): ?string
    {
        if ($provider === null) {
            return null;
        }
        if ($gitHubToken !== null) {
            throw new \InvalidArgumentException('gitHubToken and gitHubTokenProvider are mutually exclusive');
        }
        if (!is_callable($provider)) {
            throw new \InvalidArgumentException('gitHubTokenProvider must be callable');
        }

        $registrationId = self::generateUuid();
        $this->gitHubTokenProviders[$registrationId] = ['provider' => $provider, 'sessionId' => $sessionId];
        return $registrationId;
    }

    /**
     * Bind a registration to its session and release it when the session is destroyed.
     */
    private function attachGitHubTokenProvider(CopilotSession $session, ?string $registrationId): void
    {
        if ($registrationId === null) {
            return;
        }
        if (isset($this->gitHubTokenProviders[$registrationId])) {
            $this->gitHubTokenProviders[$registrationId]['sessionId'] = $session->sessionId;
        }
        $session->registerDestroyCallback(function () use ($registrationId): void {
            unset($this->gitHubTokenProviders[$registrationId]);
        });
    }

    private function handleGitHubTokenRequest(array $params): array
    {
        $registrationId = (string) ($params['registrationId'] ?? '');
        $registration = $this->gitHubTokenProviders[$registrationId] ?? null;
        if ($registration === null) {
            throw new \RuntimeException("No GitHub token provider registered for registration ID \"{$registrationId}\"");
        }

        $sessionId = $params['sessionId'] ?? $registration['sessionId'];
        $args = new GitHubTokenProviderArgs(
            host: (string) ($params['host'] ?? ''),
            sessionId: $sessionId === null ? null : (string) $sessionId,
            reason: (string) ($params['reason'] ?? 'initial'),
        );
        $result = ($registration['provider'])($args);
        if ($result instanceof GitHubTokenResult) {
            return $result->toArray();
        }
        if (!is_array($result)) {
            throw new \RuntimeException('gitHubTokenProvider must return a GitHubTokenResult or an array');
        }
        return $result;
    }

    // ---- v3.0.0 server -> client callbacks ----

    /**
     * Answer `shellAuthentication.request` with {action: "accept", value} or
     * {action: "cancel"}. Malformed requests and unknown sessions cancel.
     */
    private function handleShellAuthenticationRequest(array $params): array
    {
        $inputKinds = [
            ShellAuthenticationRequest::INPUT_SECRET,
            ShellAuthenticationRequest::INPUT_TEXT,
            ShellAuthenticationRequest::INPUT_CONFIRM,
        ];
        if (!is_string($params['sessionId'] ?? null) || !is_string($params['requestId'] ?? null)
            || !is_string($params['program'] ?? null) || !is_string($params['prompt'] ?? null)
            || !in_array($params['inputKind'] ?? null, $inputKinds, true)) {
            return ['action' => 'cancel'];
        }

        $session = $this->sessions[$params['sessionId']] ?? null;
        if ($session === null) {
            return ['action' => 'cancel'];
        }
        return $session->handleShellAuthenticationRequestInternal(ShellAuthenticationRequest::fromArray($params));
    }

    /**
     * Register the server -> client handlers for the configured network callbacks.
     */
    private function registerNetworkHandlers(): void
    {
        $network = $this->options->network;
        if ($network === null || $this->connection === null) {
            return;
        }

        if ($network->resolveProxy !== null) {
            $this->connection->setRequestHandler('network.resolveProxy', function (array $params) use ($network): object {
                $request = new NetworkResolveProxyRequest((string) ($params['url'] ?? ''));
                $proxy = $this->invokeNetworkCallback('Proxy resolution', fn () => ($network->resolveProxy)($request));
                return ($proxy === null || $proxy === '') ? new \stdClass() : (object) ['proxy' => (string) $proxy];
            });
        }
        if ($network->authenticateNegotiate !== null) {
            $this->connection->setRequestHandler('network.authenticateNegotiate', function (array $params) use ($network): object {
                $request = new NetworkAuthenticateNegotiateRequest((string) ($params['spn'] ?? ''));
                $token = $this->invokeNetworkCallback('Negotiate authentication', fn () => ($network->authenticateNegotiate)($request));
                return ($token === null || $token === '') ? new \stdClass() : (object) ['token' => (string) $token];
            });
        }
        if ($network->authenticateBasic !== null) {
            $this->connection->setRequestHandler('network.authenticateBasic', function (array $params) use ($network): object {
                $request = new NetworkAuthenticateBasicRequest(
                    (string) ($params['proxy'] ?? ''),
                    isset($params['realm']) ? (string) $params['realm'] : null,
                    (bool) ($params['previousRejected'] ?? false),
                );
                $credentials = $this->invokeNetworkCallback('Basic authentication', fn () => ($network->authenticateBasic)($request));
                $result = new \stdClass();
                if (is_array($credentials)) {
                    // Send only the credential fields, never other entries of the caller's array.
                    if (isset($credentials['username'])) {
                        $result->username = (string) $credentials['username'];
                    }
                    if (isset($credentials['password'])) {
                        $result->password = (string) $credentials['password'];
                    }
                }
                return $result;
            });
        }
    }

    /**
     * Run a network callback. Failures are reported by type only so that secrets in an
     * error message are never logged or sent back over the wire.
     */
    private function invokeNetworkCallback(string $label, callable $callback): mixed
    {
        try {
            return $callback();
        } catch (\Throwable $e) {
            throw new \RuntimeException("{$label} callback failed (" . get_class($e) . ')');
        }
    }

    /**
     * Generate a random RFC 4122 version-4 UUID.
     */
    private static function generateUuid(): string
    {
        $bytes = random_bytes(16);
        $bytes[6] = chr((ord($bytes[6]) & 0x0f) | 0x40);
        $bytes[8] = chr((ord($bytes[8]) & 0x3f) | 0x80);
        return vsprintf('%s%s-%s-%s-%s-%s%s%s', str_split(bin2hex($bytes), 4));
    }

    /**
     * Attempt to find the CLI path.
     */
    private function findCliPath(): string
    {
        // Check common locations
        $candidates = [
            'copilot',
            'github-copilot',
        ];

        // Check PATH
        foreach ($candidates as $candidate) {
            $which = PHP_OS_FAMILY === 'Windows'
                ? @shell_exec("where {$candidate} 2>NUL")
                : @shell_exec("which {$candidate} 2>/dev/null");
            if ($which !== null && trim($which) !== '') {
                return trim(explode("\n", $which)[0]);
            }
        }

        return 'copilot'; // Default, may fail at spawn time
    }

    /**
     * Close process pipes.
     */
    private function closeProcessPipes(): void
    {
        if ($this->stdinPipe !== null) {
            @fclose($this->stdinPipe);
            $this->stdinPipe = null;
        }
        if ($this->stdoutPipe !== null) {
            @fclose($this->stdoutPipe);
            $this->stdoutPipe = null;
        }
        if ($this->stderrPipe !== null) {
            @fclose($this->stderrPipe);
            $this->stderrPipe = null;
        }
    }
}
