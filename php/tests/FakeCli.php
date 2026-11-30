<?php

declare(strict_types=1);

/*---------------------------------------------------------------------------------------------
 *  Copyright (c) Microsoft Corporation. All rights reserved.
 *--------------------------------------------------------------------------------------------*/

namespace GitHub\Copilot\Tests;

use GitHub\Copilot\CopilotClient;

/**
 * Drives a fake Copilot CLI process (Fixtures/fake_cli.php) for unit tests. The SDK connects
 * to it over TCP through its public API (CopilotClientOptions::$cliUrl); the test scripts the
 * runtime side over a control connection and reads back every request the SDK sent.
 *
 * PHP is single-threaded, so the SDK only reads while it waits on a request or while the
 * test pumps it: the wait helpers call CopilotClient::processMessages() in a loop.
 */
final class FakeCli
{
    /** @var resource */
    private $process;

    /** @var resource */
    private $control;

    public readonly int $port;

    private string $buffer = '';

    /** @var list<array<string,mixed>> */
    private array $observations = [];

    private int $nextCallId = 0;

    public function __construct()
    {
        $null = PHP_OS_FAMILY === 'Windows' ? 'NUL' : '/dev/null';
        $process = proc_open(
            [PHP_BINARY, __DIR__ . '/Fixtures/fake_cli.php'],
            [0 => ['pipe', 'r'], 1 => ['pipe', 'w'], 2 => ['file', $null, 'w']],
            $pipes,
        );
        if ($process === false) {
            throw new \RuntimeException('Failed to start the fake CLI');
        }
        $this->process = $process;
        $line = (string) fgets($pipes[1]);
        if (preg_match('/^PORT (\d+)/', $line, $match) !== 1) {
            throw new \RuntimeException("The fake CLI did not announce its port: {$line}");
        }
        $this->port = (int) $match[1];
        $control = stream_socket_client("tcp://127.0.0.1:{$this->port}", $errno, $errstr, 10);
        if ($control === false) {
            throw new \RuntimeException("Failed to connect to the fake CLI: {$errstr}");
        }
        stream_set_blocking($control, false);
        $this->control = $control;
    }

    public function close(): void
    {
        @fclose($this->control);
        $status = proc_get_status($this->process);
        $deadline = microtime(true) + 5;
        while ($status['running'] && microtime(true) < $deadline) {
            usleep(10_000);
            $status = proc_get_status($this->process);
        }
        if ($status['running']) {
            proc_terminate($this->process);
        }
        proc_close($this->process);
    }

    /** Scripts the result of an SDK request method (use stdClass for an empty JSON object). */
    public function setResponse(string $method, mixed $result): void
    {
        $this->send(['cmd' => 'set_response', 'method' => $method, 'result' => $result]);
    }

    /** Scripts a JSON-RPC error answer for an SDK request method. */
    public function setError(string $method, int $code, string $message): void
    {
        $this->send(['cmd' => 'set_error', 'method' => $method, 'code' => $code, 'message' => $message]);
    }

    /**
     * Pushes a session event to the SDK.
     *
     * @param array<string,mixed> $data
     * @param array<string,mixed> $envelope Extra envelope fields such as occurredAt
     */
    public function emitEvent(string $sessionId, string $type, array $data, array $envelope = []): void
    {
        $this->send(['cmd' => 'emit_event', 'sessionId' => $sessionId, 'event' => self::event($type, $data, $envelope)]);
    }

    /**
     * Pushes a session event to the SDK as one frame written in two parts, $delayMs apart.
     *
     * @param array<string,mixed> $data
     */
    public function emitEventSplit(string $sessionId, string $type, array $data, int $delayMs): void
    {
        $this->send(['cmd' => 'emit_split', 'sessionId' => $sessionId, 'event' => self::event($type, $data, []),
            'delayMs' => $delayMs]);
    }

    /**
     * Pushes a session event right before the fake answers the next $method request.
     *
     * @param array<string,mixed> $data
     */
    public function emitBefore(string $method, string $sessionId, string $type, array $data): void
    {
        $this->send(['cmd' => 'emit_before', 'method' => $method, 'sessionId' => $sessionId,
            'event' => self::event($type, $data, [])]);
    }

    /**
     * Sends a server-to-client request; returns its id for waitForResponse().
     *
     * @param array<string,mixed> $params
     */
    public function call(string $method, array $params): string
    {
        $id = 'server-' . (++$this->nextCallId);
        $this->send(['cmd' => 'call', 'id' => $id, 'method' => $method, 'params' => (object) $params]);
        return $id;
    }

    /**
     * The SDK requests received so far (optionally only one method), as decoded params.
     *
     * @return list<array<string,mixed>>
     */
    public function requests(?string $method = null): array
    {
        $this->readObservations();
        $params = [];
        foreach ($this->observations as $observation) {
            if ($observation['type'] === 'request' && ($method === null || $observation['method'] === $method)) {
                $params[] = is_array($observation['params']) ? $observation['params'] : [];
            }
        }
        return $params;
    }

    /** @return list<string> The methods of the SDK requests received so far */
    public function methods(): array
    {
        $this->readObservations();
        $methods = [];
        foreach ($this->observations as $observation) {
            if ($observation['type'] === 'request') {
                $methods[] = $observation['method'];
            }
        }
        return $methods;
    }

    /**
     * The raw JSON observation lines of the SDK requests of $method, to check JSON object
     * versus array encoding.
     *
     * @return list<string>
     */
    public function rawRequests(string $method): array
    {
        $this->readObservations();
        $raw = [];
        foreach ($this->observations as $observation) {
            if ($observation['type'] === 'request' && $observation['method'] === $method) {
                $raw[] = $observation['raw'];
            }
        }
        return $raw;
    }

    /**
     * Pumps the client until the SDK sent $count requests of $method; returns the last one's params.
     *
     * @return array<string,mixed>
     */
    public function waitForRequest(CopilotClient $client, string $method, int $count = 1, float $timeout = 5.0): array
    {
        $deadline = microtime(true) + $timeout;
        while (true) {
            $requests = $this->requests($method);
            if (count($requests) >= $count) {
                return $requests[$count - 1];
            }
            if (microtime(true) > $deadline) {
                throw new \RuntimeException("Timed out waiting for {$method}; received " . implode(', ', $this->methods()));
            }
            $client->processMessages(0.05);
        }
    }

    /**
     * Pumps the client until it answered the server request $id; returns the response
     * (keys "result" and "error").
     *
     * @return array<string,mixed>
     */
    public function waitForResponse(CopilotClient $client, string $id, float $timeout = 5.0): array
    {
        $deadline = microtime(true) + $timeout;
        while (true) {
            $this->readObservations();
            foreach ($this->observations as $observation) {
                if ($observation['type'] === 'response' && $observation['id'] === $id) {
                    return $observation;
                }
            }
            if (microtime(true) > $deadline) {
                throw new \RuntimeException("Timed out waiting for the response to {$id}");
            }
            $client->processMessages(0.05);
        }
    }

    /** Pumps the client for $seconds. */
    public function pump(CopilotClient $client, float $seconds): void
    {
        $deadline = microtime(true) + $seconds;
        while (microtime(true) < $deadline) {
            $client->processMessages(0.05);
            usleep(10_000);
        }
        $this->readObservations();
    }

    /** @param array<string,mixed> $command */
    private function send(array $command): void
    {
        stream_set_blocking($this->control, true);
        fwrite($this->control, json_encode($command, JSON_UNESCAPED_SLASHES) . "\n");
        fflush($this->control);
        stream_set_blocking($this->control, false);
    }

    private function readObservations(): void
    {
        while (true) {
            $read = [$this->control];
            $write = null;
            $except = null;
            if (@stream_select($read, $write, $except, 0, 20_000) < 1) {
                break;
            }
            $chunk = fread($this->control, 65536);
            if ($chunk === '' || $chunk === false) {
                break;
            }
            $this->buffer .= $chunk;
        }
        while (($newline = strpos($this->buffer, "\n")) !== false) {
            $line = substr($this->buffer, 0, $newline);
            $this->buffer = substr($this->buffer, $newline + 1);
            $decoded = json_decode($line, true);
            if (is_array($decoded)) {
                $decoded['raw'] = $line;
                $this->observations[] = $decoded;
            }
        }
    }

    /**
     * @param array<string,mixed> $data
     * @param array<string,mixed> $envelope
     * @return array<string,mixed>
     */
    private static function event(string $type, array $data, array $envelope): array
    {
        return array_merge([
            'id' => bin2hex(random_bytes(8)),
            'timestamp' => gmdate('Y-m-d\TH:i:s\Z'),
            'parentId' => null,
            'type' => $type,
            'data' => (object) $data,
        ], $envelope);
    }
}
