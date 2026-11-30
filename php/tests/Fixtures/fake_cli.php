<?php

declare(strict_types=1);

/*---------------------------------------------------------------------------------------------
 *  Copyright (c) Microsoft Corporation. All rights reserved.
 *--------------------------------------------------------------------------------------------*/

// Fake Copilot CLI for the unit tests (see FakeCli.php). It listens on 127.0.0.1, prints
// "PORT <n>", accepts a control connection from the test and then the SDK connection.
// SDK requests are answered from a scripted response table and reported to the control
// connection as JSON lines; control commands (JSON lines) script answers, push session
// events and send server-to-client requests.

$server = stream_socket_server('tcp://127.0.0.1:0', $errno, $errstr);
if ($server === false) {
    fwrite(STDERR, "listen failed: {$errstr}\n");
    exit(1);
}
$name = (string) stream_socket_get_name($server, false);
fwrite(STDOUT, 'PORT ' . substr($name, strrpos($name, ':') + 1) . "\n");
fflush(STDOUT);

$control = @stream_socket_accept($server, 30);
if ($control === false) {
    exit(1);
}
stream_set_blocking($control, false);

$responses = [];
$errors = [];
$emitBefore = [];
$sdk = null;
$sdkBuffer = '';
$controlBuffer = '';

$encode = static fn (mixed $value): string => (string) json_encode($value, JSON_UNESCAPED_SLASHES | JSON_UNESCAPED_UNICODE);

$writeAll = static function ($stream, string $data): void {
    stream_set_blocking($stream, true);
    fwrite($stream, $data);
    fflush($stream);
    stream_set_blocking($stream, false);
};

$writeSdk = static function (object $message) use (&$sdk, $encode, $writeAll): void {
    if ($sdk !== null) {
        $body = $encode($message);
        $writeAll($sdk, 'Content-Length: ' . strlen($body) . "\r\n\r\n" . $body);
    }
};

$observe = static function (array $observation) use ($control, $encode, $writeAll): void {
    $writeAll($control, $encode($observation) . "\n");
};

$eventNotification = static fn (object $command): object => (object) [
    'jsonrpc' => '2.0',
    'method' => 'session.event',
    'params' => (object) ['sessionId' => $command->sessionId, 'event' => $command->event],
];

$defaultResult = static function (string $method, mixed $params): object {
    $sessionId = is_object($params) && isset($params->sessionId) ? $params->sessionId : null;
    return match ($method) {
        'connect' => (object) ['ok' => true, 'protocolVersion' => 4, 'version' => 'fake'],
        'ping' => (object) ['message' => 'pong', 'protocolVersion' => 4],
        'session.create' => (object) ['sessionId' => $sessionId ?? 'session-1'],
        'session.resume' => (object) ['sessionId' => $sessionId],
        'session.permissions.getCapabilities' => (object) ['assistedApproval' => true, 'bypassPermissions' => true],
        'session.tools.handlePendingToolCall', 'session.permissions.handlePendingPermissionRequest',
        'session.ui.handlePendingElicitation', 'session.commands.handlePendingCommand',
        'session.mcp.oauth.handlePendingRequest', 'session.permissions.configure' => (object) ['success' => true],
        default => new stdClass(),
    };
};

$handleControl = static function (object $command) use (&$responses, &$errors, &$emitBefore, &$sdk, $writeSdk, $writeAll, $encode, $eventNotification): void {
    switch ($command->cmd ?? null) {
        case 'set_response':
            $responses[$command->method] = $command->result;
            break;
        case 'set_error':
            $errors[$command->method] = [$command->code, $command->message];
            break;
        case 'emit_event':
            $writeSdk($eventNotification($command));
            break;
        case 'emit_split':
            // Write one event frame in two parts with a pause, like a large message that
            // arrives in several TCP segments.
            if ($sdk !== null) {
                $body = $encode($eventNotification($command));
                $frame = 'Content-Length: ' . strlen($body) . "\r\n\r\n" . $body;
                $half = intdiv(strlen($frame), 2);
                $writeAll($sdk, substr($frame, 0, $half));
                usleep((int) $command->delayMs * 1000);
                $writeAll($sdk, substr($frame, $half));
            }
            break;
        case 'emit_before':
            $emitBefore[$command->method][] = $command;
            break;
        case 'call':
            $writeSdk((object) ['jsonrpc' => '2.0', 'id' => $command->id, 'method' => $command->method, 'params' => $command->params]);
            break;
    }
};

$handleSdk = static function (object $message) use (&$responses, &$errors, &$emitBefore, $writeSdk, $observe, $defaultResult, $eventNotification): void {
    $hasId = property_exists($message, 'id');
    $method = $message->method ?? null;
    if ($hasId && is_string($method)) {
        $params = $message->params ?? new stdClass();
        $observe(['type' => 'request', 'method' => $method, 'params' => $params]);
        // Scripted events overtake the answer, like a runtime that settles a call first.
        foreach ($emitBefore[$method] ?? [] as $command) {
            $writeSdk($eventNotification($command));
        }
        unset($emitBefore[$method]);
        if (isset($errors[$method])) {
            [$code, $text] = $errors[$method];
            $writeSdk((object) ['jsonrpc' => '2.0', 'id' => $message->id, 'error' => (object) ['code' => $code, 'message' => $text]]);
            return;
        }
        $result = array_key_exists($method, $responses) ? $responses[$method] : $defaultResult($method, $params);
        $writeSdk((object) ['jsonrpc' => '2.0', 'id' => $message->id, 'result' => $result]);
    } elseif ($hasId) {
        $observe(['type' => 'response', 'id' => $message->id, 'result' => $message->result ?? null, 'error' => $message->error ?? null]);
    }
};

while (true) {
    $read = [$control, $sdk ?? $server];
    $write = null;
    $except = null;
    if (@stream_select($read, $write, $except, 60) === false) {
        break;
    }

    // Control commands first, so scripted answers are in place before SDK requests.
    if (in_array($control, $read, true)) {
        $chunk = fread($control, 65536);
        if ($chunk === '' || $chunk === false) {
            if (feof($control)) {
                break;
            }
        } else {
            $controlBuffer .= $chunk;
            while (($newline = strpos($controlBuffer, "\n")) !== false) {
                $command = json_decode(substr($controlBuffer, 0, $newline));
                $controlBuffer = substr($controlBuffer, $newline + 1);
                if (is_object($command)) {
                    $handleControl($command);
                }
            }
        }
    }

    if ($sdk === null) {
        if (in_array($server, $read, true)) {
            $accepted = @stream_socket_accept($server, 0);
            if ($accepted !== false) {
                $sdk = $accepted;
                stream_set_blocking($sdk, false);
            }
        }
        continue;
    }

    if (in_array($sdk, $read, true)) {
        $chunk = fread($sdk, 65536);
        if ($chunk === '' || $chunk === false) {
            if (feof($sdk)) {
                fclose($sdk);
                $sdk = null;
            }
            continue;
        }
        $sdkBuffer .= $chunk;
        while (preg_match('/^Content-Length: (\d+)\r\n\r\n/', $sdkBuffer, $match) === 1) {
            $start = strlen($match[0]);
            $length = (int) $match[1];
            if (strlen($sdkBuffer) < $start + $length) {
                break;
            }
            $message = json_decode(substr($sdkBuffer, $start, $length));
            $sdkBuffer = substr($sdkBuffer, $start + $length);
            if (is_object($message)) {
                $handleSdk($message);
            }
        }
    }
}
