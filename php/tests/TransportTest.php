<?php

declare(strict_types=1);

/*---------------------------------------------------------------------------------------------
 *  Copyright (c) Microsoft Corporation. All rights reserved.
 *--------------------------------------------------------------------------------------------*/

namespace GitHub\Copilot\Tests;

use GitHub\Copilot\SessionConfig;
use GitHub\Copilot\SessionEvent;

/**
 * JSON-RPC transport behavior that the protocol 4 event path relies on.
 */
final class TransportTest extends FakeCliTestCase
{
    public function testFrameSplitAcrossReadsIsNotLost(): void
    {
        $events = [];
        $session = $this->client->createSession(new SessionConfig());
        $session->on(function (SessionEvent $event) use (&$events): void {
            $events[] = $event;
        });

        // A large event whose second half arrives well after the SDK's per-read deadline.
        $content = str_repeat('0123456789', 20_000);
        $this->cli->emitEventSplit(self::SESSION, 'assistant.message', ['content' => $content], 300);
        $this->cli->emitEvent(self::SESSION, 'session.idle', ['x' => 1]);
        $deadline = microtime(true) + 5;
        while (count($events) < 2 && microtime(true) < $deadline) {
            $this->client->processMessages(0.01);
        }

        $this->assertCount(2, $events);
        $this->assertSame('assistant.message', $events[0]->type);
        $this->assertSame($content, $events[0]->data['content']);
        $this->assertSame('session.idle', $events[1]->type);
    }
}
