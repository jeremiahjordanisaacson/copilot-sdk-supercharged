<?php

declare(strict_types=1);

/*---------------------------------------------------------------------------------------------
 *  Copyright (c) Microsoft Corporation. All rights reserved.
 *--------------------------------------------------------------------------------------------*/

namespace GitHub\Copilot\Tests;

use GitHub\Copilot\CopilotClient;
use GitHub\Copilot\CopilotClientOptions;
use PHPUnit\Framework\TestCase;

/**
 * Base class for unit tests: a client connected to a fresh fake CLI for every test.
 */
abstract class FakeCliTestCase extends TestCase
{
    protected const SESSION = 'session-1';

    protected FakeCli $cli;

    protected CopilotClient $client;

    protected function setUp(): void
    {
        $this->cli = new FakeCli();
        $this->client = new CopilotClient(new CopilotClientOptions(
            cliUrl: "127.0.0.1:{$this->cli->port}",
            useStdio: false,
        ));
        $this->client->start();
    }

    protected function tearDown(): void
    {
        $this->client->forceStop();
        $this->cli->close();
    }

    /** Asserts that the SDK sends no $method request while pumped for $seconds. */
    protected function assertNoRequest(string $method, float $seconds = 0.3): void
    {
        $this->cli->pump($this->client, $seconds);
        $this->assertSame([], $this->cli->requests($method), "expected no {$method} request");
    }
}
