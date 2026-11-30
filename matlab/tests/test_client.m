function tests = test_client()
%test_client  Options, configuration and serialization tests.
    tests = {
        'constructor defaults',          @testConstructorDefaults
        'constructor with options',      @testConstructorWithOptions
        'options toStruct',              @testOptionsToStruct
        'session config defaults',       @testSessionConfigDefaults
        'session config toStruct',       @testSessionConfigToStruct
        'define tool',                   @testDefineTool
        'protocol version',              @testProtocolVersion
        'group session params',          @testGroupSessionParams
        'message options',               @testMessageOptions
        'stop without start',            @testStopWithoutStart
        'start without CLI',             @testStartWithoutCli
        'start negotiates protocol 4',   @testStartNegotiatesProtocol
    };
end

function testConstructorDefaults()
    client = copilot.CopilotClient();
    assert(~client.IsRunning);
    assert_equal(client.Options.LogLevel, 'info', 'LogLevel');
    assert(client.Options.UseStdio);
    assert_equal(client.Options.Port, 0, 'Port');
end

function testConstructorWithOptions()
    opts = copilot.CopilotClientOptions('CliPath', '/custom/copilot', 'LogLevel', 'debug');
    client = copilot.CopilotClient(opts);
    assert_equal(client.Options.CliPath, '/custom/copilot', 'CliPath');
    assert_equal(client.Options.LogLevel, 'debug', 'LogLevel');
end

function testOptionsToStruct()
    s = copilot.CopilotClientOptions('CliPath', '/usr/bin/copilot', 'Port', 3000).toStruct();
    assert_equal(s.cliPath, '/usr/bin/copilot', 'cliPath');
    assert_equal(s.port, 3000, 'port');
end

function testSessionConfigDefaults()
    cfg = copilot.SessionConfig();
    assert_equal(cfg.Model, '', 'Model');
    assert(cfg.Streaming);
    assert_equal(cfg.IdleTimeout, 0, 'IdleTimeout');
    assert_equal(cfg.SystemMessageMode, 'append', 'SystemMessageMode');
    s = cfg.toStruct();
    assert(~isfield(s, 'requestPermission'), 'no permission handler, no permissions.request');
    assert(~isfield(s, 'extensionSources') && ~isfield(s, 'extensionPaths'));
end

function testSessionConfigToStruct()
    cfg = copilot.SessionConfig('Model', 'gpt-5', 'SystemMessage', 'Be helpful', ...
        'Streaming', false);
    s = cfg.toStruct();
    assert_equal(s.model, 'gpt-5', 'model');
    assert(~s.streaming);
    assert_equal(s.systemMessage.content, 'Be helpful', 'systemMessage.content');
    assert_equal(s.systemMessage.mode, 'append', 'systemMessage.mode');
end

function testDefineTool()
    tool = copilot.DefineTool('Name', 'calc', 'Description', 'Calculator', ...
        'OverridesBuiltInTool', true, 'SkipPermission', true, 'Handler', @(p) p.a + p.b);
    assert_equal(tool.Handler(struct('a', 3, 'b', 4)), 7, 'handler result');
    s = tool.toStruct();
    assert_equal(s.name, 'calc', 'name');
    assert(s.overridesBuiltInTool && s.skipPermission && s.hasHandler);
    cfg = copilot.SessionConfig('Model', 'gpt-5', 'Tools', {tool});
    flat = cfg.toStruct();
    assert(iscell(flat.tools));
    assert_equal(flat.tools{1}.name, 'calc', 'tools{1}.name');
end

function testProtocolVersion()
    assert_equal(copilot.SdkProtocolVersion.VERSION, 4, 'VERSION');
    assert_equal(copilot.SdkProtocolVersion.MIN_VERSION, 4, 'MIN_VERSION');
    assert_equal(copilot.SdkProtocolVersion.MAX_VERSION, 4, 'MAX_VERSION');
end

function testGroupSessionParams()
    flat = struct('model', 'm', 'streaming', true, 'requestPermission', true, ...
        'hooks', true, 'disableResume', true, 'trustWorkingDirectory', 'session', ...
        'skills', {{'a'}}, 'custom', 1);
    flat.tools = {struct('name', 't')};
    grouped = copilot.groupSessionParams(flat, true);
    assert_equal(grouped.model, 'm', 'model');
    assert(grouped.suppressResumeEvent && grouped.events.streaming);
    assert(grouped.permissions.request && grouped.hooks.hasHandlers);
    assert_equal(grouped.tools.definitions{1}.name, 't', 'tools.definitions');
    assert_equal(grouped.custom, 1, 'unknown keys stay at the root');
    assert(~isfield(grouped, 'streaming') && ~isfield(grouped, 'skills'));
    assert(~isfield(grouped, 'filesystem'), 'create-only option dropped on resume');

    legacy = copilot.groupSessionParams(struct('model', 'm', 'provider', ...
        struct('type', 'openai', 'baseUrl', 'http://x', 'maxOutputTokens', 100)), false);
    assert_equal(legacy.inference.defaultProvider, 'default', 'defaultProvider');
    assert_equal(legacy.inference.providers{1}.name, 'default', 'providers');
    assert_equal(legacy.inference.models{1}.maxOutputTokens, 100, 'models');
    assert(~legacy.github.capi.enabled);
end

function testMessageOptions()
    opts = copilot.MessageOptions('Prompt', 'Hello');
    assert_equal(opts.Prompt, 'Hello', 'Prompt');
    assert_equal(opts.Timeout, 120, 'Timeout');
    assert_equal(opts.toStruct().content, 'Hello', 'content');
    assert_equal(opts.toSendParams().prompt, 'Hello', 'prompt');
end

function testStopWithoutStart()
    client = copilot.CopilotClient();
    client.stop();
    assert(~client.IsRunning);
end

function testStartWithoutCli()
    previous = getenv('COPILOT_CLI_PATH');
    setenv('COPILOT_CLI_PATH', '');
    cleanup = onCleanup(@() setenv('COPILOT_CLI_PATH', previous));
    client = copilot.CopilotClient(copilot.CopilotClientOptions( ...
        'CliPath', fullfile(tempdir, 'no-such-dir', 'copilot-missing')));
    failed = false;
    try
        client.start();
        client.stop();
    catch
        failed = true;
    end
    assert(failed, 'start() must fail for a missing CLI');
    assert(~client.IsRunning);
end

function testStartNegotiatesProtocol()
    fake = FakeCli('connect', @(params, f) struct('ok', true, 'protocolVersion', 3));
    client = copilot.CopilotClient();
    failed = '';
    try
        client.start(fake.transport());
    catch me
        failed = me.identifier;
    end
    assert_equal(failed, 'copilot:protocolMismatch', 'protocol 3 is rejected');

    client = start_fake_client(FakeCli());
    assert(client.IsRunning);
    client.stop();
end
