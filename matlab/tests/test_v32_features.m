function tests = test_v32_features()
%test_v32_features  Tool progress, MCP tool deferral, extension sources and
%   paths, host policy pre-check, runtime command catalog, context board
%   prompt and event occurredAt.
    tests = {
        'tool progress is best-effort',                 @testToolProgress
        'mcp servers send deferTools when set',         @testDeferTools
        'extension sources and paths',                  @testExtensionOptions
        'host policy pre-check configure and dispatch', @testHostPolicyPreCheck
        'host policy pre-check without owner',          @testHostPolicyNoOwner
        'permission capability and configure wrappers', @testPermissionWrappers
        'commands.list and context board prompt',       @testServerRpcs
        'events expose occurredAt',                     @testOccurredAt
    };
end

function tool = encryptTool(handler)
    tool = copilot.DefineTool('Name', 'encrypt_string', 'Description', 'Encrypts a string', ...
        'Handler', handler);
end

function data = toolRequest(requestId)
    data = struct('requestId', requestId, 'toolCallId', 'toolcall_0', ...
        'toolName', 'encrypt_string');
    data.arguments = struct('input', 'Hello');
end

function params = onlyParams(fake, method, index)
    if nargin < 3
        index = 1;
    end
    messages = fake.sent(method);
    assert(numel(messages) >= index, sprintf('expected %s', method));
    params = messages{index}.params;
end

function testToolProgress()
    fake = FakeCli('session.tools.reportProgress', ...
        @(params, f) FakeCli.rpcError(-32601, 'Unhandled method session.tools.reportProgress'));
    client = start_fake_client(fake);
    kept = containers.Map();
    session = client.createSession(copilot.SessionConfig('Tools', {encryptTool( ...
        @(args, invocation) reportThenReturn(kept, args, invocation))}));
    fake.pushEvent(session.SessionId, 'external_tool.requested', toolRequest('req-1'));
    drain_events(client);

    progress = fake.sent('session.tools.reportProgress');
    assert_equal(numel(progress), 1, 'progress reports');
    assert_equal(progress{1}.params, struct('sessionId', session.SessionId, ...
        'requestId', 'req-1', 'message', 'encrypting'), 'progress params');
    answer = onlyParams(fake, 'session.tools.handlePendingToolCall');
    assert_equal(answer.result, 'HELLO', 'the -32601 answer did not fail the call');

    invocation = kept('invocation');
    invocation.reportProgress('late');   % after the handler returned: nothing
    drain_events(client);
    assert_equal(numel(fake.sent('session.tools.reportProgress')), 1, 'late report');
    client.stop();
end

function result = reportThenReturn(kept, args, invocation)
    kept('invocation') = invocation;
    invocation.reportProgress('encrypting');
    result = upper(args.input);
end

function testDeferTools()
    fake = FakeCli();
    client = start_fake_client(fake);
    servers = struct();
    servers.local = struct('type', 'stdio', 'command', 'node', 'args', {{'server.js'}}, ...
        'tools', {{'*'}}, 'DeferTools', copilot.Types.McpDeferToolsNever);
    servers.remote = struct('type', 'http', 'url', 'https://example.com/mcp', ...
        'tools', {{'*'}}, 'deferTools', copilot.Types.McpDeferToolsAuto);
    servers.unset = struct('type', 'stdio', 'command', 'other', 'tools', {{'*'}});
    client.createSession(copilot.SessionConfig('McpServers', servers));
    sent = onlyParams(fake, 'session.create').mcp.servers;
    assert_equal(sent.local.deferTools, 'never', 'local deferTools');
    assert(~isfield(sent.local, 'DeferTools'), 'DeferTools is renamed');
    assert_equal(sent.remote.deferTools, 'auto', 'remote deferTools');
    assert(~isfield(sent.unset, 'deferTools'), 'unset deferTools is omitted');
    client.stop();
end

function testExtensionOptions()
    fake = FakeCli();
    client = start_fake_client(fake);
    client.createSession(copilot.SessionConfig( ...
        'ExtensionSources', struct('Plugins', false), ...
        'ExtensionPaths', {'ext/extension.mjs'}));
    create = onlyParams(fake, 'session.create');
    assert_equal(create.extensionSources, struct('plugins', false), 'extensionSources');
    paths = create.extensionPaths;
    if ischar(paths)
        paths = {paths};
    end
    assert_equal(paths, {'ext/extension.mjs'}, 'extensionPaths');
    assert(~isfield(create, 'extensions'), 'root level, not inside extensions');

    client.resumeSession('resume-1', copilot.SessionConfig('ExtensionPaths', {}));
    resume = fake.sentJson('session.resume');
    assert(~isempty(strfind(resume, '"extensionPaths":[]')), 'empty list is sent');
    assert(isempty(strfind(resume, 'extensionSources')), 'unset sources are omitted');

    client.createSession(copilot.SessionConfig());
    assert(isempty(strfind(fake.sentJson('session.create', 2), 'extension')), ...
        'unset options are omitted');
    client.stop();
end

function testHostPolicyPreCheck()
    supported = containers.Map({'value'}, {true});
    fake = FakeCli('session.permissions.getCapabilities', @(params, f) struct( ...
        'assistedApproval', true, 'bypassPermissions', true, ...
        'hostPolicyPreCheck', supported('value')));
    client = start_fake_client(fake);
    requests = containers.Map();
    option = struct('PolicyRevision', 7, 'OnRequest', @(request) approve(requests, request));
    session = client.createSession(copilot.SessionConfig('HostPolicyPreCheck', option));

    assert(isempty(strfind(fake.sentJson('session.create'), 'hostPolicy')), ...
        'never sent in the create payload');
    assert_equal(onlyParams(fake, 'session.permissions.getCapabilities'), ...
        struct('sessionId', session.SessionId), 'getCapabilities params');
    configure = onlyParams(fake, 'session.permissions.configure');
    assert_equal(configure.sessionId, session.SessionId, 'configure sessionId');
    assert_equal(configure.hostPolicyPreCheck, struct('enabled', true, ...
        'policyRevision', 7), 'configure hostPolicyPreCheck');

    params = struct('sessionId', session.SessionId, 'requestId', 'hp-1', ...
        'policyRevision', 7, 'agentMode', 'autopilot');
    params.permissionRequest = struct('kind', 'shell');
    params.promptRequest = struct('kind', 'shell');
    fake.pushRequest(90, 'hostPolicy.preCheck', params);
    drain_events(client);
    assert_equal(fake.responseTo(90).result, struct('decision', 'approve', ...
        'policyRevision', 7), 'preCheck result');
    seen = requests('hp-1');
    assert_equal(seen.PermissionRequest.kind, 'shell', 'PermissionRequest');
    assert_equal(seen.AgentMode, 'autopilot', 'AgentMode');

    supported('value') = false;
    client.createSession(copilot.SessionConfig('HostPolicyPreCheck', option));
    assert_equal(numel(fake.sent('session.permissions.getCapabilities')), 2, 'capabilities');
    assert_equal(numel(fake.sent('session.permissions.configure')), 1, 'configure only once');
    client.stop();
end

function decision = approve(requests, request)
    requests(request.RequestId) = request;
    decision = 'approve';
end

function testHostPolicyNoOwner()
    fake = FakeCli();
    client = start_fake_client(fake);
    bare = client.createSession(copilot.SessionConfig());
    fake.pushRequest(91, 'hostPolicy.preCheck', struct('sessionId', bare.SessionId, ...
        'requestId', 'x', 'policyRevision', 1));
    fake.pushRequest(92, 'hostPolicy.preCheck', struct('sessionId', 'unknown', ...
        'requestId', 'y', 'policyRevision', 1));
    drain_events(client);
    ids = [91, 92];
    for i = 1:numel(ids)
        response = fake.responseTo(ids(i));
        assert_equal(response.error.code, -32600, 'code');
        assert_equal(response.error.message, 'Host policy pre-check owner is unavailable', ...
            'message');
    end
    failed = '';
    try
        client.createSession(copilot.SessionConfig('HostPolicyPreCheck', ...
            struct('PolicyRevision', -1, 'OnRequest', @(r) 'approve')));
    catch me
        failed = me.identifier;
    end
    assert_equal(failed, 'copilot:invalidHostPolicyPreCheck', 'invalid option');
    client.stop();
end

function testPermissionWrappers()
    fake = FakeCli();
    client = start_fake_client(fake);
    session = client.createSession(copilot.SessionConfig());
    caps = session.getPermissionCapabilities();
    assert(caps.assistedApproval, 'assistedApproval');
    session.configurePermissions(struct('approveAllReadPermissionRequests', true, ...
        'skipped', []));
    assert_equal(onlyParams(fake, 'session.permissions.configure'), struct( ...
        'sessionId', session.SessionId, 'approveAllReadPermissionRequests', true), ...
        'configure params');
    client.stop();
end

function testServerRpcs()
    fake = FakeCli('commands.list', @(params, f) struct('commands', {{struct( ...
            'name', 'help', 'description', 'Help', 'kind', 'runtime', ...
            'allowDuringAgentExecution', true)}}), ...
        'contextBoard.getConsolidationPrompt', @(params, f) struct('prompt', 'Consolidate'));
    client = start_fake_client(fake);
    catalog = client.listCommands('IncludeUnavailable', true);
    assert_equal(catalog.commands(1).name, 'help', 'catalog');
    client.listCommands();
    assert_equal(onlyParams(fake, 'commands.list'), struct('includeUnavailable', true), ...
        'includeUnavailable');
    assert(~isempty(strfind(fake.sentJson('commands.list', 2), '"params":{}')), ...
        'no options sends {}');

    assert_equal(client.getContextBoardConsolidationPrompt(), 'Consolidate', 'prompt');
    assert(~isempty(strfind(fake.sentJson('contextBoard.getConsolidationPrompt'), ...
        '"params":{}')), 'context board params');
    client.stop();
end

function testOccurredAt()
    event = struct('type', 'assistant.message', 'timestamp', '2026-11-25T10:00:01Z', ...
        'occurredAt', '2026-11-25T10:00:00Z');
    assert_equal(copilot.CopilotSession.eventOccurredAt(event), '2026-11-25T10:00:00Z', ...
        'occurredAt');
    assert_equal(copilot.CopilotSession.eventOccurredAt(rmfield(event, 'occurredAt')), ...
        '2026-11-25T10:00:01Z', 'falls back to timestamp');

    fake = FakeCli();
    client = start_fake_client(fake);
    session = client.createSession(copilot.SessionConfig());
    seen = containers.Map();
    session.on(@(e) storeEvent(seen, e));
    message = struct('type', 'tool.execution_progress', 'id', 'e2', 'timestamp', 't2', ...
        'occurredAt', 't1');
    message.data = struct('toolCallId', 'toolcall_0', 'progressMessage', 'encrypting');
    params = struct('sessionId', session.SessionId);
    params.event = message;
    fake.push(struct('jsonrpc', '2.0', 'method', 'session.event', 'params', params));
    drain_events(client);
    received = seen('event');
    assert_equal(received.occurredAt, 't1', 'event.occurredAt');
    assert_equal(received.data.progressMessage, 'encrypting', 'progressMessage');
    client.stop();
end

function storeEvent(seen, event)
    seen('event') = event;
end
