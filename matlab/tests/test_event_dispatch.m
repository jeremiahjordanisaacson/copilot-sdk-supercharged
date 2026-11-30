function tests = test_event_dispatch()
%test_event_dispatch  SDK protocol 4 event-path dispatch.
%
%   Custom tools, permission prompts, elicitations, slash commands and MCP
%   OAuth requests arrive as session events that the SDK answers with
%   session RPCs; the protocol 4 CLI never sends tool or permission requests.
    tests = {
        'create payload declares handled tools and permissions', @testCreatePayload
        'no legacy request handlers',                     @testNoLegacyRequestHandlers
        'tool call answers handlePendingToolCall',        @testToolCall
        'throwing tool handler answers an error',         @testToolError
        'tool events for other owners get no answer',     @testForeignToolEvents
        'completed and success false do not break',       @testCompletedBeforeResponse
        'call completed elsewhere is not answered',       @testCompletedWhileRunning
        'duplicate requests run the handler once',        @testDuplicateRequests
        'permission decisions use protocol 4 kinds',      @testPermissionKinds
        'permission events without an answer',            @testPermissionNoAnswer
        'elicitation answers handlePendingElicitation',   @testElicitation
        'command answers handlePendingCommand',           @testCommands
        'mcp oauth answers handlePendingRequest',         @testMcpOauth
        'sendAndWait runs tools and returns the reply',   @testSendAndWait
    };
end

function data = toolRequest(requestId, varargin)
    data = struct('requestId', requestId, 'sessionId', 'ignored', ...
        'toolCallId', 'toolcall_0', 'toolName', 'encrypt_string');
    data.arguments = struct('input', 'Hello');
    for i = 1:2:numel(varargin)
        data.(varargin{i}) = varargin{i + 1};
    end
end

function tool = encryptTool(handler)
    parameters = struct('type', 'object', 'properties', struct('input', ...
        struct('type', 'string', 'description', 'String to encrypt')));
    parameters.required = {'input'};
    tool = copilot.DefineTool('Name', 'encrypt_string', 'Description', 'Encrypts a string', ...
        'Parameters', parameters, 'Handler', handler);
end

function params = onlyParams(fake, method, index)
    messages = fake.sent(method);
    if nargin < 3
        index = 1;
    end
    assert(numel(messages) >= index, sprintf('expected %s', method));
    params = messages{index}.params;
end

function testCreatePayload()
    fake = FakeCli();
    client = start_fake_client(fake);
    session = client.createSession(copilot.SessionConfig('Model', 'claude-sonnet-4.5', ...
        'Tools', {encryptTool(@(args) upper(args.input))}, ...
        'OnPermissionRequest', @(request) 'approve-once'));
    create = onlyParams(fake, 'session.create');
    assert_equal(create.sessionId, session.SessionId, 'sessionId');
    definition = create.tools.definitions;
    if iscell(definition)
        definition = definition{1};
    end
    assert_equal(definition.name, 'encrypt_string', 'tool name');
    assert_equal(definition.parameters.required, {'input'}, 'required');
    assert(definition.hasHandler, 'hasHandler');
    assert(create.permissions.request, 'permissions.request');
    assert(~isfield(create, 'requestPermission'));

    client.createSession(copilot.SessionConfig());
    plain = onlyParams(fake, 'session.create', 2);
    assert(~isfield(plain, 'permissions') || ~isfield(plain.permissions, 'request'));
    client.stop();
end

function testNoLegacyRequestHandlers()
    fake = FakeCli();
    client = start_fake_client(fake);
    fake.pushRequest(41, ['tool' '.call'], struct('sessionId', 's'));
    fake.pushRequest(42, ['permission' '.request'], struct('sessionId', 's'));
    session = client.createSession(copilot.SessionConfig());
    fake.pushRequest(43, 'exitPlanMode.request', struct('sessionId', session.SessionId));
    fake.pushRequest(44, 'autoModeSwitch.request', struct('sessionId', session.SessionId));
    params = struct('sessionId', session.SessionId);
    params.sections = struct('tone', struct('content', 'Be brief.'));
    fake.pushRequest(45, 'systemMessage.transform', params);
    drain_events(client);
    assert_equal(fake.responseTo(41).error.code, -32601, 'tool call request');
    assert_equal(fake.responseTo(42).error.code, -32601, 'permission request');
    assert(fake.responseTo(43).result.approved, 'exitPlanMode approves by default');
    assert_equal(fake.responseTo(44).result.response, 'no', 'autoModeSwitch');
    assert_equal(fake.responseTo(45).result.sections.tone.content, 'Be brief.', 'transform');
    client.stop();
end

function testToolCall()
    fake = FakeCli();
    client = start_fake_client(fake);
    seen = containers.Map();
    session = client.createSession(copilot.SessionConfig('Tools', {encryptTool( ...
        @(args, invocation) recordInvocation(seen, args, invocation))}));
    fake.pushEvent(session.SessionId, 'external_tool.requested', toolRequest('req-1'));
    drain_events(client);

    invocation = seen('invocation');
    assert_equal(invocation.SessionId, session.SessionId, 'invocation.SessionId');
    assert_equal(invocation.ToolCallId, 'toolcall_0', 'invocation.ToolCallId');
    assert_equal(invocation.ToolName, 'encrypt_string', 'invocation.ToolName');
    assert_equal(invocation.RequestId, 'req-1', 'invocation.RequestId');
    assert_equal(invocation.Arguments.input, 'Hello', 'invocation.Arguments');
    answers = fake.sent('session.tools.handlePendingToolCall');
    assert_equal(numel(answers), 1, 'answers');
    params = answers{1}.params;
    assert_equal(params.sessionId, session.SessionId, 'sessionId');
    assert_equal(params.requestId, 'req-1', 'requestId');
    assert_equal(params.result, 'HELLO', 'result');
    assert(~isfield(params, 'error'));
    client.stop();
end

function result = recordInvocation(seen, args, invocation)
    seen('invocation') = invocation;
    result = upper(args.input);
end

function testToolError()
    fake = FakeCli();
    client = start_fake_client(fake);
    session = client.createSession(copilot.SessionConfig('Tools', {encryptTool( ...
        @(args) error('test:encrypt', 'encryption failed'))}));
    fake.pushEvent(session.SessionId, 'external_tool.requested', toolRequest('req-1'));
    drain_events(client);
    params = onlyParams(fake, 'session.tools.handlePendingToolCall');
    assert_equal(params.error, 'encryption failed', 'error');
    assert(~isfield(params, 'result'));
    client.stop();
end

function testForeignToolEvents()
    fake = FakeCli();
    client = start_fake_client(fake);
    calls = containers.Map({'count'}, {0});
    session = client.createSession(copilot.SessionConfig('Tools', {encryptTool( ...
        @(args) countCall(calls))}));
    fake.pushEvent(session.SessionId, 'external_tool.requested', ...
        toolRequest('req-1', 'toolName', 'other_tool'));
    fake.pushEvent(session.SessionId, 'external_tool.requested', ...
        toolRequest('req-2', 'hasHandler', false));
    fake.pushEvent('another-session', 'external_tool.requested', toolRequest('req-3'));
    drain_events(client);
    assert_equal(calls('count'), 0, 'handler calls');
    assert_equal(numel(fake.sent('session.tools.handlePendingToolCall')), 0, 'answers');
    client.stop();
end

function result = countCall(calls)
    calls('count') = calls('count') + 1;
    result = 'HELLO';
end

function testCompletedBeforeResponse()
    % The runtime publishes external_tool.completed before the answer's
    % response and answers {success: false} when another client was first.
    fake = FakeCli('session.tools.handlePendingToolCall', @completeThenFail);
    client = start_fake_client(fake);
    session = client.createSession(copilot.SessionConfig('Tools', {encryptTool( ...
        @(args) 'HELLO')}));
    fake.pushEvent(session.SessionId, 'external_tool.requested', toolRequest('req-1'));
    lastwarn('');
    drain_events(client);
    [~, warningId] = lastwarn();
    assert(~strncmp(warningId, 'copilot:', 8), ['unexpected warning ' warningId]);
    assert_equal(numel(fake.sent('session.tools.handlePendingToolCall')), 1, 'answers');
    status = client.getStatus();
    assert(isstruct(status), 'connection still works');
    client.stop();
end

function result = completeThenFail(params, fake)
    fake.pushEvent(params.sessionId, 'external_tool.completed', ...
        struct('requestId', params.requestId));
    result = struct('success', false);
end

function testCompletedWhileRunning()
    fake = FakeCli('status.get', @completeDuringHandler);
    client = start_fake_client(fake);
    session = client.createSession(copilot.SessionConfig('Tools', {encryptTool( ...
        @(args) callStatusThenReturn(client))}));
    fake.SessionId = session.SessionId;
    fake.pushEvent(session.SessionId, 'external_tool.requested', toolRequest('req-1'));
    drain_events(client);
    assert_equal(numel(fake.sent('status.get')), 1, 'nested request');
    assert_equal(numel(fake.sent('session.tools.handlePendingToolCall')), 0, 'answers');
    client.stop();
end

function result = completeDuringHandler(~, fake)
    fake.pushEvent(fake.SessionId, 'external_tool.completed', struct('requestId', 'req-1'));
    result = struct('version', 'test');
end

function result = callStatusThenReturn(client)
    % A blocking SDK call inside a handler pumps the connection re-entrantly.
    client.getStatus();
    result = 'HELLO';
end

function testDuplicateRequests()
    fake = FakeCli('status.get', @pushDuplicate);
    client = start_fake_client(fake);
    calls = containers.Map({'count'}, {0});
    session = client.createSession(copilot.SessionConfig('Tools', {encryptTool( ...
        @(args) countThenNest(calls, client))}));
    fake.SessionId = session.SessionId;
    fake.pushEvent(session.SessionId, 'external_tool.requested', toolRequest('req-1'));
    drain_events(client);
    assert_equal(calls('count'), 1, 'handler calls');
    assert_equal(numel(fake.sent('session.tools.handlePendingToolCall')), 1, 'answers');
    client.stop();
end

function result = pushDuplicate(~, fake)
    fake.pushEvent(fake.SessionId, 'external_tool.requested', toolRequest('req-1'));
    result = struct();
end

function result = countThenNest(calls, client)
    calls('count') = calls('count') + 1;
    if calls('count') == 1
        client.getStatus();
    end
    result = 'HELLO';
end

function data = permissionEvent(requestId, varargin)
    data = struct('requestId', requestId, 'permissionMode', 'manual');
    data.permissionRequest = struct('kind', 'custom-tool', 'toolCallId', 'toolcall_0', ...
        'toolName', 'encrypt_string');
    data.promptRequest = struct('kind', 'custom-tool', 'toolName', 'encrypt_string');
    for i = 1:2:numel(varargin)
        data.(varargin{i}) = varargin{i + 1};
    end
end

function kind = answeredKind(fake, requestId)
    kind = '';
    answers = fake.sent('session.permissions.handlePendingPermissionRequest');
    for i = 1:numel(answers)
        if strcmp(answers{i}.params.requestId, requestId)
            kind = answers{i}.params.result.kind;
        end
    end
end

function testPermissionKinds()
    results = containers.Map();
    results('p-approved') = 'approved';
    results('p-legacy-deny') = struct('kind', 'denied-interactively-by-user');
    results('p-rules') = 'denied-by-rules';
    results('p-no-rule') = 'denied-no-approval-rule-and-could-not-request-from-user';
    results('p-session') = struct('kind', 'approve-for-session');
    results('p-reject') = struct('kind', 'reject', 'feedback', 'not now');
    results('p-true') = true;
    results('p-false') = false;
    contexts = containers.Map();
    fake = FakeCli();
    client = start_fake_client(fake);
    session = client.createSession(copilot.SessionConfig('OnPermissionRequest', ...
        @(request, invocation) decide(results, contexts, request, invocation)));
    ids = [results.keys(), {'p-throw'}];
    for i = 1:numel(ids)
        fake.pushEvent(session.SessionId, 'permission.requested', permissionEvent(ids{i}));
    end
    drain_events(client);

    assert_equal(answeredKind(fake, 'p-approved'), 'approve-once', 'approved');
    assert_equal(answeredKind(fake, 'p-legacy-deny'), 'reject', 'denied interactively');
    assert_equal(answeredKind(fake, 'p-rules'), 'reject', 'denied by rules');
    assert_equal(answeredKind(fake, 'p-no-rule'), 'reject', 'denied no rule');
    assert_equal(answeredKind(fake, 'p-session'), 'approve-for-session', 'approve-for-session');
    assert_equal(answeredKind(fake, 'p-reject'), 'reject', 'reject');
    assert_equal(answeredKind(fake, 'p-true'), 'approve-once', 'true');
    assert_equal(answeredKind(fake, 'p-false'), 'reject', 'false');
    assert_equal(answeredKind(fake, 'p-throw'), 'user-not-available', 'throwing handler');

    answers = fake.sent('session.permissions.handlePendingPermissionRequest');
    assert_equal(answers{1}.params.sessionId, session.SessionId, 'sessionId');
    for i = 1:numel(answers)
        if strcmp(answers{i}.params.requestId, 'p-reject')
            assert_equal(answers{i}.params.result.feedback, 'not now', 'feedback');
        end
    end
    seen = contexts('p-approved');
    assert_equal(seen.request.kind, 'custom-tool', 'request.kind');
    assert_equal(seen.invocation.SessionId, session.SessionId, 'invocation.SessionId');
    assert_equal(seen.invocation.PromptRequest.toolName, 'encrypt_string', 'PromptRequest');
    assert_equal(seen.invocation.PermissionMode, 'manual', 'PermissionMode');
    client.stop();
end

function decision = decide(results, contexts, request, invocation)
    contexts(invocation.RequestId) = struct('request', request, 'invocation', invocation);
    if strcmp(invocation.RequestId, 'p-throw')
        error('test:permission', 'handler failed');
    end
    decision = results(invocation.RequestId);
end

function testPermissionNoAnswer()
    fake = FakeCli();
    client = start_fake_client(fake);
    session = client.createSession(copilot.SessionConfig('OnPermissionRequest', ...
        @(request) 'no-result'));
    bare = client.createSession(copilot.SessionConfig());
    fake.pushEvent(session.SessionId, 'permission.requested', ...
        permissionEvent('p-hook', 'resolvedByHook', true));
    fake.pushEvent(session.SessionId, 'permission.requested', permissionEvent('p-none'));
    fake.pushEvent(bare.SessionId, 'permission.requested', permissionEvent('p-bare'));
    drain_events(client);
    assert_equal(numel(fake.sent('session.permissions.handlePendingPermissionRequest')), ...
        0, 'answers');
    client.stop();
end

function testElicitation()
    fake = FakeCli();
    client = start_fake_client(fake);
    seen = containers.Map();
    session = client.createSession(copilot.SessionConfig('ElicitationHandler', ...
        @(context) elicit(seen, context)));
    data = struct('requestId', 'e-ok', 'message', 'Pick one', 'mode', 'form');
    data.requestedSchema = struct('type', 'object');
    fake.pushEvent(session.SessionId, 'elicitation.requested', data);
    data.requestId = 'e-fail';
    fake.pushEvent(session.SessionId, 'elicitation.requested', data);
    drain_events(client);

    answers = fake.sent('session.ui.handlePendingElicitation');
    assert_equal(numel(answers), 2, 'answers');
    assert_equal(answers{1}.params.sessionId, session.SessionId, 'sessionId');
    assert_equal(answers{1}.params.requestId, 'e-ok', 'requestId');
    assert_equal(answers{1}.params.result.action, 'accept', 'action');
    assert_equal(answers{1}.params.result.content.choice, 'A', 'content');
    assert_equal(answers{2}.params.result, struct('action', 'cancel'), 'failed handler');
    context = seen('e-ok');
    assert_equal(context.Message, 'Pick one', 'Message');
    create = onlyParams(fake, 'session.create');
    assert(create.interaction.requestElicitation, 'requestElicitation');
    client.stop();
end

function result = elicit(seen, context)
    seen(context.RequestId) = context;
    if strcmp(context.RequestId, 'e-fail')
        error('test:elicit', 'no');
    end
    result = struct('action', 'accept', 'content', struct('choice', 'A'));
end

function testCommands()
    fake = FakeCli();
    client = start_fake_client(fake);
    ran = containers.Map();
    commands = {struct('Name', 'deploy', 'Description', 'Deploy', ...
                       'Handler', @(context) recordCommand(ran, context)), ...
                struct('Name', 'broken', 'Description', 'Broken', ...
                       'Handler', @(context) error('test:command', 'deploy failed'))};
    session = client.createSession(copilot.SessionConfig('Commands', commands));
    fake.pushEvent(session.SessionId, 'command.execute', struct('requestId', 'c-1', ...
        'command', '/deploy prod', 'commandName', 'deploy', 'args', 'prod'));
    fake.pushEvent(session.SessionId, 'command.execute', struct('requestId', 'c-2', ...
        'command', '/broken', 'commandName', 'broken', 'args', ''));
    fake.pushEvent(session.SessionId, 'command.execute', struct('requestId', 'c-3', ...
        'command', '/nope', 'commandName', 'nope', 'args', ''));
    drain_events(client);

    answers = fake.sent('session.commands.handlePendingCommand');
    assert_equal(numel(answers), 3, 'answers');
    assert_equal(answers{1}.params, struct('sessionId', session.SessionId, ...
        'requestId', 'c-1'), 'success');
    assert_equal(answers{2}.params.error, 'deploy failed', 'failure');
    assert_equal(answers{3}.params.error, 'Unknown command: nope', 'unknown');
    context = ran('context');
    assert_equal(context.Args, 'prod', 'Args');
    assert_equal(context.CommandName, 'deploy', 'CommandName');
    create = onlyParams(fake, 'session.create');
    declared = create.interaction.commands;
    if iscell(declared)
        declared = declared{1};
    end
    assert_equal(declared(1).name, 'deploy', 'declared command');
    client.stop();
end

function recordCommand(ran, context)
    ran('context') = context;
end

function testMcpOauth()
    fake = FakeCli();
    client = start_fake_client(fake);
    session = client.createSession(copilot.SessionConfig('OnMcpAuthRequest', ...
        @(request) tokenFor(request)));
    interest = onlyParams(fake, 'session.eventLog.registerInterest');
    assert_equal(interest.eventType, 'mcp.oauth_required', 'eventType');
    fake.pushEvent(session.SessionId, 'mcp.oauth_required', ...
        struct('requestId', 'm-1', 'serverName', 'srv'));
    fake.pushEvent(session.SessionId, 'mcp.oauth_required', ...
        struct('requestId', 'm-2', 'serverName', 'srv'));
    drain_events(client);
    answers = fake.sent('session.mcp.oauth.handlePendingRequest');
    assert_equal(answers{1}.params.result, struct('accessToken', 'tok', ...
        'expiresIn', 60, 'kind', 'token'), 'token');
    assert_equal(answers{2}.params.result, struct('kind', 'cancelled'), 'cancelled');
    client.stop();
end

function token = tokenFor(request)
    token = [];
    if strcmp(request.requestId, 'm-1')
        token = struct('accessToken', 'tok', 'expiresIn', 60);
    end
end

function testSendAndWait()
    fake = FakeCli('session.send', @runTurn);
    client = start_fake_client(fake);
    session = client.createSession(copilot.SessionConfig( ...
        'Tools', {encryptTool(@(args) upper(args.input))}, ...
        'OnPermissionRequest', @(request) 'approve-once'));
    fake.SessionId = session.SessionId;
    types = containers.Map({'list'}, {{}});
    session.on(@(event) recordType(types, event));
    response = session.sendAndWait(copilot.MessageOptions( ...
        'Prompt', 'Use encrypt_string to encrypt this string: Hello', 'Timeout', 10));
    assert_equal(response.Content, 'The encrypted string is: **HELLO**', 'Content');
    assert_equal(onlyParams(fake, 'session.permissions.handlePendingPermissionRequest').result.kind, ...
        'approve-once', 'permission');
    assert_equal(onlyParams(fake, 'session.tools.handlePendingToolCall').result, 'HELLO', 'tool');
    assert(any(strcmp(types('list'), 'session.idle')), 'on() handler saw session.idle');
    client.stop();
end

function recordType(types, event)
    types('list') = [types('list'), {event.type}];
end

function result = runTurn(params, fake)
    sid = params.sessionId;
    fake.pushEvent(sid, 'permission.requested', permissionEvent('p-1'));
    fake.pushEvent(sid, 'external_tool.requested', toolRequest('req-1'));
    fake.pushEvent(sid, 'assistant.message', struct('content', 'The encrypted string is: **HELLO**'));
    fake.pushEvent(sid, 'session.idle', struct());
    result = struct('messageId', 'msg-1');
end
