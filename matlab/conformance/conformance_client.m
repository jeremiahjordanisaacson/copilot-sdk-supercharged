function conformance_client()
%conformance_client  Conformance client for the MATLAB SDK (GNU Octave or MATLAB).
%
%   Implements every scenario of test/conformance/README.md with the SDK's
%   public API and prints one CONFORMANCE_RESULT line.  conformance/client.sh
%   runs it under GNU Octave; see conformance/README.md.
    started = tic;
    scenario = getenv('CONFORMANCE_SCENARIO');
    state = containers.Map();
    state('toolCalls') = {};
    state('permissionRequests') = {};
    state('progressMessages') = {};
    state('userInputRequests') = {};
    state('finalMessage') = '';
    state('error') = '';
    state('done') = false;
    state('sent') = false;

    if ~any(strcmp(scenario, {'tools', 'permission-reject', 'tool-progress', 'ask-user'}))
        state('error') = sprintf(['unknown scenario ''%s''; expected one of tools, ' ...
            'permission-reject, tool-progress, ask-user'], scenario);
    else
        client = [];
        try
            client = runScenario(scenario, state, started);
        catch me
            fprintf(2, 'conformance client error: %s\n', me.message);
            if isempty(state('error'))
                state('error') = me.message;
            end
        end
        stopClient(client);
    end
    printResult(scenario, state);
end

function client = runScenario(scenario, state, started)
    limit = str2double(getenv('CONFORMANCE_TIMEOUT_SECONDS'));
    if isnan(limit)
        limit = 180;
    end
    % Report our own timeout before the runner's limit kills us.
    deadline = max(10, limit - 20);
    workDir = getenv('CONFORMANCE_WORK_DIR');

    % Spawns the CLI at COPILOT_CLI_PATH over stdio; it inherits the
    % environment (the runner's proxy settings and fake token).
    client = copilot.CopilotClient(copilot.CopilotClientOptions( ...
        'CliPath', getenv('COPILOT_CLI_PATH'), 'Cwd', workDir));
    client.start();

    config = copilot.SessionConfig( ...
        'Model', 'claude-sonnet-4.5', ...
        'WorkingDirectory', workDir, ...
        'OnPermissionRequest', @(request, invocation) onPermission(scenario, state, request));
    if strcmp(scenario, 'ask-user')
        config.OnUserInputRequest = @(request) onUserInput(state, request);
        prompt = ['Ask me to choose between ''Option A'' and ''Option B'' using the ' ...
            'ask_user tool. Wait for my response before continuing.'];
    else
        parameters = struct('type', 'object', 'properties', struct('input', ...
            struct('type', 'string', 'description', 'String to encrypt')));
        parameters.required = {'input'};
        config.Tools = {copilot.DefineTool( ...
            'Name', 'encrypt_string', ...
            'Description', 'Encrypts a string', ...
            'Parameters', parameters, ...
            'Handler', @(args, invocation) encrypt(scenario, state, args, invocation))};
        prompt = 'Use encrypt_string to encrypt this string: Hello';
    end
    session = client.createSession(config);
    session.on(@(event) onEvent(state, event));

    state('sent') = true;
    session.send(copilot.MessageOptions('Prompt', prompt));
    while ~state('done')
        if toc(started) > deadline
            if isempty(state('error'))
                state('error') = sprintf('timed out after %.0fs waiting for session.idle', ...
                    toc(started));
            end
            break;
        end
        client.processEvents(0.2);
    end
    session.disconnect();
end

function result = encrypt(scenario, state, args, invocation)
    state('toolCalls') = [state('toolCalls'), {struct('name', invocation.ToolName, ...
        'arguments', args)}];
    if strcmp(scenario, 'tool-progress')
        % Best-effort: never fails the call, also on runtimes without the method.
        invocation.reportProgress('encrypting');
    end
    result = upper(args.input);
end

function decision = onPermission(scenario, state, request)
    state('permissionRequests') = [state('permissionRequests'), ...
        {struct('kind', request.kind)}];
    if strcmp(scenario, 'permission-reject')
        decision = struct('kind', 'reject');
    else
        decision = struct('kind', 'approve-once');
    end
end

function response = onUserInput(state, request)
    state('userInputRequests') = [state('userInputRequests'), ...
        {struct('question', request.Question)}];
    response = copilot.UserInputResponse('Answer', 'Option A', 'WasFreeform', false);
end

function onEvent(state, event)
    if isfield(event, 'agentId') && ~isempty(event.agentId)
        return;  % sub-agent events never end the main turn
    end
    data = struct();
    if isfield(event, 'data') && isstruct(event.data)
        data = event.data;
    end
    switch event.type
        case 'assistant.message'
            content = '';
            if isfield(data, 'content') && ischar(data.content)
                content = data.content;
            end
            state('finalMessage') = content;
        case 'tool.execution_progress'
            if isfield(data, 'progressMessage')
                state('progressMessages') = [state('progressMessages'), ...
                    {char(data.progressMessage)}];
            end
        case 'session.error'
            if isempty(state('error'))
                message = '';
                if isfield(data, 'message')
                    message = char(data.message);
                end
                state('error') = ['session.error: ' message];
            end
        case 'session.idle'
            if state('sent')
                state('done') = true;
            end
    end
end

function stopClient(client)
    if isempty(client)
        return;
    end
    try
        client.stop();
    catch
        try
            client.forceStop();
        catch
        end
    end
end

function printResult(scenario, state)
    result = struct();
    result.scenario = scenario;
    result.toolCalls = state('toolCalls');
    result.permissionRequests = state('permissionRequests');
    result.progressMessages = state('progressMessages');
    result.userInputRequests = state('userInputRequests');
    result.finalMessage = state('finalMessage');
    if isempty(state('error'))
        result.error = NaN;  % encodes as JSON null
    else
        result.error = state('error');
    end
    fprintf('CONFORMANCE_RESULT %s\n', jsonencode(result));
end
