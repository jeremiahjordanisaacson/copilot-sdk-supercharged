classdef CopilotSession < handle
    % CopilotSession  A single conversation with the Copilot agent.
    %
    %   Use CopilotClient.createSession() to obtain a session; do not
    %   instantiate this class directly.
    %
    %   session.send(copilot.MessageOptions('Prompt', 'Hello'));
    %   response = session.sendAndWait(copilot.MessageOptions('Prompt', 'Hi'));
    %   unsubscribe = session.on(@(event) disp(event.type));
    %   session.disconnect();
    %
    %   SDK protocol 4 delivers custom tool calls, permission prompts,
    %   elicitations, slash commands and MCP OAuth requests as session events
    %   (external_tool.requested, permission.requested, elicitation.requested,
    %   command.execute, mcp.oauth_required).  The session answers them with
    %   the handlers from its SessionConfig through session RPCs.

    properties (SetAccess = ?copilot.CopilotClient)
        % Unique session identifier.
        SessionId (1,:) char = ''

        % Called once when the session is detached (releases the client's
        % callback registrations for this session).
        CloseCallback = []
    end

    properties (Access = private)
        RpcClient
        ToolHandlers             % containers.Map: tool name -> handler
        CommandHandlers          % containers.Map: command name -> handler
        PendingTools             % containers.Map: requestId -> 'running' | 'completed'
        Messages = {}
        IdleFuture = []
        ExitPlanModeHandler = []
        PermissionHandler = []
        ElicitationHandler = []
        McpAuthHandler = []
        HostPolicyPreCheckHandler = []
        Listeners = {}
        NextListenerId = 1
        Disconnected = false
        Token = 0                % unique per session object (identity for the client)
    end

    events
        % Fired for every session event (MATLAB only; use on() in GNU Octave).
        SessionEvent

        % Fired when the agent becomes idle after processing a turn (MATLAB only).
        TurnComplete
    end

    methods (Access = {?copilot.CopilotClient})
        function obj = CopilotSession(rpcClient, sessionId, config)
            %CopilotSession  Internal constructor.
            if nargin < 3 || isempty(config)
                config = copilot.SessionConfig();
            end
            obj.RpcClient = rpcClient;
            obj.SessionId = char(sessionId);
            obj.Token = nextSessionToken();
            obj.ToolHandlers = containers.Map('KeyType', 'char', 'ValueType', 'any');
            obj.CommandHandlers = containers.Map('KeyType', 'char', 'ValueType', 'any');
            obj.PendingTools = containers.Map('KeyType', 'char', 'ValueType', 'any');

            tools = config.Tools;
            for i = 1:numel(tools)
                name = char(memberOf(tools{i}, 'Name', 'name', ''));
                handler = memberOf(tools{i}, 'Handler', 'handler', []);
                if ~isempty(name) && isa(handler, 'function_handle')
                    obj.ToolHandlers(name) = handler;
                end
            end
            commands = config.Commands;
            for i = 1:numel(commands)
                name = char(memberOf(commands{i}, 'Name', 'name', ''));
                handler = memberOf(commands{i}, 'Handler', 'handler', []);
                if ~isempty(name) && isa(handler, 'function_handle')
                    obj.CommandHandlers(name) = handler;
                end
            end
            obj.ExitPlanModeHandler = config.ExitPlanModeHandler;
            obj.PermissionHandler = config.OnPermissionRequest;
            obj.ElicitationHandler = config.ElicitationHandler;
            obj.McpAuthHandler = config.OnMcpAuthRequest;
            obj.HostPolicyPreCheckHandler = memberOf(config.HostPolicyPreCheck, ...
                'OnRequest', 'onRequest', []);
        end

        function dispatchEvent(obj, event)
            %dispatchEvent  Answer broadcast requests, then notify subscribers.
            if ~isstruct(event) || ~isfield(event, 'type')
                return;
            end
            obj.handleBroadcastEvent(event);

            evtType = char(event.type);
            if strcmp(evtType, 'assistant.message')
                obj.Messages{end+1} = event;
                if ~isempty(obj.IdleFuture)
                    data = fieldOr(event, 'data', struct());
                    obj.IdleFuture.content = char(fieldOr(data, 'content', ''));
                    obj.IdleFuture.raw = event;
                end
            elseif strcmp(evtType, 'session.error') && ~isempty(obj.IdleFuture)
                data = fieldOr(event, 'data', struct());
                obj.IdleFuture.error = char(fieldOr(data, 'message', 'Unknown error'));
                obj.IdleFuture.done = true;
            elseif strcmp(evtType, 'session.idle') && ~isempty(obj.IdleFuture)
                obj.IdleFuture.done = true;
            end

            listeners = obj.Listeners;
            for i = 1:numel(listeners)
                try
                    listeners{i}.Callback(event);
                catch me
                    warning('copilot:listenerError', ...
                        'Error in a session event handler: %s', me.message);
                end
            end

            if ~isOctave()
                payload = struct('sessionId', obj.SessionId, 'event', event);
                notify(obj, 'SessionEvent', copilot.RpcEventData('session/event', payload));
                if strcmp(evtType, 'session.idle')
                    notify(obj, 'TurnComplete');
                end
            end
        end

        function result = handleExitPlanMode(obj, params)
            %handleExitPlanMode  Answer exitPlanMode.request (approves by default).
            result = struct('approved', true);
            if isempty(obj.ExitPlanModeHandler)
                return;
            end
            try
                reply = obj.ExitPlanModeHandler(params);
            catch
                return;
            end
            if islogical(reply) && isscalar(reply)
                result = struct('approved', reply);
            elseif isstruct(reply) && isfield(reply, 'approved')
                result = reply;
            end
        end

        function tf = hasHostPolicyPreCheck(obj)
            tf = ~obj.Disconnected && isa(obj.HostPolicyPreCheckHandler, 'function_handle');
        end

        function tf = isSameAs(obj, other)
            %isSameAs  Identity test (GNU Octave has no == for handle objects).
            tf = isa(other, 'copilot.CopilotSession') && obj.Token == other.Token;
        end

        function result = handleHostPolicyPreCheck(obj, params)
            %handleHostPolicyPreCheck  Answer hostPolicy.preCheck.
            if ~obj.hasHostPolicyPreCheck()
                error('copilot:invalidRequest', 'Host policy pre-check owner is unavailable');
            end
            request = struct();
            request.SessionId = char(fieldOr(params, 'sessionId', obj.SessionId));
            request.RequestId = char(fieldOr(params, 'requestId', ''));
            request.PermissionRequest = fieldOr(params, 'permissionRequest', struct());
            request.PromptRequest = fieldOr(params, 'promptRequest', struct());
            request.AgentMode = char(fieldOr(params, 'agentMode', ''));
            request.PolicyRevision = fieldOr(params, 'policyRevision', 0);
            result = hostPolicyResultToWire(obj.HostPolicyPreCheckHandler(request), ...
                request.PolicyRevision);
        end
    end

    methods
        function send(obj, msgOpts)
            %send  Send a user message without waiting for the response.
            %
            %   session.send(copilot.MessageOptions('Prompt', 'Hello'));
            params = msgOpts.toSendParams();
            params.sessionId = obj.SessionId;
            obj.RpcClient.request('session.send', params, 30);
        end

        function response = sendAndWait(obj, msgOpts)
            %sendAndWait  Send a message and block until the turn completes.
            %
            %   resp = session.sendAndWait(copilot.MessageOptions('Prompt','Hi'));
            %   disp(resp.Content);
            %
            %   Session events are dispatched (and tool, permission and other
            %   handlers run) while waiting.  A session.error event raises
            %   copilot:sessionError.
            obj.IdleFuture = struct('done', false, 'content', '', 'raw', [], 'error', '');
            try
                params = msgOpts.toSendParams();
                params.sessionId = obj.SessionId;
                obj.RpcClient.request('session.send', params, 30);

                timeout = msgOpts.Timeout;
                if timeout <= 0
                    timeout = 600;
                end
                deadline = tic;
                while ~obj.IdleFuture.done && toc(deadline) < timeout
                    obj.RpcClient.pump(0.05);
                end
            catch me
                obj.IdleFuture = [];
                rethrow(me);
            end
            future = obj.IdleFuture;
            obj.IdleFuture = [];
            if ~future.done
                error('copilot:timeout', 'sendAndWait timed out after %g seconds.', timeout);
            end
            if ~isempty(future.error)
                error('copilot:sessionError', 'Session error: %s', future.error);
            end
            response = struct('Content', future.content, 'Raw', future.raw);
        end

        function unsubscribe = on(obj, handler)
            %on  Subscribe to session events (MATLAB and GNU Octave).
            %
            %   unsubscribe = session.on(@(event) disp(event.type));
            %   unsubscribe();
            %
            %   The handler receives each event struct (type, data, id,
            %   timestamp, and when present parentId, ephemeral, agentId and
            %   occurredAt).  Events are delivered while the SDK pumps the
            %   connection (requests, sendAndWait, CopilotClient.processEvents,
            %   and in MATLAB a background timer).
            id = obj.NextListenerId;
            obj.NextListenerId = obj.NextListenerId + 1;
            obj.Listeners{end+1} = struct('Id', id, 'Callback', handler);
            unsubscribe = @() obj.off(id);
        end

        function abort(obj)
            %abort  Cancel the active agent turn (session.abort).
            %
            %   Failures arrive as JSON-RPC errors and are raised.
            obj.RpcClient.request('session.abort', ...
                struct('sessionId', obj.SessionId), 15);
        end

        function msgs = getMessages(obj)
            %getMessages  Return all messages collected for this session.
            msgs = obj.Messages;
        end

        function detach(obj)
            %detach  Detach this connection from the session (session.detach).
            %
            %   The session stays on disk; call CopilotClient.resumeSession()
            %   to reconnect later.  Releases the session's callbacks.
            try
                obj.RpcClient.request('session.detach', ...
                    struct('sessionId', obj.SessionId), 15);
            catch me
                obj.release();
                rethrow(me);
            end
            obj.release();
        end

        function switchAutoTier(obj, tier)
            %switchAutoTier  Request an Auto routing tier for future turns.
            %
            %   session.switchAutoTier('balance');
            %
            %   Tier is 'fast', 'efficiency', 'balance' or 'intelligence'
            %   (see copilot.Types.AutoTier*).
            obj.RpcClient.request('session.model.switchAutoTier', ...
                struct('sessionId', obj.SessionId, 'autoTier', char(tier)), 15);
        end

        function snapshot = recheckPolicyHelper(obj)
            %recheckPolicyHelper  Re-run the enterprise Policy Helper.
            %
            %   snapshot = session.recheckPolicyHelper();
            snapshot = obj.RpcClient.request( ...
                'session.managedSettings.recheckPolicyHelper', ...
                struct('sessionId', obj.SessionId), 30);
        end

        function result = setPermissionMode(obj, mode)
            %setPermissionMode  Change the permission mode.
            %
            %   result = session.setPermissionMode('autopilot');
            %   if ~result.success && isfield(result, 'reason')
            %       % result.reason is 'managed_policy' when policy refused it
            %   end
            result = obj.RpcClient.request('session.permissions.setMode', ...
                struct('sessionId', obj.SessionId, 'mode', char(mode)), 15);
        end

        function caps = getPermissionCapabilities(obj)
            %getPermissionCapabilities  session.permissions.getCapabilities (experimental).
            %
            %   caps = session.getPermissionCapabilities();
            %   % caps.assistedApproval, caps.bypassPermissions and, on
            %   % runtimes that support it, caps.hostPolicyPreCheck
            caps = obj.RpcClient.request('session.permissions.getCapabilities', ...
                struct('sessionId', obj.SessionId), 15);
        end

        function result = configurePermissions(obj, params)
            %configurePermissions  session.permissions.configure (experimental).
            %
            %   session.configurePermissions(struct('hostPolicyPreCheck', ...
            %       struct('enabled', true, 'policyRevision', 3)));
            %
            %   PARAMS is a struct or containers.Map of PermissionsConfigureParams
            %   members, all optional and sent as given (hostPolicyPreCheck,
            %   approveAllToolPermissionRequests, approveAllReadPermissionRequests,
            %   assistedApprovalInstructions, hostPolicyPermissionHandler).
            %   Empty ([]) members are omitted.  Returns struct with success.
            payload = struct('sessionId', obj.SessionId);
            if nargin >= 2 && isa(params, 'containers.Map')
                names = params.keys();
                for i = 1:numel(names)
                    payload.(names{i}) = params(names{i});
                end
            elseif nargin >= 2 && isstruct(params)
                names = fieldnames(params);
                for i = 1:numel(names)
                    value = params.(names{i});
                    if ~(isnumeric(value) && isempty(value))
                        payload.(names{i}) = value;
                    end
                end
            end
            result = obj.RpcClient.request('session.permissions.configure', payload, 15);
        end

        function disconnect(obj)
            %disconnect  Detach this session from the server.
            %
            %   The session is removed from the client's registry.  Call
            %   CopilotClient.resumeSession() to reconnect later.
            try
                obj.detach();
            catch
                % Ignore errors during teardown.
            end
            obj.release();
        end
    end

    methods (Static)
        function value = eventOccurredAt(event)
            %eventOccurredAt  When a session event originally happened.
            %
            %   t = copilot.CopilotSession.eventOccurredAt(event)
            %
            %   Returns the event envelope's occurredAt (ISO 8601) when the
            %   runtime sends it, otherwise its timestamp.  On copies recorded
            %   later, such as a sub-agent's event forwarded to its parent,
            %   timestamp is when the copy was recorded and occurredAt is when
            %   the event happened.
            value = char(fieldOr(event, 'occurredAt', fieldOr(event, 'timestamp', '')));
        end
    end

    methods (Access = private)
        function off(obj, id)
            keep = true(1, numel(obj.Listeners));
            for i = 1:numel(obj.Listeners)
                keep(i) = obj.Listeners{i}.Id ~= id;
            end
            obj.Listeners = obj.Listeners(keep);
        end

        function release(obj)
            %release  Stop answering events and run the close callback once.
            obj.Disconnected = true;
            obj.HostPolicyPreCheckHandler = [];
            if ~isempty(obj.CloseCallback)
                callback = obj.CloseCallback;
                obj.CloseCallback = [];
                callback();
            end
        end

        function handleBroadcastEvent(obj, event)
            %handleBroadcastEvent  Answer protocol 4 broadcast request events.
            if obj.Disconnected
                return;
            end
            data = fieldOr(event, 'data', struct());
            if ~isstruct(data)
                return;
            end
            switch char(event.type)
                case 'external_tool.requested'
                    obj.onExternalToolRequested(data);
                case 'external_tool.completed'
                    requestId = textField(data, 'requestId');
                    if ~isempty(requestId) && obj.PendingTools.isKey(requestId)
                        obj.PendingTools(requestId) = 'completed';
                    end
                case 'permission.requested'
                    obj.onPermissionRequested(data);
                case 'elicitation.requested'
                    obj.onElicitationRequested(data);
                case 'command.execute'
                    obj.onCommandExecute(data);
                case 'mcp.oauth_required'
                    obj.onMcpOauthRequired(data);
            end
        end

        function onExternalToolRequested(obj, data)
            requestId = textField(data, 'requestId');
            toolName = textField(data, 'toolName');
            if isempty(requestId) || isempty(toolName)
                return;
            end
            % Another connection may own the tool: never answer for a tool
            % without a local handler.
            if isfield(data, 'hasHandler') && isequal(data.hasHandler, false)
                return;
            end
            if ~obj.ToolHandlers.isKey(toolName) || obj.PendingTools.isKey(requestId)
                return;
            end
            obj.PendingTools(requestId) = 'running';

            handler = obj.ToolHandlers(toolName);
            args = struct();
            if isfield(data, 'arguments') && ~isempty(data.arguments)
                args = data.arguments;
            end
            invocation = copilot.ToolInvocation(obj.SessionId, ...
                textField(data, 'toolCallId'), toolName, args, requestId, ...
                @(message) obj.sendProgress(requestId, message));
            failure = '';
            result = '';
            try
                if acceptsSecondInput(handler)
                    raw = handler(args, invocation);
                else
                    raw = handler(args);
                end
                result = toolResultToWire(raw);
                jsonencode(result);  % an unencodable result must become an error answer
            catch me
                failure = errorText(me);
            end
            % The handler is done: progress reports from a retained
            % invocation do nothing.
            invocation.release();

            % Claim the request before answering.  external_tool.completed
            % for a request that is not claimed yet (it can only arrive while
            % the handler ran) means it was answered elsewhere or cancelled.
            state = '';
            if obj.PendingTools.isKey(requestId)
                state = obj.PendingTools(requestId);
                obj.PendingTools.remove(requestId);
            end
            if ~strcmp(state, 'running')
                return;
            end
            params = struct('sessionId', obj.SessionId, 'requestId', requestId);
            if isempty(failure)
                params.result = result;
            else
                params.error = failure;
            end
            obj.answer('session.tools.handlePendingToolCall', params);
        end

        function sendProgress(obj, requestId, message)
            %sendProgress  Best-effort session.tools.reportProgress.
            if obj.Disconnected
                return;
            end
            try
                obj.RpcClient.requestNoWait('session.tools.reportProgress', ...
                    struct('sessionId', obj.SessionId, 'requestId', requestId, ...
                           'message', char(message)));
            catch
            end
        end

        function onPermissionRequested(obj, data)
            requestId = textField(data, 'requestId');
            if isempty(requestId) || isempty(obj.PermissionHandler)
                return;
            end
            % Already resolved by a permissionRequest hook.
            if isfield(data, 'resolvedByHook') && isequal(data.resolvedByHook, true)
                return;
            end
            request = fieldOr(data, 'permissionRequest', struct());
            invocation = struct('SessionId', obj.SessionId, 'RequestId', requestId);
            optional = {'promptRequest', 'PromptRequest'; 'agentMode', 'AgentMode'; ...
                'permissionMode', 'PermissionMode'; 'ownerSessionId', 'OwnerSessionId'; ...
                'assistedApprovalAssessment', 'AssistedApprovalAssessment'; ...
                'programToolCallId', 'ProgramToolCallId'};
            for i = 1:size(optional, 1)
                if isfield(data, optional{i, 1}) && ~isempty(data.(optional{i, 1}))
                    invocation.(optional{i, 2}) = data.(optional{i, 1});
                end
            end
            try
                if acceptsSecondInput(obj.PermissionHandler)
                    raw = obj.PermissionHandler(request, invocation);
                else
                    raw = obj.PermissionHandler(request);
                end
                decision = permissionDecisionToWire(raw);
            catch
                decision = struct('kind', 'user-not-available');
            end
            if isempty(decision)
                return;  % no-result: leave the request for another client
            end
            params = struct('sessionId', obj.SessionId, 'requestId', requestId);
            params.result = decision;
            obj.answer('session.permissions.handlePendingPermissionRequest', params);
        end

        function onElicitationRequested(obj, data)
            requestId = textField(data, 'requestId');
            if isempty(requestId) || isempty(obj.ElicitationHandler)
                return;
            end
            context = struct('SessionId', obj.SessionId, 'RequestId', requestId);
            context.Message = textField(data, 'message');
            context.RequestedSchema = fieldOr(data, 'requestedSchema', struct());
            context.Mode = textField(data, 'mode');
            context.ElicitationSource = textField(data, 'elicitationSource');
            context.Url = textField(data, 'url');
            context.Meta = fieldOr(data, 'x_meta', fieldOr(data, '_meta', []));
            try
                result = elicitationResultToWire(obj.ElicitationHandler(context));
            catch
                result = [];
            end
            if isempty(result)
                result = struct('action', 'cancel');  % a failed handler must not hang the request
            end
            params = struct('sessionId', obj.SessionId, 'requestId', requestId);
            params.result = result;
            obj.answer('session.ui.handlePendingElicitation', params);
        end

        function onCommandExecute(obj, data)
            requestId = textField(data, 'requestId');
            if isempty(requestId)
                return;
            end
            name = textField(data, 'commandName');
            params = struct('sessionId', obj.SessionId, 'requestId', requestId);
            if ~obj.CommandHandlers.isKey(name)
                params.error = ['Unknown command: ' name];
            else
                context = struct('SessionId', obj.SessionId);
                context.Command = textField(data, 'command');
                context.CommandName = name;
                context.Args = textField(data, 'args');
                handler = obj.CommandHandlers(name);
                try
                    handler(context);
                catch me
                    params.error = errorText(me);
                end
            end
            obj.answer('session.commands.handlePendingCommand', params);
        end

        function onMcpOauthRequired(obj, data)
            requestId = textField(data, 'requestId');
            if isempty(requestId)
                return;
            end
            if isempty(obj.McpAuthHandler)
                warning('copilot:noMcpAuthHandler', ...
                    'MCP OAuth request %s arrived without an OnMcpAuthRequest handler.', requestId);
                return;
            end
            runtimeRefresh = isequal(fieldOr(data, 'runtimeRefreshSupported', false), true);
            try
                response = mcpAuthResultToWire(obj.McpAuthHandler(data), runtimeRefresh);
            catch
                response = struct('kind', 'cancelled');
            end
            params = struct('sessionId', obj.SessionId, 'requestId', requestId);
            params.result = response;
            obj.answer('session.mcp.oauth.handlePendingRequest', params);
        end

        function answer(obj, method, params)
            %answer  Send an event answer without waiting for its response.
            %
            %   A {success: false} response (another client answered first)
            %   is not an error and is ignored with every other response.
            if obj.Disconnected
                return;
            end
            try
                obj.RpcClient.requestNoWait(method, params);
            catch me
                warning('copilot:answerFailed', 'Failed to send %s: %s', method, me.message);
            end
        end
    end
end

function tf = isOctave()
    tf = exist('OCTAVE_VERSION', 'builtin') ~= 0;
end

function token = nextSessionToken()
%nextSessionToken  Process-unique number identifying a session object.
    persistent counter
    if isempty(counter)
        counter = 0;
    end
    counter = counter + 1;
    token = counter;
end

function value = fieldOr(s, name, default)
%fieldOr  s.(name) when present and non-empty, otherwise default.
    value = default;
    if isstruct(s) && isscalar(s) && isfield(s, name) && ~isempty(s.(name))
        value = s.(name);
    end
end

function text = textField(s, name)
%textField  A char field of a decoded event, or '' when absent.
    text = fieldOr(s, name, '');
    if ~ischar(text)
        if isstring(text) && isscalar(text)
            text = char(text);
        else
            text = '';
        end
    end
end

function value = memberOf(source, name, wireName, default)
%memberOf  Property/field NAME (or WIRENAME) of an object or struct.
    value = default;
    if isstruct(source) && isscalar(source)
        if isfield(source, name)
            value = source.(name);
        elseif isfield(source, wireName)
            value = source.(wireName);
        end
    elseif isobject(source) && isprop(source, name)
        value = source.(name);
    end
end

function tf = acceptsSecondInput(handler)
%acceptsSecondInput  True when a handler declares a second (or variable) input.
    try
        count = nargin(handler);
    catch
        count = 1;
    end
    tf = count >= 2 || count < 0;
end

function text = errorText(me)
%errorText  A non-empty message for an error (an empty one reads as success).
    text = me.message;
    if isempty(text)
        text = me.identifier;
    end
    if isempty(text)
        text = 'Error';
    end
end

function result = toolResultToWire(raw)
%toolResultToWire  The handlePendingToolCall result for a handler's return value.
%
%   Text is sent as is, a struct (or containers.Map) with textResultForLlm
%   as a tool result object, [] as an empty result, and anything else
%   JSON-encoded.
    if ischar(raw) || (isstring(raw) && isscalar(raw))
        result = char(raw);
    elseif isempty(raw) && isnumeric(raw)
        result = '';
    elseif isstruct(raw) && isscalar(raw) && isfield(raw, 'textResultForLlm')
        result = raw;
    elseif isa(raw, 'containers.Map') && raw.isKey('textResultForLlm')
        result = raw;
    else
        result = jsonencode(raw);
    end
end

function decision = permissionDecisionToWire(raw)
%permissionDecisionToWire  Protocol 4 decision for a permission handler result.
%
%   Accepts a kind (char), a struct with kind (and optional feedback), or a
%   logical.  'no-result' returns [] (no answer).  Legacy values are
%   aliases: 'approved' / 'allow' become 'approve-once' and every
%   'denied-*' / 'deny' value becomes 'reject'.
    if islogical(raw) && isscalar(raw)
        if raw
            decision = struct('kind', 'approve-once');
        else
            decision = struct('kind', 'reject');
        end
        return;
    end
    if ischar(raw) || (isstring(raw) && isscalar(raw))
        decision = struct('kind', char(raw));
    elseif isstruct(raw) && isscalar(raw) && (isfield(raw, 'kind') || isfield(raw, 'Kind'))
        decision = raw;
        if ~isfield(decision, 'kind')
            decision.kind = decision.Kind;
            decision = rmfield(decision, 'Kind');
        end
        decision.kind = char(decision.kind);
    else
        decision = struct('kind', 'user-not-available');
        return;
    end
    kind = lower(decision.kind);
    if strcmp(kind, 'no-result')
        decision = [];
    elseif any(strcmp(kind, {'approved', 'allow', 'approve'}))
        decision = struct('kind', 'approve-once');
    elseif strcmp(kind, 'deny') || strncmp(kind, 'denied', 6)
        decision = struct('kind', 'reject');
    end
end

function result = elicitationResultToWire(raw)
%elicitationResultToWire  {action, content?, _meta?} for an elicitation result.
    result = [];
    if ischar(raw) || (isstring(raw) && isscalar(raw))
        raw = struct('action', char(raw));
    end
    if ~(isstruct(raw) && isscalar(raw))
        return;
    end
    action = char(memberOf(raw, 'action', 'Action', ''));
    if ~any(strcmp(action, {'accept', 'decline', 'cancel'}))
        return;
    end
    content = memberOf(raw, 'content', 'Content', []);
    meta = memberOf(raw, 'Meta', 'x_meta', []);
    if isempty(meta) && isfield(raw, '_meta')
        meta = raw.('_meta');
    end
    if isempty(meta)
        result = struct('action', action);
        if ~isempty(content)
            result.content = content;
        end
    else
        % containers.Map keeps the "_meta" key, which a struct cannot hold.
        result = containers.Map({'action', '_meta'}, {action, meta});
        if ~isempty(content)
            result('content') = content;
        end
    end
end

function response = mcpAuthResultToWire(raw, runtimeRefreshSupported)
%mcpAuthResultToWire  session.mcp.oauth.handlePendingRequest result.
%
%   A token (char) or a struct with a non-empty accessToken becomes
%   kind 'token'; kind 'runtimeRefresh' is kept when the request supports
%   it; anything else cancels.
    response = struct('kind', 'cancelled');
    if ischar(raw) || (isstring(raw) && isscalar(raw))
        if ~isempty(char(raw))
            response = struct('kind', 'token', 'accessToken', char(raw));
        end
        return;
    end
    if ~(isstruct(raw) && isscalar(raw))
        return;
    end
    token = char(memberOf(raw, 'accessToken', 'AccessToken', ''));
    kind = char(memberOf(raw, 'kind', 'Kind', ''));
    if strcmp(kind, 'cancelled')
        return;
    end
    if ~isempty(token)
        response = raw;
        if isfield(response, 'Kind')
            response = rmfield(response, 'Kind');
        end
        if isfield(response, 'AccessToken')
            response = rmfield(response, 'AccessToken');
        end
        response.kind = 'token';
        response.accessToken = token;
    elseif strcmp(kind, 'runtimeRefresh') && runtimeRefreshSupported
        response = struct('kind', 'runtimeRefresh');
    end
end

function result = hostPolicyResultToWire(raw, policyRevision)
%hostPolicyResultToWire  HostPolicyPreCheckResult {decision, policyRevision}.
    if ischar(raw) || (isstring(raw) && isscalar(raw))
        raw = struct('decision', char(raw));
    end
    decision = char(memberOf(raw, 'decision', 'Decision', ''));
    if ~any(strcmp(decision, {'approve', 'defer'}))
        error('copilot:invalidHostPolicyDecision', ...
            'Host policy pre-check handler must return decision ''approve'' or ''defer''.');
    end
    revision = memberOf(raw, 'policyRevision', 'PolicyRevision', []);
    if isempty(revision)
        revision = policyRevision;
    end
    result = struct('decision', decision, 'policyRevision', revision);
end
