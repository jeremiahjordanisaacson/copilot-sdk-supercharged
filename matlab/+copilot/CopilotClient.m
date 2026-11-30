classdef CopilotClient < handle
    % CopilotClient  MATLAB / GNU Octave client for the GitHub Copilot CLI.
    %
    %   client = copilot.CopilotClient();
    %   client.start();
    %   session = client.createSession(copilot.SessionConfig('Model','gpt-5'));
    %   resp = session.sendAndWait(copilot.MessageOptions('Prompt','Hello'));
    %   disp(resp.Content);
    %   session.disconnect();
    %   client.stop();
    %
    %   The CLI is spawned over stdio with java.lang.ProcessBuilder in MATLAB
    %   and with popen2 in GNU Octave.
    %
    %   See also copilot.CopilotClientOptions, copilot.SessionConfig,
    %            copilot.CopilotSession, copilot.DefineTool.

    properties
        % Client configuration (copilot.CopilotClientOptions).
        Options
    end

    properties (SetAccess = private)
        % True after start() succeeds and before stop().
        IsRunning (1,1) logical = false

        % Policy Helper failure (copilot.PolicyHelperFailure) attached to the
        % last failed createSession / resumeSession, or [] when none.
        LastPolicyHelperFailure = []
    end

    properties (Access = private)
        Process          % java.lang.Process (MATLAB), [] otherwise
        RpcClient        % copilot.JsonRpcClient
        Sessions         % containers.Map  sessionId -> CopilotSession
        TokenProviders   % containers.Map  registrationId -> function handle
        SessionCallbacks % containers.Map  sessionId -> struct of handlers
    end

    events
        % Fired when the CLI process exits unexpectedly.
        ProcessExited
    end

    % ------------------------------------------------------------------ %
    %  Public API
    % ------------------------------------------------------------------ %
    methods
        function obj = CopilotClient(options)
            %CopilotClient  Create a client with the given options.
            %
            %   client = copilot.CopilotClient();
            %   client = copilot.CopilotClient(copilot.CopilotClientOptions(...
            %       'CliPath', '/usr/local/bin/copilot'));
            if nargin < 1 || isempty(options)
                options = copilot.CopilotClientOptions();
            end
            obj.Options  = options;
            obj.Sessions = containers.Map('KeyType', 'char', 'ValueType', 'any');
            obj.TokenProviders = containers.Map('KeyType', 'char', 'ValueType', 'any');
            obj.SessionCallbacks = containers.Map('KeyType', 'char', 'ValueType', 'any');
        end

        function start(obj, transport)
            %start  Launch the Copilot CLI process and initialize JSON-RPC.
            %
            %   client.start();
            %   client.start(transport);   % advanced: use a caller-provided transport
            %
            %   The CLI must speak SDK protocol 4 (Copilot CLI 1.0.113 or
            %   newer); older CLIs are rejected.  TRANSPORT is a struct of
            %   function handles (write(bytes), read() returning the bytes
            %   available now, and optional isAlive() and close()); without it
            %   the client spawns the CLI over stdio.
            if obj.IsRunning
                return;
            end

            if ~any(strcmp(obj.Options.Mode, {'', 'coding-agent', 'copilot-cli', 'empty'}))
                error('copilot:invalidMode', ...
                    'Unknown client mode "%s". Use ''coding-agent'' or ''empty''.', ...
                    obj.Options.Mode);
            end

            if nargin >= 2 && ~isempty(transport)
                obj.RpcClient = copilot.JsonRpcClient(transport);
            else
                cliPath = obj.resolveCliPath();
                args    = obj.buildCliArgs();
                % A ".js" entry point (npm-loader.js) runs through node; other
                % paths (the native binary or the npm .bin shim) run directly.
                command = cliPath;
                if endsWith(lower(cliPath), '.js')
                    command = 'node';
                    args = [{cliPath}, args];
                end
                if isOctave()
                    obj.RpcClient = copilot.JsonRpcClient(spawnPipeTransport( ...
                        command, args, obj.Options.Cwd, obj.Options.Env));
                else
                    obj.Process = spawnJavaProcess(command, args, ...
                        obj.Options.Cwd, obj.Options.Env);
                    obj.RpcClient = copilot.JsonRpcClient(obj.Process);
                end
            end

            obj.registerRequestHandlers();
            obj.RpcClient.addNotificationListener( ...
                @(method, params) obj.routeNotification(method, params));
            obj.RpcClient.start();

            % SDK protocol 4 handshake: connect (with clientInfo), falling
            % back to ping for runtimes without connect.  The server must
            % report exactly protocol version 4.
            try
                serverVersion = obj.negotiateProtocol();
                obj.verifyProtocolVersion(serverVersion);
            catch me
                obj.cleanup();
                rethrow(me);
            end

            obj.IsRunning = true;

            % Register network callbacks (network.setProvider).
            if obj.hasNetworkCallbacks()
                obj.RpcClient.request('network.setProvider', ...
                    obj.networkProviderParams(), 10);
            end

            % Set up session filesystem provider if configured
            if isstruct(obj.Options.SessionFs) && isfield(obj.Options.SessionFs, 'InitialCwd')
                obj.RpcClient.request('sessionFs.setProvider', struct( ...
                    'initialCwd', obj.Options.SessionFs.InitialCwd, ...
                    'sessionStatePath', obj.Options.SessionFs.SessionStatePath, ...
                    'conventions', obj.Options.SessionFs.Conventions), 10);
            end
        end

        function stop(obj)
            %stop  Gracefully shut down the CLI process.
            %
            %   client.stop();
            if ~obj.IsRunning
                return;
            end

            % Disconnect all open sessions.
            sessionIds = obj.Sessions.keys();
            for i = 1:numel(sessionIds)
                try
                    s = obj.Sessions(sessionIds{i});
                    s.disconnect();
                catch
                end
            end
            obj.Sessions = containers.Map('KeyType', 'char', 'ValueType', 'any');

            % Send shutdown notification and tear down.
            try
                obj.RpcClient.sendNotification('shutdown', struct());
            catch
            end

            obj.cleanup();
            obj.IsRunning = false;
        end

        function forceStop(obj)
            %forceStop  Kill the CLI process immediately.
            obj.cleanup();
            obj.IsRunning = false;
        end

        function session = createSession(obj, config)
            %createSession  Open a new Copilot session.
            %
            %   session = client.createSession(copilot.SessionConfig('Model','gpt-5'));
            %
            %   The flat options are translated to the SDK protocol 4 grouped
            %   payload (copilot.groupSessionParams) before sending.  The
            %   session is registered before session.create is sent, so
            %   requests and events the runtime sends while it opens the
            %   session reach its handlers.
            if nargin < 2 || isempty(config)
                config = copilot.SessionConfig();
            end
            obj.assertRunning();
            validateHostPolicyPreCheck(config.HostPolicyPreCheck);

            params = config.toStruct();
            obj.assertModeAllows(params);
            % A client-chosen id lets the session be routed before the
            % response; without an entropy source the server assigns it.
            sessionId = newUuid();
            if ~isempty(sessionId)
                params.sessionId = sessionId;
            end
            regId = obj.registerTokenProvider(config);
            if ~isempty(regId)
                params.gitHubTokenProviderRegistrationId = regId;
            end

            % Merge trace context into params.
            ctx = obj.getTraceContext();
            ctxFields = fieldnames(ctx);
            for i = 1:numel(ctxFields)
                params.(ctxFields{i}) = ctx.(ctxFields{i});
            end

            wire = copilot.groupSessionParams(params, false, obj.isEmptyMode());
            session = [];
            previous = [];
            if ~isempty(sessionId)
                session = copilot.CopilotSession(obj.RpcClient, sessionId, config);
                previous = obj.routeSession(session, config, regId);
            end
            try
                result = obj.sendSessionRequest('session.create', wire, regId);
                returned = '';
                if isfield(result, 'sessionId')
                    returned = char(result.sessionId);
                elseif isfield(result, 'id')
                    returned = char(result.id);
                end
                if isempty(session)
                    session = copilot.CopilotSession(obj.RpcClient, returned, config);
                    previous = obj.routeSession(session, config, regId);
                elseif ~isempty(returned) && ~strcmp(returned, sessionId)
                    obj.unrouteSession(session, previous);
                    session.SessionId = returned;
                    previous = obj.routeSession(session, config, regId);
                end
                obj.configureHostPolicyPreCheck(session, config.HostPolicyPreCheck);
            catch me
                if ~isempty(session)
                    obj.unrouteSession(session, previous);
                end
                if ~isempty(regId) && obj.TokenProviders.isKey(regId)
                    obj.TokenProviders.remove(regId);
                end
                rethrow(me);
            end
            if ~isempty(config.OnMcpAuthRequest)
                obj.registerMcpAuthInterest(session);
            end
        end

        function session = resumeSession(obj, sessionId, config)
            %resumeSession  Reconnect to a previously disconnected session.
            %
            %   session = client.resumeSession('abc-123');
            %   session = client.resumeSession('abc-123', copilot.SessionConfig( ...
            %       'DisableResume', true, 'AllowTranscriptRecovery', true));
            if nargin < 3 || isempty(config)
                config = copilot.SessionConfig();
            end
            sessionId = char(sessionId);
            obj.assertRunning();
            validateHostPolicyPreCheck(config.HostPolicyPreCheck);

            params = config.toStruct();
            params.sessionId = sessionId;
            if config.DisableResume
                params.disableResume = true;
            end
            if config.ContinuePendingWork
                params.continuePendingWork = true;
            end
            if config.AllowTranscriptRecovery
                params.allowTranscriptRecovery = true;
            end
            if config.ClearDefaultProvider && isempty(config.DefaultProvider)
                params.defaultProvider = NaN;  % encoded as JSON null
            end
            obj.assertModeAllows(params);
            regId = obj.registerTokenProvider(config);
            if ~isempty(regId)
                params.gitHubTokenProviderRegistrationId = regId;
            end

            wire = copilot.groupSessionParams(params, true, obj.isEmptyMode());
            session = copilot.CopilotSession(obj.RpcClient, sessionId, config);
            previous = obj.routeSession(session, config, regId);
            try
                result = obj.sendSessionRequest('session.resume', wire, regId);
                if isfield(result, 'sessionId') && ~strcmp(char(result.sessionId), sessionId)
                    obj.unrouteSession(session, previous);
                    session.SessionId = char(result.sessionId);
                    previous = obj.routeSession(session, config, regId);
                end
                obj.configureHostPolicyPreCheck(session, config.HostPolicyPreCheck);
            catch me
                obj.unrouteSession(session, previous);
                if ~isempty(regId) && obj.TokenProviders.isKey(regId)
                    obj.TokenProviders.remove(regId);
                end
                rethrow(me);
            end
            if ~isempty(config.OnMcpAuthRequest)
                obj.registerMcpAuthInterest(session);
            end
        end

        function result = listCommands(obj, varargin)
            %listCommands  List the runtime's built-in slash commands (experimental).
            %
            %   catalog = client.listCommands();
            %   catalog = client.listCommands('IncludeUnavailable', true);
            %
            %   Calls the server-scoped commands.list (no session; not the
            %   session-scoped session.commands.list).  By default commands
            %   that need session state, authentication, or a synced session
            %   are omitted; 'IncludeUnavailable' returns the complete catalog
            %   with its argument grammar.  'ForgeAgentEnabled' evaluates
            %   availability as if the forge agent were enabled.  Returns a
            %   struct whose commands field lists SlashCommandInfo entries
            %   (name, description, kind, allowDuringAgentExecution, and
            %   optional aliases, input, experimental, ...).
            p = inputParser;
            p.addParameter('IncludeUnavailable', []);
            p.addParameter('ForgeAgentEnabled', []);
            p.parse(varargin{:});
            obj.assertRunning();
            params = struct();
            if ~isempty(p.Results.IncludeUnavailable)
                params.includeUnavailable = logical(p.Results.IncludeUnavailable);
            end
            if ~isempty(p.Results.ForgeAgentEnabled)
                params.forgeAgentEnabled = logical(p.Results.ForgeAgentEnabled);
            end
            result = obj.RpcClient.request('commands.list', params, 15);
        end

        function prompt = getContextBoardConsolidationPrompt(obj)
            %getContextBoardConsolidationPrompt  Context board consolidation prompt (experimental).
            %
            %   prompt = client.getContextBoardConsolidationPrompt();
            %
            %   Calls contextBoard.getConsolidationPrompt and returns the
            %   runtime-owned instructions for an agent that consolidates a
            %   session context board.
            obj.assertRunning();
            result = obj.RpcClient.request('contextBoard.getConsolidationPrompt', struct(), 15);
            prompt = char(fieldOr(result, 'prompt', ''));
        end

        function count = processEvents(obj, seconds)
            %processEvents  Dispatch incoming messages for up to SECONDS.
            %
            %   client.processEvents(5);
            %
            %   Runs session event handlers, custom tools, permission and
            %   other callbacks.  GNU Octave has no timers, so after send()
            %   call processEvents (or use sendAndWait) to receive events; in
            %   MATLAB a timer also delivers them while MATLAB is idle.
            if nargin < 2
                seconds = 0;
            end
            obj.assertRunning();
            count = 0;
            started = tic;
            while true
                count = count + obj.RpcClient.pump(max(0, seconds - toc(started)));
                if toc(started) >= seconds
                    return;
                end
            end
        end

        function clearManagedSettingsCache(obj)
            %clearManagedSettingsCache  Clear cached enterprise managed settings.
            %
            %   client.clearManagedSettingsCache();   % managedSettings.clearCache
            obj.assertRunning();
            obj.RpcClient.request('managedSettings.clearCache', struct(), 15);
        end

        function result = mcpSecretsSave(obj, secretId, value, configDir)
            %mcpSecretsSave  Save a legacy MCP credential in the runtime secret store.
            %
            %   result = client.mcpSecretsSave('my-server-token', token);
            %   result = client.mcpSecretsSave('my-server-token', token, configDir);
            %
            %   Calls mcp.secrets.save (Copilot CLI 1.0.116 or newer).  VALUE is
            %   a credential and is never logged.  CONFIGDIR defaults to the
            %   runtime's configuration directory.  Returns a
            %   copilot.McpSecretsSaveResult: UsedKeychain is true when the OS
            %   keychain stored the credential and false for the file backend.
            if nargin < 4
                configDir = '';
            end
            secretId = char(secretId);
            value = char(value);
            configDir = char(configDir);
            obj.assertRunning();
            params = struct('secretId', secretId, 'value', value);
            if ~isempty(configDir)
                params.configDir = configDir;
            end
            result = copilot.McpSecretsSaveResult.fromStruct( ...
                obj.RpcClient.request('mcp.secrets.save', params, 15));
        end

        function mcpSecretsDelete(obj, secretId, configDir)
            %mcpSecretsDelete  Delete a legacy MCP credential from the secret store.
            %
            %   client.mcpSecretsDelete('my-server-token');   % mcp.secrets.delete
            %
            %   Requires Copilot CLI 1.0.116 or newer.
            if nargin < 3
                configDir = '';
            end
            secretId = char(secretId);
            configDir = char(configDir);
            obj.assertRunning();
            params = struct('secretId', secretId);
            if ~isempty(configDir)
                params.configDir = configDir;
            end
            obj.RpcClient.request('mcp.secrets.delete', params, 15);
        end

        function mcpSecretsDeleteServer(obj, serverName, configDir)
            %mcpSecretsDeleteServer  Delete the legacy credentials of an MCP server.
            %
            %   client.mcpSecretsDeleteServer('my-server');   % mcp.secrets.deleteServer
            %
            %   Deletes every credential indexed for the server.  Requires
            %   Copilot CLI 1.0.116 or newer.
            if nargin < 3
                configDir = '';
            end
            serverName = char(serverName);
            configDir = char(configDir);
            obj.assertRunning();
            params = struct('serverName', serverName);
            if ~isempty(configDir)
                params.configDir = configDir;
            end
            obj.RpcClient.request('mcp.secrets.deleteServer', params, 15);
        end

        function result = extensionApprovalsGrant(obj, sessionId, requestId)
            %extensionApprovalsGrant  Persist a pending plugin extension approval.
            %
            %   result = client.extensionApprovalsGrant(session.SessionId, requestId);
            %
            %   Calls permissions.extensionApprovals.grant (Copilot CLI 1.0.116
            %   or newer) to store the pending extension permission request
            %   REQUESTID as a user-scoped approval before the host answers it.
            %   Returns a copilot.PermissionsExtensionApprovalsGrantResult
            %   (Granted, Approval).
            sessionId = char(sessionId);
            requestId = char(requestId);
            obj.assertRunning();
            result = copilot.PermissionsExtensionApprovalsGrantResult.fromStruct( ...
                obj.RpcClient.request('permissions.extensionApprovals.grant', ...
                    struct('sessionId', sessionId, 'requestId', requestId), 15));
        end

        function result = extensionApprovalsList(obj, sessionId)
            %extensionApprovalsList  List user-scoped plugin extension approvals.
            %
            %   result = client.extensionApprovalsList();
            %   result = client.extensionApprovalsList(session.SessionId);
            %
            %   Calls permissions.extensionApprovals.list (Copilot CLI 1.0.116 or
            %   newer).  SESSIONID selects an attached session whose configuration
            %   profile to list.  Returns a
            %   copilot.PermissionsExtensionApprovalsListResult whose Approvals
            %   is a cell of copilot.PermissionsExtensionApproval.
            if nargin < 2
                sessionId = '';
            end
            sessionId = char(sessionId);
            obj.assertRunning();
            params = struct();
            if ~isempty(sessionId)
                params.sessionId = sessionId;
            end
            result = copilot.PermissionsExtensionApprovalsListResult.fromStruct( ...
                obj.RpcClient.request('permissions.extensionApprovals.list', params, 15));
        end

        function result = extensionApprovalsRevoke(obj, extensionName, installationKey, sessionId)
            %extensionApprovalsRevoke  Revoke one plugin extension approval.
            %
            %   result = client.extensionApprovalsRevoke(approval.ExtensionName, ...
            %       approval.InstallationKey);
            %
            %   Calls permissions.extensionApprovals.revoke (Copilot CLI 1.0.116
            %   or newer).  Pass the approval's InstallationKey unchanged.
            %   SESSIONID selects an attached session's configuration profile.
            %   Returns a copilot.PermissionsExtensionApprovalsRevokeResult
            %   (Revoked).
            if nargin < 4
                sessionId = '';
            end
            extensionName = char(extensionName);
            installationKey = char(installationKey);
            sessionId = char(sessionId);
            obj.assertRunning();
            params = struct('extensionName', extensionName, ...
                'installationKey', installationKey);
            if ~isempty(sessionId)
                params.sessionId = sessionId;
            end
            result = copilot.PermissionsExtensionApprovalsRevokeResult.fromStruct( ...
                obj.RpcClient.request('permissions.extensionApprovals.revoke', params, 15));
        end

        function metadata = getSessionMetadata(obj, sessionId)
            %getSessionMetadata  Retrieve metadata for a session.
            %
            %   meta = client.getSessionMetadata('abc-123');
            sessionId = char(sessionId);
            obj.assertRunning();
            metadata = obj.RpcClient.request('session.getMetadata', ...
                struct('sessionId', sessionId), 15);
        end

        function setForegroundSessionId(obj, sessionId)
            %setForegroundSessionId  Mark a session as the foreground session.
            sessionId = char(sessionId);
            obj.assertRunning();
            result = obj.RpcClient.request('session.setForeground', ...
                struct('sessionId', sessionId), 10);
            if isfield(result, 'success') && ~result.success
                errMsg = 'Unknown error';
                if isfield(result, 'error')
                    errMsg = result.error;
                end
                error('copilot:setForegroundFailed', ...
                    'Failed to set foreground session: %s', errMsg);
            end
        end

        function sessions = listSessions(obj, filter)
            %listSessions  List active sessions, optionally filtered.
            %
            %   list = client.listSessions();
            if nargin < 2
                filter = struct();
            end
            obj.assertRunning();
            sessions = obj.RpcClient.request('session.list', filter, 15);
        end

        function deleteSession(obj, sessionId)
            %deleteSession  Permanently delete a session.
            sessionId = char(sessionId);
            obj.assertRunning();
            obj.RpcClient.request('session.delete', ...
                struct('sessionId', sessionId), 15);
            if obj.Sessions.isKey(sessionId)
                obj.Sessions.remove(sessionId);
            end
        end

        function response = ping(obj, message)
            %ping  Send a ping and wait for the pong.
            %
            %   resp = client.ping('hello');
            if nargin < 2
                message = 'ping';
            end
            message = char(message);
            obj.assertRunning();
            response = obj.RpcClient.request('ping', ...
                struct('message', message), 10);
        end

        function status = getStatus(obj)
            %getStatus  Return the CLI server status.
            obj.assertRunning();
            status = obj.RpcClient.request('status.get', struct(), 10);
        end

        function authStatus = getAuthStatus(obj)
            %getAuthStatus  Return the current authentication status.
            obj.assertRunning();
            authStatus = obj.RpcClient.request('auth.getStatus', struct(), 10);
        end

        function models = listModels(obj)
            %listModels  Return available models.
            obj.assertRunning();
            models = obj.RpcClient.request('models.list', struct(), 15);
        end

        function sid = getLastSessionId(obj)
            %getLastSessionId  Return the last-used session identifier.
            obj.assertRunning();
            result = obj.RpcClient.request('session.getLastId', struct(), 10);
            sid = '';
            if isfield(result, 'sessionId')
                sid = result.sessionId;
            end
        end

        function sid = getForegroundSessionId(obj)
            %getForegroundSessionId  Return the foreground session identifier.
            obj.assertRunning();
            result = obj.RpcClient.request('session.getForeground', struct(), 10);
            sid = '';
            if isfield(result, 'sessionId')
                sid = result.sessionId;
            end
        end

        function delete(obj)
            %delete  Destructor -- ensures the process is cleaned up.
            obj.stop();
        end
    end

    % ------------------------------------------------------------------ %
    %  Private helpers
    % ------------------------------------------------------------------ %
    methods (Access = private)
        function assertRunning(obj)
            if ~obj.IsRunning
                error('copilot:notRunning', ...
                    'Client is not running. Call start() first.');
            end
        end

        function cliPath = resolveCliPath(obj)
            %resolveCliPath  Determine the CLI executable path.
            cliPath = obj.Options.CliPath;
            if isempty(cliPath)
                cliPath = getenv('COPILOT_CLI_PATH');
            end
            if isempty(cliPath)
                if ispc
                    [rc, out] = system('where copilot 2>nul');
                else
                    [rc, out] = system('which copilot 2>/dev/null');
                end
                if rc == 0
                    % Take the first result when several are found.
                    lines = regexp(strtrim(out), '\r?\n', 'split');
                    cliPath = strtrim(lines{1});
                end
            end
            if isempty(cliPath)
                error('copilot:cliNotFound', ...
                    ['Copilot CLI not found. Set Options.CliPath, ', ...
                     'the COPILOT_CLI_PATH environment variable, or ', ...
                     'ensure "copilot" is on the system PATH.']);
            end
            if any(cliPath == '/' | cliPath == '\') && exist(cliPath, 'file') == 0
                error('copilot:cliNotFound', 'Copilot CLI not found at "%s".', cliPath);
            end
        end

        function args = buildCliArgs(obj)
            %buildCliArgs  Assemble CLI arguments (headless stdio server).
            args = {'--headless', '--no-auto-update', '--stdio'};
            if ~isempty(obj.Options.LogLevel)
                args{end+1} = '--log-level';
                args{end+1} = obj.Options.LogLevel;
            end
            if ~isempty(obj.Options.GitHubToken)
                args{end+1} = '--github-token';
                args{end+1} = obj.Options.GitHubToken;
            end
            if obj.Options.UseLoggedInUser
                args{end+1} = '--use-logged-in-user';
            end
            if obj.Options.Remote
                args{end+1} = '--remote';
            end
            args = [args, obj.Options.CliArgs];
        end

        function cleanup(obj)
            %cleanup  Close the connection and end the CLI process.
            if ~isempty(obj.RpcClient)
                try
                    obj.RpcClient.stop();
                catch
                end
                obj.RpcClient = [];
            end
            if ~isempty(obj.Process)
                try
                    obj.Process.destroyForcibly();
                catch
                end
                obj.Process = [];
            end
            sessionIds = obj.Sessions.keys();
            for i = 1:numel(sessionIds)
                try
                    session = obj.Sessions(sessionIds{i});
                    session.disconnect();
                catch
                end
            end
            obj.Sessions = containers.Map('KeyType', 'char', 'ValueType', 'any');
        end

        % -------------------------------------------------------------- %
        %  SDK protocol 4 handshake and session helpers
        % -------------------------------------------------------------- %

        function version = negotiateProtocol(obj)
            %negotiateProtocol  connect (with clientInfo), falling back to ping.
            params = struct();
            info = obj.clientInfoToWire();
            if ~isempty(info)
                params.clientInfo = info;
            end
            try
                % The first start of a CLI can unpack its runtime first.
                result = obj.RpcClient.request('connect', params, 60);
            catch me
                lastError = obj.RpcClient.LastError;
                isUnknown = isstruct(lastError) && ( ...
                    (isfield(lastError, 'code') && lastError.code == -32601) || ...
                    (isfield(lastError, 'message') && ...
                     strcmp(lastError.message, 'Unhandled method connect')));
                if ~isUnknown
                    rethrow(me);
                end
                result = obj.RpcClient.request('ping', struct('message', 'ping'), 30);
            end
            version = [];
            if isstruct(result) && isfield(result, 'protocolVersion') ...
                    && ~isempty(result.protocolVersion)
                version = double(result.protocolVersion);
            end
        end

        function verifyProtocolVersion(~, serverVersion)
            %verifyProtocolVersion  Accept exactly SDK protocol version 4.
            supported = copilot.SdkProtocolVersion.VERSION;
            if isempty(serverVersion)
                error('copilot:protocolMismatch', ...
                    ['SDK protocol version mismatch: SDK supports version %d, ' ...
                     'but server does not report a protocol version. ' ...
                     'Please update your SDK or server to ensure compatibility.'], ...
                    supported);
            end
            if serverVersion < copilot.SdkProtocolVersion.MIN_VERSION ...
                    || serverVersion > copilot.SdkProtocolVersion.MAX_VERSION
                error('copilot:protocolMismatch', ...
                    ['SDK protocol version mismatch: SDK supports version %d, ' ...
                     'but server reports version %d. ' ...
                     'Please update your SDK or server to ensure compatibility.'], ...
                    supported, serverVersion);
            end
        end

        function info = clientInfoToWire(obj)
            %clientInfoToWire  clientInfo for connect; [] when every field is empty.
            info = [];
            source = obj.Options.ClientInfo;
            if ~isstruct(source)
                return;
            end
            names = {'EditorName', 'editorName'; 'EditorVersion', 'editorVersion'; ...
                     'ExtensionName', 'extensionName'; ...
                     'ExtensionVersion', 'extensionVersion'};
            wire = struct();
            for i = 1:size(names, 1)
                value = '';
                if isfield(source, names{i, 1})
                    value = source.(names{i, 1});
                elseif isfield(source, names{i, 2})
                    value = source.(names{i, 2});
                end
                if ~isempty(value)
                    wire.(names{i, 2}) = char(value);
                end
            end
            if ~isempty(fieldnames(wire))
                info = wire;
            end
        end

        function tf = isEmptyMode(obj)
            tf = strcmp(obj.Options.Mode, 'empty');
        end

        function assertModeAllows(obj, params)
            %assertModeAllows  Empty mode requires an explicit tool allowlist.
            if obj.isEmptyMode() && ~isfield(params, 'availableTools')
                error('copilot:emptyModeRequiresTools', ...
                    ['Client mode ''empty'' requires SessionConfig ''AvailableTools'' ' ...
                     'on every session create and resume.']);
            end
        end

        function regId = registerTokenProvider(obj, config)
            %registerTokenProvider  Register config.GitHubTokenProvider, if any.
            regId = '';
            if isempty(config.GitHubTokenProvider)
                return;
            end
            regId = newUuid();
            if isempty(regId)
                % Registration ids only need to be unique within this client.
                regId = sprintf('token-provider-%d-%d', obj.TokenProviders.Count + 1, ...
                    round(now * 864e5));
            end
            obj.TokenProviders(regId) = config.GitHubTokenProvider;
        end

        function result = sendSessionRequest(obj, method, params, regId)
            %sendSessionRequest  Send session.create/resume; keep failure details.
            obj.LastPolicyHelperFailure = [];
            try
                result = obj.RpcClient.request(method, params, 30);
            catch me
                obj.LastPolicyHelperFailure = ...
                    copilot.PolicyHelperFailure.fromRpcError(obj.RpcClient.LastError);
                if ~isempty(regId) && obj.TokenProviders.isKey(regId)
                    obj.TokenProviders.remove(regId);
                end
                rethrow(me);
            end
        end

        function previous = routeSession(obj, session, config, regId)
            %routeSession  Track a session and its callbacks; return the one it replaces.
            sessionId = session.SessionId;
            previous = [];
            if obj.Sessions.isKey(sessionId)
                previous = struct('Session', obj.Sessions(sessionId), 'Callbacks', []);
                if obj.SessionCallbacks.isKey(sessionId)
                    previous.Callbacks = obj.SessionCallbacks(sessionId);
                end
            end
            obj.SessionCallbacks(sessionId) = struct( ...
                'ShellAuthentication', {config.OnShellAuthenticationRequest}, ...
                'UserInput',           {config.OnUserInputRequest}, ...
                'StoreMemory',         {config.StoreMemory}, ...
                'SubagentStart',       {config.OnSubagentStart}, ...
                'SubagentStop',        {config.OnSubagentStop});
            session.CloseCallback = @() obj.releaseSession(session, regId);
            obj.Sessions(sessionId) = session;
        end

        function unrouteSession(obj, session, previous)
            %unrouteSession  Undo routeSession after a failed create/resume.
            sessionId = session.SessionId;
            session.CloseCallback = [];
            if ~obj.isRouted(session)
                return;
            end
            if isempty(previous)
                obj.Sessions.remove(sessionId);
                if obj.SessionCallbacks.isKey(sessionId)
                    obj.SessionCallbacks.remove(sessionId);
                end
            else
                obj.Sessions(sessionId) = previous.Session;
                if ~isempty(previous.Callbacks)
                    obj.SessionCallbacks(sessionId) = previous.Callbacks;
                end
            end
        end

        function releaseSession(obj, session, regId)
            %releaseSession  Drop the registrations of a detached session.
            sessionId = session.SessionId;
            if obj.isRouted(session)
                obj.Sessions.remove(sessionId);
                if obj.SessionCallbacks.isKey(sessionId)
                    obj.SessionCallbacks.remove(sessionId);
                end
            end
            if ~isempty(regId) && obj.TokenProviders.isKey(regId)
                obj.TokenProviders.remove(regId);
            end
        end

        function tf = isRouted(obj, session)
            %isRouted  True when SESSION is the object registered under its id.
            tf = false;
            if obj.Sessions.isKey(session.SessionId)
                current = obj.Sessions(session.SessionId);
                tf = current.isSameAs(session);
            end
        end

        function routeNotification(obj, method, params)
            %routeNotification  Deliver session.event notifications to their session.
            if ~strcmp(method, 'session.event') || ~isstruct(params)
                return;
            end
            sessionId = fieldOr(params, 'sessionId', '');
            if ~ischar(sessionId) || isempty(sessionId) || ~obj.Sessions.isKey(sessionId) ...
                    || ~isfield(params, 'event')
                return;
            end
            session = obj.Sessions(sessionId);
            session.dispatchEvent(params.event);
        end

        function configureHostPolicyPreCheck(~, session, option)
            %configureHostPolicyPreCheck  Enable the pre-check when the runtime supports it.
            if isempty(option)
                return;
            end
            capabilities = session.getPermissionCapabilities();
            if ~(isstruct(capabilities) && isfield(capabilities, 'hostPolicyPreCheck') ...
                    && isequal(capabilities.hostPolicyPreCheck, true))
                return;
            end
            settings = struct('enabled', true, ...
                'policyRevision', hostPolicyMember(option, 'PolicyRevision', 'policyRevision'));
            session.configurePermissions(struct('hostPolicyPreCheck', settings));
        end

        function registerMcpAuthInterest(obj, session)
            %registerMcpAuthInterest  Ask the runtime for mcp.oauth_required events.
            %
            %   Best-effort: runtimes without session.eventLog.registerInterest
            %   keep their own OAuth flow.
            try
                obj.RpcClient.request('session.eventLog.registerInterest', struct( ...
                    'sessionId', session.SessionId, 'eventType', 'mcp.oauth_required'), 15);
            catch me
                warning('copilot:mcpAuthInterest', ...
                    'MCP OAuth handler not registered with the runtime: %s', me.message);
            end
        end

        function handler = sessionCallback(obj, params, name)
            handler = [];
            sessionId = fieldOr(params, 'sessionId', '');
            if ~isempty(sessionId) && obj.SessionCallbacks.isKey(sessionId)
                callbacks = obj.SessionCallbacks(sessionId);
                handler = callbacks.(name);
            end
        end

        function session = sessionFor(obj, params)
            session = [];
            sessionId = fieldOr(params, 'sessionId', '');
            if ischar(sessionId) && ~isempty(sessionId) && obj.Sessions.isKey(sessionId)
                session = obj.Sessions(sessionId);
            end
        end

        % -------------------------------------------------------------- %
        %  Server-to-client requests
        % -------------------------------------------------------------- %

        function registerRequestHandlers(obj)
            % Requests that remain JSON-RPC requests in SDK protocol 4.  Custom
            % tool calls and permission prompts are not requests: they arrive
            % as session events (see CopilotSession).
            rpc = obj.RpcClient;
            rpc.onRequest('gitHubToken.getToken', @(p) obj.handleGitHubToken(p));
            rpc.onRequest('userInput.request', @(p) obj.handleUserInput(p));
            rpc.onRequest('exitPlanMode.request', @(p) obj.handleExitPlanMode(p));
            rpc.onRequest('hostPolicy.preCheck', @(p) obj.handleHostPolicyPreCheck(p));
            % Sent only for sessions that ask for them; answered like the Node
            % SDK without handlers.
            rpc.onRequest('autoModeSwitch.request', @(p) struct('response', 'no'));
            rpc.onRequest('systemMessage.transform', @(p) echoSections(p));
            rpc.onRequest('shellAuthentication.request', ...
                @(p) obj.handleShellAuthentication(p));
            % Prompts are answered synchronously, so nothing is pending.
            rpc.onRequest('shellAuthentication.cancel', @(p) struct());
            rpc.onRequest('memoryStore.store', @(p) obj.handleMemoryStore(p));
            rpc.onRequest('hooks.invoke', @(p) obj.handleHooksInvoke(p));
            rpc.onRequest('network.resolveProxy', ...
                @(p) obj.handleNetwork('resolveProxy', p));
            rpc.onRequest('network.authenticateNegotiate', ...
                @(p) obj.handleNetwork('authenticateNegotiate', p));
            rpc.onRequest('network.authenticateBasic', ...
                @(p) obj.handleNetwork('authenticateBasic', p));
        end

        function result = handleGitHubToken(obj, params)
            %handleGitHubToken  Answer gitHubToken.getToken.
            regId = fieldOr(params, 'registrationId', '');
            if isempty(regId) || ~obj.TokenProviders.isKey(regId)
                error('copilot:noTokenProvider', ...
                    'No GitHub token provider is registered for "%s".', regId);
            end
            provider = obj.TokenProviders(regId);
            token = provider(params);
            if isempty(token)
                result = struct('kind', 'cancelled');
            elseif ischar(token) || isstring(token)
                result = struct('kind', 'token', 'accessToken', char(token));
            else
                result = token;
                if ~isfield(result, 'kind')
                    result.kind = 'token';
                end
            end
        end

        function result = handleUserInput(obj, params)
            %handleUserInput  Answer userInput.request (the ask_user tool).
            %
            %   The handler receives a copilot.UserInputRequest and returns a
            %   copilot.UserInputResponse (or a struct with the wire fields).
            handler = obj.sessionCallback(params, 'UserInput');
            if isempty(handler)
                error('copilot:noUserInputHandler', ...
                    'User input requested but no handler registered.');
            end
            reply = handler(copilot.UserInputRequest.fromStruct(params));
            if isa(reply, 'copilot.UserInputResponse')
                result = reply.toStruct();
            else
                result = reply;
            end
        end

        function result = handleExitPlanMode(obj, params)
            %handleExitPlanMode  Answer exitPlanMode.request (approves by default).
            session = obj.sessionFor(params);
            if isempty(session)
                result = struct('approved', true);
            else
                result = session.handleExitPlanMode(params);
            end
        end

        function result = handleHostPolicyPreCheck(obj, params)
            %handleHostPolicyPreCheck  Route hostPolicy.preCheck to its session.
            session = obj.sessionFor(params);
            if isempty(session) || ~session.hasHostPolicyPreCheck()
                error('copilot:invalidRequest', 'Host policy pre-check owner is unavailable');
            end
            result = session.handleHostPolicyPreCheck(params);
        end

        function result = handleShellAuthentication(obj, params)
            %handleShellAuthentication  Answer shellAuthentication.request.
            result = struct('action', 'cancel');
            handler = obj.sessionCallback(params, 'ShellAuthentication');
            if isempty(handler)
                return;
            end
            reply = handler(params);
            if ischar(reply) || isstring(reply)
                result = struct('action', 'accept', 'value', char(reply));
            elseif isstruct(reply) && isfield(reply, 'action')
                result = reply;
            end
        end

        function result = handleMemoryStore(obj, params)
            %handleMemoryStore  Answer memoryStore.store (replies null).
            handler = obj.sessionCallback(params, 'StoreMemory');
            if isempty(handler)
                error('copilot:noMemoryStore', 'Memory store owner is unavailable.');
            end
            handler(params);
            result = [];
        end

        function result = handleHooksInvoke(obj, params)
            %handleHooksInvoke  Answer hooks.invoke for sub-agent lifecycle hooks.
            result = struct();
            switch fieldOr(params, 'hookType', '')
                case 'subagentStart'
                    handler = obj.sessionCallback(params, 'SubagentStart');
                case 'subagentStop'
                    handler = obj.sessionCallback(params, 'SubagentStop');
                otherwise
                    handler = [];
            end
            if isempty(handler)
                return;
            end
            output = handler(fieldOr(params, 'input', struct()));
            if ~isempty(output)
                result = struct('output', output);
            end
        end

        function result = handleNetwork(obj, kind, params)
            %handleNetwork  Answer network.* callbacks ({} declines).
            result = struct();
            network = obj.Options.Network;
            if ~isstruct(network)
                return;
            end
            switch kind
                case 'resolveProxy'
                    if isfield(network, 'ResolveProxy') && ~isempty(network.ResolveProxy)
                        proxy = network.ResolveProxy(fieldOr(params, 'url', ''));
                        if ~isempty(proxy)
                            result = struct('proxy', char(proxy));
                        end
                    end
                case 'authenticateNegotiate'
                    if isfield(network, 'AuthenticateNegotiate') ...
                            && ~isempty(network.AuthenticateNegotiate)
                        token = network.AuthenticateNegotiate(fieldOr(params, 'spn', ''));
                        if ~isempty(token)
                            result = struct('token', char(token));
                        end
                    end
                case 'authenticateBasic'
                    if isfield(network, 'AuthenticateBasic') ...
                            && ~isempty(network.AuthenticateBasic)
                        credentials = network.AuthenticateBasic( ...
                            fieldOr(params, 'proxy', ''), ...
                            fieldOr(params, 'realm', ''), ...
                            logical(fieldOr(params, 'previousRejected', false)));
                        if isstruct(credentials) && ~isempty(fieldnames(credentials))
                            result = credentials;
                        end
                    end
            end
        end

        function tf = hasNetworkCallbacks(obj)
            network = obj.Options.Network;
            tf = isstruct(network) && ( ...
                (isfield(network, 'ResolveProxy') && ~isempty(network.ResolveProxy)) || ...
                (isfield(network, 'AuthenticateNegotiate') && ~isempty(network.AuthenticateNegotiate)) || ...
                (isfield(network, 'AuthenticateBasic') && ~isempty(network.AuthenticateBasic)));
        end

        function params = networkProviderParams(obj)
            %networkProviderParams  network.setProvider params ({} marks a callback).
            network = obj.Options.Network;
            params = struct();
            if isfield(network, 'Scope') && ~isempty(network.Scope)
                params.scope = char(network.Scope);
            end
            if isfield(network, 'ResolveProxy') && ~isempty(network.ResolveProxy)
                params.resolveProxy = struct();
            end
            if isfield(network, 'AuthenticateNegotiate') && ~isempty(network.AuthenticateNegotiate)
                params.authenticateNegotiate = struct();
            end
            if isfield(network, 'AuthenticateBasic') && ~isempty(network.AuthenticateBasic)
                params.authenticateBasic = struct();
            end
        end

        function ctx = getTraceContext(obj)
            %getTraceContext  Invoke the OnGetTraceContext provider.
            ctx = struct();
            if ~isempty(obj.Options.OnGetTraceContext)
                try
                    ctx = obj.Options.OnGetTraceContext();
                catch
                    ctx = struct();
                end
            end
        end
    end
end

function value = fieldOr(s, name, default)
%fieldOr  s.(name) when present and non-empty, otherwise default.
    value = default;
    if isstruct(s) && isfield(s, name) && ~isempty(s.(name))
        value = s.(name);
    end
end

function tf = isOctave()
    tf = exist('OCTAVE_VERSION', 'builtin') ~= 0;
end

function result = echoSections(params)
%echoSections  systemMessage.transform answer that keeps every section.
    sections = struct();
    if isstruct(params) && isfield(params, 'sections') && isstruct(params.sections)
        sections = params.sections;
    end
    result = struct('sections', sections);
end

function id = newUuid()
%newUuid  A random UUID, or '' when no suitable entropy source exists.
%
%   MATLAB seeds rand identically in every session, so only Java's
%   generator is used there; GNU Octave seeds rand from system entropy.
    id = '';
    if usejava('jvm')
        try
            uuid = java.util.UUID.randomUUID();
            id = char(uuid.toString());
            return;
        catch
        end
    end
    if isOctave()
        bytes = randi([0 255], 1, 16);
        bytes(7) = bitor(bitand(bytes(7), 15), 64);    % version 4
        bytes(9) = bitor(bitand(bytes(9), 63), 128);   % RFC 4122 variant
        hex = lower(reshape(dec2hex(bytes, 2)', 1, []));
        id = [hex(1:8) '-' hex(9:12) '-' hex(13:16) '-' hex(17:20) '-' hex(21:32)];
    end
end

function validateHostPolicyPreCheck(option)
%validateHostPolicyPreCheck  Check SessionConfig 'HostPolicyPreCheck'.
    if isempty(option)
        return;
    end
    revision = hostPolicyMember(option, 'PolicyRevision', 'policyRevision');
    handler = hostPolicyMember(option, 'OnRequest', 'onRequest');
    valid = isnumeric(revision) && isscalar(revision) && isreal(revision) ...
        && revision >= 0 && revision <= 9007199254740991 && revision == fix(revision) ...
        && isa(handler, 'function_handle');
    if ~valid
        error('copilot:invalidHostPolicyPreCheck', ...
            ['HostPolicyPreCheck must be struct(''PolicyRevision'', <integer from 0 ' ...
             'to 2^53-1>, ''OnRequest'', @(request) ...).']);
    end
end

function value = hostPolicyMember(option, name, wireName)
    value = [];
    if isstruct(option) && isscalar(option)
        if isfield(option, name)
            value = option.(name);
        elseif isfield(option, wireName)
            value = option.(wireName);
        end
    end
end

function process = spawnJavaProcess(command, args, cwd, env)
%spawnJavaProcess  Start the CLI with java.lang.ProcessBuilder (MATLAB).
    commandList = java.util.ArrayList();
    commandList.add(java.lang.String(command));
    for i = 1:numel(args)
        commandList.add(java.lang.String(args{i}));
    end
    builder = java.lang.ProcessBuilder(commandList);
    % Nothing reads the CLI's stderr: discard it so a full pipe never
    % blocks the CLI.
    if ispc
        builder.redirectError(java.io.File('NUL'));
    else
        builder.redirectError(java.io.File('/dev/null'));
    end
    if ~isempty(cwd)
        builder.directory(java.io.File(cwd));
    end
    % The CLI inherits this process's environment plus Options.Env.
    if isa(env, 'containers.Map') && env.Count > 0
        environment = builder.environment();
        names = env.keys();
        for i = 1:numel(names)
            environment.put(java.lang.String(names{i}), java.lang.String(env(names{i})));
        end
    end
    process = builder.start();
end

function transport = spawnPipeTransport(command, args, cwd, env)
%spawnPipeTransport  Start the CLI with popen2 (GNU Octave).
%
%   The child inherits Octave's environment (plus Options.Env), working
%   directory (Options.Cwd when set) and stderr.
    restore = cell(0, 2);
    if isa(env, 'containers.Map') && env.Count > 0
        names = env.keys();
        for i = 1:numel(names)
            restore(end+1, :) = {names{i}, getenv(names{i})}; %#ok<AGROW>
            setenv(names{i}, char(env(names{i})));
        end
    end
    previousDir = '';
    if ~isempty(cwd)
        previousDir = pwd();
        cd(cwd);
    end
    try
        [stdin, stdout, pid] = popen2(command, args);
    catch me
        restoreSpawnState(previousDir, restore);
        rethrow(me);
    end
    restoreSpawnState(previousDir, restore);
    if pid < 0
        error('copilot:spawnFailed', 'Failed to start the Copilot CLI "%s".', command);
    end
    transport = struct( ...
        'write',   @(bytes) pipeWrite(stdin, bytes), ...
        'read',    @() pipeRead(stdout), ...
        'isAlive', @() pipeAlive(pid), ...
        'close',   @() pipeClose(stdin, stdout, pid));
end

function restoreSpawnState(previousDir, restore)
    if ~isempty(previousDir)
        cd(previousDir);
    end
    for i = 1:size(restore, 1)
        setenv(restore{i, 1}, restore{i, 2});
    end
end

function pipeWrite(fid, bytes)
    fwrite(fid, uint8(bytes), 'uint8');
    fflush(fid);
end

function bytes = pipeRead(fid)
%pipeRead  The bytes available now (popen2 pipes do not block).
    [bytes, count] = fread(fid, 65536, 'uint8=>uint8');
    if count == 0
        bytes = uint8([]);
        fclear(fid);  % clear the EOF/EAGAIN state so later reads see new data
    else
        bytes = bytes(:)';
    end
end

function tf = pipeAlive(pid)
%pipeAlive  False once the CLI exited.  Windows builds of Octave cannot
%   poll a child without waiting, so there the process counts as alive and
%   requests rely on their timeouts.
    tf = true;
    if ~ispc
        exited = waitpid(pid, WNOHANG());
        tf = exited == 0;
    end
end

function pipeClose(stdin, stdout, pid)
    try
        fclose(stdin);  % EOF on stdin ends the CLI
    catch
    end
    if ~ispc
        started = tic;
        while toc(started) < 3 && waitpid(pid, WNOHANG()) == 0
            pause(0.05);
        end
        if waitpid(pid, WNOHANG()) == 0
            try
                kill(pid, 15);
            catch
            end
        end
    else
        try
            kill(pid, 9);
        catch
        end
    end
    try
        fclose(stdout);
    catch
    end
end
