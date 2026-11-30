classdef JsonRpcClient < handle
    % JsonRpcClient  JSON-RPC 2.0 over Content-Length framed stdio.
    %
    %   rpc = copilot.JsonRpcClient(transport);
    %   rpc.start();
    %   result = rpc.request('ping', struct('message', 'hi'));
    %   rpc.sendNotification('shutdown', struct());
    %   rpc.stop();
    %
    %   TRANSPORT is a java.lang.Process (MATLAB) or a struct of function
    %   handles: write(bytes) sends a uint8 row, read() returns the uint8 row
    %   of bytes available now (empty when none), and the optional isAlive()
    %   and close().  CopilotClient builds one from java.lang.ProcessBuilder in
    %   MATLAB and from popen2 in GNU Octave.
    %
    %   Messages are read by pump(): request() pumps until its response
    %   arrives, so server requests and notifications are handled while a
    %   request waits.  A handler may issue its own request(); the nested call
    %   pumps the same connection, so nothing deadlocks.  In MATLAB a timer
    %   also pumps while no request is waiting, so events keep arriving when
    %   the program is idle; GNU Octave has no timers, so events arrive while
    %   an SDK call pumps (requests, sendAndWait, CopilotClient.processEvents).

    properties (SetAccess = private)
        % The "error" object (code, message, data) of the last JSON-RPC
        % error response, or [] when the last request succeeded.
        LastError = []
    end

    properties (Access = private)
        Transport           % struct of function handles (write, read, isAlive, close)
        Buffer = uint8([])  % received bytes not yet parsed
        NextId = 1
        Pending             % containers.Map: id -> struct(done, result, error)
        Discard             % containers.Map: id -> true for requestNoWait ids
        Running = false
        Closed = false
        ReadTimer = []
        RequestHandlers     % containers.Map: method -> function handle
        Listeners = {}      % cell of struct(Id, Callback)
        NextListenerId = 1
        Depth = 0           % active pump() calls
    end

    methods
        function obj = JsonRpcClient(transport)
            %JsonRpcClient  Wrap a process or transport for JSON-RPC I/O.
            if isstruct(transport)
                obj.Transport = transport;
            else
                obj.Transport = javaProcessTransport(transport);
            end
            obj.Pending = containers.Map('KeyType', 'char', 'ValueType', 'any');
            obj.Discard = containers.Map('KeyType', 'char', 'ValueType', 'any');
            obj.RequestHandlers = containers.Map('KeyType', 'char', 'ValueType', 'any');
        end

        function onRequest(obj, method, handler)
            %onRequest  Answer server-to-client requests for METHOD.
            %
            %   rpc.onRequest('hooks.invoke', @(params) struct());
            %
            %   The handler receives the decoded params struct and returns the
            %   result ([] replies null).  Errors become JSON-RPC errors; an
            %   error with identifier 'copilot:invalidRequest' becomes -32600.
            obj.RequestHandlers(method) = handler;
        end

        function id = addNotificationListener(obj, callback)
            %addNotificationListener  Call CALLBACK(method, params) per notification.
            %
            %   id = rpc.addNotificationListener(@(method, params) disp(method));
            id = obj.NextListenerId;
            obj.NextListenerId = obj.NextListenerId + 1;
            obj.Listeners{end+1} = struct('Id', id, 'Callback', callback);
        end

        function removeNotificationListener(obj, id)
            %removeNotificationListener  Remove a listener added by addNotificationListener.
            keep = true(1, numel(obj.Listeners));
            for i = 1:numel(obj.Listeners)
                keep(i) = obj.Listeners{i}.Id ~= id;
            end
            obj.Listeners = obj.Listeners(keep);
        end

        function start(obj)
            %start  Begin processing messages.
            obj.Running = true;
            if ~isOctave() && usejava('jvm') && isempty(obj.ReadTimer)
                % Deliver messages while MATLAB is idle or paused.
                obj.ReadTimer = timer( ...
                    'ExecutionMode', 'fixedSpacing', ...
                    'Period',        0.05, ...
                    'BusyMode',      'drop', ...
                    'TimerFcn',      @(~, ~) obj.pumpInBackground(), ...
                    'ErrorFcn',      @(~, ~) []);
                start(obj.ReadTimer);
            end
        end

        function stop(obj)
            %stop  Stop processing messages and close the transport.
            obj.Running = false;
            if ~isempty(obj.ReadTimer)
                try
                    stop(obj.ReadTimer);
                    delete(obj.ReadTimer);
                catch
                end
                obj.ReadTimer = [];
            end
            if ~obj.Closed
                obj.Closed = true;
                if isfield(obj.Transport, 'close')
                    try
                        obj.Transport.close();
                    catch
                    end
                end
            end
        end

        function result = request(obj, method, params, timeout)
            %request  Send a JSON-RPC request and wait for the response.
            %
            %   result = rpc.request('ping', struct('message','hi'));
            %   result = rpc.request('session.create', cfg, 30);
            if nargin < 3
                params = struct();
            end
            if nargin < 4 || isempty(timeout)
                timeout = 30;
            end
            method = char(method);
            id = obj.NextId;
            obj.NextId = obj.NextId + 1;
            key = sprintf('%d', id);

            obj.Pending(key) = struct('done', false, 'result', [], 'error', []);
            obj.LastError = [];
            try
                obj.send(struct('jsonrpc', '2.0', 'id', id, 'method', method, ...
                    'params', params));
            catch me
                obj.Pending.remove(key);
                rethrow(me);
            end

            deadline = tic;
            while true
                entry = obj.Pending(key);
                if entry.done
                    obj.Pending.remove(key);
                    if ~isempty(entry.error)
                        obj.LastError = entry.error;
                        error('copilot:rpcError', 'JSON-RPC error %d: %s', ...
                            fieldOr(entry.error, 'code', 0), ...
                            char(fieldOr(entry.error, 'message', '')));
                    end
                    result = entry.result;
                    return;
                end
                if toc(deadline) >= timeout
                    obj.Pending.remove(key);
                    obj.Discard(key) = true;  % drop the response if it still arrives
                    error('copilot:timeout', ...
                        'JSON-RPC request "%s" timed out after %g seconds.', ...
                        method, timeout);
                end
                obj.pump(0.05);
            end
        end

        function id = requestNoWait(obj, method, params)
            %requestNoWait  Send a JSON-RPC request without waiting for its response.
            %
            %   Used to answer session events from inside the message loop.
            %   The response (including an error) is ignored when it arrives.
            if nargin < 3
                params = struct();
            end
            id = obj.NextId;
            obj.NextId = obj.NextId + 1;
            obj.Discard(sprintf('%d', id)) = true;
            obj.send(struct('jsonrpc', '2.0', 'id', id, 'method', char(method), ...
                'params', params));
        end

        function sendNotification(obj, method, params)
            %sendNotification  Send a JSON-RPC notification (no response expected).
            if nargin < 3
                params = struct();
            end
            obj.send(struct('jsonrpc', '2.0', 'method', char(method), 'params', params));
        end

        function count = pump(obj, waitSeconds)
            %pump  Read and dispatch incoming messages.
            %
            %   count = rpc.pump(waitSeconds) dispatches every complete message
            %   received so far, waiting up to WAITSECONDS for the first one.
            %   Returns the number of messages dispatched.
            if nargin < 2
                waitSeconds = 0;
            end
            obj.Depth = obj.Depth + 1;
            try
                count = obj.pumpMessages(waitSeconds);
            catch me
                obj.Depth = obj.Depth - 1;
                rethrow(me);
            end
            obj.Depth = obj.Depth - 1;
        end

        function tf = isOpen(obj)
            %isOpen  True until stop() or the CLI process exits.
            tf = ~obj.Closed && obj.transportAlive();
        end
    end

    methods (Access = private)
        function send(obj, message)
            %send  Serialize a message and write one Content-Length frame.
            if obj.Closed
                error('copilot:connectionClosed', 'The JSON-RPC connection is closed.');
            end
            body = unicode2native(jsonencode(message), 'UTF-8');
            header = uint8(sprintf('Content-Length: %d\r\n\r\n', numel(body)));
            obj.Transport.write([header, uint8(body(:)')]);
        end

        function pumpInBackground(obj)
            %pumpInBackground  Timer callback: pump unless a pump is active.
            if obj.Running && ~obj.Closed && obj.Depth == 0
                try
                    obj.pump(0);
                catch me
                    warning('copilot:readError', '%s', me.message);
                end
            end
        end

        function count = pumpMessages(obj, waitSeconds)
            count = 0;
            started = tic;
            while true
                obj.fill();
                message = obj.nextMessage();
                while ~isempty(message)
                    obj.dispatch(message);
                    count = count + 1;
                    message = obj.nextMessage();
                end
                if count > 0 || toc(started) >= waitSeconds
                    return;
                end
                if ~obj.transportAlive()
                    obj.fill();
                    if isempty(obj.Buffer)
                        error('copilot:connectionClosed', ...
                            'The Copilot CLI process exited.');
                    end
                else
                    pause(0.005);
                end
            end
        end

        function fill(obj)
            %fill  Append the bytes available on the transport to the buffer.
            if obj.Closed
                return;
            end
            bytes = obj.Transport.read();
            if ~isempty(bytes)
                obj.Buffer = [obj.Buffer, uint8(bytes(:)')];
            end
        end

        function message = nextMessage(obj)
            %nextMessage  Remove and decode one complete frame, or return [].
            message = [];
            buffer = obj.Buffer;
            if isempty(buffer)
                return;
            end
            headerEnd = strfind(char(buffer), sprintf('\r\n\r\n'));
            if isempty(headerEnd)
                return;
            end
            headerEnd = headerEnd(1);
            header = char(buffer(1:headerEnd - 1));
            tokens = regexpi(header, 'Content-Length:\s*(\d+)', 'tokens', 'once');
            if isempty(tokens)
                % Not a frame header: drop it and resynchronize.
                obj.Buffer = buffer(headerEnd + 4:end);
                return;
            end
            bodyLength = str2double(tokens{1});
            bodyStart = headerEnd + 4;
            bodyEnd = bodyStart + bodyLength - 1;
            if numel(buffer) < bodyEnd
                return;
            end
            body = buffer(bodyStart:bodyEnd);
            obj.Buffer = buffer(bodyEnd + 1:end);
            try
                message = jsondecode(native2unicode(body, 'UTF-8'));
            catch me
                warning('copilot:invalidMessage', ...
                    'Ignoring an invalid JSON-RPC message: %s', me.message);
                message = struct();
            end
        end

        function dispatch(obj, message)
            %dispatch  Route one decoded message.
            if ~isstruct(message)
                return;
            end
            hasId = isfield(message, 'id') && ~isempty(message.id);
            if isfield(message, 'method')
                if hasId
                    obj.answerRequest(message);
                else
                    obj.notifyListeners(message);
                end
                return;
            end
            if ~hasId
                return;
            end
            key = idKey(message.id);
            if obj.Pending.isKey(key)
                entry = obj.Pending(key);
                if isfield(message, 'error') && ~isempty(message.error)
                    entry.error = message.error;
                end
                if isfield(message, 'result')
                    entry.result = message.result;
                end
                entry.done = true;
                obj.Pending(key) = entry;
            elseif obj.Discard.isKey(key)
                obj.Discard.remove(key);
            end
        end

        function notifyListeners(obj, message)
            %notifyListeners  Deliver a server notification to every listener.
            params = struct();
            if isfield(message, 'params') && ~isempty(message.params)
                params = message.params;
            end
            listeners = obj.Listeners;
            for i = 1:numel(listeners)
                try
                    listeners{i}.Callback(message.method, params);
                catch me
                    warning('copilot:listenerError', ...
                        'Error in a notification listener: %s', me.message);
                end
            end
        end

        function answerRequest(obj, message)
            %answerRequest  Reply to a server-to-client request.
            params = struct();
            if isfield(message, 'params') && ~isempty(message.params)
                params = message.params;
            end
            reply = struct('jsonrpc', '2.0', 'id', message.id);
            if ~obj.RequestHandlers.isKey(message.method)
                reply.error = struct('code', -32601, ...
                    'message', ['Method not found: ' message.method]);
                obj.trySend(reply);
                return;
            end
            handler = obj.RequestHandlers(message.method);
            try
                result = handler(params);
                if isnumeric(result) && isempty(result)
                    result = NaN;  % encodes as JSON null
                end
                reply.result = result;
            catch me
                code = -32603;
                if strcmp(me.identifier, 'copilot:invalidRequest')
                    code = -32600;
                end
                reply.error = struct('code', code, 'message', me.message);
            end
            obj.trySend(reply);
        end

        function trySend(obj, message)
            try
                obj.send(message);
            catch me
                warning('copilot:writeError', 'Failed to answer a request: %s', me.message);
            end
        end

        function tf = transportAlive(obj)
            tf = ~obj.Closed;
            if tf && isfield(obj.Transport, 'isAlive')
                try
                    tf = logical(obj.Transport.isAlive());
                catch
                    tf = false;
                end
            end
        end
    end
end

function key = idKey(id)
%idKey  Pending-map key of a JSON-RPC id.
    if isnumeric(id)
        key = sprintf('%d', id);
    else
        key = char(id);
    end
end

function value = fieldOr(s, name, default)
    value = default;
    if isstruct(s) && isfield(s, name) && ~isempty(s.(name))
        value = s.(name);
    end
end

function tf = isOctave()
    tf = exist('OCTAVE_VERSION', 'builtin') ~= 0;
end

function transport = javaProcessTransport(process)
%javaProcessTransport  Byte-level I/O on a java.lang.Process (MATLAB).
    stdin = process.getOutputStream();
    stdout = process.getInputStream();
    channel = java.nio.channels.Channels.newChannel(stdout);
    transport = struct( ...
        'write',   @(bytes) javaWrite(stdin, bytes), ...
        'read',    @() javaRead(stdout, channel), ...
        'isAlive', @() process.isAlive(), ...
        'close',   @() javaClose(process, stdin));
end

function javaWrite(stream, bytes)
    stream.write(typecast(uint8(bytes(:)'), 'int8'));
    stream.flush();
end

function bytes = javaRead(stream, channel)
    bytes = uint8([]);
    available = stream.available();
    if available <= 0
        return;
    end
    buffer = java.nio.ByteBuffer.allocate(min(available, 1048576));
    count = channel.read(buffer);
    if count <= 0
        return;
    end
    data = buffer.array();
    bytes = typecast(int8(data(1:count)), 'uint8');
    bytes = bytes(:)';
end

function javaClose(process, stdin)
    try
        stdin.close();
    catch
    end
    try
        if ~process.waitFor(2, java.util.concurrent.TimeUnit.SECONDS)
            process.destroyForcibly();
        end
    catch
        process.destroyForcibly();
    end
end
