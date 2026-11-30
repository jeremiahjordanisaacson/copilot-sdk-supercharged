classdef FakeCli < handle
    % FakeCli  Scripted stand-in for the Copilot CLI in unit tests.
    %
    %   fake = FakeCli();
    %   client = copilot.CopilotClient();
    %   client.start(fake.transport());
    %
    %   The fake speaks Content-Length framed JSON-RPC through the transport
    %   struct that copilot.JsonRpcClient accepts, records every message the
    %   SDK sends (Received) and answers requests with Responders
    %   (method -> @(params, fake) result).  A responder may return
    %   FakeCli.rpcError(code, message) to answer with a JSON-RPC error, or push
    %   messages first to model what the runtime sends before its response.
    %   Unanswered methods get {} (connect reports protocol 4).

    properties
        Received = {}
        ReceivedJson = {}   % raw JSON text of each received message
        Responders
        SessionId = ''   % free slot for tests
    end

    properties (Access = private)
        Inbox = uint8([])
        Outbox = uint8([])
    end

    methods
        function obj = FakeCli(varargin)
            %FakeCli  FakeCli('method', @(params, fake) result, ...)
            obj.Responders = containers.Map('KeyType', 'char', 'ValueType', 'any');
            for i = 1:2:numel(varargin)
                obj.Responders(varargin{i}) = varargin{i + 1};
            end
        end

        function t = transport(obj)
            t = struct( ...
                'write',   @(bytes) obj.write(bytes), ...
                'read',    @() obj.read(), ...
                'isAlive', @() true, ...
                'close',   @() true);
        end

        function write(obj, bytes)
            obj.Outbox = [obj.Outbox, uint8(bytes(:)')];
            while true
                [message, rest, json] = takeFrame(obj.Outbox);
                if ~isstruct(message)
                    return;
                end
                obj.Outbox = rest;
                obj.Received{end+1} = message;
                obj.ReceivedJson{end+1} = json;
                if isfield(message, 'method') && isfield(message, 'id')
                    obj.reply(message);
                end
            end
        end

        function bytes = read(obj)
            bytes = obj.Inbox;
            obj.Inbox = uint8([]);
        end

        function push(obj, message)
            body = unicode2native(jsonencode(message), 'UTF-8');
            header = uint8(sprintf('Content-Length: %d\r\n\r\n', numel(body)));
            obj.Inbox = [obj.Inbox, header, uint8(body(:)')];
        end

        function pushEvent(obj, sessionId, type, data)
            event = struct('type', type, 'id', 'evt-1', 'timestamp', '2026-11-25T00:00:00Z');
            event.data = data;
            params = struct('sessionId', sessionId);
            params.event = event;
            obj.push(struct('jsonrpc', '2.0', 'method', 'session.event', 'params', params));
        end

        function pushRequest(obj, id, method, params)
            message = struct('jsonrpc', '2.0', 'id', id, 'method', method);
            message.params = params;
            obj.push(message);
        end

        function messages = sent(obj, method)
            %sent  Messages the SDK sent with METHOD.
            messages = {};
            for i = 1:numel(obj.Received)
                m = obj.Received{i};
                if isfield(m, 'method') && strcmp(m.method, method)
                    messages{end+1} = m; %#ok<AGROW>
                end
            end
        end

        function json = sentJson(obj, method, index)
            %sentJson  Raw JSON of the INDEX-th message the SDK sent with METHOD.
            if nargin < 3
                index = 1;
            end
            json = '';
            found = 0;
            for i = 1:numel(obj.Received)
                m = obj.Received{i};
                if isfield(m, 'method') && strcmp(m.method, method)
                    found = found + 1;
                    if found == index
                        json = obj.ReceivedJson{i};
                        return;
                    end
                end
            end
        end

        function message = responseTo(obj, id)
            %responseTo  The SDK's response to the runtime request ID.
            message = [];
            for i = 1:numel(obj.Received)
                m = obj.Received{i};
                if ~isfield(m, 'method') && isfield(m, 'id') && isequal(m.id, id)
                    message = m;
                    return;
                end
            end
        end
    end

    methods (Static)
        function e = rpcError(code, message)
            e = struct('fakeError', true, 'code', code, 'message', message);
        end
    end

    methods (Access = private)
        function reply(obj, message)
            params = struct();
            if isfield(message, 'params')
                params = message.params;
            end
            if obj.Responders.isKey(message.method)
                responder = obj.Responders(message.method);
                result = responder(params, obj);
            else
                result = defaultResult(message.method, params);
            end
            response = struct('jsonrpc', '2.0', 'id', message.id);
            if isstruct(result) && isfield(result, 'fakeError')
                response.error = struct('code', result.code, 'message', result.message);
            else
                response.result = result;
            end
            obj.push(response);
        end
    end
end

function result = defaultResult(method, params)
    switch method
        case 'connect'
            result = struct('ok', true, 'protocolVersion', 4, 'version', 'fake');
        case {'session.create', 'session.resume'}
            result = struct('sessionId', params.sessionId);
        case 'session.permissions.getCapabilities'
            result = struct('assistedApproval', true, 'bypassPermissions', true);
        otherwise
            result = struct();
    end
end

function [message, rest, json] = takeFrame(buffer)
    message = [];
    rest = buffer;
    json = '';
    headerEnd = strfind(char(buffer), sprintf('\r\n\r\n'));
    if isempty(headerEnd)
        return;
    end
    headerEnd = headerEnd(1);
    tokens = regexpi(char(buffer(1:headerEnd - 1)), 'Content-Length:\s*(\d+)', 'tokens', 'once');
    bodyStart = headerEnd + 4;
    bodyEnd = bodyStart + str2double(tokens{1}) - 1;
    if numel(buffer) < bodyEnd
        return;
    end
    json = native2unicode(buffer(bodyStart:bodyEnd), 'UTF-8');
    message = jsondecode(json);
    rest = buffer(bodyEnd + 1:end);
end
