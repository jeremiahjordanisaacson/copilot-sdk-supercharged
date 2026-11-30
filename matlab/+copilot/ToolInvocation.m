classdef ToolInvocation < handle
    % ToolInvocation  Context of one custom tool call.
    %
    %   A tool handler declared with two inputs receives the invocation as
    %   its second argument:
    %
    %   tool = copilot.DefineTool('Name', 'encrypt_string', ...
    %       'Handler', @(args, invocation) encrypt(args, invocation));
    %
    %   function result = encrypt(args, invocation)
    %       invocation.reportProgress('encrypting');   % experimental
    %       result = upper(args.input);
    %   end
    %
    %   Handlers declared with one input keep receiving only the arguments.

    properties (SetAccess = private)
        % Session that owns the tool call.
        SessionId = ''

        % Model-assigned tool call identifier.
        ToolCallId = ''

        % Name of the invoked tool.
        ToolName = ''

        % Decoded tool arguments (struct).
        Arguments = struct()

        % The runtime's pending external tool request id (requestId of the
        % external_tool.requested event).
        RequestId = ''
    end

    properties (Access = private)
        Reporter = []
    end

    methods
        function obj = ToolInvocation(sessionId, toolCallId, toolName, args, requestId, reporter)
            %ToolInvocation  Create an invocation (the session does this).
            if nargin >= 1, obj.SessionId = char(sessionId); end
            if nargin >= 2, obj.ToolCallId = char(toolCallId); end
            if nargin >= 3, obj.ToolName = char(toolName); end
            if nargin >= 4, obj.Arguments = args; end
            if nargin >= 5, obj.RequestId = char(requestId); end
            if nargin >= 6, obj.Reporter = reporter; end
        end

        function reportProgress(obj, message)
            %reportProgress  Report progress for this tool call (experimental).
            %
            %   invocation.reportProgress('encrypting');
            %
            %   Sends session.tools.reportProgress; the runtime turns each
            %   report into a tool.execution_progress event with this call's
            %   toolCallId.  Best-effort: failures (including runtimes without
            %   the method) are ignored, and calls made after the handler
            %   returned or the session disconnected do nothing.
            reporter = obj.Reporter;
            if isempty(reporter)
                return;
            end
            try
                reporter(char(message));
            catch
            end
        end
    end

    methods (Access = {?copilot.CopilotSession})
        function release(obj)
            %release  Disable progress reports once the handler finished.
            obj.Reporter = [];
        end
    end
end
