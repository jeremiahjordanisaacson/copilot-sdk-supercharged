%%%-------------------------------------------------------------------
%%% @doc Copilot session gen_server.
%%%
%%% Represents a single conversation session with the Copilot CLI.
%%% Manages event subscriptions, message sending, and tool execution
%%% state. Created by copilot_client:create_session/2.
%%%
%%% Usage:
%%%   {ok, Session} = copilot_client:create_session(Client, Config),
%%%   ok = copilot_session:subscribe(Session, self()),
%%%   {ok, MsgId} = copilot_session:send(Session, #{prompt => <<"Hello!">>}),
%%%   copilot_session:stop(Session).
%%% @end
%%%-------------------------------------------------------------------
-module(copilot_session).

-behaviour(gen_server).

%% API
-export([
    start_link/4,
    stop/1,
    disconnect/1,
    send/2,
    send_and_wait/2,
    send_and_wait/3,
    send_and_wait_structured/3,
    send_and_wait_structured/4,
    subscribe/2,
    unsubscribe/2,
    get_messages/1,
    abort/1,
    set_auto_tier/2,
    get_managed_settings/1,
    recheck_policy_helper/1,
    set_permission_mode/2,
    get_permission_capabilities/1,
    configure_permissions/2,
    handle_event/2,
    handle_event/3,
    set_ready/1,
    session_id/1,
    workspace_path/1
]).

%% gen_server callbacks
-export([
    init/1,
    handle_call/3,
    handle_cast/2,
    handle_info/2,
    terminate/2,
    code_change/3
]).

-define(DEFAULT_WAIT_TIMEOUT, 60000).
-define(PENDING_PERMISSION, <<"session.permissions.handlePendingPermissionRequest">>).
-define(PENDING_TOOL_CALL, <<"session.tools.handlePendingToolCall">>).
-define(PENDING_ELICITATION, <<"session.ui.handlePendingElicitation">>).
-define(PENDING_COMMAND, <<"session.commands.handlePendingCommand">>).
-define(PENDING_MCP_OAUTH, <<"session.mcp.oauth.handlePendingRequest">>).

-record(state, {
    session_id      :: binary(),
    rpc             :: pid(),
    workspace_path  :: binary(),
    config          :: map(),
    subscribers     :: #{reference() => pid()},
    waiting         :: [{pid(), reference(), reference()}],
    last_assistant_event :: map() | undefined,
    ready           :: boolean(),
    hooks           :: map() | undefined,
    command_handlers :: #{binary() => fun()},
    elicitation_handler :: fun() | undefined,
    %% Tool name => fun/1 handler (calls arrive as external_tool.requested)
    tool_handlers = #{} :: #{binary() => fun()},
    %% external_tool.requested requests being answered: RequestId => worker
    pending_tools = #{} :: #{binary() => pid()},
    mcp_auth_handler :: fun() | undefined
}).

%% ---------------------------------------------------------------------------
%% API
%% ---------------------------------------------------------------------------

-spec start_link(binary(), pid(), binary(), map()) -> {ok, pid()}.
start_link(SessionId, Rpc, WorkspacePath, Config) ->
    gen_server:start_link(?MODULE, {SessionId, Rpc, WorkspacePath, Config}, []).

-spec stop(pid()) -> ok.
stop(Pid) ->
    gen_server:stop(Pid, normal, 5000).

%% @doc Detach from the session on the server (`session.detach`, falling back
%% to `session.destroy` on older CLIs) and stop the session process. Session
%% state on disk is preserved, so the session can be resumed later.
-spec disconnect(pid()) -> ok | {error, term()}.
disconnect(Pid) ->
    case gen_server:call(Pid, detach) of
        ok               -> stop(Pid);
        {error, _} = Err -> Err
    end.

-spec send(pid(), map()) -> {ok, binary()} | {error, term()}.
send(Pid, Options) ->
    gen_server:call(Pid, {send, Options}).

-spec send_and_wait(pid(), map()) -> {ok, map()} | {error, term()}.
send_and_wait(Pid, Options) ->
    send_and_wait(Pid, Options, ?DEFAULT_WAIT_TIMEOUT).

-spec send_and_wait(pid(), map(), timeout()) -> {ok, map()} | {error, term()}.
send_and_wait(Pid, Options, Timeout) ->
    gen_server:call(Pid, {send_and_wait, Options, Timeout}, Timeout + 5000).

%% @doc Send a prompt (binary) or message options map with a JSON Schema
%% (structured output), wait for the session to go idle, and return the final
%% assistant content decoded as JSON.
-spec send_and_wait_structured(pid(), map() | binary(), map()) -> {ok, term()} | {error, term()}.
send_and_wait_structured(Pid, PromptOrOptions, Schema) ->
    send_and_wait_structured(Pid, PromptOrOptions, Schema, ?DEFAULT_WAIT_TIMEOUT).

-spec send_and_wait_structured(pid(), map() | binary(), map(), timeout()) ->
    {ok, term()} | {error, term()}.
send_and_wait_structured(Pid, Prompt, Schema, Timeout) when is_binary(Prompt) ->
    send_and_wait_structured(Pid, #{prompt => Prompt}, Schema, Timeout);
send_and_wait_structured(Pid, Options, Schema, Timeout) when is_map(Options) ->
    case send_and_wait(Pid, Options#{response_schema => Schema}, Timeout) of
        {ok, #{data := Data}} when is_map(Data) ->
            case maps:get(<<"content">>, Data, <<>>) of
                Content when is_binary(Content), Content =/= <<>> ->
                    try
                        {ok, jsx:decode(Content, [return_maps])}
                    catch
                        _:_ -> {error, {invalid_structured_response, Content}}
                    end;
                _ ->
                    {error, no_structured_response}
            end;
        {ok, _} ->
            {error, no_structured_response};
        {error, _} = Err ->
            Err
    end.

-spec subscribe(pid(), pid()) -> reference().
subscribe(Pid, Subscriber) ->
    gen_server:call(Pid, {subscribe, Subscriber}).

-spec unsubscribe(pid(), reference()) -> ok.
unsubscribe(Pid, Ref) ->
    gen_server:cast(Pid, {unsubscribe, Ref}).

-spec get_messages(pid()) -> {ok, [map()]} | {error, term()}.
get_messages(Pid) ->
    gen_server:call(Pid, get_messages).

-spec abort(pid()) -> ok | {error, term()}.
abort(Pid) ->
    gen_server:call(Pid, abort).

%% @doc Change the Auto routing preference (`session.model.switchAutoTier`).
%% Pass `null` (or `undefined`) to return to the default Auto routing.
-spec set_auto_tier(pid(), binary() | null | undefined) -> {ok, map()} | {error, term()}.
set_auto_tier(Pid, AutoTier) ->
    gen_server:call(Pid, {set_auto_tier, AutoTier}).

%% @doc Read the session's effective managed settings (`session.managedSettings.get`).
-spec get_managed_settings(pid()) -> {ok, map()} | {error, term()}.
get_managed_settings(Pid) ->
    gen_server:call(Pid, get_managed_settings).

%% @doc Re-run the managed policy helper (`session.managedSettings.recheckPolicyHelper`).
-spec recheck_policy_helper(pid()) -> {ok, map()} | {error, term()}.
recheck_policy_helper(Pid) ->
    gen_server:call(Pid, recheck_policy_helper).

%% @doc Change the session permission mode (`session.permissions.setMode`):
%% <<"manual">>, <<"assisted">> or <<"allow-all">>. Experimental. Returns
%% #{success, mode, reason}; a refused change has `success => false` and, when
%% known, `reason => <<"managed_policy">>`
%% (`copilot_types:permission_mode_refusal(managed_policy)`).
-spec set_permission_mode(pid(), binary()) -> {ok, map()} | {error, term()}.
set_permission_mode(Pid, Mode) ->
    gen_server:call(Pid, {set_permission_mode, Mode}).

%% @doc Read the session's permission capabilities
%% (`session.permissions.getCapabilities`): #{assisted_approval,
%% bypass_permissions, host_policy_pre_check}, where host_policy_pre_check is
%% `undefined` when the runtime does not report it.
-spec get_permission_capabilities(pid()) -> {ok, map()} | {error, term()}.
get_permission_capabilities(Pid) ->
    gen_server:call(Pid, get_permission_capabilities).

%% @doc Configure the session's permission behavior
%% (`session.permissions.configure`). `Params` is the wire-shaped
%% PermissionsConfigureParams map; every member is optional and only the given
%% members change, for example #{<<"hostPolicyPreCheck">> => #{<<"enabled">> =>
%% true, <<"policyRevision">> => 3}}, <<"approveAllToolPermissionRequests">>,
%% <<"approveAllReadPermissionRequests">>, <<"assistedApprovalInstructions">>
%% or <<"hostPolicyPermissionHandler">>. Returns {ok, #{<<"success">> => Bool}}.
-spec configure_permissions(pid(), map()) -> {ok, map()} | {error, term()}.
configure_permissions(Pid, Params) when is_map(Params) ->
    gen_server:call(Pid, {configure_permissions, Params}).

%% @doc Deliver a session event envelope (#{<<"type">>, <<"data">>, <<"id">>,
%% <<"timestamp">>, <<"occurredAt">>, ...}) to the session.
-spec handle_event(pid(), map()) -> ok.
handle_event(Pid, Event) when is_map(Event) ->
    gen_server:cast(Pid, {event, Event}).

-spec handle_event(pid(), binary(), map()) -> ok.
handle_event(Pid, EventType, EventData) ->
    handle_event(Pid, #{<<"type">> => EventType, <<"data">> => EventData}).

-spec set_ready(pid()) -> ok.
set_ready(Pid) ->
    gen_server:cast(Pid, ready).

-spec session_id(pid()) -> binary().
session_id(Pid) ->
    gen_server:call(Pid, session_id).

-spec workspace_path(pid()) -> binary().
workspace_path(Pid) ->
    gen_server:call(Pid, workspace_path).

%% ---------------------------------------------------------------------------
%% gen_server callbacks
%% ---------------------------------------------------------------------------

init({SessionId, Rpc, WorkspacePath, Config}) ->
    Hooks = maps:get(hooks, Config, undefined),
    %% Build command handler map from command definitions
    Commands = case maps:get(commands, Config, []) of
        List when is_list(List) -> List;
        _                       -> []
    end,
    CmdHandlers = lists:foldl(fun
        (#{name := Name, handler := Handler}, Acc) -> Acc#{Name => Handler};
        (_Other, Acc)                              -> Acc
    end, #{}, Commands),
    ElicitHandler = maps:get(on_elicitation_request, Config, undefined),
    {ok, #state{
        session_id = SessionId,
        rpc = Rpc,
        workspace_path = WorkspacePath,
        config = Config,
        subscribers = #{},
        waiting = [],
        ready = false,
        hooks = Hooks,
        command_handlers = CmdHandlers,
        elicitation_handler = ElicitHandler,
        tool_handlers = tool_handlers(maps:get(tools, Config, [])),
        mcp_auth_handler = maps:get(on_mcp_auth_request, Config, undefined)
    }}.

handle_call({send, Options}, _From, #state{rpc = Rpc, session_id = SessionId} = State) ->
    Req = build_send_params(Options, SessionId),
    case copilot_jsonrpc:request(Rpc, <<"session.send">>, Req) of
        {ok, #{<<"messageId">> := MsgId}} ->
            {reply, {ok, MsgId}, State};
        {ok, _} ->
            {reply, {ok, undefined}, State};
        {error, _} = Err ->
            {reply, Err, State}
    end;

handle_call({send_and_wait, Options, Timeout}, From, State) ->
    #state{rpc = Rpc, session_id = SessionId} = State,
    Req = build_send_params(Options, SessionId),
    case copilot_jsonrpc:request(Rpc, <<"session.send">>, Req) of
        {ok, _} ->
            TimerRef = erlang:send_after(Timeout, self(), {wait_timeout, From}),
            Waiting = [{From, TimerRef, undefined} | State#state.waiting],
            {noreply, State#state{waiting = Waiting, last_assistant_event = undefined}};
        {error, _} = Err ->
            {reply, Err, State}
    end;

handle_call({subscribe, Subscriber}, _From, #state{subscribers = Subs} = State) ->
    Ref = make_ref(),
    {reply, Ref, State#state{subscribers = Subs#{Ref => Subscriber}}};

handle_call(get_messages, _From, #state{rpc = Rpc, session_id = SessionId} = State) ->
    Result = copilot_jsonrpc:request(Rpc, <<"session.getMessages">>,
                                     #{<<"sessionId">> => SessionId}),
    {reply, Result, State};

handle_call(abort, _From, #state{rpc = Rpc, session_id = SessionId} = State) ->
    case copilot_jsonrpc:request(Rpc, <<"session.abort">>,
                                 #{<<"sessionId">> => SessionId}) of
        {ok, _} -> {reply, ok, State};
        Err     -> {reply, Err, State}
    end;

handle_call(detach, _From, #state{rpc = Rpc, session_id = SessionId} = State) ->
    Params = #{<<"sessionId">> => SessionId},
    Reply = case copilot_jsonrpc:request(Rpc, <<"session.detach">>, Params) of
        {error, #{<<"code">> := -32601}} ->
            %% Older CLI without session.detach: fall back to session.destroy.
            detach_reply(copilot_jsonrpc:request(Rpc, <<"session.destroy">>, Params));
        Other ->
            detach_reply(Other)
    end,
    {reply, Reply, State};

handle_call({set_auto_tier, AutoTier}, _From,
            #state{rpc = Rpc, session_id = SessionId} = State) ->
    Tier = case AutoTier of
        undefined -> null;
        _         -> AutoTier
    end,
    Result = copilot_jsonrpc:request(Rpc, <<"session.model.switchAutoTier">>,
                                     #{<<"sessionId">> => SessionId,
                                       <<"autoTier">>  => Tier}),
    {reply, Result, State};

handle_call(get_managed_settings, _From, #state{rpc = Rpc, session_id = SessionId} = State) ->
    Result = copilot_jsonrpc:request(Rpc, <<"session.managedSettings.get">>,
                                     #{<<"sessionId">> => SessionId}),
    {reply, Result, State};

handle_call(recheck_policy_helper, _From, #state{rpc = Rpc, session_id = SessionId} = State) ->
    Result = copilot_jsonrpc:request(Rpc, <<"session.managedSettings.recheckPolicyHelper">>,
                                     #{<<"sessionId">> => SessionId}),
    {reply, Result, State};

handle_call({set_permission_mode, Mode}, _From,
            #state{rpc = Rpc, session_id = SessionId} = State) ->
    Reply = case copilot_jsonrpc:request(Rpc, <<"session.permissions.setMode">>,
                                         #{<<"sessionId">> => SessionId,
                                           <<"mode">>      => Mode}) of
        {ok, Result} when is_map(Result) ->
            {ok, copilot_types:permissions_set_mode_result(Result)};
        {ok, Other} ->
            {ok, Other};
        {error, _} = Err ->
            Err
    end,
    {reply, Reply, State};

handle_call(get_permission_capabilities, _From,
            #state{rpc = Rpc, session_id = SessionId} = State) ->
    Reply = case copilot_jsonrpc:request(Rpc, <<"session.permissions.getCapabilities">>,
                                         #{<<"sessionId">> => SessionId}) of
        {ok, Result} when is_map(Result) ->
            {ok, #{assisted_approval     => maps:get(<<"assistedApproval">>, Result, false),
                   bypass_permissions    => maps:get(<<"bypassPermissions">>, Result, false),
                   host_policy_pre_check => maps:get(<<"hostPolicyPreCheck">>, Result, undefined)}};
        {ok, Other} ->
            {error, {unexpected_result, Other}};
        {error, _} = Err ->
            Err
    end,
    {reply, Reply, State};

handle_call({configure_permissions, Params}, _From,
            #state{rpc = Rpc, session_id = SessionId} = State) ->
    Result = copilot_jsonrpc:request(Rpc, <<"session.permissions.configure">>,
                                     Params#{<<"sessionId">> => SessionId}),
    {reply, Result, State};

%% A worker that finished its tool handler claims the request before answering
%% it. A request that external_tool.completed already settled (another client
%% answered, or the call was cancelled) is no longer pending, so its answer is
%% dropped; once claimed, a later external_tool.completed changes nothing.
handle_call({claim_tool_request, RequestId, Worker}, _From,
            #state{pending_tools = Pending} = State) ->
    case maps:find(RequestId, Pending) of
        {ok, Worker} ->
            {reply, true, State#state{pending_tools = maps:remove(RequestId, Pending)}};
        _ ->
            {reply, false, State}
    end;

handle_call(session_id, _From, #state{session_id = Id} = State) ->
    {reply, Id, State};

handle_call(workspace_path, _From, #state{workspace_path = WP} = State) ->
    {reply, WP, State};

handle_call(_Request, _From, State) ->
    {reply, {error, unknown_request}, State}.

handle_cast({event, EventType, EventData}, State) ->
    handle_cast({event, #{<<"type">> => EventType, <<"data">> => EventData}}, State);
handle_cast({event, Envelope}, State0) ->
    EventType = maps:get(<<"type">>, Envelope, <<>>),
    EventData = case maps:get(<<"data">>, Envelope, #{}) of
        Data when is_map(Data) -> Data;
        _                      -> #{}
    end,
    %% Requests broadcast as events (tool calls, permissions, elicitation,
    %% commands, MCP OAuth) start their handler in a worker process.
    State = handle_broadcast_event(EventType, EventData, State0),
    Event = subscriber_event(EventType, EventData, Envelope),
    %% Notify all subscribers
    maps:foreach(fun(_Ref, Pid) ->
        Pid ! {copilot_session_event, State#state.session_id, Event}
    end, State#state.subscribers),
    %% Track last assistant message for send_and_wait
    NewLastEvent = case EventType of
        <<"assistant.message">> -> Event;
        _                      -> State#state.last_assistant_event
    end,
    %% Check if session is idle to resolve waiting callers
    NewWaiting = case EventType of
        <<"session.idle">> ->
            lists:foreach(fun({From, TimerRef, _}) ->
                erlang:cancel_timer(TimerRef),
                Response = case NewLastEvent of
                    undefined -> {ok, #{}};
                    Evt       -> {ok, Evt}
                end,
                gen_server:reply(From, Response)
            end, State#state.waiting),
            [];
        _ ->
            State#state.waiting
    end,
    %% Hooks run through `hooks.invoke` requests (see copilot_client), not events.
    {noreply, State#state{
        waiting = NewWaiting,
        last_assistant_event = NewLastEvent
    }};

handle_cast({unsubscribe, Ref}, #state{subscribers = Subs} = State) ->
    {noreply, State#state{subscribers = maps:remove(Ref, Subs)}};

handle_cast(ready, State) ->
    {noreply, State#state{ready = true}};

handle_cast(_Msg, State) ->
    {noreply, State}.

handle_info({wait_timeout, From}, #state{waiting = Waiting} = State) ->
    NewWaiting = lists:filter(fun({F, _, _}) ->
        case F of
            From ->
                gen_server:reply(From, {error, timeout}),
                false;
            _ ->
                true
        end
    end, Waiting),
    {noreply, State#state{waiting = NewWaiting}};

handle_info(_Info, State) ->
    {noreply, State}.

terminate(_Reason, _State) ->
    ok.

code_change(_OldVsn, State, _Extra) ->
    {ok, State}.

%% ---------------------------------------------------------------------------
%% Internal helpers
%% ---------------------------------------------------------------------------

maybe_add(JsonKey, MapKey, Options, Acc) ->
    case maps:get(MapKey, Options, undefined) of
        undefined -> Acc;
        Value     -> Acc#{JsonKey => Value}
    end.

build_send_params(Options, SessionId) ->
    Req = #{
        <<"sessionId">> => SessionId,
        <<"prompt">>    => maps:get(prompt, Options, <<>>)
    },
    Req1 = maybe_add(<<"attachments">>, attachments, Options, Req),
    Req2 = maybe_add(<<"mode">>, mode, Options, Req1),
    Req3 = maybe_add(<<"agentMode">>, agent_mode, Options, Req2),
    Req4 = maybe_add(<<"displayPrompt">>, display_prompt, Options, Req3),
    Req5 = maybe_add(<<"responseFormat">>, response_format, Options, Req4),
    Req6 = maybe_add(<<"imageOptions">>, image_options, Options, Req5),
    Req7 = maybe_add(<<"requestHeaders">>, request_headers, Options, Req6),
    %% Message provenance: user | system | {agent, Id} | binary
    Req8 = case maps:get(source, Options, undefined) of
        undefined -> Req7;
        Source    -> Req7#{<<"source">> => copilot_types:message_source(Source)}
    end,
    %% Opaque caller-chosen turn identifier (clientTurnId)
    Req9 = maybe_add(<<"clientTurnId">>, client_turn_id, Options, Req8),
    %% Structured output: a JSON Schema replaces the legacy responseFormat value.
    case maps:get(response_schema, Options, undefined) of
        undefined -> Req9;
        Schema    -> Req9#{<<"responseFormat">> => copilot_types:response_format_json_schema(Schema)}
    end.

detach_reply({ok, #{<<"success">> := false} = Resp}) ->
    {error, {detach_failed, maps:get(<<"error">>, Resp, <<"Unknown error">>)}};
detach_reply({ok, _}) ->
    ok;
detach_reply({error, _} = Err) ->
    Err.

%% ---------------------------------------------------------------------------
%% Session events delivered to subscribers
%% ---------------------------------------------------------------------------

%% #{type, data} plus the envelope fields the runtime sent: id, timestamp,
%% parent_id, agent_id, ephemeral and occurred_at (`occurredAt`, when the event
%% originally happened; see copilot_types:event_occurred_at/1).
subscriber_event(EventType, EventData, Envelope) ->
    Fields = [
        {id,          <<"id">>},
        {timestamp,   <<"timestamp">>},
        {parent_id,   <<"parentId">>},
        {agent_id,    <<"agentId">>},
        {ephemeral,   <<"ephemeral">>},
        {occurred_at, <<"occurredAt">>}
    ],
    lists:foldl(fun({Key, JsonKey}, Acc) ->
        case maps:get(JsonKey, Envelope, null) of
            null  -> Acc;
            Value -> Acc#{Key => Value}
        end
    end, #{type => EventType, data => EventData}, Fields).

%% ---------------------------------------------------------------------------
%% Broadcast request events (SDK protocol 4)
%%
%% The runtime never sends tool calls, permission prompts, elicitations,
%% commands or MCP OAuth requests as JSON-RPC requests: it broadcasts a
%% session event to every attached client, and the client that owns the
%% handler answers it with a session RPC. Each handler runs in its own
%% process, so a slow handler never blocks the session and may call it. A
%% `success => false` answer (another client answered first, or the request
%% is gone) is not an error.
%% ---------------------------------------------------------------------------

handle_broadcast_event(<<"external_tool.requested">>, Data,
                       #state{tool_handlers = Tools, pending_tools = Pending} = State) ->
    RequestId = maps:get(<<"requestId">>, Data, undefined),
    Handler = maps:get(maps:get(<<"toolName">>, Data, undefined), Tools, undefined),
    %% A tool this client does not run belongs to another client: never answer it.
    Owned = maps:get(<<"hasHandler">>, Data, true) =/= false andalso
            is_function(Handler, 1) andalso is_binary(RequestId) andalso
            not maps:is_key(RequestId, Pending),
    case Owned of
        true ->
            Worker = start_tool_call(Handler, Data, State),
            State#state{pending_tools = Pending#{RequestId => Worker}};
        false ->
            State
    end;
handle_broadcast_event(<<"external_tool.completed">>, Data,
                       #state{pending_tools = Pending} = State) ->
    %% Settled elsewhere before this client answered: stop tracking it, so the
    %% handler's result is never sent.
    State#state{pending_tools = maps:remove(maps:get(<<"requestId">>, Data, undefined), Pending)};
handle_broadcast_event(<<"permission.requested">>, Data, #state{config = Config} = State) ->
    Handler = maps:get(on_permission_request, Config, undefined),
    RequestId = maps:get(<<"requestId">>, Data, undefined),
    Request = maps:get(<<"permissionRequest">>, Data, undefined),
    Pending = is_permission_handler(Handler) andalso is_binary(RequestId) andalso
              is_map(Request) andalso maps:get(<<"resolvedByHook">>, Data, false) =/= true,
    case Pending of
        true  -> _ = spawn(fun() -> answer_permission(State, Handler, Request, Data) end);
        false -> ok
    end,
    State;
handle_broadcast_event(<<"elicitation.requested">>, Data,
                       #state{elicitation_handler = Handler} = State) ->
    case is_function(Handler, 1) andalso is_binary(maps:get(<<"requestId">>, Data, undefined)) of
        true  -> _ = spawn(fun() -> answer_elicitation(State, Handler, Data) end);
        false -> ok
    end,
    State;
handle_broadcast_event(<<"command.execute">>, Data, State) ->
    case is_binary(maps:get(<<"requestId">>, Data, undefined)) of
        true  -> _ = spawn(fun() -> answer_command(State, Data) end);
        false -> ok
    end,
    State;
handle_broadcast_event(<<"mcp.oauth_required">>, Data,
                       #state{mcp_auth_handler = Handler} = State) ->
    Callable = is_function(Handler, 1) orelse is_function(Handler, 2),
    case Callable andalso is_binary(maps:get(<<"requestId">>, Data, undefined)) of
        true  -> _ = spawn(fun() -> answer_mcp_auth(State, Handler, Data) end);
        false -> ok
    end,
    State;
handle_broadcast_event(_EventType, _Data, State) ->
    State.

%% Tool name => fun/1 handler (copilot_tools:define_tool/3,4,5 builds them).
tool_handlers(Tools) when is_list(Tools) ->
    lists:foldl(fun
        (Tool, Acc) when is_map(Tool) ->
            Name = maps:get(<<"name">>, Tool, maps:get(name, Tool, undefined)),
            Handler = maps:get(<<"handler">>, Tool, maps:get(handler, Tool, undefined)),
            case is_function(Handler, 1) andalso Name =/= undefined of
                true  -> Acc#{Name => Handler};
                false -> Acc
            end;
        (_Other, Acc) ->
            Acc
    end, #{}, Tools);
tool_handlers(_) ->
    #{}.

%% Runs the tool handler in a worker with the invocation map (<<"sessionId">>,
%% <<"toolCallId">>, <<"toolName">>, <<"arguments">>, <<"requestId">>, the
%% trace context when sent, and the `report_progress` reporter used by
%% copilot_tools:report_progress/2), claims the request, then answers with
%% session.tools.handlePendingToolCall {sessionId, requestId, result | error}.
start_tool_call(Handler, Data, #state{rpc = Rpc, session_id = SessionId}) ->
    Session = self(),
    RequestId = maps:get(<<"requestId">>, Data),
    spawn(fun() ->
        %% Set once the handler returns or crashes; it disables the reporter.
        Finished = atomics:new(1, []),
        Reporter = fun(Message) ->
            report_progress(Rpc, Session, SessionId, RequestId, Finished, Message)
        end,
        Invocation = lists:foldl(fun(Key, Acc) ->
            case maps:get(Key, Data, null) of
                null  -> Acc;
                Value -> Acc#{Key => Value}
            end
        end, #{
            <<"sessionId">>  => SessionId,
            <<"toolCallId">> => maps:get(<<"toolCallId">>, Data, <<>>),
            <<"toolName">>   => maps:get(<<"toolName">>, Data, <<>>),
            <<"arguments">>  => maps:get(<<"arguments">>, Data, #{}),
            <<"requestId">>  => RequestId,
            report_progress  => Reporter
        }, [<<"traceparent">>, <<"tracestate">>]),
        Outcome = try
            Result = copilot_tools:normalize_result(Handler(Invocation)),
            %% A result that cannot be encoded would never reach the runtime.
            _ = jsx:encode(Result),
            {result, Result}
        catch
            Class:Reason -> {error, failure_message(Class, Reason)}
        after
            atomics:put(Finished, 1, 1)
        end,
        case claim_tool_request(Session, RequestId) of
            true  -> answer_tool_call(Rpc, SessionId, RequestId, Outcome);
            false -> ok
        end
    end).

%% Best-effort session.tools.reportProgress: errors (including -32601 from
%% runtimes without the method) are ignored, and nothing is sent once the
%% handler has finished or the session has stopped.
report_progress(Rpc, Session, SessionId, RequestId, Finished, Message) ->
    case atomics:get(Finished, 1) =:= 0 andalso is_process_alive(Session) of
        true ->
            _ = (catch copilot_jsonrpc:request(Rpc, <<"session.tools.reportProgress">>,
                                               #{<<"sessionId">> => SessionId,
                                                 <<"requestId">> => RequestId,
                                                 <<"message">>   => Message})),
            ok;
        false ->
            ok
    end.

claim_tool_request(Session, RequestId) ->
    try
        gen_server:call(Session, {claim_tool_request, RequestId, self()}, 30000)
    catch
        %% The session stopped: the request is not answered.
        exit:_ -> false
    end.

%% A failed delivery is answered once more with the error, so the runtime never
%% waits on a call this client owns.
answer_tool_call(Rpc, SessionId, RequestId, Outcome) ->
    Base = #{<<"sessionId">> => SessionId, <<"requestId">> => RequestId},
    Params = case Outcome of
        {result, Result} -> Base#{<<"result">> => Result};
        {error, Message} -> Base#{<<"error">> => Message}
    end,
    case copilot_jsonrpc:request(Rpc, ?PENDING_TOOL_CALL, Params) of
        {ok, _} ->
            ok;
        {error, Reason} ->
            _ = copilot_jsonrpc:request(Rpc, ?PENDING_TOOL_CALL,
                                        Base#{<<"error">> => rpc_error_message(Reason)}),
            ok
    end.

%% SDK protocol 4 permission flow, as in the Node and Python SDKs: the runtime
%% broadcasts a `permission.requested` event ({requestId, permissionRequest,
%% promptRequest?, agentMode?, permissionMode?, ownerSessionId?,
%% assistedApprovalAssessment?, resolvedByHook?, programToolCallId?}); a
%% request already resolved by a permissionRequest hook is skipped; otherwise
%% the `on_permission_request` handler runs in its own process and its decision
%% (see copilot_types:permission_decision/1, which maps legacy kinds) is sent
%% with session.permissions.handlePendingPermissionRequest {sessionId,
%% requestId, result, decisionContext?}. A `no-result` decision sends nothing,
%% and a failing handler (or a rejected answer) sends `user-not-available`.
answer_permission(#state{rpc = Rpc, session_id = SessionId}, Handler, Request, Data) ->
    RequestId = maps:get(<<"requestId">>, Data),
    Base = #{<<"sessionId">> => SessionId, <<"requestId">> => RequestId},
    Invocation = permission_invocation(SessionId, RequestId, Data),
    try copilot_types:permission_decision(call_permission_handler(Handler, Request, Invocation)) of
        no_result ->
            ok;
        {Result, DecisionContext} ->
            Params = with_decision_context(DecisionContext, Base#{<<"result">> => Result}),
            case copilot_jsonrpc:request(Rpc, ?PENDING_PERMISSION, Params) of
                {ok, _} -> ok;
                _       -> permission_user_not_available(Rpc, Base)
            end
    catch
        _:_ ->
            permission_user_not_available(Rpc, Base)
    end.

is_permission_handler(Handler) ->
    is_function(Handler, 1) orelse is_function(Handler, 2).

%% The second argument of a fun/2 handler: #{session_id, request_id} plus
%% prompt_request, agent_mode, permission_mode, owner_session_id,
%% assisted_approval_assessment and program_tool_call_id when the runtime
%% sends them.
permission_invocation(SessionId, RequestId, Data) ->
    Optional = [
        {prompt_request,               <<"promptRequest">>},
        {agent_mode,                   <<"agentMode">>},
        {permission_mode,              <<"permissionMode">>},
        {owner_session_id,             <<"ownerSessionId">>},
        {assisted_approval_assessment, <<"assistedApprovalAssessment">>},
        {program_tool_call_id,         <<"programToolCallId">>}
    ],
    lists:foldl(fun({Key, JsonKey}, Acc) ->
        case maps:get(JsonKey, Data, null) of
            null  -> Acc;
            Value -> Acc#{Key => Value}
        end
    end, #{session_id => SessionId, request_id => RequestId}, Optional).

call_permission_handler(Handler, Request, Invocation) when is_function(Handler, 2) ->
    Handler(Request, Invocation);
call_permission_handler(Handler, Request, _Invocation) ->
    Handler(Request).

with_decision_context(undefined, Params)       -> Params;
with_decision_context(null, Params)            -> Params;
with_decision_context(DecisionContext, Params) -> Params#{<<"decisionContext">> => DecisionContext}.

permission_user_not_available(Rpc, Base) ->
    Params = Base#{<<"result">> => #{<<"kind">> => <<"user-not-available">>}},
    _ = (catch copilot_jsonrpc:request(Rpc, ?PENDING_PERMISSION, Params)),
    ok.

%% session.ui.handlePendingElicitation {sessionId, requestId, result: {action,
%% content?, _meta?}, decisionContext?}. A failing handler, or an answer that
%% is not an elicitation result, answers `cancel`.
answer_elicitation(#state{rpc = Rpc, session_id = SessionId}, Handler, Data) ->
    RequestId = maps:get(<<"requestId">>, Data),
    Base = #{<<"sessionId">> => SessionId, <<"requestId">> => RequestId},
    Context = #{
        session_id => SessionId,
        message => maps:get(<<"message">>, Data, <<>>),
        requested_schema => maps:get(<<"requestedSchema">>, Data, undefined),
        mode => maps:get(<<"mode">>, Data, undefined),
        elicitation_source => maps:get(<<"elicitationSource">>, Data, undefined),
        url => maps:get(<<"url">>, Data, undefined),
        request_id => RequestId,
        %% Opaque negotiated extensions; a `_meta` in the handler's result
        %% (copilot_types:elicitation_result/3) is forwarded unchanged.
        meta => maps:get(<<"_meta">>, Data, undefined)
    },
    Cancel = #{<<"action">> => <<"cancel">>},
    Answer = try Handler(Context) of
        #{<<"action">> := _} = Wire -> Wire;
        _Other                      -> Cancel
    catch
        _:_ -> Cancel
    end,
    {Result, Params} = case maps:take(<<"decisionContext">>, Answer) of
        {DecisionContext, Rest} ->
            {Rest, Base#{<<"result">> => Rest, <<"decisionContext">> => DecisionContext}};
        error ->
            {Answer, Base#{<<"result">> => Answer}}
    end,
    case copilot_jsonrpc:request(Rpc, ?PENDING_ELICITATION, Params) of
        {error, _} when Result =/= Cancel ->
            _ = copilot_jsonrpc:request(Rpc, ?PENDING_ELICITATION, Base#{<<"result">> => Cancel}),
            ok;
        _ ->
            ok
    end.

%% session.commands.handlePendingCommand {sessionId, requestId, error?}: no
%% error when the handler succeeds, the failure ({error, Reason} or a crash),
%% or "Unknown command: <name>" when no handler is registered for the name.
answer_command(#state{rpc = Rpc, session_id = SessionId, command_handlers = Handlers}, Data) ->
    RequestId = maps:get(<<"requestId">>, Data),
    CommandName = maps:get(<<"commandName">>, Data, <<>>),
    Base = #{<<"sessionId">> => SessionId, <<"requestId">> => RequestId},
    Params = case maps:get(CommandName, Handlers, undefined) of
        Handler when is_function(Handler, 1) ->
            Context = #{
                session_id   => SessionId,
                command      => maps:get(<<"command">>, Data, <<>>),
                command_name => CommandName,
                args         => maps:get(<<"args">>, Data, <<>>)
            },
            try Handler(Context) of
                {error, Reason} -> Base#{<<"error">> => failure_message(error, Reason)};
                _               -> Base
            catch
                Class:Reason -> Base#{<<"error">> => failure_message(Class, Reason)}
            end;
        _ ->
            Base#{<<"error">> => iolist_to_binary([<<"Unknown command: ">>, CommandName])}
    end,
    _ = copilot_jsonrpc:request(Rpc, ?PENDING_COMMAND, Params),
    ok.

%% session.mcp.oauth.handlePendingRequest {sessionId, requestId, result}: the
%% `on_mcp_auth_request` handler receives the event data (fun/1), or the data
%% and #{session_id} (fun/2), and answers with an access token binary, a map
%% with <<"accessToken">> (or access_token) and optional token type and
%% lifetime, `cancelled`, or `runtime_refresh` (honored only when the request
%% has runtimeRefreshSupported). Anything else, or a crash, answers cancelled.
answer_mcp_auth(#state{rpc = Rpc, session_id = SessionId}, Handler, Data) ->
    RequestId = maps:get(<<"requestId">>, Data),
    Base = #{<<"sessionId">> => SessionId, <<"requestId">> => RequestId},
    Cancelled = #{<<"kind">> => <<"cancelled">>},
    Result = try
        mcp_auth_result(call_mcp_auth_handler(Handler, Data, SessionId), Data)
    catch
        _:_ -> Cancelled
    end,
    case copilot_jsonrpc:request(Rpc, ?PENDING_MCP_OAUTH, Base#{<<"result">> => Result}) of
        {error, _} when Result =/= Cancelled ->
            _ = copilot_jsonrpc:request(Rpc, ?PENDING_MCP_OAUTH, Base#{<<"result">> => Cancelled}),
            ok;
        _ ->
            ok
    end.

call_mcp_auth_handler(Handler, Data, SessionId) when is_function(Handler, 2) ->
    Handler(Data, #{session_id => SessionId});
call_mcp_auth_handler(Handler, Data, _SessionId) ->
    Handler(Data).

mcp_auth_result(Token, _Request) when is_binary(Token), Token =/= <<>> ->
    #{<<"kind">> => <<"token">>, <<"accessToken">> => Token};
mcp_auth_result(Answer, Request) when is_map(Answer) ->
    Kind = maps:get(<<"kind">>, Answer, maps:get(kind, Answer, undefined)),
    Token = maps:get(<<"accessToken">>, Answer, maps:get(access_token, Answer, undefined)),
    case {Kind, Token} of
        {Cancel, _} when Cancel =:= <<"cancelled">>; Cancel =:= cancelled ->
            #{<<"kind">> => <<"cancelled">>};
        {_, Bin} when is_binary(Bin), Bin =/= <<>> ->
            maps:filter(fun(_Key, Value) -> Value =/= undefined end, #{
                <<"kind">>        => <<"token">>,
                <<"accessToken">> => Bin,
                <<"tokenType">>   => maps:get(<<"tokenType">>, Answer,
                                              maps:get(token_type, Answer, undefined)),
                <<"expiresIn">>   => maps:get(<<"expiresIn">>, Answer,
                                              maps:get(expires_in, Answer, undefined))
            });
        {Refresh, _} when Refresh =:= <<"runtimeRefresh">>; Refresh =:= runtime_refresh ->
            mcp_auth_result(runtime_refresh, Request);
        _ ->
            #{<<"kind">> => <<"cancelled">>}
    end;
mcp_auth_result(runtime_refresh, #{<<"runtimeRefreshSupported">> := true}) ->
    #{<<"kind">> => <<"runtimeRefresh">>};
mcp_auth_result(_Other, _Request) ->
    #{<<"kind">> => <<"cancelled">>}.

%% A non-empty message (an empty error would read as no error).
failure_message(_Class, Reason) when is_binary(Reason), Reason =/= <<>> ->
    Reason;
failure_message(_Class, Reason) ->
    unicode:characters_to_binary(io_lib:format("~tp", [Reason])).

rpc_error_message(#{<<"message">> := Message}) when is_binary(Message), Message =/= <<>> ->
    Message;
rpc_error_message(Reason) ->
    failure_message(error, Reason).
