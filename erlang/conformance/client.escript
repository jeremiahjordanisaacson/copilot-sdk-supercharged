#!/usr/bin/env escript
%% Protocol conformance client for the Erlang SDK (scenarios and result format:
%% test/conformance/README.md). It uses only the SDK's public API, so it
%% doubles as a usage example: a custom tool with a permission handler, tool
%% progress, and an ask_user handler.
%%
%% Run it through the runner from erlang/ after conformance/build.sh:
%%   node ../test/conformance/run.mjs --scenario all -- bash conformance/client.sh
-mode(compile).

-define(SCENARIOS, [<<"tools">>, <<"permission-reject">>, <<"tool-progress">>, <<"ask-user">>]).
-define(MODEL, <<"claude-sonnet-4.5">>).
-define(TOOL_PROMPT, <<"Use encrypt_string to encrypt this string: Hello">>).
-define(ASK_USER_PROMPT, <<"Ask me to choose between 'Option A' and 'Option B' using the ask_user "
                           "tool. Wait for my response before continuing.">>).

main(_Args) ->
    add_code_paths(),
    %% A crash of a linked SDK process must still end with a result line.
    process_flag(trap_exit, true),
    Scenario = unicode:characters_to_binary(os:getenv("CONFORMANCE_SCENARIO", "")),
    Recorder = spawn_link(fun() -> recorder(empty_result(Scenario)) end),
    Failure = case lists:member(Scenario, ?SCENARIOS) of
        true ->
            try run(Scenario, Recorder) of
                _ -> undefined
            catch
                Class:Reason:Stack ->
                    io:format(standard_error, "~p:~p~n~p~n", [Class, Reason, Stack]),
                    iolist_to_binary(io_lib:format("~p: ~tp", [Class, Reason]))
            end;
        false ->
            iolist_to_binary(io_lib:format("unknown scenario ~tp; expected one of ~ts",
                                           [Scenario, lists:join(<<", ">>, ?SCENARIOS)]))
    end,
    case Failure of
        undefined -> ok;
        _         -> Recorder ! {set_error, Failure}
    end,
    Recorder ! {get, self()},
    Result = receive
        {result, R} -> R
    end,
    io:format("CONFORMANCE_RESULT ~s~n", [jsx:encode(Result)]),
    halt(0).

%% The SDK and jsx as built by conformance/build.sh (rebar3 compile).
add_code_paths() ->
    Base = case os:getenv("REBAR_BASE_DIR") of
        false -> "_build";
        ""    -> "_build";
        Dir   -> Dir
    end,
    code:add_pathsa(filelib:wildcard(filename:join([Base, "default", "lib", "*", "ebin"]))).

empty_result(Scenario) ->
    #{
        <<"scenario">>           => Scenario,
        <<"toolCalls">>          => [],
        <<"permissionRequests">> => [],
        <<"progressMessages">>   => [],
        <<"userInputRequests">>  => [],
        <<"finalMessage">>       => <<>>,
        <<"error">>              => null
    }.

%% Collects what the handlers and events saw.
recorder(Result) ->
    receive
        {record, Field, Entry} ->
            recorder(Result#{Field => maps:get(Field, Result) ++ [Entry]});
        {set, Field, Value} ->
            recorder(Result#{Field => Value});
        {set_error, Message} ->
            case maps:get(<<"error">>, Result) of
                null -> recorder(Result#{<<"error">> => Message});
                _    -> recorder(Result)
            end;
        {get, From} ->
            From ! {result, Result},
            recorder(Result)
    end.

run(Scenario, Recorder) ->
    WorkDir = os:getenv("CONFORMANCE_WORK_DIR"),
    Limit = list_to_integer(os:getenv("CONFORMANCE_TIMEOUT_SECONDS", "180")),
    %% Report our own timeout before the runner's per-scenario limit kills us.
    WaitMs = max(10, Limit - 20) * 1000,
    %% No cli_path: the SDK starts the CLI named by COPILOT_CLI_PATH over stdio,
    %% in the work directory, with the inherited environment (no token needed).
    {ok, Client} = copilot_client:start_link(#{cwd => WorkDir, auto_start => false}),
    try
        case copilot_client:start_cli(Client) of
            ok              -> ok;
            {error, Reason} -> error({start_cli_failed, Reason})
        end,
        Config0 = #{
            model                 => ?MODEL,
            working_directory     => unicode:characters_to_binary(WorkDir),
            on_permission_request => fun(Request, _Invocation) ->
                Recorder ! {record, <<"permissionRequests">>,
                            #{<<"kind">> => maps:get(<<"kind">>, Request)}},
                case Scenario of
                    <<"permission-reject">> -> reject;
                    _                       -> approve_once
                end
            end
        },
        Config = case Scenario of
            <<"ask-user">> ->
                Config0#{on_user_input_request => fun(Request) ->
                    Recorder ! {record, <<"userInputRequests">>,
                                #{<<"question">> => maps:get(<<"question">>, Request)}},
                    copilot_types:user_input_response(<<"Option A">>, false)
                end};
            _ ->
                Config0#{tools => [encrypt_tool(Scenario, Recorder)]}
        end,
        Session = case copilot_client:create_session(Client, Config) of
            {ok, Pid}                -> Pid;
            {error, CreateReason}    -> error({create_session_failed, CreateReason})
        end,
        SessionId = copilot_session:session_id(Session),
        _ = copilot_session:subscribe(Session, self()),
        Prompt = case Scenario of
            <<"ask-user">> -> ?ASK_USER_PROMPT;
            _              -> ?TOOL_PROMPT
        end,
        case copilot_session:send(Session, #{prompt => Prompt}) of
            {ok, _MessageId}    -> ok;
            {error, SendReason} -> error({send_failed, SendReason})
        end,
        Deadline = erlang:monotonic_time(millisecond) + WaitMs,
        FinalMessage = await_idle(Recorder, SessionId, Deadline, <<>>, WaitMs),
        Recorder ! {set, <<"finalMessage">>, FinalMessage},
        _ = copilot_session:disconnect(Session),
        ok
    after
        catch copilot_client:stop(Client)
    end.

encrypt_tool(Scenario, Recorder) ->
    Parameters = #{
        <<"type">>       => <<"object">>,
        <<"properties">> => #{<<"input">> => #{<<"type">> => <<"string">>,
                                               <<"description">> => <<"String to encrypt">>}},
        <<"required">>   => [<<"input">>]
    },
    copilot_tools:define_tool(<<"encrypt_string">>, <<"Encrypts a string">>, Parameters,
        fun(Arguments, Invocation) ->
            Recorder ! {record, <<"toolCalls">>,
                        #{<<"name">> => maps:get(<<"toolName">>, Invocation),
                          <<"arguments">> => Arguments}},
            case Scenario of
                %% Best-effort by contract: never fails, even on runtimes
                %% without session.tools.reportProgress.
                <<"tool-progress">> -> copilot_tools:report_progress(Invocation, <<"encrypting">>);
                _                   -> ok
            end,
            string:uppercase(maps:get(<<"input">>, Arguments))
        end).

%% Returns the content of the last assistant.message before session.idle.
await_idle(Recorder, SessionId, Deadline, Last, WaitMs) ->
    Remaining = max(0, Deadline - erlang:monotonic_time(millisecond)),
    receive
        {copilot_session_event, SessionId, Event} ->
            case Event of
                %% Sub-agent events never end the main turn.
                #{agent_id := AgentId} when is_binary(AgentId), AgentId =/= <<>> ->
                    await_idle(Recorder, SessionId, Deadline, Last, WaitMs);
                #{type := <<"assistant.message">>, data := Data} ->
                    Content = case maps:get(<<"content">>, Data, <<>>) of
                        C when is_binary(C) -> C;
                        _                   -> <<>>
                    end,
                    await_idle(Recorder, SessionId, Deadline, Content, WaitMs);
                #{type := <<"tool.execution_progress">>, data := Data} ->
                    Recorder ! {record, <<"progressMessages">>,
                                maps:get(<<"progressMessage">>, Data, <<>>)},
                    await_idle(Recorder, SessionId, Deadline, Last, WaitMs);
                #{type := <<"session.error">>, data := Data} ->
                    Message = iolist_to_binary(io_lib:format("session.error: ~ts",
                                                             [maps:get(<<"message">>, Data, <<>>)])),
                    Recorder ! {set_error, Message},
                    await_idle(Recorder, SessionId, Deadline, Last, WaitMs);
                #{type := <<"session.idle">>} ->
                    Last;
                _ ->
                    await_idle(Recorder, SessionId, Deadline, Last, WaitMs)
            end
    after Remaining ->
        Recorder ! {set_error, iolist_to_binary(io_lib:format(
            "timed out after ~bs waiting for session.idle", [WaitMs div 1000]))},
        Last
    end.
