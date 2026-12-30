-module(gleam_otp_external).

-export([
    application_stopped/0,
    convert_system_message/1,
    identity/1,
    make_timeout/1,
    convert_erlang_start_error/1,
    system_continue/3,
    system_terminate/4,
    system_code_change/4,
    debug_in/2,
    debug_noreply/2
]).

identity(X) -> X.

make_timeout(X) when X < 0 -> infinity;
make_timeout(X) -> X.

% TODO: support other system messages
%   {replace_state, StateFn}
%   {change_code, Mod, Vsn, Extra}
%   {terminate, Reason}
convert_system_message({system, {From, Ref}, Request}) when is_pid(From) ->
    Reply = fun(Msg) ->
        case Ref of 
            [alias|Alias] = Tag when is_reference(Alias) ->
                erlang:send(Alias, {Tag, Msg});
            [[alias|Alias] | _] = Tag when is_reference(Alias) ->
                erlang:send(Alias, {Tag, Msg});
            _ ->
                erlang:send(From, {Ref, Msg})
        end,
        nil
    end,
    Tag = case Request of
        RequestTuple when is_tuple(RequestTuple) ->
            element(1, RequestTuple);
        _ ->
            Request
    end,
    System = fun(Callback) ->
        {system, {Tag, Callback}}
    end,
    case Request of
        get_status -> System(fun(Status) -> Reply(process_status(Status)) end);
        get_state -> System(fun(State) -> Reply({ok, State}) end);
        suspend -> System(fun() -> Reply(ok) end);
        resume -> System(fun() -> Reply(ok) end);
        {debug, _} -> System(fun(Parent, DebugState, Continue) ->
            sys:handle_system_msg(
                Request,
                {From, Ref},
                Parent,
                ?MODULE,
                DebugState,
                Continue
            )
        end);
        Other -> {unexpected, Other}
    end.

process_status({status_info, Module, Parent, Mode, DebugState, State}) ->
     Data = [
         get(), Mode, Parent, DebugState,
         [{header, "Status for Gleam process " ++ pid_to_list(self())},
           {data, [
             {"Gleam behaviour", Module},
             {"Status", Mode},
             {"Parent", Parent}]},
          {data, [{"State", State}]}
         ]
     ],
     {status, self(), {module, Module}, Data}.

application_stopped() ->
    ok.

convert_erlang_start_error({already_started, _}) ->
    {init_failed, <<"already started">>};
convert_erlang_start_error(Term) ->
    {init_exited, {abnormal, Term}}.

system_continue(_Parent, Debug, Continue) ->
    Continue(Debug).

system_terminate(Reason, _Parent, _Debug, _Misc) ->
    exit(Reason).

system_code_change(Misc, _Module, _OldVsn, _Extra) ->
    {ok, Misc}.

debug_in([], _Message) ->
    [];

debug_in(Debug, Message) ->
    sys:handle_debug(
        Debug,
        fun print_event/3,
        self(),
        {in, Message}
    ).

debug_noreply([], _State) ->
    [];

debug_noreply(Debug, State) ->
    sys:handle_debug(
        Debug,
        fun print_event/3,
        self(),
        {noreply, State}
    ).

print_event(Device, Event, Name) ->
    io:format(Device, "*DBG* ~tp ~tp~n", [Name, Event]).
