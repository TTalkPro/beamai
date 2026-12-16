%%%-------------------------------------------------------------------
%%% @doc 子 agent 上下文传播（context_mode）与异步事件消费者
%%% （designs/spring_ai_borrow.md §7）
%%% @end
%%%-------------------------------------------------------------------
-module(beamai_delegate_context_tests).

-include_lib("eunit/include/eunit.hrl").

parent_history() ->
    [#{role => system, content => <<"parent system">>},
     #{role => user, content => <<"my name is Ada">>},
     #{role => assistant, content => <<"hi Ada">>},
     #{role => user, content => <<"look it up">>},
     #{role => assistant, content => null,
       tool_calls => [#{id => <<"p1">>, type => <<"function">>,
                        function => #{name => <<"delegate">>, arguments => <<"{}">>}}]}].

ctx() ->
    beamai_context:with_conversation_id(beamai_context:new(), <<"parent-conv">>).

%% 子 agent 收到的消息
sub_messages(ToolConfig) ->
    Test = self(),
    meck:new(beamai_chat_model, [passthrough]),
    meck:expect(beamai_chat_model, chat, fun(_C, Msgs, _O) ->
        Test ! {sub_messages, Msgs},
        {ok, #{content => <<"sub done">>, finish_reason => <<"stop">>}}
    end),
    try
        Tool = beamai_agent_delegate:tool(ToolConfig#{
            name => <<"delegate">>,
            subagent => maps:get(subagent, ToolConfig,
                                 fun(_A, _C) -> #{llm => {mock, #{}}} end)}),
        Handler = maps:get(handler, Tool),
        ?assertEqual({ok, <<"sub done">>}, Handler(#{<<"task">> => <<"TASK">>}, ctx())),
        receive {sub_messages, M} -> M after 1000 -> error(no_sub_call) end
    after
        meck:unload(beamai_chat_model)
    end.

contents(Msgs) -> [C || #{content := C} <- Msgs].

isolated_by_default_test() ->
    ?assertEqual([<<"TASK">>], contents(sub_messages(#{}))).

forked_sees_parent_text_messages_test() ->
    Msgs = sub_messages(#{context_mode => forked,
                          parent_memory => beamai_memory_provider_seed:new(parent_history())}),
    ?assertEqual([<<"my name is Ada">>, <<"hi Ada">>, <<"look it up">>, <<"TASK">>],
                 contents(Msgs)),
    ?assertNot(lists:any(fun(M) -> maps:is_key(tool_calls, M) end, Msgs)).

forked_window_test() ->
    Msgs = sub_messages(#{context_mode => forked, parent_window => 1,
                          parent_memory => beamai_memory_provider_seed:new(parent_history())}),
    ?assertEqual([<<"look it up">>, <<"TASK">>], contents(Msgs)).

%% 父会话窗口切掉这一轮的用户原话时，原话仍要留给子 agent（对照 clj-agent 的 :keep-last-user?）
forked_window_keeps_last_user_test() ->
    Parent = [#{role => user, content => <<"原话：整理家族树"/utf8>>},
              #{role => assistant, content => <<"a1">>},
              #{role => assistant, content => <<"a2">>}],
    Msgs = sub_messages(#{context_mode => forked, parent_window => 1,
                          parent_memory => beamai_memory_provider_seed:new(Parent)}),
    ?assertEqual([<<"原话：整理家族树"/utf8>>, <<"a2">>, <<"TASK">>], contents(Msgs)).

delegated_behaves_like_forked_test() ->
    Msgs = sub_messages(#{context_mode => delegated,
                          parent_memory => beamai_memory_provider_seed:new(parent_history())}),
    ?assertEqual(4, length(Msgs)).

custom_mode_test() ->
    F = fun(Parent, #{<<"task">> := <<"TASK">>}, Ctx) ->
        ?assertEqual(<<"parent-conv">>, beamai_context:conversation_id(Ctx)),
        ?assertEqual(5, length(Parent)),
        [#{role => user, content => <<"custom seed">>}]
    end,
    Msgs = sub_messages(#{context_mode => F,
                          parent_memory => beamai_memory_provider_seed:new(parent_history())}),
    ?assertEqual([<<"custom seed">>, <<"TASK">>], contents(Msgs)).

explicit_sub_memory_wins_test() ->
    Msgs = sub_messages(#{context_mode => forked,
                          parent_memory => beamai_memory_provider_seed:new(parent_history()),
                          subagent => fun(_A, _C) ->
                              #{llm => {mock, #{}},
                                memory => beamai_memory_provider_seed:new(
                                            [#{role => user, content => <<"own">>}])}
                          end}),
    ?assertEqual([<<"own">>, <<"TASK">>], contents(Msgs)).

forked_reads_real_store_test() ->
    Name = beamai_delegate_context_tests_mem,
    {ok, Pid} = beamai_chat_memory_ets:start_link(Name),
    unlink(Pid),
    try
        Handle = beamai_chat_memory_ets:handle(Name),
        Provider = beamai_memory_provider:default(Handle),
        ok = beamai_memory_provider:append(Provider, <<"parent-conv">>,
                                           [#{role => user, content => <<"stored">>}]),
        Msgs = sub_messages(#{context_mode => forked, parent_memory => Provider}),
        ?assertEqual([<<"stored">>, <<"TASK">>], contents(Msgs)),
        %% 子 agent 的消息不写回父会话
        ?assertEqual(1, length(beamai_memory_provider:history(Provider, <<"parent-conv">>)))
    after
        beamai_chat_memory_ets:stop(Name)
    end.

missing_parent_memory_is_badarg_test() ->
    ?assertError({badarg, {context_mode_requires_parent_memory, forked}},
                 beamai_agent_delegate:tool(#{name => <<"d">>, context_mode => forked,
                                              subagent => fun(_, _) -> #{} end})),
    ?assertError({badarg, {invalid_context_mode, shared}},
                 beamai_agent_delegate:tool(#{name => <<"d">>, context_mode => shared,
                                              subagent => fun(_, _) -> #{} end})).

%%====================================================================
%% async_consumer
%%====================================================================

event(Seq) ->
    beamai_agent_event:new(turn_started, #{run_id => <<"r">>}, #{}, Seq).

async_consumer_keeps_order_test() ->
    Test = self(),
    C = beamai_agent_event:async_consumer(fun(E) -> Test ! {got, maps:get(sequence, E)} end),
    [ok = beamai_agent_event:publish(event(I), C) || I <- lists:seq(1, 50)],
    ?assertEqual(lists:seq(1, 50), [receive {got, S} -> S after 1000 -> timeout end
                                    || _ <- lists:seq(1, 50)]).

async_consumer_does_not_block_test() ->
    Test = self(),
    C = beamai_agent_event:async_consumer(fun(E) -> timer:sleep(200), Test ! {got, E} end),
    T0 = erlang:monotonic_time(millisecond),
    ok = beamai_agent_event:publish(event(1), C),
    ?assert(erlang:monotonic_time(millisecond) - T0 < 100),
    receive {got, _} -> ok after 1000 -> ?assert(false) end.

async_consumer_survives_crash_test() ->
    Test = self(),
    C = beamai_agent_event:async_consumer(fun(#{sequence := 1}) -> error(boom);
                                             (#{sequence := S}) -> Test ! {got, S} end),
    ok = beamai_agent_event:publish(event(1), C),
    ok = beamai_agent_event:publish(event(2), C),
    receive {got, S} -> ?assertEqual(2, S) after 1000 -> ?assert(false) end.

async_consumer_drops_over_max_queue_test() ->
    Test = self(),
    Gate = make_ref(),
    C = beamai_agent_event:async_consumer(
          fun(#{sequence := 1}) -> receive Gate -> ok end;
             (#{sequence := S}) -> Test ! {got, S} end,
          #{max_queue => 2, on_drop => fun(#{sequence := S}) -> Test ! {dropped, S} end,
            owner => self()}),
    ok = beamai_agent_event:publish(event(1), C),
    timer:sleep(50),                        %% 1 号已被取走，正卡在消费者里
    [ok = beamai_agent_event:publish(event(I), C) || I <- [2, 3, 4, 5]],
    ?assertEqual([4, 5], [receive {dropped, S} -> S after 500 -> timeout end || _ <- [1, 2]]),
    %% 放行后已排队的 2、3 照常送达
    Worker = worker_of(C),
    Worker ! Gate,
    ?assertEqual([2, 3], [receive {got, S} -> S after 1000 -> timeout end || _ <- [1, 2]]).

async_consumer_stops_with_owner_test() ->
    Test = self(),
    Owner = spawn(fun() -> receive stop -> ok end end),
    C = beamai_agent_event:async_consumer(fun(#{sequence := S}) -> Test ! {got, S} end,
                                          #{owner => Owner}),
    Worker = worker_of(C),
    MRef = erlang:monitor(process, Worker),
    ok = beamai_agent_event:publish(event(7), C),
    Owner ! stop,
    receive {got, 7} -> ok after 1000 -> ?assert(false) end,
    receive {'DOWN', MRef, process, Worker, _} -> ok after 1000 -> ?assert(false) end,
    %% worker 已退出后再发也不报错
    ?assertEqual(ok, beamai_agent_event:publish(event(8), C)).

worker_of(C) ->
    {env, Env} = erlang:fun_info(C, env),
    [W] = [P || P <- Env, is_pid(P), P =/= self()],
    W.
