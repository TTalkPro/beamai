%%%-------------------------------------------------------------------
%%% @doc manager 级超时 / 调用方被杀之后，不留下活着的工具进程
%%%
%%% 以前 batch worker、并发 tool worker、handler 子进程层层只 monitor 不 link：
%%% batch_timeout / tool_gather_timeout 到点 kill 的只是中间层，handler 子进程
%%% 照跑（实测每超时一次多一个进程）。见 designs/runtime_hardening_round2.md §3.1。
%%% @end
%%%-------------------------------------------------------------------
-module(beamai_tcm_kill_tree_tests).

-include_lib("eunit/include/eunit.hrl").

%% 串行 manager 的 batch_timeout
sequential_batch_timeout_leaves_no_handler_test_() ->
    {timeout, 10, fun() ->
        TCM = beamai_tool_calling_manager:sequential(#{batch_timeout => 200}),
        #{records := [Rec]} = run(TCM, [hang]),
        ?assert(maps:is_key(error, Rec)),
        assert_leaves_dead(1)
    end}.

%% 并发 manager 的 batch_timeout：两个卡死的工具都要退出
concurrent_batch_timeout_leaves_no_handler_test_() ->
    {timeout, 10, fun() ->
        TCM = beamai_tool_calling_manager:concurrent(#{batch_timeout => 200}),
        #{records := Recs} = run(TCM, [hang, hang]),
        ?assertEqual(2, length(Recs)),
        assert_leaves_dead(2)
    end}.

%% 并发收集的 tool_gather_timeout：健康工具结果保留，卡死工具的 handler 退出
gather_timeout_leaves_no_handler_test_() ->
    {setup,
     fun() -> application:set_env(beamai_agent, tool_gather_timeout, 200) end,
     fun(_) -> application:unset_env(beamai_agent, tool_gather_timeout) end,
     {timeout, 10, fun() ->
         TCM = beamai_tool_calling_manager:concurrent(),
         #{records := [HangRec, GoodRec]} = run(TCM, [hang, good]),
         ?assert(maps:is_key(error, HangRec)),
         ?assertEqual(<<"fine">>, maps:get(result, GoodRec)),
         assert_leaves_dead(1)
     end}}.

%% 调用方（agent 进程）被宿主 kill：正在执行的工具随之退出
caller_killed_leaves_no_handler_test_() ->
    {timeout, 10, fun() ->
        Self = self(),
        Caller = spawn(fun() ->
            run(beamai_tool_calling_manager:concurrent(), [hang, hang], Self)
        end),
        Leaves = [receive {leaf, P} -> P after 2000 -> error(no_leaf) end
                  || _ <- [1, 2]],
        exit(Caller, kill),
        ?assert(lists:all(fun wait_dead/1, Leaves))
    end}.

%% 调用方本来 trap_exit（如 gen_server）：执行完标志保持、信箱里没有残留 'EXIT'
trapping_caller_unaffected_test_() ->
    {timeout, 10, fun() ->
        Self = self(),
        spawn(fun() ->
            process_flag(trap_exit, true),
            #{records := Recs} = run(beamai_tool_calling_manager:concurrent(),
                                     [good, good], Self),
            {trap_exit, Flag} = process_info(self(), trap_exit),
            {messages, Msgs} = process_info(self(), messages),
            Self ! {done, length(Recs), Flag, [M || {'EXIT', _, _} = M <- Msgs]}
        end),
        receive
            {done, N, Flag, Exits} ->
                ?assertEqual(2, N),
                ?assertEqual(true, Flag),
                ?assertEqual([], Exits)
        after 5000 -> error(no_result)
        end
    end}.

%% 并发路径内联执行 handler（批次 D1）后：工具代码 spawn_link 的进程崩溃仍只算
%% 该工具的 error，同批健康工具结果照常；嵌套 invoke 不受内联影响
concurrent_inline_crash_stays_per_tool_test_() ->
    {timeout, 10, fun() ->
        Boom = #{name => <<"boom">>, description => <<"crashes via link">>,
                 handler => fun(_) ->
                     spawn_link(fun() -> exit(boom) end),
                     timer:sleep(infinity)
                 end},
        Good = #{name => <<"good">>, description => <<"fine">>,
                 handler => fun(_) -> {ok, <<"fine">>} end},
        Nested = #{name => <<"nested">>, description => <<"invokes a crashing tool">>,
                   handler => fun(_) ->
                       Inner = #{name => <<"inner">>, handler => fun(_) ->
                           spawn_link(fun() -> exit(inner_boom) end),
                           timer:sleep(infinity)
                       end},
                       {error, _} = beamai_tool:invoke(Inner, #{}),
                       {ok, <<"survived inner crash">>}
                   end},
        K = beamai_chat_client:add_tools(beamai_chat_client:new(), [Boom, Good, Nested]),
        TCs = [#{id => <<"1">>, name => <<"boom">>, arguments => #{}},
               #{id => <<"2">>, name => <<"good">>, arguments => #{}},
               #{id => <<"3">>, name => <<"nested">>, arguments => #{}}],
        #{records := [BoomRec, GoodRec, NestedRec]} =
            beamai_tool_calling_manager:execute_tool_calls(
              beamai_tool_calling_manager:concurrent(), K, TCs, #{parallel => true}),
        ?assert(maps:is_key(error, BoomRec)),
        ?assertEqual(<<"fine">>, maps:get(result, GoodRec)),
        ?assertEqual(<<"survived inner crash">>, maps:get(result, NestedRec))
    end}.

%%====================================================================
%% Helpers
%%====================================================================

run(TCM, Kinds) -> run(TCM, Kinds, self()).

run(TCM, Kinds, Notify) ->
    Hang = #{name => <<"hang">>, description => <<"blocks forever">>,
             handler => fun(_) -> Notify ! {leaf, self()}, timer:sleep(infinity) end},
    Good = #{name => <<"good">>, description => <<"fine">>,
             handler => fun(_) -> {ok, <<"fine">>} end},
    K = beamai_chat_client:add_tools(beamai_chat_client:new(), [Hang, Good]),
    TCs = [#{id => integer_to_binary(I), name => atom_to_binary(Kind), arguments => #{}}
           || {I, Kind} <- lists:zip(lists:seq(1, length(Kinds)), Kinds)],
    %% parallel => true：否则并发 manager 也走串行路径
    beamai_tool_calling_manager:execute_tool_calls(TCM, K, TCs, #{parallel => true}).

assert_leaves_dead(N) ->
    Leaves = [receive {leaf, P} -> P after 2000 -> error(no_leaf) end
              || _ <- lists:seq(1, N)],
    ?assert(lists:all(fun wait_dead/1, Leaves)).

wait_dead(Pid) -> wait_dead(Pid, 50).
wait_dead(_Pid, 0) -> false;
wait_dead(Pid, N) ->
    case is_process_alive(Pid) of
        false -> true;
        true -> timer:sleep(20), wait_dead(Pid, N - 1)
    end.
