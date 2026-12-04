%%%-------------------------------------------------------------------
%%% @doc 工具超时后不留下活着的 handler 进程
%%%
%%% timeout_filter 到点时 kill 的是它自己的子进程；handler 子进程在更下一层。
%%% 以前只 monitor 不 link，handler 子进程会一直跑完（副作用照样发生）。
%%% @end
%%%-------------------------------------------------------------------
-module(beamai_tool_kill_tree_tests).

-include_lib("eunit/include/eunit.hrl").

%% 工具自身声明的 timeout：handler 子进程被 kill
declared_timeout_leaves_no_handler_test() ->
    Self = self(),
    Tool = #{name => <<"hang">>, timeout => 50,
             handler => fun(_) -> Self ! {leaf, self()}, timer:sleep(infinity) end},
    ?assertMatch({error, #{class := timeout}}, beamai_tool:invoke(Tool, #{})),
    Leaf = receive {leaf, P} -> P after 1000 -> error(no_leaf) end,
    ?assert(wait_dead(Leaf)).

%% timeout_filter 到点：它下面的 handler 子进程也要退出
timeout_filter_kills_handler_below_test() ->
    Self = self(),
    Tool = #{name => <<"hang">>,
             handler => fun(_) -> Self ! {leaf, self()}, timer:sleep(infinity) end},
    Around = beamai_filter:hook(beamai_filters:timeout_filter(50), around_tool),
    Next = fun(_Req) -> beamai_tool:invoke(Tool, #{}) end,
    ?assertThrow(timeout, Around(#{}, #{}, Next)),
    Leaf = receive {leaf, P} -> P after 1000 -> error(no_leaf) end,
    ?assert(wait_dead(Leaf)),
    {trap_exit, Flag} = process_info(self(), trap_exit),
    ?assertEqual(false, Flag).

%% 工具内 spawn_link 的进程崩溃：仍只算该工具的 error（故障单元不扩大）
linked_crash_still_tool_error_test() ->
    Tool = #{name => <<"boom">>,
             handler => fun(_) ->
                 spawn_link(fun() -> exit(boom) end),
                 timer:sleep(infinity)
             end},
    ?assertMatch({error, #{class := exit, reason := boom}},
                 beamai_tool:invoke(Tool, #{})),
    ?assert(is_process_alive(self())).

wait_dead(Pid) -> wait_dead(Pid, 50).
wait_dead(_Pid, 0) -> false;
wait_dead(Pid, N) ->
    case is_process_alive(Pid) of
        false -> true;
        true -> timer:sleep(20), wait_dead(Pid, N - 1)
    end.
