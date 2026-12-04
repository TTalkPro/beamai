%%%-------------------------------------------------------------------
%%% @doc beamai_proc：被杀时整棵进程树一起走，且不改变调用方的退出语义
%%%
%%% 这些测试钉住 designs/runtime_hardening_round2.md §3.1 的五条：
%%% 子进程随调用方退出；子进程崩溃不反向带走调用方；调用方本来 trap_exit 时
%%% 外来 'EXIT' 不被吞；本来不 trap 时外来非 normal 'EXIT' 仍让调用方退出；
%%% trap 标志用完恢复。
%%% @end
%%%-------------------------------------------------------------------
-module(beamai_proc_tests).

-include_lib("eunit/include/eunit.hrl").

%%====================================================================
%% call/2 基本语义
%%====================================================================

ok_result_test() ->
    ?assertEqual({ok, 42}, beamai_proc:call(fun() -> 42 end, 1000)),
    ?assertEqual(false, trap_flag()).

timeout_kills_child_test() ->
    Self = self(),
    ?assertEqual(timeout, beamai_proc:call(fun() ->
        Self ! {child, self()},
        timer:sleep(infinity)
    end, 50)),
    Child = receive {child, P} -> P after 1000 -> error(no_child) end,
    ?assert(wait_dead(Child)),
    ?assertEqual(false, trap_flag()),
    ?assertEqual([], exit_messages()).

%% 子进程里 spawn_link 的进程崩溃：只算子进程的 down，调用方不受牵连
linked_crash_in_child_is_down_not_caller_death_test() ->
    Result = beamai_proc:call(fun() ->
        spawn_link(fun() -> exit(boom) end),
        timer:sleep(infinity)
    end, 2000),
    ?assertEqual({down, boom}, Result),
    ?assertEqual(false, trap_flag()),
    ?assertEqual([], exit_messages()).

%%====================================================================
%% 调用方被杀 / 外来退出信号
%%====================================================================

%% 调用方被 kill：子进程随之退出（以前只 monitor，子进程会一直跑）
caller_killed_child_dies_test() ->
    Self = self(),
    Caller = spawn(fun() ->
        beamai_proc:call(fun() ->
            Self ! {child, self()},
            timer:sleep(infinity)
        end, infinity)
    end),
    Child = receive {child, P} -> P after 1000 -> error(no_child) end,
    exit(Caller, kill),
    ?assert(wait_dead(Caller)),
    ?assert(wait_dead(Child)).

%% 调用方本来不 trap：被 link 的进程非 normal 退出 → 调用方仍按原语义退出，
%% 且先把子进程 kill 掉
foreign_abnormal_exit_still_kills_caller_test() ->
    Self = self(),
    Caller = spawn(fun() ->
        Peer = spawn_link(fun() -> receive go -> exit(peer_died) end end),
        Self ! {peer, Peer},
        beamai_proc:call(fun() ->
            Self ! {child, self()},
            timer:sleep(infinity)
        end, infinity),
        Self ! should_not_get_here
    end),
    MRef = erlang:monitor(process, Caller),
    Peer = receive {peer, P1} -> P1 after 1000 -> error(no_peer) end,
    Child = receive {child, P2} -> P2 after 1000 -> error(no_child) end,
    Peer ! go,
    receive
        {'DOWN', MRef, process, Caller, Reason} -> ?assertEqual(peer_died, Reason)
    after 2000 -> error(caller_survived)
    end,
    ?assert(wait_dead(Child)),
    receive should_not_get_here -> error(caller_continued) after 0 -> ok end.

%% 外来 normal 退出：不 trap 时本就无影响，call 照常完成
foreign_normal_exit_ignored_test() ->
    Self = self(),
    Caller = spawn(fun() ->
        Peer = spawn_link(fun() -> receive go -> ok end end),
        Self ! {peer, Peer},
        R = beamai_proc:call(fun() ->
            receive after 100 -> done end
        end, 2000),
        Self ! {result, R, trap_flag(), exit_messages()}
    end),
    Peer = receive {peer, P} -> P after 1000 -> error(no_peer) end,
    Peer ! go,
    receive
        {result, R, Flag, Exits} ->
            ?assertEqual({ok, done}, R),
            ?assertEqual(false, Flag),
            ?assertEqual([], Exits)
    after 2000 -> error(no_result)
    end,
    _ = Caller.

%% 调用方本来就 trap：外来 'EXIT' 原样留在信箱，标志保持 true，子进程的 'EXIT' 被清掉
trapping_caller_keeps_foreign_exit_test() ->
    Self = self(),
    spawn(fun() ->
        process_flag(trap_exit, true),
        Peer = spawn_link(fun() -> receive go -> exit(peer_died) end end),
        R = beamai_proc:call(fun() ->
            Peer ! go,
            receive after 100 -> done end
        end, 2000),
        Self ! {result, R, trap_flag(), exit_messages(), Peer}
    end),
    receive
        {result, R, Flag, Exits, Peer} ->
            ?assertEqual({ok, done}, R),
            ?assertEqual(true, Flag),
            ?assertEqual([{'EXIT', Peer, peer_died}], Exits)
    after 2000 -> error(no_result)
    end.

%%====================================================================
%% kill_child/1
%%====================================================================

%% 先 unlink 再 kill：killed 不会沿 link 打回调用方
kill_child_does_not_kill_caller_test() ->
    Prev = beamai_proc:trap_enter(),
    {Pid, MRef} = beamai_proc:spawn_child(fun() -> timer:sleep(infinity) end),
    beamai_proc:trap_leave(Prev, [Pid]),
    %% 已 unlink；重新 link 后再走 kill_child，验证 killed 不回传
    link(Pid),
    beamai_proc:kill_child(Pid),
    receive {'DOWN', MRef, process, Pid, killed} -> ok after 1000 -> error(no_down) end,
    ?assert(is_process_alive(self())),
    ?assertEqual([], exit_messages()).

%%====================================================================
%% Helpers
%%====================================================================

trap_flag() ->
    {trap_exit, Flag} = process_info(self(), trap_exit),
    Flag.

exit_messages() ->
    {messages, Msgs} = process_info(self(), messages),
    [M || {'EXIT', _, _} = M <- Msgs].

wait_dead(Pid) -> wait_dead(Pid, 50).
wait_dead(_Pid, 0) -> false;
wait_dead(Pid, N) ->
    case is_process_alive(Pid) of
        false -> true;
        true -> timer:sleep(20), wait_dead(Pid, N - 1)
    end.
