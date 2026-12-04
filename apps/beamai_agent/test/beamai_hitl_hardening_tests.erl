%%%-------------------------------------------------------------------
%%% @doc HITL 与子 agent 加固（designs/runtime_hardening_round2.md §5，批次 C）
%%%
%%% - resume 原子认领暂停：并发 resume 只执行一次被批准的工具
%%% - resume 出错把快照存回，HITL 还能再续
%%% - pause_take / pause_exists：ETS / DETS 实现与未实现时的退化路径
%%% - 每次 run 只问"有无暂停"，不读出整份快照
%%% - 事件序号：共享同一 agent 值并发 run 不互相干扰；跨进程恢复后接着编号
%%% - 子 agent：随 link_to 进程结束、随管理器结束、owner 校验、按 spec 的 TTL 回收
%%% - 快照检查真的能发现 fun / pid / ref
%%% - timeline 不成环
%%%
%%% 本模块同时实现一个**只有必选回调**的 pause_store（record_* 系列），
%%% 用来验证可选回调缺席时的退化路径与调用计数。
%%% @end
%%%-------------------------------------------------------------------
-module(beamai_hitl_hardening_tests).

-include_lib("eunit/include/eunit.hrl").

-behaviour(beamai_pause_store).
-export([pause_save/3, pause_load/2, pause_clear/2]).

%%====================================================================
%% 只实现必选回调的 pause_store（Ref = 公共 ETS 表）
%%====================================================================

pause_save(T, ConvId, Snap) -> bump(T, save), ets:insert(T, {{snap, ConvId}, Snap}), ok.
pause_load(T, ConvId) ->
    bump(T, load),
    case ets:lookup(T, {snap, ConvId}) of
        [{_, Snap}] -> {ok, Snap};
        [] -> none
    end.
pause_clear(T, ConvId) -> bump(T, clear), ets:delete(T, {snap, ConvId}), ok.

bump(T, Op) -> ets:update_counter(T, {count, Op}, 1, {{count, Op}, 0}).
count(T, Op) ->
    case ets:lookup(T, {count, Op}) of
        [{_, N}] -> N;
        [] -> 0
    end.

minimal_store() ->
    T = ets:new(minimal_pause_store, [public, set]),
    {{?MODULE, T}, T}.

%%====================================================================
%% pause_store：take / exists
%%====================================================================

ets_store_take_and_exists_test() ->
    {ok, Pid} = beamai_pause_store_ets:start_link(hh_ets_1),
    try
        H = beamai_pause_store_ets:handle(hh_ets_1),
        Snap = #{paused_at => erlang:system_time(millisecond), interrupt_state => #{}},
        ok = beamai_pause_store:pause_save(H, <<"c">>, Snap),
        ?assert(beamai_pause_store:pause_exists(H, <<"c">>)),
        ?assertEqual({ok, Snap}, beamai_pause_store:pause_take(H, <<"c">>)),
        ?assertEqual(none, beamai_pause_store:pause_take(H, <<"c">>)),
        ?assertNot(beamai_pause_store:pause_exists(H, <<"c">>))
    after
        gen_server:stop(Pid)
    end.

ets_store_prune_test() ->
    {ok, Pid} = beamai_pause_store_ets:start_link(hh_ets_2),
    try
        H = beamai_pause_store_ets:handle(hh_ets_2),
        Now = erlang:system_time(millisecond),
        ok = beamai_pause_store:pause_save(H, <<"old">>, #{paused_at => Now - 100000}),
        ok = beamai_pause_store:pause_save(H, <<"new">>, #{paused_at => Now}),
        ?assertEqual({ok, 1}, beamai_pause_store_ets:prune(hh_ets_2, 50000)),
        ?assertEqual([<<"new">>], beamai_pause_store_ets:conversations(hh_ets_2))
    after
        gen_server:stop(Pid)
    end.

dets_store_take_and_exists_test() ->
    Dir = tmp_dir(),
    File = filename:join(Dir, "hh_pause.dets"),
    {ok, Pid} = beamai_pause_store_dets:start_link(hh_dets_1, #{file => File}),
    try
        H = beamai_pause_store_dets:handle(hh_dets_1),
        ok = beamai_pause_store:pause_save(H, <<"c">>, #{paused_at => 1}),
        ?assert(beamai_pause_store:pause_exists(H, <<"c">>)),
        ?assertEqual({ok, #{paused_at => 1}}, beamai_pause_store:pause_take(H, <<"c">>)),
        ?assertEqual(none, beamai_pause_store:pause_take(H, <<"c">>)),
        ?assertNot(beamai_pause_store:pause_exists(H, <<"c">>))
    after
        gen_server:stop(Pid),
        file:delete(File),
        file:del_dir(Dir)
    end.

%% 只实现必选回调的后端：take 退化为 load + clear，exists 退化为 load
minimal_store_fallback_test() ->
    {H, T} = minimal_store(),
    ok = beamai_pause_store:pause_save(H, <<"c">>, #{x => 1}),
    ?assert(beamai_pause_store:pause_exists(H, <<"c">>)),
    ?assertEqual({ok, #{x => 1}}, beamai_pause_store:pause_take(H, <<"c">>)),
    ?assertEqual(none, beamai_pause_store:pause_load(H, <<"c">>)),
    ?assert(count(T, clear) >= 1).

%%====================================================================
%% resume 认领
%%====================================================================

%% 同一会话并发 resume 两次（连点两下批准）：只有一次成功，工具只执行一次
concurrent_resume_executes_tool_once_test_() ->
    {timeout, 10, fun() ->
        {ok, Pid} = beamai_pause_store_ets:start_link(hh_store_c2),
        Store = beamai_pause_store_ets:handle(hh_store_c2),
        Executed = counters:new(1, []),
        mock_llm(fun(N) ->
            case N of
                1 -> approval_call();
                _ -> {ok, #{content => <<"done">>, finish_reason => <<"stop">>}}
            end
        end),
        try
            {ok, Agent} = beamai_agent:new(approval_cfg(Store, <<"conv-c2">>, Executed)),
            {interrupt, _, Agent1} = beamai_agent:run(Agent, <<"go">>),
            Self = self(),
            Racers = [spawn(fun() ->
                          Self ! {resumed, beamai_agent:resume(Agent1, <<"approved">>)}
                      end) || _ <- [1, 2]],
            Results = [receive {resumed, R} -> R after 5000 -> timeout end || _ <- Racers],
            Oks = [R || {ok, _, _} = R <- Results],
            Errs = [R || {error, not_interrupted} = R <- Results],
            ?assertEqual(1, length(Oks)),
            ?assertEqual(1, length(Errs)),
            ?assertEqual(1, counters:get(Executed, 1))
        after
            meck:unload(beamai_chat_model),
            gen_server:stop(Pid)
        end
    end}.

%% 续跑时 LLM 报错：快照存回，换个进程（新 agent 实例）还能再 resume
resume_error_restores_snapshot_test() ->
    {ok, Pid} = beamai_pause_store_ets:start_link(hh_store_c1),
    Store = beamai_pause_store_ets:handle(hh_store_c1),
    Executed = counters:new(1, []),
    mock_llm(fun(N) ->
        case N of
            1 -> approval_call();
            2 -> {error, {http_error, 500, <<"llm down">>}};
            _ -> {ok, #{content => <<"done">>, finish_reason => <<"stop">>}}
        end
    end),
    try
        Cfg = approval_cfg(Store, <<"conv-c1">>, Executed),
        {ok, Agent} = beamai_agent:new(Cfg),
        {interrupt, _, Agent1} = beamai_agent:run(Agent, <<"go">>),
        ?assertMatch({error, _}, beamai_agent:resume(Agent1, <<"approved">>)),
        %% 快照还在：模拟重启后的新实例能发现并续上
        {ok, Fresh} = beamai_agent:new(Cfg),
        ?assert(beamai_agent:is_interrupted(Fresh)),
        ?assertMatch({ok, #{content := <<"done">>}, _},
                     beamai_agent:resume(Fresh, <<"approved">>)),
        ?assertNot(beamai_agent:is_interrupted(Fresh))
    after
        meck:unload(beamai_chat_model),
        gen_server:stop(Pid)
    end.

%% 每次 run 只问"有无暂停"，不读出整份快照
run_does_not_load_snapshot_test() ->
    {H, T} = minimal_store(),
    {ok, Agent} = beamai_agent:new(#{llm => {mock, #{}}, memory => false,
                                     conversation_id => <<"conv-exists">>,
                                     pause_store => H}),
    %% minimal store 没实现 pause_exists → 退化为 load；换成 ETS 后端则不会 load
    {ok, _, _} = beamai_agent:run(Agent, <<"hi">>),
    ?assertEqual(1, count(T, load)),
    {ok, Pid} = beamai_pause_store_ets:start_link(hh_store_exists),
    try
        Ets = beamai_pause_store_ets:handle(hh_store_exists),
        meck:new(beamai_pause_store_ets, [passthrough]),
        {ok, Agent2} = beamai_agent:new(#{llm => {mock, #{}}, memory => false,
                                          conversation_id => <<"conv-exists">>,
                                          pause_store => Ets}),
        {ok, _, _} = beamai_agent:run(Agent2, <<"hi">>),
        ?assertEqual(0, meck:num_calls(beamai_pause_store_ets, pause_load, '_')),
        ?assert(meck:num_calls(beamai_pause_store_ets, pause_exists, '_') >= 1)
    after
        meck:unload(beamai_pause_store_ets),
        gen_server:stop(Pid)
    end.

%%====================================================================
%% 事件序号
%%====================================================================

%% 宿主拿同一个 agent 值并发 run：每个 run 的序号各自从 1 连续递增
shared_agent_concurrent_runs_have_own_sequences_test() ->
    Self = self(),
    {ok, Agent} = beamai_agent:new(#{
        llm => {mock, #{}}, memory => false,
        event_consumers => [fun(E) -> Self ! {event, E} end]}),
    N = 8,
    _ = [spawn(fun() -> Self ! {ran, beamai_agent:run(Agent, <<"hi">>)} end)
         || _ <- lists:seq(1, N)],
    _ = [receive {ran, {ok, _, _}} -> ok after 5000 -> error(run_timeout) end
         || _ <- lists:seq(1, N)],
    Events = drain_events([]),
    ByRun = lists:foldl(fun(E, Acc) ->
        maps:update_with(maps:get(run_id, E), fun(L) -> [maps:get(sequence, E) | L] end,
                         [maps:get(sequence, E)], Acc)
    end, #{}, Events),
    ?assertEqual(N, map_size(ByRun)),
    maps:foreach(fun(_RunId, Seqs) ->
        Sorted = lists:sort(Seqs),
        ?assertEqual(lists:seq(1, length(Sorted)), Sorted)
    end, ByRun).

%% 跨进程恢复：续跑的事件沿用暂停时的 run_id，序号接着往下编
cross_process_resume_continues_sequence_test() ->
    {ok, Pid} = beamai_pause_store_ets:start_link(hh_store_seq),
    Store = beamai_pause_store_ets:handle(hh_store_seq),
    Executed = counters:new(1, []),
    Self = self(),
    mock_llm(fun(N) ->
        case N of
            1 -> approval_call();
            _ -> {ok, #{content => <<"done">>, finish_reason => <<"stop">>}}
        end
    end),
    try
        Cfg = (approval_cfg(Store, <<"conv-seq">>, Executed))#{
                 event_consumers => [fun(E) -> Self ! {event, E} end]},
        {ok, Agent} = beamai_agent:new(Cfg),
        {interrupt, _, _} = beamai_agent:run(Agent, <<"go">>),
        First = drain_events([]),
        [RunId] = lists:usort([maps:get(run_id, E) || E <- First]),
        MaxSeq = lists:max([maps:get(sequence, E) || E <- First]),
        {ok, Fresh} = beamai_agent:new(Cfg),
        {ok, _, _} = beamai_agent:resume(Fresh, <<"approved">>),
        Second = drain_events([]),
        ?assertEqual([RunId], lists:usort([maps:get(run_id, E) || E <- Second])),
        ?assert(lists:min([maps:get(sequence, E) || E <- Second]) > MaxSeq)
    after
        meck:unload(beamai_chat_model),
        gen_server:stop(Pid)
    end.

%%====================================================================
%% 子 agent 生命周期
%%====================================================================

subagent_test_() ->
    {foreach,
     fun() ->
         meck:new(beamai_chat_model, [passthrough]),
         %% setup 与测试体不一定在同一进程：测试体在开头登记自己的 pid
         meck:expect(beamai_chat_model, chat, fun(_C, Messages, _O) ->
             case last_user(Messages) of
                 <<"block">> ->
                     persistent_term:get({?MODULE, notify}) ! {llm_proc, self()},
                     timer:sleep(infinity);
                 Other -> {ok, #{content => Other, finish_reason => <<"stop">>}}
             end
         end),
         %% 不 link：测试体在别的进程里跑，manager_down 用例要 kill 它
         Pid = fresh_manager(#{ttl => infinity}),
         unlink(Pid),
         Pid
     end,
     fun(_Pid) ->
         case whereis(beamai_subagent_manager) of
             undefined -> ok;
             Mgr -> unlink(Mgr), exit(Mgr, kill)
         end,
         meck:unload(beamai_chat_model)
     end,
     [fun link_to_exit_kills_subagent/0,
      fun manager_down_releases_waiters_and_workers/0,
      fun owner_checked_calls/0,
      fun spec_ttl_drops_finished_entry/0]}.

%% link_to 进程退出：子 agent 被 kill、条目移除
link_to_exit_kills_subagent() ->
    persistent_term:put({?MODULE, notify}, self()),
    Caller = spawn(fun() -> timer:sleep(infinity) end),
    {ok, Id} = beamai_subagent_manager:spawn((spec(<<"block">>))#{link_to => Caller}),
    Llm = receive {llm_proc, P} -> P after 2000 -> error(no_llm_proc) end,
    exit(Caller, kill),
    ?assert(wait_until(fun() -> beamai_subagent_manager:result(Id) =:= {error, not_found} end)),
    ?assert(wait_until(fun() -> not is_process_alive(Llm) end)).

%% 管理器挂了：正在 await 的调用方立即拿到 manager_down，worker 随之退出
manager_down_releases_waiters_and_workers() ->
    persistent_term:put({?MODULE, notify}, self()),
    {ok, Id} = beamai_subagent_manager:spawn(spec(<<"block">>)),
    Llm = receive {llm_proc, P} -> P after 2000 -> error(no_llm_proc) end,
    Self = self(),
    spawn(fun() -> Self ! {awaited, beamai_subagent_manager:await(Id, 10000)} end),
    timer:sleep(50),
    Mgr = whereis(beamai_subagent_manager),
    exit(Mgr, kill),
    receive
        {awaited, R} -> ?assertEqual({error, manager_down}, R)
    after 2000 -> error(waiter_not_released)
    end,
    ?assert(wait_until(fun() -> not is_process_alive(Llm) end)),
    ok.

owner_checked_calls() ->
    persistent_term:put({?MODULE, notify}, self()),
    {ok, Id} = beamai_subagent_manager:spawn((spec(<<"block">>))#{owner => <<"alice">>}),
    _ = receive {llm_proc, _} -> ok after 2000 -> error(no_llm_proc) end,
    ?assertEqual({error, not_found}, beamai_subagent_manager:result(Id, <<"bob">>)),
    ?assertEqual({error, not_found}, beamai_subagent_manager:kill(Id, <<"bob">>)),
    ?assertEqual({error, not_found}, beamai_subagent_manager:restart(Id, <<"bob">>)),
    ?assertEqual({error, not_ready}, beamai_subagent_manager:result(Id, <<"alice">>)),
    ?assertEqual(ok, beamai_subagent_manager:kill(Id, <<"alice">>)),
    ?assertEqual({ok, {error, sub_agent_killed}},
                 beamai_subagent_manager:result(Id, <<"alice">>)).

spec_ttl_drops_finished_entry() ->
    {ok, Id} = beamai_subagent_manager:spawn((spec(<<"quick">>))#{ttl => 50}),
    ?assertEqual({ok, <<"quick">>}, beamai_subagent_manager:await(Id, 2000)),
    ?assert(wait_until(fun() -> beamai_subagent_manager:result(Id) =:= {error, not_found} end)).

%%====================================================================
%% 快照检查 / timeline
%%====================================================================

check_serializable_detects_unsafe_terms_test() ->
    ?assertEqual(ok, beamai_agent_pause:check_serializable(#{a => [1, {b, <<"x">>}]})),
    ?assertEqual({warn, [function, pid, reference]},
                 beamai_agent_pause:check_serializable(
                   #{f => fun() -> ok end, p => [self()], r => {make_ref()}})).

timeline_refuses_cycles_test() ->
    {ok, MPid} = beamai_chat_memory_ets:start_link(hh_tl_mem),
    {ok, LPid} = beamai_branch_store_ets:start_link(hh_tl_lin),
    Deps = #{memory => beamai_chat_memory_ets:handle(hh_tl_mem),
             branch => beamai_branch_store_ets:handle(hh_tl_lin)},
    try
        Mem = maps:get(memory, Deps),
        ok = beamai_chat_memory:mem_add(Mem, <<"root">>, [#{role => user, content => <<"a">>}]),
        {ok, <<"p">>} = beamai_timeline:fork(Deps, <<"root">>, #{as => <<"p">>}),
        {ok, <<"c">>} = beamai_timeline:fork(Deps, <<"p">>, #{as => <<"c">>}),
        %% 根会话清空历史（没有血缘记录、也没有历史）后，再想把它 fork 成自己
        %% 子孙的"子"：以前单看历史会放行，写下 root→c 的血缘，parent 链成环
        ok = beamai_timeline:rollback(Deps, <<"root">>, 0),
        ?assertEqual({error, {target_exists, <<"root">>}},
                     beamai_timeline:fork(Deps, <<"c">>, #{as => <<"root">>})),
        %% 已有血缘记录的空会话同样拒绝（会覆盖它的血缘）
        ok = beamai_timeline:rollback(Deps, <<"p">>, 0),
        ?assertEqual({error, {target_exists, <<"p">>}},
                     beamai_timeline:fork(Deps, <<"c">>, #{as => <<"p">>})),
        ?assertEqual([<<"c">>, <<"p">>],
                     [maps:get(id, R) || R <- beamai_timeline:ancestry(Deps, <<"c">>)])
    after
        gen_server:stop(MPid),
        gen_server:stop(LPid)
    end.

%% 老数据里已经成环：ancestry 截断而不是死循环
timeline_ancestry_survives_existing_cycle_test() ->
    {ok, LPid} = beamai_branch_store_ets:start_link(hh_tl_lin2),
    Br = beamai_branch_store_ets:handle(hh_tl_lin2),
    try
        ok = beamai_branch_store:record(Br, <<"x">>, #{parent => <<"y">>, fork_point => all,
                                                       created_at => 1}),
        ok = beamai_branch_store:record(Br, <<"y">>, #{parent => <<"x">>, fork_point => all,
                                                       created_at => 2}),
        Chain = beamai_timeline:ancestry(#{memory => undefined, branch => Br}, <<"x">>),
        ?assertEqual([<<"x">>, <<"y">>], [maps:get(id, R) || R <- Chain])
    after
        gen_server:stop(LPid)
    end.

%%====================================================================
%% Helpers
%%====================================================================

%% 第一次 LLM 调用要 execute_sql，被 on_tool_call 拦成审批中断
approval_call() ->
    {ok, #{content => null,
           tool_calls => [#{id => <<"call_sql">>, type => <<"function">>,
                            function => #{name => <<"execute_sql">>,
                                          arguments => <<"{}">>}}],
           finish_reason => <<"tool_calls">>}}.

approval_cfg(Store, ConvId, Executed) ->
    K0 = beamai_chat_client:add_chat_model(beamai_chat_client:new(),
                                           beamai_chat_model:create(mock, #{})),
    K = beamai_chat_client:add_tool(K0, #{name => <<"execute_sql">>, parameters => #{},
                                          handler => fun(_A, _C) ->
                                              counters:add(Executed, 1, 1),
                                              timer:sleep(50),
                                              {ok, <<"SQL-OUT">>}
                                          end}),
    #{chat_client => K, memory => false, conversation_id => ConvId,
      pause_store => Store,
      callbacks => #{on_tool_call => fun(_N, _A) -> {interrupt, needs_approval} end}}.

%% Fun(N)：第 N 次 LLM 调用的返回
mock_llm(Fun) ->
    meck:new(beamai_chat_model, [passthrough]),
    Calls = counters:new(1, []),
    meck:expect(beamai_chat_model, chat, fun(_C, _M, _O) ->
        counters:add(Calls, 1, 1),
        Fun(counters:get(Calls, 1))
    end).

drain_events(Acc) ->
    receive {event, E} -> drain_events([E | Acc])
    after 100 -> lists:reverse(Acc)
    end.

spec(Prompt) -> #{subagent => #{llm => {mock, #{}}, memory => false}, prompt => Prompt}.

last_user(Messages) ->
    case [C || #{role := user, content := C} <- Messages] of
        [] -> <<>>;
        Cs -> lists:last(Cs)
    end.

fresh_manager(Opts) ->
    case whereis(beamai_subagent_manager) of
        undefined -> ok;
        P ->
            Mon = erlang:monitor(process, P),
            catch unlink(P),
            exit(P, kill),
            receive {'DOWN', Mon, process, P, _} -> ok after 2000 -> ok end
    end,
    {ok, Pid} = beamai_subagent_manager:start_link(Opts),
    Pid.

wait_until(Fun) -> wait_until(Fun, 100).
wait_until(_Fun, 0) -> false;
wait_until(Fun, N) ->
    case Fun() of
        true -> true;
        false -> timer:sleep(20), wait_until(Fun, N - 1)
    end.

tmp_dir() ->
    Dir = filename:join(["/tmp", "beamai-hh-" ++ integer_to_list(erlang:unique_integer([positive]))]),
    ok = filelib:ensure_path(Dir),
    Dir.
