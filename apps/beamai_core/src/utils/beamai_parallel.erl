%%%-------------------------------------------------------------------
%%% @doc 并行分支 + 选择策略（对标 Spring AI Agent 并行节点的 SelectionPolicy）
%%%
%%% 并发跑一组分支（0 元 fun），由**选择策略**决定保留哪些分支、何时停止等待。
%%% 策略在开始时、每个分支完成时、超时到点时各被询问一次，回答之一：
%%% 继续等 / 选中某些分支（按下标）/ 失败 / 无法满足。停止等待后，仍在跑的分支
%%% 一律 kill（分支跑在 `beamai_proc' 子进程里，被杀时它下面的进程树一起退出）。
%%%
%%% 输出按**声明顺序**，未选中的分支为 `undefined'。
%%%
%%% == 策略 ==
%%%
%%% <ul>
%%% <li>`all'：全部成功才算数；任一分支失败立即 `{error, {branch_failed, Idx, Reason}}'。</li>
%%% <li>`{first, N}'：最先成功的 N 个（N 缺省写 `first' = 1）。</li>
%%% <li>`{first_matching, Pred}'：第一个结果满足 `Pred(Value)' 的分支。</li>
%%% <li>`{at_least, N, Timeout}'：等到全部完成或超时，届时成功数 ≥ N 则选中全部成功者。</li>
%%% <li>`{succeeded_within, Timeout}'：超时（或全部完成）时已成功的那些，可以为空。</li>
%%% <li>`{with_timeout, Policy, Timeout}'：给任意策略加时限；到点内层策略仍要等则
%%%     `{error, timeout}'。</li>
%%% </ul>
%%%
%%% 除 `all' 外，分支失败（抛异常 / 进程异常退出）在策略仍可能满足时被忽略；不可能
%%% 再满足时返回 `{error, unsatisfiable}'。
%%%
%%% ```
%%% {ok, [undefined, <<"b">>, undefined]} =
%%%     beamai_parallel:run([fun slow/0, fun fast/0, fun slower/0], first).
%%% '''
%%%
%%% @end
%%%-------------------------------------------------------------------
-module(beamai_parallel).

-export([run/2]).

-export_type([policy/0]).

-type policy() :: all
                | first
                | {first, non_neg_integer()}
                | {first_matching, fun((term()) -> boolean())}
                | {at_least, non_neg_integer(), timeout()}
                | {succeeded_within, timeout()}
                | {with_timeout, policy(), timeout()}.

%% 策略的回答
-type verdict() :: wait | {select, [pos_integer()]} | {fail, term()} | unsatisfiable.

%%====================================================================
%% API
%%====================================================================

%% @doc 并发跑 Branches，按 Policy 选择，返回声明序输出（未选中为 undefined）
-spec run([fun(() -> term())], policy()) -> {ok, [term()]} | {error, term()}.
run(Branches, Policy) when is_list(Branches) ->
    N = length(Branches),
    St0 = #{n => N, ok => [], errors => [], done => 0, timed_out => false},
    case decide(Policy, St0) of
        wait when N > 0 ->
            spawn_and_wait(Branches, Policy, St0);
        wait ->
            {error, unsatisfiable};
        Verdict ->
            finish(Verdict, N, #{})
    end.

%%====================================================================
%% 内部函数 - 执行
%%====================================================================

spawn_and_wait(Branches, Policy, St0) ->
    Parent = self(),
    Tag = make_ref(),
    Prev = beamai_proc:trap_enter(),
    Children = maps:from_list(
        [begin
             {Pid, MRef} = beamai_proc:spawn_child(fun() ->
                 Result = try {ok, Fun()}
                          catch Class:Reason -> {error, {Class, Reason}}
                          end,
                 Parent ! {Tag, Idx, Result}
             end),
             {Idx, {Pid, MRef}}
         end || {Idx, Fun} <- lists:enumerate(Branches)]),
    Deadline = deadline(policy_timeout(Policy)),
    {Verdict, St} = loop(Tag, Children, Policy, St0, Prev, Deadline),
    Pids = [Pid || {Pid, _} <- maps:values(Children)],
    lists:foreach(fun({Pid, MRef}) ->
                      erlang:demonitor(MRef, [flush]),
                      beamai_proc:kill_child(Pid)
                  end, maps:values(Children)),
    beamai_proc:trap_leave(Prev, Pids),
    flush_tag(Tag),
    finish(Verdict, maps:get(n, St), maps:from_list(maps:get(ok, St))).

loop(Tag, Children, Policy, St, Prev, Deadline) ->
    receive
        {Tag, Idx, Result} ->
            {_Pid, MRef} = maps:get(Idx, Children),
            erlang:demonitor(MRef, [flush]),
            completed(Tag, Children, Policy, record(Idx, Result, St), Prev, Deadline);
        {'DOWN', MRef, process, _Pid, Reason} ->
            case [I || {I, {_, M}} <- maps:to_list(Children), M =:= MRef] of
                [Idx] ->
                    completed(Tag, Children, Policy,
                              record(Idx, {error, {exit, Reason}}, St), Prev, Deadline);
                [] ->
                    loop(Tag, Children, Policy, St, Prev, Deadline)
            end;
        {'EXIT', From, Reason} when Prev =:= false ->
            case lists:keymember(From, 1, maps:values(Children)) of
                true ->
                    loop(Tag, Children, Policy, St, Prev, Deadline);
                false ->
                    continue = beamai_proc:foreign_exit(
                                 Reason, [P || {P, _} <- maps:values(Children)]),
                    loop(Tag, Children, Policy, St, Prev, Deadline)
            end
    after remaining(Deadline) ->
        St1 = St#{timed_out => true},
        case decide(Policy, St1) of
            wait -> {{fail, timeout}, St1};
            Verdict -> {Verdict, St1}
        end
    end.

completed(Tag, Children, Policy, St, Prev, Deadline) ->
    case decide(Policy, St) of
        wait ->
            case all_done(St) of
                %% 全部完成仍要等：不可能再有新事件
                true -> {unsatisfiable, St};
                false -> loop(Tag, Children, Policy, St, Prev, Deadline)
            end;
        Verdict ->
            {Verdict, St}
    end.

record(Idx, {ok, V}, #{ok := Ok, done := D} = St) ->
    St#{ok => Ok ++ [{Idx, V}], done => D + 1};
record(Idx, {error, R}, #{errors := Errs, done := D} = St) ->
    St#{errors => Errs ++ [{Idx, R}], done => D + 1}.

finish({select, Idxs}, N, Values) ->
    Sel = maps:from_list([{I, true} || I <- Idxs]),
    {ok, [case maps:is_key(I, Sel) of
              true -> maps:get(I, Values, undefined);
              false -> undefined
          end || I <- lists:seq(1, N)]};
finish({fail, Reason}, _N, _Values) ->
    {error, Reason};
finish(unsatisfiable, _N, _Values) ->
    {error, unsatisfiable}.

%%====================================================================
%% 内部函数 - 策略
%%====================================================================

-spec decide(policy(), map()) -> verdict().
decide(all, #{errors := [{Idx, R} | _]}) ->
    {fail, {branch_failed, Idx, R}};
decide(all, #{n := N, ok := Ok} = St) ->
    case all_done(St) of
        true -> {select, [I || {I, _} <- Ok]};
        false when N =:= 0 -> {select, []};
        false -> wait
    end;
decide(first, St) ->
    decide({first, 1}, St);
decide({first, K}, #{ok := Ok} = St) ->
    Pending = pending(St),
    if
        length(Ok) >= K -> {select, [I || {I, _} <- lists:sublist(Ok, K)]};
        length(Ok) + Pending < K -> unsatisfiable;
        true -> wait
    end;
decide({first_matching, Pred}, #{ok := Ok} = St) ->
    case [I || {I, V} <- Ok, Pred(V) =:= true] of
        [I | _] -> {select, [I]};
        [] ->
            case pending(St) of
                0 -> unsatisfiable;
                _ -> wait
            end
    end;
decide({at_least, K, _T}, #{ok := Ok, timed_out := TimedOut} = St) ->
    Done = TimedOut orelse all_done(St),
    Pending = pending(St),
    if
        length(Ok) + Pending < K -> unsatisfiable;
        Done, length(Ok) >= K -> {select, [I || {I, _} <- Ok]};
        Done -> unsatisfiable;
        true -> wait
    end;
decide({succeeded_within, _T}, #{ok := Ok, timed_out := TimedOut} = St) ->
    case TimedOut orelse all_done(St) of
        true -> {select, [I || {I, _} <- Ok]};
        false -> wait
    end;
decide({with_timeout, Inner, _T}, #{timed_out := true} = St) ->
    %% 外层时限到点：内层策略自己的超时语义按"已到点"询问，仍要等即失败
    case decide(Inner, St) of
        wait -> {fail, timeout};
        V -> V
    end;
decide({with_timeout, Inner, _T}, St) ->
    decide(Inner, St).

policy_timeout({at_least, _, T}) -> T;
policy_timeout({succeeded_within, T}) -> T;
policy_timeout({with_timeout, Inner, T}) -> min_timeout(T, policy_timeout(Inner));
policy_timeout(_) -> infinity.

min_timeout(infinity, B) -> B;
min_timeout(A, infinity) -> A;
min_timeout(A, B) -> min(A, B).

pending(#{n := N, done := D}) -> N - D.

all_done(St) -> pending(St) =:= 0.

deadline(infinity) -> infinity;
deadline(T) -> erlang:monotonic_time(millisecond) + T.

remaining(infinity) -> infinity;
remaining(D) -> max(0, D - erlang:monotonic_time(millisecond)).

flush_tag(Tag) ->
    receive {Tag, _, _} -> flush_tag(Tag) after 0 -> ok end.
