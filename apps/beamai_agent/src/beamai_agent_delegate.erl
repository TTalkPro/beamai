%%%-------------------------------------------------------------------
%%% @doc 子 Agent 委派工具（构建在 beamai_subagent_manager 之上）
%%%
%%% 所有子 agent 执行统一经 `beamai_subagent_manager`(受管异步会话)。本模块提供
%%% 两类入口：
%%%
%%%  - **同步便利**(一次调用拿结果，绝大多数 ReAct 委派)：
%%%      tool/1        —— 单委派(spawn→await→drop)
%%%      fanout_tool/1 —— 一次调用并发多个子任务(spawn 全部→await 全部)
%%%      run_many/2,3  —— 程序化并发 fan-out
%%%  - **异步管理**(长跑/监控/监督，LLM 跨轮自管)：
%%%      management_tools/1 —— spawn/list/result/kill/restart 一组工具
%%%
%%% 同步入口在 await 超时后会 kill+drop(有界)，并把子 agent 绑在调用进程上
%%% (`link_to`)：调用它的 handler 被 kill（工具超时、宿主杀掉 agent）时子 agent
%%% 一起结束。异步管理入口把生命周期交给 LLM/调用方，但完成后的条目按
%%% `result_ttl`（缺省 1 小时）自动回收；result/kill/restart 只认本会话的子 agent。
%%% 子 agent 默认隔离：`memory => false` + fresh conversation_id(subagent 配置可覆盖)。
%%%
%%% == 上下文传播（context_mode，对标 Spring AI Agent 的 isolated / forked / delegated）==
%%%
%%%  - `isolated'（缺省）：子 agent 从空历史起步，只看到 seed + context + task。
%%%  - `forked'：子 agent 先看到父会话历史的**副本**（从 `parent_memory' 按调用方
%%%    context 的 conversation_id 读出），再接 task。副本只保留 user 与 assistant 的
%%%    文字消息（去掉 system、工具调用与工具结果：父会话此刻正停在一个未答的工具
%%%    调用上，原样带过去会成为悬空调用）；`parent_window => N' 只取最后 N 条。
%%%    子 agent 自己的消息不写回父会话。
%%%  - `delegated'：当前与 forked 相同。Spring 的 delegated 让子 agent 直接读写父
%%%    会话；但在 agent-as-tool 里父会话正处于"工具调用已发、结果未回"，此时插入
%%%    子 agent 的消息会拆散调用 / 结果配对。请求与最终答案本来就以工具参数 / 工具
%%%    结果的形式回到父会话，所以这里不做直接写入。
%%%  - `fun((ParentMsgs, Args, Ctx) -> Msgs)'：自定义——拿到父会话原始历史，返回给
%%%    子 agent 的初始消息。
%%%
%%% 非 isolated 模式必须配 `parent_memory'（父 agent 的记忆 provider，`{Mod, Ref}'）。
%%% subagent 配置里显式给了 memory（非 false / none）时以它为准，不注入副本。
%%%
%%% @end
%%%-------------------------------------------------------------------
-module(beamai_agent_delegate).

-export([tool/1, fanout_tool/1, management_tools/1]).
-export([run_many/2, run_many/3]).

-type config() :: #{
    name := binary(),
    description => binary(),
    subagent := fun((map(), beamai_context:t()) -> map()),
    seed => fun((map(), beamai_context:t()) -> binary()),
    result => fun((map()) -> binary()),
    timeout => timeout(),
    %% 子 agent 能看到多少父会话上下文（缺省 isolated）
    context_mode => isolated | forked | delegated
                  | fun(([map()], map(), beamai_context:t()) -> [map()]),
    parent_memory => beamai_memory_provider:provider(),
    parent_window => pos_integer() | all,
    %% management_tools：完成的子 agent 条目多久后自动回收（缺省 1 小时）
    result_ttl => infinity | pos_integer()
}.
-export_type([config/0]).

-define(DEFAULT_TIMEOUT, 60000).
-define(DEFAULT_RESULT_TTL, 3600000).

%%====================================================================
%% 同步委派工具
%%====================================================================

%% @doc 单委派工具(同步:spawn→await→drop)。参数 task(必)+ context(可选,父 LLM 填)。
-spec tool(config()) -> map().
tool(Config) ->
    {SubagentFn, SeedFn, ResultFn, Timeout} = unpack(Config),
    #{
        name => maps:get(name, Config),
        description => maps:get(description, Config,
                                <<"Delegate a subtask to an isolated sub-agent.">>),
        parameters => #{
            task => #{type => string, required => true,
                      description => <<"The subtask to hand to the sub-agent.">>},
            context => #{type => string,
                         description => <<"Relevant background for the subtask.">>}
        },
        handler => fun(Args, Ctx) ->
            SubConfig = SubagentFn(Args, Ctx),
            Prompt = compose([SeedFn(Args, Ctx), arg(Args, <<"context">>)], arg(Args, <<"task">>)),
            sync_run(SubConfig, Prompt, ResultFn, Timeout, owner(Ctx))
        end
    }.

%% @doc 并发 fan-out 工具：一次调用传 tasks 列表 → 各子 agent 并发 → 汇总返回。
-spec fanout_tool(config()) -> map().
fanout_tool(Config) ->
    {SubagentFn, SeedFn, ResultFn, Timeout} = unpack(Config),
    #{
        name => maps:get(name, Config),
        description => maps:get(description, Config,
                                <<"Delegate multiple subtasks to sub-agents running concurrently.">>),
        parameters => #{
            tasks => #{type => array, items => #{type => string}, required => true,
                       description => <<"Subtasks to run concurrently, one sub-agent each.">>},
            context => #{type => string, description => <<"Shared background for all subtasks.">>}
        },
        handler => fun(Args, Ctx) ->
            case arg_list(Args, <<"tasks">>) of
                [] ->
                    {error, #{type => invalid_arguments,
                              message => <<"tasks must be a non-empty array of strings">>}};
                Tasks ->
                    Shared = [SeedFn(Args, Ctx), arg(Args, <<"context">>)],
                    Jobs = [{SubagentFn(Args#{<<"task">> => T}, Ctx),
                             compose(Shared, T)} || T <- Tasks],
                    Results = run_many(Jobs, Timeout, ResultFn),
                    fanout_outcome(Tasks, Results)
            end
        end
    }.

%% @doc 程序化并发 fan-out：并发跑一批 {SubConfig, Prompt}，按序返回 outcome 列表。
-spec run_many([{map(), binary()}], timeout()) ->
    [beamai_subagent_manager:outcome() | {error, sub_agent_timeout}].
run_many(Jobs, Timeout) ->
    run_many(Jobs, Timeout, fun(#{content := C}) when is_binary(C) -> C; (_) -> <<>> end).

-spec run_many([{map(), binary()}], timeout(), fun((map()) -> binary())) ->
    [beamai_subagent_manager:outcome() | {error, sub_agent_timeout}].
run_many(Jobs, Timeout, ResultFn) ->
    _ = beamai_subagent_manager:ensure_started(),
    Ids = [begin
               {ok, Id} = beamai_subagent_manager:spawn(
                   #{subagent => C, prompt => P, result => ResultFn,
                     link_to => self()}),
               Id
           end || {C, P} <- Jobs],
    End = deadline(Timeout),
    [collect_one(Id, End) || Id <- Ids].

%%====================================================================
%% 异步管理工具（LLM 跨轮自管子 agent）
%%====================================================================

%% @doc 返回一组管理工具：spawn/list/result/kill/restart。按 conversation_id 归属隔离。
-spec management_tools(config()) -> [map()].
management_tools(Config) ->
    SubagentFn = sub_config_fn(Config),
    SeedFn = maps:get(seed, Config, fun(_A, _C) -> <<>> end),
    ResultFn = maps:get(result, Config, fun(#{content := C}) when is_binary(C) -> C; (_) -> <<>> end),
    Ttl = maps:get(result_ttl, Config, ?DEFAULT_RESULT_TTL),
    [
     %% 异步起一个子 agent，立即返回 id
     #{name => <<"spawn_subagent">>,
       description => <<"Start a sub-agent asynchronously; returns its id.">>,
       parameters => #{task => #{type => string, required => true,
                                 description => <<"The subtask.">>},
                       context => #{type => string, description => <<"Background.">>}},
       handler => fun(Args, Ctx) ->
           _ = beamai_subagent_manager:ensure_started(),
           SubConfig = SubagentFn(Args, Ctx),
           Prompt = compose([SeedFn(Args, Ctx), arg(Args, <<"context">>)], arg(Args, <<"task">>)),
           {ok, Id} = beamai_subagent_manager:spawn(
               #{subagent => SubConfig, prompt => Prompt, result => ResultFn,
                 owner => owner(Ctx), ttl => Ttl}),
           {ok, json(#{id => Id, status => running})}
       end},
     %% 列出本会话的子 agent
     #{name => <<"list_subagents">>,
       description => <<"List this agent's sub-agents and their status.">>,
       parameters => #{},
       handler => fun(_Args, Ctx) ->
           {ok, json(#{agents => beamai_subagent_manager:list(owner(Ctx))})}
       end},
     %% 取某子 agent 的结果
     #{name => <<"subagent_result">>,
       description => <<"Fetch a sub-agent's result by id (running => not_ready).">>,
       parameters => #{id => #{type => string, required => true}},
       handler => fun(Args, Ctx) ->
           Id = arg(Args, <<"id">>),
           {ok, json(result_view(Id, beamai_subagent_manager:result(Id, owner(Ctx))))}
       end},
     %% kill 某子 agent
     #{name => <<"kill_subagent">>,
       description => <<"Kill a running sub-agent by id.">>,
       parameters => #{id => #{type => string, required => true}},
       handler => fun(Args, Ctx) ->
           Id = arg(Args, <<"id">>),
           case beamai_subagent_manager:kill(Id, owner(Ctx)) of
               ok -> {ok, json(#{id => Id, killed => true})};
               {error, not_found} -> {ok, json(#{id => Id, error => <<"not_found">>})}
           end
       end},
     %% 重启某子 agent
     #{name => <<"restart_subagent">>,
       description => <<"Restart a sub-agent by id (re-runs its task).">>,
       parameters => #{id => #{type => string, required => true}},
       handler => fun(Args, Ctx) ->
           Id = arg(Args, <<"id">>),
           case beamai_subagent_manager:restart(Id, owner(Ctx)) of
               {ok, Id} -> {ok, json(#{id => Id, status => running})};
               {error, Reason} -> {error, Reason}
           end
       end}
    ].

%%====================================================================
%% 内部
%%====================================================================

unpack(Config) ->
    {sub_config_fn(Config),
     maps:get(seed, Config, fun(_A, _C) -> <<>> end),
     maps:get(result, Config, fun(#{content := C}) when is_binary(C) -> C; (_) -> <<>> end),
     maps:get(timeout, Config, ?DEFAULT_TIMEOUT)}.

%% @private 同步:起子 agent、等结果、回收;超时则 kill+drop
sync_run(SubConfig, Prompt, ResultFn, Timeout, Owner) ->
    _ = beamai_subagent_manager:ensure_started(),
    {ok, Id} = beamai_subagent_manager:spawn(
        #{subagent => SubConfig, prompt => Prompt, result => ResultFn, owner => Owner,
          link_to => self()}),
    Outcome = case beamai_subagent_manager:await(Id, Timeout) of
        {error, timeout} ->
            _ = beamai_subagent_manager:kill(Id),
            {error, sub_agent_timeout};
        Other -> Other
    end,
    _ = beamai_subagent_manager:drop(Id),
    Outcome.

%% @private 等单个 Id(共享截止);超时 kill;最后 drop
collect_one(Id, End) ->
    Outcome = case beamai_subagent_manager:await(Id, remaining(End)) of
        {error, timeout} ->
            _ = beamai_subagent_manager:kill(Id),
            {error, sub_agent_timeout};
        Other -> Other
    end,
    _ = beamai_subagent_manager:drop(Id),
    Outcome.

%% @private 子 agent 配置构造器：隔离默认值 + 按 context_mode 注入父会话副本
sub_config_fn(Config) ->
    SubagentFn = maps:get(subagent, Config),
    Mode = maps:get(context_mode, Config, isolated),
    ok = check_context_mode(Mode, Config),
    fun(Args, Ctx) ->
        Cfg = ensure_isolated(SubagentFn(Args, Ctx)),
        case Mode of
            isolated -> Cfg;
            _ -> with_parent_context(Cfg, Mode, Config, Args, Ctx)
        end
    end.

check_context_mode(isolated, _Config) ->
    ok;
check_context_mode(Mode, Config) when Mode =:= forked; Mode =:= delegated;
                                      is_function(Mode, 3) ->
    case maps:get(parent_memory, Config, undefined) of
        {M, _} when is_atom(M) -> ok;
        _ -> error({badarg, {context_mode_requires_parent_memory, mode_name(Mode)}})
    end;
check_context_mode(Mode, _Config) ->
    error({badarg, {invalid_context_mode, Mode}}).

mode_name(F) when is_function(F) -> custom;
mode_name(M) -> M.

%% @private 子 agent 没自带记忆时，用父会话历史副本作只读种子记忆
with_parent_context(#{memory := Mem} = Cfg, Mode, Config, Args, Ctx)
  when Mem =:= false; Mem =:= none ->
    Parent = parent_history(maps:get(parent_memory, Config), owner(Ctx)),
    Seed = case Mode of
        F when is_function(F, 3) -> F(Parent, Args, Ctx);
        _ -> window(forkable(Parent), maps:get(parent_window, Config, all))
    end,
    case Seed of
        [] -> Cfg;
        _ -> Cfg#{memory => beamai_memory_provider_seed:new(Seed)}
    end;
with_parent_context(Cfg, _Mode, _Config, _Args, _Ctx) ->
    Cfg.

parent_history(_Provider, undefined) -> [];
parent_history(Provider, ConvId) ->
    try beamai_memory_provider:history(Provider, ConvId)
    catch Class:Reason ->
        logger:warning("beamai_agent_delegate: reading parent history failed ~p:~0p",
                       [Class, Reason]),
        []
    end.

%% @private 只留 user / assistant 文字消息（工具调用去掉，无文字的 assistant 丢弃）
forkable(Msgs) ->
    lists:filtermap(fun
        (#{role := user} = M) -> {true, M};
        (#{role := assistant, content := C} = M) when is_binary(C), C =/= <<>> ->
            {true, maps:without([tool_calls], M)};
        (_) -> false
    end, Msgs).

window(Msgs, all) -> Msgs;
window(Msgs, N) when is_integer(N), N > 0 ->
    Kept = lists:nthtail(max(0, length(Msgs) - N), Msgs),
    %% 护住这一轮的用户原话：窗口把它切掉时按原次序补在前面（父会话此刻正停
    %% 在一个未答的工具调用上，子 agent 仍要看得见父会话本轮的诉求）
    case beamai_message:last_user_message(Msgs) of
        undefined ->
            Kept;
        User ->
            case lists:member(User, Kept) of
                true -> Kept;
                false -> [User | Kept]
            end
    end.

%% @private 强制隔离默认值（caller 可覆盖）
ensure_isolated(Cfg) ->
    maps:merge(#{memory => false, conversation_id => beamai_id:gen_id(<<"sub">>)}, Cfg).

%% @private 把非空背景段与 task 拼成子 agent 输入（task 末尾）
compose(Parts0, Task) ->
    Parts = [P || P <- Parts0, is_binary(P), P =/= <<>>] ++ [Task],
    iolist_to_binary(lists:join(<<"\n\n">>, Parts)).

%% @private fan-out 结果裁决：全部失败时显式返回 error（区别于部分成功的正常汇总），
%% 让调用方/LLM 能区分"全失败"与"部分成功"并采取回退策略（Tasks 非空，入口已校验）
fanout_outcome(Tasks, Results) ->
    case lists:any(fun({ok, _}) -> true; (_) -> false end, Results) of
        true ->
            {ok, combine(Tasks, Results)};
        false ->
            {error, #{all_failed =>
                [#{task => T, error => to_msg(R)} || {T, {error, R}} <- lists:zip(Tasks, Results)]}}
    end.

%% @private 汇总 fan-out 结果为 JSON
combine(Tasks, Results) ->
    json([#{task => T, result => fmt_outcome(R)} || {T, R} <- lists:zip(Tasks, Results)]).

fmt_outcome({ok, Bin}) -> Bin;
fmt_outcome({error, Reason}) -> #{error => to_msg(Reason)}.

%% @private result 工具的可读视图
result_view(Id, {ok, {ok, Bin}}) -> #{id => Id, status => done, result => Bin};
result_view(Id, {ok, {error, R}}) -> #{id => Id, status => failed, error => to_msg(R)};
result_view(Id, {error, not_ready}) -> #{id => Id, status => running};
result_view(Id, {error, not_found}) -> #{id => Id, error => <<"not_found">>}.

owner(Ctx) -> beamai_context:conversation_id(Ctx).

deadline(infinity) -> infinity;
deadline(Ms) when is_integer(Ms) -> erlang:monotonic_time(millisecond) + Ms.

remaining(infinity) -> infinity;
remaining(End) -> max(0, End - erlang:monotonic_time(millisecond)).

json(Term) -> beamai_tool:encode_result(Term).

to_msg(R) when is_binary(R) -> R;
to_msg(R) when is_atom(R) -> atom_to_binary(R, utf8);
to_msg(R) -> iolist_to_binary(io_lib:format("~p", [R])).

arg(Args, Key) when is_binary(Key) ->
    to_bin(arg_value(Args, Key, <<>>)).

arg_list(Args, Key) when is_binary(Key) ->
    case arg_value(Args, Key, []) of
        L when is_list(L) -> [to_bin(X) || X <- L];
        _ -> []
    end.

%% @private 先按 binary 键取，再按**已存在的** atom 键取（直接调用方可能用 atom 键）。
%% 不用 binary_to_atom/2：atom 不回收，不从任何输入新建 atom。
arg_value(Args, Key, Default) ->
    case maps:find(Key, Args) of
        {ok, V} -> V;
        error ->
            try binary_to_existing_atom(Key, utf8) of
                A -> maps:get(A, Args, Default)
            catch error:badarg -> Default
            end
    end.

to_bin(B) when is_binary(B) -> B;
to_bin(undefined) -> <<>>;
to_bin(V) -> beamai_utils:to_binary(V).
