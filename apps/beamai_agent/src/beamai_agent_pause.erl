%%%-------------------------------------------------------------------
%%% @doc Agent 暂停持久化集成（opt-in 全自动）
%%%
%%% 把 agent 的中断态（interrupt_state）经 pause_store 落库/回读/清除，使 HITL
%%% 中断可跨进程重启续跑（见 design/hitl_timeline_serial_errors.md §5）。
%%% 未配置 pause_store（缺省）时全部为 no-op / none，行为不变。
%%%
%%%   - save/1：agent 处于中断态时，构建纯数据快照并 pause_save（覆盖）；
%%%   - load/1：本进程无中断态时，从 store 回读快照重建 interrupt_state；
%%%   - clear/1：任何终态 / 新 chat 时清除（store 始终镜像"是否有未决暂停"）；
%%%   - take/1：resume 认领暂停——原子取出并删除，并发 resume 只有一个拿得到；
%%%   - restore/2：resume 出错时把认领的快照存回去，HITL 还能再续；
%%%   - exists/1：只判断有无（每次 run 判断"上个中断是否被放弃"用）。
%%%
%%% 快照（纯数据，version=1）：conversation_id / paused_at / pause_reason /
%%% pending_tool / interrupt_state，以及 run_id / event_sequence（跨进程恢复后
%%% 事件序号接着走，不在同一 run_id 下重复）。存档前检查快照里有没有 fun / pid /
%%% ref / port（防御，warn 并放行）。
%%%
%%% @end
%%%-------------------------------------------------------------------
-module(beamai_agent_pause).

-export([save/1, load/1, clear/1, take/1, restore/2, exists/1]).

-ifdef(TEST).
-export([check_serializable/1]).
-endif.

-define(SNAPSHOT_VERSION, 1).

%%====================================================================
%% API
%%====================================================================

%% @doc 若配置了 pause_store 且 agent 处于中断态，落库暂停快照
-spec save(map()) -> ok.
save(Agent) ->
    case {store(Agent), interrupt_state(Agent)} of
        {undefined, _} -> ok;
        {_Store, undefined} -> ok;
        {Store, IntState} ->
            ConvId = conv_id(Agent),
            Snapshot = build_snapshot(ConvId, IntState, Agent),
            case check_serializable(Snapshot) of
                ok -> ok;
                {warn, Bad} ->
                    logger:warning("beamai_agent_pause: 暂停快照含不可跨重启的项 ~p"
                                   "（仍尝试落库；跨重启恢复后语义可能已错）", [Bad])
            end,
            beamai_pause_store:pause_save(Store, ConvId, Snapshot)
    end.

%% @doc 从 pause_store 回读快照重建中断态（无 store / 无快照返回 none）
-spec load(map()) -> {ok, map()} | none.
load(Agent) ->
    case store(Agent) of
        undefined -> none;
        Store ->
            ConvId = conv_id(Agent),
            case beamai_pause_store:pause_load(Store, ConvId) of
                {ok, #{interrupt_state := _} = Snapshot} ->
                    {ok, restore_agent(Agent, Snapshot)};
                none ->
                    none
            end
    end.

%% @doc 认领暂停：原子取出并删除该会话的快照
%%
%% - `no_store'：没配 pause_store（本地中断态即唯一来源，调用方自己负责）；
%% - `{ok, Snapshot}'：认领成功；
%% - `none'：没有快照——没暂停过，或已被另一次 resume 认领。
-spec take(map()) -> {ok, map()} | none | no_store.
take(Agent) ->
    case store(Agent) of
        undefined -> no_store;
        Store -> beamai_pause_store:pause_take(Store, conv_id(Agent))
    end.

%% @doc 把认领的快照原样存回（resume 失败时用）
-spec restore(map(), map()) -> ok.
restore(Agent, Snapshot) ->
    case store(Agent) of
        undefined -> ok;
        Store -> beamai_pause_store:pause_save(Store, conv_id(Agent), Snapshot)
    end.

%% @doc 该会话是否有未决暂停快照（不读出快照）
-spec exists(map()) -> boolean().
exists(Agent) ->
    case store(Agent) of
        undefined -> false;
        Store -> beamai_pause_store:pause_exists(Store, conv_id(Agent))
    end.

%% @private 用快照重建 agent 的中断态（含 run_id 与事件序号）
%%
%% 跨进程恢复时本进程的 agent 是新建的：run_id 为空、事件计数器从 0 起。快照
%% 带上了暂停时的 run_id 与序号，续跑的事件接着编号（事件模型约定同一 run_id
%% 内 sequence 单调递增）。
restore_agent(Agent, #{interrupt_state := IntState} = Snapshot) ->
    Agent1 = Agent#{interrupt_state => IntState},
    Agent2 = case maps:get(run_id, Snapshot, undefined) of
        RunId when is_binary(RunId) -> Agent1#{run_id => RunId};
        _ -> Agent1
    end,
    case maps:get(event_sequence, Snapshot, undefined) of
        Seq when is_integer(Seq), Seq >= 0 ->
            Counter = atomics:new(1, [{signed, false}]),
            atomics:put(Counter, 1, Seq),
            Agent2#{event_counter => Counter};
        _ ->
            Agent2
    end.

%% @doc 清除该会话的暂停快照（无 store 则 no-op）
-spec clear(map()) -> ok.
clear(Agent) ->
    case store(Agent) of
        undefined -> ok;
        Store -> beamai_pause_store:pause_clear(Store, conv_id(Agent))
    end.

%%====================================================================
%% 内部
%%====================================================================

store(Agent) -> maps:get(pause_store, Agent, undefined).

interrupt_state(Agent) -> maps:get(interrupt_state, Agent, undefined).

conv_id(Agent) -> maps:get(conversation_id, Agent, <<>>).

build_snapshot(ConvId, IntState, Agent) ->
    #{
        version => ?SNAPSHOT_VERSION,
        conversation_id => ConvId,
        paused_at => erlang:system_time(millisecond),
        pause_reason => maps:get(reason, IntState, undefined),
        pending_tool => maps:get(interrupted_tool_call, IntState, undefined),
        interrupt_state => IntState,
        run_id => maps:get(run_id, Agent, undefined),
        event_sequence => event_sequence(Agent)
    }.

event_sequence(#{event_counter := Counter}) ->
    try atomics:get(Counter, 1) catch _:_ -> undefined end;
event_sequence(_) ->
    undefined.

%% @private 检查快照里有没有跨重启就失效的项：fun / pid / reference / port
%%
%% 以前用 term_to_binary 往返校验，但同一节点内 fun / pid 都能往返成功，那道
%% 检查永远返回 ok，等于没有。这里直接遍历 term，返回出现过的种类（去重）。
-spec check_serializable(term()) -> ok | {warn, [function | pid | reference | port]}.
check_serializable(Term) ->
    case lists:usort(unsafe_kinds(Term, [])) of
        [] -> ok;
        Kinds -> {warn, Kinds}
    end.

unsafe_kinds(T, Acc) when is_function(T) -> [function | Acc];
unsafe_kinds(T, Acc) when is_pid(T) -> [pid | Acc];
unsafe_kinds(T, Acc) when is_reference(T) -> [reference | Acc];
unsafe_kinds(T, Acc) when is_port(T) -> [port | Acc];
unsafe_kinds(T, Acc) when is_map(T) ->
    maps:fold(fun(K, V, A) -> unsafe_kinds(V, unsafe_kinds(K, A)) end, Acc, T);
unsafe_kinds(T, Acc) when is_tuple(T) ->
    unsafe_kinds(tuple_to_list(T), Acc);
unsafe_kinds([H | Tail], Acc) ->
    unsafe_kinds(Tail, unsafe_kinds(H, Acc));
unsafe_kinds(_, Acc) ->
    Acc.
