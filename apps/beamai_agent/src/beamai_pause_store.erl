%%%-------------------------------------------------------------------
%%% @doc 暂停快照存储 Behaviour（跨进程 HITL）
%%%
%%% 把 agent 的"暂停点"一致快照按 conversation_id 持久化，使中断可跨进程重启
%%% 续跑（见 design/hitl_timeline_serial_errors.md §5）。每 conversation_id 至多
%%% 一份（再暂停覆盖）——store 始终镜像"该会话是否有未决暂停"。
%%%
%%% 句柄约定 `{Module, Ref}`（与 beamai_chat_memory 一致）。
%%%
%%% **只存暂停点快照**（纯数据），不存 ChatClient/tools/callbacks（代码侧 resume 重建）、
%%% 不存对话历史（ChatMemory 已管——跨重启配持久 store）。
%%%
%%% @end
%%%-------------------------------------------------------------------
-module(beamai_pause_store).

%% 调度 API
-export([pause_save/3, pause_load/2, pause_clear/2, pause_take/2, pause_exists/2]).

-export_type([handle/0, snapshot/0]).

-type handle() :: {module(), term()}.
-type snapshot() :: map().  %% #{version, conversation_id, paused_at, pause_reason, pending_tool, interrupt_state}

%%====================================================================
%% Behaviour 回调
%%====================================================================

%% @doc 保存某会话的暂停快照（覆盖既有）
-callback pause_save(Ref :: term(), ConvId :: binary(), Snapshot :: snapshot()) -> ok.

%% @doc 读取某会话的暂停快照（无则 none）
-callback pause_load(Ref :: term(), ConvId :: binary()) -> {ok, snapshot()} | none.

%% @doc 清除某会话的暂停快照
-callback pause_clear(Ref :: term(), ConvId :: binary()) -> ok.

%% @doc 原子地取出并删除某会话的暂停快照（无则 none）
%%
%% resume 用它"认领"暂停：同一会话并发 resume 两次（网页上连点两下批准）时只有
%% 一个拿得到快照，被批准的工具只执行一次。可选回调：未实现时退化为
%% load + clear，**不原子**，并发 resume 仍可能双执行。
-callback pause_take(Ref :: term(), ConvId :: binary()) -> {ok, snapshot()} | none.

%% @doc 某会话是否有暂停快照（不读出快照本身）
%%
%% 每次 run 都要判断"上一个中断是否被放弃"，持久后端读整份快照只为判断有无
%% 很浪费。可选回调：未实现时退化为 load =/= none。
-callback pause_exists(Ref :: term(), ConvId :: binary()) -> boolean().

-optional_callbacks([pause_take/2, pause_exists/2]).

%%====================================================================
%% 调度 API
%%====================================================================

-spec pause_save(handle(), binary(), snapshot()) -> ok.
pause_save({Module, Ref}, ConvId, Snapshot) ->
    Module:pause_save(Ref, ConvId, Snapshot).

-spec pause_load(handle(), binary()) -> {ok, snapshot()} | none.
pause_load({Module, Ref}, ConvId) ->
    Module:pause_load(Ref, ConvId).

-spec pause_clear(handle(), binary()) -> ok.
pause_clear({Module, Ref}, ConvId) ->
    Module:pause_clear(Ref, ConvId).

-spec pause_take(handle(), binary()) -> {ok, snapshot()} | none.
pause_take({Module, Ref}, ConvId) ->
    case implements(Module, pause_take, 2) of
        true ->
            Module:pause_take(Ref, ConvId);
        false ->
            case Module:pause_load(Ref, ConvId) of
                {ok, _} = Found -> ok = Module:pause_clear(Ref, ConvId), Found;
                none -> none
            end
    end.

-spec pause_exists(handle(), binary()) -> boolean().
pause_exists({Module, Ref}, ConvId) ->
    case implements(Module, pause_exists, 2) of
        true -> Module:pause_exists(Ref, ConvId);
        false -> Module:pause_load(Ref, ConvId) =/= none
    end.

%% @private 可选回调探测（先确保模块已加载，否则 function_exported 恒 false）
implements(Module, Fun, Arity) ->
    _ = code:ensure_loaded(Module),
    erlang:function_exported(Module, Fun, Arity).
