%%%-------------------------------------------------------------------
%%% @doc 只读种子记忆 Provider：history 恒为构造时给定的消息，append / clear 不落地
%%%
%%% 供 `beamai_agent_delegate' 的 `context_mode => forked' 用：子 agent 一次 run
%%% 只在开头读一次历史，看到父会话的消息副本；子 agent 自己的消息不写回父会话，
%%% 也不保留（一次性子 agent 不需要）。
%%%
%%% 命名与 `beamai_memory_provider_default' / `beamai_memory_provider_compaction'
%%% 同族（`beamai_memory_provider' behaviour 的策略实现）。前身模块
%%% `beamai_agent_seed_memory' 保留为 deprecated 别名（内部转调本模块），
%%% 下个大版本删除。
%%%
%%% @end
%%%-------------------------------------------------------------------
-module(beamai_memory_provider_seed).

-behaviour(beamai_memory_provider).

-export([new/1]).
-export([history/2, append/3, prepare/3, clear/2]).

%% @doc 以 Msgs 为固定历史建 provider
-spec new([map()]) -> beamai_memory_provider:provider().
new(Msgs) when is_list(Msgs) ->
    {?MODULE, Msgs}.

-spec history([map()], binary()) -> [map()].
history(Msgs, _ConvId) -> Msgs.

-spec append([map()], binary(), [map()]) -> ok.
append(_Msgs, _ConvId, _New) -> ok.

-spec prepare([map()], binary(), [map()]) -> [map()].
prepare(_Msgs, _ConvId, Messages) -> Messages.

-spec clear([map()], binary()) -> ok.
clear(_Msgs, _ConvId) -> ok.
