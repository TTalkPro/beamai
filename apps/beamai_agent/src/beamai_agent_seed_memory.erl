%%%-------------------------------------------------------------------
%%% @doc 只读种子记忆：history 恒为构造时给定的消息，append / clear 不落地
%%%
%%% 供 `beamai_agent_delegate' 的 `context_mode => forked' 用：子 agent 一次 run
%%% 只在开头读一次历史，看到父会话的消息副本；子 agent 自己的消息不写回父会话，
%%% 也不保留（一次性子 agent 不需要）。
%%%
%%% @end
%%%-------------------------------------------------------------------
-module(beamai_agent_seed_memory).

-behaviour(beamai_memory_provider).

-export([new/1]).
-export([history/2, append/3, prepare/3, clear/2]).

%% @doc 以 Msgs 为固定历史建 provider
-spec new([map()]) -> beamai_memory_provider:provider().
new(Msgs) when is_list(Msgs) ->
    {?MODULE, Msgs}.

history(Msgs, _ConvId) -> Msgs.

append(_Msgs, _ConvId, _New) -> ok.

prepare(_Msgs, _ConvId, Messages) -> Messages.

clear(_Msgs, _ConvId) -> ok.
