%%%-------------------------------------------------------------------
%%% @doc （deprecated）只读种子记忆：请改用 beamai_memory_provider_seed
%%%
%%% 命名规范化：所有 `beamai_memory_provider' behaviour 的策略实现统一为
%%% `beamai_memory_provider_*'。本模块只是旧名字的别名，内部转调
%%% `beamai_memory_provider_seed'；下个大版本删除。
%%%
%%% @end
%%%-------------------------------------------------------------------
-module(beamai_agent_seed_memory).

-export([new/1]).

%% @doc 以 Msgs 为固定历史建 provider（等价 beamai_memory_provider_seed:new/1）
%%
%% @deprecated 改用 beamai_memory_provider_seed。
-spec new([map()]) -> beamai_memory_provider:provider().
new(Msgs) when is_list(Msgs) ->
    beamai_memory_provider_seed:new(Msgs).
