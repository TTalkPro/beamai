%%%-------------------------------------------------------------------
%%% @doc 决策模型版工具索引（实现 beamai_tool_index；对标 Spring AI 2.1 DecisionToolIndex）
%%%
%%% 一道 choice 题：候选为全部工具 + "都不能处理"。选中"都不能"或最高概率低于
%%% `min_confidence' 时返回 `[]'（让上层知道没有合适的工具），否则按概率从高到低
%%% 返回工具名（只含达到阈值的，至多 MaxResults 个）。
%%%
%%% ```
%%% Index = beamai_tool_index:new(beamai_decision_tool_index, Tools,
%%%                               #{decision => DecisionConfig, min_confidence => 0.3}),
%%% [<<"get_weather">>] = beamai_tool_index:search(Index, <<"明天会下雨吗"/utf8>>, 3).
%%% '''
%%%
%%% 查询来自模型，决策调用失败时记 warning 并返回 `[]'（不让 search 崩溃）。
%%%
%%% @end
%%%-------------------------------------------------------------------
-module(beamai_decision_tool_index).

-behaviour(beamai_tool_index).

-export([build/2, search/3]).

-define(NONE_ID, <<"none">>).

%% @doc Opts：`decision'（必填，beamai_decision 配置）、`min_confidence'（缺省 0.3）、
%% `instructions'（题干）
-spec build([beamai_tool:tool_spec()], map()) -> map().
build(Tools, #{decision := Config} = Opts) ->
    Indexed = [{<<"t", (integer_to_binary(I))/binary>>, beamai_tool:get_name(T),
                maps:get(description, T, <<>>)} || {I, T} <- lists:enumerate(Tools)],
    #{decision => Config,
      tools => Indexed,
      min_confidence => maps:get(min_confidence, Opts, 0.3),
      instructions => maps:get(instructions, Opts,
          <<"Which tool can handle the request in `message`? Pick `none` if no tool can.">>)}.

-spec search(binary(), pos_integer(), map()) -> [binary()].
search(_Query, _Max, #{tools := []}) ->
    [];
search(Query, Max, #{decision := Config, tools := Indexed, min_confidence := Min,
                     instructions := Instructions}) ->
    Criteria = maps:from_list([{Id, criterion(Name, Desc)} || {Id, Name, Desc} <- Indexed]),
    Question = beamai_decision:choice_question(
                 Instructions, Criteria#{?NONE_ID => <<"None of these tools can handle it">>}),
    try beamai_decision:decide(Config, Query, [{tool, Question}]) of
        {ok, Resp} ->
            IdToName = maps:from_list([{Id, Name} || {Id, Name, _} <- Indexed]),
            case beamai_decision:ranked_options(Resp, tool) of
                [{?NONE_ID, _} | _] ->
                    [];
                Ranked ->
                    Names = [maps:get(Id, IdToName) || {Id, P} <- Ranked,
                                                       Id =/= ?NONE_ID, P >= Min,
                                                       maps:is_key(Id, IdToName)],
                    lists:sublist(Names, Max)
            end;
        {error, Reason} ->
            logger:warning("beamai_decision_tool_index: decision failed: ~0p", [Reason]),
            []
    catch Class:Reason ->
        logger:warning("beamai_decision_tool_index: decision crashed: ~p:~0p", [Class, Reason]),
        []
    end.

criterion(Name, <<>>) -> Name;
criterion(Name, Desc) -> <<Name/binary, ": ", Desc/binary>>.
