%%%-------------------------------------------------------------------
%%% @doc 决策模型评审：多条窄准则、各带阈值、一次调用答完（对标 Spring AI
%%% Decision Extensions 的 DecisionJudge / DecisionSelfRefineAdvisor）
%%%
%%% ```
%%% Judge = beamai_decision_judge:new(DecisionConfig, [
%%%     {grounded, yes_no, <<"Is every claim supported by the sources?">>, 0.7},
%%%     {helpful, score, <<"How helpful is the answer?">>,
%%%      [<<"useless">>, <<"partly">>, <<"helpful">>, <<"excellent">>], 2}
%%% ]),
%%% {ok, #{pass := true}} = beamai_decision_judge:evaluate(Judge, AnswerText).
%%% '''
%%%
%%% 通过规则：
%%% <ul>
%%% <li>yes_no：P(是) ≥ 阈值。</li>
%%% <li>score：等级 ≥ MinLevel 的概率之和 ≥ 0.5（"至少一半概率落在 MinLevel 及以上"）；
%%%     没有分布时退回 score ≥ MinLevel。</li>
%%% <li>被拒答 / 没有回答的准则一律不通过。</li>
%%% </ul>
%%%
%%% {@link self_refine_filter/2,3} 把评审接到 agent 的 turn 链：最终答案不过关，就把
%%% 未通过的准则作为反馈让模型重答（复用 validation_turn_filter 的重入机制），
%%% 最多 MaxAttempts 次。
%%%
%%% @end
%%%-------------------------------------------------------------------
-module(beamai_decision_judge).

-export([new/2, evaluate/2, evaluate/3, self_refine_filter/2, self_refine_filter/3]).

-export_type([judge/0, criterion/0]).

%% yes_no 也可写作 noul（与 beamai_decision 的题型名一致）
-type criterion() :: {atom() | binary(), yes_no | noul, binary(), number()}
                   | {atom() | binary(), score, binary(), [binary()], number()}.

-type judge() :: #{decision := beamai_decision:config(), criteria := [criterion()]}.

%%====================================================================
%% API
%%====================================================================

-spec new(beamai_decision:config(), [criterion()]) -> judge().
new(Config, Criteria) when is_list(Criteria), Criteria =/= [] ->
    #{decision => Config, criteria => [canon(C) || C <- Criteria]}.

canon({N, noul, Text, T}) -> {N, yes_no, Text, T};
canon(C) -> C.

-spec evaluate(judge(), binary() | map()) -> {ok, map()} | {error, term()}.
evaluate(Judge, State) ->
    evaluate(Judge, State, #{}).

%% @doc 一次调用答完全部准则
%%
%% 返回 `{ok, #{pass, results, failed}}'：results 按准则声明序
%% `[#{name, pass, value, threshold}]'（value 为 P(是) 或 P(≥MinLevel)，拒答为
%% undefined），failed 为未通过的准则名。Opts 透传给 decide/4。
-spec evaluate(judge(), binary() | map(), map()) -> {ok, map()} | {error, term()}.
evaluate(#{decision := Config, criteria := Criteria}, State, Opts) ->
    Questions = [{to_bin(name(C)), question(C)} || C <- Criteria],
    case beamai_decision:decide(Config, State, Questions, Opts) of
        {ok, Resp} ->
            Results = [result(C, Resp) || C <- Criteria],
            Failed = [N || #{name := N, pass := false} <- Results],
            {ok, #{pass => Failed =:= [], results => Results, failed => Failed,
                   response => Resp}};
        Err ->
            Err
    end.

%% @doc turn filter：最终答案不过评审就带反馈重答（最多 MaxAttempts 次）
-spec self_refine_filter(judge(), non_neg_integer()) -> beamai_filter:filter().
self_refine_filter(Judge, MaxAttempts) ->
    self_refine_filter(Judge, MaxAttempts, #{}).

%% @doc Opts：`state' fun((Response) -> State)（缺省取响应文本）；其余同
%% beamai_filters:validation_turn_filter/3（如 `on_refusal'）。评审调用失败时记
%% warning 并放行（评审挂了不该拖垮用户请求）。
-spec self_refine_filter(judge(), non_neg_integer(), map()) -> beamai_filter:filter().
self_refine_filter(#{criteria := Criteria} = Judge, MaxAttempts, Opts) ->
    StateFun = maps:get(state, Opts, fun(Resp) ->
        case beamai_chat_response:content(Resp) of
            C when is_binary(C) -> C;
            _ -> <<>>
        end
    end),
    Validate = fun(Response) ->
        case evaluate(Judge, StateFun(Response)) of
            {ok, #{pass := true}} ->
                ok;
            {ok, #{failed := Failed}} ->
                {invalid, feedback(Failed, Criteria)};
            {error, Reason} ->
                logger:warning("beamai_decision_judge: evaluation failed, accepting answer: ~0p",
                               [Reason]),
                ok
        end
    end,
    beamai_filters:validation_turn_filter(Validate, MaxAttempts, maps:without([state], Opts)).

%%====================================================================
%% 内部函数
%%====================================================================

name({N, yes_no, _, _}) -> N;
name({N, score, _, _, _}) -> N.

question({_N, yes_no, Text, _T}) -> beamai_decision:noul_question(Text);
question({_N, score, Text, Levels, _Min}) -> beamai_decision:score_question(Text, Levels).

result({N, yes_no, _Text, Threshold}, Resp) ->
    Id = to_bin(N),
    case beamai_decision:probability(Resp, Id) of
        P when is_float(P) -> #{name => N, pass => P >= Threshold, value => P, threshold => Threshold};
        undefined -> #{name => N, pass => false, value => undefined, threshold => Threshold}
    end;
result({N, score, _Text, _Levels, MinLevel}, Resp) ->
    Id = to_bin(N),
    case beamai_decision:answer(Resp, Id) of
        #{type := score, probabilities := Probs, score := S} ->
            Mass = case map_size(Probs) of
                0 -> undefined;
                _ -> at_or_above(Probs, MinLevel)
            end,
            Pass = case Mass of
                undefined -> S >= MinLevel;
                M -> M >= 0.5
            end,
            #{name => N, pass => Pass, value => Mass, threshold => MinLevel};
        _ ->
            #{name => N, pass => false, value => undefined, threshold => MinLevel}
    end.

at_or_above(Probs, MinLevel) ->
    Pairs = [{binary_to_integer(K), P} || {K, P} <- maps:to_list(Probs), int_key(K)],
    Total = lists:sum([P || {_, P} <- Pairs]),
    case Total > 0 of
        true -> lists:sum([P || {I, P} <- Pairs, I >= MinLevel]) / Total;
        false -> 0.0
    end.

int_key(K) ->
    try _ = binary_to_integer(K), true catch _:_ -> false end.

feedback(Failed, Criteria) ->
    Lines = [[<<"- ">>, criterion_text(C)] || C <- Criteria, lists:member(name(C), Failed)],
    iolist_to_binary([<<"The answer did not meet these criteria:\n">>,
                      lists:join(<<"\n">>, Lines),
                      <<"\nRevise the answer so that it meets them.">>]).

criterion_text({_N, yes_no, Text, _}) -> Text;
criterion_text({_N, score, Text, Levels, Min}) ->
    Target = case Min >= 0 andalso Min < length(Levels) of
        true -> lists:nth(trunc(Min) + 1, Levels);
        false -> <<>>
    end,
    <<Text/binary, " (needs at least: ", Target/binary, ")">>.

to_bin(A) when is_atom(A) -> atom_to_binary(A, utf8);
to_bin(B) when is_binary(B) -> B.
