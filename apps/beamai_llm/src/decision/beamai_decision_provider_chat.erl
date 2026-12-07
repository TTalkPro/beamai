%%%-------------------------------------------------------------------
%%% @doc 用聊天模型兜底的决策 Provider（模型自报概率，**未校准**）
%%%
%%% 没有专用决策 API（System One / 百炼 decision-model）时，用任意聊天模型回答
%%% `beamai_decision' 的题目：把 state 与题目渲染成提示，要求模型只回一个 JSON，
%%% 每题给出概率分布：
%%%
%%% ```json
%%% {"answers": {
%%%    "escalate": {"yes": 0.8},
%%%    "department": {"probabilities": {"billing": 0.9, "tech": 0.1}},
%%%    "severity": {"probabilities": {"0": 0.1, "1": 0.6, "2": 0.3}},
%%%    "medical": {"refusal": "cannot judge medical urgency"}}}
%%% '''
%%%
%%% 解析后分布归一化（和为 1）：choice 的 confidence = 最大概率，score 的 score =
%%% 期望等级。单题 `refusal' 归一为 `#{type => refused}'，其它题照常。模型没答的题
%%% 为 `#{type => unknown}'。
%%%
%%% **这些概率是模型的自我报告，没有经过校准**：可以用来排序、做粗阈值，不要当成
%%% 真实概率比较（不同模型、不同措辞之间不可比）。需要可比的概率请用专用决策模型。
%%% 响应 metadata 带 `calibrated => false'。
%%%
%%% 配置：
%%% ```
%%% beamai_decision:create(chat, #{
%%%     chat_model => beamai_chat_model:create(openai, #{model => <<"gpt-4.1-mini">>}),
%%%     chat_opts => #{temperature => 0}})          %% 可选，透传给 chat/3
%%% '''
%%%
%%% 调用直接走 `Module:chat/3'（不经 ChatClient filter）。输出不是合法 JSON 时返回
%%% `{error, {invalid_decision_output, Text}}'。
%%%
%%% @end
%%%-------------------------------------------------------------------
-module(beamai_decision_provider_chat).
-behaviour(beamai_decision_provider_behaviour).

-export([name/0, default_config/0, validate_config/1, decide/2]).

-define(SYSTEM_PROMPT, <<
    "You are a decision model. Answer every question about the given state.\n"
    "Respond with ONLY a JSON object of the form {\"answers\": {\"<question id>\": <answer>}}.\n"
    "- yes/no question: {\"yes\": <probability of yes, 0..1>}\n"
    "- choice question: {\"probabilities\": {\"<option>\": <p>, ...}} covering every option, "
    "summing to 1\n"
    "- score question: {\"probabilities\": {\"0\": <p>, \"1\": <p>, ...}} over the level "
    "indices, summing to 1\n"
    "- if you must refuse a question: {\"refusal\": \"<short reason>\"} for that question only\n"
    "Give your honest estimate. No prose, no code fences.">>).

name() -> <<"Chat-model decision">>.

default_config() ->
    #{}.

validate_config(#{chat_model := M}) when is_map(M) -> ok;
validate_config(_) -> {error, missing_chat_model}.

decide(Config, #{state := State, questions := Questions} = Request) ->
    case validate_config(Config) of
        ok ->
            ChatModel = maps:get(chat_model, Config),
            Module = maps:get(module, ChatModel, beamai_chat_model),
            Ids = maps:get(order, Request, lists:sort(maps:keys(Questions))),
            Msgs = [#{role => system, content => maps:get(system_prompt, Config, ?SYSTEM_PROMPT)},
                    #{role => user, content => render(State, Questions, Ids)}],
            case Module:chat(ChatModel, Msgs, maps:get(chat_opts, Config, #{})) of
                {ok, Resp} -> parse(Resp, Questions, Ids, ChatModel);
                {error, _} = Err -> Err
            end;
        Err ->
            Err
    end.

%%====================================================================
%% 提示
%%====================================================================

render(State, Questions, Ids) ->
    QText = [render_question(Id, maps:get(Id, Questions)) || Id <- Ids],
    iolist_to_binary([<<"State:\n">>, beamai_utils:encode_json(State),
                      <<"\n\nQuestions:\n">>, QText]).

render_question(Id, #{<<"type">> := <<"noul">>, <<"instructions">> := I}) ->
    [<<"- ">>, Id, <<" (yes/no): ">>, I, <<"\n">>];
render_question(Id, #{<<"type">> := <<"choice">>, <<"instructions">> := I} = Q) ->
    Opts = [[<<"    * ">>, Name, desc(D), <<"\n">>]
            || {Name, D} <- lists:sort(maps:to_list(maps:get(<<"criteria">>, Q, #{})))],
    [<<"- ">>, Id, <<" (choice): ">>, I, <<"\n  options:\n">>, Opts];
render_question(Id, #{<<"type">> := <<"score">>, <<"instructions">> := I} = Q) ->
    Levels = [[<<"    ">>, integer_to_binary(N - 1), <<": ">>, L, <<"\n">>]
              || {N, L} <- lists:enumerate(maps:get(<<"criteria">>, Q, []))],
    [<<"- ">>, Id, <<" (score, levels from lowest to highest):\n">>, <<"  ">>, I, <<"\n">>, Levels];
render_question(Id, Q) ->
    [<<"- ">>, Id, <<": ">>, beamai_utils:encode_json(Q), <<"\n">>].

desc(null) -> <<>>;
desc(D) when is_binary(D) -> <<": ", D/binary>>;
desc(_) -> <<>>.

%%====================================================================
%% 解析
%%====================================================================

parse(Resp, Questions, Ids, ChatModel) ->
    Text = case maps:get(content, Resp, null) of
        C when is_binary(C) -> C;
        _ -> <<>>
    end,
    case decode(Text) of
        {ok, Obj} ->
            AnswersObj = case maps:get(<<"answers">>, Obj, undefined) of
                A when is_map(A) -> A;
                _ -> Obj
            end,
            Answers = maps:from_list(
                [{Id, beamai_decision_common:normalize_answer(
                        to_wire(maps:get(Id, Questions), maps:get(Id, AnswersObj, undefined)))}
                 || Id <- Ids]),
            {ok, beamai_decision_common:new_response(#{
                model => maps:get(model, ChatModel, <<>>),
                provider => chat,
                answers => Answers,
                usage => usage(Resp),
                raw => Obj,
                metadata => #{calibrated => false}
            })};
        error ->
            {error, {invalid_decision_output, Text}}
    end.

decode(Text) ->
    Stripped = case re:run(Text, "```(?:json)?\\s*(.*?)```", [dotall, caseless, {capture, [1], binary}]) of
        {match, [Inner]} -> Inner;
        nomatch -> Text
    end,
    try json:decode(string:trim(Stripped)) of
        M when is_map(M) -> {ok, M};
        _ -> error
    catch _:_ -> error
    end.

%% 模型的回答 → System One wire 形状（normalize_answer 认的那种）
to_wire(_Q, #{<<"refusal">> := _} = A) ->
    A;
to_wire(_Q, undefined) ->
    #{<<"missing">> => true};
to_wire(#{<<"type">> := <<"noul">>}, #{<<"yes">> := P}) when is_number(P) ->
    #{<<"noul">> => clamp(P)};
to_wire(#{<<"type">> := <<"noul">>}, #{<<"noul">> := P}) when is_number(P) ->
    #{<<"noul">> => clamp(P)};
to_wire(#{<<"type">> := <<"choice">>} = Q, #{<<"probabilities">> := Probs}) when is_map(Probs) ->
    Options = maps:keys(maps:get(<<"criteria">>, Q, #{})),
    Dist = normalize(maps:from_list([{O, num(maps:get(O, Probs, 0))} || O <- Options])),
    case lists:reverse(lists:keysort(2, maps:to_list(Dist))) of
        [{Best, P} | _] when P > 0 ->
            #{<<"choice">> => Best, <<"confidence">> => P, <<"probabilities">> => Dist};
        _ ->
            #{<<"missing">> => true}
    end;
to_wire(#{<<"type">> := <<"choice">>}, #{<<"choice">> := C}) when is_binary(C) ->
    #{<<"choice">> => C, <<"confidence">> => 1.0, <<"probabilities">> => #{C => 1.0}};
to_wire(#{<<"type">> := <<"score">>} = Q, #{<<"probabilities">> := Probs}) when is_map(Probs) ->
    Levels = maps:get(<<"criteria">>, Q, []),
    Keys = [integer_to_binary(I) || I <- lists:seq(0, length(Levels) - 1)],
    Dist = normalize(maps:from_list([{K, num(maps:get(K, Probs, 0))} || K <- Keys])),
    case lists:sum(maps:values(Dist)) > 0 of
        true ->
            Exp = lists:sum([binary_to_integer(K) * P || {K, P} <- maps:to_list(Dist)]),
            #{<<"score">> => float(Exp),
              <<"confidence">> => lists:max(maps:values(Dist)),
              <<"probabilities">> => Dist,
              <<"legend">> => maps:from_list(lists:zip(Keys, Levels))};
        false ->
            #{<<"missing">> => true}
    end;
to_wire(_Q, Other) ->
    Other.

normalize(Dist) ->
    Total = lists:sum(maps:values(Dist)),
    case Total > 0 of
        true -> maps:map(fun(_, P) -> P / Total end, Dist);
        false -> Dist
    end.

num(N) when is_number(N), N > 0 -> float(N);
num(_) -> 0.0.

clamp(P) -> float(max(0, min(1, P))).

usage(Resp) ->
    U = maps:get(usage, Resp, #{}),
    I = maps:get(input_tokens, U, 0),
    O = maps:get(output_tokens, U, 0),
    #{input_tokens => I, output_tokens => O, total_tokens => maps:get(total_tokens, U, I + O)}.
