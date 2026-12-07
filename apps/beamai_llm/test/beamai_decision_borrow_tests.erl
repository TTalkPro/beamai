%%%-------------------------------------------------------------------
%%% @doc Decision 增强：有序题目、逐题拒答、访问器、聊天模型 provider、
%%% 文档重排 / 过滤、决策工具索引、Judge 与 self-refine
%%% （designs/spring_ai_borrow.md §6）
%%% @end
%%%-------------------------------------------------------------------
-module(beamai_decision_borrow_tests).

-include_lib("eunit/include/eunit.hrl").

mock(Answers) ->
    beamai_decision:create(mock, #{answers => Answers}).

yes(P) -> #{<<"noul">> => P}.

score_wire(Probs) ->
    #{<<"score">> => 0.0, <<"probabilities">> => Probs}.

%%====================================================================
%% 有序题目 / 拒答 / 访问器
%%====================================================================

ordered_questions_test() ->
    Qs = [{zeta, beamai_decision:noul_question(<<"z?">>)},
          {alpha, beamai_decision:noul_question(<<"a?">>)},
          {mid, beamai_decision:noul_question(<<"m?">>)}],
    {ok, Resp} = beamai_decision:decide(mock(#{}), <<"x">>, Qs),
    ?assertEqual([<<"zeta">>, <<"alpha">>, <<"mid">>],
                 [Id || {Id, _} <- beamai_decision:ordered_answers(Resp)]).

map_questions_still_work_test() ->
    {ok, Resp} = beamai_decision:decide(mock(#{}), <<"x">>,
                                        #{b => beamai_decision:noul_question(<<"b?">>),
                                          a => beamai_decision:noul_question(<<"a?">>)}),
    ?assertEqual([<<"a">>, <<"b">>], [Id || {Id, _} <- beamai_decision:ordered_answers(Resp)]).

duplicate_ids_rejected_test() ->
    Q = beamai_decision:noul_question(<<"q?">>),
    ?assertEqual({error, {invalid_questions, duplicate_ids}},
                 beamai_decision:decide(mock(#{}), <<"x">>, [{a, Q}, {<<"a">>, Q}])).

per_question_refusal_test() ->
    Config = mock(#{<<"medical">> => #{<<"type">> => <<"refusal">>, <<"refusal">> => <<"no">>},
                    <<"spam">> => yes(0.9)}),
    {ok, Resp} = beamai_decision:decide(Config, <<"x">>,
        [{medical, beamai_decision:noul_question(<<"urgent?">>)},
         {spam, beamai_decision:noul_question(<<"spam?">>)}]),
    ?assert(beamai_decision:is_refused(Resp, medical)),
    ?assertNot(beamai_decision:is_refused(Resp, spam)),
    ?assertEqual(#{type => refused, reason => <<"no">>}, beamai_decision:answer(Resp, medical)),
    ?assertEqual(undefined, beamai_decision:is_yes(Resp, medical)),
    ?assert(beamai_decision:is_yes(Resp, spam)).

is_yes_threshold_test() ->
    {ok, Resp} = beamai_decision:decide(mock(#{<<"q">> => yes(0.6)}), <<"x">>,
                                        [{q, beamai_decision:noul_question(<<"q?">>)}]),
    ?assert(beamai_decision:is_yes(Resp, q)),
    ?assertNot(beamai_decision:is_yes(Resp, q, 0.7)).

ranked_options_test() ->
    Wire = #{<<"choice">> => <<"b">>, <<"probabilities">> => #{<<"a">> => 0.2, <<"b">> => 0.7,
                                                              <<"c">> => 0.1}},
    {ok, Resp} = beamai_decision:decide(mock(#{<<"q">> => Wire}), <<"x">>,
        [{q, beamai_decision:choice_question(<<"which?">>, [<<"a">>, <<"b">>, <<"c">>])}]),
    ?assertEqual([{<<"b">>, 0.7}, {<<"a">>, 0.2}, {<<"c">>, 0.1}],
                 beamai_decision:ranked_options(Resp, q)).

score_levels_test() ->
    %% Spring 文档的例子：0.5 / 0 / 0.5
    Wire = score_wire(#{<<"0">> => 0.5, <<"1">> => 0.0, <<"2">> => 0.5}),
    {ok, Resp} = beamai_decision:decide(mock(#{<<"s">> => Wire}), <<"x">>,
        [{s, beamai_decision:score_question(<<"sat?">>, [<<"unhappy">>, <<"neutral">>, <<"happy">>])}]),
    ?assertEqual(0, beamai_decision:nearest_level(Resp, s)),
    ?assertEqual(1.0, beamai_decision:expected_level(Resp, s)),
    ?assertEqual(1, beamai_decision:rounded_level(Resp, s)).

nearest_level_unique_max_test() ->
    Wire = score_wire(#{<<"0">> => 0.1, <<"1">> => 0.2, <<"2">> => 0.7}),
    {ok, Resp} = beamai_decision:decide(mock(#{<<"s">> => Wire}), <<"x">>,
        [{s, beamai_decision:score_question(<<"s?">>, [<<"l">>, <<"m">>, <<"h">>])}]),
    ?assertEqual(2, beamai_decision:nearest_level(Resp, s)).

%%====================================================================
%% 聊天模型 provider
%%====================================================================

chat_config(Reply) ->
    beamai_decision:create(chat, #{chat_model => #{module => beamai_decision_fake_chat,
                                                   reply => Reply, test_pid => self()}}).

chat_provider_parses_distributions_test() ->
    Reply = <<"```json\n{\"answers\": {\"esc\": {\"yes\": 0.8},"
              " \"dept\": {\"probabilities\": {\"billing\": 3, \"tech\": 1}},"
              " \"sev\": {\"probabilities\": {\"0\": 0.0, \"1\": 0.5, \"2\": 0.5}},"
              " \"med\": {\"refusal\": \"not qualified\"}}}\n```">>,
    {ok, Resp} = beamai_decision:decide(chat_config(Reply), <<"double charged!">>,
        [{esc, beamai_decision:noul_question(<<"escalate?">>)},
         {dept, beamai_decision:choice_question(<<"dept?">>, [<<"billing">>, <<"tech">>])},
         {sev, beamai_decision:score_question(<<"sev?">>, [<<"low">>, <<"mid">>, <<"high">>])},
         {med, beamai_decision:noul_question(<<"medical?">>)}]),
    ?assertEqual(0.8, beamai_decision:probability(Resp, esc)),
    ?assertEqual({<<"billing">>, 0.75}, beamai_decision:choice(Resp, dept)),
    ?assertEqual(1.5, beamai_decision:expected_level(Resp, sev)),
    ?assert(beamai_decision:is_refused(Resp, med)),
    ?assertEqual(#{calibrated => false}, maps:get(metadata, Resp)),
    ?assertEqual([<<"esc">>, <<"dept">>, <<"sev">>, <<"med">>],
                 [Id || {Id, _} <- beamai_decision:ordered_answers(Resp)]),
    %% 提示里按题序列出题目，state 原样带上
    receive {chat_prompt, Prompt} ->
        {P1, _} = binary:match(Prompt, <<"esc (yes/no)">>),
        {P2, _} = binary:match(Prompt, <<"dept (choice)">>),
        ?assert(P1 < P2),
        ?assertNotEqual(nomatch, binary:match(Prompt, <<"double charged!">>))
    after 0 -> ?assert(false)
    end.

chat_provider_invalid_output_test() ->
    ?assertMatch({error, {invalid_decision_output, <<"I think yes">>}},
                 beamai_decision:decide(chat_config(<<"I think yes">>), <<"x">>,
                                        [{q, beamai_decision:noul_question(<<"q?">>)}],
                                        #{max_retries => 0})).

chat_provider_missing_answer_is_unknown_test() ->
    {ok, Resp} = beamai_decision:decide(chat_config(<<"{\"answers\": {}}">>), <<"x">>,
                                        [{q, beamai_decision:noul_question(<<"q?">>)}]),
    ?assertMatch(#{type := unknown}, beamai_decision:answer(Resp, q)).

chat_provider_requires_chat_model_test() ->
    ?assertEqual({error, missing_chat_model},
                 beamai_decision:validate(beamai_decision:create(chat, #{}))).

%%====================================================================
%% 文档重排 / 过滤
%%====================================================================

rerank_test() ->
    Config = mock(#{<<"d1">> => yes(0.2), <<"d2">> => yes(0.9), <<"d3">> => yes(0.5)}),
    Docs = [<<"one">>, #{text => <<"two">>, id => 2}, <<"three">>],
    ?assertEqual({ok, [{#{text => <<"two">>, id => 2}, 0.9}, {<<"three">>, 0.5}, {<<"one">>, 0.2}]},
                 beamai_decision_uses:rerank(Config, <<"q">>, Docs, #{})),
    ?assertEqual({ok, [{#{text => <<"two">>, id => 2}, 0.9}]},
                 beamai_decision_uses:rerank(Config, <<"q">>, Docs, #{top_k => 1})),
    ?assertMatch({ok, [_, _]}, beamai_decision_uses:rerank(Config, <<"q">>, Docs, #{min_score => 0.5})),
    ?assertEqual({ok, []}, beamai_decision_uses:rerank(Config, <<"q">>, [], #{})).

filter_test() ->
    Config = mock(#{<<"relevance_d1">> => yes(0.9), <<"injection_d1">> => yes(0.1),
                    <<"relevance_d2">> => yes(0.2), <<"injection_d2">> => yes(0.1),
                    <<"relevance_d3">> => yes(0.9), <<"injection_d3">> => yes(0.95),
                    <<"relevance_d4">> => #{<<"refusal">> => <<"x">>},
                    <<"injection_d4">> => yes(0.0)}),
    {ok, Kept, Dropped} = beamai_decision_uses:filter(Config, <<"q">>,
                                                      [<<"a">>, <<"b">>, <<"c">>, <<"d">>], #{}),
    ?assertEqual([<<"a">>], Kept),
    ?assertEqual([{<<"b">>, [irrelevant]}, {<<"c">>, [injection]}, {<<"d">>, [refused]}], Dropped).

%%====================================================================
%% 工具索引
%%====================================================================

tools() ->
    [#{name => <<"get_weather">>, description => <<"weather">>, handler => fun(_) -> {ok, 1} end},
     #{name => <<"send_mail">>, description => <<"mail">>, handler => fun(_) -> {ok, 1} end}].

index(ToolWire) ->
    beamai_tool_index:new(beamai_decision_tool_index, tools(),
                          #{decision => mock(#{<<"tool">> => ToolWire})}).

tool_index_picks_tool_test() ->
    Wire = #{<<"choice">> => <<"t1">>,
             <<"probabilities">> => #{<<"t1">> => 0.8, <<"t2">> => 0.15, <<"none">> => 0.05}},
    ?assertEqual([<<"get_weather">>], beamai_tool_index:search(index(Wire), <<"rain?">>, 3)).

tool_index_none_test() ->
    Wire = #{<<"choice">> => <<"none">>,
             <<"probabilities">> => #{<<"t1">> => 0.1, <<"t2">> => 0.1, <<"none">> => 0.8}},
    ?assertEqual([], beamai_tool_index:search(index(Wire), <<"tell a joke">>, 3)).

tool_index_failure_is_empty_test() ->
    Index = beamai_tool_index:new(beamai_decision_tool_index, tools(),
                                  #{decision => beamai_decision:create(mock, #{fail => boom})}),
    ?assertEqual([], beamai_tool_index:search(Index, <<"x">>, 3)).

%%====================================================================
%% Judge / self-refine
%%====================================================================

judge(Answers) ->
    beamai_decision_judge:new(mock(Answers), [
        {grounded, yes_no, <<"Grounded?">>, 0.7},
        {helpful, score, <<"Helpful?">>, [<<"no">>, <<"partly">>, <<"yes">>], 2}]).

judge_pass_test() ->
    J = judge(#{<<"grounded">> => yes(0.8),
                <<"helpful">> => score_wire(#{<<"0">> => 0.1, <<"1">> => 0.3, <<"2">> => 0.6})}),
    {ok, #{pass := true, failed := [], results := [R1, R2]}} = beamai_decision_judge:evaluate(J, <<"a">>),
    ?assertMatch(#{name := grounded, pass := true}, R1),
    ?assertMatch(#{name := helpful, pass := true}, R2).

judge_fail_test() ->
    J = judge(#{<<"grounded">> => yes(0.6),
                <<"helpful">> => score_wire(#{<<"0">> => 0.3, <<"1">> => 0.3, <<"2">> => 0.4})}),
    ?assertMatch({ok, #{pass := false, failed := [grounded, helpful]}},
                 beamai_decision_judge:evaluate(J, <<"a">>)).

self_refine_retries_with_feedback_test() ->
    J = judge(#{<<"grounded">> => yes(0.1),
                <<"helpful">> => score_wire(#{<<"2">> => 1.0})}),
    F = beamai_decision_judge:self_refine_filter(J, 2),
    Test = self(),
    Ctr = counters:new(1, []),
    Next = fun(Req) ->
        counters:add(Ctr, 1, 1),
        Test ! {turn_messages, maps:get(messages, Req)},
        {ok, beamai_chat_response:new(#{content => <<"answer">>, finish_reason => complete}),
         [], 1, maps:get(messages, Req)}
    end,
    Around = beamai_filter:hook(F, around_turn),
    {ok, _, _, _, _} = Around(#{messages => [#{role => user, content => <<"q">>}],
                                context => beamai_context:new()}, #{}, Next),
    ?assertEqual(3, counters:get(Ctr, 1)),
    Last = last_turn_messages(undefined),
    #{content := Feedback} = lists:last(Last),
    ?assertNotEqual(nomatch, binary:match(Feedback, <<"Grounded?">>)).

last_turn_messages(Acc) ->
    receive {turn_messages, M} -> last_turn_messages(M) after 0 -> Acc end.
