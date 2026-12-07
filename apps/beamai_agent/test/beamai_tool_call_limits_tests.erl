%%%-------------------------------------------------------------------
%%% @doc 每工具调用上限、tell_model 模式、多轮 token 用量累加
%%% （designs/spring_ai_borrow.md §5.2 / §5.3）
%%% @end
%%%-------------------------------------------------------------------
-module(beamai_tool_call_limits_tests).

-include_lib("eunit/include/eunit.hrl").

tools() ->
    [#{name => <<"t">>, description => <<"t">>, handler => fun(_) -> {ok, <<"ok">>} end},
     #{name => <<"u">>, description => <<"u">>, handler => fun(_) -> {ok, <<"ok">>} end}].

tc(I, Name) ->
    #{id => <<"c", (integer_to_binary(I))/binary>>, type => <<"function">>,
      function => #{name => Name, arguments => <<"{}">>}}.

agent(Extra) ->
    beamai_agent:new(maps:merge(#{llm => {mock, #{}}, memory => false, tools => tools(),
                                  max_tool_iterations => 50}, Extra)).

usage(I, O) -> #{input_tokens => I, output_tokens => O, total_tokens => I + O}.

%% Rounds：每轮的 tool_calls 列表；用完后收尾
with_rounds(Rounds, Fun) ->
    Test = self(),
    Ctr = counters:new(1, []),
    meck:new(beamai_chat_model, [passthrough]),
    meck:expect(beamai_chat_model, chat, fun(_C, Msgs, _O) ->
        counters:add(Ctr, 1, 1),
        Test ! {llm_messages, Msgs},
        N = counters:get(Ctr, 1),
        case N =< length(Rounds) of
            true -> {ok, #{content => null, tool_calls => lists:nth(N, Rounds),
                           finish_reason => <<"tool_calls">>, usage => usage(10, 5)}};
            false -> {ok, #{content => <<"done">>, tool_calls => [],
                            finish_reason => <<"stop">>, usage => usage(7, 3)}}
        end
    end),
    try Fun() after meck:unload(beamai_chat_model) end.

%% 每轮都调一次 t，永不收尾
with_looping(Fun) ->
    meck:new(beamai_chat_model, [passthrough]),
    Ctr = counters:new(1, []),
    meck:expect(beamai_chat_model, chat, fun(_C, _M, _O) ->
        counters:add(Ctr, 1, 1),
        {ok, #{content => null, tool_calls => [tc(counters:get(Ctr, 1), <<"t">>)],
               finish_reason => <<"tool_calls">>}}
    end),
    try Fun() after meck:unload(beamai_chat_model) end.

last_llm_messages(Acc) ->
    receive {llm_messages, M} -> last_llm_messages(M) after 0 -> Acc end.

defaults_follow_spring_test() ->
    {ok, S} = agent(#{}),
    ?assertEqual(40, maps:get(max_tool_calls_per_tool, S)),
    ?assertEqual(150, maps:get(max_tool_calls, S)),
    ?assertEqual(tell_model, maps:get(tool_call_limit_mode, S)).

per_tool_limit_error_mode_test() ->
    with_looping(fun() ->
        {ok, A} = agent(#{max_tool_calls_per_tool => 2, tool_call_limit_mode => error}),
        {error, {tool_call_limit_exceeded, Info}} = beamai_agent:run(A, <<"go">>),
        ?assertMatch(#{tool := <<"t">>, limit := 2}, Info),
        ?assertEqual(2, length(maps:get(calls, Info)))
    end).

per_tool_limit_tell_model_test() ->
    with_rounds([[tc(1, <<"t">>), tc(2, <<"t">>), tc(3, <<"t">>), tc(4, <<"u">>)]], fun() ->
        {ok, A} = agent(#{max_tool_calls_per_tool => 2, tool_call_limit_mode => tell_model}),
        {ok, #{content := <<"done">>, tool_calls_made := Made}, _} = beamai_agent:run(A, <<"go">>),
        ?assertEqual(3, length(Made)),
        Msgs = last_llm_messages(undefined),
        Results = [{I, C} || #{role := tool, tool_call_id := I, content := C} <- Msgs],
        %% 四个调用都有结果、按原序；c3 是"已达上限"
        ?assertEqual([<<"c1">>, <<"c2">>, <<"c3">>, <<"c4">>], [I || {I, _} <- Results]),
        {_, C3} = lists:keyfind(<<"c3">>, 1, Results),
        ?assertNotEqual(nomatch, binary:match(C3, <<"tool_call_limit_exceeded">>))
    end).

total_limit_tell_model_test() ->
    with_rounds([[tc(1, <<"t">>), tc(2, <<"u">>)], [tc(3, <<"u">>)]], fun() ->
        {ok, A} = agent(#{max_tool_calls => 1, tool_call_limit_mode => tell_model}),
        {ok, #{content := <<"done">>, tool_calls_made := Made}, _} = beamai_agent:run(A, <<"go">>),
        ?assertEqual(1, length(Made))
    end).

%% error 模式下总数上限保持原有形状
total_limit_error_mode_unchanged_test() ->
    with_looping(fun() ->
        {ok, A} = agent(#{max_tool_calls => 2, tool_call_limit_mode => error}),
        ?assertMatch({error, {max_tool_calls, _}}, beamai_agent:run(A, <<"go">>))
    end).

total_usage_sums_rounds_test() ->
    with_rounds([[tc(1, <<"t">>)], [tc(2, <<"u">>)]], fun() ->
        {ok, A} = agent(#{}),
        {ok, Result, _} = beamai_agent:run(A, <<"go">>),
        ?assertEqual(usage(7, 3), maps:get(usage, Result)),
        ?assertEqual(usage(27, 13), maps:get(total_usage, Result))
    end).
