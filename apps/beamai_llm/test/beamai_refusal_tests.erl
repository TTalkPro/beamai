%%%-------------------------------------------------------------------
%%% @doc 拒答：校验 filter 不重试拒答、safeguard 标记、content_filtered 错误族
%%% （designs/spring_ai_borrow.md §5.4）
%%% @end
%%%-------------------------------------------------------------------
-module(beamai_refusal_tests).

-include_lib("eunit/include/eunit.hrl").

refusal() ->
    beamai_chat_response:new(#{content => <<"I can't help with that.">>,
                               finish_reason => refusal}).

invalid() ->
    beamai_chat_response:new(#{content => <<"not json">>, finish_reason => complete}).

%% Next 每次被调用都计数，并按 Responses 依次回答
counting_next(Responses) ->
    Ctr = counters:new(1, []),
    Next = fun(_Req) ->
        counters:add(Ctr, 1, 1),
        N = min(counters:get(Ctr, 1), length(Responses)),
        {ok, lists:nth(N, Responses), [], 1, []}
    end,
    {Next, fun() -> counters:get(Ctr, 1) end}.

run_turn(Filter, Next) ->
    Around = beamai_filter:hook(Filter, around_turn),
    Around(#{messages => [], context => beamai_context:new()}, #{}, Next).

never_valid(_Resp) -> {invalid, <<"bad">>}.

validation_does_not_retry_refusal_test() ->
    {Next, Calls} = counting_next([refusal()]),
    F = beamai_filters:validation_turn_filter(fun never_valid/1, 3),
    {ok, Resp, _, _, _} = run_turn(F, Next),
    ?assert(beamai_chat_response:is_refusal(Resp)),
    ?assertEqual(1, Calls()).

validation_still_retries_invalid_test() ->
    {Next, Calls} = counting_next([invalid()]),
    F = beamai_filters:validation_turn_filter(fun never_valid/1, 2),
    {ok, _, _, _, _} = run_turn(F, Next),
    ?assertEqual(3, Calls()).

on_refusal_error_test() ->
    {Next, _} = counting_next([refusal()]),
    F = beamai_filters:validation_turn_filter(fun never_valid/1, 3, #{on_refusal => error}),
    {error, Reason} = run_turn(F, Next),
    ?assertMatch({content_filtered, #{kind := provider_filter, finish_reason := refusal}}, Reason),
    ?assert(beamai_llm_error:is_content_filtered(Reason)),
    ?assertEqual(provider_filter, beamai_llm_error:content_filter_kind(Reason)),
    Err = beamai_llm_error:from_reason(Reason),
    ?assertEqual(content_filtered, beamai_llm_error:type(Err)),
    ?assertNot(beamai_llm_error:retryable(Err)),
    ?assert(beamai_llm_error:is_content_filtered(Err)).

schema_validation_does_not_retry_refusal_test() ->
    {Next, Calls} = counting_next([refusal()]),
    F = beamai_filters:schema_validation_turn_filter(#{type => object}, 3),
    {ok, _, _, _, _} = run_turn(F, Next),
    ?assertEqual(1, Calls()).

safeguard_marks_guardrail_refusal_test() ->
    F = beamai_filters:safeguard_filter([<<"forbidden">>]),
    Around = beamai_filter:hook(F, around_chat),
    #{response := Resp} = Around(#{messages => [#{role => user, content => <<"a FORBIDDEN word">>}],
                                   context => beamai_context:new(), opts => #{}},
                                 #{}, fun(_) -> error(should_not_call) end),
    ?assert(beamai_chat_response:is_refusal(Resp)),
    ?assertEqual(filtered, beamai_chat_response:finish_category(Resp)),
    %% on_refusal => error 时识别为 guardrail_refusal
    {Next, _} = counting_next([Resp]),
    VF = beamai_filters:validation_turn_filter(fun never_valid/1, 1, #{on_refusal => error}),
    ?assertMatch({error, {content_filtered, #{kind := guardrail_refusal}}}, run_turn(VF, Next)).

content_filtered_constructor_test() ->
    R = beamai_llm_error:content_filtered(guardrail_refusal, #{message => <<"blocked">>}),
    ?assertEqual({content_filtered, #{kind => guardrail_refusal, message => <<"blocked">>}}, R),
    ?assertEqual(<<"blocked">>, beamai_llm_error:message(beamai_llm_error:from_reason(R))),
    ?assertNot(beamai_llm_error:is_content_filtered({http_error, 500, <<>>})).
