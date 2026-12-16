%%%-------------------------------------------------------------------
%%% @doc finish_category / raw_finish_reason / is_refusal、parts 视图与
%%% last_user_message（裁剪历史时"护住这一轮的用户原话"）
%%% （designs/spring_ai_borrow.md §4）
%%% @end
%%%-------------------------------------------------------------------
-module(beamai_message_parts_tests).

-include_lib("eunit/include/eunit.hrl").

finish_category_table_test_() ->
    Cases = [{complete, completed}, {stop_sequence, completed},
             {length_limit, truncated}, {insufficient_resource, truncated},
             {aborted, truncated}, {tool_use, tool_call},
             {content_filtered, filtered}, {refusal, filtered},
             {pause_turn, other}, {error, other}, {unknown, unspecified},
             {something_new, unspecified}],
    [?_assertEqual(Cat, beamai_chat_response:finish_category(FR)) || {FR, Cat} <- Cases].

finish_category_of_response_test() ->
    R = beamai_chat_response:new(#{finish_reason => length_limit}),
    ?assertEqual(truncated, beamai_chat_response:finish_category(R)).

raw_finish_reason_test_() ->
    New = fun(Raw) -> beamai_chat_response:new(#{raw => Raw}) end,
    [?_assertEqual(<<"length">>, beamai_chat_response:raw_finish_reason(
         New(#{<<"choices">> => [#{<<"finish_reason">> => <<"length">>}]}))),
     ?_assertEqual(<<"max_tokens">>, beamai_chat_response:raw_finish_reason(
         New(#{<<"stop_reason">> => <<"max_tokens">>}))),
     ?_assertEqual(<<"incomplete">>, beamai_chat_response:raw_finish_reason(
         New(#{<<"status">> => <<"incomplete">>}))),
     ?_assertEqual(undefined, beamai_chat_response:raw_finish_reason(New(#{})))].

is_refusal_test_() ->
    New = fun beamai_chat_response:new/1,
    [?_assert(beamai_chat_response:is_refusal(New(#{finish_reason => refusal}))),
     ?_assert(beamai_chat_response:is_refusal(New(#{finish_reason => content_filtered}))),
     ?_assert(beamai_chat_response:is_refusal(New(#{metadata => #{refusal => <<"no">>}}))),
     ?_assert(beamai_chat_response:is_refusal(New(#{metadata => #{guardrail_refusal => true}}))),
     ?_assertNot(beamai_chat_response:is_refusal(New(#{finish_reason => complete})))].

parts_plain_text_and_calls_test() ->
    Msg = beamai_message:tool_calls(<<"thinking aloud">>,
            [#{id => <<"c1">>, type => function,
               function => #{name => <<"t">>, arguments => <<"{}">>}}]),
    ?assertEqual([#{type => text, text => <<"thinking aloud">>},
                  #{type => tool_call, id => <<"c1">>, name => <<"t">>, arguments => <<"{}">>}],
                 beamai_message:parts(Msg)).

parts_keep_block_order_and_payload_test() ->
    Thinking = #{type => thinking, thinking => <<"hmm">>, signature => <<"sig">>},
    Unknown = #{type => unknown, raw => #{<<"type">> => <<"server_tool_use">>}},
    Msg = beamai_message:with_content_blocks(
            beamai_message:assistant(<<"hi">>),
            [Thinking, Unknown, #{type => text, text => <<"hi">>}]),
    ?assertEqual([#{type => reasoning, text => <<"hmm">>, payload => Thinking},
                  #{type => unknown, raw => #{<<"type">> => <<"server_tool_use">>}},
                  #{type => text, text => <<"hi">>}],
                 beamai_message:parts(Msg)).

parts_tool_result_test() ->
    Msg = beamai_message:tool_result(<<"c1">>, <<"t">>, <<"ok">>),
    ?assertMatch([#{type := tool_result, id := <<"c1">>, name := <<"t">>, content := <<"ok">>}],
                 beamai_message:parts(Msg)).

parts_media_test() ->
    Img = #{type => image, source => #{type => url, url => <<"http://x">>}},
    Msg = #{role => user, content => [#{type => text, text => <<"look">>}, Img]},
    ?assertEqual([#{type => text, text => <<"look">>}, #{type => media, part => Img}],
                 beamai_message:parts(Msg)).

%%====================================================================
%% last_user_message：护住这一轮的用户原话
%%====================================================================

last_user_message_test() ->
    U1 = beamai_message:user(<<"u1">>),
    A1 = beamai_message:assistant(<<"a1">>),
    U2 = beamai_message:user(<<"u2">>),
    ?assertEqual(U2, beamai_message:last_user_message([U1, A1, U2])),
    ?assertEqual(U1, beamai_message:last_user_message([U1, A1])),
    ?assertEqual(undefined, beamai_message:last_user_message([A1])),
    ?assertEqual(undefined, beamai_message:last_user_message([])),
    %% binary 角色写法也认
    ?assertEqual(#{role => <<"user">>, content => <<"u3">>},
                 beamai_message:last_user_message([#{role => <<"user">>, content => <<"u3">>}])),
    %% 非列表 → undefined（不抛）
    ?assertEqual(undefined, beamai_message:last_user_message(undefined)).
