%%%-------------------------------------------------------------------
%%% @doc Anthropic 未知内容块：解析时保留、回放时按原序原样发回
%%% （designs/spring_ai_borrow.md §4.2）
%%% @end
%%%-------------------------------------------------------------------
-module(beamai_llm_unknown_blocks_tests).

-include_lib("eunit/include/eunit.hrl").

server_tool_use() ->
    #{<<"type">> => <<"server_tool_use">>, <<"id">> => <<"srv_1">>,
      <<"name">> => <<"web_search">>, <<"input">> => #{<<"query">> => <<"x">>}}.

search_result() ->
    #{<<"type">> => <<"web_search_tool_result">>, <<"tool_use_id">> => <<"srv_1">>,
      <<"content">> => [#{<<"type">> => <<"web_search_result">>, <<"url">> => <<"u">>}]}.

raw_response() ->
    #{<<"id">> => <<"m1">>, <<"model">> => <<"claude">>, <<"stop_reason">> => <<"end_turn">>,
      <<"content">> => [server_tool_use(), search_result(),
                        #{<<"type">> => <<"text">>, <<"text">> => <<"answer">>}],
      <<"usage">> => #{<<"input_tokens">> => 1, <<"output_tokens">> => 1}}.

unknown_blocks_are_kept_in_order_test() ->
    {ok, Resp} = beamai_llm_response_parser:from_anthropic(raw_response()),
    ?assertEqual([#{type => unknown, raw => server_tool_use()},
                  #{type => unknown, raw => search_result()},
                  #{type => text, text => <<"answer">>}],
                 beamai_chat_response:content_blocks(Resp)),
    %% 文本照旧只拼 text 块；web search 结果照旧进 metadata
    ?assertEqual(<<"answer">>, beamai_chat_response:content(Resp)),
    ?assertMatch(#{web_search_results := [_]}, beamai_chat_response:metadata(Resp)).

unknown_blocks_replayed_verbatim_test() ->
    {ok, Resp} = beamai_llm_response_parser:from_anthropic(raw_response()),
    Msg = beamai_message:from_response(Resp),
    [Out] = beamai_llm_message_adapter:to_anthropic([Msg]),
    ?assertEqual(<<"assistant">>, maps:get(<<"role">>, Out)),
    ?assertEqual([server_tool_use(), search_result(),
                  #{<<"type">> => <<"text">>, <<"text">> => <<"answer">>}],
                 maps:get(<<"content">>, Out)).

unknown_blocks_with_tool_calls_replayed_in_order_test() ->
    Raw = (raw_response())#{<<"stop_reason">> => <<"tool_use">>,
        <<"content">> => [server_tool_use(), search_result(),
                          #{<<"type">> => <<"tool_use">>, <<"id">> => <<"t1">>,
                            <<"name">> => <<"calc">>, <<"input">> => #{<<"a">> => 1}}]},
    {ok, Resp} = beamai_llm_response_parser:from_anthropic(Raw),
    [Out] = beamai_llm_message_adapter:to_anthropic([beamai_message:from_response(Resp)]),
    ?assertEqual([server_tool_use(), search_result(),
                  #{<<"type">> => <<"tool_use">>, <<"id">> => <<"t1">>,
                    <<"name">> => <<"calc">>, <<"input">> => #{<<"a">> => 1}}],
                 maps:get(<<"content">>, Out)).

%% 没有未知块：回放结果与以前一致（只发 content 文本）
no_unknown_blocks_unchanged_test() ->
    Msg = beamai_message:with_content_blocks(beamai_message:assistant(<<"plain">>),
                                             [#{type => text, text => <<"plain">>}]),
    ?assertEqual([#{<<"role">> => <<"assistant">>, <<"content">> => <<"plain">>}],
                 beamai_llm_message_adapter:to_anthropic([Msg])).

from_anthropic_message_keeps_unknown_test() ->
    Wire = #{<<"role">> => <<"assistant">>,
             <<"content">> => [server_tool_use(), #{<<"type">> => <<"text">>, <<"text">> => <<"a">>}]},
    [Msg] = beamai_llm_message_adapter:from_anthropic([Wire]),
    ?assertMatch([#{type := unknown}, #{type := text}], maps:get(content_blocks, Msg)).
