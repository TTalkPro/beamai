%%%-------------------------------------------------------------------
%%% @doc 流式错误路径（designs/runtime_hardening_round2.md §4）
%%%
%%% 用真实格式钉住：
%%% - `data:` 冒号后无空格（DashScope 原生）、CRLF 行尾
%%% - 流式 401 / 429 带正文与 Retry-After，分类与同步路径一致
%%% - 超时 / 总时限 归一为 {request_failed, _}
%%% - 截断流（没有 finish_reason、没有 [DONE]）不再报 complete
%%% - 流中途的 error 事件返回错误，而不是半截内容
%%% - SSE 缓冲上限
%%% @end
%%%-------------------------------------------------------------------
-module(beamai_llm_stream_errors_tests).

-include_lib("eunit/include/eunit.hrl").

-define(REQ, beamai_chat_request:new([#{role => user, content => <<"hi">>}])).

%%====================================================================
%% SSE 行解析（纯函数）
%%====================================================================

data_without_space_test() ->
    ?assertEqual({<<>>, [#{<<"a">> => 1}]},
                 beamai_llm_http_client:parse_sse(<<"data:{\"a\":1}\n\n">>)).

crlf_line_endings_test() ->
    ?assertEqual({<<>>, [#{<<"a">> => 1}, done]},
                 beamai_llm_http_client:parse_sse(
                   <<"data: {\"a\":1}\r\n\r\ndata: [DONE]\r\n\r\n">>)).

done_without_space_test() ->
    ?assertEqual({<<>>, [done]},
                 beamai_llm_http_client:parse_sse(<<"data:[DONE]\n\n">>)).

%% \r\n 被切在两个数据块之间：残留在 buffer 里，下一块拼上后照常解析
crlf_split_across_chunks_test() ->
    {Buf, []} = beamai_llm_http_client:parse_sse(<<"data: {\"a\":1}\r">>),
    ?assertEqual({<<>>, [#{<<"a">> => 1}]},
                 beamai_llm_http_client:parse_sse(<<Buf/binary, "\n\n">>)).

core_sse_crlf_test() ->
    ?assertEqual({<<>>, [#{event => <<"m">>, data => <<"x">>}]},
                 beamai_sse:parse(<<"event: m\r\ndata:x\r\n\r\n">>)).

core_sse_single_space_only_test() ->
    {<<>>, [E]} = beamai_sse:parse(<<"data:  two\n\n">>),
    ?assertEqual(<<" two">>, maps:get(data, E)).

core_sse_buffer_cap_test() ->
    ?assertMatch({error, {buffer_overflow, _}},
                 beamai_sse:parse(binary:copy(<<"x">>, 100), #{max_buffer => 10})).

%%====================================================================
%% 经假后端的端到端
%%====================================================================

stream_errors_fixture_test_() ->
    {setup,
     fun() -> beamai_llm_fake_backend:install() end,
     fun(Prev) ->
         beamai_llm_fake_backend:set_stream_error(undefined),
         beamai_llm_fake_backend:uninstall(Prev)
     end,
     fun(_) -> [
        ?_test(stream_429_keeps_body_and_retry_after()),
        ?_test(stream_401_is_auth()),
        ?_test(stream_timeout_is_request_failed()),
        ?_test(stream_total_timeout_is_retryable_timeout()),
        ?_test(stream_timeout_option_is_forwarded()),
        ?_test(truncated_openai_stream_is_length_limit()),
        ?_test(openai_stream_with_done_is_complete()),
        ?_test(openai_mid_stream_error_is_error()),
        ?_test(dashscope_native_stream_without_space()),
        ?_test(dashscope_truncated_is_length_limit()),
        ?_test(sse_buffer_overflow_is_error())
     ] end}.

stream_429_keeps_body_and_retry_after() ->
    Body = <<"{\"error\":{\"message\":\"slow down\"}}">>,
    beamai_llm_fake_backend:set_stream_error(
      {http_error, 429, Body, [{<<"retry-after">>, <<"2">>}]}),
    {error, Reason} = openai_stream(),
    ?assertEqual({http_error, 429, Body, #{retry_after_ms => 2000}}, Reason),
    Err = beamai_llm_error:from_reason(Reason),
    ?assertEqual(rate_limit, beamai_llm_error:type(Err)),
    ?assert(beamai_llm_error:retryable(Err)),
    ?assertEqual(2000, beamai_llm_error:retry_after_ms(Err)).

stream_401_is_auth() ->
    beamai_llm_fake_backend:set_stream_error({http_error, 401, <<"no">>, []}),
    {error, Reason} = openai_stream(),
    ?assertEqual({http_error, 401, <<"no">>}, Reason),
    ?assertEqual(auth, beamai_llm_error:type(beamai_llm_error:from_reason(Reason))).

stream_timeout_is_request_failed() ->
    beamai_llm_fake_backend:set_stream_error(timeout),
    {error, Reason} = openai_stream(),
    ?assertEqual({request_failed, timeout}, Reason),
    ?assert(beamai_llm_error:retryable(beamai_llm_error:from_reason(Reason))).

stream_total_timeout_is_retryable_timeout() ->
    beamai_llm_fake_backend:set_stream_error(stream_timeout),
    {error, Reason} = openai_stream(),
    ?assertEqual({request_failed, stream_timeout}, Reason),
    Err = beamai_llm_error:from_reason(Reason),
    ?assertEqual(timeout, beamai_llm_error:type(Err)).

stream_timeout_option_is_forwarded() ->
    beamai_llm_fake_backend:set_stream(openai_chunks(with_finish), []),
    {ok, _} = beamai_llm_http_client:stream_request(
                <<"http://x/v1/chat/completions">>, [], #{},
                #{stream_timeout => 1234,
                  finalizer => fun(A) -> beamai_llm_provider_common:finalize_openai_stream(A, openai) end},
                fun(_) -> ok end,
                fun beamai_llm_provider_common:accumulate_openai_event/2),
    ?assertEqual(1234, maps:get(stream_timeout, beamai_llm_fake_backend:last_opts())).

truncated_openai_stream_is_length_limit() ->
    beamai_llm_fake_backend:set_stream(openai_chunks(no_finish), []),
    {ok, Resp} = openai_stream(),
    ?assertEqual(<<"你好"/utf8>>, beamai_chat_response:content(Resp)),
    ?assertEqual(length_limit, beamai_chat_response:finish_reason(Resp)).

openai_stream_with_done_is_complete() ->
    beamai_llm_fake_backend:set_stream(openai_chunks(no_finish) ++ [<<"data: [DONE]\n\n">>], []),
    {ok, Resp} = openai_stream(),
    ?assertEqual(complete, beamai_chat_response:finish_reason(Resp)).

openai_mid_stream_error_is_error() ->
    beamai_llm_fake_backend:set_stream(
      openai_chunks(no_finish) ++
          [<<"data: {\"error\":{\"message\":\"upstream died\",\"code\":502}}\n\n">>], []),
    ?assertMatch({error, {api_error, #{<<"message">> := <<"upstream died">>}}},
                 openai_stream()).

dashscope_native_stream_without_space() ->
    beamai_llm_fake_backend:set_stream(dashscope_chunks(<<"stop">>), []),
    {ok, Resp} = dashscope_stream(),
    ?assertEqual(<<"你好世界"/utf8>>, beamai_chat_response:content(Resp)),
    ?assertEqual(complete, beamai_chat_response:finish_reason(Resp)).

dashscope_truncated_is_length_limit() ->
    beamai_llm_fake_backend:set_stream(dashscope_chunks(<<"null">>), []),
    {ok, Resp} = dashscope_stream(),
    ?assertEqual(length_limit, beamai_chat_response:finish_reason(Resp)).

sse_buffer_overflow_is_error() ->
    beamai_llm_fake_backend:set_stream([binary:copy(<<"x">>, 200)], []),
    ?assertMatch({error, {invalid_response, {sse_buffer_overflow, _}}},
                 beamai_llm_http_client:stream_request(
                   <<"http://x/v1/chat/completions">>, [], #{},
                   #{max_sse_buffer => 100,
                     finalizer => fun(A) -> beamai_llm_provider_common:finalize_openai_stream(A, openai) end},
                   fun(_) -> ok end,
                   fun beamai_llm_provider_common:accumulate_openai_event/2)).

%%====================================================================
%% Anthropic：没有 message_delta.stop_reason 即截断
%%====================================================================

anthropic_truncated_is_length_limit_test() ->
    Acc = lists:foldl(fun beamai_llm_provider_common:accumulate_anthropic_event/2, #{}, [
        #{<<"type">> => <<"message_start">>,
          <<"message">> => #{<<"id">> => <<"m1">>, <<"model">> => <<"claude">>}},
        #{<<"type">> => <<"content_block_start">>, <<"index">> => 0,
          <<"content_block">> => #{<<"type">> => <<"text">>, <<"text">> => <<>>}},
        #{<<"type">> => <<"content_block_delta">>, <<"index">> => 0,
          <<"delta">> => #{<<"type">> => <<"text_delta">>, <<"text">> => <<"half">>}}
    ]),
    {ok, Resp} = beamai_llm_provider_common:finalize_anthropic_stream(Acc),
    ?assertEqual(<<"half">>, beamai_chat_response:content(Resp)),
    ?assertEqual(length_limit, beamai_chat_response:finish_reason(Resp)).

%%====================================================================
%% Helpers
%%====================================================================

openai_stream() ->
    beamai_llm_provider_openai:stream_chat(
      #{api_key => <<"k">>, model => <<"gpt-x">>}, ?REQ, fun(_) -> ok end).

dashscope_stream() ->
    beamai_llm_provider_dashscope:stream_chat(
      #{api_key => <<"k">>, model => <<"qwen-plus">>}, ?REQ, fun(_) -> ok end).

openai_chunks(Kind) ->
    Last = case Kind of
        with_finish -> <<"\"stop\"">>;
        no_finish -> <<"null">>
    end,
    [<<"data: {\"id\":\"c1\",\"model\":\"gpt-x\",\"choices\":[{\"delta\":{\"content\":\"你\"},\"finish_reason\":null}]}\n\n"/utf8>>,
     <<"data: {\"id\":\"c1\",\"model\":\"gpt-x\",\"choices\":[{\"delta\":{\"content\":\"好\"},\"finish_reason\":"/utf8, Last/binary, "}]}\n\n">>].

%% DashScope 原生 SSE：冒号后没有空格，带 id / event 行，CRLF 行尾
dashscope_chunks(LastFinish) ->
    [<<"id:1\r\nevent:result\r\ndata:{\"request_id\":\"r1\",\"output\":{\"choices\":[{\"message\":{\"role\":\"assistant\",\"content\":\"你好\"},\"finish_reason\":\"null\"}]}}\r\n\r\n"/utf8>>,
     <<"id:2\r\nevent:result\r\ndata:{\"request_id\":\"r1\",\"output\":{\"choices\":[{\"message\":{\"role\":\"assistant\",\"content\":\"世界\"},\"finish_reason\":\""/utf8, LastFinish/binary, "\"}]}}\r\n\r\n">>].
