%%%-------------------------------------------------------------------
%%% @doc 借鉴 clj-agent provider 层（请求侧）的回归测试
%%%
%%% - 单次调用选项递到 provider（config ⊕ per-call options）
%%% - configure_request 请求体钩子（同步 / 流式 / FIM / 失败路径）
%%% - OpenAI 兼容 provider 流式缺省带 stream_options.include_usage
%%% - DashScope 原生：enable_thinking / extra_parameters / reasoning_content
%%% - Anthropic 缓存：按断点给 TTL、次序闸、extended-cache-ttl beta 头、cache_tail_skip
%%% - 流式时限透传（first_byte_timeout / stream_timeout）
%%%
%%% 全部经 beamai_llm_fake_backend，不访问网络；断言落在**最终请求体**上。
%%% @end
%%%-------------------------------------------------------------------
-module(beamai_llm_borrow_options_tests).

-include_lib("eunit/include/eunit.hrl").

-define(USER, #{role => user, content => <<"hi">>}).
-define(SYS, #{role => system, content => <<"you are helpful">>}).

fake_backend_test_() ->
    {setup,
     fun() -> beamai_llm_fake_backend:install() end,
     fun(Prev) -> beamai_llm_fake_backend:uninstall(Prev) end,
     fun(_) -> [
        %% 1. 单次选项
        ?_test(per_call_options_reach_openai_body()),
        ?_test(per_call_options_reach_anthropic_body()),
        ?_test(per_call_options_reach_stream_body()),
        ?_test(config_defaults_kept_without_per_call()),
        %% 4. 请求体钩子
        ?_test(hook_arity1_removes_generated_key()),
        ?_test(hook_arity2_sees_stream_ctx()),
        ?_test(hook_can_be_given_per_call()),
        ?_test(hook_non_map_returns_error_without_request()),
        ?_test(hook_crash_returns_error()),
        ?_test(hook_applies_to_deepseek_fim()),
        %% 5. include_usage
        ?_test(stream_options_default_for_openai_compatible()),
        ?_test(stream_options_absent_when_not_streaming()),
        ?_test(stream_options_can_be_disabled_or_overridden()),
        %% 6. DashScope
        ?_test(dashscope_thinking_and_extra_parameters()),
        %% 7. Anthropic 缓存
        ?_test(anthropic_ttl_map_two_tiers()),
        ?_test(anthropic_ttl_order_violation_is_error()),
        ?_test(anthropic_ttl_unknown_key_is_error()),
        ?_test(anthropic_beta_header_only_with_1h()),
        ?_test(anthropic_tail_skip_moves_breakpoint()),
        ?_test(anthropic_tail_skip_too_large_skips_breakpoint()),
        ?_test(anthropic_tail_skip_invalid_is_error()),
        %% 9. 时限透传
        ?_test(stream_timeouts_passed_to_backend())
     ] end}.

%%====================================================================
%% 1. 单次调用选项递到 provider
%%====================================================================

per_call_options_reach_openai_body() ->
    beamai_llm_fake_backend:set_response(openai_body(), []),
    C = beamai_chat_model:create(openai, #{api_key => <<"k">>, temperature => 0.7,
                                           max_tokens => 100}),
    {ok, _} = beamai_chat_model:chat(C, [?USER], #{temperature => 0.1, max_tokens => 77,
                                                   model => <<"gpt-x">>, top_p => 0.5,
                                                   max_retries => 0}),
    B = beamai_llm_fake_backend:last_body(),
    ?assertEqual(0.1, maps:get(<<"temperature">>, B)),
    ?assertEqual(77, maps:get(<<"max_tokens">>, B)),
    ?assertEqual(<<"gpt-x">>, maps:get(<<"model">>, B)),
    ?assertEqual(0.5, maps:get(<<"top_p">>, B)).

per_call_options_reach_anthropic_body() ->
    beamai_llm_fake_backend:set_response(anthropic_body(), []),
    C = beamai_chat_model:create(anthropic, #{api_key => <<"k">>}),
    {ok, _} = beamai_chat_model:chat(C, [?USER], #{temperature => 0.2, max_tokens => 55,
                                                   max_retries => 0}),
    B = beamai_llm_fake_backend:last_body(),
    ?assertEqual(0.2, maps:get(<<"temperature">>, B)),
    ?assertEqual(55, maps:get(<<"max_tokens">>, B)).

per_call_options_reach_stream_body() ->
    beamai_llm_fake_backend:set_stream(openai_stream_chunks(), []),
    C = beamai_chat_model:create(deepseek, #{api_key => <<"k">>}),
    {ok, _} = beamai_chat_model:stream_chat(C, [?USER], fun(_) -> ok end,
                                            #{temperature => 0.3, max_retries => 0}),
    ?assertEqual(0.3, maps:get(<<"temperature">>, beamai_llm_fake_backend:last_body())).

config_defaults_kept_without_per_call() ->
    beamai_llm_fake_backend:set_response(openai_body(), []),
    C = beamai_chat_model:create(openai, #{api_key => <<"k">>, temperature => 0.6}),
    {ok, _} = beamai_chat_model:chat(C, [?USER], #{max_retries => 0}),
    ?assertEqual(0.6, maps:get(<<"temperature">>, beamai_llm_fake_backend:last_body())),
    %% ChatModel / ChatClient 自己的键不进 Config
    Eff = beamai_chat_model:effective_config(C, #{max_retries => 5, context => #{x => 1},
                                                  tools => [], provider => anthropic,
                                                  skip_types => [rate_limit],
                                                  temperature => 0.1}),
    ?assertEqual(openai, maps:get(provider, Eff)),
    ?assertNot(maps:is_key(max_retries, Eff)),
    ?assertNot(maps:is_key(context, Eff)),
    ?assertNot(maps:is_key(skip_types, Eff)),
    ?assertNot(maps:is_key(tools, Eff)),
    ?assertEqual(0.1, maps:get(temperature, Eff)).

%%====================================================================
%% 4. configure_request
%%====================================================================

hook_arity1_removes_generated_key() ->
    beamai_llm_fake_backend:set_response(openai_body(), []),
    Hook = fun(Body) -> maps:remove(<<"temperature">>, Body#{<<"x_extra">> => 1}) end,
    C = beamai_chat_model:create(openai, #{api_key => <<"k">>, configure_request => Hook}),
    {ok, _} = beamai_chat_model:chat(C, [?USER], #{max_retries => 0}),
    B = beamai_llm_fake_backend:last_body(),
    ?assertNot(maps:is_key(<<"temperature">>, B)),
    ?assertEqual(1, maps:get(<<"x_extra">>, B)).

hook_arity2_sees_stream_ctx() ->
    Self = self(),
    Hook = fun(Body, Ctx) -> Self ! {hook_ctx, Ctx, Body}, Body end,
    beamai_llm_fake_backend:set_stream(anthropic_stream_chunks(), []),
    C = beamai_chat_model:create(anthropic, #{api_key => <<"k">>, configure_request => Hook}),
    {ok, _} = beamai_chat_model:stream_chat(C, [?USER], fun(_) -> ok end, #{max_retries => 0}),
    receive
        {hook_ctx, Ctx, Body} ->
            ?assertMatch(#{provider := anthropic, stream := true}, Ctx),
            %% 钩子看到的是完整请求体：stream 已在场
            ?assertEqual(true, maps:get(<<"stream">>, Body))
    after 1000 -> ?assert(false)
    end.

hook_can_be_given_per_call() ->
    beamai_llm_fake_backend:set_response(openai_body(), []),
    C = beamai_chat_model:create(openai, #{api_key => <<"k">>}),
    Hook = fun(Body) -> Body#{<<"seed">> => 42} end,
    {ok, _} = beamai_chat_model:chat(C, [?USER], #{configure_request => Hook, max_retries => 0}),
    ?assertEqual(42, maps:get(<<"seed">>, beamai_llm_fake_backend:last_body())).

hook_non_map_returns_error_without_request() ->
    beamai_llm_fake_backend:set_response(openai_body(), []),
    beamai_llm_fake_backend:reset_last(),
    C = beamai_chat_model:create(openai, #{api_key => <<"k">>,
                                           configure_request => fun(_) -> oops end}),
    {error, Reason} = beamai_chat_model:chat(C, [?USER]),
    ?assertMatch({request_hook_failed, #{returned := oops}}, Reason),
    ?assertEqual(undefined, beamai_llm_fake_backend:last_body()),
    E = beamai_llm_error:from_reason(Reason),
    ?assertEqual(client_error, beamai_llm_error:type(E)),
    ?assertNot(beamai_llm_error:retryable(E)).

hook_crash_returns_error() ->
    C = beamai_chat_model:create(openai, #{api_key => <<"k">>,
                                           configure_request => fun(_) -> error(boom) end}),
    ?assertMatch({error, {request_hook_failed, #{class := error, reason := boom}}},
                 beamai_chat_model:stream_chat(C, [?USER], fun(_) -> ok end)).

hook_applies_to_deepseek_fim() ->
    beamai_llm_fake_backend:set_response(
      #{<<"id">> => <<"c1">>, <<"model">> => <<"deepseek-chat">>,
        <<"choices">> => [#{<<"index">> => 0, <<"text">> => <<"x">>,
                            <<"finish_reason">> => <<"stop">>}]}, []),
    Config = #{api_key => <<"k">>, configure_request => fun(B) -> B#{<<"echo">> => true} end},
    {ok, _} = beamai_llm_provider_deepseek:fim(Config, #{prompt => <<"def f(">>}),
    ?assertEqual(true, maps:get(<<"echo">>, beamai_llm_fake_backend:last_body())),
    %% 流式 FIM：请求是普通 map（以前 put_option 对它直接 function_clause）
    beamai_llm_fake_backend:set_stream(
      [<<"data: {\"id\":\"c1\",\"choices\":[{\"index\":0,\"text\":\"ab\",\"finish_reason\":\"stop\"}]}\n">>,
       <<"data: [DONE]\n">>], []),
    {ok, Resp} = beamai_llm_provider_deepseek:stream_fim(Config, #{prompt => <<"p">>},
                                                         fun(_) -> ok end),
    ?assertEqual(<<"ab">>, beamai_chat_response:content(Resp)),
    B = beamai_llm_fake_backend:last_body(),
    ?assertEqual(true, maps:get(<<"echo">>, B)),
    ?assertEqual(#{<<"include_usage">> => true}, maps:get(<<"stream_options">>, B)).

%%====================================================================
%% 5. stream_options.include_usage
%%====================================================================

stream_options_default_for_openai_compatible() ->
    lists:foreach(fun(P) ->
        beamai_llm_fake_backend:set_stream(openai_stream_chunks(), []),
        C = beamai_chat_model:create(P, #{api_key => <<"k">>}),
        {ok, _} = beamai_chat_model:stream_chat(C, [?USER], fun(_) -> ok end,
                                                #{max_retries => 0}),
        ?assertEqual({P, #{<<"include_usage">> => true}},
                     {P, maps:get(<<"stream_options">>, beamai_llm_fake_backend:last_body(),
                                  missing)})
    end, [openai, deepseek, moonshot, openrouter, siliconflow, xai, zhipu]).

stream_options_absent_when_not_streaming() ->
    beamai_llm_fake_backend:set_response(openai_body(), []),
    C = beamai_chat_model:create(deepseek, #{api_key => <<"k">>}),
    {ok, _} = beamai_chat_model:chat(C, [?USER], #{max_retries => 0}),
    ?assertNot(maps:is_key(<<"stream_options">>, beamai_llm_fake_backend:last_body())).

stream_options_can_be_disabled_or_overridden() ->
    Body = #{},
    Opts = #{stream => true},
    ?assertEqual(Body, beamai_llm_provider_common:maybe_add_stream_options(
                         Body, #{stream_include_usage => false}, Opts)),
    ?assertEqual(Body, beamai_llm_provider_common:maybe_add_stream_options(
                         Body, #{stream_options => #{}}, Opts)),
    ?assertEqual(#{<<"stream_options">> => #{<<"include_usage">> => false}},
                 beamai_llm_provider_common:maybe_add_stream_options(
                   Body, #{stream_options => #{<<"include_usage">> => false}}, Opts)).

%%====================================================================
%% 6. DashScope 原生
%%====================================================================

dashscope_thinking_and_extra_parameters() ->
    Req = beamai_chat_request:new([?USER]),
    P = fun(Config) ->
        maps:get(<<"parameters">>, beamai_llm_provider_dashscope:body(Config, Req))
    end,
    %% 没给思考键：不写
    ?assertNot(maps:is_key(<<"enable_thinking">>, P(#{}))),
    ?assertEqual(true, maps:get(<<"enable_thinking">>, P(#{thinking => enabled}))),
    ?assertEqual(false, maps:get(<<"enable_thinking">>, P(#{thinking => #{type => disabled}}))),
    %% 显式 enable_thinking 压过 thinking
    ?assertEqual(false, maps:get(<<"enable_thinking">>,
                                 P(#{thinking => enabled, enable_thinking => false}))),
    %% extra_parameters 最后并入，可覆盖库生成的键
    Params = P(#{extra_parameters => #{thinking_budget => 512, <<"temperature">> => 0.0}}),
    ?assertEqual(512, maps:get(<<"thinking_budget">>, Params)),
    ?assertEqual(0.0, maps:get(<<"temperature">>, Params)).

%%====================================================================
%% 7. Anthropic 缓存
%%====================================================================

anthropic_ttl_map_two_tiers() ->
    beamai_llm_fake_backend:set_response(anthropic_body(), []),
    C = beamai_chat_model:create(anthropic, #{
          api_key => <<"k">>,
          cache_control => #{strategy => full,
                             ttl => #{system => <<"1h">>, conversation => <<"5m">>}}}),
    {ok, _} = beamai_chat_model:chat(C, [?SYS, ?USER], #{max_retries => 0}),
    B = beamai_llm_fake_backend:last_body(),
    [SysBlock] = maps:get(<<"system">>, B),
    ?assertEqual(#{<<"type">> => <<"ephemeral">>, <<"ttl">> => <<"1h">>},
                 maps:get(<<"cache_control">>, SysBlock)),
    [#{<<"content">> := [Block]}] = maps:get(<<"messages">>, B),
    ?assertEqual(#{<<"type">> => <<"ephemeral">>, <<"ttl">> => <<"5m">>},
                 maps:get(<<"cache_control">>, Block)).

anthropic_ttl_order_violation_is_error() ->
    beamai_llm_fake_backend:set_response(anthropic_body(), []),
    beamai_llm_fake_backend:reset_last(),
    C = beamai_chat_model:create(anthropic, #{
          api_key => <<"k">>,
          cache_control => #{strategy => full,
                             ttl => #{system => <<"5m">>, conversation => <<"1h">>}}}),
    {error, Reason} = beamai_chat_model:chat(C, [?SYS, ?USER]),
    ?assertMatch({invalid_request, #{reason := invalid_cache_ttl}}, Reason),
    ?assertEqual(undefined, beamai_llm_fake_backend:last_body()),
    ?assertEqual(client_error, beamai_llm_error:type(beamai_llm_error:from_reason(Reason))),
    %% 断点不在场就不参与次序校验：没有 system 时 conversation 1h 合法
    {ok, _} = beamai_chat_model:chat(C, [?USER], #{max_retries => 0}).

anthropic_ttl_unknown_key_is_error() ->
    C = beamai_chat_model:create(anthropic, #{
          api_key => <<"k">>,
          cache_control => #{strategy => system_only, ttl => #{sytem => <<"1h">>}}}),
    ?assertMatch({error, {invalid_request, #{reason := invalid_cache_ttl,
                                             unknown_keys := [sytem]}}},
                 beamai_chat_model:chat(C, [?SYS, ?USER])).

anthropic_beta_header_only_with_1h() ->
    Beta = fun(Config) ->
        proplists:get_value(<<"anthropic-beta">>,
                            beamai_llm_provider_anthropic:headers(Config, undefined))
    end,
    ?assertEqual(<<"extended-cache-ttl-2025-04-11">>,
                 Beta(#{api_key => <<"k">>,
                        cache_control => #{strategy => system_only, ttl => <<"1h">>}})),
    ?assertEqual(<<"extended-cache-ttl-2025-04-11">>,
                 Beta(#{api_key => <<"k">>,
                        cache_control => #{strategy => full, ttl => #{system => <<"1h">>}}})),
    ?assertEqual(undefined, Beta(#{api_key => <<"k">>,
                                   cache_control => #{strategy => full, ttl => <<"5m">>}})),
    ?assertEqual(undefined, Beta(#{api_key => <<"k">>, cache_control => system_only})),
    %% 1h 打在策略不用的断点上：不带
    ?assertEqual(undefined, Beta(#{api_key => <<"k">>,
                                   cache_control => #{strategy => system_only,
                                                      ttl => #{tools => <<"1h">>}}})).

anthropic_tail_skip_moves_breakpoint() ->
    Msgs = [#{role => user, content => <<"a">>}, #{role => assistant, content => <<"b">>},
            #{role => user, content => <<"c">>}],
    Body = beamai_llm_provider_anthropic:build_request_body(
             #{cache_control => conversation, cache_tail_skip => 1},
             beamai_chat_request:new(Msgs)),
    [M1, M2, M3] = maps:get(<<"messages">>, Body),
    ?assertMatch(#{<<"content">> := <<"a">>}, M1),
    ?assertMatch(#{<<"content">> := [#{<<"cache_control">> := _}]}, M2),
    %% 最后一条（每次都变的尾巴）不打
    ?assertMatch(#{<<"content">> := <<"c">>}, M3).

anthropic_tail_skip_too_large_skips_breakpoint() ->
    Body = beamai_llm_provider_anthropic:build_request_body(
             #{cache_control => conversation, cache_tail_skip => 5},
             beamai_chat_request:new([?USER])),
    %% 条数不够：不回落到最后一条
    ?assertMatch([#{<<"content">> := <<"hi">>}], maps:get(<<"messages">>, Body)).

anthropic_tail_skip_invalid_is_error() ->
    C = beamai_chat_model:create(anthropic, #{api_key => <<"k">>,
                                              cache_control => conversation}),
    ?assertMatch({error, {invalid_request, #{reason := invalid_cache_tail_skip}}},
                 beamai_chat_model:chat(C, [?USER], #{cache_tail_skip => -1})).

%%====================================================================
%% 9. 流式时限透传
%%====================================================================

stream_timeouts_passed_to_backend() ->
    beamai_llm_fake_backend:set_stream(openai_stream_chunks(), []),
    C = beamai_chat_model:create(openai, #{api_key => <<"k">>, first_byte_timeout => 1234,
                                           stream_timeout => 99000}),
    {ok, _} = beamai_chat_model:stream_chat(C, [?USER], fun(_) -> ok end, #{max_retries => 0}),
    Opts = beamai_llm_fake_backend:last_opts(),
    ?assertEqual(1234, maps:get(first_byte_timeout, Opts)),
    ?assertEqual(99000, maps:get(stream_timeout, Opts)),
    %% 没配就不传（gun 后端按「不限」处理）
    C2 = beamai_chat_model:create(openai, #{api_key => <<"k">>}),
    {ok, _} = beamai_chat_model:stream_chat(C2, [?USER], fun(_) -> ok end, #{max_retries => 0}),
    ?assertNot(maps:is_key(first_byte_timeout, beamai_llm_fake_backend:last_opts())).

%%====================================================================
%% DashScope 思考内容解析（不需要后端）
%%====================================================================

dashscope_sync_reasoning_parsed_test() ->
    Raw = #{<<"request_id">> => <<"r1">>,
            <<"output">> => #{<<"choices">> => [#{
                <<"message">> => #{<<"role">> => <<"assistant">>, <<"content">> => <<"15">>,
                                   <<"reasoning_content">> => <<"7+8">>},
                <<"finish_reason">> => <<"stop">>}]},
            <<"usage">> => #{<<"input_tokens">> => 1, <<"output_tokens">> => 2}},
    {ok, Resp} = beamai_llm_response_parser:from_dashscope(Raw),
    ?assertEqual(<<"7+8">>, beamai_chat_response:reasoning_content(Resp)),
    ?assertEqual(<<"15">>, beamai_chat_response:content(Resp)),
    %% 空串按没有
    Raw2 = Raw#{<<"output">> => #{<<"choices">> => [#{
                <<"message">> => #{<<"content">> => <<"x">>, <<"reasoning_content">> => <<>>},
                <<"finish_reason">> => <<"stop">>}]}},
    {ok, Resp2} = beamai_llm_response_parser:from_dashscope(Raw2),
    ?assertEqual(null, beamai_chat_response:reasoning_content(Resp2)).

dashscope_stream_reasoning_accumulated_test() ->
    Acc0 = beamai_llm_http_client:init_stream_acc(),
    Accum = beamai_llm_provider_dashscope:stream_accumulator(#{}),
    Final = beamai_llm_provider_dashscope:stream_finalizer(#{}),
    Ev = fun(Content, RC, FR) ->
        #{<<"request_id">> => <<"r">>,
          <<"output">> => #{<<"choices">> => [#{
              <<"message">> => #{<<"role">> => <<"assistant">>, <<"content">> => Content,
                                 <<"reasoning_content">> => RC},
              <<"finish_reason">> => FR}]}}
    end,
    Events = [Ev(<<>>, <<"想一"/utf8>>, <<"null">>), Ev(<<>>, <<"想"/utf8>>, <<"null">>),
              Ev(<<"15">>, <<>>, <<"stop">>)],
    Acc = lists:foldl(Accum, Acc0, Events),
    {ok, Resp} = Final(Acc),
    ?assertEqual(<<"15">>, beamai_chat_response:content(Resp)),
    ?assertEqual(<<"想一想"/utf8>>, beamai_chat_response:reasoning_content(Resp)).

%%====================================================================
%% fixtures
%%====================================================================

openai_body() ->
    #{<<"id">> => <<"chatcmpl-1">>, <<"model">> => <<"gpt-4o">>,
      <<"object">> => <<"chat.completion">>,
      <<"choices">> => [#{<<"index">> => 0,
                          <<"message">> => #{<<"role">> => <<"assistant">>,
                                             <<"content">> => <<"hi there">>},
                          <<"finish_reason">> => <<"stop">>}],
      <<"usage">> => #{<<"prompt_tokens">> => 2, <<"completion_tokens">> => 2,
                       <<"total_tokens">> => 4}}.

anthropic_body() ->
    #{<<"id">> => <<"msg_1">>, <<"model">> => <<"claude-sonnet-4-5">>,
      <<"type">> => <<"message">>, <<"role">> => <<"assistant">>,
      <<"content">> => [#{<<"type">> => <<"text">>, <<"text">> => <<"hi there">>}],
      <<"stop_reason">> => <<"end_turn">>,
      <<"usage">> => #{<<"input_tokens">> => 2, <<"output_tokens">> => 2}}.

openai_stream_chunks() ->
    [<<"data: {\"id\":\"c1\",\"model\":\"m\",\"choices\":[{\"index\":0,\"delta\":{\"content\":\"ok\"}}]}\n">>,
     <<"data: {\"id\":\"c1\",\"model\":\"m\",\"choices\":[{\"index\":0,\"delta\":{},\"finish_reason\":\"stop\"}]}\n">>,
     <<"data: [DONE]\n">>].

anthropic_stream_chunks() ->
    [<<"data: {\"type\":\"message_start\",\"message\":{\"id\":\"msg_1\",\"model\":\"claude\",\"usage\":{\"input_tokens\":2}}}\n">>,
     <<"data: {\"type\":\"content_block_start\",\"index\":0,\"content_block\":{\"type\":\"text\",\"text\":\"\"}}\n">>,
     <<"data: {\"type\":\"content_block_delta\",\"index\":0,\"delta\":{\"type\":\"text_delta\",\"text\":\"hi\"}}\n">>,
     <<"data: {\"type\":\"message_delta\",\"delta\":{\"stop_reason\":\"end_turn\"},\"usage\":{\"output_tokens\":1}}\n">>].
