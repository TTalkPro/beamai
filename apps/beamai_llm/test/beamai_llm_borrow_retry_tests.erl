%%%-------------------------------------------------------------------
%%% @doc 借鉴 clj-agent provider 层（错误 / 重试侧）的回归测试
%%%
%%% - 错误细分：quota_exhausted / context_overflow（厂商业务码表 + 文案收紧）
%%% - 重试判据可配：skip_types / retryable（chat、流式建链、embedding、rerank 共用）
%%% - 空补全独立预算：empty_retries / empty_exhausted
%%%
%%% 本模块同时充当 embedding / rerank 的假 provider（经 {custom, ?MODULE} 接入）。
%%% @end
%%%-------------------------------------------------------------------
-module(beamai_llm_borrow_retry_tests).

-include_lib("eunit/include/eunit.hrl").

%% 假 provider 回调（embedding + rerank）
-export([name/0, default_config/0, validate_config/1]).
-export([embed/2, max_batch_size/0, supports_dimensions/0]).
-export([rerank/2, max_documents/0]).

-define(MSGS, [#{role => user, content => <<"hi">>}]).

%%====================================================================
%% 3. 错误细分
%%====================================================================

type_of(Reason) -> type_of(Reason, undefined).
type_of(Reason, Provider) ->
    beamai_llm_error:type(beamai_llm_error:from_reason(Reason, Provider)).

openai_insufficient_quota_429_is_quota_test() ->
    Body = <<"{\"error\":{\"message\":\"You exceeded your current quota\","
             "\"type\":\"insufficient_quota\",\"code\":\"insufficient_quota\"}}">>,
    E = beamai_llm_error:from_reason({http_error, 429, Body}, openai),
    ?assertEqual(quota_exhausted, beamai_llm_error:type(E)),
    ?assertNot(beamai_llm_error:retryable(E)),
    ?assertEqual(<<"insufficient_quota">>, beamai_llm_error:code(E)),
    ?assertEqual(<<"You exceeded your current quota">>, beamai_llm_error:message(E)),
    ?assert(beamai_llm_error:is_quota_exhausted({http_error, 429, Body})).

minimax_token_plan_429_is_quota_test() ->
    %% MiniMax 欠费：429 + rate_limit_error，只有文案说明是额度用完
    Body = <<"{\"type\":\"error\",\"error\":{\"type\":\"rate_limit_error\","
             "\"message\":\"Token Plan 用量上限 (2067)\"}}"/utf8>>,
    E = beamai_llm_error:from_reason({http_error, 429, Body, #{retry_after_ms => 1000}},
                                     anthropic),
    ?assertEqual(quota_exhausted, beamai_llm_error:type(E)),
    ?assertNot(beamai_llm_error:retryable(E)).

plain_429_stays_rate_limit_test() ->
    ?assertEqual(rate_limit, type_of({http_error, 429, <<"busy">>})),
    Body = <<"{\"error\":{\"type\":\"rate_limit_error\",\"message\":\"slow down\"}}">>,
    E = beamai_llm_error:from_reason({http_error, 429, Body, #{retry_after_ms => 5000}}),
    ?assertEqual(rate_limit, beamai_llm_error:type(E)),
    ?assert(beamai_llm_error:retryable(E)),
    ?assertEqual(5000, beamai_llm_error:retry_after_ms(E)).

per_minute_quota_wording_stays_rate_limit_test() ->
    %% Gemini 风格：每分钟配额超限也叫「quota exceeded」——那是真限流
    Body = <<"{\"error\":{\"code\":429,\"message\":\"Quota exceeded for metric: "
             "requests per minute\",\"status\":\"RESOURCE_EXHAUSTED\"}}">>,
    ?assertEqual(rate_limit, type_of({http_error, 429, Body})).

context_overflow_by_code_and_text_test() ->
    B1 = <<"{\"error\":{\"code\":\"context_length_exceeded\",\"message\":\"too long\"}}">>,
    E1 = beamai_llm_error:from_reason({http_error, 400, B1}, deepseek),
    ?assertEqual(context_overflow, beamai_llm_error:type(E1)),
    ?assertNot(beamai_llm_error:retryable(E1)),
    B2 = <<"{\"type\":\"error\",\"error\":{\"type\":\"invalid_request_error\","
           "\"message\":\"prompt is too long: 210000 tokens > 200000 maximum\"}}">>,
    ?assertEqual(context_overflow, type_of({http_error, 400, B2}, anthropic)),
    ?assert(beamai_llm_error:is_context_overflow({http_error, 400, B2})),
    %% 普通参数错不受影响
    ?assertEqual(client_error, type_of({http_error, 400, <<"{\"error\":\"bad param\"}">>})).

anthropic_billing_and_402_are_quota_test() ->
    B = <<"{\"type\":\"error\",\"error\":{\"type\":\"billing_error\",\"message\":\"x\"}}">>,
    ?assertEqual(quota_exhausted, type_of({http_error, 400, B}, anthropic)),
    %% 专属行只认自家
    ?assertEqual(client_error, type_of({http_error, 400, B}, openai)),
    ?assertEqual(quota_exhausted, type_of({http_error, 402, <<>>})).

zhipu_codes_test() ->
    B1309 = <<"{\"error\":{\"code\":\"1309\",\"message\":\"token expired\"}}">>,
    ?assertEqual(quota_exhausted, type_of({http_error, 429, B1309}, zhipu)),
    %% 未知 provider 只查通用行
    ?assertEqual(rate_limit, type_of({http_error, 429, B1309})),
    B1302 = <<"{\"error\":{\"code\":\"1302\",\"message\":\"x\"}}">>,
    ?assertEqual(rate_limit, type_of({http_error, 400, B1302}, zhipu)),
    %% 中文欠费文案（强特征词）不靠 provider 也能认出
    BZh = <<"{\"error\":{\"code\":\"1113\",\"message\":\"您的账户已欠费，请充值后重试\"}}"/utf8>>,
    ?assertEqual(quota_exhausted, type_of({http_error, 429, BZh})).

dashscope_codes_test() ->
    B = <<"{\"code\":\"Arrearage\",\"message\":\"Access denied, please make sure your "
          "account is in good standing.\",\"request_id\":\"r\"}">>,
    ?assertEqual(quota_exhausted, type_of({http_error, 400, B}, dashscope)),
    T = <<"{\"code\":\"Throttling.RateQuota\",\"message\":\"Requests rate limit exceeded\"}">>,
    ?assertEqual(rate_limit, type_of({http_error, 400, T}, dashscope)),
    %% from_dashscope 的 api_error 是 atom 键
    ?assertEqual(quota_exhausted,
                 type_of({api_error, #{code => <<"Arrearage">>, message => <<"x">>}}, dashscope)).

stream_error_event_refined_test() ->
    %% OpenAI 兼容流内错误帧（finalize 后为 {api_error, ErrorObj}）
    ?assertEqual(quota_exhausted,
                 type_of({api_error, #{<<"code">> => <<"insufficient_quota">>,
                                       <<"message">> => <<"quota">>}})),
    ?assertEqual(context_overflow,
                 type_of({api_error, #{<<"message">> => <<"maximum context length is 8192">>}})),
    %% 认不出的 api_error 维持原样
    ?assertEqual(api_error, type_of({api_error, #{<<"message">> => <<"bad model">>}})).

auth_not_refined_by_text_test() ->
    ?assertEqual(auth, type_of({http_error, 401, <<"{\"error\":{\"message\":\"billing\"}}">>})).

weak_quota_text_only_from_server_error_test() ->
    B = <<"{\"error\":{\"message\":\"payment required for this model\"}}">>,
    ?assertEqual(quota_exhausted, type_of({http_error, 500, B})),
    ?assertEqual(rate_limit, type_of({http_error, 429, B})).

classify_body_test() ->
    ?assertEqual(quota_exhausted,
                 beamai_llm_error:classify_body(openai, #{<<"error">> => <<"insufficient_quota">>})),
    ?assertEqual(quota_exhausted,
                 beamai_llm_error:classify_body(minimax, #{<<"base_resp">> =>
                                                               #{<<"status_code">> => 1039}})),
    ?assertEqual(undefined, beamai_llm_error:classify_body(openai, <<"not json">>)).

new_reason_shapes_classified_test() ->
    E1 = beamai_llm_error:from_reason({request_failed, first_byte_timeout}),
    ?assertEqual(timeout, beamai_llm_error:type(E1)),
    ?assert(beamai_llm_error:retryable(E1)),
    E2 = beamai_llm_error:from_reason({empty_completion, #{attempts => 2}}),
    ?assertEqual(empty_completion, beamai_llm_error:type(E2)),
    ?assertNot(beamai_llm_error:retryable(E2)),
    E3 = beamai_llm_error:from_reason({invalid_request, #{message => <<"bad ttl">>}}),
    ?assertEqual({client_error, <<"bad ttl">>},
                 {beamai_llm_error:type(E3), beamai_llm_error:message(E3)}).

chat_does_not_retry_quota_429_test() ->
    Body = <<"{\"error\":{\"code\":\"insufficient_quota\",\"message\":\"x\"}}">>,
    {C, Attempts} = flaky(99, #{error => {http_error, 429, Body}}),
    ?assertMatch({error, {http_error, 429, _}}, beamai_chat_model:chat(C, ?MSGS)),
    ?assertEqual(1, Attempts()).

%%====================================================================
%% 2. 重试判据可配
%%====================================================================

skip_types_stops_rate_limit_retry_test() ->
    {C, Attempts} = flaky(99, #{error => {http_error, 429, <<"busy">>}}),
    ?assertMatch({error, _}, beamai_chat_model:chat(C, ?MSGS, #{skip_types => [rate_limit]})),
    ?assertEqual(1, Attempts()),
    %% 不配：照旧重试
    {C2, Attempts2} = flaky(1, #{error => {http_error, 429, <<"busy">>}}),
    ?assertMatch({ok, _}, beamai_chat_model:chat(C2, ?MSGS)),
    ?assertEqual(2, Attempts2()).

skip_types_from_config_test() ->
    {C, Attempts} = flaky(99, #{skip_types => [server_error]}),
    ?assertMatch({error, {http_error, 503, _}}, beamai_chat_model:chat(C, ?MSGS)),
    ?assertEqual(1, Attempts()).

retryable_fun_overrides_default_test() ->
    %% 400 缺省不重试；回调说重试就重试
    {C, Attempts} = flaky(1, #{error => {http_error, 400, <<"flaky gateway">>}}),
    Self = self(),
    Fun = fun(E) -> Self ! {seen, beamai_llm_error:type(E)}, true end,
    ?assertMatch({ok, _}, beamai_chat_model:chat(C, ?MSGS, #{retryable => Fun})),
    ?assertEqual(2, Attempts()),
    receive {seen, T} -> ?assertEqual(client_error, T) after 1000 -> ?assert(false) end.

retryable_fun_can_veto_test() ->
    {C, Attempts} = flaky(99, #{}),
    ?assertMatch({error, _}, beamai_chat_model:chat(C, ?MSGS,
                                                    #{retryable => fun(_) -> false end})),
    ?assertEqual(1, Attempts()).

retryable_fun_crash_means_no_retry_test() ->
    {C, Attempts} = flaky(99, #{}),
    ?assertMatch({error, _}, beamai_chat_model:chat(C, ?MSGS,
                                                    #{retryable => fun(_) -> error(boom) end})),
    ?assertEqual(1, Attempts()).

skip_types_win_over_retryable_test() ->
    {C, Attempts} = flaky(99, #{}),
    ?assertMatch({error, _}, beamai_chat_model:chat(C, ?MSGS,
                                                    #{skip_types => [server_error],
                                                      retryable => fun(_) -> true end})),
    ?assertEqual(1, Attempts()).

stream_setup_shares_predicate_test() ->
    {C, Attempts} = flaky(99, #{error => {http_error, 429, <<"busy">>}}),
    ?assertMatch({error, _}, beamai_chat_model:stream_chat(C, ?MSGS, fun(_) -> ok end,
                                                           #{skip_types => [rate_limit]})),
    ?assertEqual(1, Attempts()).

retry_error_uses_provider_for_codes_test() ->
    B = <<"{\"error\":{\"code\":\"1309\",\"message\":\"x\"}}">>,
    ?assertNot(beamai_llm_retry:retry_error({http_error, 429, B}, #{provider => zhipu})),
    ?assert(beamai_llm_retry:retry_error({http_error, 429, B}, #{})),
    %% opts/2 从 Config 带上 provider 与新判据
    O = beamai_llm_retry:opts(#{provider => zhipu, skip_types => [timeout]}, #{}),
    ?assertMatch(#{provider := zhipu, skip_types := [timeout]}, O),
    ?assertNot(maps:is_key(retryable, O)).

embedding_shares_predicate_test() ->
    Ctr = counters:new(1, []),
    Config = beamai_embedding:create({custom, ?MODULE}, #{attempts => Ctr, retry_delay => 1}),
    ?assertMatch({error, {http_error, 503, _}},
                 beamai_embedding:embed(Config, <<"x">>, #{skip_types => [server_error]})),
    ?assertEqual(1, counters:get(Ctr, 1)),
    ?assertMatch({error, _}, beamai_embedding:embed(Config, <<"x">>, #{max_retries => 2})),
    ?assertEqual(4, counters:get(Ctr, 1)).

rerank_shares_predicate_test() ->
    Ctr = counters:new(1, []),
    Config = beamai_rerank:create({custom, ?MODULE}, #{attempts => Ctr, retry_delay => 1}),
    ?assertMatch({error, _}, beamai_rerank:rerank(Config, <<"q">>, [<<"a">>],
                                                  #{retryable => fun(_) -> false end})),
    ?assertEqual(1, counters:get(Ctr, 1)).

%%====================================================================
%% 8. 空补全
%%====================================================================

empty_not_retried_by_default_test() ->
    {C, Attempts} = flaky(0, #{empty_n => 1}),
    {ok, Resp} = beamai_chat_model:chat(C, ?MSGS),
    ?assertEqual(null, maps:get(content, Resp)),
    ?assertEqual(1, Attempts()).

empty_retried_once_with_budget_test() ->
    {C, Attempts} = flaky(0, #{empty_n => 1}),
    Self = self(),
    OnRetry = fun(S) -> Self ! {retry, maps:get(kind, S)} end,
    ?assertMatch({ok, #{content := <<"ok">>}},
                 beamai_chat_model:chat(C, ?MSGS, #{empty_retries => 1, on_retry => OnRetry})),
    ?assertEqual(2, Attempts()),
    receive {retry, K} -> ?assertEqual(empty_completion, K) after 1000 -> ?assert(false) end.

empty_budget_independent_of_max_retries_test() ->
    %% max_retries => 0 也照样补打空补全；一次 503 + 一次空补全各走各的预算
    {C, Attempts} = flaky(0, #{empty_n => 1}),
    ?assertMatch({ok, #{content := <<"ok">>}},
                 beamai_chat_model:chat(C, ?MSGS, #{empty_retries => 1, max_retries => 0})),
    ?assertEqual(2, Attempts()),
    {C2, Attempts2} = flaky(1, #{empty_n => 2}),
    ?assertMatch({ok, #{content := <<"ok">>}},
                 beamai_chat_model:chat(C2, ?MSGS, #{empty_retries => 1, max_retries => 1})),
    ?assertEqual(3, Attempts2()).

empty_exhausted_return_or_error_test() ->
    {C, Attempts} = flaky(0, #{empty_n => 99}),
    ?assertMatch({ok, #{content := null}},
                 beamai_chat_model:chat(C, ?MSGS, #{empty_retries => 1})),
    ?assertEqual(2, Attempts()),
    {C2, _} = flaky(0, #{empty_n => 99}),
    {error, Reason} = beamai_chat_model:chat(C2, ?MSGS, #{empty_retries => 1,
                                                          empty_exhausted => error}),
    ?assertMatch({empty_completion, #{attempts := 2, response := #{content := null}}}, Reason),
    ?assertEqual(empty_completion, beamai_llm_error:type(beamai_llm_error:from_reason(Reason))).

empty_retry_in_stream_test() ->
    {C, Attempts} = flaky(0, #{empty_n => 1}),
    ?assertMatch({ok, #{content := <<"ok">>}},
                 beamai_chat_model:stream_chat(C, ?MSGS, fun(_) -> ok end,
                                               #{empty_retries => 1})),
    ?assertEqual(2, Attempts()).

is_empty_completion_test() ->
    E = fun beamai_llm_retry:is_empty_completion/1,
    ?assert(E(#{content => null, tool_calls => []})),
    ?assert(E(#{content => <<"  \n">>, tool_calls => [], finish_reason => complete})),
    ?assertNot(E(#{content => <<"x">>})),
    ?assertNot(E(#{content => null, tool_calls => [#{id => <<"1">>}]})),
    ?assertNot(E(#{content => null, metadata => #{reasoning_content => <<"thinking">>}})),
    ?assertNot(E(#{content => null, content_blocks => [#{type => thinking,
                                                          thinking => <<"t">>,
                                                          signature => <<>>}]})),
    %% 厂商结论不算空
    ?assertNot(E(#{content => null, finish_reason => content_filtered})),
    ?assertNot(E(#{content => null, finish_reason => length_limit})),
    ?assertNot(E(not_a_map)).

%%====================================================================
%% 辅助
%%====================================================================

%% FailN 次失败（默认 503）后成功；retry_delay 压到 1ms
flaky(FailN, Extra) ->
    Ctr = counters:new(1, []),
    Config = beamai_chat_model:create({custom, beamai_flaky_provider},
                                      maps:merge(#{attempts => Ctr, fail_n => FailN,
                                                   retry_delay => 1}, Extra)),
    {Config, fun() -> counters:get(Ctr, 1) end}.

%% 假 provider：每次调用记一次，一律 503
name() -> <<"Borrow fake">>.
default_config() -> #{}.
validate_config(_) -> ok.
max_batch_size() -> 16.
supports_dimensions() -> false.
max_documents() -> 100.

embed(#{attempts := Ctr}, _Request) ->
    counters:add(Ctr, 1, 1),
    {error, {http_error, 503, <<"busy">>}}.

rerank(#{attempts := Ctr}, _Request) ->
    counters:add(Ctr, 1, 1),
    {error, {http_error, 503, <<"busy">>}}.
