-module(beamai_chat_model).

%% @doc Chat Completion Service
%%
%% Provides LLM chat completion with:
%% - Multi-provider routing (openai, openai_responses, anthropic, zhipu, ollama,
%%   deepseek, dashscope, xai, moonshot/kimi, openrouter, siliconflow)
%% - Request building (messages, tools, tool_choice, stream)
%% - Retry with backoff (see 重试 below)
%% - Streaming support with token callbacks
%%
%% 重试：`chat/3` 内建按错误分类的退避重试（与 beamai_embedding / beamai_rerank
%% 同一套 beamai_llm_retry）。它位于**整个 filter 栈之下**——filter 看到的是「一次
%% 逻辑调用」，重试重入碰不到任何 filter，`around_chat` 上的记忆/记账因此每轮只跑
%% 一次。参数三级取值：单次 Opts > provider Config > 框架默认，`max_retries => 0`
%% 即关闭。
%%
%% 流式（`stream_chat/4`）只在第一个流式事件交给回调之前重试：token 已经投递给
%% sink 后重跑会让下游看到重复内容；需要容错请在 turn 层重跑整轮。
%%
%% 单次调用选项递到 provider：Opts 里的模型参数（temperature / max_tokens / top_p /
%% model / thinking / provider 私有参数…）**盖在 Config 上**再交给 provider——
%% provider 只读 Config 取这些值，以前单次给的会被静默丢掉（对照 clj-agent
%% 1a24bdf「config ⊕ per-call options」）。ChatModel / ChatClient 自己消费的键
%% （重试、回调、tools / tool_choice / stream / context 等，见 ?NON_WIRE_OPTS）不并入。

-behaviour(beamai_chat_behaviour).

-include_lib("beamai_core/include/beamai_common.hrl").

%% Config API
-export([create/2]).

%% Provider Registry API
-export([chat_provider_modules/0]).

%% Chat API
-export([chat/2, chat/3]).
-export([stream_chat/3, stream_chat/4]).

%% Types
-export_type([config/0, provider/0]).

-export([effective_config/2]).

-ifdef(TEST).
-export([is_retryable/1, compute_delay/3]).
-endif.

%% ChatModel 层自己消费的选项：重试是 ChatModel 的职责，不属于 provider 请求参数
-define(MODEL_LEVEL_OPTS, [max_retries, retry_delay, on_retry, callback_meta,
                           on_llm_new_token, skip_types, retryable, empty_retries,
                           empty_exhausted]).

%% 不并入 Config 的单次选项：ChatModel 自己的（上面那些）+ 请求本身已经带着的
%% （tools / tool_choice / stream，provider 从 ChatRequest 读）+ ChatClient 层的
%% （context / system_prompts / on_raw_event）+ 路由身份（provider / module）
-define(NON_WIRE_OPTS, ?MODEL_LEVEL_OPTS ++
            [tools, tool_choice, stream, context, system_prompts, on_raw_event,
             provider, module, '__llm_config__']).

-type provider() :: openai | openai_responses | anthropic | ollama | zhipu | dashscope |
                    deepseek | xai | moonshot | kimi | openrouter | siliconflow |
                    mock | {custom, module()}.
-type config() :: #{
    provider := provider(),
    module := module(),
    '__llm_config__' := true,
    atom() => term()
}.

%%====================================================================
%% Config API
%%====================================================================

%% @doc Create a chat completion config for a given provider.
%%
%% Example:
%%   Config = beamai_chat_model:create(anthropic, #{
%%       model => <<"claude-sonnet-4-20250514">>,
%%       api_key => <<"sk-...">>
%%   })
-spec create(provider(), map()) -> config().
create(Provider, Opts) ->
    Module = provider_module(Provider),
    DefaultConfig = Module:default_config(),
    BaseConfig = #{
        provider => Provider,
        module => ?MODULE,
        '__llm_config__' => true
    },
    maps:merge(maps:merge(DefaultConfig, BaseConfig), Opts).

%% @doc Return modules for built-in, non-experimental chat providers.
%%
%% The contract harness uses this registry as the source of truth: adding a
%% provider to `provider_module/1' without adding it here (or without adding
%% it to `beamai_llm_contract:providers/0') fails the contract tests.
-spec chat_provider_modules() -> [module()].
chat_provider_modules() ->
    lists:usort(
      [beamai_llm_provider_openai,
       beamai_llm_provider_openai_responses,
       beamai_llm_provider_anthropic,
       beamai_llm_provider_ollama,
       beamai_llm_provider_zhipu,
       beamai_llm_provider_dashscope,
       beamai_llm_provider_deepseek,
       beamai_llm_provider_xai,
       beamai_llm_provider_moonshot,
       beamai_llm_provider_openrouter,
       beamai_llm_provider_siliconflow]).

%%====================================================================
%% Chat API
%%====================================================================

%% @doc Send chat completion request
-spec chat(config(), [map()]) -> {ok, map()} | {error, term()}.
chat(Config, Messages) ->
    chat(Config, Messages, #{}).

%% @doc Send chat completion request with options
%%
%% Options:
%%   tools => [tool_spec()]      - tool definitions
%%   tool_choice => auto | none | required
%%   max_retries => integer()    - 重试次数（默认 3；0 关闭）
%%   retry_delay => integer()    - 基础退避 ms（默认 1000；服务端给 Retry-After 时按其建议）
%%   on_retry => fun(RetryState) - 每次重试前的回调
%%   skip_types => [ErrorType]   - 这些错误类型不重试（如 [rate_limit]）
%%   retryable => fun(LlmError) -> boolean() - 覆盖缺省重试判据
%%   empty_retries => integer()  - 空补全独立补打次数（默认 0）
%%   empty_exhausted => return | error - 空补全补打耗尽后原样返回（默认）或报错
%%
%% 重试项也可写在 provider Config 里作为该 provider 的默认值，单次 Opts 优先。
%% 其余模型参数（temperature / max_tokens / model …）同样单次优先，见 effective_config/2。
-spec chat(config(), [map()], map()) -> {ok, map()} | {error, term()}.
chat(Config0, Messages, Opts) ->
    Config = effective_config(Config0, Opts),
    Module = provider_module(maps:get(provider, Config)),
    Request = build_request(Messages, Opts),
    RequestId = beamai_id:gen_id(<<"req">>),
    BaseMeta = request_metadata(Config, Request),
    RetryOpts = retry_opts_with_telemetry(Config, Opts, RequestId, BaseMeta),
    StartedAt = erlang:monotonic_time(millisecond),
    beamai_telemetry:dispatch([beamai, llm, request, started],
                              request_data(Request), BaseMeta#{request_id => RequestId}),
    case beamai_llm_retry:run(fun() -> Module:chat(Config, Request) end, RetryOpts) of
        {ok, Response} = Result ->
            dispatch_llm_finished(StartedAt, ok, response_data(Response),
                                  BaseMeta#{request_id => RequestId}),
            Result;
        {error, Reason} = Result ->
            dispatch_llm_finished(StartedAt, error, error_data(Reason, Config),
                                  BaseMeta#{request_id => RequestId}),
            Result
    end.

%% @doc 组装 ChatRequest：消息 + **本次调用参数**
%%
%% Opts 里属于 ChatModel 自己的项（重试三件套）不下发给 provider——provider 只该看到
%% 与这次请求有关的模型参数。
-spec build_request([map()], map()) -> beamai_chat_request:t().
build_request(Messages, Opts) ->
    beamai_chat_request:new(Messages, maps:without(?MODEL_LEVEL_OPTS, Opts)).

%% @doc 本次调用实际交给 provider 的 Config：Config ⊕ 单次模型参数
%%
%% Opts 里除 ChatModel / ChatClient 自己消费的键（重试与回调、tools / tool_choice /
%% stream、context / system_prompts / on_raw_event、provider / module）以外的键，
%% 一律覆盖 Config 同名值——provider 读 Config 取 temperature / max_tokens / model /
%% thinking / configure_request 等，单次给的才真正生效。
-spec effective_config(config(), map()) -> config().
effective_config(Config, Opts) when is_map(Opts) ->
    maps:merge(Config, maps:without(?NON_WIRE_OPTS, Opts));
effective_config(Config, _) ->
    Config.

%% @doc Send streaming chat request
-spec stream_chat(config(), [map()], fun((term()) -> ok)) ->
    {ok, map()} | {error, term()}.
stream_chat(Config, Messages, Callback) ->
    stream_chat(Config, Messages, Callback, #{}).

%% @doc Send streaming chat request with options
%%
%% 重试：与 chat/3 相同的 max_retries / retry_delay / on_retry，但**只在第一个
%% 流式事件交给回调之前**重试（连接失败、429、5xx、首包前超时等）。一旦有事件
%% 投递出去，重跑会让调用方收到重复的 token，此后的错误直接返回。
-spec stream_chat(config(), [map()], fun((term()) -> ok), map()) ->
    {ok, map()} | {error, term()}.
stream_chat(Config0, Messages, Callback, Opts) ->
    Config = effective_config(Config0, Opts),
    Module = provider_module(maps:get(provider, Config)),
    Request = build_request(Messages, Opts#{stream => true}),
    RequestId = beamai_id:gen_id(<<"req">>),
    BaseMeta = request_metadata(Config, Request),
    Meta = BaseMeta#{request_id => RequestId},
    StartedAt = erlang:monotonic_time(millisecond),
    beamai_telemetry:dispatch([beamai, llm, stream, started],
                              request_data(Request), Meta),
    %% atomics 而不是进程字典：provider 可能在别的进程里调回调
    Emitted = atomics:new(1, []),
    Inner = wrap_stream_callback(Callback, Opts),
    WrappedCallback = fun(Event) ->
        atomics:put(Emitted, 1, 1),
        Inner(Event)
    end,
    RetryOpts = (retry_opts_with_telemetry(Config, Opts, RequestId, BaseMeta))#{
        can_retry => fun() -> atomics:get(Emitted, 1) =:= 0 end},
    case beamai_llm_retry:run(
           fun() -> Module:stream_chat(Config, Request, WrappedCallback) end,
           RetryOpts) of
        {ok, Response} = Result ->
            dispatch_llm_finished(StartedAt, ok, response_data(Response), Meta,
                                  [beamai, llm, stream, finished]),
            Result;
        {error, Reason} = Result ->
            dispatch_llm_finished(StartedAt, error, error_data(Reason, Config), Meta,
                                  [beamai, llm, stream, finished]),
            Result
    end.

%%====================================================================
%% Internal - Provider Routing
%%====================================================================

provider_module(openai) -> beamai_llm_provider_openai;
provider_module(openai_responses) -> beamai_llm_provider_openai_responses;  %% OpenAI Responses API（/v1/responses）
provider_module(anthropic) -> beamai_llm_provider_anthropic;
provider_module(ollama) -> beamai_llm_provider_ollama;
provider_module(zhipu) -> beamai_llm_provider_zhipu;
provider_module(dashscope) -> beamai_llm_provider_dashscope;
provider_module(deepseek) -> beamai_llm_provider_deepseek;
provider_module(xai) -> beamai_llm_provider_xai;
provider_module(moonshot) -> beamai_llm_provider_moonshot;
provider_module(kimi) -> beamai_llm_provider_moonshot;  %% Kimi 为 Moonshot 的产品名
provider_module(openrouter) -> beamai_llm_provider_openrouter;
provider_module(siliconflow) -> beamai_llm_provider_siliconflow;
provider_module(mock) -> beamai_llm_provider_mock;
provider_module({custom, Module}) -> Module.

%%====================================================================
%% Internal - Retry Logic
%%====================================================================

-ifdef(TEST).
%% @private 重试判定与退避计算下沉在 beamai_llm_retry（与 embedding/rerank 共用），
%% 此处保留薄封装供既有测试用例调用。
is_retryable(Reason) ->
    beamai_llm_retry:is_retryable(Reason).

compute_delay(RetryOpts, Attempt, Reason) ->
    beamai_llm_retry:compute_delay(RetryOpts, Attempt, Reason).
-endif.

%%====================================================================
%% Internal - Streaming
%%====================================================================

wrap_stream_callback(Callback, Opts) ->
    OnNewToken = maps:get(on_llm_new_token, Opts, undefined),
    Meta = maps:get(callback_meta, Opts, #{}),
    fun(Event) ->
        invoke_new_token_callback(Event, OnNewToken, Meta),
        Callback(Event)
    end.

%% @private 在保留用户 on_retry 的同时发布一次真实重试事件
-spec retry_opts_with_telemetry(map(), map(), binary(), map()) ->
    beamai_llm_retry:retry_opts().
retry_opts_with_telemetry(Config, Opts, RequestId, Meta) ->
    RetryOpts = (beamai_llm_retry:opts(Config, Opts))#{
        empty_check => fun beamai_llm_retry:is_empty_completion/1},
    UserCallback = maps:get(on_retry, RetryOpts, undefined),
    RetryOpts#{on_retry =>
        fun(State) ->
            Error = beamai_llm_error:from_reason(maps:get(error, State)),
            beamai_telemetry:dispatch(
              [beamai, llm, retry],
              #{attempt => maps:get(attempt, State),
                kind => maps:get(kind, State, error),
                max_retries => maps:get(max_retries, State),
                delay_ms => maps:get(delay, State),
                error_type => beamai_llm_error:type(Error),
                retryable => beamai_llm_error:retryable(Error)},
              Meta#{request_id => RequestId}),
            invoke_user_retry(UserCallback, State)
        end}.

%% @private 用户重试回调保持原有语义，且其 crash 不影响重试路径
-spec invoke_user_retry(undefined | fun((map()) -> term()), map()) -> ok.
invoke_user_retry(undefined, _State) -> ok;
invoke_user_retry(Callback, State) when is_function(Callback, 1) ->
    try Callback(State)
    catch _:_ -> ok
    end;
invoke_user_retry(_, _) -> ok.

%% @private 元数据只包含路由和请求形状，不包含消息内容
-spec request_metadata(map(), beamai_chat_request:t()) -> map().
request_metadata(Config, Request) ->
    #{
        provider => maps:get(provider, Config),
        model => safe_model(maps:get(model, Config, <<>>)),
        tools_count => length(beamai_chat_request:tools(Request)),
        stream => beamai_chat_request:is_stream(Request)
    }.

-spec request_data(beamai_chat_request:t()) -> map().
request_data(Request) ->
    #{message_count => length(beamai_chat_request:messages(Request))}.

-spec response_data(map()) -> map().
response_data(Response) ->
    #{usage => beamai_chat_response:usage(Response),
      finish_reason => beamai_chat_response:finish_reason(Response)}.

-spec error_data(term(), map()) -> map().
error_data(Reason, Config) ->
    Error = beamai_llm_error:from_reason(
              Reason, safe_provider(maps:get(provider, Config))),
    #{error_type => beamai_llm_error:type(Error),
      http_status => beamai_llm_error:status(Error),
      retryable => beamai_llm_error:retryable(Error)}.

-spec dispatch_llm_finished(integer(), ok | error, map(), map()) -> ok.
dispatch_llm_finished(StartedAt, Status, Data, Meta) ->
    dispatch_llm_finished(StartedAt, Status, Data, Meta,
                          [beamai, llm, request, finished]).

-spec dispatch_llm_finished(integer(), ok | error, map(), map(),
                            [atom(), ...]) -> ok.
dispatch_llm_finished(StartedAt, Status, Data, Meta, Name) ->
    Level = case Status of
        ok -> info;
        error -> warning
    end,
    beamai_telemetry:dispatch(
      Level, Name,
      Data#{status => Status,
            latency_ms => erlang:monotonic_time(millisecond) - StartedAt},
      Meta).

-spec safe_model(term()) -> binary().
safe_model(Model) when is_binary(Model) -> Model;
safe_model(Model) when is_atom(Model) -> atom_to_binary(Model, utf8);
safe_model(Model) when is_list(Model) -> iolist_to_binary(Model);
safe_model(_) -> <<>>.

-spec safe_provider(term()) -> atom() | undefined.
safe_provider(Provider) when is_atom(Provider) -> Provider;
safe_provider(_) -> undefined.

invoke_new_token_callback(_Event, undefined, _Meta) -> ok;
invoke_new_token_callback(Event, Callback, Meta) when is_function(Callback) ->
    case extract_token_from_event(Event) of
        Token when is_binary(Token), Token =/= <<>> ->
            try Callback(Token, Meta)
            catch _:_ -> ok
            end;
        _ ->
            %% 空 token 或非文本负载一律不投递：Anthropic 的 message_start 事件带的是
            %% `message.content = []`（内容块数组，不是文本），照发会给下游甩一个空 token
            ok
    end;
invoke_new_token_callback(_, _, _) -> ok.

extract_token_from_event(#{<<"choices">> := [#{<<"delta">> := Delta} | _]}) ->
    maps:get(<<"content">>, Delta, <<>>);
%% OpenAI Responses API：只有 output_text.delta 是正文 token；reasoning_text.delta /
%% function_call_arguments.delta 等同样带 delta 字段，但不是要投递给用户的文本
extract_token_from_event(#{<<"type">> := <<"response.output_text.delta">>, <<"delta">> := D})
  when is_binary(D) ->
    D;
extract_token_from_event(#{<<"type">> := <<"response.", _/binary>>}) ->
    <<>>;
extract_token_from_event(#{<<"delta">> := #{<<"text">> := Text}}) ->
    Text;
extract_token_from_event(#{<<"response">> := Response}) when is_binary(Response) ->
    Response;
%% Ollama：message.content 是文本。**必须 is_binary 守卫**——Anthropic 的
%% message_start 事件同样匹配这个形状，但它的 content 是内容块数组（`[]`）。
extract_token_from_event(#{<<"message">> := #{<<"content">> := Content}})
  when is_binary(Content) ->
    Content;
extract_token_from_event(_) ->
    <<>>.
