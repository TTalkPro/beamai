%%%-------------------------------------------------------------------
%%% @doc LLM 请求重试模块
%%%
%%% 把「按错误分类重试 + 退避」这一段逻辑从各调用方抽出，
%%% 供 chat（beamai_chat_model）与 embedding（beamai_embedding）共用。
%%%
%%% 重试判定统一委托 beamai_llm_error（单一事实源）：
%%%   - 瞬态错误（429 / 5xx / 超时 / 连接失败）重试
%%%   - 语义错误（4xx 参数、鉴权）不重试
%%%
%%% 退避策略：
%%%   - 服务端给出 Retry-After 时按其建议（上限 60s）
%%%   - 否则线性退避 retry_delay * (Attempt + 1)
%%%
%%% 判据可配（对照 clj-agent `retry/retry-error?`；chat / 流式建链 / embedding /
%%% rerank / decision 共用 `retry_error/2`）：
%%%   - `skip_types => [error_type()]'：命中的错误类型一律不重试，如 `[rate_limit]'
%%%     ⇒ 429 不重试；
%%%   - `retryable => fun((llm_error()) -> boolean())'：覆盖缺省判据（错误自带的
%%%     retryable）；`skip_types' 先生效；回调抛错按「不重试」。
%%%
%%% 空补全（HTTP 成功但没字、没工具调用、没推理，对照 clj-agent P-02）：
%%%   - `empty_retries => N'（缺省 0 = 旧行为）：独立预算，立即补打、不退避、
%%%     **不占** max_retries；
%%%   - `empty_exhausted => return | error'（缺省 return）：预算耗尽后原样交回空响应，
%%%     或返回 `{error, {empty_completion, #{response => Resp, attempts => N}}}'。
%%%   判空函数由调用方经 `empty_check' 给出（chat 用 `is_empty_completion/1'）。
%%%
%%% @end
%%%-------------------------------------------------------------------
-module(beamai_llm_retry).

-include_lib("beamai_core/include/beamai_common.hrl").

-export([run/2, opts/1, opts/2]).
-export([is_retryable/1, retry_error/2, compute_delay/3]).
-export([is_empty_completion/1]).

%% 重试上限退避（避免 Retry-After 过大时长时间阻塞）
-define(MAX_RETRY_DELAY, 60000).

-type retry_opts() :: #{
    max_retries := non_neg_integer(),
    retry_delay := pos_integer(),
    on_retry := fun((map()) -> any()) | undefined,
    %% 可选：重试前再问一次「现在还能重试吗」。流式请求用它表达「第一个事件
    %% 已经交给回调，再重跑会重复投递」——错误本身可重试也不再重试。
    can_retry => fun(() -> boolean()),
    %% 可选：错误归一时用的 provider（决定 zhipu / anthropic 等专属业务码表）
    provider => atom(),
    %% 可选：这些错误类型一律不重试
    skip_types => [beamai_llm_error:error_type()],
    %% 可选：覆盖缺省重试判据
    retryable => fun((beamai_llm_error:llm_error()) -> boolean()),
    %% 可选：空补全独立预算（缺省 0）与耗尽后的处置（缺省 return）
    empty_retries => non_neg_integer(),
    empty_exhausted => return | error,
    %% 可选：判空函数（不给则不判空）
    empty_check => fun((term()) -> boolean())
}.

-export_type([retry_opts/0]).

%%====================================================================
%% API
%%====================================================================

%% @doc 从调用选项中提取重试配置（缺省用框架默认值）
-spec opts(map()) -> retry_opts().
opts(Opts) ->
    opts(#{}, Opts).

%% @doc 重试配置的三级取值：单次 Opts > provider Config > 框架默认
%%
%% 于是「这个 provider 一律重试 5 次」写在 create/2 的 Config 里一次即可，
%% 单次调用仍可覆盖（`max_retries => 0` 即本次不重试）。
-spec opts(map(), map()) -> retry_opts().
opts(Config, Opts) ->
    Get = fun(K, Default) ->
        case maps:get(K, Opts, undefined) of
            undefined -> maps:get(K, Config, Default);
            V -> V
        end
    end,
    Base = #{
        max_retries => Get(max_retries, ?DEFAULT_MAX_RETRIES),
        retry_delay => Get(retry_delay, ?DEFAULT_RETRY_DELAY),
        on_retry => Get(on_retry, undefined)
    },
    %% 可选项只在给了时才出现，不给即旧行为
    Optional = [{K, Get(K, undefined)} || K <- [skip_types, retryable, empty_retries,
                                                 empty_exhausted]],
    Base1 = maps:merge(Base, maps:from_list([{K, V} || {K, V} <- Optional, V =/= undefined])),
    case maps:get(provider, Config, undefined) of
        P when is_atom(P), P =/= undefined -> Base1#{provider => P};
        _ -> Base1
    end.

%% @doc 执行请求函数，失败且可重试时按退避策略重试
%%
%% 错误最多尝试 max_retries + 1 次；最后一次的结果（无论成败）直接返回。
%% 空补全另有 empty_retries 预算（见模块文档），不占错误重试的次数。
%% on_retry 回调的 RetryState 带 `kind => error | empty_completion'。
-spec run(fun(() -> {ok, term()} | {error, term()}), retry_opts()) ->
    {ok, term()} | {error, term()}.
run(Fun, RetryOpts) ->
    run(Fun, RetryOpts, 0, maps:get(empty_retries, RetryOpts, 0), 0).

run(Fun, RetryOpts, Attempt, EmptyLeft, EmptySeen) ->
    case Fun() of
        {ok, Result} = Success ->
            case is_empty(RetryOpts, Result) of
                false ->
                    Success;
                true when EmptyLeft > 0 ->
                    %% 空补全不是过载：立即补打，不退避、不抬高错误重试的指数
                    invoke_retry_callback(RetryOpts, #{
                        kind => empty_completion,
                        attempt => EmptySeen + 1,
                        max_retries => maps:get(empty_retries, RetryOpts, 0),
                        error => {empty_completion, #{response => Result}},
                        delay => 0
                    }),
                    run(Fun, RetryOpts, Attempt, EmptyLeft - 1, EmptySeen + 1);
                true ->
                    empty_exhausted(RetryOpts, Success, EmptySeen + 1)
            end;
        {error, Reason} = Error ->
            Max = maps:get(max_retries, RetryOpts),
            case Attempt < Max andalso retry_error(Reason, RetryOpts)
                 andalso can_retry(RetryOpts) of
                true ->
                    Delay = compute_delay(RetryOpts, Attempt, Reason),
                    invoke_retry_callback(RetryOpts, #{
                        kind => error,
                        attempt => Attempt + 1,
                        max_retries => Max,
                        error => Reason,
                        delay => Delay
                    }),
                    timer:sleep(Delay),
                    run(Fun, RetryOpts, Attempt + 1, EmptyLeft, EmptySeen);
                false ->
                    Error
            end
    end.

%% @private 空补全预算耗尽：原样交回（缺省）或报错
empty_exhausted(#{empty_exhausted := error}, {ok, Result}, Attempts) ->
    {error, {empty_completion, #{response => Result, attempts => Attempts}}};
empty_exhausted(_RetryOpts, Success, _Attempts) ->
    Success.

%% @private 判空：没给 empty_check 就不判
is_empty(#{empty_check := Check}, Result) when is_function(Check, 1) ->
    try Check(Result) =:= true
    catch _:_ -> false
    end;
is_empty(_, _) ->
    false.

%% @doc 是否可重试（统一委托给 beamai_llm_error 分类，不看配置）
-spec is_retryable(term()) -> boolean().
is_retryable(Reason) ->
    beamai_llm_error:retryable(beamai_llm_error:from_reason(Reason)).

%% @doc 按重试配置判定一个错误该不该重试（chat / 流式建链 / embedding / rerank 共用）
%%
%% 先看 `skip_types'（命中即不重试），再看 `retryable' 回调（给了就以它为准，
%% 抛错或返回非 true 都按不重试），否则用错误自带的 retryable。错误按
%% RetryOpts 的 `provider' 归一（专属业务码表要靠它认家）。
-spec retry_error(term(), map()) -> boolean().
retry_error(Reason, RetryOpts) ->
    Err = beamai_llm_error:from_reason(Reason, maps:get(provider, RetryOpts, undefined)),
    case lists:member(beamai_llm_error:type(Err), skip_types(RetryOpts)) of
        true ->
            false;
        false ->
            case maps:get(retryable, RetryOpts, undefined) of
                F when is_function(F, 1) ->
                    try F(Err) =:= true
                    catch _:_ -> false
                    end;
                _ ->
                    beamai_llm_error:retryable(Err)
            end
    end.

%% @doc 是否空补全：没有非空白文本、没有工具调用、没有推理 / thinking 内容
%%
%% 结束原因是厂商结论的（content_filtered / refusal / length_limit / pause_turn）
%% 不算空——再问一次也一样。接受 beamai_chat_response 结构，也接受只带
%% content / tool_calls 的普通 map。
-spec is_empty_completion(term()) -> boolean().
is_empty_completion(Resp) when is_map(Resp) ->
    not lists:member(maps:get(finish_reason, Resp, unknown),
                     [content_filtered, refusal, length_limit, pause_turn])
        andalso blank(maps:get(content, Resp, null))
        andalso maps:get(tool_calls, Resp, []) =:= []
        andalso blank(reasoning_of(Resp))
        andalso not lists:any(fun substantive_block/1, blocks_of(Resp));
is_empty_completion(_) ->
    false.

%% @doc 计算退避时长
%% 错误携带 Retry-After（服务端建议）时按其退避（上限 ?MAX_RETRY_DELAY），
%% 否则使用线性退避 retry_delay * (Attempt + 1)。
-spec compute_delay(map(), non_neg_integer(), term()) -> non_neg_integer().
compute_delay(RetryOpts, Attempt, Reason) ->
    case beamai_llm_error:retry_after_ms(beamai_llm_error:from_reason(Reason)) of
        Ms when is_integer(Ms), Ms > 0 ->
            min(Ms, ?MAX_RETRY_DELAY);
        _ ->
            maps:get(retry_delay, RetryOpts) * (Attempt + 1)
    end.

%%====================================================================
%% 内部函数
%%====================================================================

skip_types(#{skip_types := L}) when is_list(L) -> L;
skip_types(_) -> [].

blank(null) -> true;
blank(undefined) -> true;
blank(B) when is_binary(B) -> string:trim(B) =:= <<>>;
blank(_) -> false.

reasoning_of(#{metadata := #{reasoning_content := RC}}) -> RC;
reasoning_of(_) -> null.

blocks_of(#{content_blocks := Bs}) when is_list(Bs) -> Bs;
blocks_of(_) -> [].

%% @private 有实质内容的块：thinking / reasoning / 未知块（服务端工具结果等）
substantive_block(#{type := thinking, thinking := T}) -> not blank(T);
substantive_block(#{type := redacted_thinking}) -> true;
substantive_block(#{type := reasoning}) -> true;
substantive_block(#{type := tool_use}) -> true;
substantive_block(#{type := unknown}) -> true;
substantive_block(#{type := text, text := T}) -> not blank(T);
substantive_block(_) -> false.

can_retry(#{can_retry := Fun}) when is_function(Fun, 0) ->
    try Fun() =:= true
    catch _:_ -> false
    end;
can_retry(_) ->
    true.

invoke_retry_callback(#{on_retry := undefined}, _) -> ok;
invoke_retry_callback(#{on_retry := Callback}, RetryState) when is_function(Callback) ->
    try Callback(RetryState)
    catch _:_ -> ok
    end;
invoke_retry_callback(_, _) -> ok.
