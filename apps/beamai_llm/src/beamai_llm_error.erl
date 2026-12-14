%%%-------------------------------------------------------------------
%%% @doc LLM 统一错误结构
%%%
%%% 各 provider / HTTP 层返回的错误形态各异（{http_error, Code, Body}、
%%% {api_error, _}、{request_failed, _}、{invalid_response, _}、
%%% missing_api_key 等）。本模块把它们归一化为统一结构，便于上层
%%% 一致地判断错误类型、是否可重试、建议退避时间等。
%%%
%%% 统一结构（llm_error()）：
%%% ```erlang
%%% #{
%%%     '__llm_error__' => true,
%%%     type           => rate_limit | quota_exhausted | context_overflow |
%%%                       empty_completion | server_error | client_error | auth |
%%%                       timeout | network | invalid_response | api_error |
%%%                       content_filtered | unknown,
%%%     status         => non_neg_integer() | undefined,   %% HTTP 状态码
%%%     message        => binary(),                         %% 人类可读描述
%%%     provider       => atom() | undefined,
%%%     retryable      => boolean(),
%%%     retry_after_ms => non_neg_integer() | undefined,    %% 服务端建议退避
%%%     raw            => term(),                            %% 原始错误 Reason
%%%     code           => binary()                           %% 可选：命中的厂商业务码
%%% }
%%% ```
%%%
%%% == 业务码细分（quota_exhausted / context_overflow） ==
%%%
%%% 状态码只给初判，正文里的业务码说了算（对照 clj-agent
%%% `provider.common.business-codes`）。限流与欠费在 HTTP 上常是同一个 429
%%% （OpenAI 兼容的 `insufficient_quota`、MiniMax「Token Plan 用量上限」），只看
%%% 状态码会把「再等一个月也没有」当成「再等一会就有」反复退避重试。
%%%
%%% - `quota_exhausted'：欠费 / 额度用尽 / 402，**不可重试**；
%%% - `context_overflow'：超上下文窗口，**不可重试**（留给上层压缩）；
%%% - `empty_completion'：HTTP 成功但没有任何内容（空补全重试预算耗尽且
%%%   `empty_exhausted => error'），不可重试（已经补打过）。
%%%
%%% 判定次序（只收紧）：码表命中欠费 / 超长 → 402 → 强欠费文案（可把 429 改判为
%%% 欠费）→ 码表命中限流 → 超长文案（只从 client_error / api_error 收紧）→ 弱欠费
%%% 文案（只从 server_error / api_error 收紧）。弱文案（如「quota exceeded」）
%%% 不碰 429：Gemini 等把每分钟配额超限也这么说，那是真限流。
%%%
%%% 用法：
%%% ```erlang
%%% case beamai_chat_model:chat(Config, Messages) of
%%%     {ok, Resp} -> ...;
%%%     {error, Reason} ->
%%%         Err = beamai_llm_error:from_reason(Reason, anthropic),
%%%         case beamai_llm_error:type(Err) of
%%%             rate_limit -> ...;
%%%             auth -> ...;
%%%             _ -> ...
%%%         end
%%% end.
%%% ```
%%% @end
%%%-------------------------------------------------------------------
-module(beamai_llm_error).

-export([from_reason/1, from_reason/2]).
-export([is_error/1, type/1, status/1, message/1, provider/1,
         retryable/1, retry_after_ms/1, raw/1]).
-export([content_filtered/2, is_content_filtered/1, content_filter_kind/1]).
-export([code/1, is_quota_exhausted/1, is_context_overflow/1]).
-export([classify_body/2]).

-ifdef(TEST).
-export([body_codes/1, body_message/1]).
-endif.

-type error_type() :: rate_limit | quota_exhausted | context_overflow |
                      empty_completion | server_error | client_error | auth |
                      timeout | network | invalid_response | api_error |
                      content_filtered | unknown.

%% 拒答错误族：content_filtered ⊃ {guardrail_refusal, provider_filter}
%% guardrail_refusal：本地 guardrail（safeguard_filter 等）拦下；
%% provider_filter：provider 安全过滤 / 模型拒绝（finish_reason refusal / content_filtered）
-type content_filter_kind() :: guardrail_refusal | provider_filter.
-type llm_error() :: #{
    '__llm_error__' := true,
    type := error_type(),
    status := non_neg_integer() | undefined,
    message := binary(),
    provider := atom() | undefined,
    retryable := boolean(),
    retry_after_ms := non_neg_integer() | undefined,
    raw := term(),
    code => binary()
}.

-export_type([llm_error/0, error_type/0, content_filter_kind/0]).

%%====================================================================
%% 归一化
%%====================================================================

%% @doc 将错误 Reason 归一化为统一结构（provider 未知）
-spec from_reason(term()) -> llm_error().
from_reason(Reason) ->
    from_reason(Reason, undefined).

%% @doc 将错误 Reason 归一化为统一结构
%%
%% 接受 {error, Reason} 或裸 Reason，统一拆出 Reason 再分类。
-spec from_reason(term(), atom() | undefined) -> llm_error().
from_reason({error, Reason}, Provider) ->
    from_reason(Reason, Provider);
from_reason(Reason, Provider) ->
    refine(classify(Reason, Provider), Reason, Provider).

%%====================================================================
%% 分类
%%====================================================================

%% 429：限流（可重试，可能带 Retry-After）
classify({http_error, 429, Body}, Provider) ->
    mk(rate_limit, 429, <<"Rate limited">>, Provider, true, undefined, {http_error, 429, Body});
classify({http_error, 429, Body, Meta}, Provider) ->
    mk(rate_limit, 429, <<"Rate limited">>, Provider, true,
       retry_after_from_meta(Meta), {http_error, 429, Body, Meta});
%% 5xx：服务端错误（可重试）
classify({http_error, Code, Body}, Provider) when is_integer(Code), Code >= 500 ->
    mk(server_error, Code, status_message(Code), Provider, true, undefined, {http_error, Code, Body});
classify({http_error, Code, Body, Meta}, Provider) when is_integer(Code), Code >= 500 ->
    mk(server_error, Code, status_message(Code), Provider, true,
       retry_after_from_meta(Meta), {http_error, Code, Body, Meta});
%% 401/403：鉴权（不可重试）
classify({http_error, Code, Body}, Provider) when Code =:= 401; Code =:= 403 ->
    mk(auth, Code, status_message(Code), Provider, false, undefined, {http_error, Code, Body});
classify({http_error, Code, Body, _Meta}, Provider) when Code =:= 401; Code =:= 403 ->
    mk(auth, Code, status_message(Code), Provider, false, undefined, {http_error, Code, Body});
%% 其它 4xx：客户端错误（不可重试）
classify({http_error, Code, Body}, Provider) when is_integer(Code), Code >= 400 ->
    mk(client_error, Code, status_message(Code), Provider, false, undefined, {http_error, Code, Body});
classify({http_error, Code, Body, _Meta}, Provider) when is_integer(Code), Code >= 400 ->
    mk(client_error, Code, status_message(Code), Provider, false, undefined, {http_error, Code, Body});
%% 网络 / 超时
classify({request_failed, timeout}, Provider) ->
    mk(timeout, undefined, <<"Request timeout">>, Provider, true, undefined, {request_failed, timeout});
%% 流式总时限（stream_timeout）到点。流式重试只发生在首个事件之前（见
%% beamai_chat_model:stream_chat/4），所以这里可以标为可重试。
classify({request_failed, stream_timeout}, Provider) ->
    mk(timeout, undefined, <<"Stream timeout">>, Provider, true, undefined,
       {request_failed, stream_timeout});
%% 流式首字节超时（first_byte_timeout）：一个字节都没到，没有任何东西交出去，可重试
classify({request_failed, first_byte_timeout}, Provider) ->
    mk(timeout, undefined, <<"First byte timeout">>, Provider, true, undefined,
       {request_failed, first_byte_timeout});
classify({request_failed, {closed, _} = R}, Provider) ->
    mk(network, undefined, <<"Connection closed">>, Provider, true, undefined, {request_failed, R});
%% 连接建立失败（gun:await_up 超时 / 连接被拒 / 对端瞬时不可达）——瞬态，重试。
%% 注：DNS 失败若以 {connection_failed, {down, nxdomain}} 形态出现也会落这里，
%% 于是一个写错的 base_url 会白白重试几次再报同样的错；相比"服务端滚动重启期间
%% 一次连接失败就整轮失败"，这个代价更可接受。裸的 nxdomain（不带 connection_failed
%% 包装）仍归下面的 catch-all，不重试。
classify({request_failed, {connection_failed, _} = R}, Provider) ->
    mk(network, undefined, <<"Connection failed">>, Provider, true, undefined, {request_failed, R});
classify({request_failed, R}, Provider) ->
    mk(network, undefined, to_message(R), Provider, false, undefined, {request_failed, R});
%% provider / 解析层错误
classify({api_error, E}, Provider) ->
    mk(api_error, undefined, api_error_message(E), Provider, false, undefined, {api_error, E});
classify({invalid_response, R}, Provider) ->
    mk(invalid_response, undefined, <<"Invalid response">>, Provider, false, undefined, {invalid_response, R});
classify({parse_error, R}, Provider) ->
    mk(invalid_response, undefined, <<"Response parse error">>, Provider, false, undefined, {parse_error, R});
classify({unexpected_response, R}, Provider) ->
    mk(invalid_response, undefined, <<"Unexpected response shape">>, Provider, false, undefined,
       {unexpected_response, R});
classify({task_failed, R}, Provider) ->
    mk(api_error, undefined, <<"Async task failed">>, Provider, false, undefined, {task_failed, R});
classify(missing_api_key, Provider) ->
    mk(auth, undefined, <<"Missing API key">>, Provider, false, undefined, missing_api_key);
classify(missing_model, Provider) ->
    mk(client_error, undefined, <<"Missing model in config">>, Provider, false, undefined, missing_model);
classify(not_supported, Provider) ->
    mk(client_error, undefined, <<"Operation not supported by provider">>, Provider, false, undefined,
       not_supported);
%% 空补全：补打预算耗尽且 empty_exhausted => error（见 beamai_llm_retry）
classify({empty_completion, _} = R, Provider) ->
    mk(empty_completion, undefined, <<"Empty completion">>, Provider, false, undefined, R);
%% 请求在发出前就被判非法（缓存 TTL 次序、cache_tail_skip 取值…）——参数错，不重试
classify({invalid_request, Detail} = R, Provider) ->
    mk(client_error, undefined, invalid_request_message(Detail), Provider, false, undefined, R);
%% 宿主的 configure_request 钩子返回了非 map 或抛错——宿主 bug，不重试
classify({request_hook_failed, _} = R, Provider) ->
    mk(client_error, undefined, <<"configure_request hook failed">>, Provider, false,
       undefined, R);
classify({content_filtered, Detail} = R, Provider) when is_map(Detail) ->
    Msg = case maps:get(message, Detail, <<>>) of
        M when is_binary(M), M =/= <<>> -> M;
        _ -> <<"Content filtered">>
    end,
    %% 拒答不可重试：再问一遍只会再被拒
    mk(content_filtered, undefined, Msg, Provider, false, undefined, R);
classify(Reason, Provider) ->
    mk(unknown, undefined, to_message(Reason), Provider, false, undefined, Reason).

%%====================================================================
%% 拒答错误族
%%====================================================================

%% @doc 构造拒答错误 Reason：`{content_filtered, #{kind, ...}}'
%%
%% guardrail 拦截与 provider 安全过滤共用这一个形状（与 beamai_filters 的
%% `on_refusal => error' 返回值一致），上层只需匹配 `{content_filtered, _}'。
-spec content_filtered(content_filter_kind(), map()) -> {content_filtered, map()}.
content_filtered(Kind, Detail) when Kind =:= guardrail_refusal; Kind =:= provider_filter ->
    {content_filtered, Detail#{kind => Kind}}.

%% @doc 是否属于拒答错误族（接受裸 Reason、{error, Reason} 或归一后的 llm_error）
-spec is_content_filtered(term()) -> boolean().
is_content_filtered({error, R}) -> is_content_filtered(R);
is_content_filtered({content_filtered, _}) -> true;
is_content_filtered(#{'__llm_error__' := true, type := content_filtered}) -> true;
is_content_filtered(_) -> false.

%% @doc 拒答错误的子类（不是拒答返回 undefined）
-spec content_filter_kind(term()) -> content_filter_kind() | undefined.
content_filter_kind({error, R}) -> content_filter_kind(R);
content_filter_kind({content_filtered, #{kind := K}}) -> K;
content_filter_kind({content_filtered, _}) -> provider_filter;
content_filter_kind(#{'__llm_error__' := true, type := content_filtered, raw := R}) ->
    content_filter_kind(R);
content_filter_kind(_) -> undefined.

%%====================================================================
%% 访问器
%%====================================================================

-spec is_error(term()) -> boolean().
is_error(#{'__llm_error__' := true}) -> true;
is_error(_) -> false.

-spec type(llm_error()) -> error_type().
type(#{type := T}) -> T.

-spec status(llm_error()) -> non_neg_integer() | undefined.
status(#{status := S}) -> S.

-spec message(llm_error()) -> binary().
message(#{message := M}) -> M.

-spec provider(llm_error()) -> atom() | undefined.
provider(#{provider := P}) -> P.

-spec retryable(llm_error()) -> boolean().
retryable(#{retryable := R}) -> R.

-spec retry_after_ms(llm_error()) -> non_neg_integer() | undefined.
retry_after_ms(#{retry_after_ms := Ms}) -> Ms.

-spec raw(llm_error()) -> term().
raw(#{raw := R}) -> R.

%% @doc 命中的厂商业务码（没有返回 undefined）
-spec code(llm_error()) -> binary() | undefined.
code(#{code := C}) -> C;
code(_) -> undefined.

%% @doc 是否欠费 / 额度用尽（接受裸 Reason、{error, Reason} 或归一后的 llm_error）
-spec is_quota_exhausted(term()) -> boolean().
is_quota_exhausted(#{'__llm_error__' := true, type := T}) -> T =:= quota_exhausted;
is_quota_exhausted(Reason) -> is_quota_exhausted(from_reason(Reason)).

%% @doc 是否超出上下文窗口（接受裸 Reason、{error, Reason} 或归一后的 llm_error）
-spec is_context_overflow(term()) -> boolean().
is_context_overflow(#{'__llm_error__' := true, type := T}) -> T =:= context_overflow;
is_context_overflow(Reason) -> is_context_overflow(from_reason(Reason)).

%%====================================================================
%% 业务码细分
%%====================================================================

%% 码表：{Family | any, Code, Type}。Code 一律小写比较；Family 为 any 是各家通用
%% （OpenAI 兼容的那套词）。来源：clj-agent provider.common.business-codes（源自
%% Keelson ProviderBusinessCodes.cs）；dashscope 几行按百炼错误码文档补。
-define(CODE_RULES, [
    %% 通用：欠费 / 额度
    {any, <<"insufficient_quota">>, quota_exhausted},
    {any, <<"billing_too_many_requests">>, quota_exhausted},
    {any, <<"exceeded_current_quota_error">>, quota_exhausted},
    {any, <<"credit_balance_too_low">>, quota_exhausted},
    {any, <<"credit_balance_exhausted">>, quota_exhausted},
    {any, <<"organization_has_expired">>, quota_exhausted},
    {any, <<"organization_spend_limit_reached">>, quota_exhausted},
    {any, <<"plan_uk_spend_limit_reached">>, quota_exhausted},
    {any, <<"global_spend_limit_reached">>, quota_exhausted},
    {any, <<"deactivated_spend_limit_reached">>, quota_exhausted},
    {any, <<"spend_limit_exceeded">>, quota_exhausted},
    %% 通用：限流
    {any, <<"rate_limit_exceeded">>, rate_limit},
    {any, <<"rate_limit_error">>, rate_limit},
    {any, <<"requests_rate_limit_reached">>, rate_limit},
    {any, <<"too_many_requests">>, rate_limit},
    {any, <<"throttling_error">>, rate_limit},
    %% 通用：上下文超长（DeepSeek / Moonshot / Qwen 兼容口也回这个码）
    {any, <<"context_length_exceeded">>, context_overflow},
    %% Anthropic：error.type（429 是 TPM/RPM，billing 才是余额）
    {anthropic, <<"billing_error">>, quota_exhausted},
    {anthropic, <<"not_enabled_account_error">>, quota_exhausted},
    %% 智谱：code 是数字串（顶层 code 或 error.code）
    {zhipu, <<"1308">>, quota_exhausted},   %% API 已到期
    {zhipu, <<"1309">>, quota_exhausted},   %% 账户欠费 / token 已用尽
    {zhipu, <<"1310">>, quota_exhausted},   %% 账户已失效
    {zhipu, <<"1311">>, quota_exhausted},   %% 余额不足
    {zhipu, <<"1112">>, rate_limit},
    {zhipu, <<"1113">>, rate_limit},
    {zhipu, <<"1302">>, rate_limit},
    {zhipu, <<"1305">>, rate_limit},
    {zhipu, <<"1261">>, context_overflow},  %% Prompt 超长
    %% MiniMax：base_resp.status_code
    {minimax, <<"1002">>, rate_limit},
    {minimax, <<"1039">>, quota_exhausted},
    {minimax, <<"2056">>, quota_exhausted},
    %% DashScope 原生：顶层 code
    {dashscope, <<"arrearage">>, quota_exhausted},
    {dashscope, <<"allocationquota.freetieronly">>, quota_exhausted},
    {dashscope, <<"throttling">>, rate_limit},
    {dashscope, <<"throttling.ratequota">>, rate_limit},
    {dashscope, <<"throttling.allocationquota">>, rate_limit}
]).

%% 强欠费特征词：命中即判欠费，**连 429 限流也改判**（MiniMax 欠费回 429 +
%% rate_limit_error + 「Token Plan 用量上限」，只认码会当成限流反复重试）
-define(STRONG_QUOTA_MARKERS, [
    <<"insufficient_quota">>, <<"exceeded your current quota">>,
    <<"insufficient balance">>, <<"credit balance">>, <<"token plan">>,
    <<"用量上限"/utf8>>, <<"欠费"/utf8>>, <<"余额不足"/utf8>>, <<"额度不足"/utf8>>,
    <<"额度已用完"/utf8>>, <<"arrearage">>
]).

%% 弱欠费特征词：只从 server_error / api_error 收紧，绝不碰 429（Gemini 的每分钟
%% 配额超限也说「quota exceeded」，那是真限流）
-define(WEAK_QUOTA_MARKERS, [
    <<"billing">>, <<"payment required">>, <<"quota exceeded">>, <<"spend limit">>
]).

%% 上下文超长特征句。不收「too many tokens」：TPM 限流也这么说。
-define(CONTEXT_OVERFLOW_MARKERS, [
    <<"context_length_exceeded">>, <<"maximum context length">>, <<"prompt is too long">>,
    <<"context window">>, <<"exceeded model token limit">>,
    <<"range of input length should be">>, <<"exceeds the maximum number of tokens">>,
    <<"input is too long">>, <<"exceed context limit">>,
    <<"上下文长度"/utf8>>, <<"超出最大长度"/utf8>>
]).

%% @doc 只按正文业务码判类型（不看文案）：`quota_exhausted | context_overflow |
%% rate_limit | undefined'
%%
%% Body 可为 JSON binary 或已解码的 map（binary 键或 atom 键）。Provider 决定专属码表
%% 行（anthropic / zhipu / minimax / dashscope），未知 provider 只查通用行。
-spec classify_body(atom() | undefined, term()) ->
    quota_exhausted | context_overflow | rate_limit | undefined.
classify_body(Provider, Body) ->
    {Type, Code} = body_codes(Body),
    Family = family(Provider),
    case match_code(Family, Type) of
        undefined -> match_code(Family, Code);
        T -> T
    end.

%% @private 统一结构按正文收紧（只收紧，不放宽；判定次序见模块文档）
refine(#{type := T} = Err, Reason, Provider) ->
    case reason_body(Reason) of
        none ->
            Err;
        {Status, Body} ->
            {BType, BCode} = body_codes(Body),
            Family = family(Provider),
            ByCode = case match_code(Family, BType) of
                undefined -> match_code(Family, BCode);
                K -> K
            end,
            HitCode = first_defined([BCode, BType]),
            Text = refine_text(Body),
            Msg = body_message(Body),
            if
                ByCode =:= quota_exhausted; ByCode =:= context_overflow ->
                    retype(Err, ByCode, HitCode, Msg);
                Status =:= 402 ->
                    retype(Err, quota_exhausted, HitCode, Msg);
                T =/= auth ->
                    case has_marker(?STRONG_QUOTA_MARKERS, Text) of
                        true -> retype(Err, quota_exhausted, HitCode, Msg);
                        false -> refine_weak(Err, T, ByCode, HitCode, Text, Msg)
                    end;
                true ->
                    Err
            end
    end.

%% @private 强规则未命中之后：码表限流 → 超长文案 → 弱欠费文案
refine_weak(Err, T, ByCode, HitCode, Text, Msg) ->
    if
        ByCode =:= rate_limit ->
            retype(Err, rate_limit, HitCode, undefined);
        (T =:= client_error orelse T =:= api_error) ->
            case has_marker(?CONTEXT_OVERFLOW_MARKERS, Text) of
                true -> retype(Err, context_overflow, HitCode, Msg);
                false -> weak_quota(Err, T, HitCode, Text, Msg)
            end;
        true ->
            weak_quota(Err, T, HitCode, Text, Msg)
    end.

weak_quota(Err, T, HitCode, Text, Msg) when T =:= server_error; T =:= api_error ->
    case has_marker(?WEAK_QUOTA_MARKERS, Text) of
        true -> retype(Err, quota_exhausted, HitCode, Msg);
        false -> Err
    end;
weak_quota(Err, _T, _HitCode, _Text, _Msg) ->
    Err.

%% @private 换类型：可重试性随新类型走；有正文消息就用它（限流保留原消息）
retype(Err, Type, Code, Msg) ->
    Err1 = Err#{type => Type, retryable => type_retryable(Type, Err)},
    Err2 = case Msg of
        M when is_binary(M), M =/= <<>> -> Err1#{message => M};
        _ -> Err1
    end,
    case Code of
        C when is_binary(C), C =/= <<>> -> Err2#{code => C};
        _ -> Err2
    end.

type_retryable(quota_exhausted, _) -> false;
type_retryable(context_overflow, _) -> false;
type_retryable(rate_limit, _) -> true.

%% @private 能收紧的 Reason：HTTP 错误（带状态码）与 provider 错误体
reason_body({http_error, Status, Body}) when is_integer(Status), Status >= 400 -> {Status, Body};
reason_body({http_error, Status, Body, _Meta}) when is_integer(Status), Status >= 400 ->
    {Status, Body};
reason_body({api_error, Body}) -> {undefined, Body};
reason_body(_) -> none.

%% @private provider → 码表家族
family(anthropic) -> anthropic;
family(zhipu) -> zhipu;
family(minimax) -> minimax;
family(dashscope) -> dashscope;
family(_) -> any.

%% @private 码表查找：专属行优先于通用行
match_code(_Family, undefined) -> undefined;
match_code(Family, Code) ->
    Needle = string:lowercase(Code),
    Hits = [{F, K} || {F, C, K} <- ?CODE_RULES, C =:= Needle],
    case [K || {F, K} <- Hits, F =:= Family, F =/= any] of
        [K | _] -> K;
        [] ->
            case [K || {any, K} <- Hits] of
                [K | _] -> K;
                [] -> undefined
            end
    end.

%% @doc 从错误正文挖出 {Type, Code}（都是 binary 或 undefined）
%%
%% 认 OpenAI 兼容 `{error: {type, code}}'、`{error: "code"}'、顶层 `code' / `type'
%% （智谱 / DashScope / Anthropic 流内 error 事件）、MiniMax `base_resp.status_code'。
-spec body_codes(term()) -> {binary() | undefined, binary() | undefined}.
body_codes(Body) ->
    case body_map(Body) of
        undefined ->
            {undefined, undefined};
        M ->
            {T0, C0} = case field(M, error) of
                E when is_map(E) -> {code_field(E, type), code_field(E, code)};
                E when is_binary(E) -> {undefined, nonempty(E)};
                _ -> {undefined, undefined}
            end,
            C1 = first_defined([C0, code_field(M, code)]),
            T1 = first_defined([T0, code_field(M, type)]),
            C2 = case C1 of
                undefined ->
                    case field(M, base_resp) of
                        BR when is_map(BR) -> code_field(BR, status_code);
                        _ -> undefined
                    end;
                _ -> C1
            end,
            %% Anthropic 顶层 type 恒为 "error"，不是业务码
            T2 = case T1 of <<"error">> -> undefined; _ -> T1 end,
            {T2, C2}
    end.

%% @doc 从错误正文挖人话：`error.message' / `error'（字符串）/ `msg'（智谱）/
%% `message' / `base_resp.status_msg'（MiniMax）。挖不到返回 undefined。
-spec body_message(term()) -> binary() | undefined.
body_message(Body) ->
    case body_map(Body) of
        undefined ->
            undefined;
        M ->
            first_defined([
                case field(M, error) of
                    E when is_map(E) -> bin_field(E, message);
                    E when is_binary(E) -> nonempty(E);
                    _ -> undefined
                end,
                bin_field(M, msg),
                bin_field(M, message),
                case field(M, base_resp) of
                    BR when is_map(BR) -> bin_field(BR, status_msg);
                    _ -> undefined
                end
            ])
    end.

%% @private 文案匹配用的文本：消息 + 原始正文（小写）
refine_text(Body) ->
    Raw = case Body of
        B when is_binary(B) -> B;
        M when is_map(M) ->
            try iolist_to_binary(json:encode(M))
            catch _:_ -> iolist_to_binary(io_lib:format("~p", [M]))
            end;
        _ -> <<>>
    end,
    Msg = case body_message(Body) of undefined -> <<>>; X -> X end,
    try string:lowercase(<<Msg/binary, " ", Raw/binary>>)
    catch _:_ -> <<Msg/binary, " ", Raw/binary>>
    end.

has_marker(Markers, Text) when is_binary(Text) ->
    lists:any(fun(Mk) -> binary:match(Text, Mk) =/= nomatch end, Markers);
has_marker(_, _) -> false.

%% @private 正文 → map（binary 尝试 JSON 解析；解析不了 / 不是对象 → undefined）
body_map(M) when is_map(M) -> M;
body_map(B) when is_binary(B), B =/= <<>> ->
    try json:decode(B) of
        M when is_map(M) -> M;
        _ -> undefined
    catch _:_ -> undefined
    end;
body_map(_) -> undefined.

%% @private 取字段：binary 键优先，其次 atom 键（from_dashscope 的 api_error 是 atom 键）
field(M, K) ->
    case maps:find(atom_to_binary(K, utf8), M) of
        {ok, V} -> V;
        error -> maps:get(K, M, undefined)
    end.

code_field(M, K) ->
    case field(M, K) of
        V when is_binary(V) -> nonempty(V);
        V when is_integer(V) -> integer_to_binary(V);
        V when is_atom(V), V =/= undefined, V =/= null -> atom_to_binary(V, utf8);
        _ -> undefined
    end.

bin_field(M, K) ->
    case field(M, K) of
        V when is_binary(V) -> nonempty(V);
        _ -> undefined
    end.

nonempty(<<>>) -> undefined;
nonempty(B) -> B.

first_defined([]) -> undefined;
first_defined([undefined | Rest]) -> first_defined(Rest);
first_defined([V | _]) -> V.

invalid_request_message(#{message := M}) when is_binary(M) -> M;
invalid_request_message(_) -> <<"Invalid request">>.

%%====================================================================
%% 内部
%%====================================================================

mk(Type, Status, Message, Provider, Retryable, RetryAfterMs, Raw) ->
    #{
        '__llm_error__' => true,
        type => Type,
        status => Status,
        message => Message,
        provider => Provider,
        retryable => Retryable,
        retry_after_ms => RetryAfterMs,
        raw => Raw
    }.

retry_after_from_meta(#{retry_after_ms := Ms}) when is_integer(Ms) -> Ms;
retry_after_from_meta(_) -> undefined.

status_message(400) -> <<"Bad request">>;
status_message(401) -> <<"Unauthorized">>;
status_message(403) -> <<"Forbidden">>;
status_message(404) -> <<"Not found">>;
status_message(422) -> <<"Unprocessable entity">>;
status_message(429) -> <<"Rate limited">>;
status_message(500) -> <<"Internal server error">>;
status_message(502) -> <<"Bad gateway">>;
status_message(503) -> <<"Service unavailable">>;
status_message(504) -> <<"Gateway timeout">>;
status_message(Code) -> <<"HTTP error ", (integer_to_binary(Code))/binary>>.

%% @private 从 provider 的 api_error 体里尽量取 message
api_error_message(#{<<"message">> := M}) when is_binary(M) -> M;
api_error_message(#{<<"error">> := #{<<"message">> := M}}) when is_binary(M) -> M;
api_error_message(#{<<"type">> := T}) when is_binary(T) -> T;
api_error_message(_) -> <<"API error">>.

to_message(B) when is_binary(B) -> B;
to_message(A) when is_atom(A) -> atom_to_binary(A, utf8);
to_message(Other) -> iolist_to_binary(io_lib:format("~p", [Other])).
