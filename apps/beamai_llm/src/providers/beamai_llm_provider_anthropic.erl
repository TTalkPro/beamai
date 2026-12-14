%%%-------------------------------------------------------------------
%%% @doc Anthropic Claude LLM Provider 实现
%%%
%%% 支持 Anthropic Claude API（Claude 4 系列）。
%%% 使用 beamai_llm_http_client 处理公共 HTTP 逻辑。
%%%
%%% 支持的功能：
%%%   - 基本对话 (chat/stream_chat)
%%%   - 多模态输入（图片 / PDF 文档，经 message_adapter 转换）
%%%   - 工具调用 (tools + tool_choice)，流式 input_json_delta 累加
%%%   - Extended Thinking (thinking 配置)，流式 thinking/signature delta 累加
%%%   - 采样参数 (temperature, top_p, top_k)
%%%   - 停止序列 (stop_sequences)
%%%   - 用户元数据 (metadata) / 服务层级 (service_tier) / 数据驻留 (inference_geo)
%%%   - Prompt 缓存：cache_control 注入（system / tools / conversation / full 策略，
%%%     可选 TTL），降低重复上下文的费用
%%%   - 内置 Web Search 工具 (web_search)
%%%   - 引用 Citations（document 请求侧 + 响应侧解析到 metadata）
%%%   - 流式 usage 统计（message_start 的 input_tokens + message_delta 的 output_tokens）
%%%
%%% @end
%%%-------------------------------------------------------------------
-module(beamai_llm_provider_anthropic).
-behaviour(beamai_llm_provider_behaviour).

-include_lib("beamai_core/include/beamai_common.hrl").

%% Behaviour 回调
-export([name/0, default_config/0, validate_config/1]).
-export([chat/2, stream_chat/3]).
-export([base_url/1, endpoint/2, headers/2, body/2, parser/1,
         stream_accumulator/1, stream_finalizer/1]).
-export([supports_tools/0, supports_streaming/0]).

-ifdef(TEST).
-export([build_request_body/2]).
-endif.

%% 默认值
-define(ANTHROPIC_BASE_URL, <<"https://api.anthropic.com">>).
-define(ANTHROPIC_ENDPOINT, <<"/v1/messages">>).
-define(ANTHROPIC_MODEL, <<"claude-sonnet-4-5-20250929">>).
-define(ANTHROPIC_MAX_TOKENS, 8192).
-define(API_VERSION, <<"2023-06-01">>).
%% 1 小时缓存 TTL 的 beta 名
-define(EXTENDED_TTL_BETA, <<"extended-cache-ttl-2025-04-11">>).

%%====================================================================
%% Behaviour 回调实现
%%====================================================================

name() -> <<"Anthropic Claude">>.

default_config() ->
    #{
        base_url => ?ANTHROPIC_BASE_URL,
        model => ?ANTHROPIC_MODEL,
        timeout => beamai_llm_provider_common:default_timeout(anthropic),
        max_tokens => ?ANTHROPIC_MAX_TOKENS
    }.

validate_config(#{api_key := Key}) when is_binary(Key), byte_size(Key) > 0 ->
    ok;
validate_config(_) ->
    {error, missing_api_key}.

supports_tools() -> true.
supports_streaming() -> true.

%%====================================================================
%% 聊天 API
%%====================================================================

%% @doc 发送聊天请求
chat(Config, Request) ->
    beamai_llm_http_provider:chat(?MODULE, Config, Request).

%% @doc 发送流式聊天请求
%% 使用公共模块的 Anthropic 事件累加器，完整处理
%% content_block_start/delta/stop、message_start/delta 事件，
%% 流式结束后重建为与同步模式一致的统一响应
%% （含 tool_use 块、thinking 块和 usage 统计）。
stream_chat(Config, Request, Callback) ->
    beamai_llm_http_provider:stream_chat(?MODULE, Config, Request, Callback).

%%====================================================================
%% 声明式回调：底层信息（怎么发由 beamai_llm_http_provider 统一负责）
%%====================================================================

base_url(_Config) -> ?ANTHROPIC_BASE_URL.

endpoint(_Config, _Request) -> ?ANTHROPIC_ENDPOINT.

headers(Config, _Request) -> build_headers(Config).

body(Config, Request) -> build_request_body(Config, Request).

parser(_Config) -> beamai_llm_response_parser:parser_anthropic().

stream_accumulator(_Config) -> fun beamai_llm_provider_common:accumulate_anthropic_event/2.

stream_finalizer(_Config) -> fun beamai_llm_provider_common:finalize_anthropic_stream/1.

%%====================================================================
%% 请求构建（Provider 特定）
%%====================================================================


%% @private 构建请求头（Anthropic 特有的 x-api-key 和 anthropic-version）
%% 缓存用到 1h TTL 时并入 `anthropic-beta: extended-cache-ttl-2025-04-11`：官方端点
%% 已 GA（多发无害），兼容端点（如 MiniMax /anthropic）缺它会静默退回 5m。
build_headers(#{api_key := ApiKey} = Config) ->
    [
        {<<"x-api-key">>, ApiKey},
        {<<"anthropic-version">>, ?API_VERSION},
        {<<"Content-Type">>, <<"application/json">>}
    ] ++ case uses_extended_ttl(Config) of
        true -> [{<<"anthropic-beta">>, ?EXTENDED_TTL_BETA}];
        false -> []
    end.

%% @private 构建请求体（使用管道模式）
build_request_body(Config, Request) ->
    Messages = beamai_chat_request:messages(Request),
    {SystemPrompt, UserMessages} = beamai_llm_message_adapter:extract_system_prompt(Messages),
    {CacheStrategy, TtlSpec} = parse_cache_strategy(Config),
    TailSkip = cache_tail_skip(Config),
    AnthropicMessages = beamai_llm_message_adapter:to_anthropic(UserMessages),
    Options = beamai_chat_request:options(Request),
    validate_cache_ttl(CacheStrategy, TtlSpec, #{
        tools => maps:get(tools, Options, []) =/= [],
        system => SystemPrompt =/= undefined,
        conversation => conversation_index(AnthropicMessages, TailSkip) =/= none}),
    Base = #{
        <<"model">> => maps:get(model, Config, ?ANTHROPIC_MODEL),
        <<"max_tokens">> => maps:get(max_tokens, Config, ?ANTHROPIC_MAX_TOKENS),
        <<"messages">> => apply_conversation_cache(
            AnthropicMessages, CacheStrategy, cache_control_for(TtlSpec, conversation), TailSkip)
    },
    ?BUILD_BODY_PIPELINE(Base, [
        fun(B) -> maybe_add_system(B, SystemPrompt, CacheStrategy,
                                   cache_control_for(TtlSpec, system)) end,
        fun(B) -> maybe_add_tools(B, Options, CacheStrategy,
                                  cache_control_for(TtlSpec, tools), Config) end,
        fun(B) -> maybe_add_web_search(B, Config) end,
        fun(B) -> maybe_add_tool_choice(B, beamai_chat_request:options(Request)) end,
        fun(B) -> maybe_add_thinking(B, Config) end,
        fun(B) -> maybe_add_temperature(B, Config) end,
        fun(B) -> maybe_add_top_p(B, Config) end,
        fun(B) -> maybe_add_top_k(B, Config) end,
        fun(B) -> maybe_add_stop_sequences(B, Config, beamai_chat_request:options(Request)) end,
        fun(B) -> maybe_add_metadata(B, Config) end,
        fun(B) -> beamai_llm_provider_common:maybe_add_params(B, Config, [
            {service_tier, <<"service_tier">>},
            {inference_geo, <<"inference_geo">>}
        ]) end,
        fun(B) -> maybe_add_stream(B, beamai_chat_request:options(Request)) end
    ]).

%% @private 添加系统提示
%% 命中 system 缓存策略时，将 system 转为带 cache_control 的 text block 列表，
%% 否则保持为纯字符串。
maybe_add_system(Body, undefined, _Strategy, _CC) -> Body;
maybe_add_system(Body, SystemPrompt, Strategy, CC) ->
    case caches_system(Strategy) of
        true ->
            Body#{<<"system">> => [#{
                <<"type">> => <<"text">>,
                <<"text">> => SystemPrompt,
                <<"cache_control">> => CC
            }]};
        false ->
            Body#{<<"system">> => SystemPrompt}
    end.

%% @private 添加工具定义
%% 命中 tools 缓存策略时，在最后一个 tool 上注入 cache_control，
%% 该断点之前的所有 tools 定义将被缓存。
%% strict 工具走 anthropic_strict（beamai_llm_tool_adapter，配置 strict_tools 对全部开）。
maybe_add_tools(Body, #{tools := Tools}, Strategy, CC, Config) when Tools =/= [] ->
    Formatted = beamai_llm_tool_adapter:to_anthropic(
                  Tools, beamai_llm_provider_common:strict_tool_opts(Config)),
    Final = case caches_tools(Strategy) of
        true -> add_cache_control_to_last(Formatted, CC);
        false -> Formatted
    end,
    Body#{<<"tools">> => Final};
maybe_add_tools(Body, _, _Strategy, _CC, _Config) ->
    Body.

%% @private 添加 tool_choice（Anthropic 格式）
%% 支持: auto | any | none | {tool, Name}
maybe_add_tool_choice(Body, #{tool_choice := auto}) ->
    Body#{<<"tool_choice">> => #{<<"type">> => <<"auto">>}};
maybe_add_tool_choice(Body, #{tool_choice := any}) ->
    Body#{<<"tool_choice">> => #{<<"type">> => <<"any">>}};
maybe_add_tool_choice(Body, #{tool_choice := none}) ->
    Body#{<<"tool_choice">> => #{<<"type">> => <<"none">>}};
maybe_add_tool_choice(Body, #{tool_choice := {tool, Name}}) when is_binary(Name) ->
    Body#{<<"tool_choice">> => #{<<"type">> => <<"tool">>, <<"name">> => Name}};
maybe_add_tool_choice(Body, #{tool_choice := Choice}) when is_map(Choice) ->
    %% 直接传入 map 格式（高级用法）
    Body#{<<"tool_choice">> => Choice};
maybe_add_tool_choice(Body, _) ->
    Body.

%% @private 添加 Extended Thinking 配置
%% Config 中 thinking => #{type => enabled, budget_tokens => N}
%% 或简写 thinking => N（budget_tokens 数值）
maybe_add_thinking(Body, #{thinking := #{type := enabled, budget_tokens := Budget}}) ->
    Body#{<<"thinking">> => #{<<"type">> => <<"enabled">>, <<"budget_tokens">> => Budget}};
maybe_add_thinking(Body, #{thinking := #{type := disabled}}) ->
    Body#{<<"thinking">> => #{<<"type">> => <<"disabled">>}};
maybe_add_thinking(Body, #{thinking := #{type := adaptive}}) ->
    Body#{<<"thinking">> => #{<<"type">> => <<"adaptive">>}};
maybe_add_thinking(Body, #{thinking := Budget}) when is_integer(Budget), Budget >= 1024 ->
    Body#{<<"thinking">> => #{<<"type">> => <<"enabled">>, <<"budget_tokens">> => Budget}};
maybe_add_thinking(Body, _) ->
    Body.

%% @private 添加温度参数
maybe_add_temperature(Body, #{temperature := T}) when is_number(T) ->
    Body#{<<"temperature">> => T};
maybe_add_temperature(Body, _) ->
    Body.

%% @private 添加 top_p 参数
maybe_add_top_p(Body, #{top_p := P}) when is_number(P) ->
    Body#{<<"top_p">> => P};
maybe_add_top_p(Body, _) ->
    Body.

%% @private 添加 top_k 参数
maybe_add_top_k(Body, #{top_k := K}) when is_integer(K) ->
    Body#{<<"top_k">> => K};
maybe_add_top_k(Body, _) ->
    Body.

%% @private 添加停止序列（从 Config 或 Request 获取）
maybe_add_stop_sequences(Body, Config, Options) ->
    case maps:get(stop_sequences, Options, maps:get(stop_sequences, Config, undefined)) of
        undefined -> Body;
        Seqs when is_list(Seqs), Seqs =/= [] ->
            Body#{<<"stop_sequences">> => Seqs};
        _ -> Body
    end.

%% @private 添加元数据（user_id 等）
maybe_add_metadata(Body, #{metadata := Meta}) when is_map(Meta), map_size(Meta) > 0 ->
    Body#{<<"metadata">> => Meta};
maybe_add_metadata(Body, _) ->
    Body.

%% @private 添加流式标志
maybe_add_stream(Body, #{stream := true}) -> Body#{<<"stream">> => true};
maybe_add_stream(Body, _) -> Body.

%%====================================================================
%% Prompt 缓存（cache_control 注入）
%%====================================================================

%% @private 解析缓存策略与 TTL 规格
%%
%% Config 中 cache_control 可为：
%%   - none | system_only | tools_only | system_and_tools | conversation | full（原子）
%%     full = system_and_tools + conversation：tools 末尾、system、最后一条消息各一个断点（共 3 个，
%%     Anthropic 上限 4）。多轮 Agent 用它：同一会话续读整段历史，换会话 / 换任务时
%%     system + tools 这段前缀仍能命中（conversation 单独用时，新会话的第一条请求整段未命中）。
%%   - #{strategy => 上述原子, ttl => Ttl}，Ttl 两种形状：
%%     * 标量 <<"5m">> | <<"1h">>：所有断点同一档（老用法）；
%%     * 按断点给档的 map：键 tools / system / conversation，缺键或 undefined = 5 分钟
%%       （cache_control 不带 ttl）。典型 `#{system => <<"1h">>, conversation => <<"5m">>}'：
%%       前缀 1h、对话尾巴 5m——尾巴每轮被取代，付 1h 的 2× 写入费纯亏。
%%
%% 服务端规则：**长 TTL 的断点必须排在短 TTL 之前**（渲染顺序 tools → system →
%% messages）。build_request_body 只按**实际打上的**断点校验次序，违者与 map 含未知键
%% 一样返回 `{error, {invalid_request, #{reason => invalid_cache_ttl}}}'，不等服务端 400。
%%
%% 另有顶层 `cache_tail_skip => N'（缺省 0，可单次给）：对话断点往前挪 N 条，打在倒数
%% 第 N+1 条消息上；条数不够则不打（**不回落到最后一条**）。给「前面几条不变、最后一条
%% 每次都变」的请求用（续写：N = 1），对照 clj-agent `:cache-tail-skip`。
%%
%% 返回 {Strategy, TtlSpec}。
-spec parse_cache_strategy(map()) -> {atom(), undefined | binary() | map()}.
parse_cache_strategy(Config) ->
    case maps:get(cache_control, Config, none) of
        #{strategy := Strategy} = Spec ->
            {Strategy, maps:get(ttl, Spec, undefined)};
        Strategy when is_atom(Strategy) ->
            {Strategy, undefined}
    end.

%% @private 某个断点的 cache_control 值
cache_control_for(TtlSpec, Slot) ->
    case ttl_for(TtlSpec, Slot) of
        undefined -> #{<<"type">> => <<"ephemeral">>};
        Ttl -> #{<<"type">> => <<"ephemeral">>, <<"ttl">> => Ttl}
    end.

%% @private 断点 TTL：map 按 slot 取，否则标量即全部同档
ttl_for(Spec, Slot) when is_map(Spec) -> maps:get(Slot, Spec, undefined);
ttl_for(Spec, _Slot) -> Spec.

%% @private TTL 长短序：1h > 5m / 缺省
ttl_rank(<<"1h">>) -> 1;
ttl_rank(_) -> 0.

%% @private 各策略打的断点（按渲染顺序 tools → system → messages）
strategy_slots(system_only) -> [system];
strategy_slots(tools_only) -> [tools];
strategy_slots(system_and_tools) -> [tools, system];
strategy_slots(conversation) -> [conversation];
strategy_slots(full) -> [tools, system, conversation];
strategy_slots(_) -> [].

%% @private 校验 TTL：map 只认三个断点键；实际打上的断点里长 TTL 必须在短 TTL 之前
validate_cache_ttl(Strategy, Spec, Present) ->
    case is_map(Spec) of
        true ->
            case maps:keys(Spec) -- [tools, system, conversation] of
                [] -> ok;
                Bad ->
                    beamai_llm_provider_common:invalid_request(#{
                        reason => invalid_cache_ttl, unknown_keys => Bad,
                        message => <<"cache_control ttl map only accepts tools / system / conversation">>})
            end;
        false ->
            ok
    end,
    Slots = [S || S <- strategy_slots(Strategy), maps:get(S, Present, false)],
    check_ttl_order([{S, ttl_for(Spec, S)} || S <- Slots], Spec).

check_ttl_order([{A, TA}, {B, TB} = Next | Rest], Spec) ->
    case ttl_rank(TA) < ttl_rank(TB) of
        true ->
            beamai_llm_provider_common:invalid_request(#{
                reason => invalid_cache_ttl, before => A, later => B, ttl => Spec,
                message => <<"cache_control ttl order: a longer TTL must come before a shorter one "
                             "(render order tools -> system -> messages)">>});
        false ->
            check_ttl_order([Next | Rest], Spec)
    end;
check_ttl_order(_, _Spec) ->
    ok.

%% @private 是否用到 1h TTL（决定要不要带 extended-cache-ttl beta 头）
uses_extended_ttl(Config) ->
    try parse_cache_strategy(Config) of
        {Strategy, Spec} ->
            lists:any(fun(S) -> ttl_for(Spec, S) =:= <<"1h">> end, strategy_slots(Strategy))
    catch _:_ -> false
    end.

%% @private 顶层 cache_tail_skip（缺省 0），不是非负整数即非法请求
cache_tail_skip(Config) ->
    case maps:get(cache_tail_skip, Config, 0) of
        N when is_integer(N), N >= 0 -> N;
        Other ->
            beamai_llm_provider_common:invalid_request(#{
                reason => invalid_cache_tail_skip, cache_tail_skip => Other,
                message => <<"cache_tail_skip must be a non-negative integer">>})
    end.

%% @private 对话断点打在哪条消息上（1 起的下标）；条数不够返回 none
conversation_index(Messages, TailSkip) ->
    case length(Messages) - TailSkip of
        N when N >= 1 -> N;
        _ -> none
    end.

%% @private 是否缓存 system 提示
caches_system(system_only) -> true;
caches_system(system_and_tools) -> true;
caches_system(full) -> true;
caches_system(_) -> false.

%% @private 是否缓存 tools 定义
caches_tools(tools_only) -> true;
caches_tools(system_and_tools) -> true;
caches_tools(full) -> true;
caches_tools(_) -> false.

%% @private 在列表最后一个元素（map）上注入 cache_control
add_cache_control_to_last([], _CC) -> [];
add_cache_control_to_last(List, CC) ->
    {Init, [Last]} = lists:split(length(List) - 1, List),
    Init ++ [Last#{<<"cache_control">> => CC}].

%% @private conversation 策略：在最后一条（cache_tail_skip = N 时倒数第 N+1 条）消息的
%% 末尾内容块上注入 cache_control，使截至该处的会话历史被缓存（增量缓存）。
apply_conversation_cache(Messages, Strategy, CC, TailSkip) when
    Messages =/= [], (Strategy =:= conversation orelse Strategy =:= full) ->
    case conversation_index(Messages, TailSkip) of
        none ->
            Messages;
        Idx ->
            {Init, [Target | Rest]} = lists:split(Idx - 1, Messages),
            Init ++ [cache_last_content_block(Target, CC) | Rest]
    end;
apply_conversation_cache(Messages, _Strategy, _CC, _TailSkip) ->
    Messages.

%% @private 在单条消息的最后一个内容块上注入 cache_control
%% content 为字符串时先转为单个 text block。
cache_last_content_block(#{<<"content">> := Content} = Msg, CC) when is_binary(Content) ->
    Msg#{<<"content">> => [#{
        <<"type">> => <<"text">>, <<"text">> => Content, <<"cache_control">> => CC
    }]};
cache_last_content_block(#{<<"content">> := Blocks} = Msg, CC) when is_list(Blocks), Blocks =/= [] ->
    Msg#{<<"content">> => add_cache_control_to_last(Blocks, CC)};
cache_last_content_block(Msg, _CC) ->
    Msg.

%%====================================================================
%% 内置 Web Search 工具（P2）
%%====================================================================

%% @private 注入 Anthropic 内置 Web Search 工具
%%
%% Config 中 web_search 可为：
%%   - true（启用，使用默认配置）
%%   - #{max_uses => N, allowed_domains => [...], blocked_domains => [...],
%%       user_location => Map}
%%
%% 该工具追加到 tools 列表（与用户自定义工具共存）。
maybe_add_web_search(Body, #{web_search := false}) -> Body;
maybe_add_web_search(Body, #{web_search := WebSearch}) ->
    Tool = build_web_search_tool(WebSearch),
    Existing = maps:get(<<"tools">>, Body, []),
    Body#{<<"tools">> => Existing ++ [Tool]};
maybe_add_web_search(Body, _) ->
    Body.

%% @private 构建 web search 工具定义
build_web_search_tool(Opts) when is_map(Opts) ->
    Base = #{<<"type">> => <<"web_search_20250305">>, <<"name">> => <<"web_search">>},
    beamai_llm_provider_common:maybe_add_params(Base, Opts, [
        {max_uses, <<"max_uses">>},
        {allowed_domains, <<"allowed_domains">>},
        {blocked_domains, <<"blocked_domains">>},
        {user_location, <<"user_location">>}
    ]);
build_web_search_tool(_) ->
    #{<<"type">> => <<"web_search_20250305">>, <<"name">> => <<"web_search">>}.
