%%%-------------------------------------------------------------------
%%% @doc 阿里云 DashScope (百炼) LLM Provider 实现
%%%
%%% 支持阿里云百炼平台的 DashScope 原生 API。
%%% 使用 beamai_llm_http_client 处理公共 HTTP 逻辑。
%%%
%%% API 文档: https://help.aliyun.com/zh/model-studio/text-generation
%%%
%%% API 端点:
%%%   - 文本生成: POST https://dashscope.aliyuncs.com/api/v1/services/aigc/text-generation/generation
%%%   - 多模态生成: POST https://dashscope.aliyuncs.com/api/v1/services/aigc/multimodal-generation/generation
%%%
%%% 支持的模型:
%%%   - qwen-max (旗舰模型)
%%%   - qwen-plus (均衡推荐)
%%%   - qwen-turbo (快速低成本)
%%%   - qwen-vl-plus (视觉语言)
%%%   - 其他通义千问系列模型
%%%
%%% 特性:
%%%   - 同步对话补全
%%%   - 流式输出 (SSE)
%%%   - 工具调用 (Function Calling)
%%%   - 联网搜索
%%%   - 思考模式：`enable_thinking => boolean()'，或 `thinking => enabled | disabled |
%%%     #{type => enabled | disabled}' → `parameters.enable_thinking'（显式
%%%     enable_thinking 优先；都没给就不写，由模型缺省决定）。思考内容（流式与非流式
%%%     的 `reasoning_content'）进 response metadata 的 reasoning_content
%%%   - `extra_parameters => map()'：原样并入 `parameters'（最后一步，可覆盖库生成的键；
%%%     原生 API 私有字段如 `thinking_budget' 的逃生通道）
%%%
%%% 使用方式:
%%% ```
%%% ApiKey = os:getenv("DASHSCOPE_API_KEY"),
%%% Config = beamai_chat_model:create(dashscope, #{
%%%     api_key => list_to_binary(ApiKey),
%%%     model => <<"qwen-plus">>
%%% }),
%%% {ok, Response} = beamai_chat_model:chat(Config, [#{role => user, content => <<"你好">>}]).
%%% ```
%%%
%%% @end
%%%-------------------------------------------------------------------
-module(beamai_llm_provider_dashscope).
-behaviour(beamai_llm_provider_behaviour).

-include_lib("beamai_core/include/beamai_common.hrl").

%% Behaviour 回调
-export([name/0, default_config/0, validate_config/1]).
-export([chat/2, stream_chat/3]).
-export([base_url/1, endpoint/2, headers/2, body/2, parser/1,
         stream_accumulator/1, stream_finalizer/1]).
-export([supports_tools/0, supports_streaming/0]).

%% 默认值 - DashScope 原生 API
-define(DASHSCOPE_BASE_URL, <<"https://dashscope.aliyuncs.com">>).
-define(DASHSCOPE_TEXT_ENDPOINT, <<"/api/v1/services/aigc/text-generation/generation">>).
-define(DASHSCOPE_MULTIMODAL_ENDPOINT, <<"/api/v1/services/aigc/multimodal-generation/generation">>).
-define(DASHSCOPE_MODEL, <<"qwen-plus">>).
-define(DASHSCOPE_CONNECT_TIMEOUT, 10000).
-define(DASHSCOPE_MAX_TOKENS, 4096).
-define(DASHSCOPE_TEMPERATURE, 0.7).

%%====================================================================
%% Behaviour 回调实现
%%====================================================================

name() -> <<"DashScope">>.

default_config() ->
    #{
        base_url => ?DASHSCOPE_BASE_URL,
        model => ?DASHSCOPE_MODEL,
        timeout => beamai_llm_provider_common:default_timeout(dashscope),
        max_tokens => ?DASHSCOPE_MAX_TOKENS,
        temperature => ?DASHSCOPE_TEMPERATURE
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
%% 流式累加结果经 finalize_dashscope_stream 重建为 DashScope 原始格式后解析，
%% 使流式响应与同步模式一致（统一 beamai_chat_response，含工具调用与 usage）。
stream_chat(Config, Request, Callback) ->
    beamai_llm_http_provider:stream_chat(?MODULE, Config, Request, Callback).

%%====================================================================
%% 声明式回调：底层信息（怎么发由 beamai_llm_http_provider 统一负责）
%%====================================================================

base_url(_Config) -> ?DASHSCOPE_BASE_URL.

%% VL 模型走多模态端点
endpoint(Config, _Request) -> get_endpoint(Config).

%% 流式要额外的 SSE 开关头——所以 headers 回调带 Request
headers(Config, Request) -> build_headers(Config, beamai_chat_request:is_stream(Request)).

body(Config, Request) -> build_request_body(Config, Request).

parser(_Config) -> beamai_llm_response_parser:parser_dashscope().

stream_accumulator(_Config) -> fun accumulate_event/2.

stream_finalizer(_Config) -> fun finalize_dashscope_stream/1.

%%====================================================================
%% 请求构建（DashScope 原生格式）
%%====================================================================

%% @private 根据模型选择端点
%% VL 模型使用多模态端点
get_endpoint(#{model := Model}) ->
    case is_multimodal_model(Model) of
        true -> ?DASHSCOPE_MULTIMODAL_ENDPOINT;
        false -> ?DASHSCOPE_TEXT_ENDPOINT
    end;
get_endpoint(_) ->
    ?DASHSCOPE_TEXT_ENDPOINT.

%% @private 判断是否为多模态模型
is_multimodal_model(Model) when is_binary(Model) ->
    case binary:match(Model, [<<"-vl">>, <<"-audio">>, <<"-omni">>]) of
        nomatch -> false;
        _ -> true
    end;
is_multimodal_model(_) ->
    false.


%% @private 构建请求头
%% DashScope 原生 API 流式输出需要 X-DashScope-SSE 头
build_headers(#{api_key := ApiKey}, IsStream) ->
    BaseHeaders = [
        {<<"Authorization">>, <<"Bearer ", ApiKey/binary>>},
        {<<"Content-Type">>, <<"application/json">>}
    ],
    case IsStream of
        true -> [{<<"X-DashScope-SSE">>, <<"enable">>} | BaseHeaders];
        false -> BaseHeaders
    end.


%% @private 构建请求体 - DashScope 原生格式
%% 格式: {model, input: {messages}, parameters: {...}}
build_request_body(Config, Request) ->
    Messages = beamai_chat_request:messages(Request),

    %% 构建 input 对象
    Input = #{
        <<"messages">> => beamai_llm_message_adapter:to_openai(Messages)
    },

    %% 构建 parameters 对象
    Parameters = build_parameters(Config, Request),

    #{
        <<"model">> => maps:get(model, Config, ?DASHSCOPE_MODEL),
        <<"input">> => Input,
        <<"parameters">> => Parameters
    }.

%% @private 构建 parameters 对象
build_parameters(Config, Request) ->
    Base = #{
        <<"result_format">> => <<"message">>,
        <<"max_tokens">> => maps:get(max_tokens, Config, ?DASHSCOPE_MAX_TOKENS),
        <<"temperature">> => maps:get(temperature, Config, ?DASHSCOPE_TEMPERATURE)
    },
    build_parameters_pipeline(Base, Config, Request).

%% @private parameters 构建管道
build_parameters_pipeline(Params, Config, Request) ->
    ?BUILD_BODY_PIPELINE(Params, [
        fun(P) -> maybe_add_stream_param(P, beamai_chat_request:options(Request)) end,
        fun(P) -> maybe_add_tools_param(P, beamai_chat_request:options(Request)) end,
        fun(P) -> maybe_add_top_p_param(P, Config) end,
        fun(P) -> maybe_add_enable_search_param(P, Config) end,
        fun(P) -> maybe_add_tool_choice_param(P, beamai_chat_request:options(Request)) end,
        fun(P) -> maybe_add_thinking_param(P, Config) end,
        fun(P) -> maybe_add_extra_parameters(P, Config) end
    ]).

%% @private 思考开关 → 原生 parameters.enable_thinking
%% 原生 API 只有这一种写法；显式 enable_thinking 压过 thinking。
maybe_add_thinking_param(Params, #{enable_thinking := V}) when is_boolean(V) ->
    Params#{<<"enable_thinking">> => V};
maybe_add_thinking_param(Params, Config) ->
    case thinking_switch(maps:get(thinking, Config, undefined)) of
        undefined -> Params;
        V -> Params#{<<"enable_thinking">> => V}
    end.

thinking_switch(#{type := T}) -> thinking_switch(T);
thinking_switch(#{<<"type">> := T}) -> thinking_switch(T);
thinking_switch(enabled) -> true;
thinking_switch(<<"enabled">>) -> true;
thinking_switch(true) -> true;
thinking_switch(disabled) -> false;
thinking_switch(<<"disabled">>) -> false;
thinking_switch(false) -> false;
thinking_switch(_) -> undefined.

%% @private extra_parameters 原样并入 parameters（atom 键转 binary）
maybe_add_extra_parameters(Params, #{extra_parameters := Extra}) when is_map(Extra) ->
    maps:fold(fun(K, V, Acc) -> Acc#{key_bin(K) => V} end, Params, Extra);
maybe_add_extra_parameters(Params, _) ->
    Params.

key_bin(K) when is_atom(K) -> atom_to_binary(K, utf8);
key_bin(K) when is_list(K) -> unicode:characters_to_binary(K);
key_bin(K) -> K.

%% @private 添加流式参数
maybe_add_stream_param(Params, #{stream := true}) ->
    Params#{<<"incremental_output">> => true};
maybe_add_stream_param(Params, _) ->
    Params.

%% @private 添加工具定义
maybe_add_tools_param(Params, #{tools := Tools}) when Tools =/= [] ->
    %% DashScope 原生 API 不认 strict：原 schema 发送
    FormattedTools = beamai_llm_tool_adapter:to_openai(Tools, #{strict_supported => false}),
    Params#{<<"tools">> => FormattedTools};
maybe_add_tools_param(Params, _) ->
    Params.

%% @private 添加 top_p 参数
maybe_add_top_p_param(Params, #{top_p := TopP}) ->
    Params#{<<"top_p">> => TopP};
maybe_add_top_p_param(Params, _) ->
    Params.

%% @private 添加联网搜索参数
maybe_add_enable_search_param(Params, #{enable_search := true}) ->
    Params#{<<"enable_search">> => true};
maybe_add_enable_search_param(Params, _) ->
    Params.

%% @private 添加 tool_choice 参数
maybe_add_tool_choice_param(Params, #{tool_choice := ToolChoice}) ->
    Params#{<<"tool_choice">> => ToolChoice};
maybe_add_tool_choice_param(Params, _) ->
    Params.

%%====================================================================
%% 流式事件累加（DashScope 原生格式）
%%====================================================================

%% @private DashScope 事件累加器
%% DashScope SSE 格式与 OpenAI 略有不同，数据在 output.choices 下
accumulate_event(#{<<"output">> := Output} = Event, Acc) ->
    accumulate_output_event(Output, Event, Acc);

%% 兼容增量输出格式（output.text 直接累加）
accumulate_event(#{<<"choices">> := [#{<<"delta">> := Delta} | _]} = Event, Acc) ->
    %% 兼容 OpenAI 风格的流式格式
    Content = maps:get(<<"content">>, Delta, <<>>),
    FinishReason = extract_finish_reason_openai(Event, Acc),
    accumulate_content(Content, FinishReason, Event, Acc);

%% 流中途的错误事件（原生格式：顶层 code / message，没有 output）
accumulate_event(#{<<"code">> := Code, <<"message">> := _} = Event, Acc)
  when is_binary(Code), Code =/= <<>> ->
    Acc#{stream_error => Event};

accumulate_event(_, Acc) ->
    Acc.

%% @private 累加 output 格式的事件
accumulate_output_event(#{<<"choices">> := [Choice | _]}, Event, Acc) ->
    Message = maps:get(<<"message">>, Choice, #{}),
    Content = maps:get(<<"content">>, Message, <<>>),
    FinishReason = maps:get(<<"finish_reason">>, Choice, maps:get(finish_reason, Acc)),

    %% 累加工具调用与思考内容（空串不算：百炼同块常带 "" 的另一格）
    NewAcc = accumulate_reasoning(maps:get(<<"reasoning_content">>, Message, <<>>),
                                  accumulate_tool_calls(Message, Acc)),
    accumulate_content(Content, FinishReason, Event, NewAcc);

%% 旧格式：text 直接在 output 下
accumulate_output_event(#{<<"text">> := Text} = Output, Event, Acc) ->
    FinishReason = maps:get(<<"finish_reason">>, Output, maps:get(finish_reason, Acc)),
    accumulate_content(Text, FinishReason, Event, Acc);

accumulate_output_event(_, _, Acc) ->
    Acc.

%% @private 累加内容
accumulate_content(Content, FinishReason, Event, Acc) ->
    AccContent = maps:get(content, Acc, <<>>),
    NewContent = <<AccContent/binary, (beamai_utils:ensure_binary(Content))/binary>>,

    Acc#{
        id => maps:get(<<"request_id">>, Event, maps:get(id, Acc, <<>>)),
        content => NewContent,
        finish_reason => beamai_utils:ensure_binary(FinishReason),
        usage => extract_usage(Event, Acc)
    }.

%% @private 累加思考内容（incremental_output：每块是增量）
accumulate_reasoning(RC, Acc) when is_binary(RC), RC =/= <<>> ->
    Acc#{reasoning_content => <<(maps:get(reasoning_content, Acc, <<>>))/binary, RC/binary>>};
accumulate_reasoning(_, Acc) ->
    Acc.

%% @private 累加工具调用（处理流式工具调用）
accumulate_tool_calls(#{<<"tool_calls">> := Calls}, Acc) when is_list(Calls) ->
    ExistingCalls = maps:get(tool_calls, Acc, []),
    %% 合并工具调用（按 index 或 id 累加 arguments）
    NewCalls = merge_tool_calls(ExistingCalls, Calls),
    Acc#{tool_calls => NewCalls};
accumulate_tool_calls(_, Acc) ->
    Acc.

%% @private 合并工具调用
merge_tool_calls(Existing, New) ->
    lists:foldl(fun(Call, Acc) ->
        Index = maps:get(<<"index">>, Call, 0),
        merge_single_tool_call(Acc, Index, Call)
    end, Existing, New).

%% @private 合并单个工具调用
%% 优化：将嵌套逻辑拆分为独立函数
merge_single_tool_call(Calls, Index, NewCall) ->
    case Index < length(Calls) of
        true ->
            update_call_at_index(Calls, Index, NewCall);
        false ->
            Calls ++ [beamai_llm_provider_common:parse_single_tool_call(NewCall)]
    end.

%% @private 更新指定索引位置的工具调用
%% 将 lists:map + lists:zip 的复杂逻辑提取为独立函数
-spec update_call_at_index([map()], non_neg_integer(), map()) -> [map()].
update_call_at_index(Calls, TargetIndex, NewCall) ->
    {Updated, _} = lists:mapfoldl(
        fun(Call, CurrentIndex) ->
            NewValue = case CurrentIndex of
                TargetIndex -> merge_call_data(Call, NewCall);
                _ -> Call
            end,
            {NewValue, CurrentIndex + 1}
        end,
        0,
        Calls
    ),
    Updated.

%% @private 合并调用数据
merge_call_data(Existing, New) ->
    Func = maps:get(<<"function">>, New, #{}),
    NewArgs = maps:get(<<"arguments">>, Func, <<>>),
    ExistingArgs = maps:get(arguments, Existing, <<>>),
    Existing#{
        arguments => <<ExistingArgs/binary, NewArgs/binary>>
    }.

%% @private 提取 OpenAI 格式的完成原因
extract_finish_reason_openai(#{<<"choices">> := [Choice | _]}, Acc) ->
    maps:get(<<"finish_reason">>, Choice, maps:get(finish_reason, Acc));
extract_finish_reason_openai(_, Acc) ->
    maps:get(finish_reason, Acc).

%% @private 提取 usage
extract_usage(#{<<"usage">> := Usage}, _Acc) ->
    %% DashScope 使用 input_tokens/output_tokens
    #{
        prompt_tokens => maps:get(<<"input_tokens">>, Usage, 0),
        completion_tokens => maps:get(<<"output_tokens">>, Usage, 0),
        total_tokens => maps:get(<<"total_tokens">>, Usage, 0)
    };
extract_usage(_, Acc) ->
    maps:get(usage, Acc, #{}).

%%====================================================================
%% 流式终结（重建 DashScope 原始格式 → 统一响应）
%%====================================================================

%% @private 将流式累加结果转换为统一响应
%% 把累加的 content / tool_calls / finish_reason / usage 重建为 DashScope
%% 原始响应结构，再交给 from_dashscope 解析，使流式与同步结构完全一致。
-spec finalize_dashscope_stream(map()) -> {ok, map()} | {error, term()}.
finalize_dashscope_stream(#{stream_error := Error}) ->
    {error, {api_error, Error}};
finalize_dashscope_stream(Acc) ->
    Message0 = #{
        <<"role">> => <<"assistant">>,
        <<"content">> => maps:get(content, Acc, <<>>)
    },
    Message1 = case maps:get(tool_calls, Acc, []) of
        [] -> Message0;
        Calls -> Message0#{<<"tool_calls">> => [rebuild_raw_tool_call(C) || C <- Calls]}
    end,
    Message = case maps:get(reasoning_content, Acc, <<>>) of
        <<>> -> Message1;
        RC -> Message1#{<<"reasoning_content">> => RC}
    end,
    %% 原生流没有 [DONE]，正常结束的最后一个事件必带 finish_reason；
    %% 缺了（或一直是 "null"）就是被截断
    FinishReason = beamai_llm_provider_common:stream_finish_reason(
                     Acc, <<"stop">>, <<"length">>),
    AccUsage = maps:get(usage, Acc, #{}),
    Raw = #{
        <<"request_id">> => maps:get(id, Acc, <<>>),
        <<"output">> => #{
            <<"choices">> => [#{
                <<"message">> => Message,
                <<"finish_reason">> => FinishReason
            }]
        },
        <<"usage">> => #{
            <<"input_tokens">> => maps:get(prompt_tokens, AccUsage, 0),
            <<"output_tokens">> => maps:get(completion_tokens, AccUsage, 0),
            <<"total_tokens">> => maps:get(total_tokens, AccUsage, 0)
        }
    },
    beamai_llm_response_parser:from_dashscope(Raw).

%% @private 将累加器中的工具调用（#{id, name, arguments}）重建为 OpenAI 原始格式
rebuild_raw_tool_call(#{id := Id, name := Name, arguments := Args}) ->
    #{
        <<"id">> => Id,
        <<"type">> => <<"function">>,
        <<"function">> => #{<<"name">> => Name, <<"arguments">> => Args}
    };
rebuild_raw_tool_call(Call) when is_map(Call) ->
    %% 兼容已是原始格式的情况
    Call.
