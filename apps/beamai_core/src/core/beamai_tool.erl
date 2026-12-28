%%%-------------------------------------------------------------------
%%% @doc 工具定义：处理器、参数、超时、重试、Schema 生成
%%%
%%% 定义 ChatClient 可调用的工具单元，支持：
%%% - 多种处理器形式（fun/1, fun/2, {M,F}, {M,F,A}）
%%% - 参数 Schema 声明与 JSON Schema 转换
%%% - 超时和重试策略
%%% - 生成 OpenAI / Anthropic 格式的 tool schema
%%% - tag 字段用于工具分组
%%%
%%% @end
%%%-------------------------------------------------------------------
-module(beamai_tool).

%% handler 执行的内置缺省：**不设超时**。
%%
%% 框架不替用户决定何时放弃一个工具——它无从知道某个调用「多久算太久」。
%% 只有用户声明了超时元信息（tool_spec 的 timeout，或 ToolCallingManager 构造时
%% 的 tool_timeout）才真的限时。缺省下工具跑多久就等多久，要不要杀由用户决定。
-define(DEFAULT_TOOL_TIMEOUT, infinity).

%% API - 创建

%% 进程字典标记：当前进程是一个工具独占的可丢弃 worker（见 call_handler/4）
-define(ISOLATED_KEY, '$beamai_tool_isolated_worker').
-export([mark_isolated_worker/0]).
-export([new/2, new/3]).
-export([validate/1]).
-export([valid_name/1, sanitize_name/1]).

%% API - 调用
-export([invoke/2, invoke/3]).

%% API - Schema 转换
-export([to_tool_spec/1]).
-export([to_tool_schema/1, to_tool_schema/2]).

%% API - 查询
-export([get_name/1]).
-export([get_tag/1, has_tag/2]).
-export([is_serial/1]).
-export([is_sensitive/1]).
-export([is_return_direct/1]).
-export([requires_confirmation/1]).

%% API - 工具调用协议
-export([parse_tool_call/1, encode_result/1, result_content/1, result_text/1]).
-export([redact_result/2, result_size/2]).

%% API - 从模块加载
-export([from_module/1]).

%% Types
-export_type([tool_spec/0, handler/0, tool_result/0,
              args/0, parameters_schema/0, param_spec/0, content_part/0,
              result_content/0]).

-type tool_spec() :: #{
    name := binary(),
    handler := handler(),
    description => binary(),
    parameters => parameters_schema(),
    tag => binary() | [binary()],
    %% timeout：handler 执行的硬上限（毫秒），**缺省 infinity（不限时）**。
    %% 声明了才限时——到点 kill 执行进程、归一为 transient 的 tool_timeout 错误。
    %% 不声明即无限等待：框架不替调用者判断「多久算太久」。
    timeout => pos_integer() | infinity,
    %% retry：仅对 transient 类错误重试（见 beamai_tool_error），指数退避。
    %% true 用缺省 #{max_retries=>2, initial_delay_ms=>200}；opt-in 即承诺幂等。
    %% 兼容旧 #{max, delay} 形态。
    retry => boolean()
           | #{max_retries => non_neg_integer(), initial_delay_ms => non_neg_integer()}
           | #{max => integer(), delay => integer()},
    %% serial：标记有副作用、需顺序执行的工具。批内任一工具 serial → 整批退化串行
    %% （副作用要顺序，部分并行会改变相对时序）。缺省 false。
    serial => boolean(),
    %% sensitive：标记敏感工具，beamai_filters:approval_filter 据此拦截审批。缺省 false。
    sensitive => boolean(),
    %% 参数校验开关（见 beamai_tool_schema）：**缺省开**——执行前按 parameters
    %% 边界强转（"3" → 3）、补 default、校验，handler 收到的是强转后的参数；
    %% 有 input_schema 时按外来 schema 放行优先地校验。false 关闭（旧行为：原样透传）。
    strict_args => boolean(),
    %% 外来 JSON Schema（MCP / 内联工具，binary 或 atom key）：**原样**发给模型，
    %% 运行时按 lenient（放行优先）校验、不强转。与 parameters 同时给时以它为准。
    input_schema => map(),
    %% 作者补充校验：在声明校验通过后、对强转后的参数调用；ok | true 通过，
    %% {error, 理由（binary 或 binary 列表）} | false 拒绝。只能收紧、不能放宽。
    args_validator => fun((args()) -> ok | true | false | {error, term()}),
    %% provider 感知的 strict（designs/tool_schema_wire.md §2）：true ⇒ 适配器按 provider
    %% 选方言（OpenAI Chat / Responses ⇒ openai_strict，Anthropic ⇒ anthropic_strict）
    %% 并带 "strict": true；不认 strict 的 provider 原样发。false 压过 provider 配置
    %% strict_tools => true。缺省不设（跟随 provider 的 strict_tools，缺省关）。
    strict => boolean(),
    %% 强制 wire 方言（见 beamai_tool_dialect）：由适配器应用，与 strict 同时给以它为准；
    %% 只有它是该 provider 的原生 strict 方言时才带 strict。default = 原样、不 strict。
    %% 转换失败（open object 等）则原样发、不带 strict（logger:warning）。
    dialect => default | openai_strict | anthropic_strict | gemini,
    %% 调用示例（只发 Anthropic 的 input_examples）：validate/1 用运行时校验器逐个校验
    input_examples => [map()],
    %% 原样并进对应 provider 的工具对象（eager_input_streaming、defer_loading、
    %% allowed_callers、cache_control 等）；name / description / schema / strict 不被覆盖
    wire_extra => #{anthropic => map(), openai => map()},
    %% 执行权限声明（当前是元数据/审计约定；运行时 filter 可据此拦截）。
    permissions => #{
        filesystem => boolean(),
        network => boolean(),
        process => boolean(),
        env => boolean()
    },
    %% 工具结果送回模型前的硬上限（按 JSON/文本编码后的 byte size）。
    max_result_bytes => pos_integer(),
    %% 结果 redaction：正则 + replacement，顺序应用于 encode_result 后的文本。
    result_redaction => [{binary() | string(), binary()}],
    %% return_direct：工具结果**直接作为最终答案**返回，不再回灌模型续跑（对标
    %% Spring AI ToolExecutionResult.returnDirect）。缺省 false。
    %% 语义为整批 AND：一批 tool_calls 全部标注才直返（见 beamai_agent_tool_loop），
    %% 混批时任一未标注即照常回灌——否则未标注工具的结果会被静默丢弃。
    return_direct => boolean(),
    %% requires_confirmation：模型调用它时，agent 在执行本批**任何**调用之前暂停，
    %% 把整批待确认调用交给应用逐个决策（beamai_agent:confirm/2,3；对标 Spring AI
    %% 2.1 工具确认）。缺省 false。也可写在 metadata.requires_confirmation。
    requires_confirmation => boolean(),
    filters => [filter_ref()],
    metadata => map()
}.

-type handler() ::
    fun((args()) -> tool_result())
    | fun((args(), beamai_context:t()) -> tool_result())
    | {module(), atom()}
    | {module(), atom(), [term()]}.

%% 工具返回：`{ok, V}` 不写状态；`{ok, V, Writes}` 携带写意图（纯数据 map，
%% 由 tool 批次在屏障处按原始序折叠进 state，见 beamai_context:apply_writes/3）；
%% `{error, R}` 失败（不参与折叠）。第三元语义为 **Writes**，非可变 context——
%% context 是只读运行环境（见 design/context_split_parallel_tools.md）。
-type tool_result() ::
    {ok, term()}
    | {ok, term(), beamai_context:writes()}
    | {error, term()}.

%% 多模态工具结果部件。`{parts, Parts}` 是 handler 返回值的显式标记：
%% 当前回合发给模型时保留图片等内容部件；持久化 / 直返 / 进度回调用
%% result_text/1 只提取文本，避免截图这类单步有效的负载进入历史。
-type content_part() :: #{type := atom() | binary(), _ => _}.
-type result_content() :: binary() | [content_part()].

-type args() :: map().

-type parameters_schema() :: #{
    atom() | binary() => param_spec()
}.

-type param_spec() :: #{
    type := string | integer | float | number | boolean | array | object,
    description => binary(),
    required => boolean(),
    default => term(),
    enum => [term()],
    const => term(),
    format => binary(),
    minimum => number(),
    maximum => number(),
    exclusive_minimum => number(),
    exclusive_maximum => number(),
    multiple_of => number(),
    pattern => binary(),
    min_length => non_neg_integer(),
    max_length => non_neg_integer(),
    min_items => non_neg_integer(),
    max_items => non_neg_integer(),
    unique_items => boolean(),
    items => param_spec(),
    properties => parameters_schema(),
    additional_properties => boolean() | param_spec()
}.

-type filter_ref() :: binary() | atom().

%%====================================================================
%% API - 创建
%%====================================================================

%% @doc 创建工具定义（最小形式）
%%
%% 仅指定名称和处理器，不包含描述、参数声明等可选信息。
%%
%% @param Name 工具名称（如 <<"get_weather">>）
%% @param Handler 处理器（fun/1、fun/2、{M,F} 或 {M,F,A}）
%% @returns 工具定义 Map
-spec new(binary(), handler()) -> tool_spec().
new(Name, Handler) ->
    #{name => Name, handler => Handler}.

%% @doc 创建工具定义（带额外选项）
%%
%% 通过 Opts 可指定 description、parameters、tag、timeout、retry 等配置。
%%
%% @param Name 工具名称
%% @param Handler 处理器
%% @param Opts 额外选项（如 #{description => ..., parameters => ..., tag => ...}）
%% @returns 工具定义 Map
-spec new(binary(), handler(), map()) -> tool_spec().
new(Name, Handler, Opts) ->
    maps:merge(Opts, #{name => Name, handler => Handler}).

%% @doc 验证工具定义的合法性
%%
%% 检查 name 合乎 provider 的工具名规则（`^[a-zA-Z0-9_-]{1,64}$`，OpenAI 与 Anthropic
%% 的交集；不合 ⇒ `{invalid_name, Name, 建议名}`，建议名见 sanitize_name/1），
%% handler 必须是有效的处理器形式，以及各可选键的形状（input_examples 逐个按运行时
%% 校验器校验，不合 ⇒ `{invalid_input_examples, [{序号, 错误行}]}`）。
%%
%% @param ToolSpec 待验证的工具定义
%% @returns ok 或 {error, 错误列表}
-spec validate(tool_spec()) -> ok | {error, [term()]}.
validate(#{name := Name, handler := Handler} = ToolSpec) ->
    Errors = lists:flatten([
        validate_name(Name),
        validate_handler(Handler),
        validate_optional(maps:get(strict, ToolSpec, undefined),
                          fun validate_boolean/1, invalid_strict),
        validate_input_examples(ToolSpec),
        validate_wire_extra(ToolSpec),
        validate_optional(maps:get(strict_args, ToolSpec, undefined),
                          fun validate_boolean/1, invalid_strict_args),
        validate_permissions(maps:get(permissions, ToolSpec, undefined)),
        validate_optional(maps:get(max_result_bytes, ToolSpec, undefined),
                          fun validate_pos_integer/1, invalid_max_result_bytes),
        validate_redaction(maps:get(result_redaction, ToolSpec, undefined)),
        beamai_tool_schema:check_params(maps:get(parameters, ToolSpec, undefined)),
        validate_optional(maps:get(input_schema, ToolSpec, undefined),
                          fun is_map/1, invalid_input_schema),
        validate_optional(maps:get(args_validator, ToolSpec, undefined),
                          fun(F) -> is_function(F, 1) end, invalid_args_validator),
        validate_optional(maps:get(dialect, ToolSpec, undefined),
                          fun(D) -> lists:member(D, [default, openai_strict, anthropic_strict, gemini]) end,
                          invalid_dialect)
    ]),
    case Errors of
        [] -> ok;
        _ -> {error, Errors}
    end;
validate(_) ->
    {error, [missing_required_fields]}.

%%====================================================================
%% API - 调用
%%====================================================================

%% @doc 调用工具（使用空上下文）
-spec invoke(tool_spec(), args()) -> tool_result().
invoke(ToolSpec, Args) ->
    invoke(ToolSpec, Args, beamai_context:new()).

%% @doc 调用工具（带上下文）
%%
%% Context 为**只读运行环境**（env：ChatClient/conversation_id/vars）；handler 若
%% 需写状态经返回值 `{ok, V, Writes}` 表达，不改 Context。
%% 根据工具定义中的 timeout 和 retry 配置执行处理器。
%% **缺省不限时**——只有声明了 timeout 才强制执行（handler 跑在受监控子进程中，
%% 到点 kill）。默认不重试。超时归为 transient 类——声明了 retry 的工具会被重试。
%%
%% handler 在子进程中执行，故**不得依赖调用者的进程身份**（self()、进程字典、
%% 发往调用者的消息）。并发路径下本就如此，这里只是让所有路径一致。
-spec invoke(tool_spec(), args(), beamai_context:t()) -> tool_result().
invoke(#{handler := Handler} = ToolSpec, Args, Context) ->
    case validate_args(ToolSpec, Args) of
        {ok, Args1} ->
            Timeout = resolve_timeout(ToolSpec, Context),
            {MaxRetries, InitialDelay} = retry_conf(maps:get(retry, ToolSpec, false)),
            invoke_with_retry(Handler, Args1, Context, MaxRetries, InitialDelay, Timeout);
        {error, #{errors := Lines, message := Msg} = Info} ->
            %% message 进 beamai_tool_error:message/1，原样回给模型自纠
            {error, #{error_class => semantic,
                      reason => invalid_tool_args,
                      errors => Lines,
                      message => Msg,
                      details => maps:get(details, Info, []),
                      stacktrace => []}}
    end.

%% @private 超时优先级：工具自己声明 > ToolCallingManager 注入的缺省 > 不限时
%%
%% 工具声明最优先——它最了解自己要跑多久。manager 级缺省次之，让部署方能整体
%% 收紧而不必逐个改工具。两者都没声明 → infinity，无限等待。
resolve_timeout(ToolSpec, Context) ->
    case maps:get(timeout, ToolSpec, undefined) of
        undefined ->
            case beamai_context:default_tool_timeout(Context) of
                undefined -> ?DEFAULT_TOOL_TIMEOUT;
                Timeout -> Timeout
            end;
        Declared ->
            Declared
    end.

%%====================================================================
%% API - Schema 转换
%%====================================================================

%% @doc 将工具定义转换为统一 tool spec 格式
%%
%% 返回包含 name、description、parameters（**原** JSON Schema）的中间表示，另带上
%% 工具声明的 `strict` / `dialect` / `input_examples` / `wire_extra`（有才带）。
%% 方言**不在这里变换**：由 beamai_llm_tool_adapter 按 provider 选（设计
%% designs/tool_schema_wire.md §2）。
-spec to_tool_spec(tool_spec()) -> map().
to_tool_spec(ToolSpec) ->
    Base = #{
        name => maps:get(name, ToolSpec),
        description => maps:get(description, ToolSpec, <<"">>),
        parameters => wire_schema(ToolSpec)
    },
    maps:merge(Base, maps:with([strict, dialect, input_examples, wire_extra], ToolSpec)).

%% @private 发给模型的参数 schema：外来 input_schema 原样，否则由参数声明投影
wire_schema(#{input_schema := Schema}) when is_map(Schema) -> Schema;
wire_schema(ToolSpec) -> beamai_tool_schema:params_to_json_schema(maps:get(parameters, ToolSpec, #{})).

%% @doc 将工具定义转换为 OpenAI 格式的 tool schema（默认格式）
-spec to_tool_schema(tool_spec()) -> map().
to_tool_schema(ToolSpec) ->
    to_tool_schema(ToolSpec, openai).

%% @doc 将工具定义转换为指定提供商的 tool schema
%%
%% 支持 openai（含 ollama、zhipu、deepseek 等兼容格式）和 anthropic 格式。
%% 单个工具、按「provider 认 strict」处理：`strict` / `dialect` 经
%% beamai_tool_dialect:wire/3 选方言（openai ⇒ openai_strict，anthropic ⇒
%% anthropic_strict）；anthropic 另带 input_examples；wire_extra 并进工具对象。
%% 请求级的上限累计与 provider 的 strict_tools 见 beamai_llm_tool_adapter。
-spec to_tool_schema(tool_spec(), openai | anthropic | atom()) -> map().
to_tool_schema(ToolSpec, Provider) ->
    Spec = to_tool_spec(ToolSpec),
    Target = case Provider of
                 anthropic -> anthropic;
                 _ -> openai
             end,
    [{Schema, Strict}] = beamai_tool_dialect:wire([wire_item(Spec, Target)], Target, #{}),
    tool_spec_to_provider(Spec#{parameters => Schema}, Strict, Target).

%%--------------------------------------------------------------------
%% 提供商格式转换
%%--------------------------------------------------------------------

wire_item(#{name := Name, parameters := Params} = Spec, Target) ->
    Item = maps:merge(#{name => Name, schema => Params}, maps:with([strict, dialect], Spec)),
    case wire_extra_of(Spec, Target) of
        #{allowed_callers := C} -> Item#{allowed_callers => C};
        #{<<"allowed_callers">> := C} -> Item#{allowed_callers => C};
        _ -> Item
    end.

wire_extra_of(Spec, Target) ->
    case maps:get(wire_extra, Spec, #{}) of
        #{Target := Extra} when is_map(Extra) -> Extra;
        _ -> #{}
    end.

%% extra 先放、核心字段后覆盖：wire_extra 不能改 name / schema / strict
merge_extra(Obj, Extra) ->
    maps:merge(maps:fold(fun(K, V, Acc) -> Acc#{beamai_utils:to_binary(K) => V} end, #{}, Extra),
               Obj).

%% @private 根据提供商将统一 tool spec 转为对应格式
tool_spec_to_provider(Spec, Strict, anthropic) ->
    to_anthropic_schema(Spec, Strict);
tool_spec_to_provider(Spec, Strict, openai) ->
    to_openai_schema(Spec, Strict).

%% @private 转换为 OpenAI function calling 格式
to_openai_schema(#{name := Name, description := Desc, parameters := Params} = Spec, Strict) ->
    Func = #{
        <<"name">> => Name,
        <<"description">> => Desc,
        <<"parameters">> => Params
    },
    Func1 = case Strict of
                true -> Func#{<<"strict">> => true};
                false -> Func
            end,
    #{
        <<"type">> => <<"function">>,
        <<"function">> => merge_extra(Func1, wire_extra_of(Spec, openai))
    }.

%% @private 转换为 Anthropic tool use 格式
to_anthropic_schema(#{name := Name, description := Desc, parameters := Params} = Spec, Strict) ->
    Tool = #{
        <<"name">> => Name,
        <<"description">> => Desc,
        <<"input_schema">> => Params
    },
    Tool1 = case Strict of
                true -> Tool#{<<"strict">> => true};
                false -> Tool
            end,
    Tool2 = case maps:get(input_examples, Spec, []) of
                [_ | _] = Examples -> Tool1#{<<"input_examples">> => Examples};
                _ -> Tool1
            end,
    merge_extra(Tool2, wire_extra_of(Spec, anthropic)).

%%====================================================================
%% API - 查询
%%====================================================================

%% @doc 获取工具名称
-spec get_name(tool_spec()) -> binary().
get_name(#{name := Name}) -> Name.

%% @doc 获取工具标签
-spec get_tag(tool_spec()) -> binary() | [binary()] | undefined.
get_tag(ToolSpec) ->
    maps:get(tag, ToolSpec, undefined).

%% @doc 检查工具是否包含指定标签
-spec has_tag(tool_spec(), binary()) -> boolean().
has_tag(#{tag := Tags}, Tag) when is_list(Tags) ->
    lists:member(Tag, Tags);
has_tag(#{tag := ToolTag}, Tag) ->
    ToolTag =:= Tag;
has_tag(_, _) ->
    false.

%% @doc 工具是否标记为串行（有副作用、需顺序执行）
-spec is_serial(tool_spec()) -> boolean().
is_serial(#{serial := true}) -> true;
is_serial(_) -> false.

%% @doc 工具是否标记为敏感（需审批；approval_filter 据此拦截）
-spec is_sensitive(tool_spec()) -> boolean().
is_sensitive(#{sensitive := true}) -> true;
is_sensitive(_) -> false.

%% @doc 工具结果是否直接作为最终答案返回（不回灌模型续跑）
-spec is_return_direct(tool_spec()) -> boolean().
is_return_direct(#{return_direct := true}) -> true;
is_return_direct(_) -> false.

%% @doc 调用前是否需要应用确认（`requires_confirmation' 或 metadata 里的同名键）
-spec requires_confirmation(tool_spec()) -> boolean().
requires_confirmation(#{requires_confirmation := true}) -> true;
requires_confirmation(#{metadata := #{requires_confirmation := true}}) -> true;
requires_confirmation(_) -> false.

%%====================================================================
%% API - 工具调用协议
%%====================================================================

%% @doc 解析 LLM 返回的 tool_call 结构
%%
%% 支持 atom-key 和 binary-key 两种格式。
%% 返回 {Id, ToolName, ParsedArgs}。
-spec parse_tool_call(map()) -> {binary(), binary(), map()}.
parse_tool_call(TC) ->
    Id = extract_id(TC),
    Name = extract_name(TC),
    Args = extract_args(TC),
    {Id, Name, Args}.

%% @doc 对结果文本应用 redaction 规则
-spec redact_result(term(), [{binary() | string(), binary()}]) ->
    {ok, binary() | {parts, [content_part()]}} |
    {error, {invalid_redaction_pattern, term()}}.
redact_result(Value, []) ->
    {ok, result_content(Value)};
redact_result(Value, Rules) when is_list(Rules) ->
    case result_content(Value) of
        Parts when is_list(Parts) ->
            {ok, {parts, redact_parts(Parts, Rules)}};
        Content when is_binary(Content) ->
            apply_redaction(Content, Rules)
    end.

redact_parts(Parts, Rules) ->
    [case Part of
         #{type := text, text := Text} = P ->
             case apply_redaction(Text, Rules) of
                 {ok, Redacted} -> P#{text => Redacted};
                 {error, _} = Error -> exit(Error)
             end;
         Other ->
             Other
     end || Part <- Parts].

%% @doc 将工具执行结果编码为 LLM 可读的二进制
-spec encode_result(term()) -> binary().
encode_result(Value) when is_binary(Value) -> Value;
encode_result(Value) when is_map(Value) ->
    try beamai_utils:encode_json(Value)
    catch _:_ -> iolist_to_binary(io_lib:format("~p", [Value]))
    end;
encode_result(Value) when is_list(Value) ->
    try beamai_utils:encode_json(Value)
    catch _:_ -> iolist_to_binary(io_lib:format("~p", [Value]))
    end;
encode_result(Value) when is_number(Value) ->
    iolist_to_binary(io_lib:format("~p", [Value]));
encode_result(Value) when is_atom(Value) ->
    atom_to_binary(Value, utf8);
encode_result(Value) ->
    iolist_to_binary(io_lib:format("~p", [Value])).

%% @doc 提取将要放进 tool 消息 content 的负载
%%
%% handler 返回 `{parts, Parts}` 且 Parts 是非空部件列表时保留结构；
%% 其它返回值保持 encode_result/1 的文本契约。
-spec result_content(term()) -> result_content().
result_content({parts, Parts}) when is_list(Parts), Parts =/= [] ->
    Parts;
result_content(Value) ->
    encode_result(Value).

%% @doc 提取工具结果的人类可读文本（多模态结果只取 text 部件）
%%
%% 用于持久化、return_direct 合成答案和进度回调：截图只在当前这一次
%% LLM 调用有效，不应作为长期历史或事件负载反复复制。
-spec result_text(result_content() | term()) -> binary().
result_text({parts, Parts}) when is_list(Parts) ->
    texts_of_parts(Parts);
result_text(Parts) when is_list(Parts) ->
    texts_of_parts(Parts);
result_text(Content) when is_binary(Content) ->
    Content;
result_text(Value) ->
    encode_result(Value).

texts_of_parts(Parts) ->
    Texts = [Text || #{type := text, text := Text} <- Parts, is_binary(Text)],
    iolist_to_binary(lists:join(<<"\n">>, Texts)).

%% @doc 检查编码后的结果大小是否超过上限
-spec result_size(term(), pos_integer() | undefined) ->
    ok | {error, tool_result_too_large, non_neg_integer(), pos_integer()}.
result_size(Value, undefined) ->
    _ = result_content(Value),
    ok;
result_size(Value, MaxBytes) when is_integer(MaxBytes), MaxBytes > 0 ->
    Encoded = encoded_result_size(result_content(Value)),
    case byte_size(Encoded) of
        Size when Size =< MaxBytes -> ok;
        Size -> {error, tool_result_too_large, Size, MaxBytes}
    end.

encoded_result_size(Content) when is_binary(Content) ->
    Content;
encoded_result_size(Parts) when is_list(Parts) ->
    iolist_to_binary([encode_result(Part) || Part <- Parts]).

%%====================================================================
%% API - 从模块加载
%%====================================================================

%% @doc 从模块自动加载工具列表
%%
%% 模块需实现 beamai_tool_behaviour，至少实现 tools/0 回调。
%%
%% @param Module 实现了工具回调的模块
%% @returns {ok, [tool_spec()]} | {error, Reason}
-spec from_module(module()) -> {ok, [tool_spec()]} | {error, term()}.
from_module(Module) ->
    try
        Tools = Module:tools(),
        %% 如果模块实现了 tool_info/0，提取默认 tags
        DefaultTags = case erlang:function_exported(Module, tool_info, 0) of
            true ->
                Info = Module:tool_info(),
                maps:get(tags, Info, []);
            false ->
                []
        end,
        %% 为没有 tag 的工具添加默认 tags
        TaggedTools = [maybe_add_default_tags(T, DefaultTags) || T <- Tools],
        {ok, TaggedTools}
    catch
        error:undef ->
            {error, {module_not_found, Module}};
        Class:Reason ->
            {error, {Class, Reason}}
    end.

%% @private 为没有 tag 的工具添加默认 tags
maybe_add_default_tags(#{tag := _} = Tool, _DefaultTags) ->
    Tool;
maybe_add_default_tags(Tool, []) ->
    Tool;
maybe_add_default_tags(Tool, DefaultTags) ->
    Tool#{tag => DefaultTags}.

%%====================================================================
%% 内部函数 - 验证
%%====================================================================

%% @private 验证名称：非空二进制，且合乎 `^[a-zA-Z0-9_-]{1,64}$`
validate_name(Name) when is_binary(Name), byte_size(Name) > 0 ->
    case valid_name(Name) of
        true -> [];
        false -> [{invalid_name, Name, sanitize_name(Name)}]
    end;
validate_name(_) -> [{invalid_name, <<"name must be a non-empty binary">>}].

%% @doc 工具名是否合乎 provider 规则 `^[a-zA-Z0-9_-]{1,64}$`
%%
%% OpenAI（a-z A-Z 0-9 _ -，≤ 64）与 Anthropic（`^[a-zA-Z0-9_-]{1,128}$`）的交集。
-spec valid_name(term()) -> boolean().
valid_name(Name) when is_binary(Name), byte_size(Name) >= 1, byte_size(Name) =< 64 ->
    lists:all(fun name_char/1, binary_to_list(Name));
valid_name(_) ->
    false.

name_char(C) ->
    (C >= $a andalso C =< $z) orelse (C >= $A andalso C =< $Z)
        orelse (C >= $0 andalso C =< $9) orelse C =:= $_ orelse C =:= $-.

%% @doc 把任意名字清洗成合法工具名（确定性）
%%
%% 非法字符（按码点；非 UTF-8 按字节）→ `_`；超过 64 字符 ⇒ 截前 57 个 + `_` +
%% 6 位十六进制哈希（原名的 erlang:phash2）；全是非法字符（只剩 `_`）或为空 ⇒
%% `tool_` + 哈希。合法的名字原样返回。
-spec sanitize_name(binary() | atom() | string()) -> binary().
sanitize_name(Name) when is_atom(Name) ->
    sanitize_name(atom_to_binary(Name, utf8));
sanitize_name(Name) when is_list(Name) ->
    sanitize_name(unicode:characters_to_binary(Name));
sanitize_name(Name) when is_binary(Name) ->
    case valid_name(Name) of
        true ->
            Name;
        false ->
            Chars = case unicode:characters_to_list(Name) of
                        L when is_list(L) -> L;
                        _ -> binary_to_list(Name)
                    end,
            Clean = [case name_char(C) of true -> C; false -> $_ end || C <- Chars],
            case lists:all(fun(C) -> C =:= $_ end, Clean) of
                true ->
                    <<"tool_", (name_hash(Name))/binary>>;
                false when length(Clean) > 64 ->
                    <<(list_to_binary(lists:sublist(Clean, 57)))/binary, "_",
                      (name_hash(Name))/binary>>;
                false ->
                    list_to_binary(Clean)
            end
    end.

name_hash(Name) ->
    iolist_to_binary(io_lib:format("~6.16.0b", [erlang:phash2(Name, 16#1000000)])).

%% @private input_examples：列表、每个都是 map、都过运行时校验
validate_input_examples(#{input_examples := Examples} = ToolSpec) when is_list(Examples) ->
    Spec = maps:remove(args_validator, ToolSpec),
    {Bad, _} = lists:foldl(
                 fun(Ex, {Acc, I}) when is_map(Ex) ->
                         case beamai_tool_schema:prepare_args(Spec, Ex) of
                             {ok, _} -> {Acc, I + 1};
                             {error, #{errors := Lines}} -> {[{I, Lines} | Acc], I + 1}
                         end;
                    (Ex, {Acc, I}) ->
                         {[{I, {not_a_map, Ex}} | Acc], I + 1}
                 end, {[], 0}, Examples),
    case Bad of
        [] -> [];
        _ -> [{invalid_input_examples, lists:reverse(Bad)}]
    end;
validate_input_examples(#{input_examples := Other}) ->
    [{invalid_input_examples, Other}];
validate_input_examples(_) ->
    [].

%% @private wire_extra：#{anthropic => map(), openai => map()}；strict 与
%% Anthropic allowed_callers 含代码执行冲突（Anthropic 文档：程序化调用不兼容 strict）
validate_wire_extra(#{wire_extra := Extra} = ToolSpec) when is_map(Extra) ->
    Shape = case maps:keys(Extra) -- [anthropic, openai] of
                [] ->
                    [{invalid_wire_extra, Extra}
                     || not lists:all(fun is_map/1, maps:values(Extra))];
                Unknown ->
                    [{invalid_wire_extra, {unknown_keys, Unknown}}]
            end,
    Strict = maps:get(strict, ToolSpec, false) =:= true
             orelse maps:get(dialect, ToolSpec, default) =:= anthropic_strict,
    Callers = case maps:get(anthropic, Extra, #{}) of
                  #{allowed_callers := C} -> C;
                  #{<<"allowed_callers">> := C} -> C;
                  _ -> []
              end,
    CodeExec = is_list(Callers) andalso
        lists:any(fun(C) ->
                          case beamai_utils:to_binary(C) of
                              <<"code_execution", _/binary>> -> true;
                              _ -> false
                          end
                  end, Callers),
    Shape ++ [{strict_conflict, allowed_callers} || Strict, CodeExec];
validate_wire_extra(#{wire_extra := Other}) ->
    [{invalid_wire_extra, Other}];
validate_wire_extra(_) ->
    [].

%% @private 验证处理器：必须为 fun/1、fun/2、{M,F} 或 {M,F,A}
validate_handler(Fun) when is_function(Fun, 1) -> [];
validate_handler(Fun) when is_function(Fun, 2) -> [];
validate_handler({M, F}) when is_atom(M), is_atom(F) -> [];
validate_handler({M, F, A}) when is_atom(M), is_atom(F), is_list(A) -> [];
validate_handler(_) -> [{invalid_handler, <<"handler must be fun/1, fun/2, {M,F}, or {M,F,A}">>}].

validate_optional(undefined, _Validator, _Tag) -> [];
validate_optional(Value, Validator, Tag) ->
    case Validator(Value) of
        true -> [];
        false -> [{Tag, Value}]
    end.

validate_boolean(Value) -> is_boolean(Value).

validate_pos_integer(Value) -> is_integer(Value) andalso Value > 0.

validate_permissions(undefined) -> [];
validate_permissions(Permissions) when is_map(Permissions) ->
    AllowedKeys = [filesystem, network, process, env],
    BadKeys = maps:keys(Permissions) -- AllowedKeys,
    BadValues = [{K, V} || {K, V} <- maps:to_list(Permissions),
                           lists:member(K, AllowedKeys), not is_boolean(V)],
    case {BadKeys, BadValues} of
        {[], []} -> [];
        _ -> [{invalid_permissions, #{unknown_keys => BadKeys,
                                      invalid_values => BadValues}}]
    end;
validate_permissions(Value) -> [{invalid_permissions, Value}].

validate_redaction(undefined) -> [];
validate_redaction(Rules) when is_list(Rules) ->
    Bad = [Rule || Rule <- Rules, not validate_redaction_rule(Rule)],
    case Bad of
        [] -> [];
        _ -> [{invalid_result_redaction, Bad}]
    end;
validate_redaction(Value) -> [{invalid_result_redaction, Value}].

validate_redaction_rule({Pattern, Replacement}) when
      (is_binary(Pattern) orelse is_list(Pattern)), is_binary(Replacement) ->
    case re:compile(Pattern) of
        {ok, _} -> true;
        {error, _} -> false
    end;
validate_redaction_rule(_) -> false.

%% @private 执行前的参数准备：强转 + 校验（strict_args => false 关闭）
validate_args(#{strict_args := false}, Args) ->
    {ok, Args};
validate_args(ToolSpec, Args) ->
    beamai_tool_schema:prepare_args(ToolSpec, Args).

apply_redaction(Text, []) ->
    {ok, Text};
apply_redaction(Text, [{Pattern, Replacement} | Rest]) ->
    case re:compile(Pattern) of
        {ok, MP} ->
            Redacted = re:replace(Text, MP, Replacement,
                                  [global, {return, binary}]),
            apply_redaction(Redacted, Rest);
        {error, {Reason, _}} ->
            {error, {invalid_redaction_pattern, Reason}}
    end.

%%====================================================================
%% 内部函数 - 调用
%%====================================================================

%% @private 解析 retry 配置为 {MaxRetries, InitialDelayMs}
%%   false / 未配置          → {0, 0}（不重试）
%%   true                    → {2, 200}（缺省）
%%   #{max_retries, initial_delay_ms}
%%   #{max, delay}（旧形态，兼容）
retry_conf(false) -> {0, 0};
retry_conf(true) -> {2, 200};
retry_conf(#{max_retries := M} = C) -> {M, maps:get(initial_delay_ms, C, 200)};
retry_conf(#{max := M} = C) -> {M, maps:get(delay, C, 0)};
retry_conf(_) -> {0, 0}.

%% @private 带重试策略的工具调用递归实现
%%
%% **仅对 transient 类错误重试**（超时/网络抖动等，见 beamai_tool_error），
%% 指数退避（Delay, 2x, 4x…）。语义/环境类错误不重试（重试无用或有害）。
%% opt-in retry 即承诺工具幂等。
invoke_with_retry(Handler, Args, Context, RetriesLeft, Delay, Timeout) ->
    case call_handler(Handler, Args, Context, Timeout) of
        {error, Reason} when RetriesLeft > 0 ->
            case beamai_tool_error:classify(Reason) of
                transient ->
                    timer:sleep(Delay),
                    invoke_with_retry(Handler, Args, Context, RetriesLeft - 1,
                                      Delay * 2, Timeout);
                _ ->
                    {error, Reason}
            end;
        Result ->
            Result
    end.

%% @private 调用处理器：在受监控的子进程中执行，强制 timeout
%%
%% **为什么必须起进程**：BEAM 无法中断同进程内的内联调用——要让 `timeout' 声明
%% 真正可执行，handler 就得跑在一个可以 kill 的进程里。try/catch 与时间无关，
%% 挡不住卡死的 handler。
%%
%% 这不与「隔离在 manager 级」冲突（见 beamai_tool_batch_worker）：那一层的
%% 职责是保护**调用者**、故障单元是「批」；这里的子进程是 timeout 的**执行
%% 机制**，故障单元是「单个工具」。串行语义不受影响——串行路径依然是起一个、
%% 等一个、再起下一个。
%%
%% 顺带收窄故障单元：工具内 spawn_link 的子进程崩溃（退出信号绕过 try/catch）
%% 现在只打死该工具的子进程，经 DOWN 归一为该工具的 error，同批其它工具不受
%% 牵连。批级 worker 仍是兜底（filter 崩溃等 handler 之外的故障）。
%%
%% 子进程经 beamai_proc 以 link + monitor 起：本进程（tool worker / batch worker /
%% timeout_filter 子进程）被上层 kill 时，handler 子进程随之退出，不再泄漏、不再
%% 带着副作用跑完。工具代码崩溃不会反向带走本进程（等待期间临时 trap_exit，
%% 见 beamai_proc）。
%%
%% 例外（内联执行）：没有声明 timeout、且当前进程已经是**一个工具独占的**可丢弃
%% 进程（beamai_agent_utils 的并发 tool worker 会置进程字典标记）时，直接在本
%% 进程跑 handler。此时再起一层子进程既不为超时（infinity），也不为隔离（worker
%% 本身就是单工具故障单元、可被上层 kill），只白付一次 spawn 和两次消息拷贝。
%% 工具代码 spawn_link 的进程崩溃会带走 worker，经并发收集的 'DOWN' 归为该工具
%% 的 error，故障单元不变。handler 运行期间标记清掉，嵌套的 invoke 照常起子进程。
call_handler(Handler, Args, Context, infinity) ->
    case get(?ISOLATED_KEY) of
        true ->
            put(?ISOLATED_KEY, false),
            try apply_handler(Handler, Args, Context)
            after put(?ISOLATED_KEY, true)
            end;
        _ ->
            call_handler_spawned(Handler, Args, Context, infinity)
    end;
call_handler(Handler, Args, Context, Timeout) ->
    call_handler_spawned(Handler, Args, Context, Timeout).

call_handler_spawned(Handler, Args, Context, Timeout) ->
    case beamai_proc:call(fun() -> apply_handler(Handler, Args, Context) end,
                          Timeout) of
        {ok, Result} ->
            Result;
        {down, Reason} ->
            %% handler 自身 raise 的异常已被 apply_handler 的 try/catch 归一；
            %% 走到这里的是逃出 try/catch 的退出信号（如 link 传播、外部 kill）
            {error, #{class => exit, reason => Reason, stacktrace => []}};
        timeout ->
            %% reason 用裸原子 tool_timeout：beamai_tool_error:classify/1 据此归为
            %% transient（超时重试有意义），毫秒数另置一键，不破坏分类模式匹配
            {error, #{class => timeout, reason => tool_timeout,
                      timeout_ms => Timeout, stacktrace => []}}
    end.

%% @doc 声明当前进程是一个工具独占的可丢弃 worker
%%
%% 之后在本进程里 invoke 的、没有声明 timeout 的工具直接内联执行（见
%% call_handler/4）。只应由"每个工具一个进程、进程可被 kill、崩溃按单工具
%% 处理"的执行器调用（beamai_agent_utils 的并发路径）。
-spec mark_isolated_worker() -> ok.
mark_isolated_worker() ->
    put(?ISOLATED_KEY, true),
    ok.

%% @private 四种 handler 形态的实际调用（跑在子进程内）
%%
%% try/catch 留在子进程内，保持既有错误形状 #{class, reason, stacktrace} 不变。
apply_handler(Fun, Args, _Context) when is_function(Fun, 1) ->
    try Fun(Args)
    catch Class:Reason:Stack ->
        {error, #{class => Class, reason => Reason, stacktrace => Stack}}
    end;
apply_handler(Fun, Args, Context) when is_function(Fun, 2) ->
    try Fun(Args, Context)
    catch Class:Reason:Stack ->
        {error, #{class => Class, reason => Reason, stacktrace => Stack}}
    end;
apply_handler({M, F}, Args, Context) ->
    try M:F(Args, Context)
    catch Class:Reason:Stack ->
        {error, #{class => Class, reason => Reason, stacktrace => Stack}}
    end;
apply_handler({M, F, ExtraArgs}, Args, Context) ->
    try erlang:apply(M, F, [Args, Context | ExtraArgs])
    catch Class:Reason:Stack ->
        {error, #{class => Class, reason => Reason, stacktrace => Stack}}
    end.

%%====================================================================
%% 内部函数 - tool_call 解析
%%====================================================================

%% @private 提取 tool_call 的 ID
extract_id(#{id := Id}) -> Id;
extract_id(#{<<"id">> := Id}) -> Id;
extract_id(_) -> <<"unknown">>.

%% @private 提取 tool_call 的工具名
extract_name(#{function := #{name := N}}) -> N;
extract_name(#{<<"function">> := #{<<"name">> := N}}) -> N;
extract_name(#{name := N}) -> N;
extract_name(_) -> <<"unknown">>.

%% @private 提取 tool_call 的参数
extract_args(#{function := #{arguments := A}}) -> parse_args(A);
extract_args(#{<<"function">> := #{<<"arguments">> := A}}) -> parse_args(A);
extract_args(#{arguments := A}) -> parse_args(A);
extract_args(_) -> #{}.

%% @private 解析参数（JSON 字符串或已解码的 map）
%%
%% beamai_json:decode/1：大整数值的浮点字面量（9007199254740993.0）按原文精确成整数
parse_args(Args) when is_map(Args) -> Args;
parse_args(Args) when is_binary(Args) ->
    try beamai_json:decode(Args)
    catch _:_ -> #{<<"raw">> => Args}
    end;
parse_args(_) -> #{}.
