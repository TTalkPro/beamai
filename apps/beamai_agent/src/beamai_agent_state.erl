%%%-------------------------------------------------------------------
%%% @doc Agent 状态构建与 ChatClient 集成
%%%
%%% 负责 agent 生命周期中的状态初始化工作：
%%%   - 从用户 Config 构建完整的 agent_state map
%%%   - 构建或接收 ChatClient（LLM 服务 + 工具插件）
%%%   - 解析 memory provider（与 ChatClient 正交，互不感知）
%%%
%%% 设计决策：
%%%   - 使用 Map 而非 Record，灵活可序列化
%%%   - ChatClient 与 memory 是两个正交的创建参数：ChatClient 管 LLM/工具调用，
%%%     memory 管跨轮会话历史，二者任意组合（预构建 ChatClient + 自定义 provider 等）
%%%   - agent 本身没有 filter 概念：回调（callbacks）是 agent 唯一的观察扩展点，
%%%     由 tool loop 直接触发；filter 属于 ChatClient 层（想用就自建 ChatClient 传入）
%%%
%%% @end
%%%-------------------------------------------------------------------
-module(beamai_agent_state).

-export([create/1, build_chat_client/1]).
-export([memory/1, conversation_id/1]).

-export_type([agent_state/0]).

%% 默认共享会话存储（单例）的注册名。各 agent 用各自的 conversation_id
%% 在同一 store 内分区，避免每个 agent 占用一个进程/动态原子。
-define(DEFAULT_STORE_NAME, beamai_agent_default_memory).

-type agent_state() :: #{
    '__agent__' := true,            %% 标识这是一个 agent 状态 map
    id := binary(),                 %% agent 唯一标识（自动生成或用户指定）
    name := binary(),               %% agent 显示名称
    chat_client := beamai_chat_client:chat_client(), %% chat_client 实例（LLM 服务 + 工具）
    memory := beamai_memory_provider:provider() | undefined, %% 记忆 provider（策略+存储）
    conversation_id := binary(),    %% 本 agent 的会话标识，用于在记忆内定位历史
    system_prompt := binary() | undefined, %% 系统提示词
    max_tool_iterations := pos_integer(),  %% tool loop 最大迭代次数
    max_tool_calls := pos_integer() | infinity, %% 整轮 run 的工具调用总数上限（默认 150）
    max_tool_calls_per_tool := pos_integer() | infinity, %% 每个工具的调用上限（默认 40）
    tool_call_limit_mode := error | tell_model, %% 触限：告诉模型后继续（默认）/ 报错
    confirmation := map(),          %% 工具确认策略 #{tools, match}（默认 #{}）
    parallel_tools := boolean(),           %% 一轮多个 tool_call 是否并发执行（默认 true）
    callbacks := beamai_agent_callbacks:callbacks(), %% 回调函数表
    event_consumers := [beamai_agent_event:consumer()], %% 统一事件消费器
    event_counter := atomics:atomics_ref(),         %% per-run event sequence
    turn_count := non_neg_integer(),%% 已完成的对话轮数
    metadata := map(),              %% 用户自定义元数据
    created_at := integer(),        %% 创建时间戳（毫秒）
    %% 中断相关
    interrupt_state := undefined | interrupt_state(), %% 中断时的完整上下文
    run_id := binary() | undefined, %% 当前执行的唯一 ID
    interrupt_tools := [map()],     %% 中断 tool 定义列表
    on_env_error := proceed | pause, %% 环境类工具失败策略（缺省按是否 HITL 计算）
    pause_store := beamai_pause_store:handle() | undefined, %% 暂停持久化句柄（跨进程 HITL）
    tool_calling_manager := beamai_tool_calling_manager:manager(), %% 工具批量执行管理器（可注入）
    initial_state := map(),         %% 每个 turn 的 state 槽初值（缺省 #{}）
    %% 循环驱动 filter 的构造器（可注入）：换掉它 = 换掉 ReAct 循环策略
    %% （plan-execute / reflexion / 树搜索），未设则用 beamai_agent_tool_loop 的缺省实现
    loop_filter := undefined | fun((map()) -> beamai_filter:filter()),
    %% turn filter 的私有状态（按 filter 名索引）：turn 链的 context 每轮新建，
    %% turn filter 每 turn 只进出一次，回写只能靠这里在轮与轮之间接上
    %% （见 beamai_agent:initial_turn_context/1）
    turn_filter_states := #{binary() => map()}
}.

-type interrupt_state() :: #{
    status := interrupted,
    reason := term(),                     %% 中断原因
    messages := [map()],                  %% 中断时本轮已累积的完整 messages（供 resume 续接）
    completed_tool_results := [map()],    %% 已完成的 tool 结果
    interrupted_tool_call := map() | undefined, %% 触发中断的 tool_call
    iteration := non_neg_integer(),       %% 当前 tool loop 迭代次数
    tool_calls_made := [map()],           %% 之前已执行的 tool 调用记录
    saved_state := map(),                  %% 中断前累积的 state 槽（纯数据），resume 时恢复进 context
    interrupt_type := tool_request | tool_result | callback | env_retry,
    created_at := integer(),
    %% 环境类暂停（phase=env_retry）专有；审批暂停缺省 phase=approval
    phase => approval | env_retry,
    batch_messages => [map()],            %% env_retry：本批已执行的工具结果消息（尚未交模型）
    failed_calls => [map()]               %% env_retry：环境类失败的 tool_call（resume retry 重跑）
}.

-export_type([interrupt_state/0]).

%%====================================================================
%% API
%%====================================================================

%% @doc 从 Config 创建完整的 agent_state
%%
%% 这是 agent 初始化的核心入口，执行以下步骤：
%%   1. 从 Config 构建 ChatClient（或使用预构建的 ChatClient）
%%   2. 从 Config 解析 memory provider（callbacks 与 memory 均由 tool loop 显式编排，
%%      不向 ChatClient 注入 filter）
%%   3. 组装完整的 agent_state map
%%
%% Config 支持的选项：
%%   ChatClient — 预构建的 ChatClient 实例（与 llm/plugins 互斥）
%%   llm — LLM 配置，支持 {Provider, Opts} 元组或 config() map
%%   plugins — 要加载的 plugin 模块列表 [module()]
%%   tools — 直接给出的工具规格列表 [beamai_tool:tool_spec()]（与 plugins 并用）
%%   system_prompt — 系统提示词（binary）
%%   max_tool_iterations — 最大 tool loop 迭代次数（默认 10）
%%   max_tool_calls — 整轮 run 的工具调用总数上限（默认 150，同 Spring AI；infinity = 不设限）。
%%     与 max_tool_iterations 正交：后者限"来回几轮"，前者限"总共调了多少次工具"
%%     ——一轮可以并发调 20 个工具，迭代上限拦不住。
%%   max_tool_calls_per_tool — 每个工具在一轮 run 内的调用上限（默认 40，同 Spring AI；
%%     infinity = 不设限）
%%   tool_call_limit_mode — 触及调用上限时：tell_model（默认，超限的调用不执行，
%%     合成"已达上限"结果交模型，循环继续）| error（run 返回错误）
%%   confirmation — 工具确认策略（tool spec 的 requires_confirmation 之外）：
%%     #{tools => [Name], match => fun((Name, Args, Spec | undefined) -> boolean())}。
%%     命中则整批暂停（interrupt_type = confirmation），用 beamai_agent:confirm/2,3 决策
%%   parallel_tools — 一轮多个 tool_call 是否并发执行（默认 true；false 则串行）
%%   callbacks — 观察性回调 map（参见 beamai_agent_callbacks:callbacks()）
%%   event_consumers — 统一事件消费器列表（观测用，不改变执行流程）
%%   memory — 会话记忆（解析为 beamai_memory_provider，与 ChatClient 正交）：
%%            缺省用默认 provider+共享 store；{window,N} 套滑动窗口；
%%            {store,Handle} 指定存储后端；{Mod,Ref} 自定义 provider（摘要/RAG…）；
%%            false|none 关闭记忆。详见 setup_memory/1
%%   conversation_id — 会话标识（默认自动生成）
%%   id — agent ID（默认自动生成）
%%   name — agent 名称（默认 <<"agent">>）
%%   metadata — 用户自定义元数据 map
%%   chat_client_settings — 创建新 ChatClient 时的设置项
%%   loop_filter — 循环驱动 filter 的构造器 fun((LoopOpts) -> filter())，替换缺省
%%                 ReAct 循环（契约见 beamai_agent_tool_loop 的 step_request/0）
%%
%% @param Config 配置选项 map
%% @returns {ok, agent_state()} 创建成功
%% @returns {error, {init_failed, Reason, Stack}} 创建失败
-spec create(map()) -> {ok, agent_state()} | {error, term()}.
create(Config) ->
    try
        Callbacks = maps:get(callbacks, Config, #{}),
        EventConsumers = event_consumers(maps:get(event_consumers,
                                                  Config, [])),
        ChatClient = build_chat_client(Config),
        %% 解析记忆 provider：跨轮历史由 Agent 在 tool loop 里显式委托给 provider，
        %% 不再注入 ChatClient filter（callbacks 同理，全在 loop 触发）。
        Memory = setup_memory(Config),
        TCM = setup_tool_calling_manager(Config),
        Id = maps:get(id, Config, beamai_id:gen_id(<<"agent">>)),
        State = #{
            '__agent__' => true,
            id => Id,
            name => maps:get(name, Config, <<"agent">>),
            chat_client => ChatClient,
            memory => Memory,
            conversation_id => maps:get(conversation_id, Config, beamai_id:gen_id(<<"conv">>)),
            system_prompt => maps:get(system_prompt, Config, undefined),
            max_tool_iterations => maps:get(max_tool_iterations, Config, 10),
            max_tool_calls => maps:get(max_tool_calls, Config, 150),
            max_tool_calls_per_tool => maps:get(max_tool_calls_per_tool, Config, 40),
            tool_call_limit_mode => maps:get(tool_call_limit_mode, Config, tell_model),
            confirmation => maps:get(confirmation, Config, #{}),
            parallel_tools => maps:get(parallel_tools, Config, true),
            callbacks => Callbacks,
            event_consumers => EventConsumers,
            event_counter => atomics:new(1, [{signed, false}]),
            turn_count => 0,
            metadata => maps:get(metadata, Config, #{}),
            created_at => erlang:system_time(millisecond),
            %% 中断相关字段
            interrupt_state => undefined,
            run_id => undefined,
            interrupt_tools => maps:get(interrupt_tools, Config, []),
            %% 环境类失败策略：显式配置优先，否则 HITL 已启用（有中断 tool 或
            %% on_tool_call 回调）自动升 pause，其余 proceed（无人值守不收意外暂停）
            on_env_error => resolve_on_env_error(Config, Callbacks),
            pause_store => maps:get(pause_store, Config, undefined),
            tool_calling_manager => TCM,
            %% state 槽初值：turn 的 context 每轮新建（见 beamai_agent:initial_turn_context/1），
            %% 没有这个种子工具就只能从空 state 起步。宿主用它把外部持有的状态
            %% （如前端 UI 状态）灌进来，工具经 writes 在其上增量修改。
            initial_state => maps:get(initial_state, Config, #{}),
            loop_filter => maps:get(loop_filter, Config, undefined),
            turn_filter_states => #{}
        },
        {ok, State}
    catch
        error:Reason:Stack ->
            {error, {init_failed, Reason, Stack}}
    end.

%% @private 计算环境类失败策略缺省值
%%   显式 on_env_error 优先；否则 HITL 已启用（interrupt_tools 非空 / on_tool_call
%%   回调在位）自动 pause；其余 proceed。
resolve_on_env_error(Config, Callbacks) ->
    case maps:get(on_env_error, Config, undefined) of
        proceed -> proceed;
        pause -> pause;
        _ ->
            HitlEnabled = maps:get(interrupt_tools, Config, []) =/= []
                orelse maps:is_key(on_tool_call, Callbacks),
            case HitlEnabled of true -> pause; false -> proceed end
    end.

%% @private 规范事件消费器配置：单个 consumer 也接受列表写法
event_consumers(Consumer) when is_function(Consumer, 1) -> [Consumer];
event_consumers(Consumers) when is_list(Consumers) -> Consumers.

%% @doc 获取 agent 的记忆 provider（无记忆时 undefined）
-spec memory(agent_state()) -> beamai_memory_provider:provider() | undefined.
memory(#{memory := Memory}) -> Memory.

%% @doc 获取 agent 的会话标识
-spec conversation_id(agent_state()) -> binary().
conversation_id(#{conversation_id := ConvId}) -> ConvId.

%% @private 解析 ToolCallingManager（Agent 在 tool loop 里显式使用）
%%
%% Config 的 tool_calling_manager 选项（统一解析为 {Mod, Ref}）：
%%   - 缺省：并发实现（beamai_concurrent_tool_calling_manager，尊重 parallel/serial）
%%   - {Module, Ref}：自定义实现（须实现 beamai_tool_calling_manager behaviour）
-spec setup_tool_calling_manager(map()) -> beamai_tool_calling_manager:manager().
setup_tool_calling_manager(Config) ->
    case maps:get(tool_calling_manager, Config, undefined) of
        undefined ->
            beamai_tool_calling_manager:default();
        {Module, _Ref} = Manager when is_atom(Module) ->
            Manager
    end.

%% @doc 从 Config 构建 ChatClient 实例
%%
%% 支持两种模式：
%%   1. 直接使用预构建的 ChatClient（Config 中包含 ChatClient 键）
%%   2. 从组件自动构建（依次添加 LLM 服务、plugins）
%%
%% 自动构建顺序：
%%   new(Settings) → add_chat_model → add_plugins
%%
%% @param Config 配置 map
%% @returns 构建完成的 ChatClient 实例
-spec build_chat_client(map()) -> map().
build_chat_client(#{chat_client := ChatClient}) when is_map(ChatClient) ->
    ChatClient;
build_chat_client(Config) ->
    Settings0 = maps:get(chat_client_settings, Config, #{}),
    %% state_slots：工具 writes 折叠进 state 的槽级 reducer 声明（顶层 config 便捷项，
    %% 也可直接放 chat_client_settings.state_slots；预构建 ChatClient 则由用户自管）
    Settings = case maps:get(state_slots, Config, undefined) of
        undefined -> Settings0;
        Slots -> Settings0#{state_slots => Slots}
    end,
    K0 = beamai_chat_client:new(Settings),
    K1 = add_chat_model(K0, Config),
    K2 = add_plugins(K1, Config),
    %% tools：直接给出的工具规格列表（beamai_tool:tool_spec()），可与 plugins 并用
    case maps:get(tools, Config, []) of
        [] -> K2;
        Tools when is_list(Tools) -> beamai_chat_client:add_tools(K2, Tools)
    end.

%%====================================================================
%% 内部函数
%%====================================================================

%% @private 解析记忆 provider（Agent 在 tool loop 里显式使用，不挂 ChatClient filter）
%%
%% Config 的 memory 选项（统一解析为一个 beamai_memory_provider:provider/0）：
%%   - 缺省（default）：默认 provider 包共享默认 store（懒启动，注册名 ?DEFAULT_STORE_NAME）
%%   - false | none：不启用记忆（memory=undefined，仅在本轮内累积、不持久）
%%   - {window, N}：默认 provider 带 N 条滑动窗口（默认 store），发给 LLM 时只保留
%%     最近 N 条非系统消息（全量仍持久于底层），防止长对话撑爆 context window；
%%     并**护住最后一条用户消息**（这一轮的原话）——它在窗口外时按原次序补在
%%     窗口之前，模型永远看得见本轮的诉求
%%   - {store, Handle}：默认 provider 包指定存储后端句柄（无窗口）
%%   - {compaction, Opts}：压缩 provider（beamai_memory_provider_compaction，默认 store）——
%%     token 超限时微压缩 → 摘要 → 丢最老三段降级，摘要器缺省用本 agent 的 llm
%%     （summarizer => undefined 关掉，只微压缩 + 丢最老）；Opts 为 map 或直接给
%%     threshold 整数。详见 beamai_memory_provider_compaction
%%   - {Module, Ref}：直接作为 provider（须实现 beamai_memory_provider 协议；
%%     自定义记忆策略：摘要/RAG/token 窗口…）
%%
%% 注：默认为无界增长，长对话需显式选 {window, N} / {compaction, Opts} 或自管 provider。
%% 想对自管存储套窗口：beamai_memory_provider_default:new(Handle, N) 作为 provider 传入。
-spec setup_memory(map()) -> beamai_memory_provider:provider() | undefined.
setup_memory(Config) ->
    case maps:get(memory, Config, default) of
        false -> undefined;
        none -> undefined;
        default ->
            beamai_memory_provider:default(ensure_default_store());
        {window, MaxMessages} when is_integer(MaxMessages), MaxMessages > 0 ->
            beamai_memory_provider_default:new(ensure_default_store(), MaxMessages);
        {compaction, CompOpts} when is_map(CompOpts); is_integer(CompOpts) ->
            beamai_memory_provider_compaction:new(ensure_default_store(),
                                         compaction_opts(CompOpts, Config));
        {store, Handle} when is_tuple(Handle) ->
            beamai_memory_provider:default(Handle);
        Provider when is_tuple(Provider) ->
            %% 自定义 provider（{Module, Ref}，须实现 beamai_memory_provider）
            Provider
    end.

%% @private 解析 {compaction, Opts} 的选项：整数即 threshold；
%% summarizer 缺省 auto = 用本 agent 的 llm 建摘要器（没有 llm 则退化为不摘要）
compaction_opts(Opts, _Config) when is_integer(Opts) ->
    #{threshold => Opts};
compaction_opts(Opts, Config) ->
    case maps:get(summarizer, Opts, auto) of
        auto ->
            Opts#{summarizer => default_summarizer(maps:get(llm, Config, undefined))};
        S ->
            Opts#{summarizer => S}
    end.

%% @private 由 llm 配置构造内置摘要器（支持 config map 与 {Provider, Opts} 元组）
default_summarizer(undefined) ->
    undefined;
default_summarizer(LlmConfig) when is_map(LlmConfig) ->
    beamai_memory_provider_compaction:chat_summarizer(LlmConfig);
default_summarizer({Provider, ProviderOpts}) ->
    beamai_memory_provider_compaction:chat_summarizer(
      beamai_chat_model:create(Provider, ProviderOpts)).

%% @private 确保共享默认会话 store 运行（幂等、单例），返回句柄
%%
%% 用固定注册名避免动态原子增长；各 agent 以各自 conversation_id 在其中分区。
%% 优先把 store 纳入 beamai_agent 监督树（崩溃可重启）；当 beamai_agent 未作为
%% OTP 应用启动时（库式直接调用 / 裸 eunit），回退到懒启动并 unlink 的孤儿单例。
-spec ensure_default_store() -> beamai_chat_memory:handle().
ensure_default_store() ->
    Name = ?DEFAULT_STORE_NAME,
    case whereis(Name) of
        Pid when is_pid(Pid) ->
            beamai_chat_memory_ets:handle(Name);
        undefined ->
            case whereis(beamai_agent_sup) of
                SupPid when is_pid(SupPid) ->
                    %% 监督树在线：把 store 作为 permanent 子进程纳入
                    beamai_agent_sup:ensure_store(Name);
                undefined ->
                    %% app 未启动：回退到孤儿单例
                    start_orphan_store(Name)
            end
    end.

%% @private 懒启动孤儿 store（unlink，使其不随调用进程退出而终止）
%%
%% 孤儿 store 无监督树保护：崩溃即丢失全部跨轮会话历史且不会重启。
%% 记 warning 提示生产环境应将 beamai_agent 作为 OTP 应用启动。
-spec start_orphan_store(atom()) -> beamai_chat_memory:handle().
start_orphan_store(Name) ->
    logger:warning(
        "beamai_agent app not started; falling back to unsupervised orphan memory store ~p. "
        "Start beamai_agent as an OTP application to get a supervised store.", [Name]),
    case beamai_chat_memory_ets:start_link(Name) of
        {ok, Pid} -> unlink(Pid);
        {error, {already_started, _Pid}} -> ok
    end,
    beamai_chat_memory_ets:handle(Name).

%% @private 添加 LLM 服务到 ChatClient
%%
%% 支持三种 LLM 配置格式：
%%   - undefined: 不添加 LLM（ChatClient 仅用于函数调用）
%%   - config() map: 已通过 beamai_chat_model:create 创建的配置
%%   - {Provider, Opts} 元组: 自动调用 create 构建配置
add_chat_model(ChatClient, Config) ->
    case maps:get(llm, Config, undefined) of
        undefined ->
            ChatClient;
        LlmConfig when is_map(LlmConfig) ->
            beamai_chat_client:add_chat_model(ChatClient, LlmConfig);
        {Provider, Opts} ->
            LlmCfg = beamai_chat_model:create(Provider, Opts),
            beamai_chat_client:add_chat_model(ChatClient, LlmCfg)
    end.

%% @private 加载工具模块到 ChatClient
%%
%% 整体委托 beamai_chat_client:add_tool_module/2（每个模块需实现
%% beamai_tool_behaviour 的 tools/0）。plugin 只提供工具；filter 一律由
%% 用户在预构建 ChatClient 时经 beamai_chat_client:new/2 的 filters 列表一次性给出。
add_plugins(ChatClient, Config) ->
    Plugins = maps:get(plugins, Config, []),
    lists:foldl(fun(Module, K) -> beamai_chat_client:add_tool_module(K, Module) end,
                ChatClient, Plugins).
