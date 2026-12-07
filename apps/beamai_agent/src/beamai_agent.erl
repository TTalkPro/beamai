%%%-------------------------------------------------------------------
%%% @doc 有状态多轮对话 Agent（ReAct）
%%%
%%% 封装 beamai_chat_client，提供：
%%%   - 多轮对话管理（跨轮历史由 memory provider 按 conversation_id 维护）
%%%   - 自实现 tool loop（full-messages 模式，自管编排记忆与回调）
%%%   - 中断/恢复：resume/2,3,4 与流式的 stream_resume/2,3
%%%   - 14 个观察性回调（on_turn_start/end/error, on_llm_call, on_llm_result,
%%%     on_llm_event, on_message_start, on_message_end, on_tool_call,
%%%     on_tool_result, on_state_change, on_token, on_interrupt, on_resume）
%%%
%%% 核心设计决策（Agent 自管编排，不借道 ChatClient filter）：
%%%   - **记忆是 Agent 自己的接口**（beamai_memory_provider），由 tool loop 显式调用
%%%     （history 载入跨轮 / append 持久化 / prepare 发送前变换），**不**注入 ChatClient
%%%     filter。within-run 消息由 loop 累积，cross-run 由 provider 持久化。
%%%   - **回调是 Agent 自己的接口**，全部在 tool loop 里直接触发，**不**注入 ChatClient
%%%     filter（取消了曾经的 on_llm_call around_chat 注入）。
%%%   - ChatClient 仍是纯原语（invoke_chat/invoke_tool + filter 给"直接用 ChatClient 的人"；
%%%     预构建 ChatClient 的 filter 在 beamai_chat_client:new/2 一次性给出，注册顺序即层序）。
%%%   - Map-based 状态，无 Record 依赖，方便序列化（memory provider 为 {Mod, Ref}，
%%%     conversation_id 为 binary，均可序列化）
%%%
%%% 使用示例：
%%% ```
%%% {ok, Agent} = beamai_agent:new(#{
%%%     llm => {openai, #{model => <<"gpt-4">>}},
%%%     system_prompt => <<"You are a helpful assistant.">>
%%% }),
%%% {ok, Result, Agent1} = beamai_agent:run(Agent, <<"Hello">>),
%%% io:format("~s~n", [maps:get(content, Result)]).
%%% ```
%%%
%%% @end
%%%-------------------------------------------------------------------
-module(beamai_agent).

%% 构造
-export([new/1]).

%% 执行
-export([run/2, run/3]).
-export([stream/2, stream/3]).

%% 中断/恢复
-export([resume/2, resume/3, resume/4]).
-export([confirm/2, confirm/3]).
-export([stream_resume/2, stream_resume/3]).
-export([is_interrupted/1, get_interrupt_info/1]).

%% 查询
-export([messages/1, last_response/1, turn_count/1, chat_client/1, id/1, name/1]).

%% 修改
-export([set_system_prompt/2, add_message/2, clear_messages/1, update_metadata/2]).

-export_type([run_result/0, interrupt_info/0]).

-type run_result() :: #{
    content := binary(),                  %% LLM 最终回复文本
    tool_calls_made => [map()],           %% 本轮执行的所有 tool 调用记录
    finish_reason => beamai_chat_response:finish_reason(), %% LLM 停止原因（如 complete）
    usage => map(),                       %% token 使用统计（最后一次 LLM 调用）
    total_usage => map(),                 %% 本次 run / resume 内全部 LLM 调用累计
    iterations => non_neg_integer()       %% tool loop 迭代次数
}.

-type interrupt_info() :: #{
    reason := term(),                     %% 中断原因
    interrupt_type := tool_request | tool_result | callback | env_retry | confirmation,
    interrupted_tool_call => map(),       %% 触发中断的 tool_call
    completed_results => [map()],         %% 已完成的 tool 结果
    %% interrupt_type=confirmation：待应用确认的调用（#{id, name, arguments}）与整批调用
    pending_tool_calls => [map()],
    tool_calls => [map()],
    created_at := integer()
}.

%%====================================================================
%% 构造 API
%%====================================================================

%% @doc 创建新的 Agent 实例
%%
%% 从配置 map 构建完整的 agent 状态，包括 ChatClient 初始化、
%% memory provider 解析、默认值填充等。ChatClient 与 memory 为两个
%% 正交的创建参数；callbacks 是 agent 唯一的观察扩展点。
%%
%% 详细配置选项参见 beamai_agent_state:create/1。
%%
%% @param Config 配置选项 map
%% @returns {ok, AgentState} 创建成功
%% @returns {error, Reason} 创建失败
-spec new(map()) -> {ok, beamai_agent_state:agent_state()} | {error, term()}.
new(Config) ->
    beamai_agent_state:create(Config).

%%====================================================================
%% 执行 API
%%====================================================================

%% @doc 执行一轮对话（默认选项）
%%
%% 将用户消息发送给 LLM，自动处理 tool calling 循环，
%% 返回最终回复和更新后的 agent 状态。
%%
%% @param State 当前 agent 状态
%% @param UserMessage 用户输入文本
%% @returns {ok, RunResult, NewState} 执行成功
%% @returns {error, Reason} 执行失败
-spec run(beamai_agent_state:agent_state(), binary()) ->
    {ok, run_result(), beamai_agent_state:agent_state()} |
    {interrupt, interrupt_info(), beamai_agent_state:agent_state()} |
    {error, term()}.
run(State, UserMessage) ->
    run(State, UserMessage, #{}).

%% @doc 执行一轮对话（带选项）
%%
%% 执行流程（Agent 自管编排，记忆统一由 tool_loop 经 memory provider 处理）：
%%   1. 触发 on_turn_start 回调
%%   2. 进入 tool loop（声明本轮新增 = 用户消息，并要求载入跨轮历史）:
%%      a. tool_loop 持久化新消息、前接跨轮历史，组装本轮完整 messages
%%      b. 每轮：prepare 变换 → invoke_chat(_stream) → assistant 回合并入并持久化
%%      c. 有 tool_calls 则执行（结果并入并持久化）回到 (b)；纯文本则终止
%%   3. turn_count + 1
%%   4. 触发 on_turn_end 回调
%%
%% 选项：
%%   chat_opts — 传递给 ChatClient invoke_chat 的额外选项
%%
%% @param State 当前 agent 状态
%% @param UserMessage 用户输入文本
%% @param Opts 执行选项 map
%% @returns {ok, RunResult, NewState} 执行成功
%% @returns {error, Reason} 执行失败
-spec run(beamai_agent_state:agent_state(), binary(), map()) ->
    {ok, run_result(), beamai_agent_state:agent_state()} |
    {interrupt, interrupt_info(), beamai_agent_state:agent_state()} |
    {error, term()}.
run(State, UserMessage, Opts) ->
    #{callbacks := Callbacks} = State,

    %% 生成本轮 run_id；若上一个中断被放弃（未 resume 直接开新 chat），先 heal
    %% 历史尾部悬空的 assistant(tool_calls)——补「已取消」结果 + 清中断态/暂停快照，
    %% 避免 provider 拒绝残缺历史。
    %%
    %% 事件计数器每个 run 新建：以前挂在 agent 状态上、run 开头清零，宿主拿同一个
    %% State 值并发 run 时多个 run 共用一个计数器，互相清零，同一 run_id 内序号
    %% 乱掉。resume 不新建——同一 run_id 的续跑接着编号（见 designs/agent_event_model.md）。
    RunId = beamai_id:gen_id(<<"run">>),
    State0 = heal_dangling(State#{run_id => RunId,
                                  event_counter => atomics:new(1, [{signed, false}])}),

    RequestId = beamai_id:gen_id(<<"req">>),
    Meta = (beamai_agent_callbacks:build_metadata(State0))#{request_id => RequestId},
    Emitter = event_emitter(State0, Meta),
    StartedAt = erlang:monotonic_time(millisecond),
    dispatch_agent(info, [beamai, agent, run, started],
                   #{stream => maps:is_key(stream_token_handler, Opts)}, Meta),
    dispatch_agent(info, [beamai, agent, turn, started], #{resume => false}, Meta),
    emit_event(Emitter, run_started,
               #{stream => maps:is_key(stream_token_handler, Opts)}, #{}),
    emit_event(Emitter, turn_started, #{resume => false}, #{}),
    beamai_agent_callbacks:invoke(on_turn_start, [Meta], Callbacks),

    %% 记忆编排（载入跨轮历史 + 持久化新消息）统一由 tool_loop 负责，
    %% 这里只声明本轮新增消息并要求载入历史。整个工具循环包在 turn 洋葱内：
    %% turn filter 可改写入口消息（RAG 前置）、around（最终答案 guardrail/预算）、
    %% 多次重入（校验重试/evaluator）。
    UserMsg = #{role => user, content => UserMessage},
    TurnReq = #{messages => [UserMsg],
                context => initial_turn_context(State0),
                resume => false},
    LoopOpts = maps:merge(loop_opts(State0, Opts), #{event_emitter => Emitter}),
    {TurnResult, State1} = run_turn_chain(State0, TurnReq, LoopOpts),
    dispatch_turn_result(State1, TurnResult, Callbacks, Meta, StartedAt, Emitter).

%% @private turn 洋葱：用户 turn filter → 循环 filter → step 链
%%
%% **循环是链上一环**：turn 链 = 用户 filter ++ [循环 filter]（最内层），链的
%% terminal 是 **step 链**——循环 filter 每调一次 Next 就跑一轮迭代。于是
%% around_turn 每 turn 一次、around_step 每轮一次，两者不再挤在同一个钩子上。
%%
%% TurnResult 为工具循环结果 tuple，turn filter 直接模式匹配（硬规则：
%% interrupt/error 透传不重入）。filter/terminal 抛出由链统一捕获为 {error, Reason}。
%%
%% 返回 {TurnResult, NewState}：turn filter 回写的私有状态（链以 run_with_context/4
%% 汇总进 context）存进 agent 状态，下一 turn 由 initial_turn_context/1 种回去
%% ——turn 链的 context 每轮新建，不这样接就等于回写不生效。
run_turn_chain(#{chat_client := #{filters := Filters}} = State, TurnReq, LoopOpts) ->
    Chain = Filters ++ [loop_filter(State, LoopOpts)],
    StepChain = beamai_filter_chain:compose(
                  Filters, around_step,
                  beamai_agent_tool_loop:step_terminal(LoopOpts)),
    case beamai_filter_chain:run_with_context(Chain, around_turn, StepChain, TurnReq) of
        {ok, TurnResult, Ctx} ->
            {TurnResult, State#{turn_filter_states => beamai_context:filter_states(Ctx)}};
        {error, Reason} ->
            {{error, Reason}, State}
    end.

%% @private 取本轮的循环 filter：缺省 ReAct 循环，可整体替换
%%
%% agent 配置 `loop_filter => fun((LoopOpts) -> beamai_filter:filter())` 即可换掉
%% 循环策略（plan-execute / reflexion / 树搜索）——它拿到的 Next 是 step 链，
%% 只要按 step 契约驱动、最后返回工具循环结果 tuple 即可（契约见
%% beamai_agent_tool_loop 的 step_request/0 与 step_response/0）。
loop_filter(State, LoopOpts) ->
    case maps:get(loop_filter, State, undefined) of
        undefined -> beamai_agent_tool_loop:loop_filter(LoopOpts);
        Fun when is_function(Fun, 1) -> Fun(LoopOpts)
    end.

%% @private turn 入口初始 context（只读环境：conversation_id；首轮 state 空）
%%
%% filter 私有状态种入上一 turn 的回写：turn filter 每 turn 只进出一次，
%% 其 FCtx 要有意义就必须跨 turn 存活（turn 级预算/计数即靠此累积）。
%% 工具/chat filter 的私有状态不在此列——它们在循环内随 context 逐轮穿线，
%% 每 turn 从这份初值起算。
initial_turn_context(State) ->
    Ctx0 = beamai_context:with_conversation_id(
             beamai_context:new(), beamai_agent_state:conversation_id(State)),
    %% state 槽种初值：turn 的 context 每轮新建，不种就永远从空 state 起步
    Ctx = beamai_context:with_state(Ctx0, maps:get(initial_state, State, #{})),
    beamai_context:with_filter_states(Ctx, turn_filter_states(State)).

%% @private 把工具循环结果 tuple 分派为 run/resume 的最终返回
dispatch_turn_result(State0, TurnResult, Callbacks, Meta, StartedAt, Emitter) ->
    case TurnResult of
        %% Messages（第 5 元）只服务于 turn filter 重入，agent 的最终返回用不上
        {ok, Response, ToolCallsMade, Iterations, _Messages} ->
            Result = finalize_turn(State0, Response, ToolCallsMade, Iterations),
            dispatch_agent_finished(ok, #{}, Meta, StartedAt, Emitter),
            Result;
        {interrupt, Type, Context} ->
            {IntState, Agent1, Info} = prepare_interrupt(State0, Type, Context),
            emit_event(Emitter, interrupt_event_type(Type),
                       #{interrupt_type => Type,
                         phase => maps:get(phase, Context, approval)}, #{}),
            dispatch_agent(warning, [beamai, agent, interrupted],
                           #{interrupt_type => Type}, Meta),
            dispatch_agent_finished(interrupted, #{interrupt_type => Type},
                                    Meta, StartedAt, Emitter),
            %% 本 run 的事件发完再落库：快照里的事件序号是最终值，跨进程续跑接着
            %% 编号不重复。on_interrupt 仍在落库之后——宿主在回调里通知人审批，
            %% 人点批准时快照一定已经在库里。
            beamai_agent_pause:save(Agent1),
            beamai_agent_callbacks:invoke(on_interrupt, [IntState, Meta], Callbacks),
            {interrupt, Info, Agent1};
        {error, Reason} ->
            beamai_agent_callbacks:invoke(on_turn_error, [Reason, Meta], Callbacks),
            emit_event(Emitter, error_occurred,
                       #{class => error_class(Reason)}, #{}),
            dispatch_agent_finished(error, #{}, Meta, StartedAt, Emitter),
            {error, Reason}
    end.

%% @doc 流式执行一轮对话（默认选项）
%%
%% 与 run/2 功能相同，但最后一次 LLM 调用使用 streaming 模式，
%% 通过 on_token 回调逐 token 传递给用户。
%%
%% @param State 当前 agent 状态
%% @param UserMessage 用户输入文本
%% @returns {ok, RunResult, NewState} 执行成功
%% @returns {error, Reason} 执行失败
-spec stream(beamai_agent_state:agent_state(), binary()) ->
    {ok, run_result(), beamai_agent_state:agent_state()} |
    {interrupt, interrupt_info(), beamai_agent_state:agent_state()} |
    {error, term()}.
stream(State, UserMessage) ->
    stream(State, UserMessage, #{}).

%% @doc 流式执行一轮对话（带选项）
%%
%% 与 run/3 同样经 tool loop（full-messages 模式）完成工具循环，区别在于循环中
%% 的每次 LLM 调用走 provider 级 streaming（ChatClient:invoke_chat_stream）：文本
%% token 经 on_token callback **实时**逐 token 推送，而非等整轮完成后再分块。
%% 工具调用轮通常无文本内容（content=null），自然不产生 token；最终文本回合
%% 即逐 token 流出。
%%
%% 要求所选 provider 的 stream_chat 返回汇聚后的统一响应（openai/anthropic/
%% deepseek 已支持；其余 provider 视其流式 finalize 完成度）。
%%
%% @param State 当前 agent 状态
%% @param UserMessage 用户输入文本
%% @param Opts 执行选项 map
%% @returns {ok, RunResult, NewState} 执行成功
%% @returns {error, Reason} 执行失败
-spec stream(beamai_agent_state:agent_state(), binary(), map()) ->
    {ok, run_result(), beamai_agent_state:agent_state()} |
    {interrupt, interrupt_info(), beamai_agent_state:agent_state()} |
    {error, term()}.
stream(State, UserMessage, Opts) ->
    run(State, UserMessage, Opts#{stream_token_handler => token_handler(State)}).

%% @private 桥接：ChatClient 逐 token 回调 → agent on_token 回调
%%
%% Info 由 tool loop 逐条消息给出（本轮 Meta + message_id），覆盖在这里的
%% 基础 Meta 之上：一轮里 assistant 文本分成多条消息，token 必须能标出自己
%% 属于哪条；而 run_id 这类字段循环里的那份才是最新的（本函数在进入循环前
%% 就构造好了，此刻还看不到本次 run 的 id）。
token_handler(State) ->
    #{callbacks := Callbacks} = State,
    Meta = beamai_agent_callbacks:build_metadata(State),
    fun(Token, Info) -> emit_tokens(Token, maps:merge(Meta, Info), Callbacks) end.

%%====================================================================
%% 查询 API
%%====================================================================

%% @doc 获取对话消息历史
%%
%% 从 memory provider 按 conversation_id 读取完整历史（正序）。
%% 历史含 user / assistant 消息，以及工具循环中的 assistant(tool_calls) 与
%% tool 结果消息。不包含 system_prompt（每次调用时动态拼接、不入存储）。
%% 未启用记忆（memory => false）时返回 []。
%%
%% @param State agent 状态
%% @returns 消息列表
-spec messages(beamai_agent_state:agent_state()) -> [map()].
messages(State) ->
    case beamai_agent_state:memory(State) of
        undefined -> [];
        Memory -> beamai_memory_provider:history(Memory, beamai_agent_state:conversation_id(State))
    end.

%% @doc 获取最后一条 assistant 文本响应
%%
%% 从历史末尾向前查找第一条 role=assistant 且 content 非 null 的消息内容
%% （跳过仅含 tool_calls 的 assistant 消息）。无则返回 undefined。
%%
%% @param State agent 状态
%% @returns 最后回复内容（binary）或 undefined
-spec last_response(beamai_agent_state:agent_state()) -> binary() | undefined.
last_response(State) ->
    find_last_assistant(lists:reverse(messages(State))).

%% @doc 获取已完成的对话 turn 数
%%
%% 每次 run/2 或 stream/2 成功完成后 turn_count 加 1。
%%
%% @param State agent 状态
%% @returns 非负整数
-spec turn_count(beamai_agent_state:agent_state()) -> non_neg_integer().
turn_count(#{turn_count := N}) -> N.

%% @doc 获取 agent 内部的 ChatClient 实例
%%
%% 可用于直接操作 ChatClient（如添加新 plugin、查看 tool schemas 等）。
%% 注意：修改后的 ChatClient 不会自动同步回 agent 状态。
%%
%% @param State agent 状态
%% @returns ChatClient 实例
-spec chat_client(beamai_agent_state:agent_state()) -> beamai_chat_client:chat_client().
chat_client(#{chat_client := K}) -> K.

%% @doc 获取 agent 唯一标识
%%
%% 创建时自动生成或由用户通过 Config 中的 id 键指定。
%%
%% @param State agent 状态
%% @returns agent ID（binary）
-spec id(beamai_agent_state:agent_state()) -> binary().
id(#{id := Id}) -> Id.

%% @doc 获取 agent 名称
%%
%% 默认值为 <<"agent">>，可通过 Config 中的 name 键自定义。
%%
%% @param State agent 状态
%% @returns agent 名称（binary）
-spec name(beamai_agent_state:agent_state()) -> binary().
name(#{name := N}) -> N.

%%====================================================================
%% 修改 API
%%====================================================================

%% @doc 设置系统提示词
%%
%% 替换当前的系统提示词。新提示词将在下次 run/stream 调用时生效。
%% 传入 undefined 可清除系统提示词。
%%
%% @param State agent 状态
%% @param Prompt 新的系统提示词
%% @returns 更新后的 agent 状态
-spec set_system_prompt(beamai_agent_state:agent_state(), binary()) ->
    beamai_agent_state:agent_state().
set_system_prompt(State, Prompt) ->
    State#{system_prompt => Prompt}.

%% @doc 手动追加消息到历史
%%
%% 经 memory provider 将一条消息追加到本会话历史末尾。可用于注入上下文
%% 信息，如添加 assistant 角色的引导消息。未启用记忆时为 no-op。
%% agent 状态本身不可变，历史变更落在记忆里，故返回原 State。
%%
%% @param State agent 状态
%% @param Msg 消息 map（需包含 role 和 content 键）
%% @returns agent 状态（不变）
-spec add_message(beamai_agent_state:agent_state(), map()) ->
    beamai_agent_state:agent_state().
add_message(State, Msg) ->
    case beamai_agent_state:memory(State) of
        undefined -> ok;
        Memory -> beamai_memory_provider:append(Memory, beamai_agent_state:conversation_id(State), [Msg])
    end,
    State.

%% @doc 清空消息历史
%%
%% 经 memory provider 清空本会话历史，agent 将从全新对话开始。未启用记忆时为 no-op。
%% 注意：不会重置 turn_count；agent 状态不可变，故返回原 State。
%%
%% @param State agent 状态
%% @returns agent 状态（不变）
-spec clear_messages(beamai_agent_state:agent_state()) ->
    beamai_agent_state:agent_state().
clear_messages(State) ->
    case beamai_agent_state:memory(State) of
        undefined -> ok;
        Memory -> beamai_memory_provider:clear(Memory, beamai_agent_state:conversation_id(State))
    end,
    State.

%% @doc 更新用户元数据（合并方式）
%%
%% 将新的元数据 map 合并到现有元数据中。
%% 使用 maps:merge/2，新值覆盖同名旧值。
%%
%% @param State agent 状态
%% @param New 要合并的新元数据 map
%% @returns 更新后的 agent 状态
-spec update_metadata(beamai_agent_state:agent_state(), map()) ->
    beamai_agent_state:agent_state().
update_metadata(#{metadata := Old} = State, New) ->
    State#{metadata => maps:merge(Old, New)}.

%%====================================================================
%% 中断/恢复 API
%%====================================================================

%% @doc 恢复中断的 agent 继续执行
%%
%% 从当前 agent 状态中的 interrupt_state 恢复执行：
%%   1. 验证输入
%%   2. 构建恢复消息（中断时的消息 + 人类输入作为 tool result）
%%   3. 清除中断状态
%%   4. 继续 tool loop
%%
%% @param Agent 带有 interrupt_state 的 agent 状态
%% @param HumanInput 人类输入（binary 或 map）
%% @returns {ok, RunResult, NewState} | {interrupt, InterruptInfo, NewState} | {error, Reason}
-spec resume(beamai_agent_state:agent_state(), term()) ->
    {ok, run_result(), beamai_agent_state:agent_state()} |
    {interrupt, interrupt_info(), beamai_agent_state:agent_state()} |
    {error, term()}.
resume(Agent, Decision) ->
    resume(Agent, Decision, #{}).

%% @doc 从中断恢复执行（带 payload）
%%
%% Decision + Payload 语义（见 design/hitl_timeline_serial_errors.md §4）：
%%   审批暂停：
%%     `<<"approved">>` [+ #{args=>新参}] — 原/替换参数执行被中断的工具；
%%     其它（拒绝） [+ #{message=>理由}] — 结果「已拒绝执行[：理由]」回模型；
%%     `<<"reply">>` + #{message=>答复}（必填） — 工具不执行，答复即结果（ask-user）。
%%   环境暂停（phase=env_retry）：
%%     `<<"retry">>`/`<<"approved">>` — 只重跑失败调用、按 id 替换结果（再失败再暂停）；
%%     其它 — proceed：原错误结果照常交模型；`<<"reply">>` 显式拒收。
%%   兼容：旧 `resume(Agent, <<"文本">>)` 等价于审批暂停下"人类输入作为被中断工具结果"。
-spec resume(beamai_agent_state:agent_state(), term(), map()) ->
    {ok, run_result(), beamai_agent_state:agent_state()} |
    {interrupt, interrupt_info(), beamai_agent_state:agent_state()} |
    {error, term()}.
resume(Agent, Decision, Payload) ->
    resume(Agent, Decision, Payload, #{}).

%% @doc 从中断恢复执行（带 payload 与执行选项）
%%
%% Decision/Payload 语义同 resume/3；Opts 与 run/3 的一致（`chat_opts`、
%% `stream_token_handler`）。直接给 `stream_token_handler` 也行，但流式续跑
%% 通常用 stream_resume/2,3 —— 它顺带把 token 桥到 on_token 回调。
-spec resume(beamai_agent_state:agent_state(), term(), map(), map()) ->
    {ok, run_result(), beamai_agent_state:agent_state()} |
    {interrupt, interrupt_info(), beamai_agent_state:agent_state()} |
    {error, term()}.
%%
%% 配了 pause_store 时，resume 先**认领**暂停（原子取出并删除快照）：同一会话
%% 并发 resume 两次（连点两下批准），只有一个拿得到，另一个返回
%% `{error, not_interrupted}`，被批准的工具只执行一次。续跑返回 `{error, _}`
%% 或抛异常时把快照存回去，HITL 还能再续（与调用方手里那份仍带中断态的 agent
%% 一致）。注意：若续跑在执行了被批准的工具之后才出错，再次 resume 会再执行
%% 一次该工具——需要恰好一次语义的工具应自行幂等。
resume(Agent, Decision, Payload, Opts) ->
    case resume_candidate(Agent) of
        none ->
            {error, not_interrupted};
        {ok, #{interrupt_state := IntState} = Agent0} ->
            case validate_resume(IntState, Decision, Payload) of
                {error, _} = Err ->
                    %% 输入不合法：不认领，暂停保持原样
                    Err;
                ok ->
                    case beamai_agent_pause:take(Agent0) of
                        no_store ->
                            do_resume(Agent0, IntState, Decision, Payload, Opts);
                        none ->
                            %% 快照已被另一次 resume 认领（或已被清掉）
                            {error, not_interrupted};
                        {ok, Snapshot} ->
                            claimed_resume(Agent0, Snapshot, IntState, Decision,
                                           Payload, Opts)
                    end
            end
    end.

%% @doc 对确认暂停（interrupt_type = confirmation）逐个给出决策并续跑
%%
%% Decisions：`#{ToolCallId => Decision}'，Decision 为
%%   `approve' | `{approve, NewArgs}' | `reject' | `{reject, Note}'
%% （也接受 binary 形式 `<<"approved">>' / `<<"rejected">>'）。
%% 每个待确认调用都必须有决策，否则 `{error, {missing_decisions, Ids}}'（暂停保持原样）。
%% 整批按原序执行：被拒的合成"已拒绝[：理由]"结果，其余（含本批不需确认的调用）
%% 经 ToolCallingManager 执行，然后循环继续。等价于
%% `resume(Agent, confirm, #{decisions => Decisions})'。
-spec confirm(beamai_agent_state:agent_state(), map()) ->
    {ok, run_result(), beamai_agent_state:agent_state()} |
    {interrupt, interrupt_info(), beamai_agent_state:agent_state()} |
    {error, term()}.
confirm(Agent, Decisions) ->
    confirm(Agent, Decisions, #{}).

%% @doc 同 confirm/2，Opts 同 run/3（`chat_opts'、`stream_token_handler'）
-spec confirm(beamai_agent_state:agent_state(), map(), map()) ->
    {ok, run_result(), beamai_agent_state:agent_state()} |
    {interrupt, interrupt_info(), beamai_agent_state:agent_state()} |
    {error, term()}.
confirm(Agent, Decisions, Opts) when is_map(Decisions) ->
    resume(Agent, confirm, #{decisions => Decisions}, Opts).

%% @private 校验 resume 输入（确认暂停另外要求决策齐全）
validate_resume(IntState, Decision, Payload) ->
    case beamai_agent_interrupt:validate_resume_input(IntState, Decision) of
        ok -> beamai_agent_interrupt:validate_confirmation(IntState, Decision, Payload);
        Err -> Err
    end.

%% @private 待恢复的 agent：本进程有中断态用本地的，否则回落 pause_store（跨重启）
resume_candidate(#{interrupt_state := IntState} = Agent) when IntState =/= undefined ->
    {ok, Agent};
resume_candidate(Agent) ->
    beamai_agent_pause:load(Agent).

%% @private 已认领快照的续跑：出错 / 抛异常时把快照存回
claimed_resume(Agent, Snapshot, IntState, Decision, Payload, Opts) ->
    try do_resume(Agent, IntState, Decision, Payload, Opts) of
        {error, _} = Err ->
            beamai_agent_pause:restore(Agent, Snapshot),
            Err;
        Other ->
            Other
    catch Class:Reason:Stack ->
        beamai_agent_pause:restore(Agent, Snapshot),
        erlang:raise(Class, Reason, Stack)
    end.

%% @private resume 主体（中断态已校验、暂停已认领）
do_resume(Agent, IntState, Decision, Payload, Opts) ->
    RequestId = beamai_id:gen_id(<<"req">>),
    Meta = (beamai_agent_callbacks:build_metadata(Agent))#{request_id => RequestId},
    Emitter = event_emitter(Agent, Meta),
    StartedAt = erlang:monotonic_time(millisecond),
    #{callbacks := Callbacks} = Agent,
    beamai_agent_callbacks:invoke(on_resume, [IntState, Meta], Callbacks),
    dispatch_agent(info, [beamai, agent, resumed],
                   #{interrupt_type => maps:get(interrupt_type, IntState)},
                   Meta),
    dispatch_agent(info, [beamai, agent, turn, started], #{resume => true}, Meta),
    emit_event(Emitter, resumed,
               #{interrupt_type => maps:get(interrupt_type, IntState),
                 decision_class => decision_class(Decision)}, #{}),
    emit_event(Emitter, turn_started, #{resume => true}, #{}),
    %% 暂停快照已在认领时取走（或没配 store），这里只清本地中断态
    Agent1 = Agent#{interrupt_state => undefined},
    %% resume 同样经 turn 洋葱（guardrail/校验对被打断过的 turn 最终答案也生效），
    %% 一次性分派交给循环 filter 的 continuation：首次进入=延续暂停 turn
    %% （消费 interrupt_state），递归重入=全新循环（TurnReq.messages）。
    InitState = maps:get(saved_state, IntState, #{}),
    TurnReq = #{messages => [],
                context => resume_context(Agent1, InitState),
                resume => true},
    LoopOpts = maps:merge(loop_opts(Agent1, Opts), #{
        event_emitter => Emitter,
        continuation => fun() ->
            resume_continuation(Agent1, Decision, Payload, IntState)
        end}),
    {TurnResult, Agent2} = run_turn_chain(Agent1, TurnReq, LoopOpts),
    dispatch_turn_result(Agent2, TurnResult, Callbacks, Meta, StartedAt,
                         Emitter).

%% @doc 流式恢复中断的 agent（默认选项）
-spec stream_resume(beamai_agent_state:agent_state(), term()) ->
    {ok, run_result(), beamai_agent_state:agent_state()} |
    {interrupt, interrupt_info(), beamai_agent_state:agent_state()} |
    {error, term()}.
stream_resume(Agent, Decision) ->
    stream_resume(Agent, Decision, #{}).

%% @doc 流式恢复中断的 agent（带 payload）
%%
%% 与 resume/3 同样的恢复语义，区别在于续跑那一轮的 LLM 调用走 provider 级
%% streaming，文本 token 经 on_token 回调实时推送——这是 stream/2,3 之于
%% run/2,3 的同一件事。
%%
%% **HITL 场景基本都该用这个**：人回完话之后的那段答案才是用户在等的正文，
%% 用 resume/3 的话它会等整轮跑完才整块出现。
-spec stream_resume(beamai_agent_state:agent_state(), term(), map()) ->
    {ok, run_result(), beamai_agent_state:agent_state()} |
    {interrupt, interrupt_info(), beamai_agent_state:agent_state()} |
    {error, term()}.
stream_resume(Agent, Decision, Payload) ->
    resume(Agent, Decision, Payload,
           #{stream_token_handler => token_handler(Agent)}).

%% @private 延续暂停的 turn：按 phase 消费 interrupt_state
%%
%% 返回 `{loop, OptsOverride}`（用续接消息跑循环）或 `{result, TurnResult}`
%% （直接给出原始工具循环结果 tuple，如重跑后仍失败要再暂停）。
resume_continuation(Agent1, Decision, Payload, IntState) ->
    case maps:get(phase, IntState, approval) of
        env_retry -> resume_env_raw(Agent1, Decision, IntState);
        confirmation -> resume_confirmation_raw(Agent1, Decision, Payload, IntState);
        _ -> resume_approval_raw(Agent1, Decision, Payload, IntState)
    end.

%% @private 确认暂停延续：按逐个决策执行 / 拒绝整批，跑续接循环
%%
%% 暂停时整批一个都没执行。这里按原序：被拒的合成拒绝结果，其余（批准的、以及
%% 本批不需确认的）一起交 ToolCallingManager 执行（并发与否随 agent 配置），
%% 结果按原序拼回。续跑时不再过 on_tool_call 门（与审批暂停的 approved 路径一致）。
resume_confirmation_raw(Agent1, Decision, Payload, IntState) ->
    #{max_tool_iterations := MaxIter, chat_client := ChatClient} = Agent1,
    #{iteration := Iter, tool_calls_made := PrevCalls,
      batch_tool_calls := Batch, pending_tool_calls := Pending} = IntState,
    InitState = maps:get(saved_state, IntState, #{}),
    Existing = maps:get(messages, IntState, []),
    Plan = beamai_agent_interrupt:confirmation_plan(Batch, Pending, Decision, Payload),
    ToRun = [TC || {execute, TC} <- Plan],
    Ctx = resume_context(Agent1, InitState),
    TCM = maps:get(tool_calling_manager, Agent1, beamai_tool_calling_manager:default()),
    #{messages := RunMsgs, records := Records} =
        case ToRun of
            [] -> #{messages => [], records => []};
            _ ->
                beamai_tool_calling_manager:execute_tool_calls(TCM, ChatClient, ToRun, #{
                    context => Ctx,
                    parallel => maps:get(parallel_tools, Agent1, true),
                    on_result => beamai_agent_tool_loop:agent_result_cb(Agent1)
                })
        end,
    ById = maps:from_list([{maps:get(tool_call_id, M), M} || M <- RunMsgs,
                                                             maps:is_key(tool_call_id, M)]),
    Results = lists:filtermap(
        fun({result, Msg}) -> {true, Msg};
           ({execute, TC}) ->
                {Id, _N, _A} = beamai_tool:parse_tool_call(TC),
                case maps:find(Id, ById) of
                    {ok, M} -> {true, M};
                    error -> false
                end
        end, Plan),
    {loop, continuation_opts(Existing, Results, PrevCalls ++ Records, MaxIter - Iter)}.

%% @private 审批暂停延续：按决策要么执行被中断工具、要么用其结果消息，跑续接循环
resume_approval_raw(Agent1, Decision, Payload, IntState) ->
    #{max_tool_iterations := MaxIter} = Agent1,
    Existing = maps:get(messages, IntState, []),
    #{iteration := Iter, tool_calls_made := PrevCalls} = IntState,
    InitState = maps:get(saved_state, IntState, #{}),
    ResumeMsgs = case beamai_agent_interrupt:resume_action(IntState, Decision, Payload) of
        {result, Msg} ->
            [Msg];
        {execute, ToolCall} ->
            %% approved：真正执行被中断工具（可能已替换参数），用其结果
            ChatClient = maps:get(chat_client, Agent1),
            Ctx = resume_context(Agent1, InitState),
            TCM = maps:get(tool_calling_manager, Agent1,
                           beamai_tool_calling_manager:default()),
            #{messages := Msgs} =
                beamai_tool_calling_manager:execute_tool_calls(TCM, ChatClient, [ToolCall], #{
                    context => Ctx,
                    parallel => false,
                    on_result => beamai_agent_tool_loop:agent_result_cb(Agent1)
                }),
            Msgs
    end,
    {loop, continuation_opts(Existing, ResumeMsgs, PrevCalls, MaxIter - Iter)}.

%% @private 环境暂停延续：retry 重跑失败调用并按 id 替换结果（仍失败则再暂停——返回
%% 原始 {interrupt, env_retry, _}），否则 proceed 原错误结果放行；跑续接循环。
resume_env_raw(Agent1, Decision, IntState) ->
    #{max_tool_iterations := MaxIter, chat_client := ChatClient} = Agent1,
    #{iteration := Iter, tool_calls_made := PrevCalls,
      batch_messages := BatchMsgs, failed_calls := FailedCalls} = IntState,
    InitState = maps:get(saved_state, IntState, #{}),
    Existing = maps:get(messages, IntState, []),
    Remaining = MaxIter - Iter,
    case is_retry_decision(Decision) of
        true ->
            Ctx = resume_context(Agent1, InitState),
            Parallel = maps:get(parallel_tools, Agent1, true),
            TCM = maps:get(tool_calling_manager, Agent1,
                           beamai_tool_calling_manager:default()),
            #{messages := RetryMsgs, records := RetryRecords} =
                beamai_tool_calling_manager:execute_tool_calls(TCM, ChatClient, FailedCalls, #{
                    context => Ctx,
                    parallel => Parallel,
                    on_result => beamai_agent_tool_loop:agent_result_cb(Agent1)
                }),
            Corrected = beamai_agent_interrupt:replace_results_by_id(BatchMsgs, RetryMsgs),
            StillFailed = [TC || {TC, R} <- lists:zip(FailedCalls, RetryRecords),
                                 env_failed_record(R)],
            case {maps:get(on_env_error, Agent1, proceed), StillFailed} of
                {pause, [_ | _]} ->
                    %% 重跑后仍有环境类失败 → 返回原始 interrupt tuple，dispatch 统一暂停
                    {result,
                     {interrupt, env_retry,
                      beamai_agent_tool_loop:build_env_interrupt_context(
                        Iter, Existing, Corrected, RetryRecords, StillFailed,
                        InitState, PrevCalls)}};
                _ ->
                    {loop, continuation_opts(Existing, Corrected, PrevCalls, Remaining)}
            end;
        false ->
            %% proceed：原错误结果照常交模型
            {loop, continuation_opts(Existing, BatchMsgs, PrevCalls, Remaining)}
    end.

%% @private 续接循环的 opts 覆盖：接着中断时的 messages 往下跑，不再载入历史
%% （Existing 已是完整消息序列），迭代额度用剩余数。
continuation_opts(Existing, NewMsgs, PrevCalls, Remaining) ->
    #{messages => Existing,
      new_messages => NewMsgs,
      load_history => false,
      prev_tool_calls => PrevCalls,
      max_iterations => Remaining}.

%% @private 构建 resume 执行/重跑用的只读环境 context（带 conversation_id + 恢复
%% state + 上一 turn 的 turn filter 私有状态）
resume_context(Agent, InitState) ->
    Ctx0 = beamai_context:with_conversation_id(
             beamai_context:new(), beamai_agent_state:conversation_id(Agent)),
    Ctx1 = beamai_context:with_filter_states(Ctx0, turn_filter_states(Agent)),
    beamai_context:with_state(Ctx1, InitState).

%% @private 上一 turn 结束时 turn filter 的私有状态（老状态 map 缺该键则为空）
turn_filter_states(State) ->
    maps:get(turn_filter_states, State, #{}).

%% @private CallRecord 是否为环境类失败
env_failed_record(#{error := #{class := environment}}) -> true;
env_failed_record(_) -> false.

%% @private retry / approved 视为"重跑失败调用"，其余为 proceed
is_retry_decision(<<"retry">>) -> true;
is_retry_decision(<<"approved">>) -> true;
is_retry_decision(retry) -> true;
is_retry_decision(approved) -> true;
is_retry_decision(_) -> false.

%% @private 清除中断态并同步 pause_store（若配置）
clear_interrupt(Agent) ->
    Agent1 = Agent#{interrupt_state => undefined},
    beamai_agent_pause:clear(Agent1),
    Agent1.

%% @private 放弃中断开新 chat 时，heal 历史尾部悬空的 assistant(tool_calls)
%%
%% 未处于中断态 → 原样返回。否则对持久历史里未获结果的每个 tool_call_id 补一条
%% 「已取消」tool 结果（保证 provider 不见残缺历史），再清中断态 + 暂停快照。
%% memory=undefined（不持久）时无历史可 heal，仅清态。
heal_dangling(Agent) ->
    case is_pending_interrupt(Agent) of
        false ->
            Agent;
        true ->
            heal_history(Agent),
            clear_interrupt(Agent)
    end.

%% @private 是否有未决中断（本地态或 pause_store）
%%
%% 每次 run 都会走到这里；只问有无，不读出整份快照（DETS 后端会从磁盘读）。
is_pending_interrupt(#{interrupt_state := IntState}) when IntState =/= undefined -> true;
is_pending_interrupt(Agent) ->
    beamai_agent_pause:exists(Agent).

%% @private 对持久历史补齐悬空 tool_calls 的「已取消」结果
heal_history(Agent) ->
    case beamai_agent_state:memory(Agent) of
        undefined ->
            ok;
        Memory ->
            ConvId = beamai_agent_state:conversation_id(Agent),
            History = beamai_memory_provider:history(Memory, ConvId),
            case dangling_tool_call_ids(History) of
                [] -> ok;
                Ids ->
                    Cancelled = [cancelled_tool_result(Id) || Id <- Ids],
                    beamai_memory_provider:append(Memory, ConvId, Cancelled)
            end
    end.

%% @private 历史中出现在 assistant(tool_calls) 但无对应 tool 结果的 tool_call_id
dangling_tool_call_ids(History) ->
    CallIds = lists:flatmap(fun assistant_tool_call_ids/1, History),
    Answered = [Id || #{role := tool, tool_call_id := Id} <- History],
    [Id || Id <- CallIds, not lists:member(Id, Answered)].

assistant_tool_call_ids(#{role := assistant, tool_calls := TCs}) when is_list(TCs) ->
    [begin {Id, _N, _A} = beamai_tool:parse_tool_call(TC), Id end || TC <- TCs];
assistant_tool_call_ids(_) ->
    [].

%% @private 合成「已取消」tool 结果
cancelled_tool_result(Id) ->
    #{role => tool, tool_call_id => Id,
      content => beamai_tool:encode_result(
          #{error => #{type => cancelled,
                       message => <<"tool call abandoned due to interrupt; not executed">>}})}.

%% @doc 判断 agent 是否处于中断状态
%%
%% @param State agent 状态
%% @returns boolean()
-spec is_interrupted(beamai_agent_state:agent_state()) -> boolean().
is_interrupted(#{interrupt_state := #{status := interrupted}}) -> true;
is_interrupted(#{interrupt_state := undefined} = Agent) ->
    %% 本进程无中断态：透明回落 pause_store（跨重启发现未决暂停）
    beamai_agent_pause:exists(Agent);
is_interrupted(_) -> false.

%% @doc 获取中断信息
%%
%% 从 interrupt_state 中提取用户可见的中断信息。
%%
%% @param State agent 状态
%% @returns interrupt_info() | undefined
-spec get_interrupt_info(beamai_agent_state:agent_state()) -> interrupt_info() | undefined.
get_interrupt_info(#{interrupt_state := undefined}) ->
    undefined;
get_interrupt_info(#{interrupt_state := IntState}) ->
    with_confirmation_info(#{
        reason => maps:get(reason, IntState),
        interrupt_type => maps:get(interrupt_type, IntState),
        interrupted_tool_call => maps:get(interrupted_tool_call, IntState, undefined),
        completed_results => maps:get(completed_tool_results, IntState, []),
        created_at => maps:get(created_at, IntState)
    }, IntState);
get_interrupt_info(_) ->
    undefined.

%%====================================================================
%% 内部函数 - 辅助
%%====================================================================

%% @private 组装本轮的 LoopOpts（run / resume 共用）
%%
%% 消息来源不在这里定：全新循环取自 turn 请求（turn filter 可改写），续接循环
%% 取自 continuation 给的 override。历史载入与新消息持久化全部由 tool_loop
%% 编排（agent 不再直接碰 memory）。
loop_opts(State, Opts) ->
    #{callbacks := Callbacks, chat_client := ChatClient} = State,
    MaxIter = maps:get(max_iterations, Opts, maps:get(max_tool_iterations, State)),
    #{
        chat_client => ChatClient,
        chat_opts => build_chat_opts(State, Opts),
        callbacks => Callbacks,
        max_iterations => MaxIter,
        %% 只传 tool_loop 实际需要的字段，不传完整 agent state
        max_tool_iterations => maps:get(max_tool_iterations, State),
        max_tool_calls => maps:get(max_tool_calls, State, 150),
        parallel_tools => maps:get(parallel_tools, State, true),
        interrupt_tools => maps:get(interrupt_tools, State, []),
        on_env_error => maps:get(on_env_error, State, proceed),
        memory => beamai_agent_state:memory(State),
        conversation_id => beamai_agent_state:conversation_id(State),
        meta => beamai_agent_callbacks:build_metadata(State),
        max_tool_calls_per_tool => maps:get(max_tool_calls_per_tool, State, 40),
        tool_call_limit_mode => maps:get(tool_call_limit_mode, State, tell_model),
        confirmation => maps:get(confirmation, State, #{}),
        tool_calling_manager => maps:get(tool_calling_manager, State,
                                         beamai_tool_calling_manager:default()),
        %% 流式时透传 token 处理器；非流式为 undefined
        stream_token_handler => maps:get(stream_token_handler, Opts, undefined)
    }.

%% @private 完成一轮对话：构建结果、更新状态、触发回调
%%
%% 跨轮历史已由 memory provider 持久化（含本轮用户消息与 assistant 回复），
%% 此处不再向 agent 状态追加消息，仅累加 turn_count 并构建结果。
%%
%% @param State0 执行前的 agent 状态
%% @param Response LLM 最终响应
%% @param ToolCallsMade 本轮所有 tool 调用记录
%% @param Iterations 迭代次数
%% @returns {ok, RunResult, FinalState}
finalize_turn(State0, Response, ToolCallsMade, Iterations) ->
    #{callbacks := Callbacks} = State0,
    Meta = beamai_agent_callbacks:build_metadata(State0),
    Content = beamai_agent_utils:extract_content(Response),
    %% 到达终态：清除该会话未决暂停快照（store 始终镜像"是否有未决暂停"）
    beamai_agent_pause:clear(State0),
    NewState = State0#{turn_count => maps:get(turn_count, State0) + 1},
    Result = #{
        content => Content,
        tool_calls_made => ToolCallsMade,
        finish_reason => beamai_chat_response:finish_reason(Response),
        usage => beamai_chat_response:usage(Response),
        total_usage => total_usage(Response),
        iterations => Iterations
    },
    EndMeta = Meta#{turn_count => maps:get(turn_count, NewState)},
    beamai_agent_callbacks:invoke(on_turn_end, [EndMeta], Callbacks),
    {ok, Result, NewState}.

%% @private 本次 run 累计用量（tool loop 挂在 metadata.total_usage；没有则同 usage）
total_usage(Response) ->
    case maps:get(metadata, Response, #{}) of
        #{total_usage := U} -> U;
        _ -> beamai_chat_response:usage(Response)
    end.

%% @private 构建 chat 选项
%%
%% 在共享工具模块基础上，附加：
%%   - 带 conversation_id 的 context（供工具执行 / 用户自加的 ChatClient filter 定位会话）
%%   - system_prompts（system_prompt 包装为 system 消息，经 ChatClient invoke_chat 注入、不入存储）
%%   - 中断 tool specs（如有）
%%
%% 注：记忆与 on_llm_call 等回调由 tool_loop 显式编排，不再经 chat_opts 引线。
build_chat_opts(#{chat_client := ChatClient} = Agent, Opts) ->
    BaseOpts0 = beamai_agent_utils:build_chat_opts(ChatClient, Opts),
    %% 这里的 context 只是兜底：真正生效的是 step 请求里逐轮穿线的那个
    %% （turn filter 改写的 context 因此对循环全程可见），由 step_terminal 覆写。
    Ctx = beamai_context:with_conversation_id(
            beamai_context:new(), beamai_agent_state:conversation_id(Agent)),
    BaseOpts1 = BaseOpts0#{
        context => Ctx,
        system_prompts => system_prompts(maps:get(system_prompt, Agent, undefined))
    },
    InterruptSpecs = beamai_agent_interrupt:get_interrupt_tool_specs(Agent),
    case InterruptSpecs of
        [] -> BaseOpts1;
        _ ->
            ExistingTools = maps:get(tools, BaseOpts1, []),
            BaseOpts1#{tools => ExistingTools ++ InterruptSpecs}
    end.

%% @private 把 system_prompt 包装为 system 消息列表（空/未设返回 []）
system_prompts(undefined) -> [];
system_prompts(<<>>) -> [];
system_prompts(P) when is_binary(P) -> [#{role => system, content => P}].

%% @private 经 on_token 回调分块推送内容（用于 stream/2,3）
emit_tokens(<<>>, _Meta, _Callbacks) ->
    ok;
emit_tokens(Content, Meta, Callbacks) ->
    beamai_agent_callbacks:invoke(on_token, [Content, Meta], Callbacks).

%% @private 从消息列表中查找最后一条带文本内容的 assistant 消息
%%
%% 从列表末尾（已反转）向前查找 role=assistant 且 content 为 binary 的消息，
%% 跳过仅含 tool_calls（content=null）的 assistant 消息。
find_last_assistant([]) -> undefined;
find_last_assistant([#{role := assistant, content := C} | _]) when is_binary(C) -> C;
find_last_assistant([_ | Rest]) -> find_last_assistant(Rest).

%% @private 发布 Agent run / turn 级 telemetry；只记录状态与关联 ID
dispatch_agent(Level, Name, Data, Meta) ->
    beamai_telemetry:dispatch(Level, Name, Data, Meta).

%% @private 构建 per-run 统一事件 emitter
event_emitter(State, BaseMeta) ->
    beamai_agent_event:emitter(maps:get(event_consumers, State, []),
                               BaseMeta, maps:get(event_counter, State)).

emit_event(Emitter, Type, Data, Extra) when is_function(Emitter, 3) ->
    _ = Emitter(Type, Data, Extra),
    ok.

interrupt_event_type(env_retry) -> interrupt_requested;
interrupt_event_type(confirmation) -> approval_requested;
interrupt_event_type(_Approval) -> approval_requested.

%% @private 决策只归类，不发布原始用户 payload
decision_class(Decision) when Decision =:= approved; Decision =:= retry ->
    Decision;
decision_class(<<"approved">>) -> approved;
decision_class(<<"retry">>) -> retry;
decision_class(confirm) -> confirm;
decision_class(_) -> other.

%% @private 保守错误归类，避免把任意 term 直接放进事件负载
error_class({Class, _}) when is_atom(Class) -> Class;
error_class(Reason) when is_atom(Reason) -> Reason;
error_class(_) -> unknown.

%% @private run 结束事件同时闭合 turn 事件；不发布 response 内容
dispatch_agent_finished(Status, Extra, Meta, StartedAt, Emitter) ->
    Finished = #{status => Status,
                 duration_ms => erlang:monotonic_time(millisecond) - StartedAt},
    Level = case Status of
        ok -> info;
        interrupted -> warning;
        error -> error
    end,
    beamai_telemetry:dispatch(Level, [beamai, agent, run, finished],
                              maps:merge(Finished, Extra), Meta),
    beamai_telemetry:dispatch(Level, [beamai, agent, turn, finished],
                              maps:merge(Finished, Extra), Meta),
    emit_event(Emitter, run_finished, maps:merge(Finished, Extra), #{}),
    emit_event(Emitter, turn_finished, maps:merge(Finished, Extra), #{}).

%%====================================================================
%% 内部函数 - 中断支持
%%====================================================================

%% @private 构建新中断的 interrupt_state 与对外的中断信息
%%
%% 落库（pause_store）与 on_interrupt 回调由调用方在发完本 run 的事件后做，
%% 见 dispatch_turn_result/6。
prepare_interrupt(Agent, Type, Context) ->
    Reason = maps:get(reason, Context, undefined),
    {IntState, Agent1} = beamai_agent_interrupt:handle_interrupt(Type, Reason, Context, Agent),
    Info0 = #{
        reason => Reason,
        interrupt_type => Type,
        interrupted_tool_call => maps:get(interrupted_tool_call, Context, undefined),
        completed_results => maps:get(completed_tool_results, Context, []),
        created_at => maps:get(created_at, IntState)
    },
    {IntState, Agent1, with_confirmation_info(Info0, IntState)}.

%% @private 确认暂停：把待确认 / 整批调用以中性形状 #{id, name, arguments} 交给应用
with_confirmation_info(Info, #{phase := confirmation, pending_tool_calls := Pending,
                               batch_tool_calls := Batch}) ->
    Info#{pending_tool_calls => [neutral_call(TC) || TC <- Pending],
          tool_calls => [neutral_call(TC) || TC <- Batch]};
with_confirmation_info(Info, _IntState) ->
    Info.

neutral_call(TC) ->
    {Id, Name, Args} = beamai_tool:parse_tool_call(TC),
    #{id => Id, name => Name, arguments => Args}.
