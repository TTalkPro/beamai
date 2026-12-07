# BeamAI Agent (SimpleAgent)

中文

以 ReAct 模式为核心的有状态多轮对话 Agent。封装 `beamai_chat_client`，自实现工具循环
（Tool Loop）。

**Agent 自管编排（不借道 ChatClient filter）**：记忆与回调都是 Agent 自己的接口，由
tool loop **显式**调用——记忆走 `beamai_memory_provider`（载入/持久/发送前变换），
回调直接触发。Agent **不**向 ChatClient 注入 filter；ChatClient 保持纯原语。tool loop 自己
持有本轮完整 messages（within-run 累积），跨轮历史由 memory provider 按
`conversation_id` 持久化。

> 仅依赖 `beamai_core` 与 `beamai_llm`。持久化、middleware、Process-native Agent
> 等扩展能力位于 [beamai_extra](https://github.com/TTalkPro/beamai_extra)。

## 特性

- ReAct 模式的工具循环（Tool Loop）
- 用 Filter 实现的上下文记忆（filter-memory，按 conversation_id 管理历史）
- **工具并发执行**（一轮多个 tool_call 默认并发，`parallel_tools` 可关）
- **真流式输出**（每次 LLM 调用走 provider streaming，token 经 `on_token` 实时透出）
- 完整的回调系统（9 个 Callbacks，观察 + 控制）
- 中断与恢复（Interrupt / Resume）
- 多轮对话（历史由 filter-memory 维护，跨轮自动携带）
- 上下文窗口管理（`memory => {window, N}` 防长对话撑爆 context window）
- 进程纳入监督树（OTP 应用：默认 store 崩溃自动重启）

## 模块概览

| 模块 | 说明 |
|------|------|
| `beamai_agent` | 主 API（new/run/stream/resume/查询/修改） |
| `beamai_agent_app` / `beamai_agent_sup` | OTP 应用 + supervisor（监督默认会话 store） |
| `beamai_agent_state` | Agent 状态构建与 ChatClient 集成（解析 memory provider） |
| `beamai_agent_tool_loop` | ReAct 工具循环执行器（full-messages，自管编排记忆与回调） |
| `beamai_agent_callbacks` | 回调系统（10 个回调） |
| `beamai_agent_interrupt` | 中断与恢复机制 |
| `beamai_subagent_manager` | 子 Agent 管理器（异步会话注册表：spawn/list/result/kill/restart/drop） |
| `beamai_agent_delegate` | 子 Agent 委派工具（同步委派/fan-out + 异步管理工具，建于管理器之上） |
| `beamai_agent_utils` | 共享工具函数（含工具执行/并发） |

## API

```erlang
%% 构造
beamai_agent:new(Config) -> {ok, State} | {error, Reason}.

%% 执行
beamai_agent:run(State, UserMsg)    -> {ok, Result, NewState} | {interrupt, Info, NewState} | {error, Reason}.
beamai_agent:stream(State, UserMsg) -> {ok, Result, NewState} | {interrupt, Info, NewState} | {error, Reason}.

%% 中断恢复（stream_resume 之于 resume，同 stream 之于 run）
beamai_agent:resume(State, Decision)               -> {ok, Result, NewState} | {interrupt, Info, NewState} | {error, Reason}.
beamai_agent:resume(State, Decision, Payload)      -> 同上.
beamai_agent:resume(State, Decision, Payload, Opts)-> 同上（底层入口，Opts 同 run/3）.
beamai_agent:stream_resume(State, Decision)          -> 同上，续跑那一轮逐 token 推送.
beamai_agent:stream_resume(State, Decision, Payload) -> 同上.
beamai_agent:confirm(State, Decisions)       -> 同上（工具确认：resume(State, confirm, #{decisions => D})）.
beamai_agent:confirm(State, Decisions, Opts) -> 同上.
beamai_agent:is_interrupted(State)     -> boolean().
beamai_agent:get_interrupt_info(State) -> Info | undefined.

%% 查询 / 修改
beamai_agent:messages(State), last_response(State), turn_count(State), ChatClient(State), id(State), name(State).
beamai_agent:set_system_prompt(State, P), add_message(State, Msg), clear_messages(State), update_metadata(State, Map).
```

### 配置选项（new/1）

```erlang
{ok, State} = beamai_agent:new(#{
    %% LLM：{Provider, Opts} 元组，或 beamai_chat_model:create/2 的结果，
    %% 或直接传入已构建好的 ChatClient（chat_client => K，此时忽略 llm/plugins）
    llm => {anthropic, #{model => <<"claude-sonnet-4-5">>, api_key => Key}},

    system_prompt => <<"你是一个有帮助的助手。"/utf8>>,

    %% 工具插件模块（实现 beamai_tool_behaviour 的 tools/0；只提供工具，不携带 filter）
    plugins => [my_tool_module],

    %% 最大工具循环迭代次数（默认 10）
    max_tool_iterations => 10,

    %% 循环策略：ReAct 循环本身是 turn 链最内层的一个 filter，传构造器即可整体替换
    %% （fun((LoopOpts) -> beamai_filter:filter())，Next 是 step 链 = 一轮迭代；
    %%  契约见 docs/FILTER.md「循环也是链上一环」）
    loop_filter => undefined,

    %% 一轮多个 tool_call 是否并发执行（默认 true；false 则串行）
    parallel_tools => true,

    %% 会话记忆（memory provider）：详见下文「会话记忆」一节
    %%   缺省          —— 默认 provider + 共享默认 store（无界增长）
    %%   {window, N}   —— 默认 store 套 N 条滑动窗口
    %%   {store, Handle}—— 默认 provider 包指定存储后端句柄
    %%   {Mod, Ref}    —— 自定义 provider（须实现 beamai_memory_provider）
    %%   false | none  —— 不启用记忆（messages/1 退化为 []）
    memory => {window, 20},
    %% 复用同一会话历史可显式指定 conversation_id（缺省自动生成）
    conversation_id => <<"conv-123">>,

    %% 中断工具（命中即暂停，等待 resume）
    interrupt_tools => [#{name => <<"ask_human">>, description => <<"Ask">>, parameters => #{}}],

    %% 直接给工具 spec（加在 plugins 之后）；spec 可标 requires_confirmation => true
    tools => [#{name => <<"delete_file">>, requires_confirmation => true, handler => fun del/1}],

    %% 工具确认：除了 spec 上的标记，还可按名字或看参数决定（match 抛异常 = 需要确认）
    confirmation => #{tools => [<<"mcp__fs__write">>],
                      match => fun(Name, Args, _SpecOrUndefined) -> false end},

    %% 调用上限：总数 / 每工具（缺省 150 / 40，同 Spring AI；infinity = 不设限）
    max_tool_calls => 150,
    max_tool_calls_per_tool => 40,
    %% tell_model（缺省）：超限的调用不执行，合成"已达上限"结果交给模型，循环继续
    %% error：超限即 run 失败 {error, {tool_call_limit_exceeded, #{tool, limit, calls}}}
    %%   （总数超限是 {error, {max_tool_calls, Calls}}）
    tool_call_limit_mode => tell_model,

    %% 回调（观察 + 控制；详见「回调类型」）
    callbacks => #{
        on_llm_call    => fun(Messages, Meta) -> ok end,
        on_tool_call   => fun(Name, Args) -> ok end,
        %% 多写一个参数即可拿到 tool_call_id（见「回调类型」）
        on_tool_result => fun(Name, Result, Info) -> ok end
    }
}).
```

运行结果 `Result` 里 `usage` 是最后一次模型调用的用量，`total_usage` 是本次 run 全部模型调用的累计。

### 工具确认（requires_confirmation）

需要确认的工具被模型调用时，**整批一个都不执行**，run 返回 `{interrupt, Info, Agent}`：
`Info` 的 `interrupt_type` 为 `confirmation`，`pending_tool_calls` 是待确认的调用（`#{id, name, arguments}`），
`tool_calls` 是整批。逐个给决策后续跑，整批按原序执行：

```erlang
{interrupt, #{pending_tool_calls := [#{id := Id} | _]}, A1} = beamai_agent:run(A0, <<"清理临时文件"/utf8>>),
{ok, Result, A2} = beamai_agent:confirm(A1, #{Id => approve}),
%% 决策：approve | {approve, NewArgs} | reject | {reject, Note}；也可整批 approved / rejected
%% 少给决策 → {error, {missing_decisions, Ids}}（暂停保留，可再 confirm）
```

用户不确认、直接开新 run 时，悬空的调用会被补上"已取消"结果（与其他 HITL 中断一致）。

## 使用示例

### 基本对话

```erlang
{ok, State} = beamai_agent:new(#{
    llm => {anthropic, #{model => <<"claude-sonnet-4-5">>, api_key => Key}},
    system_prompt => <<"你是一个有帮助的助手。"/utf8>>
}),
{ok, Result, _NewState} = beamai_agent:run(State, <<"你好！"/utf8>>),
io:format("~s~n", [maps:get(content, Result)]).
```

### 带工具的 Agent

```erlang
%% plugins：自动加载模块的 tools/0（只提供工具，不携带 filter）
{ok, State} = beamai_agent:new(#{llm => LLM, plugins => [my_tool_module]}),
{ok, Result, _} = beamai_agent:run(State, <<"帮我查一下天气"/utf8>>).
```

> 若改用 `chat_client => K` 传入预构建 ChatClient，则 `llm`/`plugins` 被忽略，需自行
> `beamai_chat_client:add_chat_model/2` 配置 LLM、`add_tool_module/2` 注册工具。

### 多轮对话

历史由 filter-memory 按 `conversation_id` 维护，跨轮自动携带（无需 agent 自累积消息）：

```erlang
{ok, S0} = beamai_agent:new(#{llm => LLM}),
{ok, _, S1} = beamai_agent:run(S0, <<"我叫张三"/utf8>>),
{ok, R, _}  = beamai_agent:run(S1, <<"我叫什么？"/utf8>>).
```

> `messages/1` 从 store 读取完整历史（正序），含工具循环中的 assistant(tool_calls)
> 与 tool 结果消息；`system_prompt` 每次动态注入、不入存储。`memory => false` 时
> `messages/1` 返回 `[]`。

### 中断与恢复

```erlang
case beamai_agent:run(State, <<"删除所有文件"/utf8>>) of
    {interrupt, Info, S1} ->
        %% 人工确认后恢复
        {ok, Result, _S2} = beamai_agent:resume(S1, <<"确认执行"/utf8>>);
    {ok, Result, _S1} ->
        Result
end.
```

### 跨进程 / 跨重启恢复

配上 `pause_store` 后，中断态会按 `conversation_id` 落库；`resume` 在本进程没有
中断态时会**透明回落**去 store 里读回来 —— 于是"暂停"和"恢复"可以发生在两个
不同的进程、甚至两次不同的节点启动之间。

| 实现 | 适用 |
|---|---|
| `beamai_pause_store_ets` | 同节点内跨 agent 实例；进程一死表就回收 |
| `beamai_pause_store_dets` | **跨节点重启**；每次写后 `dets:sync` 落盘 |

```erlang
{ok, _} = beamai_pause_store_dets:start_link(my_pauses, #{file => "/var/lib/pauses.dets"}),
{ok, Agent} = beamai_agent:new(#{
    chat_client => K,
    conversation_id => <<"conv-1">>,
    pause_store => beamai_pause_store_dets:handle(my_pauses),
    interrupt_tools => [...]}).
```

DETS 版另有 `conversations/1` 与 `prune/2`（按 `paused_at` 清理陈旧暂停）——
behaviour 之外，纯运维用：ETS 版进程一死就干净了，持久版不会，被放弃的暂停会
一直躺在磁盘上。

**注意**：pause_store 只存"停在哪儿"，**不存对话历史**。跨重启恢复要连
chat memory 一起换成持久的（`beamai_chat_memory_dets`），两者缺一，恢复出来的
会话都是残的。

人回完话之后的那段答案才是用户在等的正文，交互式场景用 `stream_resume`
让它逐 token 出来（`resume` 会等整轮跑完才整块给出）：

```erlang
{interrupt, _Info, S1} = beamai_agent:stream(State, <<"删除所有文件"/utf8>>),
{ok, Result, _S2} = beamai_agent:stream_resume(S1, <<"确认执行"/utf8>>).
```

## 会话记忆（Memory）

记忆是 Agent 的一个**可插拔接口**，由 tool loop 显式调用（不经任何 ChatClient filter），
分两层协议（各有默认实现、都可 DIY）：

| 层 | 协议（behaviour） | 职责 | 默认实现 |
|----|------------------|------|----------|
| **策略** | `beamai_memory_provider` | `history`(载入跨轮)/`append`(持久化)/`prepare`(发送前变换:窗口/摘要/RAG)/`clear` | `beamai_memory_provider_default`（包存储后端，全量持久；`new/2` 可带滑动窗口） |
| **存储** | `beamai_chat_memory` | dumb 后端：`mem_get`/`mem_add`/`mem_clear` | `beamai_chat_memory_ets` |

职责切分：**within-run**（一轮内跨工具迭代）消息由 loop 累积；**cross-run**（跨轮）
加载/持久由 provider 的 history/append；**发送前变换**（裁剪/摘要）由 prepare。
`memory` 的各种取值统一解析为一个 provider；窗口即默认 provider 的一个选项
（`beamai_memory_provider_default:new(Store, N)`）。

> 注：`beamai_memory_filter`（构建 ChatClient 时放进 `beamai_chat_client:new/2` 的 filters
> 列表首位）是**ChatClient 级**的 filter 形态记忆，给"直接用 ChatClient / beamai facade"
> 的人；Agent 层**不用**它。

```erlang
%% (a) 默认：默认 provider + 共享单例 store，无界增长（缺省即此）
{ok, A} = beamai_agent:new(#{llm => LLM}),

%% (b) 关闭记忆：单次无状态调用
{ok, A} = beamai_agent:new(#{llm => LLM, memory => false}),   %% 或 none

%% (c) 滑动窗口：全量仍存底层，发给 LLM 时只留最近 N 条非系统消息（防撑爆上下文）
{ok, A} = beamai_agent:new(#{llm => LLM, memory => {window, 20}}),

%% (d) 指定存储后端句柄（默认 provider 包它）
{ok, _Pid} = beamai_chat_memory_ets:start_link(my_store),
{ok, A} = beamai_agent:new(#{llm => LLM,
                            memory => {store, beamai_chat_memory_ets:handle(my_store)}}),

%% (e) 完全自定义策略：实现 beamai_memory_provider 的 4 个 callback（摘要/RAG/token 窗口…）
{ok, A} = beamai_agent:new(#{llm => LLM, memory => {my_summary_memory, Ref}}).
```

对自管存储套窗口：用默认 provider 的 `new/2` 构造再传入（`{Mod, Ref}` 直接作为 provider）：

```erlang
W = beamai_memory_provider_default:new(beamai_chat_memory_ets:handle(my_store), 20),
{ok, A} = beamai_agent:new(#{llm => LLM, memory => W}).
```

**自定义记忆策略**只需实现 `beamai_memory_provider` 的 4 个 callback：

```erlang
-module(my_summary_memory).
-behaviour(beamai_memory_provider).
-export([history/2, append/3, prepare/3, clear/2]).

history(Ref, ConvId) -> [_Msg].             %% 开场载入跨轮历史
append(Ref, ConvId, Msgs) -> ok.            %% 持久化（user/assistant/tool 结果）
prepare(Ref, ConvId, Messages) -> [_Msg].   %% 发送前变换（摘要/召回/裁剪；恒等即不变换）
clear(Ref, ConvId) -> ok.
```
```erlang
{ok, A} = beamai_agent:new(#{llm => LLM, memory => {my_summary_memory, MyRef}}).
```

> `memory => {Mod, Ref}` **直接**作为 provider（须实现 `beamai_memory_provider`），不做
> 任何归一/兼容包装；要用裸存储后端请显式写 `{store, Handle}`。
>
> **默认 store 的生命周期**：beamai_agent 作为 OTP 应用启动时，默认 store 纳入监督树
> （permanent，崩溃自动重启）；未启动应用（库式直接调用 / 裸 eunit）时回退为懒启动的
> 孤儿单例。需要可控生命周期/持久化的场景请用自管 store 句柄或自定义 provider。

## 自定义 Filter（chat / tool）

Filter 是 **ChatClient 级**机制（不是 agent 特性——agent 的记忆/回调都不走 filter）。
`new/1` **没有顶层 `filters` 键**。要在 agent 用到的 ChatClient 上加 filter，走
**预构建 ChatClient，传 `chat_client =>`**（filter 在 `beamai_chat_client:new/2` 一次性给出，
注册顺序即层序：列表靠前 = 外层；传 ChatClient 时 LLM 需自行 `add_chat_model`；
记忆仍由 `memory` 配置独立解析为 provider，与 ChatClient 无关）：

```erlang
%% around_chat：Req = #{messages, context, opts}，Next 返回 #{response, context}
LogChat = beamai_filter:new(<<"log_chat">>,
    #{around_chat => fun(#{messages := Msgs} = Req, _FCtx, Next) ->
        io:format("发往 LLM ~p 条消息~n", [length(Msgs)]),
        Next(Req)
    end}),

%% around_tool：Req = #{tool, args, context}，Next 返回 #{result, context}
TimeTool = beamai_filter:new(<<"time_tool">>,
    #{around_tool => fun(#{tool := Spec} = Req, _FCtx, Next) ->
        T0 = erlang:monotonic_time(millisecond),
        Resp = Next(Req),
        io:format("工具 ~s 耗时 ~p ms~n",
                  [maps:get(name, Spec, <<>>), erlang:monotonic_time(millisecond) - T0]),
        Resp
    end}),

K0 = beamai_chat_client:new(#{}, [LogChat, TimeTool]),
K1 = beamai_chat_client:add_chat_model(K0, beamai_chat_model:create(openai, #{model => <<"gpt-4o">>})),
{ok, A} = beamai_agent:new(#{chat_client => K1, memory => {window, 20}}).
```

**Filter hook 速查**

| hook | 粒度 | Req 形状 | Next 返回 |
|------|------|----------|-----------|
| `around_turn` | 每 turn 一次 | `#{messages, context, resume, load_history}` | 工具循环结果 tuple |
| `around_step` | 每轮迭代一次（含该轮工具执行） | `#{messages, context, iteration, tool_calls_made}` | `#{status, messages, context, tool_calls_made, ...}` |
| `around_chat` | 每轮迭代一次 | `#{messages, context, opts}`（流式另带 `stream => true`） | `#{response, context}` |
| `around_tool` | 每个 tool call 一次 | `#{tool, args, context}` | `#{result, context}` |

- 闭包签名 `fun(Req, FCtx, Next) -> Resp`：前置改 `Req` 再 `Next(Req2)`；后置改 `Resp`；
  短路则不调 `Next` 直接返回。
- **注册顺序即层序**（filters 列表靠前 = 外层）。agent 不再自动注入 memory/callback
  filter（记忆/回调由 tool loop 自管）；invoke_chat 仅按 opts 在调用时追加临时的
  system_prompt filter（**最内层**）。你加的 filter 在其外层，看到的是本轮要发送的
  消息（不含系统提示——系统提示在最内层才注入）。
- 只做观测（日志/统计/中断）时优先用 **callbacks**，无需手写 filter。

## 子 Agent 委派（agent-as-tool）

`beamai_agent_delegate:tool/1` 生成一个**委派工具**（opt-in，加进 ChatClient/plugins 才生效）。
对标 Hermes `delegate_task` / OpenClaw `sessions_spawn`：**进程隔离 + 会话隔离**（默认），
上下文**显式传入**（`context` 参数由父 LLM 填、`seed` 由程序注入），**只把子 agent 的结论**
作为工具结果回流父记忆。

- **进程隔离(默认 `isolation => process`)**：子 agent 在 spawn_monitor 的独立进程里跑;
  子崩溃/超时只回 `{error,_}`(变成 error 工具结果),**绝不炸父进程**;`timeout`(默认 60s)
  对单次委派设上限并 kill 失控子 agent。`isolation => inline` 退回当前进程同步跑(省 spawn、
  无隔离/超时,仅适合可信轻量子任务)。
- **会话隔离**：子 agent 全新会话、`memory => false`、对父历史零知识(可由 subagent 配置覆盖)。

```erlang
Delegate = beamai_agent_delegate:tool(#{
    name => <<"delegate_research">>,
    description => <<"把子任务交给 researcher 子 agent"/utf8>>,
    %% 据本次调用构造子 agent（自带角色/工具/LLM；默认 memory=false、fresh conv）
    subagent => fun(_Args, _Ctx) ->
        #{llm => LLM, system_prompt => <<"你是 researcher"/utf8>>, plugins => [researcher_tools]}
    end,
    %% 可选:程序化注入“父记忆的一部分”（闭包捕获父 provider，自定义 scope）
    seed => fun(_Args, _Ctx) ->
        format(scope(beamai_memory_provider:history(ParentMem, ParentConv)))
    end,
    isolation => process,   %% 默认;独立进程 + 超时（inline 退回当前进程）
    timeout => 60000        %% 默认 60s;超时则 kill 子 agent 返回 {error, sub_agent_timeout}
}),
K  = beamai_chat_client:add_tools(beamai_chat_client:add_chat_model(beamai_chat_client:new(), Llm), [Delegate]),
{ok, Parent} = beamai_agent:new(#{chat_client => K, memory => ParentMem, conversation_id => ParentConv}).
```

- **工具参数**:`task`(必填)+ `context`(可选,父 LLM 自行填写要传给子的背景)。
- `context` + `seed` 与 `task` 拼成子 agent 的输入;子 agent 跑完经 `result`（默认取
  `content`）提取回传。
- **并行委派**(两种)：
  1. 父一轮发多个 `delegate` 调用 + `parallel_tools=true` → `execute_concurrent` 并发(但**依赖模型肯把多个工具塞进一轮**);
  2. **`beamai_agent_delegate:fanout_tool/1`**(推荐,确定性并发)：LLM **一次**调用传 `tasks => [...]`,
     每个子任务由独立子 agent **并发**执行,全部完成/超时后汇总返回——不依赖模型批处理。
- **程序化 fan-out**：`beamai_agent_delegate:run_many([{SubConfig, Prompt}], Timeout)` 直接并发跑
  一批子 agent(spawn_monitor 全部→gather,整批截止超时,崩溃/超时各记 error),返回按序结果列表。
- 想"跨 agent 共享知识库",用独立共享 store + 一个检索工具（OpenClaw 范式），而非继承父记忆。

**上下文传播（`context_mode`）**：缺省 `isolated`（上面描述的行为）。`forked` 让子 agent 先看到父会话
历史的副本再接 task：

```erlang
Delegate = beamai_agent_delegate:tool(#{
    name => <<"delegate">>,
    subagent => fun(_Args, _Ctx) -> #{llm => LLM} end,
    context_mode => forked,          %% isolated | forked | delegated | fun((ParentMsgs, Args, Ctx) -> Msgs)
    parent_memory => ParentMem,      %% 非 isolated 时必填：父 agent 的 memory provider
    parent_window => 10              %% 可选：只取最后 10 条
}).
```

- 副本按调用方 context 的 `conversation_id` 从 `parent_memory` 读，只留 user 与有文字的 assistant 消息
  （父会话此刻停在未答的委派调用上，工具调用 / 结果不带过去）；子 agent 的消息不写回父会话。
- `delegated` 目前与 `forked` 相同：直接写父会话会拆散父会话里"工具调用 / 工具结果"的配对。
- 自定义 fun 拿到父会话原始历史，返回子 agent 的初始消息。
- subagent 配置里显式给了 `memory` 时以它为准。

### 异步管理（子 agent 管理器）

所有委派统一经 `beamai_subagent_manager`(常驻 gen_server,受监督;库式调用时懒启动)。
同步 `tool/fanout/run_many` 是它之上的"spawn→await→drop"封装;需要**长跑/监控/监督**时
用异步管理:

```erlang
%% 程序化 API
{ok, Id} = beamai_subagent_manager:spawn(#{subagent => Cfg, prompt => P, owner => O}),
beamai_subagent_manager:list(O),          %% 运行中/已完成都在
beamai_subagent_manager:result(Id),       %% {ok,Outcome} | {error, not_ready|not_found}
beamai_subagent_manager:kill(Id),         %% kill 运行中
beamai_subagent_manager:restart(Id),      %% 复用 spec 重跑（同 Id）
beamai_subagent_manager:drop(Id).         %% 移除;或 ttl 自动回收

%% LLM 工具层（让 agent 跨轮自管子 agent，按 conversation 归属隔离）
Tools = beamai_agent_delegate:management_tools(#{subagent => fun(A,C) -> #{llm=>LLM} end}),
%% => spawn_subagent / list_subagents / subagent_result / kill_subagent / restart_subagent
```

- 状态机:running → done | failed(崩溃) | killed;每个子 agent 独立监督进程,崩溃只记
  `failed`、不炸管理器/父。
- 结果回收:`drop/1` 显式,或启动时 `subagent_ttl`(app env)到点自动清。
- 同步 vs 异步:简单"做子任务给答案"用 `tool/fanout`(阻塞拿结果);"起一批长任务、监控、
  按需取/kill/restart"用管理器 API / 管理工具。

```erlang
%% fan-out 工具：一次调用并发起 N 个子 agent
Fanout = beamai_agent_delegate:fanout_tool(#{
    name => <<"research_all">>,
    subagent => fun(Args, _Ctx) -> #{llm => LLM, system_prompt => <<"researcher">>} end,
    timeout => 60000
}),
%% 或程序化并发
Results = beamai_agent_delegate:run_many(
    [{#{llm => LLM}, <<"task A">>}, {#{llm => LLM}, <<"task B">>}], 60000).
%% => [{ok, <<"...">>}, {ok, <<"...">>}]
```

## 事件消费者（event_consumers）

`event_consumers => [fun((Event) -> any())]` 同步收到统一事件（`beamai_agent_event`），崩溃只记日志。
慢的消费者（写数据库、发 HTTP）用 `beamai_agent_event:async_consumer/1,2` 包一层：事件交给专用进程按序处理，
不阻塞 agent。

```erlang
Audit = beamai_agent_event:async_consumer(fun(E) -> audit_log:write(E) end,
                                          #{max_queue => 10000,   %% 积压超过即丢弃新事件
                                            on_drop => fun(_E) -> counter:inc(dropped) end}),
{ok, A} = beamai_agent:new(#{llm => LLM, event_consumers => [Audit]}).
%% worker 监控 owner（缺省为调用 async_consumer 的进程），owner 退出后处理完积压再退出
```

## 回调类型

| 回调 | 触发时机 | 参数 |
|------|----------|------|
| `on_turn_start` | 新 turn 开始 | `(Meta)` |
| `on_turn_end`   | turn 正常完成 | `(Meta)` |
| `on_turn_error` | turn 执行出错 | `(Reason, Meta)` |
| `on_llm_call`   | 每次 LLM 调用前 | `(Messages, Meta)` |
| `on_llm_result` | 每次 LLM 返回后（含中间轮，可取各次 usage） | `(Response, Meta)` |
| `on_llm_event`  | 流式模式下 provider 每个原始流事件（仅 `stream` / `stream_resume`） | `(Event, Meta)` |
| `on_tool_call`  | 每个工具调用前，可返回 `{interrupt, Reason}` | `(Name, Args)` 或 `(Name, Args, Info)` |
| `on_tool_result`| 每个工具执行得到结果后（并发时谁先完成谁先触发） | `(Name, Result)` 或 `(Name, Result, Info)` |
| `on_state_change` | 工具 writes 折叠进 state 槽、且 state **确实变了** | `(State, Meta)` |
| `on_message_start` | 一条 assistant 消息开始前（LLM 调用前分配 id） | `(MessageId, Meta)` |
| `on_message_end` | 一条 assistant 消息落定后（无消息落定则 `undefined`） | `(Message, Meta)` |
| `on_token`      | 流式模式逐 token 实时推送（`Meta` 带 `message_id`） | `(Token, Meta)` |
| `on_interrupt`  | 进入中断状态 | `(IntState, Meta)` |
| `on_resume`     | 从中断恢复 | `(IntState, Meta)` |

> `Meta` 含 `agent_id / agent_name / conversation_id / turn_count / run_id / timestamp`。
>
> `on_state_change` 在**屏障处**（整批工具执行完、结果尚未交给下一轮 LLM 之前）
> 触发，参数是折叠后的**整份** state；不变就不发。每个 turn 的 state 初值来自
> agent 配置的 `initial_state`（turn 的 context 每轮新建，不种就从空 state 起步）
> —— 宿主用它把外部持有的状态灌进来，工具经 writes 在其上增量修改。
>
> 一轮 turn 里 assistant 文本**不止一条消息**（工具循环每迭代产出一条，直返还会
> 再合成一条），`on_token` 是连续的裸 token 流分不出边界。`on_message_start` /
> `on_message_end` 恒成对（失败路径的 `Message` 为 `undefined`），配合 `on_token`
> 的 `Meta.message_id` 就能把 token 归到正确的消息。`message_id` 不进消息历史。
>
> `on_token` 给的是归一化后的**文本**；`on_llm_event` 给的是 provider 原样解出的
> SSE chunk（binary 键、各家形状不同、不归一化）。tool_calls 的 `arguments` 增量、
> thinking / reasoning 增量、逐块 usage 只在后者里有——它们既不是文本、也在汇聚成
> 统一响应时被抹掉。
>
> 两个工具回调按注册函数的 **arity** 分派：写 `Fun/2` 即旧签名；写 `Fun/3` 则末位
> 额外收 `Info` —— `Meta` 加上本次调用的关联字段（`on_tool_call` 带 `tool_call_id`；
> `on_tool_result` 带 `tool_call_id` / `args`，工具失败时另有 `error`）。
> `parallel_tools` 缺省开启、`on_tool_result` 触发顺序不定，`tool_call_id` 是把结果
> 配回具体调用的唯一依据——需要逐调用上报进度的宿主请用 `Fun/3`。
> `on_llm_result` 的 `Response` 是原始 `beamai_chat_response`，可经访问器取
> `content / tool_calls / usage / finish_reason`——这是观测**每次**（含中间轮）token
> 用量的唯一途径（`run` 结果的 `usage` 只反映最后一次）。

## 依赖

- `beamai_core`（ChatClient、Context、Filter、Tool）
- `beamai_llm`（LLM 调用）

## 许可证

Apache-2.0
