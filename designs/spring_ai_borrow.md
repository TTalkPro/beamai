# BeamAI 借鉴 Spring AI 2.1 / Spring AI Agent 0.8

> 任务清单：[`tasks/spring_ai_borrow.md`](../tasks/spring_ai_borrow.md)
> 创建日期：2026-12-06
> 来源：Spring AI 2.1.0 GA（2026-11-20）、孵化中的 Spring AI Agent 0.8.0（2026-12-03）
> 前序：[`runtime_hardening_round2.md`](runtime_hardening_round2.md)（2.1.0）

## 1. 背景与原则

Spring AI 2.1 新增了 Session API（只追加事件日志 + 投影视图 + 压缩）、消息部件、FinishReason 分类、
工具确认、工具调用限额、拒答统一错误族、DecisionModel 和一个图运行时（Spring AI Agent）。
本轮逐项对照 beamai 现有实现，**只做缺的、或者 Spring 的设计明显更好的**。

原则：

1. 公共 API 向后兼容（beamai_muse 等下游在用）。新能力一律是新模块、新可选键或新函数；缺省行为不变。
2. 不引入新依赖。Erlang 习惯：behaviour + 回调模块 + ETS 缺省实现；纯数据 map，纯函数优先。
3. 每一项都要有测试，含失败路径（摘要失败、版本冲突、拒答、限额触发、分支被杀）。

## 2. 差距表

| # | Spring 特性 | beamai 现有 | 判定 | 决定 |
|---|---|---|---|---|
| 1 | Session API：只追加事件日志 + 边界式压缩 + 全量 recall + 接 agent | `beamai_chat_memory` / `beamai_memory_provider`（含滑动窗口） | 不适用 | **不做（已撤回）**：会话怎么存、何时压缩、能否回溯检索属于上层应用的决策，由宿主（beamai_extra、keelson 等）用 filter + 现有记忆挂点（`beamai_chat_memory` / `beamai_memory_provider`）实现；beamai 作为 agent 底层不为它定接口（§3） |
| 2 | 消息部件：有序 parts，reasoning/tool_call 带不透明 payload 原样回放，unknown 保留原 JSON | 有 `content_blocks`（thinking+signature、redacted_thinking、Responses reasoning+encrypted_content、tool_use），回放已做；**未知块被丢弃** | 部分 | **做**：`beamai_message:parts/1` 中性视图；Anthropic 未知块保留为 `#{type => unknown, raw}` 并按原序回放 |
| 2 | 流式 partial tool-call 部件 | `on_raw_event` 通道透出原始 chunk（含参数增量），刻意不归一；累加器只在流末产出完整 tool_calls，不会把半截调用入库 | 有（设计不同） | 不做：现有设计已保证"半截调用不当调用、不入库"；归一化增量会替宿主裁剪字段（见 beamai_chat_client 注释） |
| 3 | FinishReasonCategory + 保留原始值 | `finish_reason` 已是中性枚举（11 种）；截断流已归 `length_limit`；原始值只在 `raw` 里 | 部分 | **做**：`finish_category/1`、`raw_finish_reason/1`、`is_refusal/1` |
| 4 | 工具确认 `requires_confirmation`：整批先停、逐个决策、无状态续跑、按元数据/名字/参数匹配 | `on_tool_call` 门 + `interrupt_tools` + `sensitive`/`approval_filter`。门的语义是"首个被拦的中断、**同批安全的先执行**、其余被拦的 skipped"，resume 一次只决策一个 | 部分 | **做**：新中断类型 `confirmation`——整批一个都不跑、返回全部待确认调用、`beamai_agent:confirm/2,3` 逐个决策；放弃未决时沿用已有 `heal_dangling` |
| 5 | 每 turn 工具调用限额（每工具 40 / 总 150），throw 或告诉模型 | 只有总数 `max_tool_calls`（缺省 infinity，超限报错），无按工具限额、无"告诉模型"模式 | 部分 | **做**：`max_tool_calls_per_tool`、`tool_call_limit_mode => error \| tell_model`；缺省按 Spring 开：每工具 40 / 总 150（2026-12-06 用户定）|
| 5 | 多轮 token 用量累加 | `run_result.usage` 只是最后一次 LLM 调用 | 缺 | **做**：`run_result.total_usage`（逐轮累加），`usage` 保持原义 |
| 6 | 拒答标记；结构化输出重试不重试拒答；统一错误族 content_filtered ⊃ guardrail_refusal | `finish_reason` 有 `refusal`/`content_filtered`；`safeguard_filter` 合成 `content_filtered`；校验 turn filter **会重试拒答** | 部分 | **做**：`is_refusal/1`；校验 filter 遇拒答不重试（可选 `on_refusal => error`）；`beamai_llm_error:content_filtered/2` 错误族。缓存：beamai 没有响应缓存，不适用 |
| 7 | DecisionModel：有序题目、逐题拒答、is_yes 阈值、ranked options、nearest/expected/rounded level | `beamai_decision` 已有（System One 协议：typesafe/dashscope/systemone/mock），题目是**无序 map**，无拒答、无这些访问器 | 部分 | **做**：有序题目（列表）、`refused` 回答、补访问器 |
| 7 | 用聊天模型兜底的决策实现 | 无（只有专用决策 API） | 缺 | **做**：`beamai_decision_provider_chat`（结构化 JSON + 模型自报分布，**未校准**，文档写明）。logprobs 暂不做（见 §9） |
| 7 | 内置用法：文档重排、文档过滤、决策工具索引、Judge（每准则阈值、一次调用）、self-refine | `classify/judge/rate` 便捷接口；无文档重排/过滤、无工具索引、无多准则 Judge | 缺 | **做**：`beamai_decision_uses`（rerank/filter）、`beamai_decision_tool_index`（实现 `beamai_tool_index`）、`beamai_decision_judge`（+ self-refine turn filter） |
| 8 | 图运行时：并行节点 + 选择策略 | 无图层。工具并发（`execute_concurrent`）、`run_many` 只有"全部等完" | 缺 | **做**：`beamai_parallel`（core）：all / first(N) / first_matching / at_least(N,T) / succeeded_within(T) + with_timeout，未选分支 kill |
| 8 | 子 agent 上下文传播 delegated / forked / isolated / custom | `beamai_agent_delegate` 只有 isolated（+ seed 文本） | 部分 | **做**：delegate 配置 `context_mode`，forked/delegated 从父会话记忆复制消息 |
| 8 | 每节点 / 每工具轮 checkpoint，崩溃后从最后完成步续跑 | HITL 暂停快照（`pause_store`，含原子认领）；记忆每步持久化 + `heal_dangling` | 部分 | 不做（§9） |
| 8 | 扩展模型：同步 fail-fast hook、同步拦截器、异步监听器（失败隔离） | 拦截器 = filter（turn/step/chat/tool 四链）；回调同步、吞异常；事件消费者同步、失败隔离 | 部分 | **做**：`beamai_agent_event:async_consumer/1`（异步、保序、失败隔离）。fail-fast hook 用 around_turn filter 即可表达，不另造 |
| 8 | 节点迭代预算（缺省 100） | `max_tool_iterations`（缺省 10） | 有 | 不做 |
| 9 | MCP 客户端：不可达服务器的工具冷却期内剔除 | 本仓库没有 MCP 客户端（只有 `beamai_jsonrpc`/`beamai_sse` 这两个公用件） | 不适用 | 不做 |
| — | Spring Boot 自动配置、向量库、Micrometer、托管 provider 专用决策 API | — | — | 不做：不适用或无法测试 |

## 3. ~~Session（批次 B）~~（已撤回，2026-12-06）

初版按 Spring AI 2.1 Session API 在 beamai_core 加了 `beamai_session`（存储 behaviour + 投影）、
`beamai_session_ets`、`beamai_session_compaction`、`beamai_session_recall`（`conversation_search` 工具）、
`beamai_session_memory`，已实现并通过测试；之后用户定**整体撤掉**，模块、测试与文档均已删除。

理由：
- beamai 是 agent 的底层（模型调用、工具循环、filter 链、记忆挂点）。会话怎么存、何时压缩、能否回溯检索属于上层应用的决策，由宿主（beamai_extra、keelson 等）用 filter + 现有记忆挂点（`beamai_chat_memory` / `beamai_memory_provider`）实现；beamai 作为 agent 底层不为它定接口。
- 初版事实上是**第二套记忆**，还得靠 `beamai_session_memory` 包回 `beamai_memory_provider` 才接得上——
  说明它不属于这一层。Spring 把 Session 放进核心是因为它是全家桶框架，分层与本仓不同。
- 以后若要只追加日志 / 压缩 / recall，放在上层（如 beamai_extra），基于 filter 与记忆 behaviour 实现。

## 4. 消息与响应模型（批次 A）

### 4.1 FinishReason 分类

`beamai_chat_response:finish_category/1`：

| category | finish_reason |
|---|---|
| completed | complete, stop_sequence |
| truncated | length_limit, insufficient_resource, aborted |
| tool_call | tool_use |
| filtered | content_filtered, refusal |
| other | pause_turn, error |
| unspecified | unknown |

`raw_finish_reason/1`：按 provider 的原始字段（`choices[0].finish_reason` / `stop_reason` / `done_reason`
/ `status`）从 `raw` 里取，取不到返回 `undefined`。`is_refusal/1`：finish_reason ∈ {refusal,
content_filtered} 或 `metadata.refusal` 存在（OpenAI Responses 的 refusal 部件）或
`metadata.guardrail_refusal = true`（safeguard_filter 合成）。

### 4.2 Parts 视图

`beamai_message:parts/1` 把消息变成有序部件列表（中性视图，不改存储格式）：

```erlang
#{type := text, text := binary()}
#{type := reasoning, text := binary(), payload := term()}        %% thinking 块 / redacted / Responses reasoning，payload 为原块
#{type := tool_call, id, name, arguments}
#{type := tool_result, id, name, content}
#{type := media, part := map()}
#{type := unknown, raw := map()}
```

有 `content_blocks` 按块原序，否则 text + tool_calls。Anthropic 解析不再丢未知块（`server_tool_use`、
`web_search_tool_result` 等）：保留为 `#{type => unknown, raw => Block}`；消息适配器在含未知块时按块原序
回放（未知块原样发回）。不含未知块的消息回放结果与现在逐字节相同。

## 5. 工具循环（批次 C）

### 5.1 工具确认

触发：tool spec `requires_confirmation => true`，或 agent 配置

```erlang
confirmation => #{tools => [<<"mcp__fs__write">>],          %% 按名字（MCP 等没有元数据的工具）
                  match => fun((Name, Args, Spec | undefined) -> boolean())}  %% 看参数
```

检测顺序：interrupt_tools（模型主动求助）→ **确认** → on_tool_call 门。命中确认时，本批**一个都不执行**，
返回 `{interrupt, Info, Agent}`，`interrupt_type = confirmation`，`Info.pending_tool_calls` 为全部待确认调用
（`#{id, name, arguments}`），`Info.tool_calls` 为整批（含不需确认的）。

续跑：`beamai_agent:confirm(Agent, Decisions)` / `confirm(Agent, Decisions, Opts)`，Decisions 为
`#{Id => approve | {approve, NewArgs} | reject | {reject, Note}}`（键 binary）。等价于
`resume(Agent, confirm, #{decisions => Decisions})`。每个待确认调用必须有决策，否则 `{error,
{missing_decisions, Ids}}`（不认领暂停）。整批按原序执行：被拒的合成"已拒绝[：理由]"结果，其余经 TCM 执行。
暂停期间循环不持有状态（快照在 interrupt_state / pause_store 里，与现有 HITL 一致）。用户不决策直接开新 run
→ 已有 `heal_dangling` 给悬空调用补"已取消"结果。

### 5.2 限额

- `max_tool_calls_per_tool => pos_integer() | infinity`（缺省 40，同 Spring）；`max_tool_calls` 缺省由 infinity 改为 150（2026-12-06 用户定；infinity 关闭）
- `max_tool_calls`（已有，缺省 infinity；Spring 缺省 150）
- `tool_call_limit_mode => error | tell_model`（缺省 tell_model，2026-12-06 用户定，与 clj-agent 一致）

error 模式：按工具限额在执行本批前检查，超限 `{error, {tool_call_limit_exceeded, #{tool, limit, calls}}}`；
总数沿用原有检查（`{error, {max_tool_calls, Calls}}`，形状不变）。tell_model 模式：本批里超限的调用不执行，
合成结果"已达调用上限（N 次），不要再调用，用已有信息回答"，其余照常执行，循环继续（由 max_tool_iterations 兜底）。

### 5.3 用量累加

step 请求/响应带可选 `usage`，逐轮累加；最终响应 `metadata.total_usage`，`run_result.total_usage`。
`run_result.usage` 仍是最后一次调用（兼容）。

### 5.4 拒答

`validation_turn_filter` / `schema_validation_turn_filter`：最终响应 `is_refusal` 时**不重试**，原样返回；
Opts `on_refusal => error` 时返回 `{error, {content_filtered, #{kind => guardrail_refusal |
provider_filter, ...}}}`。`safeguard_filter` 合成的响应加 `metadata.guardrail_refusal = true`。
`beamai_llm_error:content_filtered(Kind, Detail)` / `is_content_filtered/1` 统一错误族。

## 6. Decision（批次 D）

### 6.1 现有门面增强（兼容）

- 题目可为 map（旧）或 `[{Id, Q}]` 列表（新，保序）。响应多 `order => [Id]`；`ordered_answers/1` 按题序返回。
- 回答新增 `#{type := refused, reason := binary()}`：wire 上 `{"type":"refusal"}` 或 `{"refusal": "..."}`
  归一为它；一题拒答不影响其他题。`is_refused/2`。
- 访问器：`is_yes/2,3`（阈值缺省 0.5）、`ranked_options/2`、`nearest_level/2`（并列取离期望值近的）、
  `expected_level/2`（∑ i·p_i）、`rounded_level/2`。

### 6.2 `beamai_decision_provider_chat`

`beamai_decision:create(chat, #{chat_model => ChatConfig})`。把题目渲染成一段提示，要求模型只回一个 JSON：
每题给概率分布（noul → `{"yes": p}`，choice → `{"probabilities": {...}}`，score → `{"probabilities":
{"0":..}}`，或 `{"refusal": "..."}`）。解析后归一化（和为 1），choice 的 confidence = 最大概率，score 的
score = 期望值。**模型自报概率，未校准**——文档写明，只用于排序/粗阈值。解析失败 → `{error,
{invalid_decision_output, Text}}`（与 invalid_response 一样不重试；聊天模型自身的 429 / 5xx 照常走
decide 的重试）。响应 `metadata.calibrated = false`。

### 6.3 内置用法

- `beamai_decision_uses:rerank(Config, Query, Docs, Opts)`：每个文档一道 noul 题"是否回答了查询"，**一次调用**，
  按 P(yes) 降序，返回 `[{Doc, P}]`；`top_k`、`min_score`。
- `beamai_decision_uses:filter(Config, Query, Docs, Opts)`：每文档三道题（相关 / 含提示注入 / 与查询矛盾，
  可选 checks，缺省相关 + 注入），一次调用，返回 `{ok, Kept, Dropped}`（Dropped 为 `[{Doc, [Reason]}]`，
拒答按不通过），阈值 `relevance`（0.5）、`injection`（0.5）、`contradiction`（0.5）。
- `beamai_decision_tool_index`：实现 `beamai_tool_index` behaviour（build 时 Opts 带 `decision`），
  search 一道 choice 题（工具名 + `none`），选 none 或置信度低于阈值返回 `[]`。
- `beamai_decision_judge`：`new(Config, Criteria)`，Criteria `[{Name, yes_no | noul, Text, Threshold}
  | {Name, score, Text, Levels, Level}]`，一次调用答全部准则；score 准则通过 = P(level ≥ Level) ≥ 0.5；
  `evaluate/2,3` 返回 `#{pass, results, failed}`。`self_refine_filter(Judge, MaxAttempts)`：turn filter，
  最终答案不过关就把未过准则作为反馈重入（复用 validation 的重入机制）。

## 7. 运行时（批次 E）

### 7.1 `beamai_parallel`

```erlang
beamai_parallel:run([fun(() -> term())], Policy) -> {ok, [term() | undefined]} | {error, term()}
```

Policy：`all` | `{first, N}` | `{first_matching, Pred}` | `{at_least, N, Timeout}` |
`{succeeded_within, Timeout}` | `{with_timeout, Policy, Timeout}`。分支在 `beamai_proc` 子进程里跑（被杀时整棵树
退出）；策略在开始时、每次完成、超时时各被询问一次，返回 `wait | {select, [Idx]} | {fail, R} | unsatisfiable`。
未选中分支 kill；输出按声明顺序，未选中为 `undefined`。分支抛异常算失败：`all` 立刻失败，其他策略在还可能满足时忽略。

### 7.2 子 agent 上下文传播

`beamai_agent_delegate` 配置 `context_mode => isolated | forked | delegated | fun((ParentMsgs, Args, Ctx) -> Msgs)`
（缺省 isolated，即现状），配 `parent_memory => Provider`（非 isolated 时必填，构造工具时校验）。

- forked：从父会话（调用方 context 的 conversation_id）读 history，只留 user 与有文字的 assistant 消息
  （去掉 system、tool_calls、tool 结果——父会话此刻停在未答的委派调用上，原样带过去是悬空调用），
  `parent_window => N` 只取最后 N 条。副本装进只读种子记忆 `beamai_agent_seed_memory`（history 恒为副本，
  append 不落地），子 agent 一次 run 只在开头读一次历史，正好够用，也不需要临时存储与清理。
- delegated：**实现上与 forked 相同，保留为别名（2026-12-06 用户定）**。Spring 的 delegated 让子 agent 直接读写父会话；但 agent-as-tool
  时父会话处于"调用已发、结果未回"，往里插子 agent 的消息会拆散 tool_call / tool 结果配对（OpenAI 等直接
  400）。请求与最终答案本来就以工具参数 / 工具结果的形式回到父会话，因此不做直接写入。（初稿说"异步管理
  工具下 delegated 回写"，实现时发现同样会打乱父会话顺序，放弃。）
- fun：拿父会话原始历史，返回子 agent 的初始消息，自定义裁剪。
- subagent 配置显式给了 memory（非 false / none）时以它为准，不注入副本。

### 7.3 异步事件消费者

`beamai_agent_event:async_consumer(Fun)` 返回一个 consumer：事件发给一个专用进程按序处理，消费者崩溃只记日志，
不阻塞 agent。`async_consumer(Fun, Opts)`：`max_queue`（缺省 10000）——worker 邮箱已达上限时丢弃新事件并调
`on_drop(Event)`（防慢消费者撑爆内存）；`owner`（缺省调用进程）——worker 监控它，owner 退出后处理完已排队的
事件再退出（consumer 是个 fun，没有别的地方能收尾）。

## 8. 测试

| 模块 | 断言 |
|---|---|
| beamai_message_parts_tests / beamai_llm_unknown_blocks_tests | finish_category 全表、raw_finish_reason、is_refusal、parts、Anthropic 未知块保留与回放 |
| beamai_tool_confirmation_tests | 整批不执行；逐个决策；缺决策报错；按名字/参数匹配；拒绝带理由；放弃后 heal |
| beamai_tool_call_limits_tests | 每工具限额 error / tell_model；total_usage 累加 |
| beamai_refusal_tests | 校验 filter 不重试拒答；on_refusal=error；safeguard 标记 |
| beamai_decision_borrow_tests | 有序题目、逐题拒答、访问器、chat provider、rerank/filter/tool index/judge/self-refine |
| beamai_parallel_tests | 五种策略 + with_timeout；未选分支确被 kill；声明序输出 |
| beamai_delegate_context_tests | forked/delegated 子 agent 看得到父消息（不含工具调用）、窗口、自定义、显式记忆优先、不写回父会话；isolated 看不到；async_consumer 保序、不阻塞、崩溃隔离、超限丢弃、随 owner 退出 |

## 9. 不做的项与理由

- **checkpoint / 崩溃续跑**：beamai 的 agent 是值（map），HITL 暂停已有快照 + 原子认领；记忆每步持久化，
  崩溃后重开 run 时 `heal_dangling` 补齐悬空调用。要做到"从最后完成的工具轮续跑"需要持久化 loop 的
  within-run 状态（迭代计数、tool_calls_made、state 槽）并定义幂等语义，属于独立设计，留待后续。
- **fail-fast hook**：around_turn filter 抛错即让 run 失败，已能表达；另造一套 hook 只会多一个概念。
- **节点迭代预算**：beamai 没有图；`max_tool_iterations` 即循环预算。
- **流式 partial tool-call 部件归一**：见差距表第 2 行。
- **决策 logprobs**：OpenAI 兼容端点的 logprobs 只对单 token 候选有意义（是/否、单字母选项），各家返回形状与
  是否支持差异大、本地无法验证；先交付结构化 JSON 版本，logprobs 列为后续可选项。
- **Session**：已撤回，见 §3。
- **MCP 冷却**：本仓库无 MCP 客户端。
- **响应缓存不存拒答**：beamai 没有响应缓存。
- Spring Boot 自动配置、向量库、Micrometer、托管专用决策 API：不适用 / 无法测试。

## 10. 风险

| 风险 | 缓解 |
|---|---|
| 压缩的 LLM 调用让 turn 变慢 | 只在 trigger 触发时跑；失败吞掉；可不配 summarizer 只做窗口 |
| 确认中断与现有 on_tool_call 门叠加 | 检测顺序固定、确认优先；文档写明续跑时不再过门（与已有 approved 路径一致） |
| 解析器保留未知块改变回放 | 只在出现未知块时走按块回放；无未知块的消息输出不变（有测试） |
| chat 决策 provider 概率不可靠 | 文档明确"未校准"；只给排序/粗阈值用 |
