# 借鉴 clj-agent：护住这一轮的用户原话

日期：2026-12-16　来源：clj-agent `f88d236`（1.1.2，"压缩护住这一轮的用户原话"）

## 上游做了什么

clj-agent 的 `compaction-filter` 新增两个开关（缺省都关，旧行为不变）：

- `:keep-last-user?` —— 最后一条**真正的**用户消息永远留在视图里（⛔ 摘要、⛔ `<system-reminder>` 不算）；
- `:protect? (fn [message])` —— 更一般的护法，两者取并。

护住的消息在"丢最老"时**不丢**（按原次序钉在地板之后）；摘要把它所在那段摘掉时，
它被原样钉在摘要之后（摘要缓存记 `:pinned`，命中缓存照带）。

起因（观澜 2026-12-15 反馈）：长工具循环里 `drop-oldest` 第一刀就丢掉这一轮的用户原话，
模型答非所问。

## beamai 的对应位置

本文写作时（2026-12-16 上午）beamai 还没有内置 compaction——压缩/摘要按分层决定
放在上层（见 `designs/spring_ai_borrow.md` §3：会话怎么存、何时压缩属上层应用的
决策）。但 beamai 有**同一种病**：滑动窗口裁剪历史。

- `beamai_memory_provider_default:safe_window/2`（`{window, N}` 记忆策略）：
  每次发 LLM 前把历史裁成"system + 最近 N 条非系统消息"。长工具循环里，
  工具消息堆起来后，这一轮的用户原话在窗口外 ⇒ 被切掉 ⇒ 模型看不见诉求。
- `beamai_agent_delegate:window/2`（`parent_window => N`，子 agent 看父会话上下文）：
  同一类问题。

## 决定：只搬"护住用户原话"这一条

搬：

- `beamai_message:last_user_message/1` —— 取最后一条用户消息（atom / binary 角色写法都认）；
- `beamai_memory_provider_default` 的窗口：**最后一条用户消息永远在视图里**——
  在窗口内则原样保留，在窗口外则按原次序补在窗口之前（它比窗口里的都更早）；
- `beamai_agent_delegate` 的 `parent_window` 同样处理。

不搬（本文的决策；同日后续已在 `beamai_memory_provider_compaction` 补齐内置
compaction，见 [compaction_provider.md](compaction_provider.md)）：

- compaction / 摘要 / 摘要缓存 / `:pinned` 等整套机制——core 不放压缩
  （上层用 `beamai_memory_provider` 的 `prepare/3` 自管），搬进来等于造第二套记忆；
- clj-agent 的 `:protect?`（一般形式）——beamai 目前只需要"护住用户原话"这一条，
  需要一般形式时由上层 provider 自己实现即可。

代价：视图最多比窗口多一条消息（护住的那条）。

## 回归测试

- `beamai_memory_filter_tests`：`window_keeps_last_user_message_test`、
  `window_last_user_inside_window_unchanged_test`、
  `window_keeps_last_user_drops_tool_pairs_test`；
- `beamai_agent_tests:windowed_memory_keeps_turn_user_message_test`（端到端：
  工具回灌后的第二次请求里，这一轮的用户原话仍在；去掉本改动即失败）；
- `beamai_message_parts_tests:last_user_message_test`。
