# 内置 Compaction Memory Provider

日期：2026-12-16

## 目标

提供开箱即用的**压缩策略层**，让用户只依赖 beamai 就能处理长工具循环与长对话上下文，
不必自己实现 `beamai_memory_provider`。它沿用现有分层：

- `beamai_chat_memory` 是存储后端；
- `beamai_memory_provider_compaction` 是策略，不自带存储；
- `history/2` / `append/3` 仍持久全量历史，`prepare/3` 只变换发送视图。

## 命名决策

新模块叫 `beamai_memory_provider_compaction`，不叫 `beamai_compaction_memory`。
原因是它和 `beamai_memory_provider_default` 同层、同协议（`beamai_memory_provider`
behaviour），策略实现统一 `beamai_memory_provider_*` 命名。名字里的 `memory_provider`
放在 `compaction` 前面，符合“协议/角色 + 策略名”的顺序；`memory` 不重复放在后缀。

不新增 `beamai_ets_store`：beamai 已有 `beamai_chat_memory_ets`，它就是 store 层的
默认后端；compaction provider 只包这个 store，避免同名同职责的两套 API。

## Agent 接入

```erlang
%% threshold 简写；summarizer 缺省 auto，用 agent 的 llm
memory => {compaction, 8000}

%% 显式选项；summarizer => undefined 表示不摘要
memory => {compaction, #{
    threshold => 8000,
    estimator => fun(Messages) -> Tokens end,
    summarizer => undefined
}}
```

直连构造时仍需要传入 store：

```erlang
Provider = beamai_memory_provider_compaction:new(Store, #{
    threshold => 8000,
    summarizer => beamai_memory_provider_compaction:chat_summarizer(LlmConfig)
}).
```

## 算法

`prepare/3` 用 `estimator`（缺省字节启发式）估算消息视图。估算 **大于** threshold 时
按顺序降级：

1. **微压缩**：截断过长的 tool result（留头、省略标记、去尾），重估；适合处理长工具输出。
2. **摘要**：找 system 之后、本轮真实用户消息之前的最大安全切点。切点不落在 tool result
   前面导致孤儿，也不把带 `tool_calls` 的 assistant 留在被摘要段尾部；然后把切点前缀换成
   `role => user, compaction => summary` 的摘要消息。
3. **丢最老**：摘要关闭 / 找不到安全切点 / 摘要失败 / 摘要后仍超限时，按安全段丢最老。

## 护住这一轮的用户原话

“真实用户消息”排除了 `compaction => summary` 标记的摘要消息，避免模型自己生成的摘要
伪装成用户输入。三段式路径都会保护它：

- 摘要路径：安全切点必须小于本轮用户消息的下标，摘要段不可能吞掉用户原话。
- 丢最老路径：用户消息落在被删段时按原次序钉在头部，其余照删。
- 微压缩只截断 tool result，不触碰用户消息。

这与 clj-agent `f88d236` 的 `:keep-last-user?` 语义一致，不搬一般化的 `:protect?`
（beamai 目前没有该需求，需要时上层 provider 可自行实现）。

## 摘要缓存与熔断

- 摘要视图缓存放在共享 ETS store（`beamai_compaction_cache`），键为 conversation_id。
- 缓存记录前缀长度 / 前缀 hash / 摘要消息；下次前缀未变时直接复用视图，不重调摘要器。
- 摘要失败记录连续失败次数；达到 `max_summary_failures`（缺省 3）后该会话熔断摘要，
  继续微压缩 + 丢最老。一次成功摘要清零。
- `clear/2` 同时清历史、摘要缓存和失败计数，避免新会话复用旧熔断状态。

摘要不是持久化：`history/2` 仍返回 store 的全量历史。

## 测试

- `beamai_memory_provider_compaction_tests`：12 个用例，覆盖阈值恒等、微压缩标记、
  丢最老护原话、system 保护、tool 配对保护、摘要替换、摘要缓存命中、摘要消息可丢而原话
  不丢、摘要失败降级、熔断、clear 重置、Agent 简写与 auto summarizer 接线。
- `beamai_compaction_live_test`：MiniMax M3.1-flash live 用例（无 `MINIMAX_API_KEY`
  自动跳过）。用工具返回不透明整数验证回灌，用 `around_chat` 抓发送视图验证摘要出现且
  本轮用户原话仍在。
