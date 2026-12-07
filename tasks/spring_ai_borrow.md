# TASK: 借鉴 Spring AI 2.1 / Spring AI Agent 0.8

> 设计文档：[`designs/spring_ai_borrow.md`](../designs/spring_ai_borrow.md)
> 状态：批次 A、C–E 实施完成（未提交）；批次 B Session 已撤回
> 原则：公共 API 只增不改（下游 beamai_muse 等）；每批带失败路径测试。

## 基线（2026-12-06，HEAD cec9295）

- [x] `rebar3 eunit` 948 / 0；xref、dialyzer 0 告警。
- [x] 差距分析（Spring AI 2.1.0 GA 2026-11-20、Spring AI Agent 0.8.0 2026-12-03），结论见设计 §2。

## 批次 A：消息与响应模型

- [x] A1 `beamai_chat_response:finish_category/1` / `raw_finish_reason/1` / `is_refusal/1`。
- [x] A2 `beamai_message:parts/1`（text / reasoning / tool_call / tool_result / media / unknown）。
- [x] A3 Anthropic 未知内容块：解析保留为 `#{type := unknown, raw}`，回放时整组 content_blocks 原样按序发回。
- [x] A4 测试：`beamai_message_parts_tests`、`beamai_llm_unknown_blocks_tests`。

## 批次 B：Session（已撤回）

- [x] 2026-12-06 用户定整体撤掉：会话管理归上层，beamai 不定接口（设计 §3）。模块与测试已删除。

## 批次 C：工具循环

- [x] C1 `requires_confirmation`（tool spec / `confirmation.tools` / `confirmation.match`）；整批暂停。
- [x] C2 `beamai_agent:confirm/2,3`；决策校验（缺 / 非法 / 用在别的中断上）；按原序执行与合成拒绝结果。
- [x] C3 `interrupt_info` 带 `confirmation` / `pending_tool_calls` / `tool_calls`；事件 `approval_requested`。
- [x] C4 `max_tool_calls_per_tool` + `tool_call_limit_mode`（error / tell_model）。
- [x] C5 用量累加：step 带 `usage`，`total_usage` 进 run_result 与 metadata。
- [x] C6 拒答：校验 filter 不重试、`on_refusal`、safeguard 标记、`content_filtered` 错误族。
- [x] C7 agent 配置 `tools`。
- [x] C8 测试：`beamai_tool_confirmation_tests`、`beamai_tool_call_limits_tests`、`beamai_refusal_tests`。

## 批次 D：Decision

- [x] D1 有序题目 + `order` + `ordered_answers/1`（map 题目照旧，按 id 排序）。
- [x] D2 单题拒答 `refused` + `is_refused/2`。
- [x] D3 访问器 `is_yes/2,3`、`ranked_options/2`、`nearest_level/2`、`expected_level/2`、`rounded_level/2`。
- [x] D4 `beamai_decision_provider_chat`（provider `chat`；`metadata.calibrated = false`）。
- [x] D5 `beamai_decision_uses:rerank/4`、`filter/4`。
- [x] D6 `beamai_decision_tool_index`（含 `none` 选项；失败返回 `[]`）。
- [x] D7 `beamai_decision_judge`（`evaluate/2,3`、`self_refine_filter/2,3`）。
- [x] D8 测试：`beamai_decision_borrow_tests`（+ `beamai_decision_fake_chat`）。

## 批次 E：运行时

- [x] E1 `beamai_parallel:run/2`（七种策略，未选分支 kill，声明序输出）。
- [x] E2 `beamai_agent_delegate` `context_mode` / `parent_memory` / `parent_window` + `beamai_agent_seed_memory`。
- [x] E3 `beamai_agent_event:async_consumer/1,2`（保序、失败隔离、`max_queue` / `on_drop` / `owner`）。
- [x] E4 测试：`beamai_parallel_tests`、`beamai_delegate_context_tests`。

## 文档

- [x] 设计文档按实现修订（§7.2 delegated 不写父会话、§8 测试表）。
- [x] CHANGELOG `[Unreleased]`。
- [x] beamai_core README / README_EN、beamai_llm README、beamai_agent README。
- [x] `schema_validation_turn_filter` 文档补 `on_refusal`。

## 验收

- [x] `rebar3 eunit` 全绿。
- [x] `rebar3 xref` 0 告警。
- [x] `rebar3 dialyzer` 0 告警。

## 不做（理由见设计 §9）

checkpoint / 崩溃续跑、fail-fast hook、节点迭代预算、流式 partial tool-call 归一、决策 logprobs、MCP 冷却、
响应缓存、Boot / 向量库 / Micrometer。
