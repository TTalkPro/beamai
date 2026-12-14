# TASK: 工具参数 schema 统一 + provider 层借鉴（对照 clj-agent 1.0）

> 设计文档：[`designs/tool_schema_unify.md`](../designs/tool_schema_unify.md)
> 状态：全部实施完成（未提交）；定为 3.0.0（参数校验缺省开，2026-12-14 用户定）
> 原则：对照 clj-agent 1.0 的工具 schema 重构与 0.4～0.6 的 provider 可靠性项；首版回归（键形）一并避开。

## 基线（2026-12-14，HEAD 7cd2455 = v2.2.1）

- [x] `rebar3 eunit` 1050 / 0；xref、dialyzer 0 告警。

## 批次 T：工具参数 schema

- [x] T1 `beamai_json_schema`：`mode => lenient`（组合关键字不断言、未知 type 放行、可选属性 null 放行）；
      draft-4 布尔 `exclusiveMinimum` / `exclusiveMaximum`；`required` / `additionalProperties` 错误带 `property`。
- [x] T2 新模块 `beamai_tool_schema`：`params_to_json_schema/1`（约束键 + 嵌套 required / additionalProperties，
      修嵌套 required 丢失）、`prepare_args/2`、`coerce_args/2`（顶层强转 + null + default）、`normalize_args/1`、
      `format_errors/2`、`error_message/1`、`within_budget/1`、`check_params/1`。
- [x] T3 `beamai_tool`：`input_schema`、`args_validator`、`dialect` 新键；参数校验缺省开（`strict_args => false` 关）；
      invoke 错误带 `message`（errors 改为错误行，原 map 在 `details`）；`validate/1` 报声明错误；
      `to_tool_spec/1` 用 input_schema / dialect。
- [x] T4 新模块 `beamai_tool_dialect`：`default` / `openai_strict`（可选属性改可空）/ `gemini`；
      节点预算 / 深度上限；adapter 透传 `strict`（Chat Completions + Responses）。
- [x] T5 `beamai_filters:tool_availability_filter/1`。
- [x] T6 测试：`beamai_tool_schema_tests`（41）、`beamai_tool_dialect_tests`、`beamai_json_schema_tests` 追加；
      `beamai_tool_safety_tests` / `beamai_tool_search_tests` 按新行为改。

## 批次 P：provider 层

- [x] P1 单次调用选项合并进 Config（缺陷修复）。
- [x] P2 `skip_types` / `retryable`。
- [x] P3 `quota_exhausted` / `context_overflow` / `empty_completion` + 码表。
- [x] P4 `configure_request`。
- [x] P5 `include_usage` 收进 common。
- [x] P6 DashScope 思考键 / reasoning_content / extra_parameters。
- [x] P7 Anthropic TTL 映射 / beta 头 / cache_tail_skip。
- [x] P8 `empty_retries`（缺省 0）。
- [x] P9 `first_byte_timeout`；顺修 stream_timeout 不下传、stream_fim 崩溃。
- [x] P10 测试：`beamai_llm_borrow_options_tests`、`beamai_llm_borrow_retry_tests`、`beamai_llm_first_byte_timeout_tests`。

## 验证（2026-12-14）

- [x] 根 `rebar3 eunit` 1174 / 0；`rebar3 xref`、`rebar3 dialyzer` 0 告警；application modules 一致。
- [x] beamai_extra 经 `_checkouts` 指向本工作树：根 eunit 1122 / 0（含 MCP adapter 改走 input_schema）。

## 待定

- [x] 参数校验缺省开（设计 §6.1）；三个应用与 examples vsn 升 3.0.0，CHANGELOG [3.0.0]。
- [ ] DashScope 原生流式 token 到不了 `on_llm_new_token`（旧问题，本轮未修）。
