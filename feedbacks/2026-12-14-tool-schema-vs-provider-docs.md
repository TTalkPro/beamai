# 工具 schema 对照 provider 官方文档（3.0.0）：嵌套可选 null 被拒、可选 enum 没加 null、Anthropic 丢 strict、工具名不查

> 报的人：对照文档审查（2026-12-14），四条中 ①～④ 在 .13 实测复现
> 对照文档：Anthropic [structured outputs](https://platform.claude.com/docs/en/build-with-claude/structured-outputs)、
> [define tools](https://platform.claude.com/docs/en/agents-and-tools/tool-use/define-tools)（及 strict-tool-use、tool-reference）、
> OpenAI [function calling](https://developers.openai.com/api/docs/guides/function-calling) / structured outputs
> 设计：[designs/tool_schema_wire.md](../designs/tool_schema_wire.md)
> 状态：☑ 已修复（未提交，2026-12-14；清单 [tasks/tool_schema_wire.md](../tasks/tool_schema_wire.md)）：
> ① `null_optional => absent` 两条路径都开；② enum 加 null、const 改 anyOf；③ 适配器按 provider 选方言、新
> `anthropic_strict`；④ `valid_name/1` / `sanitize_name/1`、beamai_extra MCP 名字清洗；⑤ openai_strict 清理 + 上限降级。

## ① 嵌套可选参数给 null 被拒（🔴 开 openai_strict 时必撞）

**症状**：`参数校验失败（1 处）：o.zip: 期望类型 string，实际 null（实为 null）`

**位置**：`apps/beamai_core/src/core/beamai_tool_schema.erl:182`（声明参数走 strict 校验）；顶层 null 由 `coerce_args/2` 去掉，嵌套没有。

**怎么撞上的**：`parameters => #{o => #{type => object, properties => #{city => #{type => string, required => true}, zip => #{type => string}}}}`，
`dialect => openai_strict` ⇒ wire 上 `zip` 是 `["string","null"]` 且 required ⇒ 模型按文档给 `"zip": null` ⇒ 运行时拒。

## ② 可选 enum 只在 type 里并了 null，enum 列表没加（🟡）

**位置**：`apps/beamai_core/src/core/beamai_tool_dialect.erl:264` `nullable/1`

**症状**：`#{type => [string, <<"null">>], enum => [<<"c">>, <<"f">>]}`——OpenAI 文档要求 enum 也加 `null`，否则模型无法用 null 表示「没给」，只能编一个值。

## ③ 发给 Anthropic 的工具丢 `strict`，也没有 Anthropic 方言（🟡）

**位置**：`apps/beamai_llm/src/adapters/beamai_llm_tool_adapter.erl:159` `to_anthropic_tool/1` 只取 name / description / input_schema。

Anthropic strict 的 JSON Schema 子集与 OpenAI 不同：不支持 `minimum` / `maximum` / `multipleOf` / `minLength` / `maxLength`、
`minItems`/`maxItems` 只认 0 或 1、`oneOf`、`not`、与 type/properties 同层的 `anyOf`、递归、复合 enum；`format` 只认 10 种；
不要求 required 铺满；每请求 20 个 strict 工具、合计 24 个可选参数、16 个联合类型。官方 SDK 删掉不支持的约束、写进 description、客户端按原 schema 校验。
现在 `dialect => openai_strict` 的结果原样发给 Claude 且不带 strict。另：`input_examples` 等 Anthropic 工具字段没有入口。

## ④ 工具名不查（🟡）

**位置**：`apps/beamai_core/src/core/beamai_tool.erl:554` `validate_name/1` 只要求非空 binary；
beamai_extra `beamai_mcp_adapter:mcp_tool_to_beamai_tool/1` 名字原样。

**症状**：`<<"github.create issue/v2">>` 通过 `beamai_tool:validate/1`，到 provider 才 400（OpenAI：a-z A-Z 0-9 _ -，≤ 64；Anthropic `^[a-zA-Z0-9_-]{1,128}$`）。
MCP server 的工具名常带 `.` `/`。

## ⑤ openai_strict 不清理 OpenAI 也不支持的关键字（🟡）

`not`、`if/then/else`、`dependentRequired`/`dependentSchemas`、`patternProperties` 原样发出；`format` 不过滤（允许表 9 种）；
不预检上限（嵌套 10 层、属性 5000、枚举值 1000、名字 + 枚举 + const 120000 字符）⇒ provider 400。

## 建议

见设计稿：嵌套可选 null 视同没给、可选 enum/const 加 null、provider 感知的 strict（适配器按 provider 选方言）、
新 `anthropic_strict`、openai_strict 清理 + 上限降级、工具名校验 + MCP 名字清洗映射、`input_examples` / `wire_extra` 透传。
