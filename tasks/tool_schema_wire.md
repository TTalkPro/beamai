# TASK: 工具 schema 对齐 provider 文档

> 设计文档：[`designs/tool_schema_wire.md`](../designs/tool_schema_wire.md)
> 状态：☑ 实施完成并发布（2026-12-14；版本 3.1.0）

## 基线（2026-12-14，HEAD cbc8470 = v3.0.0 + ignore）

- [x] `rebar3 eunit` 1174 / 0；xref、dialyzer 0 告警。

## W1 缺陷修复

- [x] `beamai_json_schema` `null_optional => absent`；`prepare_args/2` 两条路径都开。
- [x] `openai_strict` 可选 enum 加 null、const 改 anyOf + null。

## W2 provider 感知的 strict

- [x] `strict` 键 + `strict_tools` 配置；方言移到适配器；`dialect` 改为强制方言。
  认 strict：OpenAI Chat、Responses、Anthropic、DeepSeek（带 strict 时走 `/beta`）；xAI / OpenRouter 拿不准，不带。
- [x] 每请求上限降级 + warning（`beamai_tool_dialect:wire/3`）。
- [x] `input_examples`（validate 校验，只发 Anthropic）、`wire_extra`（智谱 Anthropic 形态两者都不带）。

## W3 方言

- [x] `anthropic_strict`。
- [x] `openai_strict` 清理不支持的关键字 / format。

## W4 工具名

- [x] `valid_name/1`、`sanitize_name/1`、`validate/1` 报错带建议名。
  ChatClient `add_tool` 不跑 validate（现状）⇒ 注册时只记 warning + 建议名，照常注册。
- [x] beamai_extra MCP adapter 名字清洗 + 原名映射（规则在 beamai_extra 内自带一份，不依赖 3.1 新 API）。

## 验证

- [x] 根 eunit / xref / dialyzer / check_app_modules；beamai_extra 相关测试。
  - beamai：`rebar3 eunit` 1233 / 0（+59）；xref、dialyzer 0 告警；check_app_modules ok（3 apps）。
  - beamai_extra：根 `rebar3 eunit` 1314 / 0（对 v3.0.0 与经 `_checkouts` 对本树各一遍；含 MCP 名字清洗 5 条新测试），
    xref、dialyzer 两种构建都 0 告警；跑完删掉 `_checkouts` / `_build/default/checkouts`，rebar.lock 已恢复（check_dependency_lock 通过）。
  - 两仓测试 / 示例里没有不合新规则的工具名（注册 warning 计数 0）。
