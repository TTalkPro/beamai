# 参数强转：atom 会不会被撑爆？integer 字段收 "3.0" / "1e3" 吗？

> 报的人：外部用户（对 3.x 工具参数强转的提问，2026-12-14）
> 严重度：🟡 不报错——`"9007199254740993.0"` 悄悄偏 1；`"1e3"` 误拒（含 float 字段）
> 状态：☑ 已修复（3.2.1）

## 原话（摘）

> if enum values or object keys end up as atoms, they should go through binary_to_existing_atom/2 or stay binaries …
> how does it treat "3.0" or "1e3" for an integer field? … silently truncating "2.5" days to 2 would be the same kind of drift.

## 实测（修复前，.13）

| 输入（integer 字段） | 结果 | |
|---|---|---|
| `"3"` `"3.0"` `"1.0e3"` `1.0e3` | 3 / 3 / 1000 / 1000 | ✓ |
| `"2.5"` `2.5` | 拒绝「应为整数」 | ✓ 不截断 |
| `"1e3"` | **拒绝**（float 字段也拒） | ✗ `string:to_float` 要求有小数点 |
| `"9007199254740993.0"` | **9007199254740992** | ✗ 经浮点、超过 2^53 丢精度，悄悄偏 1 |
| JSON 浮点 `9007199254740993.0` | **9007199254740992** | ✗ 解码时已丢精度 |

atom：5000 次调用、每次一个新枚举值 + 新键，atom 数增加 0——强转 / 校验路径从不建 atom。
全库排查到的 `binary_to_atom/2`：本仓 `beamai_agent_delegate.erl`（字面量键，有界）；beamai_extra 四处，其中
`beamai_mcp_param_headers:direct_value/2` 的键是远端 MCP server 工具 schema 里的属性名（外部输入，**会漏 atom**：
旧代码 2000 次调用漏 4000 个）。

## 修复

- `beamai_tool_schema`：数字串按精确十进制解析（`[+-]?\d+(\.\d+)?([eE][+-]?\d+)?`，去空白后 ≤ 400 字符、|指数| ≤ 400），
  integer 字段整数值精确收下、有小数拒绝；JSON 浮点只收 |x| ≤ 2^53 的整数值；float 字段认 `"1e3"`、溢出拒绝。
- `beamai_agent_delegate`：`binary_to_atom/2` → 先 binary 键、再已存在的 atom 键。
- beamai_extra 四处同改（见其 CHANGELOG）。
- 测试：`beamai_tool_schema_tests` 的 `integer_coercion_test_` / `float_coercion_test_` / `no_atom_growth_test`；
  beamai_extra `beamai_mcp_param_header_tests:no_atom_growth_from_remote_schema_test`（变异验证：旧代码红）。

## 追加反馈（2026-12-27）：JSON 浮点不必走 ±2^53

> On the JSON float side, you may not need the ±2^53 limit at all: json:decode/3 takes a decoders map, and its float callback gets the raw number text … Worth checking that the integer callback is left alone so plain ints stay on the fast binary_to_integer/1 path.

实测（OTP 28）：回调拿到的是 json 规范过的原文（`1e3` → `<<"1.0e3">>`、`-2E+5` → `<<"-2.0e+5">>`），精确十进制解析照样认；
`json:decode/3` 返回剩余字节，尾随非空白要自己报错（`json:decode/1` 报 `invalid_byte`）。

处理（已随 3.5.0 发版，见 CHANGELOG [3.5.0]）：

- 新模块 `beamai_json`：`decode/1` 只传 `float` 回调（`integer` 不传，纯整数走默认 `binary_to_integer/1`）；
  回调先 `binary_to_float/1`，|x| < 2^53 直接返回（快路径、与默认逐位相同），否则用 `parse_decimal/1` 精确成整数，
  有非零小数 / 超过长度上限则仍给浮点。`parse_decimal/1` 从 `beamai_tool_schema` 挪过来，字符串与 JSON 数字共用。
- 改走它的解码点：`beamai_tool` 的 `parse_args`、`beamai_utils:parse_json/1` / `decode_json_response/1`、
  `beamai_jsonrpc:decode/1`（MCP / A2A 入口）、`beamai_llm_provider_common`（Anthropic 流式 `input_json`）、`beamai_llm_http_client`（SSE 块）、`beamai_llm_response_parser`。
- ±2^53 没有全删：`beamai_tool_schema` 对仍是浮点的大数照旧拒绝，因为调用方可能直接传 map，或用默认解码器自己解过 JSON。
- 测试：`beamai_json_tests`（大数精确、普通浮点与 `json:decode/1` 逐位相同、整数回调不动、错误一致）；
  `beamai_tool_schema_tests:json_body_big_float_test_`（含 `parse_tool_call/1` 路径；旧代码下会报「超出可精确表示的整数范围」）。
