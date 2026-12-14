# 工具 schema 对齐 provider 文档：provider 感知的 strict、Anthropic 方言、工具名

> 任务清单：[`tasks/tool_schema_wire.md`](../tasks/tool_schema_wire.md)
> 起因：[`feedbacks/2026-12-14-tool-schema-vs-provider-docs.md`](../feedbacks/2026-12-14-tool-schema-vs-provider-docs.md)
> 前序：[`tool_schema_unify.md`](tool_schema_unify.md)（3.0.0）
> 同轮：clj-agent `designs/tool-schema-wire.md`（同一套决定的 Clojure 版）
> 创建日期：2026-12-14（用户定四条都做）；版本 3.1.0（含 ①② 缺陷修复 + 新能力），已发布

## 0. 不变量

- 运行时校验**永远按原 schema**（参数声明 / input_schema）；方言只改 wire，删掉的约束运行时照样校验。
- wire 降级只能「不带 strict 原样发」，不能静默改语义：变换失败 / 超上限 ⇒ 该工具非 strict 发送 + `logger:warning`（工具名 + 原因）。

## 1. 缺陷修复（W1）

- **任意层的非必填属性给 null ⇒ 视同没给**：`beamai_json_schema` 新选项 `null_optional => absent`（lenient 模式已有此行为，
  抽成独立开关）；`beamai_tool_schema:prepare_args/2` 的声明路径与 input_schema 路径都开。handler 收到的参数里该键保持原样（null），
  与顶层「去掉再补 default」的差别写进文档。
- `openai_strict` 的可选属性改可空：type 并 `"null"`；**有 enum 的同时加 `null` 到 enum**；有 const 的改 `anyOf [#{const}, #{type => null}]`；
  只有 anyOf 的加 null 分支（已有）。

## 2. provider 感知的 strict（W2）

- tool spec `strict => true`（新键）；provider 配置 `strict_tools => true`（对所有工具开，工具上显式 `strict => false` 优先）。缺省全关。
- **方言在适配器选**（`beamai_tool:to_tool_spec/1` 不再提前变换；它只带上 `strict` 标记与原 schema）：
  - `beamai_llm_tool_adapter:to_openai/1,2`、`to_openai_responses/1,2` ⇒ `openai_strict` + `"strict": true`；
  - `to_anthropic/1,2` ⇒ `anthropic_strict` + `"strict": true`；
  - 不认 strict 的 provider（DashScope 原生、智谱 Anthropic 形态等）⇒ 原 schema、不带 strict。哪些 OpenAI 兼容 provider 带 strict
    由各 provider 模块声明（OpenAI / OpenRouter / xAI / DeepSeek 按各自文档；拿不准的不带）。
- 显式 `dialect => openai_strict | anthropic_strict | gemini`（3.0.0 已有键）仍可用，含义改为「强制这个方言」（不再在 to_tool_spec 里变换，
  而是交给适配器）；与 `strict` 同时给以 `dialect` 为准。
- 每请求上限：anthropic_strict ⇒ strict 工具 ≤ 20、全部 strict schema 可选参数合计 ≤ 24、联合类型（anyOf / type 数组）合计 ≤ 16；
  openai_strict ⇒ 单 schema 嵌套 ≤ 10 层、属性 ≤ 5000、枚举值 ≤ 1000、名字 + 枚举 + const 字符 ≤ 120000。超了按工具顺序降级（I-0）。
- 附加字段：tool spec `input_examples => [map()]`（`beamai_tool:validate/1` 用运行时校验器逐个校验，不合 ⇒ 报 `invalid_input_examples`；
  只发 Anthropic）；`wire_extra => #{anthropic => map(), openai => map()}` 原样并进对应 provider 的工具对象（`eager_input_streaming`、
  `defer_loading`、`allowed_callers`、`cache_control` 等）。`strict` 与 `allowed_callers` 含代码执行冲突 ⇒ 报错（Anthropic 文档限制）。

## 3. 新方言 `anthropic_strict`（W3）

- 每个对象 `additionalProperties: false`（显式非 false ⇒ open_object 报错）；**required 不铺满**、可选属性不改可空。
- 删掉并写进 description：`minimum` `maximum` `exclusiveMinimum` `exclusiveMaximum` `multipleOf` `minLength` `maxLength`、
  值不是 0 / 1 的 `minItems` / `maxItems`、`not`、`if/then/else`、`dependent*`、`patternProperties`、不在允许表的 `format`
  （date-time、time、date、duration、email、hostname、uri、ipv4、ipv6、uuid）、含反向引用 / 环视 / `\b` `\B` / `{n,m}` 中 m > 100 的 `pattern`。
  格式：原 description 后另起一行 `约束：{"minimum":1,"maxLength":20}`（JSON，原键名），无原 description 则只有这一行。
- `oneOf → anyOf`；`allOf` 合并（冲突类型报错）；内部 `$ref` 展开、递归 / 外部报错；`anyOf` 与 type / properties 同层报错；enum / const 只允许标量。
- `openai_strict` 同步清理（§1 之外）：删 `not`、`if/then/else`、`dependent*`、`patternProperties`、`unevaluated*`、不在允许表的 `format`
  （date-time、time、date、duration、email、hostname、ipv4、ipv6、uuid），写进 description。

## 4. 工具名（W4）

- 规则：`^[a-zA-Z0-9_-]{1,64}$`（两家交集）。`beamai_tool:validate/1` 报 `{invalid_name, Name, Suggested}`；ChatClient 加工具时同样校验
  （先看现有 add_tool 是否调用 validate，按现状接）。公开 `beamai_tool:valid_name/1`、`beamai_tool:sanitize_name/1`。
  **落地**：3.1.0 注册路径只记 warning；2026-12-14 用户定与 clj-agent 对齐——`beamai_tool_registry:add/2` 注册期报错
  `{invalid_tool_name, Name, Suggested}`（发布于 3.2.0）。
- 外来工具清洗（beamai_extra `beamai_mcp_adapter`）：非法字符 → `_`，超 64 截断 + 6 位哈希后缀；同一批撞名再加哈希；
  调 MCP server 用原名（handler 闭包持有原名）；`metadata => #{mcp_name => 原名}`。

## 5. 验收

- 方言逐条单测（含失败 / 降级）；适配器拦截 OpenAI Chat / Responses / Anthropic 的工具对象断言 strict 与 schema；不认 strict 的 provider 不带；
- 开 strict 的工具：顶层 / 嵌套可选参数与可选 enum 给 null 照常执行；anthropic_strict 删掉的约束运行时仍拒；
- 工具名：非法名 validate 报错并给建议；MCP `a.b/c` → `a_b_c`，server 收到原名；
- 门禁：根 `rebar3 eunit`、`xref`、`dialyzer`、`scripts/check_app_modules.escript`；beamai_extra 部分在其仓库跑（经 `_checkouts` 指本树，**跑完把 rebar.lock 恢复**）。
