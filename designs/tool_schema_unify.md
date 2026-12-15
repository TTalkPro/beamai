# 工具参数 schema 统一（借鉴 clj-agent 1.0）

> 任务清单：[`tasks/tool_schema_unify.md`](../tasks/tool_schema_unify.md)
> 创建日期：2026-12-14
> 来源：clj-agent `docs/tool-schema-design.md`（1.0 重构，b52eb8d + 修复 d08b26b）
> 前序：[`spring_ai_borrow.md`](spring_ai_borrow.md)（2.2.0）

## 1. 背景

clj-agent 1.0 把工具参数校验收敛成「**一份声明 → 两个投影（wire / 运行时）→ 一个校验引擎**」，
并新增 wire 方言层与外来 schema 的放行优先（fail-open）桥。随后观澜实测出首版回归
（MCP 字符串键 schema 对上 keyword 键参数 ⇒ 带必需参数的 MCP 工具全被拒），修复版又补了
一串放行优先的细节。本轮逐项对照 beamai，把适用的搬过来；首版踩过的坑一并避开。

beamai 的起点：

| 方面 | beamai 2.2.1 | 问题 |
|---|---|---|
| 运行时校验 | `strict_args => true` 才校验（缺省关），走 `beamai_json_schema` | 缺省不校验；`"3"` 原样进 handler |
| 声明 → wire | `beamai_tool:build_json_schema/1` 只投 type / description / enum / items / properties | `minimum` / `pattern` 等写不进声明；**嵌套对象的 `required` 被丢**（wire 与校验都看不到） |
| 外来 schema | 无入口；beamai_extra 的 MCP adapter 把 inputSchema 有损转成参数声明 | 约束全丢；adapter 读错 map，**嵌套 properties 一律丢失** |
| 错误回模型 | `{error, #{reason => invalid_tool_args, errors => [...]}}`，无 message | `beamai_tool_error:message/1` 退回 `~p` 整个 map |
| wire 方言 | 只有一种（Responses API 认 `strict` 键） | 用 OpenAI strict 要自己改 schema |

和 clj-agent 的根本差别：Erlang 没有 Malli。但 beamai 的「校验引擎」本来就是 JSON Schema
校验器（`beamai_json_schema`），**wire 投影本身就是运行时 schema**——单源双投影由构造保证，
不需要第二套投影。

## 2. 差距表与决定

| # | clj-agent 1.0 | beamai 决定 |
|---|---|---|
| 1 | 单源双投影（声明 → JSON Schema + Malli） | **做**：声明 → JSON Schema（`beamai_tool_schema:params_to_json_schema/1`），wire 与校验共用这一份 |
| 2 | 单一引擎（退役手写 `tool-args`） | 已满足：只有 `beamai_json_schema`；补 lenient 模式（#5） |
| 3 | 边界强转（`"3"` → 3），缺省开 | **做**，缺省开（`strict_args => false` 关）——见 §6 待定 |
| 4 | 错误消息：`path: 说明（实为 值）`、`缺少必需参数` / `多余参数`、值截断 200 字 | **做**（`format_errors/2`、`error_message/1`），invoke 错误带 `message` |
| 5 | 外来 schema fail-open 桥 | **做**：`input_schema` 字段 + `beamai_json_schema` 的 `mode => lenient` |
| 6 | `normalize-args`（键形归一，修首版回归） | **做**：校验前各层 atom 键 → binary（Erlang 里 JSON 解码是 binary 键）；handler 收原参数 |
| 7 | draft-4 布尔 `exclusiveMinimum` / `exclusiveMaximum` | **做**（两种模式都认）——旧实现因 Erlang 项序把 `true` 当边界比较会**全拒** |
| 8 | 可选属性给 null ≙ 没给 | **做**：声明参数顶层 null 去掉再补 default；lenient 下嵌套可选属性 null 放行 |
| 9 | 整数收大整数 / `3.0`；数值枚举 `1 = 1.0`；畸形约束忽略 | 已满足（Erlang 大整数、`json_equal/2`、`is_number` 守卫、坏正则 catch）；无「64 位溢出」问题 |
| 10 | `:args-schema`（作者 Malli，`[:and]` 合成） | **做**：`args_validator => fun/1`，声明校验通过后对强转后的参数跑，只能收紧 |
| 11 | wire 方言 `:openai-strict` / `:gemini` + 节点预算 / 深度上限 | **做**：`beamai_tool_dialect:transform/2`；tool spec `dialect => openai_strict` 时 `to_tool_spec/1` 输出 strict 化 schema 并带 `strict => true`（adapter 透传给 Chat Completions 与 Responses） |
| 12 | 加载期编译 schema、坏 schema 当场抛 | **做**：`beamai_tool:validate/1` 调 `check_params/1`（坏正则、非数值边界、非列表 enum 报出） |
| 13 | 嵌套不深转（R-4） | 同：只转顶层 |

不做：

- 「错误一次报全」以外的排序 / 合并规则——clj-agent 首版因既有测试撤回了一部分，beamai 直接一次报全、同句去重。
- MCP 参数强转：外来 schema 只校验不强转（clj-agent 同），类型错回模型自纠。

## 3. 声明 → JSON Schema（wire = 运行时）

参数声明新增约束键（snake_case），投影成 JSON Schema 关键字（camelCase，atom key 与现状一致）：

| 声明 | JSON Schema |
|---|---|
| `minimum` / `maximum` | 同名 |
| `exclusive_minimum` / `exclusive_maximum` / `multiple_of` | `exclusiveMinimum` / `exclusiveMaximum` / `multipleOf` |
| `pattern` / `min_length` / `max_length` / `format` | `pattern` / `minLength` / `maxLength` / `format` |
| `min_items` / `max_items` / `unique_items` | `minItems` / `maxItems` / `uniqueItems` |
| `const` | `const` |
| 嵌套 `properties` 里的 `required => true` | 嵌套对象的 `required`（**修复**：原来丢失） |
| `additional_properties`（布尔或参数声明） | `additionalProperties` |

`type` 多认一个 `number`（与 `float` 同义）。`required` 按名字排序输出，便于比对。

## 4. 运行时：`beamai_tool_schema:prepare_args/2`

```
tool spec
 ├─ input_schema（外来）→ normalize_args → 预算检查 → beamai_json_schema lenient → args_validator → handler 收原参数
 └─ parameters（声明）  → coerce_args（顶层强转 + null 去掉 + 补 default）
                         → normalize_args → beamai_json_schema strict（同一份投影）
                         → args_validator → handler 收强转后的参数
```

强转表：

| 声明类型 | 接受 | 转换 | 拒绝 |
|---|---|---|---|
| integer | 整数、\|x\| ≤ 2^53 的整数值浮点、`"3"`、`"3.0"`、`"1e3"`（数字串按精确十进制算，2026-12-14 起） | → 整数（不截断、不经浮点） | `"3.5"`、`"abc"`、`3.5`、超过 2^53 的浮点、超长 / 指数越界的串 |
| float / number | 数字、`"3.5"`、`"1e3"`（数字串按精确十进制解析后转浮点，2026-12-14 起） | 字符串 → 数字（数字原样，不强制成浮点） | `"abc"`、溢出、超长 / 指数越界的串 |
| boolean | `true/false`、`"true"/"false"`（不分大小写） | → 原子 | `"maybe"`、`1` |
| string | 字符串 | 不转（数字不转字符串） | — |
| array / object | — | 不转 | — |

键形：强转后的值写回调用方原来的键；缺失参数补 default 时，若调用方参数全是 atom 键且声明键是
atom，用 atom，否则用 binary（模型参数恒为 binary 键）。已报过强转失败的参数，schema 对它的
错误不重复报。

lenient（放行优先）与 strict 的差别（`beamai_json_schema` 新选项 `mode`）：

| 情形 | strict | lenient |
|---|---|---|
| `anyOf` / `allOf` / `oneOf` / `not` | 断言 | 不断言 |
| 不认识的 `type` 名 | 报错 | 放行 |
| 非必填属性给 `null` | 按类型报错 | 视同没给 |
| `$ref` / `format` / `patternProperties` / `if` | 忽略 | 忽略 |

外来 schema 超过节点预算（100000）或深度（100）时不校验（`within_budget/1`），防恶意 schema。

错误形状（invoke 返回）：

```erlang
{error, #{error_class => semantic, reason => invalid_tool_args,
          errors => [<<"缺少必需参数: loc.city">>, <<"days: 小于 minimum 1（实为 0）">>],
          message => <<"参数校验失败（2 处）：\n- 缺少必需参数: loc.city\n- days: …">>,
          details => [beamai_json_schema:error()], stacktrace => []}}
```

`errors` 从原来的校验器 error map 列表改成**错误行**（binary）列表，原始 map 挪到 `details`；
`message` 经 `beamai_tool_error:message/1` 原样回给模型。`required` / `additionalProperties` 的
校验器错误新增 `property` 字段（缺失 / 多余的属性名），用于拼点路径。

## 5. wire 方言：`beamai_tool_dialect:transform/2`

纯函数，`{ok, Schema} | {error, {Reason, Detail}}`，atom / binary 键都认，新写入的关键字跟随节点键形。

- `default`：原样。
- `openai_strict`：`additionalProperties: false` 铺满；`required` = 全部属性；**原来不在 `required`
  里的属性改成可空**（type 并上 `"null"`，或 anyOf 加 `{type: null}`）——这一条 clj-agent 没做，
  但它是 OpenAI strict 表达「可选」的标准写法，与 §4「顶层 null 视同未给」正好接上；`oneOf → anyOf`；
  `allOf` 深合并；本文档内 `$ref` 展开、根上 `$defs` / `definitions` 删除；open object、递归 / 缺失 /
  外部 `$ref`、根非对象、超预算 / 超深度一律报错，不静默改语义。
- `gemini`：`type` 大写，`[T, "null"]` → `nullable: true`。beamai 目前没有 Gemini 原生 provider，
  只提供函数。

接线：tool spec `dialect => openai_strict` 时 `to_tool_spec/1` 输出转换后的 schema 并带
`strict => true`；`beamai_llm_tool_adapter:to_openai/1`（Chat Completions）与 `to_openai_responses/1`
都把 `strict` 透传进 function。转换失败记 warning、原样发、不带 strict（不让一个怪 schema 拖垮整次请求）。

## 6. 决定（2026-12-14 用户定）

1. **参数校验缺省开**（与 clj-agent 1.0 一致）——**已定：缺省开，版本 3.0.0**。这是行为变化：handler 收到的是强转后的值
   （`<<"3">>` → `3`），对已声明 integer / float 参数做 `binary_to_integer` 防御解析的工具会出错；
   声明了必需参数但模型没给时，handler 不再被调用（`beamai_tool_search` 缺 query 就是这样，
   测试已改）。单个工具要旧行为写 `strict_args => false`。
2. `invalid_tool_args` 错误的 `errors` 字段由 error map 列表改为错误行列表（原 map 在 `details`）。

## 7. 同轮：provider 层借鉴（clj-agent 0.4～0.6 的可靠性项）

同一轮对照 clj-agent 的 provider 层（`designs/provider-reliability.md`、`keelson-borrow.md`），
beamai_llm 缺的一并补上。均为可选键；除 #1（缺陷修复）外缺省行为不变。

| # | clj-agent | beamai 决定 |
|---|---|---|
| 1 | 单次调用选项递到 provider（config ⊕ per-call） | **缺陷修复**：provider 只读 Config，单次调用的 temperature / max_tokens / model 等被静默丢弃。`beamai_chat_model:effective_config/2` 在 `chat/3`、`stream_chat/4` 把调用选项合并到 Config（重试 / 回调 / tools / stream 等键除外） |
| 2 | 重试判据可配 `:skip-types` / `:retryable?` | **做**：`skip_types => [Type]`、`retryable => fun(LlmError) -> boolean()`（`beamai_llm_retry:retry_error/2`），chat / 流式建连 / embedding / rerank / decision 共用；回调崩溃按不重试 |
| 3 | 额度用完 / 上下文超长 / 空回复细分 | **做**：新错误类型 `quota_exhausted`、`context_overflow`、`empty_completion`（都不重试）；`code/1`、`is_quota_exhausted/1`、`is_context_overflow/1`、`classify_body/2`。码表取自 clj-agent（通用 / anthropic / 智谱 / MiniMax），另补 DashScope `Arrearage`、`AllocationQuota.FreeTierOnly`。**与 clj-agent 的差别**：强额度措辞（Token Plan、用量上限、欠费、余额不足、insufficient_quota）会把标成 `rate_limit_error` 的 429 判成额度用完（MiniMax 额度用光就是这种形状，clj-agent 会当限流重试）；「quota exceeded」这类弱措辞不改 429（每分钟限流也这么写） |
| 4 | 请求体钩子 `:configure-request` | **做**：`configure_request => fun/1 | fun/2`（Ctx = provider / stream / model），同步、流式、DeepSeek FIM、智谱异步都在最后一步调用；返回非 map 或崩溃 ⇒ `{error, {request_hook_failed, _}}`，请求不发 |
| 5 | 流式缺省 `include_usage` | **做**：收进 `beamai_llm_provider_common:maybe_add_stream_options/3`，deepseek（含 FIM）、moonshot、openrouter、智谱（openai 模式）也带上；`stream_options => Map` 覆盖，`#{}` 关；旧的 `stream_include_usage => false` 照旧 |
| 6 | DashScope 原生读思考键、流式 `reasoning_content`、`:extra-parameters` | **做**：`enable_thinking`（显式优先）或 `thinking => enabled | disabled | #{type}` → `parameters.enable_thinking`；同步与流式解析 `reasoning_content`（空串忽略）；`extra_parameters` 最后合并 |
| 7 | Anthropic 按断点给缓存 TTL + extended-cache-ttl beta + `:cache-tail-skip` | **做**：`ttl` 可写 `#{tools, system, conversation}` 映射，只对实际放了的断点查「长在短前」；用到 1h 自动带 `anthropic-beta: extended-cache-ttl-2025-04-11`；`cache_tail_skip => N`（可单次调用给） |
| 8 | 空回复重试（独立预算） | **做**：`empty_retries`（不占 `max_retries`）、`empty_exhausted => return | error`；`on_retry` / telemetry 带 `kind`。**缺省 0（不重试）**，clj-agent 缺省 1——保持向后兼容 |
| 9 | 流式首字节超时 | **做**：`first_byte_timeout` ⇒ `{request_failed, first_byte_timeout}`（可重试）；改动在 `beamai_http_gun` 流式循环 |

顺带修复：provider Config 里的 `stream_timeout` 从未传到 HTTP 层（`transport_opts` 现在传
`stream_timeout` / `first_byte_timeout` / `connect_timeout`）；`beamai_llm_provider_deepseek:stream_fim/3`
每次调用都 `function_clause`（把 FIM 参数当成 chat 请求）；请求体构造失败回 `{error, {invalid_request, _}}` 而不是崩溃。

已知未修：DashScope 原生流式事件到不了 `on_llm_new_token`（token 提取器不认它的 `output` 形状）。

另：`beamai_filters:tool_availability_filter/1`（chat 链，对照 clj-agent `tool-availability-filter`）——
每次 LLM 调用前把谓词判为不可用的工具从本轮广播列表拿掉，不删注册、不改历史；谓词异常按可用。
谓词由上层给（beamai_extra 的 MCP 连接池冷却）。

不做 / 放上层（beamai_extra）：工具守卫两本账与死循环提醒、摘要式压缩、工具输出截断落盘、
并发准入、通用审批策略——都是策略，按 [`spring_ai_borrow.md`](spring_ai_borrow.md) §3 的分层原则放 beamai_extra。
