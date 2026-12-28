# Changelog

本项目遵循 [Keep a Changelog](https://keepachangelog.com/zh-CN/1.1.0/) 格式。

## [Unreleased]

## [3.5.0] - 2026-12-28

### Added

- 新模块 `beamai_json`（`beamai_core`）：`decode/1`（精确十进制版 JSON 解码）、
  `parse_decimal/1` / `decimal_to_integer/1`（数字串 → 精确十进制 / 整数）、
  `max_number_chars/0` / `max_exponent/0`（解析上限：400 字符、|指数| ≤ 400）。

### Changed

- **JSON 解码不再让大整数值的浮点字面量丢精度**（外部反馈 2026-12-27）：新模块 `beamai_json`，
  `decode/1` 与 `json:decode/1` 语义一致，只把 `decoders` 的 `float` 回调换成精确十进制解析——
  |x| ≥ 2^53 且原文是整数值（`9007199254740993.0`、`9.007199254740993e15`、`1e20`）解成精确整数，
  其余浮点照旧 `binary_to_float/1`（逐位相同）；`integer` 回调不动，纯整数仍走 `binary_to_integer/1`。
  工具参数（`beamai_tool:parse_tool_call/1`）、流式 / 非流式响应解码、`beamai_utils:parse_json/1` /
  `decode_json_response/1`、JSON-RPC 入口 `beamai_jsonrpc:decode/1`（MCP / A2A）都改走它。于是 JSON 正文里 integer 字段的 `9007199254740993.0` 不再被
  「超出 ±2^53」拒绝而是精确收下，与字符串 `"9007199254740993.0"` 共用 `beamai_json:parse_decimal/1`。
  行为变化：这类大数在未声明类型的位置也从浮点变成整数（数值相同）。
- `beamai_tool_schema` 对**仍是浮点**的大数保留 ±2^53 拒绝：只可能来自调用方自建的 map 或别处用默认
  解码器解出的 JSON（已丢精度，不猜）。

## [3.4.1] - 2026-12-17

### Added

- **多轮 HITL 回归判据 `resume_then_ask_again_test`**：续跑的续接循环照常带中断工具的 specs、
  再调一次仍走暂停（两轮 resume 各记一次下发的 tools，第三轮收尾）。对齐 clj-agent 1.2.1 的
  「resume 续跑丢前端工具」修复（happy 2026-12-17）核了一遍：这边 `interrupt_tools` 是 agent
  常量配置、续跑路径本就带 specs，原实现即正确——补判据防止将来回归。

## [3.4.0] - 2026-12-17

### Added

- **恢复载荷支持显式多模态 `content`**（借鉴 clj-agent 1.2.0 的 rich tool result 协议）：
  `beamai_agent:resume/3` / `stream_resume/3` 的 `payload.content` 若是非空部件列表，
  会作为被中断工具结果回给模型；`message` / `result` 的文本合成一个 text 部件放在最前。
  不带 `content` 时行为逐字不变。
- **`beamai_filters:image_retention_filter/1,2`**：chat 链发送视图策略，保留最近
  `keep_last` 张匹配 tool 消息里的图片，早期图片替换成文本占位；不改历史存储、
  不复制 base64 到事件流。看图闭环不再把前 N-1 张旧图每轮重发给模型。
- 三个 OTP 应用（`beamai_core`、`beamai_llm`、`beamai_agent`）版本统一升级为 `3.4.0`。

## [3.3.0] - 2026-12-16

### Added

- **内置压缩记忆 provider `beamai_memory_provider_compaction`**：`memory => {compaction, Opts}`
  一行接入，估算 token 超过 `threshold` 后按“微压缩 → 摘要 → 丢最老”降级。存储与策略保持分层：
  store 仍持久全量历史，compaction 只改发送视图；Agent 简写使用默认 store，直连构造可包 ETS/DETS
  等任意 `beamai_chat_memory`。摘要视图按前缀 hash 缓存；摘要连续失败自动熔断并退回丢最老。
  `summarizer` 缺省 auto，用本 agent 的 llm；设为 `undefined` 只做微压缩和丢最老。
  设计见 [designs/compaction_provider.md](designs/compaction_provider.md)。

### Deprecated

- `beamai_agent_seed_memory` 改名为 `beamai_memory_provider_seed`：所有 `beamai_memory_provider`
  behaviour 的策略实现统一 `beamai_memory_provider_*` 命名（与 `beamai_memory_provider_default` /
  `beamai_memory_provider_compaction` 同族）。旧模块保留为内部转调的 deprecated 别名，
  **下个大版本删除**，请迁移。

### Fixed

- **窗口护住这一轮的用户原话**（借鉴 clj-agent 1.1.2，见
  [designs/keep_last_user_borrow.md](designs/keep_last_user_borrow.md)）：`memory => {window, N}` 的滑动窗口
  在长工具循环里第一刀就会切掉**这一轮的用户消息**，模型看不见诉求便答非所问。现在最后一条用户消息
  永远留在视图里：在窗口内则原样保留，在窗口外则按原次序补在窗口之前（视图最多比窗口多一条消息）。
  `beamai_agent_delegate` 的 `parent_window => N`（子 agent 看父会话上下文）同样处理。
  新增 `beamai_message:last_user_message/1`（取最后一条用户消息，atom / binary 角色写法都认）。
- **compaction 护住这一轮的用户原话**（对照 clj-agent `:keep-last-user?`）：摘要路径的安全切点
  只在本轮用户消息之前；丢最老路径遇到本轮用户消息时按原次序钉在头部。摘要消息虽然用 `user`
  角色发送，但带 `compaction => summary` 标记，不会被视为“真实用户消息”。
- 三个 OTP 应用（`beamai_core`、`beamai_llm`、`beamai_agent`）版本统一升级为 `3.3.0`。

## [3.2.1] - 2026-12-15

### Fixed

- **参数强转的数字串改按精确十进制算**（外部反馈 [feedbacks/2026-12-14-coercion-atoms-and-integer-forms.md](feedbacks/2026-12-14-coercion-atoms-and-integer-forms.md)）：
  integer 字段的 `"9007199254740993.0"` 原来经浮点悄悄变成 9007199254740992，现在精确收下；`"1e3"` / `"2.5e1"` 原来被拒
  （float 字段也拒），现在收为 1000 / 25（float 字段 1000.0）。有小数部分的（`"2.5"`、`2.5`）照旧拒绝、绝不截断。
  写法只认 `[+-]?\d+(\.\d+)?([eE][+-]?\d+)?`（去首尾空白）；去空白后超过 400 字符报「数字过长」，|指数| > 400 报「指数超出范围」
  （`"1e999999999"` 立刻拒，不去算巨大整数）。integer 字段收到 JSON 浮点只收 |x| ≤ 2^53 的整数值，更大的报
  「超出可精确表示的整数范围（±2^53），请直接给整数」（解码时已丢精度，不猜）；float 字段溢出报「超出浮点数范围」。
- `beamai_agent_delegate`：取参数不再 `binary_to_atom/2`（改为先 binary 键、再**已存在的** atom 键）——全库不再从任何输入新建 atom。
  强转 / 校验路径本来就不建 atom，新增回归测试 `no_atom_growth_test` 钉住（5000 次调用、每次新枚举值 + 新键，atom 数不变）。
- 三个 OTP 应用（`beamai_core`、`beamai_llm`、`beamai_agent`）版本统一升级为 `3.2.1`。

## [3.2.0] - 2026-12-14

非法工具名在**注册期**直接报错（行为变更，见 Changed）。
设计沿用 [designs/tool_schema_wire.md](designs/tool_schema_wire.md) 的工具名规则，2026-12-14 用户定与 clj-agent 对齐。

⚠️ 迁移项：以前靠非法工具名（带 `.` / `/` / 空格等）"注册成功再等 provider 400" 的调用方，现在会在
`beamai_chat_client:add_tool/2` 处抛 `error({invalid_tool_name, Name, Suggested})`。改法二选一：
把名字改成合法名（`^[a-zA-Z0-9_-]{1,64}$`），或接入时用 `beamai_tool:sanitize_name/1` 清洗
（外来工具如 MCP 的 server 侧原名保留在 handler 闭包里）。

### Changed

- ⚠️ **非法工具名注册期报错**（与 clj-agent 对齐）：`beamai_tool_registry:add/2`（`beamai_chat_client:add_tool/2`、
  `add_tools/2`、`add_tool_module/2` 都经它）遇到不合 `^[a-zA-Z0-9_-]{1,64}$` 的名字抛
  `error({invalid_tool_name, Name, Suggested})`（Suggested = `beamai_tool:sanitize_name/1` 的建议名；名字不是 binary 时为
  `undefined`），原来只记 warning、照样注册。这类名字发给 OpenAI / Anthropic 必定 400，早报比到 provider 才暴露好；
  外来工具（MCP 等）请在接入时清洗名字（beamai_extra 的 MCP adapter 已这样做）。
- 三个 OTP 应用（`beamai_core`、`beamai_llm`、`beamai_agent`）版本统一升级为 `3.2.0`。

## [3.1.0] - 2026-12-14

工具 schema 对齐 provider 官方文档（Anthropic structured outputs / define tools、OpenAI function calling）。
设计见 [designs/tool_schema_wire.md](designs/tool_schema_wire.md)，清单见 [tasks/tool_schema_wire.md](tasks/tool_schema_wire.md)，
起因见 [feedbacks/2026-12-14-tool-schema-vs-provider-docs.md](feedbacks/2026-12-14-tool-schema-vs-provider-docs.md)。

版本号 3.1.0：新增能力 + 修 3.0.0 缺陷。⚠️ 迁移项只有一个——`beamai_tool:to_tool_spec/1` 不再变换方言，
直接读它的 `parameters` 期待 strict 化 schema 的调用方改走 `beamai_llm_tool_adapter`（provider 请求路径）
或 `beamai_tool_dialect:transform/2`（手动变换）。

### Added

- **provider 感知的 strict**：tool spec 新键 `strict => boolean()`，provider 配置 `strict_tools => true` 对全部工具开
  （工具上 `strict => false` 优先）。方言由 `beamai_llm_tool_adapter` 按 provider 选：OpenAI Chat / Responses ⇒
  `openai_strict` + `"strict": true`，Anthropic ⇒ `anthropic_strict` + `"strict": true`；DeepSeek 带 strict 时改走
  `/beta/chat/completions`（官方要求）；DashScope 原生、智谱（两种形态）、xAI、OpenRouter、Moonshot、SiliconFlow、
  Ollama 不带 strict、原 schema 发送。转换失败 / 超每请求上限（Anthropic：strict 工具 20、可选参数 24、联合类型 16；
  OpenAI：嵌套 10 层、属性 5000、枚举值 1000、字符 120000）⇒ 该工具降级为非 strict + `logger:warning`。
- 新方言 `anthropic_strict`：每个对象 `additionalProperties: false`、required 不铺满；删掉 Anthropic 不支持的约束
  （数值边界、`multipleOf`、字符串长度、非 0/1 的 `minItems` / `maxItems`、`not`、`if/then/else`、`dependent*`、
  `patternProperties`、允许表外的 `format`、含反向引用 / 环视 / `\b` / 超 100 次重复的 `pattern`）并写进 description
  （另起一行 `约束：{JSON}`）；`anyOf` 与 type / properties 同层、复合 enum 报错。
- `beamai_tool_dialect:wire/3`、`native_profile/1`；适配器 `to_openai/2`、`to_openai_responses/2`、`to_anthropic/2`
  （选项 `strict_supported` / `strict_tools` / `native_extras`）、`wants_strict/2`；
  `beamai_llm_provider_common:maybe_add_tools/3`、`strict_tool_opts/1`。
- tool spec 新键 `input_examples => [map()]`（`beamai_tool:validate/1` 用运行时校验器逐个校验，不合 ⇒
  `invalid_input_examples`；只发 Anthropic）与 `wire_extra => #{anthropic => Map, openai => Map}`（原样并进对应
  provider 的工具对象，不覆盖 name / schema / strict；strict 与含代码执行的 `allowed_callers` 冲突 ⇒ 报错 / 降级）。
- `beamai_tool:valid_name/1`、`sanitize_name/1`：工具名规则 `^[a-zA-Z0-9_-]{1,64}$`（OpenAI 与 Anthropic 的交集）。
- `beamai_json_schema` 选项 `null_optional => absent | check`（缺省随 mode）。

### Changed

- 三个 OTP 应用（`beamai_core`、`beamai_llm`、`beamai_agent`）版本统一升级为 `3.1.0`。
- ⚠️ `beamai_tool:to_tool_spec/1` **不再变换方言**：只带原 schema 与 `strict` / `dialect` / `input_examples` /
  `wire_extra` 标记，方言在适配器里按 provider 应用。`dialect` 的含义改为「强制这个方言」（与 `strict` 同时给以它为准；
  只有它是该 provider 的原生 strict 方言时才带 strict）。直接读 `to_tool_spec/1` 输出的 `parameters` 期待 strict 化
  schema 的调用方要改走适配器或 `beamai_tool_dialect:transform/2`。
- `beamai_tool:to_tool_schema/2` 的 anthropic 形态也带 strict / input_examples / wire_extra。
- `beamai_tool:validate/1`：工具名不合规则 ⇒ `{invalid_name, Name, 建议名}`；`dialect` 多认 `anthropic_strict`；
  新校验 `strict` / `input_examples` / `wire_extra`。`beamai_tool_registry:add/2`（ChatClient `add_tool` 等）遇到
  不合规则的名字记 warning 并给建议名、照常注册（注册路径历来不跑 validate）。
- `openai_strict`：同时清理 OpenAI 不支持的 `not`、`if/then/else`、`dependent*`、`patternProperties`、`unevaluated*`、
  允许表外的 `format`（写进 description）；`allOf` 合并时 type 取交集、冲突报 `all_of_conflict`。
- Responses API：非 strict 的统一格式工具显式带 `"strict": false`（Responses 的 function 工具 strict 缺省为 true）。
- `beamai_llm_provider_common:maybe_add_tools/2` 按「provider 不认 strict」处理（强制 `dialect` 仍变换）。

### Fixed

- 嵌套可选参数给 `null` 被拒（开 `openai_strict` 时必撞：wire 上可空且必填，模型按文档给 `null`）：
  `beamai_tool_schema:prepare_args/2` 的声明路径与 `input_schema` 路径都开 `null_optional => absent`，任意层非必填
  属性的 null 视同没给（嵌套层 null 原样留给 handler）。
- `openai_strict` 可选 enum 只在 type 里并了 null：enum 列表也加 `null`；可选 const 改 `anyOf [const, {type: null}]`。
- 发给 Anthropic 的工具丢 `strict`（3.0.0 把 openai_strict 的结果原样发给 Claude 且不带 strict）。
- `beamai_llm_tool_adapter:to_anthropic/1` 遇到 binary 键的原生工具（server tool 等）不再崩，原样透传。

## [3.0.0] - 2026-12-14

主版本号升到 3：工具参数校验改为缺省开（破坏性变更，见 Changed）。
对照 clj-agent 1.0 的工具参数 schema 重构与 provider 层可靠性项，设计见
[designs/tool_schema_unify.md](designs/tool_schema_unify.md)，清单见 [tasks/tool_schema_unify.md](tasks/tool_schema_unify.md)。

### Added

- 新模块 `beamai_tool_schema`：参数声明是唯一事实源，投影出的 JSON Schema 既发给模型也用于运行时校验；
  参数声明新增约束键 `minimum` / `maximum` / `exclusive_minimum` / `exclusive_maximum` / `multiple_of` /
  `pattern` / `min_length` / `max_length` / `format` / `const` / `min_items` / `max_items` / `unique_items` /
  `additional_properties`，`type` 多认 `number`。
- **边界强转**：调用前把模型给的 `"3"` 转成声明类型（integer / float / boolean，只转顶层），顶层 `null` 视同未给并补 `default`。
- tool spec 新键 `input_schema`（外来 JSON Schema 原样发给模型、放行优先地校验，供 MCP / 内联工具）、
  `args_validator`（作者补充校验，只能收紧）、`dialect`（wire 方言）。
- 新模块 `beamai_tool_dialect`：`openai_strict`（additionalProperties:false 铺满、required 全量、可选属性改可空、
  oneOf→anyOf、allOf 合并、$ref 展开、节点预算 / 深度上限、open object 报错）与 `gemini`；`strict` 经 adapter 透传。
- `beamai_json_schema` 选项 `mode => lenient`；`required` / `additionalProperties` 错误带 `property`。
- `beamai_filters:tool_availability_filter/1`：本轮不广播暂时不可用的工具。
- `beamai_llm`：重试判据 `skip_types` / `retryable`；错误类型 `quota_exhausted` / `context_overflow` /
  `empty_completion`（都不重试）及 `code/1`、`is_quota_exhausted/1`、`is_context_overflow/1`、`classify_body/2`；
  请求体钩子 `configure_request`；空回复重试 `empty_retries` / `empty_exhausted`（缺省不重试）；
  流式首字节超时 `first_byte_timeout`；DashScope 原生 `enable_thinking` / `thinking` / `extra_parameters` 与
  `reasoning_content` 解析；Anthropic 按断点 TTL 映射、1h 自动带 extended-cache-ttl beta 头、`cache_tail_skip`；
  `stream_options` 覆盖。

### Changed

- 三个应用与 examples 版本号升到 `3.0.0`。
- ⚠️ **工具参数校验缺省开**（原来 `strict_args => true` 才校验）：handler 收到的是强转后的值；缺必需参数 /
  类型不对时 handler 不被调用，模型收到「参数校验失败（N 处）：…」自纠。`strict_args => false` 恢复旧行为。
- `invalid_tool_args` 错误新增 `message`（`beamai_tool_error:message/1` 不再退回 `~p`）；`errors` 改为错误行
  （binary）列表，原校验器 error map 挪到 `details`。
- 429 而正文是额度用完（insufficient_quota、Token Plan / 用量上限、欠费、余额不足等）归 `quota_exhausted`，不再重试。
- 流式 `include_usage` 扩到 deepseek（含 FIM）、moonshot、openrouter、智谱（openai 模式）。

### Fixed

- 单次调用的 temperature / max_tokens / model 等选项被 provider 静默丢弃（只读 Config）。
- 参数声明里嵌套对象的 `required` 投影时丢失（模型与校验都看不到）。
- draft-4 布尔 `exclusiveMinimum: true` 被当成边界值比较，任何数都被拒。
- provider Config 的 `stream_timeout` 从未传到 HTTP 层；`beamai_llm_provider_deepseek:stream_fim/3` 每次调用都崩溃；
  请求体构造失败时崩溃（现回 `{error, {invalid_request, _}}`）。

## [2.2.1] - 2026-12-07

### Fixed

- 中文二进制字面量缺 `/utf8`，发给模型的文字是乱码（每个码点被截成一个字节）：
  `beamai_agent_interrupt` 的拒绝语「已拒绝执行[：理由]」（所有拒绝路径，含确认暂停）、
  `beamai_filters` 审批拒绝的「已拒绝执行（未获批准）」与校验反馈「上一次回答未通过校验：…」。
  前端（如 beamai_extra 的 AG-UI）显示的是自己的文字，于是模型与用户看到的不一致。
- `validation_turn_filter` 的校验理由不是 binary 时，反馈文本用 `iolist_to_binary` 拼中文格式串会 badarg 崩溃；
  改为按 Unicode 编码（`~tp`）。
- 测试里的中文字面量同步补 `/utf8`，拒绝语改为整串比对（原先只比对理由以绕开乱码前缀）。

## [2.2.0] - 2026-12-07

借鉴 Spring AI 2.1.0 GA 与 Spring AI Agent 0.8.0，设计见
[designs/spring_ai_borrow.md](designs/spring_ai_borrow.md)，清单见 [tasks/spring_ai_borrow.md](tasks/spring_ai_borrow.md)。
公共 API 只增不改；唯一的缺省值变化是工具调用上限（见 Changed）。

### Added

- `beamai_chat_response:finish_category/1`、`raw_finish_reason/1`、`is_refusal/1`；`beamai_message:parts/1`。
- Anthropic 不认识的内容块保留为 `#{type := unknown, raw := map()}`，下一轮原样回放（此前被丢弃）。
- **工具确认**：tool spec `requires_confirmation => true`（`beamai_tool:requires_confirmation/1`），或 agent 配置
  `confirmation => #{tools, match}`。命中时整批不执行、以 `confirmation` 类型中断（事件 `approval_requested`），
  `beamai_agent:confirm/2,3` 逐个决策（approve / `{approve, Args}` / reject / `{reject, Note}`）后整批按原序执行。
- agent 配置 `tools => [ToolSpec]`。
- **每工具调用上限** `max_tool_calls_per_tool` 与 `tool_call_limit_mode => error | tell_model`（tell_model 时
  超限调用不执行、合成"已达上限"结果交给模型）。缺省每工具 40、模式 tell_model。
- `run_result.total_usage` 与最终响应 `metadata.total_usage`：一次 run 内全部模型调用的累计用量。
- `validation_turn_filter/3`；校验类 filter 遇到拒答**不重试**，`on_refusal => error` 时返回
  `{error, {content_filtered, ...}}`；`safeguard_filter` 合成的拒答带 `metadata.guardrail_refusal`。
- `beamai_llm_error` 拒答错误族：类型 `content_filtered`（不可重试）、`content_filtered/2`、
  `is_content_filtered/1`、`content_filter_kind/1`。
- **Decision**：题目可为 `[{Id, Q}]` 列表（保序，`ordered_answers/1`）；单题拒答 `#{type := refused}` 与
  `is_refused/2`；访问器 `is_yes/2,3`、`ranked_options/2`、`nearest_level/2`、`expected_level/2`、
  `rounded_level/2`；聊天模型兜底 provider `chat`（`beamai_decision_provider_chat`，概率未校准）；
  `beamai_decision_uses:rerank/4`、`filter/4`；`beamai_decision_tool_index`；`beamai_decision_judge`
  （`new/2`、`evaluate/2,3`、`self_refine_filter/2,3`）。
- `beamai_parallel:run/2`：并发分支 + 选择策略（all / first / `{first, N}` / `{first_matching, P}` /
  `{at_least, N, T}` / `{succeeded_within, T}` / `{with_timeout, P, T}`），未选中分支被 kill。
- 子 agent 上下文传播：`beamai_agent_delegate` 配置 `context_mode => isolated | forked | delegated | fun`、
  `parent_memory`、`parent_window`；新增只读种子记忆 `beamai_agent_seed_memory`。
- `beamai_agent_event:async_consumer/1,2`：异步、保序、失败隔离的事件消费者（`max_queue` / `on_drop` / `owner`）。

### Changed

- 全部 OTP 应用（`beamai_core`、`beamai_agent`、`beamai_llm`、`beamai_examples`）版本统一升级为 `2.2.0`。
- ⚠️ **工具调用上限缺省开**（同 Spring AI）：`max_tool_calls` 缺省由 infinity 改为 150，`max_tool_calls_per_tool`
  缺省 40；超限缺省按 `tool_call_limit_mode => tell_model` 处理（超限调用不执行、告诉模型收尾，run 不失败）。
  从前显式设了 `max_tool_calls` 并依赖 `{error, {max_tool_calls, _}}` 的调用方要加 `tool_call_limit_mode => error`；
  要完全恢复旧行为再把两个上限设为 `infinity`。
- 拒答响应经过 `validation_turn_filter` / `schema_validation_turn_filter` 时不再被当作"格式不对"重试
  （此前会把拒答重试到上限）。

## [2.1.0] - 2026-12-04

### Added

- 新增 `beamai_proc`（beamai_core）：统一的子进程生命周期工具——link + monitor 起
  子进程，等待窗口内临时 `trap_exit` 并按调用方原 trap 标志模拟外来 `'EXIT'`，
  unlink 后再 kill，结束时清 `'EXIT'` 并恢复标志。工具超时、`gather_timeout` /
  `batch_timeout` 到点、`timeout_filter` 超时或调用方被 kill 时，handler 进程树
  一并退出，不再泄漏。
- HTTP 连接池异步建连：不再在池进程里同步 `gun:await_up`，建连期间的等待者由
  `gun_up` / 超时 / `'DOWN'` 唤醒；借用方纳入监控，借用方退出即关闭连接并释放
  名额；非法 URL 返回 `{error, {invalid_url, _}}`（此前会让池进程崩溃重启）。
- HITL 暂停原子认领：`pause_store` 新增可选回调 `pause_take/2` 与 `pause_exists/2`
  （ETS / DETS 已实现）。并发 resume 同一会话只有一个成功，被批准的工具只执行
  一次；续跑出错或抛异常时把快照存回。
- 子 agent 生命周期管理：manager 监控调用方，子 agent 缺省 TTL，`await/2` 遇管理器
  退出立即返回；新增 `result/2`、`kill/2`、`restart/2`（owner 校验），管理工具
  缺省 `result_ttl` 1 小时。
- 流式总时限 `stream_timeout`（与空闲超时 `timeout` 分开），到点返回
  `{request_failed, stream_timeout}`。
- `stream_chat` 支持在**首个事件交给回调之前**重试（`beamai_llm_retry` 新增可选
  `can_retry` 回调），此后不再重试，避免调用方收到重复 token。
- SSE 未完成行缓冲上限（缺省 16 MB，`max_sse_buffer`），超出返回
  `{invalid_response, {sse_buffer_overflow, Size}}`。
- ETS 会话记忆新增 `max_messages` 选项：每会话只保留最近 N 条，裁剪后连带删除开头
  孤立的 tool 结果。
- 基准新增场景：预填 1000 条历史、IO 型工具并发 vs 串行、建连阻塞下的池获取、
  并发路径纯开销；`benchmarks/BASELINE.md` 补第二轮对比。

### Fixed

- 工具 / `timeout_filter` / 并发 tool worker / 批级 worker 的 handler 子进程在超时
  或被 kill 后不再残留；工具代码 `spawn_link` 的子进程崩溃仍只算该工具的 error。
- gun 适配器按接收结果决定连接去向：只有完整读完（收到 `fin`）才归还连接，超时 /
  提前结束 / `gun_error` / 没读完的错误响应一律关闭并 flush 信箱。
- SSE 解析接受 `data:` 冒号后无空格（DashScope 原生流）与 CRLF；`beamai_sse` 同样
  归一 CRLF、只去一个前导空格，并支持缓冲上限。
- 流式非 2xx 读错误正文到 `fin`（上限 64 KB），返回与同步路径同形的
  `{http_error, Status, Body, Headers}`，Retry-After 照旧提取；其余错误归一为
  `{request_failed, _}`。
- 截断流不再报 complete：没有 `finish_reason` 且没有 `[DONE]` 时按 `length_limit`
  收尾；流中途的 `error` 事件返回 `{error, {api_error, _}}`。
- Agent 事件计数器改为每个 run 新建（同一 State 并发 run 不再互相清零）；暂停
  快照带 `run_id` 与事件序号，跨进程续跑接着编号。
- 暂停快照检查真正识别 fun / pid / ref / port；ETS 暂停存储补 prune；timeline 拒绝
  成环的 fork，ancestry 防死循环。

### Changed

- 并发 tool worker 声明自己是"可丢弃的单工具 worker"，未声明 timeout 的 handler
  直接在本进程内联执行，省掉一层 spawn 与两次消息拷贝；故障单元不变。
- `memory_filter` 改为 LLM 成功后才把 delta 与回复一起写入，LLM 失败不再留下没有
  回复的重复用户消息。
- ETS 会话记忆改 `ordered_set` 逐条存储 `{{ConvId, Seq}, Msg}`，读在调用方直接
  `ets:select`；DETS 按序号逐个 lookup / delete，不再全表 match。
- telemetry `dispatch` 只读一次配置，无 handler 时直接返回、不构建事件 map。

## [2.0.2] - 2026-10-23

### Added

- 工具 handler 可返回 `{parts, Parts}` 传递多模态结果：Anthropic 在 `tool_result.content` 中发送 text/image 块；OpenAI Chat 与 Responses 只在 tool 输出中保留文本，并把图片作为紧随其后的 user 输入发送。图片默认只在当前回合有效，持久化历史、直返答案与工具进度回调只保留文本视图。

## [2.0.1] - 2026-10-23

### Fixed

- 同一 assistant 回合同时包含文本与 tool calls 时，会话历史不再丢弃文本；Anthropic 历史回放会在 `tool_use` 前插入对应的 `text` 块，避免刷新后的线程重绘和下一轮模型上下文缺少该段内容。

### Changed

- `beamai_llm_provider_deepseek` 按官方文档升级：
  - 模型更名：`deepseek-chat` / `deepseek-reasoner` → `deepseek-flash`（默认）/ `deepseek-v4-pro`
  - 思考模式改由 `thinking`（`#{type => enabled | disabled}`）与 `reasoning_effort`
    （`none | low | high | max`，兼容 `minimal`/`medium`/`xhigh` 别名）控制，替代按模型名判断
  - 思考模式下 `tool_choice` 的 `required` 与指定具体 tool 降级为 `auto`（API 返回 400）
  - `frequency_penalty` / `presence_penalty` 官方已废弃，不再发送；新增 `user_id`
  - `response_format` 归一化为 `text` / `json_object`，`json_schema` 被剔除
  - 新增 `finish_reason` 取值 `insufficient_resource` / `aborted`
  - usage.details 新增 `cached_tokens`（等价 `prompt_tokens_details.cached_tokens`）
- FIM 补全（Beta）保留：`fim/2` 与 `stream_fim/3`，端点等价于官方要求的 beta base_url

## [2.0.0] - 2026-10-19

### Changed

- 全部 OTP 应用（`beamai_core`、`beamai_agent`、`beamai_llm`、`beamai_examples`）版本统一升级为 `2.0.0`。
- 重试逻辑从 filter 链下沉到 `beamai_chat_model` 内部，filter 看到的是一次逻辑调用；单次尝试可通过 chat opts 的 `on_retry` 回调观测。
- HTTP/SSE 传输统一走 Gun 后端（HTTP/2，三个用途分池：短请求 / 流式 / 异步长轮询），遗留 `http_pool` 配置键兼容但已废弃。

### Added

- **LLM Provider 扩展**：新增 `openai_responses`（Responses API）、`xai`、`moonshot`/`kimi`、`openrouter`、`siliconflow`，内置 Provider 共 11 家，同步/流式统一接入。
- **Embedding / Rerank / Decision**：新增 embedding（OpenAI、DashScope、Zhipu、SiliconFlow、Ollama、mock）、rerank（Jina、Cohere、Voyage、DashScope、SiliconFlow、mock）与 TypeSafe Decision 客户端。
- **Filter 链**：洋葱式 filter（`around_turn` / `around_step` / `around_chat` / `around_tool` + 流式 `token_transform`），工具循环可整体替换。
- **Agent 事件模型**：统一的 Agent runtime 事件（run/turn/tool/state），`on_llm_event` 原始流事件通道、工具结果回调、`stream_resume` 与跨节点 DETS 暂停快照。
- **可观测性**：telemetry dispatch 与默认日志后端，覆盖 LLM（request/retry/stream）、Tool、Agent、HTTP Pool 关键路径；默认日志不输出 prompt、工具结果全文与 API key。
- **Tool 安全**：工具 schema 校验、结果大小限制与 permission metadata 扩展点。
- **基准测试**：可复现的 benchmark harness 与核心性能场景。
- **CI**：OTP 27 / OTP 28 矩阵质量门（xref、dialyzer、eunit、ct），examples 独立编译。

### Security

- TLS 对端校验默认强制 `verify_peer`，系统 CA 加载失败时直接失败而非静默回退 `verify_none`；insecure TLS 需显式配置并输出 warning。

### Removed

- Process Framework 流程编排引擎与存储/快照引擎（原 `beamai_process` / `beamai_memory`）从本仓库移除。
- 移除未使用的根依赖（`uuid`、`esqlite`、`poolboy`）。

## [1.0.0]

- 初始发布：ChatClient / Tool 架构、Filter、会话记忆（ETS / DETS）、SimpleAgent（ReAct）、Output Parser、OpenAI / Anthropic / DeepSeek / Zhipu / DashScope / Ollama 六家 Provider。
