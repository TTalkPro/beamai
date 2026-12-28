# Tool 安全扩展点

> English version: [TOOL_SAFETY_EN.md](TOOL_SAFETY_EN.md)

BeamAI 工具执行已有进程隔离、超时和批级隔离。本页描述工具级安全声明与执行策略。

## 工具声明示例

```erlang
Tool = #{
    name => <<"search_files">>,
    handler => fun(Args, Ctx) -> search_files(Args, Ctx) end,
    parameters => #{
        query => #{type => string, required => true}
    },
    permissions => #{
        filesystem => true,
        network => false,
        process => false,
        env => false
    },
    result_redaction => [
        {<<"sk-[A-Za-z0-9]+">>, <<"[REDACTED]">>}
    ],
    max_result_bytes => 262144
}.
```

## 字段语义

| 字段 | 默认 | 语义 |
|---|---|---|
| `strict_args` | `true` | 执行前对参数做边界强转、补 `default`，并按 `parameters` 投影出的 JSON Schema 校验；失败返回 `invalid_tool_args`。设为 `false` 恢复旧行为（原样透传） |
| `permissions` | 未声明 | 文件、网络、进程、环境访问权限的元数据约定；`beamai_tool:validate/1` 校验其形状 |
| `result_redaction` | `[]` | 工具结果编码成文本后按顺序执行正则替换 |
| `max_result_bytes` | 无限制 | 最终编码文本的硬上限；超过时返回/抛出 `tool_result_too_large` |

除 `strict_args` 外，这些策略都是 opt-in。**参数校验在 3.0.0 起缺省开启**；旧行为可用
`strict_args => false` 显式关闭。

参数强转在 3.2.1 起按精确十进制处理数字串：integer 不经浮点、不截断；float / number 认
科学计数法并拒绝溢出。参数键只查已存在的 atom，输入不会新增 atom。

3.5.0 起，工具参数里的 JSON 浮点字面量按精确十进制解码（`beamai_json`）：大整数值的
浮点字面量（`9007199254740993.0`）解成精确整数，不再被当成「超出 ±2^53」拒绝。

## 工具名规则

工具名必须匹配 `^[a-zA-Z0-9_-]{1,64}$`（OpenAI 与 Anthropic 的交集）。

- `beamai_tool:validate/1`：名字不合规 ⇒ `{invalid_name, Name, 建议名}`。
- `beamai_tool:sanitize_name/1`：确定性清洗（非法字符 → `_`，超 64 截断并补 6 位哈希后缀）。
- `beamai_tool_registry:add/2`（ChatClient `add_tool` 等）**注册期报错**（3.2.0 起）：
  名字不合规抛 `error({invalid_tool_name, Name, 建议名})`，名字不是 binary 时建议名为 `undefined`。
  3.x 时期只记 `logger:warning` 并照常注册。

外来工具（MCP server 等）请在接入时清洗名字：注册用清洗后的名字，调用 MCP server 时用原名
（原名保留在 handler 闭包或 metadata 里）。

## provider 感知的 strict（3.1.0）

工具上写 `strict => true`，或 provider 配置 `strict_tools => true`（工具上的 `strict => false` 优先）时，
`beamai_llm_tool_adapter` 按 provider 选方言，并带 `"strict": true`：

| Provider | 方言 / 行为 |
|---|---|
| OpenAI Chat / Responses | `openai_strict` + `"strict": true` |
| Anthropic | `anthropic_strict` + `"strict": true` |
| DeepSeek | 带 strict 时改走 `/beta/chat/completions`（官方要求） |
| 其他（DashScope、智谱、xAI、OpenRouter、Moonshot、SiliconFlow、Ollama） | 原 schema 发送、不带 strict |

转换失败或超每请求上限（Anthropic：strict 工具 20、可选参数 24、联合类型 16；OpenAI：嵌套 10 层、
属性 5000、枚举值 1000、字符 120000）时，该工具降级为原 schema、不带 strict，并记 `logger:warning`。

`dialect => openai_strict | anthropic_strict | gemini` 仍可显式强制方言（也在适配器里应用）。
strict 只影响发给模型的 wire 形态，**运行时校验始终按原 schema 进行**。

## 执行顺序

`beamai_tool_executor` 的最内层 terminal 在 handler 成功返回后执行：

1. 参数校验：`strict_args` 缺省开启时在 handler 前执行。
2. handler 执行：仍走原有子进程、timeout、retry 机制。
3. 结果 redaction：只对配置了 `result_redaction` 的工具生效。
4. 结果大小检查：只对配置了 `max_result_bytes` 的工具生效。
5. around_tool filter：外层 filter 仍能继续改写 terminal 返回的结果。

## 与审批 / 流式脱敏的关系

- `sensitive => true` 交给 `beamai_filters:approval_filter/1,2` 做执行前审批。
- `token_redact_filter/2` 处理 streaming token。
- `result_redaction` 处理工具结果整体回灌模型前的文本。

三者关注点不同，可以组合使用。
