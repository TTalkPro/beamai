# feedbacks —— 下游宿主报上来的账

一条一个文件，`<日期>-<slug>.md`。**只记「beamai 这一侧该改」的**：下游自己
绕过去了但绕法很蠢、或者根本绕不过去的那些。下游自己的 bug 不进这里。

每份的格式（症状先行，病因其次，建议最后）：

| 段 | 写什么 |
|---|---|
| **症状** | 下游看到的**那一行**（报错原文 / 或者「一个字都不报」） |
| **位置** | `文件:行`，beamai 这一侧的 |
| **怎么撞上的** | 最短复现路径 |
| **影响面** | 谁会撞、撞了会怎样、**报不报错** |
| **建议** | 可选，下游不替仓主拍板 |

## 现有

| # | 标题 | 报的人 | 严重度 | 回没回 |
|---|---|---|---|---|
| [2026-10-23](2026-10-23-assistant-text-dropped-with-tool-calls.md) | 同一回合「先说一句话、再调工具」的 assistant 文本**不进历史**：`beamai_message:from_response/1` 见到 tool_calls 就只留 `content => null`；Anthropic 适配器的 tool_calls 分支同样不发 text 块 ⇒ 刷新后那句话消失，下一轮回放给模型也缺这段 | beamai_muse | 🟡 不报错；历史与实时流不一致 | ☑ 已修复 |
| [2026-10-23](2026-10-23-tool-result-cannot-carry-images.md) | 工具结果**只能是文本**：`beamai_tool:encode_result/1` 把任何返回值编成 binary，`to_anthropic_message/1` 的 tool 分支也只发字符串 content ⇒ 「截图后让模型看图」的工具（computer use / 桌面操作）没法把图片交给模型 | beamai_muse | 🟡 不报错；模型只拿到「截图在某 URL」这样的文字，看不到画面 | ☑ 已修复 |
| [2026-12-14](2026-12-14-tool-schema-vs-provider-docs.md) | 工具 schema 对照 provider 官方文档：嵌套可选参数给 null 被拒、可选 enum 没加 null（3.0.0 openai_strict）、Anthropic 丢 `strict` 且无方言、工具名不查、openai_strict 不清理不支持的关键字 | 文档审查 | 🔴 ① 开 strict 必撞；其余 🟡 | ☑ 已修复（3.1.0） |
| [2026-12-14](2026-12-14-coercion-atoms-and-integer-forms.md) | 参数强转：atom 会不会被撑爆（不会；beamai_extra 一处远端 schema 属性名会漏 atom，已修）；integer 字段 `"1e3"` 误拒、`"9007199254740993.0"` 经浮点偏 1 | 外部用户 | 🟡 不报错，值悄悄偏 | ☑ 已修复（3.2.1） |

> 背景：beamai_muse（OpenMuse 的 Erlang 重写）用 beamai_core / beamai_llm /
> beamai_agent 做聊天与后台任务，历史存在自己实现的 `beamai_chat_memory`
> 后端里，UI 按历史重绘线程。第一条对照 `08aa844` 核实，第二条对照 `805b0ac` 核实。
