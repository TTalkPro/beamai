# TASK: BeamAI 项目优化路线图

> 设计文档：[`designs/project_optimization_roadmap.md`](designs/project_optimization_roadmap.md)
> 执行清单：[`tasks/project_optimization_roadmap.md`](tasks/project_optimization_roadmap.md)
> 状态：Phase 0 / Phase 1 / Phase 2 / Phase 3 / Phase 4 / Phase 5 实施完成（远端 CI 待确认）
> 创建日期：2026-10-15

## 当前目标

在不重写 ChatClient / Filter / Tool Calling Manager 语义的前提下，分阶段提升项目的工程质量、运行时安全性、可观测性和可演进性。

## 活跃阶段

### Phase 0：工程止血 — 实施完成

目标：清理仓库、同步 application metadata、收敛依赖和 xref warning、补齐 CI。

- [x] 删除 `rebar3.crashdump` 并更新 `.gitignore`。
- [x] 补齐三个 app 的 `.app.src` `modules` 清单，并增加一致性检查脚本。
- [x] 审计并移除 `uuid`、`esqlite`、`poolboy` 中确认无用的根依赖。
- [x] 分类并处理 384 个 xref warning，最终让 `rebar3 xref` 输出 0 warning。
- [x] 新增 OTP 27 / OTP 28 CI，覆盖 `xref`、`dialyzer`、`eunit`、`ct`。
- [x] 增加 examples 独立编译 job。
- [x] 修正 ex_doc `source_url` 和 app links 元数据。

本地验证：`xref` 0 warning，`dialyzer` 0 warning，`eunit` 780 tests / 0 failures，`ct` 通过，examples 编译通过。
剩余确认项：推送后由 GitHub Actions 验证 OTP 27 / OTP 28 矩阵。

详细批次见 [`tasks/project_optimization_roadmap.md`](tasks/project_optimization_roadmap.md#phase-0工程止血)。

### Phase 1：运行时安全 — 实施完成

目标：移除危险默认值，增强 Tool 安全边界。

- [x] `beamai_http_pool` 默认强制 `verify_peer`。
- [x] 禁止系统 CA 加载失败时静默 fallback 到 `verify_none`。
- [x] 如需 insecure TLS，必须显式配置并输出 warning。
- [x] 补充 tool schema 校验、result size limit 和 permission metadata 设计。

本地验证：`rebar3 xref` 0 warning，`rebar3 dialyzer` 0 warning，
`rebar3 eunit` 796 tests / 0 failures。

### Phase 2：可观测性 — 实施完成

目标：建立轻量 telemetry dispatch 与默认日志后端，覆盖 LLM、Tool、Agent、
HTTP Pool 关键路径。

- [x] 新增 telemetry dispatch 模块、公共 event map 和默认 logger backend。
- [x] 支持 handler 注入、crash 隔离、按级别开启 / 关闭。
- [x] 增加 LLM request / retry / stream 埋点。
- [x] 增加 Tool queue / start / finish / timeout / crash 埋点。
- [x] 增加 Agent run / turn / interrupt / resume / state 埋点。
- [x] 增加 HTTP Pool acquire / reuse / failure / timeout / reap 埋点。
- [x] 确保默认日志不输出 prompt、tool result 全文和 API key。

本地验证：application modules 一致，`rebar3 dialyzer` 0 warning，
`rebar3 xref` 0 warning，`rebar3 eunit` 817 tests / 0 failures。
HTTP Pool 变更提交：`04ef802`。

### Phase 3：Provider contract test — 实施完成

目标：建立统一离线 contract harness，先约束 Provider 请求、tool、SSE、
finish reason、usage、错误和 multimodal 行为。

- [x] 建立离线 Provider contract harness，覆盖全部 11 个内置 chat provider。
- [x] 覆盖请求体构造、tool 定义、tool call 转换、SSE 分片重组、
      finish reason 归一化、usage 归一化、错误/Retry-After 和 multimodal content。
- [x] 修复 SSE parser 丢弃不完整 data 行的问题。
- [x] 修复 Ollama OpenAI 兼容流末尾独立 usage chunk 被忽略的问题。
- [x] 将全部 11 个内置非 experimental chat provider 显式接入 harness。
- [x] 增加 provider 注册清单一致性检查，新增 provider 未接入 contract
      harness 时普通 eunit CI 会失败。

本地验证：application modules 一致，`rebar3 dialyzer` 0 warning，
`rebar3 xref` 0 warning，`rebar3 eunit` 844 tests / 0 failures；全部测试
离线可跑。
Contract harness 提交：`9ee3799`；注册检查提交：`4011efb`。

### Phase 4：Agent event model — 实施完成

目标：建立统一 Agent 事件模型，让 UI stream、telemetry、审计日志共享同一
时序来源；runtime 接入放在批次 Q。

- [x] 定义 14 类稳定 Agent event type。
- [x] 定义 `agent_id` / `run_id` / `conversation_id` 顶层公共字段和保守
      payload / metadata 约束。
- [x] 定义 per-run `sequence` 与 `{run_id, sequence, timestamp}` 排序规则。
- [x] 定义可并行注册、crash 隔离的 event consumer 接口。
- [x] 提供统一事件到 telemetry name / level / metadata 的适配。
- [x] 明确 callback / filter 是业务扩展点，event model 只做观测。

本地验证：application modules 一致，`rebar3 dialyzer` 0 warning，
`rebar3 xref` 0 warning，`rebar3 eunit` 849 tests / 0 failures。
设计文档：[`designs/agent_event_model.md`](designs/agent_event_model.md)。
事件模型提交：`35a1adc`。

批次 Q 已将统一事件接入 Agent runtime：run、turn、chat、tool、state、
interrupt/approval、resume 和 error 边界均可通过 `event_consumers` 观测；
per-run sequence 稳定，consumer crash 不影响主流程，敏感 payload 不进入事件。

批次 Q 本地验证：application modules 一致，`rebar3 dialyzer` 0 warning，
`rebar3 xref` 0 warning，`rebar3 eunit` 852 tests / 0 failures。
Runtime 接入提交：`c8baa0d`。

### Phase 5：性能基准 — 实施完成

目标：建立离线、可重复的性能基准入口，先提供统一测量、统计和运行环境
记录，后续批次再逐步接入核心场景。

批次 R 已完成：

- [x] 在 `beamai_agent` 提供 `beamai_benchmark` 稳定入口。
- [x] 支持 `available/0`、`run/0`、`run/1`、`run/2` 和 `format/1`。
- [x] 支持 iterations / warmup、p50 / p95 / max / mean 统计。
- [x] 输出文本表格和 OTP、CPU topology、scheduler、时间戳环境信息。
- [x] 当前离线场景先覆盖 `noop` 冒烟路径，不访问外部网络。

批次 R 本地验证：application modules 一致，`rebar3 dialyzer` 0 warning，
`rebar3 xref` 0 warning，`rebar3 eunit` 855 tests / 0 failures。
设计文档：[`designs/performance_benchmark_harness.md`](designs/performance_benchmark_harness.md)。
Harness 提交：`65493aa`。

批次 S 已接入核心场景：filter chain、tool dispatch、concurrent/sequential
manager、memory history、event fanout、本地 HTTP pool acquire/release 和
OpenAI provider encode/decode。`run/0` 现在输出统一汇总表，单场景运行继续
支持自定义 iterations / warmup。

批次 S 本地验证：application modules 一致，`rebar3 dialyzer` 0 warning，
`rebar3 xref` 0 warning，`rebar3 eunit` 857 tests / 0 failures。
基线数据：[`benchmarks/BASELINE.md`](benchmarks/BASELINE.md)。
核心场景提交：`42d8bd8`。

### 工具 schema 对齐 provider 文档 — 实施完成，发布为 3.1.0

> 设计文档：[`designs/tool_schema_wire.md`](designs/tool_schema_wire.md)
> 执行清单：[`tasks/tool_schema_wire.md`](tasks/tool_schema_wire.md)
> 起因：[`feedbacks/2026-12-14-tool-schema-vs-provider-docs.md`](feedbacks/2026-12-14-tool-schema-vs-provider-docs.md)

对照 Anthropic structured outputs / define tools 与 OpenAI function calling 文档：修嵌套可选 null 被拒与可选 enum 不可空（3.0.0 缺陷）、
provider 感知的 strict（适配器按 provider 选方言）、新 `anthropic_strict`、`openai_strict` 清理与上限降级、工具名校验与 MCP 名字清洗、
`input_examples` / `wire_extra` 透传。同一套决定在 clj-agent 同步做（TS-05～TS-08）。
验证：`rebar3 eunit` 1233 / 0，xref、dialyzer 0 告警，check_app_modules ok；beamai_extra MCP 名字清洗另见其 CHANGELOG。

### 非法工具名注册期报错 — 实施完成，发布为 3.2.0

> 规则与设计沿用：[`designs/tool_schema_wire.md`](designs/tool_schema_wire.md)

`beamai_tool_registry:add/2`（`beamai_chat_client:add_tool/2` 等入口）遇到不合
`^[a-zA-Z0-9_-]{1,64}$` 的工具名抛 `error({invalid_tool_name, Name, 建议名})`，
不再只记 warning 照常注册（与 clj-agent 对齐）。行为变更 ⇒ 次版本升到 3.2.0。
外来工具（MCP 等）在接入时用 `beamai_tool:sanitize_name/1` 清洗。

### 工具参数 schema 统一 + provider 层借鉴（对照 clj-agent 1.0）— 实施完成，定为 3.0.0（未提交）

> 设计文档：[`designs/tool_schema_unify.md`](designs/tool_schema_unify.md)
> 执行清单：[`tasks/tool_schema_unify.md`](tasks/tool_schema_unify.md)

单源双投影（声明 → JSON Schema，wire 与校验共用）、边界强转、外来 schema 放行优先校验（`input_schema`）、
wire 方言（openai_strict / gemini）、统一错误消息；provider 层补单次调用选项（缺陷修复）、可配重试判据、
额度 / 上下文超长细分、请求体钩子、DashScope 思考、Anthropic 缓存 TTL、空回复重试、首字节超时。
验证：`rebar3 eunit` 1174 / 0，xref、dialyzer 0 告警。参数校验缺省开（用户定），版本 3.0.0。

### 运行时加固第二轮 — 批次 A–D 全部实施完成

> 设计文档：[`designs/runtime_hardening_round2.md`](designs/runtime_hardening_round2.md)
> 执行清单：[`tasks/runtime_hardening_round2.md`](tasks/runtime_hardening_round2.md)

第一轮之后再读源码，剩下的问题集中在出错之后的收尾：超时 / kill 后进程与连接的去向、
流式错误路径、HITL 并发。分四批：A 资源生命周期、B 流式错误、C HITL 与子 agent、D 性能。

批次 A 已完成：

- [x] 新增 `beamai_proc`：子进程 link + monitor，等待期间临时 trap_exit 并按原语义处理
      外来退出信号。batch_timeout / tool_gather_timeout / timeout_filter 到点、或调用方被
      kill 时，handler 进程随之退出，不再泄漏。
- [x] 连接池异步建连（不在池进程里 `await_up`）、监控借用方、非法 URL 不再让池崩溃、
      重复归还被忽略、归还刷新 `last_used`。
- [x] gun 适配器只在响应完整读完时归还连接；超时、提前结束、gun_error、没读完的错误
      响应一律关闭连接并 flush 信箱。

批次 A 本地验证：application modules 一致，`rebar3 xref` 0 warning，
`rebar3 dialyzer` 0 warning，`rebar3 eunit` 902 tests / 0 failures。

批次 B 已完成：

- [x] SSE 解析接受 `data:` 冒号后无空格（DashScope 原生）与 CRLF；`beamai_sse` 同样
      接受 CRLF、只去一个前导空格、可设缓冲上限；http client 缓冲缺省上限 16 MB。
- [x] 流式非 2xx 读错误正文，返回与同步路径同形的错误（含 Retry-After），401 / 429 /
      5xx 分类正确；超时归一为 `{request_failed, _}`。
- [x] 截断流不再报 complete（没有 finish_reason 且没有 `[DONE]` → `length_limit`）；
      流中途的 error 事件返回 `{error, {api_error, _}}`。
- [x] `stream_chat` 在首个事件交给回调之前可重试，之后不重试。
- [x] 新增流式总时限 `stream_timeout`（与空闲超时 `timeout` 分开）。

批次 B 本地验证：application modules 一致，`rebar3 xref` 0 warning，
`rebar3 dialyzer` 0 warning，`rebar3 eunit` 925 tests / 0 failures。

批次 C 已完成：

- [x] resume 原子认领暂停（pause_store 新增可选回调 `pause_take` / `pause_exists`）：
      并发 resume 只有一个成功，被批准的工具只执行一次；续跑出错把快照存回。
- [x] 子 agent 随调用方（`link_to`）与管理器一起结束；`await` 遇管理器退出立即返回；
      管理工具按会话校验归属、完成条目缺省 1 小时回收。
- [x] 事件计数器每个 run 新建；快照带 run_id 与事件序号，跨进程续跑接着编号。
- [x] 暂停快照检查真正识别 fun / pid / ref / port；每次 run 只问有无暂停；ETS 暂停存储
      补 prune；timeline 拒绝成环的 fork、ancestry 防死循环。

批次 C 本地验证：application modules 一致，`rebar3 xref` 0 warning，
`rebar3 dialyzer` 0 warning，`rebar3 eunit` 941 tests / 0 failures。

批次 D 已完成：

- [x] 并发 tool worker 内联执行未声明 timeout 的 handler，每个工具少一次 spawn。
- [x] telemetry 无 handler 时快速返回；gun 已启动时不再走 application_controller。
- [x] ETS 记忆逐条存储、调用方直读、可设 `max_messages`；DETS 记忆不再全表扫描；
      memory_filter 在 LLM 成功后才写入。
- [x] SSE 新块不含换行时不重新切分缓冲。
- [x] 新增 5 个基准场景；`benchmarks/BASELINE.md` 新增第二轮同机对比：工具路径
      p50 中位数 −3%～−14%（批次 A 的回退已收回）。

批次 D 本地验证：application modules 一致，`rebar3 xref` 0 warning，
`rebar3 dialyzer` 0 warning，`rebar3 eunit` 948 tests / 0 failures。

## 后续阶段

1. **性能回归跟进**
   影响热点路径的后续 PR 运行受影响 benchmark 场景，并对比
   [`benchmarks/BASELINE.md`](benchmarks/BASELINE.md)。

## 全局验收

- [ ] `rebar3 xref`：0 warning。
- [ ] `rebar3 dialyzer`：0 warning。
- [ ] `rebar3 eunit`：全部通过。
- [x] `rebar3 ct`：全部通过。（当前没有 CT suites，命令返回通过）
- [ ] OTP 27 / OTP 28 CI 全绿。
- [ ] 根项目无未用依赖。
- [x] TLS 默认严格校验。
- [x] Agent 关键路径具备结构化 telemetry。
- [x] 所有非 experimental chat provider 接入 contract test。
- [x] 存在可重复运行的性能基准与基线数据。

## 已归档任务

前序 ToolCallingManager PR1 / PR2 的执行记录已移动到：

- [`tasks/archive/tool_calling_manager_pr1_pr2.md`](tasks/archive/tool_calling_manager_pr1_pr2.md)
