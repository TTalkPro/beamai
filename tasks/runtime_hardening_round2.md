# TASK: BeamAI 运行时加固第二轮

> 设计文档：[`designs/runtime_hardening_round2.md`](../designs/runtime_hardening_round2.md)
> 状态：批次 A–D 全部实施完成（未提交）
> 原则：每一批都带"让它出错"的测试（超时 / kill / 并发），不只测正常路径。公共 API 形状不变。

## 当前基线（2026-12-03，HEAD 4d6181c）

- [x] 记录：`batch_timeout` 杀卡死工具后进程泄漏（每次 +1，实测）。
- [x] 记录：`beamai_http_pool` 建连在 `handle_call` 内同步 `await_up`，最长 30 s。
- [x] 记录：`apps/beamai_core/test` 无 `beamai_http_gun`、`beamai_sse` 测试。

## 批次 A：资源生命周期

### 工具进程树

- [x] A1 新增 `beamai_proc`（beamai_core）：link+monitor 起子进程、等待窗口临时 trap_exit、
      按原 trap 标志模拟外来 `'EXIT'`、unlink 后 kill、结束时清 `'EXIT'` 并恢复标志。
- [x] A2 `beamai_tool:call_handler/4` 改用 `beamai_proc`。
- [x] A3 `beamai_filters:timeout_filter/1` 改用 `beamai_proc`。
- [x] A4 `beamai_agent_utils:execute_concurrent/5` 与 `kill_pending` 改用 `beamai_proc`。
- [x] A5 `beamai_tool_batch_worker:execute_isolated/6` 与 `await_batch` 改用 `beamai_proc`。
- [x] A6 测试：batch_timeout / gather_timeout / timeout_filter 后无残留进程；spawn_link 崩溃仍
      只算单工具 error；调用方本来 trap_exit 时外来 `'EXIT'` 不被吞、标志恢复；调用方被 kill
      时工具进程随之退出。

### 连接池与适配器

- [x] A7 异步建连：`connecting` 状态、等待者 `From`、`gun_up` 回复、建连定时器、建连期 `'DOWN'`。
- [x] A8 借用方 monitor：`in_use` 存 `{Caller, MRef}`，借用方 `'DOWN'` 关闭连接；建连期间等待者
      死掉则建好后放入空闲池。
- [x] A9 归还：更新 `last_used`；不在 `in_use` 的重复归还忽略。
- [x] A10 非法 URL 返回 `{error, {invalid_url, _}}`；`failure_class` 增加 `invalid_url`。
- [x] A11 gun 适配器接收循环返回 `{reuse | discard, Result}`：只有读到 `fin` 才归还，其余
      `connection_failed` + `gun:flush(StreamRef)`；Handler 抛异常也丢弃连接。
- [x] A12 测试（本地 gen_tcp 假服务器）：黑洞建连不阻塞其他主机；借用方被 kill 后连接关闭、
      名额释放；超时后连接被关闭；非法 URL 池不崩；重复归还不产生重复 pid。

### 批次 A 验收

- [x] A-V1 application modules 一致（新模块进 `.app.src`）。
- [x] A-V2 `rebar3 xref` 0 warning。
- [x] A-V3 `rebar3 dialyzer` 0 warning。
- [x] A-V4 `rebar3 eunit` 全部通过。
- [x] A-V5 受影响基准场景（tool_dispatch_*、tool_manager_*、http_pool_acquire_release）
      与 BASELINE 对比，无明显回退。

批次 A 本地验证：application modules 一致，`rebar3 xref` 0 warning，`rebar3 dialyzer`
0 warning，`rebar3 eunit` 902 tests / 0 failures（原 857）。新增 14 个用例中有 10 个在旧
HEAD（4d6181c）上失败，即确实钉住了原来的缺陷。

基准（同机前后各跑两次，p50 µs，旧 → 新）：tool_dispatch_1 9 → 10，tool_dispatch_8
40–58 → 41–42，tool_dispatch_64 ~297 → ~325，tool_dispatch_256 ~1095 → ~1223，
tool_manager_sequential_16 ~73 → ~80，tool_manager_concurrent_16 ~121 → ~119，
http_pool_acquire_release 2–3 → 3。工具路径 p50 约 +9–12%（每次等待多了 process_flag /
unlink），mean 与 p95 在噪声范围内；批次 D1 去掉并发路径一层 spawn 后应能收回。
注意：这台机器当前数值与 BASELINE.md（2026-10-15）不可直接比较（noop 4 µs → 0 µs）。

## 批次 B：流式错误路径

- [x] B1 SSE 行解析接受 `data:` 无空格与行尾 `\r`；`beamai_sse` 接受 CRLF 分隔、缓冲区设上限。
- [x] B2 流式非 2xx 读正文到 `fin`（限长），返回 `{http_error, Status, Body, Headers}`；超时包成
      `{request_failed, timeout}`。
- [x] B3 缺 `finish_reason` 标 incomplete；流中途 `error` 事件 finalize 为 `{error, {api_error, _}}`。
- [x] B4 `stream_chat` 首个事件前允许重试。
- [x] B5 流式总时限，接上 `stream_timeout`。
- [x] B6 契约测试补真实格式：无空格 `data:`、CRLF、流式 401 / 429、半截流、流中 error 事件。

实现要点：

- 截断判定：收到 finish_reason 原样用；没收到但收到 `[DONE]`（http client 在累加器里记
  `stream_done`）算完整；两样都没有算截断，报原始词表里映射为 `length_limit` 的值
  （OpenAI 兼容 / DashScope 为 `"length"`，Anthropic 为 `"max_tokens"`），与 Responses
  路径 `status=incomplete` 一致。DashScope 原生流没有 `[DONE]`，中间事件 finish_reason 是
  字符串 `"null"`，同样按"没收到"处理。
- 流式错误：gun 适配器读错误正文（上限 64 KB）返回 `{http_error, Status, Body, Headers}`；
  http client 与同步路径一样提取 Retry-After，其余包成 `{request_failed, _}`。
- `stream_timeout`（总时限）与 `timeout`（空闲超时）分开，到点返回
  `{request_failed, stream_timeout}`，分类为可重试的 timeout。
- `stream_chat` 用 atomics 记"是否已投递事件"，经 `beamai_llm_retry` 新增的可选
  `can_retry` 只在首个事件前重试。原测试 `stream_does_not_retry_test`（流式一律不重试）
  按新语义改为三条：首包前重试、首包后不重试、语义错误不重试。
- SSE 未完成行缓冲上限缺省 16 MB（`max_sse_buffer`），超出返回
  `{invalid_response, {sse_buffer_overflow, Size}}`。

批次 B 本地验证：application modules 一致，`rebar3 xref` 0 warning，`rebar3 dialyzer`
0 warning，`rebar3 eunit` 925 tests / 0 failures。新增 / 改写用例在旧 HEAD 上 23 个失败、
2 个超时取消。

## 批次 C：HITL 与子 agent

- [x] C1 `pause_take/2` 回调（ets / dets 实现）；resume 先 take，失败存回。
- [x] C2 并发 resume 同一会话：被批准工具只执行一次。
- [x] C3 子 agent：manager monitor 调用方；`spawn_subagent` 缺省 TTL；管理工具校验归属。
- [x] C4 event_counter 每次 run / resume 新建。
- [x] C5 `check_serializable` 遍历 term；`pause_exists` 回调；ets 暂停存储 prune；timeline 防环。

实现要点：

- `pause_take/2`、`pause_exists/2` 是 behaviour 的**可选**回调（ETS / DETS 已实现）；第三方
  后端未实现时退化为 load + clear / load，行为照旧但 take 不原子。
- resume 顺序：先校验输入（不合法不认领）→ 认领快照（拿不到返回 `{error, not_interrupted}`）
  → 续跑；续跑返回 `{error, _}` 或抛异常时把快照存回。权衡：若出错发生在被批准的工具执行
  之后，再次 resume 会再执行一次该工具（与调用方手里仍带中断态的 agent 行为一致），需要
  恰好一次语义的工具应自行幂等。
- 中断时的落库挪到本 run 的事件（approval_requested / run_finished / turn_finished）发完
  之后、`on_interrupt` 回调之前：快照里的事件序号是最终值；回调里通知人审批时快照已在库。
- 快照新增 `run_id` / `event_sequence`，跨进程恢复后续跑的事件沿用 run_id、序号接着编。
- 子 agent：spec 新增 `link_to` / `ttl`；管理器 trap_exit 并与 worker link；`await/2`
  monitor 管理器；新增 `result/2`、`kill/2`、`restart/2`（owner 校验）。管理工具缺省
  `result_ttl` 1 小时。
- timeline：fork 的目标若有血缘记录、或是源本身 / 源的祖先，一律 `target_exists`；
  ancestry 带 visited，老数据里已成环也只截断不死循环。

批次 C 本地验证：application modules 一致，`rebar3 xref` 0 warning，`rebar3 dialyzer`
0 warning，`rebar3 eunit` 941 tests / 0 failures。新增用例依赖新 API（`pause_take`、
`result/2` 等），无法在旧 HEAD 上原样运行做对照。

## 批次 D：性能

- [x] D1 并发路径 tool worker 内联执行 handler。
- [x] D2 telemetry 配置缓存到 `persistent_term`，无 handler 时快速返回。
- [x] D3 ETS 记忆后端 `ordered_set` + 调用方直读 + 窗口 / 上限；DETS 按 seq lookup；
      `memory_filter` 成功后才写入。
- [x] D4 SSE 增量找换行；`tool_loop` 逆序累积消息。
- [x] D5 `ensure_all_started(gun)` 只做一次。
- [x] D6 新基准场景：预填 1000 条历史、IO 型工具并发 vs 串行、建连阻塞下的池获取；
      `benchmarks/BASELINE.md` 新增第二轮对比。

实现要点：

- D1：并发 tool worker 调 `beamai_tool:mark_isolated_worker/0`，之后本进程里**没声明
  timeout** 的 handler 直接内联执行；声明了 timeout 的仍起子进程强制超时。handler 运行
  期间标记清掉，嵌套 invoke 照常起子进程。串行路径不变（batch worker 不是单工具故障
  单元）。
- D2：`beamai_telemetry:dispatch` 只读一次配置，没有 handler 时直接返回、不构建事件。
  没有用 persistent_term 缓存——那样运行期 `application:set_env` 会读到旧值；现在的
  写法零语义变化。
- D3：ETS 记忆改 `ordered_set` 逐条存 `{{ConvId, Seq}, Msg}`，读在调用方 `ets:select`，
  新增 `max_messages`（裁剪后连带删掉开头孤立的 tool 结果）；DETS 读 / 清按序号逐个
  lookup / delete；`memory_filter` 改成 LLM 成功后才把 delta 与回复一起写入。
- D4：SSE 新块不含换行时直接接到缓冲，不重新切分。**没改** tool_loop 的
  `Messages ++ [Msg]`：每轮本来就要把整段 messages 编码发给 LLM（O(n)），追加的 O(n)
  相比之下可以忽略，改成逆序累积要动循环 filter 的 step 契约，不值得。
- D5：gun 已启动（`whereis(gun_sup)`）就不再走 `application:ensure_all_started`。
- D6：新增 5 个场景，对比结果见 `benchmarks/BASELINE.md`「第二轮」一节。

批次 D 本地验证：application modules 一致，`rebar3 xref` 0 warning，`rebar3 dialyzer`
0 warning，`rebar3 eunit` 948 tests / 0 failures。同机交替 5 轮：工具路径 p50 中位数
−3%～−14%（批次 A 的回退已收回），memory_history_1000（2000 轮）−22%，并发读 −12%；
缺省 1000 轮的 memory_history_1000 新实现略慢（见 BASELINE 说明）。
