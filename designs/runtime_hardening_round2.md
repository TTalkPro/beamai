# BeamAI 运行时加固第二轮

> 任务清单：[`tasks/runtime_hardening_round2.md`](../tasks/runtime_hardening_round2.md)
> 创建日期：2026-12-03
> 前序：[`project_optimization_roadmap.md`](project_optimization_roadmap.md)（Phase 0–5，工程质量 / 安全默认值 / 可观测性 / 契约测试 / 基准）

## 1. 背景

第一轮路线图把工程门槛立起来了。第二轮分三路读了 core / llm / agent 的源码，剩下的问题不在
"有没有"，而在**出了岔子之后的收尾**：

- 进程被杀之后，它下面的进程还活着（工具副作用照样执行）；
- 连接池的借用方死了、请求超时了，连接的去向不对；
- 流式请求出错时，错误被吞掉或分错类；
- HITL resume 不是原子的。

这些问题的共同点：**正常路径都对，测试也都绿，只有在超时、崩溃、并发时才露出来**。所以每一批都
必须带上"让它出错"的测试，而不是只测正常路径。

## 2. 目标与非目标

目标：

1. 超时 / kill 之后不留下活着的工具进程（批次 A）。
2. HTTP 连接池不被单个慢连接或死掉的借用方拖垮（批次 A）。
3. 流式请求的错误能被正确分类、可重试的能重试（批次 B）。
4. HITL resume 原子、子 agent 生命周期跟调用方绑定（批次 C）。
5. 修掉有明确机制的性能热点，并让基准能量到它们（批次 D）。

非目标：

- 不改 ChatClient / Filter / ToolCallingManager 的公共语义。
- 不引入新的外部依赖（gun 的上游问题按惯例不 fork）。
- 不做 HTTP/2 多路复用（连接仍独占借出，记为后续）。

## 3. 批次 A：资源生命周期

### 3.1 工具进程树：被杀时整棵树一起走

**现状**。工具执行的进程树：

```
调用方（agent 进程）
 └─ batch worker            spawn_monitor   beamai_tool_batch_worker:execute_isolated
     ├─ [并发] tool worker   spawn_monitor   beamai_agent_utils:execute_concurrent
     │   └─ [timeout_filter] spawn_monitor   beamai_filters:timeout_filter
     │       └─ handler 子进程 spawn_monitor beamai_tool:call_handler
     └─ [串行] handler 子进程 ...
```

每一层都只 monitor 不 link，所以上层被 `exit(Pid, kill)`（batch_timeout、tool_gather_timeout、
timeout_filter 到点）时，下层不受影响，工具照跑。实测：`batch_timeout => 200` 调一个卡死的工具
10 次，进程多了 10 个。

**为什么不能直接改成 link**。link 是双向的：

- 下层不正常退出会把上层带走。handler 子进程跑的是**不受信的工具代码**，工具自己 `spawn_link`
  的进程崩了会把 handler 子进程带走（`call_handler` 的注释明确承诺：这种情况只算该工具的 error）。
  直接 link 会把这个故障放大成整批失败，甚至带崩 agent 进程。
- 若让上层 `trap_exit` 来挡，上层自己被 link 的父进程带走时也只会收到消息而不会死，向下传播又断了。

**方案：等待期间临时 trap_exit，并模拟原本的退出语义**。新模块 `beamai_proc`（beamai_core）
提供一组小原语，所有"起子进程 → 等结果 → 可能 kill"的地方都用它：

1. 子进程用 `spawn_opt(Fun, [link, monitor])` 起。
2. 等待期间调用方 `process_flag(trap_exit, true)`，记下原值 `Prev`。
3. 等待循环里：
   - `{'EXIT', Child, _}`（自己的子进程）：忽略，结果走 `'DOWN'`，故障单元仍是该子进程。
   - `{'EXIT', Other, Reason}` 且 `Prev =:= false`：这是"原本会让我死"的信号，照原语义处理——
     `normal` 忽略；否则先 kill 全部在途子进程，再 `exit(Reason)`。
   - `Prev =:= true`（调用方本来就 trap，例如 gen_server）：不匹配外来 `'EXIT'`，留给调用方自己处理。
4. 结束时：对每个子进程 `unlink` 并清掉信箱里它的 `'EXIT'`，恢复 `Prev`。
5. 主动 kill 子进程一律先 `unlink` 再 `exit(Pid, kill)`，否则 `killed` 会沿 link 反打回自己。

效果：

| 场景 | 现在 | 改后 |
|---|---|---|
| 上层被 kill | 下层存活 | `killed` 沿 link 传下去；处于等待窗口的中间层收到外来 `'EXIT'`，先 kill 自己的子进程再退出 |
| 工具代码 spawn_link 的进程崩溃 | 只算该工具 error | 不变（自己子进程的 `'EXIT'` 被忽略，走 `'DOWN'`） |
| 调用方本来就 trap_exit | — | 外来 `'EXIT'` 不被吞，原样留在信箱 |
| 调用方被宿主 kill（agent 进程被杀） | batch worker 跑到底 | batch worker 随之退出 |

接入点：`beamai_tool:call_handler/4`、`beamai_filters:timeout_filter/1`、
`beamai_agent_utils:execute_concurrent/5`（含 `kill_pending`）、`beamai_tool_batch_worker:await_batch`。

开销：每次等待多两次 `process_flag` 和若干次 `unlink`，都是本地 BIF，相对 spawn 可忽略。批次 D 再
去掉并发路径上多余的那一层 spawn。

已知边界：工具代码自己 `trap_exit` 的话，`killed` 对它无效——这是工具自己的选择，文档写明。

### 3.2 连接池：建连不阻塞池进程

**现状**。`beamai_http_pool:gun_open_and_await/6` 在 `handle_call` 里 `gun:await_up(ConnPid, 30000)`。
慢 TLS 或黑洞主机让整个池（包括复用空闲连接、访问其他主机的请求）最长卡 30 s。

**方案**。建连改成异步：

1. `gun:open` 本身不阻塞。拿到 `ConnPid` 后立刻登记到 `conn_info`，状态 `connecting`，记下等待者
   `From`，并占用该主机的连接名额；`handle_call` 返回 `noreply`。
2. 设定时器 `{connect_timeout, ConnPid}`（时长 = `connect_timeout`）。
3. `gun_up`（gun 发给 owner，即池进程）：状态改 `up`，`gen_server:reply(From, {ok, ConnPid})`，
   连接进入 in_use，归属等待者。
4. 定时器到点仍是 `connecting`，或连接进程 `'DOWN'`：关闭连接、释放名额、回复
   `{error, {connection_failed, Reason}}`。
5. 等待者在建连期间死掉（见 3.3 的 monitor）：连接建好后直接放进空闲池，不浪费。

### 3.3 连接池：借用方死了要收回连接

**现状**。池不监控借用方。调用方崩溃或被 kill（批次 A 的工具 kill 正是这种情况）时连接永远留在
`in_use`，计入名额且不会被空闲清理回收，最终该主机一直 `pool_exhausted`。

**方案**。借出（复用或新建）时 `erlang:monitor(process, CallerPid)`，`in_use` 由 `#{Pid => true}`
改为 `#{Pid => {Caller, MRef}}`，另存 `#{MRef => ConnPid}` 反查。借用方 `'DOWN'` 时**关闭**该连接
（它可能停在半截响应上，不能再给别人用）。归还时 `demonitor`。

`'DOWN'` 处理按 `MRef` 先查借用方表，查不到才当作连接进程退出。

### 3.4 适配器：不把还在忙的连接还回池

**现状**。gun 2.7 的 `gun:cancel/2` 只把流标成不再关心（`gun_http:cancel/5`），HTTP/1.1 连接要等
响应收完才空出来。但适配器在下面几种情况都调 `return_connection`：

- 超时（`after Timeout` 分支）；
- 流式 Handler 返回 `{done, _}` 提前结束；
- 收到 `gun_error`；
- 非 2xx 且 `nofin`、没读正文就返回（流式路径）；
- 读错误正文时超时。

下一个借到它的请求排在旧响应后面，接着也超时；迟到的 `gun_data` 堆进原调用方信箱。

**方案**。接收循环返回 `{Disposition, Result}`，`Disposition` 为 `reuse | discard`。只有"响应已
完整读完（收到 `fin`）"才 `reuse`；其余一律 `connection_failed`（关闭连接），并 `gun:flush(StreamRef)`
清掉信箱里的残留。Handler 抛异常时用 `try ... catch` 同样丢弃连接后重新抛出。

公共函数 `await_response/3` 的返回形状不变（内部剥掉 Disposition）。

### 3.5 非法 URL 不让池崩溃

`parse_url/1` 在 `handle_call` 里 `throw`，gen_server 把 throw 的值当返回值，`bad_return_value`
崩溃重启，所有连接（owner 是池）一起断。改为在 `do_get_connection` 里捕获，返回
`{error, {invalid_url, Url}}`，`failure_class` 增加 `invalid_url`。

顺带修归还逻辑的两个小错：归还时更新 `last_used`（否则跑满 60 s 的流一还回来就被清理）；不在
`in_use` 里的连接重复归还直接忽略（否则同一 pid 会在空闲列表里出现两次）。

### 3.6 测试

| 测试 | 断言 |
|---|---|
| batch_timeout 杀卡死工具 | 超时后工具进程已退出，`processes()` 不增长 |
| tool_gather_timeout 杀卡死工具 | 同上（并发路径） |
| timeout_filter 到点 | handler 子进程已退出 |
| 工具代码 spawn_link 的进程崩溃 | 仍只算该工具 error，同批其他工具结果不受影响 |
| 调用方本来 trap_exit | 外来 `'EXIT'` 仍在信箱；调用结束后 trap 标志恢复 |
| 调用方被 kill | 正在执行的工具进程随之退出 |
| 黑洞主机建连 | 建连期间对另一主机的请求不被阻塞 |
| 借用方被 kill | 连接被关闭、名额释放 |
| 超时后的连接 | 被关闭而不是还回空闲池 |
| 非法 URL | 返回 `{error, {invalid_url, _}}`，池进程 pid 不变 |
| 重复归还 | 空闲列表里不出现重复 pid |

全部用本地 `gen_tcp` 监听做假服务器，不访问外网。

## 4. 批次 B：流式错误路径

1. **SSE 行解析**：`beamai_llm_http_client:parse_sse_lines` 只认 `data: `（带空格）。改成匹配
   `data:` 再去掉一个可选前导空格，去掉行尾 `\r`。`beamai_sse` 同时接受 `\r\n\r\n` 分隔，缓冲区
   设上限。契约测试补"冒号后无空格""CRLF"两种真实格式。
2. **流式 HTTP 错误**：gun 适配器在非 2xx 时把正文读到 `fin`（限长）再返回
   `{http_error, Status, Body, Headers}`，和同步路径同形；超时包成 `{request_failed, timeout}`。
   `beamai_llm_error` 据此正确分类 401 / 429 / 5xx 并解析 Retry-After。
3. **截断流**：缺 `finish_reason` 不再补 `"stop"`，标为 incomplete（照 Responses 路径的做法）；
   流中途的 `error` 事件记下来，finalize 时返回 `{error, {api_error, _}}`。
4. **stream_chat 首包前重试**：第一个事件交给回调之前出错可以重试，之后不重试。
5. **流式 idle 超时与总时限分开**：`after Timeout` 是两条消息之间的空闲超时，补一个总时限；
   接上已声明但没用的 `stream_timeout`。

## 5. 批次 C：HITL 与子 agent

1. **pause_take**：`beamai_pause_store` 加可选回调 `pause_take/2`（原子取出并删除；ets 用
   `ets:take`，dets 在 server 内串行化）。resume 先 take，LLM 报错则把快照存回去。并发 resume
   第二个拿不到快照，返回 `{error, no_pending_interrupt}`。
2. **子 agent 生命周期**：manager monitor 调用方 pid，`'DOWN'` 时 kill 对应子 agent；
   `spawn_subagent` 条目缺省 TTL；`subagent_result` / `kill_subagent` / `restart_subagent`
   校验 `conversation_id` 归属。
3. **event_counter**：每次 run / resume 新建计数器，不再挂在可被共享的 agent 状态上。
4. **小修**：`check_serializable` 改为遍历 term 查 fun / pid / ref / port；加 `pause_exists`
   回调避免每次 run 读整份快照；ets 暂停存储补 prune；timeline ancestry 加 visited 防环。

## 6. 批次 D：性能

1. 并发路径的 tool worker 内联执行 handler（worker 本身可被 kill），每个工具少一次 spawn；超时由
   `collect_tools` 按每个 worker 的截止时间处理。
2. telemetry 配置缓存到 `persistent_term`，没有 handler 时直接返回。
3. ETS 记忆后端改 `ordered_set`，键 `{ConvId, Seq}`，读在调用方直接 `ets:select`；加窗口 / 上限
   选项。DETS 后端按 seq 逐个 lookup，不再全表 match。`memory_filter` 在 LLM 成功后才写入。
4. SSE 缓冲只在新 chunk 里找换行；`tool_loop` 消息改为逆序累积。
5. `ensure_all_started(gun)` 只在应用启动时做一次。
6. 基准补场景：预填 1000 条历史的记忆读写；sleep 10 ms 的 IO 型工具（并发 vs 串行）；建连阻塞下的
   池获取。数据写进 `benchmarks/BASELINE.md` 的新一节，与第一轮基线对比。

## 7. 风险

| 风险 | 缓解 |
|---|---|
| 临时 trap_exit 改变调用方语义 | 只在等待窗口内开启，按 `Prev` 原样模拟；专门测"调用方本来 trap"的情况 |
| 异步建连引入新的状态机分支 | 每个分支（up / 超时 / DOWN / 等待者死）各一个测试 |
| 适配器丢弃连接增多，建连次数上升 | 只丢"没读完的"连接；正常完成的照旧复用 |
| 批次 B 改变流式错误的形状 | 归一到同步路径已有的形状，上层错误分类本就认它 |
