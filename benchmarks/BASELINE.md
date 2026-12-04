# BeamAI Performance Baseline

这是批次 S 落地后的首份本地基线，用于同一台机器上的前后对比；不同机器或
container CPU / scheduler 限制下的数值不可直接比较。

- 采集时间：`2026-10-15T03:52:52Z`
- OTP：`28`
- Logical processors：`8`
- CPU topology：1 processor / 8 logical cores
- Erlang schedulers：configured `128` / online `8`
- Parameters：`iterations=1000`, `warmup=10`

采集命令：

```bash
erl -pa _build/default/lib/*/ebin -noshell \
  -eval 'beamai_benchmark:run(), halt(0).'
```

| Scenario | Iterations | p50 us | p95 us | Max us | Mean us |
|---|---:|---:|---:|---:|---:|
| agent_event_fanout_4 | 1000 | 4.00 | 4.00 | 424.00 | 5.30 |
| filter_chain_0 | 1000 | 4.00 | 4.00 | 1162.00 | 6.56 |
| filter_chain_1 | 1000 | 4.00 | 4.00 | 33.00 | 4.12 |
| filter_chain_16 | 1000 | 5.00 | 9.00 | 60.00 | 5.48 |
| filter_chain_4 | 1000 | 4.00 | 5.00 | 69.00 | 4.40 |
| http_pool_acquire_release | 1000 | 30.00 | 33.00 | 171.00 | 30.80 |
| memory_history_append_read | 1000 | 26.00 | 31.00 | 1329.00 | 29.69 |
| noop | 1000 | 4.00 | 4.00 | 65.00 | 4.24 |
| provider_openai_encode_decode | 1000 | 6.00 | 10.00 | 131.00 | 6.64 |
| tool_dispatch_1 | 1000 | 47.00 | 54.00 | 152.00 | 49.34 |
| tool_dispatch_256 | 1000 | 7824.00 | 8885.00 | 16705.00 | 8023.29 |
| tool_dispatch_64 | 1000 | 1910.00 | 2121.00 | 4141.00 | 1938.73 |
| tool_dispatch_8 | 1000 | 247.00 | 320.00 | 806.00 | 259.15 |
| tool_manager_concurrent_16 | 1000 | 392.00 | 511.00 | 817.00 | 406.31 |
| tool_manager_sequential_16 | 1000 | 480.00 | 582.00 | 814.00 | 496.95 |

后续影响这些热点路径的行为变更，应在 PR 描述中给出受影响场景的 p50 /
p95 / max 对比；仅更新文档、测试或非热点实现时可说明无需重新采集。

## 第二轮：运行时加固（2026-12-04）

见 [`designs/runtime_hardening_round2.md`](../designs/runtime_hardening_round2.md)。
这台机器（.13，共享机）当前的绝对数值与上面 2026-10-15 那份不可比（`noop` 从
4 µs 变成 0 µs），所以本节只做**同机、同时段**的前后对比：旧 = `4d6181c`（第二轮之前），
新 = 批次 A–D 全部落地后。旧代码放在临时 worktree 里编译，把新的 `beamai_benchmark`
模块拷进去（只用公共 API），二者交替各跑 5 轮，每轮每场景 2000 次迭代，取每轮
p50 的中位数。

| Scenario | 旧 p50 中位数 µs | 新 p50 中位数 µs | 变化 |
|---|---:|---:|---:|
| tool_dispatch_64（串行路径） | 319 | 282 | −12% |
| tool_dispatch_parallel_64（并发路径） | 387 | 375 | −3% |
| tool_manager_concurrent_16 | 97 | 83 | −14% |
| tool_manager_sequential_16 | 75 | 70 | −7% |
| memory_history_1000（2000 轮，历史 1000→3000 条） | 227 | 176 | −22% |
| 8 进程并发读 1000 条历史 ×300 次（墙钟 ms） | 151 | 133 | −12% |

说明：

- 批次 A 给每次工具等待加了 trap_exit / unlink，工具路径 p50 一度 +9–12%；批次 D 的
  telemetry 快路径（无 handler 不构建事件）与并发 worker 内联 handler 把它收回并略有
  盈余。
- `memory_history_1000` 用缺省 1000 次迭代（历史 1000→2000 条）跑时，新实现 p50 反而
  略慢（117 → 131–138 µs）：逐条存储后读要 `ets:select` 逐行走 match spec，比把一整个
  list 拷出来慢；好处在追加不再随历史线性变慢、读不经 gen_server 可并发。历史更长或
  并发读时新实现占优，单进程中等长度历史时互有胜负。
- IO 型场景（16 个各睡 5 ms 的工具）：并发 ~6.0 ms、串行 ~96 ms，新旧相同——本轮没改
  并发调度本身，这两个场景是为了让以后的改动能量到并发收益。
- `http_pool_acquire_during_slow_connect`（同池另一主机 TLS 握手永不完成时的获取/归还）
  只在新代码上跑：p50 9 µs、max 120 µs。旧代码建连在池进程里同步等待，此场景每次都会
  卡到 `connect_timeout`，没法跑完。

单轮完整输出（`beamai_benchmark:run()`，新代码，2026-12-04）：

| Scenario | Iterations | p50 us | p95 us | Max us | Mean us |
|---|---:|---:|---:|---:|---:|
| agent_event_fanout_4 | 1000 | 0.00 | 0.00 | 65.00 | 0.14 |
| filter_chain_0 | 1000 | 0.00 | 0.00 | 208.00 | 0.32 |
| filter_chain_1 | 1000 | 0.00 | 0.00 | 6.00 | 0.02 |
| filter_chain_16 | 1000 | 1.00 | 3.00 | 16.00 | 1.21 |
| filter_chain_4 | 1000 | 0.00 | 0.00 | 7.00 | 0.02 |
| http_pool_acquire_during_slow_connect | 200 | 9.00 | 33.00 | 120.00 | 11.89 |
| http_pool_acquire_release | 1000 | 4.00 | 5.00 | 18.00 | 3.85 |
| memory_history_1000 | 1000 | 131.00 | 255.00 | 420.00 | 145.35 |
| memory_history_append_read | 1000 | 4.00 | 6.00 | 53.00 | 4.25 |
| noop | 1000 | 0.00 | 0.00 | 0.00 | 0.00 |
| provider_openai_encode_decode | 1000 | 0.00 | 1.00 | 122.00 | 0.29 |
| tool_dispatch_1 | 1000 | 10.00 | 19.00 | 94.00 | 11.92 |
| tool_dispatch_256 | 1000 | 1186.00 | 2094.00 | 5054.00 | 1299.89 |
| tool_dispatch_64 | 1000 | 264.00 | 396.00 | 1384.00 | 289.56 |
| tool_dispatch_8 | 1000 | 37.00 | 66.00 | 179.00 | 41.48 |
| tool_dispatch_parallel_64 | 1000 | 376.00 | 714.00 | 1929.00 | 425.79 |
| tool_manager_concurrent_16 | 1000 | 85.00 | 177.00 | 372.00 | 101.65 |
| tool_manager_io_concurrent_16 | 20 | 5990.00 | 6050.00 | 6065.00 | 5995.40 |
| tool_manager_io_sequential_16 | 20 | 95981.00 | 96096.00 | 96106.00 | 95995.55 |
| tool_manager_sequential_16 | 1000 | 72.00 | 193.00 | 752.00 | 94.08 |
