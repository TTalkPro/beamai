%%%-------------------------------------------------------------------
%%% @doc 子进程生命周期原语：被杀时整棵进程树一起走
%%%
%%% 工具执行是一棵进程树（batch worker → tool worker → timeout_filter 子进程
%%% → handler 子进程）。只 monitor 不 link 时，上层被 `exit(Pid, kill)'，下层
%%% 照跑，工具副作用照样发生。直接 link 又不行：link 是双向的，不受信的工具
%%% 代码崩溃会反向带走上层（原本承诺只算该工具的 error）。
%%%
%%% 本模块的做法：**等待期间临时 trap_exit，并模拟原本的退出语义**。
%%%
%%% <ol>
%%% <li>子进程以 link + monitor 起（{@link spawn_child/1}）。</li>
%%% <li>等待前 {@link trap_enter/0} 打开 trap_exit，记下原值 `Prev'。</li>
%%% <li>等待循环里：自己子进程的 `{'EXIT', Child, _}' 不匹配（结果走
%%%     `'DOWN''，故障单元仍是该子进程）；外来的 `{'EXIT', From, Reason}'
%%%     仅当 `Prev =:= false' 时匹配并交给 {@link foreign_exit/2}——`normal'
%%%     忽略，否则 kill 全部在途子进程后以 Reason 退出，与不 trap 时等价。
%%%     `Prev =:= true'（调用方本来就 trap，如 gen_server）时外来 `'EXIT''
%%%     原样留在信箱给调用方。</li>
%%% <li>结束时 {@link trap_leave/2}：unlink 每个子进程、清掉它的 `'EXIT''、
%%%     恢复 `Prev'。</li>
%%% <li>主动 kill 一律走 {@link kill_child/1}：先 unlink 再 kill，否则
%%%     `killed' 会沿 link 反打回自己。</li>
%%% </ol>
%%%
%%% 单子进程的"起一个、等一个、到点 kill"用 {@link call/2}；多个子进程的
%%% 场景（并发工具收集）直接组合上面几个原语。
%%%
%%% 边界：子进程里的代码若自己 trap_exit，`killed' 对它无效——那是它自己的
%%% 选择。
%%% @end
%%%-------------------------------------------------------------------
-module(beamai_proc).

-export([call/2, trap_enter/0, trap_leave/2, spawn_child/1, kill_child/1,
         foreign_exit/2]).

%% @doc 在 link + monitor 的子进程里执行 Fun，最多等 Timeout 毫秒
%%
%% - `{ok, Result}'：Fun 正常返回
%% - `{down, Reason}'：子进程不正常退出（Fun 内部的异常应由 Fun 自己 catch；
%%   走到这里的是逃出 try/catch 的退出信号，如 Fun 里 spawn_link 的进程崩溃）
%% - `timeout'：到点，子进程已被 kill
%%
%% 调用方若在等待期间被 link 的进程以非 normal 原因带走，子进程会先被 kill。
-spec call(fun(() -> term()), timeout()) ->
    {ok, term()} | {down, term()} | timeout.
call(Fun, Timeout) ->
    Parent = self(),
    Tag = make_ref(),
    Prev = trap_enter(),
    {Pid, MRef} = spawn_child(fun() -> Parent ! {Tag, Fun()} end),
    Result = await_one(Tag, Pid, MRef, Prev, deadline(Timeout)),
    trap_leave(Prev, [Pid]),
    Result.

%% @doc 打开 trap_exit，返回原值（交给 {@link trap_leave/2} 恢复）
-spec trap_enter() -> boolean().
trap_enter() ->
    process_flag(trap_exit, true).

%% @doc unlink 子进程、清掉它们留在信箱里的 `'EXIT''，恢复 trap_exit 原值
%%
%% `unlink/1' 返回后保证该 link 不会再投递 `'EXIT''，所以清一次就干净。
-spec trap_leave(boolean(), [pid()]) -> ok.
trap_leave(Prev, Pids) ->
    lists:foreach(fun(Pid) -> unlink(Pid), flush_exit(Pid) end, Pids),
    _ = process_flag(trap_exit, Prev),
    ok.

%% @doc 以 link + monitor 起子进程（须在 {@link trap_enter/0} 之后调用）
-spec spawn_child(fun(() -> term())) -> {pid(), reference()}.
spawn_child(Fun) ->
    spawn_opt(Fun, [link, monitor]).

%% @doc 先 unlink 再 kill，避免 `killed' 沿 link 打回调用方
-spec kill_child(pid()) -> ok.
kill_child(Pid) ->
    unlink(Pid),
    exit(Pid, kill),
    flush_exit(Pid),
    ok.

%% @doc 处理外来 `'EXIT''（仅在 trap_enter 前 trap_exit 为 false 时调用）
%%
%% 模拟不 trap 时的语义：`normal' 不影响本进程，返回 `continue'；其它原因
%% 先 kill Children，再以该原因终止本进程（用退出信号而不是 `exit/1' 异常，
%% 保证上层的 try/catch 拦不住——原本这就是拦不住的）。
-spec foreign_exit(term(), [pid()]) -> continue.
foreign_exit(normal, _Children) ->
    continue;
foreign_exit(Reason, Children) ->
    lists:foreach(fun kill_child/1, Children),
    _ = process_flag(trap_exit, false),
    exit(self(), Reason),
    %% 退出信号是异步投递的；在它生效前不要继续执行调用方代码
    receive after infinity -> continue end.

%%====================================================================
%% 内部函数
%%====================================================================

await_one(Tag, Pid, MRef, Prev, Deadline) ->
    receive
        {Tag, Result} ->
            erlang:demonitor(MRef, [flush]),
            {ok, Result};
        {'DOWN', MRef, process, Pid, Reason} ->
            {down, Reason};
        {'EXIT', From, Reason} when Prev =:= false, From =/= Pid ->
            continue = foreign_exit(Reason, [Pid]),
            await_one(Tag, Pid, MRef, Prev, Deadline)
    after remaining(Deadline) ->
        erlang:demonitor(MRef, [flush]),
        kill_child(Pid),
        %% 丢弃子进程死前可能已发出的迟到回复（Tag 唯一，不误伤）
        receive {Tag, _} -> ok after 0 -> ok end,
        timeout
    end.

flush_exit(Pid) ->
    receive {'EXIT', Pid, _} -> ok after 0 -> ok end.

deadline(infinity) -> infinity;
deadline(Timeout) -> erlang:monotonic_time(millisecond) + Timeout.

remaining(infinity) -> infinity;
remaining(Deadline) -> max(0, Deadline - erlang:monotonic_time(millisecond)).
