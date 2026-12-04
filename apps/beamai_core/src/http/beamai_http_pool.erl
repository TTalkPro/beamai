%%%-------------------------------------------------------------------
%%% @doc HTTP 连接池管理器
%%%
%%% 为 Gun HTTP 客户端提供连接池管理，支持：
%%% - 连接复用
%%% - 自动重连
%%% - 空闲连接清理
%%% - 按主机分组管理
%%%
%%% 本模块是"池实例"的实现：beamai_core_sup 按用途启动三个实例
%%% （http_pool_short / http_pool_stream / http_pool_longpoll），
%%% 分别承载短请求、SSE 流式、异步长轮询三类流量，互不争用连接预算。
%%%
%%% == 使用示例 ==
%%%
%%% ```erlang
%%% %% 获取连接（第一个参数是池名）
%%% {ok, ConnPid} = beamai_http_pool:get_connection(http_pool_short,
%%%                                                 "https://api.example.com").
%%%
%%% %% 归还连接
%%% beamai_http_pool:return_connection(http_pool_short, ConnPid).
%%%
%%% %% 标记连接失败（不再复用）
%%% beamai_http_pool:connection_failed(http_pool_short, ConnPid).
%%% ```
%%%
%%% == 配置 ==
%%%
%%% 池配置由 beamai_core_sup 解析后经 start_link/2 传入，
%%% 本模块不读 app env（这是按池差异化配置的关键）。
%%% 用户侧配置入口见 beamai_core_sup（遗留 http_pool 键仍兼容）：
%%%
%%% ```erlang
%%% application:set_env(beamai_core, http_pool, #{
%%%     max_connections_per_host => 10,
%%%     connect_timeout => 5000,       %% 旧键名 connection_timeout 仍兼容（优先生效）
%%%     idle_timeout => 60000,
%%%     protocols => [http]            %% 可配 [http2, http] 启用 HTTP/2（先验证，见下）
%%% }).
%%% ```
%%%
%%% 注意：Gun 2.1 的 TCP 连接路径对 protocols 做单元素匹配
%%% （`[Protocol] = maps:get(protocols, Opts, [http])`），
%%% 配置 [http2, http] 在纯 TCP（http://）下会 badmatch 崩掉连接，
%%% TLS（https://）路径正常。默认 [http] 保证两种 scheme 均可用。
%%%
%%% @end
%%%-------------------------------------------------------------------
-module(beamai_http_pool).

-behaviour(gen_server).

%% API（全部以池名为第一个参数）
-export([start_link/2]).
-export([get_connection/2, get_connection/3]).
-export([return_connection/2]).
-export([connection_failed/2]).
-export([close_all/1]).
-export([stats/1]).

%% gen_server 回调
-export([init/1, handle_call/3, handle_cast/2, handle_info/2, terminate/2]).

-ifdef(TEST).
-export([merge_config/1, validate_protocols/1, validate_tls_insecure/1,
         get_tls_opts/1]).
-endif.

%%====================================================================
%% 类型定义
%%====================================================================

-record(state, {
    %% 池注册名（http_pool_short 等）
    name :: atom(),
    %% 连接池: #{HostKey => [ConnPid]}
    pools = #{} :: #{binary() => [pid()]},
    %% 连接信息: #{ConnPid => #{host, created_at, last_used}}
    conn_info = #{} :: #{pid() => map()},
    %% 正在使用的连接：#{ConnPid => {借用方 pid, 借用方 monitor ref}}
    in_use = #{} :: #{pid() => {pid(), reference()} | true},
    %% 配置
    config :: map(),
    %% 借用方 monitor 反查：#{MRef => ConnPid}（借用方 'DOWN' 时据此收回连接）
    borrowers = #{} :: #{reference() => pid()},
    %% 建连中的连接：#{ConnPid => #{from, caller, caller_mref, timer}}
    %% gun:open 不阻塞；池进程不 await_up，等 gun_up 消息再回复等待者。
    %% 等待者在建连期间死掉时 from 置 undefined，建好后直接放进空闲池。
    connecting = #{} :: #{pid() => map()}
}).

-type pool_name() :: http_pool_short | http_pool_stream | http_pool_longpoll.

-type pool_config() :: #{
    max_connections_per_host => pos_integer(),
    connect_timeout => pos_integer(),      %% ms，对应 gun:open 的 connect_timeout
    connection_timeout => pos_integer(),   %% 已废弃：connect_timeout 的旧键名，仍兼容
    idle_timeout => pos_integer(),
    protocols => [http | http2],           %% 传给 gun:open 的 protocols
    tls_insecure => boolean()              %% 仅显式开启，用于受控开发/测试
}.

-export_type([pool_name/0, pool_config/0]).

%%====================================================================
%% 默认配置
%%====================================================================

-define(DEFAULT_MAX_CONNECTIONS, 10).
-define(DEFAULT_CONN_TIMEOUT, 30000).  %% 增加到 30 秒，适应慢速 TLS 握手
-define(DEFAULT_IDLE_TIMEOUT, 60000).
-define(CLEANUP_INTERVAL, 30000).

%%====================================================================
%% API
%%====================================================================

%% @doc 启动指定名字的连接池实例（由 beamai_core_sup 调用）
-spec start_link(pool_name(), pool_config()) -> {ok, pid()} | {error, term()}.
start_link(PoolName, Config) ->
    gen_server:start_link({local, PoolName}, ?MODULE, [PoolName, Config], []).

%% @doc 获取到指定 URL 的连接
-spec get_connection(pool_name(), binary() | string()) -> {ok, pid()} | {error, term()}.
get_connection(PoolName, Url) ->
    get_connection(PoolName, Url, #{}).

%% @doc 获取连接（带选项）
%% 池未启动时返回 {error, {pool_not_started, PoolName}}（不再 throw 跨进程边界）
-spec get_connection(pool_name(), binary() | string(), map()) -> {ok, pid()} | {error, term()}.
get_connection(PoolName, Url, Opts) ->
    StartedAt = erlang:monotonic_time(millisecond),
    case whereis(PoolName) of
        undefined ->
            {error, {pool_not_started, PoolName}};
        _ ->
            case gen_server:call(PoolName, {get_connection, Url, Opts}, infinity) of
                {ok, _ConnPid} = Ok ->
                    beamai_telemetry:dispatch(
                      debug, [beamai, http_pool, acquired],
                      #{wait_time_ms => elapsed_ms(StartedAt)},
                      pool_meta(PoolName)),
                    Ok;
                {error, Reason} = Error ->
                    case Reason of
                        pool_exhausted ->
                            beamai_telemetry:dispatch(
                              warning, [beamai, http_pool, wait_timeout],
                              #{reason_class => pool_exhausted,
                                wait_time_ms => elapsed_ms(StartedAt)},
                              pool_meta(PoolName));
                        _ ->
                            beamai_telemetry:dispatch(
                              warning, [beamai, http_pool, failed],
                              #{reason_class => failure_class(Reason),
                                wait_time_ms => elapsed_ms(StartedAt)},
                              pool_meta(PoolName))
                    end,
                    Error
            end
    end.

%% @doc 归还连接到池
-spec return_connection(pool_name(), pid()) -> ok.
return_connection(PoolName, ConnPid) ->
    gen_server:cast(PoolName, {return_connection, ConnPid}).

%% @doc 标记连接失败
-spec connection_failed(pool_name(), pid()) -> ok.
connection_failed(PoolName, ConnPid) ->
    gen_server:cast(PoolName, {connection_failed, ConnPid}).

%% @doc 关闭所有连接
-spec close_all(pool_name()) -> ok.
close_all(PoolName) ->
    gen_server:call(PoolName, close_all).

%% @doc 获取池统计信息
-spec stats(pool_name()) -> map().
stats(PoolName) ->
    gen_server:call(PoolName, stats).

%%====================================================================
%% gen_server 回调
%%====================================================================

init([PoolName, Config]) ->
    %% 合并默认配置
    FullConfig = merge_config(Config),

    %% 配置错误在启动时报出，而不是等到第一次建连
    ok = validate_protocols(maps:get(protocols, FullConfig)),
    ok = validate_tls_insecure(maps:get(tls_insecure, FullConfig)),

    %% 启动定时清理
    erlang:send_after(?CLEANUP_INTERVAL, self(), cleanup_idle),

    {ok, #state{name = PoolName, config = FullConfig}}.

handle_call({get_connection, Url, Opts}, From, State) ->
    CallStartedAt = erlang:monotonic_time(millisecond),
    case do_get_connection(Url, Opts, From, State) of
        {ok, ConnPid, NewState} ->
            %% 只有复用空闲连接会同步返回；新建连接走 {pending, _}
            dispatch_pool(debug, State, [beamai, http_pool, reused],
                          #{wait_time_ms => elapsed_ms(CallStartedAt)}, true),
            {reply, {ok, ConnPid}, NewState};
        {pending, NewState} ->
            %% 建连中：gun_up / 超时 / 'DOWN' 时再 gen_server:reply
            {noreply, NewState};
        {error, Reason} ->
            {reply, {error, Reason}, State}
    end;

handle_call(close_all, _From, State) ->
    do_close_all(State),
    {reply, ok, State#state{pools = #{}, conn_info = #{}, in_use = #{},
                            borrowers = #{}, connecting = #{}}};

handle_call(stats, _From, #state{name = Name, pools = Pools, conn_info = ConnInfo,
                                 in_use = InUse, connecting = Connecting,
                                 config = Config} = State) ->
    Stats = #{
        name => Name,
        pools => maps:map(fun(_, Conns) -> length(Conns) end, Pools),
        total_connections => maps:size(ConnInfo),
        in_use => maps:size(InUse),
        connecting => maps:size(Connecting),
        idle => maps:size(ConnInfo) - maps:size(InUse) - maps:size(Connecting),
        %% 回显生效配置，便于运维核对 sys.config 是否真正生效
        config => Config
    },
    {reply, Stats, State};

handle_call(_Request, _From, State) ->
    {reply, {error, unknown_request}, State}.

handle_cast({return_connection, ConnPid}, State) ->
    NewState = do_return_connection(ConnPid, State),
    {noreply, NewState};

handle_cast({connection_failed, ConnPid}, State) ->
    dispatch_pool(warning, State, [beamai, http_pool, failed],
                  #{reason_class => connection_failed,
                    connection_id => telemetry_id(ConnPid)}, known(ConnPid, State)),
    NewState = do_remove_connection(ConnPid, State),
    {noreply, NewState};

handle_cast(_Msg, State) ->
    {noreply, State}.

handle_info(cleanup_idle, State) ->
    NewState = do_cleanup_idle(State),
    erlang:send_after(?CLEANUP_INTERVAL, self(), cleanup_idle),
    {noreply, NewState};

handle_info({'DOWN', MRef, process, Pid, Reason},
            #state{borrowers = Borrowers, connecting = Connecting} = State) ->
    case maps:take(MRef, Borrowers) of
        {ConnPid, Rest} ->
            %% 借用方退出
            {noreply, borrower_down(ConnPid, State#state{borrowers = Rest})};
        error when is_map_key(Pid, Connecting) ->
            %% 建连期间连接进程退出（gun 重试用尽等）
            {noreply, fail_connecting(Pid, {down, Reason}, State)};
        error ->
            %% 连接进程退出，从池中移除
            {noreply, do_remove_connection(Pid, State)}
    end;

handle_info({gun_up, ConnPid, _Protocol}, State) ->
    %% Gun 连接就绪：若是建连中的连接，交给等待者
    {noreply, connection_up(ConnPid, State)};

handle_info({timeout, _TRef, {connect_timeout, ConnPid}},
            #state{connecting = Connecting} = State) ->
    case maps:is_key(ConnPid, Connecting) of
        true -> {noreply, fail_connecting(ConnPid, timeout, State)};
        false -> {noreply, State}
    end;

handle_info({gun_down, ConnPid, _Protocol, _Reason, _KilledStreams}, State) ->
    %% Gun 连接断开
    NewState = do_remove_connection(ConnPid, State),
    {noreply, NewState};

handle_info(_Info, State) ->
    {noreply, State}.

terminate(_Reason, State) ->
    do_close_all(State),
    ok.

%%====================================================================
%% 内部函数
%%====================================================================

%% @private 合并配置
%% 池实例不读 app env（env 解析在 beamai_core_sup，这是按池差异化配置的关键）；
%% 这里只做模块级默认值兜底 + 旧键名归一化。
%% 旧键名 connection_timeout 归一化为 connect_timeout（旧键优先，保证遗留配置行为不变）。
merge_config(Config) ->
    Defaults = #{
        max_connections_per_host => ?DEFAULT_MAX_CONNECTIONS,
        connect_timeout => ?DEFAULT_CONN_TIMEOUT,
        idle_timeout => ?DEFAULT_IDLE_TIMEOUT,
        %% Gun 2.1 的 TCP 连接路径做 [Protocol] = maps:get(protocols, Opts, [http]) 单元素匹配，
        %% 传 [http2, http] 会 {badmatch, [http2, http]} 崩掉所有 http:// 连接，
        %% 故默认 [http]（HTTP/1.1）；需要 HTTP/2 的部署显式配置 protocols => [http2, http]。
        protocols => [http],
        %% 生产默认失败关闭；tls_insecure 只能显式开启。
        tls_insecure => false
    },
    normalize_legacy_keys(maps:merge(Defaults, Config)).

%% @private 旧键名 connection_timeout -> connect_timeout（gun 选项名）
normalize_legacy_keys(#{connection_timeout := V} = Config) ->
    maps:remove(connection_timeout, Config#{connect_timeout => V});
normalize_legacy_keys(Config) ->
    Config.

%% @private 校验 protocols 配置，只接受 http / http2
validate_protocols([_ | _] = Protocols) ->
    lists:foreach(fun
        (http) -> ok;
        (http2) -> ok;
        (Other) -> error({invalid_protocol, Other})
    end, Protocols),
    ok;
validate_protocols(Other) ->
    error({invalid_protocols, Other}).

%% @private 校验 TLS insecure 开关
validate_tls_insecure(true) ->
    ok;
validate_tls_insecure(false) ->
    ok;
validate_tls_insecure(Other) ->
    error({invalid_tls_insecure, Other}).

%% @private 获取连接
%%
%% 非法 URL 必须在这里变成错误返回：handle_call 里 throw 会被 gen_server 当作
%% 回调返回值（bad_return_value），池进程崩溃重启、所有连接一起断。
do_get_connection(Url, Opts, From, State) ->
    UrlBin = beamai_utils:to_binary(Url),
    try parse_url(UrlBin) of
        {Host, Port, Transport} ->
            do_get_connection(Host, Port, Transport, Opts, From, State)
    catch
        throw:{invalid_url, _} = Invalid -> {error, Invalid};
        error:_ -> {error, {invalid_url, UrlBin}}
    end.

do_get_connection(Host, Port, Transport, _Opts, {Caller, _} = From,
                  #state{pools = Pools, conn_info = ConnInfo,
                         in_use = InUse, config = Config} = State) ->
    HostKey = make_host_key(Host, Port, Transport),

    %% 尝试从池中获取空闲连接
    case get_idle_connection(HostKey, Pools, InUse) of
        {ok, ConnPid, NewPools} ->
            %% 更新状态
            NewConnInfo = maps:update_with(ConnPid,
                fun(Info) -> Info#{last_used => erlang:system_time(millisecond)} end,
                ConnInfo),
            {ok, ConnPid, checkout(ConnPid, Caller,
                                   State#state{pools = NewPools,
                                               conn_info = NewConnInfo})};
        none ->
            %% 检查是否可以创建新连接
            MaxConns = maps:get(max_connections_per_host, Config),
            CurrentCount = count_host_connections(HostKey, ConnInfo),
            case CurrentCount < MaxConns of
                true ->
                    %% 创建新连接
                    create_new_connection(Host, Port, Transport, HostKey, From,
                                          State);
                false ->
                    {error, pool_exhausted}
            end
    end.

%% @private 从池中获取空闲连接
get_idle_connection(HostKey, Pools, InUse) ->
    case maps:get(HostKey, Pools, []) of
        [] ->
            none;
        [ConnPid | Rest] ->
            case maps:is_key(ConnPid, InUse) of
                true ->
                    %% 这个连接正在使用，尝试下一个
                    case get_idle_from_list(Rest, InUse) of
                        {ok, IdleConn, NewRest} ->
                            {ok, IdleConn, Pools#{HostKey => [ConnPid | NewRest]}};
                        none ->
                            none
                    end;
                false ->
                    %% 检查连接是否存活
                    case is_process_alive(ConnPid) of
                        true ->
                            {ok, ConnPid, Pools#{HostKey => Rest}};
                        false ->
                            %% 连接已死，移除并尝试下一个
                            get_idle_connection(HostKey, Pools#{HostKey => Rest}, InUse)
                    end
            end
    end.

get_idle_from_list([], _InUse) ->
    none;
get_idle_from_list([Conn | Rest], InUse) ->
    case maps:is_key(Conn, InUse) of
        true ->
            case get_idle_from_list(Rest, InUse) of
                {ok, IdleConn, NewRest} ->
                    {ok, IdleConn, [Conn | NewRest]};
                none ->
                    none
            end;
        false ->
            case is_process_alive(Conn) of
                true ->
                    {ok, Conn, Rest};
                false ->
                    get_idle_from_list(Rest, InUse)
            end
    end.

%% @private 创建新连接（异步：不在池进程里 await_up）
create_new_connection(Host, Port, Transport, HostKey, From,
                      #state{config = Config} = State) ->
    ConnTimeout = maps:get(connect_timeout, Config),
    case get_tls_opts(Config) of
        {ok, TlsOpts} ->
            GunOpts = #{
                connect_timeout => ConnTimeout,
                transport => Transport,
                protocols => maps:get(protocols, Config),
                tls_opts => TlsOpts
            },
            gun_open_async(Host, Port, GunOpts, ConnTimeout, HostKey, From, State);
        {error, Reason} ->
            {error, {tls_config_failed, Reason}}
    end.

%% @private 打开 Gun 连接并登记为建连中
%%
%% 过去这里在 handle_call 里 gun:await_up 最长 connect_timeout（默认 30 s），
%% 一个慢 TLS / 黑洞主机就卡住整个池（包括复用空闲连接、访问其他主机）。
%% 现在 gun:open 后立即返回 {pending, _}：名额先占上（conn_info 已登记），
%% gun_up 到达时回复等待者，定时器到点或连接进程 'DOWN' 时回复错误。
gun_open_async(Host, Port, GunOpts, ConnTimeout, HostKey, {Caller, _} = From,
               #state{conn_info = ConnInfo, borrowers = Borrowers,
                      connecting = Connecting} = State) ->
    case gun:open(Host, Port, GunOpts) of
        {ok, ConnPid} ->
            %% 监控连接进程
            erlang:monitor(process, ConnPid),
            %% 监控等待者：建连期间它死了，建好的连接直接进空闲池
            CallerMRef = erlang:monitor(process, Caller),
            TRef = erlang:start_timer(ConnTimeout, self(),
                                      {connect_timeout, ConnPid}),
            Now = erlang:system_time(millisecond),
            {pending, State#state{
                conn_info = ConnInfo#{ConnPid => #{host_key => HostKey,
                                                   created_at => Now,
                                                   last_used => Now}},
                borrowers = Borrowers#{CallerMRef => ConnPid},
                connecting = Connecting#{ConnPid => #{from => From,
                                                      caller => Caller,
                                                      caller_mref => CallerMRef,
                                                      timer => TRef}}}};
        {error, Reason} ->
            {error, {open_failed, Reason}}
    end.

%% @private 借出：登记 in_use 并监控借用方
checkout(ConnPid, Caller, #state{in_use = InUse, borrowers = Borrowers} = State) ->
    MRef = erlang:monitor(process, Caller),
    State#state{in_use = InUse#{ConnPid => {Caller, MRef}},
                borrowers = Borrowers#{MRef => ConnPid}}.

%% @private 解除借用方监控（归还 / 移除连接时）
release_borrower(ConnPid, #state{in_use = InUse, borrowers = Borrowers} = State) ->
    case maps:get(ConnPid, InUse, undefined) of
        {_Caller, MRef} ->
            erlang:demonitor(MRef, [flush]),
            State#state{in_use = maps:remove(ConnPid, InUse),
                        borrowers = maps:remove(MRef, Borrowers)};
        _ ->
            State#state{in_use = maps:remove(ConnPid, InUse)}
    end.

%% @private 建连完成
connection_up(ConnPid, #state{connecting = Connecting, pools = Pools,
                              conn_info = ConnInfo, borrowers = Borrowers} = State) ->
    case maps:take(ConnPid, Connecting) of
        {#{from := From, caller := Caller, caller_mref := CallerMRef,
           timer := TRef}, Rest} ->
            _ = erlang:cancel_timer(TRef),
            Now = erlang:system_time(millisecond),
            NewConnInfo = maps:update_with(ConnPid,
                fun(Info) -> Info#{last_used => Now} end, ConnInfo),
            State1 = State#state{connecting = Rest, conn_info = NewConnInfo},
            case From of
                undefined ->
                    %% 等待者已不在：连接放进空闲池给后来者用
                    #{host_key := HostKey} = maps:get(ConnPid, NewConnInfo),
                    State1#state{pools = Pools#{HostKey =>
                                     [ConnPid | maps:get(HostKey, Pools, [])]}};
                _ ->
                    %% 新连接不加入空闲池，直接交给等待者；建连时的 monitor
                    %% 原样转为借用方 monitor
                    gen_server:reply(From, {ok, ConnPid}),
                    State1#state{
                        in_use = (State1#state.in_use)#{ConnPid => {Caller, CallerMRef}},
                        borrowers = Borrowers#{CallerMRef => ConnPid}}
            end;
        error ->
            %% 已建好的连接断线重连后的 gun_up 等：忽略
            State
    end.

%% @private 建连失败（超时 / 连接进程退出）：回复等待者、释放名额
fail_connecting(ConnPid, Reason, #state{connecting = Connecting,
                                        borrowers = Borrowers} = State) ->
    case maps:take(ConnPid, Connecting) of
        {#{from := From, caller_mref := CallerMRef, timer := TRef}, Rest} ->
            _ = erlang:cancel_timer(TRef),
            erlang:demonitor(CallerMRef, [flush]),
            case From of
                undefined -> ok;
                _ -> gen_server:reply(From, {error, {connection_failed, Reason}})
            end,
            dispatch_pool(warning, State, [beamai, http_pool, failed],
                          #{reason_class => connection_failed,
                            connection_id => telemetry_id(ConnPid)}, From =/= undefined),
            do_remove_connection(ConnPid,
                                 State#state{connecting = Rest,
                                             borrowers = maps:remove(CallerMRef, Borrowers)});
        error ->
            State
    end.

%% @private 借用方退出
%%
%% 建连中：标记等待者已不在，建好后放进空闲池。
%% 已借出：关闭连接——它可能停在半截响应上，不能再给别人用。
borrower_down(ConnPid, #state{connecting = Connecting} = State) ->
    case maps:get(ConnPid, Connecting, undefined) of
        #{} = Pending ->
            State#state{connecting = Connecting#{ConnPid => Pending#{from => undefined}}};
        undefined ->
            dispatch_pool(warning, State, [beamai, http_pool, failed],
                          #{reason_class => borrower_down,
                            connection_id => telemetry_id(ConnPid)},
                          known(ConnPid, State)),
            %% borrowers 里的条目已由调用方摘掉；in_use 由 do_remove_connection 清
            do_remove_connection(ConnPid,
                                 State#state{in_use = maps:remove(ConnPid, State#state.in_use)})
    end.

%% @private 归还连接
%%
%% 不在 in_use 里的连接（重复归还、已被借用方 'DOWN' 收回）直接忽略，否则同一
%% pid 会在空闲列表里出现两次。归还时刷新 last_used：长流跑满 idle_timeout
%% 后归还，不该在下一轮清理时立刻被回收。
do_return_connection(ConnPid, #state{conn_info = ConnInfo, in_use = InUse} = State) ->
    case {maps:get(ConnPid, ConnInfo, undefined), maps:is_key(ConnPid, InUse)} of
        {#{host_key := HostKey} = Info, true} ->
            State1 = release_borrower(ConnPid, State),
            case is_process_alive(ConnPid) of
                true ->
                    Pools = State1#state.pools,
                    HostConns = maps:get(HostKey, Pools, []),
                    Now = erlang:system_time(millisecond),
                    State1#state{
                        pools = Pools#{HostKey => [ConnPid | HostConns]},
                        conn_info = ConnInfo#{ConnPid => Info#{last_used => Now}}};
                false ->
                    %% 连接已死，移除
                    do_remove_connection(ConnPid, State1)
            end;
        _ ->
            State
    end.

%% @private 移除连接
do_remove_connection(ConnPid, #state{pools = Pools, conn_info = ConnInfo,
                                      in_use = InUse} = State) ->
    case maps:get(ConnPid, ConnInfo, undefined) of
        undefined ->
            State;
        #{host_key := HostKey} ->
            %% 解除借用方监控（若在借出中）
            #state{borrowers = Borrowers} = release_borrower(ConnPid, State),
            %% 从池中移除
            HostConns = maps:get(HostKey, Pools, []),
            NewHostConns = lists:delete(ConnPid, HostConns),
            NewPools = case NewHostConns of
                [] -> maps:remove(HostKey, Pools);
                _ -> Pools#{HostKey => NewHostConns}
            end,
            %% 关闭连接
            catch gun:close(ConnPid),
            %% 更新状态
            State#state{
                pools = NewPools,
                conn_info = maps:remove(ConnPid, ConnInfo),
                in_use = maps:remove(ConnPid, InUse),
                borrowers = Borrowers
            }
    end.

%% @private 清理空闲连接
do_cleanup_idle(#state{pools = _Pools, conn_info = ConnInfo,
                        in_use = InUse, connecting = Connecting,
                        config = Config} = State) ->
    IdleTimeout = maps:get(idle_timeout, Config),
    Now = erlang:system_time(millisecond),

    %% 找出过期的连接
    ExpiredConns = maps:fold(fun(ConnPid, #{last_used := LastUsed}, Acc) ->
        case maps:is_key(ConnPid, InUse) orelse maps:is_key(ConnPid, Connecting) of
            true ->
                %% 正在使用或建连中，跳过
                Acc;
            false ->
                case Now - LastUsed > IdleTimeout of
                    true -> [ConnPid | Acc];
                    false -> Acc
                end
        end
    end, [], ConnInfo),

    %% 移除过期连接
    CleanupStartedAt = erlang:monotonic_time(millisecond),
    ReapedState = lists:foldl(fun(ConnPid, S) ->
        do_remove_connection(ConnPid, S)
    end, State, ExpiredConns),
    dispatch_pool(info, ReapedState, [beamai, http_pool, idle_reaped],
                  #{reaped_count => length(ExpiredConns),
                    duration_ms => elapsed_ms(CleanupStartedAt)},
                  length(ExpiredConns) > 0),
    ReapedState.

%% @private telemetry 辅助：默认 handler 只保留事件和关联 ID，不发布 URL
elapsed_ms(StartedAt) ->
    erlang:monotonic_time(millisecond) - StartedAt.

dispatch_pool(Level, #state{name = PoolName}, Name, Data, Enabled) ->
    case Enabled of
        true -> beamai_telemetry:dispatch(Level, Name, Data, pool_meta(PoolName));
        false -> ok
    end.

pool_meta(PoolName) ->
    #{pool => PoolName}.

known(ConnPid, #state{conn_info = ConnInfo}) ->
    maps:is_key(ConnPid, ConnInfo).

telemetry_id(Pid) ->
    iolist_to_binary(io_lib:format("~0p", [Pid])).

failure_class(pool_exhausted) -> pool_exhausted;
failure_class({connection_failed, _}) -> connection_failed;
failure_class({open_failed, _}) -> open_failed;
failure_class({tls_config_failed, _}) -> tls_config_failed;
failure_class({pool_not_started, _}) -> pool_not_started;
failure_class({invalid_url, _}) -> invalid_url;
failure_class(_) -> unknown.

%% @private 关闭所有连接（建连中的等待者收到错误回复）
do_close_all(#state{conn_info = ConnInfo, connecting = Connecting,
                    borrowers = Borrowers}) ->
    maps:foreach(fun(_ConnPid, #{from := From, timer := TRef}) ->
        _ = erlang:cancel_timer(TRef),
        case From of
            undefined -> ok;
            _ -> gen_server:reply(From, {error, {connection_failed, closed}})
        end
    end, Connecting),
    maps:foreach(fun(MRef, _ConnPid) ->
        erlang:demonitor(MRef, [flush])
    end, Borrowers),
    maps:foreach(fun(ConnPid, _Info) ->
        catch gun:close(ConnPid)
    end, ConnInfo).

%% @private 统计主机连接数
count_host_connections(HostKey, ConnInfo) ->
    maps:fold(fun(_ConnPid, #{host_key := HK}, Acc) ->
        case HK of
            HostKey -> Acc + 1;
            _ -> Acc
        end
    end, 0, ConnInfo).

%% @private 解析 URL
parse_url(Url) ->
    case uri_string:parse(Url) of
        #{scheme := Scheme, host := Host} = Parsed ->
            Port = maps:get(port, Parsed, default_port(Scheme)),
            Transport = case Scheme of
                <<"https">> -> tls;
                "https" -> tls;
                _ -> tcp
            end,
            {to_charlist(Host), Port, Transport};
        _ ->
            throw({invalid_url, Url})
    end.

%% @private 默认端口
default_port(<<"https">>) -> 443;
default_port("https") -> 443;
default_port(<<"http">>) -> 80;
default_port("http") -> 80;
default_port(_) -> 80.

%% @private 生成主机键
make_host_key(Host, Port, Transport) ->
    iolist_to_binary([beamai_utils:to_binary(Host), $:, integer_to_binary(Port),
                      $:, atom_to_binary(Transport)]).

%% @private 转换为字符列表
to_charlist(V) when is_list(V) -> V;
to_charlist(V) when is_binary(V) -> binary_to_list(V).

%% @private 获取 TLS 配置选项
%% 生产默认使用系统 CA 证书做 peer verification；CA 加载失败时返回错误，
%% 不再静默降级。tls_insecure 必须在池配置中显式开启。
-spec get_tls_opts(map()) ->
    {ok, [tuple()]} | {error, cacerts_unavailable}.
get_tls_opts(#{tls_insecure := true}) ->
    logger:warning(
        "beamai_http_pool: TLS peer verification disabled by explicit "
        "tls_insecure=true; use only in controlled development/testing"),
    {ok, [{verify, verify_none}]};
get_tls_opts(#{tls_insecure := false}) ->
    secure_tls_opts();
get_tls_opts(_) ->
    {error, cacerts_unavailable}.

%% @private 生成默认的 TLS peer verification 选项
secure_tls_opts() ->
    try
        %% OTP 25+ 支持 public_key:cacerts_get()
        CACerts = public_key:cacerts_get(),
        case is_list(CACerts) andalso CACerts =/= [] of
            true ->
                {ok, [
                    {verify, verify_peer},
                    {cacerts, CACerts},
                    {depth, 3},
                    {customize_hostname_check, [
                        {match_fun, public_key:pkix_verify_hostname_match_fun(https)}
                    ]}
                ]};
            false ->
                {error, cacerts_unavailable}
        end
    catch
        _:_ -> {error, cacerts_unavailable}
    end.
