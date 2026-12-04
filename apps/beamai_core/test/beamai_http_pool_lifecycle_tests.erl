%%%-------------------------------------------------------------------
%%% @doc HTTP 连接池 / gun 适配器：出错之后连接的去向
%%%
%%% 钉住 designs/runtime_hardening_round2.md §3.2–§3.5：
%%% - 建连不阻塞池进程（黑洞主机期间其他请求照常）
%%% - 借用方死了连接被收回、名额释放
%%% - 非法 URL 不让池崩溃
%%% - 重复归还不产生重复 pid
%%% - 超时 / 没读完的响应：连接被关闭，不还回空闲池
%%%
%%% 全部用本地 gen_tcp 假服务器，不访问外网。
%%% @end
%%%-------------------------------------------------------------------
-module(beamai_http_pool_lifecycle_tests).

-include_lib("eunit/include/eunit.hrl").

lifecycle_test_() ->
    {setup,
     fun() -> {ok, _} = application:ensure_all_started(gun), ok end,
     fun(_) -> ok end,
     [{timeout, 10, fun connect_does_not_block_pool/0},
      {timeout, 10, fun dead_borrower_releases_connection/0},
      {timeout, 10, fun invalid_url_does_not_crash_pool/0},
      {timeout, 10, fun double_return_is_ignored/0},
      {timeout, 10, fun adapter_timeout_discards_connection/0},
      {timeout, 10, fun adapter_complete_response_reuses_connection/0},
      {timeout, 10, fun stream_error_returns_body_and_headers/0},
      {timeout, 10, fun stream_total_timeout_ends_dripping_stream/0}]}.

%%====================================================================
%% 池
%%====================================================================

%% 黑洞主机（TCP 接受但不回 TLS 握手）建连期间，对另一主机的请求不被阻塞；
%% 黑洞那一路到 connect_timeout 后拿到错误
connect_does_not_block_pool() ->
    {BlackPort, BlackL} = listen(silent),
    {GoodPort, GoodL} = listen(silent),
    Pool = start_pool(#{connect_timeout => 800, tls_insecure => true}),
    Self = self(),
    spawn(fun() ->
        Self ! {black, beamai_http_pool:get_connection(Pool, url(https, BlackPort))}
    end),
    timer:sleep(50),
    {Elapsed, Good} = timer:tc(fun() ->
        beamai_http_pool:get_connection(Pool, url(http, GoodPort))
    end),
    ?assertMatch({ok, _}, Good),
    ?assert(Elapsed div 1000 < 400),
    receive
        {black, Black} -> ?assertMatch({error, {connection_failed, _}}, Black)
    after 3000 -> error(black_never_answered)
    end,
    ?assertMatch(#{connecting := 0}, beamai_http_pool:stats(Pool)),
    stop([BlackL, GoodL], Pool).

%% 借用方被 kill：连接被关闭、名额释放
dead_borrower_releases_connection() ->
    {Port, L} = listen(silent),
    Pool = start_pool(#{max_connections_per_host => 1}),
    Self = self(),
    Borrower = spawn(fun() ->
        Self ! {got, beamai_http_pool:get_connection(Pool, url(http, Port))},
        timer:sleep(infinity)
    end),
    {ok, Conn} = receive {got, R} -> R after 2000 -> error(no_conn) end,
    ?assertMatch(#{in_use := 1}, beamai_http_pool:stats(Pool)),
    exit(Borrower, kill),
    ?assert(wait_until(fun() ->
        maps:get(total_connections, beamai_http_pool:stats(Pool)) =:= 0
    end)),
    ?assert(wait_dead(Conn)),
    %% 名额已释放：同一主机能再借到
    ?assertMatch({ok, _}, beamai_http_pool:get_connection(Pool, url(http, Port))),
    stop([L], Pool).

invalid_url_does_not_crash_pool() ->
    Pool = start_pool(#{}),
    PoolPid = whereis(Pool),
    ?assertMatch({error, {invalid_url, _}},
                 beamai_http_pool:get_connection(Pool, <<"not a url">>)),
    ?assertEqual(PoolPid, whereis(Pool)),
    stop([], Pool).

double_return_is_ignored() ->
    {Port, L} = listen(silent),
    Pool = start_pool(#{}),
    {ok, Conn} = beamai_http_pool:get_connection(Pool, url(http, Port)),
    ok = beamai_http_pool:return_connection(Pool, Conn),
    ok = beamai_http_pool:return_connection(Pool, Conn),
    #{pools := Pools, in_use := 0} = beamai_http_pool:stats(Pool),
    ?assertEqual([1], maps:values(Pools)),
    stop([L], Pool).

%%====================================================================
%% 适配器（走固定池名 http_pool_longpoll）
%%====================================================================

%% 服务端不回响应 → 超时 → 连接被关闭而不是还回空闲池
adapter_timeout_discards_connection() ->
    {Port, L} = listen(silent),
    Pool = start_named_pool(http_pool_longpoll),
    ?assertEqual({error, timeout},
                 beamai_http_gun:request(get, url(http, Port), [], <<>>,
                                         #{pool => Pool, timeout => 200})),
    ?assert(wait_until(fun() ->
        maps:get(total_connections, beamai_http_pool:stats(Pool)) =:= 0
    end)),
    ?assertEqual([], gun_messages()),
    stop([L], Pool).

%% 完整读完的响应 → 连接归还复用
adapter_complete_response_reuses_connection() ->
    {Port, L} = listen(respond),
    Pool = start_named_pool(http_pool_longpoll),
    ?assertMatch({ok, _},
                 beamai_http_gun:request(get, url(http, Port), [], <<>>,
                                         #{pool => Pool, timeout => 2000})),
    ?assert(wait_until(fun() ->
        maps:get(idle, beamai_http_pool:stats(Pool)) =:= 1
    end)),
    stop([L], Pool).

%%====================================================================
%% 流式（批次 B：错误正文、总时限）
%%====================================================================

%% 流式请求遇到 429：读完错误正文，返回与 request_meta 同形的 4 元组；
%% 正文读完了，连接可以复用
stream_error_returns_body_and_headers() ->
    {Port, L} = listen(error429),
    Pool = start_named_pool(http_pool_longpoll),
    Result = beamai_http_gun:stream_request(post, url(http, Port), [], <<"{}">>,
                                            #{pool => Pool, timeout => 2000},
                                            fun(D, A) -> {continue, <<A/binary, D/binary>>} end),
    ?assertMatch({error, {http_error, 429, <<"{\"error\":\"slow down\"}">>, _}}, Result),
    {error, {http_error, 429, _, Headers}} = Result,
    ?assertEqual(<<"7">>, proplists:get_value(<<"retry-after">>, Headers)),
    ?assert(wait_until(fun() ->
        maps:get(idle, beamai_http_pool:stats(Pool)) =:= 1
    end)),
    stop([L], Pool).

%% 服务端每 50ms 挤一点数据（空闲超时永远不触发）：stream_timeout 让流结束，
%% 返回 stream_timeout，连接被丢弃
stream_total_timeout_ends_dripping_stream() ->
    {Port, L} = listen(drip),
    Pool = start_named_pool(http_pool_longpoll),
    {Elapsed, Result} = timer:tc(fun() ->
        beamai_http_gun:stream_request(post, url(http, Port), [], <<"{}">>,
                                       #{pool => Pool, timeout => 1000,
                                         stream_timeout => 300},
                                       fun(D, A) -> {continue, <<A/binary, D/binary>>} end)
    end),
    ?assertEqual({error, stream_timeout}, Result),
    ?assert(Elapsed div 1000 < 900),
    ?assert(wait_until(fun() ->
        maps:get(total_connections, beamai_http_pool:stats(Pool)) =:= 0
    end)),
    stop([L], Pool).

%%====================================================================
%% Helpers
%%====================================================================

start_pool(Config) ->
    Name = list_to_atom("beamai_http_pool_lifecycle_" ++
                            integer_to_list(erlang:unique_integer([positive]))),
    {ok, _} = gen_server:start({local, Name}, beamai_http_pool, [Name, Config], []),
    Name.

%% 适配器只认三个固定池名；测试环境若已有同名池（app 已启动），先停掉它
start_named_pool(Name) ->
    case whereis(Name) of
        undefined -> ok;
        Pid -> gen_server:stop(Pid)
    end,
    {ok, _} = gen_server:start({local, Name}, beamai_http_pool, [Name, #{}], []),
    Name.

stop(Listeners, Pool) ->
    lists:foreach(fun(L) -> L ! stop end, Listeners),
    catch gen_server:stop(Pool),
    ok.

url(Scheme, Port) ->
    iolist_to_binary([atom_to_list(Scheme), "://127.0.0.1:",
                      integer_to_list(Port), "/x"]).

%% silent：接受连接、读请求，但从不回复
%% respond：每个请求回一个带 content-length 的 200
%% error429：每个请求回一个带正文和 retry-after 的 429（正文读得完，可复用）
%% drip：回 200 chunked，之后每 50ms 发一小块，永不结束
listen(Mode) ->
    Self = self(),
    Pid = spawn(fun() ->
        {ok, LS} = gen_tcp:listen(0, [binary, {active, false}, {reuseaddr, true}]),
        {ok, Port} = inet:port(LS),
        Self ! {port, self(), Port},
        Acceptor = spawn_link(fun() -> accept_loop(LS, Mode) end),
        receive stop -> exit(Acceptor, kill), gen_tcp:close(LS) end
    end),
    receive {port, Pid, Port} -> {Port, Pid} after 2000 -> error(no_listener) end.

accept_loop(LS, Mode) ->
    case gen_tcp:accept(LS) of
        {ok, S} ->
            Handler = spawn(fun() -> serve(S, Mode) end),
            ok = gen_tcp:controlling_process(S, Handler),
            Handler ! go,
            accept_loop(LS, Mode);
        {error, _} ->
            ok
    end.

serve(S, Mode) ->
    receive go -> ok end,
    serve_loop(S, Mode).

serve_loop(S, Mode) ->
    case gen_tcp:recv(S, 0) of
        {ok, _Req} when Mode =:= error429 ->
            Body = <<"{\"error\":\"slow down\"}">>,
            ok = gen_tcp:send(S, [<<"HTTP/1.1 429 Too Many Requests\r\n">>,
                                  <<"retry-after: 7\r\n">>,
                                  <<"content-length: ">>,
                                  integer_to_binary(byte_size(Body)),
                                  <<"\r\n\r\n">>, Body]),
            serve_loop(S, Mode);
        {ok, _Req} when Mode =:= drip ->
            ok = gen_tcp:send(S, <<"HTTP/1.1 200 OK\r\ncontent-type: text/event-stream\r\n"
                                   "transfer-encoding: chunked\r\n\r\n">>),
            drip(S);
        {ok, _Req} when Mode =:= respond ->
            Body = <<"{\"ok\":true}">>,
            ok = gen_tcp:send(S, [<<"HTTP/1.1 200 OK\r\n">>,
                                  <<"content-type: application/json\r\n">>,
                                  <<"content-length: ">>,
                                  integer_to_binary(byte_size(Body)),
                                  <<"\r\n\r\n">>, Body]),
            serve_loop(S, Mode);
        {ok, _Req} ->
            serve_loop(S, Mode);
        {error, _} ->
            ok
    end.

drip(S) ->
    case gen_tcp:send(S, <<"6\r\ndata:\n\r\n">>) of
        ok -> timer:sleep(50), drip(S);
        {error, _} -> ok
    end.

gun_messages() ->
    {messages, Msgs} = process_info(self(), messages),
    [M || M <- Msgs, is_tuple(M), tuple_size(M) > 0,
          lists:member(element(1, M), [gun_response, gun_data, gun_error])].

wait_until(Fun) -> wait_until(Fun, 100).
wait_until(_Fun, 0) -> false;
wait_until(Fun, N) ->
    case Fun() of
        true -> true;
        false -> timer:sleep(20), wait_until(Fun, N - 1)
    end.

wait_dead(Pid) -> wait_until(fun() -> not is_process_alive(Pid) end).
