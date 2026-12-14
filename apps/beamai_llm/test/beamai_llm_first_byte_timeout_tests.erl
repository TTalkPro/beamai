%%%-------------------------------------------------------------------
%%% @doc 流式首字节超时（first_byte_timeout）
%%%
%%% 与空闲超时（timeout）、总时限（stream_timeout）互相独立：只管「发出请求到
%%% 第一块正文」这一段。本地 gen_tcp 假服务器，不访问外网。
%%% @end
%%%-------------------------------------------------------------------
-module(beamai_llm_first_byte_timeout_tests).

-include_lib("eunit/include/eunit.hrl").

first_byte_test_() ->
    {setup,
     fun() -> {ok, Apps} = application:ensure_all_started(gun), Apps end,
     fun(_) -> ok end,
     {timeout, 30, [
        ?_test(headers_then_silence_hits_first_byte_timeout()),
        ?_test(first_byte_arrived_then_idle_is_plain_timeout()),
        ?_test(data_flowing_ignores_first_byte_limit()),
        ?_test(llm_layer_maps_to_retryable_timeout())
     ]}}.

%% 响应头来了正文不来：idle 很长，首字节时限先到
headers_then_silence_hits_first_byte_timeout() ->
    {Port, L} = listen(headers_only),
    Pool = start_named_pool(http_pool_stream),
    {Elapsed, Result} = timer:tc(fun() ->
        beamai_http_gun:stream_request(post, url(Port), [], <<"{}">>,
                                       #{pool => Pool, timeout => 5000,
                                         first_byte_timeout => 200},
                                       fun(D, A) -> {continue, <<A/binary, D/binary>>} end)
    end),
    ?assertEqual({error, first_byte_timeout}, Result),
    ?assert(Elapsed div 1000 < 2000),
    stop(L, Pool).

%% 首块到了之后静默：首字节时限作废，落到空闲超时
first_byte_arrived_then_idle_is_plain_timeout() ->
    {Port, L} = listen(one_chunk_then_silence),
    Pool = start_named_pool(http_pool_stream),
    Result = beamai_http_gun:stream_request(post, url(Port), [], <<"{}">>,
                                            #{pool => Pool, timeout => 300,
                                              first_byte_timeout => 2000},
                                            fun(D, A) -> {continue, <<A/binary, D/binary>>} end),
    ?assertEqual({error, timeout}, Result),
    stop(L, Pool).

%% 数据一直在流（每 50ms 一块）：首字节时限不误伤，靠总时限结束
data_flowing_ignores_first_byte_limit() ->
    {Port, L} = listen(drip),
    Pool = start_named_pool(http_pool_stream),
    Result = beamai_http_gun:stream_request(post, url(Port), [], <<"{}">>,
                                            #{pool => Pool, timeout => 1000,
                                              first_byte_timeout => 200,
                                              stream_timeout => 600},
                                            fun(D, A) -> {continue, <<A/binary, D/binary>>} end),
    ?assertEqual({error, stream_timeout}, Result),
    stop(L, Pool).

%% LLM 层：{request_failed, first_byte_timeout}，可重试的 timeout
llm_layer_maps_to_retryable_timeout() ->
    {Port, L} = listen(headers_only),
    Pool = start_named_pool(http_pool_stream),
    Prev = beamai_http:get_backend(),
    beamai_http:set_backend(beamai_http_gun),
    try
        R = beamai_llm_http_client:stream_request(
              url(Port), [], #{}, #{pool => Pool, timeout => 5000, first_byte_timeout => 150,
                                   finalizer => fun(A) -> {ok, A} end},
              fun(_) -> ok end, fun(_, A) -> A end),
        ?assertEqual({error, {request_failed, first_byte_timeout}}, R),
        {error, Reason} = R,
        E = beamai_llm_error:from_reason(Reason),
        ?assertEqual(timeout, beamai_llm_error:type(E)),
        ?assert(beamai_llm_error:retryable(E))
    after
        beamai_http:set_backend(Prev),
        stop(L, Pool)
    end.

%%====================================================================
%% Helpers（同 beamai_http_pool_lifecycle_tests 的本地假服务器）
%%====================================================================

start_named_pool(Name) ->
    case whereis(Name) of
        undefined -> ok;
        Pid -> gen_server:stop(Pid)
    end,
    {ok, _} = gen_server:start({local, Name}, beamai_http_pool, [Name, #{}], []),
    Name.

stop(Listener, Pool) ->
    Listener ! stop,
    catch gen_server:stop(Pool),
    ok.

url(Port) ->
    iolist_to_binary(["http://127.0.0.1:", integer_to_list(Port), "/x"]).

%% headers_only：回 200 chunked 头，之后不发正文
%% one_chunk_then_silence：回头 + 一块正文，之后不发
%% drip：回头后每 50ms 一块，永不结束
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
            Handler = spawn(fun() -> receive go -> serve(S, Mode) end end),
            ok = gen_tcp:controlling_process(S, Handler),
            Handler ! go,
            accept_loop(LS, Mode);
        {error, _} ->
            ok
    end.

-define(HEAD, <<"HTTP/1.1 200 OK\r\ncontent-type: text/event-stream\r\n"
                "transfer-encoding: chunked\r\n\r\n">>).

serve(S, Mode) ->
    case gen_tcp:recv(S, 0) of
        {ok, _Req} ->
            ok = gen_tcp:send(S, ?HEAD),
            case Mode of
                headers_only -> hold(S);
                one_chunk_then_silence ->
                    ok = gen_tcp:send(S, <<"6\r\ndata:\n\r\n">>),
                    hold(S);
                drip -> drip(S)
            end;
        {error, _} ->
            ok
    end.

hold(S) ->
    case gen_tcp:recv(S, 0, 10000) of
        {ok, _} -> hold(S);
        {error, _} -> gen_tcp:close(S)
    end.

drip(S) ->
    case gen_tcp:send(S, <<"6\r\ndata:\n\r\n">>) of
        ok -> timer:sleep(50), drip(S);
        {error, _} -> ok
    end.
