%%%-------------------------------------------------------------------
%%% @doc Gun HTTP 客户端适配器
%%%
%%% 使用 gun 作为后端的 HTTP 客户端实现。
%%%
%%% == 特点 ==
%%% - 支持 HTTP/2
%%% - 异步消息驱动
%%% - WebSocket 支持（未来）
%%%
%%% == 配置 ==
%%%
%%% ```erlang
%%% application:set_env(beamai_core, http_backend, beamai_http_gun).
%%% ```
%%%
%%% @end
%%%-------------------------------------------------------------------
-module(beamai_http_gun).

-behaviour(beamai_http_behaviour).

%% Behaviour 回调
-export([request/5, request_meta/5, stream_request/6, ensure_started/0]).

%% 额外 API（用于高级场景）
-export([request_async/5, await_response/3]).

%%====================================================================
%% 默认配置
%%====================================================================

-define(DEFAULT_TIMEOUT, 30000).
-define(DEFAULT_CONNECT_TIMEOUT, 5000).
%% 流式错误响应正文最多读这么多（足够装下 provider 的错误 JSON）
-define(MAX_STREAM_ERROR_BODY, 65536).

%%====================================================================
%% Behaviour 回调实现
%%====================================================================

%% @doc 确保 gun 已启动
%%
%% 每个请求都会走到这里（beamai_http 一次、本适配器一次）。
%% application:ensure_all_started/1 内部是对 application_controller 的
%% gen_server call，是全局串行点；gun 起来之后只看它的顶层 supervisor 在不在
%% （whereis 是本地 BIF），不在才真去启动——gun 被停掉后仍能自愈。
-spec ensure_started() -> ok.
ensure_started() ->
    case whereis(gun_sup) of
        undefined -> _ = application:ensure_all_started(gun), ok;
        _ -> ok
    end.

%% @doc 发送 HTTP 请求（同步封装）
-spec request(atom(), binary() | string(), [{binary(), binary()}],
              binary(), map()) -> {ok, term()} | {error, term()}.
request(Method, Url, Headers, Body, Opts) ->
    ensure_started(),

    Timeout = maps:get(timeout, Opts, ?DEFAULT_TIMEOUT),

    case request_async(Method, Url, Headers, Body, Opts) of
        {ok, ConnPid, StreamRef, PoolName} ->
            run_on_connection(PoolName, ConnPid, StreamRef, fun() ->
                receive_response(ConnPid, StreamRef, <<>>, Timeout)
            end);
        {error, Reason} ->
            {error, Reason}
    end.

%% @doc 发送 HTTP 请求并返回响应元信息（状态码 + 响应头）
-spec request_meta(atom(), binary() | string(), [{binary(), binary()}],
                   binary(), map()) ->
    {ok, term(), #{status => non_neg_integer(), headers => [{binary(), binary()}]}} |
    {error, term()}.
request_meta(Method, Url, Headers, Body, Opts) ->
    ensure_started(),

    Timeout = maps:get(timeout, Opts, ?DEFAULT_TIMEOUT),

    case request_async(Method, Url, Headers, Body, Opts) of
        {ok, ConnPid, StreamRef, PoolName} ->
            run_on_connection(PoolName, ConnPid, StreamRef, fun() ->
                receive_response_meta(ConnPid, StreamRef, <<>>, undefined, [], Timeout)
            end);
        {error, Reason} ->
            {error, Reason}
    end.

%% @doc 发送流式请求
-spec stream_request(atom(), binary() | string(), [{binary(), binary()}],
                     binary(), map(), fun()) -> {ok, term()} | {error, term()}.
stream_request(Method, Url, Headers, Body, Opts, Handler) ->
    ensure_started(),

    Timeout = maps:get(timeout, Opts, ?DEFAULT_TIMEOUT),
    InitAcc = maps:get(init_acc, Opts, <<>>),
    %% forward_headers => true 时，首个响应头会以 {http_headers, Headers} 形式
    %% 传给 Handler，供上层提取速率限制等信息（默认关闭，保持原行为）。
    FwdHeaders = maps:get(forward_headers, Opts, false),
    %% timeout 是两条消息之间的空闲超时；stream_timeout 是整条流的总时限
    %% （缺省 infinity）。服务端慢慢挤数据时只有后者能让流结束。
    %% first_byte_timeout（缺省不限）是发出请求到第一块正文的上限：响应头来了
    %% 正文迟迟不来（推理模型排队、网关挂住）时尽早失败，到点返回 first_byte_timeout。
    Deadline = deadline(maps:get(stream_timeout, Opts, infinity)),
    FirstByte = deadline(maps:get(first_byte_timeout, Opts, infinity)),

    case request_async(Method, Url, Headers, Body, Opts) of
        {ok, ConnPid, StreamRef, PoolName} ->
            S = #{conn => ConnPid, ref => StreamRef, handler => Handler,
                  idle => Timeout, deadline => Deadline, first_byte => FirstByte,
                  fwd => FwdHeaders},
            run_on_connection(PoolName, ConnPid, StreamRef, fun() ->
                stream_receive_loop(S, InitAcc)
            end);
        {error, Reason} ->
            {error, Reason}
    end.

%%====================================================================
%% 高级 API
%%====================================================================

%% @doc 发送异步请求
%% 返回 4 元组（多了池名，供调用方归还连接到正确的池）。
%% 破坏性变更：Phase 2 之前返回 {ok, ConnPid, StreamRef} 3 元组。
-spec request_async(atom(), binary() | string(), [{binary(), binary()}],
                    binary(), map()) ->
    {ok, pid(), reference(), beamai_http_pool:pool_name()} | {error, term()}.
request_async(Method, Url, Headers, Body, Opts) ->
    case resolve_pool_name(Opts) of
        {error, _} = Err ->
            Err;
        {ok, PoolName} ->
            UrlBin = beamai_utils:to_binary(Url),
            case beamai_http_pool:get_connection(PoolName, UrlBin) of
                {ok, ConnPid} ->
                    {Path, Query} = parse_path_and_query(UrlBin),
                    FullPath = case Query of
                        <<>> -> Path;
                        _ -> <<Path/binary, "?", Query/binary>>
                    end,

                    %% 准备请求头
                    ReqHeaders = prepare_headers(Headers),

                    %% 发送请求（这里抛错时连接已借出，必须丢弃，否则名额泄漏）
                    StreamRef = try send_request(Method, ConnPid, FullPath,
                                                 ReqHeaders, Body)
                                catch Class:Reason:Stack ->
                                    beamai_http_pool:connection_failed(PoolName, ConnPid),
                                    erlang:raise(Class, Reason, Stack)
                                end,

                    {ok, ConnPid, StreamRef, PoolName};
                {error, Reason} ->
                    {error, {connection_failed, Reason}}
            end
    end.

%% @private 按方法发出 gun 请求
send_request(Method, ConnPid, FullPath, ReqHeaders, Body) ->
    case Method of
        get ->
            gun:get(ConnPid, FullPath, ReqHeaders);
        head ->
            gun:head(ConnPid, FullPath, ReqHeaders);
        delete ->
            gun:delete(ConnPid, FullPath, ReqHeaders);
        post ->
            gun:post(ConnPid, FullPath, ReqHeaders, beamai_utils:encode_body(Body));
        put ->
            gun:put(ConnPid, FullPath, ReqHeaders, beamai_utils:encode_body(Body));
        patch ->
            gun:patch(ConnPid, FullPath, ReqHeaders, beamai_utils:encode_body(Body));
        options ->
            gun:options(ConnPid, FullPath, ReqHeaders)
    end.

%% @doc 等待响应（同步）
-spec await_response(pid(), reference(), pos_integer()) ->
    {ok, term()} | {error, term()}.
await_response(ConnPid, StreamRef, Timeout) ->
    case receive_response(ConnPid, StreamRef, <<>>, Timeout) of
        {reuse, Result} ->
            Result;
        {discard, Result} ->
            %% 连接由调用方管理（request_async）；至少告诉 gun 不再关心本流
            gun:cancel(ConnPid, StreamRef),
            Result
    end.

%%====================================================================
%% 内部函数
%%====================================================================

%% @private 在借出的连接上跑接收循环，按结果决定连接去向
%%
%% 接收循环返回 {reuse | discard, Result}。只有响应已完整读完（收到 fin）才
%% 归还；超时、提前结束、gun_error、没读完的错误响应一律丢弃——gun:cancel 只
%% 把流标成不再关心，HTTP/1.1 连接要等旧响应收完才空出来，还回池里会让下一个
%% 请求排在它后面一起超时。Fun 抛异常（流式 Handler 出错）同样丢弃。
run_on_connection(PoolName, ConnPid, StreamRef, Fun) ->
    try Fun() of
        {reuse, Result} ->
            beamai_http_pool:return_connection(PoolName, ConnPid),
            Result;
        {discard, Result} ->
            discard_connection(PoolName, ConnPid),
            Result
    catch Class:Reason:Stack ->
        discard_connection(PoolName, ConnPid),
        erlang:raise(Class, Reason, Stack)
    after
        %% 清掉本流留在信箱里的残留消息（迟到的 gun_data 等）
        gun:flush(StreamRef)
    end.

%% @private 丢弃连接：同步关闭后清信箱，再通知池摘除
%%
%% gun:close 返回后连接进程已终止，不会再有消息到达，flush 才是干净的。
discard_connection(PoolName, ConnPid) ->
    _ = (catch gun:close(ConnPid)),
    gun:flush(ConnPid),
    beamai_http_pool:connection_failed(PoolName, ConnPid).

%% @private 从 Opts 解析池名；未指定时默认 http_pool_short。
%% 非法池名返回错误（fail fast，不静默落到默认池）。
resolve_pool_name(Opts) ->
    case maps:get(pool, Opts, http_pool_short) of
        P when P =:= http_pool_short;
               P =:= http_pool_stream;
               P =:= http_pool_longpoll ->
            {ok, P};
        Other ->
            {error, {invalid_pool_name, Other}}
    end.

%% @private 接收 HTTP 响应（递归收集 body 数据）
%%
%% 处理 gun 的异步消息：
%% - gun_response: 响应头（fin 表示无 body，nofin 表示有后续数据）
%% - gun_data: 响应体数据块
%% - gun_error: 连接或流错误
receive_response(ConnPid, StreamRef, Acc, Timeout) ->
    receive
        {gun_response, ConnPid, StreamRef, fin, Status, _Headers}
          when Status >= 200, Status < 300 ->
            %% 无 body 的成功响应
            {reuse, {ok, beamai_utils:decode_json_response(Acc)}};
        {gun_response, ConnPid, StreamRef, fin, Status, _Headers}
          when Status >= 400 ->
            {reuse, {error, {http_error, Status, Acc}}};
        {gun_response, ConnPid, StreamRef, fin, _Status, _Headers} ->
            {reuse, {ok, beamai_utils:decode_json_response(Acc)}};

        {gun_response, ConnPid, StreamRef, nofin, Status, _Headers}
          when Status >= 200, Status < 300 ->
            %% 有 body，继续接收
            receive_response(ConnPid, StreamRef, Acc, Timeout);
        {gun_response, ConnPid, StreamRef, nofin, Status, _Headers}
          when Status >= 400 ->
            %% 错误响应，收集错误 body
            receive_error_body(ConnPid, StreamRef, Status, Acc, Timeout);
        {gun_response, ConnPid, StreamRef, nofin, _Status, _Headers} ->
            receive_response(ConnPid, StreamRef, Acc, Timeout);

        {gun_data, ConnPid, StreamRef, fin, Data} ->
            FinalBody = <<Acc/binary, Data/binary>>,
            {reuse, {ok, beamai_utils:decode_json_response(FinalBody)}};
        {gun_data, ConnPid, StreamRef, nofin, Data} ->
            receive_response(ConnPid, StreamRef, <<Acc/binary, Data/binary>>, Timeout);

        {gun_error, ConnPid, StreamRef, Reason} ->
            {discard, {error, {gun_error, Reason}}};
        {gun_error, ConnPid, Reason} ->
            {discard, {error, {gun_error, Reason}}}
    after Timeout ->
        {discard, {error, timeout}}
    end.

%% @private 接收 HTTP 响应并保留状态码与响应头
%%
%% 与 receive_response/4 相同，但额外把首个 gun_response 携带的 Status 和
%% Headers 透传出去，成功时返回 {ok, Body, #{status, headers}}。
receive_response_meta(ConnPid, StreamRef, Acc, S, H, Timeout) ->
    receive
        {gun_response, ConnPid, StreamRef, fin, Status, Headers}
          when Status >= 200, Status < 300 ->
            {reuse, {ok, beamai_utils:decode_json_response(Acc), mk_meta(Status, Headers)}};
        {gun_response, ConnPid, StreamRef, fin, Status, Headers}
          when Status >= 400 ->
            {reuse, {error, {http_error, Status, Acc, Headers}}};
        {gun_response, ConnPid, StreamRef, fin, Status, Headers} ->
            {reuse, {ok, beamai_utils:decode_json_response(Acc), mk_meta(Status, Headers)}};

        {gun_response, ConnPid, StreamRef, nofin, Status, Headers}
          when Status >= 400 ->
            receive_error_body_meta(ConnPid, StreamRef, Status, Acc, Headers, Timeout);
        {gun_response, ConnPid, StreamRef, nofin, Status, Headers} ->
            %% 2xx / 其他：记录状态码与响应头，继续接收 body
            receive_response_meta(ConnPid, StreamRef, Acc, Status, Headers, Timeout);

        {gun_data, ConnPid, StreamRef, fin, Data} ->
            {reuse, {ok, beamai_utils:decode_json_response(<<Acc/binary, Data/binary>>),
                     mk_meta(S, H)}};
        {gun_data, ConnPid, StreamRef, nofin, Data} ->
            receive_response_meta(ConnPid, StreamRef, <<Acc/binary, Data/binary>>, S, H, Timeout);

        {gun_error, ConnPid, StreamRef, Reason} ->
            {discard, {error, {gun_error, Reason}}};
        {gun_error, ConnPid, Reason} ->
            {discard, {error, {gun_error, Reason}}}
    after Timeout ->
        {discard, {error, timeout}}
    end.

%% @private 构造响应元信息
mk_meta(Status, Headers) -> #{status => Status, headers => Headers}.

%% @private 接收错误响应 body（保留响应头）
%% 返回 {error, {http_error, Status, Body, Headers}}，供上层提取 Retry-After。
receive_error_body_meta(ConnPid, StreamRef, Status, Acc, Headers, Timeout) ->
    receive
        {gun_data, ConnPid, StreamRef, fin, Data} ->
            {reuse, {error, {http_error, Status, <<Acc/binary, Data/binary>>, Headers}}};
        {gun_data, ConnPid, StreamRef, nofin, Data} ->
            receive_error_body_meta(ConnPid, StreamRef, Status, <<Acc/binary, Data/binary>>, Headers, Timeout);
        {gun_error, ConnPid, StreamRef, Reason} ->
            {discard, {error, {gun_error, Reason}}};
        {gun_error, ConnPid, Reason} ->
            {discard, {error, {gun_error, Reason}}}
    after Timeout ->
        %% 正文没读完：连接上还挂着半截响应，不能复用
        {discard, {error, {http_error, Status, Acc, Headers}}}
    end.

%% @private 接收错误响应的 body 数据
%%
%% HTTP 状态码 >= 400 时，收集完整错误 body 后返回 {error, {http_error, Status, Body}}。
receive_error_body(ConnPid, StreamRef, Status, Acc, Timeout) ->
    receive
        {gun_data, ConnPid, StreamRef, fin, Data} ->
            {reuse, {error, {http_error, Status, <<Acc/binary, Data/binary>>}}};
        {gun_data, ConnPid, StreamRef, nofin, Data} ->
            receive_error_body(ConnPid, StreamRef, Status, <<Acc/binary, Data/binary>>, Timeout);
        {gun_error, ConnPid, StreamRef, Reason} ->
            {discard, {error, {gun_error, Reason}}};
        {gun_error, ConnPid, Reason} ->
            {discard, {error, {gun_error, Reason}}}
    after Timeout ->
        {discard, {error, {http_error, Status, Acc}}}
    end.

%% @private 流式接收循环
%%
%% 每收到一个数据块调用 Handler(Data, Acc)：
%% - 返回 {continue, NewAcc}：继续接收
%% - 返回 {done, FinalAcc}：取消流并返回结果
%%
%% 非 2xx 时把错误正文读到 fin（上限 ?MAX_STREAM_ERROR_BODY），返回与
%% request_meta 同形的 {http_error, Status, Body, Headers}，上层据此分类
%% 401 / 429 / 5xx、解析 Retry-After。
stream_receive_loop(#{conn := ConnPid, ref := StreamRef, handler := Handler,
                      fwd := FwdHeaders} = S, Acc) ->
    receive
        {gun_response, ConnPid, StreamRef, fin, Status, Headers}
          when Status >= 200, Status < 300 ->
            {reuse, {ok, forward_headers(FwdHeaders, Handler, Headers, Acc)}};
        {gun_response, ConnPid, StreamRef, fin, Status, Headers} ->
            {reuse, {error, {http_error, Status, <<>>, Headers}}};
        {gun_response, ConnPid, StreamRef, nofin, Status, Headers}
          when Status >= 200, Status < 300 ->
            Acc1 = forward_headers(FwdHeaders, Handler, Headers, Acc),
            stream_receive_loop(S, Acc1);
        {gun_response, ConnPid, StreamRef, nofin, Status, Headers} ->
            stream_error_body(S, Status, Headers, <<>>);

        {gun_data, ConnPid, StreamRef, fin, Data} ->
            case Handler(Data, Acc) of
                {continue, FinalAcc} -> {reuse, {ok, FinalAcc}};
                {done, FinalAcc} -> {reuse, {ok, FinalAcc}}
            end;
        {gun_data, ConnPid, StreamRef, nofin, Data} ->
            case Handler(Data, Acc) of
                {continue, NewAcc} ->
                    %% 首块正文已到：首字节时限就此作废
                    stream_receive_loop(S#{first_byte => infinity}, NewAcc);
                {done, FinalAcc} ->
                    %% 提前结束：服务端还在发，连接不能复用
                    {discard, {ok, FinalAcc}}
            end;

        {gun_error, ConnPid, StreamRef, Reason} ->
            {discard, {error, {gun_error, Reason}}};
        {gun_error, ConnPid, Reason} ->
            {discard, {error, {gun_error, Reason}}}
    after wait_ms(S) ->
        {discard, {error, timeout_reason(S)}}
    end.

%% @private 读流式错误响应的正文（限长）
stream_error_body(#{conn := ConnPid, ref := StreamRef} = S, Status, Headers, Acc) ->
    receive
        {gun_data, ConnPid, StreamRef, fin, Data} ->
            {reuse, {error, {http_error, Status, <<Acc/binary, Data/binary>>, Headers}}};
        {gun_data, ConnPid, StreamRef, nofin, Data} ->
            Body = <<Acc/binary, Data/binary>>,
            case byte_size(Body) > ?MAX_STREAM_ERROR_BODY of
                true ->
                    %% 超长：截断返回，连接上还有没读完的正文，丢弃
                    {discard, {error, {http_error, Status,
                                       binary:part(Body, 0, ?MAX_STREAM_ERROR_BODY),
                                       Headers}}};
                false ->
                    stream_error_body(S, Status, Headers, Body)
            end;
        {gun_error, ConnPid, StreamRef, _Reason} ->
            {discard, {error, {http_error, Status, Acc, Headers}}};
        {gun_error, ConnPid, _Reason} ->
            {discard, {error, {http_error, Status, Acc, Headers}}}
    after wait_ms(S) ->
        {discard, {error, {http_error, Status, Acc, Headers}}}
    end.

%% @private 本次 receive 最多等多久：空闲超时、总时限、首字节时限取小
wait_ms(#{idle := Idle} = S) ->
    Now = erlang:monotonic_time(millisecond),
    lists:min([Idle | [max(0, D - Now) || D <- [maps:get(deadline, S, infinity),
                                                 maps:get(first_byte, S, infinity)],
                                          D =/= infinity]]).

%% @private 超时原因：总时限到了是 stream_timeout，首字节时限到了是
%% first_byte_timeout，否则是空闲超时 timeout
timeout_reason(S) ->
    Now = erlang:monotonic_time(millisecond),
    Passed = fun(K) ->
        case maps:get(K, S, infinity) of
            infinity -> false;
            D -> Now >= D
        end
    end,
    case {Passed(deadline), Passed(first_byte)} of
        {true, _} -> stream_timeout;
        {false, true} -> first_byte_timeout;
        _ -> timeout
    end.

deadline(infinity) -> infinity;
deadline(Ms) when is_integer(Ms), Ms > 0 -> erlang:monotonic_time(millisecond) + Ms.

%% @private 将响应头以 {http_headers, Headers} 传给 Handler（仅 forward_headers 开启时）
forward_headers(false, _Handler, _Headers, Acc) ->
    Acc;
forward_headers(true, Handler, Headers, Acc) ->
    case Handler({http_headers, Headers}, Acc) of
        {continue, NewAcc} -> NewAcc;
        {done, NewAcc} -> NewAcc
    end.

%% @private 从 URL 中提取路径和查询字符串
%%
%% 使用 uri_string:parse/1 解析 URL，空路径默认为 "/"。
parse_path_and_query(Url) ->
    case uri_string:parse(Url) of
        #{path := Path} = Parsed ->
            Query = maps:get(query, Parsed, <<>>),
            PathBin = case Path of
                <<>> -> <<"/">>;
                P -> beamai_utils:to_binary(P)
            end,
            {PathBin, beamai_utils:to_binary(Query)};
        _ ->
            {<<"/">>, <<>>}
    end.

%% @private 准备请求头（确保包含 User-Agent）
prepare_headers(Headers) ->
    %% 确保有 User-Agent
    HasUA = lists:any(fun({K, _}) ->
        string:lowercase(K) =:= <<"user-agent">>
    end, Headers),
    case HasUA of
        true -> Headers;
        false -> [{<<"user-agent">>, <<"BeamAI/1.0 Gun/2.1">>} | Headers]
    end.

