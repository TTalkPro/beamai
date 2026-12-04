%%%-------------------------------------------------------------------
%%% @doc 会话消息存储 - ETS 内存实现（默认后端）
%%%
%%% 基于 ETS 表的 beamai_chat_memory 实现，按 conversation_id 追加存储
%%% 会话消息。进程持有 ETS 表所有权，进程退出表自动回收。
%%%
%%% 存储结构：ordered_set，逐条存储 `{{ConvId, Seq}, message()}'，Seq 从 0
%%% 单调递增。
%%%
%%% - 追加：O(新消息数)。以前整段历史存成一个 value，每次追加都要把整段读出来、
%%%   再整段写回，历史越长越慢。
%%% - 读：在**调用方进程**直接 `ets:select'（表是 named + protected +
%%%   read_concurrency），不经 gen_server，也省掉一次 server→调用方的整段拷贝。
%%%   ordered_set 上键前缀绑定的 select 只遍历本会话的区间。
%%% - 写（追加 / 清除）仍经 gen_server 串行，保证 Seq 不冲突。
%%%
%%% 选项 `max_messages => N'：每个会话只保留最近 N 条，超出的从最老的删起。
%%% 删完后若开头是 role=tool 的消息（它对应的 assistant tool_calls 已被删掉），
%%% 一并删去，避免 provider 拒收孤立的工具结果。缺省不限。
%%%
%%% 句柄：`{beamai_chat_memory_ets, Name}'，Name 同时是注册名和 ETS 表名。
%%%
%%% @end
%%%-------------------------------------------------------------------
-module(beamai_chat_memory_ets).

-behaviour(gen_server).
-behaviour(beamai_chat_memory).

%% API
-export([start_link/1, start_link/2, stop/1, handle/1]).

%% beamai_chat_memory 回调
-export([mem_get/2, mem_add/3, mem_clear/2]).

%% gen_server 回调
-export([init/1, handle_call/3, handle_cast/2, terminate/2]).

-type message() :: beamai_message:message().

-record(state, {table :: atom(), max_messages :: pos_integer() | infinity}).

%%====================================================================
%% API
%%====================================================================

%% @doc 启动 ETS 会话存储，返回 {ok, Pid}
%%
%% Name 同时作为 gen_server 注册名、ETS 表名和句柄 Ref。
-spec start_link(atom()) -> {ok, pid()} | {error, term()}.
start_link(Name) ->
    start_link(Name, #{}).

%% @doc 启动 ETS 会话存储（带选项）
%%
%% Opts：`max_messages => pos_integer() | infinity'（每会话保留条数，缺省 infinity）
-spec start_link(atom(), map()) -> {ok, pid()} | {error, term()}.
start_link(Name, Opts) ->
    gen_server:start_link({local, Name}, ?MODULE, [Name, Opts], []).

%% @doc 停止会话存储
-spec stop(atom()) -> ok.
stop(Name) ->
    gen_server:stop(Name).

%% @doc 构造 beamai_chat_memory 句柄
-spec handle(atom()) -> beamai_chat_memory:handle().
handle(Name) ->
    {?MODULE, Name}.

%%====================================================================
%% beamai_chat_memory 回调
%%====================================================================

%% @doc 读会话历史（正序）。在调用方进程直接读表，不经 gen_server。
-spec mem_get(atom(), binary()) -> [message()].
mem_get(Name, ConvId) ->
    try ets:select(Name, [{{{ConvId, '_'}, '$1'}, [], ['$1']}])
    catch error:badarg -> []   %% 表不存在（store 未启动 / 已停止）
    end.

-spec mem_add(atom(), binary(), [message()]) -> ok.
mem_add(_Name, _ConvId, []) ->
    ok;
mem_add(Name, ConvId, Msgs) ->
    gen_server:call(Name, {mem_add, ConvId, Msgs}).

-spec mem_clear(atom(), binary()) -> ok.
mem_clear(Name, ConvId) ->
    gen_server:call(Name, {mem_clear, ConvId}).

%%====================================================================
%% gen_server 回调
%%====================================================================

init([Name, Opts]) ->
    Table = ets:new(Name, [ordered_set, protected, named_table,
                           {read_concurrency, true}]),
    {ok, #state{table = Table,
                max_messages = maps:get(max_messages, Opts, infinity)}}.

handle_call({mem_add, ConvId, NewMsgs}, _From,
            #state{table = T, max_messages = Max} = State) ->
    Seq0 = next_seq(T, ConvId),
    {Objects, SeqN} = lists:mapfoldl(
        fun(Msg, Seq) -> {{{ConvId, Seq}, Msg}, Seq + 1} end, Seq0, NewMsgs),
    true = ets:insert(T, Objects),
    trim(T, ConvId, SeqN, Max),
    {reply, ok, State};
handle_call({mem_clear, ConvId}, _From, #state{table = T} = State) ->
    ets:select_delete(T, [{{{ConvId, '_'}, '_'}, [], [true]}]),
    {reply, ok, State};
handle_call({mem_get, ConvId}, _From, #state{table = T} = State) ->
    %% 兼容：老调用方直接 gen_server:call 读
    {reply, ets:select(T, [{{{ConvId, '_'}, '$1'}, [], ['$1']}]), State};
handle_call(_Req, _From, State) ->
    {reply, {error, unknown_request}, State}.

handle_cast(_Msg, State) ->
    {noreply, State}.

terminate(_Reason, _State) ->
    ok.

%%====================================================================
%% 内部函数
%%====================================================================

%% @private 下一个序号：本会话区间的最后一个键 + 1
%%
%% Erlang 项序里整数 < 列表，`{ConvId, []}' 排在本会话所有 `{ConvId, Seq}' 之后、
%% 下一个会话之前，ets:prev 即取到本会话最大的 Seq。
next_seq(T, ConvId) ->
    case ets:prev(T, {ConvId, []}) of
        {ConvId, Seq} when is_integer(Seq) -> Seq + 1;
        _ -> 0
    end.

%% @private 只保留最近 Max 条；裁剪后开头的孤立 tool 结果一并删除
trim(_T, _ConvId, _SeqN, infinity) ->
    ok;
trim(T, ConvId, SeqN, Max) when SeqN > Max ->
    Cutoff = SeqN - Max,
    ets:select_delete(T, [{{{ConvId, '$1'}, '_'}, [{'<', '$1', Cutoff}], [true]}]),
    drop_leading_tool_results(T, ConvId, Cutoff);
trim(_T, _ConvId, _SeqN, _Max) ->
    ok.

drop_leading_tool_results(T, ConvId, Seq) ->
    case ets:lookup(T, {ConvId, Seq}) of
        [{_, #{role := tool}}] ->
            ets:delete(T, {ConvId, Seq}),
            drop_leading_tool_results(T, ConvId, Seq + 1);
        _ ->
            ok
    end.
