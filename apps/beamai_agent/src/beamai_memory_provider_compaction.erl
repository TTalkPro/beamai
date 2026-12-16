%%%-------------------------------------------------------------------
%%% @doc 压缩记忆 Provider：token 超限时微压缩 → 摘要 → 丢最老
%%%
%%% 实现 `beamai_memory_provider`，开箱即用的**压缩策略层**（对照 clj-agent
%%% compaction-filter 的三段式降级）。与 `beamai_memory_provider_default` 的滑动
%%% 窗口平级：都包一个 `beamai_chat_memory` store，底层**始终持久全量历史**，
%%% 只在 `prepare/3`（发送给 LLM 前）变换视图。
%%%
%%% == 用法 ==
%%%
%%% ```
%%% %% Agent 一行配置（推荐）：用 agent 自己的 llm 做摘要器
%%% {ok, Agent} = beamai_agent:new(#{llm => LlmConfig,
%%%                                  memory => {compaction, #{threshold => 8000}}}),
%%% %% 关闭摘要（只微压缩 + 丢最老，不花摘要调用）：
%%% memory => {compaction, #{threshold => 8000, summarizer => undefined}}
%%% %% 自带摘要器 / 指定存储后端：
%%% Provider = beamai_memory_provider_compaction:new(Store, #{summarizer => fun(T) -> ... end}),
%%% beamai_agent:new(#{memory => Provider, ...})
%%% '''
%%%
%%% == 三段式降级（估算超过 threshold 时依次尝试） ==
%%%
%%%   1. **微压缩**：掐长工具结果（超过 tool_result_limit 的内容留头去尾），重估；
%%%   2. **摘要**：把 system 之后、这一轮用户消息之前的最大安全前缀换成一条摘要
%%%      消息（user 角色、带 `compaction => summary' 标记）。**安全切点**不拆
%%%      tool 调用 / 结果配对，也**永远不吞这一轮的用户原话**（last-user 保护，
%%%      对照 clj-agent 的 `:keep-last-user?`）。摘要结果按"前缀 hash 未变"缓存
%%%      （共享 ETS，键为 conversation_id），命中缓存不重调摘要器；
%%%   3. **丢最老**：摘要没开 / 摘要失败 / 摘要后仍超 → 按安全段丢最老，用户原话
%%%      在被丢段里时按原次序钉在头部（不丢）。
%%%
%%% 摘要器连续失败 max_summary_failures（缺省 3）次 → 该会话停用摘要（仍可
%%% 微压缩 + 丢最老兜底），成功一次即清零。
%%%
%%% token 估算缺省用字节数启发式（约 `字节数/3`，中文近似 1 token/字、英文略
%%% 保守偏高），要精确计数请传 `estimator => fun((Messages) -> tokens())'。
%%%
%%% @end
%%%-------------------------------------------------------------------
-module(beamai_memory_provider_compaction).

-behaviour(beamai_memory_provider).

%% 构造
-export([new/2, new/3]).
%% beamai_memory_provider 回调
-export([history/2, append/3, prepare/3, clear/2]).
%% 内置摘要器
-export([chat_summarizer/1, chat_summarizer/2]).

-define(CACHE_NAME, beamai_compaction_cache).
-define(DEFAULT_THRESHOLD, 8000).
-define(DEFAULT_TOOL_RESULT_LIMIT, 3000).
-define(DEFAULT_MAX_FAILURES, 3).
-define(MSG_OVERHEAD_TOKENS, 8).
-define(TRIM_CHARS, 400).

-define(SUMMARIZE_PROMPT,
    <<"你是对话摘要器。把给定对话记录压缩成一段简明摘要，必须保留：用户的全部诉求与约束、"/utf8,
      "已做出的决定、关键事实与数据、未完成的事项。不要评价、不要补充对话之外的内容。"/utf8,
      "用对话原本的语言书写，不超过 500 字。"/utf8>>).

-type store() :: beamai_chat_memory:handle().
-type message() :: beamai_message:message().
-type ref() :: {store(), store(), map()}.

%%====================================================================
%% 构造 API
%%====================================================================

%% @doc 包指定存储后端的压缩 provider（摘要缓存用共享 ETS）。
%%
%% Opts（全部可选）：
%%   threshold => pos_integer()        超过（估算 token）才开始压缩，缺省 8000
%%   summarizer => fun | undefined     fun((Transcript) -> SummaryText)；缺省
%%                                     undefined（不摘要，只微压缩 + 丢最老）。
%%                                     Agent 配置路径缺省 auto（用 agent 的 llm）
%%   estimator => fun                   fun((Messages) -> Tokens)，缺省字节启发式
%%   max_transcript_tokens => N        送摘要器的前缀上限，缺省 max(2000, threshold/2)
%%   tool_result_limit => N            微压缩掐工具结果的字节上限，缺省 3000
%%   max_summary_failures => N         摘要连续失败停用阈值，缺省 3
-spec new(store(), map() | pos_integer()) -> beamai_memory_provider:provider().
new(Store, Opts) ->
    new(Store, ensure_cache(), Opts).

%% @doc 同 new/2，显式指定摘要缓存 store（须实现 beamai_chat_memory）。
-spec new(store(), store(), map() | pos_integer()) -> beamai_memory_provider:provider().
new(Store, Cache, Opts) when is_map(Opts) ->
    {?MODULE, {Store, Cache, Opts}};
new(Store, Cache, Threshold) when is_integer(Threshold), Threshold > 0 ->
    new(Store, Cache, #{threshold => Threshold}).

%%====================================================================
%% beamai_memory_provider 回调
%%====================================================================

-spec history(ref(), binary()) -> [message()].
history({Store, _Cache, _Opts}, ConvId) ->
    beamai_chat_memory:mem_get(Store, ConvId).

-spec append(ref(), binary(), [message()]) -> ok.
append({Store, _Cache, _Opts}, ConvId, Msgs) ->
    beamai_chat_memory:mem_add(Store, ConvId, Msgs).

-spec clear(ref(), binary()) -> ok.
clear({Store, Cache, _Opts}, ConvId) ->
    beamai_chat_memory:mem_clear(Store, ConvId),
    beamai_chat_memory:mem_clear(Cache, ConvId).

-spec prepare(ref(), binary(), [message()]) -> [message()].
prepare({_Store, _Cache, _Opts} = Ref, ConvId, Messages) ->
    #{opts := Opts} = ref_map(Ref),
    Thr = threshold(Opts),
    case estimate(Messages, Opts) of
        Est when Est =< Thr -> Messages;
        _Over -> compact(Ref, ConvId, Messages, Thr)
    end.

%%====================================================================
%% 内置摘要器
%%====================================================================

%% @doc 用一个 ChatModel 配置构造摘要器 fun((Transcript) -> SummaryText)。
%%
%% 摘要失败（调用出错 / 空回复）抛 error({summary_failed, Reason})——provider
%% 会捕获并计入连续失败，随后退回"丢最老"，不会让请求挂掉。
-spec chat_summarizer(beamai_chat_model:config()) -> fun((binary()) -> binary()).
chat_summarizer(LlmConfig) ->
    chat_summarizer(LlmConfig, #{}).

%% @doc 同 chat_summarizer/1，ChatOpts 透传 beamai_chat_model:chat/3
%% （temperature / max_tokens / 重试参数等单次调用选项）。
-spec chat_summarizer(beamai_chat_model:config(), map()) -> fun((binary()) -> binary()).
chat_summarizer(LlmConfig, ChatOpts) ->
    fun(Transcript) when is_binary(Transcript) ->
        Messages = [#{role => system, content => ?SUMMARIZE_PROMPT},
                    #{role => user, content => Transcript}],
        case beamai_chat_model:chat(LlmConfig, Messages, ChatOpts) of
            {ok, Resp} ->
                case beamai_chat_response:content(Resp) of
                    Summary when is_binary(Summary), byte_size(Summary) > 0 ->
                        Summary;
                    _ ->
                        erlang:error({summary_failed, empty_response})
                end;
            {error, Reason} ->
                erlang:error({summary_failed, Reason})
        end
    end.

%%====================================================================
%% 内部函数 - 三段式降级
%%====================================================================

ref_map({Store, Cache, Opts}) ->
    #{store => Store, cache => Cache, opts => Opts}.

threshold(Opts) ->
    maps:get(threshold, Opts, ?DEFAULT_THRESHOLD).

compact({_Store, _Cache, _Opts} = Ref, ConvId, Messages, Thr) ->
    #{opts := Opts, cache := Cache, store := Store} = ref_map(Ref),
    Micro = micro(Messages, Opts),
    case estimate(Micro, Opts) of
        Est when Est =< Thr ->
            Micro;
        _Over ->
            case summarizer_enabled(Opts, Cache, ConvId) of
                false ->
                    drop_oldest(Micro, Thr, Opts);
                true ->
                    case cached_view(Cache, Store, ConvId, Micro, Thr, Opts) of
                        {ok, View} -> View;
                        miss -> summarize_view(Ref, ConvId, Micro, Thr)
                    end
            end
    end.

%% @private 摘要器是否可用（配置在且该会话未触发连续失败熔断）
summarizer_enabled(Opts, Cache, ConvId) ->
    case maps:get(summarizer, Opts, undefined) of
        F when is_function(F, 1) ->
            Max = maps:get(max_summary_failures, Opts, ?DEFAULT_MAX_FAILURES),
            Entry = cache_get(Cache, ConvId),
            maps:get(failures, Entry, 0) < Max;
        _ ->
            false
    end.

%% @private 摘要缓存命中（前缀 hash 未变）→ 直接复用摘要视图，不重调摘要器
cached_view(Cache, _Store, ConvId, Messages, Thr, Opts) ->
    Entry = cache_get(Cache, ConvId),
    case maps:find(prefix_hash, Entry) of
        {ok, PrefixHash} ->
            PrefixN = maps:get(prefix_n, Entry),
            case length(Messages) >= PrefixN
                 andalso erlang:phash2(lists:sublist(Messages, PrefixN)) =:= PrefixHash of
                true ->
                    View = lists:sublist(Messages, maps:get(head, Entry))
                           ++ [maps:get(summary_msg, Entry)]
                           ++ maps:get(pinned, Entry, [])
                           ++ lists:nthtail(PrefixN, Messages),
                    {ok, maybe_drop(View, Thr, Opts)};
                false ->
                    miss
            end;
        error ->
            miss
    end.

maybe_drop(View, Thr, Opts) ->
    case estimate(View, Opts) of
        Est when Est > Thr -> drop_oldest(View, Thr, Opts);
        _ -> View
    end.

%% @private 摘要路径：换掉 system 之后、本轮用户消息之前的最大安全前缀
summarize_view({_Store, Cache, Opts}, ConvId, Messages, Thr) ->
    Opts0 = Opts,
    Head = leading_systems(Messages),
    case last_user_index(Messages) of
        undefined ->
            %% 没有用户消息（不完整的调用）：只丢最老兜底
            drop_oldest(Messages, Thr, Opts);
        LastUserIdx ->
            Budget = maps:get(max_transcript_tokens, Opts0,
                              max(2000, Thr div 2)),
            case find_cut(Messages, Head, LastUserIdx, Budget, Opts0) of
                none ->
                    drop_oldest(Messages, Thr, Opts0);
                Cut ->
                    Transcript = render_transcript(Messages, Head, Cut),
                    Summarizer = maps:get(summarizer, Opts0),
                    try {ok, Summarizer(Transcript)} of
                        {ok, Summary} when is_binary(Summary), byte_size(Summary) > 0 ->
                            summary_result({_Store, Cache, Opts0}, ConvId, Messages,
                                           Head, Cut, Summary, Thr)
                    catch
                        _Class:_Reason ->
                            record_failure(Cache, ConvId),
                            drop_oldest(Messages, Thr, Opts0)
                    end
            end
    end.

%% @private 摘要成功：头部（system）+ 摘要消息 + 尾部（本轮用户消息起全部保留）
summary_result({_Store, Cache, Opts}, ConvId, Messages, Head, Cut, Summary, Thr) ->
    SummaryMsg = #{role => user,
                   content => <<"[context-summary] ", Summary/binary>>,
                   compaction => summary},
    Merged = lists:sublist(Messages, Head) ++ [SummaryMsg]
             ++ lists:nthtail(Cut, Messages),
    View = maybe_drop(Merged, Thr, Opts),
    cache_put(Cache, ConvId,
              #{prefix_n => Cut,
                prefix_hash => erlang:phash2(lists:sublist(Messages, Cut)),
                head => Head,
                summary_msg => SummaryMsg,
                failures => 0}),
    View.

record_failure(Cache, ConvId) ->
    Entry = cache_get(Cache, ConvId),
    cache_put(Cache, ConvId,
              Entry#{failures => maps:get(failures, Entry, 0) + 1}).

%% @private 找摘要切点：本轮用户消息之前的最大安全切点（且前缀预算装得下）
find_cut(Messages, Head, LastUserIdx, Budget, Opts) ->
    find_cut_from(Messages, LastUserIdx, Head, Budget, Opts).

find_cut_from(_Messages, Cut, Head, _Budget, _Opts) when Cut =< Head ->
    none;
find_cut_from(Messages, Cut, Head, Budget, Opts) ->
    case safe_cut(Messages, Cut) of
        false ->
            find_cut_from(Messages, Cut - 1, Head, Budget, Opts);
        true ->
            case estimate(transcript(Messages, Head, Cut), Opts) =< Budget of
                true -> Cut;
                false -> find_cut_from(Messages, Cut - 1, Head, Budget, Opts)
            end
    end.

%% @private 切点安全：不落在 tool 结果上、不把带 tool_calls 的 assistant 切在头
safe_cut(Messages, Cut) ->
    Len = length(Messages),
    Cut >= 1 andalso Cut < Len
    andalso not is_role(lists:nth(Cut + 1, Messages), tool)
    andalso not has_tool_calls(lists:nth(Cut, Messages)).

%%====================================================================
%% 内部函数 - 丢最老（兜底）
%%====================================================================

%% @private 按安全段丢最老，直到估算 < threshold；至少留 system 之后的最后一条。
%% 这一轮的用户原话在被丢段里时不丢，按原次序钉在头部（last-user 保护）。
drop_oldest(Messages, Thr, Opts) ->
    drop_loop(Messages, Thr, Opts, 0).

%% @private PinnedCount = 已钉住（护住）的消息条数——它们就**留在前缀里**
%% （system 之后、原次序），所以这里只记条数，不再把消息拼一遍（拼两遍会重复）。
drop_loop(Messages, Thr, Opts, PinnedCount) ->
    Head = leading_systems(Messages),
    Floor = Head + PinnedCount,
    Len = length(Messages),
    case estimate(Messages, Opts) =< Thr orelse Len =< Floor + 1 of
        true ->
            Messages;
        false ->
            case first_safe_cut(Messages, Floor + 1) of
                none ->
                    Messages;
                Cut ->
                    Removed = lists:sublist(Messages, Floor + 1, Cut - Floor),
                    LastUser = last_real_user(Messages),
                    NewPins = [M || M <- Removed, is_real_user(M), M =:= LastUser],
                    NewCount = PinnedCount + length(NewPins),
                    New = lists:sublist(Messages, Floor) ++ NewPins
                          ++ lists:nthtail(Cut, Messages),
                    %% 没净进展（全是被钉住的消息）→ 停，不空转
                    case length(New) >= Len andalso NewCount =:= PinnedCount of
                        true -> Messages;
                        false -> drop_loop(New, Thr, Opts, NewCount)
                    end
            end
    end.

%% @private Floor 之后第一个安全切点（不含 Len——至少留一条）
first_safe_cut(Messages, From) ->
    Len = length(Messages),
    first_safe_cut(Messages, From, Len - 1).

first_safe_cut(_Messages, From, To) when From > To ->
    none;
first_safe_cut(Messages, Cut, To) ->
    case safe_cut(Messages, Cut) of
        true -> Cut;
        false -> first_safe_cut(Messages, Cut + 1, To)
    end.

%%====================================================================
%% 内部函数 - 微压缩
%%====================================================================

%% @private 掐长工具结果（留头去尾，中段用省略标记）；其余消息原样
micro(Messages, Opts) ->
    Limit = maps:get(tool_result_limit, Opts, ?DEFAULT_TOOL_RESULT_LIMIT),
    [micro_msg(M, Limit) || M <- Messages].

micro_msg(#{role := tool, content := Content} = M, Limit)
  when is_binary(Content), byte_size(Content) > Limit ->
    M#{content => trim_middle(Content, Limit)};
micro_msg(M, _Limit) ->
    M.

%% @private 留 3/4 头 + 1/4 尾（按字符切，不撕开 UTF-8 多字节序列）
trim_middle(Content, Limit) ->
    HeadLen = max(1, Limit * 3 div 4),
    TailLen = max(1, Limit div 4),
    try
        Chars = unicode:characters_to_list(Content),
        case length(Chars) of
            N when N > HeadLen + TailLen ->
                Head = lists:sublist(Chars, HeadLen),
                Tail = lists:nthtail(N - TailLen, Chars),
                Omitted = N - HeadLen - TailLen,
                unicode:characters_to_binary(
                  [Head, "\n…[工具结果过长，已截断 ", integer_to_binary(Omitted),
                   " 字符]…\n", Tail]);
            _ ->
                Content
        end
    catch
        _:_ ->
            %% 非 UTF-8 内容：按字节切（不完美，但不至于崩）
            HeadB = binary:part(Content, 0, HeadLen),
            TailB = binary:part(Content, byte_size(Content) - TailLen, TailLen),
            <<HeadB/binary, "\n…[工具结果过长，已截断]…\n"/utf8, TailB/binary>>
    end.

%%====================================================================
%% 内部函数 - token 估算（缺省：字节数启发式）
%%====================================================================

estimate(Messages, Opts) when is_list(Messages) ->
    case maps:get(estimator, Opts, undefined) of
        F when is_function(F, 1) -> F(Messages);
        _ -> default_estimate(Messages)
    end.

default_estimate(Messages) ->
    lists:sum([?MSG_OVERHEAD_TOKENS + max(1, msg_bytes(M) div 3) || M <- Messages]).

msg_bytes(#{content := Content} = M) ->
    content_bytes(Content) + tool_calls_bytes(M);
msg_bytes(_) ->
    0.

content_bytes(Content) when is_binary(Content) ->
    byte_size(Content);
content_bytes(null) -> 0;
content_bytes(undefined) -> 0;
content_bytes(Parts) when is_list(Parts) ->
    lists:sum([part_bytes(P) || P <- Parts, is_map(P)]);
content_bytes(_) ->
    0.

part_bytes(#{type := text, text := T}) when is_binary(T) -> byte_size(T);
part_bytes(#{type := image}) -> 6000;   %% 图像按 ~2000 token 保守估
part_bytes(_) -> 1500.                  %% 其他媒体 / 文档部件

tool_calls_bytes(#{tool_calls := TCs}) when is_list(TCs) ->
    lists:sum([args_bytes(TC) || TC <- TCs, is_map(TC)]);
tool_calls_bytes(_) ->
    0.

args_bytes(#{function := #{arguments := A}}) when is_binary(A) ->
    byte_size(A) + 16;
args_bytes(#{arguments := A}) when is_binary(A) ->
    byte_size(A) + 16;
args_bytes(_) ->
    16.

%%====================================================================
%% 内部函数 - 摘要记录（transcript 渲染）
%%====================================================================

transcript(Messages, Head, Cut) ->
    %% 送估算时当作一条 user 消息
    [#{role => user, content => render_transcript(Messages, Head, Cut)}].

render_transcript(Messages, Head, Cut) ->
    Segment = lists:sublist(Messages, Head + 1, Cut - Head),
    Lines = [render_line(M) || M <- Segment],
    unicode:characters_to_binary(lists:join($\n, [L || L <- Lines, L =/= <<>>])).

render_line(#{role := Role, content := Content})
  when Role =:= user; Role =:= assistant; Role =:= system, is_binary(Content) ->
    Label = case Role of user -> <<"用户"/utf8>>; assistant -> <<"助手"/utf8>>; _ -> <<"系统"/utf8>> end,
    <<Label/binary, ": ", (trim_tail(Content))/binary>>;
render_line(#{role := assistant, tool_calls := TCs}) ->
    Calls = [[<<"调用 "/utf8, (call_name(TC))/binary, "(", (call_args(TC))/binary, ")">>]
             || TC <- TCs],
    <<"助手"/utf8, (unicode:characters_to_binary(lists:join("; ", lists:flatten(Calls))))/binary>>;
render_line(#{role := tool} = M) ->
    Name = maps:get(name, M, <<"tool">>),
    <<"工具 "/utf8, Name/binary, " 返回: "/utf8, (trim_tail(maps:get(content, M, <<>>)))/binary>>;
render_line(_) ->
    <<>>.

trim_tail(Content) when is_binary(Content) ->
    try
        Chars = unicode:characters_to_list(Content),
        case length(Chars) > ?TRIM_CHARS of
            true ->
                unicode:characters_to_binary(
                  [lists:sublist(Chars, ?TRIM_CHARS), <<"…"/utf8>>]);
            false ->
                Content
        end
    catch
        _:_ -> Content
    end;
trim_tail(_) ->
    <<>>.

call_name(#{function := #{name := N}}) when is_binary(N) -> N;
call_name(_) -> <<"tool">>.

call_args(#{function := #{arguments := A}}) when is_binary(A) ->
    trim_tail(A);
call_args(_) ->
    <<>>.

%%====================================================================
%% 内部函数 - 消息判定
%%====================================================================

leading_systems(Messages) ->
    length(lists:takewhile(fun(M) -> is_role(M, system) end, Messages)).

is_role(#{role := Role}, Role) -> true;
is_role(_, _) -> false.

has_tool_calls(#{tool_calls := TCs}) when is_list(TCs) -> TCs =/= [];
has_tool_calls(_) ->
    false.

%% @doc "真正的用户消息"：user 角色、且不是压缩摘要（摘要也标 user 角色，
%% 但带 compaction => summary 标记）
is_real_user(#{role := user, content := _} = M) ->
    not maps:is_key(compaction, M);
is_real_user(_) ->
    false.

last_real_user(Messages) ->
    case lists:filter(fun is_real_user/1, Messages) of
        [] -> undefined;
        Users -> lists:last(Users)
    end.

last_user_index(Messages) ->
    LastUser = last_real_user(Messages),
    last_user_index(Messages, LastUser, 0, undefined).

last_user_index([], _LastUser, _I, Acc) ->
    Acc;
last_user_index([M | Rest], LastUser, I, Acc) ->
    case is_real_user(M) andalso M =:= LastUser of
        true -> last_user_index(Rest, LastUser, I + 1, I);
        false -> last_user_index(Rest, LastUser, I + 1, Acc)
    end.

%%====================================================================
%% 内部函数 - 摘要缓存（共享 ETS，懒启动单例）
%%====================================================================

cache_get(Cache, ConvId) ->
    {Mod, Ref} = Cache,
    case Mod:mem_get(Ref, ConvId) of
        [] -> #{};
        Entries -> lists:last(Entries)
    end.

cache_put(Cache, ConvId, Entry) ->
    %% 缓存条目是 provider 私有的不透明 map（不是聊天消息），只经
    %% beamai_chat_memory 的调度 API 存取，不对类型契约做任何假设。
    {Mod, Ref} = Cache,
    Mod:mem_clear(Ref, ConvId),
    Mod:mem_add(Ref, ConvId, [Entry]),
    ok.

%% @private 确保共享摘要缓存 store 运行（幂等、单例；模式同默认会话 store）
ensure_cache() ->
    Name = ?CACHE_NAME,
    case whereis(Name) of
        Pid when is_pid(Pid) ->
            beamai_chat_memory_ets:handle(Name);
        undefined ->
            case whereis(beamai_agent_sup) of
                SupPid when is_pid(SupPid) ->
                    beamai_agent_sup:ensure_store(Name);
                undefined ->
                    logger:warning(
                      "beamai_agent app not started; falling back to unsupervised "
                      "orphan compaction cache ~p.", [Name]),
                    case beamai_chat_memory_ets:start_link(Name) of
                        {ok, Pid} -> unlink(Pid);
                        {error, {already_started, _Pid}} -> ok
                    end,
                    beamai_chat_memory_ets:handle(Name)
            end
    end.
