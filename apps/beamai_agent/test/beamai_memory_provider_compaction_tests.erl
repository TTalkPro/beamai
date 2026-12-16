%%%-------------------------------------------------------------------
%%% @doc beamai_memory_provider_compaction 单元测试
%%%
%%% 重点覆盖：三段式降级、**护住这一轮的用户原话**（对照 clj-agent 的
%%% `:keep-last-user?`）、摘要缓存命中、连续失败熔断。
%%%
%%% 测试用 `estimator => fun length/1' 把 token 估算变成消息条数，阈值即条数，
%%% 断言完全确定，不依赖字节启发式。
%%% @end
%%%-------------------------------------------------------------------
-module(beamai_memory_provider_compaction_tests).

-include_lib("eunit/include/eunit.hrl").

%%====================================================================
%% 基础行为
%%====================================================================

under_threshold_identity_test() ->
    {Store, Cache, Cleanup} = fresh_stores(),
    Provider = beamai_memory_provider_compaction:new(
                 Store, Cache, #{threshold => 100, estimator => fun length/1}),
    Msgs = [user(<<"u1">>), assistant(<<"a1">>)],
    ?assertEqual(Msgs, beamai_memory_provider:prepare(Provider, <<"c">>, Msgs)),
    Cleanup().

%%====================================================================
%% 微压缩：掐长工具结果
%%====================================================================

micro_truncates_long_tool_result_test() ->
    {Store, Cache, Cleanup} = fresh_stores(),
    Provider = beamai_memory_provider_compaction:new(
                 Store, Cache, #{threshold => 200, tool_result_limit => 200,
                                 summarizer => undefined}),
    Big = binary:copy(<<"文"/utf8>>, 5000),
    Msgs = [user(<<"原话"/utf8>>),
            assistant_tool_call(<<"c1">>),
            #{role => tool, tool_call_id => <<"c1">>, name => <<"read">>, content => Big}],
    ok = beamai_memory_provider:append(Provider, <<"c">>, Msgs),
    Sent = beamai_memory_provider:prepare(Provider, <<"c">>, Msgs),
    %% 工具结果被掐短（带截断标记），用户原话原样
    [U, _A, T] = Sent,
    ?assertEqual(<<"原话"/utf8>>, maps:get(content, U)),
    Truncated = maps:get(content, T),
    ?assert(byte_size(Truncated) < byte_size(Big)),
    ?assert(byte_size(Truncated) > 0),
    ?assert(binary:match(Truncated, <<"已截断"/utf8>>) =/= nomatch),
    %% 底层 store 仍持全量
    ?assertEqual(Msgs, beamai_memory_provider:history(Provider, <<"c">>)),
    Cleanup().

%%====================================================================
%% 丢最老（兜底）：护住这一轮的用户原话
%%====================================================================

%% 用户原话在最前，第一刀丢它前方的配对段——原话永远不丢
drop_oldest_keeps_last_user_test() ->
    {Store, Cache, Cleanup} = fresh_stores(),
    Provider = drop_provider(Store, Cache, 3),
    Msgs = [user(<<"原话"/utf8>>),
            assistant_tool_call(<<"c1">>), tool_result(<<"c1">>),
            assistant_tool_call(<<"c2">>), tool_result(<<"c2">>)],
    Sent = beamai_memory_provider:prepare(Provider, <<"c">>, Msgs),
    %% 第一对被丢（整对），原话钉在最前
    ?assertEqual([user(<<"原话"/utf8>>),
                  assistant_tool_call(<<"c2">>), tool_result(<<"c2">>)],
                 Sent),
    Cleanup().

%% 原话落在被丢段里时：钉住、按原次序补在头部，其余照丢
drop_oldest_pins_user_from_removed_range_test() ->
    {Store, Cache, Cleanup} = fresh_stores(),
    Provider = drop_provider(Store, Cache, 2),
    Msgs = [user(<<"原话"/utf8>>), assistant(<<"a1">>), assistant(<<"a2">>), assistant(<<"a3">>)],
    Sent = beamai_memory_provider:prepare(Provider, <<"c">>, Msgs),
    ?assertEqual([user(<<"原话"/utf8>>), assistant(<<"a3">>)], Sent),
    Cleanup().

%% system 置顶不丢；原话照护；没有孤儿工具结果
drop_oldest_keeps_system_test() ->
    {Store, Cache, Cleanup} = fresh_stores(),
    Provider = drop_provider(Store, Cache, 4),
    Msgs = [system(<<"sys">>), user(<<"原话"/utf8>>),
            assistant_tool_call(<<"c1">>), tool_result(<<"c1">>),
            assistant_tool_call(<<"c2">>), tool_result(<<"c2">>)],
    Sent = beamai_memory_provider:prepare(Provider, <<"c">>, Msgs),
    ?assertEqual(4, length(Sent)),
    ?assertEqual(<<"sys">>, maps:get(content, hd(Sent))),
    ?assertEqual(<<"原话"/utf8>>, maps:get(content, lists:nth(2, Sent))),
    ?assertEqual([], orphan_results(Sent)),
    Cleanup().

%%====================================================================
%% 摘要路径：护住这一轮的用户原话
%%====================================================================

summary_replaces_prefix_and_keeps_last_user_test() ->
    {Store, Cache, Cleanup} = fresh_stores(),
    {Provider, Calls} = summary_provider(Store, Cache, 5, <<"旧对话摘要"/utf8>>),
    Msgs = [user(<<"旧诉求一"/utf8>>), assistant(<<"旧答复一"/utf8>>),
            user(<<"旧诉求二"/utf8>>), assistant(<<"旧答复二"/utf8>>),
            user(<<"这一轮的原话"/utf8>>),
            assistant_tool_call(<<"c1">>), tool_result(<<"c1">>)],
    ok = beamai_memory_provider:append(Provider, <<"c">>, Msgs),
    Sent = beamai_memory_provider:prepare(Provider, <<"c">>, Msgs),
    %% 前缀换成一条摘要（带标记）；这一轮的原话及之后的工具消息**原样保留**
    ?assertEqual([summary_msg(<<"旧对话摘要"/utf8>>),
                  user(<<"这一轮的原话"/utf8>>),
                  assistant_tool_call(<<"c1">>), tool_result(<<"c1">>)],
                 Sent),
    ?assertEqual(1, counter_get(Calls, 1)),
    %% 底层 store 持全量（摘要只活在视图层）
    ?assertEqual(Msgs, beamai_memory_provider:history(Provider, <<"c">>)),
    Cleanup().

%% 前缀未变时第二次请求命中缓存：不再调摘要器
summary_cache_hit_test() ->
    {Store, Cache, Cleanup} = fresh_stores(),
    {Provider, Calls} = summary_provider(Store, Cache, 5, <<"旧对话摘要"/utf8>>),
    Msgs = [user(<<"旧诉求一"/utf8>>), assistant(<<"旧答复一"/utf8>>),
            user(<<"旧诉求二"/utf8>>), assistant(<<"旧答复二"/utf8>>),
            user(<<"这一轮的原话"/utf8>>),
            assistant_tool_call(<<"c1">>), tool_result(<<"c1">>)],
    _ = beamai_memory_provider:prepare(Provider, <<"c">>, Msgs),
    %% 工具循环推进：追加两条（前缀 4 条未变）
    Msgs1 = Msgs ++ [assistant_tool_call(<<"c2">>), tool_result(<<"c2">>)],
    Sent = beamai_memory_provider:prepare(Provider, <<"c">>, Msgs1),
    ?assertEqual(1, counter_get(Calls, 1), "缓存命中，摘要器不再被调"),
    ?assertEqual(user(<<"这一轮的原话"/utf8>>), hd(Sent)),
    ?assertEqual([], orphan_results(Sent)),
    Cleanup().

%% 摘要消息不是"真正的用户消息"：护住的是用户原话，不是摘要
summary_msg_not_protected_as_user_test() ->
    {Store, Cache, Cleanup} = fresh_stores(),
    {Provider, Calls} = summary_provider(Store, Cache, 4, <<"旧对话摘要"/utf8>>),
    Msgs = [user(<<"旧诉求一"/utf8>>), assistant(<<"旧答复一"/utf8>>),
            user(<<"旧诉求二"/utf8>>), assistant(<<"旧答复二"/utf8>>),
            user(<<"这一轮的原话"/utf8>>),
            assistant_tool_call(<<"c1">>), tool_result(<<"c1">>)],
    _ = beamai_memory_provider:prepare(Provider, <<"c">>, Msgs),
    Msgs1 = Msgs ++ [assistant_tool_call(<<"c2">>), tool_result(<<"c2">>)],
    Sent = beamai_memory_provider:prepare(Provider, <<"c">>, Msgs1),
    %% 缓存视图超限 → 丢最老：摘要消息（标 user 角色）可以被丢，原话不丢
    ?assertNot(lists:any(fun is_summary_msg/1, Sent)),
    ?assert(lists:member(user(<<"这一轮的原话"/utf8>>), Sent)),
    ?assertEqual(1, counter_get(Calls, 1)),
    Cleanup().

%%====================================================================
%% 摘要失败：退回丢最老 + 连续失败熔断
%%====================================================================

summary_failure_falls_back_and_breaks_test() ->
    {Store, Cache, Cleanup} = fresh_stores(),
    Counter = counters:new(1, []),
    Summarizer = fun(_T) ->
        counters:add(Counter, 1, 1),
        erlang:error(summary_boom)
    end,
    Provider = beamai_memory_provider_compaction:new(
                 Store, Cache, #{threshold => 3, estimator => fun length/1,
                                 summarizer => Summarizer,
                                 max_summary_failures => 2}),
    Msgs = [user(<<"旧诉求"/utf8>>), assistant(<<"旧答复"/utf8>>),
            user(<<"这一轮的原话"/utf8>>),
            assistant_tool_call(<<"c1">>), tool_result(<<"c1">>),
            assistant_tool_call(<<"c2">>), tool_result(<<"c2">>)],
    %% 前两次 prepare：摘要器各被调一次（失败→退回丢最老）
    Sent1 = beamai_memory_provider:prepare(Provider, <<"c">>, Msgs),
    Sent2 = beamai_memory_provider:prepare(Provider, <<"c">>, Msgs),
    ?assertEqual(2, counters:get(Counter, 1)),
    %% 第三次：连续失败达上限 → 摘要器停用，直接丢最老
    Sent3 = beamai_memory_provider:prepare(Provider, <<"c">>, Msgs),
    ?assertEqual(2, counters:get(Counter, 1), "熔断后摘要器不再被调"),
    %% 三次都退回了丢最老（同一确定结果）
    ?assertEqual(Sent1, Sent2),
    ?assertEqual(Sent1, Sent3),
    ?assertEqual(user(<<"这一轮的原话"/utf8>>), hd(Sent1)),
    ?assertEqual([], orphan_results(Sent1)),
    Cleanup().

%% clear 重置失败计数与缓存：清空后摘要器恢复工作
clear_resets_failures_and_cache_test() ->
    {Store, Cache, Cleanup} = fresh_stores(),
    Counter = counters:new(1, []),
    Fail = fun(_T) ->
        counters:add(Counter, 1, 1),
        erlang:error(summary_boom)
    end,
    Provider = beamai_memory_provider_compaction:new(
                 Store, Cache, #{threshold => 3, estimator => fun length/1,
                                 summarizer => Fail, max_summary_failures => 1}),
    Msgs = [user(<<"旧诉求"/utf8>>), assistant(<<"旧答复"/utf8>>),
            user(<<"这一轮的原话"/utf8>>),
            assistant_tool_call(<<"c1">>), tool_result(<<"c1">>),
            assistant_tool_call(<<"c2">>), tool_result(<<"c2">>)],
    _ = beamai_memory_provider:prepare(Provider, <<"c">>, Msgs),
    _ = beamai_memory_provider:prepare(Provider, <<"c">>, Msgs),
    ?assertEqual(1, counters:get(Counter, 1), "熔断：第二次不再调摘要器"),
    ok = beamai_memory_provider:clear(Provider, <<"c">>),
    %% clear 清掉了会话历史
    ?assertEqual([], beamai_memory_provider:history(Provider, <<"c">>)),
    _ = beamai_memory_provider:append(Provider, <<"c">>, Msgs),
    _ = beamai_memory_provider:prepare(Provider, <<"c">>, Msgs),
    ?assertEqual(2, counters:get(Counter, 1), "clear 后熔断计数清零，摘要器恢复"),
    Cleanup().

%%====================================================================
%% Agent 接线：memory => {compaction, Opts}
%%====================================================================

compaction_agent_wiring_test() ->
    meck:new(beamai_chat_model, [passthrough]),
    Self = self(),
    CallCount = counters:new(1, []),
    meck:expect(beamai_chat_model, chat, fun(_Config, Messages, _Opts) ->
        counters:add(CallCount, 1, 1),
        Self ! {sent_messages, Messages},
        case counters:get(CallCount, 1) of
            1 ->
                {ok, #{content => null,
                      tool_calls => [#{id => <<"call_1">>, type => <<"function">>,
                                      function => #{name => <<"test_tool">>,
                                                    arguments => <<"{}">>}}],
                      finish_reason => <<"tool_calls">>}};
            _ ->
                {ok, #{content => <<"done">>, finish_reason => <<"stop">>}}
        end
    end),
    meck:expect(beamai_chat_model, chat, fun(_Config, Messages, _Opts) ->
        counters:add(CallCount, 1, 1),
        Self ! {sent_messages, Messages},
        case counters:get(CallCount, 1) of
            1 ->
                {ok, #{content => null,
                      tool_calls => [#{id => <<"call_1">>, type => <<"function">>,
                                      function => #{name => <<"test_tool">>,
                                                    arguments => <<"{}">>}}],
                      finish_reason => <<"tool_calls">>}};
            _ ->
                {ok, #{content => <<"done">>, finish_reason => <<"stop">>}}
        end
    end),
    ChatClient0 = beamai_chat_client:new(),
    LlmConfig = beamai_chat_model:create(mock, #{}),
    K1 = beamai_chat_client:add_chat_model(ChatClient0, LlmConfig),
    K2 = beamai_chat_client:add_tools(K1, [
        #{name => <<"test_tool">>, description => <<"A test tool">>, parameters => #{},
          handler => fun(_Args, _Ctx) -> {ok, <<"tool_output">>} end}
    ]),
    try
        {ok, Agent} = beamai_agent:new(#{
            chat_client => K2, llm => {mock, #{}},
            memory => {compaction, #{threshold => 4, estimator => fun length/1,
                                     summarizer => fun(_T) -> <<"旧对话摘要"/utf8>> end}},
            conversation_id => <<"compaction-wiring">>}),
        %% 预置两条旧消息
        Agent0 = beamai_agent:add_message(
                   Agent, #{role => user, content => <<"旧诉求一"/utf8>>}),
        Agent0 = beamai_agent:add_message(
                   Agent0, #{role => assistant, content => <<"旧答复一"/utf8>>}),
        {ok, _Result, Agent1} = beamai_agent:run(Agent0, <<"这一轮的问题"/utf8>>),
        receive {sent_messages, _} -> ok after 5000 -> error(no_first_call) end,
        Second = receive {sent_messages, M2} -> M2 after 5000 -> error(no_second_call) end,
        %% 第二次请求（工具回灌后，5 条 > 阈值 4）：前缀换成摘要，原话仍在
        [SummaryMsg, UserMsg, _A, _T] = Second,
        ?assert(is_summary_msg(SummaryMsg)),
        ?assertEqual(<<"这一轮的问题"/utf8>>, maps:get(content, UserMsg)),
        ?assertEqual(1, beamai_agent:turn_count(Agent1)),
        %% 全量历史仍在底层
        ?assertEqual(6, length(beamai_agent:messages(Agent1)))
    after
        meck:unload(beamai_chat_model)
    end.

%% {compaction, N} 简写：threshold 直接给整数，summarizer 缺省 auto 用 agent 的 llm
compaction_shorthand_auto_summarizer_test() ->
    {ok, Agent} = beamai_agent:new(#{
        llm => {mock, #{}},
        memory => {compaction, 5000},
        conversation_id => <<"compaction-shorthand">>}),
    {ok, _Result, Agent1} = beamai_agent:run(Agent, <<"hello">>),
    ?assertEqual(1, beamai_agent:turn_count(Agent1)).

%%====================================================================
%% Helpers
%%====================================================================

fresh_stores() ->
    SName = list_to_atom("comp_test_store_" ++ integer_to_list(erlang:unique_integer([positive]))),
    CName = list_to_atom("comp_test_cache_" ++ integer_to_list(erlang:unique_integer([positive]))),
    {ok, SPid} = beamai_chat_memory_ets:start_link(SName),
    {ok, CPid} = beamai_chat_memory_ets:start_link(CName),
    Store = beamai_chat_memory_ets:handle(SName),
    Cache = beamai_chat_memory_ets:handle(CName),
    {Store, Cache, fun() -> gen_server:stop(SPid), gen_server:stop(CPid) end}.

drop_provider(Store, Cache, Threshold) ->
    beamai_memory_provider_compaction:new(
      Store, Cache, #{threshold => Threshold, estimator => fun length/1,
                      summarizer => undefined}).

summary_provider(Store, Cache, Threshold, Summary) ->
    Counter = counters:new(1, []),
    Summarizer = fun(_T) ->
        counters:add(Counter, 1, 1),
        Summary
    end,
    Provider = beamai_memory_provider_compaction:new(
                 Store, Cache, #{threshold => Threshold, estimator => fun length/1,
                                 summarizer => Summarizer}),
    {Provider, Counter}.

counter_get(Counter, Ix) -> counters:get(Counter, Ix).

user(C) -> #{role => user, content => C}.
assistant(C) -> #{role => assistant, content => C}.
system(C) -> #{role => system, content => C}.
assistant_tool_call(Id) ->
    #{role => assistant, content => null,
      tool_calls => [#{id => Id, type => <<"function">>,
                       function => #{name => <<"read">>, arguments => <<"{}">>}}]}.
tool_result(Id) ->
    #{role => tool, tool_call_id => Id, name => <<"read">>, content => <<"结果"/utf8>>}.
summary_msg(Text) ->
    #{role => user, content => <<"[context-summary] ", Text/binary>>, compaction => summary}.

is_summary_msg(#{compaction := summary}) -> true;
is_summary_msg(_) -> false.

%% 孤儿工具结果：role=tool 但视图里找不到对应的调用消息
orphan_results(Msgs) ->
    CallIds = [maps:get(id, TC) || #{role := assistant, tool_calls := TCs} <- Msgs,
                                   TC <- TCs],
    [Id || #{role := tool, tool_call_id := Id} <- Msgs,
           not lists:member(Id, CallIds)].
