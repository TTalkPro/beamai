%%%-------------------------------------------------------------------
%%% @doc 记忆后端与 memory_filter（designs/runtime_hardening_round2.md §6 D3）
%%% @end
%%%-------------------------------------------------------------------
-module(beamai_memory_round2_tests).

-include_lib("eunit/include/eunit.hrl").

msg(N) -> #{role => user, content => integer_to_binary(N)}.

%% 逐条存储：多会话互不串、顺序保持、读在调用方进程直接完成
ets_order_and_isolation_test() ->
    {ok, Pid} = beamai_chat_memory_ets:start_link(mr2_ets_1),
    try
        H = beamai_chat_memory_ets:handle(mr2_ets_1),
        ok = beamai_chat_memory:mem_add(H, <<"a">>, [msg(1), msg(2)]),
        ok = beamai_chat_memory:mem_add(H, <<"b">>, [msg(9)]),
        ok = beamai_chat_memory:mem_add(H, <<"a">>, [msg(3)]),
        ?assertEqual([msg(1), msg(2), msg(3)], beamai_chat_memory:mem_get(H, <<"a">>)),
        ?assertEqual([msg(9)], beamai_chat_memory:mem_get(H, <<"b">>)),
        %% 读不经 gen_server：把 server 挂起也读得到
        ok = sys:suspend(Pid),
        ?assertEqual([msg(9)], beamai_chat_memory:mem_get(H, <<"b">>)),
        ok = sys:resume(Pid),
        ok = beamai_chat_memory:mem_clear(H, <<"a">>),
        ?assertEqual([], beamai_chat_memory:mem_get(H, <<"a">>)),
        %% 清空后再追加从头编号
        ok = beamai_chat_memory:mem_add(H, <<"a">>, [msg(4)]),
        ?assertEqual([msg(4)], beamai_chat_memory:mem_get(H, <<"a">>)),
        ?assertEqual([msg(9)], beamai_chat_memory:mem_get(H, <<"b">>))
    after
        gen_server:stop(Pid)
    end.

%% max_messages：只留最近 N 条；裁剪后开头的孤立 tool 结果一并删除
ets_max_messages_test() ->
    {ok, Pid} = beamai_chat_memory_ets:start_link(mr2_ets_2, #{max_messages => 3}),
    try
        H = beamai_chat_memory_ets:handle(mr2_ets_2),
        ok = beamai_chat_memory:mem_add(H, <<"c">>, [msg(1), msg(2), msg(3), msg(4)]),
        ?assertEqual([msg(2), msg(3), msg(4)], beamai_chat_memory:mem_get(H, <<"c">>)),
        Call = #{role => assistant, content => null,
                 tool_calls => [#{id => <<"t1">>, name => <<"x">>, arguments => #{}}]},
        Result = #{role => tool, tool_call_id => <<"t1">>, content => <<"r">>},
        ok = beamai_chat_memory:mem_add(H, <<"c">>, [Call, Result, msg(5)]),
        %% 最近 3 条是 [Call, Result, 5]，正好；再加一条把 Call 挤掉，Result 成孤儿
        ok = beamai_chat_memory:mem_add(H, <<"c">>, [msg(6)]),
        ?assertEqual([msg(5), msg(6)], beamai_chat_memory:mem_get(H, <<"c">>))
    after
        gen_server:stop(Pid)
    end.

dets_reads_only_own_conversation_test() ->
    Dir = filename:join("/tmp", "beamai-mr2-" ++ integer_to_list(erlang:unique_integer([positive]))),
    ok = filelib:ensure_path(Dir),
    File = filename:join(Dir, "mem.dets"),
    {ok, Pid} = beamai_chat_memory_dets:start_link(mr2_dets, #{file => File}),
    try
        H = beamai_chat_memory_dets:handle(mr2_dets),
        ok = beamai_chat_memory:mem_add(H, <<"a">>, [msg(1), msg(2)]),
        ok = beamai_chat_memory:mem_add(H, <<"b">>, [msg(9)]),
        ok = beamai_chat_memory:mem_add(H, <<"a">>, [msg(3)]),
        ?assertEqual([msg(1), msg(2), msg(3)], beamai_chat_memory:mem_get(H, <<"a">>)),
        ok = beamai_chat_memory:mem_clear(H, <<"a">>),
        ?assertEqual([], beamai_chat_memory:mem_get(H, <<"a">>)),
        ?assertEqual([msg(9)], beamai_chat_memory:mem_get(H, <<"b">>))
    after
        gen_server:stop(Pid),
        file:delete(File),
        file:del_dir(Dir)
    end.

%% LLM 失败：本轮用户消息不入库（以前先存后调，重试会重复存）
memory_filter_failure_writes_nothing_test() ->
    {ok, Pid} = beamai_chat_memory_ets:start_link(mr2_filter),
    try
        Store = beamai_chat_memory_ets:handle(mr2_filter),
        Around = beamai_filter:hook(beamai_memory_filter:memory_filter(Store), around_chat),
        Ctx = beamai_context:with_conversation_id(beamai_context:new(), <<"c">>),
        Req = #{messages => [msg(1)], context => Ctx},
        ?assertThrow(llm_down, Around(Req, #{}, fun(_) -> throw(llm_down) end)),
        ?assertEqual([], beamai_chat_memory:mem_get(Store, <<"c">>)),
        %% 成功：delta 与回复一起入库
        Self = self(),
        Resp = Around(Req, #{}, fun(R) ->
            Self ! {seen, maps:get(messages, R)},
            #{response => beamai_chat_response:new(#{content => <<"hi">>})}
        end),
        ?assertMatch(#{response := _}, Resp),
        receive {seen, Seen} -> ?assertEqual([msg(1)], Seen) after 1000 -> error(no_call) end,
        ?assertMatch([#{role := user}, #{role := assistant}],
                     beamai_chat_memory:mem_get(Store, <<"c">>))
    after
        gen_server:stop(Pid)
    end.
