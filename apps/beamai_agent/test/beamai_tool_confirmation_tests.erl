%%%-------------------------------------------------------------------
%%% @doc 工具确认（requires_confirmation）：整批先停、逐个决策、无状态续跑
%%% （designs/spring_ai_borrow.md §5.1）
%%% @end
%%%-------------------------------------------------------------------
-module(beamai_tool_confirmation_tests).

-include_lib("eunit/include/eunit.hrl").

%%====================================================================
%% 辅助
%%====================================================================

tools(Test) ->
    [#{name => <<"read_file">>, description => <<"read">>,
       parameters => #{path => #{type => string}},
       handler => fun(Args) -> Test ! {ran, read_file, Args}, {ok, <<"content">>} end},
     #{name => <<"delete_file">>, description => <<"delete">>,
       parameters => #{path => #{type => string}},
       requires_confirmation => true,
       handler => fun(Args) -> Test ! {ran, delete_file, Args}, {ok, <<"deleted">>} end}].

tc(Id, Name, Path) ->
    #{id => Id, type => <<"function">>,
      function => #{name => Name,
                    arguments => iolist_to_binary(["{\"path\":\"", Path, "\"}"])}}.

%% 第一轮按 Batch 调工具，之后收尾；把每轮收到的消息发回测试进程
with_llm(Batch, Fun) ->
    flush(),
    Test = self(),
    Ctr = counters:new(1, []),
    meck:new(beamai_chat_model, [passthrough]),
    meck:expect(beamai_chat_model, chat, fun(_C, Msgs, _O) ->
        counters:add(Ctr, 1, 1),
        Test ! {llm_messages, Msgs},
        case counters:get(Ctr, 1) of
            1 -> {ok, #{content => null, tool_calls => Batch,
                        finish_reason => <<"tool_calls">>}};
            _ -> {ok, #{content => <<"done">>, tool_calls => [], finish_reason => <<"stop">>}}
        end
    end),
    try Fun() after meck:unload(beamai_chat_model) end.

agent(Extra) ->
    beamai_agent:new(maps:merge(#{llm => {mock, #{}}, memory => false,
                                  tools => tools(self())}, Extra)).

flush() ->
    receive _ -> flush() after 0 -> ok end.

ran() ->
    receive {ran, Name, _} -> [Name | ran()] after 0 -> [] end.

last_llm_messages() ->
    last_llm_messages(undefined).
last_llm_messages(Acc) ->
    receive {llm_messages, M} -> last_llm_messages(M) after 0 -> Acc end.

tool_result_for(Id, Msgs) ->
    [C] = [C || #{role := tool, tool_call_id := I, content := C} <- Msgs, I =:= Id],
    C.

batch() ->
    [tc(<<"c1">>, <<"read_file">>, <<"/a">>), tc(<<"c2">>, <<"delete_file">>, <<"/b">>)].

%%====================================================================
%% 用例
%%====================================================================

pauses_before_any_call_runs_test() ->
    with_llm(batch(), fun() ->
        {ok, A0} = agent(#{}),
        {interrupt, Info, A1} = beamai_agent:run(A0, <<"go">>),
        ?assertEqual(confirmation, maps:get(interrupt_type, Info)),
        ?assertMatch([#{id := <<"c2">>, name := <<"delete_file">>,
                        arguments := #{<<"path">> := <<"/b">>}}],
                     maps:get(pending_tool_calls, Info)),
        ?assertEqual(2, length(maps:get(tool_calls, Info))),
        %% 同批的 read_file 也没跑
        ?assertEqual([], ran()),
        ?assert(beamai_agent:is_interrupted(A1)),
        ?assertMatch(#{interrupt_type := confirmation, pending_tool_calls := [_]},
                     beamai_agent:get_interrupt_info(A1))
    end).

approve_runs_whole_batch_test() ->
    with_llm(batch(), fun() ->
        {ok, A0} = agent(#{}),
        {interrupt, _, A1} = beamai_agent:run(A0, <<"go">>),
        {ok, #{content := <<"done">>, tool_calls_made := Made}, A2} =
            beamai_agent:confirm(A1, #{<<"c2">> => approve}),
        ?assertEqual([delete_file, read_file], lists:sort(ran())),
        ?assertEqual(2, length(Made)),
        ?assertNot(beamai_agent:is_interrupted(A2)),
        %% 结果按原批次顺序回模型
        Msgs = last_llm_messages(),
        ?assertEqual([<<"c1">>, <<"c2">>],
                     [I || #{role := tool, tool_call_id := I} <- Msgs])
    end).

reject_with_note_test() ->
    with_llm(batch(), fun() ->
        {ok, A0} = agent(#{}),
        {interrupt, _, A1} = beamai_agent:run(A0, <<"go">>),
        {ok, _, _} = beamai_agent:confirm(A1, #{<<"c2">> => {reject, <<"keep it">>}}),
        ?assertEqual([read_file], ran()),
        Content = tool_result_for(<<"c2">>, last_llm_messages()),
        ?assertNotEqual(nomatch, binary:match(Content, <<"keep it">>))
    end).

approve_with_new_args_test() ->
    with_llm(batch(), fun() ->
        {ok, A0} = agent(#{}),
        {interrupt, _, A1} = beamai_agent:run(A0, <<"go">>),
        {ok, _, _} = beamai_agent:confirm(A1, #{<<"c2">> => {approve, #{<<"path">> => <<"/tmp/x">>}}}),
        receive {ran, delete_file, Args} -> ?assertEqual(<<"/tmp/x">>, maps:get(<<"path">>, Args))
        after 0 -> ?assert(false)
        end
    end).

missing_decision_keeps_pause_test() ->
    with_llm(batch(), fun() ->
        {ok, A0} = agent(#{}),
        {interrupt, _, A1} = beamai_agent:run(A0, <<"go">>),
        ?assertEqual({error, {missing_decisions, [<<"c2">>]}}, beamai_agent:confirm(A1, #{})),
        ?assertEqual({error, {invalid_decisions, [<<"c2">>]}},
                     beamai_agent:confirm(A1, #{<<"c2">> => bogus})),
        ?assertMatch({error, {confirmation_required, [<<"c2">>]}},
                     beamai_agent:resume(A1, <<"some text">>)),
        ?assertEqual([], ran()),
        ?assert(beamai_agent:is_interrupted(A1))
    end).

bulk_decision_test() ->
    with_llm(batch(), fun() ->
        {ok, A0} = agent(#{}),
        {interrupt, _, A1} = beamai_agent:run(A0, <<"go">>),
        {ok, _, _} = beamai_agent:resume(A1, <<"rejected">>),
        ?assertEqual([read_file], ran())
    end).

confirm_on_other_interrupt_is_error_test() ->
    with_llm([#{id => <<"h1">>, type => <<"function">>,
                function => #{name => <<"ask_human">>, arguments => <<"{}">>}}], fun() ->
        {ok, A0} = agent(#{interrupt_tools => [#{name => <<"ask_human">>, description => <<"a">>}]}),
        {interrupt, #{interrupt_type := tool_request}, A1} = beamai_agent:run(A0, <<"go">>),
        ?assertEqual({error, {not_a_confirmation_interrupt, approval}},
                     beamai_agent:confirm(A1, #{<<"h1">> => approve}))
    end).

match_by_name_test() ->
    with_llm(batch(), fun() ->
        {ok, A0} = agent(#{confirmation => #{tools => [<<"read_file">>]}}),
        {interrupt, Info, _} = beamai_agent:run(A0, <<"go">>),
        ?assertEqual([<<"c1">>, <<"c2">>], [Id || #{id := Id} <- maps:get(pending_tool_calls, Info)])
    end).

match_by_arguments_test() ->
    Batch = [tc(<<"c1">>, <<"read_file">>, <<"/etc/shadow">>),
             tc(<<"c2">>, <<"read_file">>, <<"/tmp/ok">>)],
    Match = fun(<<"read_file">>, #{<<"path">> := <<"/etc/", _/binary>>}, _Spec) -> true;
               (_, _, _) -> false
            end,
    with_llm(Batch, fun() ->
        {ok, A0} = agent(#{confirmation => #{match => Match}}),
        {interrupt, Info, _} = beamai_agent:run(A0, <<"go">>),
        ?assertEqual([<<"c1">>], [Id || #{id := Id} <- maps:get(pending_tool_calls, Info)])
    end).

no_confirmation_needed_runs_normally_test() ->
    with_llm([tc(<<"c1">>, <<"read_file">>, <<"/a">>)], fun() ->
        {ok, A0} = agent(#{}),
        ?assertMatch({ok, #{content := <<"done">>}, _}, beamai_agent:run(A0, <<"go">>)),
        ?assertEqual([read_file], ran())
    end).

%% 用户不决策直接开新 run：悬空调用被补上"已取消"结果，历史不残缺
abandoned_confirmation_is_healed_test() ->
    Name = beamai_tool_confirmation_tests_mem,
    {ok, Pid} = beamai_chat_memory_ets:start_link(Name),
    unlink(Pid),
    try
        with_llm(batch(), fun() ->
            {ok, A0} = agent(#{memory => {store, beamai_chat_memory_ets:handle(Name)}}),
            {interrupt, _, A1} = beamai_agent:run(A0, <<"go">>),
            {ok, _, A2} = beamai_agent:run(A1, <<"never mind">>),
            Msgs = beamai_agent:messages(A2),
            Answered = [I || #{role := tool, tool_call_id := I} <- Msgs],
            ?assert(lists:member(<<"c1">>, Answered)),
            ?assert(lists:member(<<"c2">>, Answered)),
            ?assertEqual([], ran())
        end)
    after
        beamai_chat_memory_ets:stop(Name)
    end.
