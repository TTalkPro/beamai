%%%-------------------------------------------------------------------
%%% @doc Compaction Memory live 集成测试（MiniMax via Anthropic 兼容接口）
%%%
%%% 需要环境变量 MINIMAX_API_KEY；无 key 时返回空测试集跳过。
%%%
%%% 手动运行：
%%%   source ~/env/minimax.env && \
%%%   rebar3 eunit --module=beamai_compaction_live_test
%%%
%%% 本测试刻意把 threshold 调到很小，强制走 compaction provider 的摘要路径。
%%% 工具返回模型不可能猜到的整数；最终答案含该整数 <=> 工具结果真的回灌了模型。
%%% 同时用 around_chat 抓发送视图，断言摘要消息存在且这一轮用户原话未被摘要吞掉。
%%% @end
%%%-------------------------------------------------------------------
-module(beamai_compaction_live_test).

-include_lib("eunit/include/eunit.hrl").

-define(MINIMAX_BASE_URL, <<"https://api.minimax.chat/anthropic">>).
-define(MINIMAX_MODEL, <<"MiniMax-M3.1-flash">>).
-define(SECRET_TOTAL, 918273).

compaction_live_summary_keeps_last_user_test_() ->
    case os:getenv("MINIMAX_API_KEY") of
        false -> [];
        _ ->
            {setup, fun ensure_apps/0,
             fun(_) -> {timeout, 120, fun live_compaction/0} end}
    end.

%%====================================================================
%% Tests
%%====================================================================

live_compaction() ->
    Tab = ets:new(compaction_live_views, [public, ordered_set]),
    ApiKey = list_to_binary(os:getenv("MINIMAX_API_KEY")),
    LlmConfig = beamai_chat_model:create(anthropic, #{
        model => ?MINIMAX_MODEL,
        api_key => ApiKey,
        base_url => ?MINIMAX_BASE_URL
    }),
    Capture = beamai_filter:new(<<"compaction_live_capture">>, #{
        around_chat => fun(Request, _FCtx, Next) ->
            Messages = maps:get(messages, Request, []),
            ets:insert(Tab, {{chat, erlang:unique_integer([monotonic])}, Messages}),
            Next(Request)
        end
    }),
    K0 = beamai_chat_client:new(#{}, [Capture]),
    K1 = beamai_chat_client:add_tool(K0, secret_tool()),
    K2 = beamai_chat_client:add_chat_model(K1, LlmConfig),
    ConvId = <<"compaction-live-",
               (integer_to_binary(erlang:unique_integer([positive])))/binary>>,
    {ok, Agent0} = beamai_agent:new(#{
        chat_client => K2,
        llm => {anthropic, #{
            model => ?MINIMAX_MODEL,
            api_key => ApiKey,
            base_url => ?MINIMAX_BASE_URL
        }},
        memory => {compaction, #{threshold => 2, estimator => fun length/1}},
        conversation_id => ConvId,
        max_tool_iterations => 5
    }),
    Agent1 = beamai_agent:add_message(
        Agent0, #{role => user, content => <<"旧对话背景：这是一个测试会话。"/utf8>>}),
    Agent2 = beamai_agent:add_message(
        Agent1, #{role => assistant, content => <<"好的，我已经记住测试背景。"/utf8>>}),
    Prompt = <<"What is the secret total? The ONLY source is lookup_secret. "
               "Answer with the integer and be concise.">>,
    {ok, Result, _Agent3} = beamai_agent:run(Agent2, Prompt),
    Views = [Msgs || {_Key, Msgs} <- lists:sort(ets:tab2list(Tab))],
    Content = maps:get(content, Result),
    ?debugFmt("model=~s views=~p~nresponse: ~ts",
              [?MINIMAX_MODEL, [view_shape(M) || M <- Views], Content]),

    %% 工具结果回灌；答案只能来自工具
    ?assert(is_binary(Content)),
    ?assert(binary:match(Content, integer_to_binary(?SECRET_TOTAL)) =/= nomatch),

    %% 强制阈值触发过 compaction：某个发送视图里有摘要消息
    ?assert(lists:any(fun has_summary/1, Views)),

    %% 摘要后的视图仍包含这一轮的用户原话
    Summarized = [Msgs || Msgs <- Views, has_summary(Msgs)],
    ?assert(lists:any(
               fun(Msgs) ->
                   lists:any(fun(M) -> maps:get(role, M, undefined) =:= user
                                             andalso maps:get(content, M, undefined) =:= Prompt
                             end, Msgs)
               end, Summarized)),
    ok.

%%====================================================================
%% Helpers
%%====================================================================

ensure_apps() ->
    {ok, _} = application:ensure_all_started(beamai_core),
    {ok, _} = application:ensure_all_started(beamai_llm),
    {ok, _} = application:ensure_all_started(beamai_agent),
    ok.

secret_tool() ->
    #{
        name => <<"lookup_secret">>,
        description => <<"Look up the secret integer. This is the only source.">>,
        parameters => #{},
        handler => fun(_Args, _Ctx) -> {ok, ?SECRET_TOTAL} end
    }.

has_summary(Messages) ->
    lists:any(
      fun(#{role := Role, compaction := Kind}) ->
          Role =:= user andalso Kind =:= summary;
         (_) -> false
      end, Messages).

view_shape(Messages) ->
    [case is_summary(M) of
         true -> summary;
         false -> maps:get(role, M, undefined)
     end || M <- Messages].

is_summary(#{role := user, compaction := summary}) -> true;
is_summary(_) -> false.
