%%%-------------------------------------------------------------------
%%% @doc Memory Filter：会话历史的存储与注入（ChatClient 级，洋葱式）
%%%
%%% 这是 **ChatClient 级**的会话记忆：给"直接用 beamai_chat_client / beamai facade"的
%%% 调用方提供 filter 形态的记忆——构建 ChatClient 时放进 filters 列表**首位**
%%% （最外层：先展开完整历史，再让内层 filter 处理），如
%%% `beamai_chat_client:new(Settings, [beamai_memory_filter:memory_filter(Store) | Rest])`。
%%%
%%% 注意：beamai_agent 层**不再**用本 filter——Agent 在自己的 tool loop 里通过
%%% beamai_memory_provider 显式编排记忆（见该模块）。两者互不影响。
%%%
%%% 把会话历史管理收敛到**单个** around_chat hook（delta 模式）：
%%% - 前置（调 LLM 前）：读 context 的 conversation_id，用 store 里的历史 ++ 本轮
%%%   delta 替换 messages 发给 LLM。
%%% - 后置（LLM 成功后）：把本轮 delta 与 assistant 回复**一起**存入 store。
%%%
%%% 以前是调 LLM 之前就先存 delta：LLM 失败时这一轮用户消息已经入库却没有回复，
%%% 调用方重试又存一遍，历史里出现重复的用户消息。现在 LLM 失败（Next 抛错）时
%%% 什么都不写。
%%%
%%% 无 conversation_id 时原样透传（退化为单次无状态调用）。
%%%
%%% **与 Spring AI MessageChatMemoryAdvisor 的一处对照**：它有个
%%% isMemoryAlreadyInPrompt 滑窗查重，防的是「历史被重复**前置**进提示词」——
%%% 那是它 prepend 语义的产物。本 filter 是 **replace** 语义（用 store 的完整
%%% 历史整个替换 messages），结构上就不可能重复前置，故不需要对应的查重。
%%%
%%% 唯一的重入隐患是外层 filter 拿同一 delta 重跑内层（同一 delta 会被存两次）。
%%% 框架自带的重试**在整个 filter 栈之下**（beamai_chat_model 内部），够不着这里，
%%% 「memory 放列表首位」与「重试要能重入」并不相悖。剩下的隐患只来自使用方自己
%%% 写的、会重入 Next 的 chat filter：那种放在本 filter **之内**即可（本 filter
%%% 按约定在最外层）。
%%%
%%% @end
%%%-------------------------------------------------------------------
-module(beamai_memory_filter).

%% API
-export([memory_filter/1]).

%%====================================================================
%% API
%%====================================================================

%% @doc 构造绑定 store 的 memory filter（around_chat；放 filters 列表首位）
-spec memory_filter(beamai_chat_memory:handle()) -> beamai_filter:filter().
memory_filter(Store) ->
    beamai_filter:new(<<"memory">>, #{
        around_chat => fun(#{messages := Delta, context := Ctx} = Req, _FCtx, Next) ->
            case beamai_context:conversation_id(Ctx) of
                undefined ->
                    %% 无 conversation_id：原样透传，退化为单次无状态调用
                    Next(Req);
                ConvId ->
                    %% 前置：历史 ++ delta 替换 messages（此时还不写库）
                    History = beamai_chat_memory:mem_get(Store, ConvId),
                    #{response := Response} = Resp = Next(Req#{messages => History ++ Delta}),
                    %% 后置：LLM 成功，delta 与 assistant 回复一起入库
                    Reply = case beamai_message:from_response(Response) of
                        undefined -> [];
                        Msg -> [Msg]
                    end,
                    ok = beamai_chat_memory:mem_add(Store, ConvId, Delta ++ Reply),
                    Resp
            end
        end
    }).
