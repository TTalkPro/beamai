%%%-------------------------------------------------------------------
%%% @doc LLM 消息构建工具
%%%
%%% 提供规范化的消息构建、访问和验证功能，
%%% 统一项目中 LLM 消息的创建方式。
%%%
%%% == Builder ==
%%%
%%% ```
%%% Msg = beamai_message:system(<<"你是助手">>),
%%% %% => #{role => system, content => <<"你是助手">>}
%%%
%%% Msgs = beamai_message:messages([
%%%     {system, <<"你是助手">>},
%%%     {user, <<"你好">>}
%%% ]).
%%% '''
%%%
%%% @end
%%%-------------------------------------------------------------------
-module(beamai_message).

%% === 构建器（Builder）===
-export([system/1, user/1, assistant/1]).
-export([tool_calls/1, tool_calls/2, tool_result/3]).
-export([with_content_blocks/2]).
-export([from_response/1]).

%% === 访问器（Accessor）===
-export([role/1, content/1, get_tool_calls/1, tool_call_id/1, name/1]).
-export([content_blocks/1]).
-export([parts/1]).
-export([last_user_message/1]).

%% === 谓词（Predicate）===
-export([is_message/1, is_role/2]).

%% === 组合工具 ===
-export([messages/1]).

%% Types
-export_type([message/0, tool_call/0, part/0]).

%% 中性部件视图（对标 Spring AI 2.1 message parts）：按 provider 原序排列。
%% reasoning 的 payload 是原始块（thinking+signature / redacted / Responses
%% reasoning+encrypted_content），回放时适配器原样拼回；unknown 保留原始 JSON。
-type part() ::
    #{type := text, text := binary()} |
    #{type := reasoning, text := binary(), payload := map()} |
    #{type := tool_call, id := binary(), name := binary(), arguments := term()} |
    #{type := tool_result, id := binary() | undefined, name := binary() | undefined,
      content := term()} |
    #{type := media, part := map()} |
    #{type := unknown, raw := map()}.

-type message() :: #{
    role := user | assistant | system | tool,
    content := binary() | null,
    tool_calls => [tool_call()],
    %% 助手回合的 provider 原生内容块（含 Anthropic extended-thinking 的
    %% thinking/redacted_thinking 块及 signature）。保留它，回放历史时适配器
    %% 才能原样拼回 thinking 块，避免破坏 prompt cache 前缀。
    content_blocks => [beamai_chat_response:content_block()],
    tool_call_id => binary(),
    name => binary()
}.

-type tool_call() :: #{
    id := binary(),
    type := function,
    function := #{
        name := binary(),
        arguments := binary() | map()
    }
}.

%%====================================================================
%% Builder
%%====================================================================

%% @doc 构建 system 消息
-spec system(term()) -> message().
system(Content) ->
    #{role => system, content => to_bin(Content)}.

%% @doc 构建 user 消息
-spec user(term()) -> message().
user(Content) ->
    #{role => user, content => to_bin(Content)}.

%% @doc 构建 assistant 消息
%%
%% Content 为 null 时保持 null（tool_calls 场景）。
-spec assistant(term()) -> message().
assistant(null) ->
    #{role => assistant, content => null};
assistant(Content) ->
    #{role => assistant, content => to_bin(Content)}.

%% @doc 构建 assistant tool_calls 消息
-spec tool_calls([tool_call()]) -> message().
tool_calls(TCs) ->
    tool_calls(null, TCs).

%% @doc 构建带文本内容的 assistant tool_calls 消息
-spec tool_calls(binary() | null, [tool_call()]) -> message().
tool_calls(Content, TCs) ->
    #{role => assistant, content => Content, tool_calls => TCs}.

%% @doc 构建 tool result 消息
-spec tool_result(binary(), binary(), term()) -> message().
tool_result(Id, Name, Content) ->
    #{role => tool, tool_call_id => Id, name => Name, content => to_bin(Content)}.

%% @doc 给消息附加 provider 原生内容块（content_blocks）
%%
%% 主要用于把助手回合的 thinking 块随历史一并保留，使回放给 LLM 时
%% 适配器能原样拼回（cache 友好）。Blocks 为空列表时原样返回 Msg。
-spec with_content_blocks(message(), [beamai_chat_response:content_block()]) -> message().
with_content_blocks(Msg, []) -> Msg;
with_content_blocks(Msg, Blocks) when is_list(Blocks) ->
    Msg#{content_blocks => Blocks}.

%% @doc 把 LLM 响应转为中性 assistant 消息（无可存内容返回 undefined）
%%
%% tool_calls 优先，否则取 content；同时保留 content_blocks（含 Anthropic
%% extended-thinking 的 thinking 块与 signature），使回放给 LLM 时适配器能原样
%% 拼回——否则历史前缀与模型真实产出不一致，会破坏 prompt cache 命中。
-spec from_response(term()) -> message() | undefined.
from_response(Response) ->
    case base_from_response(Response) of
        undefined ->
            undefined;
        Base ->
            with_content_blocks(Base, beamai_chat_response:content_blocks(Response))
    end.

%% @private 根据响应构建基础 assistant 消息（tool_calls 与 content 可并存）
base_from_response(Response) ->
    case beamai_chat_response:has_tool_calls(Response) of
        true ->
            tool_calls(beamai_chat_response:content(Response),
                       beamai_chat_response:tool_calls(Response));
        false ->
            case beamai_chat_response:content(Response) of
                null -> undefined;
                Content -> assistant(Content)
            end
    end.

%%====================================================================
%% Accessor
%%====================================================================

%% @doc 获取消息角色
-spec role(message()) -> atom().
role(#{role := Role}) -> Role.

%% @doc 获取消息内容
-spec content(message()) -> binary() | null.
content(#{content := Content}) -> Content.

%% @doc 获取 tool_calls 列表
-spec get_tool_calls(message()) -> [tool_call()].
get_tool_calls(#{tool_calls := TCs}) -> TCs;
get_tool_calls(_) -> [].

%% @doc 获取 provider 原生内容块（无则返回 []）
-spec content_blocks(message()) -> [beamai_chat_response:content_block()].
content_blocks(#{content_blocks := Blocks}) -> Blocks;
content_blocks(_) -> [].

%% @doc 消息的有序部件视图（只读，不改存储格式）
%%
%% 有 content_blocks 时按块原序；否则 content（文本或多模态部件列表）在前、
%% tool_calls 在后。tool 消息给出一个 tool_result 部件。
-spec parts(message()) -> [part()].
parts(#{role := tool} = Msg) ->
    [#{type => tool_result, id => tool_call_id(Msg), name => name(Msg),
       content => maps:get(content, Msg, null)}];
parts(#{content_blocks := [_ | _] = Blocks} = Msg) ->
    BlockParts = [block_part(B) || B <- Blocks],
    %% content_blocks 不含 tool_use 时（OpenAI 兼容），tool_calls 补在后面
    case lists:any(fun(#{type := T}) -> T =:= tool_call end, BlockParts) of
        true -> BlockParts;
        false -> BlockParts ++ [call_part(TC) || TC <- get_tool_calls(Msg)]
    end;
parts(Msg) ->
    content_parts(maps:get(content, Msg, null)) ++
        [call_part(TC) || TC <- get_tool_calls(Msg)].

%% @doc 获取 tool_call_id
-spec tool_call_id(message()) -> binary() | undefined.
tool_call_id(#{tool_call_id := Id}) -> Id;
tool_call_id(_) -> undefined.

%% @doc 获取 tool name
-spec name(message()) -> binary() | undefined.
name(#{name := Name}) -> Name;
name(_) -> undefined.

%%====================================================================
%% Predicate
%%====================================================================

%% @doc 最后一条**用户**消息（没有则 undefined）
%%
%% 裁剪历史时用来"护住这一轮的用户原话"：长工具循环里滑动窗口第一刀就会把
%% 这一轮的用户消息切掉，模型看不到诉求便答非所问。找到它、把它钉住即可
%% （对照 clj-agent compaction-filter 的 `:keep-last-user?`）。
%%
%% 只认 `user` 角色（atom 或 binary 写法都认）；摘要类消息不是 user，不在其列。
-spec last_user_message([message()]) -> message() | undefined.
last_user_message(Msgs) when is_list(Msgs) ->
    last_user_message(Msgs, undefined);
last_user_message(_) ->
    undefined.

%% @private 倒着找（最后一条）
last_user_message([M | Rest], Acc) ->
    case is_user_role(M) of
        true -> last_user_message(Rest, M);
        false -> last_user_message(Rest, Acc)
    end;
last_user_message([], Acc) ->
    Acc.

%% @private user 角色判定（atom 与 binary 两种写法）
is_user_role(#{role := Role}) -> Role =:= user orelse Role =:= <<"user">>;
is_user_role(_) -> false.

%% @doc 判断是否为合法消息
-spec is_message(term()) -> boolean().
is_message(#{role := Role, content := _}) when
    Role =:= system; Role =:= user; Role =:= assistant; Role =:= tool ->
    true;
is_message(_) ->
    false.

%% @doc 判断消息是否为指定角色
-spec is_role(message(), atom()) -> boolean().
is_role(#{role := Role}, Role) -> true;
is_role(_, _) -> false.

%%====================================================================
%% 组合工具
%%====================================================================

%% @doc 从 tuple 列表快速构建消息列表
%%
%% ```
%% beamai_message:messages([
%%     {system, <<"你是助手">>},
%%     {user, Question}
%% ]).
%% '''
-spec messages([{atom(), term()}]) -> [message()].
messages(Pairs) ->
    [build_one(Pair) || Pair <- Pairs].

%%====================================================================
%% 内部函数
%%====================================================================

%% @private 将各种类型转换为 binary，null 保持 null
-spec to_bin(term()) -> binary().
to_bin(V) ->
    beamai_utils:to_binary(V).

%% @private 内容块 → 部件
block_part(#{type := text, text := T}) -> #{type => text, text => T};
block_part(#{type := thinking, thinking := T} = B) -> #{type => reasoning, text => T, payload => B};
block_part(#{type := redacted_thinking} = B) -> #{type => reasoning, text => <<>>, payload => B};
block_part(#{type := reasoning} = B) ->
    #{type => reasoning, text => maps:get(text, B, <<>>), payload => B};
block_part(#{type := tool_use, id := Id, name := N, input := In}) ->
    #{type => tool_call, id => Id, name => N, arguments => In};
block_part(#{type := unknown, raw := Raw}) -> #{type => unknown, raw => Raw};
block_part(Other) when is_map(Other) -> #{type => unknown, raw => Other}.

%% @private content → 部件
content_parts(null) -> [];
content_parts(<<>>) -> [];
content_parts(Bin) when is_binary(Bin) -> [#{type => text, text => Bin}];
content_parts(Parts) when is_list(Parts) ->
    lists:map(fun(#{type := text, text := T}) -> #{type => text, text => T};
                 (#{<<"type">> := <<"text">>, <<"text">> := T}) -> #{type => text, text => T};
                 (P) when is_map(P) -> #{type => media, part => P}
              end, Parts);
content_parts(_) -> [].

%% @private tool_call（OpenAI 嵌套形状，见 tool_call/0）→ 部件
call_part(#{id := Id, function := #{name := N} = F}) ->
    #{type => tool_call, id => Id, name => N, arguments => maps:get(arguments, F, #{})};
call_part(TC) ->
    #{type => unknown, raw => TC}.

%% @private 根据 tuple 构建单条消息
-spec build_one({atom(), term()}) -> message().
build_one({system, Content}) -> system(Content);
build_one({user, Content}) -> user(Content);
build_one({assistant, Content}) -> assistant(Content).
