%%%-------------------------------------------------------------------
%%% @doc 工具参数 schema 的 wire 方言（纯函数，JSON Schema → JSON Schema）
%%%
%%% 对照 clj-agent 1.0 的 `im.ttalk.agent.tool-dialect`，设计见
%%% `designs/tool_schema_unify.md` §5 与 `designs/tool_schema_wire.md` §1～§3。
%%% 方言变换**不参与校验**（校验见 beamai_tool_schema，永远按原 schema），只在发给
%%% 模型之前改写 schema 的写法。
%%%
%%% profile：
%%%
%%% - `default`：原样返回（类 Claude 的宽方言，现状）。
%%% - `openai_strict`：OpenAI strict mode——`additionalProperties: false` 铺满、
%%%   `required` = 全部属性；原来不在 `required` 里的属性改成可空（type 并上
%%%   `"null"`；有 `enum` 的同时往 enum 里加 `null`；有 `const` 的改成
%%%   `anyOf [原 schema, {type: null}]`；只有 anyOf 的加 `{type: null}` 分支），
%%%   模型可以给 null 表示「没给」，beamai_tool_schema 把任意层的非必填 null 当作未给；
%%%   `oneOf → anyOf`；`allOf` 就地合并（type 冲突报错）；本文档内 `$ref` 展开
%%%   （递归引用报错）、根上的 `$defs` / `definitions` 删掉。OpenAI 不支持的关键字
%%%   （`not`、`if/then/else`、`dependent*`、`patternProperties`、`unevaluated*`、
%%%   不在允许表的 `format`）删掉并写进 description（见下）。
%%%   **open object**（`additionalProperties` 显式为 true 或 schema）报错，不静默改语义；
%%%   根必须是对象（不得是 anyOf / 可空对象）。
%%% - `anthropic_strict`：Anthropic strict tool use——每个对象
%%%   `additionalProperties: false`（open object 报错）；**required 不铺满**、可选属性
%%%   不改可空；删掉 Anthropic 不支持的约束（数值边界、`multipleOf`、字符串长度、
%%%   值不是 0 / 1 的 `minItems` / `maxItems`、`not`、`if/then/else`、`dependent*`、
%%%   `patternProperties`、不在允许表的 `format`、含反向引用 / 环视 / `\b` `\B` /
%%%   超过 100 次重复的 `pattern`）并写进 description；`oneOf → anyOf`、`allOf` 合并、
%%%   `$ref` 展开同上；`anyOf` 与 `type` / `properties` 同层、复合（非标量）
%%%   enum / const 报错。
%%% - `gemini`：Gemini functionDeclarations——`type` 大写；`[T, "null"]` → `nullable: true`。
%%%
%%% 删掉的约束写进该节点的 description：原 description 后另起一行
%%% `约束：{"minimum":1,"maxLength":20}`（JSON，原键名），没有原 description 则只有这一行。
%%%
%%% 加固（照 OpenAI `strict_schema.py`）：节点预算 100000、深度上限 100——防第三方
%%% （MCP）schema 的 `$ref` 扇出与深嵌套。超限报错。
%%%
%%% schema 的关键字 atom / binary key 都认；新写入的关键字跟随该节点的键形
%%% （节点里有 atom key 就写 atom，否则写 binary）。
%%%
%%% == provider 感知的 strict：wire/3 ==
%%%
%%% 适配器（beamai_llm_tool_adapter）按 provider 选方言：给一批工具（名字、原 schema、
%%% `strict` / `dialect` 标记），返回每个工具最终的 wire schema 与是否带 `strict`。
%%% 转换失败或超出每请求上限的工具降级为「原 schema、不带 strict」并记 warning
%%% （wire 降级只能原样发，不能静默改语义）。
%%% @end
%%%-------------------------------------------------------------------
-module(beamai_tool_dialect).

-export([transform/2]).
-export([wire/3, native_profile/1]).
-export_type([profile/0, reason/0, target/0, wire_item/0, wire_opts/0]).

-define(MAX_NODES, 100000).
-define(MAX_DEPTH, 100).

%% 每请求上限（Anthropic strict tool use）
-define(ANTHROPIC_MAX_STRICT_TOOLS, 20).
-define(ANTHROPIC_MAX_OPTIONAL, 24).
-define(ANTHROPIC_MAX_UNION, 16).
%% 单 schema 上限（OpenAI structured outputs）
-define(OPENAI_MAX_NESTING, 10).
-define(OPENAI_MAX_PROPERTIES, 5000).
-define(OPENAI_MAX_ENUM_VALUES, 1000).
-define(OPENAI_MAX_CHARS, 120000).

-type profile() :: default | openai_strict | anthropic_strict | gemini.
-type reason() :: {node_budget | depth_limit | recursive_ref | missing_ref | unsupported_ref
                   | malformed | open_object | root_not_object | unknown_profile
                   | all_of_conflict | any_of_with_siblings | complex_enum, term()}.

%% wire/3：工具所在 provider 的格式族
-type target() :: openai | anthropic.
%% wire/3 的输入：一个工具
%%   strict：工具自己的开关（false 压过 provider 的 strict_tools）
%%   dialect：强制方言（与 strict 同时给以它为准）
%%   allowed_callers：Anthropic 程序化调用的调用方（含代码执行 ⇒ 不能 strict）
-type wire_item() :: #{name := binary(), schema := map(),
                       strict => boolean(), dialect => profile(),
                       allowed_callers => term()}.
%% wire/3 的选项
%%   strict_supported：这个 provider 认不认 strict（缺省 true）
%%   strict_tools：provider 配置，对所有工具开 strict（缺省 false）
-type wire_opts() :: #{strict_supported => boolean(), strict_tools => boolean()}.

%% 遍历状态：根（解析 $ref 用）、profile、已用节点数
-record(st, {root :: map(), profile :: profile(), nodes = 0 :: non_neg_integer()}).

%% 两家共同不支持、strict 方言一律删掉写进 description 的关键字
-define(UNSUPPORTED_COMMON,
        [<<"not">>, <<"if">>, <<"then">>, <<"else">>,
         <<"dependentRequired">>, <<"dependentSchemas">>, <<"dependencies">>,
         <<"patternProperties">>, <<"unevaluatedProperties">>, <<"unevaluatedItems">>]).
%% Anthropic strict 另外不支持的数值 / 字符串约束
-define(UNSUPPORTED_ANTHROPIC,
        [<<"minimum">>, <<"maximum">>, <<"exclusiveMinimum">>, <<"exclusiveMaximum">>,
         <<"multipleOf">>, <<"minLength">>, <<"maxLength">>]).
-define(OPENAI_FORMATS,
        [<<"date-time">>, <<"time">>, <<"date">>, <<"duration">>, <<"email">>,
         <<"hostname">>, <<"ipv4">>, <<"ipv6">>, <<"uuid">>]).
-define(ANTHROPIC_FORMATS,
        [<<"date-time">>, <<"time">>, <<"date">>, <<"duration">>, <<"email">>,
         <<"hostname">>, <<"uri">>, <<"ipv4">>, <<"ipv6">>, <<"uuid">>]).

%%====================================================================
%% API
%%====================================================================

%% @doc JSON Schema → 指定 wire 方言
%%
%% @returns `{ok, Schema}` 或 `{error, {Reason, Detail}}`（见 reason/0）
-spec transform(map(), profile()) -> {ok, map()} | {error, reason()}.
transform(Schema, default) when is_map(Schema) ->
    {ok, Schema};
transform(Schema, Profile) when is_map(Schema),
                                (Profile =:= openai_strict orelse Profile =:= anthropic_strict
                                 orelse Profile =:= gemini) ->
    try
        {Out, _St} = node(Schema, 0, [], #st{root = Schema, profile = Profile}),
        case Profile of
            gemini ->
                {ok, Out};
            _ ->
                check_root(Out),
                {ok, kdel(Out, ['$defs', definitions])}
        end
    catch
        throw:{dialect_error, Reason} -> {error, Reason}
    end;
transform(Schema, Profile) when is_map(Schema) ->
    {error, {unknown_profile, Profile}};
transform(Schema, _Profile) ->
    {error, {root_not_object, Schema}}.

%% @doc provider 格式族的原生 strict 方言
-spec native_profile(target()) -> openai_strict | anthropic_strict.
native_profile(openai) -> openai_strict;
native_profile(anthropic) -> anthropic_strict.

%% @doc 一批工具 → 每个工具的 `{wire schema, 是否带 strict}`（次序与输入一致）
%%
%% 决定规则（设计 §2）：
%%
%% - 工具给了 `dialect`：强制这个方言（`default` = 原样、不 strict）；只有它是该格式族
%%   的原生 strict 方言且 provider 认 strict 时才带 `strict`。
%% - 否则想要 strict = 工具的 `strict`（显式 false 优先）或 provider 的 `strict_tools`；
%%   想要且 provider 认 ⇒ 原生方言 + `strict`；不想要 / 不认 ⇒ 原 schema。
%% - 转换失败、Anthropic 上 `allowed_callers` 含代码执行、超出每请求上限 ⇒ 该工具
%%   原 schema、不带 strict，记 `logger:warning`（工具名 + 原因）。
%%
%% 上限：anthropic ⇒ strict 工具 ≤ 20、可选参数合计 ≤ 24、联合类型合计 ≤ 16
%% （按工具顺序累计，超的那个降级）；openai ⇒ 单 schema 对象嵌套 ≤ 10 层、
%% 属性 ≤ 5000、枚举值 ≤ 1000、属性名 + 枚举值 + const 字符 ≤ 120000。
-spec wire([wire_item()], target(), wire_opts()) -> [{map(), boolean()}].
wire(Items, Target, Opts) ->
    Supported = maps:get(strict_supported, Opts, true) =:= true,
    StrictAll = maps:get(strict_tools, Opts, false) =:= true,
    Planned = [plan(Item, Target, Supported, StrictAll) || Item <- Items],
    limits(Planned, Target).

%%====================================================================
%% wire：逐个决定 + 上限
%%====================================================================

plan(#{name := Name, schema := Orig} = Item, Target, Supported, StrictAll) ->
    Native = native_profile(Target),
    case maps:get(dialect, Item, undefined) of
        undefined ->
            Want = case maps:get(strict, Item, undefined) of
                       true -> true;
                       false -> false;
                       _ -> StrictAll
                   end,
            case Want andalso Supported of
                false ->
                    {Name, Orig, Orig, false};
                true ->
                    case code_exec_caller(Item, Target) of
                        true ->
                            warn(Name, Native, allowed_callers_code_execution),
                            {Name, Orig, Orig, false};
                        false ->
                            case transform(Orig, Native) of
                                {ok, Out} -> {Name, Orig, Out, true};
                                {error, Reason} ->
                                    warn(Name, Native, Reason),
                                    {Name, Orig, Orig, false}
                            end
                    end
            end;
        default ->
            {Name, Orig, Orig, false};
        Forced ->
            case transform(Orig, Forced) of
                {ok, Out} ->
                    Strict = Forced =:= Native andalso Supported
                             andalso not code_exec_caller(Item, Target),
                    {Name, Orig, Out, Strict};
                {error, Reason} ->
                    warn(Name, Forced, Reason),
                    {Name, Orig, Orig, false}
            end
    end.

%% Anthropic：strict 与「允许代码执行调用」（programmatic tool calling）不兼容
code_exec_caller(#{allowed_callers := Callers}, anthropic) when is_list(Callers) ->
    lists:any(fun(C) ->
                      case bin(C) of
                          <<"code_execution", _/binary>> -> true;
                          _ -> false
                      end
              end, Callers);
code_exec_caller(_Item, _Target) ->
    false.

limits(Planned, anthropic) ->
    {Rev, _} = lists:foldl(
                 fun({Name, Orig, Out, true}, {Acc, {N, Opt, Union}}) ->
                         O = count_optional(Out),
                         U = count_union(Out),
                         if
                             N + 1 > ?ANTHROPIC_MAX_STRICT_TOOLS ->
                                 warn(Name, anthropic_strict, {strict_tool_limit, ?ANTHROPIC_MAX_STRICT_TOOLS}),
                                 {[{Orig, false} | Acc], {N, Opt, Union}};
                             Opt + O > ?ANTHROPIC_MAX_OPTIONAL ->
                                 warn(Name, anthropic_strict, {optional_param_limit, ?ANTHROPIC_MAX_OPTIONAL}),
                                 {[{Orig, false} | Acc], {N, Opt, Union}};
                             Union + U > ?ANTHROPIC_MAX_UNION ->
                                 warn(Name, anthropic_strict, {union_type_limit, ?ANTHROPIC_MAX_UNION}),
                                 {[{Orig, false} | Acc], {N, Opt, Union}};
                             true ->
                                 {[{Out, true} | Acc], {N + 1, Opt + O, Union + U}}
                         end;
                    ({_Name, _Orig, Out, false}, {Acc, C}) ->
                         {[{Out, false} | Acc], C}
                 end, {[], {0, 0, 0}}, Planned),
    lists:reverse(Rev);
limits(Planned, openai) ->
    [case Strict of
         true ->
             case openai_limits(Out) of
                 ok -> {Out, true};
                 {error, Why} ->
                     warn(Name, openai_strict, Why),
                     {Orig, false}
             end;
         false ->
             {Out, false}
     end || {Name, Orig, Out, Strict} <- Planned].

warn(Name, Profile, Reason) ->
    logger:warning("tool ~ts: ~p 不可用，降级为非 strict 原样发送：~tp",
                   [Name, Profile, Reason]).

%% 可选参数：每个对象节点里不在 required 中的属性
count_optional(Schema) ->
    fold_nodes(fun(S, _Depth, Acc) ->
                       case kget(S, properties) of
                           P when is_map(P) ->
                               Req = req_names(S),
                               Acc + length([K || K <- maps:keys(P), not lists:member(bin(K), Req)]);
                           _ -> Acc
                       end
               end, 0, Schema).

%% 联合类型：anyOf 或 type 数组
count_union(Schema) ->
    fold_nodes(fun(S, _Depth, Acc) ->
                       case {kget(S, anyOf), kget(S, type)} of
                           {L, _} when is_list(L) -> Acc + 1;
                           {_, T} when is_list(T) -> Acc + 1;
                           _ -> Acc
                       end
               end, 0, Schema).

openai_limits(Schema) ->
    Depth = object_depth(Schema, 0),
    {Props, Enums, Chars} =
        fold_nodes(fun(S, _D, {P, E, C}) ->
                           {P1, C1} = case kget(S, properties) of
                                          M when is_map(M) ->
                                              {P + map_size(M),
                                               C + lists:sum([string:length(bin(K)) || K <- maps:keys(M)])};
                                          _ -> {P, C}
                                      end,
                           {E2, C2} = case kget(S, enum) of
                                          L when is_list(L) ->
                                              {E + length(L), C1 + lists:sum([scalar_chars(V) || V <- L])};
                                          _ -> {E, C1}
                                      end,
                           C3 = case kfind(S, const) of
                                    {ok, _, V} -> C2 + scalar_chars(V);
                                    error -> C2
                                end,
                           {P1, E2, C3}
                   end, {0, 0, 0}, Schema),
    if
        Depth > ?OPENAI_MAX_NESTING -> {error, {nesting_limit, ?OPENAI_MAX_NESTING}};
        Props > ?OPENAI_MAX_PROPERTIES -> {error, {property_limit, ?OPENAI_MAX_PROPERTIES}};
        Enums > ?OPENAI_MAX_ENUM_VALUES -> {error, {enum_value_limit, ?OPENAI_MAX_ENUM_VALUES}};
        Chars > ?OPENAI_MAX_CHARS -> {error, {string_length_limit, ?OPENAI_MAX_CHARS}};
        true -> ok
    end.

scalar_chars(V) when is_binary(V) -> string:length(V);
scalar_chars(_) -> 0.

%% 对象嵌套层数（根对象 = 1）
object_depth(S, Level) when is_map(S) ->
    Here = case object_node(S) of
               true -> Level + 1;
               false -> Level
           end,
    lists:foldl(fun(Child, Max) -> max(Max, object_depth(Child, Here)) end,
                Here, child_nodes(S));
object_depth(_S, Level) ->
    Level.

%% 遍历全部 schema 节点（properties 值、items、组合分支、additionalProperties）
fold_nodes(Fun, Acc0, S) when is_map(S) ->
    Acc1 = Fun(S, 0, Acc0),
    lists:foldl(fun(Child, Acc) -> fold_nodes(Fun, Acc, Child) end, Acc1, child_nodes(S));
fold_nodes(_Fun, Acc, _S) ->
    Acc.

child_nodes(S) ->
    Props = case kget(S, properties) of
                P when is_map(P) -> maps:values(P);
                _ -> []
            end,
    Items = case kget(S, items) of
                L when is_list(L) -> L;
                M when is_map(M) -> [M];
                _ -> []
            end,
    Combos = lists:append([L || L <- [kget(S, K) || K <- [anyOf, oneOf, allOf]], is_list(L)]),
    AP = case kget(S, additionalProperties) of
             A when is_map(A) -> [A];
             _ -> []
         end,
    [C || C <- Props ++ Items ++ Combos ++ AP, is_map(C)].

req_names(S) ->
    case kget(S, required) of
        L when is_list(L) -> [bin(X) || X <- L];
        _ -> []
    end.

%%====================================================================
%% 遍历
%%====================================================================

-spec fail(atom(), term()) -> no_return().
fail(Reason, Detail) -> throw({dialect_error, {Reason, Detail}}).

bump(#st{nodes = N} = St, Depth) ->
    N1 = N + 1,
    N1 > ?MAX_NODES andalso fail(node_budget, ?MAX_NODES),
    Depth > ?MAX_DEPTH andalso fail(depth_limit, ?MAX_DEPTH),
    St#st{nodes = N1}.

%% 单个 schema 节点（非 map 的布尔 schema 等原样返回）
node(S, Depth, Seen, St0) when is_map(S) ->
    St1 = bump(St0, Depth),
    Profile = St1#st.profile,
    {S1, Seen1} = resolve_ref(S, Seen, St1),
    S2 = case Profile of
             gemini -> S1;
             _ -> strict_checks(strip_unsupported(merge_all_of(one_of_to_any_of(S1)), Profile),
                                Profile)
         end,
    {S3, St2} = children(S2, Depth, Seen1, St1),
    S4 = case Profile of
             openai_strict -> strict_object(S3);
             anthropic_strict -> closed_object(S3);
             gemini -> gemini_type(S3)
         end,
    {S4, St2};
node(S, _Depth, _Seen, St) ->
    {S, St}.

%% 子 schema：properties（名字 → schema）、items、组合、additionalProperties、not、$defs
children(S, Depth, Seen, St0) ->
    D = Depth + 1,
    lists:foldl(
      fun({K, V}, {Acc, St}) ->
              case kname(K) of
                  N when N =:= <<"properties">>; N =:= <<"$defs">>; N =:= <<"definitions">> ->
                      case is_map(V) of
                          true ->
                              {V1, St1} = map_values(V, D, Seen, St),
                              {Acc#{K => V1}, St1};
                          false ->
                              {Acc, St}
                      end;
                  N when N =:= <<"anyOf">>; N =:= <<"oneOf">>; N =:= <<"allOf">> ->
                      is_list(V) orelse fail(malformed, {N, V}),
                      {V1, St1} = list_values(V, D, Seen, St),
                      {Acc#{K => V1}, St1};
                  <<"items">> when is_list(V) ->
                      {V1, St1} = list_values(V, D, Seen, St),
                      {Acc#{K => V1}, St1};
                  N when N =:= <<"items">>; N =:= <<"additionalProperties">>; N =:= <<"not">> ->
                      {V1, St1} = node(V, D, Seen, St),
                      {Acc#{K => V1}, St1};
                  _ ->
                      {Acc, St}
              end
      end, {S, St0}, maps:to_list(S)).

map_values(M, Depth, Seen, St0) ->
    maps:fold(fun(K, V, {Acc, St}) ->
                      {V1, St1} = node(V, Depth, Seen, St),
                      {Acc#{K => V1}, St1}
              end, {#{}, St0}, M).

list_values(L, Depth, Seen, St0) ->
    {Rev, St} = lists:foldl(fun(V, {Acc, S}) ->
                                    {V1, S1} = node(V, Depth, Seen, S),
                                    {[V1 | Acc], S1}
                            end, {[], St0}, L),
    {lists:reverse(Rev), St}.

%%====================================================================
%% 不支持的关键字：删掉、写进 description
%%====================================================================

strip_unsupported(S, Profile) ->
    Removed = maps:filter(fun(K, V) -> unsupported(kname(K), V, Profile) end, S),
    case map_size(Removed) of
        0 -> S;
        _ -> describe(maps:without(maps:keys(Removed), S), Removed)
    end.

unsupported(K, V, Profile) when is_binary(K) ->
    lists:member(K, ?UNSUPPORTED_COMMON)
        orelse unsupported_format(K, V, Profile)
        orelse (Profile =:= anthropic_strict andalso unsupported_anthropic(K, V));
unsupported(_K, _V, _Profile) ->
    false.

unsupported_format(<<"format">>, V, openai_strict) -> not lists:member(bin(V), ?OPENAI_FORMATS);
unsupported_format(<<"format">>, V, anthropic_strict) -> not lists:member(bin(V), ?ANTHROPIC_FORMATS);
unsupported_format(_K, _V, _Profile) -> false.

unsupported_anthropic(K, _V) when K =:= <<"minimum">>; K =:= <<"maximum">>;
                                  K =:= <<"exclusiveMinimum">>; K =:= <<"exclusiveMaximum">>;
                                  K =:= <<"multipleOf">>; K =:= <<"minLength">>;
                                  K =:= <<"maxLength">> ->
    true;
unsupported_anthropic(K, V) when K =:= <<"minItems">>; K =:= <<"maxItems">> ->
    not (V =:= 0 orelse V =:= 1);
unsupported_anthropic(<<"pattern">>, V) ->
    not supported_pattern(V);
unsupported_anthropic(_K, _V) ->
    false.

%% Anthropic strict 的正则：不支持反向引用、环视、单词边界、> 100 次的重复
supported_pattern(P) when is_binary(P) -> pattern_ok(P);
supported_pattern(P) when is_list(P) ->
    try pattern_ok(unicode:characters_to_binary(P)) catch _:_ -> false end;
supported_pattern(_) -> false.

pattern_ok(<<>>) -> true;
pattern_ok(<<"\\", C, _/binary>>) when C >= $1, C =< $9 -> false;
pattern_ok(<<"\\", C, _/binary>>) when C =:= $b; C =:= $B; C =:= $k -> false;
pattern_ok(<<"\\", _C, Rest/binary>>) -> pattern_ok(Rest);
pattern_ok(<<"(?=", _/binary>>) -> false;
pattern_ok(<<"(?!", _/binary>>) -> false;
pattern_ok(<<"(?<=", _/binary>>) -> false;
pattern_ok(<<"(?<!", _/binary>>) -> false;
pattern_ok(<<"{", Rest/binary>>) ->
    case quantifier(Rest) of
        {ok, Nums, After} -> lists:all(fun(N) -> N =< 100 end, Nums) andalso pattern_ok(After);
        error -> pattern_ok(Rest)
    end;
pattern_ok(<<_, Rest/binary>>) -> pattern_ok(Rest).

%% `{n}` / `{n,}` / `{n,m}`：返回出现的数字
quantifier(Bin) ->
    case re:run(Bin, <<"^([0-9]+)(?:,([0-9]*))?}">>, [{capture, all, binary}]) of
        {match, [All | Groups]} ->
            Nums = [binary_to_integer(G) || G <- Groups, G =/= <<>>],
            {ok, Nums, binary:part(Bin, byte_size(All), byte_size(Bin) - byte_size(All))};
        nomatch ->
            error
    end.

%% 删掉的约束写进 description：另起一行 `约束：{JSON}`
describe(S, Removed) ->
    Json = constraint_json(maps:fold(fun(K, V, Acc) -> Acc#{kname(K) => V} end, #{}, Removed)),
    Line = <<"约束："/utf8, Json/binary>>,
    case kfind(S, description) of
        {ok, K, D} when is_binary(D), D =/= <<>> -> S#{K => <<D/binary, "\n", Line/binary>>};
        {ok, K, _} -> S#{K => Line};
        error -> S#{key(S, description) => Line}
    end.

constraint_json(M) ->
    try iolist_to_binary(json:encode(M))
    catch _:_ -> unicode:characters_to_binary(io_lib:format("~tp", [M]))
    end.

%% anthropic_strict：anyOf 不得与 type / properties 同层；enum / const 只允许标量
strict_checks(S, anthropic_strict) ->
    case kget(S, anyOf) of
        undefined -> ok;
        _ ->
            (kget(S, type) =:= undefined andalso kget(S, properties) =:= undefined)
                orelse fail(any_of_with_siblings, maps:keys(S))
    end,
    case kget(S, enum) of
        L when is_list(L) ->
            lists:all(fun is_scalar/1, L) orelse fail(complex_enum, L);
        _ -> ok
    end,
    case kfind(S, const) of
        {ok, _, C} -> is_scalar(C) orelse fail(complex_enum, C);
        error -> ok
    end,
    S;
strict_checks(S, _Profile) ->
    S.

is_scalar(V) -> is_binary(V) orelse is_number(V) orelse is_atom(V).

%%====================================================================
%% $ref / oneOf / allOf
%%====================================================================

%% 本文档内 $ref：目标与兄弟键深合并（兄弟键覆盖），沿当前路径出现过的引用即递归
resolve_ref(S, Seen, #st{root = Root} = St) ->
    case kget(S, '$ref') of
        undefined ->
            {S, Seen};
        Ref when is_binary(Ref) ->
            lists:member(Ref, Seen) andalso fail(recursive_ref, Ref),
            Target = pointer(Root, Ref),
            is_map(Target) orelse fail(missing_ref, Ref),
            Merged = deep_merge(Target, kdel(S, ['$ref'])),
            %% 目标本身也可能是 $ref
            resolve_ref(Merged, [Ref | Seen], St);
        Ref ->
            fail(malformed, {'$ref', Ref})
    end.

pointer(Root, <<"#">>) -> Root;
pointer(Root, <<"#/", Path/binary>>) ->
    Parts = [unescape(P) || P <- binary:split(Path, <<"/">>, [global])],
    lists:foldl(fun(_P, undefined) -> undefined;
                   (P, M) when is_map(M) -> kget_bin(M, P);
                   (P, L) when is_list(L) ->
                        try binary_to_integer(P) of
                            I when I >= 0, I < length(L) -> lists:nth(I + 1, L);
                            _ -> undefined
                        catch error:badarg -> undefined
                        end;
                   (_P, _) -> undefined
                end, Root, Parts);
pointer(_Root, Ref) ->
    fail(unsupported_ref, Ref).

unescape(P) ->
    binary:replace(binary:replace(P, <<"~1">>, <<"/">>, [global]), <<"~0">>, <<"~">>, [global]).

one_of_to_any_of(S) ->
    case kfind(S, oneOf) of
        {ok, K, V} -> (maps:remove(K, S))#{key(S, anyOf) => V};
        error -> S
    end.

%% allOf 就地合并；各分支 type 取交集，交集为空 ⇒ 报错（不可满足，不能静默改语义）
merge_all_of(S) ->
    case kfind(S, allOf) of
        {ok, K, V} when is_list(V) ->
            lists:foldl(fun(Sub, Acc) when is_map(Sub) -> merge_typed(Acc, Sub);
                           (Sub, _Acc) -> fail(malformed, {allOf, Sub})
                        end, maps:remove(K, S), V);
        {ok, _K, V} ->
            fail(malformed, {allOf, V});
        error ->
            S
    end.

merge_typed(Acc, Sub) ->
    case {kfind(Acc, type), kfind(Sub, type)} of
        {{ok, KA, TA}, {ok, KB, TB}} ->
            case type_intersection(type_list(TA), type_list(TB)) of
                [] -> fail(all_of_conflict, {TA, TB});
                Common ->
                    T = case Common of
                            [One] -> One;
                            Many -> Many
                        end,
                    Merged = deep_merge(maps:remove(KA, Acc), maps:remove(KB, Sub)),
                    Merged#{KA => T}
            end;
        _ ->
            deep_merge(Acc, Sub)
    end.

type_list(T) when is_list(T) -> [bin(X) || X <- T];
type_list(T) -> [bin(T)].

%% integer ⊂ number
type_intersection(A, B) ->
    dedup([T || T <- A, lists:member(T, B)
                        orelse (T =:= <<"integer">> andalso lists:member(<<"number">>, B))]
          ++ [<<"integer">> || lists:member(<<"number">>, A), lists:member(<<"integer">>, B)]).

%% 深合并：properties 递归合并、required 取并集（保序），其余右值覆盖
deep_merge(A, B) ->
    maps:fold(
      fun(K, V, Acc) ->
              case kname(K) of
                  <<"required">> ->
                      Old = case kget(Acc, required) of
                                L when is_list(L) -> L;
                                _ -> []
                            end,
                      New = case is_list(V) of true -> V; false -> [] end,
                      Acc1 = kdel(Acc, [required]),
                      Acc1#{K => dedup([bin(X) || X <- Old ++ New])};
                  _ ->
                      case {kfind(Acc, katom(K)), V} of
                          {{ok, K0, Old}, _} when is_map(Old), is_map(V) ->
                              (maps:remove(K0, Acc))#{K => deep_merge(Old, V)};
                          {{ok, K0, _}, _} ->
                              (maps:remove(K0, Acc))#{K => V};
                          {error, _} ->
                              Acc#{K => V}
                      end
              end
      end, A, B).

%%====================================================================
%% openai_strict / anthropic_strict：对象
%%====================================================================

object_node(S) ->
    type_name(kget(S, type)) =:= <<"object">> orelse is_map(kget(S, properties)).

check_closed(S) ->
    case kget(S, additionalProperties) of
        undefined -> ok;
        false -> ok;
        Other -> fail(open_object, Other)
    end.

%% anthropic_strict：只关 additionalProperties，required 原样、可选属性不改可空
closed_object(S) ->
    case object_node(S) of
        false ->
            S;
        true ->
            check_closed(S),
            (kdel(S, [additionalProperties]))#{key(S, additionalProperties) => false}
    end.

strict_object(S) ->
    case object_node(S) of
        false ->
            S;
        true ->
            check_closed(S),
            Props = case kget(S, properties) of
                        P when is_map(P) -> P;
                        _ -> #{}
                    end,
            OldReq = req_names(S),
            Names = lists:sort([bin(K) || K <- maps:keys(Props)]),
            Props1 = maps:map(fun(K, V) ->
                                      case lists:member(bin(K), OldReq) of
                                          true -> V;
                                          false -> nullable(V)
                                      end
                              end, Props),
            S1 = kdel(S, [additionalProperties, required, properties]),
            S1#{key(S, additionalProperties) => false,
                key(S, required) => dedup(OldReq ++ Names),
                key(S, properties) => Props1}
    end.

%% 可选属性 → 可空：
%%   有 const ⇒ anyOf [原 schema（不含 description）, {type: null}]；
%%   有 type ⇒ type 并上 "null"，有 enum 的 enum 里也加 null；
%%   只有 anyOf ⇒ 加 {type: null} 分支；都没有则原样
nullable(V) when is_map(V) ->
    case kfind(V, const) of
        {ok, _, null} ->
            V;
        {ok, _, _} ->
            {Desc, Inner} = case kfind(V, description) of
                                {ok, DK, D} -> {[{DK, D}], maps:remove(DK, V)};
                                error -> {[], V}
                            end,
            maps:from_list([{key(V, anyOf), [Inner, #{<<"type">> => <<"null">>}]} | Desc]);
        error ->
            nullable_enum(nullable_type(V))
    end;
nullable(V) ->
    V.

nullable_type(V) ->
    case kfind(V, type) of
        {ok, K, T} when is_list(T) ->
            case lists:any(fun is_null_type/1, T) of
                true -> V;
                false -> V#{K => T ++ [<<"null">>]}
            end;
        {ok, K, T} ->
            case is_null_type(T) of
                true -> V;
                false -> V#{K => [T, <<"null">>]}
            end;
        error ->
            case kfind(V, anyOf) of
                {ok, K, Alts} when is_list(Alts) ->
                    case lists:any(fun null_branch/1, Alts) of
                        true -> V;
                        false -> V#{K => Alts ++ [#{<<"type">> => <<"null">>}]}
                    end;
                _ ->
                    V
            end
    end.

nullable_enum(V) ->
    case kfind(V, enum) of
        {ok, K, L} when is_list(L) ->
            case lists:member(null, L) of
                true -> V;
                false -> V#{K => L ++ [null]}
            end;
        _ ->
            V
    end.

null_branch(B) when is_map(B) -> is_null_type(kget(B, type));
null_branch(_) -> false.

check_root(S) ->
    kget(S, anyOf) =:= undefined orelse fail(root_not_object, anyOf),
    kget(S, oneOf) =:= undefined orelse fail(root_not_object, oneOf),
    case kget(S, type) of
        T when is_list(T) -> lists:any(fun is_null_type/1, T) andalso fail(root_not_object, T);
        _ -> ok
    end,
    object_node(S) orelse fail(root_not_object, kget(S, type)),
    ok.

%%====================================================================
%% gemini
%%====================================================================

gemini_type(S) ->
    case kfind(S, type) of
        {ok, K, T} when is_list(T) ->
            NonNull = [X || X <- T, not is_null_type(X)],
            S1 = maps:remove(K, S),
            S2 = case NonNull of
                     [One] -> S1#{K => upper(One)};
                     _ -> S1#{K => [upper(X) || X <- NonNull]}
                 end,
            case length(NonNull) < length(T) of
                true -> S2#{key(S, nullable) => true};
                false -> S2
            end;
        {ok, K, T} ->
            S#{K => upper(T)};
        error ->
            S
    end.

upper(T) -> string:uppercase(bin(T)).

%%====================================================================
%% 键工具（atom / binary 两形）
%%====================================================================

kname(K) when is_atom(K) -> atom_to_binary(K, utf8);
kname(K) when is_binary(K) -> K;
kname(K) -> K.

katom(K) when is_atom(K) -> K;
katom(K) when is_binary(K) ->
    try binary_to_existing_atom(K, utf8) catch error:badarg -> K end;
katom(K) -> K.

%% 找关键字：先 atom key 再 binary key；返回实际用的 key
kfind(M, A) when is_atom(A) ->
    case maps:find(A, M) of
        {ok, V} -> {ok, A, V};
        error ->
            B = atom_to_binary(A, utf8),
            case maps:find(B, M) of
                {ok, V} -> {ok, B, V};
                error -> error
            end
    end;
kfind(M, B) when is_binary(B) ->
    case maps:find(B, M) of
        {ok, V} -> {ok, B, V};
        error -> error
    end.

kget(M, A) ->
    case kfind(M, A) of
        {ok, _, V} -> V;
        error -> undefined
    end.

kget_bin(M, B) ->
    case maps:find(B, M) of
        {ok, V} -> V;
        error ->
            try maps:get(binary_to_existing_atom(B, utf8), M, undefined)
            catch error:badarg -> undefined
            end
    end.

kdel(M, Atoms) ->
    lists:foldl(fun(A, Acc) -> maps:remove(atom_to_binary(A, utf8), maps:remove(A, Acc)) end,
                M, Atoms).

%% 新写入的关键字跟随节点键形
key(M, A) ->
    case lists:any(fun is_atom/1, maps:keys(M)) of
        true -> A;
        false -> atom_to_binary(A, utf8)
    end.

type_name(undefined) -> undefined;
type_name(T) when is_atom(T); is_binary(T) -> bin(T);
type_name(_) -> undefined.

is_null_type(T) when is_atom(T); is_binary(T) -> bin(T) =:= <<"null">>;
is_null_type(_) -> false.

bin(X) when is_binary(X) -> X;
bin(X) when is_atom(X) -> atom_to_binary(X, utf8);
bin(X) -> iolist_to_binary(io_lib:format("~tp", [X])).

dedup(L) ->
    lists:reverse(lists:foldl(fun(X, Acc) ->
                                      case lists:member(X, Acc) of
                                          true -> Acc;
                                          false -> [X | Acc]
                                      end
                              end, [], L)).
