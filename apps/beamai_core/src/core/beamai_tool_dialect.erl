%%%-------------------------------------------------------------------
%%% @doc 工具参数 schema 的 wire 方言（纯函数，JSON Schema → JSON Schema）
%%%
%%% 对照 clj-agent 1.0 的 `im.ttalk.agent.tool-dialect`，设计见
%%% `designs/tool_schema_unify.md` §4。方言变换**不参与校验**（校验见
%%% beamai_tool_schema），只在发给模型之前改写 schema 的写法。
%%%
%%% profile：
%%%
%%% - `default`：原样返回（类 Claude 的宽方言，现状）。
%%% - `openai_strict`：OpenAI strict mode——`additionalProperties: false` 铺满、
%%%   `required` = 全部属性；原来不在 `required` 里的属性改成可空（type 并上
%%%   `"null"`，或 anyOf 里加 `{type: null}`），模型可以给 null 表示「没给」，
%%%   beamai_tool_schema 把顶层 null 当作未给；`oneOf → anyOf`；`allOf` 就地合并；
%%%   本文档内 `$ref` 展开（递归引用报错）、根上的 `$defs` / `definitions` 删掉。
%%%   **open object**（`additionalProperties` 显式为 true 或 schema）报错，不静默改语义；
%%%   根必须是对象（不得是 anyOf / 可空对象）。
%%% - `gemini`：Gemini functionDeclarations——`type` 大写；`[T, "null"]` → `nullable: true`。
%%%
%%% 加固（照 OpenAI `strict_schema.py`）：节点预算 100000、深度上限 100——防第三方
%%% （MCP）schema 的 `$ref` 扇出与深嵌套。超限报错。
%%%
%%% schema 的关键字 atom / binary key 都认；新写入的关键字跟随该节点的键形
%%% （节点里有 atom key 就写 atom，否则写 binary）。
%%% @end
%%%-------------------------------------------------------------------
-module(beamai_tool_dialect).

-export([transform/2]).
-export_type([profile/0, reason/0]).

-define(MAX_NODES, 100000).
-define(MAX_DEPTH, 100).

-type profile() :: default | openai_strict | gemini.
-type reason() :: {node_budget | depth_limit | recursive_ref | missing_ref | unsupported_ref
                   | malformed | open_object | root_not_object | unknown_profile, term()}.

%% 遍历状态：根（解析 $ref 用）、profile、已用节点数
-record(st, {root :: map(), profile :: profile(), nodes = 0 :: non_neg_integer()}).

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
                                (Profile =:= openai_strict orelse Profile =:= gemini) ->
    try
        {Out, _St} = node(Schema, 0, [], #st{root = Schema, profile = Profile}),
        case Profile of
            openai_strict ->
                check_root(Out),
                {ok, kdel(Out, ['$defs', definitions])};
            gemini ->
                {ok, Out}
        end
    catch
        throw:{dialect_error, Reason} -> {error, Reason}
    end;
transform(Schema, Profile) when is_map(Schema) ->
    {error, {unknown_profile, Profile}};
transform(Schema, _Profile) ->
    {error, {root_not_object, Schema}}.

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
    {S1, Seen1} = resolve_ref(S, Seen, St1),
    S2 = case St1#st.profile of
             openai_strict -> merge_all_of(one_of_to_any_of(S1));
             gemini -> S1
         end,
    {S3, St2} = children(S2, Depth, Seen1, St1),
    S4 = case St2#st.profile of
             openai_strict -> strict_object(S3);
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

merge_all_of(S) ->
    case kfind(S, allOf) of
        {ok, K, V} when is_list(V) ->
            lists:foldl(fun(Sub, Acc) when is_map(Sub) -> deep_merge(Acc, Sub);
                           (Sub, _Acc) -> fail(malformed, {allOf, Sub})
                        end, maps:remove(K, S), V);
        {ok, _K, V} ->
            fail(malformed, {allOf, V});
        error ->
            S
    end.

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
%% openai_strict
%%====================================================================

object_node(S) ->
    type_name(kget(S, type)) =:= <<"object">> orelse is_map(kget(S, properties)).

strict_object(S) ->
    case object_node(S) of
        false ->
            S;
        true ->
            case kget(S, additionalProperties) of
                undefined -> ok;
                false -> ok;
                Other -> fail(open_object, Other)
            end,
            Props = case kget(S, properties) of
                        P when is_map(P) -> P;
                        _ -> #{}
                    end,
            OldReq = case kget(S, required) of
                         L when is_list(L) -> [bin(X) || X <- L];
                         _ -> []
                     end,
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

%% 可选属性 → 可空：type 并上 "null"；只有 anyOf 时加 {type: null}；都没有则原样
nullable(V) when is_map(V) ->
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
                    V#{K => Alts ++ [#{<<"type">> => <<"null">>}]};
                _ ->
                    V
            end
    end;
nullable(V) ->
    V.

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
