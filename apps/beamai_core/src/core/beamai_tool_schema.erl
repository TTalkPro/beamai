%%%-------------------------------------------------------------------
%%% @doc 工具参数 schema：单源双投影 + 边界强转 + 统一错误消息
%%%
%%% 对照 clj-agent 1.0 的工具 schema 重构（clj-agent `docs/tool-schema-design.md`），
%%% 设计见 `designs/tool_schema_unify.md`。
%%%
%%% == 两种来源，一个校验内核 ==
%%%
%%% - **参数声明**（tool spec 的 `parameters`，本项目自己的 DSL）是唯一事实源：
%%%   `params_to_json_schema/1` 投影成发给模型的 JSON Schema，运行时校验用的也是
%%%   **同一份**投影（交给 `beamai_json_schema` 的 strict 模式）——模型看到的约束
%%%   与运行时校验的约束不会漂移。
%%% - **外来 JSON Schema**（tool spec 的 `input_schema`，MCP / 内联工具）原样发给
%%%   模型，校验走 `beamai_json_schema` 的 **lenient**（放行优先）模式：宁可漏校验，
%%%   不可误拒合法调用。超出节点预算 / 深度上限的 schema 不校验（防恶意 schema）。
%%%
%%% == 边界强转（只对参数声明、只转顶层）==
%%%
%%% | 声明类型 | 接受 | 转换 | 拒绝 |
%%% |---|---|---|---|
%%% | integer | 整数、\|x\| ≤ 2^53 的整数值浮点、`"3"`、`"3.0"`、`"1e3"`（数字串按精确十进制算） | → 整数（不截断、不经浮点） | `"3.5"`、`"abc"`、`3.5`、超过 2^53 的浮点 |
%%% | float / number | 数字、`"3.5"`、`"1e3"` | 字符串 → 数字（纯整数写法给整数，其余一次正确舍入成浮点；数字原样） | `"abc"`、溢出 |
%%% | boolean | `true/false`、`"true"/"false"` | → 原子 | `"maybe"`、`1` |
%%% | string | 字符串 | 不转（数字不转成字符串） | — |
%%% | array / object | — | 不转 | — |
%%%
%%% 顶层参数给 `null` 视同未给（去掉再补 `default`）；未知键保留；嵌套对象 / 数组内部
%%% 不做深转。数字串的写法只认 `[+-]?\d+(\.\d+)?([eE][+-]?\d+)?`（去首尾空白），去空白后最多
%%% 400 字符、|指数| ≤ 400；强转从不创建 atom（参数键只经 `binary_to_existing_atom/2` 查找）。
%%%
%%% **任意层**的非必填属性给 `null` 也视同没给（校验时 `null_optional => absent`，
%%% 两条路径都开）：wire 上开了 OpenAI strict 时可选属性是可空且必填的，模型按文档
%%% 会给 `null`。与顶层的差别：嵌套层的 null **原样留在**交给 handler 的参数里
%%% （不删、不补 default），handler 要把 null 当「没给」处理。
%%%
%%% == 错误消息 ==
%%%
%%% 一行一处：`path: 说明（实为 值）`；缺参固定 `缺少必需参数: path`；多余键固定
%%% `多余参数: path`。路径写成 `opts.tags[1]`，回显的值超 200 字截断。汇总消息
%%% `参数校验失败（N 处）：…` 交给模型自纠。
%%% @end
%%%-------------------------------------------------------------------
-module(beamai_tool_schema).

-export([params_to_json_schema/1]).
-export([prepare_args/2]).
-export([coerce_args/2]).
-export([normalize_args/1]).
-export([format_errors/2]).
-export([error_message/1]).
-export([within_budget/1]).
-export([check_params/1]).

-export_type([prepared/0]).

%% 回显值的最大字数（码点）：模型可能把整篇内容塞进类型错的参数
-define(MAX_VALUE_CHARS, 200).
%% 数字串强转的上限：去空白后的字符数、十进制指数的绝对值（防 "1e999999999" 一类输入让节点去算巨大整数）
-define(MAX_NUMBER_CHARS, 400).
-define(MAX_EXPONENT, 400).
%% JSON 浮点能精确表示的整数上限 2^53
-define(MAX_SAFE_INT, 9007199254740992).
%% 外来 schema 的节点预算与深度上限（照 OpenAI strict_schema 的防御值）
-define(MAX_SCHEMA_NODES, 100000).
-define(MAX_SCHEMA_DEPTH, 100).

%% prepare_args/2 的结果：通过 → 交给 handler 的参数（已强转）；不通过 → 错误行
-type prepared() :: {ok, map()}
                  | {error, #{errors := [binary()], message := binary(),
                              details => [beamai_json_schema:error()]}}.

%% 参数声明里可投影到 JSON Schema 的约束：{声明键, JSON Schema 键}
-define(CONSTRAINT_KEYS,
        [{description, description},
         {enum, enum},
         {const, const},
         {format, format},
         {minimum, minimum},
         {maximum, maximum},
         {exclusive_minimum, exclusiveMinimum},
         {exclusive_maximum, exclusiveMaximum},
         {multiple_of, multipleOf},
         {pattern, pattern},
         {min_length, minLength},
         {max_length, maxLength},
         {min_items, minItems},
         {max_items, maxItems},
         {unique_items, uniqueItems}]).

%%====================================================================
%% wire 投影：参数声明 → JSON Schema
%%====================================================================

%% @doc 参数声明 → 发给模型的 JSON Schema（也是运行时校验的 schema）
%%
%% 认 `type` / `description` / `enum` / `const` / `format` / 数值边界
%% （`minimum` `maximum` `exclusive_minimum` `exclusive_maximum` `multiple_of`）/
%% 字符串（`pattern` `min_length` `max_length`）/ 数组（`items` `min_items`
%% `max_items` `unique_items`）/ 嵌套对象（`properties`，其中 `required => true`
%% 的进 `required`；`additional_properties`）。
-spec params_to_json_schema(map()) -> map().
params_to_json_schema(Params) when is_map(Params), map_size(Params) =:= 0 ->
    #{type => object, properties => #{}, required => []};
params_to_json_schema(Params) when is_map(Params) ->
    #{type => object,
      properties => properties(Params),
      required => required_names(Params)};
params_to_json_schema(_) ->
    #{type => object, properties => #{}, required => []}.

properties(Params) ->
    maps:fold(fun(K, Spec, Acc) ->
                      Acc#{beamai_utils:to_binary(K) => param_to_json_schema(Spec)}
              end, #{}, Params).

%% required 保持确定的次序（按名字排序），便于比对与缓存
required_names(Params) ->
    lists:sort([beamai_utils:to_binary(K)
                || {K, Spec} <- maps:to_list(Params),
                   is_map(Spec), maps:get(required, Spec, false) =:= true]).

param_to_json_schema(Spec) when is_map(Spec) ->
    Base = case maps:find(type, Spec) of
               {ok, Type} -> #{type => type_to_schema(Type)};
               error -> #{}
           end,
    WithConstraints = lists:foldl(
        fun({From, To}, Acc) ->
                case maps:find(From, Spec) of
                    {ok, V} -> Acc#{To => V};
                    error -> Acc
                end
        end, Base, ?CONSTRAINT_KEYS),
    WithItems = case maps:find(items, Spec) of
                    {ok, Item} when is_map(Item) ->
                        WithConstraints#{items => param_to_json_schema(Item)};
                    _ -> WithConstraints
                end,
    WithProps = case maps:find(properties, Spec) of
                    {ok, Props} when is_map(Props) ->
                        Nested = WithItems#{properties => properties(Props)},
                        case required_names(Props) of
                            [] -> Nested;
                            Req -> Nested#{required => Req}
                        end;
                    _ -> WithItems
                end,
    case maps:find(additional_properties, Spec) of
        {ok, AP} when is_boolean(AP) -> WithProps#{additionalProperties => AP};
        {ok, AP} when is_map(AP) -> WithProps#{additionalProperties => param_to_json_schema(AP)};
        _ -> WithProps
    end;
param_to_json_schema(_) ->
    #{}.

type_to_schema(string) -> string;
type_to_schema(integer) -> integer;
type_to_schema(float) -> number;
type_to_schema(number) -> number;
type_to_schema(boolean) -> boolean;
type_to_schema(array) -> array;
type_to_schema(object) -> object;
type_to_schema(Other) -> Other.

%%====================================================================
%% 运行时：强转 + 校验
%%====================================================================

%% @doc 执行前准备参数：按 tool spec 强转、补缺省值、校验
%%
%% - 有 `input_schema`（外来 JSON Schema）：不强转，lenient 校验，handler 收原参数；
%% - 否则按 `parameters`：顶层强转 → 补 `default` → strict 校验；
%% - 都通过后再跑作者的 `args_validator`（若有），只能收紧、不能放宽。
-spec prepare_args(map(), term()) -> prepared().
prepare_args(_ToolSpec, Args) when not is_map(Args) ->
    fail([<<"参数应为对象（实为 "/utf8, (value_text(Args))/binary, "）"/utf8>>], []);
prepare_args(#{input_schema := Schema} = ToolSpec, Args) when is_map(Schema) ->
    Norm = normalize_args(Args),
    case within_budget(Schema) of
        false ->
            author_check(ToolSpec, Args);
        true ->
            case beamai_json_schema:validate(Schema, Norm, #{mode => lenient,
                                                              null_optional => absent}) of
                ok -> author_check(ToolSpec, Args);
                {error, Errors} -> fail(format_errors(Errors, Norm), Errors)
            end
    end;
prepare_args(ToolSpec, Args) ->
    Params = maps:get(parameters, ToolSpec, #{}),
    {Coerced, CoerceLines, Failed} = coerce_args(Params, Args),
    Schema = params_to_json_schema(Params),
    Norm = normalize_args(Coerced),
    SchemaErrors = case beamai_json_schema:validate(Schema, Norm, #{null_optional => absent}) of
                       ok -> [];
                       {error, Es} -> [E || E <- Es, not failed_path(E, Failed)]
                   end,
    case CoerceLines ++ format_errors(SchemaErrors, Norm) of
        [] -> author_check(ToolSpec, Coerced);
        Lines -> fail(Lines, SchemaErrors)
    end.

%% 已报过强转失败的参数，schema 对同一参数的错误不再重复报
failed_path(#{path := Path} = E, Failed) ->
    Top = case binary:split(Path, <<"/">>, [global]) of
              [<<>>, Seg | _] -> Seg;
              _ -> case E of
                       #{property := P} when Path =:= <<>> -> P;
                       _ -> undefined
                   end
          end,
    lists:member(Top, Failed).

author_check(#{args_validator := Fun}, Args) when is_function(Fun, 1) ->
    try Fun(Args) of
        ok -> {ok, Args};
        true -> {ok, Args};
        {error, Reason} -> fail(reason_lines(Reason), []);
        false -> fail([<<"参数未通过校验"/utf8>>], []);
        Other -> fail(reason_lines(Other), [])
    catch
        Class:Reason ->
            fail([unicode:characters_to_binary(io_lib:format("参数校验器异常：~tp:~tp", [Class, Reason]))], [])
    end;
author_check(_ToolSpec, Args) ->
    {ok, Args}.

reason_lines(B) when is_binary(B) -> [B];
reason_lines([B | _] = L) when is_binary(B) -> [to_line(X) || X <- L];
reason_lines(Other) -> [to_line(Other)].

to_line(B) when is_binary(B) -> B;
to_line(Other) -> unicode:characters_to_binary(io_lib:format("~tp", [Other])).

fail(Lines, Details) ->
    {error, #{errors => Lines, message => error_message(Lines), details => Details}}.

%% @doc 顶层边界强转（见模块文档的强转表）
%%
%% 返回 `{强转后的参数, 强转失败的错误行, 强转失败的参数名（binary）}`。
%% 参数值写回调用方原来用的键（binary 或 atom）；缺失的参数补 `default`
%% （键形跟随调用方：参数全是 atom 键且声明键是 atom 时用 atom，否则 binary）。
-spec coerce_args(map(), map()) -> {map(), [binary()], [binary()]}.
coerce_args(Params, Args) when is_map(Params), is_map(Args) ->
    AtomStyle = map_size(Args) > 0 andalso lists:all(fun is_atom/1, maps:keys(Args)),
    {A, L, F} = maps:fold(
      fun(Key, Spec, {AccArgs, Lines, Failed}) when is_map(Spec) ->
              Name = beamai_utils:to_binary(Key),
              case find_arg(Key, Name, AccArgs) of
                  {ok, ArgKey, null} ->
                      fill_default(Key, Name, Spec, AtomStyle,
                                   {maps:remove(ArgKey, AccArgs), Lines, Failed});
                  {ok, ArgKey, Value} ->
                      case coerce_value(maps:get(type, Spec, undefined), Value) of
                          {ok, V} ->
                              {AccArgs#{ArgKey => V}, Lines, Failed};
                          {error, Why} ->
                              Line = <<Name/binary, ": "/utf8,
                                       (coerce_reason(Why, maps:get(type, Spec)))/binary,
                                       "（实为 "/utf8, (value_text(Value))/binary, "）"/utf8>>,
                              {AccArgs, [Line | Lines], [Name | Failed]}
                      end;
                  error ->
                      fill_default(Key, Name, Spec, AtomStyle, {AccArgs, Lines, Failed})
              end;
         (_Key, _Spec, Acc) ->
              Acc
      end, {Args, [], []}, Params),
    {A, lists:sort(L), F}.

fill_default(Key, Name, #{default := Default}, AtomStyle, {Args, Lines, Failed}) ->
    K = case AtomStyle andalso is_atom(Key) of
            true -> Key;
            false -> Name
        end,
    {Args#{K => Default}, Lines, Failed};
fill_default(_Key, _Name, _Spec, _AtomStyle, Acc) ->
    Acc.

find_arg(Key, Name, Args) ->
    case maps:find(Name, Args) of
        {ok, V} -> {ok, Name, V};
        error when is_atom(Key) ->
            case maps:find(Key, Args) of
                {ok, V} -> {ok, Key, V};
                error -> error
            end;
        error ->
            try binary_to_existing_atom(Name, utf8) of
                A -> case maps:find(A, Args) of
                         {ok, V} -> {ok, A, V};
                         error -> error
                     end
            catch error:badarg -> error
            end
    end.

%% 强转失败原因：type（类型 / 写法不对）| too_long | exp_range | unsafe_float | out_of_range
coerce_value(integer, V) when is_integer(V) -> {ok, V};
coerce_value(integer, V) when is_float(V) ->
    %% JSON 浮点：只收 |x| ≤ 2^53 的整数值。更大的浮点在 JSON 解码时就已丢了精度
    %% （9007199254740993.0 解码成 9007199254740992.0），无从知道模型原本写的是哪个数，不猜
    case V == trunc(V) of
        false -> {error, type};
        true when abs(V) =< ?MAX_SAFE_INT -> {ok, trunc(V)};
        true -> {error, unsafe_float}
    end;
coerce_value(integer, V) when is_binary(V) ->
    %% 数字串按精确十进制算（不经浮点）：整数值精确收下，有小数部分拒绝，绝不截断
    case parse_decimal(V) of
        {ok, #{mantissa := M, exp10 := E}} when E >= 0 -> {ok, M * pow10(E)};
        {ok, #{mantissa := M, exp10 := E}} ->
            D = pow10(-E),
            case M rem D of
                0 -> {ok, M div D};
                _ -> {error, type}
            end;
        {error, _} = Err -> Err
    end;
coerce_value(integer, _) -> {error, type};
coerce_value(T, V) when (T =:= float orelse T =:= number), is_number(V) -> {ok, V};
coerce_value(T, V) when (T =:= float orelse T =:= number), is_binary(V) ->
    case parse_decimal(V) of
        %% 纯整数写法（无小数点、无指数）照旧给整数
        {ok, #{mantissa := M, plain := true}} -> {ok, M};
        {ok, #{text := Canonical}} ->
            %% 规范写法 D.De±X 交给 binary_to_float：一次正确舍入；溢出即 badarg
            try {ok, binary_to_float(Canonical)}
            catch error:badarg -> {error, out_of_range}
            end;
        {error, _} = Err -> Err
    end;
coerce_value(T, _) when T =:= float; T =:= number -> {error, type};
coerce_value(boolean, V) when is_boolean(V) -> {ok, V};
coerce_value(boolean, V) when is_binary(V) ->
    case string:lowercase(string:trim(V)) of
        <<"true">> -> {ok, true};
        <<"false">> -> {ok, false};
        _ -> {error, type}
    end;
coerce_value(boolean, _) -> {error, type};
%% string / array / object / 未声明类型：不转，类型错交给 schema 报
coerce_value(_, V) -> {ok, V}.

%% @private 数字串 → 精确十进制
%%
%% 语法 `[+-]?\d+(\.\d+)?([eE][+-]?\d+)?`（先去首尾空白）；`3.`、`.5`、`0x10`、`1_000`、
%% `NaN`、`Infinity` 一律不认。去空白后超过 400 字符 ⇒ too_long；|指数| > 400 ⇒ exp_range
%% （不去算 10^999999999）。值 = mantissa × 10^exp10（都是整数，精确）；`text` 是给
%% binary_to_float 的规范写法；`plain` = 无小数点无指数。
parse_decimal(Bin) ->
    S = string:trim(Bin),
    case byte_size(S) > ?MAX_NUMBER_CHARS of
        true -> {error, too_long};
        false -> parse_decimal_chars(binary_to_list(S))
    end.

parse_decimal_chars(L0) ->
    {Sign, L1} = case L0 of
                     [$- | T] -> {"-", T};
                     [$+ | T] -> {"", T};
                     _ -> {"", L0}
                 end,
    {Int, L2} = lists:splitwith(fun is_digit/1, L1),
    {Frac, L3, Dot} = case L2 of
                          [$. | T2] ->
                              {F, R} = lists:splitwith(fun is_digit/1, T2),
                              {F, R, true};
                          _ ->
                              {[], L2, false}
                      end,
    Exp = case L3 of
              [] -> {ok, 0, false};
              [C | T3] when C =:= $e; C =:= $E ->
                  {ESign, T4} = case T3 of
                                    [$- | X] -> {-1, X};
                                    [$+ | X] -> {1, X};
                                    _ -> {1, T3}
                                end,
                  case T4 =/= [] andalso lists:all(fun is_digit/1, T4) of
                      %% 先比位数再转整数：不为一串上百位的指数建大整数
                      true when length(T4) =< 4 -> {ok, ESign * list_to_integer(T4), true};
                      true -> exp_range;
                      false -> syntax
                  end;
              _ ->
                  syntax
          end,
    case {Int, Dot andalso Frac =:= [], Exp} of
        {[], _, _} -> {error, type};
        {_, true, _} -> {error, type};
        {_, _, syntax} -> {error, type};
        {_, _, exp_range} -> {error, exp_range};
        {_, _, {ok, E, _}} when abs(E) > ?MAX_EXPONENT -> {error, exp_range};
        {_, _, {ok, E, HasExp}} ->
            FracDigits = case Frac of [] -> "0"; _ -> Frac end,
            {ok, #{mantissa => list_to_integer(Sign ++ Int ++ Frac),
                   exp10 => E - length(Frac),
                   plain => not Dot andalso not HasExp,
                   text => list_to_binary([Sign, Int, $., FracDigits, $e, integer_to_list(E)])}}
    end.

is_digit(C) -> C >= $0 andalso C =< $9.

pow10(0) -> 1;
pow10(N) when N > 0 -> list_to_integer([$1 | lists:duplicate(N, $0)]).

%% @private 强转失败那一行的说明
coerce_reason(type, Type) -> <<"应为"/utf8, (type_label(Type))/binary>>;
coerce_reason(too_long, _) ->
    <<"数字过长（最多 "/utf8, (integer_to_binary(?MAX_NUMBER_CHARS))/binary, " 个字符）"/utf8>>;
coerce_reason(exp_range, _) ->
    <<"指数超出范围（|e| ≤ "/utf8, (integer_to_binary(?MAX_EXPONENT))/binary, "）"/utf8>>;
coerce_reason(unsafe_float, _) ->
    <<"超出可精确表示的整数范围（±2^53），请直接给整数"/utf8>>;
coerce_reason(out_of_range, _) ->
    <<"超出浮点数范围"/utf8>>.

type_label(integer) -> <<"整数"/utf8>>;
type_label(float) -> <<"数字"/utf8>>;
type_label(number) -> <<"数字"/utf8>>;
type_label(boolean) -> <<"布尔值"/utf8>>;
type_label(string) -> <<"字符串"/utf8>>;
type_label(array) -> <<"数组"/utf8>>;
type_label(object) -> <<"对象"/utf8>>;
type_label(_) -> <<"值"/utf8>>.

%% @doc 校验用的参数形状：各层 map 的 atom 键转成 binary（与 JSON 解码一致）
%%
%% 模型给的参数本来就是 binary 键；这里给直接调用 `beamai_tool:invoke/2,3`
%% 时用 atom 键的调用方兜底。值本身不动；handler 收到的仍是原参数。
-spec normalize_args(term()) -> term().
normalize_args(M) when is_map(M) ->
    maps:fold(fun(K, V, Acc) -> Acc#{norm_key(K) => normalize_args(V)} end, #{}, M);
normalize_args(L) when is_list(L) ->
    [normalize_args(X) || X <- L];
normalize_args(V) ->
    V.

norm_key(K) when is_atom(K), K =/= true, K =/= false, K =/= null -> atom_to_binary(K, utf8);
norm_key(K) -> K.

%%====================================================================
%% 错误消息
%%====================================================================

%% @doc `beamai_json_schema` 的错误 → 一处一行的人话
%%
%% Instance 用来按路径取出错的值回显。同一句只留一条。
-spec format_errors([beamai_json_schema:error()], term()) -> [binary()].
format_errors(Errors, Instance) ->
    dedup([format_error(E, Instance) || E <- Errors]).

format_error(#{keyword := required, path := Path, property := Prop}, _Instance) ->
    <<"缺少必需参数: "/utf8, (dotted(segments(Path) ++ [Prop]))/binary>>;
format_error(#{keyword := additionalProperties, path := Path, property := Prop}, _Instance) ->
    <<"多余参数: "/utf8, (dotted(segments(Path) ++ [Prop]))/binary>>;
format_error(#{path := Path, message := Msg}, Instance) ->
    Segs = segments(Path),
    Where = case Segs of
                [] -> <<"参数"/utf8>>;
                _ -> dotted(Segs)
            end,
    case lookup(Segs, Instance) of
        {ok, Value} ->
            <<Where/binary, ": ", Msg/binary, "（实为 "/utf8, (value_text(Value))/binary, "）"/utf8>>;
        error ->
            <<Where/binary, ": ", Msg/binary>>
    end.

dedup(Lines) ->
    lists:reverse(lists:foldl(fun(L, Acc) ->
                                      case lists:member(L, Acc) of
                                          true -> Acc;
                                          false -> [L | Acc]
                                      end
                              end, [], Lines)).

segments(<<>>) -> [];
segments(<<"/", Rest/binary>>) -> binary:split(Rest, <<"/">>, [global]);
segments(Path) -> binary:split(Path, <<"/">>, [global]).

dotted(Segs) ->
    iolist_to_binary(
      lists:foldl(fun(Seg, <<>>) -> Seg;
                     (Seg, Acc) ->
                          case is_index(Seg) of
                              true -> [Acc, "[", Seg, "]"];
                              false -> [Acc, ".", Seg]
                          end
                  end, <<>>, Segs)).

is_index(<<>>) -> false;
is_index(Seg) -> lists:all(fun(C) -> C >= $0 andalso C =< $9 end, binary_to_list(Seg)).

lookup([], V) -> {ok, V};
lookup([Seg | Rest], M) when is_map(M) ->
    case maps:find(Seg, M) of
        {ok, V} -> lookup(Rest, V);
        error -> error
    end;
lookup([Seg | Rest], L) when is_list(L) ->
    case is_index(Seg) of
        true ->
            I = binary_to_integer(Seg),
            case I < length(L) of
                true -> lookup(Rest, lists:nth(I + 1, L));
                false -> error
            end;
        false -> error
    end;
lookup(_, _) -> error.

%% 值 → 错误行里的片段（JSON 写法，过长截断）
value_text(V) ->
    Text = try iolist_to_binary(json:encode(V))
           catch _:_ -> unicode:characters_to_binary(io_lib:format("~tp", [V]))
           end,
    case string:length(Text) of
        N when N > ?MAX_VALUE_CHARS ->
            <<(string:slice(Text, 0, ?MAX_VALUE_CHARS))/binary,
              "…（共 "/utf8, (integer_to_binary(N))/binary, " 字）"/utf8>>;
        _ ->
            Text
    end.

%% @doc 错误行 → 交给模型的汇总消息
-spec error_message([binary()]) -> binary().
error_message([Line]) ->
    <<"参数校验失败（1 处）："/utf8, Line/binary>>;
error_message(Lines) ->
    N = integer_to_binary(length(Lines)),
    iolist_to_binary([<<"参数校验失败（"/utf8>>, N, <<" 处）：\n"/utf8>>,
                      lists:join(<<"\n">>, [[<<"- ">>, L] || L <- Lines])]).

%%====================================================================
%% 外来 schema 加固 / 声明自检
%%====================================================================

%% @doc 外来 schema 是否在节点预算（100000）与深度上限（100）之内
%%
%% 超出的 schema 不做运行时校验（放行优先），也不该原样遍历第二遍。
-spec within_budget(term()) -> boolean().
within_budget(Schema) ->
    try count(Schema, 0, 0) of
        _ -> true
    catch throw:over_budget -> false
    end.

count(_X, _Depth, N) when N > ?MAX_SCHEMA_NODES -> throw(over_budget);
count(_X, Depth, _N) when Depth > ?MAX_SCHEMA_DEPTH -> throw(over_budget);
count(M, Depth, N) when is_map(M) ->
    maps:fold(fun(_K, V, Acc) -> count(V, Depth + 1, Acc) end, N + 1, M);
count(L, Depth, N) when is_list(L) ->
    lists:foldl(fun(V, Acc) -> count(V, Depth + 1, Acc) end, N + 1, L);
count(_X, _Depth, N) ->
    N + 1.

%% @doc 参数声明自检（装配期 fail fast）：正则能编译、约束值形状对
%%
%% 返回 `[{invalid_param, 路径, 原因}]`，空表示无误。
-spec check_params(term()) -> [{invalid_param, binary(), term()}].
check_params(Params) when is_map(Params) ->
    lists:append([check_param(beamai_utils:to_binary(K), Spec)
                  || {K, Spec} <- maps:to_list(Params)]);
check_params(undefined) ->
    [];
check_params(Other) ->
    [{invalid_param, <<>>, {not_a_map, Other}}].

check_param(Path, Spec) when is_map(Spec) ->
    Pattern = case maps:find(pattern, Spec) of
                  {ok, P} when is_binary(P); is_list(P) ->
                      case re:compile(P, [unicode]) of
                          {ok, _} -> [];
                          {error, R} -> [{invalid_param, Path, {bad_pattern, R}}]
                      end;
                  {ok, P} -> [{invalid_param, Path, {bad_pattern, P}}];
                  error -> []
              end,
    Numbers = [{invalid_param, Path, {not_a_number, K}}
               || K <- [minimum, maximum, exclusive_minimum, exclusive_maximum, multiple_of],
                  maps:is_key(K, Spec), not is_number(maps:get(K, Spec))],
    Lengths = [{invalid_param, Path, {not_a_non_neg_integer, K}}
               || K <- [min_length, max_length, min_items, max_items],
                  maps:is_key(K, Spec),
                  not (is_integer(maps:get(K, Spec)) andalso maps:get(K, Spec) >= 0)],
    Enum = case maps:find(enum, Spec) of
               {ok, E} when not is_list(E) -> [{invalid_param, Path, {enum_not_list, E}}];
               _ -> []
           end,
    Items = case maps:find(items, Spec) of
                {ok, I} when is_map(I) -> check_param(<<Path/binary, "[]">>, I);
                _ -> []
            end,
    Props = case maps:find(properties, Spec) of
                {ok, Ps} when is_map(Ps) ->
                    lists:append([check_param(<<Path/binary, ".", (beamai_utils:to_binary(K))/binary>>, S)
                                  || {K, S} <- maps:to_list(Ps)]);
                _ -> []
            end,
    Pattern ++ Numbers ++ Lengths ++ Enum ++ Items ++ Props;
check_param(Path, Other) ->
    [{invalid_param, Path, {not_a_map, Other}}].
