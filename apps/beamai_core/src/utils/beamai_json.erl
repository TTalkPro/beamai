%%%-------------------------------------------------------------------
%%% @doc JSON 解码（数字精确版）与精确十进制解析
%%%
%%% `decode/1' 与 `json:decode/1' 语义一致（同样的错误、同样拒绝尾随非空白），
%%% 只换掉浮点回调：OTP 默认用 `binary_to_float/1'，|x| > 2^53 的整数值
%%% （如 `9007199254740993.0'）在解码时就被舍入成邻近的偶数，之后再也找不回原值。
%%% 这里的回调拿到的是数字原文：
%%%
%%%   - |x| < 2^53：照旧 `binary_to_float/1'（快路径，结果与默认逐位相同）
%%%   - |x| ≥ 2^53 且原文是整数值：按精确十进制算成整数（`9007199254740993.0' → 9007199254740993）
%%%   - 其余（有非零小数部分、超过长度 / 指数上限）：照旧给浮点
%%%
%%% 整数回调不动：无小数点、无指数的字面量仍走 OTP 的 `binary_to_integer/1' 快路径。
%%%
%%% `parse_decimal/1' 是数字串强转与上面的浮点回调共用的那一条解析路径
%%% （`beamai_tool_schema' 用它处理 `"9007199254740993.0"' 一类字符串参数）。
%%% @end
%%%-------------------------------------------------------------------
-module(beamai_json).

-export([decode/1]).
-export([parse_decimal/1, decimal_to_integer/1]).
-export([max_number_chars/0, max_exponent/0]).

-export_type([decimal/0]).

%% 去空白后的字符数、十进制指数的绝对值上限（防 "1e999999999" 一类输入让节点去算巨大整数）
-define(MAX_NUMBER_CHARS, 400).
-define(MAX_EXPONENT, 400).
%% 2^53：双精度能连续精确表示的整数上界
-define(TWO_POW_53, 9007199254740992).

%% 值 = mantissa × 10^exp10（都是整数，精确）；`text' 是给 binary_to_float 的规范写法
%% D.De±X；`plain' = 原文无小数点无指数。
-type decimal() :: #{mantissa := integer(), exp10 := integer(),
                     plain := boolean(), text := binary()}.

%%====================================================================
%% 解码
%%====================================================================

%% @doc 解码 JSON；与 `json:decode/1' 相同，只是大整数值的浮点字面量不丢精度
-spec decode(binary()) -> term().
decode(Bin) ->
    case json:decode(Bin, ok, #{float => fun decode_float/1}) of
        {Value, ok, <<>>} -> Value;
        %% json:decode/3 把值之后的空白吃掉、返回剩余；剩余非空 = 尾随垃圾，
        %% 与 json:decode/1 一样报错
        {_, ok, <<Byte, _/binary>>} -> error({invalid_byte, Byte})
    end.

%% @private 浮点回调（原文已由 json 规范成 `1.0e3' 这类写法）
decode_float(Text) ->
    F = binary_to_float(Text),
    case abs(F) < ?TWO_POW_53 of
        true -> F;
        false ->
            case parse_decimal(Text) of
                {ok, D} ->
                    case decimal_to_integer(D) of
                        {ok, I} -> I;
                        error -> F
                    end;
                {error, _} -> F
            end
    end.

%%====================================================================
%% 精确十进制
%%====================================================================

%% @doc 数字串 → 精确十进制
%%
%% 语法 `[+-]?\d+(\.\d+)?([eE][+-]?\d+)?'（先去首尾空白）；`3.'、`.5'、`0x10'、`1_000'、
%% `NaN'、`Infinity' 一律不认（`type'）。去空白后超过 400 字符 ⇒ `too_long'；
%% |指数| > 400 ⇒ `exp_range'（不去算 10^999999999）。
-spec parse_decimal(binary()) -> {ok, decimal()} | {error, type | too_long | exp_range}.
parse_decimal(Bin) ->
    S = string:trim(Bin),
    case byte_size(S) > ?MAX_NUMBER_CHARS of
        true -> {error, too_long};
        false -> parse_decimal_chars(binary_to_list(S))
    end.

%% @doc 整数值 → `{ok, Integer}'；有非零小数部分 ⇒ `error'（绝不截断）
-spec decimal_to_integer(decimal()) -> {ok, integer()} | error.
decimal_to_integer(#{mantissa := M, exp10 := E}) when E >= 0 ->
    {ok, M * pow10(E)};
decimal_to_integer(#{mantissa := M, exp10 := E}) ->
    D = pow10(-E),
    case M rem D of
        0 -> {ok, M div D};
        _ -> error
    end.

-spec max_number_chars() -> pos_integer().
max_number_chars() -> ?MAX_NUMBER_CHARS.

-spec max_exponent() -> pos_integer().
max_exponent() -> ?MAX_EXPONENT.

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
