%%%-------------------------------------------------------------------
%%% @doc beamai_json：大整数值浮点字面量精确解码（外部反馈 2026-12-27）
%%%-------------------------------------------------------------------
-module(beamai_json_tests).

-include_lib("eunit/include/eunit.hrl").

-define(D(B), beamai_json:decode(B)).

big_integral_float_exact_test_() ->
    [{"9007199254740993.0 不经浮点，精确成整数",
      ?_assertEqual(#{<<"n">> => 9007199254740993}, ?D(<<"{\"n\": 9007199254740993.0}">>))},
     ?_assertEqual(-9007199254740993, ?D(<<"-9007199254740993.000">>)),
     ?_assertEqual(9007199254740993, ?D(<<"9.007199254740993e15">>)),
     ?_assertEqual(100000000000000000000, ?D(<<"1e20">>)),
     ?_assertEqual(9007199254740992, ?D(<<"9007199254740992.0">>))].

ordinary_floats_unchanged_test_() ->
    %% |x| < 2^53 一律照旧 binary_to_float：与 json:decode/1 逐位相同
    [?_assertEqual(json:decode(B), ?D(B))
     || B <- [<<"1.5">>, <<"1e3">>, <<"-2E+5">>, <<"0.1">>, <<"1e-300">>,
              <<"9007199254740991.0">>, <<"[1.0, 2.5, {\"x\": 3.25}]">>]].

non_integral_or_huge_stays_float_test_() ->
    [{"有非零小数部分：仍是浮点",
      ?_assert(is_float(?D(<<"9007199254740993.5">>)))},
     {"指数上限内的整数值（1e308）也精确成整数",
      ?_assertEqual(binary_to_integer(<<"1", (binary:copy(<<"0">>, 308))/binary>>), ?D(<<"1e308">>))},
     {"原文超过长度上限：仍是浮点，不去建大整数",
      ?_assert(is_float(?D(<<"9007199254740993.", (binary:copy(<<"0">>, 400))/binary>>)))},
     {"溢出与 json:decode/1 一样报错",
      ?_assertError(_, ?D(<<"1e400">>))}].

integers_untouched_test_() ->
    %% 整数回调不动：纯整数字面量走 OTP 的 binary_to_integer/1
    [?_assertEqual(123456789012345678901234567890, ?D(<<"123456789012345678901234567890">>)),
     ?_assert(is_integer(?D(<<"5">>)))].

same_errors_as_json_decode_test_() ->
    [?_assertError(_, ?D(B)) || B <- [<<>>, <<"  ">>, <<"[1,">>, <<"1 2">>, <<"{} x">>]]
    ++ [?_assertEqual(#{}, ?D(<<" {}  ">>))].

jsonrpc_params_exact_test() ->
    %% MCP / A2A 的 JSON-RPC 入口（beamai_jsonrpc:decode/1）同样不丢精度
    {ok, #{<<"params">> := #{<<"arguments">> := #{<<"n">> := N}}}} =
        beamai_jsonrpc:decode(<<"{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"tools/call\","
                                "\"params\":{\"name\":\"t\",\"arguments\":{\"n\":9007199254740993.0}}}">>),
    ?assertEqual(9007199254740993, N).
