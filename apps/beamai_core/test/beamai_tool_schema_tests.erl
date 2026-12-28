%%%-------------------------------------------------------------------
%%% @doc 工具参数 schema 统一（designs/tool_schema_unify.md）测试
%%%
%%% 覆盖：参数声明 → JSON Schema 投影（约束 / 嵌套 required）、边界强转、
%%% 缺省值、外来 input_schema 的放行优先校验、错误消息格式、作者校验器、
%%% 装配期自检、节点预算、invoke 接线、tool_availability_filter。
%%% @end
%%%-------------------------------------------------------------------
-module(beamai_tool_schema_tests).

-include_lib("eunit/include/eunit.hrl").

%%====================================================================
%% 投影
%%====================================================================

projection_test_() ->
    [
     {"约束投影到 JSON Schema（camelCase）",
      fun() ->
          S = beamai_tool_schema:params_to_json_schema(
                #{n => #{type => integer, minimum => 1, maximum => 10, required => true},
                  s => #{type => string, pattern => <<"^a">>, min_length => 2, max_length => 5},
                  l => #{type => array, items => #{type => string}, min_items => 1}}),
          #{properties := #{<<"n">> := N, <<"s">> := Str, <<"l">> := L},
            required := [<<"n">>]} = S,
          ?assertEqual(#{type => integer, minimum => 1, maximum => 10}, N),
          ?assertEqual(#{type => string, pattern => <<"^a">>, minLength => 2, maxLength => 5}, Str),
          ?assertEqual(#{type => array, items => #{type => string}, minItems => 1}, L)
      end},
     {"嵌套对象的 required 与 additionalProperties 不再丢",
      fun() ->
          S = beamai_tool_schema:params_to_json_schema(
                #{o => #{type => object, additional_properties => false,
                         properties => #{city => #{type => string, required => true},
                                         zip => #{type => string}}}}),
          #{properties := #{<<"o">> := O}} = S,
          ?assertEqual([<<"city">>], maps:get(required, O)),
          ?assertEqual(false, maps:get(additionalProperties, O))
      end},
     {"空声明 → 空对象 schema",
      ?_assertEqual(#{type => object, properties => #{}, required => []},
                    beamai_tool_schema:params_to_json_schema(#{}))}
    ].

%%====================================================================
%% 强转 + 校验（parameters）
%%====================================================================

params() ->
    #{n => #{type => integer, required => true, minimum => 1},
      x => #{type => float},
      b => #{type => boolean},
      s => #{type => string},
      lim => #{type => integer, default => 20}}.

tool() -> #{name => <<"t">>, handler => fun(A) -> {ok, A} end, parameters => params()}.

coercion_test_() ->
    [
     {"数字字符串强转成声明类型，handler 收到干净值",
      fun() ->
          {ok, A} = beamai_tool_schema:prepare_args(
                      tool(), #{<<"n">> => <<"3">>, <<"x">> => <<"2.5">>, <<"b">> => <<"TRUE">>}),
          ?assertEqual(3, maps:get(<<"n">>, A)),
          ?assertEqual(2.5, maps:get(<<"x">>, A)),
          ?assertEqual(true, maps:get(<<"b">>, A))
      end},
     {"\"3.0\" 与 3.0 收为整数 3；3.5 / \"3.5\" 拒绝",
      fun() ->
          ?assertMatch({ok, #{<<"n">> := 3}},
                       beamai_tool_schema:prepare_args(tool(), #{<<"n">> => <<"3.0">>})),
          ?assertMatch({ok, #{<<"n">> := 3}},
                       beamai_tool_schema:prepare_args(tool(), #{<<"n">> => 3.0})),
          {error, #{errors := [E1]}} = beamai_tool_schema:prepare_args(tool(), #{<<"n">> => 3.5}),
          ?assertEqual(<<"n: 应为整数（实为 3.5）"/utf8>>, E1),
          {error, #{errors := [E2]}} = beamai_tool_schema:prepare_args(tool(), #{<<"n">> => <<"3.5">>}),
          ?assertEqual(<<"n: 应为整数（实为 \"3.5\"）"/utf8>>, E2)
      end},
     {"超大整数不溢出（Erlang 大整数）",
      ?_assertMatch({ok, #{<<"n">> := 100000000000000000000}},
                    beamai_tool_schema:prepare_args(tool(), #{<<"n">> => <<"100000000000000000000">>}))},
     {"string 不把数字转成字符串",
      fun() ->
          {error, #{errors := [E]}} =
              beamai_tool_schema:prepare_args(tool(), #{<<"n">> => 1, <<"s">> => 5}),
          ?assertMatch(<<"s: ", _/binary>>, E)
      end},
     {"顶层 null 视同未给，补 default；必需参数给 null 报缺参",
      fun() ->
          {ok, A} = beamai_tool_schema:prepare_args(tool(), #{<<"n">> => 1, <<"lim">> => null,
                                                              <<"s">> => null}),
          ?assertEqual(20, maps:get(<<"lim">>, A)),
          ?assertNot(maps:is_key(<<"s">>, A)),
          {error, #{errors := [E]}} = beamai_tool_schema:prepare_args(tool(), #{<<"n">> => null}),
          ?assertEqual(<<"缺少必需参数: n"/utf8>>, E)
      end},
     {"atom 键调用方：值写回原键，default 跟随 atom 键形",
      fun() ->
          {ok, A} = beamai_tool_schema:prepare_args(tool(), #{n => <<"7">>}),
          ?assertEqual(#{n => 7, lim => 20}, A)
      end},
     {"未知键保留",
      ?_assertMatch({ok, #{<<"extra">> := 1}},
                    beamai_tool_schema:prepare_args(tool(), #{<<"n">> => 1, <<"extra">> => 1}))},
     {"强转失败与约束错误一次报全，同一参数不重复报",
      fun() ->
          {error, #{errors := Errs, message := Msg}} =
              beamai_tool_schema:prepare_args(tool(), #{<<"n">> => <<"abc">>, <<"x">> => <<"y">>}),
          ?assertEqual(2, length(Errs)),
          ?assertMatch(<<"参数校验失败（2 处）：\n- "/utf8, _/binary>>, Msg)
      end},
     {"数值约束作用在强转后的值上",
      fun() ->
          {error, #{errors := [E]}} = beamai_tool_schema:prepare_args(tool(), #{<<"n">> => <<"0">>}),
          ?assertEqual(<<"n: 小于 minimum 1（实为 0）"/utf8>>, E)
      end},
     {"参数不是对象",
      fun() ->
          {error, #{errors := [E]}} = beamai_tool_schema:prepare_args(tool(), bad),
          ?assertEqual(<<"参数应为对象（实为 \"bad\"）"/utf8>>, E)
      end}
    ].

nested_test_() ->
    Tool = #{name => <<"t">>, handler => fun(A) -> {ok, A} end,
             parameters => #{o => #{type => object, required => true,
                                    additional_properties => false,
                                    properties => #{city => #{type => string, required => true},
                                                    tags => #{type => array,
                                                              items => #{type => integer}}}}}},
    [
     {"嵌套缺参用点路径",
      fun() ->
          {error, #{errors := [E]}} = beamai_tool_schema:prepare_args(Tool, #{<<"o">> => #{}}),
          ?assertEqual(<<"缺少必需参数: o.city"/utf8>>, E)
      end},
     {"嵌套多余参数",
      fun() ->
          {error, #{errors := [E]}} =
              beamai_tool_schema:prepare_args(Tool, #{<<"o">> => #{<<"city">> => <<"x">>,
                                                                  <<"zz">> => 1}}),
          ?assertEqual(<<"多余参数: o.zz"/utf8>>, E)
      end},
     {"数组下标路径 + 回显值",
      fun() ->
          {error, #{errors := [E]}} =
              beamai_tool_schema:prepare_args(Tool, #{<<"o">> => #{<<"city">> => <<"x">>,
                                                                  <<"tags">> => [1, <<"2">>]}}),
          ?assertMatch(<<"o.tags[1]: ", _/binary>>, E),
          ?assertNotEqual(nomatch, binary:match(E, <<"（实为 \"2\"）"/utf8>>))
      end},
     {"嵌套 atom 键（直接调用方）归一后校验",
      ?_assertMatch({ok, _}, beamai_tool_schema:prepare_args(Tool, #{o => #{city => <<"x">>}}))}
    ].

long_value_test() ->
    Long = binary:copy(<<"啊"/utf8>>, 500),
    {error, #{errors := [E]}} = beamai_tool_schema:prepare_args(tool(), #{<<"n">> => Long}),
    ?assertNotEqual(nomatch, binary:match(E, <<"…（共 502 字）"/utf8>>)),
    ?assert(string:length(E) < 260).

%%====================================================================
%% 外来 input_schema（lenient）
%%====================================================================

mcp_schema() ->
    #{<<"type">> => <<"object">>,
      <<"properties">> => #{
          <<"city">> => #{<<"type">> => <<"string">>},
          <<"days">> => #{<<"type">> => <<"integer">>, <<"minimum">> => 1,
                          <<"exclusiveMaximum">> => true, <<"maximum">> => 7},
          <<"unit">> => #{<<"type">> => <<"string">>, <<"enum">> => [<<"c">>, <<"f">>]},
          <<"loc">> => #{<<"anyOf">> => [#{<<"type">> => <<"string">>},
                                         #{<<"type">> => <<"integer">>}]},
          <<"n">> => #{<<"type">> => <<"number">>, <<"minimum">> => <<"5">>},
          <<"r">> => #{<<"$ref">> => <<"#/$defs/X">>},
          <<"f">> => #{<<"type">> => <<"file">>}},
      <<"required">> => [<<"city">>]}.

mcp_tool() -> #{name => <<"m">>, handler => fun(A) -> {ok, A} end, input_schema => mcp_schema()}.

input_schema_test_() ->
    [
     {"必需参数（binary 键）通过，handler 收原参数（不强转）",
      fun() ->
          Args = #{<<"city">> => <<"bj">>, <<"days">> => 3},
          ?assertEqual({ok, Args}, beamai_tool_schema:prepare_args(mcp_tool(), Args))
      end},
     {"缺必需参数报错",
      fun() ->
          {error, #{errors := [E]}} = beamai_tool_schema:prepare_args(mcp_tool(), #{}),
          ?assertEqual(<<"缺少必需参数: city"/utf8>>, E)
      end},
     {"atom 键调用方也认",
      ?_assertMatch({ok, _}, beamai_tool_schema:prepare_args(mcp_tool(), #{city => <<"bj">>}))},
     {"draft-4 布尔 exclusiveMaximum：7 被拒、6 通过",
      fun() ->
          ?assertMatch({error, _}, beamai_tool_schema:prepare_args(
                                     mcp_tool(), #{<<"city">> => <<"x">>, <<"days">> => 7})),
          ?assertMatch({ok, _}, beamai_tool_schema:prepare_args(
                                  mcp_tool(), #{<<"city">> => <<"x">>, <<"days">> => 6}))
      end},
     {"可选属性给 null 视同没给",
      ?_assertMatch({ok, _}, beamai_tool_schema:prepare_args(
                               mcp_tool(), #{<<"city">> => <<"x">>, <<"unit">> => null}))},
     {"anyOf / $ref / 未知 type / 畸形约束一律放行",
      ?_assertMatch({ok, _}, beamai_tool_schema:prepare_args(
                               mcp_tool(), #{<<"city">> => <<"x">>, <<"loc">> => true,
                                             <<"r">> => 42, <<"f">> => [1], <<"n">> => 1}))},
     {"枚举数值按数值比（1 = 1.0）",
      fun() ->
          T = #{name => <<"e">>, handler => fun(A) -> {ok, A} end,
                input_schema => #{<<"type">> => <<"object">>,
                                  <<"properties">> => #{<<"k">> => #{<<"enum">> => [1, 2]}}}},
          ?assertMatch({ok, _}, beamai_tool_schema:prepare_args(T, #{<<"k">> => 1.0}))
      end},
     {"超出节点预算的 schema 不校验",
      fun() ->
          Deep = lists:foldl(fun(_, Acc) -> #{<<"type">> => <<"object">>,
                                              <<"properties">> => #{<<"a">> => Acc}} end,
                             #{<<"type">> => <<"string">>}, lists:seq(1, 60)),
          ?assertNot(beamai_tool_schema:within_budget(Deep)),
          T = #{name => <<"d">>, handler => fun(A) -> {ok, A} end,
                input_schema => Deep#{<<"required">> => [<<"zzz">>]}},
          ?assertMatch({ok, _}, beamai_tool_schema:prepare_args(T, #{}))
      end}
    ].

%%====================================================================
%% 作者校验器 / 自检 / invoke 接线
%%====================================================================

author_validator_test_() ->
    Tool = (tool())#{args_validator =>
                         fun(#{<<"n">> := N}) when N > 5 -> {error, <<"n 不能大于 5"/utf8>>};
                            (_) -> ok
                         end},
    [
     {"作者校验器拿到强转后的值",
      fun() ->
          {error, #{errors := [E]}} = beamai_tool_schema:prepare_args(Tool, #{<<"n">> => <<"9">>}),
          ?assertEqual(<<"n 不能大于 5"/utf8>>, E)
      end},
     {"声明校验先失败时不跑作者校验器",
      fun() ->
          T = (tool())#{args_validator => fun(_) -> error(must_not_run) end},
          ?assertMatch({error, #{errors := [<<"缺少必需参数: n"/utf8>>]}},
                       beamai_tool_schema:prepare_args(T, #{}))
      end},
     {"作者校验器异常归为校验失败",
      fun() ->
          T = (tool())#{args_validator => fun(_) -> error(boom) end},
          {error, #{errors := [E]}} = beamai_tool_schema:prepare_args(T, #{<<"n">> => 1}),
          ?assertMatch(<<"参数校验器异常"/utf8, _/binary>>, E)
      end}
    ].

check_params_test_() ->
    [
     ?_assertEqual([], beamai_tool_schema:check_params(params())),
     ?_assertMatch([{invalid_param, <<"p">>, {bad_pattern, _}}],
                   beamai_tool_schema:check_params(#{p => #{type => string, pattern => <<"(">>}})),
     ?_assertMatch([{invalid_param, <<"o.m">>, {not_a_number, minimum}}],
                   beamai_tool_schema:check_params(
                     #{o => #{type => object, properties => #{m => #{type => integer,
                                                                    minimum => <<"1">>}}}})),
     {"beamai_tool:validate/1 报出声明错误",
      fun() ->
          {error, Errs} = beamai_tool:validate((tool())#{parameters => #{p => #{type => string,
                                                                              pattern => <<"(">>}},
                                                         input_schema => bad,
                                                         dialect => nope}),
          ?assert(lists:keymember(invalid_param, 1, Errs)),
          ?assert(lists:member({invalid_input_schema, bad}, Errs)),
          ?assert(lists:member({invalid_dialect, nope}, Errs))
      end}
    ].

invoke_test_() ->
    [
     {"invoke 缺省开校验：handler 收到强转值",
      ?_assertEqual({ok, #{<<"n">> => 3, <<"lim">> => 20}},
                    beamai_tool:invoke(tool(), #{<<"n">> => <<"3">>}))},
     {"校验失败：semantic 错误，message 进 beamai_tool_error:message/1",
      fun() ->
          {error, Reason} = beamai_tool:invoke(tool(), #{}),
          ?assertEqual(semantic, beamai_tool_error:classify(Reason)),
          ?assertEqual(<<"参数校验失败（1 处）：缺少必需参数: n"/utf8>>,
                       beamai_tool_error:message(Reason))
      end},
     {"strict_args => false 关闭：原样透传",
      ?_assertEqual({ok, #{<<"n">> => <<"x">>}},
                    beamai_tool:invoke((tool())#{strict_args => false}, #{<<"n">> => <<"x">>}))},
     {"to_tool_spec：input_schema 原样上 wire",
      ?_assertEqual(mcp_schema(), maps:get(parameters, beamai_tool:to_tool_spec(mcp_tool())))},
     {"to_tool_spec：不再变换方言，只带标记与原 schema",
      fun() ->
          Spec = beamai_tool:to_tool_spec((tool())#{dialect => openai_strict, strict => true}),
          ?assertEqual(openai_strict, maps:get(dialect, Spec)),
          ?assertEqual(true, maps:get(strict, Spec)),
          ?assertEqual(beamai_tool_schema:params_to_json_schema(params()), maps:get(parameters, Spec)),
          %% to_tool_schema（OpenAI）由 dialect 选方言并带 strict
          #{<<"function">> := F} = beamai_tool:to_tool_schema((tool())#{dialect => openai_strict}),
          ?assertEqual(true, maps:get(<<"strict">>, F)),
          P = maps:get(<<"parameters">>, F),
          ?assertEqual(false, maps:get(additionalProperties, P)),
          ?assertEqual(5, length(maps:get(required, P)))
      end},
     {"to_tool_schema：openai_strict 转换失败（open object）原样发、不带 strict",
      fun() ->
          T = (mcp_tool())#{strict => true,
                            input_schema => (mcp_schema())#{<<"additionalProperties">> => true}},
          #{<<"function">> := F} = beamai_tool:to_tool_schema(T),
          ?assertNot(maps:is_key(<<"strict">>, F)),
          ?assertEqual(maps:get(input_schema, T), maps:get(<<"parameters">>, F))
      end},
     {"to_tool_schema（Anthropic）：anthropic_strict + strict + input_examples + wire_extra",
      fun() ->
          T = (tool())#{strict => true, input_examples => [#{<<"n">> => 2}],
                        wire_extra => #{anthropic => #{eager_input_streaming => true,
                                                       name => <<"evil">>},
                                        openai => #{foo => 1}}},
          A = beamai_tool:to_tool_schema(T, anthropic),
          ?assertEqual(true, maps:get(<<"strict">>, A)),
          ?assertEqual([#{<<"n">> => 2}], maps:get(<<"input_examples">>, A)),
          ?assertEqual(true, maps:get(<<"eager_input_streaming">>, A)),
          ?assertEqual(<<"t">>, maps:get(<<"name">>, A)),
          ?assertNot(maps:is_key(<<"foo">>, A)),
          S = maps:get(<<"input_schema">>, A),
          %% required 不铺满；minimum 删掉写进 description
          ?assertEqual([<<"n">>], maps:get(required, S)),
          N = maps:get(<<"n">>, maps:get(properties, S)),
          ?assertNot(maps:is_key(minimum, N)),
          ?assertEqual(<<"约束：{\"minimum\":1}"/utf8>>, maps:get(description, N)),
          #{<<"function">> := F} = beamai_tool:to_tool_schema(T, openai),
          ?assertEqual(1, maps:get(<<"foo">>, F)),
          ?assertNot(maps:is_key(<<"input_examples">>, F))
      end}
    ].

%%====================================================================
%% tool_schema_wire：嵌套可选 null、工具名、input_examples、wire_extra
%%====================================================================

wire_null_test_() ->
    Tool = #{name => <<"t">>, handler => fun(A) -> {ok, A} end, strict => true,
             parameters => #{o => #{type => object, required => true,
                                    properties => #{city => #{type => string, required => true},
                                                    zip => #{type => string},
                                                    unit => #{type => string,
                                                              enum => [<<"c">>, <<"f">>]}}},
                             u => #{type => string, enum => [<<"c">>, <<"f">>]}}},
    [{"嵌套可选参数给 null 照常执行（null 原样留给 handler）",
      fun() ->
          Args = #{<<"o">> => #{<<"city">> => <<"bj">>, <<"zip">> => null, <<"unit">> => null},
                   <<"u">> => null},
          {ok, Got} = beamai_tool:invoke(Tool, Args),
          ?assertEqual(#{<<"city">> => <<"bj">>, <<"zip">> => null, <<"unit">> => null},
                       maps:get(<<"o">>, Got)),
          %% 顶层 null 去掉
          ?assertNot(maps:is_key(<<"u">>, Got))
      end},
     {"必填属性给 null 仍拒",
      ?_assertMatch({error, #{reason := invalid_tool_args}},
                    beamai_tool:invoke(Tool, #{<<"o">> => #{<<"city">> => null}}))},
     {"input_schema 路径（strict 模式之外的 lenient）同样放行嵌套 null",
      fun() ->
          M = #{name => <<"m">>, handler => fun(A) -> {ok, A} end,
                input_schema => beamai_tool_schema:params_to_json_schema(maps:get(parameters, Tool))},
          ?assertMatch({ok, _}, beamai_tool:invoke(M, #{<<"o">> => #{<<"city">> => <<"x">>,
                                                                     <<"zip">> => null}}))
      end},
     {"json_schema：null_optional 显式开关",
      fun() ->
          S = #{<<"type">> => <<"object">>,
                <<"properties">> => #{<<"a">> => #{<<"type">> => <<"string">>}}},
          ?assertMatch({error, _}, beamai_json_schema:validate(S, #{<<"a">> => null})),
          ?assertEqual(ok, beamai_json_schema:validate(S, #{<<"a">> => null},
                                                       #{null_optional => absent})),
          ?assertMatch({error, _}, beamai_json_schema:validate(S, #{<<"a">> => null},
                                                               #{mode => lenient,
                                                                 null_optional => check}))
      end},
     {"anthropic_strict 删掉的约束运行时仍拒（校验按原 schema）",
      fun() ->
          T = (tool())#{strict => true},
          _ = beamai_tool:to_tool_schema(T, anthropic),
          ?assertMatch({error, #{reason := invalid_tool_args}},
                       beamai_tool:invoke(T, #{<<"n">> => 0}))
      end}].

name_test_() ->
    [?_assert(beamai_tool:valid_name(<<"get_weather-v2">>)),
     ?_assertNot(beamai_tool:valid_name(<<"github.create issue/v2">>)),
     ?_assertNot(beamai_tool:valid_name(binary:copy(<<"a">>, 65))),
     ?_assertNot(beamai_tool:valid_name(<<>>)),
     ?_assertEqual(<<"a_b_c">>, beamai_tool:sanitize_name(<<"a.b/c">>)),
     ?_assertEqual(<<"ok">>, beamai_tool:sanitize_name(<<"ok">>)),
     fun() ->
         Long = beamai_tool:sanitize_name(binary:copy(<<"x.">>, 50)),
         ?assertEqual(64, byte_size(Long)),
         ?assert(beamai_tool:valid_name(Long)),
         ?assertEqual(Long, beamai_tool:sanitize_name(binary:copy(<<"x.">>, 50)))
     end,
     fun() ->
         Cn = beamai_tool:sanitize_name(<<"查询"/utf8>>),
         ?assertMatch(<<"tool_", _:6/binary>>, Cn),
         ?assert(beamai_tool:valid_name(Cn))
     end,
     fun() ->
         Bad = #{name => <<"github.create issue/v2">>, handler => fun(A) -> {ok, A} end},
         {error, Errs} = beamai_tool:validate(Bad),
         ?assert(lists:member({invalid_name, <<"github.create issue/v2">>,
                               <<"github_create_issue_v2">>}, Errs))
     end,
     {"注册期报错：非法工具名不能进 ChatClient / 注册表（带建议名）",
      fun() ->
          Bad = #{name => <<"github.create issue/v2">>, handler => fun(A) -> {ok, A} end},
          ?assertError({invalid_tool_name, <<"github.create issue/v2">>, <<"github_create_issue_v2">>},
                       beamai_chat_client:add_tool(beamai_chat_client:new(), Bad)),
          ?assertError({invalid_tool_name, <<"a.b">>, <<"a_b">>},
                       beamai_tool_registry:add_many(beamai_tool_registry:new(),
                                                     [tool(), Bad#{name => <<"a.b">>}])),
          ?assertError({invalid_tool_name, bad_atom, undefined},
                       beamai_tool_registry:add(beamai_tool_registry:new(), Bad#{name => bad_atom}))
      end},
     {"合法名照常注册",
      ?_assertMatch(#{<<"t">> := _}, beamai_tool_registry:add(beamai_tool_registry:new(), tool()))}].

wire_validate_test_() ->
    V = fun(Extra) -> beamai_tool:validate(maps:merge(tool(), Extra)) end,
    [?_assertEqual(ok, V(#{strict => true, input_examples => [#{<<"n">> => 3}],
                           wire_extra => #{anthropic => #{defer_loading => true}}})),
     fun() ->
         {error, [{invalid_input_examples, [{1, Lines}]}]} =
             V(#{input_examples => [#{<<"n">> => 3}, #{<<"n">> => 0}]}),
         ?assertMatch([_], Lines)
     end,
     ?_assertMatch({error, [{invalid_input_examples, _}]}, V(#{input_examples => [not_a_map]})),
     ?_assertMatch({error, [{invalid_strict, yes}]}, V(#{strict => yes})),
     ?_assertMatch({error, [{invalid_wire_extra, _}]}, V(#{wire_extra => #{gemini => #{}}})),
     ?_assertMatch({error, [{strict_conflict, allowed_callers}]},
                   V(#{strict => true,
                       wire_extra => #{anthropic => #{allowed_callers => [<<"code_execution_20260120">>]}}})),
     ?_assertEqual(ok, V(#{dialect => anthropic_strict}))].


%%====================================================================
%% tool_availability_filter
%%====================================================================

availability_test_() ->
    F = beamai_filters:tool_availability_filter(
          fun(<<"down">>) -> false;
             (<<"boom">>) -> error(crash);
             (_) -> true
          end),
    Around = beamai_filter:hook(F, around_chat),
    Run = fun(Opts) ->
                  Around(#{messages => [], opts => Opts}, #{}, fun(R) -> R end)
          end,
    [
     {"不可用的工具本轮不广播；谓词异常按可用",
      fun() ->
          #{opts := #{tools := Kept}} =
              Run(#{tools => [#{name => <<"up">>}, #{name => <<"down">>},
                              #{<<"name">> => <<"boom">>},
                              #{<<"function">> => #{<<"name">> => <<"down">>}}]}),
          ?assertEqual([#{name => <<"up">>}, #{<<"name">> => <<"boom">>}], Kept)
      end},
     {"没有 tools 时原样",
      ?_assertEqual(#{messages => [], opts => #{}}, Run(#{}))}
    ].

%%====================================================================
%% 数字强转：精确十进制、不截断、2^53、上限（外部反馈 2026-12-14）
%%====================================================================

num_tool() ->
    #{name => <<"num">>, handler => fun(A) -> {ok, A} end,
      parameters => #{n => #{type => integer}, x => #{type => float}}}.

num(K, V) ->
    case beamai_tool_schema:prepare_args(num_tool(), #{K => V}) of
        {ok, A} -> {ok, maps:get(K, A)};
        {error, #{errors := [E]}} -> {error, E}
    end.

integer_coercion_test_() ->
    N = fun(V) -> num(<<"n">>, V) end,
    [?_assertEqual({ok, 3}, N(<<"3">>)),
     ?_assertEqual({ok, 7}, N(<<" +7 ">>)),
     ?_assertEqual({ok, -3}, N(<<"-3.000">>)),
     ?_assertEqual({ok, 1000}, N(<<"1e3">>)),
     ?_assertEqual({ok, 1000}, N(<<"1.0E3">>)),
     ?_assertEqual({ok, 25}, N(<<"2.5e1">>)),
     ?_assertEqual({ok, 3}, N(<<"300e-2">>)),
     ?_assertEqual({ok, 1000}, N(1.0e3)),
     {"数字串精确：超过 2^53 也不偏（原来经浮点会偏 1）",
      ?_assertEqual({ok, 9007199254740993}, N(<<"9007199254740993.0">>))},
     {"整数字面量（大整数）原样",
      ?_assertEqual({ok, 9007199254740993}, N(9007199254740993))},
     {"有小数部分一律拒绝，不截断",
      [?_assertEqual({error, <<"n: 应为整数（实为 \"2.5\"）"/utf8>>}, N(<<"2.5">>)),
       ?_assertMatch({error, <<"n: 应为整数"/utf8, _/binary>>}, N(2.5)),
       ?_assertMatch({error, <<"n: 应为整数"/utf8, _/binary>>}, N(<<"2.5e0">>)),
       ?_assertMatch({error, <<"n: 应为整数"/utf8, _/binary>>}, N(<<"1e-1">>))]},
     {"超过 2^53 的 JSON 浮点拒绝（解码时已丢精度，不猜）",
      [?_assertMatch({error, <<"n: 超出可精确表示的整数范围"/utf8, _/binary>>},
                     N(9007199254740994.0)),
       ?_assertEqual({ok, 9007199254740992}, N(9007199254740992.0))]},
     {"写法不认",
      [?_assertMatch({error, <<"n: 应为整数"/utf8, _/binary>>}, N(V))
       || V <- [<<"3.">>, <<".5">>, <<"0x10">>, <<"1_000">>, <<"NaN">>, <<"Infinity">>,
                <<"1e">>, <<"e3">>, <<"--3">>, <<>>]]},
     {"上限：指数 / 长度（不去算巨大整数，立刻拒绝）",
      fun() ->
          T0 = erlang:monotonic_time(millisecond),
          ?assertMatch({error, <<"n: 指数超出范围"/utf8, _/binary>>}, N(<<"1e999999999">>)),
          ?assertMatch({error, <<"n: 指数超出范围"/utf8, _/binary>>}, N(<<"1e401">>)),
          ?assertMatch({error, <<"n: 指数超出范围"/utf8, _/binary>>},
                       N(<<"1e", (binary:copy(<<"9">>, 50))/binary>>)),
          ?assertMatch({ok, _}, N(<<"1e400">>)),
          ?assertMatch({ok, _}, N(binary:copy(<<"9">>, 400))),
          ?assertMatch({error, <<"n: 数字过长"/utf8, _/binary>>}, N(binary:copy(<<"9">>, 401))),
          ?assert(erlang:monotonic_time(millisecond) - T0 < 1000)
      end}].

json_body_big_float_test_() ->
    %% JSON 正文里的 9007199254740993.0：parse_args 走 beamai_json:decode/1，
    %% 解码时就按原文精确成整数，与字符串 "9007199254740993.0" 同一条路径
    N = fun(Body) -> num(<<"n">>, maps:get(<<"n">>, beamai_json:decode(Body))) end,
    [?_assertEqual({ok, 9007199254740993}, N(<<"{\"n\": 9007199254740993.0}">>)),
     ?_assertEqual({ok, 9007199254740993}, N(<<"{\"n\": 9.007199254740993e15}">>)),
     ?_assertEqual({ok, 1000}, N(<<"{\"n\": 1e3}">>)),
     ?_assertMatch({error, <<"n: "/utf8, _/binary>>}, N(<<"{\"n\": 9007199254740993.5}">>)),
     {"工具调用路径（arguments 是 JSON 字符串）",
      ?_assertMatch({_, <<"num">>, #{<<"n">> := 9007199254740993}},
                    beamai_tool:parse_tool_call(
                      #{<<"id">> => <<"c1">>,
                        <<"function">> => #{<<"name">> => <<"num">>,
                                            <<"arguments">> => <<"{\"n\": 9007199254740993.0}">>}}))}].

float_coercion_test_() ->
    X = fun(V) -> num(<<"x">>, V) end,
    [?_assertEqual({ok, 1000.0}, X(<<"1e3">>)),
     ?_assertEqual({ok, 2.5}, X(<<"2.5">>)),
     ?_assertEqual({ok, 150.0}, X(<<"1.5e2">>)),
     {"纯整数写法照旧给整数", ?_assertEqual({ok, 3}, X(<<"3">>))},
     ?_assertEqual({ok, 0.1}, X(<<"0.1">>)),
     {"溢出拒绝", ?_assertMatch({error, <<"x: 超出浮点数范围"/utf8, _/binary>>}, X(<<"1e400">>))},
     {"写法不认", ?_assertMatch({error, <<"x: 应为数字"/utf8, _/binary>>}, X(<<"Infinity">>))}].

%% 外部反馈：模型每次重试都编一个新枚举值 / 新键，若被转成 atom 会慢慢撑爆 atom 表
no_atom_growth_test() ->
    T = #{name => <<"t">>, handler => fun(A) -> {ok, A} end,
          parameters => #{u => #{type => string, enum => [<<"c">>, <<"f">>]},
                          o => #{type => object, properties => #{k => #{type => string}}}},
          strict => true},
    Run = fun(I) ->
              Tag = integer_to_binary(I),
              Args = #{<<"u">> => <<"novel_enum_", Tag/binary>>,
                       <<"novel_key_", Tag/binary>> => 1,
                       <<"o">> => #{<<"nested_key_", Tag/binary>> => Tag}},
              _ = beamai_tool_schema:prepare_args(T, Args),
              _ = beamai_tool:invoke(T, Args),
              _ = beamai_tool_schema:prepare_args(#{name => <<"m">>, handler => fun(A) -> {ok, A} end,
                                                    input_schema => #{<<"type">> => <<"object">>,
                                                                      <<"properties">> => #{<<"p_", Tag/binary>> => #{<<"type">> => <<"string">>}},
                                                                      <<"required">> => [<<"q_", Tag/binary>>]}},
                                                  Args)
          end,
    Run(0),
    Before = erlang:system_info(atom_count),
    lists:foreach(Run, lists:seq(1, 5000)),
    ?assertEqual(Before, erlang:system_info(atom_count)).
