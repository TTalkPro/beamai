%%%-------------------------------------------------------------------
%%% @doc beamai_tool_dialect（wire 方言）测试
%%% @end
%%%-------------------------------------------------------------------
-module(beamai_tool_dialect_tests).

-include_lib("eunit/include/eunit.hrl").

-define(T(S, P), beamai_tool_dialect:transform(S, P)).

base() ->
    #{<<"type">> => <<"object">>,
      <<"properties">> => #{<<"city">> => #{<<"type">> => <<"string">>},
                            <<"days">> => #{<<"type">> => <<"integer">>}},
      <<"required">> => [<<"city">>]}.

default_test() ->
    ?assertEqual({ok, base()}, ?T(base(), default)).

strict_basic_test() ->
    {ok, S} = ?T(base(), openai_strict),
    ?assertEqual(false, maps:get(<<"additionalProperties">>, S)),
    ?assertEqual([<<"city">>, <<"days">>], maps:get(<<"required">>, S)),
    #{<<"properties">> := #{<<"city">> := City, <<"days">> := Days}} = S,
    %% 原来必填的不动，可选的改成可空
    ?assertEqual(#{<<"type">> => <<"string">>}, City),
    ?assertEqual(#{<<"type">> => [<<"integer">>, <<"null">>]}, Days).

strict_atom_keys_test() ->
    %% beamai_tool_schema 投影出的 atom key 形态
    S0 = beamai_tool_schema:params_to_json_schema(#{a => #{type => string, required => true},
                                                    b => #{type => integer}}),
    {ok, S} = ?T(S0, openai_strict),
    ?assertEqual(false, maps:get(additionalProperties, S)),
    ?assertEqual([<<"a">>, <<"b">>], maps:get(required, S)),
    ?assertEqual(#{type => [integer, <<"null">>]}, maps:get(<<"b">>, maps:get(properties, S))),
    %% 能编码成 JSON
    _ = iolist_to_binary(json:encode(S)).

strict_nested_and_anyof_test() ->
    S0 = #{<<"type">> => <<"object">>,
           <<"properties">> => #{
               <<"o">> => #{<<"type">> => <<"object">>,
                            <<"properties">> => #{<<"x">> => #{<<"type">> => <<"string">>}}},
               <<"u">> => #{<<"oneOf">> => [#{<<"type">> => <<"string">>},
                                            #{<<"type">> => <<"integer">>}]}}},
    {ok, S} = ?T(S0, openai_strict),
    #{<<"properties">> := #{<<"o">> := O, <<"u">> := U}} = S,
    ?assertEqual(false, maps:get(<<"additionalProperties">>, O)),
    ?assertEqual([<<"x">>], maps:get(<<"required">>, O)),
    ?assertNot(maps:is_key(<<"oneOf">>, U)),
    ?assertEqual(3, length(maps:get(<<"anyOf">>, U))).

strict_all_of_merge_test() ->
    S0 = #{<<"allOf">> => [#{<<"type">> => <<"object">>,
                             <<"properties">> => #{<<"a">> => #{<<"type">> => <<"string">>}},
                             <<"required">> => [<<"a">>]},
                           #{<<"properties">> => #{<<"b">> => #{<<"type">> => <<"string">>}}}]},
    {ok, S} = ?T(S0, openai_strict),
    ?assertNot(maps:is_key(<<"allOf">>, S)),
    ?assertEqual([<<"a">>, <<"b">>], maps:get(<<"required">>, S)).

strict_ref_test() ->
    S0 = #{<<"type">> => <<"object">>,
           <<"$defs">> => #{<<"P">> => #{<<"type">> => <<"string">>, <<"minLength">> => 1}},
           <<"properties">> => #{<<"p">> => #{<<"$ref">> => <<"#/$defs/P">>,
                                              <<"description">> => <<"d">>}},
           <<"required">> => [<<"p">>]},
    {ok, S} = ?T(S0, openai_strict),
    ?assertNot(maps:is_key(<<"$defs">>, S)),
    ?assertEqual(#{<<"type">> => <<"string">>, <<"minLength">> => 1, <<"description">> => <<"d">>},
                 maps:get(<<"p">>, maps:get(<<"properties">>, S))).

strict_errors_test_() ->
    [
     {"递归 $ref",
      ?_assertMatch({error, {recursive_ref, _}},
                    ?T(#{<<"type">> => <<"object">>,
                         <<"$defs">> => #{<<"N">> => #{<<"type">> => <<"object">>,
                                                       <<"properties">> => #{<<"next">> => #{<<"$ref">> => <<"#/$defs/N">>}}}},
                         <<"properties">> => #{<<"n">> => #{<<"$ref">> => <<"#/$defs/N">>}}},
                       openai_strict))},
     {"缺失 $ref",
      ?_assertMatch({error, {missing_ref, _}},
                    ?T(#{<<"type">> => <<"object">>,
                         <<"properties">> => #{<<"n">> => #{<<"$ref">> => <<"#/$defs/Z">>}}},
                       openai_strict))},
     {"外部 $ref",
      ?_assertMatch({error, {unsupported_ref, _}},
                    ?T(#{<<"type">> => <<"object">>,
                         <<"properties">> => #{<<"n">> => #{<<"$ref">> => <<"http://x/y">>}}},
                       openai_strict))},
     {"open object（additionalProperties 为 true / {}）",
      [?_assertMatch({error, {open_object, true}},
                     ?T((base())#{<<"additionalProperties">> => true}, openai_strict)),
       ?_assertMatch({error, {open_object, _}},
                     ?T((base())#{<<"additionalProperties">> => #{}}, openai_strict))]},
     {"根不是对象",
      [?_assertMatch({error, {root_not_object, _}},
                     ?T(#{<<"anyOf">> => [base()]}, openai_strict)),
       ?_assertMatch({error, {root_not_object, _}},
                     ?T(#{<<"type">> => <<"string">>}, openai_strict))]},
     {"未知 profile",
      ?_assertMatch({error, {unknown_profile, nope}}, ?T(base(), nope))},
     {"深度上限",
      fun() ->
          Deep = lists:foldl(fun(_, Acc) -> #{<<"type">> => <<"object">>,
                                              <<"properties">> => #{<<"a">> => Acc}} end,
                             #{<<"type">> => <<"string">>}, lists:seq(1, 120)),
          ?assertMatch({error, {depth_limit, 100}}, ?T(Deep, openai_strict))
      end}
    ].

gemini_test() ->
    S0 = #{<<"type">> => <<"object">>,
           <<"properties">> => #{<<"a">> => #{<<"type">> => [<<"string">>, <<"null">>]},
                                 <<"b">> => #{type => integer}}},
    {ok, S} = ?T(S0, gemini),
    ?assertEqual(<<"OBJECT">>, maps:get(<<"type">>, S)),
    #{<<"properties">> := #{<<"a">> := A, <<"b">> := B}} = S,
    ?assertEqual(#{<<"type">> => <<"STRING">>, <<"nullable">> => true}, A),
    ?assertEqual(#{type => <<"INTEGER">>}, B).

%%====================================================================
%% tool_schema_wire：openai_strict 可选 enum / const、关键字清理
%%====================================================================

strict_optional_enum_and_const_test() ->
    S0 = #{<<"type">> => <<"object">>,
           <<"properties">> => #{
               <<"unit">> => #{<<"type">> => <<"string">>, <<"enum">> => [<<"c">>, <<"f">>]},
               <<"kind">> => #{<<"const">> => <<"x">>, <<"description">> => <<"固定"/utf8>>},
               <<"req">> => #{<<"type">> => <<"string">>, <<"enum">> => [<<"a">>]}},
           <<"required">> => [<<"req">>]},
    {ok, S} = ?T(S0, openai_strict),
    #{<<"properties">> := #{<<"unit">> := Unit, <<"kind">> := Kind, <<"req">> := Req}} = S,
    ?assertEqual(#{<<"type">> => [<<"string">>, <<"null">>], <<"enum">> => [<<"c">>, <<"f">>, null]}, Unit),
    ?assertEqual(#{<<"anyOf">> => [#{<<"const">> => <<"x">>}, #{<<"type">> => <<"null">>}],
                   <<"description">> => <<"固定"/utf8>>}, Kind),
    %% 必填的不动
    ?assertEqual(#{<<"type">> => <<"string">>, <<"enum">> => [<<"a">>]}, Req),
    %% 幂等：再转一遍不重复加 null
    ?assertEqual({ok, S}, ?T(S, openai_strict)).

strict_strips_unsupported_test() ->
    S0 = #{<<"type">> => <<"object">>,
           <<"properties">> => #{
               <<"a">> => #{<<"type">> => <<"string">>, <<"format">> => <<"uri">>,
                            <<"description">> => <<"链接"/utf8>>},
               <<"b">> => #{<<"type">> => <<"string">>, <<"format">> => <<"email">>,
                            <<"not">> => #{<<"const">> => <<"x">>}}},
           <<"required">> => [<<"a">>, <<"b">>],
           <<"if">> => #{<<"required">> => [<<"a">>]}, <<"then">> => #{}},
    {ok, S} = ?T(S0, openai_strict),
    #{<<"properties">> := #{<<"a">> := A, <<"b">> := B}} = S,
    %% uri 不在 OpenAI 允许表：删掉写进 description
    ?assertNot(maps:is_key(<<"format">>, A)),
    ?assertEqual(<<"链接\n约束：{\"format\":\"uri\"}"/utf8>>, maps:get(<<"description">>, A)),
    ?assertEqual(<<"email">>, maps:get(<<"format">>, B)),
    ?assertNot(maps:is_key(<<"not">>, B)),
    ?assertMatch(<<"约束："/utf8, _/binary>>, maps:get(<<"description">>, B)),
    ?assertNot(maps:is_key(<<"if">>, S)),
    ?assertNot(maps:is_key(<<"then">>, S)),
    ?assertMatch(<<"约束："/utf8, _/binary>>, maps:get(<<"description">>, S)).

all_of_type_conflict_test() ->
    S0 = #{<<"type">> => <<"object">>,
           <<"properties">> => #{<<"x">> => #{<<"allOf">> => [#{<<"type">> => <<"string">>},
                                                              #{<<"type">> => <<"integer">>}]}},
           <<"required">> => [<<"x">>]},
    ?assertMatch({error, {all_of_conflict, _}}, ?T(S0, openai_strict)),
    ?assertMatch({error, {all_of_conflict, _}}, ?T(S0, anthropic_strict)),
    S1 = S0#{<<"properties">> => #{<<"x">> => #{<<"allOf">> => [#{<<"type">> => <<"number">>},
                                                                #{<<"type">> => <<"integer">>}]}}},
    {ok, S} = ?T(S1, anthropic_strict),
    ?assertEqual(#{<<"type">> => <<"integer">>}, maps:get(<<"x">>, maps:get(<<"properties">>, S))).

%%====================================================================
%% anthropic_strict
%%====================================================================

anthropic_basic_test() ->
    {ok, S} = ?T(base(), anthropic_strict),
    ?assertEqual(false, maps:get(<<"additionalProperties">>, S)),
    %% required 不铺满、可选属性不改可空
    ?assertEqual([<<"city">>], maps:get(<<"required">>, S)),
    ?assertEqual(#{<<"type">> => <<"integer">>},
                 maps:get(<<"days">>, maps:get(<<"properties">>, S))).

anthropic_strips_constraints_test() ->
    S0 = beamai_tool_schema:params_to_json_schema(
           #{n => #{type => integer, minimum => 1, maximum => 9, description => <<"天数"/utf8>>},
             s => #{type => string, max_length => 20, pattern => <<"^\\w+$">>},
             p => #{type => string, pattern => <<"^(a)\\1$">>},
             l => #{type => array, items => #{type => string}, min_items => 1, max_items => 5},
             f => #{type => string, format => <<"uri">>}}),
    {ok, S} = ?T(S0, anthropic_strict),
    P = maps:get(properties, S),
    N = maps:get(<<"n">>, P),
    ?assertNot(maps:is_key(minimum, N)),
    ?assertNot(maps:is_key(maximum, N)),
    {match, _} = re:run(maps:get(description, N), <<"^天数\n约束：\\{"/utf8>>, [unicode]),
    Sx = maps:get(<<"s">>, P),
    ?assertNot(maps:is_key(maxLength, Sx)),
    ?assertEqual(<<"^\\w+$">>, maps:get(pattern, Sx)),
    ?assertEqual(<<"约束：{\"maxLength\":20}"/utf8>>, maps:get(description, Sx)),
    %% 反向引用的 pattern 删掉
    ?assertNot(maps:is_key(pattern, maps:get(<<"p">>, P))),
    L = maps:get(<<"l">>, P),
    ?assertEqual(1, maps:get(minItems, L)),
    ?assertNot(maps:is_key(maxItems, L)),
    %% uri 在 Anthropic 允许表里
    ?assertEqual(<<"uri">>, maps:get(format, maps:get(<<"f">>, P))),
    _ = iolist_to_binary(json:encode(S)).

anthropic_pattern_rules_test() ->
    Ok = fun(Pat) ->
                 S0 = #{<<"type">> => <<"object">>,
                        <<"properties">> => #{<<"x">> => #{<<"type">> => <<"string">>,
                                                           <<"pattern">> => Pat}}},
                 {ok, S} = ?T(S0, anthropic_strict),
                 maps:is_key(<<"pattern">>, maps:get(<<"x">>, maps:get(<<"properties">>, S)))
         end,
    ?assert(Ok(<<"^[a-z]{1,100}$">>)),
    ?assert(Ok(<<"^\\{x}$">>)),
    ?assertNot(Ok(<<"^[a-z]{1,101}$">>)),
    ?assertNot(Ok(<<"(?=a)b">>)),
    ?assertNot(Ok(<<"(?<!a)b">>)),
    ?assertNot(Ok(<<"\\bword\\b">>)).

anthropic_errors_test_() ->
    Obj = fun(Props) -> #{<<"type">> => <<"object">>, <<"properties">> => Props} end,
    [?_assertMatch({error, {any_of_with_siblings, _}},
                   ?T(Obj(#{<<"x">> => #{<<"type">> => <<"string">>,
                                         <<"anyOf">> => [#{<<"minLength">> => 1}]}}),
                      anthropic_strict)),
     ?_assertMatch({error, {complex_enum, _}},
                   ?T(Obj(#{<<"x">> => #{<<"enum">> => [#{<<"a">> => 1}]}}), anthropic_strict)),
     ?_assertMatch({error, {open_object, true}},
                   ?T((base())#{<<"additionalProperties">> => true}, anthropic_strict)),
     ?_assertMatch({error, {recursive_ref, _}},
                   ?T(#{<<"type">> => <<"object">>,
                        <<"$defs">> => #{<<"N">> => Obj(#{<<"next">> => #{<<"$ref">> => <<"#/$defs/N">>}})},
                        <<"properties">> => #{<<"n">> => #{<<"$ref">> => <<"#/$defs/N">>}}},
                      anthropic_strict)),
     %% oneOf → anyOf 可以（无同层 type）
     ?_assertMatch({ok, _},
                   ?T(Obj(#{<<"x">> => #{<<"oneOf">> => [#{<<"type">> => <<"string">>},
                                                         #{<<"type">> => <<"integer">>}]}}),
                      anthropic_strict))].

%%====================================================================
%% wire/3：provider 感知的 strict + 上限降级
%%====================================================================

item(Name) -> #{name => Name, schema => base()}.

wire_rules_test_() ->
    W = fun(Items, Target, Opts) -> beamai_tool_dialect:wire(Items, Target, Opts) end,
    [{"缺省不 strict，原 schema",
      ?_assertEqual([{base(), false}], W([item(<<"a">>)], openai, #{}))},
     {"strict => true ⇒ 原生方言 + strict",
      fun() ->
          [{S, true}] = W([(item(<<"a">>))#{strict => true}], openai, #{}),
          ?assertEqual([<<"city">>, <<"days">>], maps:get(<<"required">>, S)),
          [{A, true}] = W([(item(<<"a">>))#{strict => true}], anthropic, #{}),
          ?assertEqual([<<"city">>], maps:get(<<"required">>, A))
      end},
     {"provider 不认 strict ⇒ 原样",
      ?_assertEqual([{base(), false}],
                    W([(item(<<"a">>))#{strict => true}], openai, #{strict_supported => false}))},
     {"strict_tools ⇒ 全开；工具 strict => false 优先",
      fun() ->
          [{_, true}, {B, false}] = W([item(<<"a">>), (item(<<"b">>))#{strict => false}],
                                      openai, #{strict_tools => true}),
          ?assertEqual(base(), B)
      end},
     {"强制方言：非原生不带 strict；default 原样",
      fun() ->
          [{S, false}] = W([(item(<<"a">>))#{dialect => openai_strict}], anthropic, #{}),
          ?assertEqual(2, length(maps:get(<<"required">>, S))),
          ?assertEqual([{base(), false}],
                       W([(item(<<"a">>))#{dialect => default, strict => true}], openai, #{})),
          [{_, true}] = W([(item(<<"a">>))#{dialect => anthropic_strict}], anthropic, #{})
      end},
     {"转换失败 ⇒ 原样、不 strict",
      fun() ->
          Open = (base())#{<<"additionalProperties">> => true},
          ?assertEqual([{Open, false}],
                       W([#{name => <<"a">>, schema => Open, strict => true}], openai, #{}))
      end},
     {"Anthropic allowed_callers 含代码执行 ⇒ 不 strict",
      ?_assertEqual([{base(), false}],
                    W([(item(<<"a">>))#{strict => true,
                                        allowed_callers => [<<"code_execution_20260120">>]}],
                      anthropic, #{}))}].

wire_anthropic_limits_test() ->
    %% 每个 base() 有 1 个可选参数；21 个 strict 工具 ⇒ 第 21 个降级
    Items = [(item(integer_to_binary(I)))#{strict => true} || I <- lists:seq(1, 21)],
    Out = beamai_tool_dialect:wire(Items, anthropic, #{}),
    ?assertEqual(20, length([x || {_, true} <- Out])),
    ?assertEqual({base(), false}, lists:last(Out)),
    %% 可选参数合计 > 24 ⇒ 后面的降级
    Wide = #{<<"type">> => <<"object">>,
             <<"properties">> => maps:from_list([{integer_to_binary(I), #{<<"type">> => <<"string">>}}
                                                 || I <- lists:seq(1, 20)])},
    [{_, true}, {W2, false}] = beamai_tool_dialect:wire(
                                 [#{name => <<"w1">>, schema => Wide, strict => true},
                                  #{name => <<"w2">>, schema => Wide, strict => true}],
                                 anthropic, #{}),
    ?assertEqual(Wide, W2).

wire_openai_limits_test() ->
    Deep = lists:foldl(fun(_, Acc) -> #{<<"type">> => <<"object">>,
                                        <<"properties">> => #{<<"a">> => Acc},
                                        <<"required">> => [<<"a">>]} end,
                       #{<<"type">> => <<"string">>}, lists:seq(1, 11)),
    ?assertEqual([{Deep, false}],
                 beamai_tool_dialect:wire([#{name => <<"d">>, schema => Deep, strict => true}],
                                          openai, #{})),
    Enum = #{<<"type">> => <<"object">>,
             <<"properties">> => #{<<"e">> => #{<<"type">> => <<"integer">>,
                                                <<"enum">> => lists:seq(1, 1001)}},
             <<"required">> => [<<"e">>]},
    ?assertEqual([{Enum, false}],
                 beamai_tool_dialect:wire([#{name => <<"e">>, schema => Enum, strict => true}],
                                          openai, #{})).
