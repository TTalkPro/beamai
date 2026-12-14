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
