%%%-------------------------------------------------------------------
%%% @doc beamai_llm_tool_adapter：provider 感知的 strict（designs/tool_schema_wire.md）
%%%
%%% 覆盖：适配器层的方言选择 / strict 标记 / 上限降级 / input_examples 与 wire_extra；
%%% 各 provider 请求体里的工具对象（OpenAI Chat、Responses、Anthropic 带 strict；
%%% DashScope 原生、智谱 Anthropic 形态、xAI 等不带）。
%%% @end
%%%-------------------------------------------------------------------
-module(beamai_llm_tool_adapter_tests).

-include_lib("eunit/include/eunit.hrl").

-define(MESSAGES, [#{role => user, content => <<"hi">>}]).

%% beamai_tool:to_tool_spec/1 的产出形态
tool() -> tool(#{}).
tool(Extra) ->
    Spec = beamai_tool:to_tool_spec(
             maps:merge(#{name => <<"weather">>, description => <<"天气"/utf8>>,
                          handler => fun(A) -> {ok, A} end,
                          parameters => #{city => #{type => string, required => true},
                                          days => #{type => integer, minimum => 1},
                                          unit => #{type => string, enum => [<<"c">>, <<"f">>]}}},
                        Extra)),
    Spec.

request(Tools) -> beamai_chat_request:new(?MESSAGES, #{tools => Tools}).

tools_of(Module, Config, Tools) ->
    maps:get(<<"tools">>, Module:body(Config, request(Tools))).

%%====================================================================
%% 适配器
%%====================================================================

openai_test_() ->
    [{"缺省不 strict：原 schema、无 strict 键",
      fun() ->
          [#{<<"function">> := F}] = beamai_llm_tool_adapter:to_openai([tool()]),
          ?assertNot(maps:is_key(<<"strict">>, F)),
          ?assertEqual(maps:get(parameters, tool()), maps:get(<<"parameters">>, F))
      end},
     {"strict => true ⇒ openai_strict + strict",
      fun() ->
          [#{<<"function">> := F}] = beamai_llm_tool_adapter:to_openai([tool(#{strict => true})]),
          ?assertEqual(true, maps:get(<<"strict">>, F)),
          P = maps:get(<<"parameters">>, F),
          ?assertEqual([<<"city">>, <<"days">>, <<"unit">>], maps:get(required, P)),
          Unit = maps:get(<<"unit">>, maps:get(properties, P)),
          ?assertEqual([<<"c">>, <<"f">>, null], maps:get(enum, Unit))
      end},
     {"不认 strict 的 provider：原 schema、不带",
      fun() ->
          [#{<<"function">> := F}] =
              beamai_llm_tool_adapter:to_openai([tool(#{strict => true})], #{strict_supported => false}),
          ?assertNot(maps:is_key(<<"strict">>, F)),
          ?assertEqual(maps:get(parameters, tool()), maps:get(<<"parameters">>, F))
      end},
     {"strict_tools 对全部开，工具 strict => false 优先",
      fun() ->
          [#{<<"function">> := A}, #{<<"function">> := B}] =
              beamai_llm_tool_adapter:to_openai([tool(), tool(#{name => <<"b">>, strict => false})],
                                                #{strict_tools => true}),
          ?assertEqual(true, maps:get(<<"strict">>, A)),
          ?assertNot(maps:is_key(<<"strict">>, B))
      end},
     {"wire_extra.openai 并进 function；input_examples 不发",
      fun() ->
          [#{<<"function">> := F}] =
              beamai_llm_tool_adapter:to_openai(
                [tool(#{input_examples => [#{<<"city">> => <<"bj">>}],
                        wire_extra => #{openai => #{defer_loading => true}}})]),
          ?assertEqual(true, maps:get(<<"defer_loading">>, F)),
          ?assertNot(maps:is_key(<<"input_examples">>, F))
      end},
     {"binary 键原生工具原样透传",
      fun() ->
          Native = #{<<"type">> => <<"function">>,
                     <<"function">> => #{<<"name">> => <<"x">>, <<"parameters">> => #{}}},
          ?assertEqual([Native], beamai_llm_tool_adapter:to_openai([Native]))
      end}].

responses_test() ->
    [A, B, Builtin] = beamai_llm_tool_adapter:to_openai_responses(
                        [tool(#{strict => true}), tool(#{name => <<"b">>}),
                         #{<<"type">> => <<"web_search">>}]),
    ?assertEqual(true, maps:get(<<"strict">>, A)),
    ?assertEqual(false, maps:get(additionalProperties, maps:get(<<"parameters">>, A))),
    %% Responses 的 strict 缺省为 true：非 strict 工具显式写 false
    ?assertEqual(false, maps:get(<<"strict">>, B)),
    ?assertEqual(#{<<"type">> => <<"web_search">>}, Builtin).

anthropic_test_() ->
    [{"strict ⇒ anthropic_strict + strict；input_examples / wire_extra",
      fun() ->
          [T] = beamai_llm_tool_adapter:to_anthropic(
                  [tool(#{strict => true, input_examples => [#{<<"city">> => <<"bj">>}],
                          wire_extra => #{anthropic => #{<<"eager_input_streaming">> => true},
                                          openai => #{x => 1}}})]),
          ?assertEqual(true, maps:get(<<"strict">>, T)),
          ?assertEqual([#{<<"city">> => <<"bj">>}], maps:get(<<"input_examples">>, T)),
          ?assertEqual(true, maps:get(<<"eager_input_streaming">>, T)),
          ?assertNot(maps:is_key(<<"x">>, T)),
          S = maps:get(<<"input_schema">>, T),
          ?assertEqual(false, maps:get(additionalProperties, S)),
          ?assertEqual([<<"city">>], maps:get(required, S)),
          Days = maps:get(<<"days">>, maps:get(properties, S)),
          ?assertNot(maps:is_key(minimum, Days)),
          ?assertEqual(<<"约束：{\"minimum\":1}"/utf8>>, maps:get(description, Days))
      end},
     {"缺省不 strict",
      fun() ->
          [T] = beamai_llm_tool_adapter:to_anthropic([tool()]),
          ?assertNot(maps:is_key(<<"strict">>, T)),
          ?assertEqual(maps:get(parameters, tool()), maps:get(<<"input_schema">>, T))
      end},
     {"每请求 20 个 strict 工具，第 21 个降级",
      fun() ->
          Tools = [tool(#{name => integer_to_binary(I), strict => true,
                          parameters => #{a => #{type => string, required => true}}})
                   || I <- lists:seq(1, 21)],
          Out = beamai_llm_tool_adapter:to_anthropic(Tools),
          ?assertEqual(20, length([x || #{<<"strict">> := true} <- Out])),
          ?assertNot(maps:is_key(<<"strict">>, lists:last(Out)))
      end},
     {"native_extras => false：不带 input_examples / wire_extra",
      fun() ->
          [T] = beamai_llm_tool_adapter:to_anthropic(
                  [tool(#{input_examples => [#{<<"city">> => <<"bj">>}],
                          wire_extra => #{anthropic => #{defer_loading => true}}})],
                  #{native_extras => false}),
          ?assertEqual([<<"description">>, <<"input_schema">>, <<"name">>], lists:sort(maps:keys(T)))
      end}].

%%====================================================================
%% provider 请求体
%%====================================================================

providers_test_() ->
    Strict = [tool(#{strict => true})],
    Fn = fun([#{<<"function">> := F}]) -> F end,
    [{"OpenAI Chat：strict + openai_strict schema",
      fun() ->
          F = Fn(tools_of(beamai_llm_provider_openai, #{}, Strict)),
          ?assertEqual(true, maps:get(<<"strict">>, F)),
          ?assertEqual(3, length(maps:get(required, maps:get(<<"parameters">>, F))))
      end},
     {"OpenAI Chat：配置 strict_tools => true",
      fun() ->
          F = Fn(tools_of(beamai_llm_provider_openai, #{strict_tools => true}, [tool()])),
          ?assertEqual(true, maps:get(<<"strict">>, F))
      end},
     {"Responses：strict",
      fun() ->
          [T] = tools_of(beamai_llm_provider_openai_responses, #{}, Strict),
          ?assertEqual(true, maps:get(<<"strict">>, T))
      end},
     {"Anthropic：strict + anthropic_strict schema",
      fun() ->
          [T] = tools_of(beamai_llm_provider_anthropic, #{api_key => <<"k">>}, Strict),
          ?assertEqual(true, maps:get(<<"strict">>, T)),
          ?assertEqual([<<"city">>], maps:get(required, maps:get(<<"input_schema">>, T)))
      end},
     {"不认 strict 的 provider：DashScope 原生 / 智谱 Anthropic 形态 / xAI / OpenRouter / Moonshot",
      fun() ->
          Orig = maps:get(parameters, tool()),
          #{<<"parameters">> := #{<<"tools">> := [#{<<"function">> := D}]}} =
              beamai_llm_provider_dashscope:body(#{}, request(Strict)),
          ?assertNot(maps:is_key(<<"strict">>, D)),
          ?assertEqual(Orig, maps:get(<<"parameters">>, D)),
          [Z] = tools_of(beamai_llm_provider_zhipu, #{api_mode => anthropic},
                         [tool(#{strict => true, input_examples => [#{<<"city">> => <<"x">>}]})]),
          ?assertNot(maps:is_key(<<"strict">>, Z)),
          ?assertNot(maps:is_key(<<"input_examples">>, Z)),
          lists:foreach(fun(M) ->
                                F = Fn(tools_of(M, #{}, Strict)),
                                ?assertNot(maps:is_key(<<"strict">>, F)),
                                ?assertEqual(Orig, maps:get(<<"parameters">>, F))
                        end, [beamai_llm_provider_xai, beamai_llm_provider_openrouter,
                              beamai_llm_provider_moonshot])
      end}].
