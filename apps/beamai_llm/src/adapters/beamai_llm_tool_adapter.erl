%%%-------------------------------------------------------------------
%%% @doc LLM 工具适配器
%%%
%%% 提供统一的工具定义格式转换，支持不同 LLM Provider。
%%%
%%% == provider 感知的 strict（designs/tool_schema_wire.md §2）==
%%%
%%% 统一 tool spec（beamai_tool:to_tool_spec/1 的产出）带的是**原** schema 与
%%% `strict` / `dialect` 标记；方言在这里按 provider 选（beamai_tool_dialect:wire/3）：
%%%
%%% - `to_openai/1,2`、`to_openai_responses/1,2` ⇒ `openai_strict` + `"strict": true`；
%%% - `to_anthropic/1,2` ⇒ `anthropic_strict` + `"strict": true`，另带 `input_examples`；
%%% - 选项 `strict_supported => false`（不认 strict 的 provider：DashScope 原生、
%%%   智谱 Anthropic 形态、Moonshot 等）⇒ 原 schema、不带 strict（`dialect` 仍强制变换）；
%%% - 选项 `strict_tools => true`（provider 配置）⇒ 没写 `strict => false` 的工具都开 strict。
%%%
%%% /1 版本按「provider 认 strict、strict_tools 关」处理（与 3.0.0 透传 strict 一致）。
%%% 转换失败、超每请求上限 ⇒ 该工具原 schema、不带 strict + logger:warning。
%%%
%%% `wire_extra => #{openai => Map, anthropic => Map}` 原样并进对应 provider 的工具对象
%%% （Chat Completions 并进 `function`，Responses 并进扁平工具对象，Anthropic 并进工具
%%% 对象）；核心字段（name / description / schema / strict）不被覆盖。
%%%
%%% 已经是 provider 原生形态的 binary 键工具（ChatClient 注册表产出的 Chat 格式、
%%% web_search 等内置工具）原样透传，不选方言。
%%%
%%% @end
%%%-------------------------------------------------------------------
-module(beamai_llm_tool_adapter).

%% API
-export([to_openai/1, to_openai/2, from_openai/1]).
-export([to_openai_responses/1, to_openai_responses/2]).
-export([to_anthropic/1, to_anthropic/2, from_anthropic/1]).
-export([to_provider/2, from_provider/2]).
-export([wants_strict/2]).

%% 类型
-type tool() :: #{
    name := binary(),
    description := binary(),
    parameters := map(),
    strict => boolean(),
    dialect => beamai_tool_dialect:profile(),
    input_examples => [map()],
    wire_extra => #{anthropic => map(), openai => map()}
}.

-type tool_spec() :: #{
    type := function,
    function := #{
        name := binary(),
        description := binary(),
        parameters := map()
    }
}.

%% 适配选项：
%%   strict_supported：provider 认不认 strict（缺省 true）
%%   strict_tools：provider 配置，对所有工具开 strict（缺省 false）
%%   native_extras：Anthropic 形态是否带 input_examples / wire_extra.anthropic
%%     （缺省 true；智谱的 Anthropic 兼容形态传 false）
-type opts() :: #{strict_supported => boolean(), strict_tools => boolean(),
                  native_extras => boolean()}.

-export_type([tool/0, tool_spec/0, opts/0]).

%%====================================================================
%% 统一转换接口
%%====================================================================

%% @doc 转换为指定 Provider 格式
-spec to_provider([tool() | tool_spec()], atom()) -> [map()].
to_provider(Tools, openai) -> to_openai(Tools);
to_provider(Tools, anthropic) -> to_anthropic(Tools);
to_provider(Tools, ollama) -> to_openai(Tools, #{strict_supported => false});  %% Ollama 使用 OpenAI 格式
to_provider(Tools, _) -> to_openai(Tools).

%% @doc 从指定 Provider 格式转换
-spec from_provider([map()], atom()) -> [tool()].
from_provider(Tools, openai) -> from_openai(Tools);
from_provider(Tools, anthropic) -> from_anthropic(Tools);
from_provider(Tools, ollama) -> from_openai(Tools);
from_provider(Tools, _) -> from_openai(Tools).

%% @doc 这批工具在这些选项下是否会请求 strict（DeepSeek 据此改走 beta 端点）
%%
%% 只看声明（`strict => true`、强制 `openai_strict` / `anthropic_strict`、或
%% `strict_tools => true` 且有没写 `strict => false` 的工具），不跑方言变换。
-spec wants_strict([map()], opts()) -> boolean().
wants_strict(Tools, Opts) when is_list(Tools) ->
    StrictAll = maps:get(strict_tools, Opts, false) =:= true,
    lists:any(fun(T) ->
                      case normalize(T) of
                          {unified, U} ->
                              case maps:get(dialect, U, undefined) of
                                  D when D =:= openai_strict; D =:= anthropic_strict -> true;
                                  undefined ->
                                      case maps:get(strict, U, undefined) of
                                          true -> true;
                                          false -> false;
                                          _ -> StrictAll
                                      end;
                                  _ -> false
                              end;
                          {native, _} ->
                              false
                      end
              end, Tools);
wants_strict(_Tools, _Opts) ->
    false.

%%====================================================================
%% OpenAI 格式转换
%%====================================================================

%% @doc 转换为 OpenAI 工具格式（provider 认 strict）
-spec to_openai([tool() | tool_spec() | map()]) -> [map()].
to_openai(Tools) ->
    to_openai(Tools, #{}).

%% @doc 转换为 OpenAI 工具格式（Chat Completions）
-spec to_openai([tool() | tool_spec() | map()], opts()) -> [map()].
to_openai(Tools, Opts) ->
    map_planned(Tools, openai, Opts,
                fun(U, Schema, Strict) ->
                        F = #{<<"name">> => maps:get(name, U),
                              <<"description">> => maps:get(description, U),
                              <<"parameters">> => Schema},
                        F1 = case Strict of
                                 true -> F#{<<"strict">> => true};
                                 false -> F
                             end,
                        #{<<"type">> => <<"function">>,
                          <<"function">> => merge_extra(F1, extra(U, openai))}
                end,
                fun(Native) -> Native end).

%% @doc 从 OpenAI 工具格式转换
-spec from_openai([map()]) -> [tool()].
from_openai(Tools) ->
    [from_openai_tool(T) || T <- Tools].

from_openai_tool(#{<<"type">> := <<"function">>, <<"function">> := Func}) ->
    #{
        name => maps:get(<<"name">>, Func, <<>>),
        description => maps:get(<<"description">>, Func, <<>>),
        parameters => maps:get(<<"parameters">>, Func, default_params())
    };
from_openai_tool(Func) when is_map(Func) ->
    #{
        name => maps:get(<<"name">>, Func, <<>>),
        description => maps:get(<<"description">>, Func, <<>>),
        parameters => maps:get(<<"parameters">>, Func, default_params())
    }.

%%====================================================================
%% OpenAI Responses API 格式转换
%%====================================================================

%% @doc 转换为 OpenAI Responses API 的工具格式（provider 认 strict）
-spec to_openai_responses([tool() | tool_spec() | map()]) -> [map()].
to_openai_responses(Tools) ->
    to_openai_responses(Tools, #{}).

%% @doc 转换为 OpenAI Responses API 的工具格式
%%
%% Responses API 的函数工具是**扁平**的：`{type: function, name, description,
%% parameters, strict}'，没有 Chat Completions 的 `function' 嵌套。接受：
%%   - 统一格式 / atom 键的 Chat 格式 → 选方言后压平；非 strict 的显式带
%%     `"strict": false`（Responses 的 function 工具 strict 缺省为 true）
%%   - binary 键的 Chat 格式（ChatClient 的 tool registry 产出）→ 压平
%%   - 其他 binary 键且带 type 的 map（已是 Responses 格式，或 web_search 等
%%     内置工具）→ 原样透传
-spec to_openai_responses([tool() | tool_spec() | map()], opts()) -> [map()].
to_openai_responses(Tools, Opts) ->
    map_planned(Tools, openai, Opts,
                fun(U, Schema, Strict) ->
                        merge_extra(#{<<"type">> => <<"function">>,
                                      <<"name">> => maps:get(name, U),
                                      <<"description">> => maps:get(description, U),
                                      <<"parameters">> => Schema,
                                      <<"strict">> => Strict},
                                    extra(U, openai))
                end,
                fun(#{<<"type">> := <<"function">>, <<"function">> := Func}) when is_map(Func) ->
                        flatten_function(Func);
                   (Native) ->
                        Native
                end).

flatten_function(Func) ->
    Base = #{<<"type">> => <<"function">>,
             <<"name">> => maps:get(<<"name">>, Func, <<>>),
             <<"description">> => maps:get(<<"description">>, Func, <<>>),
             <<"parameters">> => maps:get(<<"parameters">>, Func, default_params())},
    case maps:get(<<"strict">>, Func, undefined) of
        Strict when is_boolean(Strict) -> Base#{<<"strict">> => Strict};
        _ -> Base
    end.

%%====================================================================
%% Anthropic 格式转换
%%====================================================================

%% @doc 转换为 Anthropic 工具格式（provider 认 strict）
-spec to_anthropic([tool() | tool_spec() | map()]) -> [map()].
to_anthropic(Tools) ->
    to_anthropic(Tools, #{}).

%% @doc 转换为 Anthropic 工具格式
%%
%% strict 工具走 anthropic_strict 并带 `"strict": true`；`input_examples` 与
%% `wire_extra.anthropic` 只在 `native_extras` 开（缺省）时带上。
-spec to_anthropic([tool() | tool_spec() | map()], opts()) -> [map()].
to_anthropic(Tools, Opts) ->
    Extras = maps:get(native_extras, Opts, true) =/= false,
    map_planned(Tools, anthropic, Opts,
                fun(U, Schema, Strict) ->
                        T = #{<<"name">> => maps:get(name, U),
                              <<"description">> => maps:get(description, U),
                              <<"input_schema">> => Schema},
                        T1 = case Strict of
                                 true -> T#{<<"strict">> => true};
                                 false -> T
                             end,
                        case Extras of
                            false ->
                                T1;
                            true ->
                                T2 = case maps:get(input_examples, U, []) of
                                         [_ | _] = Ex -> T1#{<<"input_examples">> => Ex};
                                         _ -> T1
                                     end,
                                merge_extra(T2, extra(U, anthropic))
                        end
                end,
                fun(Native) -> Native end).

%% @doc 从 Anthropic 工具格式转换
-spec from_anthropic([map()]) -> [tool()].
from_anthropic(Tools) ->
    [from_anthropic_tool(T) || T <- Tools].

from_anthropic_tool(#{<<"name">> := Name, <<"description">> := Desc, <<"input_schema">> := Schema}) ->
    #{
        name => Name,
        description => Desc,
        parameters => Schema
    };
from_anthropic_tool(#{<<"name">> := Name}) ->
    #{
        name => Name,
        description => <<>>,
        parameters => default_params()
    }.

%%====================================================================
%% 内部函数
%%====================================================================

%% 统一格式的工具一起过 beamai_tool_dialect:wire/3（每请求上限按整批累计），
%% 原生形态的工具交给 NativeFun；输出次序与输入一致
map_planned(Tools, Target, Opts, BuildFun, NativeFun) ->
    Normalized = [normalize(T) || T <- Tools],
    Items = [wire_item(U, Target) || {unified, U} <- Normalized],
    Plans = beamai_tool_dialect:wire(Items, Target, maps:with([strict_supported, strict_tools], Opts)),
    {Out, []} = lists:foldl(
                  fun({unified, U}, {Acc, [{Schema, Strict} | Rest]}) ->
                          {[BuildFun(U, Schema, Strict) | Acc], Rest};
                     ({native, N}, {Acc, Ps}) ->
                          {[NativeFun(N) | Acc], Ps}
                  end, {[], Plans}, Normalized),
    lists:reverse(Out).

%% 归一：atom 键 Chat 格式 / 统一格式 → {unified, #{name, description, parameters, ...}}；
%% binary 键（已是 provider 形态）→ {native, Map}
normalize(#{type := function, function := Func}) when is_map(Func) ->
    Name = maps:get(name, Func),
    U = #{name => Name,
          description => maps:get(description, Func, <<"Tool: ", Name/binary>>),
          parameters => maps:get(parameters, Func, default_params())},
    {unified, maps:merge(U, maps:with([strict, dialect, input_examples, wire_extra], Func))};
normalize(#{name := Name} = Tool) ->
    U = Tool#{description => maps:get(description, Tool, <<"Tool: ", Name/binary>>),
              parameters => maps:get(parameters, Tool, default_params())},
    {unified, maps:with([name, description, parameters, strict, dialect,
                         input_examples, wire_extra], U)};
normalize(Native) when is_map(Native) ->
    {native, Native}.

wire_item(#{name := Name, parameters := Params} = U, Target) ->
    Item = maps:merge(#{name => Name, schema => Params},
                      maps:with([strict, dialect], U)),
    case extra(U, anthropic) of
        #{allowed_callers := C} when Target =:= anthropic -> Item#{allowed_callers => C};
        #{<<"allowed_callers">> := C} when Target =:= anthropic -> Item#{allowed_callers => C};
        _ -> Item
    end.

extra(U, Target) ->
    case maps:get(wire_extra, U, #{}) of
        #{Target := E} when is_map(E) -> E;
        _ -> #{}
    end.

%% extra 先放、核心字段后覆盖：wire_extra 不能改 name / schema / strict
merge_extra(Obj, Extra) when map_size(Extra) =:= 0 ->
    Obj;
merge_extra(Obj, Extra) ->
    maps:merge(maps:fold(fun(K, V, Acc) -> Acc#{key_bin(K) => V} end, #{}, Extra), Obj).

key_bin(K) when is_atom(K) -> atom_to_binary(K, utf8);
key_bin(K) when is_list(K) -> unicode:characters_to_binary(K);
key_bin(K) -> K.

default_params() ->
    #{type => object, properties => #{}, required => []}.
