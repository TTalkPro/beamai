%% @doc 测试用假聊天模型：回 `reply'，把 user 提示发给 `test_pid'
-module(beamai_decision_fake_chat).
-export([chat/3]).

chat(#{reply := Reply} = Config, Msgs, _Opts) ->
    case maps:get(test_pid, Config, undefined) of
        Pid when is_pid(Pid) ->
            [Prompt | _] = [C || #{role := user, content := C} <- Msgs],
            Pid ! {chat_prompt, Prompt};
        _ -> ok
    end,
    {ok, beamai_chat_response:new(#{content => Reply, finish_reason => complete,
                                    usage => #{input_tokens => 10, output_tokens => 5,
                                               total_tokens => 15}})}.
