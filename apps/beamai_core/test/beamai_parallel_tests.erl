%%%-------------------------------------------------------------------
%%% @doc beamai_parallel：选择策略、声明序输出、未选分支被 kill
%%% （designs/spring_ai_borrow.md §7.1）
%%% @end
%%%-------------------------------------------------------------------
-module(beamai_parallel_tests).

-include_lib("eunit/include/eunit.hrl").

after_ms(Ms, V) -> fun() -> timer:sleep(Ms), V end.
fail_after(Ms) -> fun() -> timer:sleep(Ms), error(branch_boom) end.

%% 分支登记自己的 pid，便于断言被 kill
registered_sleeper(Parent, Ms, V) ->
    fun() -> Parent ! {branch_pid, self()}, timer:sleep(Ms), V end.

all_returns_declaration_order_test() ->
    ?assertEqual({ok, [a, b, c]},
                 beamai_parallel:run([after_ms(30, a), after_ms(1, b), after_ms(10, c)], all)).

all_fails_on_first_failure_test() ->
    ?assertMatch({error, {branch_failed, 2, {error, branch_boom}}},
                 beamai_parallel:run([after_ms(200, a), fail_after(1)], all)).

first_picks_fastest_and_kills_rest_test() ->
    Self = self(),
    {ok, Out} = beamai_parallel:run([registered_sleeper(Self, 5000, slow),
                                     after_ms(5, fast)], first),
    ?assertEqual([undefined, fast], Out),
    receive {branch_pid, Pid} ->
        timer:sleep(20),
        ?assertNot(is_process_alive(Pid))
    after 1000 -> ?assert(false)
    end.

first_n_ignores_failures_test() ->
    ?assertEqual({ok, [undefined, b, c, undefined]},
                 beamai_parallel:run([fail_after(1), after_ms(5, b), after_ms(10, c),
                                      after_ms(3000, d)], {first, 2})
                 ).

first_n_unsatisfiable_test() ->
    ?assertEqual({error, unsatisfiable},
                 beamai_parallel:run([fail_after(1), after_ms(5, b)], {first, 2})),
    ?assertEqual({error, unsatisfiable}, beamai_parallel:run([after_ms(1, a)], {first, 2})).

first_matching_test() ->
    Pred = fun(V) -> V > 10 end,
    ?assertEqual({ok, [undefined, 42, undefined]},
                 beamai_parallel:run([after_ms(1, 3), after_ms(10, 42), after_ms(3000, 99)],
                                     {first_matching, Pred})),
    ?assertEqual({error, unsatisfiable},
                 beamai_parallel:run([after_ms(1, 3)], {first_matching, Pred})).

at_least_waits_for_timeout_test() ->
    T0 = erlang:monotonic_time(millisecond),
    {ok, Out} = beamai_parallel:run([after_ms(1, a), after_ms(5, b), after_ms(5000, c)],
                                    {at_least, 2, 100}),
    ?assertEqual([a, b, undefined], Out),
    ?assert(erlang:monotonic_time(millisecond) - T0 < 2000).

at_least_all_done_early_test() ->
    ?assertEqual({ok, [a, b]},
                 beamai_parallel:run([after_ms(1, a), after_ms(2, b)], {at_least, 1, 10000})).

at_least_unsatisfied_at_timeout_test() ->
    ?assertEqual({error, unsatisfiable},
                 beamai_parallel:run([after_ms(1, a), after_ms(5000, b)], {at_least, 2, 50})).

succeeded_within_test() ->
    ?assertEqual({ok, [a, undefined, undefined]},
                 beamai_parallel:run([after_ms(1, a), fail_after(1), after_ms(5000, c)],
                                     {succeeded_within, 80})).

with_timeout_test() ->
    ?assertEqual({error, timeout},
                 beamai_parallel:run([after_ms(5000, a)], {with_timeout, all, 50})),
    ?assertEqual({ok, [a]},
                 beamai_parallel:run([after_ms(1, a)], {with_timeout, all, 5000})).

empty_branches_test() ->
    ?assertEqual({ok, []}, beamai_parallel:run([], all)),
    ?assertEqual({error, unsatisfiable}, beamai_parallel:run([], first)).

no_leftover_messages_test() ->
    {ok, _} = beamai_parallel:run([after_ms(1, a), after_ms(20, b)], first),
    timer:sleep(40),
    receive Any -> ?assertEqual(none, Any) after 0 -> ok end.
