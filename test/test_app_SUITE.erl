-module(test_app_SUITE).
-moduledoc """
Test module for the app in general.
""".

-export([all/0, init_per_testcase/2, end_per_testcase/2]).
-export([with_warnings/1, without_warnings/1, files_pattern/1]).

all() ->
    [with_warnings, without_warnings, files_pattern].

init_per_testcase(_, Config) ->
    hank_test_utils:init_per_testcase(Config, "test_app").

end_per_testcase(_, Config) ->
    hank_test_utils:end_per_testcase(Config).

-doc """
In a project where there are things to report, hank should return error.
""".
with_warnings(_Config) ->
    State = hank_test_utils:init(),
    ct:comment(
        "With default rules, there should be warnings since " ++
            "hank_rule:default_rules() should find global_rejector"
    ),
    State1 = rebar_state:set(State, hank, []),
    find_warnings(State1),

    ct:comment(
        "If we alter the equivalent to rebar.config's hank to use a "
        "global rejector rule, it should find the same warnings"
    ),
    State2 = rebar_state:set(State, hank, [{rules, [global_rejector]}]),
    find_warnings(State2),

    {comment, ""}.

-doc """
In a project where all rules run cleanly, hank should return OK.
""".
without_warnings(_Config) ->
    State = hank_test_utils:init(),

    ct:comment("With no rules, there should be no warnings"),
    State2 = rebar_state:set(State, hank, [{rules, []}]),
    {ok, _} = rebar3_hank_prv:do(State2),

    ct:comment("Without the global rejector, there should be no warnings either"),
    Rules = hank_rule:default_rules() -- [global_rejector],
    State3 = hank_test_utils:init(test_app),
    IgnorePattern =
        {ignore, [{"sys.config", unused_configuration_options, [not_used_but_ignored]}]},
    State4 = rebar_state:set(State3, hank, [{rules, Rules}, IgnorePattern]),
    {ok, _} = rebar3_hank_prv:do(State4),

    {comment, ""}.

-doc """
Only the matching file should produce a warning when a pattern is set.
""".
files_pattern(_Config) ->
    Options = [{rules, [global_rejector]}, {files_pattern, "src/*.erl"}],
    State = rebar_state:set(hank_test_utils:init(), hank, Options),
    {error, Error} = rebar3_hank_prv:do(State),
    [_, <<"src/a_module.erl:1: global_rejector">>] =
        binary:split(iolist_to_binary(Error), <<$\n>>, [global, trim]),
    {comment, ""}.

find_warnings(State) ->
    %% Run hank
    {error, Error} = rebar3_hank_prv:do(State),
    <<"The following pieces of code", " are dead and should be removed:\n", ResultsBin/binary>> =
        iolist_to_binary(Error),
    Results = binary:split(ResultsBin, <<$\n>>, [global, trim]),

    %% There are at least 8 files in the test_app folder.
    %% We might add more in the future and we don't want this test to fail
    %% just because of that.
    true = 8 =< length(Results),
    lists:foreach(
        fun(Result) ->
            %% each result looks like path/to/file:#: msg
            [_, <<"1">>, <<" global_rejector">>] =
                binary:split(Result, <<$:>>, [global, trim])
        end,
        Results
    ).
