-module(rebar3_nova_release).
-moduledoc """
`rebar3 nova release`: builds a release by running
`rebar3 as <profile> release`.

Options:

- `--profile`, `-p`: the profile to build the release with, `prod` by default.

Unlike the other `nova` commands it does not compile the default profile
first, so that profile's build output does not end up on the code path of
the release build. Aborts when the release fails.
""".

-export([init/1, do/1, format_error/1]).

%% Exported for rebar3_nova_commands_SUITE.
-export([as_args/1]).

-define(PROVIDER, release).
%% No compile dependency: compiling the default profile first puts its ebin
%% dirs on the code path, and compilers that skip modules already loadable
%% there (ErlyDTL does) then leave them out of the profile's build.
-define(DEPS, []).

-doc "Register the `rebar3 nova release` provider with rebar3.".
-spec init(rebar_state:t()) -> {ok, rebar_state:t()}.
init(State) ->
    Provider = providers:create([
        {name, ?PROVIDER},
        {module, ?MODULE},
        {namespace, nova},
        {bare, true},
        {deps, ?DEPS},
        {example, "rebar3 nova release --profile prod"},
        {opts, [
            {profile, $p, "profile", {string, "prod"}, "Release profile to use"}
        ]},
        {short_desc, "Build a Nova release"},
        {desc, "Builds a release with `rebar3 as <profile> release`"}
    ]),
    {ok, rebar_state:add_provider(State, Provider)}.

-doc "Run `rebar3 nova release`.".
-spec do(rebar_state:t()) -> {ok, rebar_state:t()} | {error, string()}.
do(State) ->
    {Args, _} = rebar_state:command_parsed_args(State),
    Profile = proplists:get_value(profile, Args, "prod"),
    rebar_api:info("Building release with profile '~s'", [Profile]),
    case rebar_prv_as:do(rebar_state:command_args(State, as_args(Profile))) of
        {ok, State1} ->
            rebar_api:info("Release built successfully with profile '~s'", [Profile]),
            {ok, State1};
        {error, Err} ->
            rebar_api:abort("Release failed: ~p", [Err])
    end.

-doc "Arguments for `rebar3 as`, so the release runs exactly like `rebar3 as Profile release`.".
-spec as_args(string()) -> [string()].
as_args(Profile) ->
    [Profile, "release"].

-doc "Format an error reason returned by the provider with `~p`.".
-spec format_error(any()) -> iolist().
format_error(Reason) ->
    io_lib:format("~p", [Reason]).
