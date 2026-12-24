-module(rebar3_nova_release).

-export([init/1, do/1, format_error/1]).

%% Exported for rebar3_nova_commands_SUITE.
-export([as_args/1, needs_spec/2]).

-define(PROVIDER, release).
-define(DEPS, [{default, compile}]).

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
        {desc,
            "Regenerates the OpenAPI spec if the app has schemas in priv/schemas or "
            "json_type routes, then builds a release"}
    ]),
    {ok, rebar_state:add_provider(State, Provider)}.

-spec do(rebar_state:t()) -> {ok, rebar_state:t()} | {error, string()}.
do(State) ->
    AppDir = rebar3_nova_utils:get_app_dir(State),
    {Args, _} = rebar_state:command_parsed_args(State),
    Profile = proplists:get_value(profile, Args, "prod"),

    case has_schemas(AppDir) orelse needs_spec(AppDir, dispatch(State)) of
        true ->
            rebar_api:info("Regenerating OpenAPI spec", []),
            rebar3_nova_openapi:do(State);
        false ->
            ok
    end,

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

-doc """
Whether a release regenerates the OpenAPI spec: when `priv/schemas` exists,
or when a route in `Dispatch` has a `json_type`. `Dispatch` is `none` when the
project's Nova is too old for its routes to be read.
""".
-spec needs_spec(file:filename(), nova_routing_trie:trie() | none) -> boolean().
needs_spec(AppDir, Dispatch) ->
    has_schemas(AppDir) orelse
        case Dispatch of
            none -> false;
            Table -> rebar3_nova_openapi:has_typed_routes(Table)
        end.

has_schemas(AppDir) ->
    filelib:is_dir(filename:join([AppDir, "priv", "schemas"])).

dispatch(State) ->
    rebar_paths:set_paths([deps, plugins], State),
    _ = code:ensure_loaded(nova_routing_trie),
    case erlang:function_exported(nova_routing_trie, routes, 1) of
        true -> rebar3_nova_utils:compile_routes(State, rebar3_nova_utils:get_app_name(State));
        false -> none
    end.

-spec format_error(any()) -> iolist().
format_error(Reason) ->
    io_lib:format("~p", [Reason]).
