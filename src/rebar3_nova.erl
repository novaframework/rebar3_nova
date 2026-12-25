-module(rebar3_nova).
-moduledoc """
Entry point of the rebar3_nova plugin. rebar3 calls `init/1` when it loads
the plugin, which registers every `rebar3 nova` provider.

See the README and the commands guide for what each command does.
""".

-export([init/1, version_support/1]).

-define(PROVIDERS, [
    rebar3_nova_prv,
    rebar3_nova_serve,
    rebar3_nova_routes,
    rebar3_nova_openapi,
    rebar3_nova_gen_controller,
    rebar3_nova_gen_resource,
    rebar3_nova_gen_test,
    rebar3_nova_gen_auth,
    rebar3_nova_middleware,
    rebar3_nova_config,
    rebar3_nova_audit,
    rebar3_nova_doctor,
    rebar3_nova_release,
    rebar3_nova_new
]).

-doc """
Register the `nova` namespace providers (`help`, `serve`, `routes`,
`openapi`, the generators, `middleware`, `config`, `audit`, `doctor`,
`release`, `new`).

Aborts unless `version_support/1` finds rebar3 supported or a git build
(which only logs a notice).
""".
-spec init(rebar_state:t()) -> {ok, rebar_state:t()}.
init(State) ->
    {ok, Vsn} = application:get_key(rebar, vsn),
    case version_support(Vsn) of
        supported ->
            init_providers(State);
        git ->
            rebar_api:info(
                "Compiling with rebar3 from git - make sure you know what you are doing"
            ),
            init_providers(State);
        unsupported ->
            rebar_api:abort(
                "Nova needs rebar3 3.16 or later. Your version is: ~ts. Please consider upgrading.",
                [Vsn]
            )
    end.

-doc """
Whether a rebar3 version string is one the plugin runs on: `supported` for
3.16 or later, compared as numbers, `git` for a build from git, and
`unsupported` for anything else.
""".
-spec version_support(string()) -> supported | git | unsupported.
version_support("git") ->
    git;
version_support(Vsn) ->
    case [string:to_integer(Part) || Part <- string:split(Vsn, ".", all)] of
        [{Major, _}, {Minor, _} | _] when
            is_integer(Major), is_integer(Minor), {Major, Minor} >= {3, 16}
        ->
            supported;
        _ ->
            unsupported
    end.

init_providers(State) ->
    init_providers(?PROVIDERS, State).

init_providers([], State) ->
    {ok, State};
init_providers([Module | Rest], State) ->
    {ok, State1} = Module:init(State),
    init_providers(Rest, State1).
