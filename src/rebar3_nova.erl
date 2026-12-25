-module(rebar3_nova).
-moduledoc """
Entry point of the rebar3_nova plugin. rebar3 calls `init/1` when it loads
the plugin, which registers every `rebar3 nova` provider.

See the README and the commands guide for what each command does.
""".

-export([init/1]).

-doc """
Register the `nova` namespace providers (`help`, `serve`, `routes`,
`openapi`, the generators, `middleware`, `config`, `audit`, `doctor`,
`release`, `new`).

Aborts unless rebar3's version parses as 3.16 or later, or as a git build
(which only logs a notice).
""".
-spec init(rebar_state:t()) -> {ok, rebar_state:t()}.
init(State) ->
    {ok, Vsn} = application:get_key(rebar, vsn),
    case parse_version(Vsn) of
        [Major, Minor | _Patch] when
            Major >= "3" andalso
                Minor > "15"
        ->
            lists:foldl(
                fun provider_init/2,
                {ok, State},
                [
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
                ]
            );
        ["git"] ->
            rebar_api:info(
                "Compiling with rebar3 from git - make sure you know what you are doing"
            ),
            lists:foldl(
                fun provider_init/2,
                {ok, State},
                [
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
                ]
            );
        SomethingElse ->
            rebar_api:abort(
                "Nova needs Rebar > 3.15 to function. Your version is: ~p. Please consider upgrading.",
                [SomethingElse]
            )
    end.

provider_init(Module, {ok, State}) ->
    Module:init(State).

parse_version(Vsn) ->
    parse_version(Vsn, "", []).

parse_version([], Ack, List) ->
    lists:reverse([lists:reverse(Ack) | List]);
parse_version([$. | Tl], Ack, List) ->
    parse_version(Tl, "", [lists:reverse(Ack) | List]);
parse_version([Char | Tl], Ack, List) ->
    parse_version(Tl, [Char | Ack], List).
