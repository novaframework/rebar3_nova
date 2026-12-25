-module(rebar3_nova_prv).
-moduledoc """
`rebar3 nova help`: lists the `rebar3 nova` commands with a line on what
each does. `rebar3 help nova <command>` shows a command's options. It takes
no options.
""".

-export([init/1, do/1, format_error/1]).

-define(PROVIDER, help).
-define(DEPS, []).

-doc "Register the `rebar3 nova help` provider with rebar3.".
-spec init(rebar_state:t()) -> {ok, rebar_state:t()}.
init(State) ->
    Provider = providers:create([
        {name, ?PROVIDER},
        {module, ?MODULE},
        {namespace, nova},
        {bare, true},
        {deps, ?DEPS},
        {example, "rebar3 nova help"},
        {opts, []},
        {short_desc, "List the rebar3 nova commands"},
        {desc, "Lists the rebar3 nova commands"}
    ]),
    {ok, rebar_state:add_provider(State, Provider)}.

-doc "Run `rebar3 nova help`.".
-spec do(rebar_state:t()) -> {ok, rebar_state:t()} | {error, string()}.
do(State) ->
    io:put_chars(usage()),
    {ok, State}.

-doc "Format an error reason returned by the provider with `~p`.".
-spec format_error(any()) -> iolist().
format_error(Reason) ->
    io_lib:format("~p", [Reason]).

usage() ->
    [
        "Usage: rebar3 nova <command> [options]\n\nCommands:\n",
        [io_lib:format("  ~-15s ~s~n", [Name, Summary]) || {Name, Summary} <- commands()],
        "\nRun `rebar3 help nova <command>` for the options of a command.\n"
    ].

commands() ->
    [
        {"new", "Create a new Nova project"},
        {"serve", "Run the project in a shell, reloading code as files change"},
        {"routes", "List the compiled routes"},
        {"openapi", "Write an OpenAPI 3.0.3 spec of the controller routes"},
        {"gen_controller", "Generate a controller"},
        {"gen_resource", "Generate a controller, a JSON schema and route hints"},
        {"gen_test", "Generate a Common Test suite for a controller"},
        {"gen_auth", "Generate email and password authentication"},
        {"middleware", "Show the plugin chain of each route group"},
        {"config", "Show the Nova configuration"},
        {"audit", "Audit the security of the routes"},
        {"doctor", "Diagnose the project's health"},
        {"release", "Build a release"}
    ].
