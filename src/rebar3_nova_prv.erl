-module(rebar3_nova_prv).
-moduledoc """
`rebar3 nova help`: a placeholder command that prints `This is Nova!`.
It takes no options.
""".

-export([init/1, do/1, format_error/1]).

-define(PROVIDER, help).
-define(DEPS, [default, lock]).

%% ===================================================================
%% Public API
%% ===================================================================
-doc "Register the `rebar3 nova help` provider with rebar3.".
-spec init(rebar_state:t()) -> {ok, rebar_state:t()}.
init(State) ->
    Provider = providers:create([
        % The 'user friendly' name of the task
        {name, ?PROVIDER},
        % The module implementation of the task
        {module, ?MODULE},
        {namespace, nova},
        % The task can be run by the user, always true
        {bare, true},
        % The list of dependencies
        {deps, ?DEPS},
        % How to use the plugin
        {example, "rebar3 nova"},
        % list of options understood by the plugin
        {opts, []},
        {short_desc, "A rebar plugin"},
        {desc, "A rebar plugin"}
    ]),
    {ok, rebar_state:add_provider(State, Provider)}.

-doc "Run `rebar3 nova help`.".
-spec do(rebar_state:t()) -> {ok, rebar_state:t()} | {error, string()}.
do(State) ->
    io:format("This is Nova!"),
    {ok, State}.

-doc "Format an error reason returned by the provider with `~p`.".
-spec format_error(any()) -> iolist().
format_error(Reason) ->
    io_lib:format("~p", [Reason]).
