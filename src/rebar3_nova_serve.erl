-module(rebar3_nova_serve).
-moduledoc """
`rebar3 nova serve`: starts the project in a `rebar3 shell` and reloads
code as files change, in the manner of rebar3_auto.

It watches `src`, `src/views`, `src/controllers`, `priv` and `c_src` of
every project application and checkout dependency. A changed `.erl` file
is recompiled with the project's `erl_opts` and include paths and loaded;
if it is the router of a running application, that application's routes
are recompiled too. A changed `.dtl` file is recompiled with ErlyDTL.
Watching needs the fs backend's executable (inotifywait on Linux and the
BSDs); without it the shell still starts, with a warning, and code
reloading is off.

Options, passed on to `rebar3 shell`:

- `--config`: the sys.config to use. Defaults to `{shell, [{config, File}]}`
  in rebar.config, then the relx sys.config.
- `--name`, `--sname`: give the node a long or short name.
- `--setcookie`: the cookie, if the node is distributed.
- `--script`: an escript to run before the project applications start.
  Defaults to `{shell, [{script_file, File}]}`.
- `--apps`: comma-separated applications to boot. Defaults to
  `{shell, [{apps, Apps}]}`, then the relx applications.
""".
-behaviour(provider).

-export([
    init/1,
    do/1,
    format_error/1
]).

-export([
    auto/1,
    flush/0,
    compile_file/3,
    watch_dirs/1,
    fs_backend/1,
    watcher_problem/2,
    reload_routes/1
]).

-define(PROVIDER, serve).
-define(DEPS, [{default, compile}]).

%% ===================================================================
%% Public API
%% ===================================================================
-doc "Register the `rebar3 nova serve` provider with rebar3.".
-spec init(rebar_state:t()) -> {ok, rebar_state:t()}.
init(State) ->
    Provider = providers:create([
        % The 'user friendly' name of the task
        {name, ?PROVIDER},
        % The module implementation of the task
        {module, ?MODULE},
        % The task can be run by the user, always true
        {bare, true},
        % The list of dependencies
        {deps, ?DEPS},
        % How to use the plugin
        {example, "rebar3 nova serve"},
        {opts, [
            {config, undefined, "config", string,
                "Path to the config file to use. Defaults to "
                "{shell, [{config, File}]} and then the relx "
                "sys.config file if not specified."},
            {name, undefined, "name", atom, "Gives a long name to the node."},
            {sname, undefined, "sname", atom, "Gives a short name to the node."},
            {setcookie, undefined, "setcookie", atom,
                "Sets the cookie if the node is distributed."},
            {script_file, undefined, "script", string,
                "Path to an escript file to run before "
                "starting the project apps. Defaults to "
                "rebar.config {shell, [{script_file, File}]} "
                "if not specified."},
            {apps, undefined, "apps", string,
                "A list of apps to boot before starting the "
                "shell. (E.g. --apps app1,app2,app3) Defaults "
                "to rebar.config {shell, [{apps, Apps}]} or "
                "relx apps if not specified."}
        ]},
        {short_desc, "Run the project in a shell, reloading code as files change"},
        {desc,
            "Starts the project in rebar3 shell and recompiles and reloads .erl and .dtl "
            "files as they change"},
        {namespace, nova}
    ]),
    {ok, rebar_state:add_provider(State, Provider)}.

-doc "Format an error reason returned by the provider with `~p`.".
-spec format_error(any()) -> iolist().
format_error(Reason) ->
    io_lib:format("~p", [Reason]).

-doc "Run `rebar3 nova serve`.".
-spec do(rebar_state:t()) -> {ok, rebar_state:t()} | {error, string()}.
do(State) ->
    spawn(fun() ->
        listen_on_project_apps(State),
        ?MODULE:auto(State)
    end),
    State1 = remove_from_plugin_paths(State),
    rebar_prv_shell:do(State1).

%% State goes along so a recompiled file gets the project's own erl_opts
%% and include paths (`-include("x.hrl")` from the app's include/ and
%% src/), as rebar3 compiled it the first time.
-doc false.
auto(State) ->
    receive
        {_Pid, {fs, file_event}, {ChangedFile, _Events}} ->
            Ext = filename:extension(rebar3_nova_utils:to_binary(ChangedFile)),
            case lists:member(Ext, [~".erl", ~".dtl"]) of
                false ->
                    pass;
                true ->
                    timer:sleep(200),
                    flush(),
                    compile_file(Ext, ChangedFile, State)
            end
    end,
    ?MODULE:auto(State).

-doc false.
flush() ->
    receive
        _ ->
            flush()
    after 0 -> ok
    end.

listen_on_project_apps(State) ->
    CheckoutDeps = [
        AppInfo
     || AppInfo <- rebar_state:all_deps(State),
        rebar_app_info:is_checkout(AppInfo) == true
    ],
    ProjectApps = rebar_state:project_apps(State),
    Dirs = [
        Dir
     || AppInfo <- ProjectApps ++ CheckoutDeps,
        Dir <- watch_dirs(rebar_app_info:dir(AppInfo)),
        filelib:is_dir(Dir)
    ],
    OsType = os:type(),
    case watcher_problem(OsType, watcher_found(fs_backend(OsType))) of
        none ->
            lists:foreach(fun watch/1, lists:enumerate(Dirs));
        Problem ->
            rebar_api:warn("~ts Code reloading is off; restart serve after installing it.", [
                Problem
            ])
    end.

-doc "The fs backend for an OS, mirroring the choice fs_sup makes.".
-spec fs_backend({atom(), atom()}) -> module() | undefined.
fs_backend({unix, darwin}) -> fsevents;
fs_backend({unix, linux}) -> inotifywait;
fs_backend({unix, freebsd}) -> inotifywait;
fs_backend({unix, openbsd}) -> inotifywait;
fs_backend({unix, sunos}) -> undefined;
fs_backend({unix, _}) -> kqueue;
fs_backend({win32, nt}) -> inotifywait_win32;
fs_backend(_) -> undefined.

watcher_found(undefined) -> unsupported;
watcher_found(Backend) -> Backend:find_executable() =/= false.

-doc "Why file watching cannot start, or `none` when it can.".
-spec watcher_problem({atom(), atom()}, boolean() | unsupported) -> none | string().
watcher_problem(_OsType, true) ->
    none;
watcher_problem(_OsType, unsupported) ->
    "rebar3 nova serve cannot watch files on this OS.";
watcher_problem({unix, linux}, false) ->
    "rebar3 nova serve needs inotifywait to watch files. Install inotify-tools "
    "(apt install inotify-tools, dnf install inotify-tools, pacman -S inotify-tools).";
watcher_problem({unix, _}, false) ->
    "rebar3 nova serve needs inotifywait to watch files. Install inotify-tools from ports or "
    "packages.";
watcher_problem(_OsType, false) ->
    "rebar3 nova serve could not find the fs file watcher executable.".

-doc "The directories watched under an application directory, whether they exist or not.".
-spec watch_dirs(file:name_all()) -> [file:filename_all()].
watch_dirs(AppDir) ->
    SrcDir = filename:join(AppDir, "src"),
    [
        SrcDir,
        filename:join(SrcDir, "views"),
        filename:join(SrcDir, "controllers"),
        filename:join(AppDir, "priv"),
        filename:join(AppDir, "c_src")
    ].

%% Each watched directory needs its own fs backend, and fs registers the
%% event manager under the name we hand it.
watch({N, Dir}) ->
    Name = list_to_atom("nova_fs_" ++ integer_to_list(N)),
    case fs:start_link(Name, Dir) of
        {ok, _Pid} ->
            fs:subscribe(Name);
        {error, Reason} ->
            rebar_api:warn("Not watching ~ts for changes: ~p", [Dir, Reason])
    end.

%% The include paths of the app the file belongs to (a project app or a
%% checkout), as rebar3 gives them when it compiles.
include_opts(Filename, State) ->
    Abs = filename:split(filename:absname(Filename)),
    Apps =
        rebar_state:project_apps(State) ++
            [
                App
             || App <- rebar_state:all_deps(State),
                rebar_app_info:is_checkout(App)
            ],
    Dirs = [rebar_app_info:dir(App) || App <- Apps],
    case [Dir || Dir <- Dirs, lists:prefix(filename:split(Dir), Abs)] of
        [AppDir | _] ->
            [
                {i, filename:join(AppDir, "include")},
                {i, filename:join(AppDir, "src")},
                {i, AppDir}
            ];
        [] ->
            []
    end.

remove_from_plugin_paths(State) ->
    PluginPaths = rebar_state:code_paths(State, all_plugin_deps),
    PluginsMinusAuto = [
        Path
     || Path <- PluginPaths,
        not lists:member(rebar3_nova_utils:to_list(filename:basename(Path, "/ebin")), [
            "rebar_auto_plugin", "fs"
        ])
    ],
    rebar_state:code_paths(State, all_plugin_deps, PluginsMinusAuto).

-doc """
Recompile a changed file by extension. An `.erl` file is compiled with the
project's `erl_opts` plus the include paths of the application it belongs
to, loaded, and any running application whose router it is gets its routes
reloaded; this returns those applications, and `ok` when the file does not
compile. A `.dtl` file is compiled with ErlyDTL into the module
`<basename>_dtl`, which ErlyDTL loads; this returns `ok`, or `error` when the
template does not compile. Compile errors and warnings are logged.
""".
-spec compile_file(binary(), file:filename(), rebar_state:t()) -> [atom()] | ok | error.
compile_file(<<".erl">>, Filename, State) ->
    ErlOpts = rebar_opts:erl_opts(rebar_state:opts(State)) ++ include_opts(Filename, State),
    case compile:file(Filename, [binary, return_errors, return_warnings | ErlOpts]) of
        {ok, ModuleName, Binary, []} ->
            rebar_api:info("Compiled ~p", [ModuleName]),
            load(ModuleName, Filename, Binary);
        {ok, ModuleName, Binary, Warnings} ->
            rebar_api:warn("Compiled ~p with warnings: ~p", [ModuleName, Warnings]),
            load(ModuleName, Filename, Binary);
        {error, Errors, Warnings} ->
            rebar_api:error("Could not compile ~p. Exited with errors: ~p~nWarnings: ~p", [
                Filename, Errors, Warnings
            ]),
            ok
    end;
compile_file(<<".dtl">>, Filename, State) ->
    case erlang:module_loaded(erlydtl) of
        true ->
            Basename = filename:basename(filename:rootname(Filename) ++ "_dtl"),
            Modname = erlang:list_to_atom(Basename),
            ErlyDTLOpts = [binary, {out_dir, false}, return],
            case erlydtl:compile_file(Filename, Modname, ErlyDTLOpts) of
                {ok, ModuleName, _Binary, []} ->
                    rebar_api:info("Compiled ~p", [ModuleName]),
                    ok;
                {ok, ModuleName, _Binary, Warnings} ->
                    rebar_api:warn("Compiled ~p with warnings: ~p", [ModuleName, Warnings]),
                    ok;
                {error, Errors, Warnings} ->
                    rebar_api:error(
                        "Could not compile ~p. Exited with errors: ~p~nWarnings: ~p",
                        [Filename, Errors, Warnings]
                    ),
                    error
            end;
        _ ->
            {module, _} = code:load_file(erlydtl),
            compile_file(<<".dtl">>, Filename, State)
    end.

load(ModuleName, Filename, Binary) ->
    {module, _Mod} = code:load_binary(ModuleName, Filename, Binary),
    code:purge(ModuleName),
    reload_routes(ModuleName).

-doc """
Re-register the routes of every compiled application whose router is
`Module`, so an edited router takes effect without a restart. An application
from `nova_apps` keeps the options of its entry there. Only the default
dispatch table is refreshed: applications on listeners of their own are not.
""".
-spec reload_routes(module()) -> [atom()].
reload_routes(Module) ->
    Apps = [
        {App, Prefix}
     || {App, Prefix} <- compiled_apps(),
        rebar3_nova_utils:router_module(App) =:= Module
    ],
    [reload_app(App, Prefix) || {App, Prefix} <- Apps].

compiled_apps() ->
    try
        nova_router:compiled_apps()
    catch
        error:_ -> []
    end.

reload_app(App, Prefix) ->
    ok = nova_router:remove_application(App),
    _ = nova_router:compile([{App, app_options(App, Prefix)}]),
    rebar_api:info("Reloaded routes for ~p", [App]),
    App.

%% An app listed in nova_apps is compiled with the options of its entry there
%% (prefix, secure, plugins, plugin_strategy, ...), found the way Nova
%% resolves nested nova_apps: depth first from the bootstrap application.
app_options(App, Prefix) ->
    case nova:get_main_app() of
        {ok, Bootstrap} when Bootstrap =/= App ->
            case declared_options(App, nova_apps(Bootstrap), [Bootstrap]) of
                {found, Options} -> Options;
                {not_found, _Seen} -> prefix_options(Prefix)
            end;
        _ ->
            prefix_options(Prefix)
    end.

declared_options(_App, [], Seen) ->
    {not_found, Seen};
declared_options(App, [Entry | Rest], Seen) ->
    case nova_app_entry(Entry) of
        {App, Options} ->
            {found, Options};
        {Name, _Options} ->
            case lists:member(Name, Seen) of
                true ->
                    declared_options(App, Rest, Seen);
                false ->
                    case declared_options(App, nova_apps(Name), [Name | Seen]) of
                        {found, _} = Found -> Found;
                        {not_found, Seen1} -> declared_options(App, Rest, Seen1)
                    end
            end
    end.

nova_app_entry({Name, Options}) when is_atom(Name), is_map(Options) -> {Name, Options};
nova_app_entry(Name) when is_atom(Name) -> {Name, #{}}.

nova_apps(App) ->
    case application:get_env(App, nova_apps, []) of
        Apps when is_list(Apps) -> Apps;
        _ -> []
    end.

prefix_options("/") -> #{};
prefix_options("") -> #{};
prefix_options(Prefix) -> #{prefix => Prefix}.
