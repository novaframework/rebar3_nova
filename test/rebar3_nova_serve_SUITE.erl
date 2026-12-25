-module(rebar3_nova_serve_SUITE).

-include_lib("common_test/include/ct.hrl").
-include_lib("stdlib/include/assert.hrl").
-include_lib("nova/include/nova_router.hrl").

-export([all/0, init_per_testcase/2, end_per_testcase/2]).
-export([
    watch_dirs_covers_sources_and_views/1,
    fs_backend_matches_fs/1,
    missing_inotifywait_is_reported/1,
    found_watcher_is_not_a_problem/1,
    router_edit_reloads_routes/1,
    prefixed_app_keeps_its_prefix/1,
    other_modules_leave_routes_alone/1,
    nova_apps_options_survive_a_reload/1,
    nested_nova_apps_options_survive_a_reload/1,
    recompile_finds_the_app_include_dir/1,
    recompile_uses_project_erl_opts/1,
    module_recompiles_without_warnings/1,
    template_recompiles_without_warnings/1,
    broken_template_is_reported/1
]).

-define(APP, rebar3_nova).
-define(ROUTER, rebar3_nova_test_router).
-define(BOOT, rebar3_nova_serve_boot).
-define(PARENT, rebar3_nova_serve_parent).

all() ->
    [
        watch_dirs_covers_sources_and_views,
        fs_backend_matches_fs,
        missing_inotifywait_is_reported,
        found_watcher_is_not_a_problem,
        router_edit_reloads_routes,
        prefixed_app_keeps_its_prefix,
        other_modules_leave_routes_alone,
        nova_apps_options_survive_a_reload,
        nested_nova_apps_options_survive_a_reload,
        recompile_finds_the_app_include_dir,
        recompile_uses_project_erl_opts,
        module_recompiles_without_warnings,
        template_recompiles_without_warnings,
        broken_template_is_reported
    ].

init_per_testcase(_Case, Config) ->
    _ = application:load(nova),
    _ = application:load(?APP),
    application:set_env(nova, dispatch_backend, persistent_term),
    application:set_env(?APP, router_module, ?ROUTER),
    Config.

end_per_testcase(_Case, _Config) ->
    application:unset_env(?APP, router_module),
    application:unset_env(nova, bootstrap_application),
    application:unset_env(?BOOT, nova_apps),
    application:unset_env(?PARENT, nova_apps),
    _ = persistent_term:erase(nova_dispatch),
    _ = persistent_term:erase(nova_apps),
    ok.

watch_dirs_covers_sources_and_views(_Config) ->
    ?assertEqual(
        [
            "/app/src",
            "/app/src/views",
            "/app/src/controllers",
            "/app/priv",
            "/app/c_src"
        ],
        rebar3_nova_serve:watch_dirs("/app")
    ),
    ok.

fs_backend_matches_fs(_Config) ->
    ?assertEqual(inotifywait, rebar3_nova_serve:fs_backend({unix, linux})),
    ?assertEqual(fsevents, rebar3_nova_serve:fs_backend({unix, darwin})),
    ?assertEqual(kqueue, rebar3_nova_serve:fs_backend({unix, netbsd})),
    ?assertEqual(inotifywait_win32, rebar3_nova_serve:fs_backend({win32, nt})),
    ?assertEqual(undefined, rebar3_nova_serve:fs_backend({unix, sunos})).

missing_inotifywait_is_reported(_Config) ->
    "rebar3 nova serve needs inotifywait" ++ Hint =
        rebar3_nova_serve:watcher_problem({unix, linux}, false),
    ?assertNotEqual(nomatch, string:find(Hint, "inotify-tools")),
    ?assert(is_list(rebar3_nova_serve:watcher_problem({unix, sunos}, unsupported))).

found_watcher_is_not_a_problem(_Config) ->
    ?assertEqual(none, rebar3_nova_serve:watcher_problem({unix, linux}, true)).

router_edit_reloads_routes(_Config) ->
    ?ROUTER:set_routes([#{routes => [{"/old", fun test_controller:old/1, #{methods => [get]}}]}]),
    _ = nova_router:compile([?APP]),
    ?assertMatch({ok, _, _}, nova_router:lookup_url('_', ~"/old", ~"GET")),

    ?ROUTER:set_routes([#{routes => [{"/new", fun test_controller:new/1, #{methods => [get]}}]}]),
    ?assertEqual([?APP], rebar3_nova_serve:reload_routes(?ROUTER)),

    ?assertMatch({ok, _, _}, nova_router:lookup_url('_', ~"/new", ~"GET")),
    ?assertMatch({error, _}, nova_router:lookup_url('_', ~"/old", ~"GET")).

prefixed_app_keeps_its_prefix(_Config) ->
    ?ROUTER:set_routes([#{routes => [{"/a", fun test_controller:a/1, #{methods => [get]}}]}]),
    _ = nova_router:compile([{?APP, #{prefix => "/v1"}}]),
    ?ROUTER:set_routes([#{routes => [{"/b", fun test_controller:b/1, #{methods => [get]}}]}]),
    ?assertEqual([?APP], rebar3_nova_serve:reload_routes(?ROUTER)),
    ?assertMatch({ok, _, _}, nova_router:lookup_url('_', ~"/v1/b", ~"GET")),
    ?assertMatch({error, _}, nova_router:lookup_url('_', ~"/v1/a", ~"GET")).

other_modules_leave_routes_alone(_Config) ->
    ?ROUTER:set_routes([#{routes => [{"/old", fun test_controller:old/1, #{methods => [get]}}]}]),
    _ = nova_router:compile([?APP]),
    ?ROUTER:set_routes([]),
    ?assertEqual([], rebar3_nova_serve:reload_routes(test_controller)),
    ?assertMatch({ok, _, _}, nova_router:lookup_url('_', ~"/old", ~"GET")).

%% A sub-app's security and plugins come from its nova_apps entry, not its
%% router; reloading with the prefix alone dropped them.
nova_apps_options_survive_a_reload(_Config) ->
    application:set_env(nova, bootstrap_application, ?BOOT),
    application:set_env(?BOOT, nova_apps, [{?APP, sub_app_options()}]),
    assert_reload_keeps(sub_app_options()).

nested_nova_apps_options_survive_a_reload(_Config) ->
    application:set_env(nova, bootstrap_application, ?BOOT),
    application:set_env(?BOOT, nova_apps, [?PARENT]),
    application:set_env(?PARENT, nova_apps, [{?APP, sub_app_options()}]),
    assert_reload_keeps(sub_app_options()).

sub_app_options() ->
    #{
        prefix => "/admin",
        secure => fun test_security:deny/1,
        plugin_strategy => {override, [{pre_request, nova_request_plugin, #{}}]}
    }.

assert_reload_keeps(Options) ->
    ?ROUTER:set_routes([#{routes => [{"/a", fun test_controller:a/1, #{methods => [get]}}]}]),
    _ = nova_router:compile([{?APP, Options}]),
    ?ROUTER:set_routes([#{routes => [{"/b", fun test_controller:b/1, #{methods => [get]}}]}]),
    ?assertEqual([?APP], rebar3_nova_serve:reload_routes(?ROUTER)),
    {ok, _, #nova_handler_value{secure = Secure, plugins = Plugins}} =
        nova_router:lookup_url('_', ~"/admin/b", ~"GET"),
    ?assertEqual(fun test_security:deny/1, Secure),
    ?assert(lists:member({fun nova_request_plugin:pre_request/4, #{}}, callbacks(Plugins))).

%% Nova 0.18 keeps pre_request/4 in the pre_request phase, a later one in a
%% phase behind the security callback.
callbacks(Plugins) ->
    [Callback || {_Phase, Callbacks} <- Plugins, is_list(Callbacks), Callback <- Callbacks].

recompile_finds_the_app_include_dir(Config) ->
    AppDir = app_dir(Config, "inc_app"),
    ok = file:write_file(
        filename:join([AppDir, "include", "serve_inc.hrl"]), ~"-define(ANSWER, 42).\n"
    ),
    File = write_module(AppDir, serve_inc_mod, [
        ~"-include(\"serve_inc.hrl\").\n",
        ~"-export([answer/0]).\n",
        ~"answer() -> ?ANSWER.\n"
    ]),
    rebar3_nova_serve:compile_file(~".erl", File, project_state(AppDir, [])),
    ?assertEqual(42, serve_inc_mod:answer()).

recompile_uses_project_erl_opts(Config) ->
    AppDir = app_dir(Config, "opts_app"),
    File = write_module(AppDir, serve_opts_mod, [
        ~"-export([flag/0]).\n",
        ~"-ifdef(SERVE_FLAG).\nflag() -> on.\n-else.\nflag() -> off.\n-endif.\n"
    ]),
    rebar3_nova_serve:compile_file(~".erl", File, project_state(AppDir, [{d, 'SERVE_FLAG'}])),
    ?assertEqual(on, serve_opts_mod:flag()).

module_recompiles_without_warnings(Config) ->
    AppDir = app_dir(Config, "clean_app"),
    File = write_module(AppDir, serve_clean_mod, [~"-export([ok/0]).\n", ~"ok() -> ok.\n"]),
    ok = ct:capture_start(),
    _ = rebar3_nova_serve:compile_file(~".erl", File, project_state(AppDir, [])),
    ok = ct:capture_stop(),
    ?assertEqual(nomatch, string:find(lists:flatten(ct:capture_get()), "warnings")),
    ?assertEqual(ok, serve_clean_mod:ok()).

template_recompiles_without_warnings(Config) ->
    AppDir = app_dir(Config, "dtl_app"),
    File = filename:join([AppDir, "src", "serve_view.dtl"]),
    ok = file:write_file(File, ~"Hello {{ name }}"),
    ok = ct:capture_start(),
    ok = rebar3_nova_serve:compile_file(~".dtl", File, project_state(AppDir, [])),
    ok = ct:capture_stop(),
    Output = lists:flatten(ct:capture_get()),
    ?assertEqual(nomatch, string:find(Output, "warnings")),
    {ok, Rendered} = serve_view_dtl:render([{name, "Nova"}]),
    ?assertEqual(~"Hello Nova", iolist_to_binary(Rendered)).

broken_template_is_reported(Config) ->
    AppDir = app_dir(Config, "broken_dtl_app"),
    File = filename:join([AppDir, "src", "serve_broken.dtl"]),
    ok = file:write_file(File, ~"{% if %}"),
    ?assertEqual(error, rebar3_nova_serve:compile_file(~".dtl", File, project_state(AppDir, []))).

app_dir(Config, Name) ->
    AppDir = filename:join(?config(priv_dir, Config), Name),
    ok = filelib:ensure_path(filename:join(AppDir, "include")),
    ok = filelib:ensure_path(filename:join(AppDir, "src")),
    AppDir.

write_module(AppDir, Mod, Body) ->
    File = filename:join([AppDir, "src", atom_to_list(Mod) ++ ".erl"]),
    ok = file:write_file(File, [~"-module(", atom_to_binary(Mod), ~").\n" | Body]),
    File.

project_state(AppDir, ErlOpts) ->
    {ok, App} = rebar_app_info:new(serve_app, "0.1.0", AppDir),
    rebar_state:project_apps(rebar_state:new([{erl_opts, ErlOpts}]), [App]).
