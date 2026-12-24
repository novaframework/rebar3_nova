-module(rebar3_nova_openapi_typed_SUITE).

-include_lib("common_test/include/ct.hrl").
-include_lib("stdlib/include/assert.hrl").

-export([all/0]).
-export([
    every_spectra_construct_becomes_30/1,
    every_spectra_construct_property/1,
    openapi_31_keeps_the_spectra_schema/1,
    const_becomes_enum/1,
    exclusive_bounds_become_booleans/1,
    type_arrays_become_nullable/1,
    null_branches_become_nullable/1,
    prefix_items_become_items/1,
    keywords_30_lacks_are_dropped/1,
    nested_schemas_are_converted/1,
    component_names/1,
    typed_routes_get_components/1,
    same_type_twice_is_one_component/1,
    typed_name_collision_is_an_error/1,
    file_and_typed_collision_is_an_error/1,
    both_keys_is_an_error/1,
    unusable_type_is_an_error/1,
    typed_request_body_ref/1,
    openapi_version_field/1,
    diff_lists_changes/1,
    diff_of_equal_schemas_is_empty/1,
    release_regenerates_for_typed_routes/1
]).

-define(API, rebar3_nova_typed_api).

all() ->
    [
        every_spectra_construct_becomes_30,
        every_spectra_construct_property,
        openapi_31_keeps_the_spectra_schema,
        const_becomes_enum,
        exclusive_bounds_become_booleans,
        type_arrays_become_nullable,
        null_branches_become_nullable,
        prefix_items_become_items,
        keywords_30_lacks_are_dropped,
        nested_schemas_are_converted,
        component_names,
        typed_routes_get_components,
        same_type_twice_is_one_component,
        typed_name_collision_is_an_error,
        file_and_typed_collision_is_an_error,
        both_keys_is_an_error,
        unusable_type_is_an_error,
        typed_request_body_ref,
        openapi_version_field,
        diff_lists_changes,
        diff_of_equal_schemas_is_empty,
        release_regenerates_for_typed_routes
    ].

every_spectra_construct_becomes_30(_Config) ->
    Types = [every, user, nick, maybe_enum, mixed, mixed_or_none, only_none, labels, keyed],
    [?assertEqual([], not_30(rebar3_nova_schema:typed(?API, T, '3.0'), [T])) || T <- Types],
    ?assertNotEqual([], not_30(rebar3_nova_schema:typed(?API, every, '3.1'), [every])).

every_spectra_construct_property(_Config) ->
    Every = rebar3_nova_schema:typed(?API, every, '3.0'),
    P = props(Every),
    ?assertMatch(#{~"title" := ~"Every", ~"additionalProperties" := false}, Every),
    Expect = #{
        ~"any" => #{},
        ~"five" => #{~"enum" => [5]},
        ~"float" => #{~"type" => ~"number", ~"format" => ~"float"},
        ~"keyed" => #{~"type" => ~"object", ~"additionalProperties" => #{~"type" => ~"integer"}},
        ~"maybe_enum" => #{
            ~"type" => ~"string", ~"enum" => [~"admin", ~"member", null], ~"nullable" => true
        },
        ~"maybe_items" => #{
            ~"type" => ~"array", ~"items" => #{~"type" => ~"integer", ~"nullable" => true}
        },
        ~"mixed" => #{~"anyOf" => [#{~"type" => ~"integer"}, #{~"type" => ~"string"}]},
        ~"mixed_or_none" => #{
            ~"anyOf" => [
                #{~"type" => ~"integer", ~"nullable" => true},
                #{~"type" => ~"string", ~"nullable" => true}
            ]
        },
        ~"neg" => #{~"type" => ~"integer", ~"maximum" => -1},
        ~"nick" => #{
            ~"type" => ~"string",
            ~"minLength" => 2,
            ~"maxLength" => 8,
            ~"pattern" => ~"^[a-z]+$",
            ~"deprecated" => true,
            ~"example" => ~"abc"
        },
        ~"nonempty_list" => #{
            ~"type" => ~"array", ~"items" => #{~"type" => ~"string"}, ~"minItems" => 1
        },
        ~"nullable_bin" => #{~"type" => ~"string", ~"nullable" => true},
        ~"one" => #{~"enum" => [~"admin"]},
        ~"range" => #{~"type" => ~"integer", ~"minimum" => 1, ~"maximum" => 10},
        ~"role" => #{~"type" => ~"string", ~"enum" => [~"admin", ~"member"]},
        ~"user" => #{
            ~"type" => ~"object",
            ~"properties" => #{
                ~"name" => #{~"type" => ~"string"},
                ~"email" => #{~"type" => ~"string", ~"nullable" => true}
            },
            ~"required" => [~"name"]
        }
    },
    [?assertEqual({K, V}, {K, maps:get(K, P)}) || K := V <- Expect],
    ?assertEqual(
        #{~"nullable" => true, ~"enum" => [null]},
        rebar3_nova_schema:typed(?API, only_none, '3.0')
    ).

openapi_31_keeps_the_spectra_schema(_Config) ->
    Spectra = json:decode(iolist_to_binary(spectra:schema(json_schema, ?API, every))),
    ?assertEqual(Spectra, rebar3_nova_schema:typed(?API, every, '3.1')),
    ?assertMatch(#{~"$schema" := _}, Spectra).

const_becomes_enum(_Config) ->
    ?assertEqual(#{~"enum" => [~"x"]}, to_30(#{~"const" => ~"x"})).

exclusive_bounds_become_booleans(_Config) ->
    ?assertEqual(
        #{~"type" => ~"number", ~"minimum" => 0, ~"exclusiveMinimum" => true},
        to_30(#{~"type" => ~"number", ~"exclusiveMinimum" => 0})
    ),
    ?assertEqual(
        #{~"maximum" => 10, ~"exclusiveMaximum" => true},
        to_30(#{~"exclusiveMaximum" => 10})
    ),
    ?assertEqual(#{~"minimum" => 5}, to_30(#{~"minimum" => 5, ~"exclusiveMinimum" => 3})),
    ?assertEqual(
        #{~"minimum" => 3, ~"exclusiveMinimum" => true},
        to_30(#{~"minimum" => 3, ~"exclusiveMinimum" => 3})
    ),
    ?assertEqual(#{~"maximum" => 5}, to_30(#{~"maximum" => 5, ~"exclusiveMaximum" => 7})),
    ?assertEqual(#{~"minimum" => 1}, to_30(#{~"minimum" => 1})).

type_arrays_become_nullable(_Config) ->
    ?assertEqual(
        #{~"type" => ~"string", ~"nullable" => true},
        to_30(#{~"type" => [~"string", ~"null"]})
    ),
    ?assertEqual(#{~"type" => ~"string"}, to_30(#{~"type" => [~"string"]})),
    ?assertEqual(
        #{
            ~"minimum" => 1,
            ~"anyOf" => [
                #{~"type" => ~"integer", ~"nullable" => true},
                #{~"type" => ~"string", ~"nullable" => true}
            ]
        },
        to_30(#{~"type" => [~"integer", ~"string", ~"null"], ~"minimum" => 1})
    ),
    ?assertEqual(#{~"nullable" => true, ~"enum" => [null]}, to_30(#{~"type" => ~"null"})),
    ?assertEqual(#{~"nullable" => true, ~"enum" => [null]}, to_30(#{~"type" => [~"null"]})),
    ?assertEqual(#{~"nullable" => true, ~"enum" => [null]}, to_30(#{~"enum" => [null]})).

null_branches_become_nullable(_Config) ->
    Null = #{~"type" => ~"null"},
    ?assertEqual(
        #{~"type" => ~"string", ~"nullable" => true},
        to_30(#{~"anyOf" => [#{~"type" => ~"string"}, Null]})
    ),
    ?assertEqual(
        #{~"title" => ~"t", ~"anyOf" => [#{~"type" => ~"string", ~"nullable" => true}]},
        to_30(#{~"title" => ~"t", ~"anyOf" => [#{~"type" => ~"string"}, Null]})
    ),
    ?assertEqual(
        #{~"enum" => [1, 2, null], ~"nullable" => true},
        to_30(#{~"anyOf" => [#{~"enum" => [1, 2]}, Null]})
    ),
    ?assertEqual(#{~"nullable" => true}, to_30(#{~"anyOf" => [#{}, Null]})),
    ?assertEqual(
        #{~"anyOf" => [#{~"type" => ~"integer", ~"nullable" => true}]},
        to_30(#{~"anyOf" => [#{~"anyOf" => [#{~"type" => ~"integer"}]}, Null]})
    ).

prefix_items_become_items(_Config) ->
    A = #{~"type" => ~"integer"},
    B = #{~"type" => ~"string"},
    ?assertEqual(
        #{~"type" => ~"array", ~"items" => #{~"anyOf" => [A, B]}, ~"maxItems" => 2},
        to_30(#{~"type" => ~"array", ~"prefixItems" => [A, B], ~"items" => false})
    ),
    ?assertEqual(#{~"items" => A}, to_30(#{~"prefixItems" => [A]})),
    ?assertEqual(
        #{~"items" => #{~"anyOf" => [A, B]}},
        to_30(#{~"prefixItems" => [A], ~"items" => B})
    ).

keywords_30_lacks_are_dropped(_Config) ->
    ?assertEqual(
        #{~"type" => ~"object"},
        to_30(#{
            ~"$schema" => ~"https://json-schema.org/draft/2020-12/schema",
            ~"$id" => ~"x",
            ~"$comment" => ~"c",
            ~"propertyNames" => #{~"pattern" => ~"^a"},
            ~"examples" => [],
            ~"type" => ~"object"
        })
    ),
    ?assertEqual(#{~"example" => 1}, to_30(#{~"examples" => [1, 2]})),
    ?assertEqual(
        #{~"enum" => [#{~"type" => [~"a", ~"null"]}]},
        to_30(#{~"enum" => [#{~"type" => [~"a", ~"null"]}]})
    ).

nested_schemas_are_converted(_Config) ->
    In = #{~"type" => [~"integer", ~"null"]},
    Out = #{~"type" => ~"integer", ~"nullable" => true},
    ?assertEqual(
        #{
            ~"properties" => #{~"a" => Out},
            ~"items" => Out,
            ~"additionalProperties" => Out,
            ~"not" => Out,
            ~"allOf" => [Out],
            ~"oneOf" => [Out]
        },
        to_30(#{
            ~"properties" => #{~"a" => In},
            ~"items" => In,
            ~"additionalProperties" => In,
            ~"not" => In,
            ~"allOf" => [In],
            ~"oneOf" => [In]
        })
    ),
    ?assertEqual(#{~"additionalProperties" => false}, to_30(#{~"additionalProperties" => false})).

component_names(_Config) ->
    ?assertEqual(~"user_api.new_user", rebar3_nova_schema:name(user_api, new_user)),
    ?assertEqual(~"user_api.new_user", rebar3_nova_schema:name(user_api, {type, new_user, 0})),
    ?assertEqual(~"user_api.page_1", rebar3_nova_schema:name(user_api, {type, page, 1})),
    ?assertEqual(~"user_api.user", rebar3_nova_schema:name(user_api, {record, user})),
    ?assertEqual(~"user_api.x_y", rebar3_nova_schema:name(user_api, 'x y')).

typed_routes_get_components(_Config) ->
    Routes = [
        route(~"/users", #{json_type => {?API, user}}),
        route(~"/nick", #{json_type => {?API, nick}}),
        route(~"/plain", undefined)
    ],
    {ok, Schemas} = rebar3_nova_openapi:typed_schemas(Routes, '3.0'),
    ?assertEqual(
        [~"rebar3_nova_typed_api.nick", ~"rebar3_nova_typed_api.user"],
        lists:sort(maps:keys(Schemas))
    ),
    ?assertMatch(
        #{~"type" := ~"object"}, maps:get(~"rebar3_nova_typed_api.user", Schemas)
    ).

same_type_twice_is_one_component(_Config) ->
    Routes = [
        route(~"/a", #{json_type => {?API, user}}),
        route(~"/b", #{json_type => {?API, {type, user, 0}}}),
        route(~"/c", #{json_type => {?API, {record, user}}})
    ],
    {ok, Schemas} = rebar3_nova_openapi:typed_schemas(Routes, '3.0'),
    ?assertEqual([~"rebar3_nova_typed_api.user"], maps:keys(Schemas)).

typed_name_collision_is_an_error(_Config) ->
    Routes = [
        route(~"/a", #{json_type => {?API, 'x y'}}),
        route(~"/b", #{json_type => {?API, x_y}})
    ],
    ?assertEqual(
        {error, {collision, ~"rebar3_nova_typed_api.x_y"}},
        rebar3_nova_openapi:typed_schemas(Routes, '3.0')
    ).

file_and_typed_collision_is_an_error(_Config) ->
    File = #{~"rebar3_nova_typed_api.user" => #{}, ~"tag" => #{}},
    {ok, Typed} = rebar3_nova_openapi:typed_schemas(
        [route(~"/a", #{json_type => {?API, user}})], '3.0'
    ),
    ?assertEqual(
        {error, {collision, ~"rebar3_nova_typed_api.user"}},
        rebar3_nova_openapi:merge_schemas(File, Typed)
    ),
    ?assertMatch(
        {ok, #{~"tag" := _, ~"rebar3_nova_typed_api.user" := _}},
        rebar3_nova_openapi:merge_schemas(#{~"tag" => #{}}, Typed)
    ).

both_keys_is_an_error(_Config) ->
    Routes = [route(~"/a", #{json_type => {?API, user}, json_schema => "schemas/a.json"})],
    ?assertEqual(
        {error, {both_keys, ~"/a"}}, rebar3_nova_openapi:typed_schemas(Routes, '3.0')
    ).

unusable_type_is_an_error(_Config) ->
    ?assertMatch(
        {error, {unusable, ?API, nope, _}},
        rebar3_nova_openapi:typed_schemas([route(~"/a", #{json_type => {?API, nope}})], '3.0')
    ),
    ?assertMatch(
        {error, {unusable, undefined, nope, _}},
        rebar3_nova_openapi:typed_schemas([route(~"/a", #{json_type => nope})], '3.0')
    ).

typed_request_body_ref(_Config) ->
    Routes = [
        route(~"/users", #{json_type => {?API, user}}),
        {~"/users", ~"get", c, f, #{json_type => {?API, user}}}
    ],
    {ok, Schemas} = rebar3_nova_openapi:typed_schemas(Routes, '3.0'),
    Spec = rebar3_nova_openapi:build_spec("t", "1", Routes, Schemas, '3.0'),
    #{~"paths" := #{~"/users" := #{~"post" := Post, ~"get" := Get}}} = Spec,
    ?assertEqual(
        #{
            ~"required" => true,
            ~"content" => #{
                ~"application/json" => #{
                    ~"schema" => #{~"$ref" => ~"#/components/schemas/rebar3_nova_typed_api.user"}
                }
            }
        },
        maps:get(~"requestBody", Post)
    ),
    ?assertNot(maps:is_key(~"requestBody", Get)),
    ?assertMatch(
        #{~"components" := #{~"schemas" := #{~"rebar3_nova_typed_api.user" := _}}}, Spec
    ).

openapi_version_field(_Config) ->
    ?assertMatch(#{~"openapi" := ~"3.0.3"}, rebar3_nova_openapi:build_spec("t", "1", [], #{})),
    ?assertMatch(
        #{~"openapi" := ~"3.1.0"}, rebar3_nova_openapi:build_spec("t", "1", [], #{}, '3.1')
    ).

diff_lists_changes(_Config) ->
    File = #{
        ~"type" => ~"object",
        ~"properties" => #{
            ~"name" => #{~"type" => ~"string"},
            ~"age" => #{~"type" => ~"integer", ~"maximum" => 120},
            ~"a/b" => #{}
        },
        ~"required" => [~"name"]
    },
    Type = #{
        ~"type" => ~"object",
        ~"properties" => #{
            ~"name" => #{~"type" => ~"string"},
            ~"age" => #{~"type" => ~"integer", ~"minimum" => 0}
        },
        ~"required" => [~"age", ~"name"]
    },
    ?assertEqual(
        [
            {only_file, ~"/properties/a~1b", #{}},
            {only_file, ~"/properties/age/maximum", 120},
            {only_type, ~"/properties/age/minimum", 0},
            {changed, ~"/required", [~"name"], [~"age", ~"name"]}
        ],
        rebar3_nova_schema:diff(File, Type)
    ).

diff_of_equal_schemas_is_empty(_Config) ->
    A = #{~"required" => [~"a", ~"b"], ~"enum" => [1, 2]},
    B = #{~"required" => [~"b", ~"a"], ~"enum" => [2, 1]},
    ?assertEqual([], rebar3_nova_schema:diff(A, B)).

release_regenerates_for_typed_routes(Config) ->
    _ = application:load(nova),
    _ = application:load(rebar3_nova),
    application:set_env(rebar3_nova, router_module, rebar3_nova_test_router),
    try
        Bare = filename:join(?config(priv_dir, Config), "bare_app"),
        WithSchemas = filename:join(?config(priv_dir, Config), "schemas_app"),
        ok = filelib:ensure_path(filename:join([WithSchemas, "priv", "schemas"])),
        Typed = dispatch(#{json_type => {?API, user}}),
        Plain = dispatch(#{}),
        ?assert(rebar3_nova_openapi:has_typed_routes(Typed)),
        ?assertNot(rebar3_nova_openapi:has_typed_routes(Plain)),
        ?assert(rebar3_nova_release:needs_spec(Bare, Typed)),
        ?assertNot(rebar3_nova_release:needs_spec(Bare, Plain)),
        ?assertNot(rebar3_nova_release:needs_spec(Bare, none)),
        ?assert(rebar3_nova_release:needs_spec(WithSchemas, Plain)),
        ?assert(rebar3_nova_release:needs_spec(WithSchemas, none))
    after
        application:unset_env(rebar3_nova, router_module)
    end.

dispatch(Extra) ->
    rebar3_nova_test_router:set_routes([
        #{
            prefix => "",
            security => false,
            routes => [
                {"/users", fun test_controller:index/1, #{methods => [post], extra_state => Extra}},
                {"/assets/[...]", "templates"}
            ]
        }
    ]),
    rebar3_nova_utils:compile_app_routes([rebar3_nova]).

to_30(Schema) ->
    rebar3_nova_schema:to_30(Schema).

props(#{~"properties" := P}) when is_map(P) -> P.

route(Path, Extra) ->
    {Path, ~"post", c, f, Extra}.

not_30(Schema, Path) when is_map(Schema) ->
    Bad = [
        {Path, K}
     || K := V <- Schema,
        lists:member(K, [
            ~"$schema", ~"$id", ~"examples", ~"propertyNames", ~"const", ~"prefixItems"
        ]) orelse
            (K =:= ~"type" andalso not is_binary(V)) orelse
            (K =:= ~"type" andalso V =:= ~"null") orelse
            ((K =:= ~"exclusiveMinimum" orelse K =:= ~"exclusiveMaximum") andalso is_number(V))
    ],
    Bad ++ lists:append([nested(K, V, Path) || K := V <- Schema]);
not_30(_Schema, _Path) ->
    [].

nested(~"properties", Props, Path) ->
    lists:append([not_30(S, Path ++ [N]) || N := S <- Props]);
nested(K, List, Path) when
    is_list(List), K =:= ~"anyOf" orelse K =:= ~"oneOf" orelse K =:= ~"allOf"
->
    lists:append([not_30(S, Path ++ [K]) || S <- List]);
nested(K, S, Path) when K =:= ~"items"; K =:= ~"additionalProperties"; K =:= ~"not" ->
    not_30(S, Path ++ [K]);
nested(_K, _V, _Path) ->
    [].
