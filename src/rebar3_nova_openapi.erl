-module(rebar3_nova_openapi).
-moduledoc """
`rebar3 nova openapi`: writes an OpenAPI 3.0.3 JSON spec of the project's
controller routes. Each operation gets an `operationId` of
`module.function`, path parameters, and default responses. A route whose
`json_schema` option names a schema under `priv/schemas` gets a request
body that refers to it, and every JSON schema under `priv/schemas`
becomes a component. Static files, error pages, inline funs and cowboy
handlers are left out.

Options:

- `--output`, `-o`: the file to write. Defaults to
  `priv/assets/openapi.json`, which apps made with `rebar3 nova new` serve
  publicly under `/assets`.
- `--title`, `-t`: the API title, the application name by default.
- `--api-version`, `-v`: the API version, `0.1.0` by default.
- `--prefix`, `-p`: only document paths under this prefix, such as `/api`.
  Every controller route by default.
""".

-export([init/1, do/1, format_error/1]).

%% Exported for rebar3_nova_dispatch_SUITE.
-export([
    collect_routes/1, collect_routes/2,
    build_spec/4,
    build_spec/5,
    typed_schemas/2,
    has_typed_routes/1,
    merge_schemas/2,
    component_schema/1,
    component_names/1,
    load_schemas/1,
    default_output/1
]).

-include("nova_router.hrl").
-include_lib("kernel/include/file.hrl").

-define(PROVIDER, openapi).
-define(DEPS, [{default, compile}]).

%% ===================================================================
%% Public API
%% ===================================================================
-doc "Register the `rebar3 nova openapi` provider with rebar3.".
-spec init(rebar_state:t()) -> {ok, rebar_state:t()}.
init(State) ->
    Provider = providers:create([
        {name, ?PROVIDER},
        {module, ?MODULE},
        {namespace, nova},
        {bare, true},
        {deps, ?DEPS},
        {example, "rebar3 nova openapi --prefix /api"},
        {opts, [
            {output, $o, "output", string,
                "Output file path (default: priv/assets/openapi.json, which rebar3 nova new apps serve under /assets)"},
            {title, $t, "title", string, "API title (default: app name)"},
            {api_version, $v, "api-version", {string, "0.1.0"}, "API version"},
            {prefix, $p, "prefix", string,
                "Only document paths under this prefix, e.g. /api (default: every controller route)"},
            {openapi, undefined, "openapi", {string, "3.0"},
                "OpenAPI version: 3.0 (writes 3.0.3) or 3.1 (writes 3.1.0)"},
            {compare, $c, "compare", string,
                "Print the differences between a schema file and the schema of a type, "
                "e.g. --compare schemas/user.json user_api:new_user; writes no spec"},
            {compare_type, undefined, undefined, string, "module:type for --compare"}
        ]},
        {short_desc, "Generate OpenAPI 3.0.3 or 3.1.0 spec from routes"},
        {desc,
            "Generates an OpenAPI JSON specification (3.0.3 by default, 3.1.0 with --openapi 3.1) "
            "from the compiled Nova routes. Request bodies come from json_schema files and from "
            "json_type types, derived with spectra. Static files, error pages and inline funs are "
            "left out."}
    ]),
    {ok, rebar_state:add_provider(State, Provider)}.

-doc "Run `rebar3 nova openapi`.".
-spec do(rebar_state:t()) -> {ok, rebar_state:t()} | {error, string()}.
do(State) ->
    [Hd | _] = rebar_state:project_apps(State),
    AppName = erlang:binary_to_atom(rebar_app_info:name(Hd)),
    AppDir = rebar3_nova_utils:get_app_dir(State),

    {Args, _} = rebar_state:command_parsed_args(State),
    Output =
        case proplists:get_value(output, Args) of
            undefined -> default_output(AppDir);
            O -> O
        end,
    Title =
        case proplists:get_value(title, Args) of
            undefined -> erlang:atom_to_list(AppName);
            T -> T
        end,
    ApiVersion = proplists:get_value(api_version, Args, "0.1.0"),
    Prefix = proplists:get_value(prefix, Args, ""),
    Version = version(proplists:get_value(openapi, Args, "3.0")),
    case proplists:get_value(compare, Args) of
        undefined ->
            generate(State, AppName, AppDir, {Output, Title, ApiVersion, Prefix, Version});
        File ->
            compare(State, AppDir, File, proplists:get_value(compare_type, Args), Version)
    end.

generate(State, AppName, AppDir, {Output, Title, ApiVersion, Prefix, Version}) ->
    Dispatch = rebar3_nova_utils:compile_routes(State, AppName),
    ok = rebar3_nova_dispatch:warn_unknown(Dispatch),
    Routes = collect_routes(Dispatch, rebar3_nova_utils:to_binary(Prefix)),

    Schemas = schemas(load_schemas(AppDir), Routes, Version),

    Spec = build_spec(Title, ApiVersion, Routes, Schemas, Version),

    ok = filelib:ensure_dir(Output),
    ok = file:write_file(Output, [json:format(Spec), $\n]),
    rebar_api:info("OpenAPI spec written to ~s", [Output]),
    {ok, State}.

version("3.0") -> '3.0';
version("3.1") -> '3.1';
version(Other) -> rebar_api:abort("--openapi must be 3.0 or 3.1, not ~ts", [Other]).

schemas(Files, Routes, Version) ->
    Merged =
        case typed_schemas(Routes, Version) of
            {ok, Typed} -> merge_schemas(Files, Typed);
            Error -> Error
        end,
    case Merged of
        {ok, Schemas} ->
            Schemas;
        {error, {both_keys, Path}} ->
            rebar_api:abort("Route ~ts sets both json_schema and json_type; keep one", [Path]);
        {error, {collision, Name}} ->
            rebar_api:abort(
                "Two schemas map to the component name ~ts; rename the file or the type", [Name]
            );
        {error, {unusable, Module, Type, Reason}} ->
            rebar_api:abort("spectra could not derive a schema for json_type {~p, ~p}: ~p", [
                Module, Type, Reason
            ])
    end.

-doc """
Component schemas for the routes' `json_type => {Module, Type}`, derived with
spectra, named `Module.Type`. A route with both `json_schema` and
`json_type`, two types with one name, or a type spectra cannot read is an
error.
""".
-spec typed_schemas([tuple()], rebar3_nova_schema:version()) ->
    {ok, #{binary() => json:decode_value()}}
    | {error,
        {both_keys, term()}
        | {collision, binary()}
        | {unusable, module(), term(), term()}}.
typed_schemas(Routes, Version) ->
    Types = lists:usort([Type || {_Path, _M, _Mod, _F, #{json_type := Type}} <- Routes]),
    case [P || {P, _M, _Mod, _F, #{json_type := _, json_schema := _}} <- Routes] of
        [Path | _] -> {error, {both_keys, Path}};
        [] -> derive(Types, Version, #{})
    end.

derive([], _Version, Acc) ->
    {ok, Acc};
derive([{Module, Type} | Rest], Version, Acc) when is_atom(Module) ->
    Name = rebar3_nova_schema:name(Module, Type),
    try rebar3_nova_schema:typed(Module, Type, Version) of
        Schema ->
            case Acc of
                #{Name := Other} when Other =/= Schema -> {error, {collision, Name}};
                _ -> derive(Rest, Version, Acc#{Name => Schema})
            end
    catch
        Class:Reason ->
            {error, {unusable, Module, Type, {Class, Reason}}}
    end;
derive([Other | _], _Version, _Acc) ->
    {error, {unusable, undefined, Other, not_module_and_type}}.

-doc "Whether a controller route in the table has a `json_type`.".
-spec has_typed_routes(nova_routing_trie:trie()) -> boolean().
has_typed_routes(Dispatch) ->
    lists:any(
        fun
            ({_Path, _M, _Mod, _F, #{json_type := _}}) -> true;
            (_) -> false
        end,
        collect_routes(Dispatch)
    ).

-doc "File and typed component schemas together; a name in both is an error.".
-spec merge_schemas(#{binary() => term()}, #{binary() => term()}) ->
    {ok, #{binary() => term()}} | {error, {collision, binary()}}.
merge_schemas(Files, Typed) ->
    case [Name || Name <- maps:keys(Typed), maps:is_key(Name, Files)] of
        [] -> {ok, maps:merge(Files, Typed)};
        [Name | _] -> {error, {collision, Name}}
    end.

compare(_State, _AppDir, _File, undefined, _Version) ->
    rebar_api:abort("--compare needs a type: --compare schemas/x.json module:type", []);
compare(State, AppDir, File, TypeArg, Version) ->
    rebar_paths:set_paths([deps, plugins], State),
    {Module, Type} = parse_type(TypeArg),
    Path = compare_path(AppDir, File),
    FileSchema =
        case load_schema(filename:dirname(Path), filename:basename(Path)) of
            {ok, S} -> dialect(S, Version);
            error -> rebar_api:abort("Could not read the schema file ~ts", [Path])
        end,
    TypeSchema = dialect(rebar3_nova_schema:typed(Module, Type, '3.1'), Version),
    rebar_api:info("Comparing ~ts with ~p:~p (OpenAPI ~s)", [Path, Module, Type, Version]),
    case rebar3_nova_schema:diff(FileSchema, TypeSchema) of
        [] -> rebar_api:info("The schemas match", []);
        Changes -> [io:format("  ~ts~n", [change(C)]) || C <- Changes]
    end,
    {ok, State}.

dialect(Schema, '3.0') -> rebar3_nova_schema:to_30(component_schema(Schema));
dialect(Schema, '3.1') -> component_schema(Schema).

parse_type(Arg) ->
    case string:split(Arg, ":") of
        [Mod, Type] when Mod =/= "", Type =/= "" -> {list_to_atom(Mod), list_to_atom(Type)};
        _ -> rebar_api:abort("Expected module:type, got ~ts", [Arg])
    end.

compare_path(AppDir, File) ->
    case filelib:is_regular(File) of
        true -> File;
        false -> filename:join([AppDir, "priv", File])
    end.

change({changed, Ptr, File, Type}) ->
    io_lib:format("~ts: file ~ts, type ~ts", [ptr(Ptr), json:encode(File), json:encode(Type)]);
change({only_file, Ptr, File}) ->
    io_lib:format("~ts: only in file: ~ts", [ptr(Ptr), json:encode(File)]);
change({only_type, Ptr, Type}) ->
    io_lib:format("~ts: only in type: ~ts", [ptr(Ptr), json:encode(Type)]).

ptr(~"") -> ~"/";
ptr(Ptr) -> Ptr.

-doc "Format an error reason returned by the provider with `~p`.".
-spec format_error(any()) -> iolist().
format_error(Reason) ->
    io_lib:format("~p", [Reason]).

-doc """
Where the spec goes without `--output`: `priv/assets`, which apps made
with `rebar3 nova new` serve under `/assets`. Pass `--output` to keep it
private.
""".
-spec default_output(file:filename_all()) -> file:filename_all().
default_output(AppDir) ->
    filename:join([AppDir, "priv", "assets", "openapi.json"]).

%% ===================================================================
%% Route collection
%% ===================================================================
-doc "As `collect_routes/2` with no prefix: every controller route.".
-spec collect_routes(nova_routing_trie:trie()) -> [{binary(), binary(), module(), atom(), term()}].
collect_routes(Dispatch) ->
    collect_routes(Dispatch, ~"").

-doc """
The controller routes of a compiled dispatch table whose path is `Prefix`
or lies under it, as `{Path, Method, Module, Function, ExtraState}`, with
the path in OpenAPI style and the method lowercase. A route for any method
is expanded into GET, POST, PUT, DELETE and PATCH. An empty prefix keeps
every route; a trailing `/` on the prefix is ignored.
""".
-spec collect_routes(nova_routing_trie:trie(), binary()) ->
    [{binary(), binary(), module(), atom(), term()}].
collect_routes(Dispatch, Prefix) ->
    [
        Route
     || Route = {Path, _M, _Mod, _F, _E} <- lists:flatmap(
            fun classify_route/1, rebar3_nova_dispatch:routes(Dispatch)
        ),
        under_prefix(Path, Prefix)
    ].

under_prefix(_Path, ~"") ->
    true;
under_prefix(Path, Prefix) ->
    Trimmed = string:trim(Prefix, trailing, "/"),
    Path =:= Trimmed orelse string:prefix(Path, <<Trimmed/binary, "/">>) =/= nomatch.

classify_route({Path, Method, #nova_handler_value{extra_state = Extra} = Value}) ->
    case rebar3_nova_dispatch:handler(Value) of
        {controller, Module, Function} ->
            expand_methods(
                Method, rebar3_nova_dispatch:openapi_path(Path), Module, Function, Extra
            );
        _StaticErrorPageOrInlineFun ->
            []
    end;
classify_route({_Path, _Method, _CowboyHandler}) ->
    [].

expand_methods('_', Path, Module, Function, Extra) ->
    Methods = [~"get", ~"post", ~"put", ~"delete", ~"patch"],
    [{Path, M, Module, Function, Extra} || M <- Methods];
expand_methods(Method, Path, Module, Function, Extra) ->
    [{Path, rebar3_nova_dispatch:method_to_binary(Method), Module, Function, Extra}].

%% ===================================================================
%% Schema loading
%% ===================================================================
-doc """
The JSON schemas under `AppDir/priv/schemas`, keyed by component name (see
`component_names/1`), each made fit for `components/schemas` and with its
`$ref`s pointed at components. Symlinks are skipped with a warning, and a
file that is not a JSON object is skipped with a warning. Aborts when two
files map to the same component name.
""".
-spec load_schemas(file:filename_all()) -> #{binary() => json:decode_value()}.
load_schemas(AppDir) ->
    SchemaDir = filename:join([AppDir, "priv", "schemas"]),
    Files = schema_files(rebar3_nova_utils:to_list(SchemaDir)),
    case component_names(Files) of
        {ok, Named} ->
            Loaded = [
                {Name, File, Schema}
             || {Name, File} <- Named, {ok, Schema} <- [load_schema(SchemaDir, File)]
            ],
            Names = #{File => Name || {Name, File, _} <- Loaded},
            #{Name => component_refs(Schema, File, Names) || {Name, File, Schema} <- Loaded};
        {error, {collision, Name, Paths}} ->
            rebar_api:abort("Schemas ~p all map to the component name ~ts; rename one", [
                Paths, Name
            ])
    end.

-doc """
Component names for schema files, given relative to `priv/schemas` as
nova_json_schemas keys them: `v1/user.json` becomes `v1.user`. Characters
an OpenAPI component name cannot hold become `_`; two files that end up
with the same name are an error rather than one silently replacing the
other.
""".
-spec component_names([file:filename()]) ->
    {ok, [{binary(), file:filename()}]} | {error, {collision, binary(), [file:filename()]}}.
component_names(Files) ->
    Named = lists:sort([{component_name(File), File} || File <- Files]),
    case [Name || {Name, _} <- Named] -- lists:usort([Name || {Name, _} <- Named]) of
        [] ->
            {ok, Named};
        [Name | _] ->
            {error, {collision, Name, [File || {N, File} <- Named, N =:= Name]}}
    end.

-spec component_name(file:filename()) -> binary().
component_name(RelPath) ->
    Segments = string:lexemes(filename:rootname(RelPath, ".json"), "/"),
    Joined = rebar3_nova_utils:to_binary(lists:join(".", Segments)),
    re:replace(Joined, "[^A-Za-z0-9._-]", "_", [global, unicode, {return, binary}]).

load_schema(SchemaDir, File) ->
    case file:read_file(filename:join(SchemaDir, File)) of
        {ok, Bin} ->
            try json:decode(Bin) of
                Decoded when is_map(Decoded) ->
                    {ok, component_schema(Decoded)};
                _ ->
                    rebar_api:warn("Schema is not a JSON object: ~s", [File]),
                    error
            catch
                error:_ ->
                    rebar_api:warn("Failed to parse schema: ~s", [File]),
                    error
            end;
        {error, _} ->
            error
    end.

%% Symlinks below priv/schemas are never followed: the spec may be
%% published, and a link could pull in any file on the machine.
schema_files(SchemaDir) ->
    lists:append([schema_files(SchemaDir, [Name]) || Name <- list_dir(SchemaDir)]).

schema_files(SchemaDir, RelPath) ->
    Path = filename:join([SchemaDir | RelPath]),
    RelName = filename:join(RelPath),
    case file:read_link_info(Path) of
        {ok, #file_info{type = directory}} ->
            lists:append([schema_files(SchemaDir, RelPath ++ [Name]) || Name <- list_dir(Path)]);
        {ok, #file_info{type = regular}} ->
            case filename:extension(RelName) of
                ".json" -> [RelName];
                _ -> []
            end;
        {ok, #file_info{type = symlink}} ->
            rebar_api:warn("Skipping ~ts under priv/schemas: it is a symlink", [RelName]),
            [];
        _ ->
            []
    end.

list_dir(Dir) ->
    case file:list_dir(Dir) of
        {ok, Names} -> Names;
        {error, _} -> []
    end.

-doc """
A JSON Schema made fit for `components/schemas`. An OpenAPI 3.0 Schema
Object has no `$schema` or `$id` keywords, nor the draft-04 `id`.
""".
-spec component_schema(map()) -> map().
component_schema(Schema) ->
    Stripped = maps:without([~"$schema", ~"$id"], Schema),
    case Stripped of
        #{~"id" := Id} when is_binary(Id) -> maps:remove(~"id", Stripped);
        _ -> Stripped
    end.

-doc """
Points a schema's `$ref`s at components. jesse resolves a file ref such as
`address.json` against the file holding it, which means nothing once the
schema sits in `components/schemas`, so each one that names a loaded
schema becomes `#/components/schemas/<name>`. A fragment-only ref
(`#/definitions/x`) is rooted at the schema's own component. Absolute
URIs are left alone. A local path (a `file:` URI or a drive path), or a
file ref that matches no loaded schema, is left alone with a warning, since
the spec may be published.
""".
-spec component_refs(json:decode_value(), file:filename(), #{file:filename() => binary()}) ->
    json:decode_value().
component_refs(Schema, File, Names) when is_map(Schema) ->
    #{Key => component_refs(Key, Value, File, Names) || Key := Value <- Schema};
component_refs(List, File, Names) when is_list(List) ->
    [component_refs(Value, File, Names) || Value <- List];
component_refs(Value, _File, _Names) ->
    Value.

component_refs(~"$ref", Ref, File, Names) when is_binary(Ref) ->
    component_ref(Ref, File, Names);
component_refs(Key, Schemas, File, Names) when
    is_map(Schemas),
    (Key =:= ~"properties" orelse Key =:= ~"patternProperties" orelse
        Key =:= ~"definitions" orelse Key =:= ~"$defs" orelse
        Key =:= ~"dependencies" orelse Key =:= ~"dependentSchemas")
->
    #{Name => component_refs(Schema, File, Names) || Name := Schema <- Schemas};
component_refs(Key, Value, _File, _Names) when
    Key =:= ~"enum"; Key =:= ~"const"; Key =:= ~"default"; Key =:= ~"example"; Key =:= ~"examples"
->
    Value;
component_refs(_Key, Value, File, Names) ->
    component_refs(Value, File, Names).

component_ref(<<"#", Fragment/binary>> = Ref, File, Names) ->
    component_pointer(maps:get(File, Names), Fragment, Ref, File);
component_ref(Ref, File, Names) ->
    case uri_string:parse(Ref) of
        #{scheme := Scheme} when is_binary(Scheme) ->
            case byte_size(Scheme) =:= 1 orelse string:lowercase(Scheme) =:= ~"file" of
                true -> local_path_ref(Ref, File);
                false -> Ref
            end;
        #{host := _} ->
            Ref;
        #{path := Path} = Parsed when Path =/= ~"" ->
            Target = resolve_ref(filename:dirname(File), unicode:characters_to_list(Path)),
            case Names of
                #{Target := Name} ->
                    component_pointer(Name, maps:get(fragment, Parsed, ~""), Ref, File);
                #{} ->
                    unresolved_ref(Ref, File)
            end;
        _ ->
            unresolved_ref(Ref, File)
    end.

component_pointer(Name, Fragment, Ref, File) ->
    case Fragment of
        ~"" -> <<"#/components/schemas/", Name/binary>>;
        <<"/", _/binary>> -> <<"#/components/schemas/", Name/binary, Fragment/binary>>;
        _ -> unresolved_ref(Ref, File)
    end.

%% A `file:` URI or a Windows drive path (`C:/...`, which parses as a
%% one-letter scheme).
local_path_ref(Ref, File) ->
    rebar_api:warn("Schema ~ts: $ref ~ts is a local path; it is kept as written", [File, Ref]),
    Ref.

unresolved_ref(Ref, File) ->
    rebar_api:warn("Schema ~ts: $ref ~ts does not resolve to a schema under priv/schemas", [
        File, Ref
    ]),
    Ref.

resolve_ref(Dir, Path) ->
    normalise_path(filename:split(filename:join(Dir, Path)), []).

normalise_path([], []) -> outside;
normalise_path([], Reversed) -> filename:join(lists:reverse(Reversed));
normalise_path(["." | Rest], Reversed) -> normalise_path(Rest, Reversed);
normalise_path([".." | _], []) -> outside;
normalise_path([".." | Rest], [_ | Reversed]) -> normalise_path(Rest, Reversed);
normalise_path([Segment | Rest], Reversed) -> normalise_path(Rest, [Segment | Reversed]).

%% ===================================================================
%% OpenAPI spec building
%% ===================================================================
-doc """
The OpenAPI 3.0.3 document, as a map ready for `json:format/1`, for routes
from `collect_routes/2` and schemas from `load_schemas/1`. A
`components` section is added only when there are schemas. A handler that
serves several routes gets the method and path appended to its
`operationId` so each stays unique.
""".
-spec build_spec(
    unicode:chardata(), unicode:chardata(), [{binary(), binary(), module(), atom(), term()}], #{
        binary() => json:decode_value()
    }
) ->
    map().
build_spec(Title, Version, Routes, Schemas) ->
    build_spec(Title, Version, Routes, Schemas, '3.0').

build_spec(Title, Version, Routes, Schemas, OpenApi) ->
    Spec = #{
        ~"openapi" => openapi_version(OpenApi),
        ~"info" => #{
            ~"title" => unicode:characters_to_binary(Title),
            ~"version" => unicode:characters_to_binary(Version)
        },
        ~"paths" => build_paths(Routes, Schemas)
    },
    case maps:size(Schemas) of
        0 -> Spec;
        _ -> Spec#{~"components" => #{~"schemas" => Schemas}}
    end.

openapi_version('3.0') -> ~"3.0.3";
openapi_version('3.1') -> ~"3.1.0".

build_paths(Routes, Schemas) ->
    BaseIds = [operation_id(Module, Function) || {_, _, Module, Function, _} <- Routes],
    Shared = BaseIds -- lists:usort(BaseIds),
    Operations = [
        {Path, Method, operation(Route, unique_id(Route, Shared), Schemas)}
     || {Path, Method, _, _, _} = Route <- Routes
    ],
    Paths = lists:usort([Path || {Path, _, _} <- Operations]),
    #{Path => #{M => Op || {P, M, Op} <- Operations, P =:= Path} || Path <- Paths}.

operation_id(Module, Function) ->
    <<(atom_to_binary(Module))/binary, ".", (atom_to_binary(Function))/binary>>.

%% operationId must be unique, so a handler serving several routes gets the
%% method and path appended.
unique_id({Path, Method, Module, Function, _Extra}, Shared) ->
    Base = operation_id(Module, Function),
    case lists:member(Base, Shared) of
        true -> <<Base/binary, ":", Method/binary, ":", Path/binary>>;
        false -> Base
    end.

operation({Path, Method, _Module, _Function, Extra}, OpId, Schemas) ->
    Params = extract_path_params(Path),
    Body = request_body(Method, schema_ref(Extra, Schemas)),
    Operation0 = #{
        ~"operationId" => OpId,
        ~"responses" => responses(Method, Body =/= none, Params =/= [])
    },
    Operation1 =
        case Params of
            [] -> Operation0;
            _ -> Operation0#{~"parameters" => Params}
        end,
    case Body of
        none -> Operation1;
        _ -> Operation1#{~"requestBody" => Body}
    end.

%% json_schema names the request-body schema, as nova_json_schemas reads it:
%% a path such as "schemas/v1/user.json", relative to priv. A schema that
%% was not loaded gets no $ref, which would dangle.
schema_ref(#{json_schema := SchemaPath}, Schemas) when is_list(SchemaPath); is_binary(SchemaPath) ->
    Name = component_name(schema_relative_path(unicode:characters_to_list(SchemaPath))),
    case maps:is_key(Name, Schemas) of
        true -> {ok, <<"#/components/schemas/", Name/binary>>};
        false -> none
    end;
schema_ref(#{json_type := {Module, Type}}, Schemas) when is_atom(Module) ->
    Name = rebar3_nova_schema:name(Module, Type),
    case maps:is_key(Name, Schemas) of
        true -> {ok, <<"#/components/schemas/", Name/binary>>};
        false -> none
    end;
schema_ref(_Extra, _Schemas) ->
    none.

schema_relative_path("./" ++ Path) -> schema_relative_path(Path);
schema_relative_path("schemas/" ++ Path) -> Path;
schema_relative_path(Path) -> Path.

request_body(Method, {ok, Ref}) when
    Method =:= ~"post"; Method =:= ~"put"; Method =:= ~"patch"
->
    #{
        ~"required" => true,
        ~"content" => #{~"application/json" => #{~"schema" => #{~"$ref" => Ref}}}
    };
request_body(_Method, _SchemaRef) ->
    none.

responses(Method, HasBody, HasParams) ->
    Success = success_response(Method),
    WithBody =
        case HasBody of
            true -> Success#{~"400" => #{~"description" => ~"Invalid request body"}};
            false -> Success
        end,
    case HasParams of
        true -> WithBody#{~"404" => #{~"description" => ~"Not found"}};
        false -> WithBody
    end.

success_response(~"post") -> #{~"201" => #{~"description" => ~"Created"}};
success_response(~"delete") -> #{~"204" => #{~"description" => ~"No content"}};
success_response(_Method) -> #{~"200" => #{~"description" => ~"Successful response"}}.

extract_path_params(Path) ->
    [
        #{
            ~"name" => binary:part(Rest, 0, byte_size(Rest) - 1),
            ~"in" => ~"path",
            ~"required" => true,
            ~"schema" => #{~"type" => ~"string"}
        }
     || <<"{", Rest/binary>> <- binary:split(Path, ~"/", [global])
    ].
