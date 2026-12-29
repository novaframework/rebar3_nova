-module(rebar3_nova_schema).
-moduledoc """
Schemas derived from Erlang types with spectra, for `rebar3 nova openapi`.

spectra writes JSON Schema 2020-12, which is what OpenAPI 3.1 uses. OpenAPI
3.0 has its own dialect, so `to_30/1` rewrites a 2020-12 schema into it.
""".

-export([typed/3, to_30/1, diff/2, name/2]).

-doc "The OpenAPI version a schema is written for.".
-type version() :: '3.0' | '3.1'.
-doc "One difference `diff/2` found between a schema file and a type, at a JSON pointer.".
-type change() ::
    {changed, binary(), json:decode_value(), json:decode_value()}
    | {only_file, binary(), json:decode_value()}
    | {only_type, binary(), json:decode_value()}.

-export_type([version/0, change/0]).

-doc """
The schema of `Type` in `Module`, as spectra derives it, in the dialect of
OpenAPI `Version`. With `'3.1'` the 2020-12 schema is returned as spectra
wrote it. Raises when spectra cannot read the type.
""".
-spec typed(module(), term(), version()) -> json:decode_value().
typed(Module, Type, Version) ->
    Schema = json:decode(iolist_to_binary(spectra:schema(json_schema, Module, ref(Type)))),
    case Version of
        '3.1' -> Schema;
        '3.0' -> to_30(Schema)
    end.

-spec ref(term()) -> atom() | spectra:sp_type_reference().
ref({type, Name, Arity} = Ref) when is_atom(Name), is_integer(Arity) -> Ref;
ref({record, Name} = Ref) when is_atom(Name) -> Ref;
ref(Name) when is_atom(Name) -> Name.

-doc """
The component name of a `json_type`: `Module.Type`, with characters a
component name cannot hold replaced by `_`. `{type, Name, Arity}` and
`{record, Name}` name the component by `Name`, with `_Arity` added when the
arity is not 0.
""".
-spec name(module(), term()) -> binary().
name(Module, Type) ->
    Raw = <<(atom_to_binary(Module))/binary, ".", (type_name(Type))/binary>>,
    re:replace(Raw, "[^A-Za-z0-9._-]", "_", [global, unicode, {return, binary}]).

type_name({type, Name, 0}) when is_atom(Name) -> atom_to_binary(Name);
type_name({type, Name, Arity}) when is_atom(Name), is_integer(Arity) ->
    <<(atom_to_binary(Name))/binary, "_", (integer_to_binary(Arity))/binary>>;
type_name({record, Name}) when is_atom(Name) -> atom_to_binary(Name);
type_name(Name) when is_atom(Name) -> atom_to_binary(Name).

-doc """
Rewrites a JSON Schema 2020-12 schema into the OpenAPI 3.0 dialect.

| 2020-12 | OpenAPI 3.0 |
| --- | --- |
| `$schema`, `$id`, `$comment` | dropped |
| `"type": [T, "null"]` | `"type": T, "nullable": true` |
| `"type": [A, B]` | `anyOf` of one schema per type |
| `"type": "null"` | `"nullable": true, "enum": [null]` |
| `anyOf` with a `{"type": "null"}` branch | the other branches made nullable; a single branch is unwrapped |
| `enum` holding `null` | kept, with `"nullable": true` |
| `"const": V` | `"enum": [V]` |
| `"exclusiveMinimum": N` | `"minimum": N, "exclusiveMinimum": true` |
| `"exclusiveMaximum": N` | `"maximum": N, "exclusiveMaximum": true` |
| `"examples": [V, ...]` | `"example": V` |
| `prefixItems` | `items` (`anyOf` of the positions), `maxItems` when `"items": false` |
| `propertyNames` | dropped |

Other keywords are kept as they are.
""".
-spec to_30(json:decode_value()) -> json:decode_value().
to_30(Schema) when is_map(Schema) ->
    Base = maps:without([~"$schema", ~"$id", ~"$comment", ~"propertyNames"], Schema),
    Steps = [
        fun examples/1,
        fun const/1,
        fun exclusive_min/1,
        fun exclusive_max/1,
        fun prefix_items/1,
        fun types/1,
        fun null_enum/1,
        fun null_branches/1
    ],
    run(Steps, maps:map(fun sub/2, Base));
to_30(Other) ->
    Other.

run([], Schema) -> Schema;
run([Step | Rest], Schema) -> run(Rest, Step(Schema)).

sub(~"properties", Props) when is_map(Props) ->
    maps:map(fun(_Name, S) -> to_30(S) end, Props);
sub(Key, S) when
    Key =:= ~"items"; Key =:= ~"additionalProperties"; Key =:= ~"not"
->
    to_30(S);
sub(Key, List) when
    is_list(List),
    Key =:= ~"anyOf" orelse Key =:= ~"oneOf" orelse Key =:= ~"allOf" orelse
        Key =:= ~"prefixItems"
->
    [to_30(S) || S <- List];
sub(_Key, Value) ->
    Value.

examples(#{~"examples" := [First | _]} = S) ->
    (maps:remove(~"examples", S))#{~"example" => First};
examples(#{~"examples" := _} = S) ->
    maps:remove(~"examples", S);
examples(S) ->
    S.

const(#{~"const" := Value} = S) ->
    (maps:remove(~"const", S))#{~"enum" => [Value]};
const(S) ->
    S.

exclusive_min(#{~"exclusiveMinimum" := N} = S) when is_number(N) ->
    case S of
        #{~"minimum" := Min} when Min > N -> maps:remove(~"exclusiveMinimum", S);
        _ -> S#{~"minimum" => N, ~"exclusiveMinimum" => true}
    end;
exclusive_min(S) ->
    S.

exclusive_max(#{~"exclusiveMaximum" := N} = S) when is_number(N) ->
    case S of
        #{~"maximum" := Max} when Max < N -> maps:remove(~"exclusiveMaximum", S);
        _ -> S#{~"maximum" => N, ~"exclusiveMaximum" => true}
    end;
exclusive_max(S) ->
    S.

prefix_items(#{~"prefixItems" := Positions} = S) when is_list(Positions) ->
    Rest = maps:remove(~"prefixItems", S),
    Items =
        case Positions of
            [One] -> One;
            _ -> #{~"anyOf" => Positions}
        end,
    case Rest of
        #{~"items" := false} ->
            Rest#{~"items" => Items, ~"maxItems" => length(Positions)};
        #{~"items" := Extra} when is_map(Extra) ->
            Rest#{~"items" => #{~"anyOf" => Positions ++ [Extra]}};
        _ ->
            Rest#{~"items" => Items}
    end;
prefix_items(S) ->
    S.

types(#{~"type" := Types} = S) when is_list(Types) ->
    Null = lists:member(~"null", Types),
    case Types -- [~"null"] of
        [] ->
            (maps:remove(~"type", S))#{~"nullable" => true, ~"enum" => [null]};
        [Type] ->
            nullable_if(Null, S#{~"type" => Type});
        Many ->
            Branches = [nullable_if(Null, #{~"type" => T}) || T <- Many],
            (maps:remove(~"type", S))#{~"anyOf" => Branches}
    end;
types(#{~"type" := ~"null"} = S) ->
    (maps:remove(~"type", S))#{~"nullable" => true, ~"enum" => [null]};
types(S) ->
    S.

nullable_if(true, S) -> S#{~"nullable" => true};
nullable_if(false, S) -> S.

null_enum(#{~"enum" := Values} = S) when is_list(Values) ->
    nullable_if(lists:member(null, Values), S);
null_enum(S) ->
    S.

null_branches(#{~"anyOf" := Branches} = S) when is_list(Branches) ->
    case lists:partition(fun is_null/1, Branches) of
        {[], _} ->
            S;
        {_, [One]} when map_size(S) =:= 1 ->
            nullable(One);
        {_, Rest} ->
            S#{~"anyOf" => [nullable(B) || B <- Rest]}
    end;
null_branches(S) ->
    S.

is_null(Branch) ->
    Branch =:= #{~"nullable" => true, ~"enum" => [null]}.

nullable(#{~"enum" := Values} = S) when is_list(Values) ->
    S#{~"enum" => Values ++ [null || not lists:member(null, Values)], ~"nullable" => true};
nullable(#{~"anyOf" := Branches} = S) when is_list(Branches), not is_map_key(~"type", S) ->
    S#{~"anyOf" => [nullable(B) || B <- Branches]};
nullable(S) when is_map(S) ->
    S#{~"nullable" => true};
nullable(S) ->
    S.

-doc """
The differences between a schema file and a type-derived schema, both in the
same dialect. Each change names a JSON Pointer into the schemas. `required`
and `enum` are compared as sets.
""".
-spec diff(json:decode_value(), json:decode_value()) -> [change()].
diff(File, Type) ->
    diff([], norm(File), norm(Type)).

diff(Path, A, B) when is_map(A), is_map(B) ->
    Keys = lists:usort(maps:keys(A) ++ maps:keys(B)),
    lists:append([key(Path, K, A, B) || K <- Keys]);
diff(_Path, A, A) ->
    [];
diff(Path, A, B) ->
    [{changed, pointer(Path), A, B}].

key(Path, K, A, B) ->
    case {A, B} of
        {#{K := VA}, #{K := VB}} -> diff(Path ++ [K], VA, VB);
        {#{K := VA}, _} -> [{only_file, pointer(Path ++ [K]), VA}];
        {_, #{K := VB}} -> [{only_type, pointer(Path ++ [K]), VB}]
    end.

norm(S) when is_map(S) ->
    maps:map(
        fun
            (K, V) when is_list(V), K =:= ~"required" orelse K =:= ~"enum" -> lists:sort(V);
            (_K, V) -> norm(V)
        end,
        S
    );
norm(L) when is_list(L) ->
    [norm(V) || V <- L];
norm(V) ->
    V.

pointer(Path) ->
    iolist_to_binary([[$/, escape(P)] || P <- Path]).

escape(P) when is_binary(P) ->
    binary:replace(binary:replace(P, ~"~", ~"~0", [global]), ~"/", ~"~1", [global]);
escape(P) ->
    escape(iolist_to_binary(io_lib:format("~tp", [P]))).
