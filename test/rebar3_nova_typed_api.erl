-module(rebar3_nova_typed_api).

-export_type([
    every/0,
    user/0,
    'x y'/0,
    x_y/0,
    nick/0,
    maybe_enum/0,
    mixed/0,
    mixed_or_none/0,
    only_none/0,
    labels/0,
    keyed/0
]).

-record(user, {name :: binary(), email :: binary() | undefined}).

-type role() :: admin | member.

-spectra(#{
    type_parameters => #{min_length => 2, max_length => 8, pattern => <<"^[a-z]+$">>},
    examples => [<<"abc">>],
    deprecated => true
}).
-type nick() :: binary().

-spectra(#{title => <<"Every">>, description => <<"All constructs">>}).
-type every() :: #{
    int := integer(),
    bin := binary(),
    nick := nick(),
    nonempty := nonempty_binary(),
    pos := pos_integer(),
    non_neg := non_neg_integer(),
    neg := neg_integer(),
    range := 1..10,
    float := float(),
    number := number(),
    bool := boolean(),
    atom := atom(),
    role := role(),
    one := admin,
    five := 5,
    list := [integer()],
    nonempty_list := nonempty_list(binary()),
    optional => binary(),
    nullable_bin := binary() | undefined,
    maybe_enum := maybe_enum(),
    mixed := mixed(),
    mixed_or_none := mixed_or_none(),
    maybe_items := [integer() | undefined],
    any := term(),
    labels := labels(),
    keyed := keyed(),
    user := user()
}.
-type user() :: #user{}.
-type maybe_enum() :: role() | undefined.
-type mixed() :: integer() | binary().
-type mixed_or_none() :: integer() | binary() | undefined.
-type only_none() :: undefined.
-type labels() :: #{binary() => integer()}.
-type keyed() :: #{role() => integer()}.
-type 'x y'() :: integer().
-type x_y() :: binary().
