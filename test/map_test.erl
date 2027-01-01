-module(map_test).

-include_lib("eunit/include/eunit.hrl").

-include("../include/spectra.hrl").
-include("../include/spectra_internal.hrl").

-type atom_map() :: #{a1 := integer(), atom() => atom()}.
-type atom_map2() :: #{a1 => 1, atom() => atom()}.
-type atom_map3() :: #{a1 := kalle, atom() => atom()}.
-type type_shaddow_literal_map() :: #{atom() => atom(), a1 => 1}.
-type mandatory_type_map() :: #{atom() := atom()}.
-type empty_map() :: map().
-type map_with_tuple_value() :: #{atom() => tuple()}.
-type map_with_tuple_key() :: #{tuple() => atom()}.
-type map_with_fun_value() :: #{atom() => fun()}.
-type map_with_fun_key() :: #{fun() => atom()}.
-type map_in_map_value() :: #{hej => #{string() => integer()}}.
-type map_in_map_key() :: #{#{string() => integer()} => integer()}.

-type optional_nullable() :: #{a1 => integer() | undefined}.
-type nullable() :: #{a1 := integer() | undefined}.

-record(only_atom5, {f :: atom5}).
-type strict_empty_map() :: #{}.
-type strict_empty_or_rec() :: #{} | #only_atom5{}.

map1_test() ->
    ?assertEqual({ok, #{<<"a1">> => 1}}, to_json_atom_map(#{a1 => 1})).

map1_bad_test() ->
    ?assertEqual(
        {error, [
            sp_error:append_location(
                sp_error:type_mismatch(#sp_simple_type{type = integer}, hej),
                a1
            )
        ]},
        to_json_atom_map(#{a1 => hej})
    ),
    ?assertMatch(
        {error, [#sp_error{type = type_mismatch}]},
        to_json_atom_map(<<"not_a_map">>)
    ).

map2_test() ->
    ?assertEqual(
        {ok, #{<<"a1">> => 1, other => value2}},
        to_json_atom_map2(#{a1 => 1, other => value2})
    ).

map2_bad_test() ->
    ?assertEqual(
        {error, [
            sp_error:append_location(
                sp_error:type_mismatch(
                    #sp_literal{value = 1, binary_value = <<"1">>}, should_not_work
                ),
                a1
            )
        ]},
        to_json_atom_map2(#{a1 => should_not_work, other => value2})
    ),
    ?assertMatch(
        {error, [
            #sp_error{
                location = [a1],
                type = type_mismatch,
                ctx = #{value := "hej"}
            }
        ]},
        to_json_atom_map2(#{a1 => "hej"})
    ).

map3_test() ->
    ?assertEqual({ok, #{<<"a1">> => <<"kalle">>}}, to_json_atom_map3(#{a1 => kalle})).

map3_bad_test() ->
    ?assertMatch(
        {error, [#sp_error{location = [a1], type = missing_data}]},
        to_json_atom_map3(#{not_a1 => kalle})
    ).

nullable_test() ->
    ?assertEqual(
        {ok, #{a1 => 1}},
        to_json_nullable(<<"{\"a1\":1}">>)
    ),
    ?assertEqual(
        {ok, #{a1 => undefined}},
        to_json_nullable(<<"{\"a1\":null}">>)
    ),
    ?assertEqual(
        {ok, #{a1 => undefined}},
        to_json_nullable(<<"{}">>)
    ).

optional_nullable_test() ->
    ?assertEqual(
        {ok, #{a1 => 1}},
        to_json_optional_nullable(<<"{\"a1\":1}">>)
    ),
    ?assertEqual(
        {ok, #{a1 => undefined}},
        to_json_optional_nullable(<<"{\"a1\":null}">>)
    ),
    ?assertEqual(
        {ok, #{}},
        to_json_optional_nullable(<<"{}">>)
    ).

-spec to_json_optional_nullable(binary()) -> optional_nullable().
to_json_optional_nullable(Binary) ->
    spectra:decode(json, ?MODULE, optional_nullable, Binary).

-spec to_json_nullable(binary()) -> nullable().
to_json_nullable(Binary) ->
    spectra:decode(json, ?MODULE, nullable, Binary).

type_shaddow_literal_map_bad_test() ->
    ?assertEqual(
        {error, [
            sp_error:append_location(
                sp_error:type_mismatch(
                    #sp_literal{value = 1, binary_value = <<"1">>},
                    pelle
                ),
                a1
            )
        ]},
        to_json_type_shaddow_literal_map(#{a1 => pelle, some_atom => some_value})
    ).

type_shaddow_literal_map_ok_test() ->
    ?assertEqual(
        {ok, #{some_atom => some_value, <<"a1">> => 1}},
        to_json_type_shaddow_literal_map(#{a1 => 1, some_atom => some_value})
    ).

mandatory_type_map_test() ->
    ?assertEqual({ok, #{a1 => kalle}}, to_json_mandatory_type_map(#{a1 => kalle})),
    ?assertEqual({ok, #{a1 => undefined}}, to_json_mandatory_type_map(#{a1 => undefined})),
    ?assertEqual(
        {ok, #{undefined => kalle}},
        to_json_mandatory_type_map(#{undefined => kalle})
    ).

mandatory_type_map_bad_test() ->
    ?assertEqual(
        {error, [
            sp_error:append_location(
                sp_error:type_mismatch(#sp_simple_type{type = atom}, 1),
                a1
            )
        ]},
        to_json_mandatory_type_map(#{a1 => 1})
    ),
    ?assertEqual(
        {error, [
            sp_error:not_matched_fields(
                #typed_map_field{
                    kind = exact,
                    key_type = #sp_simple_type{type = atom},
                    val_type = #sp_simple_type{type = atom},
                    missing = []
                },
                #{}
            )
        ]},
        to_json_mandatory_type_map(#{})
    ).

from_json_map1_test() ->
    ?assertEqual({ok, #{a1 => 123}}, from_json_atom_map(#{<<"a1">> => 123})).

from_json_map1_bad_test() ->
    ?assertEqual(
        {error, [
            sp_error:append_location(
                sp_error:type_mismatch(#sp_simple_type{type = integer}, <<"not_an_integer">>),
                a1
            )
        ]},
        from_json_atom_map(#{<<"a1">> => <<"not_an_integer">>})
    ),
    ?assertMatch(
        {error, [#sp_error{type = type_mismatch}]},
        from_json_atom_map(<<"not_a_map">>)
    ).

from_json_map2_test() ->
    ?assertEqual(
        {ok, #{a1 => 1, other => value2}},
        from_json_atom_map2(#{<<"a1">> => 1, <<"other">> => <<"value2">>})
    ).

from_json_map2_bad_test() ->
    ?assertEqual(
        {error, [
            sp_error:append_location(
                sp_error:type_mismatch(#sp_literal{value = 1, binary_value = <<"1">>}, 2),
                a1
            )
        ]},
        from_json_atom_map2(#{<<"a1">> => 2, <<"other">> => <<"value2">>})
    ).

from_json_map3_test() ->
    ?assertEqual({ok, #{a1 => kalle}}, from_json_atom_map3(#{<<"a1">> => <<"kalle">>})).

from_json_map3_bad_test() ->
    ?assertMatch(
        {error, [#sp_error{location = [a1], type = missing_data}]},
        from_json_atom_map3(#{<<"not_a1">> => <<"kalle">>})
    ).

from_json_type_shaddow_literal_map_test() ->
    ?assertEqual(
        {error, [
            sp_error:append_location(
                sp_error:type_mismatch(
                    #sp_literal{value = 1, binary_value = <<"1">>},
                    <<"pelle">>
                ),
                a1
            )
        ]},
        from_json_type_shaddow_literal_map(#{
            <<"a1">> => <<"pelle">>,
            <<"some_atom">> => <<"some_value">>
        })
    ).

from_json_type_shaddow_literal_map_bad_test() ->
    TypeInfo = spectra_abstract_code:types_in_module(?MODULE),
    TypeShadowLiteralMapType = spectra_type_info:get_type(
        TypeInfo, type_shaddow_literal_map, 0
    ),
    ?assertEqual(
        {error, [sp_error:type_mismatch(TypeShadowLiteralMapType, not_a_map)]},
        from_json_type_shaddow_literal_map(not_a_map)
    ).

from_json_mandatory_type_map_test() ->
    ?assertEqual(
        {ok, #{a1 => value}},
        from_json_mandatory_type_map(#{<<"a1">> => <<"value">>})
    ),
    ?assertEqual(
        {ok, #{a1 => undefined}},
        from_json_mandatory_type_map(#{<<"a1">> => <<"undefined">>})
    ),
    ?assertEqual(
        {ok, #{undefined => value}},
        from_json_mandatory_type_map(#{<<"undefined">> => <<"value">>})
    ).

from_json_mandatory_type_map_bad_test() ->
    TypeInfo = spectra_abstract_code:types_in_module(?MODULE),
    MandatoryTypeMapType = spectra_type_info:get_type(TypeInfo, mandatory_type_map, 0),
    ?assertEqual(
        {error, [sp_error:type_mismatch(MandatoryTypeMapType, [])]},
        from_json_mandatory_type_map([])
    ).

empty_map_test() ->
    ?assertEqual({ok, #{}}, to_json_empty_map(#{})),
    ?assertEqual({ok, #{a => 1}}, to_json_empty_map(#{a => 1})),
    ?assertEqual({ok, #{a => 1, b => 2}}, to_json_empty_map(#{a => 1, b => 2})),
    ?assertEqual(
        {ok, #{a => 1, b => {a}}},
        to_json_empty_map(#{a => 1, b => {a}}),
        "All values are passed along when the type is term, even types that can not be converted to json by json.erl"
    ).

empty_map_bad_test() ->
    TypeInfo = spectra_abstract_code:types_in_module(?MODULE),
    EmptyMapType = spectra_type_info:get_type(TypeInfo, empty_map, 0),
    ?assertEqual(
        {error, [sp_error:type_mismatch(EmptyMapType, not_a_map)]},
        to_json_empty_map(not_a_map)
    ),
    ?assertEqual(
        {error, [sp_error:type_mismatch(EmptyMapType, [])]},
        to_json_empty_map([])
    ).

from_json_empty_map_test() ->
    ?assertEqual({ok, #{}}, from_json_empty_map(#{})),
    ?assertEqual({ok, #{<<"a">> => 1}}, from_json_empty_map(#{<<"a">> => 1})),
    ?assertEqual(
        {ok, #{<<"a">> => <<"value">>, <<"b">> => <<"other">>}},
        from_json_empty_map(#{<<"a">> => <<"value">>, <<"b">> => <<"other">>})
    ),
    ?assertEqual(
        {ok, #{<<"k1">> => 1, <<"k2">> => #{1 => 1}}},
        to_json_empty_map(#{<<"k1">> => 1, <<"k2">> => #{1 => 1}})
    ),
    ?assertEqual(
        {ok, #{<<"k1">> => 1, <<"k2">> => <<"value">>}},
        to_json_empty_map(#{<<"k1">> => 1, <<"k2">> => <<"value">>})
    ).

from_json_empty_map_bad_test() ->
    TypeInfo = spectra_abstract_code:types_in_module(?MODULE),
    EmptyMapType = spectra_type_info:get_type(TypeInfo, empty_map, 0),
    ?assertEqual(
        {error, [sp_error:type_mismatch(EmptyMapType, not_a_map)]},
        from_json_empty_map(not_a_map)
    ),
    ?assertEqual(
        {error, [sp_error:type_mismatch(EmptyMapType, [])]},
        from_json_empty_map([])
    ).

strict_empty_map_test() ->
    ?assertEqual({ok, #{}}, to_json_strict_empty_map(#{})),
    ?assertEqual({ok, #{}}, to_json_strict_empty_map(#{a => 1})),
    ?assertEqual({ok, #{}}, to_json_strict_empty_map(#{a => 1, b => 2})),
    ?assertEqual({ok, #{}}, from_json_strict_empty_map(#{})),
    ?assertEqual({ok, #{}}, from_json_strict_empty_map(#{<<"a">> => 1})),
    ?assertEqual({ok, #{}}, from_json_strict_empty_map(#{<<"a">> => 1, <<"b">> => 2})).

strict_empty_map_bad_test() ->
    TypeInfo = spectra_abstract_code:types_in_module(?MODULE),
    StrictType = spectra_type_info:get_type(TypeInfo, strict_empty_map, 0),
    ?assertEqual(
        {error, [sp_error:type_mismatch(StrictType, not_a_map)]},
        to_json_strict_empty_map(not_a_map)
    ),
    ?assertEqual(
        {error, [sp_error:type_mismatch(StrictType, not_a_map)]},
        from_json_strict_empty_map(not_a_map)
    ).

strict_empty_map_in_union_test() ->
    %% Encoding a record works because records are tuples, not maps, so the
    %% #{} arm fails the is_map guard and the record arm is tried next.
    Rec = #only_atom5{f = atom5},
    ?assertMatch({ok, #{<<"f">> := <<"atom5">>}}, to_json_strict_empty_or_rec(Rec)),
    %% Decoding: #{} is tried first and accepts any JSON object, producing #{}
    %% and discarding all fields. This is consistent with how other literal-field
    %% maps work when placed first in a union.
    ?assertEqual({ok, #{}}, from_json_strict_empty_or_rec(#{<<"f">> => <<"atom5">>})),
    ?assertEqual({ok, #{}}, from_json_strict_empty_or_rec(#{})).

map_with_tuple_value_test() ->
    ?assertError({type_not_supported, _}, to_json_map_with_tuple_value(#{a => {a}})),
    ?assertError({type_not_supported, _}, to_json_map_with_tuple_value(#{b => {1, 2, 3}})).

map_with_tuple_key_test() ->
    ?assertError({type_not_supported, _}, to_json_map_with_tuple_key(#{{a, b} => value})),
    ?assertError({type_not_supported, _}, to_json_map_with_tuple_key(#{{1, 2} => atom})).

map_with_fun_value_test() ->
    ?assertError(
        {type_not_supported, _},
        to_json_map_with_fun_value(#{a => fun() -> ok end})
    ),
    ?assertError(
        {type_not_supported, _},
        to_json_map_with_fun_value(#{handler => fun(X) -> X + 1 end})
    ).

map_with_fun_key_test() ->
    Fun = fun() -> ok end,
    ?assertError({type_not_supported, _}, to_json_map_with_fun_key(#{Fun => value})).

from_json_map_with_tuple_value_test() ->
    ?assertError(
        {type_not_supported, _},
        from_json_map_with_tuple_value(#{<<"a">> => [1, 2]})
    ),
    ?assertError(
        {type_not_supported, _},
        from_json_map_with_tuple_value(#{<<"b">> => [1, 2, 3]})
    ).

from_json_map_with_tuple_key_test() ->
    ?assertError(
        {type_not_supported, _},
        from_json_map_with_tuple_key(#{<<"key">> => <<"value">>})
    ).

from_json_map_with_fun_value_test() ->
    ?assertError(
        {type_not_supported, _},
        from_json_map_with_fun_value(#{<<"a">> => <<"function">>})
    ),
    ?assertError(
        {type_not_supported, _},
        from_json_map_with_fun_value(#{<<"handler">> => <<"callback">>})
    ).

from_json_map_with_fun_key_test() ->
    ?assertError(
        {type_not_supported, _},
        from_json_map_with_fun_key(#{<<"key">> => <<"value">>})
    ).

map_in_map_value_test() ->
    ?assertEqual(
        {ok, #{<<"hej">> => #{<<"key1">> => 42, <<"key2">> => 100}}},
        to_json_map_in_map_value(#{hej => #{"key1" => 42, "key2" => 100}})
    ).

map_in_map_value_bad_test() ->
    ?assertEqual(
        {ok, #{<<"hej">> => #{}}},
        to_json_map_in_map_value(#{hej => #{<<"key1">> => <<"not_integer">>}})
    ),
    ?assertMatch(
        {error, [#sp_error{type = type_mismatch}]},
        to_json_map_in_map_value(not_a_map)
    ).

map_in_map_key_test() ->
    ?assertEqual(
        {ok, #{#{<<"str1">> => 1, <<"str2">> => 2} => 42}},
        to_json_map_in_map_key(#{#{"str1" => 1, "str2" => 2} => 42})
    ).

map_in_map_key_bad_test() ->
    TypeInfo = spectra_abstract_code:types_in_module(?MODULE),
    MapInMapKeyType = spectra_type_info:get_type(TypeInfo, map_in_map_key, 0),
    ?assertEqual(
        {error, [sp_error:type_mismatch(MapInMapKeyType, not_a_map)]},
        to_json_map_in_map_key(not_a_map)
    ).

from_json_map_in_map_value_test() ->
    ?assertEqual(
        {ok, #{hej => #{"key1" => 42, "key2" => 100}}},
        from_json_map_in_map_value(#{
            <<"hej">> =>
                #{<<"key1">> => 42, <<"key2">> => 100}
        })
    ).

from_json_map_in_map_value_bad_test() ->
    ?assertEqual(
        {error, [
            sp_error:append_location(
                sp_error:append_location(
                    sp_error:type_mismatch(#sp_simple_type{type = integer}, <<"not_integer">>),
                    <<"key1">>
                ),
                hej
            )
        ]},
        from_json_map_in_map_value(#{<<"hej">> => #{<<"key1">> => <<"not_integer">>}})
    ),
    ?assertMatch(
        {error, [#sp_error{type = type_mismatch}]},
        from_json_map_in_map_value(not_a_map)
    ).

from_json_map_in_map_key_test() ->
    ?assertEqual(
        {ok, #{}},
        from_json_map_in_map_key(#{<<"key">> => <<"value">>})
    ).

-spec to_json_mandatory_type_map(term()) ->
    {ok, mandatory_type_map()} | {error, [spectra:error()]}.
to_json_mandatory_type_map(Data) ->
    spectra:encode(json, ?MODULE, {type, mandatory_type_map, 0}, Data, [pre_encoded]).

-spec to_json_atom_map(term()) -> {ok, atom_map()} | {error, [spectra:error()]}.
to_json_atom_map(Data) ->
    spectra:encode(json, ?MODULE, {type, atom_map, 0}, Data, [pre_encoded]).

-spec to_json_atom_map2(term()) -> {ok, atom_map2()} | {error, [spectra:error()]}.
to_json_atom_map2(Data) ->
    spectra:encode(json, ?MODULE, {type, atom_map2, 0}, Data, [pre_encoded]).

-spec to_json_atom_map3(term()) -> {ok, atom_map3()} | {error, [spectra:error()]}.
to_json_atom_map3(Data) ->
    spectra:encode(json, ?MODULE, {type, atom_map3, 0}, Data, [pre_encoded]).

-spec to_json_type_shaddow_literal_map(term()) ->
    {ok, type_shaddow_literal_map()}
    | {error, [spectra:error()]}.
to_json_type_shaddow_literal_map(Data) ->
    spectra:encode(json, ?MODULE, {type, type_shaddow_literal_map, 0}, Data, [pre_encoded]).

-spec from_json_atom_map(term()) -> {ok, atom_map()} | {error, [spectra:error()]}.
from_json_atom_map(Data) ->
    spectra:decode(json, ?MODULE, {type, atom_map, 0}, Data, [pre_decoded]).

-spec from_json_atom_map2(term()) -> {ok, atom_map2()} | {error, [spectra:error()]}.
from_json_atom_map2(Data) ->
    spectra:decode(json, ?MODULE, {type, atom_map2, 0}, Data, [pre_decoded]).

-spec from_json_atom_map3(term()) -> {ok, atom_map3()} | {error, [spectra:error()]}.
from_json_atom_map3(Data) ->
    spectra:decode(json, ?MODULE, {type, atom_map3, 0}, Data, [pre_decoded]).

-spec from_json_type_shaddow_literal_map(term()) ->
    {ok, type_shaddow_literal_map()}
    | {error, [spectra:error()]}.
from_json_type_shaddow_literal_map(Data) ->
    spectra:decode(json, ?MODULE, {type, type_shaddow_literal_map, 0}, Data, [pre_decoded]).

-spec from_json_mandatory_type_map(term()) ->
    {ok, mandatory_type_map()} | {error, [spectra:error()]}.
from_json_mandatory_type_map(Data) ->
    spectra:decode(json, ?MODULE, {type, mandatory_type_map, 0}, Data, [pre_decoded]).

-spec to_json_empty_map(term()) -> {ok, empty_map()} | {error, [spectra:error()]}.
to_json_empty_map(Data) ->
    spectra:encode(json, ?MODULE, {type, empty_map, 0}, Data, [pre_encoded]).

-spec from_json_empty_map(term()) -> {ok, empty_map()} | {error, [spectra:error()]}.
from_json_empty_map(Data) ->
    spectra:decode(json, ?MODULE, {type, empty_map, 0}, Data, [pre_decoded]).

-spec to_json_strict_empty_map(term()) ->
    {ok, strict_empty_map()} | {error, [spectra:error()]}.
to_json_strict_empty_map(Data) ->
    spectra:encode(json, ?MODULE, {type, strict_empty_map, 0}, Data, [pre_encoded]).

-spec from_json_strict_empty_map(term()) ->
    {ok, strict_empty_map()} | {error, [spectra:error()]}.
from_json_strict_empty_map(Data) ->
    spectra:decode(json, ?MODULE, {type, strict_empty_map, 0}, Data, [pre_decoded]).

-spec to_json_strict_empty_or_rec(term()) ->
    {ok, strict_empty_or_rec()} | {error, [spectra:error()]}.
to_json_strict_empty_or_rec(Data) ->
    spectra:encode(json, ?MODULE, {type, strict_empty_or_rec, 0}, Data, [pre_encoded]).

-spec from_json_strict_empty_or_rec(term()) ->
    {ok, strict_empty_or_rec()} | {error, [spectra:error()]}.
from_json_strict_empty_or_rec(Data) ->
    spectra:decode(json, ?MODULE, {type, strict_empty_or_rec, 0}, Data, [pre_decoded]).

-spec to_json_map_with_tuple_value(term()) ->
    {ok, map_with_tuple_value()} | {error, [spectra:error()]}.
to_json_map_with_tuple_value(Data) ->
    spectra:encode(json, ?MODULE, {type, map_with_tuple_value, 0}, Data, [pre_encoded]).

-spec from_json_map_with_tuple_value(term()) ->
    {ok, map_with_tuple_value()} | {error, [spectra:error()]}.
from_json_map_with_tuple_value(Data) ->
    spectra:decode(json, ?MODULE, {type, map_with_tuple_value, 0}, Data, [pre_decoded]).

-spec to_json_map_with_tuple_key(term()) ->
    {ok, map_with_tuple_key()} | {error, [spectra:error()]}.
to_json_map_with_tuple_key(Data) ->
    spectra:encode(json, ?MODULE, {type, map_with_tuple_key, 0}, Data, [pre_encoded]).

-spec from_json_map_with_tuple_key(term()) ->
    {ok, map_with_tuple_key()} | {error, [spectra:error()]}.
from_json_map_with_tuple_key(Data) ->
    spectra:decode(json, ?MODULE, {type, map_with_tuple_key, 0}, Data, [pre_decoded]).

-spec to_json_map_with_fun_value(term()) ->
    {ok, map_with_fun_value()} | {error, [spectra:error()]}.
to_json_map_with_fun_value(Data) ->
    spectra:encode(json, ?MODULE, {type, map_with_fun_value, 0}, Data, [pre_encoded]).

-spec from_json_map_with_fun_value(term()) ->
    {ok, map_with_fun_value()} | {error, [spectra:error()]}.
from_json_map_with_fun_value(Data) ->
    spectra:decode(json, ?MODULE, {type, map_with_fun_value, 0}, Data, [pre_decoded]).

-spec to_json_map_with_fun_key(term()) ->
    {ok, map_with_fun_key()} | {error, [spectra:error()]}.
to_json_map_with_fun_key(Data) ->
    spectra:encode(json, ?MODULE, {type, map_with_fun_key, 0}, Data, [pre_encoded]).

-spec from_json_map_with_fun_key(term()) ->
    {ok, map_with_fun_key()} | {error, [spectra:error()]}.
from_json_map_with_fun_key(Data) ->
    spectra:decode(json, ?MODULE, {type, map_with_fun_key, 0}, Data, [pre_decoded]).

-spec to_json_map_in_map_value(term()) ->
    {ok, map_in_map_value()} | {error, [spectra:error()]}.
to_json_map_in_map_value(Data) ->
    spectra:encode(json, ?MODULE, {type, map_in_map_value, 0}, Data, [pre_encoded]).

-spec from_json_map_in_map_value(term()) ->
    {ok, map_in_map_value()} | {error, [spectra:error()]}.
from_json_map_in_map_value(Data) ->
    spectra:decode(json, ?MODULE, {type, map_in_map_value, 0}, Data, [pre_decoded]).

-spec to_json_map_in_map_key(term()) ->
    {ok, map_in_map_key()} | {error, [spectra:error()]}.
to_json_map_in_map_key(Data) ->
    spectra:encode(json, ?MODULE, {type, map_in_map_key, 0}, Data, [pre_encoded]).

-spec from_json_map_in_map_key(term()) ->
    {ok, map_in_map_key()} | {error, [spectra:error()]}.
from_json_map_in_map_key(Data) ->
    spectra:decode(json, ?MODULE, {type, map_in_map_key, 0}, Data, [pre_decoded]).
