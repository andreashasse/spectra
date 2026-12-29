-module(spectra_type_test).

-include_lib("eunit/include/eunit.hrl").
-include("../include/spectra_internal.hrl").

-compile(nowarn_unused_type).

-type both_missing() :: integer() | undefined | nil.
-type only_undef() :: integer() | undefined.
-type alias_undef() :: undefined.
-type aliased_missing() :: integer() | alias_undef().
-type plain_atom() :: atom().

update_meta_adds_key_test() ->
    Type = #sp_simple_type{type = integer, meta = #{}},
    Updated = spectra_type:update_meta(Type, #{name => {type, my_int, 0}}),
    ?assertEqual(#{name => {type, my_int, 0}}, spectra_type:get_meta(Updated)).

update_meta_preserves_existing_keys_test() ->
    Type = #sp_simple_type{type = integer, meta = #{name => {type, existing, 0}}},
    Updated = spectra_type:update_meta(Type, #{parameters => #{min_length => 1}}),
    ?assertEqual(
        #{name => {type, existing, 0}, parameters => #{min_length => 1}},
        spectra_type:get_meta(Updated)
    ).

update_meta_overwrites_existing_key_test() ->
    Type = #sp_simple_type{type = integer, meta = #{name => {type, old_name, 0}}},
    Updated = spectra_type:update_meta(Type, #{name => {type, new_name, 0}}),
    ?assertEqual(#{name => {type, new_name, 0}}, spectra_type:get_meta(Updated)).

update_meta_empty_updates_test() ->
    Meta = #{name => {type, my_type, 0}},
    Type = #sp_simple_type{type = integer, meta = Meta},
    Updated = spectra_type:update_meta(Type, #{}),
    ?assertEqual(Meta, spectra_type:get_meta(Updated)).

update_meta_preserves_type_test() ->
    Type = #sp_union{types = [], meta = #{name => {type, my_union, 0}}},
    Updated = spectra_type:update_meta(Type, #{parameters => foo}),
    ?assertMatch(#sp_union{}, Updated),
    ?assertEqual(
        #{name => {type, my_union, 0}, parameters => foo},
        spectra_type:get_meta(Updated)
    ).

is_missing_value_test() ->
    TypeInfo = spectra_abstract_code:types_in_module(?MODULE),
    BothMissing = spectra_type_info:get_type(TypeInfo, both_missing, 0),
    OnlyUndef = spectra_type_info:get_type(TypeInfo, only_undef, 0),
    AliasedMissing = spectra_type_info:get_type(TypeInfo, aliased_missing, 0),
    PlainAtom = spectra_type_info:get_type(TypeInfo, plain_atom, 0),
    ?assert(spectra_type:is_missing_value(TypeInfo, BothMissing, undefined)),
    ?assert(spectra_type:is_missing_value(TypeInfo, BothMissing, nil)),
    ?assertNot(spectra_type:is_missing_value(TypeInfo, BothMissing, 42)),
    ?assert(spectra_type:is_missing_value(TypeInfo, OnlyUndef, undefined)),
    ?assertNot(spectra_type:is_missing_value(TypeInfo, OnlyUndef, nil)),
    ?assert(spectra_type:is_missing_value(TypeInfo, AliasedMissing, undefined)),
    ?assertNot(spectra_type:is_missing_value(TypeInfo, AliasedMissing, nil)),
    ?assertNot(spectra_type:is_missing_value(TypeInfo, PlainAtom, undefined)),
    ?assertNot(spectra_type:is_missing_value(TypeInfo, PlainAtom, nil)),
    ?assertNot(spectra_type:is_missing_value(TypeInfo, PlainAtom, foo)).
