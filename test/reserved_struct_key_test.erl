-module(reserved_struct_key_test).

-include_lib("eunit/include/eunit.hrl").

-include("../include/spectra.hrl").

%% An untrusted JSON document must never produce a map with an Elixir
%% `__struct__` key, since that would let the sender forge a struct.

encode(TypeName, Data) ->
    TypeInfo = spectra_abstract_code:types_in_module(reserved_struct_key_types),
    Type = spectra_type_info:get_type(TypeInfo, TypeName, 0),
    spectra:encode(json, TypeInfo, Type, Data, [pre_encoded]).

decode(TypeName, Json) ->
    TypeInfo = spectra_abstract_code:types_in_module(reserved_struct_key_types),
    Type = spectra_type_info:get_type(TypeInfo, TypeName, 0),
    spectra:decode(json, TypeInfo, Type, Json).

schema(TypeName) ->
    TypeInfo = spectra_abstract_code:types_in_module(reserved_struct_key_types),
    spectra:schema(json_schema, TypeInfo, TypeName, [pre_encoded]).

struct_key_rejected_with_atom_to_term_test() ->
    ?assertMatch(
        {error, [_]},
        decode(atom_to_term, <<"{\"__struct__\":\"Elixir.Foo\",\"a\":1}">>)
    ).

struct_key_rejected_with_atom_to_atom_test() ->
    ?assertMatch(
        {error, [_]},
        decode(atom_to_atom, <<"{\"__struct__\":\"erlang\"}">>)
    ).

struct_key_rejected_alongside_literal_fields_test() ->
    ?assertMatch(
        {error, [_]},
        decode(atom_key_with_literal, <<"{\"name\":\"x\",\"__struct__\":\"Elixir.Foo\"}">>)
    ).

exception_key_rejected_test() ->
    ?assertMatch(
        {error, [_]},
        decode(atom_to_term, <<"{\"__exception__\":true}">>)
    ).

meta_key_rejected_test() ->
    ?assertMatch(
        {error, [_]},
        decode(atom_to_term, <<"{\"__meta__\":{}}">>)
    ).

other_atom_keys_still_decode_test() ->
    ?assertEqual({ok, #{a => 1}}, decode(atom_to_term, <<"{\"a\":1}">>)).

required_struct_key_is_not_supported_test_() ->
    Data = #{'__struct__' => mod_a, name => <<"x">>},
    [
        {atom_to_list(TypeName), fun() ->
            ?assertError({type_not_supported, _}, encode(TypeName, Data)),
            ?assertError({type_not_supported, _}, schema(TypeName)),
            ?assertError({type_not_supported, _}, decode(TypeName, <<"{\"name\":\"x\"}">>)),
            ?assertError({type_not_supported, _}, decode(TypeName, <<"{\"name\":1}">>)),
            ?assertMatch({error, [#sp_error{type = type_mismatch}]}, decode(TypeName, <<"1">>))
        end}
     || TypeName <- [
            generic_struct,
            aliased_atom_struct,
            allowed_struct_union,
            aliased_struct_union,
            undefined_struct_key
        ]
    ].

optional_struct_key_is_left_out_test() ->
    Json = <<"{\"name\":\"x\"}">>,
    {ok, Encoded} = encode(optional_atom_struct, #{'__struct__' => mod_a, name => <<"x">>}),
    ?assertEqual(Json, iolist_to_binary(json:encode(Encoded))),
    ?assertEqual({ok, #{name => <<"x">>}}, decode(optional_atom_struct, Json)),
    #{properties := Properties, required := Required} = schema(optional_atom_struct),
    ?assertEqual({[<<"name">>], [<<"name">>]}, {maps:keys(Properties), Required}).

optional_struct_key_is_rejected_on_decode_test() ->
    ?assertMatch(
        {error, [
            #sp_error{
                location = ['__struct__'],
                type = type_mismatch,
                ctx = #{message := <<"reserved key">>}
            }
        ]},
        decode(optional_atom_struct, <<"{\"__struct__\":\"erlang\",\"name\":\"x\"}">>)
    ).

generic_map_encode_strips_struct_key_test() ->
    Data = #{'__struct__' => 'Elixir.Foo', name => <<"x">>},
    ?assertEqual({ok, #{name => <<"x">>}}, encode(plain_map, Data)),
    {ok, Encoded} = encode(atom_to_term, Data),
    ?assertEqual(#{name => <<"x">>}, Encoded),
    ?assertEqual(
        {ok, #{name => <<"x">>}},
        decode(atom_to_term, iolist_to_binary(json:encode(Encoded)))
    ).
