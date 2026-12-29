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

generic_struct_decode_rejects_struct_key_test() ->
    ?assertMatch(
        {error, [
            #sp_error{
                location = ['__struct__'],
                type = type_mismatch,
                ctx = #{message := <<"reserved key">>}
            }
        ]},
        decode(generic_struct, <<"{\"__struct__\":\"erlang\",\"name\":\"x\"}">>)
    ).

aliased_atom_struct_decode_rejects_struct_key_test() ->
    ?assertMatch(
        {error, [
            #sp_error{
                location = ['__struct__'],
                type = type_mismatch,
                ctx = #{message := <<"reserved key">>}
            }
        ]},
        decode(aliased_atom_struct, <<"{\"__struct__\":\"erlang\",\"name\":\"x\"}">>)
    ).

optional_atom_struct_decode_test() ->
    ?assertMatch(
        {error, [
            #sp_error{
                location = ['__struct__'],
                type = type_mismatch,
                ctx = #{message := <<"reserved key">>}
            }
        ]},
        decode(optional_atom_struct, <<"{\"__struct__\":\"erlang\",\"name\":\"x\"}">>)
    ),
    ?assertEqual({ok, #{name => <<"x">>}}, decode(optional_atom_struct, <<"{\"name\":\"x\"}">>)).

literal_union_struct_decode_rejects_struct_key_test() ->
    ?assertMatch(
        {error, [
            #sp_error{
                location = ['__struct__'],
                type = type_mismatch,
                ctx = #{message := <<"reserved key">>}
            }
        ]},
        decode(allowed_struct_union, <<"{\"__struct__\":\"mod_a\",\"name\":\"x\"}">>)
    ),
    ?assertMatch(
        {error, [
            #sp_error{
                location = ['__struct__'],
                type = type_mismatch,
                ctx = #{message := <<"reserved key">>}
            }
        ]},
        decode(aliased_struct_union, <<"{\"__struct__\":\"mod_a\",\"name\":\"x\"}">>)
    ).

undefined_struct_key_decode_never_sets_struct_key_test() ->
    ?assertMatch(
        {error, [
            #sp_error{
                location = ['__struct__'],
                type = type_mismatch,
                ctx = #{message := <<"reserved key">>}
            }
        ]},
        decode(undefined_struct_key, <<"{\"__struct__\":null,\"name\":\"x\"}">>)
    ),
    ?assertMatch(
        {error, [#sp_error{location = ['__struct__'], type = missing_data}]},
        decode(undefined_struct_key, <<"{\"name\":\"x\"}">>)
    ).

generic_struct_encode_keeps_struct_key_test() ->
    ?assertEqual(
        {ok, #{<<"__struct__">> => 'Elixir.Foo', name => <<"x">>}},
        encode(generic_struct, #{'__struct__' => 'Elixir.Foo', name => <<"x">>})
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
