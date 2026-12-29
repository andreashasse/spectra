-module(integer_key_map_test).

-include_lib("eunit/include/eunit.hrl").

-include("../include/spectra.hrl").
-include("../include/spectra_internal.hrl").

-compile(nowarn_unused_type).

json_encode(TypeName, Data) ->
    spectra:encode(json, ?MODULE, {type, TypeName, 0}, Data, [pre_encoded]).

json_decode(TypeName, Data) ->
    spectra:decode(json, ?MODULE, {type, TypeName, 0}, Data, [pre_decoded]).

%% Helper to validate schemas with Python validator
validate_with_python(Schema) ->
    json_schema_validator_helper:validate_or_skip(Schema).

%% Test types with integer keys
-type int_literal_key_map() :: #{1 := binary(), 2 := binary()}.
-type int_literal_optional_map() :: #{1 => binary(), 2 => atom()}.
-type mixed_int_atom_keys() :: #{1 := binary(), foo := integer()}.
-type nested_int_key_map() :: #{outer := #{1 := binary(), 2 := integer()}}.
-type neg_int_literal_key_map() :: #{-1 := binary(), -42 => integer()}.
-type expr_int_key_map() :: #{-(1 + 2) := binary(), +4 => atom()}.
-type nil_key_map() :: #{[] := binary()}.

%%====================================================================
%% JSON Encoding Tests - Integer keys should become strings in JSON
%%====================================================================

encode_int_literal_key_test() ->
    ?assertEqual(
        {ok, #{<<"1">> => <<"value1">>, <<"2">> => <<"value2">>}},
        json_encode(int_literal_key_map, #{1 => <<"value1">>, 2 => <<"value2">>})
    ).

encode_int_literal_key_missing_required_test() ->
    ?assertMatch(
        {error, [#sp_error{location = [1], type = missing_data}]},
        json_encode(int_literal_key_map, #{2 => <<"value2">>})
    ),
    ?assertMatch(
        {error, [#sp_error{location = [2], type = missing_data}]},
        json_encode(int_literal_key_map, #{1 => <<"value1">>})
    ).

encode_int_literal_key_wrong_value_test() ->
    ?assertMatch(
        {error, [#sp_error{location = [1], type = type_mismatch}]},
        json_encode(int_literal_key_map, #{1 => not_a_binary, 2 => <<"value2">>})
    ).

encode_int_literal_optional_map_test() ->
    ?assertEqual(
        {ok, #{<<"1">> => <<"value1">>}},
        json_encode(int_literal_optional_map, #{1 => <<"value1">>})
    ),
    ?assertEqual(
        {ok, #{<<"2">> => some_atom}},
        json_encode(int_literal_optional_map, #{2 => some_atom})
    ),
    ?assertEqual(
        {ok, #{<<"1">> => <<"value1">>, <<"2">> => other_atom}},
        json_encode(int_literal_optional_map, #{1 => <<"value1">>, 2 => other_atom})
    ).

encode_mixed_int_atom_keys_test() ->
    ?assertEqual(
        {ok, #{<<"1">> => <<"value1">>, <<"foo">> => 42}},
        json_encode(mixed_int_atom_keys, #{1 => <<"value1">>, foo => 42})
    ).

encode_nested_int_key_map_test() ->
    ?assertEqual(
        {ok, #{<<"outer">> => #{<<"1">> => <<"inner_value">>, <<"2">> => 100}}},
        json_encode(nested_int_key_map, #{outer => #{1 => <<"inner_value">>, 2 => 100}})
    ).

%%====================================================================
%% JSON Decoding Tests - String keys should become integers
%%====================================================================

decode_int_literal_key_test() ->
    ?assertEqual(
        {ok, #{1 => <<"value1">>, 2 => <<"value2">>}},
        json_decode(int_literal_key_map, #{<<"1">> => <<"value1">>, <<"2">> => <<"value2">>})
    ).

decode_int_literal_key_missing_required_test() ->
    ?assertMatch(
        {error, [#sp_error{location = [1], type = missing_data}]},
        json_decode(int_literal_key_map, #{<<"2">> => <<"value2">>})
    ),
    ?assertMatch(
        {error, [#sp_error{location = [2], type = missing_data}]},
        json_decode(int_literal_key_map, #{<<"1">> => <<"value1">>})
    ).

decode_int_literal_key_wrong_value_test() ->
    ?assertMatch(
        {error, [#sp_error{location = [1], type = type_mismatch}]},
        json_decode(int_literal_key_map, #{<<"1">> => 123, <<"2">> => <<"value2">>})
    ).

decode_int_literal_key_wrong_key_test() ->
    ?assertMatch(
        {error, [#sp_error{location = [1], type = missing_data}]},
        json_decode(int_literal_key_map, #{<<"3">> => <<"value">>, <<"2">> => <<"value2">>})
    ).

decode_int_literal_optional_map_test() ->
    ?assertEqual(
        {ok, #{1 => <<"value1">>}},
        json_decode(int_literal_optional_map, #{<<"1">> => <<"value1">>})
    ),
    ?assertEqual(
        {ok, #{2 => some_atom}},
        json_decode(int_literal_optional_map, #{<<"2">> => <<"some_atom">>})
    ),
    ?assertEqual(
        {ok, #{1 => <<"value1">>, 2 => other_atom}},
        json_decode(int_literal_optional_map, #{
            <<"1">> => <<"value1">>, <<"2">> => <<"other_atom">>
        })
    ).

decode_mixed_int_atom_keys_test() ->
    ?assertEqual(
        {ok, #{1 => <<"value1">>, foo => 42}},
        json_decode(mixed_int_atom_keys, #{<<"1">> => <<"value1">>, <<"foo">> => 42})
    ).

decode_nested_int_key_map_test() ->
    ?assertEqual(
        {ok, #{outer => #{1 => <<"inner_value">>, 2 => 100}}},
        json_decode(nested_int_key_map, #{
            <<"outer">> => #{<<"1">> => <<"inner_value">>, <<"2">> => 100}
        })
    ).

%%====================================================================
%% Round-trip Tests
%%====================================================================

round_trip_int_literal_key_test() ->
    Data = #{1 => <<"value1">>, 2 => <<"value2">>},
    {ok, Json} = json_encode(int_literal_key_map, Data),
    {ok, Decoded} = json_decode(int_literal_key_map, Json),
    ?assertEqual(Data, Decoded).

round_trip_mixed_int_atom_keys_test() ->
    Data = #{1 => <<"value1">>, foo => 42},
    {ok, Json} = json_encode(mixed_int_atom_keys, Data),
    {ok, Decoded} = json_decode(mixed_int_atom_keys, Json),
    ?assertEqual(Data, Decoded).

round_trip_nested_int_key_map_test() ->
    Data = #{outer => #{1 => <<"inner_value">>, 2 => 100}},
    {ok, Json} = json_encode(nested_int_key_map, Data),
    {ok, Decoded} = json_decode(nested_int_key_map, Json),
    ?assertEqual(Data, Decoded).

%%====================================================================
%% JSON Schema Tests - Integer keys should appear as strings
%%====================================================================

schema_int_literal_key_test() ->
    Schema = spectra:schema(json_schema, ?MODULE, {type, int_literal_key_map, 0}, [pre_encoded]),
    ?assertMatch(
        #{
            type := <<"object">>,
            properties := #{
                <<"1">> := #{type := <<"string">>},
                <<"2">> := #{type := <<"string">>}
            },
            required := _
        },
        Schema
    ),
    #{required := Required} = Schema,
    ?assertEqual([<<"1">>, <<"2">>], lists:sort(Required)),
    validate_with_python(Schema).

schema_int_literal_optional_map_test() ->
    Schema = spectra:schema(json_schema, ?MODULE, {type, int_literal_optional_map, 0}, [pre_encoded]),
    ?assertMatch(
        #{
            type := <<"object">>,
            properties := #{<<"1">> := _, <<"2">> := _}
        },
        Schema
    ),
    ?assertEqual(false, maps:is_key(required, Schema)),
    validate_with_python(Schema).

schema_mixed_int_atom_keys_test() ->
    Schema = spectra:schema(json_schema, ?MODULE, {type, mixed_int_atom_keys, 0}, [pre_encoded]),
    ?assertMatch(
        #{
            type := <<"object">>,
            properties := #{
                <<"1">> := #{type := <<"string">>},
                <<"foo">> := #{type := <<"integer">>}
            },
            required := _
        },
        Schema
    ),
    #{required := Required} = Schema,
    ?assertEqual([<<"1">>, <<"foo">>], lists:sort(Required)),
    validate_with_python(Schema).

schema_nested_int_key_map_test() ->
    Schema = spectra:schema(json_schema, ?MODULE, {type, nested_int_key_map, 0}, [pre_encoded]),
    ?assertMatch(
        #{
            type := <<"object">>,
            properties := #{<<"outer">> := _},
            required := [<<"outer">>]
        },
        Schema
    ),
    #{properties := #{<<"outer">> := OuterSchema}} = Schema,
    ?assertMatch(
        #{
            type := <<"object">>,
            properties := #{<<"1">> := _, <<"2">> := _}
        },
        OuterSchema
    ),
    validate_with_python(Schema).

neg_and_expr_int_key_extraction_test() ->
    TypeInfo = spectra_abstract_code:types_in_module(?MODULE),
    ?assertMatch(
        #sp_map{
            fields = [
                #literal_map_field{kind = exact, name = -1, binary_name = <<"-1">>},
                #literal_map_field{kind = assoc, name = -42, binary_name = <<"-42">>}
            ]
        },
        spectra_type_info:get_type(TypeInfo, neg_int_literal_key_map, 0)
    ),
    ?assertMatch(
        #sp_map{
            fields = [
                #literal_map_field{kind = exact, name = -3, binary_name = <<"-3">>},
                #literal_map_field{kind = assoc, name = 4, binary_name = <<"4">>}
            ]
        },
        spectra_type_info:get_type(TypeInfo, expr_int_key_map, 0)
    ),
    ?assertMatch(
        #sp_map{
            fields = [
                #typed_map_field{
                    kind = exact,
                    key_type = #sp_literal{value = []},
                    val_type = #sp_simple_type{type = binary}
                }
            ]
        },
        spectra_type_info:get_type(TypeInfo, nil_key_map, 0)
    ).

neg_int_key_encode_decode_roundtrip_test() ->
    Data = #{-1 => <<"neg">>, -42 => 7},
    ?assertEqual(
        {ok, #{<<"-1">> => <<"neg">>, <<"-42">> => 7}},
        json_encode(neg_int_literal_key_map, Data)
    ),
    ?assertEqual(
        {ok, Data},
        json_decode(neg_int_literal_key_map, #{<<"-1">> => <<"neg">>, <<"-42">> => 7})
    ),
    ExprData = #{-3 => <<"expr">>, 4 => ok},
    {ok, ExprJson} = json_encode(expr_int_key_map, ExprData),
    ?assertEqual({ok, ExprData}, json_decode(expr_int_key_map, ExprJson)).

neg_int_key_errors_test() ->
    ?assertMatch(
        {error, [#sp_error{location = [-1], type = missing_data}]},
        json_encode(neg_int_literal_key_map, #{-42 => 1})
    ),
    ?assertMatch(
        {error, [#sp_error{location = [-1], type = type_mismatch}]},
        json_encode(neg_int_literal_key_map, #{-1 => not_a_binary})
    ),
    ?assertMatch(
        {error, [#sp_error{location = [-1], type = missing_data}]},
        json_decode(neg_int_literal_key_map, #{<<"-42">> => 1})
    ),
    ?assertMatch(
        {error, [#sp_error{location = [-1], type = type_mismatch}]},
        json_decode(neg_int_literal_key_map, #{<<"-1">> => 123})
    ).

schema_neg_and_expr_int_key_test() ->
    NegSchema = spectra:schema(json_schema, ?MODULE, {type, neg_int_literal_key_map, 0}, [
        pre_encoded
    ]),
    ?assertMatch(
        #{
            type := <<"object">>,
            properties := #{
                <<"-1">> := #{type := <<"string">>},
                <<"-42">> := #{type := <<"integer">>}
            },
            required := [<<"-1">>]
        },
        NegSchema
    ),
    validate_with_python(NegSchema),
    ExprSchema = spectra:schema(json_schema, ?MODULE, {type, expr_int_key_map, 0}, [pre_encoded]),
    ?assertMatch(
        #{
            type := <<"object">>,
            properties := #{
                <<"-3">> := #{type := <<"string">>},
                <<"4">> := #{type := <<"string">>}
            },
            required := [<<"-3">>]
        },
        ExprSchema
    ),
    validate_with_python(ExprSchema).
