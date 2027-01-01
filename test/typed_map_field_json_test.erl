-module(typed_map_field_json_test).

-include_lib("eunit/include/eunit.hrl").

-include("../include/spectra.hrl").

-compile(nowarn_unused_type).

%% Test types with typed map fields - string-like keys
-type string_key_map_assoc() :: #{string() => integer()}.
-type string_key_map_exact() :: #{string() := integer()}.
-type binary_key_map_assoc() :: #{binary() => atom()}.
-type atom_key_map_assoc() :: #{atom() => binary()}.

%% Test types with typed map fields - integer keys
-type integer_key_map_assoc() :: #{integer() => binary()}.

%% Mixed types
-type mixed_literal_and_typed() :: #{name := binary(), string() => integer()}.

%% Type that reproduces property test failure
-type binary_key_with_atom_literal() :: #{binary() := integer(), atom2 := #{}}.

-type bool_key_union() :: true | false.
-type bool_literal_key_map() :: #{true | false => binary()}.
-type aliased_bool_literal_key_map() :: #{bool_key_union() => binary()}.
-type int_literal_union_key_map() :: #{1 | 2 => binary()}.
-type nil_or_atom_key_map() :: #{nil | atom() => binary()}.
-type nil_or_active_key_map() :: #{nil | active => binary()}.
-type undefined_or_active_key_map() :: #{undefined | active => binary()}.
-type missing_key() :: nil | undefined.
-type aliased_missing_key_map() :: #{missing_key() => binary()}.
-type remote_missing_key_map() :: #{?MODULE:missing_key() => binary()}.
-type exact_nil_key_map() :: #{(nil | active) := binary()}.
-export_type([missing_key/0]).
-type name() :: binary().
-spectra(#{type_parameters => #{min_length => 3}}).
-type long_name() :: name().
-type constrained_alias_key_map() :: #{long_name() => binary()}.
-type term_key_map() :: #{term() := integer()}.
-type map_key_improper_val_map() :: #{map() := maybe_improper_list(1, port())}.
-type mixed_literal_and_term_key_map() :: #{name := binary(), term() => integer()}.
-type mixed_literal_and_float_key_map() :: #{'1.5' => integer(), float() => integer()}.

%%====================================================================
%% decode Tests - JSON binary to Erlang term
%%====================================================================

decode_string_key_map_assoc_empty_test() ->
    JsonBinary = <<"{}">>,
    {ok, Data} = spectra:decode(json, ?MODULE, string_key_map_assoc, JsonBinary),
    ?assertEqual(#{}, Data).

decode_string_key_map_assoc_one_entry_test() ->
    JsonBinary = <<"{\"key1\":42}">>,
    {ok, Data} = spectra:decode(json, ?MODULE, string_key_map_assoc, JsonBinary),
    ?assertEqual(#{"key1" => 42}, Data).

decode_string_key_map_assoc_multiple_entries_test() ->
    JsonBinary = <<"{\"key1\":42,\"key2\":100}">>,
    {ok, Data} = spectra:decode(json, ?MODULE, string_key_map_assoc, JsonBinary),
    ?assertEqual(#{"key1" => 42, "key2" => 100}, Data).

decode_string_key_map_exact_empty_test() ->
    JsonBinary = <<"{}">>,
    ?assertMatch(
        {error, [#sp_error{type = not_matched_fields}]},
        spectra:decode(json, ?MODULE, string_key_map_exact, JsonBinary)
    ).

decode_string_key_map_exact_empty_explains_optional_key_test() ->
    {error, [#sp_error{type = not_matched_fields, ctx = #{message := Message}}]} =
        spectra:decode(json, ?MODULE, string_key_map_exact, <<"{}">>),
    ?assert(is_binary(Message)),
    ?assertNotEqual(nomatch, string:find(Message, "optional")).

encode_string_key_map_exact_empty_explains_optional_key_test() ->
    {error, [#sp_error{type = not_matched_fields, ctx = #{message := Message}}]} =
        spectra:encode(json, ?MODULE, string_key_map_exact, #{}),
    ?assertNotEqual(nomatch, string:find(Message, "optional")).

decode_string_key_map_exact_with_entry_test() ->
    JsonBinary = <<"{\"key1\":42}">>,
    {ok, Data} = spectra:decode(json, ?MODULE, string_key_map_exact, JsonBinary),
    ?assertEqual(#{"key1" => 42}, Data).

decode_binary_key_map_assoc_test() ->
    JsonBinary = <<"{\"key1\":\"foo\",\"key2\":\"bar\"}">>,
    {ok, Data} = spectra:decode(json, ?MODULE, binary_key_map_assoc, JsonBinary),
    ?assertEqual(#{<<"key1">> => foo, <<"key2">> => bar}, Data).

decode_atom_key_map_assoc_test() ->
    JsonBinary = <<"{\"key1\":\"value1\",\"key2\":\"value2\"}">>,
    {ok, Data} = spectra:decode(json, ?MODULE, atom_key_map_assoc, JsonBinary),
    ?assertEqual(#{key1 => <<"value1">>, key2 => <<"value2">>}, Data).

decode_string_key_wrong_value_type_test() ->
    JsonBinary = <<"{\"key1\":\"not_an_integer\"}">>,
    ?assertMatch(
        {error, [#sp_error{type = type_mismatch}]},
        spectra:decode(json, ?MODULE, string_key_map_assoc, JsonBinary)
    ).

decode_atom_key_non_existing_atom_test() ->
    %% Atom keys require the atom to already exist
    JsonBinary = <<"{\"this_atom_does_not_exist_12345\":\"value\"}">>,
    {ok, Data} = spectra:decode(json, ?MODULE, atom_key_map_assoc, JsonBinary),
    ?assertEqual(#{}, Data).

decode_integer_key_map_assoc_test() ->
    %% JSON keys are strings, but the type expects integer() keys
    %% String keys don't match integer(), so entries are skipped
    JsonBinary = <<"{\"1\":\"value1\",\"2\":\"value2\"}">>,
    {ok, Data} = spectra:decode(json, ?MODULE, integer_key_map_assoc, JsonBinary),
    ?assertEqual(#{}, Data).

decode_mixed_literal_and_typed_test() ->
    JsonBinary = <<"{\"name\":\"Alice\",\"age\":30}">>,
    {ok, Data} = spectra:decode(json, ?MODULE, mixed_literal_and_typed, JsonBinary),
    ?assertEqual(#{name => <<"Alice">>, "age" => 30}, Data).

decode_integer_key_map_note_test() ->
    %% This demonstrates that integer keys DON'T work with decode!
    %% JSON has string keys, but type expects integer() keys
    JsonBinary = <<"{\"1\":\"value1\",\"2\":\"value2\"}">>,
    {ok, Decoded} = spectra:decode(json, ?MODULE, integer_key_map_assoc, JsonBinary),
    ?assertEqual(#{}, Decoded).

%%====================================================================
%% Round trip Tests - JSON binary -> Erlang term -> JSON binary
%%====================================================================

roundtrip_string_key_map_assoc_empty_test() ->
    InputJson = <<"{}">>,
    {ok, Data} = spectra:decode(json, ?MODULE, string_key_map_assoc, InputJson),
    {ok, ReturnedJson} = spectra:encode(json, ?MODULE, string_key_map_assoc, Data),
    ?assertEqual(json:decode(InputJson), json:decode(iolist_to_binary(ReturnedJson))).

roundtrip_string_key_map_assoc_one_entry_test() ->
    InputJson = <<"{\"key1\":42}">>,
    {ok, Data} = spectra:decode(json, ?MODULE, string_key_map_assoc, InputJson),
    {ok, ReturnedJson} = spectra:encode(json, ?MODULE, string_key_map_assoc, Data),
    ?assertEqual(json:decode(InputJson), json:decode(iolist_to_binary(ReturnedJson))).

roundtrip_string_key_map_assoc_multiple_entries_test() ->
    InputJson = <<"{\"key1\":42,\"key2\":100}">>,
    {ok, Data} = spectra:decode(json, ?MODULE, string_key_map_assoc, InputJson),
    {ok, ReturnedJson} = spectra:encode(json, ?MODULE, string_key_map_assoc, Data),
    ?assertEqual(json:decode(InputJson), json:decode(iolist_to_binary(ReturnedJson))).

roundtrip_string_key_map_exact_with_entry_test() ->
    InputJson = <<"{\"key1\":42}">>,
    {ok, Data} = spectra:decode(json, ?MODULE, string_key_map_exact, InputJson),
    {ok, ReturnedJson} = spectra:encode(json, ?MODULE, string_key_map_exact, Data),
    ?assertEqual(json:decode(InputJson), json:decode(iolist_to_binary(ReturnedJson))).

roundtrip_binary_key_map_assoc_test() ->
    InputJson = <<"{\"key1\":\"foo\",\"key2\":\"bar\"}">>,
    {ok, Data} = spectra:decode(json, ?MODULE, binary_key_map_assoc, InputJson),
    {ok, ReturnedJson} = spectra:encode(json, ?MODULE, binary_key_map_assoc, Data),
    ?assertEqual(json:decode(InputJson), json:decode(iolist_to_binary(ReturnedJson))).

roundtrip_atom_key_map_assoc_test() ->
    InputJson = <<"{\"key1\":\"value1\",\"key2\":\"value2\"}">>,
    {ok, Data} = spectra:decode(json, ?MODULE, atom_key_map_assoc, InputJson),
    {ok, ReturnedJson} = spectra:encode(json, ?MODULE, atom_key_map_assoc, Data),
    ?assertEqual(json:decode(InputJson), json:decode(iolist_to_binary(ReturnedJson))).

roundtrip_mixed_literal_and_typed_test() ->
    InputJson = <<"{\"name\":\"Alice\",\"age\":30}">>,
    {ok, Data} = spectra:decode(json, ?MODULE, mixed_literal_and_typed, InputJson),
    {ok, ReturnedJson} = spectra:encode(json, ?MODULE, mixed_literal_and_typed, Data),
    ?assertEqual(json:decode(InputJson), json:decode(iolist_to_binary(ReturnedJson))).

decode_binary_key_with_atom_literal_test() ->
    JsonBinary = <<"{\"\":0,\"atom2\":{}}">>,
    {ok, Data} = spectra:decode(json, ?MODULE, binary_key_with_atom_literal, JsonBinary),
    ?assertEqual(#{<<>> => 0, atom2 => #{}}, Data).

roundtrip_binary_key_with_atom_literal_test() ->
    Data = #{<<>> => 0, atom2 => #{}},
    {ok, Json} = spectra:encode(json, ?MODULE, binary_key_with_atom_literal, Data),
    JsonBinary = iolist_to_binary(Json),
    {ok, Decoded} = spectra:decode(json, ?MODULE, binary_key_with_atom_literal, JsonBinary),
    ?assertEqual(Data, Decoded).

decode_bool_literal_key_map_test() ->
    ?assertEqual(
        {ok, #{true => <<"x">>}},
        spectra:decode(json, ?MODULE, bool_literal_key_map, <<"{\"true\":\"x\"}">>)
    ).

roundtrip_bool_literal_key_map_test() ->
    Data = #{true => <<"x">>, false => <<"y">>},
    {ok, Json} = spectra:encode(json, ?MODULE, bool_literal_key_map, Data),
    {ok, Decoded} = spectra:decode(json, ?MODULE, bool_literal_key_map, iolist_to_binary(Json)),
    ?assertEqual(Data, Decoded).

roundtrip_aliased_bool_literal_key_map_test() ->
    Data = #{true => <<"x">>},
    {ok, Json} = spectra:encode(json, ?MODULE, aliased_bool_literal_key_map, Data),
    {ok, Decoded} = spectra:decode(
        json, ?MODULE, aliased_bool_literal_key_map, iolist_to_binary(Json)
    ),
    ?assertEqual(Data, Decoded).

decode_int_literal_union_key_map_test() ->
    ?assertEqual(
        {ok, #{1 => <<"x">>}},
        spectra:decode(json, ?MODULE, int_literal_union_key_map, <<"{\"1\":\"x\"}">>)
    ).

roundtrip_int_literal_union_key_map_test() ->
    Data = #{1 => <<"x">>, 2 => <<"y">>},
    {ok, Json} = spectra:encode(json, ?MODULE, int_literal_union_key_map, Data),
    {ok, Decoded} = spectra:decode(
        json, ?MODULE, int_literal_union_key_map, iolist_to_binary(Json)
    ),
    ?assertEqual(Data, Decoded).

decode_nil_or_atom_key_map_test() ->
    ?assertEqual(
        {ok, #{nil => <<"x">>, foo => <<"y">>}},
        spectra:decode(json, ?MODULE, nil_or_atom_key_map, <<"{\"nil\":\"x\",\"foo\":\"y\"}">>)
    ).

decode_constrained_alias_key_map_test() ->
    ?assertEqual(
        {ok, #{<<"abc">> => <<"x">>}},
        spectra:decode(
            json, ?MODULE, constrained_alias_key_map, <<"{\"abc\":\"x\",\"a\":\"y\"}">>
        )
    ).

roundtrip_missing_literal_key_map_test() ->
    lists:foreach(
        fun({Type, Data, ExpectedJson}) ->
            {ok, Json} = spectra:encode(json, ?MODULE, Type, Data),
            JsonBinary = iolist_to_binary(Json),
            ?assertEqual(ExpectedJson, json:decode(JsonBinary)),
            ?assertEqual({ok, Data}, spectra:decode(json, ?MODULE, Type, JsonBinary))
        end,
        [
            {nil_or_active_key_map, #{nil => <<"x">>, active => <<"y">>}, #{
                <<"nil">> => <<"x">>, <<"active">> => <<"y">>
            }},
            {undefined_or_active_key_map, #{undefined => <<"x">>}, #{<<"undefined">> => <<"x">>}},
            {aliased_missing_key_map, #{nil => <<"x">>, undefined => <<"y">>}, #{
                <<"nil">> => <<"x">>, <<"undefined">> => <<"y">>
            }},
            {remote_missing_key_map, #{nil => <<"x">>}, #{<<"nil">> => <<"x">>}},
            {exact_nil_key_map, #{nil => <<"x">>}, #{<<"nil">> => <<"x">>}},
            {nil_or_atom_key_map, #{nil => <<"x">>, foo => <<"y">>}, #{
                <<"nil">> => <<"x">>, <<"foo">> => <<"y">>
            }}
        ]
    ).

encode_atom_literal_keys_pre_encoded_test() ->
    ?assertEqual(
        {{ok, #{<<"nil">> => <<"x">>}}, {ok, #{<<"true">> => <<"x">>}}},
        {
            spectra:encode(json, ?MODULE, nil_or_active_key_map, #{nil => <<"x">>}, [pre_encoded]),
            spectra:encode(json, ?MODULE, bool_literal_key_map, #{true => <<"x">>}, [pre_encoded])
        }
    ).

encode_missing_literal_key_not_in_type_test() ->
    ?assertMatch(
        {error, [#sp_error{type = not_matched_fields}]},
        spectra:encode(json, ?MODULE, exact_nil_key_map, #{undefined => <<"x">>})
    ).

encode_term_key_non_json_encodable_test() ->
    ?assertEqual(
        {ok, #{<<0:1>> => 0}},
        spectra:encode(json, ?MODULE, term_key_map, #{<<0:1>> => 0}, [pre_encoded])
    ).

encode_map_key_improper_val_raises_type_not_supported_test() ->
    ?assertError(
        {type_not_supported, _},
        spectra:encode(
            json,
            ?MODULE,
            map_key_improper_val_map,
            #{#{'' => {{}}} => [1, 1]},
            [pre_encoded]
        )
    ).

encode_mixed_literal_and_term_non_json_key_test() ->
    ?assertEqual(
        {ok, #{<<"name">> => <<"Alice">>, <<0:1>> => 1}},
        spectra:encode(
            json,
            ?MODULE,
            mixed_literal_and_term_key_map,
            #{name => <<"Alice">>, <<0:1>> => 1},
            [pre_encoded]
        )
    ).

encode_mixed_literal_and_float_key_collision_test() ->
    ?assertMatch(
        {error, [
            #sp_error{type = type_mismatch, ctx = #{message := <<"collides with literal field">>}}
        ]},
        spectra:encode(
            json,
            ?MODULE,
            mixed_literal_and_float_key_map,
            #{1.5 => 2},
            [pre_encoded]
        )
    ).
