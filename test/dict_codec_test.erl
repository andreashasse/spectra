-module(dict_codec_test).

-compile(nowarn_missing_spec).

-include_lib("eunit/include/eunit.hrl").
-include("../include/spectra.hrl").

dict_codec_test_() ->
    {foreach,
        fun() ->
            application:set_env(spectra, codecs, #{
                {dict, {type, dict, 2}} => spectra_dict_codec
            })
        end,
        fun(_) -> application:unset_env(spectra, codecs) end, [
            fun(_) -> fun encode_word_counts/0 end,
            fun(_) -> fun encode_empty_dict/0 end,
            fun(_) -> fun encode_non_dict_input/0 end,
            fun(_) -> fun encode_union_with_undefined/0 end,
            fun(_) -> fun encode_value_error_location/0 end,
            fun(_) -> fun decode_word_counts/0 end,
            fun(_) -> fun decode_empty_dict/0 end,
            fun(_) -> fun decode_type_error/0 end,
            fun(_) -> fun decode_non_map_input/0 end,
            fun(_) -> fun schema_word_counts/0 end,
            fun(_) -> fun roundtrip_word_counts/0 end,
            fun(_) -> fun wire_roundtrip_word_counts/0 end,
            fun(_) -> fun nested_encode/0 end,
            fun(_) -> fun nested_decode/0 end,
            fun(_) -> fun nested_encode_error_location/0 end,
            fun(_) -> fun nested_decode_error_location/0 end,
            fun(_) -> fun non_json_format_returns_continue/0 end
        ]}.

%% -----------------------------------------------------------------------
%% encode
%% -----------------------------------------------------------------------

encode_word_counts() ->
    D = dict:from_list([{<<"hello">>, 3}, {<<"world">>, 1}]),
    {ok, Json} = spectra:encode(json, dict_codec_module, word_counts, D, [pre_encoded]),
    ?assertMatch(#{<<"hello">> := 3, <<"world">> := 1}, Json).

encode_empty_dict() ->
    D = dict:new(),
    ?assertEqual(
        {ok, #{}},
        spectra:encode(json, dict_codec_module, word_counts, D, [pre_encoded])
    ).

encode_non_dict_input() ->
    ?assertMatch(
        {error, [
            #sp_error{
                type = type_mismatch,
                location = [],
                ctx = #{type := {type, dict, 2}, value := not_a_dict}
            }
        ]},
        spectra:encode(json, dict_codec_module, word_counts, not_a_dict, [pre_encoded])
    ),
    ?assertMatch(
        {error, [
            #sp_error{
                type = type_mismatch,
                location = [],
                ctx = #{type := {type, dict, 2}, value := #{<<"a">> := 1}}
            }
        ]},
        spectra:encode(json, dict_codec_module, word_counts, #{<<"a">> => 1}, [pre_encoded])
    ),
    ?assertMatch(
        {error, [
            #sp_error{
                type = type_mismatch,
                location = [],
                ctx = #{type := {type, dict, 2}, value := {dict, bad}}
            }
        ]},
        spectra:encode(json, dict_codec_module, word_counts, {dict, bad}, [pre_encoded])
    ).

encode_union_with_undefined() ->
    D = dict:from_list([{<<"hello">>, 3}]),
    ?assertEqual(
        {ok, null},
        spectra:encode(json, dict_codec_module, maybe_word_counts, undefined, [pre_encoded])
    ),
    ?assertEqual(
        {ok, #{<<"hello">> => 3}},
        spectra:encode(json, dict_codec_module, maybe_word_counts, D, [pre_encoded])
    ),
    ?assertMatch(
        {error, [#sp_error{type = no_match, location = []}]},
        spectra:encode(json, dict_codec_module, maybe_word_counts, 123, [pre_encoded])
    ).

encode_value_error_location() ->
    D = dict:from_list([{<<"hello">>, -1}]),
    ?assertMatch(
        {error, [#sp_error{type = type_mismatch, location = [<<"hello">>]}]},
        spectra:encode(json, dict_codec_module, word_counts, D, [pre_encoded])
    ).

%% -----------------------------------------------------------------------
%% decode
%% -----------------------------------------------------------------------

decode_word_counts() ->
    Json = #{<<"hello">> => 3, <<"world">> => 1},
    {ok, D} = spectra:decode(json, dict_codec_module, word_counts, Json, [pre_decoded]),
    ?assertEqual(3, dict:fetch(<<"hello">>, D)),
    ?assertEqual(1, dict:fetch(<<"world">>, D)).

decode_empty_dict() ->
    {ok, D} = spectra:decode(json, dict_codec_module, word_counts, #{}, [pre_decoded]),
    ?assertEqual(0, dict:size(D)).

decode_type_error() ->
    Json = #{<<"hello">> => <<"not_an_integer">>},
    ?assertMatch(
        {error, [#sp_error{type = type_mismatch, location = [<<"hello">>]}]},
        spectra:decode(json, dict_codec_module, word_counts, Json, [pre_decoded])
    ).

decode_non_map_input() ->
    ?assertMatch(
        {error, _},
        spectra:decode(json, dict_codec_module, word_counts, [1, 2, 3], [pre_decoded])
    ).

%% -----------------------------------------------------------------------
%% schema
%% -----------------------------------------------------------------------

schema_word_counts() ->
    Schema = json:decode(
        iolist_to_binary(spectra:schema(json_schema, dict_codec_module, word_counts))
    ),
    ?assertMatch(
        #{
            <<"type">> := <<"object">>,
            <<"additionalProperties">> := #{<<"type">> := <<"integer">>, <<"minimum">> := 0}
        },
        Schema
    ).

%% -----------------------------------------------------------------------
%% roundtrip
%% -----------------------------------------------------------------------

roundtrip_word_counts() ->
    D = dict:from_list([{<<"foo">>, 42}, {<<"bar">>, 7}]),
    {ok, Encoded} = spectra:encode(json, dict_codec_module, word_counts, D, [pre_encoded]),
    {ok, Decoded} = spectra:decode(json, dict_codec_module, word_counts, Encoded, [pre_decoded]),
    ?assertEqual(lists:sort(dict:to_list(D)), lists:sort(dict:to_list(Decoded))).

wire_roundtrip_word_counts() ->
    D = dict:from_list([{<<"foo">>, 42}, {<<"bar">>, 7}]),
    {ok, Encoded} = spectra:encode(json, dict_codec_module, word_counts, D),
    {ok, Decoded} = spectra:decode(
        json, dict_codec_module, word_counts, iolist_to_binary(Encoded)
    ),
    ?assertEqual(lists:sort(dict:to_list(D)), lists:sort(dict:to_list(Decoded))).

%% -----------------------------------------------------------------------
%% nested dict (dict:dict(binary(), dict:dict(binary(), integer())))
%% -----------------------------------------------------------------------

nested_encode() ->
    Inner = dict:from_list([{<<"x">>, 1}]),
    Outer = dict:from_list([{<<"a">>, Inner}]),
    {ok, Json} = spectra:encode(json, dict_codec_module, nested, Outer, [pre_encoded]),
    ?assertMatch(#{<<"a">> := #{<<"x">> := 1}}, Json).

nested_decode() ->
    Json = #{<<"a">> => #{<<"x">> => 1}},
    {ok, Outer} = spectra:decode(json, dict_codec_module, nested, Json, [pre_decoded]),
    Inner = dict:fetch(<<"a">>, Outer),
    ?assertEqual(1, dict:fetch(<<"x">>, Inner)).

nested_encode_error_location() ->
    Inner = dict:from_list([{<<"x">>, <<"bad">>}]),
    Outer = dict:from_list([{<<"a">>, Inner}]),
    ?assertMatch(
        {error, [#sp_error{type = type_mismatch, location = [<<"a">>, <<"x">>]}]},
        spectra:encode(json, dict_codec_module, nested, Outer, [pre_encoded])
    ).

nested_decode_error_location() ->
    Json = #{<<"a">> => #{<<"x">> => <<"bad">>}},
    ?assertMatch(
        {error, [#sp_error{type = type_mismatch, location = [<<"a">>, <<"x">>]}]},
        spectra:decode(json, dict_codec_module, nested, Json, [pre_decoded])
    ).

non_json_format_returns_continue() ->
    TypeInfo = spectra_abstract_code:types_in_module(dict_codec_module),
    Type = spectra_type_info:get_type(TypeInfo, word_counts, 0),
    Config = spectra:get_config(),
    D = dict:from_list([{<<"hello">>, 3}]),
    ?assertEqual(
        continue,
        spectra_dict_codec:encode(binary_string, TypeInfo, {type, dict, 2}, Type, D, Config)
    ),
    ?assertEqual(
        continue,
        spectra_dict_codec:decode(string, TypeInfo, {type, dict, 2}, Type, #{}, Config)
    ),
    ?assertEqual(
        continue,
        spectra_dict_codec:schema(openapi, TypeInfo, {type, dict, 2}, Type, Config)
    ),
    ?assertEqual(
        continue,
        spectra_dict_codec:encode(json, TypeInfo, {type, other, 0}, Type, D, Config)
    ),
    ?assertEqual(
        continue,
        spectra_dict_codec:decode(json, TypeInfo, {type, other, 0}, Type, #{}, Config)
    ),
    ?assertEqual(
        continue,
        spectra_dict_codec:schema(json_schema, TypeInfo, {type, other, 0}, Type, Config)
    ).
