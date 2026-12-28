-module(boolean_literal_test).

-include_lib("eunit/include/eunit.hrl").

-include("../include/spectra.hrl").
-include("../include/spectra_internal.hrl").

-compile(nowarn_unused_type).

-type only_true() :: true.
-type only_false() :: false.
-type bool_union() :: true | false.
-type true_or_one() :: true | 1.
-type only_nil() :: nil.
-type only_undefined() :: undefined.
-type only_empty_list() :: [].

encode_standalone_boolean_literals_test() ->
    ?assertMatch(
        {<<"true">>, {ok, true}, <<"false">>, {ok, false}},
        {
            encode_json(only_true, true),
            spectra:encode(json, ?MODULE, only_true, true, [pre_encoded]),
            encode_json(only_false, false),
            spectra:encode(json, ?MODULE, only_false, false, [pre_encoded])
        }
    ),
    ?assertMatch(
        {
            {error, [#sp_error{type = type_mismatch, ctx = #{value := false}}]},
            {error, [#sp_error{type = type_mismatch, ctx = #{value := true}}]},
            {error, [#sp_error{type = type_mismatch, ctx = #{value := <<"true">>}}]}
        },
        {
            spectra:encode(json, ?MODULE, only_true, false),
            spectra:encode(json, ?MODULE, only_false, true),
            spectra:encode(json, ?MODULE, only_true, <<"true">>)
        }
    ).

decode_standalone_boolean_literals_test() ->
    ?assertMatch(
        {
            {ok, true},
            {ok, false},
            {error, [#sp_error{type = type_mismatch, ctx = #{value := <<"true">>}}]},
            {error, [#sp_error{type = type_mismatch, ctx = #{value := <<"false">>}}]}
        },
        {
            spectra:decode(json, ?MODULE, only_true, <<"true">>),
            spectra:decode(json, ?MODULE, only_false, <<"false">>),
            spectra:decode(json, ?MODULE, only_true, <<"\"true\"">>),
            spectra:decode(json, ?MODULE, only_false, <<"\"false\"">>)
        }
    ).

decode_non_string_literals_reject_json_strings_test() ->
    ?assertMatch(
        {
            {ok, nil},
            {error, [#sp_error{type = type_mismatch, ctx = #{value := <<"nil">>}}]},
            {ok, undefined},
            {error, [#sp_error{type = type_mismatch, ctx = #{value := <<"undefined">>}}]},
            {ok, []},
            {error, [#sp_error{type = type_mismatch, ctx = #{value := <<"[]">>}}]}
        },
        {
            spectra:decode(json, ?MODULE, only_nil, <<"null">>),
            spectra:decode(json, ?MODULE, only_nil, <<"\"nil\"">>),
            spectra:decode(json, ?MODULE, only_undefined, <<"null">>),
            spectra:decode(json, ?MODULE, only_undefined, <<"\"undefined\"">>),
            spectra:decode(json, ?MODULE, only_empty_list, <<"[]">>),
            spectra:decode(json, ?MODULE, only_empty_list, <<"\"[]\"">>)
        }
    ).

boolean_literal_schema_validates_encoded_test() ->
    lists:foreach(
        fun({Type, Data, ExpectedJson}) ->
            Json = encode_json(Type, Data),
            ?assertEqual(ExpectedJson, Json),
            ?assertMatch({ok, _}, validate_against_schema(Type, Json))
        end,
        [
            {only_true, true, <<"true">>},
            {only_false, false, <<"false">>},
            {bool_union, true, <<"true">>},
            {bool_union, false, <<"false">>},
            {true_or_one, true, <<"true">>},
            {true_or_one, 1, <<"1">>}
        ]
    ).

boolean_union_mismatch_lists_boolean_allowed_values_test() ->
    ?assertMatch(
        {
            {error, [
                #sp_error{
                    type = type_mismatch,
                    ctx = #{value := <<"true">>, allowed_values := [true, false]}
                }
            ]},
            {error, [
                #sp_error{
                    type = type_mismatch,
                    ctx = #{value := <<"true">>, allowed_values := [true, 1]}
                }
            ]}
        },
        {
            spectra:decode(json, ?MODULE, bool_union, <<"\"true\"">>),
            spectra:decode(json, ?MODULE, true_or_one, <<"\"true\"">>)
        }
    ).

encode_json(Type, Data) ->
    {ok, IoData} = spectra:encode(json, ?MODULE, Type, Data),
    iolist_to_binary(IoData).

validate_against_schema(Type, JsonBin) ->
    #{} = Schema = spectra:schema(json_schema, ?MODULE, {type, Type, 0}, [pre_encoded]),
    JesseSchema = json:decode(iolist_to_binary(json:encode(maps:remove('$schema', Schema)))),
    jesse:validate_with_schema(JesseSchema, json:decode(JsonBin)).
