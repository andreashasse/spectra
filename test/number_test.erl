-module(number_test).

-include_lib("eunit/include/eunit.hrl").

-include("../include/spectra.hrl").
-include("../include/spectra_internal.hrl").

-compile(nowarn_unused_type).

-record(pos, {x :: float(), y :: float()}).
-record(float_box, {v :: float()}).
-record(int_box, {v :: integer()}).

-type number_data() :: #{name := string(), value := number()}.
-type my_float() :: float().
-type pos() :: #pos{}.
-type pos_or_undefined() :: #pos{} | undefined.
-type int_or_float() :: integer() | float().
-type float_or_int() :: float() | integer().
-type float_or_binary() :: float() | binary().
-type my_number() :: number().
-type my_integer() :: integer().
-type float_rec_or_int_rec() :: #float_box{} | #int_box{}.

%% Test function to validate number type
validate_number_test() ->
    % Test JSON conversion using to_json
    ValidIntegerData = #{name => "Integer", value => 42},
    ValidFloatData = #{name => "Float", value => 3.14},
    InvalidData = #{name => "Invalid", value => "not a number"},

    % Test with integer
    ?assertEqual(
        {ok, #{<<"name">> => <<"Integer">>, <<"value">> => 42}}, to_json(ValidIntegerData)
    ),

    % Test with float
    ?assertEqual({ok, #{<<"name">> => <<"Float">>, <<"value">> => 3.14}}, to_json(ValidFloatData)),

    % Test with invalid data
    {error, Errors} = to_json(InvalidData),
    ?assertMatch(
        [
            #sp_error{
                location = [value],
                type = type_mismatch,
                ctx = #{value := "not a number"}
            }
        ],
        Errors
    ),

    % Test JSON conversion using from_json
    ValidIntegerJson = #{<<"name">> => <<"Integer">>, <<"value">> => 42},
    ValidFloatJson = #{<<"name">> => <<"Float">>, <<"value">> => 3.14},
    InvalidJson = #{<<"name">> => <<"Invalid">>, <<"value">> => <<"not a number">>},

    % Test from_json with integer
    ?assertEqual({ok, #{name => "Integer", value => 42}}, from_json(ValidIntegerJson)),

    % Test from_json with float
    ?assertEqual({ok, #{name => "Float", value => 3.14}}, from_json(ValidFloatJson)),

    % Test from_json with invalid data
    {error, FromErrors} = from_json(InvalidJson),
    ?assertMatch(
        [
            #sp_error{
                location = [value],
                type = type_mismatch,
                ctx = #{value := <<"not a number">>}
            }
        ],
        FromErrors
    ).

-spec to_json(number_data()) -> {ok, json:encode_value()} | {error, [spectra:error()]}.
to_json(Data) ->
    spectra:encode(json, ?MODULE, {type, number_data, 0}, Data, [pre_encoded]).

-spec from_json(json:encode_value()) ->
    {ok, number_data()} | {error, [spectra:error()]}.
from_json(Json) ->
    spectra:decode(json, ?MODULE, {type, number_data, 0}, Json, [pre_decoded]).

float_decode_whole_numbers_test() ->
    ?assertEqual(
        {ok, #pos{x = 1.0, y = 2.5}},
        spectra:decode(json, ?MODULE, pos, <<"{\"x\":1,\"y\":2.5}">>)
    ),
    ?assertEqual(
        {ok, #pos{x = 0.0, y = -42.0}},
        spectra:decode(json, ?MODULE, pos, <<"{\"x\":0,\"y\":-42}">>)
    ),
    ?assertEqual(
        {ok, 3.14},
        spectra:decode(json, ?MODULE, my_float, <<"3.14">>)
    ),
    ?assertEqual(
        {ok, 1.0},
        spectra:decode(json, ?MODULE, my_float, 1, [pre_decoded])
    ).

float_decode_overflow_integer_test() ->
    HugePos = <<"1", (binary:copy(<<"0">>, 400))/binary>>,
    HugeNeg = <<"-1", (binary:copy(<<"0">>, 400))/binary>>,
    ?assertMatch(
        {error, [#sp_error{location = [], type = type_mismatch}]},
        spectra:decode(json, ?MODULE, my_float, HugePos)
    ),
    ?assertMatch(
        {error, [#sp_error{location = [], type = type_mismatch}]},
        spectra:decode(json, ?MODULE, my_float, HugeNeg)
    ).

float_decode_invalid_values_test() ->
    ?assertMatch(
        {error, [#sp_error{location = [], type = type_mismatch, ctx = #{value := <<"1.0">>}}]},
        spectra:decode(json, ?MODULE, my_float, <<"\"1.0\"">>)
    ),
    ?assertMatch(
        {error, [#sp_error{location = [], type = type_mismatch, ctx = #{value := true}}]},
        spectra:decode(json, ?MODULE, my_float, <<"true">>)
    ),
    ?assertMatch(
        {error, [#sp_error{location = [], type = type_mismatch, ctx = #{value := null}}]},
        spectra:decode(json, ?MODULE, my_float, <<"null">>)
    ).

float_encode_requires_erlang_float_test() ->
    ?assertEqual(
        {ok, 1.0},
        spectra:encode(json, ?MODULE, my_float, 1.0, [pre_encoded])
    ),
    ?assertMatch(
        {error, [#sp_error{location = [], type = type_mismatch, ctx = #{value := 1}}]},
        spectra:encode(json, ?MODULE, my_float, 1, [pre_encoded])
    ),
    ?assertEqual(
        {ok, 1},
        spectra:encode(json, ?MODULE, float_or_int, 1, [pre_encoded])
    ).

float_union_decode_test() ->
    ?assertEqual({ok, 1}, spectra:decode(json, ?MODULE, int_or_float, <<"1">>)),
    ?assertEqual({ok, 1.5}, spectra:decode(json, ?MODULE, int_or_float, <<"1.5">>)),
    ?assertEqual({ok, 1.0}, spectra:decode(json, ?MODULE, float_or_int, <<"1">>)),
    ?assertEqual({ok, 1.5}, spectra:decode(json, ?MODULE, float_or_int, <<"1.5">>)),
    ?assertEqual(
        {ok, #float_box{v = 3.0}},
        spectra:decode(json, ?MODULE, float_rec_or_int_rec, <<"{\"v\":3}">>)
    ),
    ?assertEqual(
        {ok, #float_box{v = 3.5}},
        spectra:decode(json, ?MODULE, float_rec_or_int_rec, <<"{\"v\":3.5}">>)
    ),
    ?assertEqual({ok, 1.0}, spectra:decode(json, ?MODULE, float_or_binary, <<"1">>)),
    ?assertEqual({ok, <<"hi">>}, spectra:decode(json, ?MODULE, float_or_binary, <<"\"hi\"">>)),
    ?assertEqual(
        {ok, #pos{x = 1.0, y = 2.5}},
        spectra:decode(json, ?MODULE, pos_or_undefined, <<"{\"x\":1,\"y\":2.5}">>)
    ).

with_float_decoding(Value, Tests) ->
    {setup,
        fun() ->
            Previous = application:get_env(spectra, float_decoding),
            ok = set_float_decoding(Value),
            Previous
        end,
        fun(Previous) -> ok = restore_float_decoding(Previous) end, Tests}.

set_float_decoding(unset) -> application:unset_env(spectra, float_decoding);
set_float_decoding(Value) -> application:set_env(spectra, float_decoding, Value).

restore_float_decoding(undefined) -> application:unset_env(spectra, float_decoding);
restore_float_decoding({ok, Value}) -> application:set_env(spectra, float_decoding, Value).

float_decoding_config_test_() ->
    [
        with_float_decoding(unset, [
            fun default_allows_integers_and_per_call_strict_rejects/0,
            fun per_call_option_works_with_type_info/0,
            fun per_call_option_combines_with_unknown_fields/0,
            fun per_call_invalid_float_decoding_raises_badarg/0,
            fun strings_default_allows_integers_and_per_call_strict_rejects/0
        ]),
        with_float_decoding(allow_integers, [
            fun default_allows_integers_and_per_call_strict_rejects/0,
            fun strings_default_allows_integers_and_per_call_strict_rejects/0
        ]),
        with_float_decoding(strict, [
            fun strict_setting_rejects_integers/0,
            fun strict_setting_allows_per_call_allow_integers/0,
            fun strict_setting_union_matches_integer_after_float/0,
            fun strings_strict_setting_and_per_call_allow_integers/0
        ]),
        with_float_decoding(bogus, [
            fun invalid_setting_raises_invalid_config/0
        ])
    ].

default_allows_integers_and_per_call_strict_rejects() ->
    ?assertEqual(
        {ok, #pos{x = 1.0, y = 2.5}},
        spectra:decode(json, ?MODULE, pos, <<"{\"x\":1,\"y\":2.5}">>)
    ),
    ?assertMatch(
        {error, [#sp_error{location = [x], type = type_mismatch, ctx = #{value := 1}}]},
        spectra:decode(json, ?MODULE, pos, <<"{\"x\":1,\"y\":2.5}">>, [{float_decoding, strict}])
    ),
    ?assertMatch(
        {error, [#sp_error{location = [], type = type_mismatch, ctx = #{value := 1}}]},
        spectra:decode(
            json, ?MODULE, my_float, 1, [pre_decoded, {float_decoding, strict}]
        )
    ),
    ?assertEqual(
        {ok, #pos{x = 1.0, y = 2.5}},
        spectra:decode(
            json, ?MODULE, pos, <<"{\"x\":1.0,\"y\":2.5}">>, [{float_decoding, strict}]
        )
    ).

per_call_option_works_with_type_info() ->
    TypeInfo = spectra_abstract_code:types_in_module(?MODULE),
    ?assertMatch(
        {error, [#sp_error{location = [x], type = type_mismatch, ctx = #{value := 1}}]},
        spectra:decode(json, TypeInfo, pos, <<"{\"x\":1,\"y\":2.5}">>, [{float_decoding, strict}])
    ).

per_call_option_combines_with_unknown_fields() ->
    Options = [{float_decoding, strict}, {unknown_fields, reject}],
    ?assertEqual(
        {ok, #pos{x = 1.0, y = 2.5}},
        spectra:decode(json, ?MODULE, pos, <<"{\"x\":1.0,\"y\":2.5}">>, Options)
    ),
    ?assertMatch(
        {error, [#sp_error{location = [x], type = type_mismatch}]},
        spectra:decode(json, ?MODULE, pos, <<"{\"x\":1,\"y\":2.5}">>, Options)
    ),
    ?assertMatch(
        {error, [#sp_error{location = [<<"z">>], type = unknown_field}]},
        spectra:decode(json, ?MODULE, pos, <<"{\"x\":1.0,\"y\":2.5,\"z\":1}">>, Options)
    ).

strict_setting_rejects_integers() ->
    ?assertMatch(
        {error, [#sp_error{location = [x], type = type_mismatch, ctx = #{value := 1}}]},
        spectra:decode(json, ?MODULE, pos, <<"{\"x\":1,\"y\":2.5}">>)
    ),
    ?assertEqual(
        {ok, #pos{x = 1.0, y = 2.5}},
        spectra:decode(json, ?MODULE, pos, <<"{\"x\":1.0,\"y\":2.5}">>)
    ).

strict_setting_allows_per_call_allow_integers() ->
    ?assertEqual(
        {ok, #pos{x = 1.0, y = 2.5}},
        spectra:decode(
            json, ?MODULE, pos, <<"{\"x\":1,\"y\":2.5}">>, [{float_decoding, allow_integers}]
        )
    ).

strict_setting_union_matches_integer_after_float() ->
    ?assertEqual({ok, 1}, spectra:decode(json, ?MODULE, float_or_int, <<"1">>)),
    ?assertEqual(
        {ok, 9007199254740993},
        spectra:decode(json, ?MODULE, float_or_int, <<"9007199254740993">>)
    ),
    ?assertEqual({ok, 1.5}, spectra:decode(json, ?MODULE, float_or_int, <<"1.5">>)),
    ?assertEqual(
        {ok, #int_box{v = 3}},
        spectra:decode(json, ?MODULE, float_rec_or_int_rec, <<"{\"v\":3}">>)
    ).

invalid_setting_raises_invalid_config() ->
    ?assertError(
        {invalid_config, float_decoding, bogus},
        spectra:decode(json, ?MODULE, my_float, <<"1.0">>)
    ),
    ?assertError(
        {invalid_config, float_decoding, bogus},
        spectra:decode(string, ?MODULE, my_float, "1.0")
    ).

per_call_invalid_float_decoding_raises_badarg() ->
    assert_float_decoding_badarg([{float_decoding, bogus}], <<"allow_integers or strict">>),
    assert_float_decoding_badarg([{float_decoding, undefined}], <<"allow_integers or strict">>),
    assert_float_decoding_badarg([float_decoding], <<"allow_integers or strict">>).

assert_float_decoding_badarg(Options, ExpectedMessage) ->
    Data = <<"{\"x\":1,\"y\":2.5,\"secret\":\"value\"}">>,
    try spectra:decode(json, ?MODULE, pos, Data, Options) of
        Result -> erlang:error({expected_badarg, Options, Result})
    catch
        error:badarg:Stacktrace ->
            [TopFrame | _] = Stacktrace,
            ?assertMatch({spectra, decode, 5, _}, TopFrame),
            ?assertNot(contains(TopFrame, Data)),
            #{5 := Message} = spectra:format_error(badarg, Stacktrace),
            ?assertNotEqual(nomatch, string:find(Message, ExpectedMessage)),
            Formatted = unicode:characters_to_binary(
                erl_error:format_exception(error, badarg, Stacktrace)
            ),
            ?assertNotEqual(nomatch, string:find(Formatted, ExpectedMessage))
    end.

contains(Term, Term) ->
    true;
contains(Term, Part) when is_tuple(Term) ->
    contains(tuple_to_list(Term), Part);
contains([Head | Tail], Part) ->
    contains(Head, Part) orelse contains(Tail, Part);
contains(Term, Part) when is_map(Term) ->
    contains(maps:to_list(Term), Part);
contains(_, _) ->
    false.

%% float() and number() in the `binary_string` and `string` formats

strings_default_allows_integers_and_per_call_strict_rejects() ->
    Strict = [{float_decoding, strict}],
    lists:foreach(
        fun({Input, Float}) ->
            assert_strings_decode({ok, Float}, my_float, Input, []),
            assert_strings_mismatch(float, my_float, Input, Strict)
        end,
        [
            {"1", 1.0},
            {"-3", -3.0},
            {"+3", 3.0},
            {"0", 0.0},
            {"9007199254740993", 9007199254740992.0}
        ]
    ),
    assert_strings_decode({ok, 1.0}, float_or_int, "1", []),
    assert_strings_decode({ok, 1}, float_or_int, "1", Strict),
    assert_strings_decode({ok, 1}, int_or_float, "1", []),
    assert_strings_decode({ok, 1.0}, float_or_binary, "1", []),
    assert_strings_decode({ok, <<"1">>}, float_or_binary, "1", Strict).

strings_strict_setting_and_per_call_allow_integers() ->
    assert_strings_mismatch(float, my_float, "1", []),
    assert_strings_decode({ok, 1.0}, my_float, "1.0", []),
    assert_strings_decode({ok, 1}, float_or_int, "1", []),
    assert_strings_decode({ok, 1.0}, my_float, "1", [{float_decoding, allow_integers}]).

strings_exponent_without_decimal_point_test() ->
    [
        begin
            assert_strings_decode({ok, Float}, Type, Input, [{float_decoding, Mode}]),
            ?assertEqual(Float, json:decode(list_to_binary(Input)))
        end
     || {Input, Float} <- [
            {"1e3", 1000.0}, {"1E-2", 0.01}, {"-1e+3", -1000.0}, {"0e0", 0.0}, {"1.5e3", 1500.0}
        ],
        Type <- [my_float, my_number, float_or_int, int_or_float],
        Mode <- [allow_integers, strict]
    ].

strings_number_keeps_integers_test() ->
    [
        assert_strings_decode({ok, Value}, my_number, Input, [{float_decoding, Mode}])
     || {Input, Value} <- [{"1", 1}, {"-3", -3}, {"1.0", 1.0}],
        Mode <- [allow_integers, strict]
    ].

strings_invalid_numbers_test() ->
    [
        assert_strings_mismatch(float, Type, Input, [{float_decoding, Mode}])
     || Input <- [
            "",
            " 1",
            "1 ",
            "1.",
            ".5",
            "abc",
            "NaN",
            "Infinity",
            "0x1",
            "1_000",
            "e3",
            "-e3",
            ".e3",
            "1.e3",
            "1e",
            "1e+",
            "1e3.5",
            "1e3e4",
            "1e 3",
            " 1e3",
            "1e3 ",
            "1+e3",
            "1e999",
            "-1e999",
            "1.0e999"
        ],
        Type <- [my_float, my_number],
        Mode <- [allow_integers, strict]
    ].

strings_out_of_range_integers_test() ->
    OutsideFloatRange = "1" ++ lists:duplicate(400, $0),
    assert_strings_mismatch(float, my_float, OutsideFloatRange, []),
    assert_strings_mismatch(float, my_float, "-" ++ OutsideFloatRange, []),
    assert_strings_decode(
        {ok, list_to_integer(OutsideFloatRange)}, my_number, OutsideFloatRange, []
    ),
    %% More digits than the VM supports in an integer (`system_limit`).
    OutsideIntegerRange = lists:duplicate(2_000_000, $1),
    assert_strings_mismatch(float, my_float, OutsideIntegerRange, []),
    assert_strings_mismatch(float, my_number, OutsideIntegerRange, []),
    assert_strings_mismatch(integer, my_integer, OutsideIntegerRange, []).

string_malformed_list_test() ->
    [
        ?assertMatch(
            {error, [
                #sp_error{type = type_mismatch, ctx = #{type := #sp_simple_type{type = float}}}
            ]},
            spectra:decode(string, ?MODULE, my_float, Input)
        )
     || Input <- [["1.0"], [$1 | $e], [$1, $e | $3], [$1, 960]]
    ].

assert_strings_decode(Expected, Type, Input, Options) ->
    ?assertEqual(
        Expected, spectra:decode(binary_string, ?MODULE, Type, list_to_binary(Input), Options)
    ),
    ?assertEqual(Expected, spectra:decode(string, ?MODULE, Type, Input, Options)).

assert_strings_mismatch(ErrorType, Type, Input, Options) ->
    [
        ?assertMatch(
            {error, [
                #sp_error{
                    type = type_mismatch,
                    ctx = #{type := #sp_simple_type{type = ErrorType}, value := Value}
                }
            ]},
            spectra:decode(Format, ?MODULE, Type, Value, Options)
        )
     || {Format, Value} <- [{binary_string, list_to_binary(Input)}, {string, Input}]
    ].
