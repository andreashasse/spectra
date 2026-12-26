-module(number_test).

-include_lib("eunit/include/eunit.hrl").

-include("../include/spectra.hrl").
-include("../include/spectra_internal.hrl").

-compile(nowarn_unused_type).

-record(pos, {x :: float(), y :: float()}).

-type number_data() :: #{name := string(), value := number()}.
-type my_float() :: float().
-type pos() :: #pos{}.
-type int_or_float() :: integer() | float().
-type float_or_int() :: float() | integer().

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
                type = type_mismatch,
                ctx =
                    #{
                        type := #sp_simple_type{type = number},
                        value := "not a number"
                    }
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
                type = type_mismatch,
                ctx =
                    #{
                        type := #sp_simple_type{type = number},
                        value := <<"not a number">>
                    }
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
        {error, [
            #sp_error{
                type = type_mismatch,
                ctx = #{type := #sp_simple_type{type = float}}
            }
        ]},
        spectra:decode(json, ?MODULE, my_float, HugePos)
    ),
    ?assertMatch(
        {error, [
            #sp_error{
                type = type_mismatch,
                ctx = #{type := #sp_simple_type{type = float}}
            }
        ]},
        spectra:decode(json, ?MODULE, my_float, HugeNeg)
    ).

float_decode_invalid_values_test() ->
    ?assertMatch(
        {error, [
            #sp_error{
                type = type_mismatch,
                ctx = #{type := #sp_simple_type{type = float}, value := <<"1.0">>}
            }
        ]},
        spectra:decode(json, ?MODULE, my_float, <<"\"1.0\"">>)
    ),
    ?assertMatch(
        {error, [
            #sp_error{
                type = type_mismatch,
                ctx = #{type := #sp_simple_type{type = float}, value := true}
            }
        ]},
        spectra:decode(json, ?MODULE, my_float, <<"true">>)
    ),
    ?assertMatch(
        {error, [
            #sp_error{
                type = type_mismatch,
                ctx = #{type := #sp_simple_type{type = float}, value := null}
            }
        ]},
        spectra:decode(json, ?MODULE, my_float, <<"null">>)
    ).

float_encode_requires_erlang_float_test() ->
    ?assertEqual(
        {ok, 1.0},
        spectra:encode(json, ?MODULE, my_float, 1.0, [pre_encoded])
    ),
    ?assertMatch(
        {error, [
            #sp_error{
                type = type_mismatch,
                ctx = #{type := #sp_simple_type{type = float}, value := 1}
            }
        ]},
        spectra:encode(json, ?MODULE, my_float, 1, [pre_encoded])
    ),
    ?assertEqual(
        {ok, 1},
        spectra:encode(json, ?MODULE, float_or_int, 1, [pre_encoded])
    ).

float_union_decode_test() ->
    ?assertEqual({ok, 1}, spectra:decode(json, ?MODULE, int_or_float, <<"1">>)),
    ?assertEqual({ok, 1.5}, spectra:decode(json, ?MODULE, int_or_float, <<"1.5">>)),
    ?assertEqual({ok, 1.0}, spectra:decode(json, ?MODULE, float_or_int, <<"1">>)).
