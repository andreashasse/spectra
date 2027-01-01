-module(tuple_test).

-include_lib("eunit/include/eunit.hrl").

-include("../include/spectra_internal.hrl").

-compile([nowarn_unused_type]).

-type empty_tuple() :: {}.
-type tuple2() :: {integer(), atom()}.
-type tuple3() :: tuple().

-record(with_tuple, {id :: integer(), data :: tuple()}).

erl_abstract_code_parses_tuple_types_test() ->
    TypeInfo = spectra_abstract_code:types_in_module(?MODULE),
    EmptyTupleType = spectra_type_info:get_type(TypeInfo, empty_tuple, 0),
    ?assertEqual(#sp_tuple{fields = [], meta = #{name => {type, empty_tuple, 0}}}, EmptyTupleType),
    Tuple2Type = spectra_type_info:get_type(TypeInfo, tuple2, 0),
    ?assertEqual(
        #sp_tuple{
            fields =
                [#sp_simple_type{type = integer}, #sp_simple_type{type = atom}],
            meta = #{name => {type, tuple2, 0}}
        },
        Tuple2Type
    ),
    Tuple3Type = spectra_type_info:get_type(TypeInfo, tuple3, 0),
    ?assertEqual(#sp_tuple{fields = any, meta = #{name => {type, tuple3, 0}}}, Tuple3Type),
    {ok, WithTupleRecord} = spectra_type_info:find_record(TypeInfo, with_tuple),
    ?assertEqual(
        #sp_rec{
            name = with_tuple,
            fields =
                [
                    #sp_rec_field{
                        name = id,
                        binary_name = <<"id">>,
                        type = #sp_simple_type{type = integer},
                        missing = none
                    },
                    #sp_rec_field{
                        name = data,
                        binary_name = <<"data">>,
                        type = #sp_tuple{fields = any},
                        missing = none
                    }
                ],
            arity = 3,
            meta = #{name => {record, with_tuple}}
        },
        WithTupleRecord
    ).

spectra_json_handles_tuple_data_test() ->
    Tuple1 = {},
    Tuple2 = {42, hello},
    Tuple3 = {a},
    ?assertError(
        {type_not_supported, _},
        spectra:encode(json, ?MODULE, {type, empty_tuple, 0}, Tuple1, [pre_encoded])
    ),
    ?assertError(
        {type_not_supported, _},
        spectra:encode(json, ?MODULE, {type, tuple2, 0}, Tuple2, [pre_encoded])
    ),
    ?assertError(
        {type_not_supported, _},
        spectra:encode(json, ?MODULE, {type, tuple3, 0}, Tuple3, [pre_encoded])
    ).

spectra_json_handles_tuple_data_from_json_test() ->
    Data = <<"[]">>,
    ?assertError(
        {type_not_supported, _},
        spectra:decode(json, ?MODULE, {type, empty_tuple, 0}, Data, [pre_decoded])
    ),
    ?assertError(
        {type_not_supported, _},
        spectra:decode(json, ?MODULE, {type, tuple2, 0}, Data, [pre_decoded])
    ),
    ?assertError(
        {type_not_supported, _},
        spectra:decode(json, ?MODULE, {type, tuple3, 0}, Data, [pre_decoded])
    ).

spectra_json_error_on_record_with_tuple_field_test() ->
    Record = #with_tuple{id = 1, data = {}},
    ?assertError(
        {type_not_supported, _},
        spectra:encode(json, ?MODULE, {record, with_tuple}, Record, [pre_encoded])
    ).
