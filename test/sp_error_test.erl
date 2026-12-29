-module(sp_error_test).

-include_lib("eunit/include/eunit.hrl").
-include("../include/spectra.hrl").

-compile(nowarn_unused_type).

-type binary_int_map() :: #{binary() => integer()}.

append_location_binary_test() ->
    Err = sp_error:type_mismatch({type, binary_int_map, 0}, <<"bad">>),
    Located = sp_error:append_location(Err, <<"bad_key">>),
    ?assertMatch(#sp_error{location = [<<"bad_key">>], type = type_mismatch}, Located).

missing_data_binary_location_test() ->
    Err = sp_error:missing_data({type, binary_int_map, 0}, #{}, [<<"outer">>, <<"inner">>]),
    ?assertMatch(#sp_error{location = [<<"outer">>, <<"inner">>], type = missing_data}, Err).

binary_map_decode_error_has_binary_location_test() ->
    ?assertMatch(
        {error, [#sp_error{location = [<<"bad_key">>], type = type_mismatch}]},
        spectra:decode(json, ?MODULE, binary_int_map, #{<<"bad_key">> => <<"not_an_int">>}, [
            pre_decoded
        ])
    ).

binary_map_encode_error_has_binary_location_test() ->
    ?assertMatch(
        {error, [#sp_error{location = [<<"bad_key">>], type = type_mismatch}]},
        spectra:encode(json, ?MODULE, binary_int_map, #{<<"bad_key">> => <<"not_an_int">>}, [
            pre_encoded
        ])
    ).
