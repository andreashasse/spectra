-module(nil_json_test).

-include_lib("eunit/include/eunit.hrl").

-compile([nowarn_missing_spec, nowarn_unused_type]).

-type any_term() :: term().
-type an_atom() :: atom().
-type atoms() :: [atom()].
-type atom_keys() :: #{atom() => atom()}.

encode(Module, Type, Data) ->
    {ok, Json} = spectra:encode(json, Module, Type, Data),
    iolist_to_binary(Json).

nil_in_codec_output_is_null_test() ->
    ?assertEqual(<<"{\"a\":null}">>, encode(nil_json_codec_module, t, #{<<"a">> => nil})),
    ?assertEqual(
        <<"{\"a\":[1,{\"b\":null}]}">>,
        encode(nil_json_codec_module, t, #{<<"a">> => [1, #{b => nil}]})
    ).

nil_in_term_is_null_test() ->
    ?assertEqual(<<"null">>, encode(?MODULE, any_term, nil)),
    ?assertEqual(<<"{\"a\":[null,true]}">>, encode(?MODULE, any_term, #{a => [nil, true]})).

nil_map_key_keeps_its_name_test() ->
    ?assertEqual(<<"{\"nil\":null}">>, encode(?MODULE, any_term, #{nil => nil})).

%% The schema of atom() is a string, and null does not decode as an atom.
nil_atom_round_trips_test() ->
    ?assertEqual(<<"\"nil\"">>, encode(?MODULE, an_atom, nil)),
    lists:foreach(
        fun({Type, Data}) ->
            ?assertEqual(
                {ok, Data}, spectra:decode(json, ?MODULE, Type, encode(?MODULE, Type, Data))
            )
        end,
        [{an_atom, nil}, {atoms, [nil, ok]}, {atom_keys, #{nil => nil}}]
    ).

nil_in_schema_is_null_test() ->
    Schema = json:decode(iolist_to_binary(spectra:schema(json_schema, nil_json_codec_module, t))),
    ?assertMatch(#{<<"examples">> := [#{<<"a">> := null}]}, Schema).
