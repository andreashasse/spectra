-module(quoted_boolean_test).

-include_lib("eunit/include/eunit.hrl").

-compile(nowarn_unused_type).

-type yes() :: #{v := quoted_boolean_codec:yes() | undefined}.
-type no() :: #{v := quoted_boolean_codec:no() | undefined}.
-type either() :: #{v := quoted_boolean_codec:yes() | quoted_boolean_codec:no()}.
-type plain_yes() :: #{v := true | undefined}.
-type plain_no() :: #{v := false | undefined}.

decodes_both_forms_test() ->
    [
        ?assertEqual({ok, #{v => Value}}, spectra:decode(json, ?MODULE, Type, Json))
     || {Type, Json, Value} <- [
            {yes, ~"{\"v\":true}", true},
            {yes, ~"{\"v\":\"true\"}", true},
            {yes, ~"{}", undefined},
            {no, ~"{\"v\":false}", false},
            {no, ~"{\"v\":\"false\"}", false},
            {no, ~"{}", undefined},
            {either, ~"{\"v\":\"true\"}", true},
            {either, ~"{\"v\":\"false\"}", false}
        ]
    ].

rejects_other_values_test() ->
    [
        ?assertMatch({error, [_ | _]}, spectra:decode(json, ?MODULE, Type, Json))
     || {Type, Json} <- [
            {yes, ~"{\"v\":\"false\"}"},
            {yes, ~"{\"v\":false}"},
            {no, ~"{\"v\":\"true\"}"},
            {no, ~"{\"v\":true}"},
            {plain_yes, ~"{\"v\":\"true\"}"},
            {plain_no, ~"{\"v\":\"false\"}"}
        ]
    ].

encodes_boolean_test() ->
    [
        begin
            {ok, Json} = spectra:encode(json, ?MODULE, Type, #{v => Value}),
            ?assertEqual(Expected, iolist_to_binary(Json))
        end
     || {Type, Value, Expected} <- [
            {yes, true, ~"{\"v\":true}"},
            {no, false, ~"{\"v\":false}"}
        ]
    ].

schema_is_the_same_as_without_codec_test() ->
    [
        ?assertEqual(
            iolist_to_binary(spectra:schema(json_schema, ?MODULE, Plain)),
            iolist_to_binary(spectra:schema(json_schema, ?MODULE, Type))
        )
     || {Type, Plain} <- [{yes, plain_yes}, {no, plain_no}]
    ].
