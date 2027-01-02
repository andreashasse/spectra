-module(stored_true_test).

-include_lib("eunit/include/eunit.hrl").

-compile(nowarn_unused_type).

-type consent() :: #{accepted := stored_true_codec:yes() | undefined}.
-type plain() :: #{accepted := true | undefined}.

decodes_both_forms_test() ->
    [
        ?assertEqual(
            {ok, #{accepted => Value}}, spectra:decode(json, ?MODULE, consent, Json)
        )
     || {Json, Value} <- [
            {~"{\"accepted\":true}", true},
            {~"{\"accepted\":\"true\"}", true},
            {~"{}", undefined}
        ]
    ].

rejects_other_values_test() ->
    [
        ?assertMatch({error, [_ | _]}, spectra:decode(json, ?MODULE, Type, Json))
     || {Type, Json} <- [
            {consent, ~"{\"accepted\":\"false\"}"},
            {consent, ~"{\"accepted\":false}"},
            {plain, ~"{\"accepted\":\"true\"}"}
        ]
    ].

encodes_boolean_test() ->
    {ok, Json} = spectra:encode(json, ?MODULE, consent, #{accepted => true}),
    ?assertEqual(~"{\"accepted\":true}", iolist_to_binary(Json)).

schema_is_the_same_as_without_codec_test() ->
    ?assertEqual(
        iolist_to_binary(spectra:schema(json_schema, ?MODULE, plain)),
        iolist_to_binary(spectra:schema(json_schema, ?MODULE, consent))
    ).
