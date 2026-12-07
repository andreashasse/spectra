-module(native_record_test).

-include_lib("eunit/include/eunit.hrl").

-include("../include/spectra.hrl").

-define(TYPES, native_record_types).

encode_test() ->
    ?assertEqual(
        {ok, #{<<"x">> => 1, <<"y">> => 0}},
        spectra:encode(json, ?TYPES, {record, point}, #native_record_types:point{x = 1}, [
            pre_encoded
        ])
    ),
    ?assertEqual(
        {ok, #{<<"x">> => 1, <<"y">> => 2}},
        spectra:encode(json, ?TYPES, point, #native_record_types:point{x = 1, y = 2}, [
            pre_encoded
        ])
    ).

encode_nested_test() ->
    Shape = #native_record_types:shape{
        name = <<"s">>, origin = #native_record_types:point{x = 1, y = 2}, tags = [a]
    },
    ?assertEqual(
        {ok, #{
            <<"name">> => <<"s">>,
            <<"origin">> => #{<<"x">> => 1, <<"y">> => 2},
            <<"tags">> => [<<"a">>]
        }},
        spectra:encode(json, ?TYPES, shape, Shape, [pre_encoded])
    ).

encode_wrong_value_test() ->
    ?assertMatch(
        {error, [#sp_error{type = type_mismatch}]},
        spectra:encode(json, ?TYPES, point, {point, 1, 2}, [pre_encoded])
    ),
    ?assertMatch(
        {error, [#sp_error{type = type_mismatch}]},
        spectra:encode(json, ?TYPES, point, #{x => 1, y => 2}, [pre_encoded])
    ),
    ?assertMatch(
        {error, [#sp_error{type = type_mismatch}]},
        spectra:encode(json, ?TYPES, point, #native_record_consumer:point{x = 1, y = 2}, [
            pre_encoded
        ]),
        "A native record with the same name from another module is a different record"
    ),
    ?assertMatch(
        {error, [#sp_error{location = [x], type = type_mismatch}]},
        spectra:encode(json, ?TYPES, point, #native_record_types:point{x = not_int}, [
            pre_encoded
        ])
    ).

decode_test() ->
    ?assertEqual(
        {ok, #native_record_types:point{x = 1, y = 2}},
        spectra:decode(json, ?TYPES, point, <<"{\"x\": 1, \"y\": 2}">>)
    ),
    ?assertEqual(
        {ok, #native_record_types:shape{
            name = <<"s">>, origin = #native_record_types:point{x = 1, y = 2}, tags = []
        }},
        spectra:decode(
            json,
            ?TYPES,
            shape,
            #{<<"name">> => <<"s">>, <<"origin">> => #{<<"x">> => 1, <<"y">> => 2}, <<"tags">> => []},
            [pre_decoded]
        )
    ),
    ?assertEqual(
        {ok, undefined},
        spectra:decode(json, ?TYPES, maybe_point, null, [pre_decoded])
    ).

decode_invalid_test() ->
    ?assertMatch(
        {error, [#sp_error{location = [x], type = missing_data}]},
        spectra:decode(json, ?TYPES, point, #{<<"y">> => 2}, [pre_decoded])
    ),
    ?assertMatch(
        {error, [#sp_error{location = [y], type = type_mismatch}]},
        spectra:decode(json, ?TYPES, point, #{<<"x">> => 1, <<"y">> => <<"no">>}, [pre_decoded])
    ),
    ?assertMatch(
        {error, [#sp_error{type = type_mismatch}]},
        spectra:decode(json, ?TYPES, point, [1, 2], [pre_decoded])
    ).

decode_not_exported_record_test() ->
    {ok, Hidden} = spectra:decode(json, ?TYPES, {record, hidden}, #{<<"a">> => 1}, [pre_decoded]),
    ?assertEqual(native_record_types:make_hidden(1), Hidden),
    ?assertNot(records:is_exported(Hidden)),
    ?assertEqual(
        {ok, #{<<"a">> => 1}},
        spectra:encode(json, ?TYPES, {record, hidden}, Hidden, [pre_encoded])
    ).

decoded_record_is_exported_test() ->
    {ok, Point} = spectra:decode(json, ?TYPES, point, #{<<"x">> => 1, <<"y">> => 2}, [pre_decoded]),
    ?assert(records:is_exported(Point)).

schema_test() ->
    ?assertMatch(
        #{
            type := <<"object">>,
            properties := #{<<"x">> := #{type := <<"integer">>}, <<"y">> := #{type := <<"integer">>}},
            required := [<<"x">>, <<"y">>]
        },
        spectra:schema(json_schema, ?TYPES, point, [pre_encoded])
    ),
    ?assertMatch(
        #{properties := #{<<"origin">> := #{type := <<"object">>, required := [<<"x">>, <<"y">>]}}},
        spectra:schema(json_schema, ?TYPES, shape, [pre_encoded])
    ).

remote_ref_test() ->
    Line = #native_record_consumer:line{
        from = #native_record_types:point{x = 1, y = 2},
        to = #native_record_types:point{x = 3, y = 4}
    },
    Json = #{
        <<"from">> => #{<<"x">> => 1, <<"y">> => 2},
        <<"to">> => #{<<"x">> => 3, <<"y">> => 4}
    },
    ?assertEqual(
        {ok, Json}, spectra:encode(json, native_record_consumer, line, Line, [pre_encoded])
    ),
    ?assertEqual(
        {ok, Line}, spectra:decode(json, native_record_consumer, line, Json, [pre_decoded])
    ),
    ?assertEqual(
        {ok, #native_record_types:point{x = 1, y = 2}},
        spectra:decode(
            json, native_record_consumer, remote_point, #{<<"x">> => 1, <<"y">> => 2}, [
                pre_decoded
            ]
        )
    ),
    ?assertMatch(
        #{properties := #{<<"from">> := #{required := [<<"x">>, <<"y">>]}}},
        spectra:schema(json_schema, native_record_consumer, line, [pre_encoded])
    ).

remote_ref_invalid_test() ->
    ?assertMatch(
        {error, [#sp_error{location = [from, x], type = type_mismatch}]},
        spectra:decode(
            json,
            native_record_consumer,
            line,
            #{
                <<"from">> => #{<<"x">> => <<"1">>, <<"y">> => 2},
                <<"to">> => #{<<"x">> => 3, <<"y">> => 4}
            },
            [pre_decoded]
        )
    ),
    ?assertMatch(
        {error, [#sp_error{type = type_mismatch}]},
        spectra:encode(
            json,
            native_record_consumer,
            remote_point,
            #native_record_consumer:point{x = 1, y = 2},
            [pre_encoded]
        )
    ).

imported_record_test() ->
    Path = [#native_record_types:point{x = 1, y = 2}],
    Json = [#{<<"x">> => 1, <<"y">> => 2}],
    ?assertEqual({ok, Json}, spectra:encode(json, native_record_importer, path, Path, [pre_encoded])),
    ?assertEqual({ok, Path}, spectra:decode(json, native_record_importer, path, Json, [pre_decoded])),
    ?assertMatch(
        {error, [#sp_error{type = type_mismatch}]},
        spectra:encode(
            json, native_record_importer, path, [#native_record_consumer:point{x = 1, y = 2}], [
                pre_encoded
            ]
        )
    ).

any_native_record_type_not_supported_test() ->
    ?assertError(
        {type_not_supported, _},
        spectra:encode(json, ?TYPES, any_record, #native_record_types:point{x = 1}, [pre_encoded])
    ),
    ?assertError(
        {type_not_supported, _},
        spectra:decode(json, ?TYPES, any_record, #{}, [pre_decoded])
    ),
    ?assertError({type_not_supported, _}, spectra:schema(json_schema, ?TYPES, any_record)).

same_name_tuple_and_native_record_test() ->
    Source =
        "-module(nr_same_name).\n"
        "-record(r, {a}).\n"
        "-record #r{a}.\n",
    {ok, Tokens, _} = erl_scan:string(Source),
    Forms = [Form || {ok, Form} <- parse_forms(Tokens)],
    {error, Errors, _} = compile:forms(Forms, [return_errors]),
    ?assert(lists:member({redefine_record, r}, [E || {_, Es} <- Errors, {_, erl_lint, E} <- Es])).

parse_forms([]) ->
    [];
parse_forms(Tokens) ->
    {FormTokens, [Dot | Rest]} = lists:splitwith(fun(T) -> element(1, T) =/= dot end, Tokens),
    [erl_parse:parse_form(FormTokens ++ [Dot]) | parse_forms(Rest)].
