-module(native_record_test).

-include_lib("eunit/include/eunit.hrl").

-include("../include/spectra.hrl").

-define(TYPES, native_record_types).

%% #mod:name{} raises badrecord unless mod is already loaded.
-on_load(load_record_modules/0).

load_record_modules() ->
    code:ensure_modules_loaded([?TYPES, native_record_consumer, native_record_codec]).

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
            <<"tags">> => [a]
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

local_record_as_argument_to_remote_type_test() ->
    Json = [#{<<"x">> => 1, <<"y">> => 2}],
    Boxed = [#native_record_consumer:point{x = 1, y = 2}],
    ?assertEqual(
        {ok, Boxed},
        spectra:decode(json, native_record_consumer, boxed_point, Json, [pre_decoded])
    ),
    ?assertEqual(
        {ok, Json},
        spectra:encode(json, native_record_consumer, boxed_point, Boxed, [pre_encoded])
    ),
    ?assertMatch(
        #{type := <<"array">>, items := #{required := [<<"x">>, <<"y">>]}},
        spectra:schema(json_schema, native_record_consumer, boxed_point, [pre_encoded])
    ).

remote_record_as_argument_to_remote_type_test() ->
    Json = [#{<<"x">> => 1, <<"y">> => 2}],
    Boxed = [#native_record_types:point{x = 1, y = 2}],
    ?assertEqual(
        {ok, Boxed},
        spectra:decode(json, native_record_consumer, boxed_remote_point, Json, [pre_decoded])
    ),
    ?assertMatch(
        {error, [#sp_error{location = [1], type = type_mismatch}]},
        spectra:encode(
            json,
            native_record_consumer,
            boxed_remote_point,
            [#native_record_consumer:point{x = 1, y = 2}],
            [pre_encoded]
        )
    ).

remote_record_with_string_codec_as_map_key_test() ->
    ?assertMatch(
        #{type := <<"object">>, additionalProperties := #{type := <<"integer">>}},
        spectra:schema(json_schema, native_record_consumer, by_token, [pre_encoded])
    ),
    Map = #{#native_record_codec:token{value = <<"t">>} => 1},
    ?assertEqual(
        {ok, Map},
        spectra:decode(json, native_record_consumer, by_token, #{<<"t">> => 1}, [pre_decoded])
    ).

remote_record_without_codec_as_map_key_test() ->
    ?assertError(
        {type_not_supported, _},
        spectra:schema(json_schema, native_record_consumer, by_point, [pre_encoded])
    ).

only_uses_evaluated_defaults_test() ->
    ?assertEqual(
        {ok, native_record_types:make_defaults(1, undefined)},
        spectra:decode(json, ?TYPES, only_x, #{<<"x">> => 1, <<"sum">> => 7}, [pre_decoded])
    ).

decode_loads_defining_module_test() ->
    TypeInfo = spectra_abstract_code:types_in_module(?TYPES),
    code:purge(?TYPES),
    true = code:delete(?TYPES),
    ?assertNot(erlang:module_loaded(?TYPES)),
    {ok, Point} = spectra:decode(
        json, TypeInfo, point, #{<<"x">> => 1, <<"y">> => 2}, [pre_decoded]
    ),
    ?assertEqual(#native_record_types:point{x = 1, y = 2}, Point).

code_upgrade_test_() ->
    {setup, fun() -> ok end, fun(_) -> unload(nr_upgrade) end, fun code_upgrade/0}.

code_upgrade() ->
    OldTypeInfo = load_upgrade_module("x :: integer(), y = 2 :: integer()"),
    Old = nr_upgrade:make(1),
    ?assertEqual(
        {ok, #{<<"x">> => 1, <<"y">> => 2}},
        spectra:encode(json, OldTypeInfo, r, Old, [pre_encoded])
    ),
    lists:foreach(
        fun(Fields) ->
            NewTypeInfo = load_upgrade_module(Fields),
            ?assertMatch(
                {error, [#sp_error{type = type_mismatch, ctx = #{value := Old}}]},
                spectra:encode(json, NewTypeInfo, r, Old, [pre_encoded])
            ),
            ?assertError(
                {native_record_definition_mismatch, nr_upgrade, r, _, [x, y]},
                spectra:decode(json, OldTypeInfo, r, #{<<"x">> => 1, <<"y">> => 2}, [pre_decoded])
            )
        end,
        [
            "x :: integer(), z = 3 :: integer()",
            "x :: integer(), y = 2 :: integer(), z = 3 :: integer()",
            "x :: integer()"
        ]
    ),
    Reordered = load_upgrade_module("y = 2 :: integer(), x :: integer()"),
    ?assertEqual(
        {ok, #{<<"x">> => 1, <<"y">> => 2}},
        spectra:encode(json, Reordered, r, Old, [pre_encoded])
    ).

load_upgrade_module(Fields) ->
    Forms = forms(
        "-module(nr_upgrade).\n"
        "-export([make/1]).\n"
        "-record #r{" ++ Fields ++
            "}.\n"
            "make(X) -> #r{x = X}.\n"
    ),
    {ok, nr_upgrade, Beam} = compile:forms(Forms),
    unload(nr_upgrade),
    {module, nr_upgrade} = code:load_binary(nr_upgrade, "nr_upgrade.erl", Beam),
    spectra_abstract_code:types_in_forms(nr_upgrade, Forms).

unload(Module) ->
    code:purge(Module),
    code:delete(Module),
    code:purge(Module).

redefined_record_type_test() ->
    TypeInfo = spectra_abstract_code:types_in_forms(
        nr_redefined,
        forms(
            "-module(nr_redefined).\n"
            "-type record() :: #{a := integer()}.\n"
            "-type wrapper() :: [record()].\n"
        )
    ),
    ?assertEqual(
        {ok, [#{a => 1}]},
        spectra:decode(json, TypeInfo, wrapper, [#{<<"a">> => 1}], [pre_decoded])
    ).

record_ref_with_field_types_not_supported_test_() ->
    [
        ?_assertError(
            {not_supported, {native_record_field_types, native_record_types, point}},
            spectra_abstract_code:types_in_forms(nr_fields, forms(Source))
        )
     || Source <- [
            "-type t() :: #native_record_types:point{x :: 1..3}.\n",
            "-type t() :: [#native_record_types:point{x :: 1..3}].\n",
            "-import_record(native_record_types, [point]).\n"
            "-type t() :: #point{x :: 1..3}.\n"
        ]
    ].

same_name_tuple_and_native_record_test() ->
    Source =
        "-module(nr_same_name).\n"
        "-record(r, {a}).\n"
        "-record #r{a}.\n",
    {error, Errors, _} = compile:forms(forms(Source), [return_errors]),
    ?assert(lists:member({redefine_record, r}, [E || {_, Es} <- Errors, {_, erl_lint, E} <- Es])).

forms(Source) ->
    {ok, Tokens, _} = erl_scan:string(Source),
    parse_forms(Tokens).

parse_forms([]) ->
    [];
parse_forms(Tokens) ->
    {FormTokens, [Dot | Rest]} = lists:splitwith(fun(T) -> element(1, T) =/= dot end, Tokens),
    {ok, Form} = erl_parse:parse_form(FormTokens ++ [Dot]),
    [Form | parse_forms(Rest)].
