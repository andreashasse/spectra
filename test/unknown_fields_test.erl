-module(unknown_fields_test).

-include_lib("eunit/include/eunit.hrl").
-include("../include/spectra.hrl").
-include("../include/spectra_internal.hrl").

-compile(nowarn_unused_type).

-define(SKIP_IF_NO_ELIXIR(Body),
    case code:is_loaded('Elixir.TestUserStruct') of
        false ->
            case code:load_file('Elixir.TestUserStruct') of
                {error, _} -> ok;
                {module, _} -> Body
            end;
        {file, _} ->
            Body
    end
).

-record(user, {user_id :: binary(), display_name :: binary()}).
-type user() :: #user{}.

-type square() :: #{type := square, side := number()}.
-type circle() :: #{type := circle, radius := number()}.
-type shape() :: square() | circle().

-type with_optional() :: #{
    name := binary(),
    nickname := binary() | undefined,
    bio => binary()
}.
-record(with_opt_rec, {name :: binary(), nickname :: binary() | undefined}).
-type with_opt_rec() :: #with_opt_rec{}.

-record(outer, {user :: user(), meta :: #{label := binary()}}).
-type outer() :: #outer{}.
-type user_list() :: #{items := [user()]}.

-type empty_map() :: #{}.
-type generic_map() :: map().
-type any_value_map() :: #{binary() => term()}.
-type typed_map() :: #{binary() => integer()}.
-type mixed_map() :: #{name := binary(), binary() => integer()}.
-type constrained_key_map() :: #{color | size => binary()}.
-type mixed_constrained_key_map() :: #{name := binary(), (color | size) => integer()}.
-type mixed_nonempty_key_map() :: #{name := binary(), nonempty_binary() => integer()}.
-type mixed_constrained_and_unconstrained_map() :: #{
    name := binary(), (color | size) => integer(), binary() => binary()
}.
-type atom_key_map() :: #{atom() => binary()}.
-type int_key_map() :: #{1 := binary()}.
-type dup_literal_map() :: #{1 := integer(), '1' := integer()}.
-type large_map() :: #{
    k1 := integer(),
    k2 := integer(),
    k3 := integer(),
    k4 := integer(),
    k5 := integer(),
    k6 := integer(),
    k7 := integer(),
    k8 := integer(),
    k9 := integer(),
    k10 := integer(),
    k11 := integer(),
    k12 := integer(),
    k13 := integer(),
    k14 := integer(),
    k15 := integer(),
    k16 := integer(),
    k17 := integer(),
    k18 := integer()
}.
-type large_dup_map() :: #{
    1 := integer(),
    '1' := integer(),
    k2 := integer(),
    k3 := integer(),
    k4 := integer(),
    k5 := integer(),
    k6 := integer(),
    k7 := integer(),
    k8 := integer(),
    k9 := integer(),
    k10 := integer(),
    k11 := integer(),
    k12 := integer(),
    k13 := integer(),
    k14 := integer(),
    k15 := integer(),
    k16 := integer(),
    k17 := integer()
}.

-spectra(#{field_aliases => #{user_id => <<"userId">>, display_name => <<"displayName">>}}).
-type aliased_user() :: #user{}.

-spectra(#{only => [user_id]}).
-type only_user_rec() :: #user{}.

-spectra(#{only => [type]}).
-type only_square() :: square().

-type subset_union() :: #{a := integer()} | #{a := integer(), b := integer()}.
-type empty_or_user() :: #{} | user().
-type user_dict() :: dict:dict(binary(), user()).

with_env(Key, Value, Tests) ->
    {setup,
        fun() ->
            Previous = application:get_env(spectra, Key),
            case Value of
                unset -> application:unset_env(spectra, Key);
                _ -> application:set_env(spectra, Key, Value)
            end,
            Previous
        end,
        fun
            (undefined) -> application:unset_env(spectra, Key);
            ({ok, OldValue}) -> application:set_env(spectra, Key, OldValue)
        end, Tests}.

decode(Type, Data) ->
    spectra:decode(json, ?MODULE, Type, Data, [pre_decoded]).

decode(Type, Data, Options) ->
    spectra:decode(json, ?MODULE, Type, Data, [pre_decoded | Options]).

schema(Type) ->
    spectra:schema(json_schema, ?MODULE, Type, [pre_encoded]).

schema(Type, Options) ->
    spectra:schema(json_schema, ?MODULE, Type, [pre_encoded | Options]).

jesse_validate(Schema, Json) ->
    JesseSchema = json:decode(iolist_to_binary(json:encode(maps:remove('$schema', Schema)))),
    jesse:validate_with_schema(JesseSchema, Json).

validate_openapi(Spec) ->
    case openapi_validator_helper:validate_openapi_3_1(Spec) of
        ok -> ok;
        {skip, Reason} -> io:format("Skipping OpenAPI validation: ~ts~n", [Reason]);
        {error, {validation_failed, Output}} -> erlang:error({openapi_validation_failed, Output})
    end.

openapi_spec() ->
    Endpoint = lists:foldl(
        fun({Status, Type}, Acc) ->
            spectra_openapi:add_response(
                Acc,
                spectra_openapi:response_with_body(
                    spectra_openapi:response(Status, <<"ok">>), ?MODULE, Type
                )
            )
        end,
        spectra_openapi:with_request_body(
            spectra_openapi:endpoint(post, <<"/users">>), ?MODULE, {record, user}
        ),
        [{200, square}, {201, typed_map}]
    ),
    {ok, Spec} = spectra_openapi:endpoints_to_openapi(
        #{title => <<"Unknown Fields">>, version => <<"1.0.0">>}, [Endpoint], [pre_encoded]
    ),
    Spec.

default_test_() ->
    [
        with_env(unknown_fields, unset, [
            fun default_config_is_ignore/0,
            fun ignore_accepts_extra_keys_on_decode/0,
            fun ignore_schema_omits_additional_properties/0,
            fun ignore_openapi_omits_additional_properties/0,
            fun per_call_reject_overrides_ignore/0
        ]),
        with_env(unknown_fields, ignore, [
            fun ignore_accepts_extra_keys_on_decode/0,
            fun ignore_schema_omits_additional_properties/0,
            fun ignore_openapi_omits_additional_properties/0,
            fun per_call_reject_overrides_ignore/0
        ])
    ].

default_config_is_ignore() ->
    ?assertEqual(ignore, (spectra:get_config())#sp_config.unknown_fields).

ignore_accepts_extra_keys_on_decode() ->
    UserJson = <<"{\"user_id\":\"u1\",\"display_name\":\"A\",\"is_admin\":true}">>,
    ?assertEqual(
        {ok, #user{user_id = <<"u1">>, display_name = <<"A">>}},
        spectra:decode(json, ?MODULE, user, UserJson)
    ),
    SquareJson = <<"{\"type\":\"square\",\"side\":1,\"x\":2}">>,
    ?assertEqual(
        {ok, #{type => square, side => 1}},
        spectra:decode(json, ?MODULE, square, SquareJson)
    ),
    ?assertEqual({ok, #{}}, decode(empty_map, #{<<"x">> => 1})),
    ?assertEqual(
        {ok, #{color => <<"red">>}},
        decode(constrained_key_map, #{<<"color">> => <<"red">>, <<"extra">> => <<"x">>})
    ),
    ?assertEqual(
        {ok, #{name => <<"n">>}},
        decode(mixed_constrained_key_map, #{<<"name">> => <<"n">>, <<"other">> => 1})
    ),
    ?assertEqual({ok, #{a => 1}}, decode(subset_union, #{<<"a">> => 1, <<"b">> => 2})).

ignore_schema_omits_additional_properties() ->
    UserSchema = schema(user),
    SquareSchema = schema(square),
    EmptySchema = schema(empty_map),
    TypedSchema = schema(typed_map),
    MixedSchema = schema(mixed_map),
    MixedConstrainedSchema = schema(mixed_constrained_key_map),
    ?assertNot(maps:is_key(additionalProperties, UserSchema)),
    ?assertNot(maps:is_key(additionalProperties, SquareSchema)),
    ?assertNot(maps:is_key(additionalProperties, EmptySchema)),
    ?assertNot(maps:is_key(propertyNames, MixedConstrainedSchema)),
    ?assertMatch(#{additionalProperties := #{type := <<"integer">>}}, TypedSchema),
    ?assertMatch(#{additionalProperties := #{type := <<"integer">>}}, MixedSchema),
    lists:foreach(
        fun json_schema_validator_helper:validate_or_skip/1,
        [UserSchema, SquareSchema, EmptySchema, TypedSchema, MixedSchema, MixedConstrainedSchema]
    ),
    ?assertMatch(
        {ok, _},
        jesse_validate(UserSchema, #{
            <<"user_id">> => <<"u1">>,
            <<"display_name">> => <<"A">>,
            <<"is_admin">> => true
        })
    ),
    ?assertMatch(
        {ok, _},
        jesse_validate(SquareSchema, #{<<"type">> => <<"square">>, <<"side">> => 1, <<"x">> => 2})
    ).

ignore_openapi_omits_additional_properties() ->
    Spec = openapi_spec(),
    #{<<"components">> := #{<<"schemas">> := Components}} = Spec,
    #{
        <<"User">> := UserSchema,
        <<"Square0">> := SquareSchema,
        <<"TypedMap0">> := TypedMapSchema
    } = Components,
    ?assertNot(maps:is_key(additionalProperties, UserSchema)),
    ?assertNot(maps:is_key(additionalProperties, SquareSchema)),
    ?assertMatch(#{additionalProperties := #{type := <<"integer">>}}, TypedMapSchema),
    validate_openapi(Spec).

per_call_reject_overrides_ignore() ->
    TypeInfo = spectra_abstract_code:types_in_module(?MODULE),
    UserJson = <<"{\"user_id\":\"u1\",\"display_name\":\"A\",\"is_admin\":true}">>,
    ?assertMatch(
        {error, [
            #sp_error{location = [<<"is_admin">>], type = unknown_field, ctx = #{value := true}}
        ]},
        spectra:decode(json, ?MODULE, user, UserJson, [{unknown_fields, reject}])
    ),
    ?assertMatch(
        {error, [
            #sp_error{location = [<<"is_admin">>], type = unknown_field, ctx = #{value := true}}
        ]},
        spectra:decode(
            json,
            TypeInfo,
            user,
            #{<<"user_id">> => <<"u1">>, <<"display_name">> => <<"A">>, <<"is_admin">> => true},
            [pre_decoded, {unknown_fields, reject}]
        )
    ),
    ?assertMatch(
        #{additionalProperties := false},
        schema(user, [{unknown_fields, reject}])
    ),
    ?assertMatch(
        #{additionalProperties := false},
        spectra:schema(json_schema, TypeInfo, square, [pre_encoded, {unknown_fields, reject}])
    ),
    EncodedSchema = spectra:schema(json_schema, ?MODULE, user, [{unknown_fields, reject}]),
    ?assertMatch(
        #{<<"additionalProperties">> := false},
        json:decode(iolist_to_binary(EncodedSchema))
    ).

reject_test_() ->
    with_env(unknown_fields, reject, [
        fun reject_issue_212_repro/0,
        fun reject_valid_payloads_including_optional_and_nullable/0,
        fun reject_multiple_unknown_keys_sorted_without_creating_atoms/0,
        fun reject_missing_required_reports_missing_data/0,
        fun reject_nested_objects_locations_and_schema/0,
        fun reject_empty_map_and_generic_map/0,
        fun reject_typed_and_constrained_key_maps/0,
        fun reject_integer_key_literal_map/0,
        fun reject_duplicate_and_large_literal_maps/0,
        fun reject_field_aliases/0,
        fun reject_only_filtered_record_and_map/0,
        fun reject_unions_and_disambiguation/0,
        fun reject_elixir_struct/0,
        fun reject_openapi_emits_additional_properties_false/0,
        fun per_call_ignore_overrides_reject/0
    ]).

reject_issue_212_repro() ->
    UserJson = <<"{\"user_id\":\"u1\",\"display_name\":\"A\",\"is_admin\":true}">>,
    ?assertMatch(
        {error, [
            #sp_error{
                location = [<<"is_admin">>],
                type = unknown_field,
                ctx = #{value := true}
            }
        ]},
        spectra:decode(json, ?MODULE, user, UserJson)
    ),
    UserSchema = schema(user),
    ?assertMatch(#{additionalProperties := false}, UserSchema),
    json_schema_validator_helper:validate_or_skip(UserSchema),
    ?assertMatch(
        {ok, _},
        jesse_validate(UserSchema, #{<<"user_id">> => <<"u1">>, <<"display_name">> => <<"A">>})
    ),
    ?assertMatch(
        {error, _},
        jesse_validate(UserSchema, #{
            <<"user_id">> => <<"u1">>,
            <<"display_name">> => <<"A">>,
            <<"is_admin">> => true
        })
    ),

    SquareJson = <<"{\"type\":\"square\",\"side\":1,\"x\":2}">>,
    ?assertMatch(
        {error, [
            #sp_error{
                location = [<<"x">>],
                type = unknown_field,
                ctx = #{value := 2}
            }
        ]},
        spectra:decode(json, ?MODULE, square, SquareJson)
    ),
    SquareSchema = schema(square),
    ?assertMatch(#{additionalProperties := false}, SquareSchema),
    json_schema_validator_helper:validate_or_skip(SquareSchema),
    ?assertMatch(
        {ok, _},
        jesse_validate(SquareSchema, #{<<"type">> => <<"square">>, <<"side">> => 1})
    ),
    ?assertMatch(
        {error, _},
        jesse_validate(SquareSchema, #{<<"type">> => <<"square">>, <<"side">> => 1, <<"x">> => 2})
    ).

reject_valid_payloads_including_optional_and_nullable() ->
    ?assertEqual(
        {ok, #{name => <<"Ann">>, nickname => undefined}},
        decode(with_optional, #{<<"name">> => <<"Ann">>})
    ),
    ?assertEqual(
        {ok, #{name => <<"Ann">>, nickname => undefined, bio => <<"hi">>}},
        decode(with_optional, #{
            <<"name">> => <<"Ann">>, <<"nickname">> => null, <<"bio">> => <<"hi">>
        })
    ),
    ?assertEqual(
        {ok, #with_opt_rec{name = <<"Ann">>, nickname = undefined}},
        decode(with_opt_rec, #{<<"name">> => <<"Ann">>})
    ),
    ?assertEqual(
        {ok, #with_opt_rec{name = <<"Ann">>, nickname = undefined}},
        decode(with_opt_rec, #{<<"name">> => <<"Ann">>, <<"nickname">> => null})
    ).

reject_multiple_unknown_keys_sorted_without_creating_atoms() ->
    KeyA = <<"spectra_nonexistent_unknown_a_212_test">>,
    KeyB = <<"spectra_nonexistent_unknown_b_212_test">>,
    ?assertError(badarg, binary_to_existing_atom(KeyA, utf8)),
    ?assertError(badarg, binary_to_existing_atom(KeyB, utf8)),
    Result = decode(user, #{
        <<"user_id">> => <<"u1">>,
        <<"display_name">> => <<"A">>,
        KeyB => 2,
        KeyA => 1
    }),
    ?assertMatch(
        {error, [
            #sp_error{location = [KeyA], type = unknown_field, ctx = #{value := 1}},
            #sp_error{location = [KeyB], type = unknown_field, ctx = #{value := 2}}
        ]},
        Result
    ),
    ?assertError(badarg, binary_to_existing_atom(KeyA, utf8)),
    ?assertError(badarg, binary_to_existing_atom(KeyB, utf8)).

reject_missing_required_reports_missing_data() ->
    ?assertMatch(
        {error, [#sp_error{location = [display_name], type = missing_data}]},
        decode(user, #{<<"user_id">> => <<"u1">>, <<"extra">> => 1})
    ).

reject_nested_objects_locations_and_schema() ->
    ?assertMatch(
        {error, [
            #sp_error{location = [meta, <<"extra">>], type = unknown_field, ctx = #{value := 1}}
        ]},
        decode(outer, #{
            <<"user">> => #{<<"user_id">> => <<"u1">>, <<"display_name">> => <<"A">>},
            <<"meta">> => #{<<"label">> => <<"ok">>, <<"extra">> => 1}
        })
    ),
    ?assertMatch(
        {error, [
            #sp_error{location = [items, 2, <<"extra">>], type = unknown_field, ctx = #{value := 9}}
        ]},
        decode(user_list, #{
            <<"items">> => [
                #{<<"user_id">> => <<"u1">>, <<"display_name">> => <<"A">>},
                #{
                    <<"user_id">> => <<"u2">>,
                    <<"display_name">> => <<"B">>,
                    <<"extra">> => 9
                }
            ]
        })
    ),
    OuterSchema = schema(outer),
    ?assertMatch(
        #{
            additionalProperties := false,
            properties := #{
                <<"user">> := #{additionalProperties := false},
                <<"meta">> := #{additionalProperties := false}
            }
        },
        OuterSchema
    ),
    json_schema_validator_helper:validate_or_skip(OuterSchema),
    ?assertMatch(
        {error, _},
        jesse_validate(OuterSchema, #{
            <<"user">> => #{<<"user_id">> => <<"u1">>, <<"display_name">> => <<"A">>},
            <<"meta">> => #{<<"label">> => <<"ok">>, <<"extra">> => 1}
        })
    ),
    ?assertMatch(
        {ok, _},
        jesse_validate(OuterSchema, #{
            <<"user">> => #{<<"user_id">> => <<"u1">>, <<"display_name">> => <<"A">>},
            <<"meta">> => #{<<"label">> => <<"ok">>}
        })
    ).

reject_empty_map_and_generic_map() ->
    ?assertEqual({ok, #{}}, spectra:decode(json, ?MODULE, empty_map, <<"{}">>)),
    ?assertMatch(
        {error, [#sp_error{location = [<<"x">>], type = unknown_field, ctx = #{value := 1}}]},
        spectra:decode(json, ?MODULE, empty_map, <<"{\"x\":1}">>)
    ),
    ?assertEqual(
        #{
            '$schema' => <<"https://json-schema.org/draft/2020-12/schema">>,
            type => <<"object">>,
            additionalProperties => false
        },
        schema(empty_map)
    ),
    ?assertEqual(
        {ok, #{<<"x">> => 1}},
        spectra:decode(json, ?MODULE, generic_map, <<"{\"x\":1}">>)
    ),
    ?assertEqual(
        {ok, #{<<"x">> => 1}},
        spectra:decode(json, ?MODULE, any_value_map, <<"{\"x\":1}">>)
    ),
    ?assertEqual(
        #{
            '$schema' => <<"https://json-schema.org/draft/2020-12/schema">>,
            type => <<"object">>,
            additionalProperties => true
        },
        schema(any_value_map)
    ).

reject_typed_and_constrained_key_maps() ->
    ?assertEqual(
        {ok, #{<<"a">> => 1, <<"b">> => 2}},
        spectra:decode(json, ?MODULE, typed_map, <<"{\"a\":1,\"b\":2}">>)
    ),
    ?assertEqual(
        {ok, #{name => <<"Ann">>, <<"a">> => 1}},
        spectra:decode(json, ?MODULE, mixed_map, <<"{\"name\":\"Ann\",\"a\":1}">>)
    ),
    ?assertMatch(
        #{additionalProperties := #{type := <<"integer">>}},
        schema(typed_map)
    ),
    ?assertMatch(
        #{additionalProperties := #{type := <<"integer">>}},
        schema(mixed_map)
    ),
    ?assertMatch(
        {error, [
            #sp_error{location = [<<"extra">>], type = unknown_field, ctx = #{value := <<"x">>}}
        ]},
        decode(constrained_key_map, #{<<"color">> => <<"red">>, <<"extra">> => <<"x">>})
    ),
    MixedConstrainedSchema = schema(mixed_constrained_key_map),
    ?assertMatch(
        #{
            propertyNames := #{
                anyOf := [
                    #{enum := [<<"name">>]},
                    #{type := <<"string">>, enum := [<<"color">>, <<"size">>]}
                ]
            },
            additionalProperties := #{type := <<"integer">>}
        },
        MixedConstrainedSchema
    ),
    json_schema_validator_helper:validate_or_skip(MixedConstrainedSchema),
    ValidMixedConstrained = #{<<"name">> => <<"n">>, <<"color">> => 1},
    InvalidMixedConstrained = #{<<"name">> => <<"n">>, <<"other">> => 1},
    ?assertEqual(
        {ok, #{name => <<"n">>, color => 1}},
        decode(mixed_constrained_key_map, ValidMixedConstrained)
    ),
    ?assertMatch({ok, _}, jesse_validate(MixedConstrainedSchema, ValidMixedConstrained)),
    ?assertMatch(
        {error, [
            #sp_error{location = [<<"other">>], type = unknown_field, ctx = #{value := 1}}
        ]},
        decode(mixed_constrained_key_map, InvalidMixedConstrained)
    ),
    ?assertMatch({error, _}, jesse_validate(MixedConstrainedSchema, InvalidMixedConstrained)),
    MixedNonemptySchema = schema(mixed_nonempty_key_map),
    ?assertMatch(
        #{
            propertyNames := #{
                anyOf := [
                    #{enum := [<<"name">>]},
                    #{type := <<"string">>, minLength := 1}
                ]
            },
            additionalProperties := #{type := <<"integer">>}
        },
        MixedNonemptySchema
    ),
    json_schema_validator_helper:validate_or_skip(MixedNonemptySchema),
    ValidMixedNonempty = #{<<"name">> => <<"n">>, <<"x">> => 1},
    InvalidMixedNonempty = #{<<"name">> => <<"n">>, <<>> => 1},
    ?assertEqual(
        {ok, #{name => <<"n">>, <<"x">> => 1}},
        decode(mixed_nonempty_key_map, ValidMixedNonempty)
    ),
    ?assertMatch({ok, _}, jesse_validate(MixedNonemptySchema, ValidMixedNonempty)),
    ?assertMatch(
        {error, [#sp_error{location = [<<>>], type = unknown_field, ctx = #{value := 1}}]},
        decode(mixed_nonempty_key_map, InvalidMixedNonempty)
    ),
    ?assertMatch({error, _}, jesse_validate(MixedNonemptySchema, InvalidMixedNonempty)),
    MixedBothSchema = schema(mixed_constrained_and_unconstrained_map),
    ?assertNot(maps:is_key(propertyNames, MixedBothSchema)),
    json_schema_validator_helper:validate_or_skip(MixedBothSchema),
    ?assertEqual(
        {ok, #{name => <<"n">>, <<"other">> => <<"v">>}},
        decode(mixed_constrained_and_unconstrained_map, #{
            <<"name">> => <<"n">>, <<"other">> => <<"v">>
        })
    ),
    NonExistentAtomKey = <<"spectra_nonexistent_atom_key_212_test">>,
    ?assertError(badarg, binary_to_existing_atom(NonExistentAtomKey, utf8)),
    ?assertMatch(
        {error, [
            #sp_error{
                location = [NonExistentAtomKey],
                type = unknown_field,
                ctx = #{value := <<"v">>}
            }
        ]},
        decode(atom_key_map, #{NonExistentAtomKey => <<"v">>})
    ),
    ?assertError(badarg, binary_to_existing_atom(NonExistentAtomKey, utf8)).

reject_integer_key_literal_map() ->
    ?assertMatch(
        {error, [#sp_error{location = [<<"2">>], type = unknown_field, ctx = #{value := <<"b">>}}]},
        decode(int_key_map, #{<<"1">> => <<"a">>, <<"2">> => <<"b">>})
    ).

reject_duplicate_and_large_literal_maps() ->
    ?assertEqual({ok, #{1 => 1, '1' => 1}}, decode(dup_literal_map, #{<<"1">> => 1})),
    ?assertMatch(
        {error, [#sp_error{location = [<<"extra">>], type = unknown_field, ctx = #{value := 2}}]},
        decode(dup_literal_map, #{<<"1">> => 1, <<"extra">> => 2})
    ),
    LargeJson =
        #{
            <<"k", (integer_to_binary(I))/binary>> => I
         || I <- lists:seq(1, 18)
        },
    LargeExpected =
        #{
            binary_to_existing_atom(<<"k", (integer_to_binary(I))/binary>>, utf8) => I
         || I <- lists:seq(1, 18)
        },
    ?assertEqual({ok, LargeExpected}, decode(large_map, LargeJson)),
    ?assertMatch(
        {error, [#sp_error{location = [<<"extra">>], type = unknown_field, ctx = #{value := 99}}]},
        decode(large_map, LargeJson#{<<"extra">> => 99})
    ),
    LargeDupBase = maps:from_list(
        [{<<"1">>, 1} | [{<<"k", (integer_to_binary(I))/binary>>, I} || I <- lists:seq(2, 17)]]
    ),
    LargeDupExpected = maps:from_list(
        [
            {1, 1},
            {'1', 1}
            | [
                {binary_to_existing_atom(<<"k", (integer_to_binary(I))/binary>>, utf8), I}
             || I <- lists:seq(2, 17)
            ]
        ]
    ),
    ?assertEqual({ok, LargeDupExpected}, decode(large_dup_map, LargeDupBase)),
    ?assertMatch(
        {error, [#sp_error{location = [<<"extra">>], type = unknown_field, ctx = #{value := 99}}]},
        decode(large_dup_map, LargeDupBase#{<<"extra">> => 99})
    ).

reject_field_aliases() ->
    ?assertEqual(
        {ok, #user{user_id = <<"u1">>, display_name = <<"A">>}},
        decode(aliased_user, #{<<"userId">> => <<"u1">>, <<"displayName">> => <<"A">>})
    ),
    ?assertMatch(
        {error, [#sp_error{location = [<<"user_id">>], type = unknown_field}]},
        decode(aliased_user, #{
            <<"userId">> => <<"u1">>, <<"displayName">> => <<"A">>, <<"user_id">> => <<"u1">>
        })
    ),
    ?assertMatch(
        #{
            additionalProperties := false,
            properties := #{<<"userId">> := _, <<"displayName">> := _}
        },
        schema(aliased_user)
    ).

reject_only_filtered_record_and_map() ->
    ?assertMatch(
        {error, [#sp_error{location = [<<"display_name">>], type = unknown_field}]},
        decode(only_user_rec, #{<<"user_id">> => <<"u1">>, <<"display_name">> => <<"A">>})
    ),
    ?assertMatch(
        #{additionalProperties := false, properties := #{<<"user_id">> := _}},
        schema(only_user_rec)
    ),
    ?assertMatch(
        {error, [#sp_error{location = [<<"side">>], type = unknown_field}]},
        decode(only_square, #{<<"type">> => <<"square">>, <<"side">> => 1})
    ),
    ?assertMatch(
        #{additionalProperties := false, properties := #{<<"type">> := _}},
        schema(only_square)
    ).

reject_unions_and_disambiguation() ->
    ?assertMatch(
        {error, [
            #sp_error{
                type = no_match,
                ctx = #{
                    errors := [
                        {_, [#sp_error{location = [<<"x">>], type = unknown_field}]},
                        {_, [#sp_error{location = [type], type = type_mismatch}]}
                    ]
                }
            }
        ]},
        decode(shape, #{<<"type">> => <<"square">>, <<"side">> => 1, <<"x">> => 2})
    ),
    ?assertEqual({ok, #{a => 1, b => 2}}, decode(subset_union, #{<<"a">> => 1, <<"b">> => 2})),
    ?assertEqual(
        {ok, #user{user_id = <<"u1">>, display_name = <<"A">>}},
        decode(empty_or_user, #{<<"user_id">> => <<"u1">>, <<"display_name">> => <<"A">>})
    ).

reject_elixir_struct() ->
    ?SKIP_IF_NO_ELIXIR(run_reject_elixir_struct()).

run_reject_elixir_struct() ->
    TypeInfo = spectra_abstract_code:types_in_module(elixir_test_user_struct_types),
    StructType = spectra_type_info:get_type(TypeInfo, t, 0),
    OnlyType = spectra_type_info:get_type(TypeInfo, t_only, 0),
    ?assertMatch(
        {error, [#sp_error{location = [<<"extra">>], type = unknown_field}]},
        spectra:decode(
            json,
            TypeInfo,
            StructType,
            #{<<"name">> => <<"John">>, <<"age">> => 30, <<"extra">> => 1},
            [pre_decoded]
        )
    ),
    ?assertMatch(
        {error, [#sp_error{location = [<<"__struct__">>], type = unknown_field}]},
        spectra:decode(
            json,
            TypeInfo,
            StructType,
            #{
                <<"name">> => <<"John">>,
                <<"age">> => 30,
                <<"__struct__">> => <<"Elixir.Fake">>
            },
            [pre_decoded]
        )
    ),
    ?assertMatch(
        {error, [#sp_error{location = [<<"score">>], type = unknown_field}]},
        spectra:decode(
            json,
            TypeInfo,
            OnlyType,
            #{<<"name">> => <<"Alice">>, <<"age">> => 28, <<"score">> => 999},
            [pre_decoded]
        )
    ),
    ?assertMatch(
        #{additionalProperties := false},
        spectra:schema(json_schema, TypeInfo, StructType, [pre_encoded])
    ),
    SchemaIgnore = spectra:schema(json_schema, TypeInfo, StructType, [
        pre_encoded, {unknown_fields, ignore}
    ]),
    ?assertNot(maps:is_key(additionalProperties, SchemaIgnore)).

reject_openapi_emits_additional_properties_false() ->
    Spec = openapi_spec(),
    #{<<"components">> := #{<<"schemas">> := Components}} = Spec,
    #{
        <<"User">> := UserSchema,
        <<"Square0">> := SquareSchema,
        <<"TypedMap0">> := TypedMapSchema
    } = Components,
    ?assertMatch(#{additionalProperties := false}, UserSchema),
    ?assertMatch(#{additionalProperties := false}, SquareSchema),
    ?assertMatch(#{additionalProperties := #{type := <<"integer">>}}, TypedMapSchema),
    validate_openapi(Spec).

per_call_ignore_overrides_reject() ->
    ?assertEqual(
        {ok, #user{user_id = <<"u1">>, display_name = <<"A">>}},
        decode(
            user,
            #{<<"user_id">> => <<"u1">>, <<"display_name">> => <<"A">>, <<"extra">> => 1},
            [{unknown_fields, ignore}]
        )
    ),
    ?assertNot(maps:is_key(additionalProperties, schema(user, [{unknown_fields, ignore}]))).

dict_codec_propagates_unknown_fields_test_() ->
    with_env(
        codecs,
        #{{dict, {type, dict, 2}} => spectra_dict_codec},
        with_env(unknown_fields, reject, fun() ->
            ?assertMatch(
                {error, [
                    #sp_error{
                        location = [<<"k">>, <<"extra">>],
                        type = unknown_field,
                        ctx = #{value := 1}
                    }
                ]},
                decode(user_dict, #{
                    <<"k">> => #{
                        <<"user_id">> => <<"u1">>,
                        <<"display_name">> => <<"A">>,
                        <<"extra">> => 1
                    }
                })
            ),
            ?assertMatch(
                #{additionalProperties := #{additionalProperties := false}},
                schema(user_dict)
            )
        end)
    ).

invalid_config_test_() ->
    with_env(unknown_fields, strict, fun() ->
        ?assertError({invalid_config, unknown_fields, strict}, spectra:get_config())
    end).

invalid_options_test_() ->
    with_env(unknown_fields, unset, [
        fun() ->
            assert_decode_badarg([{unknown_fields, strict}], <<"ignore or reject">>),
            assert_decode_badarg([{unknown_fields, undefined}], <<"ignore or reject">>),
            assert_decode_badarg([unknown_fields], <<"ignore or reject">>)
        end,
        fun() ->
            assert_schema_badarg([{unknown_fields, strict}], <<"ignore or reject">>),
            assert_schema_badarg([{unknown_fields, undefined}], <<"ignore or reject">>),
            assert_schema_badarg([unknown_fields], <<"ignore or reject">>)
        end
    ]).

assert_decode_badarg(Options, ExpectedMessage) ->
    Data = #{<<"user_id">> => <<"u1">>, <<"display_name">> => <<"secret">>},
    assert_option_badarg(
        decode,
        5,
        ExpectedMessage,
        Data,
        fun() -> decode(user, Data, Options) end
    ).

assert_schema_badarg(Options, ExpectedMessage) ->
    assert_option_badarg(
        schema,
        4,
        ExpectedMessage,
        none,
        fun() -> spectra:schema(json_schema, ?MODULE, user, Options) end
    ).

assert_option_badarg(Function, Arity, ExpectedMessage, ForbiddenTerm, CallFun) ->
    try CallFun() of
        Result -> erlang:error({expected_badarg, Function, Result})
    catch
        error:badarg:Stacktrace ->
            [TopFrame | _] = Stacktrace,
            ?assertMatch({spectra, Function, Arity, _}, TopFrame),
            case ForbiddenTerm of
                none -> ok;
                _ -> ?assertNot(contains(TopFrame, ForbiddenTerm))
            end,
            #{Arity := Message} = spectra:format_error(badarg, Stacktrace),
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
contains(_Term, _Part) ->
    false.
