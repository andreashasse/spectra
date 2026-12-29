-module(recursive_schema_test).

-include_lib("eunit/include/eunit.hrl").

-compile(nowarn_unused_type).

-define(SCHEMA_2020_12, <<"https://json-schema.org/draft/2020-12/schema">>).

-record(node, {next :: term()}).
-type node_t() :: #node{next :: node_t() | undefined}.

-record(tree, {val :: integer(), children :: [#tree{}]}).
-type tree_t() :: #tree{}.

-record(box, {value :: term()}).
-type int_box() :: #box{value :: integer()}.
-type rec_box() :: #box{value :: rec_box() | int_box()}.

-type map_node() :: #{value := integer(), next => map_node()}.
-type json_val() :: integer() | binary() | [json_val()] | #{binary() => json_val()}.

-type mutual_a() :: #{val := integer(), b => mutual_b()}.
-type mutual_b() :: #{label := binary(), a => mutual_a()}.

-type node_pair() :: #{left := node_t(), right := node_t()}.
-type node_wrapper() :: #{root := node_t()}.
-type node_list() :: [node_t()].

-type gen_tree(T) :: #{value := T, children := [gen_tree(T)]}.
-type two_trees() :: #{ints := gen_tree(integer()), strs := gen_tree(binary())}.

-record(meta_node, {val :: integer(), secret :: binary(), next :: term()}).
-spectra(#{
    title => <<"MetaNode">>,
    description => <<"Recursive node">>,
    only => [val, next],
    field_aliases => #{val => <<"v">>}
}).
-type meta_node_t() :: #meta_node{next :: meta_node_t() | undefined}.

-spectra(#{only => [value, next], field_aliases => #{value => <<"v">>}}).
-type aliased_map_node() :: map_node().

-type rec_no_missing() :: integer() | rec_no_missing().
-type rec_with_undef() :: undefined | rec_with_undef().
-type rec_with_nil() :: nil | rec_with_nil().
-type mutual_no_missing_a() :: integer() | mutual_no_missing_b().
-type mutual_no_missing_b() :: binary() | mutual_no_missing_a().
-type mutual_missing_a() :: integer() | mutual_missing_b().
-type mutual_missing_b() :: undefined | mutual_missing_a().

-type rec_key() :: binary() | rec_key().
-type rec_key_map() :: #{rec_key() => integer()}.

-type rec_lit() :: foo | rec_lit().
-type rec_mixed() :: foo | integer() | rec_mixed().

-type cyclic_doc_a() :: cyclic_doc_b() | undefined.
-type cyclic_doc_b() :: cyclic_doc_a() | undefined.

-type empty_a() :: empty_b().
-type empty_b() :: empty_a().

-type dval() :: #{d := dict:dict(binary(), node_t())}.
-type drec() :: #{d := dict:dict(binary(), drec())}.
-type self_dict() :: dict:dict(binary(), self_dict()).

-type ext_def_node() :: term().
-type ext_def_wrapper() :: #{existing := node_t(), custom := ext_def_node()}.

-type 'имя'() :: integer().
-type uni() :: #{a := 'имя'()}.
-type 'é'() :: #{next => 'é'()}.
-type 'имя_рек'() :: #{next => 'имя_рек'()}.

-type layer_0() :: #{a := layer_1(), b := layer_1()}.
-type layer_1() :: #{a := layer_2(), b := layer_2()}.
-type layer_2() :: #{a := layer_3(), b := layer_3()}.
-type layer_3() :: #{a := layer_4(), b := layer_4()}.
-type layer_4() :: #{a := layer_5(), b := layer_5()}.
-type layer_5() :: #{a := layer_6(), b := layer_6()}.
-type layer_6() :: #{a := layer_7(), b := layer_7()}.
-type layer_7() :: #{a := layer_8(), b := layer_8()}.
-type layer_8() :: #{a := layer_9(), b := layer_9()}.
-type layer_9() :: #{a := layer_10(), b := layer_10()}.
-type layer_10() :: #{a := layer_11(), b := layer_11()}.
-type layer_11() :: #{a := layer_12(), b := layer_12()}.
-type layer_12() :: #{a := layer_13(), b := layer_13()}.
-type layer_13() :: #{a := layer_14(), b := layer_14()}.
-type layer_14() :: #{a := layer_15(), b := layer_15()}.
-type layer_15() :: #{a := layer_16(), b := layer_16()}.
-type layer_16() :: #{a := layer_17(), b := layer_17()}.
-type layer_17() :: #{a := layer_18(), b := layer_18()}.
-type layer_18() :: #{a := layer_19(), b := layer_19()}.
-type layer_19() :: #{v := integer(), next => layer_0()}.

-type swap(A, B) :: #{val := A, next => swap(B, A)}.
-type swap_root() :: swap(integer(), binary()).
-type box_p(T) :: #{v := T}.
-type nested_box_p() :: box_p(box_p(integer())).
-type const_step(T) :: #{x := T, y => const_step([binary()])}.
-type const_step_root() :: const_step(integer()).

-type grow(T) :: #{v := T, n => grow([T])}.
-type grow_root() :: grow(integer()).
-type grow_lit(T) :: foo | grow_lit([T]).
-type grow_lit_root() :: grow_lit(integer()).
-type grow_key(T) :: binary() | grow_key([T]).
-type grow_key_map() :: #{grow_key(integer()) => integer()}.

-type 'a/b'() :: #{next => 'a/b'()}.
-type 'a~b'() :: #{next => 'a~b'()}.
-type 'a b'() :: #{next => 'a b'()}.
-type 'a%b'() :: #{next => 'a%b'()}.

-spectra(#{description => <<"Recursive param doc">>, deprecated => true}).
-type doc_param_node() :: #{value := integer(), next => doc_param_node()}.

with_nil_fields(Setting, Fun) ->
    Prev = application:get_env(spectra, nil_fields),
    application:set_env(spectra, nil_fields, Setting),
    try
        Fun()
    after
        case Prev of
            {ok, Value} -> application:set_env(spectra, nil_fields, Value);
            undefined -> application:unset_env(spectra, nil_fields)
        end
    end.

with_codecs(Codecs, Fun) ->
    Prev = application:get_env(spectra, codecs),
    application:set_env(spectra, codecs, Codecs),
    try
        Fun()
    after
        case Prev of
            {ok, Value} -> application:set_env(spectra, codecs, Value);
            undefined -> application:unset_env(spectra, codecs)
        end
    end.

assert_valid_openapi(OpenAPISpec) ->
    assert_all_refs_resolve(OpenAPISpec),
    case openapi_validator_helper:validate_openapi_3_1(OpenAPISpec) of
        ok -> ok;
        {skip, Reason} -> io:format("Skipping OpenAPI validation: ~ts~n", [Reason]);
        {error, {validation_failed, Output}} -> erlang:error({openapi_validation_failed, Output})
    end.

assert_valid_json_schema(Schema) ->
    assert_all_refs_resolve(Schema),
    json_schema_validator_helper:validate_or_skip(Schema).

assert_all_refs_resolve(Doc) ->
    case Doc of
        #{<<"openapi">> := _} ->
            Schemas = maps:get(<<"schemas">>, maps:get(<<"components">>, Doc, #{}), #{}),
            assert_component_keys_valid(Schemas),
            check_refs_in_term(Doc, <<"#/components/schemas/">>, Schemas);
        _ ->
            Defs = maps:get('$defs', Doc, maps:get(<<"$defs">>, Doc, #{})),
            check_refs_in_term(Doc, <<"#/$defs/">>, Defs)
    end.

assert_component_keys_valid(Schemas) ->
    lists:foreach(
        fun(Key) ->
            KeyBin =
                case Key of
                    B when is_binary(B) -> B;
                    A when is_atom(A) -> atom_to_binary(A, utf8)
                end,
            ?assertMatch({match, _}, re:run(KeyBin, "^[A-Za-z0-9._-]+$"))
        end,
        maps:keys(Schemas)
    ).

check_refs_in_term(Map, Prefix, Defs) when is_map(Map) ->
    PrefixLen = byte_size(Prefix),
    maps:foreach(
        fun
            (Key, Ref) when (Key =:= '$ref' orelse Key =:= <<"$ref">>), is_binary(Ref) ->
                case Ref of
                    <<Prefix:PrefixLen/binary, Target/binary>> ->
                        ?assert(
                            has_def_key(Target, Defs),
                            {unresolved_ref, Ref, maps:keys(Defs)}
                        );
                    _ ->
                        erlang:error({unexpected_ref_prefix, Ref, Prefix})
                end;
            (Key, _Value) when
                Key =:= enum;
                Key =:= <<"enum">>;
                Key =:= examples;
                Key =:= <<"examples">>
            ->
                ok;
            (_Key, Value) ->
                check_refs_in_term(Value, Prefix, Defs)
        end,
        Map
    );
check_refs_in_term(List, Prefix, Defs) when is_list(List) ->
    lists:foreach(fun(E) -> check_refs_in_term(E, Prefix, Defs) end, List);
check_refs_in_term(_Other, _Prefix, _Defs) ->
    ok.

validate_instances_or_skip(Schema, Valid, Invalid) ->
    ScriptPath = python_validator_helper:script_path("validate_json_instance.py"),
    Payload = #{
        <<"schema">> => Schema,
        <<"valid">> => Valid,
        <<"invalid">> => Invalid
    },
    case python_validator_helper:validate_with_python(ScriptPath, Payload) of
        {skip, Reason} ->
            io:format("Skipping instance validation: ~ts~n", [Reason]),
            ok;
        {ok, Result} ->
            case string:find(Result, "All instance checks passed") of
                nomatch ->
                    erlang:error({instance_validation_failed, Result});
                _ ->
                    ok
            end
    end.

sort_required(#{required := Required} = Schema) ->
    Sorted = maps:map(
        fun
            (_K, V) when is_map(V) -> sort_required(V);
            (_K, V) -> V
        end,
        Schema
    ),
    Sorted#{required => lists:sort(Required)};
sort_required(Schema) when is_map(Schema) ->
    maps:map(
        fun
            (_K, V) when is_map(V) -> sort_required(V);
            (_K, V) -> V
        end,
        Schema
    );
sort_required(Other) ->
    Other.

issue_225_repro_omit_or_null_test() ->
    with_nil_fields(omit_or_null, fun() ->
        Schema = spectra:schema(json_schema, ?MODULE, {type, node_t, 0}, [pre_encoded]),
        ?assertEqual(
            #{
                '$schema' => ?SCHEMA_2020_12,
                '$ref' => <<"#/$defs/NodeT0">>,
                '$defs' => #{
                    <<"NodeT0">> => #{
                        type => <<"object">>,
                        properties => #{
                            <<"next">> => #{
                                anyOf => [
                                    #{'$ref' => <<"#/$defs/NodeT0">>},
                                    #{type => <<"null">>}
                                ]
                            }
                        },
                        required => []
                    }
                }
            },
            Schema
        ),
        assert_valid_json_schema(Schema),
        validate_instances_or_skip(
            Schema,
            [#{}, #{<<"next">> => null}, #{<<"next">> => #{<<"next">> => #{}}}],
            [#{<<"next">> => 1}, #{<<"next">> => #{<<"next">> => <<"bad">>}}]
        ),
        assert_node_roundtrip(omit_or_null)
    end).

issue_225_repro_omit_test() ->
    with_nil_fields(omit, fun() ->
        Schema = spectra:schema(json_schema, ?MODULE, {type, node_t, 0}, [pre_encoded]),
        ?assertEqual(
            #{
                '$schema' => ?SCHEMA_2020_12,
                '$ref' => <<"#/$defs/NodeT0">>,
                '$defs' => #{
                    <<"NodeT0">> => #{
                        type => <<"object">>,
                        properties => #{
                            <<"next">> => #{'$ref' => <<"#/$defs/NodeT0">>}
                        },
                        required => []
                    }
                }
            },
            Schema
        ),
        assert_valid_json_schema(Schema),
        validate_instances_or_skip(
            Schema,
            [#{}, #{<<"next">> => #{}}],
            [#{<<"next">> => null}]
        ),
        assert_node_roundtrip(omit)
    end).

issue_225_repro_null_test() ->
    with_nil_fields(null, fun() ->
        Schema = spectra:schema(json_schema, ?MODULE, {type, node_t, 0}, [pre_encoded]),
        ?assertEqual(
            #{
                '$schema' => ?SCHEMA_2020_12,
                '$ref' => <<"#/$defs/NodeT0">>,
                '$defs' => #{
                    <<"NodeT0">> => #{
                        type => <<"object">>,
                        properties => #{
                            <<"next">> => #{
                                anyOf => [
                                    #{'$ref' => <<"#/$defs/NodeT0">>},
                                    #{type => <<"null">>}
                                ]
                            }
                        },
                        required => [<<"next">>]
                    }
                }
            },
            Schema
        ),
        assert_valid_json_schema(Schema),
        validate_instances_or_skip(
            Schema,
            [#{<<"next">> => null}, #{<<"next">> => #{<<"next">> => null}}],
            [#{}]
        ),
        assert_node_roundtrip(null)
    end).

assert_node_roundtrip(Mode) ->
    Leaf = #node{next = undefined},
    Nested = #node{next = Leaf},
    {ok, LeafJson} = spectra:encode(json, ?MODULE, {type, node_t, 0}, Leaf),
    {ok, NestedJson} = spectra:encode(json, ?MODULE, {type, node_t, 0}, Nested),
    LeafBin = iolist_to_binary(LeafJson),
    NestedBin = iolist_to_binary(NestedJson),
    ExpectedLeaf =
        case Mode of
            null -> #{<<"next">> => null};
            _ -> #{}
        end,
    ?assertEqual(ExpectedLeaf, json:decode(LeafBin)),
    ?assertEqual(#{<<"next">> => ExpectedLeaf}, json:decode(NestedBin)),
    ?assertEqual({ok, Leaf}, spectra:decode(json, ?MODULE, {type, node_t, 0}, LeafBin)),
    ?assertEqual({ok, Nested}, spectra:decode(json, ?MODULE, {type, node_t, 0}, NestedBin)).

direct_recursive_record_test() ->
    RecSchema = spectra:schema(json_schema, ?MODULE, {record, tree}, [pre_encoded]),
    Expected = #{
        '$schema' => ?SCHEMA_2020_12,
        '$ref' => <<"#/$defs/Tree">>,
        '$defs' => #{
            <<"Tree">> => #{
                type => <<"object">>,
                properties => #{
                    <<"val">> => #{type => <<"integer">>},
                    <<"children">> => #{
                        type => <<"array">>,
                        items => #{'$ref' => <<"#/$defs/Tree">>}
                    }
                },
                required => [<<"val">>, <<"children">>]
            }
        }
    },
    ?assertEqual(Expected, RecSchema),
    assert_valid_json_schema(RecSchema),
    validate_instances_or_skip(
        RecSchema,
        [#{<<"val">> => 1, <<"children">> => [#{<<"val">> => 2, <<"children">> => []}]}],
        [#{<<"val">> => 1, <<"children">> => [#{<<"val">> => <<"x">>, <<"children">> => []}]}]
    ),

    AliasSchema = spectra:schema(json_schema, ?MODULE, {type, tree_t, 0}, [pre_encoded]),
    ?assertEqual(Expected, AliasSchema),
    assert_valid_json_schema(AliasSchema).

record_field_overrides_do_not_collide_test() ->
    Schema = spectra:schema(json_schema, ?MODULE, {type, rec_box, 0}, [pre_encoded]),
    ?assertEqual(
        #{
            '$schema' => ?SCHEMA_2020_12,
            '$ref' => <<"#/$defs/RecBox0">>,
            '$defs' => #{
                <<"RecBox0">> => #{
                    type => <<"object">>,
                    properties => #{
                        <<"value">> => #{
                            anyOf => [
                                #{'$ref' => <<"#/$defs/RecBox0">>},
                                #{
                                    type => <<"object">>,
                                    properties => #{<<"value">> => #{type => <<"integer">>}},
                                    required => [<<"value">>]
                                }
                            ]
                        }
                    },
                    required => [<<"value">>]
                }
            }
        },
        Schema
    ),
    assert_valid_json_schema(Schema).

recursive_map_and_union_test() ->
    MapSchema = spectra:schema(json_schema, ?MODULE, {type, map_node, 0}, [pre_encoded]),
    ?assertEqual(
        #{
            '$schema' => ?SCHEMA_2020_12,
            '$ref' => <<"#/$defs/MapNode0">>,
            '$defs' => #{
                <<"MapNode0">> => #{
                    type => <<"object">>,
                    additionalProperties => false,
                    properties => #{
                        <<"value">> => #{type => <<"integer">>},
                        <<"next">> => #{'$ref' => <<"#/$defs/MapNode0">>}
                    },
                    required => [<<"value">>]
                }
            }
        },
        MapSchema
    ),
    assert_valid_json_schema(MapSchema),

    UnionSchema = spectra:schema(json_schema, ?MODULE, {type, json_val, 0}, [pre_encoded]),
    ?assertEqual(
        #{
            '$schema' => ?SCHEMA_2020_12,
            '$ref' => <<"#/$defs/JsonVal0">>,
            '$defs' => #{
                <<"JsonVal0">> => #{
                    anyOf => [
                        #{type => <<"integer">>},
                        #{type => <<"string">>},
                        #{type => <<"array">>, items => #{'$ref' => <<"#/$defs/JsonVal0">>}},
                        #{
                            type => <<"object">>,
                            additionalProperties => #{'$ref' => <<"#/$defs/JsonVal0">>}
                        }
                    ]
                }
            }
        },
        UnionSchema
    ),
    assert_valid_json_schema(UnionSchema).

mutual_recursion_and_deduplication_test() ->
    LocalSchema = spectra:schema(json_schema, ?MODULE, {type, mutual_a, 0}, [pre_encoded]),
    ?assertEqual(
        #{
            '$schema' => ?SCHEMA_2020_12,
            '$ref' => <<"#/$defs/MutualA0">>,
            '$defs' => #{
                <<"MutualA0">> => #{
                    type => <<"object">>,
                    additionalProperties => false,
                    properties => #{
                        <<"val">> => #{type => <<"integer">>},
                        <<"b">> => #{'$ref' => <<"#/$defs/MutualB0">>}
                    },
                    required => [<<"val">>]
                },
                <<"MutualB0">> => #{
                    type => <<"object">>,
                    additionalProperties => false,
                    properties => #{
                        <<"label">> => #{type => <<"string">>},
                        <<"a">> => #{'$ref' => <<"#/$defs/MutualA0">>}
                    },
                    required => [<<"label">>]
                }
            }
        },
        LocalSchema
    ),
    assert_valid_json_schema(LocalSchema),
    validate_instances_or_skip(
        LocalSchema,
        [#{<<"val">> => 1, <<"b">> => #{<<"label">> => <<"x">>, <<"a">> => #{<<"val">> => 2}}}],
        [#{<<"val">> => 1, <<"b">> => #{<<"label">> => 99}}]
    ),

    RemoteSchema = spectra:schema(json_schema, recursive_remote_a, {type, a, 0}, [pre_encoded]),
    ?assertEqual(
        #{
            '$schema' => ?SCHEMA_2020_12,
            '$ref' => <<"#/$defs/A0">>,
            '$defs' => #{
                <<"A0">> => #{
                    type => <<"object">>,
                    additionalProperties => false,
                    properties => #{
                        <<"val">> => #{type => <<"integer">>},
                        <<"b">> => #{'$ref' => <<"#/$defs/B0">>}
                    },
                    required => [<<"val">>]
                },
                <<"B0">> => #{
                    type => <<"object">>,
                    additionalProperties => false,
                    properties => #{
                        <<"label">> => #{type => <<"string">>},
                        <<"a">> => #{'$ref' => <<"#/$defs/A0">>}
                    },
                    required => [<<"label">>]
                }
            }
        },
        RemoteSchema
    ),
    assert_valid_json_schema(RemoteSchema),

    with_nil_fields(omit_or_null, fun() ->
        PairSchema = spectra:schema(json_schema, ?MODULE, {type, node_pair, 0}, [pre_encoded]),
        ?assertMatch(
            #{
                '$schema' := ?SCHEMA_2020_12,
                type := <<"object">>,
                properties := #{
                    <<"left">> := #{'$ref' := <<"#/$defs/NodeT0">>},
                    <<"right">> := #{'$ref' := <<"#/$defs/NodeT0">>}
                },
                '$defs' := #{<<"NodeT0">> := _}
            },
            PairSchema
        ),
        ?assertEqual([<<"NodeT0">>], maps:keys(maps:get('$defs', PairSchema))),
        assert_valid_json_schema(PairSchema)
    end).

parameterized_recursive_types_distinct_defs_test() ->
    Schema = spectra:schema(json_schema, ?MODULE, {type, two_trees, 0}, [pre_encoded]),
    Expected = #{
        '$schema' => ?SCHEMA_2020_12,
        type => <<"object">>,
        additionalProperties => false,
        properties => #{
            <<"ints">> => #{'$ref' => <<"#/$defs/GenTree1">>},
            <<"strs">> => #{'$ref' => <<"#/$defs/GenTree1_2">>}
        },
        required => [<<"ints">>, <<"strs">>],
        '$defs' => #{
            <<"GenTree1">> => #{
                type => <<"object">>,
                additionalProperties => false,
                properties => #{
                    <<"value">> => #{type => <<"integer">>},
                    <<"children">> => #{
                        type => <<"array">>,
                        items => #{'$ref' => <<"#/$defs/GenTree1">>}
                    }
                },
                required => [<<"children">>, <<"value">>]
            },
            <<"GenTree1_2">> => #{
                type => <<"object">>,
                additionalProperties => false,
                properties => #{
                    <<"value">> => #{type => <<"string">>},
                    <<"children">> => #{
                        type => <<"array">>,
                        items => #{'$ref' => <<"#/$defs/GenTree1_2">>}
                    }
                },
                required => [<<"children">>, <<"value">>]
            }
        }
    },
    ?assertEqual(sort_required(Expected), sort_required(Schema)),
    assert_valid_json_schema(Schema).

spectra_metadata_on_recursive_types_test() ->
    with_nil_fields(omit_or_null, fun() ->
        MetaNodeSchema = spectra:schema(json_schema, ?MODULE, {type, meta_node_t, 0}, [pre_encoded]),
        ?assertEqual(
            #{
                '$schema' => ?SCHEMA_2020_12,
                '$ref' => <<"#/$defs/MetaNodeT0">>,
                '$defs' => #{
                    <<"MetaNodeT0">> => #{
                        type => <<"object">>,
                        title => <<"MetaNode">>,
                        description => <<"Recursive node">>,
                        properties => #{
                            <<"v">> => #{type => <<"integer">>},
                            <<"next">> => #{
                                anyOf => [
                                    #{'$ref' => <<"#/$defs/MetaNodeT0">>},
                                    #{type => <<"null">>}
                                ]
                            }
                        },
                        required => [<<"v">>]
                    }
                }
            },
            MetaNodeSchema
        ),
        assert_valid_json_schema(MetaNodeSchema),

        AliasedSchema = spectra:schema(
            json_schema, ?MODULE, {type, aliased_map_node, 0}, [pre_encoded]
        ),
        ?assertEqual(
            #{
                '$schema' => ?SCHEMA_2020_12,
                type => <<"object">>,
                additionalProperties => false,
                properties => #{
                    <<"v">> => #{type => <<"integer">>},
                    <<"next">> => #{'$ref' => <<"#/$defs/MapNode0">>}
                },
                required => [<<"v">>],
                '$defs' => #{
                    <<"MapNode0">> => #{
                        type => <<"object">>,
                        additionalProperties => false,
                        properties => #{
                            <<"value">> => #{type => <<"integer">>},
                            <<"next">> => #{'$ref' => <<"#/$defs/MapNode0">>}
                        },
                        required => [<<"value">>]
                    }
                }
            },
            AliasedSchema
        ),
        assert_valid_json_schema(AliasedSchema)
    end).

static_traversal_termination_test() ->
    TypeInfo = spectra_abstract_code:types_in_module(?MODULE),
    NoMissing = spectra_type_info:get_type(TypeInfo, rec_no_missing, 0),
    WithUndef = spectra_type_info:get_type(TypeInfo, rec_with_undef, 0),
    WithNil = spectra_type_info:get_type(TypeInfo, rec_with_nil, 0),
    MutualNoMissing = spectra_type_info:get_type(TypeInfo, mutual_no_missing_a, 0),
    MutualMissing = spectra_type_info:get_type(TypeInfo, mutual_missing_a, 0),

    ?assertEqual(false, spectra_type:can_be_missing(TypeInfo, NoMissing)),
    ?assertEqual({true, undefined}, spectra_type:can_be_missing(TypeInfo, WithUndef)),
    ?assertEqual({true, nil}, spectra_type:can_be_missing(TypeInfo, WithNil)),
    ?assertEqual(false, spectra_type:can_be_missing(TypeInfo, MutualNoMissing)),
    ?assertEqual({true, undefined}, spectra_type:can_be_missing(TypeInfo, MutualMissing)),

    ?assertNot(spectra_type:is_missing_value(TypeInfo, NoMissing, undefined)),
    ?assert(spectra_type:is_missing_value(TypeInfo, WithUndef, undefined)),
    ?assertNot(spectra_type:is_missing_value(TypeInfo, WithUndef, nil)),
    ?assert(spectra_type:is_missing_value(TypeInfo, WithNil, nil)),
    ?assertNot(spectra_type:is_missing_value(TypeInfo, MutualNoMissing, undefined)),
    ?assert(spectra_type:is_missing_value(TypeInfo, MutualMissing, undefined)),

    ?assertError(
        {type_not_supported, _},
        spectra:schema(json_schema, ?MODULE, {type, rec_key_map, 0}, [pre_encoded])
    ),

    RecLitSchema = spectra:schema(json_schema, ?MODULE, {type, rec_lit, 0}, [pre_encoded]),
    ?assertEqual(
        #{
            '$schema' => ?SCHEMA_2020_12,
            type => <<"string">>,
            enum => [<<"foo">>]
        },
        RecLitSchema
    ),
    assert_valid_json_schema(RecLitSchema),
    validate_instances_or_skip(RecLitSchema, [<<"foo">>], [<<"zzz">>]),

    RecMixedSchema = spectra:schema(json_schema, ?MODULE, {type, rec_mixed, 0}, [pre_encoded]),
    ?assertEqual(
        #{
            '$schema' => ?SCHEMA_2020_12,
            anyOf => [
                #{enum => [<<"foo">>]},
                #{type => <<"integer">>}
            ]
        },
        RecMixedSchema
    ),
    assert_valid_json_schema(RecMixedSchema),
    validate_instances_or_skip(RecMixedSchema, [<<"foo">>, 42], [<<"zzz">>]),

    ?assertError(
        {type_not_supported, _},
        spectra:schema(json_schema, ?MODULE, {type, empty_a, 0}, [pre_encoded])
    ),

    with_nil_fields(omit_or_null, fun() ->
        ?assertEqual(
            #{'$schema' => ?SCHEMA_2020_12, type => <<"null">>},
            spectra:schema(json_schema, ?MODULE, {type, cyclic_doc_a, 0}, [pre_encoded])
        )
    end),
    with_nil_fields(omit, fun() ->
        ?assertEqual(
            #{'$schema' => ?SCHEMA_2020_12, type => <<"null">>},
            spectra:schema(json_schema, ?MODULE, {type, cyclic_doc_a, 0}, [pre_encoded])
        )
    end),

    CyclicEndpoint = spectra_openapi:add_response(
        spectra_openapi:with_request_body(
            spectra_openapi:endpoint(post, <<"/cyclic">>),
            ?MODULE,
            {type, cyclic_doc_a, 0}
        ),
        spectra_openapi:response(200, <<"OK">>)
    ),
    {ok, CyclicSpec} = spectra_openapi:endpoints_to_openapi(
        #{title => <<"Cyclic Doc API">>, version => <<"1.0.0">>},
        [CyclicEndpoint],
        [pre_encoded]
    ),
    ?assertMatch(
        #{<<"components">> := #{<<"schemas">> := #{<<"CyclicDocA0">> := #{type := <<"null">>}}}},
        CyclicSpec
    ),
    assert_valid_openapi(CyclicSpec),

    CyclicParamEndpoint = spectra_openapi:add_response(
        spectra_openapi:with_parameter(
            spectra_openapi:endpoint(get, <<"/cyclic-param">>),
            ?MODULE,
            #{name => <<"c">>, in => query, required => false, schema => {type, cyclic_doc_a, 0}}
        ),
        spectra_openapi:response(200, <<"OK">>)
    ),
    {ok, CyclicParamSpec} = spectra_openapi:endpoints_to_openapi(
        #{title => <<"Cyclic Doc Param API">>, version => <<"1.0.0">>},
        [CyclicParamEndpoint],
        [pre_encoded]
    ),
    ?assertMatch(
        #{<<"components">> := #{<<"schemas">> := #{<<"CyclicDocA0">> := #{type := <<"null">>}}}},
        CyclicParamSpec
    ),
    assert_valid_openapi(CyclicParamSpec).

codec_with_recursive_types_test() ->
    Codecs = #{{dict, {type, dict, 2}} => spectra_dict_codec},
    with_codecs(Codecs, fun() ->
        with_nil_fields(omit_or_null, fun() ->
            DvalSchema = spectra:schema(json_schema, ?MODULE, {type, dval, 0}, [pre_encoded]),
            ?assertMatch(
                #{
                    '$schema' := ?SCHEMA_2020_12,
                    type := <<"object">>,
                    properties := #{
                        <<"d">> := #{
                            type := <<"object">>,
                            additionalProperties := #{'$ref' := <<"#/$defs/NodeT0">>}
                        }
                    },
                    '$defs' := #{<<"NodeT0">> := _}
                },
                DvalSchema
            ),
            assert_no_nested_defs(maps:get(properties, DvalSchema)),
            assert_valid_json_schema(DvalSchema),
            validate_instances_or_skip(
                DvalSchema,
                [#{<<"d">> => #{<<"k">> => #{<<"next">> => null}}}],
                [#{<<"d">> => #{<<"k">> => #{<<"next">> => 42}}}]
            ),

            DrecSchema = spectra:schema(json_schema, ?MODULE, {type, drec, 0}, [pre_encoded]),
            ?assertMatch(
                #{
                    '$schema' := ?SCHEMA_2020_12,
                    '$ref' := <<"#/$defs/Drec0">>,
                    '$defs' := #{
                        <<"Drec0">> := #{
                            type := <<"object">>,
                            properties := #{
                                <<"d">> := #{
                                    type := <<"object">>,
                                    additionalProperties := #{'$ref' := <<"#/$defs/Drec0">>}
                                }
                            }
                        }
                    }
                },
                DrecSchema
            ),
            assert_valid_json_schema(DrecSchema),
            validate_instances_or_skip(
                DrecSchema,
                [#{<<"d">> => #{<<"a">> => #{<<"d">> => #{}}}}],
                [#{<<"d">> => #{<<"a">> => #{<<"d">> => 1}}}]
            ),

            SelfDictSchema = spectra:schema(json_schema, ?MODULE, {type, self_dict, 0}, [
                pre_encoded
            ]),
            ?assertMatch(
                #{
                    '$schema' := ?SCHEMA_2020_12,
                    '$ref' := <<"#/$defs/SelfDict0">>,
                    '$defs' := #{
                        <<"SelfDict0">> := #{
                            type := <<"object">>,
                            additionalProperties := #{'$ref' := <<"#/$defs/SelfDict0">>}
                        }
                    }
                },
                SelfDictSchema
            ),
            assert_valid_json_schema(SelfDictSchema),

            Meta = #{title => <<"Codec Recursive API">>, version => <<"1.0.0">>},
            Endpoints = [
                spectra_openapi:add_response(
                    spectra_openapi:endpoint(get, <<"/dval">>),
                    spectra_openapi:response_with_body(
                        spectra_openapi:response(200, <<"Dval">>), ?MODULE, {type, dval, 0}
                    )
                ),
                spectra_openapi:add_response(
                    spectra_openapi:endpoint(get, <<"/drec">>),
                    spectra_openapi:response_with_body(
                        spectra_openapi:response(200, <<"Drec">>), ?MODULE, {type, drec, 0}
                    )
                )
            ],
            {ok, OpenAPISpec} = spectra_openapi:endpoints_to_openapi(
                Meta, Endpoints, [pre_encoded]
            ),
            assert_no_defs_key(OpenAPISpec),
            ?assertMatch(
                #{<<"components">> := #{<<"schemas">> := #{<<"NodeT0">> := _, <<"Drec0">> := _}}},
                OpenAPISpec
            ),
            assert_valid_openapi(OpenAPISpec)
        end)
    end).

custom_codec_external_defs_hoisted_test() ->
    Codecs = #{{?MODULE, {type, ext_def_node, 0}} => recursive_external_defs_codec},
    with_codecs(Codecs, fun() ->
        with_nil_fields(omit_or_null, fun() ->
            Schema = spectra:schema(json_schema, ?MODULE, {type, ext_def_wrapper, 0}, [pre_encoded]),
            ?assertMatch(
                #{
                    '$schema' := ?SCHEMA_2020_12,
                    type := <<"object">>,
                    properties := #{
                        <<"existing">> := #{'$ref' := <<"#/$defs/NodeT0">>},
                        <<"custom">> := #{'$ref' := <<"#/$defs/NodeT0_2">>}
                    },
                    '$defs' := #{<<"NodeT0">> := _, <<"NodeT0_2">> := _}
                },
                Schema
            ),
            assert_no_nested_defs(maps:get(properties, Schema)),
            assert_valid_json_schema(Schema),
            validate_instances_or_skip(
                Schema,
                [#{<<"existing">> => #{}, <<"custom">> => #{<<"value">> => 1}}],
                [#{<<"existing">> => #{}, <<"custom">> => #{<<"value">> => <<"bad">>}}]
            ),

            Endpoint = spectra_openapi:add_response(
                spectra_openapi:endpoint(get, <<"/ext">>),
                spectra_openapi:response_with_body(
                    spectra_openapi:response(200, <<"Ext">>), ?MODULE, {type, ext_def_wrapper, 0}
                )
            ),
            {ok, OpenAPISpec} = spectra_openapi:endpoints_to_openapi(
                #{title => <<"Ext Defs API">>, version => <<"1.0.0">>},
                [Endpoint],
                [pre_encoded]
            ),
            assert_no_defs_key(OpenAPISpec),
            ?assertMatch(
                #{
                    <<"components">> := #{
                        <<"schemas">> := #{
                            <<"ExtDefWrapper0">> := #{
                                properties := #{
                                    <<"existing">> := #{
                                        '$ref' := <<"#/components/schemas/NodeT0">>
                                    },
                                    <<"custom">> := #{
                                        '$ref' := <<"#/components/schemas/NodeT0_2">>
                                    }
                                }
                            },
                            <<"NodeT0">> := _,
                            <<"NodeT0_2">> := _
                        }
                    }
                },
                OpenAPISpec
            ),
            assert_valid_openapi(OpenAPISpec),

            DirectSchema = spectra:schema(json_schema, ?MODULE, {type, ext_def_node, 0}, [
                pre_encoded
            ]),
            ?assertMatch(
                #{
                    '$schema' := ?SCHEMA_2020_12,
                    '$ref' := <<"#/$defs/NodeT0">>,
                    '$defs' := #{<<"NodeT0">> := _}
                },
                DirectSchema
            ),
            assert_valid_json_schema(DirectSchema)
        end)
    end).

unicode_type_names_test() ->
    UniSchema = spectra:schema(json_schema, ?MODULE, {type, uni, 0}, [pre_encoded]),
    ?assertEqual(
        #{
            '$schema' => ?SCHEMA_2020_12,
            type => <<"object">>,
            additionalProperties => false,
            properties => #{<<"a">> => #{type => <<"integer">>}},
            required => [<<"a">>]
        },
        UniSchema
    ),
    assert_valid_json_schema(UniSchema),

    LatinRecSchema = spectra:schema(json_schema, ?MODULE, {type, 'é', 0}, [pre_encoded]),
    assert_valid_json_schema(LatinRecSchema),
    ?assert(is_binary(iolist_to_binary(spectra:schema(json_schema, ?MODULE, {type, 'é', 0}, [])))),

    CyrRecSchema = spectra:schema(json_schema, ?MODULE, {type, 'имя_рек', 0}, [pre_encoded]),
    assert_valid_json_schema(CyrRecSchema),
    ?assert(
        is_binary(iolist_to_binary(spectra:schema(json_schema, ?MODULE, {type, 'имя_рек', 0}, [])))
    ),
    validate_instances_or_skip(CyrRecSchema, [#{}, #{<<"next">> => #{}}], [#{<<"next">> => 1}]),

    Meta = #{title => <<"Unicode API">>, version => <<"1.0.0">>},
    Endpoints = [
        spectra_openapi:add_response(
            spectra_openapi:endpoint(get, <<"/uni">>),
            spectra_openapi:response_with_body(
                spectra_openapi:response(200, <<"Uni">>), ?MODULE, {type, uni, 0}
            )
        ),
        spectra_openapi:add_response(
            spectra_openapi:endpoint(get, <<"/cyr">>),
            spectra_openapi:response_with_body(
                spectra_openapi:response(200, <<"Cyr">>), ?MODULE, {type, 'имя_рек', 0}
            )
        ),
        spectra_openapi:add_response(
            spectra_openapi:endpoint(get, <<"/latin">>),
            spectra_openapi:response_with_body(
                spectra_openapi:response(200, <<"Latin">>), ?MODULE, {type, 'é', 0}
            )
        )
    ],
    {ok, OpenAPISpec} = spectra_openapi:endpoints_to_openapi(Meta, Endpoints, [pre_encoded]),
    assert_valid_openapi(OpenAPISpec).

layered_cycle_no_exponential_blowup_test() ->
    Schema = spectra:schema(json_schema, ?MODULE, {type, layer_0, 0}, [pre_encoded]),
    ?assertEqual(20, map_size(maps:get('$defs', Schema))),
    assert_valid_json_schema(Schema).

parameterized_args_growth_and_permutation_test() ->
    SwapSchema = spectra:schema(json_schema, ?MODULE, {type, swap_root, 0}, [pre_encoded]),
    assert_valid_json_schema(SwapSchema),
    validate_instances_or_skip(
        SwapSchema,
        [#{<<"val">> => 1, <<"next">> => #{<<"val">> => <<"a">>, <<"next">> => #{<<"val">> => 2}}}],
        [#{<<"val">> => <<"not-int">>}]
    ),

    NestedBoxSchema = spectra:schema(json_schema, ?MODULE, {type, nested_box_p, 0}, [pre_encoded]),
    assert_valid_json_schema(NestedBoxSchema),

    ConstStepSchema = spectra:schema(json_schema, ?MODULE, {type, const_step_root, 0}, [pre_encoded]),
    assert_valid_json_schema(ConstStepSchema),

    ?assertError(
        {type_not_supported, _},
        spectra:schema(json_schema, ?MODULE, {type, grow_root, 0}, [pre_encoded])
    ),
    ?assertError(
        {type_not_supported, _},
        spectra:schema(json_schema, ?MODULE, {type, grow_lit_root, 0}, [pre_encoded])
    ),
    ?assertError(
        {type_not_supported, _},
        spectra:schema(json_schema, ?MODULE, {type, grow_key_map, 0}, [pre_encoded])
    ).

special_chars_in_def_names_test() ->
    Types = ['a/b', 'a~b', 'a b', 'a%b'],
    lists:foreach(
        fun(TypeName) ->
            Schema = spectra:schema(json_schema, ?MODULE, {type, TypeName, 0}, [pre_encoded]),
            assert_valid_json_schema(Schema),
            validate_instances_or_skip(Schema, [#{}, #{<<"next">> => #{}}], [#{<<"next">> => 1}])
        end,
        Types
    ),
    Endpoints = [
        spectra_openapi:add_response(
            spectra_openapi:endpoint(get, <<"/", (integer_to_binary(Idx))/binary>>),
            spectra_openapi:response_with_body(
                spectra_openapi:response(200, <<"Ok">>), ?MODULE, {type, TypeName, 0}
            )
        )
     || {Idx, TypeName} <- lists:enumerate(Types)
    ],
    {ok, OpenAPISpec} = spectra_openapi:endpoints_to_openapi(
        #{title => <<"Special Chars API">>, version => <<"1.0.0">>},
        Endpoints,
        [pre_encoded]
    ),
    assert_valid_openapi(OpenAPISpec).

identical_recursive_wrappers_share_component_test() ->
    ModA = rec_wrap_a,
    ModB = rec_wrap_b,
    ModC = rec_wrap_c,
    {ok, ModA, BinA} = spectra_test_compile:compile_module(
        "-module(rec_wrap_a).\n"
        "-export_type([nd/0, w/0]).\n"
        "-type nd() :: #{v := integer(), n => nd()}.\n"
        "-type w() :: #{x := nd()}.\n"
    ),
    {ok, ModB, BinB} = spectra_test_compile:compile_module(
        "-module(rec_wrap_b).\n"
        "-export_type([nd/0, w/0]).\n"
        "-type nd() :: #{v := integer(), n => nd()}.\n"
        "-type w() :: #{x := nd()}.\n"
    ),
    {ok, ModC, BinC} = spectra_test_compile:compile_module(
        "-module(rec_wrap_c).\n"
        "-export_type([nd/0, w/0]).\n"
        "-type nd() :: #{v := binary(), n => nd()}.\n"
        "-type w() :: #{x := nd()}.\n"
    ),
    PathA = spectra_test_compile:temp_beam_path("rec_wrap_a"),
    PathB = spectra_test_compile:temp_beam_path("rec_wrap_b"),
    PathC = spectra_test_compile:temp_beam_path("rec_wrap_c"),
    ok = file:write_file(PathA, BinA),
    ok = file:write_file(PathB, BinB),
    ok = file:write_file(PathC, BinC),
    try
        {module, ModA} = code:load_binary(ModA, PathA, BinA),
        {module, ModB} = code:load_binary(ModB, PathB, BinB),
        {module, ModC} = code:load_binary(ModC, PathC, BinC),
        Meta = #{title => <<"Wrapper Dedup API">>, version => <<"1.0.0">>},
        EA = spectra_openapi:add_response(
            spectra_openapi:endpoint(get, <<"/a">>),
            spectra_openapi:response_with_body(
                spectra_openapi:response(200, <<"A">>), ModA, {type, w, 0}
            )
        ),
        EB = spectra_openapi:add_response(
            spectra_openapi:endpoint(get, <<"/b">>),
            spectra_openapi:response_with_body(
                spectra_openapi:response(200, <<"B">>), ModB, {type, w, 0}
            )
        ),
        EC = spectra_openapi:add_response(
            spectra_openapi:endpoint(get, <<"/c">>),
            spectra_openapi:response_with_body(
                spectra_openapi:response(200, <<"C">>), ModC, {type, w, 0}
            )
        ),
        {ok, Spec} = spectra_openapi:endpoints_to_openapi(Meta, [EA, EB], [pre_encoded]),
        #{<<"components">> := #{<<"schemas">> := Schemas}} = Spec,
        ?assertEqual([<<"Nd0">>, <<"W0">>], lists:sort(maps:keys(Schemas))),
        assert_valid_openapi(Spec),
        ?assertError(
            badarg,
            spectra_openapi:endpoints_to_openapi(Meta, [EA, EC], [pre_encoded])
        )
    after
        lists:foreach(
            fun({Mod, Path}) ->
                code:purge(Mod),
                code:delete(Mod),
                file:delete(Path)
            end,
            [{ModA, PathA}, {ModB, PathB}, {ModC, PathC}]
        )
    end.

openapi_recursive_components_and_inline_test() ->
    with_nil_fields(omit_or_null, fun() ->
        TypeInfo = spectra_abstract_code:types_in_module(?MODULE),
        NodeListType = spectra_type_info:get_type(TypeInfo, node_list, 0),
        Meta = #{title => <<"Recursive API">>, version => <<"1.0.0">>},

        NodesEndpoint = spectra_openapi:add_response(
            spectra_openapi:endpoint(get, <<"/nodes">>),
            spectra_openapi:response_with_body(
                spectra_openapi:response(200, <<"Node">>), ?MODULE, {type, node_t, 0}
            )
        ),
        WrapperEndpoint = spectra_openapi:add_response(
            spectra_openapi:endpoint(get, <<"/wrapper">>),
            spectra_openapi:response_with_body(
                spectra_openapi:response(200, <<"Wrapper">>), ?MODULE, {type, node_wrapper, 0}
            )
        ),
        InlineListEndpoint = spectra_openapi:add_response(
            spectra_openapi:endpoint(get, <<"/inline-list">>),
            spectra_openapi:response_with_body(
                spectra_openapi:response(200, <<"List of nodes">>), ?MODULE, NodeListType
            )
        ),

        {ok, Spec} = spectra_openapi:endpoints_to_openapi(
            Meta, [NodesEndpoint, WrapperEndpoint, InlineListEndpoint], [pre_encoded]
        ),
        ?assertMatch(
            #{
                <<"paths">> := #{
                    <<"/nodes">> := #{
                        <<"get">> := #{
                            <<"responses">> := #{
                                <<"200">> := #{
                                    <<"content">> := #{
                                        <<"application/json">> := #{
                                            <<"schema">> := #{
                                                '$ref' := <<"#/components/schemas/NodeT0">>
                                            }
                                        }
                                    }
                                }
                            }
                        }
                    },
                    <<"/wrapper">> := #{
                        <<"get">> := #{
                            <<"responses">> := #{
                                <<"200">> := #{
                                    <<"content">> := #{
                                        <<"application/json">> := #{
                                            <<"schema">> := #{
                                                '$ref' := <<"#/components/schemas/NodeWrapper0">>
                                            }
                                        }
                                    }
                                }
                            }
                        }
                    },
                    <<"/inline-list">> := #{
                        <<"get">> := #{
                            <<"responses">> := #{
                                <<"200">> := #{
                                    <<"content">> := #{
                                        <<"application/json">> := #{
                                            <<"schema">> := #{
                                                type := <<"array">>,
                                                items := #{
                                                    '$ref' := <<"#/components/schemas/NodeT0">>
                                                }
                                            }
                                        }
                                    }
                                }
                            }
                        }
                    }
                },
                <<"components">> := #{
                    <<"schemas">> := #{
                        <<"NodeT0">> := #{
                            type := <<"object">>,
                            properties := #{
                                <<"next">> := #{
                                    anyOf := [
                                        #{'$ref' := <<"#/components/schemas/NodeT0">>},
                                        #{type := <<"null">>}
                                    ]
                                }
                            },
                            required := []
                        },
                        <<"NodeWrapper0">> := #{
                            type := <<"object">>,
                            properties := #{
                                <<"root">> := #{'$ref' := <<"#/components/schemas/NodeT0">>}
                            },
                            required := [<<"root">>]
                        }
                    }
                }
            },
            Spec
        ),
        assert_no_defs_key(Spec),
        assert_valid_openapi(Spec),

        {ok, Json} = spectra_openapi:endpoints_to_openapi(
            Meta, [NodesEndpoint, WrapperEndpoint, InlineListEndpoint], []
        ),
        Decoded = json:decode(iolist_to_binary(Json)),
        ?assertMatch(
            #{
                <<"components">> := #{
                    <<"schemas">> := #{
                        <<"NodeT0">> := #{
                            <<"properties">> := #{
                                <<"next">> := #{
                                    <<"anyOf">> := [
                                        #{<<"$ref">> := <<"#/components/schemas/NodeT0">>},
                                        #{<<"type">> := <<"null">>}
                                    ]
                                }
                            }
                        }
                    }
                }
            },
            Decoded
        ),
        assert_no_defs_key(Decoded),
        assert_valid_openapi(Decoded)
    end).

openapi_mutual_recursion_and_nullable_webhook_test() ->
    with_nil_fields(omit_or_null, fun() ->
        Meta = #{title => <<"Recursive Webhook API">>, version => <<"1.0.0">>},
        MutualA = spectra_openapi:add_response(
            spectra_openapi:endpoint(get, <<"/a">>),
            spectra_openapi:response_with_body(
                spectra_openapi:response(200, <<"A">>), ?MODULE, {type, mutual_a, 0}
            )
        ),
        MutualB = spectra_openapi:add_response(
            spectra_openapi:endpoint(get, <<"/b">>),
            spectra_openapi:response_with_body(
                spectra_openapi:response(200, <<"B">>), ?MODULE, {type, mutual_b, 0}
            )
        ),
        NodeEndpoint = spectra_openapi:add_response(
            spectra_openapi:endpoint(get, <<"/nodes">>),
            spectra_openapi:response_with_body(
                spectra_openapi:response(200, <<"Node">>), ?MODULE, {type, node_t, 0}
            )
        ),
        NullWebhook = spectra_openapi:add_response(
            spectra_openapi:with_nil_fields(
                spectra_openapi:with_request_body(
                    spectra_openapi:webhook(<<"nodeUpdated">>, post), ?MODULE, {type, node_t, 0}
                ),
                null
            ),
            spectra_openapi:response(204, <<"No content">>)
        ),

        {ok, Spec} = spectra_openapi:to_openapi(
            Meta, [MutualA, MutualB, NodeEndpoint], [NullWebhook], [pre_encoded]
        ),
        #{<<"components">> := #{<<"schemas">> := Schemas}} = Spec,
        ?assertEqual(
            [<<"MutualA0">>, <<"MutualB0">>, <<"NodeT0">>, <<"NodeT0Nullable">>],
            lists:sort(maps:keys(Schemas))
        ),
        ?assertMatch(
            #{
                <<"NodeT0">> := #{
                    required := [],
                    properties := #{
                        <<"next">> := #{
                            anyOf := [
                                #{'$ref' := <<"#/components/schemas/NodeT0">>},
                                #{type := <<"null">>}
                            ]
                        }
                    }
                },
                <<"NodeT0Nullable">> := #{
                    required := [<<"next">>],
                    properties := #{
                        <<"next">> := #{
                            anyOf := [
                                #{'$ref' := <<"#/components/schemas/NodeT0Nullable">>},
                                #{type := <<"null">>}
                            ]
                        }
                    }
                },
                <<"MutualA0">> := #{
                    properties := #{
                        <<"b">> := #{'$ref' := <<"#/components/schemas/MutualB0">>}
                    }
                },
                <<"MutualB0">> := #{
                    properties := #{
                        <<"a">> := #{'$ref' := <<"#/components/schemas/MutualA0">>}
                    }
                }
            },
            Schemas
        ),
        assert_no_defs_key(Spec),
        assert_valid_openapi(Spec),

        {ok, Json} = spectra_openapi:to_openapi(
            Meta, [MutualA, MutualB, NodeEndpoint], [NullWebhook], []
        ),
        Decoded = json:decode(iolist_to_binary(Json)),
        assert_no_defs_key(Decoded),
        assert_valid_openapi(Decoded)
    end).

openapi_inline_null_webhook_headers_dedup_and_lifted_doc_test() ->
    with_nil_fields(omit_or_null, fun() ->
        TypeInfo = spectra_abstract_code:types_in_module(?MODULE),
        NodeListType = spectra_type_info:get_type(TypeInfo, node_list, 0),
        Meta = #{title => <<"Extended Recursive API">>, version => <<"1.0.0">>},

        NodeEndpoint = spectra_openapi:add_response(
            spectra_openapi:endpoint(get, <<"/nodes">>),
            spectra_openapi:response_with_body(
                spectra_openapi:response(200, <<"Node">>), ?MODULE, {type, node_t, 0}
            )
        ),
        InlineNullWebhook = spectra_openapi:add_response(
            spectra_openapi:with_nil_fields(
                spectra_openapi:with_request_body(
                    spectra_openapi:webhook(<<"nodesBatch">>, post), ?MODULE, NodeListType
                ),
                null
            ),
            spectra_openapi:response(204, <<"Ack">>)
        ),
        HeaderAndParamEndpoint = spectra_openapi:add_response(
            spectra_openapi:with_parameter(
                spectra_openapi:with_request_body(
                    spectra_openapi:endpoint(post, <<"/map-node">>), ?MODULE, {type, map_node, 0}
                ),
                ?MODULE,
                #{name => <<"mn">>, in => query, required => false, schema => {type, map_node, 0}}
            ),
            spectra_openapi:response_with_header(
                spectra_openapi:response(200, <<"OK">>),
                <<"X-Doc-Node">>,
                ?MODULE,
                #{schema => {type, doc_param_node, 0}}
            )
        ),
        DocParamEndpoint = spectra_openapi:add_response(
            spectra_openapi:with_parameter(
                spectra_openapi:endpoint(get, <<"/doc-param">>),
                ?MODULE,
                #{
                    name => <<"dn">>,
                    in => query,
                    required => false,
                    schema => {type, doc_param_node, 0}
                }
            ),
            spectra_openapi:response(200, <<"OK">>)
        ),
        {ok, Spec} = spectra_openapi:to_openapi(
            Meta,
            [NodeEndpoint, HeaderAndParamEndpoint, DocParamEndpoint],
            [InlineNullWebhook],
            [pre_encoded]
        ),
        #{
            <<"components">> := #{<<"schemas">> := Schemas},
            <<"paths">> := #{
                <<"/doc-param">> := #{<<"get">> := #{<<"parameters">> := [DocParam]}},
                <<"/map-node">> := #{
                    <<"post">> := #{
                        <<"parameters">> := [MapNodeParam],
                        <<"responses">> := #{
                            <<"200">> := #{<<"headers">> := #{<<"X-Doc-Node">> := DocHeader}}
                        }
                    }
                }
            }
        } = Spec,
        ?assertEqual(
            [<<"DocParamNode0">>, <<"MapNode0">>, <<"NodeT0">>, <<"NodeT0_2">>],
            lists:sort(maps:keys(Schemas))
        ),
        ?assertEqual(
            #{'$ref' => <<"#/components/schemas/MapNode0">>},
            maps:get(<<"schema">>, MapNodeParam)
        ),
        ?assertMatch(
            #{
                <<"description">> := <<"Recursive param doc">>,
                <<"deprecated">> := true,
                <<"schema">> := #{'$ref' := <<"#/components/schemas/DocParamNode0">>}
            },
            DocParam
        ),
        ?assertMatch(
            #{
                <<"description">> := <<"Recursive param doc">>,
                <<"deprecated">> := true,
                <<"schema">> := #{'$ref' := <<"#/components/schemas/DocParamNode0">>}
            },
            DocHeader
        ),
        DocParamSchema = maps:get(<<"DocParamNode0">>, Schemas),
        ?assertNot(maps:is_key(description, DocParamSchema)),
        ?assertNot(maps:is_key(deprecated, DocParamSchema)),
        assert_no_defs_key(Spec),
        assert_valid_openapi(Spec)
    end).

assert_no_defs_key(Map) when is_map(Map) ->
    ?assertNot(maps:is_key('$defs', Map)),
    ?assertNot(maps:is_key(<<"$defs">>, Map)),
    lists:foreach(fun assert_no_defs_key/1, maps:values(Map));
assert_no_defs_key(List) when is_list(List) ->
    lists:foreach(fun assert_no_defs_key/1, List);
assert_no_defs_key(_) ->
    ok.

assert_no_nested_defs(Map) when is_map(Map) ->
    assert_no_defs_key(Map).

has_def_key(Target, Defs) ->
    maps:is_key(Target, Defs) orelse
        try
            maps:is_key(binary_to_existing_atom(Target, utf8), Defs)
        catch
            error:badarg -> false
        end.
