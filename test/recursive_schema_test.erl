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

-type cyclic_doc_a() :: cyclic_doc_b() | undefined.
-type cyclic_doc_b() :: cyclic_doc_a() | undefined.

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

assert_valid_openapi(OpenAPISpec) ->
    case openapi_validator_helper:validate_openapi_3_1(OpenAPISpec) of
        ok -> ok;
        {skip, Reason} -> io:format("Skipping OpenAPI validation: ~ts~n", [Reason]);
        {error, {validation_failed, Output}} -> erlang:error({openapi_validation_failed, Output})
    end.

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
        json_schema_validator_helper:validate_or_skip(Schema),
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
        json_schema_validator_helper:validate_or_skip(Schema),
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
        json_schema_validator_helper:validate_or_skip(Schema),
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
    ?assertEqual(
        #{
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
        RecSchema
    ),
    json_schema_validator_helper:validate_or_skip(RecSchema),

    AliasSchema = spectra:schema(json_schema, ?MODULE, {type, tree_t, 0}, [pre_encoded]),
    ?assertEqual(
        #{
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
        AliasSchema
    ),
    json_schema_validator_helper:validate_or_skip(AliasSchema).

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
    json_schema_validator_helper:validate_or_skip(Schema).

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
    json_schema_validator_helper:validate_or_skip(MapSchema),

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
    json_schema_validator_helper:validate_or_skip(UnionSchema).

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
                        <<"b">> => #{
                            type => <<"object">>,
                            additionalProperties => false,
                            properties => #{
                                <<"label">> => #{type => <<"string">>},
                                <<"a">> => #{'$ref' => <<"#/$defs/MutualA0">>}
                            },
                            required => [<<"label">>]
                        }
                    },
                    required => [<<"val">>]
                }
            }
        },
        LocalSchema
    ),
    json_schema_validator_helper:validate_or_skip(LocalSchema),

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
                        <<"b">> => #{
                            type => <<"object">>,
                            additionalProperties => false,
                            properties => #{
                                <<"label">> => #{type => <<"string">>},
                                <<"a">> => #{'$ref' => <<"#/$defs/A0">>}
                            },
                            required => [<<"label">>]
                        }
                    },
                    required => [<<"val">>]
                }
            }
        },
        RemoteSchema
    ),
    json_schema_validator_helper:validate_or_skip(RemoteSchema),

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
        json_schema_validator_helper:validate_or_skip(PairSchema)
    end).

parameterized_recursive_types_distinct_defs_test() ->
    Schema = spectra:schema(json_schema, ?MODULE, {type, two_trees, 0}, [pre_encoded]),
    ?assertEqual(
        #{
            '$schema' => ?SCHEMA_2020_12,
            type => <<"object">>,
            additionalProperties => false,
            properties => #{
                <<"ints">> => #{'$ref' => <<"#/$defs/GenTree1">>},
                <<"strs">> => #{'$ref' => <<"#/$defs/GenTree1_2">>}
            },
            required => [<<"strs">>, <<"ints">>],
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
        Schema
    ),
    json_schema_validator_helper:validate_or_skip(Schema).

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
        json_schema_validator_helper:validate_or_skip(MetaNodeSchema),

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
        json_schema_validator_helper:validate_or_skip(AliasedSchema)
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
            '$ref' => <<"#/$defs/RecLit0">>,
            '$defs' => #{
                <<"RecLit0">> => #{
                    anyOf => [
                        #{enum => [<<"foo">>]},
                        #{'$ref' => <<"#/$defs/RecLit0">>}
                    ]
                }
            }
        },
        RecLitSchema
    ),
    json_schema_validator_helper:validate_or_skip(RecLitSchema),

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
        #{<<"components">> := #{<<"schemas">> := #{<<"CyclicDocA0">> := _}}},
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
        #{<<"components">> := #{<<"schemas">> := #{<<"CyclicDocA0">> := _}}},
        CyclicParamSpec
    ).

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
                        <<"b">> := #{
                            properties := #{
                                <<"a">> := #{'$ref' := <<"#/components/schemas/MutualA0">>}
                            }
                        }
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

assert_no_defs_key(Map) when is_map(Map) ->
    ?assertNot(maps:is_key('$defs', Map)),
    ?assertNot(maps:is_key(<<"$defs">>, Map)),
    lists:foreach(fun assert_no_defs_key/1, maps:values(Map));
assert_no_defs_key(List) when is_list(List) ->
    lists:foreach(fun assert_no_defs_key/1, List);
assert_no_defs_key(_) ->
    ok.
