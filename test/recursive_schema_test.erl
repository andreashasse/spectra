-module(recursive_schema_test).

-include_lib("eunit/include/eunit.hrl").
-include("../include/spectra.hrl").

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

-type disc_leaf() :: #{type := leaf, value := integer()}.
-type disc_branch() :: #{type := branch, children := [disc_field_tree()]}.
-spectra(#{discriminator => #{property => <<"type">>, source => field}}).
-type disc_field_tree() :: disc_leaf() | disc_branch() | undefined.

-record(disc_end, {value :: integer()}).
-record(disc_fork, {children :: [disc_record_tree()]}).
-spectra(#{discriminator => #{property => <<"kind">>, source => record_name}}).
-type disc_record_tree() :: #disc_end{} | #disc_fork{}.

%% The member recurses to itself outside the union, where it has no tag
-record(disc_link, {next :: #disc_link{} | undefined}).
-type disc_link_alias() :: #disc_link{}.
-spectra(#{discriminator => #{property => <<"kind">>, source => record_name}}).
-type disc_chain() :: disc_link_alias() | #disc_end{}.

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

schema(Type) ->
    schema(?MODULE, Type).

schema(Mod, Type) ->
    spectra:schema(json_schema, Mod, Type, [pre_encoded]).

get_endpoint(Path, Mod, Type) ->
    spectra_openapi:add_response(
        spectra_openapi:endpoint(get, Path),
        spectra_openapi:response_with_body(spectra_openapi:response(200, <<"OK">>), Mod, Type)
    ).

to_openapi_spec(Endpoints) ->
    spectra_openapi:endpoints_to_openapi(
        #{title => <<"Test API">>, version => <<"1.0.0">>}, Endpoints, [pre_encoded]
    ).

node_t_schema(NextProp, Required) ->
    #{
        '$schema' => ?SCHEMA_2020_12,
        '$ref' => <<"#/$defs/NodeT0">>,
        '$defs' => #{
            <<"NodeT0">> => #{
                type => <<"object">>,
                properties => #{<<"next">> => NextProp},
                required => Required
            }
        }
    }.

with_compiled_modules(Specs, Fun) ->
    Loaded = lists:map(
        fun({Mod, Src}) ->
            {ok, Mod, Bin} = spectra_test_compile:compile_module(Src),
            Path = spectra_test_compile:temp_beam_path(atom_to_list(Mod)),
            ok = file:write_file(Path, Bin),
            {module, Mod} = code:load_binary(Mod, Path, Bin),
            {Mod, Path}
        end,
        Specs
    ),
    try
        Fun()
    after
        lists:foreach(
            fun({Mod, Path}) ->
                code:purge(Mod),
                code:delete(Mod),
                file:delete(Path)
            end,
            Loaded
        )
    end.

issue_225_repro_omit_or_null_test() ->
    with_nil_fields(omit_or_null, fun() ->
        Schema = schema({type, node_t, 0}),
        NextProp = #{anyOf => [#{'$ref' => <<"#/$defs/NodeT0">>}, #{type => <<"null">>}]},
        ?assertEqual(node_t_schema(NextProp, []), Schema),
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
        Schema = schema({type, node_t, 0}),
        ?assertEqual(node_t_schema(#{'$ref' => <<"#/$defs/NodeT0">>}, []), Schema),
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
        Schema = schema({type, node_t, 0}),
        NextProp = #{anyOf => [#{'$ref' => <<"#/$defs/NodeT0">>}, #{type => <<"null">>}]},
        ?assertEqual(node_t_schema(NextProp, [<<"next">>]), Schema),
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
    RecSchema = schema({record, tree}),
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

    AliasSchema = schema({type, tree_t, 0}),
    ?assertEqual(Expected, AliasSchema),
    assert_valid_json_schema(AliasSchema).

record_field_overrides_do_not_collide_test() ->
    Schema = schema({type, rec_box, 0}),
    ?assertMatch(
        #{
            '$ref' := <<"#/$defs/RecBox0">>,
            '$defs' := #{
                <<"RecBox0">> := #{
                    properties := #{
                        <<"value">> := #{
                            anyOf := [
                                #{'$ref' := <<"#/$defs/RecBox0">>},
                                #{
                                    type := <<"object">>,
                                    properties := #{<<"value">> := #{type := <<"integer">>}},
                                    required := [<<"value">>]
                                }
                            ]
                        }
                    }
                }
            }
        },
        Schema
    ),
    assert_valid_json_schema(Schema).

recursive_map_and_union_test() ->
    MapSchema = schema({type, map_node, 0}),
    ?assertEqual(
        #{
            '$schema' => ?SCHEMA_2020_12,
            '$ref' => <<"#/$defs/MapNode0">>,
            '$defs' => #{
                <<"MapNode0">> => #{
                    type => <<"object">>,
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

    UnionSchema = schema({type, json_val, 0}),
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

reject_unknown_fields_on_recursive_types_test() ->
    Options = [pre_encoded, {unknown_fields, reject}],
    MapSchema = spectra:schema(json_schema, ?MODULE, {type, mutual_a, 0}, Options),
    ?assertMatch(
        #{
            '$defs' := #{
                <<"MutualA0">> := #{additionalProperties := false},
                <<"MutualB0">> := #{additionalProperties := false}
            }
        },
        MapSchema
    ),
    assert_valid_json_schema(MapSchema),
    Valid = #{<<"val">> => 1, <<"b">> => #{<<"label">> => <<"x">>}},
    Invalid = #{<<"val">> => 1, <<"b">> => #{<<"label">> => <<"x">>, <<"extra">> => 1}},
    validate_instances_or_skip(MapSchema, [Valid], [Invalid]),
    ?assertMatch(
        {error, [#sp_error{type = unknown_field, location = [b, <<"extra">>]}]},
        spectra:decode(json, ?MODULE, {type, mutual_a, 0}, Invalid, [
            pre_decoded, {unknown_fields, reject}
        ])
    ),

    RecordSchema = spectra:schema(json_schema, ?MODULE, {record, tree}, Options),
    ?assertMatch(#{'$defs' := #{<<"Tree">> := #{additionalProperties := false}}}, RecordSchema),
    assert_valid_json_schema(RecordSchema).

reject_unknown_fields_openapi_recursive_types_test() ->
    application:set_env(spectra, unknown_fields, reject),
    try
        {ok, Spec} = to_openapi_spec([
            get_endpoint(<<"/nodes">>, ?MODULE, {type, node_wrapper, 0})
        ]),
        ?assertMatch(
            #{
                <<"components">> := #{
                    <<"schemas">> := #{
                        <<"NodeWrapper0">> := #{additionalProperties := false},
                        <<"NodeT0">> := #{additionalProperties := false}
                    }
                }
            },
            Spec
        ),
        assert_valid_openapi(Spec)
    after
        application:unset_env(spectra, unknown_fields)
    end.

mutual_recursion_and_deduplication_test() ->
    LocalSchema = schema({type, mutual_a, 0}),
    ?assertEqual(
        #{
            '$schema' => ?SCHEMA_2020_12,
            '$ref' => <<"#/$defs/MutualA0">>,
            '$defs' => #{
                <<"MutualA0">> => #{
                    type => <<"object">>,
                    properties => #{
                        <<"val">> => #{type => <<"integer">>},
                        <<"b">> => #{'$ref' => <<"#/$defs/MutualB0">>}
                    },
                    required => [<<"val">>]
                },
                <<"MutualB0">> => #{
                    type => <<"object">>,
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

    RemoteSchema = schema(recursive_remote_a, {type, a, 0}),
    ?assertMatch(
        #{
            '$ref' := <<"#/$defs/A0">>,
            '$defs' := #{
                <<"A0">> := #{properties := #{<<"b">> := #{'$ref' := <<"#/$defs/B0">>}}},
                <<"B0">> := #{properties := #{<<"a">> := #{'$ref' := <<"#/$defs/A0">>}}}
            }
        },
        RemoteSchema
    ),
    assert_valid_json_schema(RemoteSchema),

    with_nil_fields(omit_or_null, fun() ->
        PairSchema = schema({type, node_pair, 0}),
        ?assertMatch(
            #{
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
    Schema = schema({type, two_trees, 0}),
    ?assertMatch(
        #{
            type := <<"object">>,
            properties := #{
                <<"ints">> := #{'$ref' := <<"#/$defs/GenTree1">>},
                <<"strs">> := #{'$ref' := <<"#/$defs/GenTree1_2">>}
            },
            '$defs' := #{
                <<"GenTree1">> := #{
                    properties := #{
                        <<"value">> := #{type := <<"integer">>},
                        <<"children">> := #{items := #{'$ref' := <<"#/$defs/GenTree1">>}}
                    }
                },
                <<"GenTree1_2">> := #{
                    properties := #{
                        <<"value">> := #{type := <<"string">>},
                        <<"children">> := #{items := #{'$ref' := <<"#/$defs/GenTree1_2">>}}
                    }
                }
            }
        },
        Schema
    ),
    #{'$defs' := #{<<"GenTree1">> := IntTree, <<"GenTree1_2">> := StrTree}} = Schema,
    ?assertEqual([<<"children">>, <<"value">>], lists:sort(maps:get(required, IntTree))),
    ?assertEqual([<<"children">>, <<"value">>], lists:sort(maps:get(required, StrTree))),
    assert_valid_json_schema(Schema).

spectra_metadata_on_recursive_types_test() ->
    with_nil_fields(omit_or_null, fun() ->
        MetaNodeSchema = schema({type, meta_node_t, 0}),
        ?assertMatch(
            #{
                '$ref' := <<"#/$defs/MetaNodeT0">>,
                '$defs' := #{
                    <<"MetaNodeT0">> := #{
                        title := <<"MetaNode">>,
                        description := <<"Recursive node">>,
                        properties := #{
                            <<"v">> := #{type := <<"integer">>},
                            <<"next">> := #{
                                anyOf := [
                                    #{'$ref' := <<"#/$defs/MetaNodeT0">>},
                                    #{type := <<"null">>}
                                ]
                            }
                        },
                        required := [<<"v">>]
                    }
                }
            },
            MetaNodeSchema
        ),
        assert_valid_json_schema(MetaNodeSchema),

        AliasedSchema = schema({type, aliased_map_node, 0}),
        ?assertMatch(
            #{
                type := <<"object">>,
                properties := #{
                    <<"v">> := #{type := <<"integer">>},
                    <<"next">> := #{'$ref' := <<"#/$defs/MapNode0">>}
                },
                required := [<<"v">>],
                '$defs' := #{
                    <<"MapNode0">> := #{
                        properties := #{
                            <<"value">> := #{type := <<"integer">>},
                            <<"next">> := #{'$ref' := <<"#/$defs/MapNode0">>}
                        }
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

    ?assertError({type_not_supported, _}, schema({type, rec_key_map, 0})),

    RecLitSchema = schema({type, rec_lit, 0}),
    ?assertEqual(
        #{'$schema' => ?SCHEMA_2020_12, type => <<"string">>, enum => [<<"foo">>]}, RecLitSchema
    ),
    assert_valid_json_schema(RecLitSchema),
    validate_instances_or_skip(RecLitSchema, [<<"foo">>], [<<"zzz">>]),

    RecMixedSchema = schema({type, rec_mixed, 0}),
    ?assertEqual(
        #{
            '$schema' => ?SCHEMA_2020_12,
            anyOf => [#{enum => [<<"foo">>]}, #{type => <<"integer">>}]
        },
        RecMixedSchema
    ),
    assert_valid_json_schema(RecMixedSchema),
    validate_instances_or_skip(RecMixedSchema, [<<"foo">>, 42], [<<"zzz">>]),

    ?assertError({type_not_supported, _}, schema({type, empty_a, 0})),

    with_nil_fields(omit_or_null, fun() ->
        ?assertEqual(
            #{'$schema' => ?SCHEMA_2020_12, type => <<"null">>}, schema({type, cyclic_doc_a, 0})
        )
    end),
    with_nil_fields(omit, fun() ->
        ?assertEqual(
            #{'$schema' => ?SCHEMA_2020_12, type => <<"null">>}, schema({type, cyclic_doc_a, 0})
        )
    end),

    CyclicEndpoint = spectra_openapi:add_response(
        spectra_openapi:with_request_body(
            spectra_openapi:endpoint(post, <<"/cyclic">>), ?MODULE, {type, cyclic_doc_a, 0}
        ),
        spectra_openapi:response(200, <<"OK">>)
    ),
    {ok, CyclicSpec} = to_openapi_spec([CyclicEndpoint]),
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
    {ok, CyclicParamSpec} = to_openapi_spec([CyclicParamEndpoint]),
    ?assertMatch(
        #{<<"components">> := #{<<"schemas">> := #{<<"CyclicDocA0">> := #{type := <<"null">>}}}},
        CyclicParamSpec
    ),
    assert_valid_openapi(CyclicParamSpec).

codec_with_recursive_types_test() ->
    with_codecs(#{{dict, {type, dict, 2}} => spectra_dict_codec}, fun() ->
        with_nil_fields(omit_or_null, fun() ->
            DvalSchema = schema({type, dval, 0}),
            ?assertMatch(
                #{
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
            assert_no_defs_key(maps:get(properties, DvalSchema)),
            assert_valid_json_schema(DvalSchema),
            validate_instances_or_skip(
                DvalSchema,
                [#{<<"d">> => #{<<"k">> => #{<<"next">> => null}}}],
                [#{<<"d">> => #{<<"k">> => #{<<"next">> => 42}}}]
            ),

            DrecSchema = schema({type, drec, 0}),
            ?assertMatch(
                #{
                    '$ref' := <<"#/$defs/Drec0">>,
                    '$defs' := #{
                        <<"Drec0">> := #{
                            properties := #{
                                <<"d">> := #{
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

            SelfDictSchema = schema({type, self_dict, 0}),
            ?assertMatch(
                #{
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

            {ok, OpenAPISpec} = to_openapi_spec([
                get_endpoint(<<"/dval">>, ?MODULE, {type, dval, 0}),
                get_endpoint(<<"/drec">>, ?MODULE, {type, drec, 0})
            ]),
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
            Schema = schema({type, ext_def_wrapper, 0}),
            ?assertMatch(
                #{
                    properties := #{
                        <<"existing">> := #{'$ref' := <<"#/$defs/NodeT0">>},
                        <<"custom">> := #{'$ref' := <<"#/$defs/NodeT0_2">>}
                    },
                    '$defs' := #{<<"NodeT0">> := _, <<"NodeT0_2">> := _}
                },
                Schema
            ),
            assert_no_defs_key(maps:get(properties, Schema)),
            assert_valid_json_schema(Schema),
            validate_instances_or_skip(
                Schema,
                [#{<<"existing">> => #{}, <<"custom">> => #{<<"value">> => 1}}],
                [#{<<"existing">> => #{}, <<"custom">> => #{<<"value">> => <<"bad">>}}]
            ),

            {ok, OpenAPISpec} = to_openapi_spec([
                get_endpoint(<<"/ext">>, ?MODULE, {type, ext_def_wrapper, 0})
            ]),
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

            DirectSchema = schema({type, ext_def_node, 0}),
            ?assertMatch(
                #{'$ref' := <<"#/$defs/NodeT0">>, '$defs' := #{<<"NodeT0">> := _}},
                DirectSchema
            ),
            assert_valid_json_schema(DirectSchema)
        end)
    end).

unicode_type_names_test() ->
    UniSchema = schema({type, uni, 0}),
    ?assertEqual(
        #{
            '$schema' => ?SCHEMA_2020_12,
            type => <<"object">>,
            properties => #{<<"a">> => #{type => <<"integer">>}},
            required => [<<"a">>]
        },
        UniSchema
    ),
    assert_valid_json_schema(UniSchema),

    LatinRecSchema = schema({type, 'é', 0}),
    assert_valid_json_schema(LatinRecSchema),
    ?assert(is_binary(iolist_to_binary(spectra:schema(json_schema, ?MODULE, {type, 'é', 0}, [])))),

    CyrRecSchema = schema({type, 'имя_рек', 0}),
    assert_valid_json_schema(CyrRecSchema),
    ?assert(
        is_binary(iolist_to_binary(spectra:schema(json_schema, ?MODULE, {type, 'имя_рек', 0}, [])))
    ),
    validate_instances_or_skip(CyrRecSchema, [#{}, #{<<"next">> => #{}}], [#{<<"next">> => 1}]),

    {ok, OpenAPISpec} = to_openapi_spec([
        get_endpoint(<<"/uni">>, ?MODULE, {type, uni, 0}),
        get_endpoint(<<"/cyr">>, ?MODULE, {type, 'имя_рек', 0}),
        get_endpoint(<<"/latin">>, ?MODULE, {type, 'é', 0})
    ]),
    assert_valid_openapi(OpenAPISpec).

layered_cycle_no_exponential_blowup_test() ->
    Schema = schema({type, layer_0, 0}),
    ?assertEqual(20, map_size(maps:get('$defs', Schema))),
    assert_valid_json_schema(Schema).

parameterized_args_growth_and_permutation_test() ->
    SwapSchema = schema({type, swap_root, 0}),
    assert_valid_json_schema(SwapSchema),
    validate_instances_or_skip(
        SwapSchema,
        [#{<<"val">> => 1, <<"next">> => #{<<"val">> => <<"a">>, <<"next">> => #{<<"val">> => 2}}}],
        [#{<<"val">> => <<"not-int">>}]
    ),

    assert_valid_json_schema(schema({type, nested_box_p, 0})),
    assert_valid_json_schema(schema({type, const_step_root, 0})),

    ?assertError({type_not_supported, _}, schema({type, grow_root, 0})),
    ?assertError({type_not_supported, _}, schema({type, grow_lit_root, 0})),
    ?assertError({type_not_supported, _}, schema({type, grow_key_map, 0})).

special_chars_in_def_names_test() ->
    Types = ['a/b', 'a~b', 'a b', 'a%b'],
    lists:foreach(
        fun(TypeName) ->
            Schema = schema({type, TypeName, 0}),
            assert_valid_json_schema(Schema),
            validate_instances_or_skip(Schema, [#{}, #{<<"next">> => #{}}], [#{<<"next">> => 1}])
        end,
        Types
    ),
    Endpoints = [
        get_endpoint(<<"/", (integer_to_binary(Idx))/binary>>, ?MODULE, {type, TypeName, 0})
     || {Idx, TypeName} <- lists:enumerate(Types)
    ],
    {ok, OpenAPISpec} = to_openapi_spec(Endpoints),
    assert_valid_openapi(OpenAPISpec).

identical_recursive_wrappers_share_component_test() ->
    Sources = [
        {rec_wrap_a,
            "-module(rec_wrap_a).\n"
            "-export_type([nd/0, w/0]).\n"
            "-type nd() :: #{v := integer(), n => nd()}.\n"
            "-type w() :: #{x := nd()}.\n"},
        {rec_wrap_b,
            "-module(rec_wrap_b).\n"
            "-export_type([nd/0, w/0]).\n"
            "-type nd() :: #{v := integer(), n => nd()}.\n"
            "-type w() :: #{x := nd()}.\n"},
        {rec_wrap_c,
            "-module(rec_wrap_c).\n"
            "-export_type([nd/0, w/0]).\n"
            "-type nd() :: #{v := binary(), n => nd()}.\n"
            "-type w() :: #{x := nd()}.\n"}
    ],
    with_compiled_modules(Sources, fun() ->
        EA = get_endpoint(<<"/a">>, rec_wrap_a, {type, w, 0}),
        EB = get_endpoint(<<"/b">>, rec_wrap_b, {type, w, 0}),
        EC = get_endpoint(<<"/c">>, rec_wrap_c, {type, w, 0}),
        {ok, Spec} = to_openapi_spec([EA, EB]),
        #{<<"components">> := #{<<"schemas">> := Schemas}} = Spec,
        ?assertEqual([<<"Nd0">>, <<"W0">>], lists:sort(maps:keys(Schemas))),
        assert_valid_openapi(Spec),
        ?assertError(badarg, to_openapi_spec([EA, EC]))
    end).

openapi_recursive_components_and_inline_test() ->
    with_nil_fields(omit_or_null, fun() ->
        TypeInfo = spectra_abstract_code:types_in_module(?MODULE),
        NodeListType = spectra_type_info:get_type(TypeInfo, node_list, 0),
        Endpoints = [
            get_endpoint(<<"/nodes">>, ?MODULE, {type, node_t, 0}),
            get_endpoint(<<"/wrapper">>, ?MODULE, {type, node_wrapper, 0}),
            get_endpoint(<<"/inline-list">>, ?MODULE, NodeListType)
        ],
        {ok, Spec} = to_openapi_spec(Endpoints),
        #{<<"paths">> := Paths, <<"components">> := #{<<"schemas">> := Schemas}} = Spec,
        ?assertMatch(
            #{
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
                                            items := #{'$ref' := <<"#/components/schemas/NodeT0">>}
                                        }
                                    }
                                }
                            }
                        }
                    }
                }
            },
            Paths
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
                <<"NodeWrapper0">> := #{
                    required := [<<"root">>],
                    properties := #{<<"root">> := #{'$ref' := <<"#/components/schemas/NodeT0">>}}
                }
            },
            Schemas
        ),
        assert_no_defs_key(Spec),
        assert_valid_openapi(Spec),

        {ok, Json} = spectra_openapi:endpoints_to_openapi(
            #{title => <<"Test API">>, version => <<"1.0.0">>}, Endpoints, []
        ),
        Decoded = json:decode(iolist_to_binary(Json)),
        assert_no_defs_key(Decoded),
        assert_valid_openapi(Decoded)
    end).

openapi_mutual_recursion_and_nullable_webhook_test() ->
    with_nil_fields(omit_or_null, fun() ->
        Meta = #{title => <<"Recursive Webhook API">>, version => <<"1.0.0">>},
        Endpoints = [
            get_endpoint(<<"/a">>, ?MODULE, {type, mutual_a, 0}),
            get_endpoint(<<"/b">>, ?MODULE, {type, mutual_b, 0}),
            get_endpoint(<<"/nodes">>, ?MODULE, {type, node_t, 0})
        ],
        NullWebhook = spectra_openapi:add_response(
            spectra_openapi:with_nil_fields(
                spectra_openapi:with_request_body(
                    spectra_openapi:webhook(<<"nodeUpdated">>, post), ?MODULE, {type, node_t, 0}
                ),
                null
            ),
            spectra_openapi:response(204, <<"No content">>)
        ),
        {ok, Spec} = spectra_openapi:to_openapi(Meta, Endpoints, [NullWebhook], [pre_encoded]),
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
                    properties := #{<<"b">> := #{'$ref' := <<"#/components/schemas/MutualB0">>}}
                },
                <<"MutualB0">> := #{
                    properties := #{<<"a">> := #{'$ref' := <<"#/components/schemas/MutualA0">>}}
                }
            },
            Schemas
        ),
        assert_no_defs_key(Spec),
        assert_valid_openapi(Spec),

        {ok, Json} = spectra_openapi:to_openapi(Meta, Endpoints, [NullWebhook], []),
        Decoded = json:decode(iolist_to_binary(Json)),
        assert_no_defs_key(Decoded),
        assert_valid_openapi(Decoded)
    end).

openapi_inline_null_webhook_headers_dedup_and_lifted_doc_test() ->
    with_nil_fields(omit_or_null, fun() ->
        TypeInfo = spectra_abstract_code:types_in_module(?MODULE),
        NodeListType = spectra_type_info:get_type(TypeInfo, node_list, 0),
        Meta = #{title => <<"Extended Recursive API">>, version => <<"1.0.0">>},

        NodeEndpoint = get_endpoint(<<"/nodes">>, ?MODULE, {type, node_t, 0}),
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
        ExpectedDocRef = #{
            <<"description">> => <<"Recursive param doc">>,
            <<"deprecated">> => true,
            <<"schema">> => #{'$ref' => <<"#/components/schemas/DocParamNode0">>}
        },
        DocKeys = maps:keys(ExpectedDocRef),
        ?assertEqual(ExpectedDocRef, maps:with(DocKeys, DocParam)),
        ?assertEqual(ExpectedDocRef, maps:with(DocKeys, DocHeader)),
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

has_def_key(Target, Defs) ->
    maps:is_key(Target, Defs) orelse
        try
            maps:is_key(binary_to_existing_atom(Target, utf8), Defs)
        catch
            error:badarg -> false
        end.

recursive_discriminated_unions_test() ->
    Cases = [
        {disc_field_tree,
            [
                #{type => branch, children => [#{type => leaf, value => 1}, undefined]},
                undefined
            ],
            [
                #{<<"type">> => <<"branch">>, <<"children">> => [#{<<"type">> => <<"leaf">>}]},
                #{<<"value">> => 1}
            ]},
        {disc_record_tree, [#disc_fork{children = [#disc_end{value = 1}]}], [
            #{<<"kind">> => <<"disc_fork">>, <<"children">> => [#{<<"value">> => 1}]},
            null
        ]},
        {disc_chain, [#disc_link{next = #disc_link{next = undefined}}], [
            #{<<"next">> => #{}},
            #{<<"kind">> => <<"disc_link">>, <<"next">> => #{<<"kind">> => <<"disc_link">>}}
        ]}
    ],
    lists:foreach(
        fun({Type, Values, Invalid}) ->
            Schema = spectra:schema(
                json_schema, ?MODULE, Type, [pre_encoded, {unknown_fields, reject}]
            ),
            Encoded = [
                begin
                    {ok, Json} = spectra:encode(json, ?MODULE, Type, Value),
                    Bin = iolist_to_binary(Json),
                    ?assertEqual(
                        {ok, Value},
                        spectra:decode(json, ?MODULE, Type, Bin, [{unknown_fields, reject}])
                    ),
                    json:decode(Bin)
                end
             || Value <- Values
            ],
            assert_valid_json_schema(Schema),
            assert_all_refs_resolve(Schema),
            validate_instances_or_skip(Schema, Encoded, Invalid)
        end,
        Cases
    ).

%% Every case starts the external validator, which together can take more than
%% the default 5 seconds.
recursive_discriminated_unions_openapi_test_() ->
    {timeout, 60, fun() ->
        with_nil_fields(omit_or_null, fun() ->
            lists:foreach(
                fun(Type) -> assert_all_positions_valid(?MODULE, Type) end,
                [disc_field_tree, disc_record_tree, disc_chain]
            )
        end)
    end}.

%% Uses the type as a body, a parameter, a null webhook payload and all at once.
assert_all_positions_valid(Mod, Type) ->
    Ref = {type, Type, 0},
    Body = get_endpoint(<<"/body">>, Mod, Ref),
    Param = spectra_openapi:add_response(
        spectra_openapi:with_parameter(
            spectra_openapi:endpoint(get, <<"/param">>),
            Mod,
            #{name => <<"q">>, in => query, required => false, schema => Ref}
        ),
        spectra_openapi:response(200, <<"OK">>)
    ),
    Webhook = spectra_openapi:with_nil_fields(
        spectra_openapi:with_request_body(spectra_openapi:webhook(<<"sent">>, post), Mod, Ref),
        null
    ),
    lists:foreach(
        fun({Endpoints, Webhooks}) ->
            {ok, Spec} = spectra_openapi:to_openapi(
                #{title => <<"T">>, version => <<"1">>}, Endpoints, Webhooks, [pre_encoded]
            ),
            assert_valid_openapi(Spec)
        end,
        [
            {[Body], []},
            {[Param], []},
            {[Body, Param], []},
            {[], [Webhook]},
            {[Body, Param], [Webhook]}
        ]
    ).

codec_schema_reentry_openapi_test_() ->
    {timeout, 60, fun codec_schema_reentry_openapi/0}.

codec_schema_reentry_openapi() ->
    Source = fun(Mod, Types, Inner) ->
        "-module(" ++ Mod ++
            ").\n"
            "-behaviour(spectra_codec).\n"
            "-export([encode/6, decode/6, schema/5]).\n"
            "-export_type([root/0]).\n" ++ Types ++
            "encode(_F, _TI, _Ref, _T, D, _C) -> {ok, D}.\n"
            "decode(_F, _TI, _Ref, _T, D, _C) -> {ok, D}.\n"
            "schema(_F, _TI, {type, wrap, 0}, _T, _C) -> #{type => <<\"object\">>, properties => #{<<\"w\">> => maps:remove('$schema', spectra:schema(json_schema, " ++
            Mod ++ ", {type, " ++ Inner ++
            ", 0}, [pre_encoded]))}}; schema(_F, _TI, _Ref, _T, _C) -> continue.\n"
    end,
    Sources = [
        {disc_reentry_inline,
            Source(
                "disc_reentry_inline",
                "-spectra(#{discriminator => #{property => <<\"type\">>, source => field}}).\n"
                "-type inl() :: #{type := a, v := integer()} | #{type := b}.\n"
                "-type wrap() :: {w, inl()}.\n"
                "-type root() :: #{i := wrap()}.\n",
                "inl"
            )},
        {plain_reentry_recursive,
            Source(
                "plain_reentry_recursive",
                "-type wrap() :: {w, root()}.\n"
                "-type root() :: #{w => wrap()} | integer().\n",
                "root"
            )},
        {disc_reentry_recursive,
            Source(
                "disc_reentry_recursive",
                "-record(node, {w :: wrap()}).\n"
                "-record(leaf, {v :: integer()}).\n"
                "-type wrap() :: {w, root()}.\n"
                "-spectra(#{discriminator => #{property => <<\"kind\">>, source => record_name}}).\n"
                "-type root() :: #node{} | #leaf{} | undefined.\n",
                "root"
            )}
    ],
    with_compiled_modules(Sources, fun() ->
        with_nil_fields(omit_or_null, fun() ->
            lists:foreach(fun({Mod, _}) -> assert_all_positions_valid(Mod, root) end, Sources)
        end)
    end).

openapi_example_with_null_test() ->
    Source =
        "-module(null_example).\n"
        "-export_type([a/0]).\n"
        "-spectra(#{examples => [#{n => undefined}]}).\n"
        "-type a() :: #{n := integer() | undefined}.\n",
    with_compiled_modules([{null_example, Source}], fun() ->
        with_nil_fields(null, fun() ->
            {ok, Json} = spectra_openapi:endpoints_to_openapi(
                #{title => <<"T">>, version => <<"1">>},
                [get_endpoint(<<"/a">>, null_example, {type, a, 0})]
            ),
            ?assertMatch(
                #{
                    <<"components">> := #{
                        <<"schemas">> := #{<<"A0">> := #{<<"examples">> := [#{<<"n">> := null}]}}
                    }
                },
                json:decode(iolist_to_binary(Json))
            )
        end)
    end).
