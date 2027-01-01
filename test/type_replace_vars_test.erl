-module(type_replace_vars_test).

-include_lib("eunit/include/eunit.hrl").
-include("../include/spectra_internal.hrl").

-compile([nowarn_unused_type, nowarn_unused_record]).

-record(rec, {v :: term(), label = <<"lbl">> :: binary()}).
-record(aliased_rec, {v :: term(), label :: binary() | undefined}).
-record(node_rec, {val :: term(), next = undefined :: #node_rec{} | undefined}).

-type opt_box(T) :: #{val := T} | undefined.
-type opt_int_box() :: opt_box(integer()).

-type list_box(T) :: [#{val := T}].
-type list_int_box() :: list_box(integer()).

-type nonempty_list_box(T) :: [#{val := T}, ...].
-type nonempty_list_int_box() :: nonempty_list_box(integer()).

-type nested(T) :: #{inner := #{val := T}}.
-type nested_int() :: nested(integer()).

-type typed_map_box(K, V) :: #{K => #{val := V}}.
-type typed_map_str_int() :: typed_map_box(binary(), integer()).

-type inner(T) :: #{val := T}.
-type outer(T) :: inner(T).
-type outer_int() :: outer(integer()).

-type outer_list(T) :: inner([T]).
-type outer_list_int() :: outer_list(integer()).

-type tree(T) :: #{val := T, children := [tree(T)]}.
-type int_tree() :: tree(integer()).

-type opt_rec(T) :: #rec{v :: T} | undefined.
-type opt_int_rec() :: opt_rec(integer()).

-type rec_in_map(T) :: #{item := #rec{v :: T}}.
-type int_rec_in_map() :: rec_in_map(integer()).

-type node_box(T) :: #node_rec{val :: T}.
-type int_node_box() :: node_box(integer()).

-type pair(A, B) :: {A, B}.
-type int_bin_pair() :: {integer(), binary()}.

-type nested_pair(T) :: {#{val := T}, [T]}.
-type nested_int_pair() :: {#{val := integer()}, [integer()]}.

-type any_tuple_box(_T) :: tuple().
-type expected_any_tuple() :: tuple().

-type maybe_imp(A, B) :: maybe_improper_list(A, B).
-type int_atom_maybe_imp() :: maybe_improper_list(integer(), atom()).

-type nonempty_imp(A, B) :: nonempty_improper_list(A, B).
-type int_atom_nonempty_imp() :: nonempty_improper_list(integer(), atom()).

-type mapper(A, B) :: fun((A) -> B).
-type int_to_bin_mapper() :: fun((integer()) -> binary()).

-type any_arg_fun(R) :: fun((...) -> R).
-type any_arg_int_fun() :: fun((...) -> integer()).

-type const_int(_T) :: integer().
-type expected_const_int() :: integer().

-type const_lit(_T) :: ok.
-type expected_const_lit() :: ok.

-type const_range(_T) :: 1..10.
-type expected_const_range() :: 1..10.
-type expected_binary() :: binary().
-type expected_atom() :: atom().

-type box_map(T) :: #{val := T}.
-type rec_box(T) :: #rec{v :: T}.
-type remote_box(T) :: parameterized_remote_helper:wrapper(T).
-type maybe_imp_t(T) :: maybe_improper_list(T, atom()).
-type nonempty_imp_t(T) :: nonempty_improper_list(atom(), T).
-type fun_t(T) :: fun((T) -> integer()).

-spectra(#{
    title => <<"Doc Box">>,
    description => <<"A documented box">>,
    deprecated => true
}).
-type doc_box(T) :: #{val := T}.
-type int_doc_box() :: doc_box(integer()).

-spectra(#{title => <<"Int Doc Box">>}).
-type overridden_doc_box() :: doc_box(integer()).

-spectra(#{
    title => <<"Opt Doc Box">>,
    description => <<"Optional documented box">>
}).
-type opt_doc_box(T) :: #{val := T} | undefined.
-type opt_int_doc_box() :: opt_doc_box(integer()).

-spectra(#{
    title => <<"Doc Rec Box">>,
    description => <<"Documented record box">>
}).
-type doc_rec_box(T) :: #rec{v :: T}.
-type int_doc_rec_box() :: doc_rec_box(integer()).

-spectra(#{type_parameters => #{min_length => 3}}).
-type bounded(T) :: T.
-type bounded_binary() :: bounded(binary()).

-spectra(#{
    only => [v],
    field_aliases => #{v => <<"value">>},
    title => <<"Aliased Rec Box">>
}).
-type aliased_rec_box(T) :: #aliased_rec{v :: T, label :: binary()}.
-type aliased_int_rec_box() :: aliased_rec_box(integer()).

-spectra(#{only => [val]}).
-type filtered_outer(T) :: doc_box(T).
-type filtered_outer_int() :: filtered_outer(integer()).

-spectra(#{
    title => <<"Doc Int">>,
    description => <<"A documented integer">>
}).
-type doc_int() :: integer().

-spectra(#{title => <<"Wrapped">>}).
-type wrap_id(T) :: T.
-type wrapped_doc_int() :: wrap_id(doc_int()).

opt_box_test() ->
    ?assertEqual(
        {ok, #{<<"val">> => 42}},
        spectra:encode(json, ?MODULE, opt_int_box, #{val => 42}, [pre_encoded])
    ),
    ?assertEqual(
        {ok, null},
        spectra:encode(json, ?MODULE, opt_int_box, undefined, [pre_encoded])
    ),
    ?assertMatch(
        {error, _},
        spectra:encode(json, ?MODULE, opt_int_box, #{val => <<"bad">>}, [pre_encoded])
    ),
    ?assertEqual(
        {ok, #{val => 42}},
        spectra:decode(json, ?MODULE, opt_int_box, #{<<"val">> => 42}, [pre_decoded])
    ),
    ?assertEqual(
        {ok, undefined},
        spectra:decode(json, ?MODULE, opt_int_box, null, [pre_decoded])
    ),
    ?assertMatch(
        {error, _},
        spectra:decode(json, ?MODULE, opt_int_box, #{<<"val">> => <<"bad">>}, [pre_decoded])
    ),
    ?assertMatch(
        #{
            type := [<<"object">>, <<"null">>],
            properties := #{<<"val">> := #{type := <<"integer">>}}
        },
        spectra:schema(json_schema, ?MODULE, opt_int_box, [pre_encoded])
    ).

list_box_test() ->
    Valid = [#{val => 1}, #{val => 2}],
    ?assertEqual(
        {ok, [#{<<"val">> => 1}, #{<<"val">> => 2}]},
        spectra:encode(json, ?MODULE, list_int_box, Valid, [pre_encoded])
    ),
    ?assertMatch(
        {error, _},
        spectra:encode(json, ?MODULE, list_int_box, [#{val => <<"bad">>}], [pre_encoded])
    ),
    ?assertEqual(
        {ok, Valid},
        spectra:decode(json, ?MODULE, list_int_box, [#{<<"val">> => 1}, #{<<"val">> => 2}], [
            pre_decoded
        ])
    ),
    ?assertMatch(
        {error, _},
        spectra:decode(json, ?MODULE, list_int_box, [#{<<"val">> => <<"bad">>}], [pre_decoded])
    ),
    ?assertMatch(
        #{
            type := <<"array">>,
            items := #{
                type := <<"object">>,
                properties := #{<<"val">> := #{type := <<"integer">>}}
            }
        },
        spectra:schema(json_schema, ?MODULE, list_int_box, [pre_encoded])
    ).

nonempty_list_box_test() ->
    Valid = [#{val => 10}],
    ?assertEqual(
        {ok, [#{<<"val">> => 10}]},
        spectra:encode(json, ?MODULE, nonempty_list_int_box, Valid, [pre_encoded])
    ),
    ?assertMatch(
        {error, _},
        spectra:encode(json, ?MODULE, nonempty_list_int_box, [], [pre_encoded])
    ),
    ?assertMatch(
        {error, _},
        spectra:encode(json, ?MODULE, nonempty_list_int_box, [#{val => <<"bad">>}], [pre_encoded])
    ),
    ?assertEqual(
        {ok, Valid},
        spectra:decode(json, ?MODULE, nonempty_list_int_box, [#{<<"val">> => 10}], [pre_decoded])
    ),
    ?assertMatch(
        {error, _},
        spectra:decode(json, ?MODULE, nonempty_list_int_box, [#{<<"val">> => <<"bad">>}], [
            pre_decoded
        ])
    ),
    ?assertMatch(
        #{
            type := <<"array">>,
            minItems := 1,
            items := #{
                type := <<"object">>,
                properties := #{<<"val">> := #{type := <<"integer">>}}
            }
        },
        spectra:schema(json_schema, ?MODULE, nonempty_list_int_box, [pre_encoded])
    ).

nested_map_test() ->
    Valid = #{inner => #{val => 5}},
    ?assertEqual(
        {ok, #{<<"inner">> => #{<<"val">> => 5}}},
        spectra:encode(json, ?MODULE, nested_int, Valid, [pre_encoded])
    ),
    ?assertMatch(
        {error, _},
        spectra:encode(json, ?MODULE, nested_int, #{inner => #{val => <<"bad">>}}, [pre_encoded])
    ),
    ?assertEqual(
        {ok, Valid},
        spectra:decode(json, ?MODULE, nested_int, #{<<"inner">> => #{<<"val">> => 5}}, [
            pre_decoded
        ])
    ),
    ?assertMatch(
        {error, _},
        spectra:decode(json, ?MODULE, nested_int, #{<<"inner">> => #{<<"val">> => <<"bad">>}}, [
            pre_decoded
        ])
    ),
    ?assertMatch(
        #{
            type := <<"object">>,
            properties := #{
                <<"inner">> := #{
                    type := <<"object">>,
                    properties := #{<<"val">> := #{type := <<"integer">>}}
                }
            }
        },
        spectra:schema(json_schema, ?MODULE, nested_int, [pre_encoded])
    ).

typed_map_box_test() ->
    Valid = #{<<"a">> => #{val => 1}},
    ?assertEqual(
        {ok, #{<<"a">> => #{<<"val">> => 1}}},
        spectra:encode(json, ?MODULE, typed_map_str_int, Valid, [pre_encoded])
    ),
    ?assertMatch(
        {error, _},
        spectra:encode(json, ?MODULE, typed_map_str_int, #{<<"a">> => #{val => <<"bad">>}}, [
            pre_encoded
        ])
    ),
    ?assertEqual(
        {ok, Valid},
        spectra:decode(json, ?MODULE, typed_map_str_int, #{<<"a">> => #{<<"val">> => 1}}, [
            pre_decoded
        ])
    ),
    ?assertMatch(
        {error, _},
        spectra:decode(json, ?MODULE, typed_map_str_int, #{<<"a">> => #{<<"val">> => <<"bad">>}}, [
            pre_decoded
        ])
    ),
    ?assertMatch(
        #{
            type := <<"object">>,
            additionalProperties := #{
                type := <<"object">>,
                properties := #{<<"val">> := #{type := <<"integer">>}}
            }
        },
        spectra:schema(json_schema, ?MODULE, typed_map_str_int, [pre_encoded])
    ).

nested_user_type_ref_test() ->
    Valid = #{val => 9},
    ?assertEqual(
        {ok, #{<<"val">> => 9}},
        spectra:encode(json, ?MODULE, outer_int, Valid, [pre_encoded])
    ),
    ?assertMatch(
        {error, _},
        spectra:encode(json, ?MODULE, outer_int, #{val => <<"bad">>}, [pre_encoded])
    ),
    ?assertEqual(
        {ok, Valid},
        spectra:decode(json, ?MODULE, outer_int, #{<<"val">> => 9}, [pre_decoded])
    ),
    ?assertMatch(
        {error, _},
        spectra:decode(json, ?MODULE, outer_int, #{<<"val">> => <<"bad">>}, [pre_decoded])
    ),
    ?assertMatch(
        #{type := <<"object">>, properties := #{<<"val">> := #{type := <<"integer">>}}},
        spectra:schema(json_schema, ?MODULE, outer_int, [pre_encoded])
    ).

outer_list_user_type_ref_test() ->
    Valid = #{val => [1, 2, 3]},
    ?assertEqual(
        {ok, #{<<"val">> => [1, 2, 3]}},
        spectra:encode(json, ?MODULE, outer_list_int, Valid, [pre_encoded])
    ),
    ?assertMatch(
        {error, _},
        spectra:encode(json, ?MODULE, outer_list_int, #{val => [1, <<"bad">>]}, [pre_encoded])
    ),
    ?assertEqual(
        {ok, Valid},
        spectra:decode(json, ?MODULE, outer_list_int, #{<<"val">> => [1, 2, 3]}, [pre_decoded])
    ),
    ?assertMatch(
        {error, _},
        spectra:decode(json, ?MODULE, outer_list_int, #{<<"val">> => [1, <<"bad">>]}, [pre_decoded])
    ),
    ?assertMatch(
        #{
            type := <<"object">>,
            properties := #{
                <<"val">> := #{type := <<"array">>, items := #{type := <<"integer">>}}
            }
        },
        spectra:schema(json_schema, ?MODULE, outer_list_int, [pre_encoded])
    ).

recursive_parameterized_type_test() ->
    Valid = #{val => 1, children => [#{val => 2, children => []}]},
    Encoded = #{<<"val">> => 1, <<"children">> => [#{<<"val">> => 2, <<"children">> => []}]},
    ?assertEqual(
        {ok, Encoded},
        spectra:encode(json, ?MODULE, int_tree, Valid, [pre_encoded])
    ),
    ?assertMatch(
        {error, _},
        spectra:encode(
            json,
            ?MODULE,
            int_tree,
            #{val => 1, children => [#{val => <<"bad">>, children => []}]},
            [pre_encoded]
        )
    ),
    ?assertEqual(
        {ok, Valid},
        spectra:decode(json, ?MODULE, int_tree, Encoded, [pre_decoded])
    ),
    ?assertMatch(
        {error, _},
        spectra:decode(
            json,
            ?MODULE,
            int_tree,
            #{<<"val">> => 1, <<"children">> => [#{<<"val">> => <<"bad">>, <<"children">> => []}]},
            [pre_decoded]
        )
    ).

opt_rec_test() ->
    Valid = #rec{v = 3, label = <<"ok">>},
    ?assertEqual(
        {ok, #{<<"v">> => 3, <<"label">> => <<"ok">>}},
        spectra:encode(json, ?MODULE, opt_int_rec, Valid, [pre_encoded])
    ),
    ?assertEqual(
        {ok, null},
        spectra:encode(json, ?MODULE, opt_int_rec, undefined, [pre_encoded])
    ),
    ?assertMatch(
        {error, _},
        spectra:encode(json, ?MODULE, opt_int_rec, #rec{v = <<"bad">>, label = <<"ok">>}, [
            pre_encoded
        ])
    ),
    ?assertEqual(
        {ok, Valid},
        spectra:decode(json, ?MODULE, opt_int_rec, #{<<"v">> => 3, <<"label">> => <<"ok">>}, [
            pre_decoded
        ])
    ),
    ?assertEqual(
        {ok, undefined},
        spectra:decode(json, ?MODULE, opt_int_rec, null, [pre_decoded])
    ),
    ?assertMatch(
        {error, _},
        spectra:decode(
            json, ?MODULE, opt_int_rec, #{<<"v">> => <<"bad">>, <<"label">> => <<"ok">>}, [
                pre_decoded
            ]
        )
    ),
    ?assertMatch(
        #{
            type := [<<"object">>, <<"null">>],
            properties := #{
                <<"v">> := #{type := <<"integer">>},
                <<"label">> := #{type := <<"string">>}
            }
        },
        spectra:schema(json_schema, ?MODULE, opt_int_rec, [pre_encoded])
    ).

rec_in_map_test() ->
    Valid = #{item => #rec{v = 8, label = <<"x">>}},
    ?assertEqual(
        {ok, #{<<"item">> => #{<<"v">> => 8, <<"label">> => <<"x">>}}},
        spectra:encode(json, ?MODULE, int_rec_in_map, Valid, [pre_encoded])
    ),
    ?assertMatch(
        {error, _},
        spectra:encode(
            json, ?MODULE, int_rec_in_map, #{item => #rec{v = <<"bad">>, label = <<"x">>}}, [
                pre_encoded
            ]
        )
    ),
    ?assertEqual(
        {ok, Valid},
        spectra:decode(
            json,
            ?MODULE,
            int_rec_in_map,
            #{<<"item">> => #{<<"v">> => 8, <<"label">> => <<"x">>}},
            [pre_decoded]
        )
    ),
    ?assertMatch(
        {error, _},
        spectra:decode(
            json,
            ?MODULE,
            int_rec_in_map,
            #{<<"item">> => #{<<"v">> => <<"bad">>, <<"label">> => <<"x">>}},
            [pre_decoded]
        )
    ),
    ?assertMatch(
        #{
            type := <<"object">>,
            properties := #{
                <<"item">> := #{
                    type := <<"object">>,
                    properties := #{<<"v">> := #{type := <<"integer">>}}
                }
            }
        },
        spectra:schema(json_schema, ?MODULE, int_rec_in_map, [pre_encoded])
    ).

recursive_record_ref_test() ->
    Valid = #node_rec{val = 1, next = #node_rec{val = <<"inner">>, next = undefined}},
    ?assertEqual(
        {ok, #{<<"val">> => 1, <<"next">> => #{<<"val">> => <<"inner">>}}},
        spectra:encode(json, ?MODULE, int_node_box, Valid, [pre_encoded])
    ),
    ?assertMatch(
        {error, _},
        spectra:encode(json, ?MODULE, int_node_box, #node_rec{val = <<"bad">>, next = undefined}, [
            pre_encoded
        ])
    ),
    ?assertEqual(
        {ok, Valid},
        spectra:decode(
            json,
            ?MODULE,
            int_node_box,
            #{<<"val">> => 1, <<"next">> => #{<<"val">> => <<"inner">>}},
            [pre_decoded]
        )
    ),
    ?assertMatch(
        {error, _},
        spectra:decode(json, ?MODULE, int_node_box, #{<<"val">> => <<"bad">>}, [pre_decoded])
    ).

non_json_sp_types_substitution_test() ->
    TypeInfo = spectra_abstract_code:types_in_module(?MODULE),
    IntType = spectra_type:set_meta(
        spectra_type_info:get_type(TypeInfo, expected_const_int, 0), #{}
    ),
    BinType = spectra_type:set_meta(
        spectra_type_info:get_type(TypeInfo, expected_binary, 0), #{}
    ),
    AtomType = spectra_type:set_meta(
        spectra_type_info:get_type(TypeInfo, expected_atom, 0), #{}
    ),
    Cases = [
        {pair, 2, [IntType, BinType], int_bin_pair},
        {nested_pair, 1, [IntType], nested_int_pair},
        {any_tuple_box, 1, [IntType], expected_any_tuple},
        {maybe_imp, 2, [IntType, AtomType], int_atom_maybe_imp},
        {nonempty_imp, 2, [IntType, AtomType], int_atom_nonempty_imp},
        {mapper, 2, [IntType, BinType], int_to_bin_mapper},
        {any_arg_fun, 1, [IntType], any_arg_int_fun},
        {const_int, 1, [IntType], expected_const_int},
        {const_lit, 1, [IntType], expected_const_lit},
        {const_range, 1, [IntType], expected_const_range}
    ],
    lists:foreach(
        fun({ParamName, Arity, Args, ExpectedName}) ->
            ParamType = spectra_type_info:get_type(TypeInfo, ParamName, Arity),
            Expected = spectra_type_info:get_type(TypeInfo, ExpectedName, 0),
            Actual = spectra_util:apply_args(TypeInfo, ParamType, Args),
            ?assertEqual(
                {ParamName, normalize_missing(spectra_type:set_meta(Expected, #{}))},
                {ParamName, normalize_missing(spectra_type:set_meta(Actual, #{}))}
            )
        end,
        Cases
    ),
    RecType = spectra_type_info:get_record(TypeInfo, rec),
    ?assertEqual(RecType, spectra_util:type_replace_vars(TypeInfo, RecType, #{})).

normalize_missing(#sp_tuple{fields = Fields} = T) when is_list(Fields) ->
    T#sp_tuple{fields = [normalize_missing(F) || F <- Fields]};
normalize_missing(#sp_map{fields = Fields} = M) ->
    M#sp_map{
        fields = [
            case F of
                #literal_map_field{val_type = VT} ->
                    F#literal_map_field{val_type = normalize_missing(VT), missing = dynamic};
                Other ->
                    Other
            end
         || F <- Fields
        ]
    };
normalize_missing(Other) ->
    Other.

meta_preserved_on_doc_box_test() ->
    ?assertMatch(
        #{
            type := <<"object">>,
            title := <<"Doc Box">>,
            description := <<"A documented box">>,
            deprecated := true,
            properties := #{<<"val">> := #{type := <<"integer">>}}
        },
        spectra:schema(json_schema, ?MODULE, int_doc_box, [pre_encoded])
    ).

meta_precedence_on_overridden_doc_box_test() ->
    ?assertMatch(
        #{
            type := <<"object">>,
            title := <<"Int Doc Box">>,
            description := <<"A documented box">>,
            deprecated := true,
            properties := #{<<"val">> := #{type := <<"integer">>}}
        },
        spectra:schema(json_schema, ?MODULE, overridden_doc_box, [pre_encoded])
    ).

meta_preserved_on_opt_doc_box_test() ->
    ?assertMatch(
        #{
            type := [<<"object">>, <<"null">>],
            title := <<"Opt Doc Box">>,
            description := <<"Optional documented box">>,
            properties := #{<<"val">> := #{type := <<"integer">>}}
        },
        spectra:schema(json_schema, ?MODULE, opt_int_doc_box, [pre_encoded])
    ).

meta_preserved_on_doc_rec_box_test() ->
    ?assertMatch(
        #{
            type := <<"object">>,
            title := <<"Doc Rec Box">>,
            description := <<"Documented record box">>,
            properties := #{<<"v">> := #{type := <<"integer">>}}
        },
        spectra:schema(json_schema, ?MODULE, int_doc_rec_box, [pre_encoded])
    ).

type_parameters_preserved_on_bounded_test() ->
    ?assertMatch(
        #{type := <<"string">>, minLength := 3},
        spectra:schema(json_schema, ?MODULE, bounded_binary, [pre_encoded])
    ),
    ?assertEqual(
        {ok, <<"abc">>},
        spectra:decode(json, ?MODULE, bounded_binary, <<"abc">>, [pre_decoded])
    ),
    ?assertMatch(
        {error, _},
        spectra:decode(json, ?MODULE, bounded_binary, <<"ab">>, [pre_decoded])
    ).

only_aliases_and_doc_preserved_on_rec_box_test() ->
    ?assertEqual(
        {ok, #{<<"value">> => 7}},
        spectra:encode(
            json, ?MODULE, aliased_int_rec_box, #aliased_rec{v = 7, label = <<"hidden">>}, [
                pre_encoded
            ]
        )
    ),
    ?assertEqual(
        {ok, #aliased_rec{v = 7, label = undefined}},
        spectra:decode(json, ?MODULE, aliased_int_rec_box, #{<<"value">> => 7}, [pre_decoded])
    ),
    Schema = spectra:schema(json_schema, ?MODULE, aliased_int_rec_box, [pre_encoded]),
    ?assertMatch(
        #{
            type := <<"object">>,
            title := <<"Aliased Rec Box">>,
            properties := #{<<"value">> := #{type := <<"integer">>}},
            required := [<<"value">>]
        },
        Schema
    ),
    ?assertNot(maps:is_key(<<"label">>, maps:get(properties, Schema))).

empty_doc_does_not_shadow_inner_doc_test() ->
    TypeInfo = spectra_abstract_code:types_in_module(?MODULE),
    OuterType = spectra_type_info:get_type(TypeInfo, filtered_outer, 1),
    IntType = spectra_type_info:get_type(TypeInfo, expected_const_int, 0),
    Unwrapped = spectra_util:apply_args(TypeInfo, OuterType, [IntType]),
    ?assertNot(maps:is_key(doc, spectra_type:get_meta(Unwrapped))),
    ?assertMatch(
        #{
            type := <<"object">>,
            title := <<"Doc Box">>,
            description := <<"A documented box">>,
            deprecated := true,
            properties := #{<<"val">> := #{type := <<"integer">>}}
        },
        spectra:schema(json_schema, ?MODULE, filtered_outer_int, [pre_encoded])
    ).

identity_wrapper_merges_doc_meta_test() ->
    TypeInfo = spectra_abstract_code:types_in_module(?MODULE),
    WrapIdType = spectra_type_info:get_type(TypeInfo, wrap_id, 1),
    DocIntType = spectra_type_info:get_type(TypeInfo, doc_int, 0),
    Merged = spectra_util:apply_args(TypeInfo, WrapIdType, [DocIntType]),
    ?assertEqual(
        #{title => <<"Wrapped">>, description => <<"A documented integer">>},
        maps:get(doc, spectra_type:get_meta(Merged))
    ),
    ?assertMatch(
        #{
            type := <<"integer">>,
            title := <<"Wrapped">>,
            description := <<"A documented integer">>
        },
        spectra:schema(json_schema, ?MODULE, wrapped_doc_int, [pre_encoded])
    ).

unbound_type_variables_raise_error_test() ->
    TypeInfo = spectra_abstract_code:types_in_module(?MODULE),
    Types = [
        {box_map, 1, 'T'},
        {opt_box, 1, 'T'},
        {list_box, 1, 'T'},
        {rec_box, 1, 'T'},
        {outer, 1, 'T'},
        {remote_box, 1, 'T'},
        {nested_pair, 1, 'T'},
        {maybe_imp_t, 1, 'T'},
        {nonempty_imp_t, 1, 'T'},
        {fun_t, 1, 'T'},
        {any_arg_fun, 1, 'R'}
    ],
    lists:foreach(
        fun({Name, Arity, ExpectedVar}) ->
            ParamType = spectra_type_info:get_type(TypeInfo, Name, Arity),
            ?assertError(
                {type_variable_not_found, ExpectedVar},
                spectra_util:type_replace_vars(TypeInfo, ParamType, #{})
            )
        end,
        Types
    ).
