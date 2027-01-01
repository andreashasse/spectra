-module(component_name_test).

-include_lib("eunit/include/eunit.hrl").

-compile(nowarn_missing_spec).

-define(A, component_name_types_a).
-define(B, component_name_types_b).

openapi(Bodies) ->
    Endpoints = [
        spectra_openapi:with_request_body(
            spectra_openapi:endpoint(post, <<"/", (integer_to_binary(N))/binary>>), Module, Type
        )
     || {N, {Module, Type}} <- lists:enumerate(Bodies)
    ],
    {ok, Json} = spectra_openapi:endpoints_to_openapi(
        #{title => <<"t">>, version => <<"1">>}, Endpoints
    ),
    json:decode(iolist_to_binary(Json)).

component_names(#{<<"components">> := #{<<"schemas">> := Schemas}}) ->
    lists:sort(maps:keys(Schemas)).

same_type_name_in_two_modules_test() ->
    Spec = openapi([{?A, user}, {?B, user}]),
    ?assertMatch(
        #{
            <<"components">> := #{
                <<"schemas">> := #{
                    <<"AdminUser">> := #{
                        <<"title">> := <<"Admin">>, <<"properties">> := #{<<"admin">> := _}
                    },
                    <<"User0">> := #{<<"properties">> := #{<<"email">> := _}}
                }
            },
            <<"paths">> := #{
                <<"/1">> := #{
                    <<"post">> := #{
                        <<"requestBody">> := #{
                            <<"content">> := #{
                                <<"application/json">> := #{
                                    <<"schema">> := #{
                                        <<"$ref">> := <<"#/components/schemas/AdminUser">>
                                    }
                                }
                            }
                        }
                    }
                }
            }
        },
        Spec
    ),
    ?assertEqual([<<"AdminUser">>, <<"User0">>], component_names(Spec)).

two_types_with_the_same_component_name_test() ->
    ?assertError(badarg, openapi([{?A, user}, {?B, clash}])).

record_component_name_test() ->
    ?assertEqual([<<"Rectangle">>], component_names(openapi([{?B, rect}]))).

tagged_union_component_names_test() ->
    ?assertEqual(
        [<<"Shape">>, <<"ShapeDot">>, <<"ShapeRectangle">>],
        component_names(openapi([{?B, geometry}]))
    ).

field_union_component_names_test() ->
    #{<<"components">> := #{<<"schemas">> := #{<<"Figure0">> := Figure}}} =
        Spec = openapi([{?B, figure}]),
    ?assertMatch(
        #{
            <<"discriminator">> := #{
                <<"mapping">> := #{
                    <<"circle">> := <<"#/components/schemas/Circle0">>,
                    <<"square">> := <<"#/components/schemas/Square">>
                }
            }
        },
        Figure
    ),
    ?assertEqual([<<"Circle0">>, <<"Figure0">>, <<"Square">>], component_names(Spec)).

recursive_type_component_name_test() ->
    ?assertEqual([<<"Tree">>], component_names(openapi([{?A, node_t}]))),
    ?assertEqual([<<"Tree">>, <<"TreeUser0">>], component_names(openapi([{?B, tree_user}]))),
    ?assertMatch(
        #{'$defs' := #{<<"Tree">> := _}},
        spectra:schema(json_schema, ?B, tree_user, [pre_encoded])
    ).

%% The name comes from the given type info, whose module does not have to exist.
type_info_without_a_module_test() ->
    Forms = [
        {attribute, 1, spectra, #{component_name => <<"Tree">>}},
        {attribute, 2, type,
            {tree,
                {type, 2, map, [
                    {type, 2, map_field_exact, [
                        {atom, 2, children}, {type, 2, list, [{user_type, 2, tree, []}]}
                    ]}
                ]},
                []}}
    ],
    TypeInfo = spectra_abstract_code:types_in_forms(module_that_does_not_exist, Forms),
    ?assertMatch(
        #{'$defs' := #{<<"Tree">> := _}},
        spectra:schema(json_schema, TypeInfo, tree, [pre_encoded])
    ).

invalid_component_name_test_() ->
    Type = spectra_type_info:get_type(spectra_abstract_code:types_in_module(?A), plain, 0),
    [
        ?_assertError(
            {invalid_spectra_field, component_name, Name},
            spectra_abstract_code:attach_type_doc(Type, #{component_name => Name})
        )
     || Name <- [<<>>, <<"a b">>, <<"a/b">>, <<"a\n">>, <<"å"/utf8>>, admin, "Admin"]
    ].

%% Spectral attaches its annotations with this function.
attach_type_doc_test() ->
    TypeInfo = spectra_abstract_code:types_in_module(?A),
    Attach = fun(Doc) ->
        Type = spectra_abstract_code:attach_type_doc(
            spectra_type_info:get_type(TypeInfo, plain, 0), Doc
        ),
        spectra:schema(json_schema, TypeInfo, Type, [pre_encoded])
    end,
    ?assertMatch(
        #{title := <<"T">>, required := [<<"b">>]},
        Attach(#{title => <<"T">>, field_aliases => #{a => <<"b">>}})
    ),
    ?assertError(
        {invalid_spectra_field, discriminator, {not_a_union, _}},
        Attach(#{discriminator => #{property => <<"type">>, source => field}})
    ),
    ?assertError({invalid_spectra_field, unknown_key, 1}, Attach(#{unknown_key => 1})).
