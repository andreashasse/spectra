-module(test_openapi_docs).

-include_lib("eunit/include/eunit.hrl").
-include("../include/spectra_internal.hrl").

-compile([nowarn_unused_type]).

-export([user_examples/0]).

-record(user, {
    id :: pos_integer(),
    name :: binary()
}).

-spectra(#{
    title => <<"User">>,
    description => <<"A user in the system">>,
    examples_function => {?MODULE, user_examples, []}
}).
-type user_type() :: #user{}.

-spectra(#{description => <<"A user's unique identifier">>}).
-type user_id() :: pos_integer().

-record(create_user_request, {name :: binary()}).
-spectra(#{description => <<"Request body for creating a user">>}).
-type create_user_request() :: #create_user_request{}.

-type undocumented_id() :: pos_integer().

%% Alias with no annotation — description should be inherited from user_id
-type user_id_alias() :: user_id().

-spectra(#{description => <<"A documented alias">>}).
-type documented_alias() :: user_id().

-spectra(#{
    title => <<"Base Title">>,
    description => <<"Base description">>,
    deprecated => true
}).
-type base_documented() :: pos_integer().

-spectra(#{title => <<"Override Title">>}).
-type title_only_override() :: base_documented().

-spectra(#{title => <<"Local Tag">>}).
-type local_tag() :: inline_doc_remote_helper:tag().

-spectra(#{
    description => <<"Documented rec description">>,
    deprecated => true
}).
-record(documented_rec, {id :: pos_integer()}).

-type documented_rec_alias() :: #documented_rec{}.

-spectra(#{title => <<"Custom Rec Title">>}).
-type titled_rec_alias() :: #documented_rec{}.

-spectra(#{description => <<"Middle description">>}).
-type middle_override() :: base_documented().

-spectra(#{title => <<"Leaf Title">>}).
-type leaf_override() :: middle_override().

user_examples() ->
    [
        #user{id = 1, name = <<"Alice">>},
        #user{id = 2, name = <<"Bob">>}
    ].

%% Navigates nested maps by applying maps:get for each key in sequence.
map_gets(Keys, Map) ->
    lists:foldl(fun maps:get/2, Map, Keys).

%% Builds a single-parameter GET endpoint, generates the spec, and returns the
%% rendered parameter map for the given schema.
path_param_for_schema(Schema) ->
    Param = #{name => <<"id">>, in => path, required => true, schema => Schema},
    Endpoint1 = spectra_openapi:endpoint(get, <<"/users/{id}">>),
    Endpoint2 = spectra_openapi:with_parameter(Endpoint1, ?MODULE, Param),
    Endpoint = spectra_openapi:add_response(Endpoint2, spectra_openapi:response(200, <<"OK">>)),
    Metadata = #{title => <<"API">>, version => <<"1.0">>},
    {ok, Spec} = spectra_openapi:endpoints_to_openapi(Metadata, [Endpoint], [pre_encoded]),
    [RenderedParam] = map_gets([<<"paths">>, <<"/users/{id}">>, <<"get">>, <<"parameters">>], Spec),
    RenderedParam.

openapi_parameter_description_from_type_test() ->
    Param = path_param_for_schema({type, user_id, 0}),
    ?assertMatch(#{<<"description">> := <<"A user's unique identifier">>}, Param).

openapi_request_body_description_from_type_test() ->
    Endpoint1 = spectra_openapi:endpoint(post, <<"/users">>),
    Endpoint2 = spectra_openapi:with_request_body(
        Endpoint1, ?MODULE, {type, create_user_request, 0}
    ),
    Endpoint = spectra_openapi:add_response(
        Endpoint2, spectra_openapi:response(201, <<"Created">>)
    ),
    Metadata = #{title => <<"API">>, version => <<"1.0">>},
    {ok, Spec} = spectra_openapi:endpoints_to_openapi(Metadata, [Endpoint], [pre_encoded]),
    ?assertMatch(
        #{
            <<"paths">> := #{
                <<"/users">> := #{
                    <<"post">> := #{
                        <<"requestBody">> := #{
                            <<"description">> := <<"Request body for creating a user">>
                        }
                    }
                }
            }
        },
        Spec
    ).

openapi_no_description_when_type_has_none_test() ->
    Param = path_param_for_schema({type, undocumented_id, 0}),
    ?assertNot(maps:is_key(<<"description">>, Param)).

%% When a type alias has no -spectra annotation, type_doc follows the
%% sp_user_type_ref to the referenced type and returns its description.
openapi_parameter_description_follows_user_type_ref_test() ->
    Param = path_param_for_schema({type, user_id_alias, 0}),
    ?assertMatch(#{<<"description">> := <<"A user's unique identifier">>}, Param).

%% When a type alias has its own -spectra annotation, type_doc uses the local
%% annotation rather than following the reference.
openapi_parameter_description_uses_local_alias_doc_test() ->
    Param = path_param_for_schema({type, documented_alias, 0}),
    ?assertMatch(#{<<"description">> := <<"A documented alias">>}, Param).

%% When the schema is an sp_remote_type{} with no local meta, type_doc follows
%% the remote reference and returns the description from the remote module.
openapi_parameter_description_follows_remote_type_test() ->
    Param = path_param_for_schema(#sp_remote_type{mfargs = {?MODULE, user_id, []}, arity = 0}),
    ?assertMatch(#{<<"description">> := <<"A user's unique identifier">>}, Param).

%% When the response body is an sp_remote_type{}, it should be registered as a
%% component and referenced via $ref, with its full documentation preserved.
openapi_response_body_remote_type_uses_ref_test() ->
    RemoteType = #sp_remote_type{mfargs = {?MODULE, user_type, []}, arity = 0},
    Response = spectra_openapi:response(200, <<"User found">>),
    ResponseWithBody = spectra_openapi:response_with_body(Response, ?MODULE, RemoteType),
    Endpoint = spectra_openapi:add_response(
        spectra_openapi:endpoint(get, <<"/users/{id}">>), ResponseWithBody
    ),
    Metadata = #{title => <<"API">>, version => <<"1.0">>},
    {ok, Spec} = spectra_openapi:endpoints_to_openapi(Metadata, [Endpoint], [pre_encoded]),
    %% Response should use $ref, not inline
    ?assertMatch(
        #{
            <<"paths">> := #{
                <<"/users/{id}">> := #{
                    <<"get">> := #{
                        <<"responses">> := #{
                            <<"200">> := #{
                                <<"content">> := #{
                                    <<"application/json">> := #{
                                        <<"schema">> := #{
                                            '$ref' := <<"#/components/schemas/UserType0">>
                                        }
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
    %% Component should include full documentation
    ?assertMatch(
        #{
            <<"components">> := #{
                <<"schemas">> := #{
                    <<"UserType0">> := #{
                        title := <<"User">>,
                        description := <<"A user in the system">>
                    }
                }
            }
        },
        Spec
    ).

%% When the request body is an sp_remote_type{}, it should be registered as a
%% component and referenced via $ref.
openapi_request_body_remote_type_uses_ref_test() ->
    RemoteType = #sp_remote_type{mfargs = {?MODULE, user_type, []}, arity = 0},
    Endpoint1 = spectra_openapi:endpoint(post, <<"/users">>),
    Endpoint2 = spectra_openapi:with_request_body(Endpoint1, ?MODULE, RemoteType),
    Endpoint = spectra_openapi:add_response(
        Endpoint2, spectra_openapi:response(201, <<"Created">>)
    ),
    Metadata = #{title => <<"API">>, version => <<"1.0">>},
    {ok, Spec} = spectra_openapi:endpoints_to_openapi(Metadata, [Endpoint], [pre_encoded]),
    ?assertMatch(
        #{
            <<"paths">> := #{
                <<"/users">> := #{
                    <<"post">> := #{
                        <<"requestBody">> := #{
                            <<"content">> := #{
                                <<"application/json">> := #{
                                    <<"schema">> := #{
                                        '$ref' := <<"#/components/schemas/UserType0">>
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
    ?assertMatch(
        #{
            <<"components">> := #{
                <<"schemas">> := #{
                    <<"UserType0">> := #{
                        title := <<"User">>,
                        description := <<"A user in the system">>
                    }
                }
            }
        },
        Spec
    ).

openapi_includes_documentation_test() ->
    %% Create a simple endpoint with a user response
    Response = spectra_openapi:response(200, <<"User found">>),
    ResponseWithBody = spectra_openapi:response_with_body(Response, ?MODULE, {type, user_type, 0}),

    Endpoint1 = spectra_openapi:endpoint(get, <<"/users/{id}">>),
    Endpoint = spectra_openapi:add_response(Endpoint1, ResponseWithBody),

    %% Generate OpenAPI spec
    Metadata = #{
        title => <<"Test API">>,
        version => <<"1.0.0">>
    },
    {ok, OpenAPISpec} = spectra_openapi:endpoints_to_openapi(Metadata, [Endpoint], [pre_encoded]),

    %% Verify that components/schemas contains the user schema with complete documentation
    ?assertMatch(
        #{
            <<"components">> := #{
                <<"schemas">> := #{
                    <<"UserType0">> := #{
                        title := <<"User">>,
                        description := <<"A user in the system">>,
                        examples := [
                            #{<<"id">> := 1, <<"name">> := <<"Alice">>},
                            #{<<"id">> := 2, <<"name">> := <<"Bob">>}
                        ],
                        type := <<"object">>,
                        properties := #{
                            <<"id">> := #{type := <<"integer">>, minimum := 1},
                            <<"name">> := #{type := <<"string">>}
                        },
                        required := [<<"id">>, <<"name">>]
                    }
                }
            }
        },
        OpenAPISpec
    ).

openapi_partial_override_parameter_and_header_test() ->
    Spec = endpoint_with_param_and_header({type, title_only_override, 0}),
    {Param, Header} = extract_param_and_header(Spec),
    Expected = #{
        <<"description">> => <<"Base description">>,
        <<"deprecated">> => true,
        <<"schema">> => #{type => <<"integer">>, minimum => 1, title => <<"Override Title">>}
    },
    ?assertEqual(
        {Expected, Expected},
        {maps:with([<<"description">>, <<"deprecated">>, <<"schema">>], Param), Header}
    ),
    assert_valid_openapi(Spec).

openapi_partial_override_request_body_test() ->
    Endpoint = spectra_openapi:add_response(
        spectra_openapi:with_request_body(
            spectra_openapi:endpoint(post, <<"/items">>), ?MODULE, {type, title_only_override, 0}
        ),
        spectra_openapi:response(201, <<"Created">>)
    ),
    {ok, Spec} = spectra_openapi:endpoints_to_openapi(
        #{title => <<"API">>, version => <<"1.0">>}, [Endpoint], [pre_encoded]
    ),
    ?assertMatch(
        #{
            <<"paths">> := #{
                <<"/items">> := #{
                    <<"post">> := #{
                        <<"requestBody">> := #{
                            <<"description">> := <<"Base description">>
                        }
                    }
                }
            }
        },
        Spec
    ),
    assert_valid_openapi(Spec).

openapi_remote_partial_override_test() ->
    Spec = endpoint_with_param_and_header({type, local_tag, 0}),
    {Param, Header} = extract_param_and_header(Spec),
    Expected = #{
        <<"description">> => <<"A tag defined in another module">>,
        <<"deprecated">> => true,
        <<"schema">> => #{
            type => <<"string">>,
            title => <<"Local Tag">>,
            examples => [<<"remote">>]
        }
    },
    ?assertEqual(
        {Expected, Expected},
        {maps:with([<<"description">>, <<"deprecated">>, <<"schema">>], Param), Header}
    ),
    assert_valid_openapi(Spec).

openapi_record_alias_inherits_and_merges_doc_test() ->
    AliasSpec = endpoint_with_param_and_header({type, documented_rec_alias, 0}),
    {AliasParam, AliasHeader} = extract_param_and_header(AliasSpec),
    ExpectedAliasSchema = #{
        type => <<"object">>,
        properties => #{<<"id">> => #{type => <<"integer">>, minimum => 1}},
        required => [<<"id">>]
    },
    ExpectedAlias = #{
        <<"description">> => <<"Documented rec description">>,
        <<"deprecated">> => true,
        <<"schema">> => ExpectedAliasSchema
    },
    ?assertEqual(
        {ExpectedAlias, ExpectedAlias},
        {maps:with([<<"description">>, <<"deprecated">>, <<"schema">>], AliasParam), AliasHeader}
    ),
    assert_valid_openapi(AliasSpec),

    TitledSpec = endpoint_with_param_and_header({type, titled_rec_alias, 0}),
    {TitledParam, TitledHeader} = extract_param_and_header(TitledSpec),
    ExpectedTitled = #{
        <<"description">> => <<"Documented rec description">>,
        <<"deprecated">> => true,
        <<"schema">> => ExpectedAliasSchema#{title => <<"Custom Rec Title">>}
    },
    ?assertEqual(
        {ExpectedTitled, ExpectedTitled},
        {maps:with([<<"description">>, <<"deprecated">>, <<"schema">>], TitledParam), TitledHeader}
    ),
    assert_valid_openapi(TitledSpec).

openapi_multihop_alias_doc_merge_test() ->
    Spec = endpoint_with_param_and_header({type, leaf_override, 0}),
    {Param, Header} = extract_param_and_header(Spec),
    Expected = #{
        <<"description">> => <<"Middle description">>,
        <<"deprecated">> => true,
        <<"schema">> => #{type => <<"integer">>, minimum => 1, title => <<"Leaf Title">>}
    },
    ?assertEqual(
        {Expected, Expected},
        {maps:with([<<"description">>, <<"deprecated">>, <<"schema">>], Param), Header}
    ),
    assert_valid_openapi(Spec).

endpoint_with_param_and_header(Schema) ->
    Response = spectra_openapi:response_with_header(
        spectra_openapi:response(200, <<"OK">>),
        <<"X-Item">>,
        ?MODULE,
        #{schema => Schema}
    ),
    Endpoint = spectra_openapi:add_response(
        spectra_openapi:with_parameter(
            spectra_openapi:endpoint(get, <<"/items/{id}">>),
            ?MODULE,
            #{name => <<"id">>, in => path, required => true, schema => Schema}
        ),
        Response
    ),
    {ok, Spec} = spectra_openapi:endpoints_to_openapi(
        #{title => <<"API">>, version => <<"1.0">>}, [Endpoint], [pre_encoded]
    ),
    Spec.

extract_param_and_header(Spec) ->
    #{
        <<"paths">> := #{
            <<"/items/{id}">> := #{
                <<"get">> := #{
                    <<"parameters">> := [Param],
                    <<"responses">> := #{<<"200">> := #{<<"headers">> := #{<<"X-Item">> := Header}}}
                }
            }
        }
    } = Spec,
    {Param, Header}.

assert_valid_openapi(OpenAPISpec) ->
    case openapi_validator_helper:validate_openapi_3_1(OpenAPISpec) of
        ok -> ok;
        {skip, Reason} -> io:format("Skipping OpenAPI validation: ~ts~n", [Reason]);
        {error, {validation_failed, Output}} -> erlang:error({openapi_validation_failed, Output})
    end.
