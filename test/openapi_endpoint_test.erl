-module(openapi_endpoint_test).

-include_lib("eunit/include/eunit.hrl").

-include("../include/spectra_internal.hrl").

-compile(nowarn_unused_type).

%% Test types for endpoint specifications
-record(user, {id :: integer(), name :: string(), email :: string()}).
-record(create_user_request, {name :: string(), email :: string()}).
-record(user_list, {users :: [#user{}], total :: integer()}).
-record(error_response, {message :: string(), code :: integer()}).
-record(item, {id :: integer(), label :: string()}).

%% Type aliases to avoid unused warnings
-type user() :: #user{}.
-type create_user_request() :: #create_user_request{}.
-type user_list() :: #user_list{}.
-type error_response() :: #error_response{}.
-type user_id() :: integer().
-spectra(#{description => <<"An item">>, deprecated => true}).
-type deprecated_item() :: #item{}.
-type item() :: #item{}.
-spectra(#{description => <<"A documented id">>, deprecated => true}).
-type documented_id() :: integer().

%% Test basic endpoint creation
basic_endpoint_test() ->
    Endpoint = spectra_openapi:endpoint(get, <<"/users">>),

    ?assertEqual(
        #{
            method => get,
            path => <<"/users">>,
            responses => #{},
            parameters => [],
            doc => #{}
        },
        Endpoint
    ).

%% Test endpoint with response
endpoint_with_response_test() ->
    Response = spectra_openapi:response(200, <<"List of users">>),
    ResponseWithBody =
        spectra_openapi:response_with_body(Response, ?MODULE, {record, user_list}),
    Endpoint1 = spectra_openapi:endpoint(get, <<"/users">>),
    Endpoint = spectra_openapi:add_response(Endpoint1, ResponseWithBody),

    ?assertMatch(
        #{
            responses :=
                #{
                    200 :=
                        #{description := <<"List of users">>, schema := {record, user_list}}
                }
        },
        Endpoint
    ).

%% Test endpoint with multiple responses
endpoint_with_multiple_responses_test() ->
    Response201 = spectra_openapi:response(201, <<"User created">>),
    Response201WithBody =
        spectra_openapi:response_with_body(Response201, ?MODULE, {record, user}),

    Response400 = spectra_openapi:response(400, <<"Invalid input">>),
    Response400WithBody =
        spectra_openapi:response_with_body(Response400, ?MODULE, {record, error_response}),

    Endpoint1 = spectra_openapi:endpoint(post, <<"/users">>),
    Endpoint2 = spectra_openapi:add_response(Endpoint1, Response201WithBody),
    Endpoint = spectra_openapi:add_response(Endpoint2, Response400WithBody),

    ?assertMatch(
        #{
            responses :=
                #{
                    201 := #{description := <<"User created">>, schema := {record, user}},
                    400 :=
                        #{
                            description := <<"Invalid input">>,
                            schema := {record, error_response}
                        }
                }
        },
        Endpoint
    ).

%% Test endpoint with request body
endpoint_with_request_body_test() ->
    Endpoint1 = spectra_openapi:endpoint(post, <<"/users">>),
    Endpoint =
        spectra_openapi:with_request_body(Endpoint1, ?MODULE, {record, create_user_request}),

    ?assertMatch(
        #{
            request_body :=
                #{schema := {record, create_user_request}, module := ?MODULE}
        },
        Endpoint
    ).

%% Test endpoint with path parameter
endpoint_with_path_parameter_test() ->
    PathParam =
        #{
            name => <<"id">>,
            in => path,
            required => true,
            schema => {type, user_id, 0}
        },
    Endpoint1 = spectra_openapi:endpoint(get, <<"/users/{id}">>),
    Endpoint = spectra_openapi:with_parameter(Endpoint1, ?MODULE, PathParam),

    ?assertMatch(
        #{
            parameters :=
                [
                    #{
                        name := <<"id">>,
                        in := path,
                        required := true,
                        schema := {type, user_id, 0}
                    }
                ]
        },
        Endpoint
    ).

%% Test endpoint with query parameter
endpoint_with_query_parameter_test() ->
    QueryParam =
        #{
            name => <<"limit">>,
            in => query,
            required => false,
            schema => #sp_simple_type{type = integer}
        },
    Endpoint1 = spectra_openapi:endpoint(get, <<"/users">>),
    Endpoint = spectra_openapi:with_parameter(Endpoint1, ?MODULE, QueryParam),

    ?assertMatch(
        #{
            parameters :=
                [
                    #{
                        name := <<"limit">>,
                        in := query,
                        required := false,
                        schema := #sp_simple_type{type = integer}
                    }
                ]
        },
        Endpoint
    ).

%% Test endpoint with parameter — no explicit description, stored as-is
endpoint_with_parameter_description_test() ->
    PathParam =
        #{
            name => <<"id">>,
            in => path,
            required => true,
            schema => {type, user_id, 0}
        },
    Endpoint1 = spectra_openapi:endpoint(get, <<"/users/{id}">>),
    Endpoint = spectra_openapi:with_parameter(Endpoint1, ?MODULE, PathParam),

    ?assertMatch(
        #{
            parameters :=
                [
                    #{
                        name := <<"id">>,
                        in := path,
                        required := true,
                        schema := {type, user_id, 0}
                    }
                ]
        },
        Endpoint
    ).

%% Test that with_parameter errors on unsupported keys like description and deprecated
with_parameter_unsupported_keys_test() ->
    Endpoint1 = spectra_openapi:endpoint(get, <<"/users/{id}">>),
    ?assertError(
        {unsupported_parameter_spec_keys, _},
        spectra_openapi:with_parameter(
            Endpoint1,
            ?MODULE,
            #{
                name => <<"id">>,
                in => path,
                required => true,
                schema => {type, user_id, 0},
                description => <<"The user ID">>,
                deprecated => true
            }
        )
    ).

%% Test that generate_parameter includes description from type doc
generate_parameter_with_description_test() ->
    PathParam =
        #{
            name => <<"id">>,
            in => path,
            required => true,
            schema => {type, deprecated_item, 0}
        },
    Response = spectra_openapi:response(200, <<"OK">>),
    Endpoint1 = spectra_openapi:endpoint(get, <<"/items/{id}">>),
    Endpoint2 = spectra_openapi:with_parameter(Endpoint1, ?MODULE, PathParam),
    Endpoint = spectra_openapi:add_response(Endpoint2, Response),

    {ok, OpenAPISpec} =
        spectra_openapi:endpoints_to_openapi(
            #{title => <<"Test">>, version => <<"1.0.0">>},
            [Endpoint],
            [pre_encoded]
        ),

    ?assertMatch(
        #{
            <<"paths">> :=
                #{
                    <<"/items/{id}">> :=
                        #{
                            <<"get">> :=
                                #{
                                    <<"parameters">> :=
                                        [
                                            #{
                                                <<"name">> := <<"id">>,
                                                <<"in">> := <<"path">>,
                                                <<"required">> := true,
                                                <<"description">> := <<"An item">>
                                            }
                                        ]
                                }
                        }
                }
        },
        OpenAPISpec
    ).

%% Test that generate_parameter omits description when not set
generate_parameter_without_description_test() ->
    PathParam =
        #{
            name => <<"id">>,
            in => path,
            required => true,
            schema => #sp_simple_type{type = integer}
        },
    Response = spectra_openapi:response(200, <<"OK">>),
    Endpoint1 = spectra_openapi:endpoint(get, <<"/items/{id}">>),
    Endpoint2 = spectra_openapi:with_parameter(Endpoint1, ?MODULE, PathParam),
    Endpoint = spectra_openapi:add_response(Endpoint2, Response),

    {ok, OpenAPISpec} =
        spectra_openapi:endpoints_to_openapi(
            #{title => <<"Test">>, version => <<"1.0.0">>},
            [Endpoint],
            [pre_encoded]
        ),

    #{<<"paths">> := #{<<"/items/{id}">> := #{<<"get">> := #{<<"parameters">> := [Parameter]}}}} =
        OpenAPISpec,
    ?assertNot(maps:is_key(<<"description">>, Parameter)).

%% Test that deprecated comes from type doc
generate_parameter_deprecated_test() ->
    Param =
        #{
            name => <<"old_field">>,
            in => query,
            required => false,
            schema => {type, deprecated_item, 0}
        },
    Response = spectra_openapi:response(200, <<"OK">>),
    Endpoint1 = spectra_openapi:endpoint(get, <<"/items">>),
    Endpoint2 = spectra_openapi:with_parameter(Endpoint1, ?MODULE, Param),
    Endpoint = spectra_openapi:add_response(Endpoint2, Response),

    {ok, OpenAPISpec} =
        spectra_openapi:endpoints_to_openapi(
            #{title => <<"Test">>, version => <<"1.0.0">>},
            [Endpoint],
            [pre_encoded]
        ),

    #{<<"paths">> := #{<<"/items">> := #{<<"get">> := #{<<"parameters">> := [Parameter]}}}} =
        OpenAPISpec,
    ?assertMatch(#{<<"deprecated">> := true}, Parameter).

%% Test that non-deprecated parameter does not include the field
generate_parameter_not_deprecated_test() ->
    Param =
        #{
            name => <<"id">>,
            in => query,
            required => false,
            schema => #sp_simple_type{type = integer}
        },
    Response = spectra_openapi:response(200, <<"OK">>),
    Endpoint1 = spectra_openapi:endpoint(get, <<"/items">>),
    Endpoint2 = spectra_openapi:with_parameter(Endpoint1, ?MODULE, Param),
    Endpoint = spectra_openapi:add_response(Endpoint2, Response),

    {ok, OpenAPISpec} =
        spectra_openapi:endpoints_to_openapi(
            #{title => <<"Test">>, version => <<"1.0.0">>},
            [Endpoint],
            [pre_encoded]
        ),

    #{<<"paths">> := #{<<"/items">> := #{<<"get">> := #{<<"parameters">> := [Parameter]}}}} =
        OpenAPISpec,
    ?assertNot(maps:is_key(<<"deprecated">>, Parameter)).

%% Test generating OpenAPI spec from single endpoint
single_endpoint_to_openapi_test() ->
    Response = spectra_openapi:response(200, <<"List of users">>),
    ResponseWithBody =
        spectra_openapi:response_with_body(Response, ?MODULE, {record, user_list}),
    Endpoint1 = spectra_openapi:endpoint(get, <<"/users">>),
    Endpoint = spectra_openapi:add_response(Endpoint1, ResponseWithBody),

    {ok, OpenAPISpec} =
        spectra_openapi:endpoints_to_openapi(
            #{
                title => <<"API Documentation">>,
                version => <<"1.0.0">>
            },
            [Endpoint],
            [pre_encoded]
        ),

    ?assertMatch(
        #{
            <<"openapi">> := <<"3.1.0">>,
            <<"info">> := #{<<"title">> := _, <<"version">> := _},
            <<"paths">> := #{
                <<"/users">> := #{<<"get">> := #{<<"responses">> := #{<<"200">> := _}}}
            }
        },
        OpenAPISpec
    ).

%% Test generating OpenAPI spec from multiple endpoints
multiple_endpoints_to_openapi_test() ->
    Response1 = spectra_openapi:response(200, <<"List of users">>),
    Response1WithBody =
        spectra_openapi:response_with_body(Response1, ?MODULE, {record, user_list}),
    Endpoint1 = spectra_openapi:endpoint(get, <<"/users">>),
    Endpoint1WithResp = spectra_openapi:add_response(Endpoint1, Response1WithBody),

    Response2 = spectra_openapi:response(201, <<"User created">>),
    Response2WithBody =
        spectra_openapi:response_with_body(Response2, ?MODULE, {record, user}),
    Endpoint2 = spectra_openapi:endpoint(post, <<"/users">>),
    Endpoint2WithBody =
        spectra_openapi:with_request_body(Endpoint2, ?MODULE, {record, create_user_request}),
    Endpoint2WithResp = spectra_openapi:add_response(Endpoint2WithBody, Response2WithBody),

    PathParam =
        #{
            name => <<"id">>,
            in => path,
            required => true,
            schema => {type, user_id, 0}
        },
    Response3_200 = spectra_openapi:response(200, <<"User details">>),
    Response3_200WithBody =
        spectra_openapi:response_with_body(Response3_200, ?MODULE, {record, user}),
    Response3_404 = spectra_openapi:response(404, <<"User not found">>),
    Response3_404WithBody =
        spectra_openapi:response_with_body(Response3_404, ?MODULE, {record, error_response}),

    Endpoint3 = spectra_openapi:endpoint(get, <<"/users/{id}">>),
    Endpoint3WithParam = spectra_openapi:with_parameter(Endpoint3, ?MODULE, PathParam),
    Endpoint3WithResp1 =
        spectra_openapi:add_response(Endpoint3WithParam, Response3_200WithBody),
    Endpoint3WithResp2 =
        spectra_openapi:add_response(Endpoint3WithResp1, Response3_404WithBody),

    Endpoints = [Endpoint1WithResp, Endpoint2WithResp, Endpoint3WithResp2],

    {ok, OpenAPISpec} =
        spectra_openapi:endpoints_to_openapi(
            #{
                title => <<"API Documentation">>,
                version => <<"1.0.0">>
            },
            Endpoints,
            [pre_encoded]
        ),

    #{<<"paths">> := #{<<"/users/{id}">> := UsersIdPath}} = OpenAPISpec,
    ?assertMatch(
        #{
            <<"paths">> :=
                #{<<"/users">> := #{<<"get">> := _, <<"post">> := _}, <<"/users/{id}">> := _}
        },
        OpenAPISpec
    ),
    ?assertNot(is_map_key(<<"post">>, UsersIdPath)).

%% Test OpenAPI spec includes component schemas
openapi_with_components_test() ->
    Response = spectra_openapi:response(201, <<"User created">>),
    ResponseWithBody =
        spectra_openapi:response_with_body(Response, ?MODULE, {record, user}),
    Endpoint1 = spectra_openapi:endpoint(post, <<"/users">>),
    Endpoint2 =
        spectra_openapi:with_request_body(Endpoint1, ?MODULE, {record, create_user_request}),
    Endpoint = spectra_openapi:add_response(Endpoint2, ResponseWithBody),

    {ok, OpenAPISpec} =
        spectra_openapi:endpoints_to_openapi(
            #{
                title => <<"API Documentation">>,
                version => <<"1.0.0">>
            },
            [Endpoint],
            [pre_encoded]
        ),

    ?assertMatch(#{<<"components">> := #{<<"schemas">> := _}}, OpenAPISpec),

    #{<<"components">> := #{<<"schemas">> := Schemas}} = OpenAPISpec,

    ?assert(maps:is_key(<<"User">>, Schemas) orelse maps:is_key(<<"user">>, Schemas)),
    ?assert(
        maps:is_key(<<"CreateUserRequest">>, Schemas) orelse
            maps:is_key(<<"create_user_request">>, Schemas)
    ).

%% Test OpenAPI spec works for records without -spectra() documentation
openapi_without_documentation_test() ->
    Response = spectra_openapi:response(200, <<"Success">>),
    ResponseWithBody =
        spectra_openapi:response_with_body(Response, ?MODULE, {record, user}),
    Endpoint1 = spectra_openapi:endpoint(get, <<"/undocumented">>),
    Endpoint = spectra_openapi:add_response(Endpoint1, ResponseWithBody),

    {ok, OpenAPISpec} =
        spectra_openapi:endpoints_to_openapi(
            #{
                title => <<"Test API">>,
                version => <<"1.0.0">>
            },
            [Endpoint],
            [pre_encoded]
        ),

    #{<<"components">> := #{<<"schemas">> := Schemas}} = OpenAPISpec,
    #{<<"User">> := UserSchema} = Schemas,

    %% Verify basic schema structure exists
    ?assertMatch(#{type := <<"object">>}, UserSchema),
    ?assertMatch(
        #{
            properties :=
                #{
                    <<"id">> := #{type := <<"integer">>},
                    <<"name">> := #{type := <<"string">>},
                    <<"email">> := #{type := <<"string">>}
                }
        },
        UserSchema
    ),

    %% Verify documentation fields are NOT present (backward compatibility)
    ?assertNot(maps:is_key(title, UserSchema)),
    ?assertNot(maps:is_key(description, UserSchema)),
    ?assertNot(maps:is_key(examples, UserSchema)).

%% Test error handling for invalid endpoints
error_handling_test() ->
    Response = spectra_openapi:response(200, <<"List of users">>),
    ResponseWithBody =
        spectra_openapi:response_with_body(Response, ?MODULE, {record, non_existent_type}),
    Endpoint1 = spectra_openapi:endpoint(get, <<"/users">>),
    Endpoint = spectra_openapi:add_response(Endpoint1, ResponseWithBody),

    ?assertError(
        _,
        spectra_openapi:endpoints_to_openapi(
            #{
                title => <<"API Documentation">>,
                version => <<"1.0.0">>
            },
            [Endpoint]
        )
    ).

%% Test with direct sp_type() values (inline schemas)
endpoint_with_direct_types_test() ->
    StringType = #sp_simple_type{type = string},
    IntegerType = #sp_simple_type{type = integer},

    Response = spectra_openapi:response(200, <<"Success">>),
    ResponseWithBody = spectra_openapi:response_with_body(Response, ?MODULE, IntegerType),
    Endpoint1 = spectra_openapi:endpoint(post, <<"/direct-types">>),
    Endpoint2 = spectra_openapi:with_request_body(Endpoint1, ?MODULE, StringType),
    Endpoint = spectra_openapi:add_response(Endpoint2, ResponseWithBody),

    ?assertMatch(#{request_body := #{schema := StringType, module := ?MODULE}}, Endpoint),
    ?assertMatch(
        #{responses := #{200 := #{schema := IntegerType, module := ?MODULE}}},
        Endpoint
    ).

%% Test with mixed type references and direct types
endpoint_with_mixed_types_test() ->
    DirectStringType = #sp_simple_type{type = string},
    TypeRef = {type, user, 0},

    QueryParam =
        #{
            name => <<"filter">>,
            in => query,
            required => false,
            schema => DirectStringType
        },

    Response = spectra_openapi:response(200, <<"User data">>),
    ResponseWithBody = spectra_openapi:response_with_body(Response, ?MODULE, TypeRef),
    Endpoint1 = spectra_openapi:endpoint(get, <<"/mixed-types">>),
    Endpoint2 = spectra_openapi:add_response(Endpoint1, ResponseWithBody),
    Endpoint = spectra_openapi:with_parameter(Endpoint2, ?MODULE, QueryParam),

    ?assertMatch(#{responses := #{200 := #{schema := TypeRef, module := ?MODULE}}}, Endpoint),
    ?assertMatch(
        #{parameters := [#{schema := DirectStringType, module := ?MODULE}]},
        Endpoint
    ).

%% Test with complex direct types
endpoint_with_complex_direct_types_test() ->
    ListType = #sp_list{type = #sp_simple_type{type = string}},
    MapType =
        #sp_map{
            fields =
                [
                    #literal_map_field{
                        kind = exact,
                        name = name,
                        binary_name = <<"name">>,
                        val_type = #sp_simple_type{type = string}
                    },
                    #literal_map_field{
                        kind = exact,
                        name = age,
                        binary_name = <<"age">>,
                        val_type = #sp_simple_type{type = integer}
                    }
                ]
        },
    UnionType =
        #sp_union{types = [#sp_simple_type{type = string}, #sp_simple_type{type = integer}]},

    Response200 = spectra_openapi:response(200, <<"String list">>),
    Response200WithBody =
        spectra_openapi:response_with_body(Response200, ?MODULE, ListType),
    Response400 = spectra_openapi:response(400, <<"Error">>),
    Response400WithBody =
        spectra_openapi:response_with_body(Response400, ?MODULE, UnionType),

    Endpoint1 = spectra_openapi:endpoint(post, <<"/complex-types">>),
    Endpoint2 = spectra_openapi:with_request_body(Endpoint1, ?MODULE, MapType),
    Endpoint3 = spectra_openapi:add_response(Endpoint2, Response200WithBody),
    Endpoint = spectra_openapi:add_response(Endpoint3, Response400WithBody),

    ?assertMatch(#{request_body := #{schema := MapType, module := ?MODULE}}, Endpoint),
    ?assertMatch(
        #{
            responses :=
                #{
                    200 := #{schema := ListType, module := ?MODULE},
                    400 := #{schema := UnionType, module := ?MODULE}
                }
        },
        Endpoint
    ).

%% Test endpoint with custom response content type
endpoint_with_custom_response_content_type_test() ->
    Response = spectra_openapi:response(200, <<"List of users">>),
    ResponseWithBody =
        spectra_openapi:response_with_body(
            Response,
            ?MODULE,
            {record, user_list},
            <<"application/xml">>
        ),
    Endpoint1 = spectra_openapi:endpoint(get, <<"/users">>),
    Endpoint = spectra_openapi:add_response(Endpoint1, ResponseWithBody),

    ?assertMatch(
        #{
            responses :=
                #{
                    200 :=
                        #{
                            description := <<"List of users">>,
                            schema := {record, user_list},
                            content_type := <<"application/xml">>
                        }
                }
        },
        Endpoint
    ).

%% Test endpoint with custom request body content type
endpoint_with_custom_request_body_content_type_test() ->
    Endpoint1 = spectra_openapi:endpoint(post, <<"/users">>),
    Endpoint =
        spectra_openapi:with_request_body(
            Endpoint1,
            ?MODULE,
            {record, create_user_request},
            <<"application/xml">>
        ),

    ?assertMatch(
        #{
            request_body :=
                #{
                    schema := {record, create_user_request},
                    module := ?MODULE,
                    content_type := <<"application/xml">>
                }
        },
        Endpoint
    ).

%% Test endpoint with both custom content types
endpoint_with_both_custom_content_types_test() ->
    Response = spectra_openapi:response(201, <<"User created">>),
    ResponseWithBody =
        spectra_openapi:response_with_body(Response, ?MODULE, {record, user}, <<"text/plain">>),
    Endpoint1 = spectra_openapi:endpoint(post, <<"/users">>),
    Endpoint2 =
        spectra_openapi:with_request_body(
            Endpoint1,
            ?MODULE,
            {record, create_user_request},
            <<"application/xml">>
        ),
    Endpoint = spectra_openapi:add_response(Endpoint2, ResponseWithBody),

    ?assertMatch(
        #{
            request_body := #{content_type := <<"application/xml">>},
            responses := #{201 := #{content_type := <<"text/plain">>}}
        },
        Endpoint
    ).

%% Test backward compatibility - endpoints without content type should default to application/json
endpoint_default_content_type_test() ->
    Response = spectra_openapi:response(201, <<"User created">>),
    ResponseWithBody =
        spectra_openapi:response_with_body(Response, ?MODULE, {record, user}),
    Endpoint1 = spectra_openapi:endpoint(post, <<"/users">>),
    Endpoint2 =
        spectra_openapi:with_request_body(Endpoint1, ?MODULE, {record, create_user_request}),
    Endpoint = spectra_openapi:add_response(Endpoint2, ResponseWithBody),

    #{request_body := RequestBody, responses := #{201 := Response201}} = Endpoint,
    ?assertNot(maps:is_key(content_type, RequestBody)),
    ?assertNot(maps:is_key(content_type, Response201)).

%% Test adding response header
endpoint_with_response_header_test() ->
    Response1 = spectra_openapi:response(200, <<"List of users">>),
    Response2 = spectra_openapi:response_with_body(Response1, ?MODULE, {record, user_list}),
    Response =
        spectra_openapi:response_with_header(
            Response2,
            <<"X-Rate-Limit">>,
            ?MODULE,
            #{
                schema => #sp_simple_type{type = integer},
                description => <<"Request limit">>,
                required => false
            }
        ),
    Endpoint1 = spectra_openapi:endpoint(get, <<"/users">>),
    Endpoint = spectra_openapi:add_response(Endpoint1, Response),

    ?assertMatch(
        #{
            responses :=
                #{
                    200 :=
                        #{
                            headers :=
                                #{
                                    <<"X-Rate-Limit">> :=
                                        #{
                                            schema := #sp_simple_type{type = integer},
                                            description := <<"Request limit">>,
                                            required := false
                                        }
                                }
                        }
                }
        },
        Endpoint
    ).

%% Test that deprecated comes from type doc for response headers
response_header_deprecated_test() ->
    Response1 = spectra_openapi:response(200, <<"OK">>),
    Response =
        spectra_openapi:response_with_header(
            Response1,
            <<"X-Old-Header">>,
            ?MODULE,
            #{schema => {type, deprecated_item, 0}}
        ),
    Endpoint1 = spectra_openapi:endpoint(get, <<"/items">>),
    Endpoint = spectra_openapi:add_response(Endpoint1, Response),

    {ok, OpenAPISpec} =
        spectra_openapi:endpoints_to_openapi(
            #{title => <<"Test">>, version => <<"1.0.0">>},
            [Endpoint],
            [pre_encoded]
        ),

    #{
        <<"paths">> := #{
            <<"/items">> := #{
                <<"get">> := #{
                    <<"responses">> := #{
                        <<"200">> := #{<<"headers">> := #{<<"X-Old-Header">> := Header}}
                    }
                }
            }
        }
    } = OpenAPISpec,
    ?assertMatch(#{<<"deprecated">> := true}, Header).

%% Test that non-deprecated response header does not include the field
response_header_not_deprecated_test() ->
    Response1 = spectra_openapi:response(200, <<"OK">>),
    Response =
        spectra_openapi:response_with_header(
            Response1,
            <<"X-Rate-Limit">>,
            ?MODULE,
            #{schema => #sp_simple_type{type = integer}}
        ),
    Endpoint1 = spectra_openapi:endpoint(get, <<"/items">>),
    Endpoint = spectra_openapi:add_response(Endpoint1, Response),

    {ok, OpenAPISpec} =
        spectra_openapi:endpoints_to_openapi(
            #{title => <<"Test">>, version => <<"1.0.0">>},
            [Endpoint],
            [pre_encoded]
        ),

    #{
        <<"paths">> := #{
            <<"/items">> := #{
                <<"get">> := #{
                    <<"responses">> := #{
                        <<"200">> := #{<<"headers">> := #{<<"X-Rate-Limit">> := Header}}
                    }
                }
            }
        }
    } = OpenAPISpec,
    ?assertNot(maps:is_key(<<"deprecated">>, Header)).

%% Test adding multiple response headers
endpoint_with_multiple_response_headers_test() ->
    Response1 = spectra_openapi:response(200, <<"List of users">>),
    Response2 = spectra_openapi:response_with_body(Response1, ?MODULE, {record, user_list}),
    Response3 =
        spectra_openapi:response_with_header(
            Response2,
            <<"X-Rate-Limit">>,
            ?MODULE,
            #{schema => #sp_simple_type{type = integer}}
        ),
    Response =
        spectra_openapi:response_with_header(
            Response3,
            <<"X-Request-ID">>,
            ?MODULE,
            #{
                schema => #sp_simple_type{type = string},
                required => true
            }
        ),
    Endpoint1 = spectra_openapi:endpoint(get, <<"/users">>),
    Endpoint = spectra_openapi:add_response(Endpoint1, Response),

    ?assertMatch(
        #{
            responses :=
                #{200 := #{headers := #{<<"X-Rate-Limit">> := _, <<"X-Request-ID">> := _}}}
        },
        Endpoint
    ).

%% Test adding response headers to different status codes
endpoint_with_headers_on_different_responses_test() ->
    Response201_1 = spectra_openapi:response(201, <<"User created">>),
    Response201_2 =
        spectra_openapi:response_with_body(Response201_1, ?MODULE, {record, user}),
    Response201 =
        spectra_openapi:response_with_header(
            Response201_2,
            <<"Location">>,
            ?MODULE,
            #{schema => #sp_simple_type{type = string}}
        ),

    Response429_1 = spectra_openapi:response(429, <<"Too many requests">>),
    Response429_2 =
        spectra_openapi:response_with_body(Response429_1, ?MODULE, {record, error_response}),
    Response429 =
        spectra_openapi:response_with_header(
            Response429_2,
            <<"Retry-After">>,
            ?MODULE,
            #{schema => #sp_simple_type{type = integer}}
        ),

    Endpoint1 = spectra_openapi:endpoint(post, <<"/users">>),
    Endpoint2 = spectra_openapi:add_response(Endpoint1, Response201),
    Endpoint = spectra_openapi:add_response(Endpoint2, Response429),

    ?assertMatch(
        #{
            responses :=
                #{
                    201 := #{headers := #{<<"Location">> := _}},
                    429 := #{headers := #{<<"Retry-After">> := _}}
                }
        },
        Endpoint
    ).

%% Test response builder pattern - basic usage
response_builder_basic_test() ->
    Response1 = spectra_openapi:response(200, <<"Success">>),
    Response = spectra_openapi:response_with_body(Response1, ?MODULE, {record, user_list}),

    Endpoint1 = spectra_openapi:endpoint(get, <<"/users">>),
    Endpoint = spectra_openapi:add_response(Endpoint1, Response),

    ?assertMatch(
        #{
            responses := #{
                200 := #{
                    description := <<"Success">>, schema := {record, user_list}, module := ?MODULE
                }
            }
        },
        Endpoint
    ).

%% Test response builder with custom content type
response_builder_with_content_type_test() ->
    Response1 = spectra_openapi:response(200, <<"XML Response">>),
    Response =
        spectra_openapi:response_with_body(
            Response1,
            ?MODULE,
            {record, user_list},
            <<"application/xml">>
        ),

    Endpoint1 = spectra_openapi:endpoint(get, <<"/users">>),
    Endpoint = spectra_openapi:add_response(Endpoint1, Response),

    ?assertMatch(#{responses := #{200 := #{content_type := <<"application/xml">>}}}, Endpoint).

%% Test response builder with headers
response_builder_with_headers_test() ->
    Response1 = spectra_openapi:response(200, <<"Success">>),
    Response2 = spectra_openapi:response_with_body(Response1, ?MODULE, {record, user_list}),
    Response3 =
        spectra_openapi:response_with_header(
            Response2,
            <<"X-Rate-Limit">>,
            ?MODULE,
            #{
                schema => #sp_simple_type{type = integer},
                required => false
            }
        ),
    Response =
        spectra_openapi:response_with_header(
            Response3,
            <<"X-Request-ID">>,
            ?MODULE,
            #{
                schema => #sp_simple_type{type = string},
                required => true
            }
        ),

    Endpoint1 = spectra_openapi:endpoint(get, <<"/users">>),
    Endpoint = spectra_openapi:add_response(Endpoint1, Response),

    ?assertMatch(
        #{responses := #{200 := #{headers := #{<<"X-Rate-Limit">> := _, <<"X-Request-ID">> := _}}}},
        Endpoint
    ).

%% Test response builder with everything
response_builder_complete_test() ->
    Response1 = spectra_openapi:response(201, <<"User created">>),
    Response2 =
        spectra_openapi:response_with_body(
            Response1,
            ?MODULE,
            {record, user},
            <<"application/json">>
        ),
    Response3 =
        spectra_openapi:response_with_header(
            Response2,
            <<"Location">>,
            ?MODULE,
            #{
                schema => #sp_simple_type{type = string},
                description => <<"URI of created resource">>,
                required => true
            }
        ),
    Response =
        spectra_openapi:response_with_header(
            Response3,
            <<"X-Request-ID">>,
            ?MODULE,
            #{schema => #sp_simple_type{type = string}}
        ),

    Endpoint1 = spectra_openapi:endpoint(post, <<"/users">>),
    Endpoint = spectra_openapi:add_response(Endpoint1, Response),

    ?assertMatch(
        #{
            responses := #{
                201 := #{
                    description := <<"User created">>,
                    schema := {record, user},
                    module := ?MODULE,
                    content_type := <<"application/json">>,
                    headers := #{<<"Location">> := _, <<"X-Request-ID">> := _}
                }
            }
        },
        Endpoint
    ).

%% Test multiple responses built with builder pattern
response_builder_multiple_responses_test() ->
    SuccessResponse1 = spectra_openapi:response(200, <<"Success">>),
    SuccessResponse =
        spectra_openapi:response_with_body(SuccessResponse1, ?MODULE, {record, user}),

    ErrorResponse1 = spectra_openapi:response(404, <<"Not found">>),
    ErrorResponse =
        spectra_openapi:response_with_body(ErrorResponse1, ?MODULE, {record, error_response}),

    Endpoint1 = spectra_openapi:endpoint(get, <<"/users/{id}">>),
    Endpoint2 = spectra_openapi:add_response(Endpoint1, SuccessResponse),
    Endpoint = spectra_openapi:add_response(Endpoint2, ErrorResponse),

    ?assertMatch(
        #{
            responses :=
                #{
                    200 := #{description := <<"Success">>, schema := {record, user}},
                    404 :=
                        #{
                            description := <<"Not found">>,
                            schema := {record, error_response}
                        }
                }
        },
        Endpoint
    ).

%% Test that a list-of-remote-type response emits {type: array, items: {$ref: ...}}
%% and puts the item type in components/schemas
list_of_remote_type_response_test() ->
    ListType = #sp_list{type = #sp_remote_type{mfargs = {?MODULE, item, []}, arity = 0}},
    Response = spectra_openapi:response(200, <<"List of items">>),
    ResponseWithBody = spectra_openapi:response_with_body(Response, ?MODULE, ListType),
    Endpoint1 = spectra_openapi:endpoint(get, <<"/items">>),
    Endpoint = spectra_openapi:add_response(Endpoint1, ResponseWithBody),

    {ok, OpenAPISpec} =
        spectra_openapi:endpoints_to_openapi(
            #{title => <<"Test API">>, version => <<"1.0.0">>},
            [Endpoint],
            [pre_encoded]
        ),

    ?assertMatch(
        #{
            <<"paths">> := #{
                <<"/items">> := #{
                    <<"get">> := #{
                        <<"responses">> := #{
                            <<"200">> := #{
                                <<"content">> := #{
                                    <<"application/json">> := #{
                                        <<"schema">> := #{
                                            type := <<"array">>,
                                            items := #{'$ref' := <<"#/components/schemas/Item0">>}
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
                    <<"Item0">> := #{
                        type := <<"object">>,
                        properties := #{
                            <<"id">> := #{type := <<"integer">>},
                            <<"label">> := #{type := <<"string">>}
                        }
                    }
                }
            }
        },
        OpenAPISpec
    ).

%%====================================================================
%% endpoints_to_openapi/3 option tests
%%====================================================================

endpoints_to_openapi_pre_encoded_atom_option_test() ->
    Endpoint = spectra_openapi:add_response(
        spectra_openapi:endpoint(get, <<"/users">>),
        spectra_openapi:response(200, <<"OK">>)
    ),
    {ok, Result} = spectra_openapi:endpoints_to_openapi(
        #{title => <<"API">>, version => <<"1.0">>},
        [Endpoint],
        [pre_encoded]
    ),
    ?assertMatch(
        #{
            <<"openapi">> := <<"3.1.0">>,
            <<"info">> := #{<<"title">> := <<"API">>, <<"version">> := <<"1.0">>},
            <<"paths">> := #{
                <<"/users">> := #{
                    <<"get">> := #{
                        <<"responses">> := #{<<"200">> := #{<<"description">> := <<"OK">>}}
                    }
                }
            }
        },
        Result
    ).

endpoints_to_openapi_pre_encoded_true_option_test() ->
    Endpoint = spectra_openapi:add_response(
        spectra_openapi:endpoint(get, <<"/users">>),
        spectra_openapi:response(200, <<"OK">>)
    ),
    {ok, Result} = spectra_openapi:endpoints_to_openapi(
        #{title => <<"API">>, version => <<"1.0">>},
        [Endpoint],
        [{pre_encoded, true}]
    ),
    ?assertMatch(
        #{
            <<"openapi">> := <<"3.1.0">>,
            <<"info">> := #{<<"title">> := <<"API">>, <<"version">> := <<"1.0">>},
            <<"paths">> := #{
                <<"/users">> := #{
                    <<"get">> := #{
                        <<"responses">> := #{<<"200">> := #{<<"description">> := <<"OK">>}}
                    }
                }
            }
        },
        Result
    ).

endpoints_to_openapi_pre_encoded_false_option_test() ->
    Endpoint = spectra_openapi:add_response(
        spectra_openapi:endpoint(get, <<"/users">>),
        spectra_openapi:response(200, <<"OK">>)
    ),
    {ok, Result} = spectra_openapi:endpoints_to_openapi(
        #{title => <<"API">>, version => <<"1.0">>},
        [Endpoint],
        [{pre_encoded, false}]
    ),
    ?assertMatch(
        #{
            <<"openapi">> := <<"3.1.0">>,
            <<"info">> := #{<<"title">> := <<"API">>, <<"version">> := <<"1.0">>},
            <<"paths">> := #{
                <<"/users">> := #{
                    <<"get">> := #{
                        <<"responses">> := #{<<"200">> := #{<<"description">> := <<"OK">>}}
                    }
                }
            }
        },
        json:decode(iolist_to_binary(Result))
    ).

%% Test that request_body description comes from the type doc
request_body_description_test() ->
    Response = spectra_openapi:response(201, <<"Created">>),
    Endpoint1 = spectra_openapi:endpoint(post, <<"/items">>),
    Endpoint2 = spectra_openapi:with_request_body(Endpoint1, ?MODULE, {type, deprecated_item, 0}),
    Endpoint = spectra_openapi:add_response(Endpoint2, Response),

    {ok, OpenAPISpec} =
        spectra_openapi:endpoints_to_openapi(
            #{title => <<"Test">>, version => <<"1.0.0">>},
            [Endpoint],
            [pre_encoded]
        ),

    ?assertMatch(
        #{
            <<"paths">> :=
                #{
                    <<"/items">> :=
                        #{
                            <<"post">> :=
                                #{
                                    <<"requestBody">> :=
                                        #{<<"description">> := <<"An item">>}
                                }
                        }
                }
        },
        OpenAPISpec
    ).

%% Test that request_body without description does not include the field
request_body_without_description_test() ->
    Response = spectra_openapi:response(201, <<"Created">>),
    Endpoint1 = spectra_openapi:endpoint(post, <<"/items">>),
    Endpoint2 = spectra_openapi:with_request_body(Endpoint1, ?MODULE, {record, item}),
    Endpoint = spectra_openapi:add_response(Endpoint2, Response),

    {ok, OpenAPISpec} =
        spectra_openapi:endpoints_to_openapi(
            #{title => <<"Test">>, version => <<"1.0.0">>},
            [Endpoint],
            [pre_encoded]
        ),

    #{<<"paths">> := #{<<"/items">> := #{<<"post">> := #{<<"requestBody">> := RequestBody}}}} =
        OpenAPISpec,
    ?assertNot(maps:is_key(<<"description">>, RequestBody)).

%% Test that info description is included in the generated OpenAPI output
info_description_test() ->
    Response = spectra_openapi:response(200, <<"OK">>),
    Endpoint1 = spectra_openapi:endpoint(get, <<"/items">>),
    Endpoint = spectra_openapi:add_response(Endpoint1, Response),

    {ok, OpenAPISpec} =
        spectra_openapi:endpoints_to_openapi(
            #{
                title => <<"My API">>,
                version => <<"1.0.0">>,
                description => <<"A great API">>
            },
            [Endpoint],
            [pre_encoded]
        ),

    ?assertMatch(
        #{<<"info">> := #{<<"description">> := <<"A great API">>}},
        OpenAPISpec
    ).

%% Test that info without description does not include the field
info_without_description_test() ->
    Response = spectra_openapi:response(200, <<"OK">>),
    Endpoint1 = spectra_openapi:endpoint(get, <<"/items">>),
    Endpoint = spectra_openapi:add_response(Endpoint1, Response),

    {ok, OpenAPISpec} =
        spectra_openapi:endpoints_to_openapi(
            #{title => <<"My API">>, version => <<"1.0.0">>},
            [Endpoint],
            [pre_encoded]
        ),

    #{<<"info">> := Info} = OpenAPISpec,
    ?assertNot(maps:is_key(<<"description">>, Info)).

%% Test info extended fields: summary, termsOfService, contact, license
info_extended_fields_test() ->
    Response = spectra_openapi:response(200, <<"OK">>),
    Endpoint = spectra_openapi:add_response(spectra_openapi:endpoint(get, <<"/items">>), Response),

    {ok, OpenAPISpec} =
        spectra_openapi:endpoints_to_openapi(
            #{
                title => <<"My API">>,
                version => <<"1.0.0">>,
                summary => <<"Short summary">>,
                terms_of_service => <<"https://example.com/tos">>,
                contact => #{name => <<"Support">>, email => <<"support@example.com">>},
                license => #{name => <<"MIT">>, url => <<"https://opensource.org/licenses/MIT">>}
            },
            [Endpoint],
            [pre_encoded]
        ),

    ?assertMatch(
        #{
            <<"info">> := #{
                <<"summary">> := <<"Short summary">>,
                <<"termsOfService">> := <<"https://example.com/tos">>,
                <<"contact">> := #{<<"name">> := <<"Support">>},
                <<"license">> := #{<<"name">> := <<"MIT">>}
            }
        },
        OpenAPISpec
    ).

%% Test that absent info fields are not included in output
info_extended_fields_absent_test() ->
    Response = spectra_openapi:response(200, <<"OK">>),
    Endpoint = spectra_openapi:add_response(spectra_openapi:endpoint(get, <<"/items">>), Response),

    {ok, OpenAPISpec} =
        spectra_openapi:endpoints_to_openapi(
            #{title => <<"My API">>, version => <<"1.0.0">>},
            [Endpoint],
            [pre_encoded]
        ),

    #{<<"info">> := Info} = OpenAPISpec,
    ?assertNot(maps:is_key(<<"summary">>, Info)),
    ?assertNot(maps:is_key(<<"termsOfService">>, Info)),
    ?assertNot(maps:is_key(<<"contact">>, Info)),
    ?assertNot(maps:is_key(<<"license">>, Info)).

%% Test top-level servers field
servers_test() ->
    Response = spectra_openapi:response(200, <<"OK">>),
    Endpoint = spectra_openapi:add_response(spectra_openapi:endpoint(get, <<"/items">>), Response),

    {ok, OpenAPISpec} =
        spectra_openapi:endpoints_to_openapi(
            #{
                title => <<"My API">>,
                version => <<"1.0.0">>,
                servers => [
                    #{url => <<"https://api.example.com/v1">>, description => <<"Production">>},
                    #{url => <<"https://staging.example.com/v1">>}
                ]
            },
            [Endpoint],
            [pre_encoded]
        ),

    ?assertMatch(
        #{
            <<"servers">> :=
                [
                    #{
                        <<"url">> := <<"https://api.example.com/v1">>,
                        <<"description">> := <<"Production">>
                    },
                    #{<<"url">> := <<"https://staging.example.com/v1">>}
                ]
        },
        OpenAPISpec
    ).

%% Test that absent servers field is not included in output
servers_absent_test() ->
    Response = spectra_openapi:response(200, <<"OK">>),
    Endpoint = spectra_openapi:add_response(spectra_openapi:endpoint(get, <<"/items">>), Response),

    {ok, OpenAPISpec} =
        spectra_openapi:endpoints_to_openapi(
            #{title => <<"My API">>, version => <<"1.0.0">>},
            [Endpoint],
            [pre_encoded]
        ),

    ?assertNot(maps:is_key(<<"servers">>, OpenAPISpec)).

endpoints_to_openapi_no_options_test() ->
    Endpoint = spectra_openapi:add_response(
        spectra_openapi:endpoint(get, <<"/users">>),
        spectra_openapi:response(200, <<"OK">>)
    ),
    {ok, Result} = spectra_openapi:endpoints_to_openapi(
        #{title => <<"API">>, version => <<"1.0">>},
        [Endpoint],
        []
    ),
    ?assertMatch(
        #{
            <<"openapi">> := <<"3.1.0">>,
            <<"info">> := #{<<"title">> := <<"API">>, <<"version">> := <<"1.0">>},
            <<"paths">> := #{
                <<"/users">> := #{
                    <<"get">> := #{
                        <<"responses">> := #{<<"200">> := #{<<"description">> := <<"OK">>}}
                    }
                }
            }
        },
        json:decode(iolist_to_binary(Result))
    ).

%% Test that plain atoms work the same as {type, Name, 0} and {record, Name} refs
atom_schema_response_test() ->
    %% Plain atom 'user' should behave like {type, user, 0} (type is checked before record)
    Response1 = spectra_openapi:response(200, <<"User">>),
    ResponseAtom = spectra_openapi:response_with_body(Response1, ?MODULE, user),
    ResponseRef = spectra_openapi:response_with_body(Response1, ?MODULE, {type, user, 0}),
    Endpoint1 = spectra_openapi:endpoint(get, <<"/users/{id}">>),
    EndpointAtom = spectra_openapi:add_response(Endpoint1, ResponseAtom),
    EndpointRef = spectra_openapi:add_response(Endpoint1, ResponseRef),
    Metadata = #{title => <<"API">>, version => <<"1.0">>},
    {ok, ResultAtom} = spectra_openapi:endpoints_to_openapi(Metadata, [EndpointAtom]),
    {ok, ResultRef} = spectra_openapi:endpoints_to_openapi(Metadata, [EndpointRef]),
    ?assertEqual(ResultAtom, ResultRef).

atom_schema_type_response_test() ->
    %% Plain atom 'user_id' should behave like {type, user_id, 0}
    Response1 = spectra_openapi:response(200, <<"UserId">>),
    ResponseAtom = spectra_openapi:response_with_body(Response1, ?MODULE, user_id),
    ResponseRef = spectra_openapi:response_with_body(Response1, ?MODULE, {type, user_id, 0}),
    Endpoint1 = spectra_openapi:endpoint(get, <<"/users/{id}">>),
    EndpointAtom = spectra_openapi:add_response(Endpoint1, ResponseAtom),
    EndpointRef = spectra_openapi:add_response(Endpoint1, ResponseRef),
    Metadata = #{title => <<"API">>, version => <<"1.0">>},
    {ok, ResultAtom} = spectra_openapi:endpoints_to_openapi(Metadata, [EndpointAtom]),
    {ok, ResultRef} = spectra_openapi:endpoints_to_openapi(Metadata, [EndpointRef]),
    ?assertEqual(ResultAtom, ResultRef).

atom_schema_request_body_test() ->
    %% Plain atom 'create_user_request' should behave like {type, create_user_request, 0} (type checked before record)
    Endpoint1 = spectra_openapi:endpoint(post, <<"/users">>),
    EndpointAtom = spectra_openapi:with_request_body(Endpoint1, ?MODULE, create_user_request),
    EndpointRef = spectra_openapi:with_request_body(
        Endpoint1, ?MODULE, {type, create_user_request, 0}
    ),
    Response = spectra_openapi:response(201, <<"Created">>),
    Metadata = #{title => <<"API">>, version => <<"1.0">>},
    {ok, ResultAtom} = spectra_openapi:endpoints_to_openapi(Metadata, [
        spectra_openapi:add_response(EndpointAtom, Response)
    ]),
    {ok, ResultRef} = spectra_openapi:endpoints_to_openapi(Metadata, [
        spectra_openapi:add_response(EndpointRef, Response)
    ]),
    ?assertEqual(ResultAtom, ResultRef).

atom_schema_parameter_test() ->
    %% Plain atom 'user_id' in parameter schema should behave like {type, user_id, 0}
    ParamAtom = #{name => <<"id">>, in => path, required => true, schema => user_id},
    ParamRef = #{name => <<"id">>, in => path, required => true, schema => {type, user_id, 0}},
    Endpoint1 = spectra_openapi:endpoint(get, <<"/users/{id}">>),
    EndpointAtom = spectra_openapi:with_parameter(Endpoint1, ?MODULE, ParamAtom),
    EndpointRef = spectra_openapi:with_parameter(Endpoint1, ?MODULE, ParamRef),
    Response = spectra_openapi:response(200, <<"OK">>),
    Metadata = #{title => <<"API">>, version => <<"1.0">>},
    {ok, ResultAtom} = spectra_openapi:endpoints_to_openapi(Metadata, [
        spectra_openapi:add_response(EndpointAtom, Response)
    ]),
    {ok, ResultRef} = spectra_openapi:endpoints_to_openapi(Metadata, [
        spectra_openapi:add_response(EndpointRef, Response)
    ]),
    ?assertEqual(ResultAtom, ResultRef).

documented_parameter_and_header_schema_omits_lifted_doc_test() ->
    Response =
        spectra_openapi:response_with_header(
            spectra_openapi:response(200, <<"OK">>),
            <<"X-Id">>,
            ?MODULE,
            #{schema => {type, documented_id, 0}}
        ),
    Endpoint =
        spectra_openapi:add_response(
            spectra_openapi:with_parameter(
                spectra_openapi:endpoint(get, <<"/items/{id}">>),
                ?MODULE,
                #{
                    name => <<"id">>,
                    in => path,
                    required => true,
                    schema => {type, documented_id, 0}
                }
            ),
            Response
        ),
    {ok, OpenAPISpec} =
        spectra_openapi:endpoints_to_openapi(
            #{title => <<"Test">>, version => <<"1.0.0">>},
            [Endpoint],
            [pre_encoded]
        ),
    #{
        <<"paths">> := #{
            <<"/items/{id}">> := #{
                <<"get">> := #{
                    <<"parameters">> := [Parameter],
                    <<"responses">> := #{<<"200">> := #{<<"headers">> := #{<<"X-Id">> := Header}}}
                }
            }
        }
    } = OpenAPISpec,
    Expected = #{
        <<"description">> => <<"A documented id">>,
        <<"deprecated">> => true,
        <<"schema">> => #{type => <<"integer">>}
    },
    ?assertEqual(
        {Expected, Expected},
        {maps:with([<<"description">>, <<"deprecated">>, <<"schema">>], Parameter), Header}
    ),
    assert_valid_openapi(OpenAPISpec).

parameter_order_preserved_test() ->
    Params = [
        #{name => <<"first">>, in => query, required => false, schema => user_id},
        #{name => <<"second">>, in => query, required => false, schema => user_id},
        #{name => <<"third">>, in => header, required => true, schema => user_id}
    ],
    Endpoint0 = spectra_openapi:endpoint(get, <<"/ordered">>),
    Endpoint1 = lists:foldl(
        fun(Param, Acc) -> spectra_openapi:with_parameter(Acc, ?MODULE, Param) end,
        Endpoint0,
        Params
    ),
    Endpoint = spectra_openapi:add_response(Endpoint1, spectra_openapi:response(200, <<"OK">>)),
    ?assertEqual(
        [<<"first">>, <<"second">>, <<"third">>],
        [Name || #{name := Name} <- maps:get(parameters, Endpoint)]
    ),
    {ok, OpenAPISpec} =
        spectra_openapi:endpoints_to_openapi(
            #{title => <<"Test">>, version => <<"1.0.0">>},
            [Endpoint],
            [pre_encoded]
        ),
    #{<<"paths">> := #{<<"/ordered">> := #{<<"get">> := #{<<"parameters">> := SpecParams}}}} =
        OpenAPISpec,
    ?assertEqual(
        [<<"first">>, <<"second">>, <<"third">>],
        [Name || #{<<"name">> := Name} <- SpecParams]
    ),
    assert_valid_openapi(OpenAPISpec).

list_of_remote_type_request_body_test() ->
    ListType = #sp_list{type = #sp_remote_type{mfargs = {?MODULE, item, []}, arity = 0}},
    Endpoint = spectra_openapi:add_response(
        spectra_openapi:with_request_body(
            spectra_openapi:endpoint(post, <<"/items">>), ?MODULE, ListType
        ),
        spectra_openapi:response(204, <<"No content">>)
    ),
    {ok, OpenAPISpec} =
        spectra_openapi:endpoints_to_openapi(
            #{title => <<"Test API">>, version => <<"1.0.0">>},
            [Endpoint],
            [pre_encoded]
        ),
    ?assertMatch(
        #{
            <<"paths">> := #{
                <<"/items">> := #{
                    <<"post">> := #{
                        <<"requestBody">> := #{
                            <<"content">> := #{
                                <<"application/json">> := #{
                                    <<"schema">> := #{
                                        type := <<"array">>,
                                        items := #{'$ref' := <<"#/components/schemas/Item0">>}
                                    }
                                }
                            }
                        }
                    }
                }
            },
            <<"components">> := #{
                <<"schemas">> := #{
                    <<"Item0">> := #{
                        type := <<"object">>,
                        properties := #{
                            <<"id">> := #{type := <<"integer">>},
                            <<"label">> := #{type := <<"string">>}
                        }
                    }
                }
            }
        },
        OpenAPISpec
    ),
    assert_valid_openapi(OpenAPISpec).

parameterized_remote_type_inlined_test() ->
    IntResult = #sp_remote_type{
        mfargs = {external_type, result_t, [#sp_simple_type{type = integer}]}, arity = 1
    },
    StrResult = #sp_remote_type{
        mfargs = {external_type, result_t, [#sp_simple_type{type = string}]}, arity = 1
    },
    ListIntResult = #sp_list{type = IntResult},
    Endpoint1 = spectra_openapi:add_response(
        spectra_openapi:with_request_body(
            spectra_openapi:endpoint(post, <<"/results">>), ?MODULE, IntResult
        ),
        spectra_openapi:response_with_body(
            spectra_openapi:response(200, <<"String result">>), ?MODULE, StrResult
        )
    ),
    Endpoint2 = spectra_openapi:add_response(
        spectra_openapi:endpoint(get, <<"/results">>),
        spectra_openapi:response_with_body(
            spectra_openapi:response(200, <<"List of int results">>), ?MODULE, ListIntResult
        )
    ),
    {ok, OpenAPISpec} =
        spectra_openapi:endpoints_to_openapi(
            #{title => <<"Parameterized API">>, version => <<"1.0.0">>},
            [Endpoint1, Endpoint2],
            [pre_encoded]
        ),
    ?assertMatch(
        #{
            <<"paths">> := #{
                <<"/results">> := #{
                    <<"post">> := #{
                        <<"requestBody">> := #{
                            <<"content">> := #{
                                <<"application/json">> := #{
                                    <<"schema">> := #{
                                        type := <<"object">>,
                                        properties := #{<<"value">> := #{type := <<"integer">>}}
                                    }
                                }
                            }
                        },
                        <<"responses">> := #{
                            <<"200">> := #{
                                <<"content">> := #{
                                    <<"application/json">> := #{
                                        <<"schema">> := #{
                                            type := <<"object">>,
                                            properties := #{<<"value">> := #{type := <<"string">>}}
                                        }
                                    }
                                }
                            }
                        }
                    },
                    <<"get">> := #{
                        <<"responses">> := #{
                            <<"200">> := #{
                                <<"content">> := #{
                                    <<"application/json">> := #{
                                        <<"schema">> := #{
                                            type := <<"array">>,
                                            items := #{
                                                type := <<"object">>,
                                                properties := #{
                                                    <<"value">> := #{type := <<"integer">>}
                                                }
                                            }
                                        }
                                    }
                                }
                            }
                        }
                    }
                }
            }
        },
        OpenAPISpec
    ),
    ?assertEqual(#{}, maps:get(<<"components">>, OpenAPISpec)),
    assert_valid_openapi(OpenAPISpec).

parameterized_remote_type_dict_codec_test() ->
    application:set_env(spectra, codecs, #{{dict, {type, dict, 2}} => spectra_dict_codec}),
    try
        DictType = #sp_remote_type{
            mfargs =
                {dict, dict, [#sp_simple_type{type = binary}, #sp_simple_type{type = integer}]},
            arity = 2
        },
        ListDictType = #sp_list{type = DictType},
        Endpoint1 = spectra_openapi:add_response(
            spectra_openapi:with_request_body(
                spectra_openapi:endpoint(post, <<"/dicts">>), ?MODULE, DictType
            ),
            spectra_openapi:response_with_body(
                spectra_openapi:response(200, <<"Dict">>), ?MODULE, DictType
            )
        ),
        Endpoint2 = spectra_openapi:add_response(
            spectra_openapi:endpoint(get, <<"/dicts">>),
            spectra_openapi:response_with_body(
                spectra_openapi:response(200, <<"List of dicts">>), ?MODULE, ListDictType
            )
        ),
        {ok, OpenAPISpec} =
            spectra_openapi:endpoints_to_openapi(
                #{title => <<"Dict API">>, version => <<"1.0.0">>},
                [Endpoint1, Endpoint2],
                [pre_encoded]
            ),
        ExpectedDictSchema = #{
            type => <<"object">>, additionalProperties => #{type => <<"integer">>}
        },
        ?assertMatch(
            #{
                <<"paths">> := #{
                    <<"/dicts">> := #{
                        <<"post">> := #{
                            <<"requestBody">> := #{
                                <<"content">> := #{
                                    <<"application/json">> := #{<<"schema">> := ExpectedDictSchema}
                                }
                            },
                            <<"responses">> := #{
                                <<"200">> := #{
                                    <<"content">> := #{
                                        <<"application/json">> := #{
                                            <<"schema">> := ExpectedDictSchema
                                        }
                                    }
                                }
                            }
                        },
                        <<"get">> := #{
                            <<"responses">> := #{
                                <<"200">> := #{
                                    <<"content">> := #{
                                        <<"application/json">> := #{
                                            <<"schema">> := #{
                                                type := <<"array">>,
                                                items := ExpectedDictSchema
                                            }
                                        }
                                    }
                                }
                            }
                        }
                    }
                }
            },
            OpenAPISpec
        ),
        ?assertEqual(#{}, maps:get(<<"components">>, OpenAPISpec)),
        assert_valid_openapi(OpenAPISpec)
    after
        application:unset_env(spectra, codecs)
    end.

atom_schema_response_header_test() ->
    RespAtom = spectra_openapi:response_with_header(
        spectra_openapi:response(200, <<"OK">>),
        <<"X-User-Id">>,
        ?MODULE,
        #{schema => user_id}
    ),
    RespRef = spectra_openapi:response_with_header(
        spectra_openapi:response(200, <<"OK">>),
        <<"X-User-Id">>,
        ?MODULE,
        #{schema => {type, user_id, 0}}
    ),
    EndpointAtom = spectra_openapi:add_response(
        spectra_openapi:endpoint(get, <<"/users">>), RespAtom
    ),
    EndpointRef = spectra_openapi:add_response(
        spectra_openapi:endpoint(get, <<"/users">>), RespRef
    ),
    Metadata = #{title => <<"API">>, version => <<"1.0">>},
    {ok, ResultAtom} = spectra_openapi:endpoints_to_openapi(Metadata, [EndpointAtom]),
    {ok, ResultRef} = spectra_openapi:endpoints_to_openapi(Metadata, [EndpointRef]),
    ?assertEqual(ResultAtom, ResultRef).

assert_valid_openapi(OpenAPISpec) ->
    case openapi_validator_helper:validate_openapi_3_1(OpenAPISpec) of
        ok -> ok;
        {skip, Reason} -> io:format("Skipping OpenAPI validation: ~ts~n", [Reason]);
        {error, {validation_failed, Output}} -> erlang:error({openapi_validation_failed, Output})
    end.
