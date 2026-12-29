-module(openapi_json_test).

-include_lib("eunit/include/eunit.hrl").

-include("../include/spectra_internal.hrl").

-compile(nowarn_unused_type).

%% Test records for OpenAPI JSON generation
-spectra(#{
    title => <<"User">>,
    description => <<"A registered user in the system">>,
    examples => [
        {user, 123, "John Doe", "john@example.com"}
    ]
}).
-record(user, {id :: integer(), name :: string(), email :: string()}).

-spectra(#{
    title => <<"Create User Request">>,
    description => <<"Payload for user creation endpoint">>
}).
-record(create_user_request, {name :: string(), email :: string()}).

-spectra(#{
    title => <<"Error Response">>,
    description => <<"Standard error response format">>
}).
-record(error_response, {message :: string(), code :: integer()}).

%% Type aliases
-type user() :: #user{}.
-type create_user_request() :: #create_user_request{}.
-type error_response() :: #error_response{}.

-spectra(#{description => <<"HMAC signature of the webhook payload">>}).
-type signature() :: string().

%% Test that OpenAPI spec generates JSON-serializable structures
openapi_json_serializable_test() ->
    %% Create a comprehensive API with multiple endpoints
    GetUsersResp = spectra_openapi:response(200, <<"List of users">>),
    GetUsersRespBody =
        spectra_openapi:response_with_body(GetUsersResp, ?MODULE, {record, user}),
    GetUsersEndpoint1 = spectra_openapi:endpoint(get, <<"/users">>),
    GetUsersEndpoint = spectra_openapi:add_response(GetUsersEndpoint1, GetUsersRespBody),

    CreateUserResp201 = spectra_openapi:response(201, <<"User created">>),
    CreateUserResp201Body =
        spectra_openapi:response_with_body(CreateUserResp201, ?MODULE, {record, user}),
    CreateUserResp400 = spectra_openapi:response(400, <<"Invalid input">>),
    CreateUserResp400Body =
        spectra_openapi:response_with_body(
            CreateUserResp400,
            ?MODULE,
            {record, error_response}
        ),
    CreateUserEndpoint1 = spectra_openapi:endpoint(post, <<"/users">>),
    CreateUserEndpoint2 =
        spectra_openapi:with_request_body(
            CreateUserEndpoint1,
            ?MODULE,
            {record, create_user_request}
        ),
    CreateUserEndpoint3 =
        spectra_openapi:add_response(CreateUserEndpoint2, CreateUserResp201Body),
    CreateUserEndpoint =
        spectra_openapi:add_response(CreateUserEndpoint3, CreateUserResp400Body),

    GetUserResp200 = spectra_openapi:response(200, <<"User details">>),
    GetUserResp200Body =
        spectra_openapi:response_with_body(GetUserResp200, ?MODULE, {record, user}),
    GetUserResp404 = spectra_openapi:response(404, <<"User not found">>),
    GetUserResp404Body =
        spectra_openapi:response_with_body(GetUserResp404, ?MODULE, {record, error_response}),
    GetUserEndpoint1 = spectra_openapi:endpoint(get, <<"/users/{id}">>),
    GetUserEndpoint2 =
        spectra_openapi:with_parameter(
            GetUserEndpoint1,
            ?MODULE,
            #{
                name => <<"id">>,
                in => path,
                required => true,
                schema => #sp_simple_type{type = integer}
            }
        ),
    GetUserEndpoint3 = spectra_openapi:add_response(GetUserEndpoint2, GetUserResp200Body),
    GetUserEndpoint = spectra_openapi:add_response(GetUserEndpoint3, GetUserResp404Body),

    Endpoints = [GetUsersEndpoint, CreateUserEndpoint, GetUserEndpoint],

    {ok, OpenAPISpec} =
        spectra_openapi:endpoints_to_openapi(
            #{
                title => <<"API Documentation">>,
                version => <<"1.0.0">>
            },
            Endpoints,
            [pre_encoded]
        ),

    %% Validate that all values are JSON-serializable (no atoms except as map keys)
    validate_json_serializable(OpenAPISpec),

    %% Validate core OpenAPI structure
    ?assertMatch(
        #{
            <<"openapi">> := <<"3.1.0">>,
            <<"info">> := #{<<"title">> := <<"API Documentation">>, <<"version">> := <<"1.0.0">>},
            <<"paths">> := #{<<"/users">> := _, <<"/users/{id}">> := _},
            <<"components">> :=
                #{
                    <<"schemas">> :=
                        #{
                            <<"User">> := _,
                            <<"CreateUserRequest">> := _,
                            <<"ErrorResponse">> := _
                        }
                }
        },
        OpenAPISpec
    ),

    %% Extract paths for detailed validation
    #{<<"paths">> := #{<<"/users">> := UsersPath, <<"/users/{id}">> := UsersByIdPath}} =
        OpenAPISpec,

    %% Validate /users GET endpoint
    ?assertMatch(
        #{
            <<"get">> :=
                #{
                    <<"responses">> :=
                        #{
                            <<"200">> :=
                                #{
                                    <<"description">> := <<"List of users">>,
                                    <<"content">> :=
                                        #{
                                            <<"application/json">> :=
                                                #{
                                                    <<"schema">> :=
                                                        #{
                                                            '$ref' :=
                                                                <<"#/components/schemas/User">>
                                                        }
                                                }
                                        }
                                }
                        }
                }
        },
        UsersPath
    ),

    %% Validate /users POST endpoint
    #{<<"post">> := #{<<"requestBody">> := PostRequestBody, <<"responses">> := PostResponses}} =
        UsersPath,
    ?assertMatch(
        #{
            <<"required">> := true,
            <<"content">> :=
                #{
                    <<"application/json">> :=
                        #{
                            <<"schema">> :=
                                #{'$ref' := <<"#/components/schemas/CreateUserRequest">>}
                        }
                }
        },
        PostRequestBody
    ),

    #{<<"201">> := Post201Response, <<"400">> := Post400Response} = PostResponses,
    ?assertMatch(
        #{
            <<"description">> := <<"User created">>,
            <<"content">> :=
                #{
                    <<"application/json">> :=
                        #{<<"schema">> := #{'$ref' := <<"#/components/schemas/User">>}}
                }
        },
        Post201Response
    ),
    ?assertMatch(
        #{
            <<"description">> := <<"Invalid input">>,
            <<"content">> :=
                #{
                    <<"application/json">> :=
                        #{<<"schema">> := #{'$ref' := <<"#/components/schemas/ErrorResponse">>}}
                }
        },
        Post400Response
    ),

    %% Validate /users/{id} GET endpoint
    #{<<"get">> := #{<<"parameters">> := GetByIdParameters, <<"responses">> := GetByIdResponses}} =
        UsersByIdPath,
    ?assertMatch(
        [
            #{
                <<"name">> := <<"id">>,
                <<"in">> := <<"path">>,
                <<"required">> := true,
                <<"schema">> := #{type := <<"integer">>}
            }
        ],
        GetByIdParameters
    ),

    #{<<"200">> := GetById200Response, <<"404">> := GetById404Response} = GetByIdResponses,
    ?assertMatch(
        #{
            <<"description">> := <<"User details">>,
            <<"content">> :=
                #{
                    <<"application/json">> :=
                        #{<<"schema">> := #{'$ref' := <<"#/components/schemas/User">>}}
                }
        },
        GetById200Response
    ),
    ?assertMatch(
        #{
            <<"description">> := <<"User not found">>,
            <<"content">> :=
                #{
                    <<"application/json">> :=
                        #{<<"schema">> := #{'$ref' := <<"#/components/schemas/ErrorResponse">>}}
                }
        },
        GetById404Response
    ),

    ?assertMatch(
        #{
            <<"components">> := #{
                <<"schemas">> := #{
                    <<"User">> := #{
                        title := <<"User">>,
                        description := <<"A registered user in the system">>,
                        examples := [_ | _],
                        type := <<"object">>,
                        properties := _,
                        required := _
                    },
                    <<"CreateUserRequest">> := #{
                        title := <<"Create User Request">>,
                        description := <<"Payload for user creation endpoint">>,
                        type := <<"object">>,
                        properties := _,
                        required := _
                    },
                    <<"ErrorResponse">> := #{
                        title := <<"Error Response">>,
                        description := <<"Standard error response format">>,
                        type := <<"object">>,
                        properties := _,
                        required := _
                    }
                }
            }
        },
        OpenAPISpec
    ).

%% Test individual schema structure is JSON-compatible
schema_json_structure_test() ->
    %% Generate schema for user record
    UserSchema = spectra:schema(json_schema, ?MODULE, {record, user}, [pre_encoded]),

    %% Validate JSON-compatible structure
    validate_json_serializable(UserSchema),

    %% Validate schema structure
    ?assertMatch(
        #{
            type := <<"object">>,
            properties :=
                #{
                    <<"id">> := #{type := <<"integer">>},
                    <<"name">> := #{type := <<"string">>},
                    <<"email">> := #{type := <<"string">>}
                }
        },
        UserSchema
    ).

%% Test OpenAPI spec contains all required fields for a valid spec
openapi_spec_completeness_test() ->
    %% Create a simple but complete spec
    Response = spectra_openapi:response(200, <<"Health check">>),
    ResponseWithBody =
        spectra_openapi:response_with_body(Response, ?MODULE, {record, user}),
    Endpoint1 = spectra_openapi:endpoint(get, <<"/health">>),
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

    %% Validate required OpenAPI 3.1 fields and structure
    #{<<"paths">> := Paths} = OpenAPISpec,
    ?assertMatch(
        #{
            <<"openapi">> := _,
            <<"info">> := #{<<"title">> := _, <<"version">> := _},
            <<"paths">> := _,
            <<"components">> := #{<<"schemas">> := _}
        },
        OpenAPISpec
    ),
    ?assert(is_map(Paths)),
    ?assert(map_size(Paths) > 0).

%% Test that security schemes from metadata land under components.securitySchemes.
%% The scheme value is passed through as a JSON value, so assert against the
%% actually-serialized JSON where keys are encoded to strings.
security_schemes_in_components_test() ->
    Endpoint =
        spectra_openapi:add_response(
            spectra_openapi:endpoint(get, <<"/health">>),
            spectra_openapi:response(200, <<"OK">>)
        ),
    SecuritySchemes =
        #{
            <<"api_key">> =>
                #{
                    type => <<"apiKey">>,
                    in => <<"header">>,
                    name => <<"x-api-key">>,
                    description => <<"API key">>
                }
        },
    {ok, OpenAPISpec} =
        spectra_openapi:endpoints_to_openapi(
            #{
                title => <<"API">>,
                version => <<"1.0.0">>,
                security_schemes => SecuritySchemes
            },
            [Endpoint],
            [pre_encoded]
        ),
    Decoded = json:decode(iolist_to_binary(json:encode(OpenAPISpec))),
    ?assertMatch(
        #{
            <<"components">> :=
                #{
                    <<"securitySchemes">> :=
                        #{
                            <<"api_key">> :=
                                #{
                                    <<"type">> := <<"apiKey">>,
                                    <<"in">> := <<"header">>,
                                    <<"name">> := <<"x-api-key">>,
                                    <<"description">> := <<"API key">>
                                }
                        }
                }
        },
        Decoded
    ).

%% Test that a global security requirement is emitted at the top level.
security_requirement_at_top_level_test() ->
    Endpoint =
        spectra_openapi:add_response(
            spectra_openapi:endpoint(get, <<"/health">>),
            spectra_openapi:response(200, <<"OK">>)
        ),
    {ok, OpenAPISpec} =
        spectra_openapi:endpoints_to_openapi(
            #{
                title => <<"API">>,
                version => <<"1.0.0">>,
                security_schemes =>
                    #{
                        <<"api_key">> =>
                            #{type => <<"apiKey">>, in => <<"header">>, name => <<"x-api-key">>}
                    },
                security => [#{<<"api_key">> => []}]
            },
            [Endpoint],
            [pre_encoded]
        ),
    ?assertMatch(#{<<"security">> := [#{<<"api_key">> := []}]}, OpenAPISpec).

%% Test that security keys are absent when no security metadata is provided.
no_security_without_metadata_test() ->
    Endpoint =
        spectra_openapi:add_response(
            spectra_openapi:endpoint(get, <<"/health">>),
            spectra_openapi:response(200, <<"OK">>)
        ),
    {ok, OpenAPISpec} =
        spectra_openapi:endpoints_to_openapi(
            #{title => <<"API">>, version => <<"1.0.0">>},
            [Endpoint],
            [pre_encoded]
        ),
    ?assertNot(maps:is_key(<<"security">>, OpenAPISpec)),
    Components = maps:get(<<"components">>, OpenAPISpec, #{}),
    ?assertNot(maps:is_key(<<"securitySchemes">>, Components)).

%% Test that complex nested structures are properly formed
complex_nested_structure_test() ->
    %% Test endpoint with all possible features
    Response201 = spectra_openapi:response(201, <<"Success">>),
    Response201WithBody =
        spectra_openapi:response_with_body(Response201, ?MODULE, {record, user}),
    Response400 = spectra_openapi:response(400, <<"Error">>),
    Response400WithBody =
        spectra_openapi:response_with_body(Response400, ?MODULE, {record, error_response}),

    Endpoint1 = spectra_openapi:endpoint(post, <<"/complex">>),
    Endpoint2 =
        spectra_openapi:with_request_body(Endpoint1, ?MODULE, {record, create_user_request}),
    Endpoint3 = spectra_openapi:add_response(Endpoint2, Response201WithBody),
    Endpoint4 = spectra_openapi:add_response(Endpoint3, Response400WithBody),
    Endpoint =
        spectra_openapi:with_parameter(
            Endpoint4,
            ?MODULE,
            #{
                name => <<"debug">>,
                in => query,
                required => false,
                schema => #sp_simple_type{type = boolean}
            }
        ),

    {ok, OpenAPISpec} =
        spectra_openapi:endpoints_to_openapi(
            #{
                title => <<"API Documentation">>,
                version => <<"1.0.0">>
            },
            [Endpoint],
            [pre_encoded]
        ),

    %% Validate the complete structure is JSON-serializable
    validate_json_serializable(OpenAPISpec),

    %% Deep validate the nested structure
    ?assertMatch(
        #{
            <<"paths">> :=
                #{
                    <<"/complex">> :=
                        #{
                            <<"post">> :=
                                #{
                                    <<"requestBody">> := #{<<"required">> := true},
                                    <<"responses">> := #{<<"201">> := _, <<"400">> := _},
                                    <<"parameters">> := [
                                        #{<<"name">> := <<"debug">>, <<"in">> := <<"query">>}
                                    ]
                                }
                        }
                }
        },
        OpenAPISpec
    ).

%% Test final JSON output generation - writes actual OpenAPI JSON to file
final_json_output_test() ->
    %% Create a realistic API specification
    GetUsersResp = spectra_openapi:response(200, <<"List of users">>),
    GetUsersRespBody =
        spectra_openapi:response_with_body(GetUsersResp, ?MODULE, {record, user}),
    GetUsersEndpoint1 = spectra_openapi:endpoint(get, <<"/users">>),
    GetUsersEndpoint = spectra_openapi:add_response(GetUsersEndpoint1, GetUsersRespBody),

    CreateUserResp201 = spectra_openapi:response(201, <<"User created">>),
    CreateUserResp201Body =
        spectra_openapi:response_with_body(CreateUserResp201, ?MODULE, {record, user}),
    CreateUserResp400 = spectra_openapi:response(400, <<"Invalid input">>),
    CreateUserResp400Body =
        spectra_openapi:response_with_body(
            CreateUserResp400,
            ?MODULE,
            {record, error_response}
        ),
    CreateUserEndpoint1 = spectra_openapi:endpoint(post, <<"/users">>),
    CreateUserEndpoint2 =
        spectra_openapi:with_request_body(
            CreateUserEndpoint1,
            ?MODULE,
            {record, create_user_request}
        ),
    CreateUserEndpoint3 =
        spectra_openapi:add_response(CreateUserEndpoint2, CreateUserResp201Body),
    CreateUserEndpoint =
        spectra_openapi:add_response(CreateUserEndpoint3, CreateUserResp400Body),

    GetUserResp200 = spectra_openapi:response(200, <<"User details">>),
    GetUserResp200Body =
        spectra_openapi:response_with_body(GetUserResp200, ?MODULE, {record, user}),
    GetUserResp404 = spectra_openapi:response(404, <<"User not found">>),
    GetUserResp404Body =
        spectra_openapi:response_with_body(GetUserResp404, ?MODULE, {record, error_response}),
    GetUserByIdEndpoint1 = spectra_openapi:endpoint(get, <<"/users/{id}">>),
    GetUserByIdEndpoint2 =
        spectra_openapi:with_parameter(
            GetUserByIdEndpoint1,
            ?MODULE,
            #{
                name => <<"id">>,
                in => path,
                required => true,
                schema => #sp_simple_type{type = integer}
            }
        ),
    GetUserByIdEndpoint3 =
        spectra_openapi:add_response(GetUserByIdEndpoint2, GetUserResp200Body),
    GetUserByIdEndpoint =
        spectra_openapi:add_response(GetUserByIdEndpoint3, GetUserResp404Body),

    Endpoints = [GetUsersEndpoint, CreateUserEndpoint, GetUserByIdEndpoint],

    {ok, OpenAPISpec} =
        spectra_openapi:endpoints_to_openapi(
            #{
                title => <<"API Documentation">>,
                version => <<"1.0.0">>
            },
            Endpoints,
            [pre_encoded]
        ),

    %% Convert to actual JSON using json.erl
    JsonIoList = json:encode(OpenAPISpec),
    JsonString = iolist_to_binary(JsonIoList),

    %% Write JSON to file for external validation
    FileName = "generated_openapi.json",
    file:write_file(FileName, JsonString),

    %% Basic validation that the spec looks correct
    ?assertMatch(
        #{
            <<"openapi">> := <<"3.1.0">>,
            <<"paths">> := _,
            <<"components">> := _
        },
        OpenAPISpec
    ).

%% Test JSON encoding with various schema types
json_encoding_test() ->
    %% Test individual schema JSON encoding
    UserSchema = spectra:schema(json_schema, ?MODULE, {record, user}, [pre_encoded]),

    %% Validate that the schema can be encoded to JSON (this validates JSON compatibility)
    validate_json_serializable(UserSchema),

    %% Validate the original schema structure
    ?assertMatch(
        #{
            type := <<"object">>,
            properties :=
                #{
                    <<"id">> := #{type := <<"integer">>},
                    <<"name">> := #{type := <<"string">>},
                    <<"email">> := #{type := <<"string">>}
                }
        },
        UserSchema
    ).

%% Helper function to validate that a structure is JSON-serializable
%% (no atoms as values, only as map keys)
validate_json_serializable(Value) ->
    json:encode(Value).

%% Test Python-based OpenAPI validation
python_openapi_validation_test() ->
    %% Check if uv is available first
    case os:find_executable("uv") of
        false ->
            %% uv not found, skip test
            ok;
        _UvPath ->
            %% uv is available, run the validation test
            run_python_openapi_validation()
    end.

run_python_openapi_validation() ->
    %% Generate a complete OpenAPI specification first
    GetUsersResp = spectra_openapi:response(200, <<"List of users">>),
    GetUsersRespBody =
        spectra_openapi:response_with_body(GetUsersResp, ?MODULE, {record, user}),
    GetUsersEndpoint1 = spectra_openapi:endpoint(get, <<"/users">>),
    GetUsersEndpoint = spectra_openapi:add_response(GetUsersEndpoint1, GetUsersRespBody),

    CreateUserResp201 = spectra_openapi:response(201, <<"User created">>),
    CreateUserResp201Body =
        spectra_openapi:response_with_body(CreateUserResp201, ?MODULE, {record, user}),
    CreateUserResp400 = spectra_openapi:response(400, <<"Invalid input">>),
    CreateUserResp400Body =
        spectra_openapi:response_with_body(
            CreateUserResp400,
            ?MODULE,
            {record, error_response}
        ),
    CreateUserEndpoint1 = spectra_openapi:endpoint(post, <<"/users">>),
    CreateUserEndpoint2 =
        spectra_openapi:with_request_body(
            CreateUserEndpoint1,
            ?MODULE,
            {record, create_user_request}
        ),
    CreateUserEndpoint3 =
        spectra_openapi:add_response(CreateUserEndpoint2, CreateUserResp201Body),
    CreateUserEndpoint =
        spectra_openapi:add_response(CreateUserEndpoint3, CreateUserResp400Body),

    GetUserResp200 = spectra_openapi:response(200, <<"User details">>),
    GetUserResp200Body =
        spectra_openapi:response_with_body(GetUserResp200, ?MODULE, {record, user}),
    GetUserResp404 = spectra_openapi:response(404, <<"User not found">>),
    GetUserResp404Body =
        spectra_openapi:response_with_body(GetUserResp404, ?MODULE, {record, error_response}),
    GetUserByIdEndpoint1 = spectra_openapi:endpoint(get, <<"/users/{id}">>),
    GetUserByIdEndpoint2 =
        spectra_openapi:with_parameter(
            GetUserByIdEndpoint1,
            ?MODULE,
            #{
                name => <<"id">>,
                in => path,
                required => true,
                schema => #sp_simple_type{type = integer}
            }
        ),
    GetUserByIdEndpoint3 =
        spectra_openapi:add_response(GetUserByIdEndpoint2, GetUserResp200Body),
    GetUserByIdEndpoint =
        spectra_openapi:add_response(GetUserByIdEndpoint3, GetUserResp404Body),

    Endpoints = [GetUsersEndpoint, CreateUserEndpoint, GetUserByIdEndpoint],
    {ok, OpenAPISpec} =
        spectra_openapi:endpoints_to_openapi(
            #{
                title => <<"API Documentation">>,
                version => <<"1.0.0">>
            },
            Endpoints,
            [pre_encoded]
        ),

    case openapi_validator_helper:validate_openapi_3_1(OpenAPISpec) of
        ok ->
            ok;
        {skip, Reason} ->
            {skip, Reason};
        {error, {validation_failed, Output}} ->
            ?assert(false, io_lib:format("Python OpenAPI validation failed: ~s", [Output]))
    end.

%% Test that custom content types appear in generated OpenAPI JSON for responses
custom_response_content_type_json_test() ->
    %% Create endpoint with custom response content type
    Response1 = spectra_openapi:response(200, <<"List of users">>),
    Response2 =
        spectra_openapi:response_with_body(
            Response1,
            ?MODULE,
            {record, user},
            <<"application/xml">>
        ),
    Endpoint1 = spectra_openapi:endpoint(get, <<"/users">>),
    Endpoint = spectra_openapi:add_response(Endpoint1, Response2),

    {ok, OpenAPISpec} =
        spectra_openapi:endpoints_to_openapi(
            #{
                title => <<"API Documentation">>,
                version => <<"1.0.0">>
            },
            [Endpoint],
            [pre_encoded]
        ),

    %% Validate that the generated spec uses the custom content type
    #{
        <<"paths">> :=
            #{
                <<"/users">> := #{
                    <<"get">> := #{<<"responses">> := #{<<"200">> := #{<<"content">> := Content}}}
                }
            }
    } =
        OpenAPISpec,

    %% Check that the response has application/xml content type
    ?assertMatch(#{<<"application/xml">> := #{<<"schema">> := _}}, Content),

    %% Ensure it does NOT have application/json
    ?assertNot(maps:is_key(<<"application/json">>, Content)).

%% Test that custom content types appear in generated OpenAPI JSON for request bodies
custom_request_body_content_type_json_test() ->
    %% Create endpoint with custom request body content type
    Response = spectra_openapi:response(201, <<"User created">>),
    ResponseWithBody =
        spectra_openapi:response_with_body(Response, ?MODULE, {record, user}),
    Endpoint1 = spectra_openapi:endpoint(post, <<"/users">>),
    Endpoint2 =
        spectra_openapi:with_request_body(
            Endpoint1,
            ?MODULE,
            {record, create_user_request},
            <<"application/xml">>
        ),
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

    %% Validate that the generated spec uses the custom content type
    #{<<"paths">> := #{<<"/users">> := #{<<"post">> := #{<<"requestBody">> := RequestBody}}}} =
        OpenAPISpec,

    %% Check that the request body has application/xml content type
    ?assertMatch(#{<<"content">> := #{<<"application/xml">> := #{<<"schema">> := _}}}, RequestBody),

    %% Ensure it does NOT have application/json for request body
    #{<<"content">> := Content} = RequestBody,
    ?assertNot(maps:is_key(<<"application/json">>, Content)).

%% Test that default content type (application/json) is used when not specified
default_content_type_json_test() ->
    %% Create endpoint without specifying content type
    Response1 = spectra_openapi:response(201, <<"User created">>),
    Response2 = spectra_openapi:response_with_body(Response1, ?MODULE, {record, user}),
    Endpoint1 = spectra_openapi:endpoint(post, <<"/users">>),
    Endpoint2 =
        spectra_openapi:with_request_body(Endpoint1, ?MODULE, {record, create_user_request}),
    Endpoint = spectra_openapi:add_response(Endpoint2, Response2),

    {ok, OpenAPISpec} =
        spectra_openapi:endpoints_to_openapi(
            #{
                title => <<"API Documentation">>,
                version => <<"1.0.0">>
            },
            [Endpoint],
            [pre_encoded]
        ),

    %% Validate that the generated spec defaults to application/json
    #{
        <<"paths">> :=
            #{
                <<"/users">> :=
                    #{
                        <<"post">> :=
                            #{
                                <<"requestBody">> := RequestBody,
                                <<"responses">> := #{<<"201">> := ResponseInSpec}
                            }
                    }
            }
    } =
        OpenAPISpec,

    %% Check that default content type is application/json
    ?assertMatch(
        #{<<"content">> := #{<<"application/json">> := #{<<"schema">> := _}}}, RequestBody
    ),
    ?assertMatch(
        #{<<"content">> := #{<<"application/json">> := #{<<"schema">> := _}}}, ResponseInSpec
    ).

%% Test mixed content types - different content types for request and response
mixed_content_types_json_test() ->
    %% Create endpoint with different content types for request and response
    Response201_1 = spectra_openapi:response(201, <<"User created">>),
    Response201 =
        spectra_openapi:response_with_body(
            Response201_1,
            ?MODULE,
            {record, user},
            <<"text/plain">>
        ),
    Response400_1 = spectra_openapi:response(400, <<"Invalid input">>),
    Response400 =
        spectra_openapi:response_with_body(
            Response400_1,
            ?MODULE,
            {record, error_response},
            <<"application/json">>
        ),
    Endpoint1 = spectra_openapi:endpoint(post, <<"/users">>),
    Endpoint2 =
        spectra_openapi:with_request_body(
            Endpoint1,
            ?MODULE,
            {record, create_user_request},
            <<"application/xml">>
        ),
    Endpoint3 = spectra_openapi:add_response(Endpoint2, Response201),
    Endpoint = spectra_openapi:add_response(Endpoint3, Response400),

    {ok, OpenAPISpec} =
        spectra_openapi:endpoints_to_openapi(
            #{
                title => <<"API Documentation">>,
                version => <<"1.0.0">>
            },
            [Endpoint],
            [pre_encoded]
        ),

    %% Validate that each part has its specified content type
    #{
        <<"paths">> :=
            #{
                <<"/users">> :=
                    #{
                        <<"post">> :=
                            #{
                                <<"requestBody">> := #{<<"content">> := ReqContent},
                                <<"responses">> :=
                                    #{
                                        <<"201">> := #{<<"content">> := Resp201Content},
                                        <<"400">> := Response400InSpec
                                    }
                            }
                    }
            }
    } =
        OpenAPISpec,

    %% Check that each part has the correct content type
    ?assertMatch(#{<<"application/xml">> := #{<<"schema">> := _}}, ReqContent),
    ?assertMatch(#{<<"text/plain">> := #{<<"schema">> := _}}, Resp201Content),
    ?assertMatch(
        #{<<"content">> := #{<<"application/json">> := #{<<"schema">> := _}}},
        Response400InSpec
    ),

    %% Ensure they don't have other content types
    ?assertNot(maps:is_key(<<"application/json">>, ReqContent)),
    ?assertNot(maps:is_key(<<"application/json">>, Resp201Content)),
    ?assertNot(maps:is_key(<<"application/xml">>, Resp201Content)).

%% Test that response headers appear in generated OpenAPI JSON
response_headers_in_json_test() ->
    %% Create response with headers
    Response1 = spectra_openapi:response(200, <<"List of users">>),
    Response2 = spectra_openapi:response_with_body(Response1, ?MODULE, {record, user}),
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

    {ok, OpenAPISpec} =
        spectra_openapi:endpoints_to_openapi(
            #{
                title => <<"API Documentation">>,
                version => <<"1.0.0">>
            },
            [Endpoint],
            [pre_encoded]
        ),

    %% Validate that headers appear in the generated spec
    ?assertMatch(
        #{
            <<"paths">> :=
                #{
                    <<"/users">> :=
                        #{
                            <<"get">> :=
                                #{
                                    <<"responses">> :=
                                        #{
                                            <<"200">> :=
                                                #{
                                                    <<"headers">> :=
                                                        #{
                                                            <<"X-Rate-Limit">> :=
                                                                #{
                                                                    <<"schema">> := #{
                                                                        type := <<"integer">>
                                                                    },
                                                                    <<"required">> := false
                                                                },
                                                            <<"X-Request-ID">> :=
                                                                #{
                                                                    <<"schema">> := #{
                                                                        type := <<"string">>
                                                                    },
                                                                    <<"required">> := true
                                                                }
                                                        }
                                                }
                                        }
                                }
                        }
                }
        },
        OpenAPISpec
    ).

%% Test response without headers doesn't have headers field
response_without_headers_test() ->
    %% Create response without headers
    Response1 = spectra_openapi:response(200, <<"List of users">>),
    Response2 = spectra_openapi:response_with_body(Response1, ?MODULE, {record, user}),
    Endpoint1 = spectra_openapi:endpoint(get, <<"/users">>),
    Endpoint = spectra_openapi:add_response(Endpoint1, Response2),

    {ok, OpenAPISpec} =
        spectra_openapi:endpoints_to_openapi(
            #{
                title => <<"API Documentation">>,
                version => <<"1.0.0">>
            },
            [Endpoint],
            [pre_encoded]
        ),

    %% Validate that headers field is not present
    #{
        <<"paths">> := #{
            <<"/users">> := #{<<"get">> := #{<<"responses">> := #{<<"200">> := ResponseInSpec}}}
        }
    } =
        OpenAPISpec,

    %% Should not have headers field
    ?assertNot(maps:is_key(<<"headers">>, ResponseInSpec)).

%% Test headers on different response status codes
headers_on_different_responses_test() ->
    %% Create responses with headers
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
    Endpoint2 =
        spectra_openapi:with_request_body(Endpoint1, ?MODULE, {record, create_user_request}),
    Endpoint3 = spectra_openapi:add_response(Endpoint2, Response201),
    Endpoint = spectra_openapi:add_response(Endpoint3, Response429),

    {ok, OpenAPISpec} =
        spectra_openapi:endpoints_to_openapi(
            #{
                title => <<"API Documentation">>,
                version => <<"1.0.0">>
            },
            [Endpoint],
            [pre_encoded]
        ),

    %% Validate that headers appear on correct responses
    ?assertMatch(
        #{
            <<"paths">> :=
                #{
                    <<"/users">> :=
                        #{
                            <<"post">> :=
                                #{
                                    <<"responses">> :=
                                        #{
                                            <<"201">> :=
                                                #{
                                                    <<"headers">> :=
                                                        #{
                                                            <<"Location">> :=
                                                                #{
                                                                    <<"schema">> := #{
                                                                        type := <<"string">>
                                                                    }
                                                                }
                                                        }
                                                },
                                            <<"429">> :=
                                                #{
                                                    <<"headers">> :=
                                                        #{
                                                            <<"Retry-After">> :=
                                                                #{
                                                                    <<"schema">> :=
                                                                        #{
                                                                            type :=
                                                                                <<"integer">>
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
    ).

%% Test response builder pattern generates correct OpenAPI JSON
response_builder_json_generation_test() ->
    %% Build response
    Response1 = spectra_openapi:response(200, <<"Success">>),
    Response2 = spectra_openapi:response_with_body(Response1, ?MODULE, {record, user}),
    Response =
        spectra_openapi:response_with_header(
            Response2,
            <<"X-Rate-Limit">>,
            ?MODULE,
            #{
                schema => #sp_simple_type{type = integer},
                required => false
            }
        ),

    %% Create endpoint with builder pattern response
    Endpoint1 = spectra_openapi:endpoint(get, <<"/users">>),
    Endpoint = spectra_openapi:add_response(Endpoint1, Response),

    {ok, OpenAPISpec} =
        spectra_openapi:endpoints_to_openapi(
            #{
                title => <<"API Documentation">>,
                version => <<"1.0.0">>
            },
            [Endpoint],
            [pre_encoded]
        ),

    %% Validate the generated JSON structure
    ?assertMatch(
        #{
            <<"paths">> :=
                #{
                    <<"/users">> :=
                        #{
                            <<"get">> :=
                                #{
                                    <<"responses">> :=
                                        #{
                                            <<"200">> :=
                                                #{
                                                    <<"description">> := <<"Success">>,
                                                    <<"content">> := #{<<"application/json">> := _},
                                                    <<"headers">> :=
                                                        #{
                                                            <<"X-Rate-Limit">> :=
                                                                #{
                                                                    <<"schema">> := #{
                                                                        type := <<"integer">>
                                                                    },
                                                                    <<"required">> := false
                                                                }
                                                        }
                                                }
                                        }
                                }
                        }
                }
        },
        OpenAPISpec
    ).

%% Test response builder with custom content type in JSON
response_builder_custom_content_type_json_test() ->
    %% Build response with custom content type
    Response1 = spectra_openapi:response(200, <<"XML Response">>),
    Response =
        spectra_openapi:response_with_body(
            Response1,
            ?MODULE,
            {record, user},
            <<"application/xml">>
        ),

    %% Create endpoint
    Endpoint1 = spectra_openapi:endpoint(get, <<"/users">>),
    Endpoint = spectra_openapi:add_response(Endpoint1, Response),

    {ok, OpenAPISpec} =
        spectra_openapi:endpoints_to_openapi(
            #{title => <<"API">>, version => <<"1.0.0">>},
            [Endpoint],
            [pre_encoded]
        ),

    %% Verify custom content type in JSON
    #{
        <<"paths">> :=
            #{
                <<"/users">> := #{
                    <<"get">> := #{<<"responses">> := #{<<"200">> := #{<<"content">> := Content}}}
                }
            }
    } =
        OpenAPISpec,
    ?assertMatch(#{<<"application/xml">> := _}, Content),
    ?assertNot(maps:is_key(<<"application/json">>, Content)).

%% Test complete endpoint with response builder
response_builder_complete_endpoint_test() ->
    %% Build multiple responses
    Success = spectra_openapi:response(200, <<"Success">>),
    Success2 = spectra_openapi:response_with_body(Success, ?MODULE, {record, user}),

    Created = spectra_openapi:response(201, <<"Created">>),
    Created2 = spectra_openapi:response_with_body(Created, ?MODULE, {record, user}),
    Created3 =
        spectra_openapi:response_with_header(
            Created2,
            <<"Location">>,
            ?MODULE,
            #{schema => #sp_simple_type{type = string}}
        ),

    Error = spectra_openapi:response(400, <<"Bad Request">>),
    Error2 = spectra_openapi:response_with_body(Error, ?MODULE, {record, error_response}),

    %% Build endpoint
    Endpoint1 = spectra_openapi:endpoint(post, <<"/users">>),
    Endpoint2 =
        spectra_openapi:with_request_body(Endpoint1, ?MODULE, {record, create_user_request}),
    Endpoint3 = spectra_openapi:add_response(Endpoint2, Success2),
    Endpoint4 = spectra_openapi:add_response(Endpoint3, Created3),
    Endpoint = spectra_openapi:add_response(Endpoint4, Error2),

    %% Generate and validate
    {ok, OpenAPISpec} =
        spectra_openapi:endpoints_to_openapi(
            #{title => <<"API">>, version => <<"1.0.0">>},
            [Endpoint],
            [pre_encoded]
        ),

    #{<<"paths">> := #{<<"/users">> := #{<<"post">> := Operation}}} = OpenAPISpec,

    %% Verify request body
    ?assertMatch(
        #{<<"requestBody">> := #{<<"content">> := #{<<"application/json">> := _}}}, Operation
    ),

    %% Verify all responses
    ?assertMatch(
        #{
            <<"responses">> :=
                #{
                    <<"200">> := _,
                    <<"201">> := #{<<"headers">> := #{<<"Location">> := _}},
                    <<"400">> := _
                }
        },
        Operation
    ).

%% Test that validates generated OpenAPI specs are valid OpenAPI 3.1
openapi_3_1_validation_test() ->
    %% Create a comprehensive API with multiple endpoints to test various features
    GetUsersResp = spectra_openapi:response(200, <<"List of users">>),
    GetUsersRespBody =
        spectra_openapi:response_with_body(GetUsersResp, ?MODULE, {record, user}),
    GetUsersEndpoint1 = spectra_openapi:endpoint(get, <<"/users">>),
    GetUsersEndpoint = spectra_openapi:add_response(GetUsersEndpoint1, GetUsersRespBody),

    CreateUserResp201 = spectra_openapi:response(201, <<"User created">>),
    CreateUserResp201Body =
        spectra_openapi:response_with_body(CreateUserResp201, ?MODULE, {record, user}),
    CreateUserResp400 = spectra_openapi:response(400, <<"Invalid input">>),
    CreateUserResp400Body =
        spectra_openapi:response_with_body(
            CreateUserResp400,
            ?MODULE,
            {record, error_response}
        ),
    CreateUserEndpoint1 = spectra_openapi:endpoint(post, <<"/users">>),
    CreateUserEndpoint2 =
        spectra_openapi:with_request_body(
            CreateUserEndpoint1,
            ?MODULE,
            {record, create_user_request}
        ),
    CreateUserEndpoint3 =
        spectra_openapi:add_response(CreateUserEndpoint2, CreateUserResp201Body),
    CreateUserEndpoint =
        spectra_openapi:add_response(CreateUserEndpoint3, CreateUserResp400Body),

    GetUserResp200 = spectra_openapi:response(200, <<"User details">>),
    GetUserRespBody = spectra_openapi:response_with_body(GetUserResp200, ?MODULE, {record, user}),
    GetUserResp404 = spectra_openapi:response(404, <<"User not found">>),
    GetUserResp404Body =
        spectra_openapi:response_with_body(GetUserResp404, ?MODULE, {record, error_response}),
    GetUserEndpoint1 = spectra_openapi:endpoint(get, <<"/users/{id}">>),
    IdParam =
        #{
            name => <<"id">>,
            in => path,
            required => true,
            schema => #sp_simple_type{type = integer}
        },
    GetUserEndpoint2 = spectra_openapi:with_parameter(GetUserEndpoint1, ?MODULE, IdParam),
    GetUserEndpoint3 = spectra_openapi:add_response(GetUserEndpoint2, GetUserRespBody),
    GetUserEndpoint = spectra_openapi:add_response(GetUserEndpoint3, GetUserResp404Body),

    Endpoints = [GetUsersEndpoint, CreateUserEndpoint, GetUserEndpoint],

    %% Generate OpenAPI spec
    {ok, OpenAPISpec} =
        spectra_openapi:endpoints_to_openapi(
            #{title => <<"User API">>, version => <<"1.0.0">>},
            Endpoints,
            [pre_encoded]
        ),

    %% Verify the OpenAPI version is 3.1.0
    ?assertMatch(#{<<"openapi">> := <<"3.1.0">>}, OpenAPISpec),

    %% Validate against OpenAPI 3.1 spec using Python validator
    assert_valid_openapi(OpenAPISpec).

%% Test that a webhook lands under the top-level "webhooks" key.
webhook_at_top_level_test() ->
    Webhook =
        spectra_openapi:add_response(
            spectra_openapi:with_request_body(
                spectra_openapi:webhook(<<"userCreated">>, post),
                ?MODULE,
                {type, user, 0}
            ),
            spectra_openapi:response(200, <<"Acknowledged">>)
        ),
    {ok, OpenAPISpec} =
        spectra_openapi:to_openapi(
            #{title => <<"API">>, version => <<"1.0.0">>},
            [],
            [Webhook],
            [pre_encoded]
        ),
    ?assertMatch(
        #{
            <<"webhooks">> :=
                #{
                    <<"userCreated">> :=
                        #{
                            <<"post">> :=
                                #{
                                    <<"requestBody">> :=
                                        #{
                                            <<"content">> :=
                                                #{
                                                    <<"application/json">> :=
                                                        #{<<"schema">> := _}
                                                },
                                            <<"required">> := true
                                        },
                                    <<"responses">> :=
                                        #{<<"200">> := #{<<"description">> := <<"Acknowledged">>}}
                                }
                        }
                }
        },
        OpenAPISpec
    ).

%% Test that webhooks and endpoints share components/schemas.
webhook_schemas_shared_with_endpoints_test() ->
    Endpoint =
        spectra_openapi:add_response(
            spectra_openapi:endpoint(get, <<"/users">>),
            spectra_openapi:response_with_body(
                spectra_openapi:response(200, <<"A user">>), ?MODULE, {type, user, 0}
            )
        ),
    Webhook =
        spectra_openapi:with_request_body(
            spectra_openapi:webhook(<<"userCreated">>, post), ?MODULE, {type, user, 0}
        ),
    {ok, Json} =
        spectra_openapi:to_openapi(
            #{title => <<"API">>, version => <<"1.0.0">>},
            [Endpoint],
            [Webhook],
            []
        ),
    OpenAPISpec = json:decode(iolist_to_binary(Json)),
    #{<<"components">> := #{<<"schemas">> := Schemas}} = OpenAPISpec,
    ?assertEqual([<<"User0">>], maps:keys(Schemas)),
    Ref = <<"#/components/schemas/User0">>,
    ?assertMatch(
        #{
            <<"paths">> :=
                #{
                    <<"/users">> :=
                        #{
                            <<"get">> :=
                                #{
                                    <<"responses">> :=
                                        #{
                                            <<"200">> :=
                                                #{
                                                    <<"content">> :=
                                                        #{
                                                            <<"application/json">> :=
                                                                #{
                                                                    <<"schema">> := #{
                                                                        <<"$ref">> := Ref
                                                                    }
                                                                }
                                                        }
                                                }
                                        }
                                }
                        }
                },
            <<"webhooks">> :=
                #{
                    <<"userCreated">> :=
                        #{
                            <<"post">> :=
                                #{
                                    <<"requestBody">> :=
                                        #{
                                            <<"content">> :=
                                                #{
                                                    <<"application/json">> :=
                                                        #{<<"schema">> := #{<<"$ref">> := Ref}}
                                                }
                                        }
                                }
                        }
                }
        },
        OpenAPISpec
    ).

%% Test that one webhook name can carry several operations.
webhook_multiple_methods_per_name_test() ->
    Created = spectra_openapi:webhook(<<"userChanged">>, post),
    Deleted = spectra_openapi:webhook(<<"userChanged">>, delete),
    {ok, OpenAPISpec} =
        spectra_openapi:to_openapi(
            #{title => <<"API">>, version => <<"1.0.0">>},
            [],
            [Created, Deleted],
            [pre_encoded]
        ),
    #{<<"webhooks">> := #{<<"userChanged">> := Operations}} = OpenAPISpec,
    ?assertEqual([<<"delete">>, <<"post">>], lists:sort(maps:keys(Operations))).

%% Test that a header parameter is accepted on a webhook.
webhook_header_parameter_test() ->
    Webhook =
        spectra_openapi:with_parameter(
            spectra_openapi:webhook(<<"userCreated">>, post),
            ?MODULE,
            #{
                name => <<"x-signature">>,
                in => header,
                required => true,
                schema => {type, signature, 0}
            }
        ),
    {ok, OpenAPISpec} =
        spectra_openapi:to_openapi(
            #{title => <<"API">>, version => <<"1.0.0">>}, [], [Webhook], [pre_encoded]
        ),
    ?assertMatch(
        #{
            <<"webhooks">> :=
                #{
                    <<"userCreated">> :=
                        #{
                            <<"post">> :=
                                #{
                                    <<"parameters">> :=
                                        [
                                            #{
                                                <<"name">> := <<"x-signature">>,
                                                <<"in">> := <<"header">>
                                            }
                                        ]
                                }
                        }
                }
        },
        OpenAPISpec
    ).

%% Test that path and query parameters are rejected on a webhook.
webhook_rejects_path_and_query_parameters_test() ->
    Webhook = spectra_openapi:webhook(<<"userCreated">>, post),
    ?assertError(
        {parameter_location_not_supported_on_webhook, <<"userCreated">>, path},
        spectra_openapi:with_parameter(
            Webhook,
            ?MODULE,
            #{name => <<"id">>, in => path, required => true, schema => {type, signature, 0}}
        )
    ),
    ?assertError(
        {parameter_location_not_supported_on_webhook, <<"userCreated">>, query},
        spectra_openapi:with_parameter(
            Webhook,
            ?MODULE,
            #{name => <<"id">>, in => query, required => true, schema => {type, signature, 0}}
        )
    ).

%% Test that a webhook needs no responses.
webhook_without_responses_test() ->
    Webhook =
        spectra_openapi:with_request_body(
            spectra_openapi:webhook(<<"userCreated">>, post), ?MODULE, {type, user, 0}
        ),
    {ok, OpenAPISpec} =
        spectra_openapi:to_openapi(
            #{title => <<"API">>, version => <<"1.0.0">>}, [], [Webhook], [pre_encoded]
        ),
    #{<<"webhooks">> := #{<<"userCreated">> := #{<<"post">> := Operation}}} = OpenAPISpec,
    ?assertNot(maps:is_key(<<"responses">>, Operation)),

    assert_valid_openapi(OpenAPISpec).

%% Test that the webhooks key is absent when no webhooks are given.
no_webhooks_key_without_webhooks_test() ->
    Endpoint =
        spectra_openapi:add_response(
            spectra_openapi:endpoint(get, <<"/health">>),
            spectra_openapi:response(200, <<"OK">>)
        ),
    {ok, OpenAPISpec} =
        spectra_openapi:endpoints_to_openapi(
            #{title => <<"API">>, version => <<"1.0.0">>}, [Endpoint], [pre_encoded]
        ),
    ?assertNot(maps:is_key(<<"webhooks">>, OpenAPISpec)).

%% Test that a spec carrying webhooks validates as real OpenAPI 3.1.
webhook_spec_validates_test() ->
    Webhook =
        spectra_openapi:add_response(
            spectra_openapi:with_request_body(
                spectra_openapi:webhook(<<"userCreated">>, post, #{
                    summary => <<"Sent when a user is created">>
                }),
                ?MODULE,
                {type, user, 0}
            ),
            spectra_openapi:response(200, <<"Acknowledged">>)
        ),
    Endpoint =
        spectra_openapi:add_response(
            spectra_openapi:endpoint(get, <<"/health">>),
            spectra_openapi:response(200, <<"OK">>)
        ),
    {ok, OpenAPISpec} =
        spectra_openapi:to_openapi(
            #{title => <<"API">>, version => <<"1.0.0">>},
            [Endpoint],
            [Webhook],
            [pre_encoded]
        ),
    assert_valid_openapi(OpenAPISpec).

%% Test that a webhook's security overrides the global requirement.
webhook_security_overrides_global_test() ->
    Webhook =
        spectra_openapi:webhook(<<"userCreated">>, post, #{
            security => [#{<<"webhook_signature">> => []}]
        }),
    Endpoint =
        spectra_openapi:add_response(
            spectra_openapi:endpoint(get, <<"/health">>),
            spectra_openapi:response(200, <<"OK">>)
        ),
    {ok, OpenAPISpec} =
        spectra_openapi:to_openapi(
            #{
                title => <<"API">>,
                version => <<"1.0.0">>,
                security_schemes =>
                    #{
                        <<"bearer_auth">> => #{type => <<"http">>, scheme => <<"bearer">>},
                        <<"webhook_signature">> =>
                            #{
                                type => <<"apiKey">>,
                                in => <<"header">>,
                                name => <<"x-signature">>
                            }
                    },
                security => [#{<<"bearer_auth">> => []}]
            },
            [Endpoint],
            [Webhook],
            [pre_encoded]
        ),
    ?assertMatch(#{<<"security">> := [#{<<"bearer_auth">> := []}]}, OpenAPISpec),
    ?assertMatch(
        #{
            <<"webhooks">> :=
                #{
                    <<"userCreated">> :=
                        #{<<"post">> := #{<<"security">> := [#{<<"webhook_signature">> := []}]}}
                }
        },
        OpenAPISpec
    ),
    #{<<"paths">> := #{<<"/health">> := #{<<"get">> := Operation}}} = OpenAPISpec,
    ?assertNot(maps:is_key(<<"security">>, Operation)).

%% Test that an endpoint's security overrides the global requirement.
endpoint_security_overrides_global_test() ->
    Endpoint =
        spectra_openapi:add_response(
            spectra_openapi:endpoint(get, <<"/public">>, #{security => []}),
            spectra_openapi:response(200, <<"OK">>)
        ),
    {ok, OpenAPISpec} =
        spectra_openapi:to_openapi(
            #{
                title => <<"API">>,
                version => <<"1.0.0">>,
                security_schemes =>
                    #{<<"bearer_auth">> => #{type => <<"http">>, scheme => <<"bearer">>}},
                security => [#{<<"bearer_auth">> => []}]
            },
            [Endpoint],
            [],
            [pre_encoded]
        ),
    ?assertMatch(
        #{<<"paths">> := #{<<"/public">> := #{<<"get">> := #{<<"security">> := []}}}},
        OpenAPISpec
    ).

%% Test that an empty security list opts a webhook out.
webhook_security_empty_list_opts_out_test() ->
    Webhook = spectra_openapi:webhook(<<"userCreated">>, post, #{security => []}),
    {ok, Json} =
        spectra_openapi:to_openapi(
            #{
                title => <<"API">>,
                version => <<"1.0.0">>,
                security_schemes =>
                    #{<<"bearer_auth">> => #{type => <<"http">>, scheme => <<"bearer">>}},
                security => [#{<<"bearer_auth">> => []}]
            },
            [],
            [Webhook],
            []
        ),
    OpenAPISpec = json:decode(iolist_to_binary(Json)),
    ?assertMatch(
        #{<<"webhooks">> := #{<<"userCreated">> := #{<<"post">> := #{<<"security">> := []}}}},
        OpenAPISpec
    ),
    assert_valid_openapi(OpenAPISpec).

assert_valid_openapi(OpenAPISpec) ->
    case openapi_validator_helper:validate_openapi_3_1(OpenAPISpec) of
        ok ->
            ok;
        {skip, Reason} ->
            {skip, Reason};
        {error, {validation_failed, Result}} ->
            ?assert(false, io_lib:format("OpenAPI 3.1 validation failed: ~s", [Result]))
    end.

status_code_range_response_test() ->
    Endpoint =
        spectra_openapi:add_response(
            spectra_openapi:add_response(
                spectra_openapi:endpoint(get, <<"/health">>),
                spectra_openapi:response(200, <<"OK">>)
            ),
            spectra_openapi:response(<<"5XX">>, <<"Server error">>)
        ),
    {ok, OpenAPISpec} =
        spectra_openapi:endpoints_to_openapi(
            #{title => <<"API">>, version => <<"1.0.0">>}, [Endpoint], [pre_encoded]
        ),
    ?assertMatch(
        #{
            <<"paths">> := #{
                <<"/health">> := #{
                    <<"get">> := #{
                        <<"responses">> := #{
                            <<"200">> := #{<<"description">> := <<"OK">>},
                            <<"5XX">> := #{<<"description">> := <<"Server error">>}
                        }
                    }
                }
            }
        },
        OpenAPISpec
    ),
    assert_valid_openapi(OpenAPISpec).

status_code_invalid_range_test() ->
    ?assertError(function_clause, spectra_openapi:response(<<"6XX">>, <<"Nope">>)).

status_code_boundary_valid_test() ->
    ?assertMatch(#{status_code := 100}, spectra_openapi:response(100, <<"Continue">>)),
    ?assertMatch(#{status_code := 599}, spectra_openapi:response(599, <<"Network error">>)).

status_code_out_of_range_test() ->
    lists:foreach(
        fun(Code) ->
            ?assertError(function_clause, spectra_openapi:response(Code, <<"Invalid">>))
        end,
        [-1, 0, 99, 600, 999]
    ).

schema_name_clash_erlang_modules_test() ->
    E1 = spectra_openapi:add_response(
        spectra_openapi:endpoint(get, <<"/a">>),
        spectra_openapi:response_with_body(
            spectra_openapi:response(200, <<"A">>), ?MODULE, {type, user, 0}
        )
    ),
    E2 = spectra_openapi:add_response(
        spectra_openapi:endpoint(get, <<"/b">>),
        spectra_openapi:response_with_body(
            spectra_openapi:response(200, <<"B">>), openapi_endpoint_test, {type, user, 0}
        )
    ),
    assert_openapi_badarg(
        fun() ->
            spectra_openapi:endpoints_to_openapi(
                #{title => <<"API">>, version => <<"1.0.0">>}, [E1, E2], [pre_encoded]
            )
        end,
        [<<"User0">>, atom_to_binary(?MODULE), <<"openapi_endpoint_test">>]
    ).

schema_name_clash_elixir_modules_test() ->
    Mod1 = 'Elixir.OpenapiClashV1.User',
    Mod2 = 'Elixir.OpenapiClashV2.User',
    {ok, Mod1, Bin1} = spectra_test_compile:compile_module(
        "-module('Elixir.OpenapiClashV1.User').\n"
        "-export_type([t/0]).\n"
        "-type t() :: binary().\n"
    ),
    {ok, Mod2, Bin2} = spectra_test_compile:compile_module(
        "-module('Elixir.OpenapiClashV2.User').\n"
        "-export_type([t/0]).\n"
        "-type t() :: integer().\n"
    ),
    Path1 = spectra_test_compile:temp_beam_path("openapi_clash_v1_user"),
    Path2 = spectra_test_compile:temp_beam_path("openapi_clash_v2_user"),
    ok = file:write_file(Path1, Bin1),
    ok = file:write_file(Path2, Bin2),
    try
        {module, Mod1} = code:load_binary(Mod1, Path1, Bin1),
        {module, Mod2} = code:load_binary(Mod2, Path2, Bin2),
        E1 = spectra_openapi:add_response(
            spectra_openapi:endpoint(get, <<"/v1/user">>),
            spectra_openapi:response_with_body(
                spectra_openapi:response(200, <<"V1">>), Mod1, {type, t, 0}
            )
        ),
        E2 = spectra_openapi:add_response(
            spectra_openapi:endpoint(get, <<"/v2/user">>),
            spectra_openapi:response_with_body(
                spectra_openapi:response(200, <<"V2">>), Mod2, {type, t, 0}
            )
        ),
        assert_openapi_badarg(
            fun() ->
                spectra_openapi:endpoints_to_openapi(
                    #{title => <<"API">>, version => <<"1.0.0">>}, [E1, E2], [pre_encoded]
                )
            end,
            [<<"User">>, atom_to_binary(Mod1), atom_to_binary(Mod2)]
        )
    after
        code:purge(Mod1),
        code:delete(Mod1),
        code:purge(Mod2),
        code:delete(Mod2),
        file:delete(Path1),
        file:delete(Path2)
    end.

parameter_only_same_name_does_not_clash_test() ->
    ModA = openapi_param_a,
    ModB = openapi_param_b,
    {ok, ModA, BinA} = spectra_test_compile:compile_module(
        "-module(openapi_param_a).\n"
        "-export_type([limit/0]).\n"
        "-type limit() :: 1..100.\n"
    ),
    {ok, ModB, BinB} = spectra_test_compile:compile_module(
        "-module(openapi_param_b).\n"
        "-export_type([limit/0]).\n"
        "-type limit() :: binary().\n"
    ),
    PathA = spectra_test_compile:temp_beam_path("openapi_param_a"),
    PathB = spectra_test_compile:temp_beam_path("openapi_param_b"),
    ok = file:write_file(PathA, BinA),
    ok = file:write_file(PathB, BinB),
    try
        {module, ModA} = code:load_binary(ModA, PathA, BinA),
        {module, ModB} = code:load_binary(ModB, PathB, BinB),
        Meta = #{title => <<"API">>, version => <<"1.0.0">>},
        IntLimitSchema = #{type => <<"integer">>, minimum => 1, maximum => 100},
        StrLimitSchema = #{type => <<"string">>},

        ParamA = spectra_openapi:add_response(
            spectra_openapi:with_parameter(
                spectra_openapi:endpoint(get, <<"/a">>),
                ModA,
                #{name => <<"limit">>, in => query, required => false, schema => {type, limit, 0}}
            ),
            spectra_openapi:response(200, <<"A">>)
        ),
        ParamB = spectra_openapi:add_response(
            spectra_openapi:with_parameter(
                spectra_openapi:endpoint(get, <<"/b">>),
                ModB,
                #{name => <<"limit">>, in => query, required => false, schema => {type, limit, 0}}
            ),
            spectra_openapi:response(200, <<"B">>)
        ),
        {ok, SpecParamsOnly} = spectra_openapi:endpoints_to_openapi(
            Meta, [ParamA, ParamB], [pre_encoded]
        ),
        ?assertMatch(
            #{
                <<"paths">> := #{
                    <<"/a">> := #{
                        <<"get">> := #{<<"parameters">> := [#{<<"schema">> := IntLimitSchema}]}
                    },
                    <<"/b">> := #{
                        <<"get">> := #{<<"parameters">> := [#{<<"schema">> := StrLimitSchema}]}
                    }
                }
            },
            SpecParamsOnly
        ),
        assert_valid_openapi(SpecParamsOnly),

        BodyA = spectra_openapi:add_response(
            spectra_openapi:endpoint(get, <<"/a">>),
            spectra_openapi:response_with_body(
                spectra_openapi:response(200, <<"A">>), ModA, {type, limit, 0}
            )
        ),
        {ok, SpecBodyAndParam} = spectra_openapi:endpoints_to_openapi(
            Meta, [BodyA, ParamB], [pre_encoded]
        ),
        ?assertMatch(
            #{
                <<"components">> := #{<<"schemas">> := #{<<"Limit0">> := IntLimitSchema}},
                <<"paths">> := #{
                    <<"/b">> := #{
                        <<"get">> := #{<<"parameters">> := [#{<<"schema">> := StrLimitSchema}]}
                    }
                }
            },
            SpecBodyAndParam
        ),
        assert_valid_openapi(SpecBodyAndParam)
    after
        code:purge(ModA),
        code:delete(ModA),
        code:purge(ModB),
        code:delete(ModB),
        file:delete(PathA),
        file:delete(PathB)
    end.

reexported_identical_schema_does_not_clash_test() ->
    ModA = openapi_alias_a,
    ModB = openapi_alias_b,
    {ok, ModA, BinA} = spectra_test_compile:compile_module(
        "-module(openapi_alias_a).\n"
        "-export_type([user/0]).\n"
        "-type user() :: #{n := binary()}.\n"
    ),
    {ok, ModB, BinB} = spectra_test_compile:compile_module(
        "-module(openapi_alias_b).\n"
        "-export_type([user/0]).\n"
        "-type user() :: openapi_alias_a:user().\n"
    ),
    PathA = spectra_test_compile:temp_beam_path("openapi_alias_a"),
    PathB = spectra_test_compile:temp_beam_path("openapi_alias_b"),
    ok = file:write_file(PathA, BinA),
    ok = file:write_file(PathB, BinB),
    try
        {module, ModA} = code:load_binary(ModA, PathA, BinA),
        {module, ModB} = code:load_binary(ModB, PathB, BinB),
        E1 = spectra_openapi:add_response(
            spectra_openapi:endpoint(get, <<"/a">>),
            spectra_openapi:response_with_body(
                spectra_openapi:response(200, <<"A">>), ModA, {type, user, 0}
            )
        ),
        E2 = spectra_openapi:add_response(
            spectra_openapi:endpoint(get, <<"/b">>),
            spectra_openapi:response_with_body(
                spectra_openapi:response(200, <<"B">>), ModB, {type, user, 0}
            )
        ),
        {ok, Spec} = spectra_openapi:endpoints_to_openapi(
            #{title => <<"API">>, version => <<"1.0.0">>}, [E1, E2], [pre_encoded]
        ),
        #{<<"components">> := #{<<"schemas">> := Schemas}} = Spec,
        ?assertEqual([<<"User0">>], maps:keys(Schemas)),
        Ref = <<"#/components/schemas/User0">>,
        ?assertMatch(
            #{
                <<"paths">> := #{
                    <<"/a">> := #{
                        <<"get">> := #{
                            <<"responses">> := #{
                                <<"200">> := #{
                                    <<"content">> := #{
                                        <<"application/json">> := #{
                                            <<"schema">> := #{'$ref' := Ref}
                                        }
                                    }
                                }
                            }
                        }
                    },
                    <<"/b">> := #{
                        <<"get">> := #{
                            <<"responses">> := #{
                                <<"200">> := #{
                                    <<"content">> := #{
                                        <<"application/json">> := #{
                                            <<"schema">> := #{'$ref' := Ref}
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
        assert_valid_openapi(Spec)
    after
        code:purge(ModA),
        code:delete(ModA),
        code:purge(ModB),
        code:delete(ModB),
        file:delete(PathA),
        file:delete(PathB)
    end.

duplicate_endpoint_operation_raises_test() ->
    E1 = spectra_openapi:add_response(
        spectra_openapi:endpoint(get, <<"/items">>),
        spectra_openapi:response(200, <<"First">>)
    ),
    E2 = spectra_openapi:add_response(
        spectra_openapi:endpoint(get, <<"/items">>),
        spectra_openapi:response(200, <<"Second">>)
    ),
    assert_openapi_badarg(
        fun() ->
            spectra_openapi:endpoints_to_openapi(
                #{title => <<"API">>, version => <<"1.0.0">>}, [E1, E2], [pre_encoded]
            )
        end,
        [<<"GET">>, <<"/items">>]
    ).

duplicate_webhook_operation_raises_test() ->
    W1 = spectra_openapi:webhook(<<"orderCreated">>, post),
    W2 = spectra_openapi:webhook(<<"orderCreated">>, post),
    assert_openapi_badarg(
        fun() ->
            spectra_openapi:to_openapi(
                #{title => <<"API">>, version => <<"1.0.0">>}, [], [W1, W2], [pre_encoded]
            )
        end,
        [<<"POST">>, <<"orderCreated">>]
    ).

assert_openapi_badarg(Fun, ExpectedSubstrings) ->
    try Fun() of
        Result ->
            ?assert(false, io_lib:format("Expected badarg, got: ~p", [Result]))
    catch
        error:badarg:Stacktrace ->
            #{general := Message} = spectra_openapi:format_error(badarg, Stacktrace),
            BinMessage = unicode:characters_to_binary(Message),
            lists:foreach(
                fun(Expected) ->
                    ?assertNotEqual(nomatch, binary:match(BinMessage, Expected), BinMessage)
                end,
                ExpectedSubstrings
            )
    end.
