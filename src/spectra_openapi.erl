-module(spectra_openapi).

-include("../include/spectra_internal.hrl").

-export([
    endpoint/2, endpoint/3,
    webhook/2, webhook/3,
    with_request_body/3, with_request_body/4,
    with_parameter/3,
    with_nil_fields/2,
    endpoints_to_openapi/2, endpoints_to_openapi/3,
    to_openapi/4,
    format_error/2,
    response/2,
    response_with_body/3, response_with_body/4,
    response_with_header/4,
    add_response/2
]).

-ignore_xref([
    {spectra_openapi, endpoint, 2},
    {spectra_openapi, endpoint, 3},
    {spectra_openapi, webhook, 2},
    {spectra_openapi, webhook, 3},
    {spectra_openapi, with_request_body, 3},
    {spectra_openapi, with_request_body, 4},
    {spectra_openapi, with_parameter, 3},
    {spectra_openapi, with_nil_fields, 2},
    {spectra_openapi, format_error, 2},
    {spectra_openapi, endpoints_to_openapi, 2},
    {spectra_openapi, endpoints_to_openapi, 3},
    {spectra_openapi, to_openapi, 4},
    {spectra_openapi, response, 2},
    {spectra_openapi, response_with_body, 3},
    {spectra_openapi, response_with_body, 4},
    {spectra_openapi, response_with_header, 4},
    {spectra_openapi, add_response, 2}
]).

-export_type([
    endpoint_spec/0,
    webhook_spec/0,
    endpoint_doc/0,
    response_spec/0,
    parameter_spec/0,
    parameter_input_spec/0,
    http_method/0,
    http_status_code/0,
    openapi_metadata/0,
    openapi_spec/0,
    openapi_webhooks/0,
    openapi_option/0
]).

-define(DEFAULT_CONTENT_TYPE, <<"application/json">>).
-define(COMPONENT_PREFIX, <<"#/components/schemas/">>).

-record(openapi_state, {
    schema_state :: spectra_json_schema:schema_state(),
    lifted_param_docs = #{} :: #{binary() => [description | deprecated]}
}).
-type openapi_state() :: #openapi_state{}.

-type component_ref() :: spectra_json_schema:component_ref().
%% A body schema without a component name of its own.
-type direct_type() :: {module(), spectra:sp_type()}.

-type openapi_option() :: pre_encoded | {pre_encoded, boolean()}.

-type http_method() :: get | put | post | delete | options | head | patch | trace.
%% The binary is an OpenAPI 3.1 status code range, "1XX" to "5XX".
-type http_status_code() :: 100..599 | <<_:24>>.
-type parameter_location() :: path | query | header | cookie.
-type openapi_schema() :: json:encode_value() | #{'$ref' := binary()}.
%% Already a JSON term. Encoding it as json:encode_value() turns null into "null".
-type encoded_schema() :: term().
%% Every key here must also appear in openapi_operation().
-type endpoint_doc() ::
    #{
        summary => binary(),
        description => binary(),
        operationId => binary(),
        tags => [binary()],
        deprecated => boolean(),
        externalDocs => #{description => binary(), url := binary()},
        security => [openapi_security_requirement()]
    }.
-type request_body_spec() ::
    #{
        schema := atom() | spectra:sp_type_or_ref(),
        module := module(),
        content_type => binary()
    }.
-type response_header_input_spec() ::
    #{
        required => boolean(),
        schema := atom() | spectra:sp_type_or_ref()
    }.
-type response_header_spec() ::
    #{
        required => boolean(),
        schema := atom() | spectra:sp_type_or_ref(),
        module := module()
    }.
-type response_spec() ::
    #{
        description := binary(),
        schema => atom() | spectra:sp_type_or_ref(),
        module => module(),
        status_code => http_status_code(),
        content_type => binary(),
        headers => #{binary() => response_header_spec()}
    }.
-type parameter_spec() ::
    #{
        name := binary(),
        in := parameter_location(),
        required := boolean(),
        schema := atom() | spectra:sp_type_or_ref(),
        module := module()
    }.
%% The map passed by the caller to with_parameter/3 — module is added by the function.
-type parameter_input_spec() ::
    #{
        name := binary(),
        in := parameter_location(),
        required := boolean(),
        schema := atom() | spectra:sp_type_or_ref()
    }.
-type openapi_server() :: #{url := binary(), description => binary()}.
-type openapi_contact() :: #{name => binary(), url => binary(), email => binary()}.
-type openapi_license() :: #{name := binary(), url => binary(), identifier => binary()}.
-type openapi_security_scheme() :: json:encode_value().
-type openapi_security_requirement() :: #{binary() => [binary()]}.
-type openapi_metadata() ::
    #{
        title := binary(),
        version := binary(),
        summary => binary(),
        description => binary(),
        terms_of_service => binary(),
        contact => openapi_contact(),
        license => openapi_license(),
        servers => [openapi_server()],
        security_schemes => #{binary() => openapi_security_scheme()},
        security => [openapi_security_requirement()]
    }.
-type endpoint_spec() ::
    #{
        method := http_method(),
        path := binary(),
        responses := #{http_status_code() => response_spec()},
        parameters := [parameter_spec()],
        request_body => request_body_spec(),
        doc => endpoint_doc()
    }.
-type webhook_spec() ::
    #{
        name := binary(),
        method := http_method(),
        responses := #{http_status_code() => response_spec()},
        parameters := [parameter_spec()],
        request_body => request_body_spec(),
        nil_fields => null,
        doc => endpoint_doc()
    }.
-type path_operations() :: #{http_method() => openapi_operation()}.
-type openapi_webhooks() :: #{binary() => path_operations()}.
-type openapi_operation() ::
    #{
        summary => binary(),
        description => binary(),
        operationId => binary(),
        tags => [binary()],
        deprecated => boolean(),
        externalDocs => #{description => binary(), url := binary()},
        security => [openapi_security_requirement()],
        responses => #{binary() => openapi_response()},
        requestBody => openapi_request_body(),
        parameters => [openapi_parameter()]
    }.
-type openapi_response() ::
    #{
        description := binary(),
        content => #{binary() => #{schema := encoded_schema()}},
        headers => #{binary() => openapi_header()}
    }.
-type openapi_header() ::
    #{
        description => binary(),
        required => boolean(),
        deprecated => boolean(),
        schema := encoded_schema()
    }.
-type openapi_request_body() ::
    #{
        required := boolean(),
        content := #{binary() => #{schema := encoded_schema()}},
        description => binary()
    }.
-type openapi_parameter() ::
    #{
        name := binary(),
        in := parameter_location(),
        required := boolean(),
        schema := encoded_schema(),
        description => binary(),
        deprecated => boolean()
    }.
-type openapi_spec() ::
    #{
        openapi := binary(),
        info :=
            #{
                title := binary(),
                version := binary(),
                summary => binary(),
                description => binary(),
                termsOfService => binary(),
                contact => openapi_contact(),
                license => openapi_license()
            },
        paths := #{binary() => path_operations()},
        webhooks => openapi_webhooks(),
        servers => [openapi_server()],
        security => [openapi_security_requirement()],
        components =>
            #{
                schemas => #{binary() => encoded_schema()},
                securitySchemes => #{binary() => openapi_security_scheme()}
            }
    }.

-doc """
Creates a basic endpoint specification.

Equivalent to calling endpoint/3 with an empty documentation map.

### Returns
Endpoint map with method and path set
""".
-doc #{
    equiv => endpoint(Method, Path, #{}),
    params =>
        #{
            "Method" => "HTTP method (get, post, put, delete, patch, head, options)",
            "Path" => "URL path for the endpoint (e.g., \"/users/{id}\")"
        }
}.

-spec endpoint(Method :: http_method(), Path :: binary()) -> endpoint_spec().
endpoint(Method, Path) when is_atom(Method) andalso is_binary(Path) ->
    endpoint(Method, Path, #{}).

-doc """
Creates an endpoint specification with documentation.

This function creates the foundation for an endpoint with the specified HTTP method, path, and documentation.
Additional details like responses, request body, and parameters can be added using the with_* functions.

### Documentation Fields
The Doc map can contain:
- summary: Short summary of the endpoint (binary)
- description: Detailed description (binary)
- operationId: Unique identifier for the operation (binary)
- tags: List of tags for grouping (list of binaries)
- deprecated: Whether the endpoint is deprecated (boolean)
- externalDocs: External documentation link (map with url and optional description)
- security: Security requirements for this operation, overriding the global default ([] opts out)

### Returns
Endpoint map with method, path, and documentation set
""".
-doc #{
    params =>
        #{
            ~"Doc" => ~"Documentation map with summary, description, operationId, tags, etc.",
            ~"Method" => ~"HTTP method (get, post, put, delete, patch, head, options)",
            ~"Path" => ~"URL path for the endpoint (e.g., \"/users/{id}\")"
        }
}.

-spec endpoint(Method :: http_method(), Path :: binary(), Doc :: endpoint_doc()) ->
    endpoint_spec().
endpoint(Method, Path, Doc) when is_atom(Method) andalso is_binary(Path) andalso is_map(Doc) ->
    #{
        method => Method,
        path => Path,
        responses => #{},
        parameters => [],
        doc => Doc
    }.

-doc """
Creates a webhook specification.

Equivalent to calling webhook/3 with an empty documentation map.

### Returns
Webhook map with name and method set
""".
-doc #{
    equiv => webhook(Name, Method, #{}),
    params =>
        #{
            "Method" => "HTTP method the API uses when calling the consumer (usually post)",
            "Name" => "Event name identifying the webhook (e.g., \"userCreated\")"
        }
}.

-spec webhook(Name :: binary(), Method :: http_method()) -> webhook_spec().
webhook(Name, Method) when is_binary(Name) andalso is_atom(Method) ->
    webhook(Name, Method, #{}).

-doc """
Creates a webhook specification with documentation.

Webhooks are keyed by event name and emitted under the OpenAPI 3.1 top-level
`webhooks` key. The request body is the payload this API sends, and the
responses describe what the consumer returns. Build them with the same
with_* functions as endpoints; path and query parameters are rejected.

### Documentation Fields
The Doc map takes the same fields as endpoint/3.

### Example
```erlang
Webhook = spectra_openapi:webhook(<<"userCreated">>, post, #{summary => <<"User created">>}),
Webhook1 = spectra_openapi:with_request_body(Webhook, Module, {type, user, 0}),
Webhook2 = spectra_openapi:add_response(
    Webhook1, spectra_openapi:response(200, <<"Acknowledged">>)
).
```

### Returns
Webhook map with name, method, and documentation set
""".
-doc #{
    params =>
        #{
            "Doc" => "Documentation map with summary, description, operationId, tags, etc.",
            "Method" => "HTTP method the API uses when calling the consumer (usually post)",
            "Name" => "Event name identifying the webhook (e.g., \"userCreated\")"
        }
}.

-spec webhook(Name :: binary(), Method :: http_method(), Doc :: endpoint_doc()) ->
    webhook_spec().
webhook(Name, Method, Doc) when is_binary(Name) andalso is_atom(Method) andalso is_map(Doc) ->
    #{
        name => Name,
        method => Method,
        responses => #{},
        parameters => [],
        doc => Doc
    }.

-doc """
Creates a response builder for constructing response specifications.

This function creates a response builder that can be incrementally configured with body and headers
before being added to an endpoint using add_response/2.

### Example
```erlang
Response = spectra_openapi:response(200, <<"Success">>),
Response2 = spectra_openapi:response_with_body(Response, Module, Schema),
Response3 = spectra_openapi:response_with_header(Response2, <<"X-Rate-Limit">>, Module, HeaderSpec),
Endpoint = spectra_openapi:add_response(Endpoint1, Response3).
```

### Returns
Response builder map with status code and description
""".
-doc #{
    params =>
        #{
            "Description" => "Human-readable description of the response",
            "StatusCode" =>
                "HTTP status code (e.g., 200, 404, 500), or a status code range "
                "<<\"1XX\">> to <<\"5XX\">>"
        }
}.

-spec response(StatusCode :: http_status_code(), Description :: binary()) ->
    response_spec().
response(StatusCode, Description) when
    ((is_integer(StatusCode) andalso StatusCode >= 100 andalso StatusCode =< 599) orelse
        StatusCode =:= <<"1XX">> orelse
        StatusCode =:= <<"2XX">> orelse
        StatusCode =:= <<"3XX">> orelse
        StatusCode =:= <<"4XX">> orelse
        StatusCode =:= <<"5XX">>) andalso
        is_binary(Description)
->
    #{status_code => StatusCode, description => Description}.

-doc """
Adds a complete response specification to an endpoint.

This function adds a response that was built using the response builder pattern:
response/2, response_with_body/3-4, and response_with_header/4.

### Example
```erlang
Response = spectra_openapi:response(200, <<"Success">>),
Response2 = spectra_openapi:response_with_body(Response, Module, Schema),
Response3 = spectra_openapi:response_with_header(Response2, <<"X-Rate-Limit">>, Module, HeaderSpec),
Endpoint = spectra_openapi:add_response(Endpoint1, Response3).
```

### Returns
Updated endpoint map with the response added
""".
-doc #{
    params =>
        #{
            "Endpoint" => "Endpoint or webhook map to add the response to",
            "Response" => "Response specification built with response/2 and related functions"
        }
}.

-spec add_response(
    Endpoint :: endpoint_spec() | webhook_spec(),
    Response :: response_spec()
) ->
    endpoint_spec() | webhook_spec().
add_response(Endpoint, Response) when is_map(Endpoint) andalso is_map(Response) ->
    {StatusCode, ResponseWithoutStatusCode} = maps:take(status_code, Response),
    Responses = maps:get(responses, Endpoint, #{}),
    Endpoint#{responses => Responses#{StatusCode => ResponseWithoutStatusCode}}.

-doc """
Adds a response body to a response builder.

This function sets the schema and module for the response body.
Use this with response/2 to build up a complete response specification.

### Returns
Updated response builder with body schema added
""".
-doc #{
    params =>
        #{
            "Module" => "Module containing the type definition",
            "Response" => "Response builder created with response/2",
            "Schema" => "Schema reference or direct type (atom() | spectra:sp_type_or_ref())"
        }
}.

-spec response_with_body(
    Response :: response_spec(),
    Module :: module(),
    Schema :: atom() | spectra:sp_type_or_ref()
) ->
    response_spec().
response_with_body(Response, Module, Schema) when
    is_map(Response) andalso is_atom(Module)
->
    Response#{schema => Schema, module => Module}.

-doc """
Adds a response body with custom content type to a response builder.

This function sets the schema, module, and content type for the response body.
Use this with response/2 to build up a complete response specification.

### Returns
Updated response builder with body schema and content type added
""".
-doc #{
    params =>
        #{
            "ContentType" =>
                "Content type for the response body (e.g., \"application/json\", \"application/xml\")",
            "Module" => "Module containing the type definition",
            "Response" => "Response builder created with response/2",
            "Schema" => "Schema reference or direct type (atom() | spectra:sp_type_or_ref())"
        }
}.

-spec response_with_body(
    Response :: response_spec(),
    Module :: module(),
    Schema :: atom() | spectra:sp_type_or_ref(),
    ContentType :: binary()
) ->
    response_spec().
response_with_body(Response, Module, Schema, ContentType) when
    is_map(Response) andalso is_atom(Module) andalso is_binary(ContentType)
->
    Response#{
        schema => Schema,
        module => Module,
        content_type => ContentType
    }.

-doc """
Adds a header to a response builder.

This function adds a header specification to the response being built.
Multiple headers can be added by calling this function multiple times.

`description` and `deprecated` for the header are sourced automatically from the
`-spectra()` annotation on the schema type.

### Returns
Updated response builder with header added
""".
-doc #{
    params =>
        #{
            "HeaderName" => "Name of the response header (e.g., \"X-Rate-Limit\")",
            "HeaderSpec" => "Header specification (response_header_input_spec map)",
            "Module" => "Module containing the type definition",
            "Response" => "Response builder created with response/2"
        }
}.

-spec response_with_header(
    Response :: response_spec(),
    HeaderName :: binary(),
    Module :: module(),
    HeaderSpec :: response_header_input_spec()
) ->
    response_spec().
response_with_header(Response, HeaderName, Module, HeaderSpec) when
    is_map(Response) andalso
        is_binary(HeaderName) andalso
        is_atom(Module) andalso
        is_map(HeaderSpec)
->
    Headers = maps:get(headers, Response, #{}),
    HeaderSpecWithModule = HeaderSpec#{module => Module},
    Response#{headers => Headers#{HeaderName => HeaderSpecWithModule}}.

-doc """
Adds a request body to an endpoint.

This function sets the request body schema for the endpoint.
Typically used with POST, PUT, and PATCH endpoints. The content type defaults
to `application/json`. Use `with_request_body/4` to override it.

The `description` and `deprecated` fields in the generated OpenAPI
`requestBody` object are sourced automatically from the `-spectra()`
attribute on the schema type — there is no parameter for overriding them
on this call.

### Example

```erlang
-spectra(#{description => <<"User to create">>}).
-type create_user_request() :: #create_user_request{}.

Endpoint = spectra_openapi:with_request_body(
    spectra_openapi:endpoint(post, <<"/users">>),
    my_module,
    create_user_request
).
```

### Returns
Updated endpoint map with request body set
""".
-doc #{
    params =>
        #{
            "Endpoint" => "Endpoint or webhook map to add the request body to",
            "Module" => "Module containing the type definition",
            "Schema" => "Schema reference or direct type (atom() | spectra:sp_type_or_ref())"
        }
}.

-spec with_request_body(
    Endpoint :: endpoint_spec() | webhook_spec(),
    Module :: module(),
    Schema :: atom() | spectra:sp_type_or_ref()
) ->
    endpoint_spec() | webhook_spec().
with_request_body(Endpoint, Module, Schema) when
    is_map(Endpoint) andalso is_atom(Module)
->
    Endpoint#{request_body => #{schema => Schema, module => Module}}.

-doc """
Adds a request body to an endpoint with a custom content type.

Like `with_request_body/3` but overrides the default content type
(`application/json`). `ContentType` must be a binary such as
`<<"application/xml">>`.

The `description` and `deprecated` fields in the generated OpenAPI
`requestBody` object are sourced automatically from the `-spectra()`
attribute on the schema type.

### Example

```erlang
Endpoint = spectra_openapi:with_request_body(
    spectra_openapi:endpoint(post, <<"/upload">>),
    my_module,
    upload_request,
    <<"application/octet-stream">>
).
```

### Returns
Updated endpoint map with request body set
""".
-doc #{
    params =>
        #{
            "ContentType" =>
                "Content type binary for the request body (e.g., <<\"application/xml\">>). "
                "Must be a binary — passing a map will cause a function_clause error.",
            "Endpoint" => "Endpoint or webhook map to add the request body to",
            "Module" => "Module containing the type definition",
            "Schema" => "Schema reference or direct type (atom() | spectra:sp_type_or_ref())"
        }
}.

-spec with_request_body(
    Endpoint :: endpoint_spec() | webhook_spec(),
    Module :: module(),
    Schema :: atom() | spectra:sp_type_or_ref(),
    ContentType :: binary()
) ->
    endpoint_spec() | webhook_spec().
with_request_body(Endpoint, Module, Schema, ContentType) when
    is_map(Endpoint) andalso is_atom(Module) andalso is_binary(ContentType)
->
    Endpoint#{request_body => #{schema => Schema, module => Module, content_type => ContentType}}.

-doc """
Adds a parameter specification to an endpoint.

This function adds a parameter (path, query, header, or cookie) to the endpoint.
Multiple parameters can be added by calling this function multiple times.

### Parameter Specification
The parameter spec should be a map with these keys:
- name: Parameter name (binary, required)
- in: Parameter location (path | query | header | cookie, required)
- required: Whether the parameter is required (boolean, required)
- schema: Schema reference or direct type (atom() | spectra:sp_type_or_ref(), required)

`description` and `deprecated` are sourced automatically from the `-spectra()` annotation
on the schema type and should not be included in the parameter spec.

### Returns
Updated endpoint map with the new parameter added
""".
-doc #{
    params =>
        #{
            "Endpoint" => "Endpoint or webhook map to add the parameter to",
            "Module" => "Module containing the type definition",
            "ParameterSpec" => "Parameter specification map"
        }
}.

-spec with_parameter(
    Endpoint :: endpoint_spec() | webhook_spec(),
    Module :: module(),
    ParameterSpec :: parameter_input_spec()
) ->
    endpoint_spec() | webhook_spec().
with_parameter(Endpoint, Module, #{name := Name} = ParameterSpec) when
    is_map(Endpoint) andalso
        is_atom(Module) andalso
        is_map(ParameterSpec) andalso
        is_binary(Name)
->
    ValidKeys = [name, in, required, schema],
    case maps:keys(maps:without(ValidKeys, ParameterSpec)) of
        [] -> ok;
        UnknownKeys -> error({unsupported_parameter_spec_keys, UnknownKeys})
    end,
    ok = check_parameter_location(Endpoint, ParameterSpec),
    Parameters = maps:get(parameters, Endpoint, []),
    ParameterWithModule = ParameterSpec#{module => Module},
    Endpoint#{parameters => Parameters ++ [ParameterWithModule]}.

-doc """
Makes the webhook payload write every missing value as `null`.

Use it when the code that sends the webhook encodes the payload with the
`{nil_fields, null}` option of `spectra:encode/5`. The payload schema then lists
every field whose type can be missing in `required` and allows `null` for it,
nested types included. Headers and response schemas do not change.

The payload type keeps its normal schema name. If the same type is also used
without this option, this webhook gets a second schema with `Nullable` added to
the name. Nested discriminated unions and their member components also get
`Nullable` copies when mixed. Under the `nil_fields` setting `null` the option
changes nothing, and under `omit` `to_openapi/4` raises `badarg`, because that
setting does not allow the per-call `{nil_fields, null}` option.

### Returns
Webhook map with nil_fields set
""".
-doc #{
    params =>
        #{
            "NilFields" => "Must be `null`",
            "Webhook" => "Webhook specification created with webhook/2-3"
        }
}.

-spec with_nil_fields(Webhook :: webhook_spec(), NilFields :: null) -> webhook_spec().
with_nil_fields(#{name := _} = Webhook, null) ->
    Webhook#{nil_fields => null};
with_nil_fields(#{name := _}, Value) ->
    raise_badarg({webhook_nil_fields, {invalid_option, Value}});
with_nil_fields(_Endpoint, _Value) ->
    raise_badarg({webhook_nil_fields, not_a_webhook}).

%% Leaves the arguments out of the stack trace, as spectra:encode/5 does.
-spec raise_badarg(term()) -> no_return().
raise_badarg(Cause) ->
    erlang:error(badarg, none, [{error_info, #{module => ?MODULE, cause => Cause}}]).

-doc """
Formats the `badarg` errors raised by with_nil_fields/2 and to_openapi/4.
Called by `erl_error` and by Elixir to build the error message.
""".
-spec format_error(Reason :: term(), StackTrace :: erlang:stacktrace()) ->
    #{pos_integer() | general => unicode:chardata()}.
format_error(badarg, [{_M, _F, _As, Info} | _]) ->
    #{cause := Cause} = proplists:get_value(error_info, Info),
    format_cause(Cause).

-spec format_cause(term()) -> #{general => unicode:chardata()}.
format_cause({webhook_nil_fields, {invalid_option, Value}}) ->
    #{general => io_lib:format("the webhook nil_fields option must be null, got: ~tp", [Value])};
format_cause({webhook_nil_fields, not_a_webhook}) ->
    #{general => <<"nil_fields can be set only on webhooks, not on endpoints">>};
format_cause({webhook_nil_fields, {omit_setting, Name}}) ->
    #{
        general => io_lib:format(
            "webhook ~ts sets nil_fields to null, which is not allowed when the "
            "nil_fields setting is omit, because that schema does not allow null",
            [Name]
        )
    };
format_cause({webhook_nil_fields, {name_clash, SchemaName}}) ->
    #{
        general => io_lib:format(
            "the schema name ~ts is needed for a webhook payload with nil_fields null, "
            "but another type already has that name",
            [SchemaName]
        )
    };
format_cause({schema_name_clash, SchemaName, {Mod1, Ref1}, {Mod2, Ref2}}) ->
    #{
        general => io_lib:format(
            "schema name ~ts is used by both ~tp:~tp and ~tp:~tp",
            [SchemaName, Mod1, Ref1, Mod2, Ref2]
        )
    };
format_cause({duplicate_operation, endpoint, Path, Method}) when is_atom(Method) ->
    #{
        general => io_lib:format(
            "duplicate endpoint operation for ~ts ~ts",
            [string:uppercase(atom_to_list(Method)), Path]
        )
    };
format_cause({duplicate_operation, webhook, Name, Method}) when is_atom(Method) ->
    #{
        general => io_lib:format(
            "duplicate webhook operation for ~ts ~ts",
            [string:uppercase(atom_to_list(Method)), Name]
        )
    };
format_cause({invalid_discriminator, Reason}) ->
    #{general => format_discriminator_reason(Reason)}.

-spec format_discriminator_reason(term()) -> unicode:chardata().
format_discriminator_reason({invalid_config, Disc}) ->
    io_lib:format("invalid discriminator configuration: ~tp", [Disc]);
format_discriminator_reason({empty_union, Property}) ->
    io_lib:format(
        "discriminated union for property ~ts has no non-missing members",
        [Property]
    );
format_discriminator_reason({member_not_named_ref, Property, Member}) ->
    io_lib:format(
        "discriminated union for property ~ts requires every member to be an "
        "unparameterized named type or record reference, got: ~tp",
        [Property, Member]
    );
format_discriminator_reason({member_ref_has_transforms, Property, Member}) ->
    io_lib:format(
        "discriminated union for property ~ts does not allow only or field_aliases "
        "on member reference: ~tp",
        [Property, Member]
    );
format_discriminator_reason({member_uses_codec, Property, Member}) ->
    io_lib:format(
        "discriminated union for property ~ts cannot include a member handled by a custom codec: ~tp",
        [Property, Member]
    );
format_discriminator_reason({member_not_object, Property, Member}) ->
    io_lib:format(
        "discriminated union for property ~ts requires every member to resolve to a "
        "map or record, got: ~tp",
        [Property, Member]
    );
format_discriminator_reason({member_not_record, Property, Member}) ->
    io_lib:format(
        "discriminated union for property ~ts with source record_name requires every "
        "member to resolve to an Erlang record, got: ~tp",
        [Property, Member]
    );
format_discriminator_reason({member_not_struct, Property, Member}) ->
    io_lib:format(
        "discriminated union for property ~ts with source struct_name requires every "
        "member to resolve to an Elixir struct, got: ~tp",
        [Property, Member]
    );
format_discriminator_reason({member_not_record_or_struct, Property, Member}) ->
    io_lib:format(
        "discriminated union for property ~ts with a router map source requires every "
        "member to resolve to an Erlang record or Elixir struct, got: ~tp",
        [Property, Member]
    );
format_discriminator_reason({missing_property, Property, Member}) ->
    io_lib:format(
        "discriminated union member ~tp is missing required discriminator property ~ts",
        [Member, Property]
    );
format_discriminator_reason({optional_property, Property, Member}) ->
    io_lib:format(
        "discriminated union member ~tp has optional or nullable discriminator property ~ts",
        [Member, Property]
    );
format_discriminator_reason({non_literal_property, Property, Member, FieldType}) ->
    io_lib:format(
        "discriminated union member ~tp must have a single non-boolean atom literal for "
        "discriminator property ~ts, got: ~tp",
        [Member, Property, FieldType]
    );
format_discriminator_reason({property_collision, Property, Member}) ->
    io_lib:format(
        "discriminated union member ~tp already defines a field named ~ts, which collides "
        "with the injected discriminator property",
        [Member, Property]
    );
format_discriminator_reason({duplicate_record_or_struct, Property, Key, Member1, Member2}) ->
    io_lib:format(
        "discriminated union for property ~ts has duplicate record or struct ~tp in ~tp and ~tp",
        [Property, Key, Member1, Member2]
    );
format_discriminator_reason({unused_mapping_entry, Property, Tag, Target}) ->
    io_lib:format(
        "discriminated union router map for property ~ts maps tag ~ts to ~tp, which matches "
        "no union member",
        [Property, Tag, Target]
    );
format_discriminator_reason({ambiguous_mapping_target, Property, Tag, Target}) ->
    io_lib:format(
        "discriminated union router map for property ~ts maps tag ~ts to ~tp, which matches "
        "more than one union member",
        [Property, Tag, Target]
    );
format_discriminator_reason({duplicate_mapping_target, Property, Target, Tag1, Tag2}) ->
    io_lib:format(
        "discriminated union router map for property ~ts maps target ~tp to both ~ts and ~ts",
        [Property, Target, Tag1, Tag2]
    );
format_discriminator_reason({unmapped_member, Property, Member}) ->
    io_lib:format(
        "discriminated union router map for property ~ts has no tag mapping for member ~tp",
        [Property, Member]
    );
format_discriminator_reason({duplicate_tag, Property, Tag, Member1, Member2}) ->
    io_lib:format(
        "discriminated union for property ~ts has duplicate tag ~ts in ~tp and ~tp",
        [Property, Tag, Member1, Member2]
    ).

%% Webhooks are told apart from endpoints by their name key.
-spec check_parameter_location(
    endpoint_spec() | webhook_spec(),
    parameter_input_spec()
) ->
    ok.
check_parameter_location(#{name := WebhookName}, #{in := In}) when
    In =:= path orelse In =:= query
->
    error({parameter_location_not_supported_on_webhook, WebhookName, In});
check_parameter_location(_Endpoint, _ParameterSpec) ->
    ok.

-doc """
Generates a complete OpenAPI 3.1 specification from a list of endpoints.

This function takes a list of endpoint specifications and generates a complete OpenAPI document
with paths, operations, and component schemas.

### Returns
{ok, OpenAPISpec} containing the complete OpenAPI 3.1 document, or {error, Errors} if generation fails
""".
-doc #{
    params =>
        #{
            "Endpoints" =>
                "List of endpoint specifications created with endpoint/2 and with_* functions",
            "MetaData" => "OpenAPI metadata map with title and version"
        }
}.

-spec endpoints_to_openapi(
    MetaData :: openapi_metadata(),
    Endpoints :: [endpoint_spec()]
) ->
    {ok, json:encode_value() | iodata()} | {error, [spectra:error()]}.
endpoints_to_openapi(MetaData, Endpoints) ->
    endpoints_to_openapi(MetaData, Endpoints, []).

-spec endpoints_to_openapi(
    MetaData :: openapi_metadata(),
    Endpoints :: [endpoint_spec()],
    Options :: [openapi_option()]
) ->
    {ok, json:encode_value() | iodata()} | {error, [spectra:error()]}.
endpoints_to_openapi(MetaData, Endpoints, Options) when is_list(Endpoints) ->
    to_openapi(MetaData, Endpoints, [], Options).

-doc """
Generates a complete OpenAPI 3.1 specification from endpoints and webhooks.

Webhooks are emitted under the top-level `webhooks` key, keyed by the event name
given to webhook/2-3. Their schemas share `components/schemas` with the
endpoints, so a type used by both is emitted once.

A global `security` requirement in the metadata is emitted at the top level and
therefore applies to webhook operations too, per OpenAPI - even though its
meaning is inverted there, since it would describe this API authenticating to
the consumer. Give a webhook its own `security` in its Doc map to override that,
or `security => []` to opt it out entirely.

### Returns
{ok, OpenAPISpec} containing the complete OpenAPI 3.1 document, or {error, Errors} if generation fails
""".
-doc #{
    params =>
        #{
            "Endpoints" =>
                "List of endpoint specifications created with endpoint/2 and with_* functions",
            "MetaData" => "OpenAPI metadata map with title and version",
            "Options" => "`pre_encoded` to return the spec as a map instead of JSON",
            "Webhooks" =>
                "List of webhook specifications created with webhook/2-3 and with_* functions"
        }
}.

-spec to_openapi(
    MetaData :: openapi_metadata(),
    Endpoints :: [endpoint_spec()],
    Webhooks :: [webhook_spec()],
    Options :: [openapi_option()]
) ->
    {ok, json:encode_value() | iodata()} | {error, [spectra:error()]}.
to_openapi(MetaData, Endpoints, Webhooks, Options) when
    is_list(Endpoints) andalso is_list(Webhooks)
->
    Config = spectra:get_config(),
    ok = check_webhook_nil_fields(Webhooks, Config),
    try
        spectra_module_types:with_local_cache(Config, fun() ->
            generate_spec(MetaData, Endpoints, Webhooks, Options, Config)
        end)
    catch
        error:{invalid_discriminator, Reason} ->
            raise_badarg({invalid_discriminator, Reason})
    end.

-spec generate_spec(
    openapi_metadata(),
    [endpoint_spec()],
    [webhook_spec()],
    [openapi_option()],
    spectra:sp_config()
) ->
    {ok, json:encode_value() | iodata()} | {error, [spectra:error()]}.
generate_spec(MetaData, Endpoints, Webhooks, Options, Config) ->
    {DirectValueRefs, DirectNullRefs, ParameterRefs, DirectTypes, NullDirectTypes} =
        collect_schema_refs(Endpoints ++ Webhooks, Config),
    ValueRefs = expand_component_refs(DirectValueRefs, DirectTypes, Config),
    NullRefs = expand_component_refs(DirectNullRefs, NullDirectTypes, null_config(Config)),
    MixedRefs = [Ref || Ref <- NullRefs, lists:member(Ref, ValueRefs)],
    NullOnlyRefs = NullRefs -- MixedRefs,
    ParameterOnlyRefs = ParameterRefs -- (ValueRefs ++ NullRefs),
    State0 = init_schema_state(ValueRefs, NullOnlyRefs, MixedRefs, ParameterOnlyRefs, Config),
    OState0 = #openapi_state{schema_state = State0},
    {Paths0, OState1} = generate_path_items(
        endpoint, group_by(path, Endpoints), MixedRefs, Config, OState0
    ),
    {WebhookItems0, OState2} = generate_path_items(
        webhook, group_by(name, Webhooks), MixedRefs, Config, OState1
    ),
    {BodySchemas, TopLevelSchemas, AllSchemas0, State3} = generate_components(
        ValueRefs,
        NullOnlyRefs,
        MixedRefs,
        ParameterOnlyRefs,
        Config,
        OState2#openapi_state.schema_state
    ),
    {Paths, WebhookItems, AllSchemas1, LiftedDocs} = dedup_param_aux_defs(
        Paths0,
        WebhookItems0,
        AllSchemas0,
        TopLevelSchemas,
        OState2#openapi_state.lifted_param_docs,
        spectra_json_schema:get_ref_names(State3)
    ),
    AllSchemas2 = strip_lifted_param_docs(AllSchemas1, BodySchemas, LiftedDocs),
    ComponentsBase =
        case map_size(AllSchemas2) > 0 of
            true -> #{schemas => AllSchemas2};
            false -> #{}
        end,
    ComponentsResult = add_security_schemes(ComponentsBase, MetaData),
    BaseInfo = #{title => maps:get(title, MetaData), version => maps:get(version, MetaData)},
    Info = lists:foldl(
        fun({MetaKey, InfoKey}, Acc) ->
            case maps:get(MetaKey, MetaData, undefined) of
                undefined -> Acc;
                Value -> Acc#{InfoKey => Value}
            end
        end,
        BaseInfo,
        [
            {summary, summary},
            {description, description},
            {terms_of_service, termsOfService},
            {contact, contact},
            {license, license}
        ]
    ),
    BaseSpec = #{
        openapi => <<"3.1.0">>, info => Info, paths => Paths, components => ComponentsResult
    },
    WithWebhooks =
        case map_size(WebhookItems) of
            0 -> BaseSpec;
            _ -> BaseSpec#{webhooks => WebhookItems}
        end,
    WithServers = copy_if_present(servers, MetaData, WithWebhooks),
    OpenAPISpec = copy_if_present(security, MetaData, WithServers),
    spectra:encode(json, ?MODULE, {type, openapi_spec, 0}, OpenAPISpec, Options).

-spec check_webhook_nil_fields([webhook_spec()], spectra:sp_config()) -> ok.
check_webhook_nil_fields(Webhooks, #sp_config{nil_fields = omit}) ->
    case [Name || #{name := Name, nil_fields := null} <- Webhooks] of
        [] -> ok;
        [Name | _] -> raise_badarg({webhook_nil_fields, {omit_setting, Name}})
    end;
check_webhook_nil_fields(_Webhooks, _Config) ->
    ok.

%% A webhook with nil_fields null needs its own payload schema only while the
%% setting leaves missing values out when encoding.
-spec null_payload(endpoint_spec() | webhook_spec(), spectra:sp_config()) -> boolean().
null_payload(#{nil_fields := null}, #sp_config{nil_fields = omit_or_null}) -> true;
null_payload(_Spec, _Config) -> false.

-spec null_config(spectra:sp_config()) -> spectra:sp_config().
null_config(Config) ->
    Config#sp_config{nil_fields = null}.

-spec group_by(path | name, [endpoint_spec() | webhook_spec()]) ->
    #{binary() => [endpoint_spec() | webhook_spec()]}.
group_by(Key, Specs) ->
    lists:foldl(
        fun(Spec, Acc) ->
            GroupKey = maps:get(Key, Spec),
            Group = maps:get(GroupKey, Acc, []),
            Acc#{GroupKey => [Spec | Group]}
        end,
        #{},
        Specs
    ).

-spec init_schema_state(
    [component_ref()],
    [component_ref()],
    [component_ref()],
    [component_ref()],
    spectra:sp_config()
) ->
    spectra_json_schema:schema_state().
init_schema_state(ValueRefs, NullOnlyRefs, MixedRefs, ParameterOnlyRefs, Config) ->
    PlainEntries =
        [{Ref, Config} || Ref <- ValueRefs] ++
            [{Ref, null_config(Config)} || Ref <- NullOnlyRefs],
    {ComponentNames0, UsedNames0} = lists:foldl(
        fun({Ref, RefConfig}, {Names, Used}) ->
            SchemaName = spectra_json_schema:component_ref_name(Ref),
            DefKey = spectra_json_schema:component_def_key(Ref, RefConfig),
            {Names#{DefKey => SchemaName}, Used#{SchemaName => true}}
        end,
        {#{}, #{}},
        PlainEntries
    ),
    {ComponentNames1, UsedNames1} = lists:foldl(
        fun(Ref, {Names, Used}) ->
            SchemaName = nullable_component_name(spectra_json_schema:component_ref_name(Ref)),
            DefKey = spectra_json_schema:component_def_key(Ref, null_config(Config)),
            {Names#{DefKey => SchemaName}, Used#{SchemaName => true}}
        end,
        {ComponentNames0, UsedNames0},
        MixedRefs
    ),
    {ComponentNames2, UsedNames2} = lists:foldl(
        fun(Ref, Acc) ->
            SchemaName = spectra_json_schema:component_ref_name(Ref),
            register_component_name(SchemaName, Ref, parameter_config(Config), Acc)
        end,
        {ComponentNames1, UsedNames1},
        ParameterOnlyRefs
    ),
    spectra_json_schema:new_state(?COMPONENT_PREFIX, ComponentNames2, UsedNames2).

-spec register_component_name(
    binary(),
    component_ref(),
    spectra:sp_config(),
    {#{spectra_json_schema:def_key() => binary()}, #{binary() => true}}
) ->
    {#{spectra_json_schema:def_key() => binary()}, #{binary() => true}}.
register_component_name(SchemaName, Ref, RefConfig, {Names, Used}) ->
    case maps:is_key(SchemaName, Used) of
        true ->
            {Names, Used};
        false ->
            DefKey = spectra_json_schema:component_def_key(Ref, RefConfig),
            {Names#{DefKey => SchemaName}, Used#{SchemaName => true}}
    end.

-spec generate_path_items(
    endpoint | webhook,
    #{binary() => [endpoint_spec() | webhook_spec()]},
    [component_ref()],
    spectra:sp_config(),
    openapi_state()
) ->
    {#{binary() => path_operations()}, openapi_state()}.
generate_path_items(Kind, Groups, MixedRefs, Config, State) ->
    lists:foldl(
        fun({Key, Specs}, {Acc, St}) ->
            {Ops, St1} = generate_path_operations(Kind, Key, Specs, MixedRefs, Config, St),
            {Acc#{Key => Ops}, St1}
        end,
        {#{}, State},
        lists:sort(maps:to_list(Groups))
    ).

-spec generate_path_operations(
    endpoint | webhook,
    binary(),
    [endpoint_spec() | webhook_spec()],
    [component_ref()],
    spectra:sp_config(),
    openapi_state()
) ->
    {path_operations(), openapi_state()}.
generate_path_operations(Kind, Key, Endpoints, MixedRefs, Config, State) ->
    lists:foldl(
        fun(#{method := Method} = Endpoint, {Acc, St}) ->
            case maps:is_key(Method, Acc) of
                true ->
                    raise_badarg({duplicate_operation, Kind, Key, Method});
                false ->
                    {Operation, St1} = generate_operation(Endpoint, MixedRefs, Config, St),
                    {Acc#{Method => Operation}, St1}
            end
        end,
        {#{}, State},
        Endpoints
    ).

-spec generate_operation(
    endpoint_spec() | webhook_spec(),
    [component_ref()],
    spectra:sp_config(),
    openapi_state()
) ->
    {openapi_operation(), openapi_state()}.
generate_operation(Endpoint, MixedRefs, Config, State0) ->
    %% Start with documentation if present
    Operation = maps:get(doc, Endpoint, #{}),

    %% Add responses
    Responses = maps:get(responses, Endpoint, #{}),
    {OperationWithResponses, State1} =
        case maps:size(Responses) > 0 of
            true ->
                {OpenAPIResponsesBinary, StRes} =
                    lists:foldl(
                        fun({K, ResponseSpec}, {NewAcc, St}) ->
                            {Resp, St1} = generate_response(ResponseSpec, Config, St),
                            KeyBin =
                                case K of
                                    Int when is_integer(Int) -> integer_to_binary(Int);
                                    Bin when is_binary(Bin) -> Bin
                                end,
                            {NewAcc#{KeyBin => Resp}, St1}
                        end,
                        {#{}, State0},
                        lists:sort(maps:to_list(Responses))
                    ),
                {Operation#{responses => OpenAPIResponsesBinary}, StRes};
            false ->
                {Operation, State0}
        end,

    {OperationWithBody, State2} =
        case maps:get(request_body, Endpoint, undefined) of
            undefined ->
                {OperationWithResponses, State1};
            RequestBodyRef ->
                {RequestBody, StBody} =
                    case null_payload(Endpoint, Config) of
                        true ->
                            generate_request_body(
                                RequestBodyRef, MixedRefs, null_config(Config), State1
                            );
                        false ->
                            generate_request_body(RequestBodyRef, [], Config, State1)
                    end,
                {OperationWithResponses#{requestBody => RequestBody}, StBody}
        end,

    Parameters = maps:get(parameters, Endpoint, []),
    case Parameters of
        [] ->
            {OperationWithBody, State2};
        _ ->
            {OpenAPIParameters, State3} = lists:mapfoldl(
                fun(P, St) -> generate_parameter(P, Config, St) end,
                State2,
                Parameters
            ),
            {OperationWithBody#{parameters => OpenAPIParameters}, State3}
    end.

-spec generate_response(
    response_spec(), spectra:sp_config(), openapi_state()
) ->
    {openapi_response(), openapi_state()}.
generate_response(#{description := Description} = ResponseSpec, Config, State0) when
    is_binary(Description)
->
    %% Build base response with optional content
    {BaseResponse, State1} =
        case
            {maps:get(schema, ResponseSpec, undefined), maps:get(module, ResponseSpec, undefined)}
        of
            {undefined, _} ->
                %% No schema means header-only response (no content)
                {#{description => Description}, State0};
            {_, undefined} ->
                %% Schema without module should not happen, but handle defensively
                {#{description => Description}, State0};
            {#sp_literal{value = NilValue}, _Module} when
                NilValue =:= nil orelse NilValue =:= undefined
            ->
                {#{description => Description}, State0};
            {Schema, Module} ->
                ModuleTypeInfo = spectra_module_types:get(
                    Module, Config
                ),
                NormalizedSchema = spectra_util:normalize_type_ref(ModuleTypeInfo, Schema),
                {SchemaContent, St1} = body_schema_content(
                    Module, ModuleTypeInfo, NormalizedSchema, [], Config, State0
                ),
                ContentType = maps:get(content_type, ResponseSpec, ?DEFAULT_CONTENT_TYPE),
                {
                    #{
                        description => Description,
                        content => #{ContentType => #{schema => SchemaContent}}
                    },
                    St1
                }
        end,

    %% Add headers if present
    case maps:get(headers, ResponseSpec, #{}) of
        HeadersSpec when map_size(HeadersSpec) =:= 0 ->
            {BaseResponse, State1};
        HeadersSpec ->
            {GeneratedHeaders, State2} =
                lists:foldl(
                    fun({HeaderName, HeaderSpec}, {Acc, St}) ->
                        {Header, StH} = generate_response_header(HeaderSpec, Config, St),
                        {Acc#{HeaderName => Header}, StH}
                    end,
                    {#{}, State1},
                    lists:sort(maps:to_list(HeadersSpec))
                ),
            {BaseResponse#{headers => GeneratedHeaders}, State2}
    end.

-spec copy_if_present(atom(), map(), map()) -> map().
copy_if_present(Key, Source, Target) ->
    case maps:get(Key, Source, undefined) of
        undefined -> Target;
        Value -> Target#{Key => Value}
    end.

-spec add_security_schemes(map(), openapi_metadata()) -> map().
add_security_schemes(Components, MetaData) ->
    case maps:get(security_schemes, MetaData, undefined) of
        undefined -> Components;
        SecuritySchemes -> Components#{securitySchemes => SecuritySchemes}
    end.

-spec generate_response_header(
    response_header_spec(), spectra:sp_config(), openapi_state()
) ->
    {openapi_header(), openapi_state()}.
generate_response_header(#{schema := Schema, module := Module} = HeaderSpec, Config, State) ->
    ModuleTypeInfo = spectra_module_types:get(Module, Config),
    NormalizedSchema = spectra_util:normalize_type_ref(ModuleTypeInfo, Schema),
    {Doc, OpenApiSchema, State1} = lift_doc(
        ModuleTypeInfo, NormalizedSchema, parameter_config(Config), State
    ),
    Base = Doc#{schema => OpenApiSchema},
    {copy_if_present(required, HeaderSpec, Base), State1}.

%% A ref in MixedRefs points to the Nullable copy of its component.
-spec generate_request_body(
    request_body_spec(),
    [component_ref()],
    spectra:sp_config(),
    openapi_state()
) ->
    {openapi_request_body(), openapi_state()}.
generate_request_body(
    #{schema := Schema, module := Module} = RequestBodySpec, MixedRefs, Config, State
) ->
    ModuleTypeInfo = spectra_module_types:get(Module, Config),
    NormalizedSchema = spectra_util:normalize_type_ref(ModuleTypeInfo, Schema),
    {SchemaContent, State1} = body_schema_content(
        Module, ModuleTypeInfo, NormalizedSchema, MixedRefs, Config, State
    ),

    ContentType = maps:get(content_type, RequestBodySpec, ?DEFAULT_CONTENT_TYPE),
    Doc = maps:with([description], type_doc(ModuleTypeInfo, NormalizedSchema, Config)),
    Base = Doc#{required => true, content => #{ContentType => #{schema => SchemaContent}}},
    {Base, State1}.

-spec body_schema_content(
    module(),
    spectra:type_info(),
    spectra:sp_type_or_ref(),
    [component_ref()],
    spectra:sp_config(),
    openapi_state()
) ->
    {openapi_schema(), openapi_state()}.
body_schema_content(Module, _ModuleTypeInfo, {type, Name, Arity}, MixedRefs, _Config, State) ->
    SchemaName = body_component_name(Module, {type, Name, Arity}, MixedRefs),
    {#{'$ref' => <<"#/components/schemas/", SchemaName/binary>>}, State};
body_schema_content(Module, _ModuleTypeInfo, {record, Name}, MixedRefs, _Config, State) ->
    SchemaName = body_component_name(Module, {record, Name}, MixedRefs),
    {#{'$ref' => <<"#/components/schemas/", SchemaName/binary>>}, State};
body_schema_content(
    _Module,
    _ModuleTypeInfo,
    #sp_list{type = #sp_remote_type{mfargs = {ItemMod, ItemName, []}, arity = 0}},
    MixedRefs,
    _Config,
    State
) ->
    ItemSchemaName = body_component_name(ItemMod, {type, ItemName, 0}, MixedRefs),
    {
        #{
            type => <<"array">>,
            items => #{'$ref' => <<"#/components/schemas/", ItemSchemaName/binary>>}
        },
        State
    };
body_schema_content(
    _Module,
    _ModuleTypeInfo,
    #sp_remote_type{mfargs = {RemoteMod, RemoteName, []}, arity = 0},
    MixedRefs,
    _Config,
    State
) ->
    SchemaName = body_component_name(RemoteMod, {type, RemoteName, 0}, MixedRefs),
    {#{'$ref' => <<"#/components/schemas/", SchemaName/binary>>}, State};
body_schema_content(_Module, ModuleTypeInfo, DirectType, _MixedRefs, Config, State) ->
    {InlineSchema, SchemaState1} = spectra_json_schema:to_schema_with_state(
        ModuleTypeInfo, DirectType, Config, State#openapi_state.schema_state
    ),
    {maps:remove('$schema', InlineSchema), State#openapi_state{schema_state = SchemaState1}}.

-spec body_component_name(module(), spectra:sp_type_reference(), [component_ref()]) -> binary().
body_component_name(Module, TypeRef, MixedRefs) ->
    SchemaName = spectra_json_schema:schema_def_name(Module, TypeRef),
    case lists:member({ref, Module, TypeRef}, MixedRefs) of
        true -> nullable_component_name(SchemaName);
        false -> SchemaName
    end.

-spec nullable_component_name(binary()) -> binary().
nullable_component_name(SchemaName) ->
    <<SchemaName/binary, "Nullable">>.

-spec generate_parameter(parameter_spec(), spectra:sp_config(), openapi_state()) ->
    {openapi_parameter(), openapi_state()}.
generate_parameter(
    #{
        name := Name,
        in := In,
        schema := Schema,
        module := Module
    } =
        ParameterSpec,
    Config,
    State
) when
    is_binary(Name)
->
    ModuleTypeInfo = spectra_module_types:get(Module, Config),
    NormalizedSchema = spectra_util:normalize_type_ref(ModuleTypeInfo, Schema),
    Required = maps:get(required, ParameterSpec, false),

    {Doc, OpenApiSchema, State1} = lift_doc(
        ModuleTypeInfo, NormalizedSchema, parameter_config(Config), State
    ),
    {Doc#{name => Name, in => In, required => Required, schema => OpenApiSchema}, State1}.

%% A parameter or header value is never JSON null; `required: false` expresses
%% that it can be left out.
-spec parameter_config(spectra:sp_config()) -> spectra:sp_config().
parameter_config(Config) ->
    Config#sp_config{missing_value_as_null = false}.

%% Moves description and deprecated from the type's inline schema up to the
%% parameter or header, so the OpenAPI output does not state them twice.
-spec lift_doc(
    spectra:type_info(),
    spectra:sp_type_or_ref(),
    spectra:sp_config(),
    openapi_state()
) ->
    {
        #{description => binary(), deprecated => boolean()},
        spectra_json_schema:json_schema(),
        openapi_state()
    }.
lift_doc(ModuleTypeInfo, NormalizedSchema, Config, State) ->
    {InlineSchema, SchemaState1} = spectra_json_schema:to_inline_schema_with_state(
        ModuleTypeInfo, NormalizedSchema, Config, State#openapi_state.schema_state
    ),
    Doc = maps:with([description, deprecated], type_doc(ModuleTypeInfo, NormalizedSchema, Config)),
    DocKeys = maps:keys(Doc),
    OpenApiSchema = maps:without(['$schema' | DocKeys], InlineSchema),
    LiftedDocs1 =
        case {OpenApiSchema, DocKeys} of
            {#{'$ref' := <<"#/components/schemas/", CompName/binary>>}, [_ | _]} ->
                Existing = maps:get(CompName, State#openapi_state.lifted_param_docs, []),
                (State#openapi_state.lifted_param_docs)#{
                    CompName => lists:usort(DocKeys ++ Existing)
                };
            _ ->
                State#openapi_state.lifted_param_docs
        end,
    {
        Doc,
        OpenApiSchema,
        State#openapi_state{schema_state = SchemaState1, lifted_param_docs = LiftedDocs1}
    }.

%% Returns the refs used by bodies, by null webhook payloads and by parameters
%% apart: a component that only parameters use gets the parameter schema, and
%% one that only null payloads use gets the null schema. Also returns direct
%% body types so discriminated unions inside them can be expanded to components.
-spec collect_schema_refs([endpoint_spec() | webhook_spec()], spectra:sp_config()) ->
    {
        [component_ref()],
        [component_ref()],
        [component_ref()],
        [direct_type()],
        [direct_type()]
    }.
collect_schema_refs(Endpoints, Config) ->
    lists:foldl(
        fun(Endpoint, {ValueAcc, NullAcc, ParameterAcc, ValueTypesAcc, NullTypesAcc}) ->
            {ValueRefs, NullRefs, ParameterRefs, ValueTypes, NullTypes} =
                collect_endpoint_schema_refs(Endpoint, Config),
            {
                lists:usort(ValueRefs ++ ValueAcc),
                lists:usort(NullRefs ++ NullAcc),
                lists:usort(ParameterRefs ++ ParameterAcc),
                lists:usort(ValueTypes ++ ValueTypesAcc),
                lists:usort(NullTypes ++ NullTypesAcc)
            }
        end,
        {[], [], [], [], []},
        Endpoints
    ).

-spec collect_endpoint_schema_refs(endpoint_spec() | webhook_spec(), spectra:sp_config()) ->
    {
        [component_ref()],
        [component_ref()],
        [component_ref()],
        [direct_type()],
        [direct_type()]
    }.
collect_endpoint_schema_refs(
    #{responses := Responses, parameters := Parameters} =
        Endpoint,
    Config
) ->
    {ResponseRefs, ResponseDirectTypes} = collect_response_refs(Responses, Config),
    {RequestBodyRefs, RequestDirectTypes} =
        case maps:get(request_body, Endpoint, undefined) of
            undefined ->
                {[], []};
            #{schema := Schema, module := Module} ->
                case classify_body_schema(Schema, Module, Config) of
                    {ref, ModuleTypeRef} ->
                        {[ModuleTypeRef], []};
                    {direct, DirectType} ->
                        {[], [DirectType]};
                    skip ->
                        {[], []}
                end
        end,
    ParameterRefs = collect_parameter_refs(Parameters, Config),

    case null_payload(Endpoint, Config) of
        true ->
            {ResponseRefs, RequestBodyRefs, ParameterRefs, ResponseDirectTypes, RequestDirectTypes};
        false ->
            {
                ResponseRefs ++ RequestBodyRefs,
                [],
                ParameterRefs,
                ResponseDirectTypes ++ RequestDirectTypes,
                []
            }
    end.

-spec collect_response_refs(#{http_status_code() => response_spec()}, spectra:sp_config()) ->
    {[component_ref()], [direct_type()]}.
collect_response_refs(Responses, Config) ->
    maps:fold(
        fun(_StatusCode, ResponseSpec, {RefsAcc, TypesAcc}) ->
            case
                {
                    maps:get(schema, ResponseSpec, undefined),
                    maps:get(module, ResponseSpec, undefined)
                }
            of
                {undefined, _} ->
                    %% Header-only response, no schema reference
                    {RefsAcc, TypesAcc};
                {_, undefined} ->
                    %% Schema without module should not happen
                    {RefsAcc, TypesAcc};
                {Schema, Module} ->
                    case classify_body_schema(Schema, Module, Config) of
                        {ref, ModuleTypeRef} ->
                            {[ModuleTypeRef | RefsAcc], TypesAcc};
                        {direct, DirectType} ->
                            {RefsAcc, [DirectType | TypesAcc]};
                        skip ->
                            {RefsAcc, TypesAcc}
                    end
            end
        end,
        {[], []},
        Responses
    ).

-spec classify_body_schema(atom() | spectra:sp_type_or_ref(), module(), spectra:sp_config()) ->
    {ref, component_ref()} | {direct, direct_type()} | skip.
classify_body_schema(#sp_literal{value = NilValue}, _Module, _Config) when
    NilValue =:= nil orelse NilValue =:= undefined
->
    skip;
classify_body_schema(Schema, Module, Config) ->
    TypeInfo = spectra_module_types:get(Module, Config),
    case spectra_util:normalize_type_ref(TypeInfo, Schema) of
        {type, _, _} = TypeRef ->
            {ref, {ref, Module, TypeRef}};
        {record, _} = TypeRef ->
            {ref, {ref, Module, TypeRef}};
        #sp_list{type = #sp_remote_type{mfargs = {ItemMod, ItemName, []}, arity = 0}} ->
            {ref, {ref, ItemMod, {type, ItemName, 0}}};
        #sp_remote_type{mfargs = {RemoteMod, RemoteName, []}, arity = 0} ->
            {ref, {ref, RemoteMod, {type, RemoteName, 0}}};
        DirectType ->
            {direct, {Module, DirectType}}
    end.

-spec collect_parameter_refs([parameter_spec()], spectra:sp_config()) -> [component_ref()].
collect_parameter_refs(Parameters, Config) ->
    lists:filtermap(
        fun(#{schema := Schema, module := Module}) ->
            case classify_body_schema(Schema, Module, Config) of
                {ref, Ref} -> {true, Ref};
                {direct, _DirectType} -> false;
                skip -> false
            end
        end,
        Parameters
    ).

%% Adds the components that discriminated unions refer to, also through each other.
-spec expand_component_refs([component_ref()], [direct_type()], spectra:sp_config()) ->
    [component_ref()].
expand_component_refs(Refs, DirectTypes, Config) ->
    Discover = fun(Target) ->
        spectra_json_schema:discover_component_refs(Target, Config, ?COMPONENT_PREFIX)
    end,
    expand_component_refs(Refs ++ lists:flatmap(Discover, DirectTypes), Discover, #{}, []).

-spec expand_component_refs(
    [component_ref()],
    fun((component_ref()) -> [component_ref()]),
    #{component_ref() => true},
    [component_ref()]
) -> [component_ref()].
expand_component_refs([], _Discover, _Visited, Acc) ->
    lists:sort(Acc);
expand_component_refs([Ref | Rest], Discover, Visited, Acc) when is_map_key(Ref, Visited) ->
    expand_component_refs(Rest, Discover, Visited, Acc);
expand_component_refs([Ref | Rest], Discover, Visited, Acc) ->
    expand_component_refs(Discover(Ref) ++ Rest, Discover, Visited#{Ref => true}, [Ref | Acc]).

%% NullOnlyRefs get the null schema under their plain name, MixedRefs get it
%% under the Nullable name next to their plain schema.
-spec generate_components(
    [component_ref()],
    [component_ref()],
    [component_ref()],
    [component_ref()],
    spectra:sp_config(),
    spectra_json_schema:schema_state()
) ->
    {
        #{binary() => openapi_schema()},
        #{binary() => openapi_schema()},
        #{binary() => openapi_schema()},
        spectra_json_schema:schema_state()
    }.
generate_components(ValueRefs, NullOnlyRefs, MixedRefs, ParameterOnlyRefs, Config, State0) ->
    ToSchema = fun(Ref, SchemaName, RefConfig, St) ->
        {Schema, St1} = spectra_json_schema:to_component_schema(Ref, SchemaName, RefConfig, St),
        {maps:remove('$schema', Schema), St1}
    end,
    AddComponent = fun({Ref, SchemaName, RefConfig}, {Acc, Seen, St}) ->
        {Schema, St1} = ToSchema(Ref, SchemaName, RefConfig, St),
        case Seen of
            #{SchemaName := {ExistingSchema, ExistingRef}} ->
                CombinedDefs = maps:merge(
                    spectra_json_schema:get_defs(St1), Acc#{SchemaName => ExistingSchema}
                ),
                case schemas_equivalent(ExistingSchema, Schema, CombinedDefs) of
                    true ->
                        {Acc, Seen, St};
                    false ->
                        raise_badarg(
                            {schema_name_clash, SchemaName, format_clash_ref(ExistingRef),
                                format_clash_ref(Ref)}
                        )
                end;
            #{} ->
                {Acc#{SchemaName => Schema}, Seen#{SchemaName => {Schema, Ref}}, St1}
        end
    end,
    {Plain, _Seen, State1} = lists:foldl(
        AddComponent,
        {#{}, #{}, State0},
        [{Ref, spectra_json_schema:component_ref_name(Ref), Config} || Ref <- ValueRefs] ++
            [
                {Ref, spectra_json_schema:component_ref_name(Ref), null_config(Config)}
             || Ref <- NullOnlyRefs
            ]
    ),
    NullableEntries = [
        {Ref, nullable_component_name(spectra_json_schema:component_ref_name(Ref)),
            null_config(Config)}
     || Ref <- MixedRefs
    ],
    _ = [
        raise_badarg({webhook_nil_fields, {name_clash, SchemaName}})
     || {_, SchemaName, _} <- NullableEntries, is_map_key(SchemaName, Plain)
    ],
    {BodySchemas, _NullableSeen, State2} = lists:foldl(
        AddComponent, {Plain, #{}, State1}, NullableEntries
    ),
    {TopLevelSchemas, State3} = lists:foldl(
        fun(Ref, {Acc, St}) ->
            SchemaName = spectra_json_schema:component_ref_name(Ref),
            case maps:is_key(SchemaName, Acc) of
                true ->
                    {Acc, St};
                false ->
                    {Schema, St1} = ToSchema(Ref, SchemaName, parameter_config(Config), St),
                    {Acc#{SchemaName => Schema}, St1}
            end
        end,
        {BodySchemas, State2},
        ParameterOnlyRefs
    ),
    AllSchemas = maps:merge(spectra_json_schema:get_defs(State3), TopLevelSchemas),
    {BodySchemas, TopLevelSchemas, AllSchemas, State3}.

-spec format_clash_ref(component_ref()) -> {module(), term()}.
format_clash_ref({ref, Module, TypeRef}) ->
    {Module, TypeRef};
format_clash_ref({tagged, SchemaName, _Property, _Tag, Module, TypeRef}) ->
    {Module, {tagged, SchemaName, TypeRef}}.

-spec schemas_equivalent(dynamic(), dynamic(), #{binary() => openapi_schema()}) -> boolean().
schemas_equivalent(A, B, Defs) ->
    schemas_equivalent(A, B, Defs, #{}).

-spec schemas_equivalent(
    dynamic(), dynamic(), #{binary() => openapi_schema()}, #{{binary(), binary()} => true}
) ->
    boolean().
schemas_equivalent(A, A, _Defs, _Assumed) ->
    true;
schemas_equivalent(A, B, Defs, Assumed) when is_map(A), is_map(B) ->
    case {extract_component_ref(A), extract_component_ref(B)} of
        {{ok, KeyA, NameA}, {ok, KeyB, NameB}} ->
            Pair = {NameA, NameB},
            RefsEq =
                case Assumed of
                    #{Pair := true} ->
                        true;
                    #{} ->
                        case {Defs, Defs} of
                            {#{NameA := DefA}, #{NameB := DefB}} ->
                                schemas_equivalent(DefA, DefB, Defs, Assumed#{Pair => true});
                            _ ->
                                false
                        end
                end,
            RefsEq andalso
                schemas_equivalent(maps:remove(KeyA, A), maps:remove(KeyB, B), Defs, Assumed);
        _ ->
            KeysA = lists:sort(maps:keys(A)),
            KeysB = lists:sort(maps:keys(B)),
            KeysA =:= KeysB andalso
                lists:all(
                    fun(K) -> schemas_equivalent(maps:get(K, A), maps:get(K, B), Defs, Assumed) end,
                    KeysA
                )
    end;
schemas_equivalent(A, B, Defs, Assumed) when is_list(A), is_list(B), length(A) =:= length(B) ->
    lists:all(
        fun({ElemA, ElemB}) -> schemas_equivalent(ElemA, ElemB, Defs, Assumed) end,
        lists:zip(A, B)
    );
schemas_equivalent(_A, _B, _Defs, _Assumed) ->
    false.

-spec extract_component_ref(map()) -> {ok, '$ref' | binary(), binary()} | error.
extract_component_ref(#{'$ref' := <<"#/components/schemas/", Name/binary>>}) ->
    {ok, '$ref', Name};
extract_component_ref(#{<<"$ref">> := <<"#/components/schemas/", Name/binary>>}) ->
    {ok, <<"$ref">>, Name};
extract_component_ref(_) ->
    error.

-spec dedup_param_aux_defs(
    #{binary() => path_operations()},
    openapi_webhooks(),
    #{binary() => openapi_schema()},
    #{binary() => openapi_schema()},
    #{binary() => [description | deprecated]},
    #{spectra_json_schema:def_key() => binary()}
) ->
    {
        #{binary() => path_operations()},
        openapi_webhooks(),
        #{binary() => openapi_schema()},
        #{binary() => [description | deprecated]}
    }.
dedup_param_aux_defs(Paths, Webhooks, AllSchemas, TopLevelSchemas, LiftedDocs, RefNames) ->
    {RewriteMap, KeepSchemas} = maps:fold(
        fun
            ({RefKey, {NilFields, false, UnknownFields}}, AuxName, {RMap, Schemas}) when
                not is_map_key(AuxName, TopLevelSchemas)
            ->
                case {Schemas, RefNames} of
                    {#{AuxName := AuxSchema}, #{
                        {RefKey, {NilFields, true, UnknownFields}} := PrimaryName
                    }} when
                        PrimaryName =/= AuxName
                    ->
                        case Schemas of
                            #{PrimaryName := PrimarySchema} ->
                                case schemas_equivalent(AuxSchema, PrimarySchema, Schemas) of
                                    true ->
                                        OldRef = <<"#/components/schemas/", AuxName/binary>>,
                                        NewRef = <<"#/components/schemas/", PrimaryName/binary>>,
                                        {RMap#{OldRef => NewRef}, maps:remove(AuxName, Schemas)};
                                    false ->
                                        {RMap, Schemas}
                                end;
                            #{} ->
                                {RMap, Schemas}
                        end;
                    _ ->
                        {RMap, Schemas}
                end;
            (_Key, _Val, Acc) ->
                Acc
        end,
        {#{}, AllSchemas},
        RefNames
    ),
    case map_size(RewriteMap) of
        0 ->
            {Paths, Webhooks, KeepSchemas, LiftedDocs};
        _ ->
            NewLiftedDocs = maps:fold(
                fun(CompName, DocKeys, Acc) ->
                    Ref = <<"#/components/schemas/", CompName/binary>>,
                    TargetName =
                        case RewriteMap of
                            #{Ref := <<"#/components/schemas/", NewName/binary>>} -> NewName;
                            #{} -> CompName
                        end,
                    Existing = maps:get(TargetName, Acc, []),
                    Acc#{TargetName => lists:usort(DocKeys ++ Existing)}
                end,
                #{},
                LiftedDocs
            ),
            {
                spectra_json_schema:rewrite_schema_refs(Paths, RewriteMap),
                spectra_json_schema:rewrite_schema_refs(Webhooks, RewriteMap),
                spectra_json_schema:rewrite_schema_refs(KeepSchemas, RewriteMap),
                NewLiftedDocs
            }
    end.

-spec strip_lifted_param_docs(
    #{binary() => openapi_schema()},
    #{binary() => openapi_schema()},
    #{binary() => [description | deprecated]}
) ->
    #{binary() => openapi_schema()}.
strip_lifted_param_docs(AllSchemas, BodySchemas, LiftedDocs) ->
    maps:fold(
        fun(CompName, DocKeys, Acc) ->
            case {maps:is_key(CompName, BodySchemas), Acc} of
                {false, #{CompName := Schema}} when is_map(Schema) ->
                    Acc#{CompName => maps:without(DocKeys, Schema)};
                _ ->
                    Acc
            end
        end,
        AllSchemas,
        LiftedDocs
    ).

-spec type_doc(spectra:type_info(), spectra:sp_type_or_ref(), spectra:sp_config()) ->
    spectra:type_doc().
type_doc(TypeInfo, {type, Name, Arity} = TypeRef, Config) ->
    Key = {spectra_type_info:get_module(TypeInfo), TypeRef},
    sp_type_doc(
        TypeInfo,
        spectra_type_info:get_type(TypeInfo, Name, Arity),
        Config,
        #{Key => true}
    );
type_doc(TypeInfo, {record, Name} = TypeRef, Config) ->
    Key = {spectra_type_info:get_module(TypeInfo), TypeRef},
    sp_type_doc(
        TypeInfo,
        spectra_type_info:get_record(TypeInfo, Name),
        Config,
        #{Key => true}
    );
type_doc(TypeInfo, Type, Config) ->
    sp_type_doc(TypeInfo, Type, Config, #{}).

-spec sp_type_doc(spectra:type_info(), spectra:sp_type(), spectra:sp_config(), map()) ->
    spectra:type_doc().
sp_type_doc(TypeInfo, #sp_user_type_ref{type_name = Name, arity = Arity} = Ref, Config, Visited) ->
    Module = spectra_type_info:get_module(TypeInfo),
    Key = {Module, {type, Name, Arity}},
    Underlying =
        case maps:is_key(Key, Config#sp_config.codecs) orelse maps:is_key(Key, Visited) of
            true ->
                #{};
            false ->
                sp_type_doc(
                    TypeInfo,
                    spectra_type_info:get_type(TypeInfo, Name, Arity),
                    Config,
                    Visited#{Key => true}
                )
        end,
    maps:merge(Underlying, own_type_doc(Ref));
sp_type_doc(TypeInfo, #sp_rec_ref{record_name = Name} = Ref, Config, Visited) ->
    Module = spectra_type_info:get_module(TypeInfo),
    Key = {Module, {record, Name}},
    Underlying =
        case maps:is_key(Key, Config#sp_config.codecs) orelse maps:is_key(Key, Visited) of
            true ->
                #{};
            false ->
                sp_type_doc(
                    TypeInfo,
                    spectra_type_info:get_record(TypeInfo, Name),
                    Config,
                    Visited#{Key => true}
                )
        end,
    maps:merge(Underlying, own_type_doc(Ref));
sp_type_doc(
    _TypeInfo, #sp_remote_type{mfargs = {Mod, Name, _}, arity = Arity} = Ref, Config, Visited
) ->
    Key = {Mod, {type, Name, Arity}},
    Underlying =
        case maps:is_key(Key, Config#sp_config.codecs) orelse maps:is_key(Key, Visited) of
            true ->
                #{};
            false ->
                RemoteTypeInfo = spectra_module_types:get(Mod, Config),
                sp_type_doc(
                    RemoteTypeInfo,
                    spectra_type_info:get_type(RemoteTypeInfo, Name, Arity),
                    Config,
                    Visited#{Key => true}
                )
        end,
    maps:merge(Underlying, own_type_doc(Ref));
sp_type_doc(TypeInfo, #sp_type_with_variables{type = Inner} = Type, Config, Visited) ->
    Underlying = sp_type_doc(TypeInfo, Inner, Config, Visited),
    maps:merge(Underlying, own_type_doc(Type));
sp_type_doc(TypeInfo, #sp_union{types = Types} = Union, Config, Visited) ->
    Underlying =
        case
            lists:partition(
                fun
                    (#sp_literal{value = V}) when V =:= undefined orelse V =:= nil -> true;
                    (_) -> false
                end,
                Types
            )
        of
            {[_ | _], [SingleType]} -> sp_type_doc(TypeInfo, SingleType, Config, Visited);
            _ -> #{}
        end,
    maps:merge(Underlying, own_type_doc(Union));
sp_type_doc(_TypeInfo, Type, _Config, _Visited) ->
    own_type_doc(Type).

-spec own_type_doc(spectra:sp_type()) -> spectra:type_doc().
own_type_doc(Type) ->
    case spectra_type:get_meta(Type) of
        #{doc := Doc} -> maps:remove(examples_function, Doc);
        _ -> #{}
    end.
