-module(spectra_json_schema_doc_test).

-export([fn_user_examples/0, pending_fn_user_examples/0]).

-include_lib("eunit/include/eunit.hrl").

-compile([nowarn_unused_type, nowarn_unused_record]).

-spectra(#{
    title => <<"User ID">>,
    description => <<"Unique identifier for users in the system">>,
    examples => [1, 2, 100, 42]
}).
-type user_id() :: pos_integer().

-spectra(#{
    title => <<"User Status">>,
    description => <<"Current status of the user account">>,
    examples => [active, inactive]
}).
-type status() :: active | inactive | pending.

-spectra(#{
    title => <<"Email Address">>,
    description => <<"User's email address in standard format">>
}).
-type email() :: binary().

-type age() :: non_neg_integer().

-type simple_type() :: integer().

-spectra(#{
    title => <<"User Record">>,
    description => <<"A user in the system">>,
    examples => [
        {user, 1, <<"Alice">>, active},
        {user, 42, <<"Bob">>, inactive}
    ]
}).
-record(user, {
    id :: user_id(),
    name :: binary(),
    status :: status()
}).

-record(simple_record, {
    value :: integer()
}).

%% Test that record references include documentation from the record
-type user_ref() :: #user{}.

%% Test a type with its own -spectra attribute that references a record
-spectra(#{
    title => <<"Active User">>,
    description => <<"A user that is currently active in the system">>,
    examples => [
        {user, 99, <<"Charlie">>, active}
    ]
}).
-type active_user() :: #user{}.

-type narrowed_user() :: #user{id :: 1..100, status :: active | inactive}.

-type active_only_user() :: #user{status :: active}.

-spectra(#{
    title => <<"Strictly Active User">>,
    examples => [{user, 99, <<"Charlie">>, active}]
}).
-type strictly_active_user() :: #user{status :: active}.

-record(untyped_contact, {email}).
-type documented_contact() :: #untyped_contact{email :: email()}.

-spectra(#{examples => [{v, 1, active}]}).
-record(v, {id :: integer(), status :: active | inactive}).
-type inner_v() :: #v{status :: inactive}.
-spectra(#{examples => [{v, 2, inactive}]}).
-type outer_v() :: inner_v().
-type either_v() :: #v{status :: active} | #v{status :: inactive}.

-spectra(#{examples => [{user, 99, <<"Charlie">>, inactive}]}).
-type invalid_own_examples_user() :: #user{status :: active}.

-spectra(#{
    title => <<"Fn User">>,
    examples_function => {?MODULE, fn_user_examples, []}
}).
-record(fn_user, {id :: pos_integer(), status :: status()}).
-type active_fn_user() :: #fn_user{status :: active}.
-type pending_fn_user() :: #fn_user{status :: pending}.
-spectra(#{examples_function => {?MODULE, pending_fn_user_examples, []}}).
-type outer_pending_fn_user() :: pending_fn_user().

fn_user_examples() ->
    [{fn_user, 1, active}, {fn_user, 2, inactive}].

pending_fn_user_examples() ->
    [{fn_user, 3, pending}].

validate_with_python(Schema) ->
    json_schema_validator_helper:validate_or_skip(Schema).

doc_basic_test() ->
    SchemaJson = spectra:schema(json_schema, ?MODULE, {type, user_id, 0}),
    Schema = json:decode(iolist_to_binary(SchemaJson)),
    ?assertEqual(
        #{
            <<"$schema">> => <<"https://json-schema.org/draft/2020-12/schema">>,
            <<"type">> => <<"integer">>,
            <<"minimum">> => 1,
            <<"title">> => <<"User ID">>,
            <<"description">> => <<"Unique identifier for users in the system">>,
            <<"examples">> => [1, 2, 100, 42]
        },
        Schema
    ),
    validate_with_python(Schema).

doc_with_enum_test() ->
    SchemaJson = spectra:schema(json_schema, ?MODULE, {type, status, 0}),
    Schema = json:decode(iolist_to_binary(SchemaJson)),
    ?assertEqual(
        #{
            <<"$schema">> => <<"https://json-schema.org/draft/2020-12/schema">>,
            <<"type">> => <<"string">>,
            <<"enum">> => [<<"active">>, <<"inactive">>, <<"pending">>],
            <<"title">> => <<"User Status">>,
            <<"description">> => <<"Current status of the user account">>,
            <<"examples">> => [<<"active">>, <<"inactive">>]
        },
        Schema
    ),
    validate_with_python(Schema).

doc_with_string_test() ->
    SchemaJson = spectra:schema(json_schema, ?MODULE, {type, email, 0}),
    Schema = json:decode(iolist_to_binary(SchemaJson)),
    ?assertEqual(
        #{
            <<"$schema">> => <<"https://json-schema.org/draft/2020-12/schema">>,
            <<"type">> => <<"string">>,
            <<"title">> => <<"Email Address">>,
            <<"description">> => <<"User's email address in standard format">>
        },
        Schema
    ),
    validate_with_python(Schema).

no_doc_test() ->
    SchemaJson = spectra:schema(json_schema, ?MODULE, {type, simple_type, 0}),
    Schema = json:decode(iolist_to_binary(SchemaJson)),
    ?assertEqual(
        #{
            <<"$schema">> => <<"https://json-schema.org/draft/2020-12/schema">>,
            <<"type">> => <<"integer">>
        },
        Schema
    ),
    validate_with_python(Schema).

record_doc_test() ->
    SchemaJson = spectra:schema(json_schema, ?MODULE, {record, user}),
    Schema = json:decode(iolist_to_binary(SchemaJson)),

    ?assertMatch(
        #{
            <<"$schema">> := <<"https://json-schema.org/draft/2020-12/schema">>,
            <<"type">> := <<"object">>,
            <<"title">> := <<"User Record">>,
            <<"description">> := <<"A user in the system">>,
            <<"properties">> := #{
                <<"id">> := _,
                <<"name">> := _,
                <<"status">> := _
            },
            <<"examples">> := [
                #{<<"id">> := 1, <<"name">> := <<"Alice">>, <<"status">> := <<"active">>},
                #{<<"id">> := 42, <<"name">> := <<"Bob">>, <<"status">> := <<"inactive">>}
            ]
        },
        Schema
    ),

    validate_with_python(Schema).

record_no_doc_test() ->
    SchemaJson = spectra:schema(json_schema, ?MODULE, {record, simple_record}),
    Schema = json:decode(iolist_to_binary(SchemaJson)),

    %% Check the exact schema - no title, no description, just the required fields
    ?assertEqual(
        #{
            <<"$schema">> => <<"https://json-schema.org/draft/2020-12/schema">>,
            <<"type">> => <<"object">>,
            <<"properties">> => #{
                <<"value">> => #{
                    <<"type">> => <<"integer">>
                }
            },
            <<"required">> => [<<"value">>]
        },
        Schema
    ),

    validate_with_python(Schema).

record_ref_doc_test() ->
    SchemaJson = spectra:schema(json_schema, ?MODULE, {type, user_ref, 0}),
    Schema = json:decode(iolist_to_binary(SchemaJson)),

    %% The schema should include the doc metadata from the user record
    ?assertMatch(
        #{
            <<"$schema">> := <<"https://json-schema.org/draft/2020-12/schema">>,
            <<"type">> := <<"object">>,
            <<"title">> := <<"User Record">>,
            <<"description">> := <<"A user in the system">>,
            <<"properties">> := #{
                <<"id">> := _,
                <<"name">> := _,
                <<"status">> := _
            },
            <<"examples">> := [
                #{<<"id">> := 1, <<"name">> := <<"Alice">>, <<"status">> := <<"active">>},
                #{<<"id">> := 42, <<"name">> := <<"Bob">>, <<"status">> := <<"inactive">>}
            ]
        },
        Schema
    ),

    validate_with_python(Schema).

%% Test that a type's own -spectra attribute takes precedence over the record's
record_ref_with_own_doc_test() ->
    SchemaJson = spectra:schema(json_schema, ?MODULE, {type, active_user, 0}),
    Schema = json:decode(iolist_to_binary(SchemaJson)),

    %% The schema should use the type's own documentation, not the record's
    ?assertMatch(
        #{
            <<"$schema">> := <<"https://json-schema.org/draft/2020-12/schema">>,
            <<"type">> := <<"object">>,
            <<"title">> := <<"Active User">>,
            <<"description">> := <<"A user that is currently active in the system">>,
            <<"properties">> := #{
                <<"id">> := _,
                <<"name">> := _,
                <<"status">> := _
            },
            <<"examples">> := [
                #{<<"id">> := 99, <<"name">> := <<"Charlie">>, <<"status">> := <<"active">>}
            ]
        },
        Schema
    ),

    validate_with_python(Schema).

%% Test passing sp_rec{} directly to to_schema
record_sp_rec_direct_test() ->
    TypeInfo = spectra_test_util:get_module_types(?MODULE),
    {ok, UserRec} = spectra_type_info:find_record(TypeInfo, user),
    SchemaJson = spectra:schema(json_schema, TypeInfo, UserRec),
    Schema = json:decode(iolist_to_binary(SchemaJson)),

    %% Should include documentation from the record
    ?assertMatch(
        #{
            <<"$schema">> := <<"https://json-schema.org/draft/2020-12/schema">>,
            <<"type">> := <<"object">>,
            <<"title">> := <<"User Record">>,
            <<"description">> := <<"A user in the system">>,
            <<"properties">> := #{
                <<"id">> := _,
                <<"name">> := _,
                <<"status">> := _
            }
        },
        Schema
    ),

    validate_with_python(Schema).

%% Test passing sp_rec_ref{} directly to to_schema
record_sp_rec_ref_direct_test() ->
    TypeInfo = spectra_test_util:get_module_types(?MODULE),
    % Get the user_ref type which is #sp_rec_ref{}
    UserRefType = spectra_type_info:get_type(TypeInfo, user_ref, 0),
    SchemaJson = spectra:schema(json_schema, TypeInfo, UserRefType),
    Schema = json:decode(iolist_to_binary(SchemaJson)),

    %% Should include documentation from the resolved record
    ?assertMatch(
        #{
            <<"$schema">> := <<"https://json-schema.org/draft/2020-12/schema">>,
            <<"type">> := <<"object">>,
            <<"title">> := <<"User Record">>,
            <<"description">> := <<"A user in the system">>,
            <<"properties">> := #{
                <<"id">> := _,
                <<"name">> := _,
                <<"status">> := _
            }
        },
        Schema
    ),

    validate_with_python(Schema).

record_ref_compatible_narrowing_keeps_base_doc_test() ->
    SchemaJson = spectra:schema(json_schema, ?MODULE, {type, narrowed_user, 0}),
    Schema = json:decode(iolist_to_binary(SchemaJson)),
    ?assertEqual(
        #{
            <<"$schema">> => <<"https://json-schema.org/draft/2020-12/schema">>,
            <<"type">> => <<"object">>,
            <<"title">> => <<"User Record">>,
            <<"description">> => <<"A user in the system">>,
            <<"properties">> => #{
                <<"id">> => #{
                    <<"type">> => <<"integer">>, <<"minimum">> => 1, <<"maximum">> => 100
                },
                <<"name">> => #{<<"type">> => <<"string">>},
                <<"status">> => #{
                    <<"type">> => <<"string">>,
                    <<"enum">> => [<<"active">>, <<"inactive">>]
                }
            },
            <<"required">> => [<<"id">>, <<"name">>, <<"status">>],
            <<"examples">> => [
                #{<<"id">> => 1, <<"name">> => <<"Alice">>, <<"status">> => <<"active">>},
                #{<<"id">> => 42, <<"name">> => <<"Bob">>, <<"status">> => <<"inactive">>}
            ]
        },
        Schema
    ),
    validate_with_python(Schema).

record_ref_narrowing_filters_base_examples_test() ->
    SchemaJson = spectra:schema(json_schema, ?MODULE, {type, active_only_user, 0}),
    Schema = json:decode(iolist_to_binary(SchemaJson)),
    ?assertEqual(
        #{
            <<"$schema">> => <<"https://json-schema.org/draft/2020-12/schema">>,
            <<"type">> => <<"object">>,
            <<"title">> => <<"User Record">>,
            <<"description">> => <<"A user in the system">>,
            <<"properties">> => #{
                <<"id">> => #{
                    <<"type">> => <<"integer">>,
                    <<"minimum">> => 1,
                    <<"title">> => <<"User ID">>,
                    <<"description">> => <<"Unique identifier for users in the system">>,
                    <<"examples">> => [1, 2, 100, 42]
                },
                <<"name">> => #{<<"type">> => <<"string">>},
                <<"status">> => #{<<"enum">> => [<<"active">>]}
            },
            <<"required">> => [<<"id">>, <<"name">>, <<"status">>],
            <<"examples">> => [
                #{<<"id">> => 1, <<"name">> => <<"Alice">>, <<"status">> => <<"active">>}
            ]
        },
        Schema
    ),
    validate_with_python(Schema).

record_ref_outer_alias_overrides_filtered_base_examples_test() ->
    InnerJson = spectra:schema(json_schema, ?MODULE, {type, inner_v, 0}),
    InnerSchema = json:decode(iolist_to_binary(InnerJson)),
    ?assertNot(maps:is_key(<<"examples">>, InnerSchema)),
    ?assertMatch(
        #{<<"properties">> := #{<<"status">> := #{<<"enum">> := [<<"inactive">>]}}},
        InnerSchema
    ),
    validate_with_python(InnerSchema),

    OuterJson = spectra:schema(json_schema, ?MODULE, {type, outer_v, 0}),
    OuterSchema = json:decode(iolist_to_binary(OuterJson)),
    ?assertEqual(
        #{
            <<"$schema">> => <<"https://json-schema.org/draft/2020-12/schema">>,
            <<"type">> => <<"object">>,
            <<"properties">> => #{
                <<"id">> => #{<<"type">> => <<"integer">>},
                <<"status">> => #{<<"enum">> => [<<"inactive">>]}
            },
            <<"required">> => [<<"id">>, <<"status">>],
            <<"examples">> => [
                #{<<"id">> => 2, <<"status">> => <<"inactive">>}
            ]
        },
        OuterSchema
    ),
    validate_with_python(OuterSchema).

record_ref_union_of_narrowed_records_test() ->
    SchemaJson = spectra:schema(json_schema, ?MODULE, {type, either_v, 0}),
    Schema = json:decode(iolist_to_binary(SchemaJson)),
    ?assertEqual(
        #{
            <<"$schema">> => <<"https://json-schema.org/draft/2020-12/schema">>,
            <<"anyOf">> => [
                #{
                    <<"type">> => <<"object">>,
                    <<"properties">> => #{
                        <<"id">> => #{<<"type">> => <<"integer">>},
                        <<"status">> => #{<<"enum">> => [<<"active">>]}
                    },
                    <<"required">> => [<<"id">>, <<"status">>],
                    <<"examples">> => [
                        #{<<"id">> => 1, <<"status">> => <<"active">>}
                    ]
                },
                #{
                    <<"type">> => <<"object">>,
                    <<"properties">> => #{
                        <<"id">> => #{<<"type">> => <<"integer">>},
                        <<"status">> => #{<<"enum">> => [<<"inactive">>]}
                    },
                    <<"required">> => [<<"id">>, <<"status">>]
                }
            ]
        },
        Schema
    ),
    validate_with_python(Schema).

record_ref_narrowing_examples_function_test() ->
    ActiveJson = spectra:schema(json_schema, ?MODULE, {type, active_fn_user, 0}),
    ActiveSchema = json:decode(iolist_to_binary(ActiveJson)),
    ?assertMatch(
        #{
            <<"title">> := <<"Fn User">>,
            <<"examples">> := [#{<<"id">> := 1, <<"status">> := <<"active">>}]
        },
        ActiveSchema
    ),
    validate_with_python(ActiveSchema),

    PendingJson = spectra:schema(json_schema, ?MODULE, {type, pending_fn_user, 0}),
    PendingSchema = json:decode(iolist_to_binary(PendingJson)),
    ?assertMatch(#{<<"title">> := <<"Fn User">>}, PendingSchema),
    ?assertNot(maps:is_key(<<"examples">>, PendingSchema)),
    validate_with_python(PendingSchema),

    OuterJson = spectra:schema(json_schema, ?MODULE, {type, outer_pending_fn_user, 0}),
    OuterSchema = json:decode(iolist_to_binary(OuterJson)),
    ?assertMatch(
        #{
            <<"title">> := <<"Fn User">>,
            <<"examples">> := [#{<<"id">> := 3, <<"status">> := <<"pending">>}]
        },
        OuterSchema
    ),
    validate_with_python(OuterSchema).

record_ref_narrowing_rejects_invalid_own_examples_test() ->
    ?assertError(
        {invalid_example, _, _, _},
        spectra:schema(json_schema, ?MODULE, {type, invalid_own_examples_user, 0}, [pre_encoded])
    ).

record_ref_narrowing_with_own_examples_succeeds_test() ->
    SchemaJson = spectra:schema(json_schema, ?MODULE, {type, strictly_active_user, 0}),
    Schema = json:decode(iolist_to_binary(SchemaJson)),
    ?assertEqual(
        #{
            <<"$schema">> => <<"https://json-schema.org/draft/2020-12/schema">>,
            <<"type">> => <<"object">>,
            <<"title">> => <<"Strictly Active User">>,
            <<"description">> => <<"A user in the system">>,
            <<"properties">> => #{
                <<"id">> => #{
                    <<"type">> => <<"integer">>,
                    <<"minimum">> => 1,
                    <<"title">> => <<"User ID">>,
                    <<"description">> => <<"Unique identifier for users in the system">>,
                    <<"examples">> => [1, 2, 100, 42]
                },
                <<"name">> => #{<<"type">> => <<"string">>},
                <<"status">> => #{<<"enum">> => [<<"active">>]}
            },
            <<"required">> => [<<"id">>, <<"name">>, <<"status">>],
            <<"examples">> => [
                #{<<"id">> => 99, <<"name">> => <<"Charlie">>, <<"status">> => <<"active">>}
            ]
        },
        Schema
    ),
    validate_with_python(Schema).

record_ref_override_with_documented_field_type_test() ->
    SchemaJson = spectra:schema(json_schema, ?MODULE, {type, documented_contact, 0}),
    Schema = json:decode(iolist_to_binary(SchemaJson)),
    ?assertEqual(
        #{
            <<"$schema">> => <<"https://json-schema.org/draft/2020-12/schema">>,
            <<"type">> => <<"object">>,
            <<"properties">> => #{
                <<"email">> => #{
                    <<"type">> => <<"string">>,
                    <<"title">> => <<"Email Address">>,
                    <<"description">> => <<"User's email address in standard format">>
                }
            },
            <<"required">> => [<<"email">>]
        },
        Schema
    ),
    validate_with_python(Schema).
