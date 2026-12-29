-module(record_type_alias_test).

-include_lib("eunit/include/eunit.hrl").

-include("../include/spectra.hrl").
-include("../include/spectra_internal.hrl").

-compile([nowarn_unused_type, nowarn_unused_record]).

-record(person, {name :: string(), age :: integer()}).
-record(address, {street :: string(), city :: string()}).
-record(readme_user, {name, age, role}).
-record(opt_rec, {id :: integer(), note :: string() | undefined}).
-record(defaulted, {
    first_name = <<"anon">>,
    score = 0 :: integer(),
    secret = <<"x">> :: binary()
}).

-type person_alias() :: #person{name :: string(), age :: integer()}.
-type address_alias() :: #address{street :: string(), city :: string()}.
-type person_new_age() :: #person{age :: non_neg_integer()}.
-type person_optional_age() :: #person{age :: integer() | undefined}.
-type person_t() :: #person{}.
-type readme_role() :: admin | member.
-type readme_user() :: #readme_user{
    name :: binary(),
    age :: non_neg_integer(),
    role :: readme_role()
}.
-type opt_rec_required_note() :: #opt_rec{note :: string()}.
-spectra(#{field_aliases => #{first_name => <<"firstName">>}, only => [first_name, score]}).
-type defaulted_view() :: #defaulted{
    first_name :: binary(),
    score :: non_neg_integer(),
    secret :: nonempty_binary()
}.

json_encode(TypeRef, Data) ->
    spectra:encode(json, ?MODULE, TypeRef, Data, [pre_encoded]).

json_decode(TypeRef, Data) ->
    spectra:decode(json, ?MODULE, TypeRef, Data, [pre_decoded]).

type_in_form_test() ->
    TypeInfo = spectra_abstract_code:types_in_module(?MODULE),

    PersonAliasType = spectra_type_info:get_type(TypeInfo, person_alias, 0),
    ?assertMatch(
        #sp_rec_ref{
            record_name = person,
            field_types =
                [
                    {name, #sp_simple_type{type = string}},
                    {age, #sp_simple_type{type = integer}}
                ]
        },
        PersonAliasType
    ),

    AddressAliasType = spectra_type_info:get_type(TypeInfo, address_alias, 0),
    ?assertMatch(
        #sp_rec_ref{
            record_name = address,
            field_types =
                [
                    {street, #sp_simple_type{type = string}},
                    {city, #sp_simple_type{type = string}}
                ]
        },
        AddressAliasType
    ),

    PersonNewAgeType = spectra_type_info:get_type(TypeInfo, person_new_age, 0),
    ?assertMatch(
        #sp_rec_ref{
            record_name = person,
            field_types = [{age, #sp_simple_type{type = non_neg_integer}}]
        },
        PersonNewAgeType
    ),

    PersonTType = spectra_type_info:get_type(TypeInfo, person_t, 0),
    ?assertMatch(#sp_rec_ref{record_name = person, field_types = []}, PersonTType).

to_json_person_record_test() ->
    Person = #person{name = "John", age = 30},
    ?assertEqual(
        {ok, #{<<"name">> => <<"John">>, <<"age">> => 30}}, json_encode({record, person}, Person)
    ).

to_json_person_record_bad_test() ->
    NotPersonArity = {person, "John"},
    ?assertMatch(
        {error, [#sp_error{type = type_mismatch}]}, json_encode({record, person}, NotPersonArity)
    ).

from_json_person_record_test() ->
    Person = #{<<"name">> => <<"John">>, <<"age">> => 30},
    ?assertEqual({ok, #person{name = "John", age = 30}}, json_decode({record, person}, Person)).

to_json_person_alias_test() ->
    Person = #person{name = "John", age = -1},
    ?assertEqual(
        {ok, #{<<"name">> => <<"John">>, <<"age">> => -1}}, json_encode(person_alias, Person)
    ).

to_json_person_alias_bad_test() ->
    Person = #person{name = "John", age = "not_an_integer"},
    ?assertEqual(
        {error, [
            sp_error:append_location(
                sp_error:type_mismatch(#sp_simple_type{type = integer}, "not_an_integer"),
                age
            )
        ]},
        json_encode(person_alias, Person)
    ).

to_json_person_new_age_test() ->
    Person = #person{name = "John", age = 0},
    ?assertEqual(
        {ok, #{<<"name">> => <<"John">>, <<"age">> => 0}}, json_encode(person_new_age, Person)
    ).

to_json_person_new_age_bad_test() ->
    Person = #person{name = "John", age = -1},
    ?assertEqual(
        {error, [
            sp_error:append_location(
                sp_error:type_mismatch(#sp_simple_type{type = non_neg_integer}, -1),
                age
            )
        ]},
        json_encode(person_new_age, Person)
    ).

to_json_person_t_test() ->
    Person = #person{name = "John", age = 0},
    ?assertEqual({ok, #{<<"name">> => <<"John">>, <<"age">> => 0}}, json_encode(person_t, Person)).

from_json_person_alias_test() ->
    Json = #{<<"name">> => <<"John">>, <<"age">> => 30},
    ?assertEqual({ok, #person{name = "John", age = 30}}, json_decode(person_alias, Json)).

from_json_person_alias_bad_test() ->
    Json = #{<<"name">> => <<"John">>, <<"age">> => <<"not_an_integer">>},
    ?assertEqual(
        {error, [
            sp_error:append_location(
                sp_error:type_mismatch(#sp_simple_type{type = integer}, <<"not_an_integer">>),
                age
            )
        ]},
        json_decode(person_alias, Json)
    ).

from_json_person_new_age_test() ->
    Json = #{<<"name">> => <<"John">>, <<"age">> => 30},
    ?assertEqual({ok, #person{name = "John", age = 30}}, json_decode(person_new_age, Json)).

from_json_person_new_age_bad_test() ->
    Json = #{<<"name">> => <<"John">>, <<"age">> => -1},
    ?assertEqual(
        {error, [
            sp_error:append_location(
                sp_error:type_mismatch(#sp_simple_type{type = non_neg_integer}, -1),
                age
            )
        ]},
        json_decode(person_new_age, Json)
    ).

from_json_person_t_test() ->
    Json = #{<<"name">> => <<"John">>, <<"age">> => 30},
    ?assertEqual({ok, #person{name = "John", age = 30}}, json_decode(person_t, Json)).

from_json_person_t_bad_test() ->
    Json = #{<<"name">> => <<"John">>, <<"age">> => <<"not_an_integer">>},
    ?assertEqual(
        {error, [
            sp_error:append_location(
                sp_error:type_mismatch(#sp_simple_type{type = integer}, <<"not_an_integer">>),
                age
            )
        ]},
        json_decode(person_t, Json)
    ).

to_json_address_alias_test() ->
    Address = #address{street = "Main St", city = "Boston"},
    ?assertEqual(
        {ok, #{<<"street">> => <<"Main St">>, <<"city">> => <<"Boston">>}},
        json_encode(address_alias, Address)
    ).

from_json_address_alias_test() ->
    Json = #{<<"street">> => <<"Main St">>, <<"city">> => <<"Boston">>},
    ?assertEqual(
        {ok, #address{street = "Main St", city = "Boston"}},
        json_decode(address_alias, Json)
    ).

schema_readme_user_test() ->
    Schema = spectra:schema(json_schema, ?MODULE, readme_user, [pre_encoded]),
    ?assertEqual(
        #{
            '$schema' => <<"https://json-schema.org/draft/2020-12/schema">>,
            type => <<"object">>,
            properties => #{
                <<"name">> => #{type => <<"string">>},
                <<"age">> => #{type => <<"integer">>, minimum => 0},
                <<"role">> => #{type => <<"string">>, enum => [<<"admin">>, <<"member">>]}
            },
            required => [<<"name">>, <<"age">>, <<"role">>]
        },
        Schema
    ),
    json_schema_validator_helper:validate_or_skip(Schema).

schema_person_new_age_test() ->
    Schema = spectra:schema(json_schema, ?MODULE, person_new_age, [pre_encoded]),
    ?assertEqual(
        #{
            '$schema' => <<"https://json-schema.org/draft/2020-12/schema">>,
            type => <<"object">>,
            properties => #{
                <<"name">> => #{type => <<"string">>},
                <<"age">> => #{type => <<"integer">>, minimum => 0}
            },
            required => [<<"name">>, <<"age">>]
        },
        Schema
    ),
    json_schema_validator_helper:validate_or_skip(Schema).

schema_person_t_matches_record_test() ->
    AliasSchema = spectra:schema(json_schema, ?MODULE, person_t, [pre_encoded]),
    RecordSchema = spectra:schema(json_schema, ?MODULE, {record, person}, [pre_encoded]),
    ?assertEqual(RecordSchema, AliasSchema),
    json_schema_validator_helper:validate_or_skip(AliasSchema).

schema_optionality_override_test() ->
    OptionalSchema = spectra:schema(json_schema, ?MODULE, person_optional_age, [pre_encoded]),
    ?assertEqual(
        #{
            '$schema' => <<"https://json-schema.org/draft/2020-12/schema">>,
            type => <<"object">>,
            properties => #{
                <<"name">> => #{type => <<"string">>},
                <<"age">> => #{type => [<<"integer">>, <<"null">>]}
            },
            required => [<<"name">>]
        },
        OptionalSchema
    ),
    json_schema_validator_helper:validate_or_skip(OptionalSchema),

    RequiredSchema = spectra:schema(json_schema, ?MODULE, opt_rec_required_note, [pre_encoded]),
    ?assertEqual(
        #{
            '$schema' => <<"https://json-schema.org/draft/2020-12/schema">>,
            type => <<"object">>,
            properties => #{
                <<"id">> => #{type => <<"integer">>},
                <<"note">> => #{type => <<"string">>}
            },
            required => [<<"id">>, <<"note">>]
        },
        RequiredSchema
    ),
    json_schema_validator_helper:validate_or_skip(RequiredSchema).

schema_override_with_aliases_only_and_defaults_test() ->
    Schema = spectra:schema(json_schema, ?MODULE, defaulted_view, [pre_encoded]),
    ?assertEqual(
        #{
            '$schema' => <<"https://json-schema.org/draft/2020-12/schema">>,
            type => <<"object">>,
            properties => #{
                <<"firstName">> => #{type => <<"string">>},
                <<"score">> => #{type => <<"integer">>, minimum => 0}
            },
            required => [<<"firstName">>, <<"score">>]
        },
        Schema
    ),
    json_schema_validator_helper:validate_or_skip(Schema).

openapi_component_schema_rec_ref_override_test() ->
    Response = spectra_openapi:response_with_body(
        spectra_openapi:response(200, <<"OK">>),
        ?MODULE,
        {type, readme_user, 0}
    ),
    Endpoint = spectra_openapi:add_response(
        spectra_openapi:endpoint(get, <<"/users">>),
        Response
    ),
    {ok, Spec} = spectra_openapi:endpoints_to_openapi(
        #{title => <<"T">>, version => <<"1.0">>},
        [Endpoint],
        [pre_encoded]
    ),
    #{<<"components">> := #{<<"schemas">> := #{<<"ReadmeUser0">> := UserSchema}}} = Spec,
    ?assertEqual(
        #{
            type => <<"object">>,
            properties => #{
                <<"name">> => #{type => <<"string">>},
                <<"age">> => #{type => <<"integer">>, minimum => 0},
                <<"role">> => #{type => <<"string">>, enum => [<<"admin">>, <<"member">>]}
            },
            required => [<<"name">>, <<"age">>, <<"role">>]
        },
        UserSchema
    ).
