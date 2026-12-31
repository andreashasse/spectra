-module(spectra_json_schema_test).

-include_lib("eunit/include/eunit.hrl").
-include("../include/spectra_internal.hrl").

-compile(nowarn_unused_type).

%% Helper to validate schemas with Python validator
validate_with_python(Schema) ->
    json_schema_validator_helper:validate_or_skip(Schema).

%% Test types for schema generation
-type my_integer() :: integer().
-type my_string() :: string().
-type my_boolean() :: boolean().
-type my_number() :: number().
-type my_atom() :: atom().
-type my_binary() :: binary().
-type my_float() :: float().
-type my_iodata() :: iodata().
-type my_iolist() :: iolist().
%% Range types
-type my_range() :: 1..10.
-type my_byte() :: byte().
-type my_char() :: char().
%% Literal types
-type my_literal_atom() :: hello.
-type my_literal_integer() :: 42.
-type my_literal_true() :: true.
-type my_literal_false() :: false.
%% List types
-type my_list() :: [integer()].
-type my_nonempty_list() :: [string(), ...].
%% Union types
-type my_union() :: integer() | string().
-type my_optional() :: integer() | undefined.
-type my_optional_union() :: integer() | string() | undefined.
-type my_binary_or_string() :: binary() | string().
-type my_optional_binary_or_string() :: binary() | string() | undefined.
%% Enum types (unions of literals)
-type role() :: admin | user | guest.
-type status() :: active | inactive | pending.
-type number_enum() :: 1 | 2 | 3.
-type bool_enum() :: true | false.
-type optional_enum() :: admin | user | undefined.
-type optional_enum_with_nil() :: admin | user | nil.
%% Mixed-type enum literal (different types)
-type mixed_enum() :: admin | 42 | true.
%% Unions with multiple missing literals, missing-only, aliases, and duplicate enum entries
-type optional_both_missing() :: integer() | undefined | nil.
-type optional_dup_missing() :: integer() | undefined | undefined.
-type optional_multi_both_missing() :: integer() | string() | undefined | nil.
-type optional_enum_both_missing() :: admin | user | undefined | nil.
-type missing_only_union() :: undefined | nil.
-type dup_undefined_union() :: undefined | undefined.
-type alias_undef() :: undefined.
-type alias_nil() :: nil.
-type aliased_missing_only_union() :: alias_undef() | alias_nil().
-type aliased_missing_with_literal() :: alias_undef() | foo.
-type aliased_maybe_int() :: integer() | alias_undef().
-type aliased_maybe_enum() :: active | inactive | alias_undef().
-type optional_foo_alias() :: foo | undefined.
-type nested_optional_enum() :: bar | optional_foo_alias().
-type base_enum() :: foo | bar.
-type overlapping_enum() :: base_enum() | foo.
-type overlapping_optional_enum() :: base_enum() | foo | undefined | nil.
-type duplicate_mixed_enum() :: foo | 1 | foo | 1 | true | true.
%% Map types
-type my_map() :: #{name := string(), age := integer()}.
%% Exact (`:=`) field whose type can be missing must not be required,
%% matching the decoder which tolerates its absence.
-type my_map_with_optional() :: #{name := string(), age := integer() | undefined}.
-type my_flexible_map() :: #{config := string(), timeout := integer()}.
%% Generic map types (allow additional properties)
-type my_generic_map() :: #{atom() => integer()}.
-type my_mixed_map() :: #{name := string(), atom() => integer()}.

%% Record types
-record(user, {id :: integer(), name :: string(), email :: string()}).
-record(product, {id :: integer(), name :: string(), price :: float(), tags :: [string()]}).
-record(user_with_optional, {id :: integer(), name :: string(), email :: string() | undefined}).
-record(address, {street :: binary() | string() | undefined}).
-type address() :: #address{}.
-record(user_with_role, {id :: integer(), name :: string(), role :: role()}).
-record(user_with_optional_role, {
    id :: integer(), name :: string(), role :: optional_enum()
}).

%% Type aliases for records to avoid unused warnings
-type user() :: #user{}.
-type product() :: #product{}.
-type user_with_optional() :: #user_with_optional{}.
-type user_with_role() :: #user_with_role{}.
-type user_with_optional_role() :: #user_with_optional_role{}.

%% Test simple type mappings
simple_types_test() ->
    %% integer
    IntSchema = spectra:schema(json_schema, ?MODULE, {type, my_integer, 0}, [pre_encoded]),
    ?assertEqual(
        #{
            '$schema' => <<"https://json-schema.org/draft/2020-12/schema">>,
            type => <<"integer">>
        },
        IntSchema
    ),
    validate_with_python(IntSchema),

    %% string
    StringSchema = spectra:schema(json_schema, ?MODULE, {type, my_string, 0}, [pre_encoded]),
    ?assertEqual(
        #{
            '$schema' => <<"https://json-schema.org/draft/2020-12/schema">>,
            type => <<"string">>
        },
        StringSchema
    ),
    validate_with_python(StringSchema),

    %% boolean
    BoolSchema = spectra:schema(json_schema, ?MODULE, {type, my_boolean, 0}, [pre_encoded]),
    ?assertEqual(
        #{
            '$schema' => <<"https://json-schema.org/draft/2020-12/schema">>,
            type => <<"boolean">>
        },
        BoolSchema
    ),
    validate_with_python(BoolSchema),

    %% number
    NumberSchema = spectra:schema(json_schema, ?MODULE, {type, my_number, 0}, [pre_encoded]),
    ?assertEqual(
        #{
            '$schema' => <<"https://json-schema.org/draft/2020-12/schema">>,
            type => <<"number">>
        },
        NumberSchema
    ),
    validate_with_python(NumberSchema),

    %% atom (mapped to string)
    AtomSchema = spectra:schema(json_schema, ?MODULE, {type, my_atom, 0}, [pre_encoded]),
    ?assertEqual(
        #{
            '$schema' => <<"https://json-schema.org/draft/2020-12/schema">>,
            type => <<"string">>
        },
        AtomSchema
    ),
    validate_with_python(AtomSchema),

    %% binary (mapped to string)
    BinarySchema = spectra:schema(json_schema, ?MODULE, {type, my_binary, 0}, [pre_encoded]),
    ?assertEqual(
        #{
            '$schema' => <<"https://json-schema.org/draft/2020-12/schema">>,
            type => <<"string">>
        },
        BinarySchema
    ),
    validate_with_python(BinarySchema),

    %% float
    FloatSchema = spectra:schema(json_schema, ?MODULE, {type, my_float, 0}, [pre_encoded]),
    ?assertEqual(
        #{
            '$schema' => <<"https://json-schema.org/draft/2020-12/schema">>,
            type => <<"number">>,
            format => <<"float">>
        },
        FloatSchema
    ),
    validate_with_python(FloatSchema),

    %% iodata (mapped to string)
    IodataSchema = spectra:schema(json_schema, ?MODULE, {type, my_iodata, 0}, [pre_encoded]),
    ?assertEqual(
        #{
            '$schema' => <<"https://json-schema.org/draft/2020-12/schema">>,
            type => <<"string">>
        },
        IodataSchema
    ),
    validate_with_python(IodataSchema),

    %% iolist (mapped to string)
    IolistSchema = spectra:schema(json_schema, ?MODULE, {type, my_iolist, 0}, [pre_encoded]),
    ?assertEqual(
        #{
            '$schema' => <<"https://json-schema.org/draft/2020-12/schema">>,
            type => <<"string">>
        },
        IolistSchema
    ),
    validate_with_python(IolistSchema).

%% Test range type mappings
range_types_test() ->
    %% Custom range 1..10
    RangeSchema = spectra:schema(json_schema, ?MODULE, {type, my_range, 0}, [pre_encoded]),
    ?assertEqual(
        #{
            '$schema' => <<"https://json-schema.org/draft/2020-12/schema">>,
            type => <<"integer">>,
            minimum => 1,
            maximum => 10
        },
        RangeSchema
    ),
    validate_with_python(RangeSchema),

    %% byte (0..255)
    ByteSchema = spectra:schema(json_schema, ?MODULE, {type, my_byte, 0}, [pre_encoded]),
    ?assertEqual(
        #{
            '$schema' => <<"https://json-schema.org/draft/2020-12/schema">>,
            type => <<"integer">>,
            minimum => 0,
            maximum => 255
        },
        ByteSchema
    ),
    validate_with_python(ByteSchema),

    %% char (0..1114111)
    CharSchema = spectra:schema(json_schema, ?MODULE, {type, my_char, 0}, [pre_encoded]),
    ?assertEqual(
        #{
            '$schema' => <<"https://json-schema.org/draft/2020-12/schema">>,
            type => <<"integer">>,
            minimum => 0,
            maximum => 1114111
        },
        CharSchema
    ),
    validate_with_python(CharSchema).

%% Test literal type mappings
literal_types_test() ->
    %% Literal atom (converted to binary string)
    LiteralAtomSchema = spectra:schema(json_schema, ?MODULE, {type, my_literal_atom, 0}, [
        pre_encoded
    ]),
    ?assertEqual(
        #{
            '$schema' => <<"https://json-schema.org/draft/2020-12/schema">>,
            enum => [<<"hello">>]
        },
        LiteralAtomSchema
    ),
    validate_with_python(LiteralAtomSchema),

    %% Literal integer
    LiteralIntSchema = spectra:schema(json_schema, ?MODULE, {type, my_literal_integer, 0}, [
        pre_encoded
    ]),
    ?assertEqual(
        #{'$schema' => <<"https://json-schema.org/draft/2020-12/schema">>, enum => [42]},
        LiteralIntSchema
    ),
    validate_with_python(LiteralIntSchema),

    %% Literal booleans
    LiteralTrueSchema = spectra:schema(json_schema, ?MODULE, {type, my_literal_true, 0}, [
        pre_encoded
    ]),
    ?assertEqual(
        #{'$schema' => <<"https://json-schema.org/draft/2020-12/schema">>, enum => [true]},
        LiteralTrueSchema
    ),
    validate_with_python(LiteralTrueSchema),

    LiteralFalseSchema = spectra:schema(json_schema, ?MODULE, {type, my_literal_false, 0}, [
        pre_encoded
    ]),
    ?assertEqual(
        #{'$schema' => <<"https://json-schema.org/draft/2020-12/schema">>, enum => [false]},
        LiteralFalseSchema
    ),
    validate_with_python(LiteralFalseSchema).

unsupported_literal_test() ->
    FloatLiteral = #sp_literal{value = 3.14},
    ?assertError(
        {type_not_supported, FloatLiteral},
        spectra:schema(json_schema, ?MODULE, FloatLiteral, [pre_encoded])
    ).

%% Test list type mappings
list_types_test() ->
    %% Regular list
    ListSchema = spectra:schema(json_schema, ?MODULE, {type, my_list, 0}, [pre_encoded]),
    ?assertEqual(
        #{
            '$schema' => <<"https://json-schema.org/draft/2020-12/schema">>,
            type => <<"array">>,
            items => #{type => <<"integer">>}
        },
        ListSchema
    ),
    validate_with_python(ListSchema),

    %% Non-empty list
    NonemptyListSchema = spectra:schema(json_schema, ?MODULE, {type, my_nonempty_list, 0}, [
        pre_encoded
    ]),
    ?assertEqual(
        #{
            '$schema' => <<"https://json-schema.org/draft/2020-12/schema">>,
            type => <<"array">>,
            items => #{type => <<"string">>},
            minItems => 1
        },
        NonemptyListSchema
    ),
    validate_with_python(NonemptyListSchema).

%% Test union type mappings
union_types_test() ->
    %% Simple union of non-literals (should use anyOf)
    UnionSchema = spectra:schema(json_schema, ?MODULE, {type, my_union, 0}, [pre_encoded]),
    ?assertEqual(
        #{
            '$schema' => <<"https://json-schema.org/draft/2020-12/schema">>,
            anyOf => [#{type => <<"integer">>}, #{type => <<"string">>}]
        },
        UnionSchema
    ),
    validate_with_python(UnionSchema),

    OptionalSchema = spectra:schema(json_schema, ?MODULE, {type, my_optional, 0}, [pre_encoded]),
    ?assertEqual(
        #{
            '$schema' => <<"https://json-schema.org/draft/2020-12/schema">>,
            type => [<<"integer">>, <<"null">>]
        },
        OptionalSchema
    ),
    validate_with_python(OptionalSchema).

optional_multi_type_union_test() ->
    Schema = spectra:schema(json_schema, ?MODULE, {type, my_optional_union, 0}, [pre_encoded]),
    ?assertEqual(
        #{
            '$schema' => <<"https://json-schema.org/draft/2020-12/schema">>,
            anyOf => [#{type => <<"integer">>}, #{type => <<"string">>}, #{type => <<"null">>}]
        },
        Schema
    ),
    validate_with_python(Schema).

identical_union_members_collapse_test() ->
    ?assertEqual(
        #{
            '$schema' => <<"https://json-schema.org/draft/2020-12/schema">>,
            type => <<"string">>
        },
        spectra:schema(json_schema, ?MODULE, {type, my_binary_or_string, 0}, [pre_encoded])
    ),
    ?assertEqual(
        #{
            '$schema' => <<"https://json-schema.org/draft/2020-12/schema">>,
            type => [<<"string">>, <<"null">>]
        },
        spectra:schema(
            json_schema, ?MODULE, {type, my_optional_binary_or_string, 0}, [pre_encoded]
        )
    ).

record_field_binary_or_string_or_undefined_test() ->
    Schema = spectra:schema(json_schema, ?MODULE, {record, address}, [pre_encoded]),
    ?assertMatch(
        #{
            type := <<"object">>,
            properties := #{<<"street">> := #{type := [<<"string">>, <<"null">>]}},
            required := []
        },
        Schema
    ),
    ?assertNot(maps:is_key(anyOf, maps:get(<<"street">>, maps:get(properties, Schema)))),
    validate_with_python(Schema).

%% Test map type mappings
map_types_test() ->
    %% Fixed map fields - order doesn't matter, just check structure
    MapSchema = spectra:schema(json_schema, ?MODULE, {type, my_map, 0}, [pre_encoded]),
    ?assertEqual(
        #{
            '$schema' => <<"https://json-schema.org/draft/2020-12/schema">>,
            type => <<"object">>,
            properties =>
                #{
                    <<"name">> => #{type => <<"string">>},
                    <<"age">> => #{type => <<"integer">>}
                },
            required => [<<"age">>, <<"name">>]
        },
        MapSchema
    ),
    validate_with_python(MapSchema),

    %% Structured map with specific fields
    FlexibleMapSchema = spectra:schema(json_schema, ?MODULE, {type, my_flexible_map, 0}, [
        pre_encoded
    ]),
    ?assertEqual(
        #{
            '$schema' => <<"https://json-schema.org/draft/2020-12/schema">>,
            type => <<"object">>,
            properties =>
                #{
                    <<"config">> => #{type => <<"string">>},
                    <<"timeout">> => #{type => <<"integer">>}
                },
            required => [<<"timeout">>, <<"config">>]
        },
        FlexibleMapSchema
    ),
    validate_with_python(FlexibleMapSchema).

%% Exact map field whose type can be missing (`age := integer() | undefined`)
%% must be excluded from required, mirroring record_with_optional_fields_test
%% and the decoder's handling of `{exact, {true, _}}`.
map_with_optional_field_test() ->
    Schema = spectra:schema(
        json_schema, ?MODULE, {type, my_map_with_optional, 0}, [pre_encoded]
    ),
    ?assertEqual(
        #{
            '$schema' => <<"https://json-schema.org/draft/2020-12/schema">>,
            type => <<"object">>,
            properties =>
                #{
                    <<"name">> => #{type => <<"string">>},
                    <<"age">> => #{type => [<<"integer">>, <<"null">>]}
                },
            required => [<<"name">>]
        },
        Schema
    ),
    validate_with_python(Schema).

%% Test generic map types with additional properties
generic_map_types_test() ->
    %% Generic map with atom keys and integer values
    GenericMapSchema = spectra:schema(json_schema, ?MODULE, {type, my_generic_map, 0}, [pre_encoded]),
    ?assertEqual(
        #{
            '$schema' => <<"https://json-schema.org/draft/2020-12/schema">>,
            type => <<"object">>,
            additionalProperties => #{type => <<"integer">>}
        },
        GenericMapSchema
    ),
    validate_with_python(GenericMapSchema),

    %% Mixed map with both specific and generic fields
    MixedMapSchema = spectra:schema(json_schema, ?MODULE, {type, my_mixed_map, 0}, [pre_encoded]),
    ?assertEqual(
        #{
            '$schema' => <<"https://json-schema.org/draft/2020-12/schema">>,
            type => <<"object">>,
            properties => #{<<"name">> => #{type => <<"string">>}},
            required => [<<"name">>],
            additionalProperties => #{type => <<"integer">>}
        },
        MixedMapSchema
    ),
    validate_with_python(MixedMapSchema).

%% Test record type mappings
record_types_test() ->
    %% Simple record - check the actual return format
    UserSchema = spectra:schema(json_schema, ?MODULE, {record, user}, [pre_encoded]),
    ?assertEqual(
        #{
            '$schema' => <<"https://json-schema.org/draft/2020-12/schema">>,
            type => <<"object">>,
            properties =>
                #{
                    <<"id">> => #{type => <<"integer">>},
                    <<"name">> => #{type => <<"string">>},
                    <<"email">> => #{type => <<"string">>}
                },
            required => [<<"id">>, <<"name">>, <<"email">>]
        },
        UserSchema
    ),
    validate_with_python(UserSchema),

    %% Record with array field
    ProductSchema = spectra:schema(json_schema, ?MODULE, {record, product}, [pre_encoded]),
    ExpectedProps =
        #{
            <<"id">> => #{type => <<"integer">>},
            <<"name">> => #{type => <<"string">>},
            <<"price">> => #{type => <<"number">>, format => <<"float">>},
            <<"tags">> => #{type => <<"array">>, items => #{type => <<"string">>}}
        },
    ?assertEqual(
        #{
            '$schema' => <<"https://json-schema.org/draft/2020-12/schema">>,
            type => <<"object">>,
            properties => ExpectedProps,
            required => [<<"id">>, <<"name">>, <<"price">>, <<"tags">>]
        },
        ProductSchema
    ),
    validate_with_python(ProductSchema).

%% Test record with optional field
record_with_optional_fields_test() ->
    %% Record with optional email field (can be undefined)
    %% The field allows null and is excluded from required fields
    UserWithOptionalSchema = spectra:schema(
        json_schema, ?MODULE, {record, user_with_optional}, [pre_encoded]
    ),
    ?assertEqual(
        #{
            '$schema' => <<"https://json-schema.org/draft/2020-12/schema">>,
            type => <<"object">>,
            properties =>
                #{
                    <<"id">> => #{type => <<"integer">>},
                    <<"name">> => #{type => <<"string">>},
                    <<"email">> => #{type => [<<"string">>, <<"null">>]}
                },
            required => [<<"id">>, <<"name">>]
        },
        UserWithOptionalSchema
    ),
    validate_with_python(UserWithOptionalSchema).

%% Test record with enum fields
record_with_enum_fields_test() ->
    %% Record with required enum field (no undefined/nil)
    UserWithRoleSchema =
        spectra:schema(json_schema, ?MODULE, {record, user_with_role}, [pre_encoded]),
    ?assertEqual(
        #{
            '$schema' => <<"https://json-schema.org/draft/2020-12/schema">>,
            type => <<"object">>,
            properties =>
                #{
                    <<"id">> => #{type => <<"integer">>},
                    <<"name">> => #{type => <<"string">>},
                    <<"role">> => #{
                        type => <<"string">>,
                        enum => [<<"admin">>, <<"user">>, <<"guest">>]
                    }
                },
            required => [<<"id">>, <<"name">>, <<"role">>]
        },
        UserWithRoleSchema
    ),
    validate_with_python(UserWithRoleSchema),

    %% Record with optional enum field (contains undefined)
    UserWithOptionalRoleSchema =
        spectra:schema(json_schema, ?MODULE, {record, user_with_optional_role}, [pre_encoded]),
    ?assertEqual(
        #{
            '$schema' => <<"https://json-schema.org/draft/2020-12/schema">>,
            type => <<"object">>,
            properties =>
                #{
                    <<"id">> => #{type => <<"integer">>},
                    <<"name">> => #{type => <<"string">>},
                    <<"role">> => #{
                        anyOf => [
                            #{type => <<"string">>, enum => [<<"admin">>, <<"user">>]},
                            #{type => <<"null">>}
                        ]
                    }
                },
            required => [<<"id">>, <<"name">>]
        },
        UserWithOptionalRoleSchema
    ),
    validate_with_python(UserWithOptionalRoleSchema).

%% Test enum type optimization (unions of literals should become single enum)
enum_types_test() ->
    %% Atom enum (like role: admin | user | guest)
    RoleSchema = spectra:schema(json_schema, ?MODULE, {type, role, 0}, [pre_encoded]),
    ?assertEqual(
        #{
            '$schema' => <<"https://json-schema.org/draft/2020-12/schema">>,
            type => <<"string">>,
            enum => [<<"admin">>, <<"user">>, <<"guest">>]
        },
        RoleSchema
    ),
    validate_with_python(RoleSchema),

    %% Status enum
    StatusSchema = spectra:schema(json_schema, ?MODULE, {type, status, 0}, [pre_encoded]),
    ?assertEqual(
        #{
            '$schema' => <<"https://json-schema.org/draft/2020-12/schema">>,
            type => <<"string">>,
            enum => [<<"active">>, <<"inactive">>, <<"pending">>]
        },
        StatusSchema
    ),
    validate_with_python(StatusSchema),

    %% Number enum
    NumberEnumSchema = spectra:schema(json_schema, ?MODULE, {type, number_enum, 0}, [pre_encoded]),
    ?assertEqual(
        #{
            '$schema' => <<"https://json-schema.org/draft/2020-12/schema">>,
            type => <<"integer">>,
            enum => [1, 2, 3]
        },
        NumberEnumSchema
    ),
    validate_with_python(NumberEnumSchema),

    %% Boolean enum
    BoolEnumSchema = spectra:schema(json_schema, ?MODULE, {type, bool_enum, 0}, [pre_encoded]),
    ?assertEqual(
        #{
            '$schema' => <<"https://json-schema.org/draft/2020-12/schema">>,
            type => <<"boolean">>,
            enum => [true, false]
        },
        BoolEnumSchema
    ),
    validate_with_python(BoolEnumSchema),

    %% Optional enum (union with undefined)
    OptionalEnumSchema = spectra:schema(json_schema, ?MODULE, {type, optional_enum, 0}, [
        pre_encoded
    ]),
    ?assertEqual(
        #{
            '$schema' => <<"https://json-schema.org/draft/2020-12/schema">>,
            anyOf => [
                #{type => <<"string">>, enum => [<<"admin">>, <<"user">>]},
                #{type => <<"null">>}
            ]
        },
        OptionalEnumSchema
    ),
    validate_with_python(OptionalEnumSchema),

    %% Optional enum (union with nil - Elixir's missing value)
    OptionalEnumWithNilSchema = spectra:schema(
        json_schema, ?MODULE, {type, optional_enum_with_nil, 0}, [pre_encoded]
    ),
    ?assertEqual(
        #{
            '$schema' => <<"https://json-schema.org/draft/2020-12/schema">>,
            anyOf => [
                #{type => <<"string">>, enum => [<<"admin">>, <<"user">>]},
                #{type => <<"null">>}
            ]
        },
        OptionalEnumWithNilSchema
    ),
    validate_with_python(OptionalEnumWithNilSchema),

    %% Mixed-type enum (atom | integer | boolean) - no type field when types differ
    MixedEnumSchema = spectra:schema(json_schema, ?MODULE, {type, mixed_enum, 0}, [pre_encoded]),
    ?assertEqual(
        #{
            '$schema' => <<"https://json-schema.org/draft/2020-12/schema">>,
            enum => [<<"admin">>, 42, true]
        },
        MixedEnumSchema
    ),
    ?assertNot(maps:is_key(type, MixedEnumSchema)),
    validate_with_python(MixedEnumSchema).

%% Test error handling
error_handling_test() ->
    ?assertError(
        _, spectra:schema(json_schema, ?MODULE, {type, non_existent_type, 0}, [pre_encoded])
    ),
    ?assertError(
        _, spectra:schema(json_schema, ?MODULE, {record, non_existent_record}, [pre_encoded])
    ).

multiple_missing_literals_union_test() ->
    BothMissingSchema = spectra:schema(
        json_schema, ?MODULE, {type, optional_both_missing, 0}, [pre_encoded]
    ),
    ?assertEqual(
        #{
            '$schema' => <<"https://json-schema.org/draft/2020-12/schema">>,
            type => [<<"integer">>, <<"null">>]
        },
        BothMissingSchema
    ),
    validate_with_python(BothMissingSchema),

    DupMissingSchema = spectra:schema(
        json_schema, ?MODULE, {type, optional_dup_missing, 0}, [pre_encoded]
    ),
    ?assertEqual(
        #{
            '$schema' => <<"https://json-schema.org/draft/2020-12/schema">>,
            type => [<<"integer">>, <<"null">>]
        },
        DupMissingSchema
    ),
    validate_with_python(DupMissingSchema),

    MultiBothMissingSchema = spectra:schema(
        json_schema, ?MODULE, {type, optional_multi_both_missing, 0}, [pre_encoded]
    ),
    ?assertEqual(
        #{
            '$schema' => <<"https://json-schema.org/draft/2020-12/schema">>,
            anyOf => [#{type => <<"integer">>}, #{type => <<"string">>}, #{type => <<"null">>}]
        },
        MultiBothMissingSchema
    ),
    validate_with_python(MultiBothMissingSchema),

    EnumBothMissingSchema = spectra:schema(
        json_schema, ?MODULE, {type, optional_enum_both_missing, 0}, [pre_encoded]
    ),
    ?assertEqual(
        #{
            '$schema' => <<"https://json-schema.org/draft/2020-12/schema">>,
            anyOf => [
                #{type => <<"string">>, enum => [<<"admin">>, <<"user">>]},
                #{type => <<"null">>}
            ]
        },
        EnumBothMissingSchema
    ),
    validate_with_python(EnumBothMissingSchema).

missing_only_union_test() ->
    Expected = #{
        '$schema' => <<"https://json-schema.org/draft/2020-12/schema">>,
        type => <<"null">>
    },
    MissingOnlySchema = spectra:schema(
        json_schema, ?MODULE, {type, missing_only_union, 0}, [pre_encoded]
    ),
    ?assertEqual(Expected, MissingOnlySchema),
    validate_with_python(MissingOnlySchema),

    DupUndefinedSchema = spectra:schema(
        json_schema, ?MODULE, {type, dup_undefined_union, 0}, [pre_encoded]
    ),
    ?assertEqual(Expected, DupUndefinedSchema),
    validate_with_python(DupUndefinedSchema).

aliased_missing_literal_union_test() ->
    SchemaHeader = '$schema',
    NullSchema = #{
        SchemaHeader => <<"https://json-schema.org/draft/2020-12/schema">>,
        type => <<"null">>
    },
    StandaloneSchema = spectra:schema(json_schema, ?MODULE, {type, alias_undef, 0}, [pre_encoded]),
    ?assertEqual(NullSchema, StandaloneSchema),
    validate_with_python(StandaloneSchema),

    AliasedMissingOnlySchema = spectra:schema(
        json_schema, ?MODULE, {type, aliased_missing_only_union, 0}, [pre_encoded]
    ),
    ?assertEqual(NullSchema, AliasedMissingOnlySchema),
    validate_with_python(AliasedMissingOnlySchema),

    AliasedWithLiteralSchema = spectra:schema(
        json_schema, ?MODULE, {type, aliased_missing_with_literal, 0}, [pre_encoded]
    ),
    ?assertEqual(
        #{
            SchemaHeader => <<"https://json-schema.org/draft/2020-12/schema">>,
            anyOf => [#{enum => [<<"foo">>]}, #{type => <<"null">>}]
        },
        AliasedWithLiteralSchema
    ),
    validate_with_python(AliasedWithLiteralSchema),

    AliasedMaybeIntSchema = spectra:schema(
        json_schema, ?MODULE, {type, aliased_maybe_int, 0}, [pre_encoded]
    ),
    ?assertEqual(
        #{
            SchemaHeader => <<"https://json-schema.org/draft/2020-12/schema">>,
            type => [<<"integer">>, <<"null">>]
        },
        AliasedMaybeIntSchema
    ),
    validate_with_python(AliasedMaybeIntSchema),

    AliasedMaybeEnumSchema = spectra:schema(
        json_schema, ?MODULE, {type, aliased_maybe_enum, 0}, [pre_encoded]
    ),
    ?assertEqual(
        #{
            SchemaHeader => <<"https://json-schema.org/draft/2020-12/schema">>,
            anyOf => [
                #{type => <<"string">>, enum => [<<"active">>, <<"inactive">>]},
                #{type => <<"null">>}
            ]
        },
        AliasedMaybeEnumSchema
    ),
    validate_with_python(AliasedMaybeEnumSchema),

    NestedOptionalEnumSchema = spectra:schema(
        json_schema, ?MODULE, {type, nested_optional_enum, 0}, [pre_encoded]
    ),
    ?assertEqual(
        #{
            SchemaHeader => <<"https://json-schema.org/draft/2020-12/schema">>,
            anyOf => [
                #{type => <<"string">>, enum => [<<"bar">>, <<"foo">>]},
                #{type => <<"null">>}
            ]
        },
        NestedOptionalEnumSchema
    ),
    validate_with_python(NestedOptionalEnumSchema).

enum_deduplication_test() ->
    OverlappingEnumSchema = spectra:schema(
        json_schema, ?MODULE, {type, overlapping_enum, 0}, [pre_encoded]
    ),
    ?assertEqual(
        #{
            '$schema' => <<"https://json-schema.org/draft/2020-12/schema">>,
            type => <<"string">>,
            enum => [<<"foo">>, <<"bar">>]
        },
        OverlappingEnumSchema
    ),
    validate_with_python(OverlappingEnumSchema),

    OverlappingOptionalEnumSchema = spectra:schema(
        json_schema, ?MODULE, {type, overlapping_optional_enum, 0}, [pre_encoded]
    ),
    ?assertEqual(
        #{
            '$schema' => <<"https://json-schema.org/draft/2020-12/schema">>,
            anyOf => [
                #{type => <<"string">>, enum => [<<"foo">>, <<"bar">>]},
                #{type => <<"null">>}
            ]
        },
        OverlappingOptionalEnumSchema
    ),
    validate_with_python(OverlappingOptionalEnumSchema),

    DuplicateMixedEnumSchema = spectra:schema(
        json_schema, ?MODULE, {type, duplicate_mixed_enum, 0}, [pre_encoded]
    ),
    ?assertEqual(
        #{
            '$schema' => <<"https://json-schema.org/draft/2020-12/schema">>,
            enum => [<<"foo">>, 1, true]
        },
        DuplicateMixedEnumSchema
    ),
    ?assertNot(maps:is_key(type, DuplicateMixedEnumSchema)),
    validate_with_python(DuplicateMixedEnumSchema).
