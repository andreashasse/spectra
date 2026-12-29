-module(spectra_binary_string_test).

-include_lib("eunit/include/eunit.hrl").

-include("../include/spectra.hrl").
-include("../include/spectra_internal.hrl").

-compile(nowarn_unused_type).

%% Helper: resolve a type reference to an sp_type() struct
resolve_type(TypeInfo, Name, Arity) ->
    spectra_type_info:get_type(TypeInfo, Name, Arity).

%% Test types
-type my_integer() :: integer().
-type my_float() :: float().
-type my_number() :: number().
-type my_boolean() :: boolean().
-type my_atom() :: atom().
-type my_string() :: string().
-type my_nonempty_string() :: nonempty_string().
-type my_binary() :: binary().
-type my_nonempty_binary() :: nonempty_binary().
-type my_non_neg_integer() :: non_neg_integer().
-type my_pos_integer() :: pos_integer().
-type my_neg_integer() :: neg_integer().
-type my_range() :: 1..10.
-type my_literal_atom() :: hello.
-type my_literal_integer() :: 42.
-type my_literal_boolean() :: true.
-type my_literal_false() :: false.
-type union_with_map() :: #{a := integer()} | binary().
-type my_nil() :: [].
-type my_map() :: #{a := integer()}.
-type my_list() :: [integer()].
-type my_nonempty_list() :: nonempty_list(integer()).
-type my_tuple() :: {integer(), binary()}.
-type my_fun() :: fun((integer()) -> binary()).
-type my_maybe_improper_list() :: maybe_improper_list(integer(), atom()).
-type my_nonempty_improper_list() :: nonempty_improper_list(integer(), atom()).
-type my_union() :: integer() | boolean().
-type my_complex_union() :: 1 | 2 | true | false.
-type my_parameterized(T) :: T.
-type my_maybe(T) :: T | undefined.
-type my_var_integer() :: T :: integer().

%% Test sp_simple_type conversions
simple_types_test() ->
    TypeInfo = spectra_abstract_code:types_in_module(?MODULE),

    %% integer
    ?assertEqual(
        {ok, 42},
        spectra_test_util:from_binary_string(
            TypeInfo,
            #sp_simple_type{type = integer},
            <<"42">>
        )
    ),
    ?assertEqual(
        {ok, -42},
        spectra_test_util:from_binary_string(
            TypeInfo,
            #sp_simple_type{type = integer},
            <<"-42">>
        )
    ),
    ?assertMatch(
        {error, [#sp_error{type = type_mismatch}]},
        spectra_test_util:from_binary_string(
            TypeInfo,
            #sp_simple_type{type = integer},
            <<"not_a_number">>
        )
    ),
    ?assertMatch(
        {error, [#sp_error{type = type_mismatch}]},
        spectra_test_util:from_binary_string(
            TypeInfo,
            #sp_simple_type{type = integer},
            <<"3.14">>
        )
    ),

    %% float
    ?assertEqual(
        {ok, 3.14},
        spectra_test_util:from_binary_string(
            TypeInfo,
            #sp_simple_type{type = float},
            <<"3.14">>
        )
    ),
    ?assertEqual(
        {ok, -3.14},
        spectra_test_util:from_binary_string(
            TypeInfo,
            #sp_simple_type{type = float},
            <<"-3.14">>
        )
    ),
    ?assertMatch(
        {error, [#sp_error{type = type_mismatch}]},
        spectra_test_util:from_binary_string(
            TypeInfo,
            #sp_simple_type{type = float},
            <<"not_a_number">>
        )
    ),
    ?assertMatch(
        {error, [#sp_error{type = type_mismatch}]},
        spectra_test_util:from_binary_string(
            TypeInfo,
            #sp_simple_type{type = float},
            <<"42">>
        )
    ),

    %% number (tries integer first, then float)
    ?assertEqual(
        {ok, 42},
        spectra_test_util:from_binary_string(
            TypeInfo,
            #sp_simple_type{type = number},
            <<"42">>
        )
    ),
    ?assertEqual(
        {ok, 3.14},
        spectra_test_util:from_binary_string(
            TypeInfo,
            #sp_simple_type{type = number},
            <<"3.14">>
        )
    ),
    ?assertMatch(
        {error, [#sp_error{type = type_mismatch}]},
        spectra_test_util:from_binary_string(
            TypeInfo,
            #sp_simple_type{type = number},
            <<"not_a_number">>
        )
    ),

    %% boolean
    ?assertEqual(
        {ok, true},
        spectra_test_util:from_binary_string(
            TypeInfo,
            #sp_simple_type{type = boolean},
            <<"true">>
        )
    ),
    ?assertEqual(
        {ok, false},
        spectra_test_util:from_binary_string(
            TypeInfo,
            #sp_simple_type{type = boolean},
            <<"false">>
        )
    ),
    ?assertMatch(
        {error, [#sp_error{type = type_mismatch}]},
        spectra_test_util:from_binary_string(
            TypeInfo,
            #sp_simple_type{type = boolean},
            <<"True">>
        )
    ),
    ?assertMatch(
        {error, [#sp_error{type = type_mismatch}]},
        spectra_test_util:from_binary_string(
            TypeInfo,
            #sp_simple_type{type = boolean},
            <<"1">>
        )
    ),

    %% atom
    ?assertEqual(
        {ok, hello},
        spectra_test_util:from_binary_string(
            TypeInfo,
            #sp_simple_type{type = atom},
            <<"hello">>
        )
    ),
    ?assertEqual(
        {ok, 'hello world'},
        spectra_test_util:from_binary_string(
            TypeInfo,
            #sp_simple_type{type = atom},
            <<"hello world">>
        )
    ),
    ?assertMatch(
        {error, [#sp_error{type = type_mismatch}]},
        spectra_test_util:from_binary_string(
            TypeInfo,
            #sp_simple_type{type = atom},
            <<"non_existing_atom_123456789">>
        )
    ),

    %% string
    ?assertEqual(
        {ok, "hello"},
        spectra_test_util:from_binary_string(
            TypeInfo,
            #sp_simple_type{type = string},
            <<"hello">>
        )
    ),
    ?assertEqual(
        {ok, ""},
        spectra_test_util:from_binary_string(
            TypeInfo,
            #sp_simple_type{type = string},
            <<"">>
        )
    ),
    ?assertEqual(
        {ok, "hello world 123!"},
        spectra_test_util:from_binary_string(
            TypeInfo,
            #sp_simple_type{type = string},
            <<"hello world 123!">>
        )
    ),

    %% nonempty_string
    ?assertEqual(
        {ok, "hello"},
        spectra_test_util:from_binary_string(
            TypeInfo,
            #sp_simple_type{type = nonempty_string},
            <<"hello">>
        )
    ),
    ?assertMatch(
        {error, [#sp_error{type = type_mismatch}]},
        spectra_test_util:from_binary_string(
            TypeInfo,
            #sp_simple_type{type = nonempty_string},
            <<"">>
        )
    ),

    %% binary
    ?assertEqual(
        {ok, <<"hello">>},
        spectra_test_util:from_binary_string(
            TypeInfo,
            #sp_simple_type{type = binary},
            <<"hello">>
        )
    ),
    ?assertEqual(
        {ok, <<"">>},
        spectra_test_util:from_binary_string(
            TypeInfo,
            #sp_simple_type{type = binary},
            <<"">>
        )
    ),

    %% nonempty_binary
    ?assertEqual(
        {ok, <<"hello">>},
        spectra_test_util:from_binary_string(
            TypeInfo,
            #sp_simple_type{type = nonempty_binary},
            <<"hello">>
        )
    ),
    ?assertMatch(
        {error, [#sp_error{type = type_mismatch}]},
        spectra_test_util:from_binary_string(
            TypeInfo,
            #sp_simple_type{type = nonempty_binary},
            <<"">>
        )
    ),

    %% non_neg_integer
    ?assertEqual(
        {ok, 42},
        spectra_test_util:from_binary_string(
            TypeInfo,
            #sp_simple_type{type = non_neg_integer},
            <<"42">>
        )
    ),
    ?assertEqual(
        {ok, 0},
        spectra_test_util:from_binary_string(
            TypeInfo,
            #sp_simple_type{type = non_neg_integer},
            <<"0">>
        )
    ),
    ?assertMatch(
        {error, [#sp_error{type = type_mismatch}]},
        spectra_test_util:from_binary_string(
            TypeInfo,
            #sp_simple_type{type = non_neg_integer},
            <<"-1">>
        )
    ),

    %% pos_integer
    ?assertEqual(
        {ok, 42},
        spectra_test_util:from_binary_string(
            TypeInfo,
            #sp_simple_type{type = pos_integer},
            <<"42">>
        )
    ),
    ?assertMatch(
        {error, [#sp_error{type = type_mismatch}]},
        spectra_test_util:from_binary_string(
            TypeInfo,
            #sp_simple_type{type = pos_integer},
            <<"0">>
        )
    ),
    ?assertMatch(
        {error, [#sp_error{type = type_mismatch}]},
        spectra_test_util:from_binary_string(
            TypeInfo,
            #sp_simple_type{type = pos_integer},
            <<"-1">>
        )
    ),

    %% neg_integer
    ?assertEqual(
        {ok, -42},
        spectra_test_util:from_binary_string(
            TypeInfo,
            #sp_simple_type{type = neg_integer},
            <<"-42">>
        )
    ),
    ?assertMatch(
        {error, [#sp_error{type = type_mismatch}]},
        spectra_test_util:from_binary_string(
            TypeInfo,
            #sp_simple_type{type = neg_integer},
            <<"0">>
        )
    ),
    ?assertMatch(
        {error, [#sp_error{type = type_mismatch}]},
        spectra_test_util:from_binary_string(
            TypeInfo,
            #sp_simple_type{type = neg_integer},
            <<"42">>
        )
    ),

    ok.

%% Test sp_range conversions
range_test() ->
    TypeInfo = spectra_abstract_code:types_in_module(?MODULE),
    Range =
        #sp_range{
            type = integer,
            lower_bound = 1,
            upper_bound = 10
        },

    %% Valid values in range
    ?assertEqual(
        {ok, 1},
        spectra_test_util:from_binary_string(TypeInfo, Range, <<"1">>)
    ),
    ?assertEqual(
        {ok, 5},
        spectra_test_util:from_binary_string(TypeInfo, Range, <<"5">>)
    ),
    ?assertEqual(
        {ok, 10},
        spectra_test_util:from_binary_string(TypeInfo, Range, <<"10">>)
    ),

    %% Invalid values outside range
    ?assertMatch(
        {error, [#sp_error{type = type_mismatch}]},
        spectra_test_util:from_binary_string(TypeInfo, Range, <<"0">>)
    ),
    ?assertMatch(
        {error, [#sp_error{type = type_mismatch}]},
        spectra_test_util:from_binary_string(TypeInfo, Range, <<"11">>)
    ),
    ?assertMatch(
        {error, [#sp_error{type = type_mismatch}]},
        spectra_test_util:from_binary_string(TypeInfo, Range, <<"-5">>)
    ),

    %% Invalid non-integer strings
    ?assertMatch(
        {error, [#sp_error{type = type_mismatch}]},
        spectra_test_util:from_binary_string(TypeInfo, Range, <<"not_a_number">>)
    ),
    ?assertMatch(
        {error, [#sp_error{type = type_mismatch}]},
        spectra_test_util:from_binary_string(TypeInfo, Range, <<"5.5">>)
    ),

    ok.

%% Test sp_literal conversions
literal_test() ->
    TypeInfo = spectra_abstract_code:types_in_module(?MODULE),

    %% Literal atom
    AtomLiteral = resolve_type(TypeInfo, my_literal_atom, 0),
    ?assertEqual(
        {ok, hello},
        spectra_test_util:from_binary_string(TypeInfo, AtomLiteral, <<"hello">>)
    ),
    ?assertMatch(
        {error, [#sp_error{type = type_mismatch}]},
        spectra_test_util:from_binary_string(TypeInfo, AtomLiteral, <<"world">>)
    ),
    ?assertMatch(
        {error, [#sp_error{type = type_mismatch}]},
        spectra_test_util:from_binary_string(
            TypeInfo,
            AtomLiteral,
            <<"non_existing_atom_123456789">>
        )
    ),

    %% Literal integer
    IntegerLiteral = resolve_type(TypeInfo, my_literal_integer, 0),
    ?assertEqual(
        {ok, 42},
        spectra_test_util:from_binary_string(TypeInfo, IntegerLiteral, <<"42">>)
    ),
    ?assertMatch(
        {error, [#sp_error{type = type_mismatch}]},
        spectra_test_util:from_binary_string(TypeInfo, IntegerLiteral, <<"43">>)
    ),
    ?assertMatch(
        {error, [#sp_error{type = type_mismatch}]},
        spectra_test_util:from_binary_string(
            TypeInfo,
            IntegerLiteral,
            <<"not_a_number">>
        )
    ),

    %% Literal boolean
    BooleanLiteral = resolve_type(TypeInfo, my_literal_boolean, 0),
    ?assertEqual(
        {ok, true},
        spectra_test_util:from_binary_string(TypeInfo, BooleanLiteral, <<"true">>)
    ),
    ?assertMatch(
        {error, [#sp_error{type = type_mismatch}]},
        spectra_test_util:from_binary_string(TypeInfo, BooleanLiteral, <<"false">>)
    ),
    ?assertMatch(
        {error, [#sp_error{type = type_mismatch}]},
        spectra_test_util:from_binary_string(TypeInfo, BooleanLiteral, <<"True">>)
    ),

    ok.

%% Test sp_union conversions
union_test() ->
    TypeInfo = spectra_abstract_code:types_in_module(?MODULE),

    %% Simple union: integer | boolean
    Union = resolve_type(TypeInfo, my_union, 0),
    ?assertEqual(
        {ok, 42},
        spectra_test_util:from_binary_string(TypeInfo, Union, <<"42">>)
    ),
    ?assertEqual(
        {ok, true},
        spectra_test_util:from_binary_string(TypeInfo, Union, <<"true">>)
    ),
    ?assertEqual(
        {ok, false},
        spectra_test_util:from_binary_string(TypeInfo, Union, <<"false">>)
    ),
    ?assertMatch(
        {error, [#sp_error{type = no_match}]},
        spectra_test_util:from_binary_string(TypeInfo, Union, <<"not_matching">>)
    ),

    %% Complex union with literals: 1 | 2 | true | false
    ComplexUnion = resolve_type(TypeInfo, my_complex_union, 0),
    ?assertEqual(
        {ok, 1},
        spectra_test_util:from_binary_string(TypeInfo, ComplexUnion, <<"1">>)
    ),
    ?assertEqual(
        {ok, 2},
        spectra_test_util:from_binary_string(TypeInfo, ComplexUnion, <<"2">>)
    ),
    ?assertEqual(
        {ok, true},
        spectra_test_util:from_binary_string(TypeInfo, ComplexUnion, <<"true">>)
    ),
    ?assertEqual(
        {ok, false},
        spectra_test_util:from_binary_string(TypeInfo, ComplexUnion, <<"false">>)
    ),
    ?assertMatch(
        {error, [#sp_error{type = no_match}]},
        spectra_test_util:from_binary_string(TypeInfo, ComplexUnion, <<"3">>)
    ),
    ?assertMatch(
        {error, [#sp_error{type = no_match}]},
        spectra_test_util:from_binary_string(TypeInfo, ComplexUnion, <<"maybe">>)
    ),

    ok.

%% Test with type references
type_reference_test() ->
    TypeInfo = spectra_abstract_code:types_in_module(?MODULE),

    %% Test various type references from the module
    ?assertEqual(
        {ok, 42},
        spectra_test_util:from_binary_string(
            TypeInfo,
            resolve_type(TypeInfo, my_integer, 0),
            <<"42">>
        )
    ),
    ?assertEqual(
        {ok, 3.14},
        spectra_test_util:from_binary_string(
            TypeInfo,
            resolve_type(TypeInfo, my_float, 0),
            <<"3.14">>
        )
    ),
    ?assertEqual(
        {ok, 42},
        spectra_test_util:from_binary_string(
            TypeInfo,
            resolve_type(TypeInfo, my_number, 0),
            <<"42">>
        )
    ),
    ?assertEqual(
        {ok, 3.14},
        spectra_test_util:from_binary_string(
            TypeInfo,
            resolve_type(TypeInfo, my_number, 0),
            <<"3.14">>
        )
    ),
    ?assertEqual(
        {ok, true},
        spectra_test_util:from_binary_string(
            TypeInfo,
            resolve_type(TypeInfo, my_boolean, 0),
            <<"true">>
        )
    ),
    ?assertEqual(
        {ok, hello},
        spectra_test_util:from_binary_string(
            TypeInfo,
            resolve_type(TypeInfo, my_atom, 0),
            <<"hello">>
        )
    ),
    ?assertEqual(
        {ok, "test"},
        spectra_test_util:from_binary_string(
            TypeInfo,
            resolve_type(TypeInfo, my_string, 0),
            <<"test">>
        )
    ),
    ?assertEqual(
        {ok, <<"test">>},
        spectra_test_util:from_binary_string(
            TypeInfo,
            resolve_type(TypeInfo, my_binary, 0),
            <<"test">>
        )
    ),

    %% Test range type
    ?assertEqual(
        {ok, 5},
        spectra_test_util:from_binary_string(
            TypeInfo,
            resolve_type(TypeInfo, my_range, 0),
            <<"5">>
        )
    ),
    ?assertMatch(
        {error, [#sp_error{type = type_mismatch}]},
        spectra_test_util:from_binary_string(
            TypeInfo,
            resolve_type(TypeInfo, my_range, 0),
            <<"15">>
        )
    ),

    %% Test literal types
    ?assertEqual(
        {ok, hello},
        spectra_test_util:from_binary_string(
            TypeInfo,
            resolve_type(TypeInfo, my_literal_atom, 0),
            <<"hello">>
        )
    ),
    ?assertEqual(
        {ok, 42},
        spectra_test_util:from_binary_string(
            TypeInfo,
            resolve_type(TypeInfo, my_literal_integer, 0),
            <<"42">>
        )
    ),
    ?assertEqual(
        {ok, true},
        spectra_test_util:from_binary_string(
            TypeInfo,
            resolve_type(TypeInfo, my_literal_boolean, 0),
            <<"true">>
        )
    ),

    %% Test union types
    ?assertEqual(
        {ok, 42},
        spectra_test_util:from_binary_string(
            TypeInfo,
            resolve_type(TypeInfo, my_union, 0),
            <<"42">>
        )
    ),
    ?assertEqual(
        {ok, true},
        spectra_test_util:from_binary_string(
            TypeInfo,
            resolve_type(TypeInfo, my_union, 0),
            <<"true">>
        )
    ),
    ?assertEqual(
        {ok, 1},
        spectra_test_util:from_binary_string(
            TypeInfo,
            resolve_type(TypeInfo, my_complex_union, 0),
            <<"1">>
        )
    ),
    ?assertEqual(
        {ok, false},
        spectra_test_util:from_binary_string(
            TypeInfo,
            resolve_type(TypeInfo, my_complex_union, 0),
            <<"false">>
        )
    ),

    ok.

%% Test unsupported types and operations
unsupported_test() ->
    TypeInfo = spectra_abstract_code:types_in_module(?MODULE),

    %% Record types are not supported for binary string conversion
    ?assertError(
        {type_not_supported, _},
        spectra_test_util:from_binary_string(
            TypeInfo,
            #sp_rec{name = some_record, fields = [], arity = 0},
            <<"test">>
        )
    ),

    %% Unsupported simple types should error
    ?assertError(
        {type_not_supported, _},
        spectra_test_util:from_binary_string(
            TypeInfo,
            #sp_simple_type{type = pid},
            <<"test">>
        )
    ),
    ?assertError(
        {type_not_supported, _},
        spectra_test_util:from_binary_string(
            TypeInfo,
            #sp_simple_type{type = port},
            <<"test">>
        )
    ),
    ?assertError(
        {type_not_supported, _},
        spectra_test_util:from_binary_string(
            TypeInfo,
            #sp_simple_type{type = reference},
            <<"test">>
        )
    ),
    ?assertError(
        {type_not_supported, _},
        spectra_test_util:from_binary_string(
            TypeInfo,
            #sp_simple_type{type = bitstring},
            <<"test">>
        )
    ),
    ?assertError(
        {type_not_supported, _},
        spectra_test_util:from_binary_string(
            TypeInfo,
            #sp_simple_type{
                type =
                    nonempty_bitstring
            },
            <<"test">>
        )
    ),
    ?assertError(
        {type_not_supported, _},
        spectra_test_util:from_binary_string(
            TypeInfo,
            #sp_simple_type{type = none},
            <<"test">>
        )
    ),

    %% Composite types should raise type_not_supported
    UnknownType = #sp_tuple{fields = any},
    ?assertError(
        {type_not_supported, UnknownType},
        spectra_test_util:from_binary_string(TypeInfo, UnknownType, <<"test">>)
    ),

    ok.

%% Test edge cases
edge_cases_test() ->
    TypeInfo = spectra_abstract_code:types_in_module(?MODULE),

    %% Empty strings
    ?assertEqual(
        {ok, ""},
        spectra_test_util:from_binary_string(
            TypeInfo,
            #sp_simple_type{type = string},
            <<"">>
        )
    ),
    ?assertEqual(
        {ok, <<"">>},
        spectra_test_util:from_binary_string(
            TypeInfo,
            #sp_simple_type{type = binary},
            <<"">>
        )
    ),
    ?assertMatch(
        {error, [#sp_error{type = type_mismatch}]},
        spectra_test_util:from_binary_string(
            TypeInfo,
            #sp_simple_type{type = nonempty_string},
            <<"">>
        )
    ),
    ?assertMatch(
        {error, [#sp_error{type = type_mismatch}]},
        spectra_test_util:from_binary_string(
            TypeInfo,
            #sp_simple_type{type = nonempty_binary},
            <<"">>
        )
    ),

    %% Large numbers
    ?assertEqual(
        {ok, 999999999999},
        spectra_test_util:from_binary_string(
            TypeInfo,
            #sp_simple_type{type = integer},
            <<"999999999999">>
        )
    ),
    ?assertEqual(
        {ok, -999999999999},
        spectra_test_util:from_binary_string(
            TypeInfo,
            #sp_simple_type{type = integer},
            <<"-999999999999">>
        )
    ),

    %% Special float values
    ?assertEqual(
        {ok, 0.0},
        spectra_test_util:from_binary_string(
            TypeInfo,
            #sp_simple_type{type = float},
            <<"0.0">>
        )
    ),
    ?assertEqual(
        {ok, -0.0},
        spectra_test_util:from_binary_string(
            TypeInfo,
            #sp_simple_type{type = float},
            <<"-0.0">>
        )
    ),

    %% Boundary values for ranges
    Range =
        #sp_range{
            type = integer,
            lower_bound = -5,
            upper_bound = 5
        },
    ?assertEqual(
        {ok, -5},
        spectra_test_util:from_binary_string(TypeInfo, Range, <<"-5">>)
    ),
    ?assertEqual(
        {ok, 5},
        spectra_test_util:from_binary_string(TypeInfo, Range, <<"5">>)
    ),
    ?assertMatch(
        {error, [#sp_error{type = type_mismatch}]},
        spectra_test_util:from_binary_string(TypeInfo, Range, <<"-6">>)
    ),
    ?assertMatch(
        {error, [#sp_error{type = type_mismatch}]},
        spectra_test_util:from_binary_string(TypeInfo, Range, <<"6">>)
    ),

    ok.

%% Test to_binary_string/3 function - Simple types
to_binary_string_simple_types_test() ->
    TypeInfo = spectra_abstract_code:types_in_module(?MODULE),

    %% integer
    ?assertEqual(
        {ok, <<"42">>},
        spectra_test_util:to_binary_string(
            TypeInfo,
            #sp_simple_type{type = integer},
            42
        )
    ),
    ?assertEqual(
        {ok, <<"-42">>},
        spectra_test_util:to_binary_string(
            TypeInfo,
            #sp_simple_type{type = integer},
            -42
        )
    ),
    ?assertMatch(
        {error, [#sp_error{type = type_mismatch}]},
        spectra_test_util:to_binary_string(
            TypeInfo,
            #sp_simple_type{type = integer},
            "not_integer"
        )
    ),

    %% float
    ?assertEqual(
        {ok, <<"3.14000000000000012434e+00">>},
        spectra_test_util:to_binary_string(
            TypeInfo,
            #sp_simple_type{type = float},
            3.14
        )
    ),
    ?assertEqual(
        {ok, <<"-3.14000000000000012434e+00">>},
        spectra_test_util:to_binary_string(
            TypeInfo,
            #sp_simple_type{type = float},
            -3.14
        )
    ),
    ?assertMatch(
        {error, [#sp_error{type = type_mismatch}]},
        spectra_test_util:to_binary_string(
            TypeInfo,
            #sp_simple_type{type = float},
            42
        )
    ),

    %% number
    ?assertEqual(
        {ok, <<"42">>},
        spectra_test_util:to_binary_string(
            TypeInfo,
            #sp_simple_type{type = number},
            42
        )
    ),
    ?assertEqual(
        {ok, <<"3.14000000000000012434e+00">>},
        spectra_test_util:to_binary_string(
            TypeInfo,
            #sp_simple_type{type = number},
            3.14
        )
    ),
    ?assertMatch(
        {error, [#sp_error{type = type_mismatch}]},
        spectra_test_util:to_binary_string(
            TypeInfo,
            #sp_simple_type{type = number},
            "not_number"
        )
    ),

    %% boolean
    ?assertEqual(
        {ok, <<"true">>},
        spectra_test_util:to_binary_string(
            TypeInfo,
            #sp_simple_type{type = boolean},
            true
        )
    ),
    ?assertEqual(
        {ok, <<"false">>},
        spectra_test_util:to_binary_string(
            TypeInfo,
            #sp_simple_type{type = boolean},
            false
        )
    ),
    ?assertMatch(
        {error, [#sp_error{type = type_mismatch}]},
        spectra_test_util:to_binary_string(
            TypeInfo,
            #sp_simple_type{type = boolean},
            "true"
        )
    ),

    %% atom
    ?assertEqual(
        {ok, <<"hello">>},
        spectra_test_util:to_binary_string(
            TypeInfo,
            #sp_simple_type{type = atom},
            hello
        )
    ),
    ?assertEqual(
        {ok, <<"hello world">>},
        spectra_test_util:to_binary_string(
            TypeInfo,
            #sp_simple_type{type = atom},
            'hello world'
        )
    ),
    ?assertMatch(
        {error, [#sp_error{type = type_mismatch}]},
        spectra_test_util:to_binary_string(
            TypeInfo,
            #sp_simple_type{type = atom},
            "hello"
        )
    ),

    %% string
    ?assertEqual(
        {ok, <<"hello">>},
        spectra_test_util:to_binary_string(
            TypeInfo,
            #sp_simple_type{type = string},
            "hello"
        )
    ),
    ?assertEqual(
        {ok, <<"">>},
        spectra_test_util:to_binary_string(
            TypeInfo,
            #sp_simple_type{type = string},
            ""
        )
    ),
    ?assertMatch(
        {error, [#sp_error{type = type_mismatch}]},
        spectra_test_util:to_binary_string(
            TypeInfo,
            #sp_simple_type{type = string},
            <<"binary">>
        )
    ),

    %% nonempty_string
    ?assertEqual(
        {ok, <<"hello">>},
        spectra_test_util:to_binary_string(
            TypeInfo,
            #sp_simple_type{type = nonempty_string},
            "hello"
        )
    ),
    ?assertMatch(
        {error, [#sp_error{type = type_mismatch}]},
        spectra_test_util:to_binary_string(
            TypeInfo,
            #sp_simple_type{type = nonempty_string},
            ""
        )
    ),

    %% binary
    ?assertEqual(
        {ok, <<"hello">>},
        spectra_test_util:to_binary_string(
            TypeInfo,
            #sp_simple_type{type = binary},
            <<"hello">>
        )
    ),
    ?assertEqual(
        {ok, <<"">>},
        spectra_test_util:to_binary_string(
            TypeInfo,
            #sp_simple_type{type = binary},
            <<"">>
        )
    ),
    ?assertMatch(
        {error, [#sp_error{type = type_mismatch}]},
        spectra_test_util:to_binary_string(
            TypeInfo,
            #sp_simple_type{type = binary},
            "string"
        )
    ),

    %% nonempty_binary
    ?assertEqual(
        {ok, <<"hello">>},
        spectra_test_util:to_binary_string(
            TypeInfo,
            #sp_simple_type{type = nonempty_binary},
            <<"hello">>
        )
    ),
    ?assertMatch(
        {error, [#sp_error{type = type_mismatch}]},
        spectra_test_util:to_binary_string(
            TypeInfo,
            #sp_simple_type{type = nonempty_binary},
            <<"">>
        )
    ),

    %% non_neg_integer
    ?assertEqual(
        {ok, <<"42">>},
        spectra_test_util:to_binary_string(
            TypeInfo,
            #sp_simple_type{type = non_neg_integer},
            42
        )
    ),
    ?assertEqual(
        {ok, <<"0">>},
        spectra_test_util:to_binary_string(
            TypeInfo,
            #sp_simple_type{type = non_neg_integer},
            0
        )
    ),
    ?assertMatch(
        {error, [#sp_error{type = type_mismatch}]},
        spectra_test_util:to_binary_string(
            TypeInfo,
            #sp_simple_type{type = non_neg_integer},
            -1
        )
    ),

    %% pos_integer
    ?assertEqual(
        {ok, <<"42">>},
        spectra_test_util:to_binary_string(
            TypeInfo,
            #sp_simple_type{type = pos_integer},
            42
        )
    ),
    ?assertMatch(
        {error, [#sp_error{type = type_mismatch}]},
        spectra_test_util:to_binary_string(
            TypeInfo,
            #sp_simple_type{type = pos_integer},
            0
        )
    ),
    ?assertMatch(
        {error, [#sp_error{type = type_mismatch}]},
        spectra_test_util:to_binary_string(
            TypeInfo,
            #sp_simple_type{type = pos_integer},
            -1
        )
    ),

    %% neg_integer
    ?assertEqual(
        {ok, <<"-42">>},
        spectra_test_util:to_binary_string(
            TypeInfo,
            #sp_simple_type{type = neg_integer},
            -42
        )
    ),
    ?assertMatch(
        {error, [#sp_error{type = type_mismatch}]},
        spectra_test_util:to_binary_string(
            TypeInfo,
            #sp_simple_type{type = neg_integer},
            0
        )
    ),
    ?assertMatch(
        {error, [#sp_error{type = type_mismatch}]},
        spectra_test_util:to_binary_string(
            TypeInfo,
            #sp_simple_type{type = neg_integer},
            42
        )
    ),

    ok.

%% Test to_binary_string/3 function - Range types
to_binary_string_range_test() ->
    TypeInfo = spectra_abstract_code:types_in_module(?MODULE),
    Range =
        #sp_range{
            type = integer,
            lower_bound = 1,
            upper_bound = 10
        },

    %% Valid values in range
    ?assertEqual({ok, <<"1">>}, spectra_test_util:to_binary_string(TypeInfo, Range, 1)),
    ?assertEqual({ok, <<"5">>}, spectra_test_util:to_binary_string(TypeInfo, Range, 5)),
    ?assertEqual(
        {ok, <<"10">>},
        spectra_test_util:to_binary_string(TypeInfo, Range, 10)
    ),

    %% Invalid values outside range
    ?assertMatch(
        {error, [#sp_error{type = type_mismatch}]},
        spectra_test_util:to_binary_string(TypeInfo, Range, 0)
    ),
    ?assertMatch(
        {error, [#sp_error{type = type_mismatch}]},
        spectra_test_util:to_binary_string(TypeInfo, Range, 11)
    ),
    ?assertMatch(
        {error, [#sp_error{type = type_mismatch}]},
        spectra_test_util:to_binary_string(TypeInfo, Range, -5)
    ),

    %% Invalid non-integer values
    ?assertMatch(
        {error, [#sp_error{type = type_mismatch}]},
        spectra_test_util:to_binary_string(TypeInfo, Range, "5")
    ),
    ?assertMatch(
        {error, [#sp_error{type = type_mismatch}]},
        spectra_test_util:to_binary_string(TypeInfo, Range, 5.5)
    ),

    ok.

%% Test to_binary_string/3 function - Literal types
to_binary_string_literal_test() ->
    TypeInfo = spectra_abstract_code:types_in_module(?MODULE),

    %% Literal atom
    AtomLiteral = resolve_type(TypeInfo, my_literal_atom, 0),
    ?assertEqual(
        {ok, <<"hello">>},
        spectra_test_util:to_binary_string(TypeInfo, AtomLiteral, hello)
    ),
    ?assertMatch(
        {error, [#sp_error{type = type_mismatch}]},
        spectra_test_util:to_binary_string(TypeInfo, AtomLiteral, world)
    ),

    %% Literal integer
    IntegerLiteral = resolve_type(TypeInfo, my_literal_integer, 0),
    ?assertEqual(
        {ok, <<"42">>},
        spectra_test_util:to_binary_string(TypeInfo, IntegerLiteral, 42)
    ),
    ?assertMatch(
        {error, [#sp_error{type = type_mismatch}]},
        spectra_test_util:to_binary_string(TypeInfo, IntegerLiteral, 43)
    ),

    %% Literal boolean
    BooleanLiteralTrue = resolve_type(TypeInfo, my_literal_boolean, 0),
    ?assertEqual(
        {ok, <<"true">>},
        spectra_test_util:to_binary_string(TypeInfo, BooleanLiteralTrue, true)
    ),
    ?assertMatch(
        {error, [#sp_error{type = type_mismatch}]},
        spectra_test_util:to_binary_string(TypeInfo, BooleanLiteralTrue, false)
    ),

    BooleanLiteralFalse = resolve_type(TypeInfo, my_literal_false, 0),
    ?assertEqual(
        {ok, <<"false">>},
        spectra_test_util:to_binary_string(TypeInfo, BooleanLiteralFalse, false)
    ),
    ?assertMatch(
        {error, [#sp_error{type = type_mismatch}]},
        spectra_test_util:to_binary_string(TypeInfo, BooleanLiteralFalse, true)
    ),

    ok.

%% Test to_binary_string/3 function - Union types
to_binary_string_union_test() ->
    TypeInfo = spectra_abstract_code:types_in_module(?MODULE),

    %% Simple union: integer | boolean
    Union = resolve_type(TypeInfo, my_union, 0),
    ?assertEqual(
        {ok, <<"42">>},
        spectra_test_util:to_binary_string(TypeInfo, Union, 42)
    ),
    ?assertEqual(
        {ok, <<"true">>},
        spectra_test_util:to_binary_string(TypeInfo, Union, true)
    ),
    ?assertEqual(
        {ok, <<"false">>},
        spectra_test_util:to_binary_string(TypeInfo, Union, false)
    ),
    ?assertMatch(
        {error, [#sp_error{type = no_match}]},
        spectra_test_util:to_binary_string(TypeInfo, Union, "not_matching")
    ),

    %% Complex union with literals: 1 | 2 | true | false
    ComplexUnion = resolve_type(TypeInfo, my_complex_union, 0),
    ?assertEqual(
        {ok, <<"1">>},
        spectra_test_util:to_binary_string(TypeInfo, ComplexUnion, 1)
    ),
    ?assertEqual(
        {ok, <<"2">>},
        spectra_test_util:to_binary_string(TypeInfo, ComplexUnion, 2)
    ),
    ?assertEqual(
        {ok, <<"true">>},
        spectra_test_util:to_binary_string(TypeInfo, ComplexUnion, true)
    ),
    ?assertEqual(
        {ok, <<"false">>},
        spectra_test_util:to_binary_string(TypeInfo, ComplexUnion, false)
    ),
    ?assertMatch(
        {error, [#sp_error{type = no_match}]},
        spectra_test_util:to_binary_string(TypeInfo, ComplexUnion, 3)
    ),
    ?assertMatch(
        {error, [#sp_error{type = no_match}]},
        spectra_test_util:to_binary_string(TypeInfo, ComplexUnion, "maybe")
    ),

    ok.

to_binary_string_union_error_accumulation_test() ->
    TypeInfo = spectra_abstract_code:types_in_module(?MODULE),
    Union = #sp_union{types = [#sp_simple_type{type = integer}, #sp_simple_type{type = boolean}]},
    {error, [#sp_error{type = no_match, ctx = Ctx}]} = spectra_test_util:to_binary_string(
        TypeInfo,
        Union,
        "not_matching"
    ),
    ActualErrors = [
        {Type, [#sp_error{type = ErrorType} || #sp_error{type = ErrorType} <- Errors]}
     || {Type, Errors} <- maps:get(errors, Ctx)
    ],
    ?assertEqual(
        [
            {#sp_simple_type{type = integer}, [#sp_error{type = type_mismatch}]},
            {#sp_simple_type{type = boolean}, [#sp_error{type = type_mismatch}]}
        ],
        ActualErrors
    ),
    ok.

%% Test to_binary_string/3 function - Type references
to_binary_string_type_reference_test() ->
    TypeInfo = spectra_abstract_code:types_in_module(?MODULE),

    %% Test various type references from the module
    ?assertEqual(
        {ok, <<"42">>},
        spectra_test_util:to_binary_string(TypeInfo, resolve_type(TypeInfo, my_integer, 0), 42)
    ),
    ?assertEqual(
        {ok, <<"3.14000000000000012434e+00">>},
        spectra_test_util:to_binary_string(TypeInfo, resolve_type(TypeInfo, my_float, 0), 3.14)
    ),
    ?assertEqual(
        {ok, <<"42">>},
        spectra_test_util:to_binary_string(TypeInfo, resolve_type(TypeInfo, my_number, 0), 42)
    ),
    ?assertEqual(
        {ok, <<"3.14000000000000012434e+00">>},
        spectra_test_util:to_binary_string(TypeInfo, resolve_type(TypeInfo, my_number, 0), 3.14)
    ),
    ?assertEqual(
        {ok, <<"true">>},
        spectra_test_util:to_binary_string(
            TypeInfo, resolve_type(TypeInfo, my_boolean, 0), true
        )
    ),
    ?assertEqual(
        {ok, <<"hello">>},
        spectra_test_util:to_binary_string(TypeInfo, resolve_type(TypeInfo, my_atom, 0), hello)
    ),
    ?assertEqual(
        {ok, <<"test">>},
        spectra_test_util:to_binary_string(
            TypeInfo, resolve_type(TypeInfo, my_string, 0), "test"
        )
    ),
    ?assertEqual(
        {ok, <<"test">>},
        spectra_test_util:to_binary_string(
            TypeInfo,
            resolve_type(TypeInfo, my_binary, 0),
            <<"test">>
        )
    ),

    %% Test range type
    ?assertEqual(
        {ok, <<"5">>},
        spectra_test_util:to_binary_string(TypeInfo, resolve_type(TypeInfo, my_range, 0), 5)
    ),
    ?assertMatch(
        {error, [#sp_error{type = type_mismatch}]},
        spectra_test_util:to_binary_string(TypeInfo, resolve_type(TypeInfo, my_range, 0), 15)
    ),

    %% Test literal types
    ?assertEqual(
        {ok, <<"hello">>},
        spectra_test_util:to_binary_string(
            TypeInfo,
            resolve_type(TypeInfo, my_literal_atom, 0),
            hello
        )
    ),
    ?assertEqual(
        {ok, <<"42">>},
        spectra_test_util:to_binary_string(
            TypeInfo,
            resolve_type(TypeInfo, my_literal_integer, 0),
            42
        )
    ),
    ?assertEqual(
        {ok, <<"true">>},
        spectra_test_util:to_binary_string(
            TypeInfo,
            resolve_type(TypeInfo, my_literal_boolean, 0),
            true
        )
    ),

    %% Test union types
    ?assertEqual(
        {ok, <<"42">>},
        spectra_test_util:to_binary_string(TypeInfo, resolve_type(TypeInfo, my_union, 0), 42)
    ),
    ?assertEqual(
        {ok, <<"true">>},
        spectra_test_util:to_binary_string(TypeInfo, resolve_type(TypeInfo, my_union, 0), true)
    ),
    ?assertEqual(
        {ok, <<"1">>},
        spectra_test_util:to_binary_string(
            TypeInfo,
            resolve_type(TypeInfo, my_complex_union, 0),
            1
        )
    ),
    ?assertEqual(
        {ok, <<"false">>},
        spectra_test_util:to_binary_string(
            TypeInfo,
            resolve_type(TypeInfo, my_complex_union, 0),
            false
        )
    ),

    ok.

%% Test to_binary_string/3 function - Unsupported types
to_binary_string_unsupported_test() ->
    TypeInfo = spectra_abstract_code:types_in_module(?MODULE),

    %% Record types are not supported for binary string conversion
    ?assertError(
        {type_not_supported, _},
        spectra_test_util:to_binary_string(
            TypeInfo,
            #sp_rec{name = some_record, fields = [], arity = 0},
            some_value
        )
    ),

    %% Unsupported simple types should error
    ?assertError(
        {type_not_supported, _},
        spectra_test_util:to_binary_string(
            TypeInfo,
            #sp_simple_type{type = pid},
            self()
        )
    ),
    ?assertError(
        {type_not_supported, _},
        spectra_test_util:to_binary_string(
            TypeInfo,
            #sp_simple_type{type = port},
            test
        )
    ),
    ?assertError(
        {type_not_supported, _},
        spectra_test_util:to_binary_string(
            TypeInfo,
            #sp_simple_type{type = reference},
            test
        )
    ),
    ?assertError(
        {type_not_supported, _},
        spectra_test_util:to_binary_string(
            TypeInfo,
            #sp_simple_type{type = bitstring},
            test
        )
    ),
    ?assertError(
        {type_not_supported, _},
        spectra_test_util:to_binary_string(
            TypeInfo,
            #sp_simple_type{
                type =
                    nonempty_bitstring
            },
            test
        )
    ),
    ?assertError(
        {type_not_supported, _},
        spectra_test_util:to_binary_string(
            TypeInfo,
            #sp_simple_type{type = none},
            test
        )
    ),

    %% Composite types should raise type_not_supported
    UnknownType = #sp_tuple{fields = any},
    ?assertError(
        {type_not_supported, UnknownType},
        spectra_test_util:to_binary_string(TypeInfo, UnknownType, some_value)
    ),

    ok.

%% Test special literal cases that are not handled by normal literal conversion
literal_edge_cases_test() ->
    TypeInfo = spectra_abstract_code:types_in_module(?MODULE),

    %% Test unsupported literal types (not atom, integer, or boolean)
    StringLiteral = #sp_literal{value = "hello"},
    ?assertMatch(
        {error, [#sp_error{type = type_mismatch}]},
        spectra_test_util:from_binary_string(TypeInfo, StringLiteral, <<"hello">>)
    ),
    ?assertMatch(
        {error, [#sp_error{type = type_mismatch}]},
        spectra_test_util:to_binary_string(TypeInfo, StringLiteral, "hello")
    ),

    %% Test float literal
    FloatLiteral = #sp_literal{value = 3.14},
    ?assertMatch(
        {error, [#sp_error{type = type_mismatch}]},
        spectra_test_util:from_binary_string(TypeInfo, FloatLiteral, <<"3.14">>)
    ),
    ?assertMatch(
        {error, [#sp_error{type = type_mismatch}]},
        spectra_test_util:to_binary_string(TypeInfo, FloatLiteral, 3.14)
    ),

    %% Test list literal
    ListLiteral = #sp_literal{value = [1, 2, 3]},
    ?assertMatch(
        {error, [#sp_error{type = type_mismatch}]},
        spectra_test_util:from_binary_string(TypeInfo, ListLiteral, <<"[1,2,3]">>)
    ),
    ?assertMatch(
        {error, [#sp_error{type = type_mismatch}]},
        spectra_test_util:to_binary_string(TypeInfo, ListLiteral, [1, 2, 3])
    ),

    ok.

%% Test remote type handling (though we can't easily test this without setting up actual remote modules)
remote_type_test() ->
    TypeInfo = spectra_abstract_code:types_in_module(?MODULE),

    %% This test primarily verifies that the remote type handling code path exists
    %% The actual functionality would require setting up modules with types, which is complex for unit tests
    %% We'll just verify that the pattern matching and basic structure work
    %% Create a mock remote type (this won't actually resolve, but will test error handling)
    RemoteType = #sp_remote_type{mfargs = {non_existent_module, some_type, []}, arity = 0},

    %% This should fail when trying to get the module types
    ?assertError(
        _,
        spectra_test_util:from_binary_string(TypeInfo, RemoteType, <<"test">>)
    ),
    ?assertError(_, spectra_test_util:to_binary_string(TypeInfo, RemoteType, test)),

    ok.

%% Test type variable handling with parameterized types
type_variables_test() ->
    TypeInfo = spectra_abstract_code:types_in_module(?MODULE),

    %% Parameterized types need concrete type arguments to work properly.
    %% The binary string module doesn't resolve type variables in isolation -
    %% that's handled by the type system when it instantiates parameterized types.
    %%
    %% What we CAN test is that:
    %% 1. Type variables in isolation are rejected (fall through to error case)
    %% 2. The type_replace_vars mechanism exists and functions correctly
    %% 3. Parameterized types without instantiation show expected error behavior
    %% Test simple variable (should fall through to error case since no instantiation)
    Var = #sp_var{name = 'T'},
    ?assertMatch(
        {error, [#sp_error{type = type_mismatch}]},
        spectra_test_util:from_binary_string(TypeInfo, Var, <<"test">>)
    ),
    ?assertMatch(
        {error, [#sp_error{type = type_mismatch}]},
        spectra_test_util:to_binary_string(TypeInfo, Var, test)
    ),

    %% Test parameterized type without concrete instantiation
    %% These should show that the type variable mechanism exists but requires instantiation
    ParamType = #sp_type_with_variables{vars = ['T'], type = #sp_var{name = 'T'}},
    ?assertMatch(
        {error, [#sp_error{type = type_mismatch}]},
        spectra_test_util:from_binary_string(TypeInfo, ParamType, <<"42">>)
    ),
    ?assertMatch(
        {error, [#sp_error{type = type_mismatch}]},
        spectra_test_util:to_binary_string(TypeInfo, ParamType, 42)
    ),

    %% Test that the apply_args function exists and works (indirectly through the module interface)
    %% This demonstrates that the type variable replacement mechanism is in place
    %% We can test that parameterized types exist in the type info but need instantiation
    %% by checking they're parsed correctly (they don't crash, but need type arguments to work)
    ?assertMatch(
        {error, [#sp_error{type = type_mismatch}]},
        spectra_test_util:from_binary_string(
            TypeInfo,
            resolve_type(TypeInfo, my_parameterized, 1),
            <<"42">>
        )
    ),

    %% Test constrained type variable - this should work like a regular integer type
    ?assertEqual(
        {ok, 42},
        spectra_test_util:from_binary_string(
            TypeInfo,
            resolve_type(TypeInfo, my_var_integer, 0),
            <<"42">>
        )
    ),
    ?assertEqual(
        {ok, <<"42">>},
        spectra_test_util:to_binary_string(
            TypeInfo, resolve_type(TypeInfo, my_var_integer, 0), 42
        )
    ),

    %% Test that it rejects non-integer values
    ?assertMatch(
        {error, [#sp_error{type = type_mismatch}]},
        spectra_test_util:from_binary_string(
            TypeInfo,
            resolve_type(TypeInfo, my_var_integer, 0),
            <<"not_a_number">>
        )
    ),

    ok.

%% Test from_binary_string/3 with invalid input data type (not a binary)
from_binary_string_invalid_input_test() ->
    TypeInfo = spectra_abstract_code:types_in_module(?MODULE),

    %% Test that passing non-binary input returns proper error
    %% Passing string instead of binary
    ?assertMatch(
        {error, [#sp_error{type = type_mismatch}]},
        spectra_test_util:from_binary_string(
            TypeInfo,
            #sp_simple_type{type = binary},
            "string"
        )
    ),

    %% Passing integer instead of binary
    ?assertMatch(
        {error, [#sp_error{type = type_mismatch}]},
        spectra_test_util:from_binary_string(
            TypeInfo,
            #sp_simple_type{type = integer},
            42
        )
    ),

    %% Passing atom instead of binary
    ?assertMatch(
        {error, [#sp_error{type = type_mismatch}]},
        spectra_test_util:from_binary_string(
            TypeInfo,
            #sp_simple_type{type = atom},
            hello
        )
    ),

    ok.

%% Test to_binary_string/3 with invalid input data type
to_binary_string_invalid_input_test() ->
    TypeInfo = spectra_abstract_code:types_in_module(?MODULE),

    %% These should fail with type_mismatch because the input doesn't match the expected type
    %% Passing string when expecting to convert from binary
    ?assertMatch(
        {error, [#sp_error{type = type_mismatch}]},
        spectra_test_util:to_binary_string(
            TypeInfo,
            #sp_simple_type{type = binary},
            "string"
        )
    ),

    %% Passing binary when expecting to convert from string
    ?assertMatch(
        {error, [#sp_error{type = type_mismatch}]},
        spectra_test_util:to_binary_string(
            TypeInfo,
            #sp_simple_type{type = string},
            <<"binary">>
        )
    ),

    %% Passing list when expecting integer
    ?assertMatch(
        {error, [#sp_error{type = type_mismatch}]},
        spectra_test_util:to_binary_string(
            TypeInfo,
            #sp_simple_type{type = integer},
            [1, 2, 3]
        )
    ),

    %% Passing string when expecting atom
    ?assertMatch(
        {error, [#sp_error{type = type_mismatch}]},
        spectra_test_util:to_binary_string(
            TypeInfo,
            #sp_simple_type{type = atom},
            "hello"
        )
    ),

    ok.

%% Test that a codec returning `continue` for a local type falls back to
%% structural decoding rather than returning {error, type_mismatch}.
binary_string_codec_continue_decode_test() ->
    ?assertEqual(
        {ok, <<"hello">>},
        spectra:decode(binary_string, codec_string_continue_module, name, <<"hello">>)
    ).

binary_string_codec_continue_encode_test() ->
    ?assertEqual(
        {ok, <<"hello">>},
        spectra:encode(binary_string, codec_string_continue_module, name, <<"hello">>)
    ).

%% A codec returning `continue` for a record type must raise type_not_supported,
%% not fall back to structural record encoding (which is unsupported).
binary_string_codec_record_continue_decode_test() ->
    ?assertError(
        {type_not_supported, _},
        spectra:decode(binary_string, codec_animal_codec, {record, cat}, <<"anything">>)
    ).

binary_string_codec_record_continue_encode_test() ->
    ?assertError(
        {type_not_supported, _},
        spectra:encode(binary_string, codec_animal_codec, {record, cat}, any_value)
    ).

binary_string_utf8_string_roundtrip_test() ->
    Data = [128, 16#1F600, 16#4E2D],
    {ok, Bin} = spectra:encode(binary_string, ?MODULE, my_string, Data),
    ?assertEqual({ok, Data}, spectra:decode(binary_string, ?MODULE, my_string, Bin)).

binary_string_utf8_nonempty_string_roundtrip_test() ->
    Data = [16#1F600, 16#4E2D],
    {ok, Bin} = spectra:encode(binary_string, ?MODULE, my_nonempty_string, Data),
    ?assertEqual({ok, Data}, spectra:decode(binary_string, ?MODULE, my_nonempty_string, Bin)).

binary_string_invalid_utf8_string_reports_context_test() ->
    ?assertMatch(
        {error, [
            #sp_error{
                type = type_mismatch,
                ctx = #{reason := invalid_utf8, rest := <<192, 0>>}
            }
        ]},
        spectra:decode(binary_string, ?MODULE, my_string, <<192, 0>>)
    ).

binary_string_incomplete_utf8_string_reports_context_test() ->
    ?assertMatch(
        {error, [
            #sp_error{
                type = type_mismatch,
                ctx = #{reason := incomplete_utf8, rest := <<194>>}
            }
        ]},
        spectra:decode(binary_string, ?MODULE, my_string, <<194>>)
    ).

binary_string_literal_error_shape_test() ->
    ?assertMatch(
        {
            {ok, 42},
            {error, [
                #sp_error{
                    type = type_mismatch,
                    ctx = #{type := #sp_literal{value = hello}, value := <<"world">>}
                }
            ]},
            {error, [
                #sp_error{
                    type = type_mismatch,
                    ctx = #{
                        type := #sp_literal{value = hello},
                        value := <<"non_existing_atom_bs_literal_xyz">>
                    }
                }
            ]},
            {error, [
                #sp_error{
                    type = type_mismatch,
                    ctx = #{type := #sp_literal{value = true}, value := <<"false">>}
                }
            ]},
            {error, [
                #sp_error{
                    type = type_mismatch,
                    ctx = #{type := #sp_literal{value = true}, value := <<"True">>}
                }
            ]},
            {error, [
                #sp_error{
                    type = type_mismatch,
                    ctx = #{type := #sp_literal{value = 42}, value := <<"43">>}
                }
            ]},
            {error, [
                #sp_error{
                    type = type_mismatch,
                    ctx = #{type := #sp_literal{value = 42}, value := <<"not_a_number">>}
                }
            ]},
            {error, [
                #sp_error{
                    type = type_mismatch,
                    ctx = #{type := #sp_literal{value = []}, value := <<"[]">>}
                }
            ]},
            {error, [
                #sp_error{
                    type = type_mismatch,
                    ctx = #{type := #sp_literal{value = hello}, value := world}
                }
            ]},
            {error, [
                #sp_error{
                    type = type_mismatch,
                    ctx = #{type := #sp_literal{value = 42}, value := 43}
                }
            ]},
            {error, [
                #sp_error{
                    type = type_mismatch,
                    ctx = #{type := #sp_literal{value = []}, value := []}
                }
            ]}
        },
        {
            spectra:decode(binary_string, ?MODULE, my_literal_integer, <<"+42">>),
            spectra:decode(binary_string, ?MODULE, my_literal_atom, <<"world">>),
            spectra:decode(
                binary_string, ?MODULE, my_literal_atom, <<"non_existing_atom_bs_literal_xyz">>
            ),
            spectra:decode(binary_string, ?MODULE, my_literal_boolean, <<"false">>),
            spectra:decode(binary_string, ?MODULE, my_literal_boolean, <<"True">>),
            spectra:decode(binary_string, ?MODULE, my_literal_integer, <<"43">>),
            spectra:decode(binary_string, ?MODULE, my_literal_integer, <<"not_a_number">>),
            spectra:decode(binary_string, ?MODULE, my_nil, <<"[]">>),
            spectra:encode(binary_string, ?MODULE, my_literal_atom, world),
            spectra:encode(binary_string, ?MODULE, my_literal_integer, 43),
            spectra:encode(binary_string, ?MODULE, my_nil, [])
        }
    ).

binary_string_unsupported_composite_types_test() ->
    Types = [
        my_map,
        my_list,
        my_nonempty_list,
        my_tuple,
        my_fun,
        my_maybe_improper_list,
        my_nonempty_improper_list
    ],
    lists:foreach(
        fun(TypeName) ->
            ?assertError(
                {type_not_supported, _},
                spectra:decode(binary_string, ?MODULE, TypeName, <<"test">>)
            ),
            ?assertError(
                {type_not_supported, _},
                spectra:encode(binary_string, ?MODULE, TypeName, test)
            )
        end,
        Types
    ).

binary_string_union_with_composite_branch_raises_test() ->
    ?assertError(
        {type_not_supported, _},
        spectra:decode(binary_string, ?MODULE, union_with_map, <<"x">>)
    ),
    ?assertError(
        {type_not_supported, _},
        spectra:encode(binary_string, ?MODULE, union_with_map, <<"x">>)
    ).
