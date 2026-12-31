-module(maybe_improper_list_test).

-include_lib("eunit/include/eunit.hrl").

-include("../include/spectra.hrl").
-include("../include/spectra_internal.hrl").

-compile([nowarn_unused_type]).

-type empty_improper() :: maybe_improper_list().
-type iolist1() :: maybe_improper_list(string(), binary()).
-type iolist2() :: maybe_improper_list(string(), string()).
-type iolist3() :: maybe_improper_list(string(), maybe_improper_list(binary(), string())).
-type iolist4() :: maybe_improper_list(binary(), binary()).
-type iolist5() :: maybe_improper_list(binary(), maybe_improper_list(string(), binary())).
-type non_empty_iolist1() :: nonempty_improper_list(string(), binary()).
-type nonempty_maybe_improper0() :: nonempty_maybe_improper_list().
-type nonempty_maybe_improper2() :: nonempty_maybe_improper_list(string(), binary()).

erl_abstract_code_parses_maybe_improper_list_types_test() ->
    TypeInfo = spectra_abstract_code:types_in_module(?MODULE),
    EmptyImproperType = spectra_type_info:get_type(TypeInfo, empty_improper, 0),
    ?assertMatch(
        #sp_maybe_improper_list{
            elements = #sp_simple_type{type = term},
            tail = #sp_simple_type{type = term}
        },
        EmptyImproperType
    ),
    Iolist1Type = spectra_type_info:get_type(TypeInfo, iolist1, 0),
    ?assertMatch(
        #sp_maybe_improper_list{
            elements = #sp_simple_type{type = string},
            tail = #sp_simple_type{type = binary}
        },
        Iolist1Type
    ),
    Iolist2Type = spectra_type_info:get_type(TypeInfo, iolist2, 0),
    ?assertMatch(
        #sp_maybe_improper_list{
            elements = #sp_simple_type{type = string},
            tail = #sp_simple_type{type = string}
        },
        Iolist2Type
    ),
    Iolist3Type = spectra_type_info:get_type(TypeInfo, iolist3, 0),
    ?assertMatch(
        #sp_maybe_improper_list{
            elements = #sp_simple_type{type = string},
            tail =
                #sp_maybe_improper_list{
                    elements =
                        #sp_simple_type{
                            type =
                                binary
                        },
                    tail =
                        #sp_simple_type{
                            type =
                                string
                        }
                }
        },
        Iolist3Type
    ),
    Iolist4Type = spectra_type_info:get_type(TypeInfo, iolist4, 0),
    ?assertMatch(
        #sp_maybe_improper_list{
            elements = #sp_simple_type{type = binary},
            tail = #sp_simple_type{type = binary}
        },
        Iolist4Type
    ),
    Iolist5Type = spectra_type_info:get_type(TypeInfo, iolist5, 0),
    ?assertMatch(
        #sp_maybe_improper_list{
            elements = #sp_simple_type{type = binary},
            tail =
                #sp_maybe_improper_list{
                    elements =
                        #sp_simple_type{
                            type =
                                string
                        },
                    tail =
                        #sp_simple_type{
                            type =
                                binary
                        }
                }
        },
        Iolist5Type
    ),
    NonEmptyIolist1Type = spectra_type_info:get_type(TypeInfo, non_empty_iolist1, 0),
    ?assertMatch(
        #sp_nonempty_improper_list{
            elements = #sp_simple_type{type = string},
            tail = #sp_simple_type{type = binary}
        },
        NonEmptyIolist1Type
    ),
    NonEmptyMaybe0Type = spectra_type_info:get_type(TypeInfo, nonempty_maybe_improper0, 0),
    ?assertMatch(
        #sp_nonempty_improper_list{
            elements = #sp_simple_type{type = term},
            tail = #sp_simple_type{type = term}
        },
        NonEmptyMaybe0Type
    ),
    NonEmptyMaybe2Type = spectra_type_info:get_type(TypeInfo, nonempty_maybe_improper2, 0),
    ?assertMatch(
        #sp_nonempty_improper_list{
            elements = #sp_simple_type{type = string},
            tail = #sp_union{
                types = [
                    #sp_simple_type{type = binary},
                    #sp_literal{value = [], binary_value = <<"[]">>}
                ]
            }
        },
        NonEmptyMaybe2Type
    ),
    ok.

spectra_json_handles_maybe_improper_list_data_test() ->
    Iolist1 = ["hello", <<"world">>],
    ?assertError(
        {type_not_supported, _},
        spectra:encode(json, ?MODULE, {type, iolist1, 0}, Iolist1, [pre_encoded])
    ),
    ?assertError(
        {type_not_supported, _},
        spectra:encode(json, ?MODULE, {type, non_empty_iolist1, 0}, Iolist1, [pre_encoded])
    ),
    ok.

spectra_json_handles_maybe_improper_list_data_from_json_test() ->
    Data = <<"[]">>,
    ?assertError(
        {type_not_supported, _},
        spectra:decode(json, ?MODULE, {type, iolist1, 0}, Data, [pre_decoded])
    ),
    ?assertError(
        {type_not_supported, _},
        spectra:decode(json, ?MODULE, {type, non_empty_iolist1, 0}, Data, [pre_decoded])
    ),
    ok.

spectra_json_schema_handles_maybe_improper_list_test() ->
    ?assertError(
        {type_not_supported, _},
        spectra:schema(json_schema, ?MODULE, {type, iolist1, 0}, [pre_encoded])
    ),
    ok.

spectra_json_schema_handles_nonempty_improper_list_test() ->
    ?assertError(
        {type_not_supported, _},
        spectra:schema(json_schema, ?MODULE, {type, non_empty_iolist1, 0}, [pre_encoded])
    ),
    ok.

spectra_nonempty_maybe_improper_list_unsupported_test() ->
    Data = ["hello", <<"world">>],
    ?assertError(
        {type_not_supported, _},
        spectra:encode(json, ?MODULE, {type, nonempty_maybe_improper0, 0}, Data, [pre_encoded])
    ),
    ?assertError(
        {type_not_supported, _},
        spectra:encode(json, ?MODULE, {type, nonempty_maybe_improper2, 0}, Data, [pre_encoded])
    ),
    ?assertError(
        {type_not_supported, _},
        spectra:decode(json, ?MODULE, {type, nonempty_maybe_improper0, 0}, <<"[]">>, [pre_decoded])
    ),
    ?assertError(
        {type_not_supported, _},
        spectra:decode(json, ?MODULE, {type, nonempty_maybe_improper2, 0}, <<"[]">>, [pre_decoded])
    ),
    ?assertError(
        {type_not_supported, _},
        spectra:schema(json_schema, ?MODULE, {type, nonempty_maybe_improper0, 0}, [pre_encoded])
    ),
    ?assertError(
        {type_not_supported, _},
        spectra:schema(json_schema, ?MODULE, {type, nonempty_maybe_improper2, 0}, [pre_encoded])
    ),
    ok.
