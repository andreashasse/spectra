-module(fun_test).

-include_lib("eunit/include/eunit.hrl").

-include("../include/spectra.hrl").
-include("../include/spectra_internal.hrl").

-compile([nowarn_unused_type]).

-type fun1() :: fun().
-type fun2() :: fun((...) -> integer()).
-type fun3() :: fun(() -> integer()).
-type fun4() :: fun((integer(), atom()) -> integer()).
-type fun5() :: fun((integer(), atom()) -> fun()).
-type fun6() :: fun((integer(), atom()) -> fun((integer()) -> integer())).

-record(with_fun, {id :: integer(), handler :: fun()}).

erl_abstract_code_parses_fun_types_test() ->
    TypeInfo = spectra_abstract_code:types_in_module(?MODULE),
    Fun1Type = spectra_type_info:get_type(TypeInfo, fun1, 0),
    ?assertMatch(#sp_function{args = any, return = #sp_simple_type{type = term}}, Fun1Type),
    Fun2Type = spectra_type_info:get_type(TypeInfo, fun2, 0),
    ?assertMatch(
        #sp_function{args = any, return = #sp_simple_type{type = integer}},
        Fun2Type
    ),
    Fun3Type = spectra_type_info:get_type(TypeInfo, fun3, 0),
    ?assertMatch(#sp_function{args = [], return = #sp_simple_type{type = integer}}, Fun3Type),
    Fun4Type = spectra_type_info:get_type(TypeInfo, fun4, 0),
    ?assertMatch(
        #sp_function{
            args =
                [#sp_simple_type{type = integer}, #sp_simple_type{type = atom}],
            return = #sp_simple_type{type = integer}
        },
        Fun4Type
    ),
    Fun5Type = spectra_type_info:get_type(TypeInfo, fun5, 0),
    ?assertMatch(
        #sp_function{
            args =
                [#sp_simple_type{type = integer}, #sp_simple_type{type = atom}],
            return =
                #sp_function{args = any, return = #sp_simple_type{type = term}}
        },
        Fun5Type
    ),
    Fun6Type = spectra_type_info:get_type(TypeInfo, fun6, 0),
    ?assertMatch(
        #sp_function{
            args =
                [#sp_simple_type{type = integer}, #sp_simple_type{type = atom}],
            return =
                #sp_function{
                    args = [#sp_simple_type{type = integer}],
                    return = #sp_simple_type{type = integer}
                }
        },
        Fun6Type
    ),
    {ok, WithFunRecord} = spectra_type_info:find_record(TypeInfo, with_fun),
    ?assertEqual(
        #sp_rec{
            name = with_fun,
            fields =
                [
                    #sp_rec_field{
                        name = id,
                        binary_name = <<"id">>,
                        type = #sp_simple_type{type = integer},
                        missing = none
                    },
                    #sp_rec_field{
                        name = handler,
                        binary_name = <<"handler">>,
                        type = #sp_function{args = any, return = #sp_simple_type{type = term}},
                        missing = none
                    }
                ],
            arity = 3,
            meta = #{name => {record, with_fun}}
        },
        WithFunRecord
    ).

spectra_json_rejects_fun_data_test() ->
    Fun1 = fun() -> ok end,
    Fun2 = fun(_, _) -> 1 end,
    Fun3 = fun() -> 1 end,
    Fun4 = fun(I, A) when is_integer(I), is_atom(A) -> 1 end,
    Fun5 = fun(I, A) when is_integer(I), is_atom(A) -> fun() -> ok end end,
    Fun6 = fun(I, A) when is_integer(I), is_atom(A) -> fun(X) when is_integer(X) -> X end end,
    ?assertError(
        {type_not_supported, _},
        spectra:encode(json, ?MODULE, {type, fun1, 0}, Fun1, [pre_encoded])
    ),
    ?assertError(
        {type_not_supported, _},
        spectra:encode(json, ?MODULE, {type, fun2, 0}, Fun2, [pre_encoded])
    ),
    ?assertError(
        {type_not_supported, _},
        spectra:encode(json, ?MODULE, {type, fun3, 0}, Fun3, [pre_encoded])
    ),
    ?assertError(
        {type_not_supported, _},
        spectra:encode(json, ?MODULE, {type, fun4, 0}, Fun4, [pre_encoded])
    ),
    ?assertError(
        {type_not_supported, _},
        spectra:encode(json, ?MODULE, {type, fun5, 0}, Fun5, [pre_encoded])
    ),
    ?assertError(
        {type_not_supported, _},
        spectra:encode(json, ?MODULE, {type, fun6, 0}, Fun6, [pre_encoded])
    ).

spectra_json_rejects_fun_data_from_json_test() ->
    Data = <<"any">>,
    ?assertError(
        {type_not_supported, _},
        spectra:decode(json, ?MODULE, {type, fun1, 0}, Data, [pre_decoded])
    ),
    ?assertError(
        {type_not_supported, _},
        spectra:decode(json, ?MODULE, {type, fun2, 0}, Data, [pre_decoded])
    ),
    ?assertError(
        {type_not_supported, _},
        spectra:decode(json, ?MODULE, {type, fun3, 0}, Data, [pre_decoded])
    ),
    ?assertError(
        {type_not_supported, _},
        spectra:decode(json, ?MODULE, {type, fun4, 0}, Data, [pre_decoded])
    ),
    ?assertError(
        {type_not_supported, _},
        spectra:decode(json, ?MODULE, {type, fun5, 0}, Data, [pre_decoded])
    ),
    ?assertError(
        {type_not_supported, _},
        spectra:decode(json, ?MODULE, {type, fun6, 0}, Data, [pre_decoded])
    ).

spectra_json_rejects_record_with_fun_field_test() ->
    Record = #with_fun{id = 1, handler = fun() -> ok end},
    ?assertError(
        {type_not_supported, _},
        spectra:encode(json, ?MODULE, {record, with_fun}, Record, [pre_encoded])
    ).

spectra_json_rejects_data_containing_fun_test() ->
    DataWithFun = {ok, fun() -> ok end},
    ?assertError(
        {type_not_supported, _},
        spectra:encode(json, ?MODULE, {type, fun1, 0}, DataWithFun, [pre_encoded])
    ).
