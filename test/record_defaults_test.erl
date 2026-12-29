-module(record_defaults_test).

-include_lib("eunit/include/eunit.hrl").

-include("../include/spectra.hrl").
-include("../include/spectra_internal.hrl").

-compile(nowarn_unused_function).

-record(rec_with_defaults, {
    name :: binary(),
    status = active :: atom(),
    count = 0 :: integer(),
    opt = undefined :: undefined | binary(),
    items = [] :: [atom()],
    tag = <<"default">> :: binary()
}).

-record(rec_with_complex_defaults, {
    key :: binary(),
    pair = {ok, 1} :: {atom(), integer()},
    nonempty = [a, b] :: [atom()],
    meta = #{foo => bar} :: map()
}).

-record(rec_with_float_defaults, {
    key :: binary(),
    neg_f = -1.5 :: float(),
    pos_f = +2.5 :: float(),
    sum_f = 1.0 + 2.5 :: float(),
    div_f = 1 / 2 :: float(),
    nested_f = -(1.0 + 0.5) :: float(),
    tuple_f = {-1.5, +2.5} :: {float(), float()},
    dynamic_f = non_const_default() :: float() | undefined
}).

-spectra(#{only => [name], field_aliases => #{name => <<"secret">>}, title => <<"Filtered">>}).
-record(rec_with_direct_only, {
    name :: binary(),
    secret = <<"hidden">> :: binary()
}).

%% Expose only 'name'; excluded fields should fall back to their record defaults.
-spectra(#{only => [name]}).
-type name_only() :: #rec_with_defaults{}.

-spectra(#{only => [key]}).
-type key_only() :: #rec_with_complex_defaults{}.

-spectra(#{only => [key]}).
-type float_key_only() :: #rec_with_float_defaults{}.

-export_type([name_only/0, key_only/0, float_key_only/0]).

non_const_default() ->
    erlang:error(should_not_be_called).

excluded_atom_default_test() ->
    {ok, Result} = spectra:decode(
        json, ?MODULE, {type, name_only, 0}, #{<<"name">> => <<"alice">>}, [pre_decoded]
    ),
    ?assertEqual(
        #rec_with_defaults{
            name = <<"alice">>,
            status = active,
            count = 0,
            opt = undefined,
            items = [],
            tag = <<"default">>
        },
        Result
    ).

excluded_integer_default_test() ->
    {ok, #rec_with_defaults{count = Count}} = spectra:decode(
        json, ?MODULE, {type, name_only, 0}, #{<<"name">> => <<"bob">>}, [pre_decoded]
    ),
    ?assertEqual(0, Count).

excluded_undefined_default_test() ->
    {ok, #rec_with_defaults{opt = Opt}} = spectra:decode(
        json, ?MODULE, {type, name_only, 0}, #{<<"name">> => <<"carol">>}, [pre_decoded]
    ),
    ?assertEqual(undefined, Opt).

excluded_list_default_test() ->
    {ok, #rec_with_defaults{items = Items}} = spectra:decode(
        json, ?MODULE, {type, name_only, 0}, #{<<"name">> => <<"dave">>}, [pre_decoded]
    ),
    ?assertEqual([], Items).

excluded_binary_default_test() ->
    {ok, #rec_with_defaults{tag = Tag}} = spectra:decode(
        json, ?MODULE, {type, name_only, 0}, #{<<"name">> => <<"eve">>}, [pre_decoded]
    ),
    ?assertEqual(<<"default">>, Tag).

included_field_missing_is_error_test() ->
    ?assertMatch(
        {error, [#sp_error{location = [name], type = missing_data}]},
        spectra:decode(json, ?MODULE, {type, name_only, 0}, #{}, [pre_decoded])
    ).

excluded_tuple_default_test() ->
    {ok, #rec_with_complex_defaults{pair = Pair}} = spectra:decode(
        json, ?MODULE, {type, key_only, 0}, #{<<"key">> => <<"x">>}, [pre_decoded]
    ),
    ?assertEqual({ok, 1}, Pair).

excluded_nonempty_list_default_test() ->
    {ok, #rec_with_complex_defaults{nonempty = List}} = spectra:decode(
        json, ?MODULE, {type, key_only, 0}, #{<<"key">> => <<"x">>}, [pre_decoded]
    ),
    ?assertEqual([a, b], List).

excluded_map_default_test() ->
    {ok, #rec_with_complex_defaults{meta = Meta}} = spectra:decode(
        json, ?MODULE, {type, key_only, 0}, #{<<"key">> => <<"x">>}, [pre_decoded]
    ),
    ?assertEqual(#{foo => bar}, Meta).

excluded_float_defaults_test() ->
    ?assertEqual(
        {ok, #rec_with_float_defaults{
            key = <<"k">>,
            neg_f = -1.5,
            pos_f = 2.5,
            sum_f = 3.5,
            div_f = 0.5,
            nested_f = -1.5,
            tuple_f = {-1.5, 2.5},
            dynamic_f = undefined
        }},
        spectra:decode(
            json, ?MODULE, {type, float_key_only, 0}, #{<<"key">> => <<"k">>}, [pre_decoded]
        )
    ).

invalid_float_expressions_eval_to_undefined_test() ->
    Exprs = [
        {op, 1, '/', {float, 1, 1.0}, {float, 1, 0.0}},
        {op, 1, 'div', {float, 1, 1.5}, {integer, 1, 2}},
        {op, 1, '-', {atom, 1, foo}}
    ],
    lists:foreach(
        fun(Expr) ->
            ?assertEqual(undefined, spectra_safe_erl_eval:eval_record_default(Expr))
        end,
        Exprs
    ).

record_direct_only_and_alias_test() ->
    Rec = #rec_with_direct_only{name = <<"alice">>, secret = <<"top-secret">>},
    ?assertEqual(
        {ok, #{<<"secret">> => <<"alice">>}},
        spectra:encode(json, ?MODULE, {record, rec_with_direct_only}, Rec, [pre_encoded])
    ),
    ?assertEqual(
        {ok, #rec_with_direct_only{name = <<"alice">>, secret = <<"hidden">>}},
        spectra:decode(
            json,
            ?MODULE,
            {record, rec_with_direct_only},
            #{<<"secret">> => <<"alice">>},
            [pre_decoded]
        )
    ),
    ?assertMatch(
        {error, [#sp_error{location = [name], type = missing_data}]},
        spectra:decode(json, ?MODULE, {record, rec_with_direct_only}, #{}, [pre_decoded])
    ),
    Schema = spectra:schema(json_schema, ?MODULE, {record, rec_with_direct_only}, [pre_encoded]),
    ?assertMatch(
        #{
            title := <<"Filtered">>,
            type := <<"object">>,
            properties := #{<<"secret">> := #{type := <<"string">>}},
            required := [<<"secret">>]
        },
        Schema
    ).
