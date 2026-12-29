-module(reentrant_cache_helper).

-behaviour(spectra_codec).

-include("../include/spectra.hrl").

-opaque wrapped() :: term().
-type container() :: #{item := wrapped()}.
-spectra(#{examples_function => {?MODULE, examples, []}}).
-type exampled() :: #{account := other:account()}.

-export_type([wrapped/0, container/0, exampled/0]).
-export([
    '__spectra_type_info__'/0,
    encode/6,
    decode/6,
    schema/5,
    examples/0,
    fetch_count/0,
    reset_count/0
]).

'__spectra_type_info__'() ->
    Count = fetch_count(),
    erlang:put({?MODULE, fetch_count}, Count + 1),
    spectra_abstract_code:types_in_module(?MODULE).

fetch_count() ->
    case erlang:get({?MODULE, fetch_count}) of
        undefined -> 0;
        N -> N
    end.

reset_count() ->
    erlang:erase({?MODULE, fetch_count}),
    ok.

examples() ->
    {ok, _} = spectra:encode(json, other, account, #{id => "ex", balance => 10}),
    Cache = erlang:get({spectra_module_types, local_cache}),
    true = is_map_key(?MODULE, Cache),
    true = is_map_key(other, Cache),
    [#{account => #{id => "ex", balance => 10}}].

encode(json, _CallerTypeInfo, {type, wrapped, 0}, _TargetType, catch_inner_error, _Config) ->
    {ok, _} = spectra:encode(json, other, account, #{id => "1", balance => 42}, [pre_encoded]),
    try
        spectra:encode(json, nonexistent_reentrant_mod_xyz, missing_type, #{})
    catch
        error:{module_types_not_found, nonexistent_reentrant_mod_xyz, _} ->
            ok
    end,
    assert_outer_cached(),
    {ok, <<"caught">>};
encode(json, _CallerTypeInfo, {type, wrapped, 0}, _TargetType, uncaught_error, _Config) ->
    erlang:error(reentrant_boom);
encode(json, _CallerTypeInfo, {type, wrapped, 0}, _TargetType, Account, _Config) ->
    {ok, Encoded} = spectra:encode(json, other, account, Account, [pre_encoded]),
    assert_outer_cached(),
    {ok, Encoded};
encode(_, _, _, _, _, _) ->
    continue.

decode(json, _CallerTypeInfo, {type, wrapped, 0}, _TargetType, <<"catch_inner_error">>, _Config) ->
    {ok, _} = spectra:decode(
        json, other, account, #{<<"id">> => <<"1">>, <<"balance">> => 42}, [pre_decoded]
    ),
    try
        spectra:decode(json, nonexistent_reentrant_mod_xyz, missing_type, <<"{}">>)
    catch
        error:{module_types_not_found, nonexistent_reentrant_mod_xyz, _} ->
            ok
    end,
    assert_outer_cached(),
    {ok, caught};
decode(json, _CallerTypeInfo, {type, wrapped, 0}, _TargetType, <<"uncaught_error">>, _Config) ->
    erlang:error(reentrant_boom);
decode(json, _CallerTypeInfo, {type, wrapped, 0}, _TargetType, Json, _Config) ->
    {ok, Decoded} = spectra:decode(json, other, account, Json, [pre_decoded]),
    assert_outer_cached(),
    {ok, Decoded};
decode(_, _, _, _, _, _) ->
    continue.

schema(json_schema, _CallerTypeInfo, {type, wrapped, 0}, _TargetType, _Config) ->
    _ = spectra:schema(json_schema, other, account, [pre_encoded]),
    assert_outer_cached(),
    #{type => <<"object">>};
schema(_, _, _, _, _) ->
    continue.

assert_outer_cached() ->
    Cache = erlang:get({spectra_module_types, local_cache}),
    true = is_map(Cache),
    true = is_map_key(?MODULE, Cache),
    true = is_map_key(other, Cache),
    true = erlang:get({spectra_module_types, local_cache_active}),
    ok.
