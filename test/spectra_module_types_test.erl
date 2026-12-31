-module(spectra_module_types_test).

-include_lib("eunit/include/eunit.hrl").

-include("../include/spectra_internal.hrl").

get_module_types_without_cache_test() ->
    TypeInfo = spectra_module_types:get(other, #sp_config{module_types_cache = none}),
    ?assert(is_record(TypeInfo, type_info)),
    ?assertMatch({ok, _}, spectra_type_info:find_type(TypeInfo, account, 0)).

get_module_types_with_persistent_cache_test() ->
    spectra_module_types:clear(other),
    TypeInfo1 = spectra_module_types:get(other, #sp_config{module_types_cache = persistent}),
    ?assert(is_record(TypeInfo1, type_info)),
    TypeInfo2 = spectra_module_types:get(other, #sp_config{module_types_cache = persistent}),
    ?assertEqual(TypeInfo1, TypeInfo2),
    spectra_module_types:clear(other).

get_module_types_with_local_cache_test() ->
    spectra_module_types:clear_local(),
    TypeInfo1 = spectra_module_types:get(other, #sp_config{module_types_cache = local}),
    ?assert(is_record(TypeInfo1, type_info)),
    TypeInfo2 = spectra_module_types:get(other, #sp_config{module_types_cache = local}),
    ?assertEqual(TypeInfo1, TypeInfo2),
    spectra_module_types:clear_local().

cache_clear_test() ->
    _TypeInfo1 = spectra_module_types:get(other, #sp_config{module_types_cache = persistent}),
    ok = spectra_module_types:clear(other),
    TypeInfo2 = spectra_module_types:get(other, #sp_config{module_types_cache = persistent}),
    ?assert(is_record(TypeInfo2, type_info)),
    spectra_module_types:clear(other).

local_cache_clear_test() ->
    _TypeInfo1 = spectra_module_types:get(other, #sp_config{module_types_cache = local}),
    ok = spectra_module_types:clear_local(),
    TypeInfo2 = spectra_module_types:get(other, #sp_config{module_types_cache = local}),
    ?assert(is_record(TypeInfo2, type_info)),
    spectra_module_types:clear_local().

get_nonexistent_module_test() ->
    ?assertError(
        {module_types_not_found, nonexistent_module_xyz, nofile},
        spectra_module_types:get(nonexistent_module_xyz, #sp_config{module_types_cache = none})
    ).

get_nonexistent_module_with_persistent_cache_test() ->
    ?assertError(
        {module_types_not_found, nonexistent_module_abc, nofile},
        spectra_module_types:get(nonexistent_module_abc, #sp_config{module_types_cache = persistent})
    ).

cache_consistency_test() ->
    spectra_module_types:clear(other),
    TypeInfo1 = spectra_module_types:get(other, #sp_config{module_types_cache = persistent}),
    TypeInfo2 = spectra_module_types:get(other, #sp_config{module_types_cache = persistent}),
    TypeInfo3 = spectra_module_types:get(other, #sp_config{module_types_cache = persistent}),
    ?assertEqual(TypeInfo1, TypeInfo2),
    ?assertEqual(TypeInfo2, TypeInfo3),
    _AccountType = spectra_type_info:get_type(TypeInfo3, account, 0),
    spectra_module_types:clear(other).

local_cache_consistency_test() ->
    spectra_module_types:clear_local(),
    TypeInfo1 = spectra_module_types:get(other, #sp_config{module_types_cache = local}),
    TypeInfo2 = spectra_module_types:get(other, #sp_config{module_types_cache = local}),
    TypeInfo3 = spectra_module_types:get(other, #sp_config{module_types_cache = local}),
    ?assertEqual(TypeInfo1, TypeInfo2),
    ?assertEqual(TypeInfo2, TypeInfo3),
    spectra_module_types:clear_local().

get_module_with_type_info_fun_without_cache_test() ->
    TypeInfo = spectra_module_types:get(
        spectra_test_module_with_spectra, #sp_config{module_types_cache = none}
    ),
    ?assert(is_record(TypeInfo, type_info)),
    ?assertMatch({ok, _}, spectra_type_info:find_type(TypeInfo, my_type, 0)).

get_module_with_type_info_fun_with_persistent_cache_test() ->
    spectra_module_types:clear(spectra_test_module_with_spectra),
    TypeInfo1 = spectra_module_types:get(
        spectra_test_module_with_spectra, #sp_config{module_types_cache = persistent}
    ),
    ?assert(is_record(TypeInfo1, type_info)),
    TypeInfo2 = spectra_module_types:get(
        spectra_test_module_with_spectra, #sp_config{module_types_cache = persistent}
    ),
    ?assertEqual(TypeInfo1, TypeInfo2),
    spectra_module_types:clear(spectra_test_module_with_spectra).

local_cache_cleared_after_spectra_decode_test() ->
    %% The local cache is stored in the process dictionary; verify it is
    %% absent after a spectra:decode/4 call returns (try...after cleanup).
    spectra_module_types:clear_local(),
    _ = spectra:decode(json, other, account, <<"null">>),
    ?assertEqual(undefined, erlang:get({spectra_module_types, local_cache})).

local_cache_cleared_after_spectra_encode_test() ->
    spectra_module_types:clear_local(),
    _ = spectra:encode(json, other, account, undefined),
    ?assertEqual(undefined, erlang:get({spectra_module_types, local_cache})).

reentrant_codec_preserves_outer_local_cache_test() ->
    spectra_module_types:clear_local(),
    reentrant_cache_helper:reset_count(),
    Account = #{id => "1", balance => 42},
    EncodeRes = spectra:encode(json, reentrant_cache_helper, container, #{item => Account}, [
        pre_encoded
    ]),
    CountAfterEncode = reentrant_cache_helper:fetch_count(),
    CacheAfterEncode = erlang:get({spectra_module_types, local_cache}),
    ActiveAfterEncode = erlang:get({spectra_module_types, local_cache_active}),
    DecodeRes = spectra:decode(
        json,
        reentrant_cache_helper,
        container,
        #{<<"item">> => #{<<"id">> => <<"1">>, <<"balance">> => 42}},
        [pre_decoded]
    ),
    CountAfterDecode = reentrant_cache_helper:fetch_count(),
    CacheAfterDecode = erlang:get({spectra_module_types, local_cache}),
    ActiveAfterDecode = erlang:get({spectra_module_types, local_cache_active}),
    reentrant_cache_helper:reset_count(),
    ?assertEqual(
        {
            {ok, #{<<"item">> => #{<<"id">> => <<"1">>, <<"balance">> => 42}}},
            1,
            undefined,
            undefined,
            {ok, #{item => Account}},
            2,
            undefined,
            undefined
        },
        {
            EncodeRes,
            CountAfterEncode,
            CacheAfterEncode,
            ActiveAfterEncode,
            DecodeRes,
            CountAfterDecode,
            CacheAfterDecode,
            ActiveAfterDecode
        }
    ).

reentrant_examples_function_preserves_outer_local_cache_test() ->
    spectra_module_types:clear_local(),
    reentrant_cache_helper:reset_count(),
    Schema = spectra:schema(json_schema, reentrant_cache_helper, exampled, [pre_encoded]),
    Count = reentrant_cache_helper:fetch_count(),
    CacheAfter = erlang:get({spectra_module_types, local_cache}),
    ActiveAfter = erlang:get({spectra_module_types, local_cache_active}),
    reentrant_cache_helper:reset_count(),
    ?assertMatch(
        {
            #{examples := [#{<<"account">> := #{<<"id">> := <<"ex">>, <<"balance">> := 10}}]},
            1,
            undefined,
            undefined
        },
        {Schema, Count, CacheAfter, ActiveAfter}
    ).

reentrant_openapi_preserves_outer_local_cache_test() ->
    spectra_module_types:clear_local(),
    reentrant_cache_helper:reset_count(),
    Resp = spectra_openapi:response_with_body(
        spectra_openapi:response(200, <<"ok">>),
        reentrant_cache_helper,
        {type, exampled, 0}
    ),
    Endpoint = spectra_openapi:add_response(
        spectra_openapi:endpoint(get, <<"/example">>),
        Resp
    ),
    {ok, _Spec} = spectra_openapi:to_openapi(
        #{title => <<"Test">>, version => <<"1.0.0">>},
        [Endpoint],
        [],
        [pre_encoded]
    ),
    Count = reentrant_cache_helper:fetch_count(),
    CacheAfter = erlang:get({spectra_module_types, local_cache}),
    ActiveAfter = erlang:get({spectra_module_types, local_cache_active}),
    reentrant_cache_helper:reset_count(),
    ?assertEqual({1, undefined, undefined}, {Count, CacheAfter, ActiveAfter}).

reentrant_inner_error_caught_preserves_outer_local_cache_test() ->
    spectra_module_types:clear_local(),
    reentrant_cache_helper:reset_count(),
    EncodeRes = spectra:encode(
        json, reentrant_cache_helper, container, #{item => catch_inner_error}, [pre_encoded]
    ),
    DecodeRes = spectra:decode(
        json, reentrant_cache_helper, container, #{<<"item">> => <<"catch_inner_error">>}, [
            pre_decoded
        ]
    ),
    CacheAfter = erlang:get({spectra_module_types, local_cache}),
    ActiveAfter = erlang:get({spectra_module_types, local_cache_active}),
    reentrant_cache_helper:reset_count(),
    ?assertEqual(
        {{ok, #{<<"item">> => <<"caught">>}}, {ok, #{item => caught}}, undefined, undefined},
        {EncodeRes, DecodeRes, CacheAfter, ActiveAfter}
    ).

reentrant_uncaught_error_clears_local_cache_test() ->
    spectra_module_types:clear_local(),
    ?assertError(
        reentrant_boom,
        spectra:encode(json, reentrant_cache_helper, container, #{item => uncaught_error}, [
            pre_encoded
        ])
    ),
    EncState = {
        erlang:get({spectra_module_types, local_cache}),
        erlang:get({spectra_module_types, local_cache_active})
    },
    ?assertError(
        reentrant_boom,
        spectra:decode(
            json, reentrant_cache_helper, container, #{<<"item">> => <<"uncaught_error">>}, [
                pre_decoded
            ]
        )
    ),
    DecState = {
        erlang:get({spectra_module_types, local_cache}),
        erlang:get({spectra_module_types, local_cache_active})
    },
    ?assertEqual({{undefined, undefined}, {undefined, undefined}}, {EncState, DecState}).

with_local_cache_mixed_config_modes_test() ->
    spectra_module_types:clear_local(),
    LocalConfig = #sp_config{module_types_cache = local},
    NoneConfig = #sp_config{module_types_cache = none},
    PersConfig = #sp_config{module_types_cache = persistent},
    spectra_module_types:with_local_cache(LocalConfig, fun() ->
        _ = spectra_module_types:get(other, LocalConfig),
        _ = spectra_module_types:with_local_cache(NoneConfig, fun() ->
            spectra_module_types:get(other, NoneConfig)
        end),
        _ = spectra_module_types:with_local_cache(PersConfig, fun() ->
            spectra_module_types:get(other, PersConfig)
        end),
        ?assertMatch(#{other := _}, erlang:get({spectra_module_types, local_cache}))
    end),
    ?assertEqual(
        {undefined, undefined},
        {
            erlang:get({spectra_module_types, local_cache}),
            erlang:get({spectra_module_types, local_cache_active})
        }
    ),
    spectra_module_types:with_local_cache(NoneConfig, fun() ->
        _ = spectra_module_types:with_local_cache(LocalConfig, fun() ->
            spectra_module_types:get(other, LocalConfig)
        end),
        ?assertEqual(
            {undefined, undefined},
            {
                erlang:get({spectra_module_types, local_cache}),
                erlang:get({spectra_module_types, local_cache_active})
            }
        )
    end),
    spectra_module_types:clear(other).

reentrant_nested_schema_preserves_outer_local_cache_test() ->
    spectra_module_types:clear_local(),
    reentrant_cache_helper:reset_count(),
    Schema = spectra:schema(json_schema, reentrant_cache_helper, container, [pre_encoded]),
    Count = reentrant_cache_helper:fetch_count(),
    CacheAfter = erlang:get({spectra_module_types, local_cache}),
    ActiveAfter = erlang:get({spectra_module_types, local_cache_active}),
    reentrant_cache_helper:reset_count(),
    ?assertMatch(
        {#{properties := #{<<"item">> := #{type := <<"object">>}}}, 1, undefined, undefined},
        {Schema, Count, CacheAfter, ActiveAfter}
    ).
