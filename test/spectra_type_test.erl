-module(spectra_type_test).

-include_lib("eunit/include/eunit.hrl").
-include("../include/spectra.hrl").
-include("../include/spectra_internal.hrl").

-compile(nowarn_unused_type).

-type both_missing() :: integer() | undefined | nil.
-type only_undef() :: integer() | undefined.
-type alias_undef() :: undefined.
-type aliased_missing() :: integer() | alias_undef().
-type plain_atom() :: atom().
-type local_box(T) :: T.
-type remote_nullable_bin() :: missing_remote_helper:nullable_binary().
-type remote_nullable_nil() :: missing_remote_helper:nullable_nil().
-type remote_required_bin() :: missing_remote_helper:required_binary().
-type remote_box_undef() :: missing_remote_helper:box(undefined).
-type remote_opt_box_nil() :: missing_remote_helper:opt_box(nil).
-type remote_box_int() :: missing_remote_helper:box(integer()).
-type remote_recursive_opt() :: missing_remote_helper:recursive_opt().
-type remote_recursive_req() :: missing_remote_helper:recursive_req().

-type remote_fields_map() :: #{
    req := remote_required_bin(),
    opt_undef := remote_nullable_bin(),
    opt_nil := remote_nullable_nil(),
    boxed_undef := local_box(undefined),
    remote_boxed_undef := remote_box_undef(),
    boxed_int := local_box(integer())
}.

-type assoc_missing_remote_map() :: #{
    present := binary(),
    absent_remote => nonexistent_missing_remote_mod:some_type()
}.

-record(remote_fields_rec, {
    req :: remote_required_bin(),
    opt_undef :: remote_nullable_bin(),
    opt_nil :: remote_nullable_nil(),
    boxed_undef :: remote_box_undef(),
    boxed_int :: local_box(integer())
}).

-type remote_nullable_list() :: [remote_nullable_bin()].
-type remote_codec_maybe_map() :: #{f := missing_remote_codec_helper:custom_maybe()}.
-type local_continue_maybe() :: binary() | undefined.
-type local_continue_maybe_map() :: #{f := local_continue_maybe()}.
-type non_regular_int() :: missing_remote_helper:non_regular(integer()).
-type non_regular_undef() :: missing_remote_helper:non_regular(undefined).
-type remote_nullable_typed_map() :: #{binary() => remote_nullable_bin()}.
-type remote_alias_codec_map() :: #{f := missing_remote_helper:codec_alias_outer()}.
-type local_bin() :: binary().
-type shadowed_name() :: binary().
-type local_undef_alias() :: binary() | undefined.
-type remote_opt_local_bin_map() :: #{f := missing_remote_helper:opt_box(local_bin())}.
-type remote_opt_shadowed_map() :: #{f := missing_remote_helper:opt_box(shadowed_name())}.
-type remote_opt_local_undef_map() :: #{f := missing_remote_helper:opt_box(local_undef_alias())}.
-type branching_map() :: #{f := missing_remote_helper:branching_non_regular(binary())}.
-type only_nil() :: binary() | nil.
-type both_undef_first() :: integer() | nil | undefined.
-type both_nil_first() :: integer() | undefined | nil.
-type remote_or_undef() :: remote_nullable_bin() | undefined.
-type remote_or_both() :: remote_nullable_bin() | nil | undefined.
-type local_loop() :: local_loop().
-type local_mutual_opt_a() :: local_mutual_opt_b() | undefined.
-type local_mutual_opt_b() :: local_mutual_opt_a().
-type local_param_loop(T) :: local_param_loop(T).
-type local_box_undef() :: local_box(alias_undef()).
-type local_box_remote() :: local_box(remote_nullable_bin()).
-type unbound_var_box(T) :: #{val := T, keep := only_undef()}.
-type unbound_var_undef_box() :: unbound_var_box(undefined).
-type typed_undef_map() :: #{binary() => only_undef()}.
-type typed_both_map() :: #{binary() => both_undef_first()}.
-type typed_atom_map() :: #{binary() => atom()}.
-type typed_non_matching_remote_map() :: #{integer() => nonexistent_missing_typed_mod:t()}.
-type alias_nil() :: nil.
-type local_param_loop_int() :: local_param_loop(integer()).
-type order_div_undef() :: alias_nil() | local_param_loop(integer()) | alias_undef().
-type order_div_nil() :: alias_undef() | local_param_loop(integer()) | alias_nil().
-type var_after_undef(T) :: undefined | T.
-type var_before_undef(T) :: T | undefined.
-type var_before_both(T) :: T | nil | undefined.
-type all_missing_map() :: #{
    bu := both_undef_first(),
    bn := both_nil_first(),
    ou := only_undef(),
    on := only_nil(),
    pa := plain_atom()
}.
-record(all_missing_rec, {
    bu :: both_undef_first(),
    bn :: both_nil_first(),
    ou :: only_undef(),
    on :: only_nil(),
    pa :: plain_atom()
}).

-record(override_req_rec, {f :: integer()}).
-record(override_opt_rec, {f :: integer() | undefined}).
-type override_req_to_undef() :: #override_req_rec{f :: undefined}.
-type override_opt_to_int() :: #override_opt_rec{f :: integer()}.

update_meta_adds_key_test() ->
    Type = #sp_simple_type{type = integer, meta = #{}},
    Updated = spectra_type:update_meta(Type, #{name => {type, my_int, 0}}),
    ?assertEqual(#{name => {type, my_int, 0}}, spectra_type:get_meta(Updated)).

update_meta_preserves_existing_keys_test() ->
    Type = #sp_simple_type{type = integer, meta = #{name => {type, existing, 0}}},
    Updated = spectra_type:update_meta(Type, #{parameters => #{min_length => 1}}),
    ?assertEqual(
        #{name => {type, existing, 0}, parameters => #{min_length => 1}},
        spectra_type:get_meta(Updated)
    ).

update_meta_overwrites_existing_key_test() ->
    Type = #sp_simple_type{type = integer, meta = #{name => {type, old_name, 0}}},
    Updated = spectra_type:update_meta(Type, #{name => {type, new_name, 0}}),
    ?assertEqual(#{name => {type, new_name, 0}}, spectra_type:get_meta(Updated)).

update_meta_empty_updates_test() ->
    Meta = #{name => {type, my_type, 0}},
    Type = #sp_simple_type{type = integer, meta = Meta},
    Updated = spectra_type:update_meta(Type, #{}),
    ?assertEqual(Meta, spectra_type:get_meta(Updated)).

update_meta_preserves_type_test() ->
    Type = #sp_union{types = [], meta = #{name => {type, my_union, 0}}},
    Updated = spectra_type:update_meta(Type, #{parameters => foo}),
    ?assertMatch(#sp_union{}, Updated),
    ?assertEqual(
        #{name => {type, my_union, 0}, parameters => foo},
        spectra_type:get_meta(Updated)
    ).

is_missing_value_test() ->
    TypeInfo = spectra_abstract_code:types_in_module(?MODULE),
    BothMissing = spectra_type_info:get_type(TypeInfo, both_missing, 0),
    OnlyUndef = spectra_type_info:get_type(TypeInfo, only_undef, 0),
    AliasedMissing = spectra_type_info:get_type(TypeInfo, aliased_missing, 0),
    PlainAtom = spectra_type_info:get_type(TypeInfo, plain_atom, 0),
    ?assert(spectra_type:is_missing_value(TypeInfo, BothMissing, undefined)),
    ?assert(spectra_type:is_missing_value(TypeInfo, BothMissing, nil)),
    ?assertNot(spectra_type:is_missing_value(TypeInfo, BothMissing, 42)),
    ?assert(spectra_type:is_missing_value(TypeInfo, OnlyUndef, undefined)),
    ?assertNot(spectra_type:is_missing_value(TypeInfo, OnlyUndef, nil)),
    ?assert(spectra_type:is_missing_value(TypeInfo, AliasedMissing, undefined)),
    ?assertNot(spectra_type:is_missing_value(TypeInfo, AliasedMissing, nil)),
    ?assertNot(spectra_type:is_missing_value(TypeInfo, PlainAtom, undefined)),
    ?assertNot(spectra_type:is_missing_value(TypeInfo, PlainAtom, nil)),
    ?assertNot(spectra_type:is_missing_value(TypeInfo, PlainAtom, foo)).

can_be_missing_remote_and_parameterized_test() ->
    spectra_module_types:clear_local(),
    TypeInfo = spectra_abstract_code:types_in_module(?MODULE),
    Config = spectra:get_config(),
    Get = fun(Name) -> spectra_type_info:get_type(TypeInfo, Name, 0) end,
    Arity2Res = spectra_type:can_be_missing(TypeInfo, Get(remote_nullable_bin)),
    CacheAfterArity2 = {
        erlang:get({spectra_module_types, local_cache}),
        erlang:get({spectra_module_types, local_cache_active})
    },
    Arity3IsMissingRes = spectra_type:is_missing_value(
        TypeInfo, Get(remote_nullable_bin), undefined
    ),
    CacheAfterArity3 = {
        erlang:get({spectra_module_types, local_cache}),
        erlang:get({spectra_module_types, local_cache_active})
    },
    try
        ?assertMatch(
            {
                {true, undefined},
                {undefined, undefined},
                true,
                {undefined, undefined},
                {true, undefined},
                {true, nil},
                false,
                {true, undefined},
                {true, nil},
                false,
                {true, undefined},
                false,
                {true, undefined},
                false,
                true,
                true,
                false
            },
            {
                Arity2Res,
                CacheAfterArity2,
                Arity3IsMissingRes,
                CacheAfterArity3,
                spectra_type:can_be_missing(TypeInfo, Get(remote_nullable_bin), Config),
                spectra_type:can_be_missing(TypeInfo, Get(remote_nullable_nil), Config),
                spectra_type:can_be_missing(TypeInfo, Get(remote_required_bin), Config),
                spectra_type:can_be_missing(TypeInfo, Get(remote_box_undef), Config),
                spectra_type:can_be_missing(TypeInfo, Get(remote_opt_box_nil), Config),
                spectra_type:can_be_missing(TypeInfo, Get(remote_box_int), Config),
                spectra_type:can_be_missing(TypeInfo, Get(remote_recursive_opt), Config),
                spectra_type:can_be_missing(TypeInfo, Get(remote_recursive_req), Config),
                spectra_type:can_be_missing(
                    TypeInfo,
                    spectra_util:apply_args(
                        TypeInfo,
                        spectra_type_info:get_type(TypeInfo, local_box, 1),
                        [spectra_type_info:get_type(TypeInfo, alias_undef, 0)]
                    ),
                    Config
                ),
                spectra_type:is_missing_value(TypeInfo, Get(remote_nullable_bin), nil, Config),
                spectra_type:is_missing_value(TypeInfo, Get(remote_nullable_nil), nil, Config),
                spectra_type:is_missing_value(TypeInfo, Get(remote_box_undef), undefined, Config),
                spectra_type:is_missing_value(TypeInfo, Get(remote_required_bin), undefined, Config)
            }
        )
    after
        spectra_module_types:clear_local()
    end.

can_be_missing_respects_custom_codec_without_debug_info_test() ->
    Mod = no_debug_info_missing_mod,
    Code =
        "-module(no_debug_info_missing_mod).\n"
        "-compile([nowarn_unused_type]).\n"
        "-type maybe_val() :: binary() | undefined.\n"
        "-export_type([maybe_val/0]).\n",
    Forms = spectra_test_compile:parse_module(Code),
    {ok, Mod, BeamBinary} = compile:forms(Forms, [binary, return_errors]),
    TempFile = spectra_test_compile:temp_beam_path("no_debug_info_missing_mod"),
    ok = file:write_file(TempFile, BeamBinary),
    CallerCode =
        "-module(no_debug_info_caller_mod).\n"
        "-compile([nowarn_unused_type]).\n"
        "-type ref_t() :: no_debug_info_missing_mod:maybe_val().\n"
        "-export_type([ref_t/0]).\n",
    {ok, CallerMod, CallerBeam} = spectra_test_compile:compile_module(CallerCode),
    CallerFile = spectra_test_compile:temp_beam_path("no_debug_info_caller_mod"),
    ok = file:write_file(CallerFile, CallerBeam),
    try
        {module, Mod} = code:load_binary(Mod, TempFile, BeamBinary),
        {module, CallerMod} = code:load_binary(CallerMod, CallerFile, CallerBeam),
        CallerTypeInfo = spectra_abstract_code:types_in_module(CallerMod),
        RefType = spectra_type_info:get_type(CallerTypeInfo, ref_t, 0),
        CodecConfig = #sp_config{codecs = #{{Mod, {type, maybe_val, 0}} => dummy_codec}},
        PlainConfig = #sp_config{codecs = #{}},
        ?assertEqual(false, spectra_type:can_be_missing(CallerTypeInfo, RefType, CodecConfig)),
        ?assertEqual(
            false, spectra_type:is_missing_value(CallerTypeInfo, RefType, undefined, CodecConfig)
        ),
        ?assertError(
            {module_not_compiled_with_debug_info, Mod, _},
            spectra_type:can_be_missing(CallerTypeInfo, RefType, PlainConfig)
        ),
        ?assertError(
            {module_not_compiled_with_debug_info, Mod, _},
            spectra_type:is_missing_value(CallerTypeInfo, RefType, undefined, PlainConfig)
        )
    after
        code:purge(CallerMod),
        code:delete(CallerMod),
        code:purge(Mod),
        code:delete(Mod),
        file:delete(CallerFile),
        file:delete(TempFile)
    end.

remote_nullable_map_record_list_schema_and_codec_test() ->
    MapSchema = spectra:schema(json_schema, ?MODULE, remote_fields_map, [pre_encoded]),
    RecSchema = spectra:schema(json_schema, ?MODULE, {record, remote_fields_rec}, [pre_encoded]),
    ListSchema = spectra:schema(json_schema, ?MODULE, remote_nullable_list, [pre_encoded]),
    ?assertMatch(
        {
            #{
                properties := #{
                    <<"opt_undef">> := #{type := [<<"string">>, <<"null">>]},
                    <<"opt_nil">> := #{type := [<<"string">>, <<"null">>]},
                    <<"boxed_undef">> := #{type := <<"null">>},
                    <<"remote_boxed_undef">> := #{type := <<"null">>},
                    <<"boxed_int">> := #{type := <<"integer">>}
                },
                required := _
            },
            #{
                properties := #{
                    <<"opt_undef">> := #{type := [<<"string">>, <<"null">>]},
                    <<"opt_nil">> := #{type := [<<"string">>, <<"null">>]},
                    <<"boxed_undef">> := #{type := <<"null">>},
                    <<"boxed_int">> := #{type := <<"integer">>}
                },
                required := _
            },
            #{
                type := <<"array">>,
                items := #{type := [<<"string">>, <<"null">>]}
            }
        },
        {MapSchema, RecSchema, ListSchema}
    ),
    ?assertEqual(
        [<<"boxed_int">>, <<"req">>],
        lists:sort(maps:get(required, MapSchema))
    ),
    ?assertEqual(
        [<<"boxed_int">>, <<"req">>],
        lists:sort(maps:get(required, RecSchema))
    ),
    ?assertEqual(
        {ok, #{
            req => <<"ok">>,
            opt_undef => undefined,
            opt_nil => nil,
            boxed_undef => undefined,
            remote_boxed_undef => undefined,
            boxed_int => 7
        }},
        spectra:decode(
            json,
            ?MODULE,
            remote_fields_map,
            #{<<"req">> => <<"ok">>, <<"boxed_int">> => 7},
            [pre_decoded]
        )
    ),
    ?assertEqual(
        {ok, #{<<"req">> => <<"ok">>, <<"boxed_int">> => 7}},
        spectra:encode(
            json,
            ?MODULE,
            remote_fields_map,
            #{
                req => <<"ok">>,
                opt_undef => undefined,
                opt_nil => nil,
                boxed_undef => undefined,
                remote_boxed_undef => undefined,
                boxed_int => 7
            },
            [pre_encoded]
        )
    ),
    ?assertEqual(
        {ok, #{
            <<"req">> => <<"ok">>,
            <<"opt_undef">> => null,
            <<"opt_nil">> => null,
            <<"boxed_undef">> => null,
            <<"remote_boxed_undef">> => null,
            <<"boxed_int">> => 7
        }},
        spectra:encode(
            json,
            ?MODULE,
            remote_fields_map,
            #{
                req => <<"ok">>,
                opt_undef => undefined,
                opt_nil => nil,
                boxed_undef => undefined,
                remote_boxed_undef => undefined,
                boxed_int => 7
            },
            [pre_encoded, {nil_fields, null}]
        )
    ),
    ?assertEqual(
        {ok, #remote_fields_rec{
            req = <<"ok">>,
            opt_undef = undefined,
            opt_nil = nil,
            boxed_undef = undefined,
            boxed_int = 7
        }},
        spectra:decode(
            json,
            ?MODULE,
            {record, remote_fields_rec},
            #{<<"req">> => <<"ok">>, <<"boxed_int">> => 7},
            [pre_decoded]
        )
    ),
    ?assertEqual(
        {ok, #{<<"req">> => <<"ok">>, <<"boxed_int">> => 7}},
        spectra:encode(
            json,
            ?MODULE,
            {record, remote_fields_rec},
            #remote_fields_rec{
                req = <<"ok">>,
                opt_undef = undefined,
                opt_nil = nil,
                boxed_undef = undefined,
                boxed_int = 7
            },
            [pre_encoded]
        )
    ),
    ?assertMatch(
        {error, [#sp_error{type = missing_data, location = [boxed_int]}]},
        spectra:decode(json, ?MODULE, remote_fields_map, #{<<"req">> => <<"ok">>}, [pre_decoded])
    ).

remote_nullable_nil_fields_env_modes_test() ->
    try
        application:set_env(spectra, nil_fields, omit),
        OmitSchema = spectra:schema(json_schema, ?MODULE, remote_fields_map, [pre_encoded]),
        ?assertEqual(
            [<<"boxed_int">>, <<"req">>],
            lists:sort(maps:get(required, OmitSchema))
        ),
        ?assertMatch(
            #{properties := #{<<"opt_undef">> := #{type := <<"string">>}}},
            OmitSchema
        ),
        application:set_env(spectra, nil_fields, null),
        NullSchema = spectra:schema(json_schema, ?MODULE, remote_fields_map, [pre_encoded]),
        ?assertEqual(
            [
                <<"boxed_int">>,
                <<"boxed_undef">>,
                <<"opt_nil">>,
                <<"opt_undef">>,
                <<"remote_boxed_undef">>,
                <<"req">>
            ],
            lists:sort(maps:get(required, NullSchema))
        ),
        ?assertMatch(
            #{properties := #{<<"opt_undef">> := #{type := [<<"string">>, <<"null">>]}}},
            NullSchema
        )
    after
        application:unset_env(spectra, nil_fields)
    end.

absent_assoc_field_does_not_resolve_remote_module_test() ->
    ?assertEqual(
        {ok, #{present => <<"hi">>}},
        spectra:decode(
            json,
            ?MODULE,
            assoc_missing_remote_map,
            #{<<"present">> => <<"hi">>},
            [pre_decoded]
        )
    ),
    ?assertEqual(
        {ok, #{<<"present">> => <<"hi">>}},
        spectra:encode(
            json,
            ?MODULE,
            assoc_missing_remote_map,
            #{present => <<"hi">>},
            [pre_encoded]
        )
    ).

remote_behaviour_codec_not_bypassed_for_missing_test() ->
    TypeInfo = spectra_abstract_code:types_in_module(?MODULE),
    Config = spectra:get_config(),
    RefType = #sp_remote_type{
        mfargs = {missing_remote_codec_helper, custom_maybe, []}, arity = 0
    },
    ?assertMatch(
        {
            false,
            false,
            {ok, #{<<"f">> := <<"NONE">>}},
            {error, [#sp_error{type = missing_data, location = [f]}]},
            #{
                properties := #{<<"f">> := #{type := <<"string">>}},
                required := [<<"f">>]
            }
        },
        {
            spectra_type:can_be_missing(TypeInfo, RefType, Config),
            spectra_type:is_missing_value(TypeInfo, RefType, undefined, Config),
            spectra:encode(json, ?MODULE, remote_codec_maybe_map, #{f => undefined}, [pre_encoded]),
            spectra:decode(json, ?MODULE, remote_codec_maybe_map, #{}, [pre_decoded]),
            spectra:schema(json_schema, ?MODULE, remote_codec_maybe_map, [pre_encoded])
        }
    ).

local_registered_continue_codec_keeps_missing_handling_test() ->
    application:set_env(
        spectra,
        codecs,
        #{{?MODULE, {type, local_continue_maybe, 0}} => codec_literal_union_module}
    ),
    try
        ?assertMatch(
            {
                {ok, #{}},
                {ok, #{f := undefined}},
                #{
                    properties := #{<<"f">> := #{type := [<<"string">>, <<"null">>]}}
                }
            },
            {
                spectra:encode(json, ?MODULE, local_continue_maybe_map, #{f => undefined}, [
                    pre_encoded
                ]),
                spectra:decode(json, ?MODULE, local_continue_maybe_map, #{}, [pre_decoded]),
                spectra:schema(json_schema, ?MODULE, local_continue_maybe_map, [pre_encoded])
            }
        ),
        Schema = spectra:schema(json_schema, ?MODULE, local_continue_maybe_map, [pre_encoded]),
        ?assertNot(maps:is_key(required, Schema))
    after
        application:unset_env(spectra, codecs)
    end.

union_with_direct_missing_literal_skips_no_debug_remote_test() ->
    Mod = no_debug_union_mod,
    Code =
        "-module(no_debug_union_mod).\n"
        "-compile([nowarn_unused_type]).\n"
        "-type maybe_val() :: binary() | undefined.\n"
        "-export_type([maybe_val/0]).\n",
    {ok, Mod, BeamBinary} = compile:forms(spectra_test_compile:parse_module(Code), [
        binary, return_errors
    ]),
    TempFile = spectra_test_compile:temp_beam_path("no_debug_union_mod"),
    ok = file:write_file(TempFile, BeamBinary),
    CallerCode =
        "-module(no_debug_union_caller_mod).\n"
        "-compile([nowarn_unused_type]).\n"
        "-type remote_first() :: #{f := no_debug_union_mod:maybe_val() | undefined}.\n"
        "-type undef_first() :: #{f := undefined | no_debug_union_mod:maybe_val()}.\n"
        "-type wrapped_remote() :: #{f := missing_remote_helper:wrap_map(no_debug_union_mod:maybe_val())}.\n"
        "-export_type([remote_first/0, undef_first/0, wrapped_remote/0]).\n",
    {ok, CallerMod, CallerBeam} = spectra_test_compile:compile_module(CallerCode),
    CallerFile = spectra_test_compile:temp_beam_path("no_debug_union_caller_mod"),
    ok = file:write_file(CallerFile, CallerBeam),
    try
        {module, Mod} = code:load_binary(Mod, TempFile, BeamBinary),
        {module, CallerMod} = code:load_binary(CallerMod, CallerFile, CallerBeam),
        ?assertMatch(
            {
                {ok, #{f := undefined}},
                {ok, #{}},
                {ok, #{f := undefined}},
                {ok, #{}},
                {error, [#sp_error{type = missing_data, location = [f]}]}
            },
            {
                spectra:decode(json, CallerMod, remote_first, #{}, [pre_decoded]),
                spectra:encode(json, CallerMod, remote_first, #{f => undefined}, [pre_encoded]),
                spectra:decode(json, CallerMod, undef_first, #{}, [pre_decoded]),
                spectra:encode(json, CallerMod, undef_first, #{f => undefined}, [pre_encoded]),
                spectra:decode(json, CallerMod, wrapped_remote, #{}, [pre_decoded])
            }
        )
    after
        code:purge(CallerMod),
        code:delete(CallerMod),
        code:purge(Mod),
        code:delete(Mod),
        file:delete(CallerFile),
        file:delete(TempFile)
    end.

non_regular_recursive_remote_type_terminates_test() ->
    TypeInfo = spectra_abstract_code:types_in_module(?MODULE),
    Config = spectra:get_config(),
    IntType = spectra_type_info:get_type(TypeInfo, non_regular_int, 0),
    UndefType = spectra_type_info:get_type(TypeInfo, non_regular_undef, 0),
    ?assertEqual(
        {false, {true, undefined}},
        {
            spectra_type:can_be_missing(TypeInfo, IntType, Config),
            spectra_type:can_be_missing(TypeInfo, UndefType, Config)
        }
    ).

can_be_missing_3_preserves_existing_local_cache_test() ->
    spectra_module_types:clear_local(),
    Config = #sp_config{module_types_cache = local},
    TypeInfo = spectra_abstract_code:types_in_module(?MODULE),
    RemoteNullable = spectra_type_info:get_type(TypeInfo, remote_nullable_bin, 0),
    try
        _ = spectra_module_types:get(other, Config),
        Res1 = spectra_type:can_be_missing(TypeInfo, RemoteNullable, Config),
        CacheAfter1 = erlang:get({spectra_module_types, local_cache}),
        Res2 = spectra_type:is_missing_value(TypeInfo, RemoteNullable, undefined, Config),
        CacheAfter2 = erlang:get({spectra_module_types, local_cache}),
        ?assertMatch(
            {
                {true, undefined},
                true,
                true,
                true,
                true,
                true
            },
            {
                Res1,
                is_map_key(other, CacheAfter1),
                is_map_key(missing_remote_helper, CacheAfter1),
                Res2,
                is_map_key(other, CacheAfter2),
                is_map_key(missing_remote_helper, CacheAfter2)
            }
        )
    after
        spectra_module_types:clear_local()
    end.

remote_nullable_typed_map_value_test() ->
    ?assertMatch(
        {
            #{
                type := <<"object">>,
                additionalProperties := #{type := [<<"string">>, <<"null">>]}
            },
            {ok, #{}},
            {ok, #{<<"k">> := null}},
            {ok, #{<<"k">> := undefined}}
        },
        {
            spectra:schema(json_schema, ?MODULE, remote_nullable_typed_map, [pre_encoded]),
            spectra:encode(json, ?MODULE, remote_nullable_typed_map, #{<<"k">> => undefined}, [
                pre_encoded
            ]),
            spectra:encode(json, ?MODULE, remote_nullable_typed_map, #{<<"k">> => undefined}, [
                pre_encoded, {nil_fields, null}
            ]),
            spectra:decode(json, ?MODULE, remote_nullable_typed_map, #{<<"k">> => null}, [
                pre_decoded
            ])
        }
    ).

remote_alias_to_registered_codec_not_bypassed_test() ->
    application:set_env(
        spectra,
        codecs,
        #{{missing_remote_helper, {type, codec_alias_inner, 0}} => missing_remote_codec_helper}
    ),
    try
        ?assertMatch(
            {
                {ok, #{<<"f">> := <<"NONE">>}},
                {error, [#sp_error{type = missing_data, location = [f]}]},
                #{
                    properties := #{<<"f">> := #{type := <<"string">>}},
                    required := [<<"f">>]
                }
            },
            {
                spectra:encode(json, ?MODULE, remote_alias_codec_map, #{f => undefined}, [
                    pre_encoded
                ]),
                spectra:decode(json, ?MODULE, remote_alias_codec_map, #{}, [pre_decoded]),
                spectra:schema(json_schema, ?MODULE, remote_alias_codec_map, [pre_encoded])
            }
        )
    after
        application:unset_env(spectra, codecs)
    end.

remote_parameterized_local_arg_test() ->
    ?assertMatch(
        {
            {error, [#sp_error{type = missing_data, location = [f]}]},
            {ok, #{f := 5}},
            {error, [#sp_error{type = missing_data, location = [f]}]},
            {ok, #{f := undefined}},
            {ok, #{}}
        },
        {
            spectra:decode(json, ?MODULE, remote_opt_local_bin_map, #{}, [pre_decoded]),
            spectra:decode(json, ?MODULE, remote_opt_local_bin_map, #{<<"f">> => 5}, [
                pre_decoded
            ]),
            spectra:decode(json, ?MODULE, remote_opt_shadowed_map, #{}, [pre_decoded]),
            spectra:decode(json, ?MODULE, remote_opt_local_undef_map, #{}, [pre_decoded]),
            spectra:encode(json, ?MODULE, remote_opt_local_undef_map, #{f => undefined}, [
                pre_encoded
            ])
        }
    ).

branching_non_regular_recursive_type_terminates_test() ->
    ?assertMatch(
        {error, [#sp_error{type = missing_data, location = [f]}]},
        spectra:decode(json, ?MODULE, branching_map, #{}, [pre_decoded])
    ).

static_missing_info_test() ->
    TypeInfo = spectra_abstract_code:types_in_module(?MODULE),
    Config = spectra:get_config(),
    Get = fun(Name) -> spectra_type_info:get_type(TypeInfo, Name, 0) end,
    Get1 = fun(Name) ->
        #sp_type_with_variables{type = Body} = spectra_type_info:get_type(TypeInfo, Name, 1),
        Body
    end,
    Cases = [
        {plain_atom, []},
        {only_undef, [undefined]},
        {aliased_missing, [undefined]},
        {only_nil, [nil]},
        {both_undef_first, [undefined, nil]},
        {both_nil_first, [nil, undefined]},
        {remote_nullable_bin, dynamic},
        {remote_or_undef, dynamic},
        {remote_or_both, [undefined, nil]},
        {local_loop, []},
        {local_mutual_opt_b, [undefined]},
        {local_param_loop_int, dynamic},
        {local_box_undef, [undefined]},
        {local_box_remote, dynamic},
        {order_div_undef, dynamic},
        {order_div_nil, dynamic}
    ],
    lists:foreach(
        fun({Name, Expected}) ->
            Type = Get(Name),
            Actual = spectra_type:static_missing_info(TypeInfo, Type),
            ?assertEqual({Name, Expected}, {Name, Actual}),
            case Actual of
                dynamic ->
                    ok;
                List ->
                    ExpectedCanBe =
                        case List of
                            [] -> false;
                            [First | _] -> {true, First}
                        end,
                    RuntimeActual = {
                        spectra_type:can_be_missing(TypeInfo, Type, Config),
                        spectra_type:is_missing_value(TypeInfo, Type, undefined, Config),
                        spectra_type:is_missing_value(TypeInfo, Type, nil, Config)
                    },
                    RuntimeExpected = {
                        ExpectedCanBe,
                        lists:member(undefined, List),
                        lists:member(nil, List)
                    },
                    ?assertEqual({Name, RuntimeExpected}, {Name, RuntimeActual})
            end
        end,
        Cases
    ),
    DanglingRef = #sp_user_type_ref{type_name = does_not_exist_local, variables = [], arity = 0},
    #sp_type_with_variables{type = #sp_map{fields = [ValField, KeepField]}} =
        spectra_type_info:get_type(TypeInfo, unbound_var_box, 1),
    ?assertEqual(
        {dynamic, dynamic, [undefined], dynamic, dynamic, [undefined, nil]},
        {
            spectra_type:static_missing_info(TypeInfo, DanglingRef),
            ValField#literal_map_field.missing,
            KeepField#literal_map_field.missing,
            spectra_type:static_missing_info(TypeInfo, Get1(var_after_undef)),
            spectra_type:static_missing_info(TypeInfo, Get1(var_before_undef)),
            spectra_type:static_missing_info(TypeInfo, Get1(var_before_both))
        }
    ).

inline_map_arg_to_remote_generic_keeps_dynamic_missing_test() ->
    LibMod = rev_lib_missing_test,
    AppMod = rev_app_missing_test,
    LibCode =
        "-module(rev_lib_missing_test).\n"
        "-compile([nowarn_unused_type]).\n"
        "-type opt() :: binary() | undefined.\n"
        "-type wrap(T) :: #{w := T}.\n"
        "-export_type([opt/0, wrap/1]).\n",
    AppCode =
        "-module(rev_app_missing_test).\n"
        "-compile([nowarn_unused_type]).\n"
        "-type opt() :: binary().\n"
        "-type t() :: rev_lib_missing_test:wrap(#{f := opt()}).\n"
        "-export_type([opt/0, t/0]).\n",
    {ok, LibMod, LibBeam} = spectra_test_compile:compile_module(LibCode),
    {ok, AppMod, AppBeam} = spectra_test_compile:compile_module(AppCode),
    LibFile = spectra_test_compile:temp_beam_path("rev_lib_missing_test"),
    AppFile = spectra_test_compile:temp_beam_path("rev_app_missing_test"),
    ok = file:write_file(LibFile, LibBeam),
    ok = file:write_file(AppFile, AppBeam),
    try
        {module, LibMod} = code:load_binary(LibMod, LibFile, LibBeam),
        {module, AppMod} = code:load_binary(AppMod, AppFile, AppBeam),
        AppTI = spectra_abstract_code:types_in_module(AppMod),
        #sp_remote_type{mfargs = {LibMod, wrap, [#sp_map{fields = [Field]}]}} =
            spectra_type_info:get_type(AppTI, t, 0),
        ?assertEqual(
            {dynamic, {ok, #{<<"w">> => #{}}}, {ok, #{w => #{f => undefined}}}},
            {
                Field#literal_map_field.missing,
                spectra:encode(json, AppMod, t, #{w => #{f => undefined}}, [pre_encoded]),
                spectra:decode(json, AppMod, t, #{<<"w">> => #{}}, [pre_decoded])
            }
        )
    after
        code:purge(AppMod),
        code:delete(AppMod),
        code:purge(LibMod),
        code:delete(LibMod),
        file:delete(AppFile),
        file:delete(LibFile)
    end.

static_missing_info_order_divergence_test() ->
    Mod = order_divergence_chain_mod,
    Chain = [
        io_lib:format("-type c~p() :: c~p().\n", [I, I + 1])
     || I <- lists:seq(1, 127)
    ],
    Code = lists:flatten([
        "-module(order_divergence_chain_mod).\n"
        "-compile([nowarn_unused_type]).\n"
        "-type alias_nil() :: nil.\n"
        "-type alias_undef() :: undefined.\n",
        Chain,
        "-type c128() :: integer().\n"
        "-type div_undef() :: alias_nil() | c1() | alias_undef().\n"
        "-type div_nil() :: alias_undef() | c1() | alias_nil().\n"
        "-type div_undef_map() :: #{f := div_undef()}.\n"
        "-type div_nil_map() :: #{f := div_nil()}.\n"
        "-export_type([div_undef/0, div_nil/0, div_undef_map/0, div_nil_map/0]).\n"
    ]),
    {ok, Mod, BeamBinary} = spectra_test_compile:compile_module(Code),
    TempFile = spectra_test_compile:temp_beam_path("order_divergence_chain_mod"),
    ok = file:write_file(TempFile, BeamBinary),
    try
        {module, Mod} = code:load_binary(Mod, TempFile, BeamBinary),
        TypeInfo = spectra_abstract_code:types_in_module(Mod),
        DivUndef = spectra_type_info:get_type(TypeInfo, div_undef, 0),
        DivNil = spectra_type_info:get_type(TypeInfo, div_nil, 0),
        Config = spectra:get_config(),
        ?assertEqual(
            {
                dynamic,
                dynamic,
                false,
                false,
                {ok, #{<<"f">> => null}},
                {ok, #{<<"f">> => null}}
            },
            {
                spectra_type:static_missing_info(TypeInfo, DivUndef),
                spectra_type:static_missing_info(TypeInfo, DivNil),
                spectra_type:is_missing_value(TypeInfo, DivUndef, undefined, Config),
                spectra_type:is_missing_value(TypeInfo, DivNil, nil, Config),
                spectra:encode(json, Mod, div_undef_map, #{f => undefined}, [pre_encoded]),
                spectra:encode(json, Mod, div_nil_map, #{f => nil}, [pre_encoded])
            }
        )
    after
        code:purge(Mod),
        code:delete(Mod),
        file:delete(TempFile)
    end.

static_missing_info_order_divergence_remote_test() ->
    Mod = no_debug_mid_mod,
    Code =
        "-module(no_debug_mid_mod).\n"
        "-compile([nowarn_unused_type]).\n"
        "-type foo() :: binary().\n"
        "-export_type([foo/0]).\n",
    {ok, Mod, BeamBinary} = compile:forms(spectra_test_compile:parse_module(Code), [
        binary, return_errors
    ]),
    TempFile = spectra_test_compile:temp_beam_path("no_debug_mid_mod"),
    ok = file:write_file(TempFile, BeamBinary),
    CallerCode =
        "-module(no_debug_mid_caller_mod).\n"
        "-compile([nowarn_unused_type]).\n"
        "-type alias_nil() :: nil.\n"
        "-type alias_undef() :: undefined.\n"
        "-type remote_mid() :: alias_nil() | no_debug_mid_mod:foo() | alias_undef().\n"
        "-type remote_mid_map() :: #{f := remote_mid()}.\n"
        "-export_type([remote_mid/0, remote_mid_map/0]).\n",
    {ok, CallerMod, CallerBeam} = spectra_test_compile:compile_module(CallerCode),
    CallerFile = spectra_test_compile:temp_beam_path("no_debug_mid_caller_mod"),
    ok = file:write_file(CallerFile, CallerBeam),
    try
        {module, Mod} = code:load_binary(Mod, TempFile, BeamBinary),
        {module, CallerMod} = code:load_binary(CallerMod, CallerFile, CallerBeam),
        CallerTypeInfo = spectra_abstract_code:types_in_module(CallerMod),
        RemoteMid = spectra_type_info:get_type(CallerTypeInfo, remote_mid, 0),
        ?assertEqual(dynamic, spectra_type:static_missing_info(CallerTypeInfo, RemoteMid)),
        ?assertError(
            {module_not_compiled_with_debug_info, Mod, _},
            spectra:encode(json, CallerMod, remote_mid_map, #{f => undefined}, [pre_encoded])
        )
    after
        code:purge(CallerMod),
        code:delete(CallerMod),
        code:purge(Mod),
        code:delete(Mod),
        file:delete(CallerFile),
        file:delete(TempFile)
    end.

all_missing_variants_encode_decode_test() ->
    AbsentInput = #{<<"pa">> => <<"ok">>},
    NullMap = #{bu => nil, bn => undefined, ou => undefined, on => nil, pa => nil},
    NullRec = #all_missing_rec{bu = nil, bn = undefined, ou = undefined, on = nil, pa = undefined},
    ?assertMatch(
        {
            {ok, #{bu := undefined, bn := nil, ou := undefined, on := nil, pa := ok}},
            {ok, #all_missing_rec{bu = undefined, bn = nil, ou = undefined, on = nil, pa = ok}},
            {ok, #{<<"pa">> := <<"nil">>}},
            {ok, #{<<"pa">> := undefined}},
            {ok, #{
                <<"bu">> := null,
                <<"bn">> := null,
                <<"ou">> := null,
                <<"on">> := null,
                <<"pa">> := <<"nil">>
            }},
            {error, [#sp_error{location = [ou]}]},
            {error, [#sp_error{location = [on]}]}
        },
        {
            spectra:decode(json, ?MODULE, all_missing_map, AbsentInput, [pre_decoded]),
            spectra:decode(json, ?MODULE, {record, all_missing_rec}, AbsentInput, [pre_decoded]),
            spectra:encode(json, ?MODULE, all_missing_map, NullMap, [pre_encoded]),
            spectra:encode(json, ?MODULE, {record, all_missing_rec}, NullRec, [pre_encoded]),
            spectra:encode(json, ?MODULE, all_missing_map, NullMap, [
                pre_encoded, {nil_fields, null}
            ]),
            spectra:encode(json, ?MODULE, all_missing_map, NullMap#{ou => nil}, [pre_encoded]),
            spectra:encode(json, ?MODULE, all_missing_map, NullMap#{on => undefined}, [pre_encoded])
        }
    ).

typed_map_cached_missing_value_test() ->
    UndefMap = #{<<"a">> => undefined, <<"b">> => 1, <<"c">> => undefined},
    BothMap = #{<<"a">> => undefined, <<"b">> => nil, <<"c">> => 2, <<"d">> => undefined},
    MixedWrongNil = #{<<"a">> => undefined, <<"b">> => nil},
    AtomMap = #{<<"a">> => undefined, <<"b">> => nil, <<"c">> => undefined, <<"d">> => nil},
    NonMatchingKeyMap = #{<<"not_an_int">> => undefined},
    ?assertMatch(
        {
            {ok, #{<<"b">> := 1}},
            {ok, #{<<"a">> := null, <<"b">> := 1, <<"c">> := null}},
            {ok, #{<<"c">> := 2}},
            {ok, #{<<"a">> := null, <<"b">> := null, <<"c">> := 2, <<"d">> := null}},
            {error, [#sp_error{location = [<<"b">>]}]},
            {ok, #{
                <<"a">> := undefined,
                <<"b">> := <<"nil">>,
                <<"c">> := undefined,
                <<"d">> := <<"nil">>
            }},
            {ok, #{}}
        },
        {
            spectra:encode(json, ?MODULE, typed_undef_map, UndefMap, [pre_encoded]),
            spectra:encode(json, ?MODULE, typed_undef_map, UndefMap, [
                pre_encoded, {nil_fields, null}
            ]),
            spectra:encode(json, ?MODULE, typed_both_map, BothMap, [pre_encoded]),
            spectra:encode(json, ?MODULE, typed_both_map, BothMap, [
                pre_encoded, {nil_fields, null}
            ]),
            spectra:encode(json, ?MODULE, typed_undef_map, MixedWrongNil, [pre_encoded]),
            spectra:encode(json, ?MODULE, typed_atom_map, AtomMap, [pre_encoded]),
            spectra:encode(json, ?MODULE, typed_non_matching_remote_map, NonMatchingKeyMap, [
                pre_encoded
            ])
        }
    ).

record_and_map_var_replacement_missing_test() ->
    ?assertMatch(
        {
            {ok, #override_req_rec{f = undefined}},
            {ok, #{}},
            {error, [#sp_error{type = missing_data, location = [f]}]},
            {ok, #{val := undefined, keep := undefined}},
            {ok, #{}}
        },
        {
            spectra:decode(json, ?MODULE, override_req_to_undef, #{}, [pre_decoded]),
            spectra:encode(
                json, ?MODULE, override_req_to_undef, #override_req_rec{f = undefined}, [
                    pre_encoded
                ]
            ),
            spectra:decode(json, ?MODULE, override_opt_to_int, #{}, [pre_decoded]),
            spectra:decode(json, ?MODULE, unbound_var_undef_box, #{}, [pre_decoded]),
            spectra:encode(
                json, ?MODULE, unbound_var_undef_box, #{val => undefined, keep => undefined}, [
                    pre_encoded
                ]
            )
        }
    ).
