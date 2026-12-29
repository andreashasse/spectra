-module(custom_codec_test).

-include_lib("eunit/include/eunit.hrl").
-include("../include/spectra.hrl").

%% Copied from codec_animal_codec to avoid a shared header file.
-record(cat, {name :: binary(), indoor :: boolean()}).
-record(dog, {name :: binary(), breed :: binary()}).
%% Copied from codec_appenv_rec_module to avoid a shared header file.
-record(point2d, {x :: number(), y :: number()}).
-record(shape, {label :: binary(), center :: #point2d{}}).

auto_discovery_encode_test() ->
    ?assertEqual(
        {ok, [1.0, 2.0]},
        spectra:encode(json, codec_geo_module, {type, point, 0}, {1.0, 2.0}, [pre_encoded])
    ).

auto_discovery_decode_test() ->
    ?assertEqual(
        {ok, {1.0, 2.0}},
        spectra:decode(json, codec_geo_module, {type, point, 0}, [1.0, 2.0], [pre_decoded])
    ).

auto_discovery_schema_test() ->
    Schema = iolist_to_binary(spectra:schema(json_schema, codec_geo_module, {type, point, 0})),
    Decoded = json:decode(Schema),
    ?assertMatch(
        #{
            <<"type">> := <<"array">>,
            <<"items">> := #{<<"type">> := <<"number">>},
            <<"minItems">> := 2,
            <<"maxItems">> := 2
        },
        Decoded
    ).

app_env_remote_codec_encode_test() ->
    application:set_env(spectra, codecs, #{{calendar, {type, datetime, 0}} => codec_calendar_codec}),
    try
        Event = #{name => <<"Party">>, at => {{2024, 1, 15}, {10, 30, 0}}},
        {ok, Encoded} = spectra:encode(
            json, codec_middle_module, {type, event, 0}, Event, [pre_encoded]
        ),
        ?assertMatch(#{<<"name">> := <<"Party">>, <<"at">> := <<"2024-01-15T10:30:00">>}, Encoded)
    after
        application:unset_env(spectra, codecs)
    end.

app_env_remote_codec_decode_test() ->
    application:set_env(spectra, codecs, #{{calendar, {type, datetime, 0}} => codec_calendar_codec}),
    try
        Json = #{<<"name">> => <<"Party">>, <<"at">> => <<"2024-01-15T10:30:00">>},
        ?assertEqual(
            {ok, #{name => <<"Party">>, at => {{2024, 1, 15}, {10, 30, 0}}}},
            spectra:decode(json, codec_middle_module, {type, event, 0}, Json, [pre_decoded])
        )
    after
        application:unset_env(spectra, codecs)
    end.

cascading_encode_test() ->
    application:set_env(spectra, codecs, #{{calendar, {type, datetime, 0}} => codec_calendar_codec}),
    try
        Event = #{name => <<"Party">>, at => {{2024, 6, 1}, {18, 0, 0}}},
        Schedule = #{events => [Event]},
        {ok, Encoded} = spectra:encode(
            json, codec_top_module, {type, schedule, 0}, Schedule, [pre_encoded]
        ),
        ?assertMatch(
            #{
                <<"events">> := [
                    #{<<"name">> := <<"Party">>, <<"at">> := <<"2024-06-01T18:00:00">>}
                ]
            },
            Encoded
        )
    after
        application:unset_env(spectra, codecs)
    end.

no_codec_still_throws_test() ->
    application:unset_env(spectra, codecs),
    ?assertError(
        {type_not_supported, _},
        spectra:encode(json, codec_tuple_module, {type, pair, 0}, {1, 2})
    ).

type_ref_passed_to_codec_test() ->
    ?assertMatch(
        {error, _},
        spectra:encode(json, codec_geo_module, {type, point, 0}, not_a_tuple, [pre_encoded])
    ).

remote_module_implements_codec_test() ->
    application:unset_env(spectra, codecs),
    Color = {255, 128, 0},
    {ok, Encoded} = spectra:encode(
        json, codec_uses_remote_module, {type, palette, 0}, #{primary => Color}, [pre_encoded]
    ),
    ?assertMatch(#{<<"primary">> := <<"#FF8000">>}, Encoded),
    {ok, Decoded} = spectra:decode(
        json,
        codec_uses_remote_module,
        {type, palette, 0},
        #{<<"primary">> => <<"#FF8000">>},
        [pre_decoded]
    ),
    ?assertEqual(#{primary => Color}, Decoded).

schema_optional_callback_test() ->
    ?assertError(
        {schema_not_implemented, codec_no_schema_module, {type, point, 0}},
        spectra:schema(json_schema, codec_no_schema_module, {type, point, 0})
    ).

animal_encode_cat_test() ->
    Cat = #cat{name = <<"Whiskers">>, indoor = true},
    ?assertEqual(
        {ok, #{<<"type">> => <<"cat">>, <<"name">> => <<"Whiskers">>, <<"indoor">> => true}},
        spectra:encode(json, codec_animal_codec, {type, animal, 0}, Cat, [pre_encoded])
    ).

animal_encode_dog_test() ->
    Dog = #dog{name = <<"Rex">>, breed = <<"Labrador">>},
    ?assertEqual(
        {ok, #{<<"type">> => <<"dog">>, <<"name">> => <<"Rex">>, <<"breed">> => <<"Labrador">>}},
        spectra:encode(json, codec_animal_codec, {type, animal, 0}, Dog, [pre_encoded])
    ).

animal_decode_cat_test() ->
    Json = #{<<"type">> => <<"cat">>, <<"name">> => <<"Whiskers">>, <<"indoor">> => true},
    ?assertEqual(
        {ok, #cat{name = <<"Whiskers">>, indoor = true}},
        spectra:decode(json, codec_animal_codec, {type, animal, 0}, Json, [pre_decoded])
    ).

animal_decode_dog_test() ->
    Json = #{<<"type">> => <<"dog">>, <<"name">> => <<"Rex">>, <<"breed">> => <<"Labrador">>},
    ?assertEqual(
        {ok, #dog{name = <<"Rex">>, breed = <<"Labrador">>}},
        spectra:decode(json, codec_animal_codec, {type, animal, 0}, Json, [pre_decoded])
    ).

animal_encode_invalid_test() ->
    ?assertMatch(
        {error, _},
        spectra:encode(json, codec_animal_codec, {type, animal, 0}, not_an_animal, [pre_encoded])
    ).

animal_decode_unknown_tag_test() ->
    Json = #{<<"type">> => <<"fish">>, <<"name">> => <<"Nemo">>},
    ?assertMatch(
        {error, _},
        spectra:decode(json, codec_animal_codec, {type, animal, 0}, Json, [pre_decoded])
    ).

animal_type_ref_forms_test() ->
    TypeInfo = spectra_test_util:get_module_types(codec_animal_codec),
    AnimalSpType = spectra_type_info:get_type(TypeInfo, animal, 0),

    Cat = #cat{name = <<"Whiskers">>, indoor = true},
    CatJson = #{<<"type">> => <<"cat">>, <<"name">> => <<"Whiskers">>, <<"indoor">> => true},

    EncAtom = spectra:encode(json, codec_animal_codec, animal, Cat, [pre_encoded]),
    EncTupleRef = spectra:encode(json, codec_animal_codec, {type, animal, 0}, Cat, [pre_encoded]),
    EncSpType = spectra:encode(json, TypeInfo, AnimalSpType, Cat, [pre_encoded]),
    ?assertEqual({ok, CatJson}, EncAtom),
    ?assertEqual(EncAtom, EncTupleRef),
    ?assertEqual(EncAtom, EncSpType),

    DecAtom = spectra:decode(json, codec_animal_codec, animal, CatJson, [pre_decoded]),
    DecTupleRef = spectra:decode(json, codec_animal_codec, {type, animal, 0}, CatJson, [pre_decoded]),
    DecSpType = spectra:decode(json, TypeInfo, AnimalSpType, CatJson, [pre_decoded]),
    ?assertEqual({ok, Cat}, DecAtom),
    ?assertEqual(DecAtom, DecTupleRef),
    ?assertEqual(DecAtom, DecSpType).

cat_record_ref_forms_test() ->
    TypeInfo = spectra_test_util:get_module_types(codec_animal_codec),
    {ok, CatSpRec} = spectra_type_info:find_record(TypeInfo, cat),

    Cat = #cat{name = <<"Whiskers">>, indoor = true},
    CatJson = #{<<"name">> => <<"Whiskers">>, <<"indoor">> => true},

    EncTupleRef = spectra:encode(json, codec_animal_codec, {record, cat}, Cat, [pre_encoded]),
    EncSpType = spectra:encode(json, TypeInfo, CatSpRec, Cat, [pre_encoded]),
    ?assertEqual({ok, CatJson}, EncTupleRef),
    ?assertEqual(EncTupleRef, EncSpType),

    DecTupleRef = spectra:decode(json, codec_animal_codec, {record, cat}, CatJson, [pre_decoded]),
    DecSpType = spectra:decode(json, TypeInfo, CatSpRec, CatJson, [pre_decoded]),
    ?assertEqual({ok, Cat}, DecTupleRef),
    ?assertEqual(DecTupleRef, DecSpType).

%% {record, cat} dispatches to codec; codec returns `continue`, so structural
%% encoding takes over.
record_ref_codec_dispatch_continue_test() ->
    Cat = #cat{name = <<"Luna">>, indoor = false},
    CatJson = #{<<"name">> => <<"Luna">>, <<"indoor">> => false},
    ?assertEqual(
        {ok, CatJson},
        spectra:encode(json, codec_animal_codec, {record, cat}, Cat, [pre_encoded])
    ),
    ?assertEqual(
        {ok, Cat},
        spectra:decode(json, codec_animal_codec, {record, cat}, CatJson, [pre_decoded])
    ).

%% A union type like `point() | undefined` must dispatch through the codec for
%% `point()` when trying union alternatives, not fall through to structural
%% encoding of the opaque tuple, which crashes with {type_not_supported, _}.
union_with_remote_codec_type_encode_test() ->
    ?assertEqual(
        {ok, [1.0, 2.0]},
        spectra:encode(
            json, codec_geo_module, {type, maybe_point, 0}, {1.0, 2.0}, [pre_encoded]
        )
    ),
    ?assertEqual(
        {ok, null},
        spectra:encode(json, codec_geo_module, {type, maybe_point, 0}, undefined, [pre_encoded])
    ).

union_with_remote_codec_type_decode_test() ->
    ?assertEqual(
        {ok, {1.0, 2.0}},
        spectra:decode(
            json, codec_geo_module, {type, maybe_point, 0}, [1.0, 2.0], [pre_decoded]
        )
    ),
    ?assertEqual(
        {ok, undefined},
        spectra:decode(json, codec_geo_module, {type, maybe_point, 0}, null, [pre_decoded])
    ).

schema_type_ref_forms_test() ->
    TypeInfo = spectra_test_util:get_module_types(codec_geo_module),
    PointSpType = spectra_type_info:get_type(TypeInfo, point, 0),

    SchemaAtom = spectra:schema(json_schema, codec_geo_module, point),
    SchemaTupleRef = spectra:schema(json_schema, codec_geo_module, {type, point, 0}),
    SchemaSpType = spectra:schema(json_schema, TypeInfo, PointSpType),
    ?assertEqual(SchemaTupleRef, SchemaAtom),
    ?assertEqual(SchemaTupleRef, SchemaSpType).

schema_record_ref_forms_test() ->
    TypeInfo = spectra_test_util:get_module_types(record_test),
    {ok, PersonSpRec} = spectra_type_info:find_record(TypeInfo, person),

    SchemaRecordRef = spectra:schema(json_schema, record_test, {record, person}),
    SchemaSpType = spectra:schema(json_schema, TypeInfo, PersonSpRec),
    ?assertEqual(SchemaRecordRef, SchemaSpType).

%% A module that declares spectra_codec as its *second* -behaviour attribute
%% must be recognised as a codec. The bug: proplists:get_value/3 returns only
%% the first -behaviour match, so the codec is silently skipped and the opaque
%% tuple type falls through to structural encoding, which crashes.
multi_behaviour_codec_detected_test() ->
    ?assertEqual(
        {ok, [1.0, 2.0]},
        spectra:encode(
            json, codec_multi_behaviour_module, {type, point, 0}, {1.0, 2.0}, [pre_encoded]
        )
    ).

multi_behaviour_codec_decode_test() ->
    ?assertEqual(
        {ok, {1.0, 2.0}},
        spectra:decode(
            json, codec_multi_behaviour_module, {type, point, 0}, [1.0, 2.0], [pre_decoded]
        )
    ).

%% zoo() uses a fully-qualified self-reference codec_animal_codec:animal(), verifying
%% that remote type refs within the same codec module are dispatched correctly.
zoo_encode_test() ->
    Zoo = [
        #cat{name = <<"Whiskers">>, indoor = true}, #dog{name = <<"Rex">>, breed = <<"Labrador">>}
    ],
    ?assertEqual(
        {ok, [
            #{<<"type">> => <<"cat">>, <<"name">> => <<"Whiskers">>, <<"indoor">> => true},
            #{<<"type">> => <<"dog">>, <<"name">> => <<"Rex">>, <<"breed">> => <<"Labrador">>}
        ]},
        spectra:encode(json, codec_animal_codec, {type, zoo, 0}, Zoo, [pre_encoded])
    ).

zoo_decode_test() ->
    Json = [
        #{<<"type">> => <<"cat">>, <<"name">> => <<"Whiskers">>, <<"indoor">> => true},
        #{<<"type">> => <<"dog">>, <<"name">> => <<"Rex">>, <<"breed">> => <<"Labrador">>}
    ],
    ?assertEqual(
        {ok, [
            #cat{name = <<"Whiskers">>, indoor = true},
            #dog{name = <<"Rex">>, breed = <<"Labrador">>}
        ]},
        spectra:decode(json, codec_animal_codec, {type, zoo, 0}, Json, [pre_decoded])
    ).

%% A plain type alias `named_point() :: point()` resolves to a local
%% #sp_user_type_ref{type_name=point}.  When named_point() appears as a field
%% type inside a containing type (e.g. a map), to_json_inner/3 is invoked for
%% it.  Before the fix, to_json_inner/3 called itself recursively after
%% resolving the alias instead of delegating back to to_json/3, bypassing the
%% codec dispatch and crashing with {type_not_supported, #sp_tuple{}}.
type_alias_of_codec_type_encode_test() ->
    ?assertEqual(
        {ok, #{<<"coords">> => [3.0, 4.0]}},
        spectra:encode(
            json, codec_geo_module, {type, location, 0}, #{coords => {3.0, 4.0}}, [pre_encoded]
        )
    ).

type_alias_of_codec_type_decode_test() ->
    ?assertEqual(
        {ok, #{coords => {3.0, 4.0}}},
        spectra:decode(
            json,
            codec_geo_module,
            {type, location, 0},
            #{<<"coords">> => [3.0, 4.0]},
            [pre_decoded]
        )
    ).

%% When a module has NO -behaviour(spectra_codec) but its type has a codec
%% registered via application env, encoding/decoding a local #sp_user_type_ref
%% must use try_codec_encode/7 (which checks app env) rather than has_local_codec/3
%% (which only checks the behaviour flag). Before the fix, has_local_codec
%% returned `error` and the opaque tuple fell through to structural encoding,
%% crashing with {type_not_supported, #sp_tuple{}}.
app_env_local_type_encode_test() ->
    application:set_env(
        spectra,
        codecs,
        #{{codec_appenv_type_module, {type, token, 0}} => codec_appenv_type_codec}
    ),
    try
        Token = {token, <<"abc123">>},
        ?assertEqual(
            {ok, <<"abc123">>},
            spectra:encode(
                json, codec_appenv_type_module, {type, token, 0}, Token, [pre_encoded]
            )
        )
    after
        application:unset_env(spectra, codecs)
    end.

app_env_local_type_decode_test() ->
    application:set_env(
        spectra,
        codecs,
        #{{codec_appenv_type_module, {type, token, 0}} => codec_appenv_type_codec}
    ),
    try
        ?assertEqual(
            {ok, {token, <<"abc123">>}},
            spectra:decode(
                json, codec_appenv_type_module, {type, token, 0}, <<"abc123">>, [pre_decoded]
            )
        )
    after
        application:unset_env(spectra, codecs)
    end.

%% A union type like `maybe_token() :: token() | undefined` where the codec for
%% token() is registered via app env. Without the fix, has_local_codec/3 returns
%% `error` for the module, so there is no codec dispatch at all - the opaque
%% tuple type falls through to structural encoding and crashes.
app_env_local_union_encode_test() ->
    application:set_env(
        spectra,
        codecs,
        #{{codec_appenv_type_module, {type, token, 0}} => codec_appenv_type_codec}
    ),
    try
        ?assertEqual(
            {ok, <<"abc123">>},
            spectra:encode(
                json,
                codec_appenv_type_module,
                {type, maybe_token, 0},
                {token, <<"abc123">>},
                [pre_encoded]
            )
        ),
        ?assertEqual(
            {ok, null},
            spectra:encode(
                json,
                codec_appenv_type_module,
                {type, maybe_token, 0},
                undefined,
                [pre_encoded]
            )
        )
    after
        application:unset_env(spectra, codecs)
    end.

app_env_local_union_decode_test() ->
    application:set_env(
        spectra,
        codecs,
        #{{codec_appenv_type_module, {type, token, 0}} => codec_appenv_type_codec}
    ),
    try
        ?assertEqual(
            {ok, {token, <<"abc123">>}},
            spectra:decode(
                json,
                codec_appenv_type_module,
                {type, maybe_token, 0},
                <<"abc123">>,
                [pre_decoded]
            )
        ),
        ?assertEqual(
            {ok, undefined},
            spectra:decode(
                json,
                codec_appenv_type_module,
                {type, maybe_token, 0},
                null,
                [pre_decoded]
            )
        )
    after
        application:unset_env(spectra, codecs)
    end.

%% A module with a record and NO -behaviour(spectra_codec) but whose record
%% codec is registered via app env. Encoding/decoding {record, point2d} must
%% use the registered codec.
app_env_record_encode_test() ->
    application:set_env(
        spectra,
        codecs,
        #{{codec_appenv_rec_module, {record, point2d}} => codec_appenv_rec_codec}
    ),
    try
        ?assertEqual(
            {ok, [1.5, 2.5]},
            spectra:encode(
                json,
                codec_appenv_rec_module,
                {record, point2d},
                #{x => 1.5, y => 2.5},
                [pre_encoded]
            )
        )
    after
        application:unset_env(spectra, codecs)
    end.

app_env_record_decode_test() ->
    application:set_env(
        spectra,
        codecs,
        #{{codec_appenv_rec_module, {record, point2d}} => codec_appenv_rec_codec}
    ),
    try
        ?assertEqual(
            {ok, #{x => 1.5, y => 2.5}},
            spectra:decode(
                json,
                codec_appenv_rec_module,
                {record, point2d},
                [1.5, 2.5],
                [pre_decoded]
            )
        )
    after
        application:unset_env(spectra, codecs)
    end.

app_env_record_schema_test() ->
    application:set_env(
        spectra,
        codecs,
        #{{codec_appenv_rec_module, {record, point2d}} => codec_appenv_rec_codec}
    ),
    try
        Schema = iolist_to_binary(
            spectra:schema(json_schema, codec_appenv_rec_module, {record, point2d})
        ),
        Decoded = json:decode(Schema),
        ?assertMatch(
            #{
                <<"type">> := <<"array">>,
                <<"items">> := #{<<"type">> := <<"number">>},
                <<"minItems">> := 2,
                <<"maxItems">> := 2
            },
            Decoded
        )
    after
        application:unset_env(spectra, codecs)
    end.

%% Regression: to_inline_schema({record, Name}) used to pass the resolved #sp_rec{}
%% directly to spectra_json_schema:to_schema, bypassing the codec registry. The
%% structural object schema was generated instead of calling the codec's schema/5.
app_env_record_openapi_component_uses_codec_schema_test() ->
    application:set_env(
        spectra,
        codecs,
        #{{codec_appenv_rec_module, {record, point2d}} => codec_appenv_rec_codec}
    ),
    try
        Resp = spectra_openapi:response_with_body(
            spectra_openapi:response(200, <<"ok">>),
            codec_appenv_rec_module,
            {record, point2d}
        ),
        Endpoint = spectra_openapi:add_response(
            spectra_openapi:endpoint(get, <<"/point">>),
            Resp
        ),
        {ok, Spec} = spectra_openapi:endpoints_to_openapi(
            #{title => <<"Test">>, version => <<"1">>},
            [Endpoint],
            [pre_encoded]
        ),
        #{<<"components">> := #{<<"schemas">> := #{<<"Point2d">> := Point2dSchema}}} = Spec,
        ?assertMatch(
            #{type := <<"array">>, items := #{type := <<"number">>}, minItems := 2, maxItems := 2},
            Point2dSchema
        )
    after
        application:unset_env(spectra, codecs)
    end.

%% When encoding a record whose field type is an inline #sp_rec_ref{}, and the
%% referenced record has a codec registered via app env, the inline ref must
%% dispatch to the codec rather than fall through to structural encoding.
app_env_inline_rec_ref_encode_test() ->
    application:set_env(
        spectra,
        codecs,
        #{{codec_appenv_rec_module, {record, point2d}} => codec_appenv_rec_codec}
    ),
    try
        Shape = #shape{label = <<"circle">>, center = #point2d{x = 3.0, y = 4.0}},
        ?assertMatch(
            {ok, #{<<"label">> := <<"circle">>, <<"center">> := [3.0, 4.0]}},
            spectra:encode(
                json, codec_appenv_rec_module, {record, shape}, Shape, [pre_encoded]
            )
        )
    after
        application:unset_env(spectra, codecs)
    end.

app_env_inline_rec_ref_decode_test() ->
    application:set_env(
        spectra,
        codecs,
        #{{codec_appenv_rec_module, {record, point2d}} => codec_appenv_rec_codec}
    ),
    try
        Json = #{<<"label">> => <<"circle">>, <<"center">> => [3.0, 4.0]},
        ?assertMatch(
            {ok, #shape{label = <<"circle">>, center = #{x := 3.0, y := 4.0}}},
            spectra:decode(
                json, codec_appenv_rec_module, {record, shape}, Json, [pre_decoded]
            )
        )
    after
        application:unset_env(spectra, codecs)
    end.

%% A codec for a remote type in a module compiled without debug_info.
%% We compile two modules at runtime:
%%   - no_debug_target_mod: the module that owns token/0, compiled WITHOUT debug_info
%%   - no_debug_caller_mod: a caller module with a type `wrapped :: no_debug_target_mod:token()`
%%                          compiled WITH debug_info so spectra can traverse the reference
%% The codec is registered via app env for {no_debug_target_mod, {type, token, 0}}.
%% This exercises the code path where spectra encounters an #sp_remote_type{} whose
%% target module has no debug_info but a codec is registered for it.
no_debug_info_remote_encode_test() ->
    {TargetBeam, CallerBeam} = setup_no_debug_info_modules(),
    application:set_env(
        spectra,
        codecs,
        #{{no_debug_target_mod, {type, token, 0}} => codec_appenv_type_codec}
    ),
    try
        ?assertEqual(
            {ok, <<"abc123">>},
            spectra:encode(
                json,
                no_debug_caller_mod,
                {type, wrapped, 0},
                {token, <<"abc123">>},
                [pre_encoded]
            )
        )
    after
        application:unset_env(spectra, codecs),
        cleanup_no_debug_info_modules(TargetBeam, CallerBeam)
    end.

no_debug_info_remote_decode_test() ->
    {TargetBeam, CallerBeam} = setup_no_debug_info_modules(),
    application:set_env(
        spectra,
        codecs,
        #{{no_debug_target_mod, {type, token, 0}} => codec_appenv_type_codec}
    ),
    try
        ?assertEqual(
            {ok, {token, <<"abc123">>}},
            spectra:decode(
                json,
                no_debug_caller_mod,
                {type, wrapped, 0},
                <<"abc123">>,
                [pre_decoded]
            )
        )
    after
        application:unset_env(spectra, codecs),
        cleanup_no_debug_info_modules(TargetBeam, CallerBeam)
    end.

setup_no_debug_info_modules() ->
    Dir = filename:join(os:getenv("TMPDIR", "/tmp"), "spectra_test"),
    ok = filelib:ensure_path(Dir),

    {ok, no_debug_target_mod, TargetBin} = compile:forms(
        [{attribute, 1, module, no_debug_target_mod}], []
    ),
    TargetBeam = filename:join(Dir, "no_debug_target_mod.beam"),
    ok = file:write_file(TargetBeam, TargetBin),
    code:purge(no_debug_target_mod),
    code:load_abs(filename:join(Dir, "no_debug_target_mod")),

    {ok, no_debug_caller_mod, CallerBin} = compile:forms(
        [
            {attribute, 1, module, no_debug_caller_mod},
            {attribute, 2, type,
                {wrapped, {remote_type, 2, [{atom, 2, no_debug_target_mod}, {atom, 2, token}, []]},
                    []}},
            {attribute, 3, type,
                {union_with_token,
                    {type, 3, union, [
                        {atom, 3, active},
                        {remote_type, 3, [{atom, 3, no_debug_target_mod}, {atom, 3, token}, []]}
                    ]},
                    []}},
            {attribute, 4, type,
                {token_key_map,
                    {type, 4, map, [
                        {type, 4, map_field_assoc, [
                            {remote_type, 4, [
                                {atom, 4, no_debug_target_mod}, {atom, 4, token}, []
                            ]},
                            {type, 4, integer, []}
                        ]}
                    ]},
                    []}},
            {attribute, 5, type,
                {level_key_map,
                    {type, 5, map, [
                        {type, 5, map_field_assoc, [
                            {remote_type, 5, [
                                {atom, 5, no_debug_target_mod}, {atom, 5, level}, []
                            ]},
                            {type, 5, integer, []}
                        ]}
                    ]},
                    []}}
        ],
        [debug_info]
    ),
    CallerBeam = filename:join(Dir, "no_debug_caller_mod.beam"),
    ok = file:write_file(CallerBeam, CallerBin),
    code:purge(no_debug_caller_mod),
    code:load_abs(filename:join(Dir, "no_debug_caller_mod")),

    {TargetBeam, CallerBeam}.

cleanup_no_debug_info_modules(TargetBeam, CallerBeam) ->
    code:delete(no_debug_target_mod),
    code:purge(no_debug_target_mod),
    file:delete(TargetBeam),
    code:delete(no_debug_caller_mod),
    code:purge(no_debug_caller_mod),
    file:delete(CallerBeam).

%% Encoding and decoding with the concrete active_passive_point/0 instantiation,
%% which fills Status with the literal union `active | passive`.
active_passive_point_encode_test() ->
    Data = #{point => {1.0, 2.0}, status => active},
    ?assertEqual(
        {ok, #{<<"point">> => [1.0, 2.0], <<"status">> => <<"active">>}},
        spectra:encode(
            json, codec_geo_module, {type, active_passive_point, 0}, Data, [pre_encoded]
        )
    ).

active_passive_point_decode_test() ->
    Json = #{<<"point">> => [1.0, 2.0], <<"status">> => <<"active">>},
    ?assertEqual(
        {ok, #{point => {1.0, 2.0}, status => active}},
        spectra:decode(
            json, codec_geo_module, {type, active_passive_point, 0}, Json, [pre_decoded]
        )
    ).

%% waypoint() :: codec_geo_module:point_with_status(binary()) — the type var is
%% filled from a *different* module (codec_geo_consumer_module), verifying that
%% remote parameterized type references dispatch through the geo codec for the
%% embedded point().
waypoint_encode_test() ->
    Data = #{point => {3.0, 4.0}, status => <<"arrived">>},
    ?assertEqual(
        {ok, #{<<"point">> => [3.0, 4.0], <<"status">> => <<"arrived">>}},
        spectra:encode(
            json, codec_geo_consumer_module, {type, waypoint, 0}, Data, [pre_encoded]
        )
    ).

waypoint_decode_test() ->
    Json = #{<<"point">> => [3.0, 4.0], <<"status">> => <<"arrived">>},
    ?assertEqual(
        {ok, #{point => {3.0, 4.0}, status => <<"arrived">>}},
        spectra:decode(
            json, codec_geo_consumer_module, {type, waypoint, 0}, Json, [pre_decoded]
        )
    ).

%% active_passive_point/0 is a map with a codec-dispatched point field and a
%% literal-union status field.  The point field schema must come from the codec
%% (array of 2 numbers), and status must be an enum of the two atom literals.
active_passive_point_schema_test() ->
    Schema = json:decode(
        iolist_to_binary(
            spectra:schema(json_schema, codec_geo_module, {type, active_passive_point, 0})
        )
    ),
    ?assertMatch(
        #{
            <<"type">> := <<"object">>,
            <<"required">> := _,
            <<"properties">> := #{
                <<"point">> := #{
                    <<"type">> := <<"array">>,
                    <<"items">> := #{<<"type">> := <<"number">>},
                    <<"minItems">> := 2,
                    <<"maxItems">> := 2
                },
                <<"status">> := #{<<"type">> := <<"string">>, <<"enum">> := _}
            }
        },
        Schema
    ),
    #{<<"properties">> := #{<<"status">> := #{<<"enum">> := StatusEnum}}} = Schema,
    ?assertEqual(lists:sort([<<"active">>, <<"passive">>]), lists:sort(StatusEnum)).

%% waypoint/0 is codec_geo_module:point_with_status(binary()): the Status var is
%% bound to binary(), so its schema is a plain string (no enum).
waypoint_schema_test() ->
    Schema = json:decode(
        iolist_to_binary(
            spectra:schema(json_schema, codec_geo_consumer_module, {type, waypoint, 0})
        )
    ),
    ?assertMatch(
        #{
            <<"type">> := <<"object">>,
            <<"required">> := _,
            <<"properties">> := #{
                <<"point">> := #{
                    <<"type">> := <<"array">>,
                    <<"items">> := #{<<"type">> := <<"number">>},
                    <<"minItems">> := 2,
                    <<"maxItems">> := 2
                },
                <<"status">> := #{<<"type">> := <<"string">>}
            }
        },
        Schema
    ),
    %% status must NOT have an enum — it is a free binary(), not a literal union
    #{<<"properties">> := #{<<"status">> := StatusSchema}} = Schema,
    ?assertNot(maps:is_key(<<"enum">>, StatusSchema)).

top_level_codec_json_encode_decode_test() ->
    {ok, Encoded} = spectra:encode(json, codec_geo_module, {type, point, 0}, {1.0, 2.0}),
    ?assertEqual([1.0, 2.0], json:decode(iolist_to_binary(Encoded))),
    {ok, EncodedFalse} = spectra:encode(
        json, codec_geo_module, {type, point, 0}, {1.0, 2.0}, [{pre_encoded, false}]
    ),
    ?assertEqual([1.0, 2.0], json:decode(iolist_to_binary(EncodedFalse))),
    ?assertEqual(
        {ok, {1.0, 2.0}},
        spectra:decode(json, codec_geo_module, {type, point, 0}, <<"[1.0, 2.0]">>)
    ),
    ?assertEqual(
        {ok, {1.0, 2.0}},
        spectra:decode(
            json, codec_geo_module, {type, point, 0}, <<"[1.0, 2.0]">>, [{pre_decoded, false}]
        )
    ).

top_level_codec_json_error_paths_test() ->
    ?assertMatch(
        {error, [#sp_error{location = [], type = decode_error}]},
        spectra:decode(json, codec_geo_module, {type, point, 0}, <<"{bad">>)
    ),
    ?assertMatch(
        {error, [
            #sp_error{
                location = [],
                type = decode_error,
                ctx = #{
                    value := [1.0, 2.0],
                    message := <<"expected binary when pre_decoded option is not set">>
                }
            }
        ]},
        spectra:decode(json, codec_geo_module, {type, point, 0}, [1.0, 2.0])
    ),
    ?assertMatch(
        {error, [#sp_error{type = type_mismatch}]},
        spectra:encode(json, codec_geo_module, {type, point, 0}, not_a_tuple)
    ).

top_level_binary_codec_json_test() ->
    application:set_env(
        spectra,
        codecs,
        #{{codec_appenv_type_module, {type, token, 0}} => codec_appenv_type_codec}
    ),
    try
        {ok, Encoded} = spectra:encode(
            json, codec_appenv_type_module, {type, token, 0}, {token, <<"abc123">>}
        ),
        ?assertEqual(<<"\"abc123\"">>, iolist_to_binary(Encoded)),
        ?assertEqual(
            {ok, {token, <<"abc123">>}},
            spectra:decode(
                json, codec_appenv_type_module, {type, token, 0}, <<"\"abc123\"">>
            )
        ),
        ?assertMatch(
            {error, [#sp_error{location = [], type = decode_error}]},
            spectra:decode(
                json, codec_appenv_type_module, {type, token, 0}, <<"abc123">>
            )
        )
    after
        application:unset_env(spectra, codecs)
    end.

top_level_record_codec_json_test() ->
    application:set_env(
        spectra,
        codecs,
        #{{codec_appenv_rec_module, {record, point2d}} => codec_appenv_rec_codec}
    ),
    try
        {ok, Encoded} = spectra:encode(
            json, codec_appenv_rec_module, {record, point2d}, #{x => 1.5, y => 2.5}
        ),
        JsonBin = iolist_to_binary(Encoded),
        ?assertEqual([1.5, 2.5], json:decode(JsonBin)),
        ?assertEqual(
            {ok, #{x => 1.5, y => 2.5}},
            spectra:decode(json, codec_appenv_rec_module, {record, point2d}, JsonBin)
        )
    after
        application:unset_env(spectra, codecs)
    end.

top_level_animal_ref_forms_json_test() ->
    TypeInfo = spectra_test_util:get_module_types(codec_animal_codec),
    AnimalSpType = spectra_type_info:get_type(TypeInfo, animal, 0),
    Cat = #cat{name = <<"Whiskers">>, indoor = true},
    Expected = #{<<"type">> => <<"cat">>, <<"name">> => <<"Whiskers">>, <<"indoor">> => true},

    {ok, EncAtom} = spectra:encode(json, codec_animal_codec, animal, Cat),
    {ok, EncTuple} = spectra:encode(json, codec_animal_codec, {type, animal, 0}, Cat),
    {ok, EncSpType} = spectra:encode(json, TypeInfo, AnimalSpType, Cat),
    JsonBin = iolist_to_binary(EncAtom),
    ?assertEqual(Expected, json:decode(JsonBin)),
    ?assertEqual(Expected, json:decode(iolist_to_binary(EncTuple))),
    ?assertEqual(Expected, json:decode(iolist_to_binary(EncSpType))),

    ?assertEqual({ok, Cat}, spectra:decode(json, codec_animal_codec, animal, JsonBin)),
    ?assertEqual({ok, Cat}, spectra:decode(json, codec_animal_codec, {type, animal, 0}, JsonBin)),
    ?assertEqual({ok, Cat}, spectra:decode(json, TypeInfo, AnimalSpType, JsonBin)).

top_level_codec_continue_json_roundtrip_test() ->
    Cat = #cat{name = <<"Luna">>, indoor = false},
    {ok, CatEncoded} = spectra:encode(json, codec_animal_codec, {record, cat}, Cat),
    CatJsonBin = iolist_to_binary(CatEncoded),
    ?assertEqual(
        #{<<"name">> => <<"Luna">>, <<"indoor">> => false},
        json:decode(CatJsonBin)
    ),
    ?assertEqual(
        {ok, Cat},
        spectra:decode(json, codec_animal_codec, {record, cat}, CatJsonBin)
    ),

    {ok, NameEncoded} = spectra:encode(json, codec_string_continue_module, name, <<"hello">>),
    ?assertEqual(<<"\"hello\"">>, iolist_to_binary(NameEncoded)),
    ?assertEqual(
        {ok, <<"hello">>},
        spectra:decode(json, codec_string_continue_module, name, <<"\"hello\"">>)
    ).

top_level_codec_non_json_string_test() ->
    application:set_env(
        spectra,
        codecs,
        #{{codec_string_token_module, {type, token, 0}} => codec_string_token_codec}
    ),
    try
        ?assertEqual(
            {ok, "abc"},
            spectra:encode(string, codec_string_token_module, token, {token, <<"abc">>})
        ),
        ?assertEqual(
            {ok, {token, <<"abc">>}},
            spectra:decode(string, codec_string_token_module, token, "abc")
        )
    after
        application:unset_env(spectra, codecs)
    end.

no_debug_info_remote_union_schema_test() ->
    {TargetBeam, CallerBeam} = setup_no_debug_info_modules(),
    application:set_env(
        spectra,
        codecs,
        #{{no_debug_target_mod, {type, token, 0}} => codec_token_schema_codec}
    ),
    try
        Schema = spectra:schema(
            json_schema, no_debug_caller_mod, {type, union_with_token, 0}, [pre_encoded]
        ),
        ?assertMatch(
            #{anyOf := [#{enum := [<<"active">>]}, #{type := <<"string">>}]},
            Schema
        )
    after
        application:unset_env(spectra, codecs),
        cleanup_no_debug_info_modules(TargetBeam, CallerBeam)
    end.

no_debug_info_remote_union_no_schema_callback_test() ->
    {TargetBeam, CallerBeam} = setup_no_debug_info_modules(),
    application:set_env(
        spectra,
        codecs,
        #{{no_debug_target_mod, {type, token, 0}} => codec_appenv_type_codec}
    ),
    try
        ?assertError(
            {schema_not_implemented, codec_appenv_type_codec, {type, token, 0}},
            spectra:schema(
                json_schema, no_debug_caller_mod, {type, union_with_token, 0}, [pre_encoded]
            )
        )
    after
        application:unset_env(spectra, codecs),
        cleanup_no_debug_info_modules(TargetBeam, CallerBeam)
    end.

no_debug_info_remote_map_key_schema_test() ->
    {TargetBeam, CallerBeam} = setup_no_debug_info_modules(),
    application:set_env(
        spectra,
        codecs,
        #{{no_debug_target_mod, {type, token, 0}} => codec_token_schema_codec}
    ),
    try
        Schema = spectra:schema(
            json_schema, no_debug_caller_mod, {type, token_key_map, 0}, [pre_encoded]
        ),
        ?assertMatch(
            #{type := <<"object">>, additionalProperties := #{type := <<"integer">>}},
            Schema
        )
    after
        application:unset_env(spectra, codecs),
        cleanup_no_debug_info_modules(TargetBeam, CallerBeam)
    end.

no_debug_info_remote_map_key_non_string_codec_test() ->
    {TargetBeam, CallerBeam} = setup_no_debug_info_modules(),
    application:set_env(
        spectra,
        codecs,
        #{{no_debug_target_mod, {type, level, 0}} => codec_literal_union_module}
    ),
    try
        ?assertError(
            {type_not_supported, _},
            spectra:schema(
                json_schema, no_debug_caller_mod, {type, level_key_map, 0}, [pre_encoded]
            )
        )
    after
        application:unset_env(spectra, codecs),
        cleanup_no_debug_info_modules(TargetBeam, CallerBeam)
    end.

no_debug_info_remote_map_key_no_schema_callback_test() ->
    {TargetBeam, CallerBeam} = setup_no_debug_info_modules(),
    application:set_env(
        spectra,
        codecs,
        #{{no_debug_target_mod, {type, token, 0}} => codec_appenv_type_codec}
    ),
    try
        ?assertError(
            {schema_not_implemented, codec_appenv_type_codec, {type, token, 0}},
            spectra:schema(
                json_schema, no_debug_caller_mod, {type, token_key_map, 0}, [pre_encoded]
            )
        )
    after
        application:unset_env(spectra, codecs),
        cleanup_no_debug_info_modules(TargetBeam, CallerBeam)
    end.

local_codec_literal_union_schema_test() ->
    Schema = spectra:schema(
        json_schema, codec_literal_union_module, {type, level_or_status, 0}, [pre_encoded]
    ),
    ?assertMatch(
        #{anyOf := [#{enum := [<<"active">>]}, #{type := <<"integer">>, enum := [1, 2]}]},
        Schema
    ),
    ?assertEqual(
        {ok, <<"active">>},
        spectra:encode(
            json, codec_literal_union_module, {type, level_or_status, 0}, active, [pre_encoded]
        )
    ),
    ?assertEqual(
        {ok, active},
        spectra:decode(
            json, codec_literal_union_module, {type, level_or_status, 0}, <<"active">>, [
                pre_decoded
            ]
        )
    ),
    ?assertEqual(
        {ok, 1},
        spectra:encode(
            json, codec_literal_union_module, {type, level_or_status, 0}, low, [pre_encoded]
        )
    ),
    ?assertEqual(
        {ok, low},
        spectra:decode(
            json, codec_literal_union_module, {type, level_or_status, 0}, 1, [pre_decoded]
        )
    ).

remote_codec_literal_union_schema_test() ->
    Schema = spectra:schema(
        json_schema, codec_literal_union_consumer, {type, remote_level_or_status, 0}, [pre_encoded]
    ),
    ?assertMatch(
        #{anyOf := [#{enum := [<<"active">>]}, #{type := <<"integer">>, enum := [1, 2]}]},
        Schema
    ).

app_env_local_codec_literal_union_schema_test() ->
    application:set_env(
        spectra,
        codecs,
        #{{codec_literal_union_consumer, {type, level, 0}} => codec_literal_union_module}
    ),
    try
        Schema = spectra:schema(
            json_schema,
            codec_literal_union_consumer,
            {type, local_level_or_status, 0},
            [pre_encoded]
        ),
        ?assertMatch(
            #{anyOf := [#{enum := [<<"active">>]}, #{type := <<"integer">>, enum := [1, 2]}]},
            Schema
        )
    after
        application:unset_env(spectra, codecs)
    end.

continue_codec_local_literal_union_schema_test() ->
    Schema = spectra:schema(
        json_schema, codec_literal_union_module, {type, extended_tag, 0}, [pre_encoded]
    ),
    ?assertNot(maps:is_key(anyOf, Schema)),
    ?assertMatch(#{type := <<"string">>, enum := _}, Schema),
    #{enum := EnumValues} = Schema,
    ?assertEqual([<<"alpha">>, <<"beta">>, <<"gamma">>], lists:sort(EnumValues)).

continue_codec_remote_literal_union_schema_test() ->
    Schema = spectra:schema(
        json_schema, codec_literal_union_consumer, {type, remote_extended_tag, 0}, [pre_encoded]
    ),
    ?assertNot(maps:is_key(anyOf, Schema)),
    ?assertMatch(#{type := <<"string">>, enum := _}, Schema),
    #{enum := EnumValues} = Schema,
    ?assertEqual([<<"alpha">>, <<"beta">>, <<"delta">>], lists:sort(EnumValues)).

remote_codec_no_schema_in_union_test() ->
    ?assertError(
        {schema_not_implemented, codec_no_schema_module, {type, point, 0}},
        spectra:schema(
            json_schema,
            codec_literal_union_consumer,
            {type, remote_no_schema_union, 0},
            [pre_encoded]
        )
    ).

codec_map_key_schema_test() ->
    ?assertError(
        {type_not_supported, _},
        spectra:schema(
            json_schema, codec_literal_union_module, {type, level_map, 0}, [pre_encoded]
        )
    ),
    ?assertError(
        {type_not_supported, _},
        spectra:schema(
            json_schema, codec_literal_union_consumer, {type, remote_level_map, 0}, [pre_encoded]
        )
    ),
    application:set_env(
        spectra,
        codecs,
        #{{codec_literal_union_consumer, {type, level, 0}} => codec_literal_union_module}
    ),
    try
        ?assertError(
            {type_not_supported, _},
            spectra:schema(
                json_schema, codec_literal_union_consumer, {type, local_level_map, 0}, [pre_encoded]
            )
        )
    after
        application:unset_env(spectra, codecs)
    end,
    ExpectedKeyCodeSchema = #{
        '$schema' => <<"https://json-schema.org/draft/2020-12/schema">>,
        type => <<"object">>,
        propertyNames => #{type => <<"string">>, pattern => <<"^code_(red|blue)$">>},
        additionalProperties => #{type => <<"integer">>}
    },
    ?assertEqual(
        ExpectedKeyCodeSchema,
        spectra:schema(
            json_schema, codec_literal_union_module, {type, key_code_map, 0}, [pre_encoded]
        )
    ),
    ?assertEqual(
        ExpectedKeyCodeSchema,
        spectra:schema(
            json_schema, codec_literal_union_consumer, {type, remote_key_code_map, 0}, [pre_encoded]
        )
    ),
    LocalTagMapSchema = spectra:schema(
        json_schema, codec_literal_union_module, {type, tag_map, 0}, [pre_encoded]
    ),
    RemoteTagMapSchema = spectra:schema(
        json_schema, codec_literal_union_consumer, {type, remote_tag_map, 0}, [pre_encoded]
    ),
    ?assertMatch(
        #{
            type := <<"object">>,
            propertyNames := #{type := <<"string">>, enum := _},
            additionalProperties := #{type := <<"integer">>}
        },
        LocalTagMapSchema
    ),
    ?assertMatch(
        #{
            type := <<"object">>,
            propertyNames := #{type := <<"string">>, enum := _},
            additionalProperties := #{type := <<"integer">>}
        },
        RemoteTagMapSchema
    ),
    #{propertyNames := #{enum := LocalTagEnum}} = LocalTagMapSchema,
    #{propertyNames := #{enum := RemoteTagEnum}} = RemoteTagMapSchema,
    ?assertEqual([<<"alpha">>, <<"beta">>], lists:sort(LocalTagEnum)),
    ?assertEqual([<<"alpha">>, <<"beta">>], lists:sort(RemoteTagEnum)),
    application:set_env(
        spectra,
        codecs,
        #{{calendar, {type, date, 0}} => spectra_calendar_codec}
    ),
    try
        ?assertMatch(
            #{type := <<"object">>, additionalProperties := #{type := <<"integer">>}},
            spectra:schema(
                json_schema,
                codec_literal_union_consumer,
                {type, calendar_key_map, 0},
                [pre_encoded]
            )
        ),
        ?assertEqual(
            {ok, #{<<"2024-01-15">> => 42}},
            spectra:encode(
                json,
                codec_literal_union_consumer,
                {type, calendar_key_map, 0},
                #{{2024, 1, 15} => 42},
                [pre_encoded]
            )
        ),
        ?assertEqual(
            {ok, #{{2024, 1, 15} => 42}},
            spectra:decode(
                json,
                codec_literal_union_consumer,
                {type, calendar_key_map, 0},
                #{<<"2024-01-15">> => 42},
                [pre_decoded]
            )
        )
    after
        application:unset_env(spectra, codecs)
    end.

codec_map_key_ambiguous_schema_fallback_test() ->
    ?assertMatch(
        #{type := <<"object">>, additionalProperties := #{type := <<"integer">>}},
        spectra:schema(
            json_schema, codec_literal_union_module, {type, format_only_id_map, 0}, [pre_encoded]
        )
    ),
    ?assertMatch(
        #{type := <<"object">>, additionalProperties := #{type := <<"integer">>}},
        spectra:schema(
            json_schema,
            codec_literal_union_consumer,
            {type, remote_format_only_id_map, 0},
            [pre_encoded]
        )
    ),
    ?assertEqual(
        {ok, #{<<"id">> => 1}},
        spectra:encode(
            json,
            codec_literal_union_consumer,
            {type, remote_format_only_id_map, 0},
            #{<<"id">> => 1},
            [pre_encoded]
        )
    ),
    ?assertMatch(
        #{type := <<"object">>, additionalProperties := #{type := <<"integer">>}},
        spectra:schema(
            json_schema, codec_literal_union_module, {type, empty_schema_id_map, 0}, [pre_encoded]
        )
    ),
    ?assertMatch(
        #{type := <<"object">>, additionalProperties := #{type := <<"integer">>}},
        spectra:schema(
            json_schema, codec_literal_union_module, {type, anyof_unknown_key_map, 0}, [pre_encoded]
        )
    ),
    ?assertError(
        {type_not_supported, _},
        spectra:schema(
            json_schema, codec_literal_union_module, {type, empty_schema_pair_map, 0}, [pre_encoded]
        )
    ).

codec_map_key_schema_variants_test() ->
    lists:foreach(
        fun(TypeName) ->
            ?assertMatch(
                #{type := <<"object">>, additionalProperties := #{type := <<"integer">>}},
                spectra:schema(
                    json_schema, codec_literal_union_module, {type, TypeName, 0}, [pre_encoded]
                )
            )
        end,
        [
            const_str_key_map,
            type_list_str_key_map,
            anyof_str_key_map,
            oneof_str_key_map
        ]
    ),
    ?assertMatch(
        #{
            type := <<"object">>,
            propertyNames := #{enum := [<<"x">>, <<"y">>]},
            additionalProperties := #{type := <<"integer">>}
        },
        spectra:schema(
            json_schema, codec_literal_union_module, {type, enum_str_key_map, 0}, [pre_encoded]
        )
    ),
    lists:foreach(
        fun(TypeName) ->
            ?assertError(
                {type_not_supported, _},
                spectra:schema(
                    json_schema, codec_literal_union_module, {type, TypeName, 0}, [pre_encoded]
                )
            )
        end,
        [
            const_int_key_map,
            type_list_nullable_key_map,
            enum_mixed_key_map,
            anyof_mixed_key_map,
            anyof_empty_key_map,
            oneof_int_key_map
        ]
    ).

codec_record_map_key_schema_test() ->
    ?assertMatch(
        #{
            type := <<"object">>,
            propertyNames := #{type := <<"string">>, pattern := <<"^rk_">>},
            additionalProperties := #{type := <<"integer">>}
        },
        spectra:schema(
            json_schema, codec_literal_union_module, {type, rec_key_map, 0}, [pre_encoded]
        )
    ),
    lists:foreach(
        fun(TypeName) ->
            ?assertError(
                {type_not_supported, _},
                spectra:schema(
                    json_schema, codec_literal_union_module, {type, TypeName, 0}, [pre_encoded]
                )
            )
        end,
        [arr_rec_map, ambig_rec_map, plain_rec_map]
    ).

codec_param_alias_map_key_schema_test() ->
    ?assertMatch(
        #{
            type := <<"object">>,
            propertyNames := #{type := <<"string">>, pattern := <<"^pk_[a-z]+$">>},
            additionalProperties := #{type := <<"integer">>}
        },
        spectra:schema(
            json_schema,
            codec_literal_union_consumer,
            {type, bounded_param_key_map, 0},
            [pre_encoded]
        )
    ).

nested_codec_literal_union_schema_test() ->
    ?assertMatch(
        #{
            anyOf := [
                #{
                    anyOf := [
                        #{enum := [<<"active">>]},
                        #{type := <<"integer">>, enum := [1, 2]}
                    ]
                },
                #{enum := [<<"inactive">>]}
            ]
        },
        spectra:schema(
            json_schema, codec_literal_union_module, {type, nested_level_union, 0}, [pre_encoded]
        )
    ).

remote_codec_no_schema_literal_union_test() ->
    ?assertError(
        {schema_not_implemented, codec_no_schema_module, {type, level, 0}},
        spectra:schema(
            json_schema,
            codec_literal_union_consumer,
            {type, remote_no_schema_literal_union, 0},
            [pre_encoded]
        )
    ).
