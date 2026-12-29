-module(spectra_abstract_code_test).

-include_lib("eunit/include/eunit.hrl").

-include("../include/spectra.hrl").
-include("../include/spectra_internal.hrl").

-compile(nowarn_unused_type).

-type generic_struct() :: #{'__struct__' := atom(), atom() => any()}.
-type union_struct() :: #{'__struct__' := mod_a | mod_b, name := binary()}.
-type int_struct_key() :: #{'__struct__' := 123}.
-type undefined_struct_key() :: #{'__struct__' := undefined, name := binary()}.
-type literal_struct() :: #{'__struct__' := my_struct, name := binary()}.

spectra_function_exported_test() ->
    TypeInfo = spectra_test_util:get_module_types(spectra_test_module_with_spectra),
    ?assert(is_record(TypeInfo, type_info)),
    ?assertMatch(
        {ok, #sp_simple_type{type = string}}, spectra_type_info:find_type(TypeInfo, my_type, 0)
    ),
    ?assertMatch(
        {ok, #sp_rec{name = my_record, arity = 3}},
        spectra_type_info:find_record(TypeInfo, my_record)
    ),
    ?assertMatch({ok, [_]}, spectra_type_info:find_function(TypeInfo, my_function, 1)),
    % Check that docs are inline in the type metadata
    {ok, Type} = spectra_type_info:find_type(TypeInfo, my_type, 0),
    ?assertMatch(#sp_simple_type{meta = #{doc := #{title := <<"My Type">>}}}, Type),
    {ok, Record} = spectra_type_info:find_record(TypeInfo, my_record),
    ?assertMatch(#sp_rec{meta = #{doc := #{title := <<"My Record">>}}}, Record).

spectra_function_with_partial_data_test() ->
    TypeInfo = spectra_test_util:get_module_types(spectra_test_module_partial_spectra),
    ?assert(is_record(TypeInfo, type_info)),
    ?assertMatch({ok, _}, spectra_type_info:find_type(TypeInfo, partial_type, 0)),
    ?assertEqual(error, spectra_type_info:find_record(TypeInfo, some_record)),
    ?assertEqual(error, spectra_type_info:find_function(TypeInfo, some_function, 0)).

spectra_function_not_exported_test() ->
    TypeInfo = spectra_abstract_code:types_in_module(other),
    ?assert(is_record(TypeInfo, type_info)),
    ?assertMatch({ok, _}, spectra_type_info:find_type(TypeInfo, account, 0)).

spectra_function_with_all_empty_test() ->
    TypeInfo = spectra_abstract_code:types_in_module(spectra_test_module_empty_spectra),
    ?assertMatch(
        #type_info{
            types = #{},
            records = _,
            functions = #{}
        },
        TypeInfo
    ).

spectra_function_with_unloaded_module_test() ->
    code:purge(spectra_test_module_with_spectra),
    code:delete(spectra_test_module_with_spectra),
    ?assertEqual(false, code:is_loaded(spectra_test_module_with_spectra)),
    TypeInfo = spectra_test_util:get_module_types(spectra_test_module_with_spectra),
    ?assertMatch(
        {ok, #sp_simple_type{type = string}}, spectra_type_info:find_type(TypeInfo, my_type, 0)
    ).

extract_struct_name_non_literal_test() ->
    TypeInfo = spectra_abstract_code:types_in_module(?MODULE),
    ?assertMatch(
        #sp_map{
            struct_name = undefined,
            fields = [
                #literal_map_field{
                    name = '__struct__',
                    val_type = #sp_simple_type{type = atom}
                },
                #typed_map_field{}
            ]
        },
        spectra_type_info:get_type(TypeInfo, generic_struct, 0)
    ),
    ?assertMatch(
        #sp_map{
            struct_name = undefined,
            fields = [
                #literal_map_field{name = '__struct__', val_type = #sp_union{}},
                #literal_map_field{name = name}
            ]
        },
        spectra_type_info:get_type(TypeInfo, union_struct, 0)
    ),
    ?assertMatch(
        #sp_map{
            struct_name = undefined,
            fields = [
                #literal_map_field{name = '__struct__', val_type = #sp_literal{value = 123}}
            ]
        },
        spectra_type_info:get_type(TypeInfo, int_struct_key, 0)
    ),
    ?assertMatch(
        #sp_map{
            struct_name = undefined,
            fields = [
                #literal_map_field{
                    name = '__struct__',
                    val_type = #sp_literal{value = undefined}
                },
                #literal_map_field{name = name}
            ]
        },
        spectra_type_info:get_type(TypeInfo, undefined_struct_key, 0)
    ),
    ?assertMatch(
        #sp_map{
            struct_name = my_struct,
            fields = [#literal_map_field{name = name}]
        },
        spectra_type_info:get_type(TypeInfo, literal_struct, 0)
    ).

union_struct_encode_decode_schema_test() ->
    Data = #{'__struct__' => mod_a, name => <<"alice">>},
    Json = #{<<"__struct__">> => <<"mod_a">>, <<"name">> => <<"alice">>},
    ?assertEqual(
        {ok, Json},
        spectra:encode(json, ?MODULE, {type, union_struct, 0}, Data, [pre_encoded])
    ),
    ?assertMatch(
        {error, [
            #sp_error{
                location = ['__struct__'],
                type = type_mismatch,
                ctx = #{message := <<"reserved key">>}
            }
        ]},
        spectra:decode(json, ?MODULE, {type, union_struct, 0}, Json, [pre_decoded])
    ),
    ?assertMatch(
        {error, [_]},
        spectra:encode(
            json,
            ?MODULE,
            {type, union_struct, 0},
            #{'__struct__' => mod_c, name => <<"alice">>},
            [pre_encoded]
        )
    ),
    ?assertMatch(
        {error, [
            #sp_error{
                location = ['__struct__'],
                type = type_mismatch,
                ctx = #{message := <<"reserved key">>}
            }
        ]},
        spectra:decode(
            json,
            ?MODULE,
            {type, union_struct, 0},
            #{<<"__struct__">> => <<"mod_c">>, <<"name">> => <<"alice">>},
            [pre_decoded]
        )
    ),
    Schema = spectra:schema(json_schema, ?MODULE, {type, union_struct, 0}, [pre_encoded]),
    ?assertMatch(
        #{
            type := <<"object">>,
            properties := #{
                <<"__struct__">> := #{enum := [<<"mod_a">>, <<"mod_b">>]},
                <<"name">> := #{type := <<"string">>}
            }
        },
        Schema
    ).

american_behavior_attribute_test() ->
    TypeInfo = spectra_abstract_code:types_in_module(codec_american_behavior_module),
    ?assertEqual(
        {ok, codec_american_behavior_module},
        spectra_type_info:find_local_codec(TypeInfo)
    ),
    ?assertEqual(
        {ok, <<"tag:abc">>},
        spectra:encode(
            json, codec_american_behavior_module, {type, tag, 0}, {tag, <<"abc">>}, [pre_encoded]
        )
    ),
    ?assertEqual(
        {ok, {tag, <<"abc">>}},
        spectra:decode(
            json, codec_american_behavior_module, {type, tag, 0}, <<"tag:abc">>, [pre_decoded]
        )
    ),
    SpectralForms = spectra_test_compile:parse_module(
        "-module(elixir_behavior_mod).\n-behavior('Elixir.Spectral.Codec').\n"
    ),
    SpectralTypeInfo = spectra_abstract_code:types_in_forms(elixir_behavior_mod, SpectralForms),
    ?assertEqual(
        {ok, elixir_behavior_mod},
        spectra_type_info:find_local_codec(SpectralTypeInfo)
    ),
    NonCodecForms = spectra_test_compile:parse_module(
        "-module(gen_server_behavior_mod).\n-behavior(gen_server).\n"
    ),
    NonCodecTypeInfo = spectra_abstract_code:types_in_forms(
        gen_server_behavior_mod, NonCodecForms
    ),
    ?assertEqual(error, spectra_type_info:find_local_codec(NonCodecTypeInfo)).
