-module(spectra_json_schema).

-export([
    to_schema/3, to_openapi_schema/4, add_schema_version/1, inject_discriminator_property/3
]).

-ignore_xref([
    to_schema/3, to_openapi_schema/4, add_schema_version/1, inject_discriminator_property/3
]).

-include("../include/spectra_internal.hrl").

-type component_ref() ::
    {ref, module(), spectra:sp_type_reference()}
    | {tagged, binary(), binary(), binary(), module(), spectra:sp_type_reference()}.
-type discriminator_ref_fun() :: fun((component_ref()) -> binary()).
-type union_name_fun() :: fun((module(), spectra:sp_type_reference()) -> binary()).
-type openapi_opts() :: #{
    discriminator_ref := discriminator_ref_fun(),
    union_name_fun := union_name_fun(),
    skip_examples => boolean()
}.
-type schema_opts() :: #{
    discriminator_ref => discriminator_ref_fun(),
    union_name_fun => union_name_fun(),
    skip_examples => boolean(),
    top_level => boolean()
}.
-type discriminator_object() :: #{
    propertyName := binary(),
    mapping := #{binary() => binary()}
}.

-type json_schema_object() :: #{
    type => binary() | [binary()],
    format => binary(),
    minLength => non_neg_integer(),
    maxLength => non_neg_integer(),
    pattern => binary(),
    minimum => integer(),
    maximum => integer(),
    enum => [null | binary() | integer() | boolean() | []],
    items => json_schema_object(),
    minItems => pos_integer(),
    anyOf => [json_schema_object()],
    oneOf => [json_schema_object()],
    '$ref' => binary(),
    discriminator => discriminator_object(),
    properties => #{binary() => json_schema_object()},
    required => [binary()],
    additionalProperties => boolean() | json_schema_object(),
    propertyNames => json_schema_object(),
    title => binary(),
    description => binary(),
    deprecated => boolean(),
    examples => [json:encode_value()]
}.

-type json_schema() :: #{
    '$schema' => binary(),
    title => binary(),
    description => binary(),
    deprecated => boolean(),
    examples => [json:encode_value()],
    type => binary() | [binary()],
    format => binary(),
    minLength => non_neg_integer(),
    maxLength => non_neg_integer(),
    pattern => binary(),
    minimum => integer(),
    maximum => integer(),
    enum => [null | binary() | integer() | boolean() | []],
    items => json_schema_object(),
    minItems => pos_integer(),
    anyOf => [json_schema_object()],
    oneOf => [json_schema_object()],
    '$ref' => binary(),
    discriminator => discriminator_object(),
    properties => #{binary() => json_schema_object()},
    required => [binary()],
    additionalProperties => boolean() | json_schema_object(),
    propertyNames => json_schema_object()
}.

-export_type([
    json_schema/0,
    json_schema_object/0,
    component_ref/0,
    discriminator_ref_fun/0,
    union_name_fun/0,
    openapi_opts/0
]).

%% API

-doc """
Generates a pure JSON Schema 2020-12 object for `Type` using `Config`.
Discriminated unions emit `oneOf` with inlined members (never `$ref` or `discriminator`).
""".
-spec to_schema(spectra:type_info(), spectra:sp_type(), spectra:sp_config()) ->
    json_schema_object().
to_schema(TypeInfo, Type, Config) ->
    to_schema_for_sp_type(TypeInfo, Type, Config, #{}).

-doc """
Generates an OpenAPI 3.1 schema object for `Type` using `Config` and `Opts`.
Discriminated unions emit `oneOf` with `$ref` members and a `discriminator` object.
""".
-spec to_openapi_schema(
    spectra:type_info(), spectra:sp_type(), spectra:sp_config(), openapi_opts()
) ->
    json_schema_object().
to_openapi_schema(TypeInfo, Type, Config, Opts) ->
    to_schema_for_sp_type(TypeInfo, Type, Config, Opts#{top_level => true}).

-spec nested_opts(schema_opts()) -> schema_opts().
nested_opts(#{top_level := true} = Opts) ->
    Opts#{top_level => false};
nested_opts(Opts) ->
    Opts.

%% Every descent into a type — map field values, record fields, union branches,
%% list elements — and every resolution of a reference must go through here, so
%% that a type's `-spectra()` doc annotation travels with it wherever it is
%% inlined. Calling do_to_schema/4 directly silently drops the annotation.
%% Docs merge along the resolution chain: on conflicting keys the annotation
%% written nearest the use site wins.
%%
%% A doc only reaches a type node through spectra_abstract_code, which attaches
%% it to the top node of a stored named type or record, so today only the two
%% reference-resolution sites below observably change the output. The descent
%% sites hold the invariant for callers that build an sp_type() tree by hand
%% with a doc on a structural child, as the Elixir wrappers do.
-spec to_schema_for_sp_type(
    spectra:type_info(), spectra:sp_type(), spectra:sp_config(), schema_opts()
) ->
    json_schema_object().
to_schema_for_sp_type(TypeInfo, Type, Config, Opts) ->
    Schema = do_to_schema(TypeInfo, Type, Config, Opts),
    SkipExamples = maps:get(skip_examples, Opts, false),
    merge_type_doc_into_schema(TypeInfo, Type, Schema, Config, SkipExamples).

-spec do_to_schema(
    TypeInfo :: spectra:type_info(),
    Type :: spectra:sp_type(),
    Config :: spectra:sp_config(),
    Opts :: schema_opts()
) ->
    json_schema_object().
do_to_schema(
    TypeInfo,
    #sp_user_type_ref{type_name = N, variables = Args, arity = Arity, meta = RefMeta} = UserTypeRef,
    Config,
    Opts
) ->
    TypeRef = {type, N, Arity},
    Module = spectra_type_info:get_module(TypeInfo),
    case
        spectra_codec:try_codec_schema(json_schema, TypeInfo, Module, TypeRef, UserTypeRef, Config)
    of
        continue ->
            Type = spectra_type_info:get_type(TypeInfo, N, Arity),
            case should_emit_disc_ref(Args, Arity, RefMeta, Type, Opts) of
                {true, RefFun} ->
                    #{'$ref' => RefFun({ref, Module, TypeRef})};
                false ->
                    TypeWithoutVars0 = spectra_type:propagate_params(
                        UserTypeRef, spectra_util:apply_args(TypeInfo, Type, Args)
                    ),
                    TypeWithoutVars = spectra_abstract_code:apply_ref_meta(
                        TypeWithoutVars0, RefMeta
                    ),
                    to_schema_for_sp_type(TypeInfo, TypeWithoutVars, Config, Opts)
            end;
        Schema ->
            Schema
    end;
do_to_schema(
    TypeInfo,
    #sp_remote_type{mfargs = {Mod, TypeName, Args}, arity = Arity, meta = RefMeta} = RemoteRef,
    Config,
    Opts
) ->
    TypeRef = {type, TypeName, Arity},
    case spectra_codec:try_codec_schema(json_schema, TypeInfo, Mod, TypeRef, RemoteRef, Config) of
        continue ->
            RemoteTypeInfo = spectra_module_types:get(Mod, Config),
            RemoteType = spectra_type_info:get_type(RemoteTypeInfo, TypeName, Arity),
            case should_emit_disc_ref(Args, Arity, RefMeta, RemoteType, Opts) of
                {true, RefFun} ->
                    #{'$ref' => RefFun({ref, Mod, TypeRef})};
                false ->
                    TypeResolved0 = spectra_type:propagate_params(
                        RemoteRef, spectra_util:apply_args(RemoteTypeInfo, RemoteType, Args)
                    ),
                    TypeResolved = spectra_abstract_code:apply_ref_meta(
                        TypeResolved0, RefMeta
                    ),
                    to_schema_for_sp_type(RemoteTypeInfo, TypeResolved, Config, Opts)
            end;
        Schema ->
            Schema
    end;
do_to_schema(
    TypeInfo,
    #sp_rec_ref{record_name = N, field_types = FieldTypes} = RecordRef,
    Config,
    Opts
) ->
    TypeRef = {record, N},
    Module = spectra_type_info:get_module(TypeInfo),
    case
        spectra_codec:try_codec_schema(json_schema, TypeInfo, Module, TypeRef, RecordRef, Config)
    of
        continue ->
            #sp_rec{fields = Fields} = RecordType0 = spectra_type_info:get_record(TypeInfo, N),
            RecordType1 = RecordType0#sp_rec{
                fields = spectra_util:record_replace_vars(Fields, FieldTypes)
            },
            #sp_rec{} =
                RecordType = spectra_abstract_code:apply_ref_meta(
                    RecordType1, RecordRef#sp_rec_ref.meta
                ),
            Schema = record_to_schema_internal(TypeInfo, RecordType, Config, nested_opts(Opts)),
            SkipExamples = maps:get(skip_examples, Opts, false),
            merge_base_record_doc_into_schema(
                TypeInfo, RecordType, FieldTypes, Schema, Config, SkipExamples
            );
        Schema ->
            Schema
    end;
%% Simple types
do_to_schema(_TypeInfo, #sp_simple_type{type = integer}, _Config, _Opts) ->
    #{type => <<"integer">>};
do_to_schema(_TypeInfo, #sp_simple_type{type = string} = Type, _Config, _Opts) ->
    apply_string_constraints(#{type => <<"string">>}, Type);
do_to_schema(_TypeInfo, #sp_simple_type{type = iodata}, _Config, _Opts) ->
    #{type => <<"string">>};
do_to_schema(_TypeInfo, #sp_simple_type{type = iolist}, _Config, _Opts) ->
    #{type => <<"string">>};
do_to_schema(_TypeInfo, #sp_simple_type{type = boolean}, _Config, _Opts) ->
    #{type => <<"boolean">>};
do_to_schema(_TypeInfo, #sp_simple_type{type = number}, _Config, _Opts) ->
    #{type => <<"number">>};
do_to_schema(_TypeInfo, #sp_simple_type{type = float}, _Config, _Opts) ->
    #{type => <<"number">>, format => <<"float">>};
do_to_schema(_TypeInfo, #sp_simple_type{type = atom}, _Config, _Opts) ->
    #{type => <<"string">>};
do_to_schema(_TypeInfo, #sp_simple_type{type = binary} = Type, _Config, _Opts) ->
    apply_string_constraints(#{type => <<"string">>}, Type);
do_to_schema(_TypeInfo, #sp_simple_type{type = nonempty_binary} = Type, _Config, _Opts) ->
    apply_string_constraints(#{type => <<"string">>, minLength => 1}, Type);
do_to_schema(_TypeInfo, #sp_simple_type{type = nonempty_string} = Type, _Config, _Opts) ->
    apply_string_constraints(#{type => <<"string">>, minLength => 1}, Type);
do_to_schema(_TypeInfo, #sp_simple_type{type = pos_integer}, _Config, _Opts) ->
    #{type => <<"integer">>, minimum => 1};
do_to_schema(_TypeInfo, #sp_simple_type{type = non_neg_integer}, _Config, _Opts) ->
    #{type => <<"integer">>, minimum => 0};
do_to_schema(_TypeInfo, #sp_simple_type{type = neg_integer}, _Config, _Opts) ->
    #{type => <<"integer">>, maximum => -1};
do_to_schema(_TypeInfo, #sp_simple_type{type = term}, _Config, _Opts) ->
    % any type
    #{};
do_to_schema(_TypeInfo, #sp_simple_type{type = map}, _Config, _Opts) ->
    % generic map type - allows any keys and values
    #{type => <<"object">>};
%% Range types
do_to_schema(
    _TypeInfo,
    #sp_range{
        type = integer,
        lower_bound = Min,
        upper_bound = Max
    },
    _Config,
    _Opts
) ->
    #{
        type => <<"integer">>,
        minimum => Min,
        maximum => Max
    };
%% Literal types
do_to_schema(_TypeInfo, #sp_literal{value = Value}, _Config, _Opts) when
    Value =:= undefined orelse Value =:= nil
->
    #{type => <<"null">>};
do_to_schema(_TypeInfo, #sp_literal{value = Value, binary_value = BinaryValue}, _Config, _Opts) when
    is_atom(Value)
->
    #{enum => [BinaryValue]};
do_to_schema(_TypeInfo, #sp_literal{value = Value}, _Config, _Opts) when
    is_integer(Value)
->
    #{enum => [Value]};
do_to_schema(_TypeInfo, #sp_literal{value = []}, _Config, _Opts) ->
    #{enum => [[]]};
do_to_schema(_TypeInfo, #sp_literal{} = Type, _Config, _Opts) ->
    erlang:error({type_not_supported, Type});
%% List types
do_to_schema(TypeInfo, #sp_list{type = ItemType}, Config, Opts) ->
    ItemSchema = list_item_schema(TypeInfo, ItemType, Config, nested_opts(Opts)),
    #{type => <<"array">>, items => ItemSchema};
do_to_schema(TypeInfo, #sp_nonempty_list{type = ItemType}, Config, Opts) ->
    ItemSchema = list_item_schema(TypeInfo, ItemType, Config, nested_opts(Opts)),
    #{
        type => <<"array">>,
        items => ItemSchema,
        minItems => 1
    };
%% Union types
do_to_schema(TypeInfo, #sp_union{meta = #{discriminator := _}} = Union, Config, Opts) ->
    discriminated_union_schema(TypeInfo, Union, Config, Opts);
do_to_schema(TypeInfo, #sp_union{types = Types}, Config, Opts) ->
    NestedOpts = nested_opts(Opts),
    case
        lists:partition(
            fun(T) -> is_missing_type(TypeInfo, T, Config) end,
            Types
        )
    of
        {[], NonMissingTypes} ->
            union_schema(TypeInfo, NonMissingTypes, Config, NestedOpts);
        {[_ | _], []} ->
            #{type => <<"null">>};
        {[_ | _], [SingleType]} ->
            Schema = to_schema_for_sp_type(TypeInfo, SingleType, Config, NestedOpts),
            case
                contains_ref(Schema) andalso
                    ref_already_allows_null(TypeInfo, SingleType, Config, NestedOpts)
            of
                true -> Schema;
                false -> missing_value_schema(Schema, Config)
            end;
        {[_ | _], OtherTypes} ->
            Schema = union_schema(TypeInfo, OtherTypes, Config, NestedOpts),
            case
                contains_ref(Schema) andalso
                    lists:any(
                        fun(T) -> ref_already_allows_null(TypeInfo, T, Config, NestedOpts) end,
                        OtherTypes
                    )
            of
                true -> Schema;
                false -> missing_value_schema(Schema, Config)
            end
    end;
%% Map types
do_to_schema(TypeInfo, #sp_map{fields = Fields}, Config, Opts) ->
    map_fields_to_schema(TypeInfo, Fields, Config, nested_opts(Opts));
%% Record types
do_to_schema(TypeInfo, #sp_rec{} = RecordInfo, Config, Opts) ->
    record_to_schema_internal(TypeInfo, RecordInfo, Config, nested_opts(Opts));
%% Unsupported types
do_to_schema(_TypeInfo, #sp_simple_type{type = NotSupported} = Type, _Config, _Opts) when
    NotSupported =:= pid orelse
        NotSupported =:= port orelse
        NotSupported =:= reference orelse
        NotSupported =:= bitstring orelse
        NotSupported =:= nonempty_bitstring orelse
        NotSupported =:= none
->
    erlang:error({type_not_supported, Type});
do_to_schema(_TypeInfo, #sp_tuple{} = Type, _Config, _Opts) ->
    erlang:error({type_not_supported, Type});
do_to_schema(_TypeInfo, #sp_function{} = Type, _Config, _Opts) ->
    erlang:error({type_not_supported, Type});
do_to_schema(_TypeInfo, #sp_maybe_improper_list{} = Type, _Config, _Opts) ->
    erlang:error({type_not_supported, Type});
do_to_schema(_TypeInfo, #sp_nonempty_improper_list{} = Type, _Config, _Opts) ->
    erlang:error({type_not_supported, Type}).

%% Helper functions

-spec should_emit_disc_ref(
    [spectra:sp_type()], arity(), spectra:sp_type_meta(), spectra:sp_type(), schema_opts()
) -> {true, discriminator_ref_fun()} | false.
should_emit_disc_ref(
    [],
    0,
    RefMeta,
    #sp_union{meta = #{discriminator := _}},
    #{discriminator_ref := RefFun, top_level := false}
) when
    not is_map_key(only, RefMeta), not is_map_key(field_aliases, RefMeta)
->
    {true, RefFun};
should_emit_disc_ref(_Args, _Arity, _RefMeta, _Type, _Opts) ->
    false.

-doc """
Injects a required single-literal discriminator property into a member schema
(and into any map entries of its `examples` list).
""".
-spec inject_discriminator_property(json_schema_object(), binary(), binary()) ->
    json_schema_object().
inject_discriminator_property(Schema, PropName, TagBin) ->
    Props0 = maps:get(properties, Schema, #{}),
    Props = Props0#{PropName => #{enum => [TagBin]}},
    Req0 = maps:get(required, Schema, []),
    Req =
        case lists:member(PropName, Req0) of
            true -> Req0;
            false -> [PropName | Req0]
        end,
    Base0 = Schema#{properties => Props, required => Req},
    Base =
        case Base0 of
            #{propertyNames := #{anyOf := SubSchemas}} ->
                Base0#{propertyNames => any_of_schemas([#{enum => [PropName]} | SubSchemas])};
            #{propertyNames := ExistingPN} ->
                Base0#{propertyNames => any_of_schemas([#{enum => [PropName]}, ExistingPN])};
            #{} ->
                Base0
        end,
    case Base of
        #{examples := Examples} when is_list(Examples) ->
            UpdatedExamples = [
                case Ex of
                    M when is_map(M) -> M#{PropName => TagBin};
                    Other -> Other
                end
             || Ex <- Examples
            ],
            Base#{examples => UpdatedExamples};
        #{} ->
            Base
    end.

-spec discriminated_union_schema(
    spectra:type_info(), #sp_union{}, spectra:sp_config(), schema_opts()
) ->
    json_schema_object().
discriminated_union_schema(
    TypeInfo, Union, Config, #{discriminator_ref := RefFun, union_name_fun := UnionNameFun}
) ->
    case spectra_discriminator:resolve_openapi(TypeInfo, Union, Config) of
        {ok, #{
            mode := Mode,
            property := PropName,
            missing_types := MissingTypes,
            members := Members
        }} ->
            RefsWithTags =
                case Mode of
                    field ->
                        [
                            {TagBin, RefFun({ref, Mod, MemberRef})}
                         || {TagBin, Mod, MemberRef} <- Members
                        ];
                    injected ->
                        UnionName = union_component_name(TypeInfo, Union, PropName, UnionNameFun),
                        WithMemberNames = [
                            {TagBin, Mod, MemberRef, UnionNameFun(Mod, MemberRef)}
                         || {TagBin, Mod, MemberRef} <- Members
                        ],
                        NameCounts = lists:foldl(
                            fun({_, _, _, MName}, Acc) ->
                                Acc#{MName => maps:get(MName, Acc, 0) + 1}
                            end,
                            #{},
                            WithMemberNames
                        ),
                        [
                            begin
                                SchemaName =
                                    case maps:get(MName, NameCounts) of
                                        1 ->
                                            <<UnionName/binary, MName/binary>>;
                                        _ ->
                                            TagSuffix = pascal_case_identifier(TagBin),
                                            <<UnionName/binary, MName/binary, TagSuffix/binary>>
                                    end,
                                {TagBin,
                                    RefFun({tagged, SchemaName, PropName, TagBin, Mod, MemberRef})}
                            end
                         || {TagBin, Mod, MemberRef, MName} <- WithMemberNames
                        ]
                end,
            BaseSchema = #{
                oneOf => [#{'$ref' => RefPath} || {_, RefPath} <- RefsWithTags],
                discriminator => #{
                    propertyName => PropName,
                    mapping => maps:from_list(RefsWithTags)
                }
            },
            maybe_missing_value_schema(MissingTypes, BaseSchema, Config);
        {error, Reason} ->
            erlang:error({invalid_discriminator, Reason})
    end;
discriminated_union_schema(TypeInfo, Union, Config, Opts) ->
    case spectra_discriminator:resolve(TypeInfo, Union, Config) of
        {ok, #{mode := field, missing_types := MissingTypes, non_missing_members := Members}} ->
            NestedOpts = nested_opts(Opts),
            MemberSchemas = [
                to_schema_for_sp_type(TypeInfo, M, Config, NestedOpts)
             || M <- Members
            ],
            BaseSchema = #{oneOf => MemberSchemas},
            maybe_missing_value_schema(MissingTypes, BaseSchema, Config);
        {ok, #{
            mode := injected,
            property := PropName,
            missing_types := MissingTypes,
            tagged_members := TaggedMembers
        }} ->
            NestedOpts = nested_opts(Opts),
            MemberSchemas = [
                inject_discriminator_property(
                    to_schema_for_sp_type(TypeInfo, M, Config, NestedOpts), PropName, TagBin
                )
             || {TagBin, M} <- TaggedMembers
            ],
            BaseSchema = #{oneOf => MemberSchemas},
            maybe_missing_value_schema(MissingTypes, BaseSchema, Config);
        {error, Reason} ->
            erlang:error({invalid_discriminator, Reason})
    end.

-spec union_component_name(spectra:type_info(), #sp_union{}, binary(), union_name_fun()) ->
    binary().
union_component_name(TypeInfo, #sp_union{meta = Meta}, PropName, UnionNameFun) ->
    case Meta of
        #{name := UnionRef} ->
            UnionNameFun(spectra_type_info:get_module(TypeInfo), UnionRef);
        #{} ->
            case pascal_case_identifier(PropName) of
                <<>> -> <<"Union">>;
                Name -> Name
            end
    end.

-spec pascal_case_identifier(binary()) -> binary().
pascal_case_identifier(Bin) ->
    iolist_to_binary(pascal_case_chars(binary_to_list(Bin), true, [])).

-spec pascal_case_chars([byte()], boolean(), [byte()]) -> [byte()].
pascal_case_chars([], _CapNext, Acc) ->
    lists:reverse(Acc);
pascal_case_chars([C | Rest], CapNext, Acc) when C >= $a, C =< $z ->
    Out =
        case CapNext of
            true -> C - 32;
            false -> C
        end,
    pascal_case_chars(Rest, false, [Out | Acc]);
pascal_case_chars([C | Rest], _CapNext, Acc) when
    (C >= $A andalso C =< $Z) orelse (C >= $0 andalso C =< $9)
->
    pascal_case_chars(Rest, false, [C | Acc]);
pascal_case_chars([_ | Rest], _CapNext, Acc) ->
    pascal_case_chars(Rest, true, Acc).

-spec maybe_missing_value_schema(
    [spectra:sp_type()], json_schema_object(), spectra:sp_config()
) -> json_schema_object().
maybe_missing_value_schema([], BaseSchema, _Config) ->
    BaseSchema;
maybe_missing_value_schema([_ | _], BaseSchema, Config) ->
    missing_value_schema(BaseSchema, Config).

%% ref_already_allows_null/4 calls codecs, so it is only used on schemas with a $ref.
-spec contains_ref(json_schema_object()) -> boolean().
contains_ref(#{'$ref' := _}) -> true;
contains_ref(#{anyOf := Schemas}) -> lists:any(fun contains_ref/1, Schemas);
contains_ref(_Schema) -> false.

-spec ref_already_allows_null(
    spectra:type_info(), spectra:sp_type(), spectra:sp_config(), schema_opts()
) -> boolean().
ref_already_allows_null(_TypeInfo, _Type, #sp_config{missing_value_as_null = false}, _Opts) ->
    false;
ref_already_allows_null(_TypeInfo, _Type, #sp_config{nil_fields = omit}, _Opts) ->
    false;
ref_already_allows_null(TypeInfo, Type, Config, #{discriminator_ref := _}) ->
    ref_targets_nullable_disc_union(TypeInfo, Type, Config, #{});
ref_already_allows_null(_TypeInfo, _Type, _Config, _Opts) ->
    false.

-spec ref_targets_nullable_disc_union(
    spectra:type_info(), spectra:sp_type(), spectra:sp_config(), map()
) -> boolean().
ref_targets_nullable_disc_union(
    TypeInfo,
    #sp_user_type_ref{type_name = Name, variables = Args, arity = Arity, meta = RefMeta} = Ref,
    Config,
    Visited
) ->
    Mod = spectra_type_info:get_module(TypeInfo),
    TypeRef = {type, Name, Arity},
    Key = {Mod, TypeRef, Args},
    case
        maps:is_key(Key, Visited) orelse
            spectra_codec:try_codec_schema(json_schema, TypeInfo, Mod, TypeRef, Ref, Config) =/=
                continue
    of
        true ->
            false;
        false ->
            Target = spectra_type_info:get_type(TypeInfo, Name, Arity),
            Resolved = spectra_abstract_code:apply_ref_meta(
                spectra_type:propagate_params(
                    Ref, spectra_util:apply_args(TypeInfo, Target, Args)
                ),
                RefMeta
            ),
            AllowDirect =
                Args =:= [] andalso Arity =:= 0 andalso not is_map_key(only, RefMeta) andalso
                    not is_map_key(field_aliases, RefMeta),
            disc_union_allows_null(
                TypeInfo, Resolved, AllowDirect, Config, Visited#{Key => true}
            )
    end;
ref_targets_nullable_disc_union(
    TypeInfo,
    #sp_remote_type{mfargs = {Mod, Name, Args}, arity = Arity, meta = RefMeta} = Ref,
    Config,
    Visited
) ->
    TypeRef = {type, Name, Arity},
    Key = {Mod, TypeRef, Args},
    case
        maps:is_key(Key, Visited) orelse
            spectra_codec:try_codec_schema(json_schema, TypeInfo, Mod, TypeRef, Ref, Config) =/=
                continue
    of
        true ->
            false;
        false ->
            RemoteTI = spectra_module_types:get(Mod, Config),
            Target = spectra_type_info:get_type(RemoteTI, Name, Arity),
            Resolved = spectra_abstract_code:apply_ref_meta(
                spectra_type:propagate_params(
                    Ref, spectra_util:apply_args(RemoteTI, Target, Args)
                ),
                RefMeta
            ),
            AllowDirect =
                Args =:= [] andalso Arity =:= 0 andalso not is_map_key(only, RefMeta) andalso
                    not is_map_key(field_aliases, RefMeta),
            disc_union_allows_null(
                RemoteTI, Resolved, AllowDirect, Config, Visited#{Key => true}
            )
    end;
ref_targets_nullable_disc_union(
    TypeInfo,
    #sp_union{types = Types},
    Config,
    Visited
) ->
    lists:any(
        fun(T) -> ref_targets_nullable_disc_union(TypeInfo, T, Config, Visited) end,
        Types
    );
ref_targets_nullable_disc_union(_TypeInfo, _Type, _Config, _Visited) ->
    false.

-spec disc_union_allows_null(
    spectra:type_info(), spectra:sp_type(), boolean(), spectra:sp_config(), map()
) -> boolean().
disc_union_allows_null(
    TypeInfo, #sp_union{types = Types, meta = #{discriminator := _}}, true, Config, _Visited
) ->
    lists:any(fun(T) -> is_missing_type(TypeInfo, T, Config) end, Types);
disc_union_allows_null(TypeInfo, Other, _AllowDirect, Config, Visited) ->
    ref_targets_nullable_disc_union(TypeInfo, Other, Config, Visited).

-spec is_missing_type(spectra:type_info(), spectra:sp_type(), spectra:sp_config()) -> boolean().
is_missing_type(TypeInfo, Type, Config) ->
    is_missing_type(TypeInfo, Type, Config, #{}).

-spec is_missing_type(
    spectra:type_info(), spectra:sp_type(), spectra:sp_config(), map()
) -> boolean().
is_missing_type(_TypeInfo, #sp_literal{value = Value}, _Config, _Visited) when
    Value =:= undefined orelse Value =:= nil
->
    true;
is_missing_type(
    TypeInfo,
    #sp_user_type_ref{type_name = Name, variables = Args, arity = Arity} = Ref,
    Config,
    Visited
) ->
    Module = spectra_type_info:get_module(TypeInfo),
    TypeRef = {type, Name, Arity},
    case spectra_codec:try_codec_schema(json_schema, TypeInfo, Module, TypeRef, Ref, Config) of
        continue ->
            Key = {Module, TypeRef, Args},
            case maps:is_key(Key, Visited) of
                true ->
                    false;
                false ->
                    Type = spectra_type_info:get_type(TypeInfo, Name, Arity),
                    TypeWithoutVars = spectra_util:apply_args(TypeInfo, Type, Args),
                    is_missing_type(TypeInfo, TypeWithoutVars, Config, Visited#{Key => true})
            end;
        _Schema ->
            false
    end;
is_missing_type(
    TypeInfo,
    #sp_remote_type{mfargs = {Mod, Name, Args}, arity = Arity} = Ref,
    Config,
    Visited
) ->
    TypeRef = {type, Name, Arity},
    case spectra_codec:try_codec_schema(json_schema, TypeInfo, Mod, TypeRef, Ref, Config) of
        continue ->
            Key = {Mod, TypeRef, Args},
            case maps:is_key(Key, Visited) of
                true ->
                    false;
                false ->
                    RemoteTypeInfo = spectra_module_types:get(Mod, Config),
                    RemoteType = spectra_type_info:get_type(RemoteTypeInfo, Name, Arity),
                    TypeResolved = spectra_util:apply_args(RemoteTypeInfo, RemoteType, Args),
                    is_missing_type(RemoteTypeInfo, TypeResolved, Config, Visited#{Key => true})
            end;
        _Schema ->
            false
    end;
is_missing_type(TypeInfo, #sp_union{types = [_ | _] = SubTypes}, Config, Visited) ->
    lists:all(fun(T) -> is_missing_type(TypeInfo, T, Config, Visited) end, SubTypes);
is_missing_type(_TypeInfo, _Type, _Config, _Visited) ->
    false.

-spec union_schema(
    spectra:type_info(), [spectra:sp_type()], spectra:sp_config(), schema_opts()
) ->
    json_schema_object().
union_schema(TypeInfo, Types, Config, Opts) ->
    case try_generate_enum_schema(Types, TypeInfo, Config) of
        not_all_literals ->
            generate_anyof_schema(TypeInfo, Types, Config, Opts);
        EnumSchema ->
            EnumSchema
    end.

%% A union with the missing value is encoded as null when it is not a field,
%% for example as a whole body. With `nil_fields = omit`, and for an OpenAPI
%% parameter or header, the schema stays as it was before null was allowed.
-spec missing_value_schema(json_schema_object(), spectra:sp_config()) -> json_schema_object().
missing_value_schema(Schema, #sp_config{missing_value_as_null = false}) ->
    Schema;
missing_value_schema(Schema, #sp_config{nil_fields = omit}) ->
    Schema;
missing_value_schema(Schema, #sp_config{nil_fields = NilFields}) when
    NilFields =:= null; NilFields =:= omit_or_null
->
    allow_null(Schema).

%% A list item that holds the missing value is encoded as null, since a list
%% has no key to leave out.
-spec list_item_schema(
    spectra:type_info(), spectra:sp_type(), spectra:sp_config(), schema_opts()
) ->
    json_schema_object().
list_item_schema(TypeInfo, ItemType, Config, Opts) ->
    ItemSchema = to_schema_for_sp_type(TypeInfo, ItemType, Config, Opts),
    case
        spectra_type:can_be_missing(TypeInfo, ItemType, Config) =/= false andalso
            not (contains_ref(ItemSchema) andalso
                ref_already_allows_null(TypeInfo, ItemType, Config, Opts))
    of
        true -> allow_null(ItemSchema);
        false -> ItemSchema
    end.

%% Check if a type can be used as a JSON object key (must be string-like)
-spec can_be_json_key(spectra:type_info(), spectra:sp_type(), spectra:sp_config()) -> boolean().
can_be_json_key(_TypeInfo, #sp_simple_type{type = Type}, _Config) when
    Type =:= string orelse
        Type =:= binary orelse
        Type =:= nonempty_string orelse
        Type =:= nonempty_binary orelse
        Type =:= atom
->
    true;
can_be_json_key(_TypeInfo, #sp_literal{value = Value}, _Config) when is_atom(Value) ->
    true;
can_be_json_key(TypeInfo, #sp_union{types = Types}, Config) ->
    lists:all(fun(T) -> can_be_json_key(TypeInfo, T, Config) end, Types);
can_be_json_key(
    TypeInfo,
    #sp_user_type_ref{type_name = TypeName, variables = TypeArgs, arity = TypeArity} = UserTypeRef,
    Config
) ->
    TypeRef = {type, TypeName, TypeArity},
    Module = spectra_type_info:get_module(TypeInfo),
    case
        codec_key_schema_class(
            spectra_codec:try_codec_schema(
                json_schema, TypeInfo, Module, TypeRef, UserTypeRef, Config
            )
        )
    of
        string ->
            true;
        non_string ->
            false;
        unknown ->
            Type = spectra_type_info:get_type(TypeInfo, TypeName, TypeArity),
            TypeResolved = spectra_type:propagate_params(
                UserTypeRef, spectra_util:apply_args(TypeInfo, Type, TypeArgs)
            ),
            can_be_json_key(TypeInfo, TypeResolved, Config)
    end;
can_be_json_key(
    TypeInfo,
    #sp_remote_type{mfargs = {Module, TypeName, Args}, arity = TypeArity} = RemoteRef,
    Config
) ->
    TypeRef = {type, TypeName, TypeArity},
    case
        codec_key_schema_class(
            spectra_codec:try_codec_schema(
                json_schema, TypeInfo, Module, TypeRef, RemoteRef, Config
            )
        )
    of
        string ->
            true;
        non_string ->
            false;
        unknown ->
            RemoteTypeInfo = spectra_module_types:get(Module, Config),
            Type = spectra_type_info:get_type(RemoteTypeInfo, TypeName, TypeArity),
            TypeResolved = spectra_type:propagate_params(
                RemoteRef, spectra_util:apply_args(RemoteTypeInfo, Type, Args)
            ),
            can_be_json_key(RemoteTypeInfo, TypeResolved, Config)
    end;
can_be_json_key(TypeInfo, #sp_rec_ref{record_name = RecordName} = RecordRef, Config) ->
    TypeRef = {record, RecordName},
    Module = spectra_type_info:get_module(TypeInfo),
    codec_key_schema_class(
        spectra_codec:try_codec_schema(json_schema, TypeInfo, Module, TypeRef, RecordRef, Config)
    ) =:= string;
can_be_json_key(_TypeInfo, _Type, _Config) ->
    false.

-spec codec_key_schema_class(dynamic() | continue) -> string | non_string | unknown.
codec_key_schema_class(continue) ->
    unknown;
codec_key_schema_class(Schema) when is_map(Schema) ->
    classify_key_schema(Schema).

-spec classify_key_schema(map()) -> string | non_string | unknown.
classify_key_schema(#{type := Type}) when
    Type =/= <<"string">> andalso Type =/= [<<"string">>]
->
    non_string;
classify_key_schema(#{const := Value}) ->
    case is_binary(Value) of
        true -> string;
        false -> non_string
    end;
classify_key_schema(#{enum := Values}) when is_list(Values) ->
    case Values =/= [] andalso lists:all(fun is_binary/1, Values) of
        true -> string;
        false -> non_string
    end;
classify_key_schema(#{type := _}) ->
    string;
classify_key_schema(#{anyOf := Schemas}) when is_list(Schemas) ->
    classify_key_schema_branches(Schemas);
classify_key_schema(#{oneOf := Schemas}) when is_list(Schemas) ->
    classify_key_schema_branches(Schemas);
classify_key_schema(_) ->
    unknown.

-spec classify_key_schema_branches([map()]) -> string | non_string | unknown.
classify_key_schema_branches([]) ->
    non_string;
classify_key_schema_branches(Schemas) ->
    Classes = lists:map(fun classify_key_schema/1, Schemas),
    case lists:all(fun(C) -> C =:= string end, Classes) of
        true ->
            string;
        false ->
            case lists:member(non_string, Classes) of
                true -> non_string;
                false -> unknown
            end
    end.

%% Add JSON Schema version to the schema
-spec add_schema_version(json_schema_object()) -> json_schema().
add_schema_version(Schema) ->
    Schema#{'$schema' => <<"https://json-schema.org/draft/2020-12/schema">>}.

-spec map_fields_to_schema(
    spectra:type_info(), [spectra:map_field()], spectra:sp_config(), schema_opts()
) ->
    json_schema_object().
map_fields_to_schema(TypeInfo, Fields, Config, Opts) ->
    {Properties, Required, KeySchemas, ValueSchemas} = process_map_fields(
        TypeInfo, Fields, #{}, [], [], [], Config, Opts
    ),
    lists:foldl(
        fun({Key, Value, SkipValue}, Acc) ->
            map_add_if_not_value(Acc, Key, Value, SkipValue)
        end,
        #{type => <<"object">>},
        [
            {properties, Properties, #{}},
            {required, Required, []},
            {additionalProperties, additional_properties(ValueSchemas, Config), undefined},
            {propertyNames, property_names(Properties, KeySchemas, Config), undefined}
        ]
    ).

-spec additional_properties([json_schema_object()], spectra:sp_config()) ->
    boolean() | json_schema_object() | undefined.
additional_properties([], #sp_config{unknown_fields = reject}) ->
    false;
additional_properties([], #sp_config{unknown_fields = ignore}) ->
    undefined;
additional_properties(ValueSchemas, _Config) ->
    case lists:member(#{}, ValueSchemas) of
        true -> true;
        false -> any_of_schemas(ValueSchemas)
    end.

%% propertyNames constrains every key, so in ignore mode it is only emitted
%% when the map has no literal fields. In reject mode, when every typed key
%% schema is constrained, emit anyOf admitting the literal field names and the
%% typed key schemas so the schema matches decode.
-spec property_names(
    #{binary() => json_schema_object()}, [json_schema_object()], spectra:sp_config()
) ->
    json_schema_object() | undefined.
property_names(Properties, [_ | _] = KeySchemas, _Config) when map_size(Properties) =:= 0 ->
    case lists:any(fun is_constrained_key_schema/1, KeySchemas) of
        true -> any_of_schemas(KeySchemas);
        false -> undefined
    end;
property_names(Properties, [_ | _] = KeySchemas, #sp_config{unknown_fields = reject}) ->
    case lists:all(fun is_constrained_key_schema/1, KeySchemas) of
        true ->
            LiteralNames = lists:sort(maps:keys(Properties)),
            any_of_schemas([#{enum => LiteralNames} | KeySchemas]);
        false ->
            undefined
    end;
property_names(_Properties, _KeySchemas, _Config) ->
    undefined.

-spec is_constrained_key_schema(json_schema_object()) -> boolean().
is_constrained_key_schema(Schema) ->
    maps:size(maps:with([enum, pattern, minLength, maxLength], Schema)) > 0.

-spec any_of_schemas([json_schema_object(), ...]) -> json_schema_object().
any_of_schemas(Schemas) ->
    case lists:uniq(Schemas) of
        [Schema] -> Schema;
        UniqueSchemas -> #{anyOf => UniqueSchemas}
    end.

-spec process_map_fields(
    spectra:type_info(),
    [spectra:map_field()],
    #{binary() => json_schema_object()},
    [binary()],
    [json_schema_object()],
    [json_schema_object()],
    spectra:sp_config(),
    schema_opts()
) ->
    {#{binary() => json_schema_object()}, [binary()], [json_schema_object()], [
        json_schema_object()
    ]}.
process_map_fields(_TypeInfo, [], Properties, Required, KeySchemas, ValueSchemas, _Config, _Opts) ->
    {Properties, Required, lists:reverse(KeySchemas), lists:reverse(ValueSchemas)};
process_map_fields(
    TypeInfo,
    [#literal_map_field{kind = Kind, binary_name = BinaryName, val_type = FieldType} | Rest],
    Properties,
    Required,
    KeySchemas,
    ValueSchemas,
    Config,
    Opts
) ->
    Missing = spectra_type:can_be_missing(TypeInfo, FieldType, Config),
    FieldSchema = field_schema(TypeInfo, FieldType, Missing, Config, Opts),
    NewProperties = Properties#{BinaryName => FieldSchema},
    %% Optional (`=>`) fields are never required: the encoder leaves an absent
    %% key out. Exact (`:=`) fields follow the same rule as record fields.
    NewRequired =
        case Kind =:= exact andalso is_field_required(Missing, Config) of
            true -> [BinaryName | Required];
            false -> Required
        end,
    process_map_fields(
        TypeInfo, Rest, NewProperties, NewRequired, KeySchemas, ValueSchemas, Config, Opts
    );
process_map_fields(
    TypeInfo,
    [#typed_map_field{key_type = KeyType, val_type = ValType} = Field | Rest],
    Properties,
    Required,
    KeySchemas,
    ValueSchemas,
    Config,
    Opts
) ->
    case can_be_json_key(TypeInfo, KeyType, Config) of
        false ->
            erlang:error({type_not_supported, Field});
        true ->
            KeySchema = do_to_schema(TypeInfo, KeyType, Config, #{}),
            Missing = spectra_type:can_be_missing(TypeInfo, ValType, Config),
            ValueSchema = field_schema(TypeInfo, ValType, Missing, Config, Opts),
            process_map_fields(
                TypeInfo,
                Rest,
                Properties,
                Required,
                [KeySchema | KeySchemas],
                [ValueSchema | ValueSchemas],
                Config,
                Opts
            )
    end.

-spec record_to_schema_internal(
    spectra:type_info(), #sp_rec{}, spectra:sp_config(), schema_opts()
) ->
    json_schema_object().
record_to_schema_internal(TypeInfo, #sp_rec{} = Record, Config, Opts) ->
    record_fields_to_schema(TypeInfo, Record, Config, Opts).

-spec record_fields_to_schema(
    spectra:type_info(), #sp_rec{}, spectra:sp_config(), schema_opts()
) ->
    json_schema_object().
record_fields_to_schema(TypeInfo, #sp_rec{fields = Fields, meta = Meta}, Config, Opts) ->
    FilteredFields =
        case Meta of
            #{only := Only} -> [F || #sp_rec_field{name = N} = F <- Fields, lists:member(N, Only)];
            _ -> Fields
        end,
    {Properties, Required} = process_record_fields(TypeInfo, FilteredFields, #{}, [], Config, Opts),
    Base = #{
        type => <<"object">>,
        properties => Properties,
        required => Required
    },
    map_add_if_not_value(Base, additionalProperties, additional_properties([], Config), undefined).

-spec process_record_fields(
    spectra:type_info(),
    [#sp_rec_field{}],
    map(),
    [binary()],
    spectra:sp_config(),
    schema_opts()
) ->
    {map(), [binary()]}.
process_record_fields(_TypeInfo, [], Properties, Required, _Config, _Opts) ->
    {Properties, lists:reverse(Required)};
process_record_fields(
    TypeInfo,
    [#sp_rec_field{binary_name = BinaryName, type = FieldType} | Rest],
    Properties,
    Required,
    Config,
    Opts
) ->
    Missing = spectra_type:can_be_missing(TypeInfo, FieldType, Config),
    FieldSchema = field_schema(TypeInfo, FieldType, Missing, Config, Opts),
    NewProperties = Properties#{BinaryName => FieldSchema},
    NewRequired =
        case is_field_required(Missing, Config) of
            true -> [BinaryName | Required];
            false -> Required
        end,
    process_record_fields(TypeInfo, Rest, NewProperties, NewRequired, Config, Opts).

%% A field whose type can be missing is required only with `nil_fields = null`,
%% where it is always written. Its schema allows null unless `nil_fields = omit`,
%% where the missing value is always left out.
-spec field_schema(
    spectra:type_info(),
    spectra:sp_type(),
    {true, spectra:missing_value()} | false,
    spectra:sp_config(),
    schema_opts()
) -> json_schema_object().
field_schema(TypeInfo, FieldType, {true, _}, #sp_config{nil_fields = NilFields} = Config, Opts) when
    NilFields =:= null; NilFields =:= omit_or_null
->
    Schema = to_schema_for_sp_type(TypeInfo, FieldType, Config, Opts),
    case contains_ref(Schema) andalso ref_already_allows_null(TypeInfo, FieldType, Config, Opts) of
        true -> Schema;
        false -> allow_null(Schema)
    end;
field_schema(TypeInfo, FieldType, _Missing, Config, Opts) ->
    to_schema_for_sp_type(TypeInfo, FieldType, Config, Opts).

-spec is_field_required({true, spectra:missing_value()} | false, spectra:sp_config()) ->
    boolean().
is_field_required(false, _Config) -> true;
is_field_required({true, _}, #sp_config{nil_fields = NilFields}) -> NilFields =:= null.

-spec allow_null(json_schema_object()) -> json_schema_object().
allow_null(Schema) ->
    case allows_null(Schema) of
        true -> Schema;
        false -> add_null(Schema)
    end.

-spec allows_null(json_schema_object()) -> boolean().
allows_null(#{type := Types}) when is_list(Types) ->
    lists:member(<<"null">>, Types);
allows_null(#{enum := Values}) ->
    lists:member(null, Values);
allows_null(#{anyOf := Schemas}) ->
    lists:any(fun allows_null/1, Schemas);
allows_null(#{type := <<"null">>}) ->
    true;
allows_null(_Schema) ->
    false.

-spec add_null(json_schema_object()) -> json_schema_object().
add_null(#{type := Type} = Schema) when is_binary(Type), not is_map_key(enum, Schema) ->
    Schema#{type => [Type, <<"null">>]};
add_null(#{anyOf := Schemas} = Schema) when map_size(Schema) =:= 1 ->
    #{anyOf => Schemas ++ [#{type => <<"null">>}]};
add_null(Schema) ->
    #{anyOf => [Schema, #{type => <<"null">>}]}.

generate_anyof_schema(TypeInfo, Types, Config, Opts) ->
    any_of_schemas(
        lists:map(fun(T) -> to_schema_for_sp_type(TypeInfo, T, Config, Opts) end, Types)
    ).

try_generate_enum_schema(Types, TypeInfo, Config) ->
    case
        spectra_util:map_until_error(
            fun(T) -> expand_to_literals(T, TypeInfo, Config) end,
            Types
        )
    of
        {error, not_all_literals} ->
            not_all_literals;
        {ok, LiteralLists} ->
            ExpandedTypes = lists:append(LiteralLists),
            {MissingLits, NonMissingLits} = lists:partition(
                fun is_missing_literal/1, ExpandedTypes
            ),
            case {MissingLits, NonMissingLits} of
                {[_ | _], []} ->
                    #{type => <<"null">>};
                {[], _} ->
                    literals_to_enum_schema(NonMissingLits);
                {[_ | _], [_ | _]} ->
                    case literals_to_enum_schema(NonMissingLits) of
                        not_all_literals -> not_all_literals;
                        EnumSchema -> missing_value_schema(EnumSchema, Config)
                    end
            end
    end.

-spec is_missing_literal(spectra:sp_type()) -> boolean().
is_missing_literal(#sp_literal{value = Value}) when Value =:= undefined orelse Value =:= nil ->
    true;
is_missing_literal(_) ->
    false.

-spec literals_to_enum_schema([spectra:sp_type()]) -> json_schema_object() | not_all_literals.
literals_to_enum_schema(Literals) ->
    case spectra_util:map_until_error(fun extract_literal_value/1, Literals) of
        {error, not_all_literals} ->
            not_all_literals;
        {ok, EnumValues} ->
            UniqueEnumValues = lists:uniq(EnumValues),
            case infer_json_type(Literals) of
                undefined ->
                    #{enum => UniqueEnumValues};
                Type ->
                    #{type => Type, enum => UniqueEnumValues}
            end
    end.

%% Expand a type to a list of literal types, resolving references and unions
-spec expand_to_literals(
    spectra:sp_type(), spectra:type_info(), spectra:sp_config()
) ->
    {ok, [spectra:sp_type()]} | {error, not_all_literals}.
expand_to_literals(#sp_literal{} = Literal, _TypeInfo, _Config) ->
    {ok, [Literal]};
%% Resolve remote types
expand_to_literals(
    #sp_remote_type{mfargs = {Module, TypeName, Args}, arity = TypeArity} = RemoteRef,
    TypeInfo,
    Config
) ->
    TypeRef = {type, TypeName, TypeArity},
    case
        spectra_codec:try_codec_schema(json_schema, TypeInfo, Module, TypeRef, RemoteRef, Config)
    of
        continue ->
            RemoteTypeInfo = spectra_module_types:get(Module, Config),
            Type = spectra_type_info:get_type(RemoteTypeInfo, TypeName, TypeArity),
            TypeResolved = spectra_type:propagate_params(
                RemoteRef, spectra_util:apply_args(RemoteTypeInfo, Type, Args)
            ),
            expand_to_literals(TypeResolved, RemoteTypeInfo, Config);
        _Schema ->
            {error, not_all_literals}
    end;
%% Resolve user type references
expand_to_literals(
    #sp_user_type_ref{type_name = TypeName, variables = TypeArgs, arity = TypeArity} = UserTypeRef,
    TypeInfo,
    Config
) ->
    TypeRef = {type, TypeName, TypeArity},
    Module = spectra_type_info:get_module(TypeInfo),
    case
        spectra_codec:try_codec_schema(
            json_schema, TypeInfo, Module, TypeRef, UserTypeRef, Config
        )
    of
        continue ->
            Type = spectra_type_info:get_type(TypeInfo, TypeName, TypeArity),
            TypeResolved = spectra_type:propagate_params(
                UserTypeRef, spectra_util:apply_args(TypeInfo, Type, TypeArgs)
            ),
            expand_to_literals(TypeResolved, TypeInfo, Config);
        _Schema ->
            {error, not_all_literals}
    end;
%% Flatten unions - all members must expand to literals
expand_to_literals(#sp_union{types = UnionTypes}, TypeInfo, Config) ->
    case
        spectra_util:map_until_error(
            fun(T) -> expand_to_literals(T, TypeInfo, Config) end,
            UnionTypes
        )
    of
        {ok, LiteralLists} ->
            {ok, lists:append(LiteralLists)};
        {error, not_all_literals} ->
            {error, not_all_literals}
    end;
%% Anything else cannot be expanded to literals
expand_to_literals(_Type, _TypeInfo, _Config) ->
    {error, not_all_literals}.

%% Helper to extract literal value from a type (non-recursive, only handles direct literals)
-spec extract_literal_value(spectra:sp_type()) -> {ok, term()} | {error, not_all_literals}.
extract_literal_value(#sp_literal{value = Value}) when Value =:= undefined orelse Value =:= nil ->
    {ok, null};
extract_literal_value(#sp_literal{value = Value}) when Value =:= true orelse Value =:= false ->
    {ok, Value};
extract_literal_value(#sp_literal{value = Value, binary_value = BinaryValue}) when is_atom(Value) ->
    {ok, BinaryValue};
extract_literal_value(#sp_literal{value = Value}) when is_integer(Value) ->
    {ok, Value};
extract_literal_value(_Type) ->
    {error, not_all_literals}.

infer_json_type(Types) ->
    JsonTypes = lists:map(fun literal_to_json_type/1, Types),
    case lists:usort(JsonTypes) of
        [SingleType] -> SingleType;
        _ -> undefined
    end.

literal_to_json_type(#sp_literal{value = Value}) when Value =:= undefined orelse Value =:= nil ->
    <<"null">>;
literal_to_json_type(#sp_literal{value = Value}) when Value =:= true orelse Value =:= false ->
    <<"boolean">>;
literal_to_json_type(#sp_literal{value = Value}) when is_integer(Value) ->
    <<"integer">>;
literal_to_json_type(#sp_literal{value = Value}) when is_atom(Value) ->
    <<"string">>.

%% Helper function to conditionally add key-value pairs to a map
-spec map_add_if_not_value(Map, Key, Value, SkipValue) -> Map when
    Map :: map(),
    Key :: term(),
    Value :: term(),
    SkipValue :: term().
map_add_if_not_value(Map, _Key, Value, SkipValue) when Value =:= SkipValue ->
    Map;
map_add_if_not_value(Map, Key, Value, _SkipValue) ->
    Map#{Key => Value}.

%% Extract inline doc from type metadata if present
-spec get_inline_doc(spectra:sp_type()) -> {ok, spectra:type_doc()} | error.
get_inline_doc(Type) ->
    case spectra_type:get_meta(Type) of
        #{doc := Doc} -> {ok, Doc};
        #{} -> error
    end.

-spec merge_type_doc_into_schema(
    spectra:type_info(),
    spectra:sp_type(),
    json_schema_object(),
    spectra:sp_config(),
    boolean()
) ->
    json_schema_object().
merge_type_doc_into_schema(TypeInfo, Type, Schema, Config, SkipExamples) ->
    case get_inline_doc(Type) of
        {ok, Doc} ->
            maps:merge(
                Schema,
                normalize_doc_for_json_schema(TypeInfo, Type, Doc, strict, Config, SkipExamples)
            );
        error ->
            Schema
    end.

-spec merge_base_record_doc_into_schema(
    spectra:type_info(),
    #sp_rec{},
    [spectra:record_field_arg()],
    json_schema_object(),
    spectra:sp_config(),
    boolean()
) ->
    json_schema_object().
merge_base_record_doc_into_schema(TypeInfo, RecordType, [], Schema, Config, SkipExamples) ->
    merge_type_doc_into_schema(TypeInfo, RecordType, Schema, Config, SkipExamples);
merge_base_record_doc_into_schema(TypeInfo, RecordType, [_ | _], Schema, Config, SkipExamples) ->
    case get_inline_doc(RecordType) of
        {ok, Doc} ->
            maps:merge(
                Schema,
                normalize_doc_for_json_schema(
                    TypeInfo, RecordType, Doc, filter, Config, SkipExamples
                )
            );
        error ->
            Schema
    end.

-spec normalize_doc_for_json_schema(
    spectra:type_info(),
    spectra:sp_type(),
    spectra:type_doc(),
    strict | filter,
    spectra:sp_config(),
    boolean()
) -> json_schema_object().
normalize_doc_for_json_schema(TypeInfo, Type, Doc, ExampleMode, Config, SkipExamples) ->
    maps:fold(
        fun
            (title, Value, Acc) when is_binary(Value) ->
                Acc#{title => Value};
            (description, Value, Acc) when is_binary(Value) ->
                Acc#{description => Value};
            (deprecated, Value, Acc) when is_boolean(Value) ->
                Acc#{deprecated => Value};
            (examples, _ExampleTerms, Acc) when SkipExamples ->
                Acc;
            (examples, ExampleTerms, Acc) when is_list(ExampleTerms) ->
                add_converted_examples(TypeInfo, Type, ExampleTerms, ExampleMode, Acc, Config);
            (examples_function, _MFA, Acc) when SkipExamples ->
                Acc;
            (examples_function, {Module, Function, Args}, Acc) ->
                ExampleTerms = erlang:apply(Module, Function, Args),
                add_converted_examples(TypeInfo, Type, ExampleTerms, ExampleMode, Acc, Config)
        end,
        #{},
        Doc
    ).

-spec add_converted_examples(
    spectra:type_info(),
    spectra:sp_type(),
    [dynamic()],
    strict | filter,
    json_schema_object(),
    spectra:sp_config()
) -> json_schema_object().
add_converted_examples(TypeInfo, Type, ExampleTerms, strict, Acc, Config) ->
    Acc#{examples => convert_examples(TypeInfo, Type, ExampleTerms, Config)};
add_converted_examples(TypeInfo, Type, ExampleTerms, filter, Acc, Config) ->
    case filter_examples(TypeInfo, Type, ExampleTerms, Config) of
        [] -> Acc;
        Examples -> Acc#{examples => Examples}
    end.

-spec apply_string_constraints(json_schema_object(), spectra:sp_type()) ->
    json_schema_object().
apply_string_constraints(Base, Type) ->
    Params = spectra_type:parameters(Type),
    apply_string_params(Base, Params).

-spec apply_string_params(json_schema_object(), term()) -> json_schema_object().
apply_string_params(Base, undefined) ->
    Base;
apply_string_params(Base, Params) when is_map(Params) ->
    maps:fold(
        fun
            (min_length, V, Acc) when is_integer(V), V >= 0 ->
                Acc#{minLength => V};
            (max_length, V, Acc) when is_integer(V), V >= 0 ->
                Acc#{maxLength => V};
            (pattern, V, Acc) when is_binary(V) ->
                Acc#{pattern => V};
            (format, V, Acc) when is_binary(V) ->
                Acc#{format => V};
            (Key, Value, _Acc) ->
                erlang:error({invalid_string_constraint, Key, Value})
        end,
        Base,
        Params
    );
apply_string_params(_Base, Params) ->
    erlang:error({invalid_string_constraints, Params}).

-spec convert_examples(
    spectra:type_info(), spectra:sp_type(), [dynamic()], spectra:sp_config()
) -> [json:encode_value()].
convert_examples(TypeInfo, Type, ExampleTerms, Config) ->
    lists:map(
        fun(Term) ->
            case spectra_json:to_json(TypeInfo, Type, Term, Config) of
                {ok, JsonValue} ->
                    JsonValue;
                {error, Errs} ->
                    erlang:error({invalid_example, Type, Term, Errs})
            end
        end,
        ExampleTerms
    ).

-spec filter_examples(
    spectra:type_info(), spectra:sp_type(), [dynamic()], spectra:sp_config()
) -> [json:encode_value()].
filter_examples(TypeInfo, Type, ExampleTerms, Config) ->
    lists:filtermap(
        fun(Term) ->
            case spectra_json:to_json(TypeInfo, Type, Term, Config) of
                {ok, JsonValue} -> {true, JsonValue};
                {error, _Errs} -> false
            end
        end,
        ExampleTerms
    ).
