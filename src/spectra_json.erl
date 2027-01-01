-module(spectra_json).

-moduledoc """
JSON encode and decode traversal for `sp_type()` values.

`to_json/4` walks an Erlang term against an `sp_type()` and produces a
`json:encode_value()` (a map/list/scalar tree accepted by `json:encode/1`).
`from_json/4` does the inverse: it walks a decoded JSON value and produces
the corresponding Erlang term.

Neither function calls `json:encode/1` or `json:decode/1` — that is the
responsibility of the caller (typically `spectra.erl`).

Codec dispatch is handled mid-traversal at `#sp_user_type_ref{}`,
`#sp_remote_type{}`, and `#sp_rec_ref{}` nodes via
`spectra_codec:try_codec_encode/7` and `try_codec_decode/7`.
""".

-export([to_json/4, from_json/4]).

-ignore_xref([to_json/4, from_json/4]).

-include("../include/spectra_internal.hrl").

-doc """
Encodes `Data` to a JSON-compatible value according to `Type`.

Walks the type tree recursively, converting each node. Records become maps
with binary keys, lists stay lists, atoms in unions become their binary
representations. Fields whose type can be missing and whose value equals the
missing sentinel (`nil` / `undefined`) are omitted from the output, or written
as `null` when `nil_fields` is `null`, either as the application setting or as
the `spectra:encode/5` option (see `t:spectra:nil_fields/0`).

Returns `{ok, Value}` on success or `{error, Errors}` with a list of
structured `#sp_error{}` values describing every mismatch found.
""".
-spec to_json(
    TypeInfo :: spectra:type_info(),
    Type :: spectra:sp_type(),
    Data :: dynamic(),
    Config :: spectra:sp_config()
) ->
    {ok, json:encode_value()} | {error, [spectra:error()]}.
to_json(
    TypeInfo,
    #sp_user_type_ref{type_name = TypeName, arity = Arity} = UserTypeRef,
    Data,
    Config
) when
    is_atom(TypeName)
->
    TypeRef = {type, TypeName, Arity},
    Module = spectra_type_info:get_module(TypeInfo),
    case
        spectra_codec:try_codec_encode(json, TypeInfo, Module, TypeRef, UserTypeRef, Data, Config)
    of
        continue ->
            {RefTypeInfo, Type} = resolve_ref(TypeInfo, UserTypeRef, Config),
            to_json(RefTypeInfo, Type, Data, Config);
        Result ->
            Result
    end;
to_json(
    TypeInfo,
    #sp_remote_type{mfargs = {Module, TypeName, _Args}, arity = TypeArity} = RemoteRef,
    Data,
    Config
) ->
    TypeRef = {type, TypeName, TypeArity},
    case spectra_codec:try_codec_encode(json, TypeInfo, Module, TypeRef, RemoteRef, Data, Config) of
        continue ->
            {RefTypeInfo, Type} = resolve_ref(TypeInfo, RemoteRef, Config),
            to_json(RefTypeInfo, Type, Data, Config);
        Result ->
            Result
    end;
to_json(TypeInfo, #sp_rec{} = RecordInfo, Record, Config) when is_tuple(Record) ->
    record_to_json(TypeInfo, RecordInfo, Record, [], Config);
to_json(_TypeInfo, #sp_rec{meta = Meta} = RecordInfo, OtherValue, _Config) ->
    ok = spectra_abstract_code:assert_unique_field_names(Meta),
    {error, [sp_error:type_mismatch(RecordInfo, OtherValue)]};
to_json(
    TypeInfo,
    #sp_rec_ref{record_name = RecordName, field_types = TypeArgs} = RecordRef,
    Record,
    Config
) when
    is_atom(RecordName)
->
    TypeRef = {record, RecordName},
    Module = spectra_type_info:get_module(TypeInfo),
    case
        spectra_codec:try_codec_encode(json, TypeInfo, Module, TypeRef, RecordRef, Record, Config)
    of
        continue ->
            RecordType0 = spectra_type_info:get_record(TypeInfo, RecordName),
            #sp_rec{} =
                RecordType = spectra_abstract_code:apply_ref_meta(
                    RecordType0, RecordRef#sp_rec_ref.meta
                ),
            record_to_json(TypeInfo, RecordType, Record, TypeArgs, Config);
        Result ->
            Result
    end;
to_json(_TypeInfo, #sp_simple_type{type = NotSupported} = Type, _Data, _Config) when
    NotSupported =:= pid orelse
        NotSupported =:= port orelse
        NotSupported =:= reference orelse
        NotSupported =:= bitstring orelse
        NotSupported =:= nonempty_bitstring orelse
        NotSupported =:= none
->
    erlang:error({type_not_supported, Type});
to_json(_TypeInfo, #sp_simple_type{} = Type, Value, _Config) ->
    prim_type_to_json(Type, Value);
to_json(
    _TypeInfo,
    #sp_range{
        type = integer,
        lower_bound = Min,
        upper_bound = Max
    },
    Value,
    _Config
) when
    is_integer(Value) andalso Min =< Value, Value =< Max
->
    {ok, Value};
to_json(_TypeInfo, #sp_literal{value = Value}, Value, _Config) when
    Value =:= nil orelse Value =:= undefined
->
    {ok, null};
to_json(_TypeInfo, #sp_literal{value = Value}, Value, _Config) when
    is_boolean(Value) orelse is_integer(Value) orelse Value =:= []
->
    {ok, Value};
to_json(_TypeInfo, #sp_literal{value = Value, binary_value = BinaryValue}, Value, _Config) when
    is_atom(Value)
->
    {ok, BinaryValue};
to_json(TypeInfo, #sp_union{meta = #{discriminator := _}} = Type, Data, Config) ->
    disc_to_json(TypeInfo, Type, Data, Config);
to_json(TypeInfo, #sp_union{} = Type, Data, Config) ->
    union(fun to_json/4, TypeInfo, Type, Data, Config);
to_json(TypeInfo, #sp_nonempty_list{} = Type, Data, Config) ->
    nonempty_list_to_json(TypeInfo, Type, Data, Config);
to_json(TypeInfo, #sp_list{} = ListType, Data, Config) when is_list(Data) ->
    list_to_json(TypeInfo, ListType, Data, Config);
to_json(TypeInfo, #sp_map{struct_name = StructName, meta = Meta} = Map, Data, Config) when
    is_map(Data)
->
    ok = spectra_abstract_code:assert_unique_field_names(Meta),
    case StructName of
        undefined ->
            map_to_json(TypeInfo, Map, Data, Config);
        _ ->
            %% For Elixir structs, we expect the data to have the __struct__ field
            case maps:take('__struct__', Data) of
                {StructName, CleanData} ->
                    map_to_json(TypeInfo, Map, CleanData, Config);
                _ ->
                    {error, [
                        sp_error:type_mismatch(Map, Data, #{
                            message => <<"Struct mismatch">>
                        })
                    ]}
            end
    end;
to_json(_TypeInfo, #sp_map{meta = Meta} = Map, OtherValue, _Config) ->
    ok = spectra_abstract_code:assert_unique_field_names(Meta),
    {error, [sp_error:type_mismatch(Map, OtherValue)]};
to_json(_TypeInfo, #sp_maybe_improper_list{} = Type, _Data, _Config) ->
    erlang:error({type_not_supported, Type});
to_json(_TypeInfo, #sp_nonempty_improper_list{} = Type, _Data, _Config) ->
    erlang:error({type_not_supported, Type});
to_json(_TypeInfo, #sp_tuple{} = Type, _Data, _Config) ->
    erlang:error({type_not_supported, Type});
to_json(_TypeInfo, #sp_function{} = Type, _Data, _Config) ->
    erlang:error({type_not_supported, Type});
to_json(_TypeInfo, Type, OtherValue, _Config) ->
    {error, [sp_error:type_mismatch(Type, OtherValue)]}.

-spec prim_type_to_json(Type :: #sp_simple_type{}, Value :: dynamic()) ->
    {ok, json:encode_value()} | {error, [spectra:error()]}.
prim_type_to_json(#sp_simple_type{type = Type} = T, Value) ->
    case check_type_to_json(Type, Value) of
        {true, NewValue} when
            Type =:= binary orelse
                Type =:= nonempty_binary orelse
                Type =:= string orelse
                Type =:= nonempty_string
        ->
            case spectra_util:validate_string_params(T, NewValue) of
                ok -> {ok, NewValue};
                {error, _} = Err -> Err
            end;
        {true, NewValue} ->
            {ok, NewValue};
        {error, Ctx} ->
            {error, [sp_error:type_mismatch(T, Value, Ctx)]};
        false ->
            {error, [sp_error:type_mismatch(T, Value)]}
    end.

nonempty_list_to_json(TypeInfo, #sp_nonempty_list{type = Type}, Data, Config) when
    is_list(Data) andalso Data =/= []
->
    list_to_json(TypeInfo, #sp_list{type = Type}, Data, Config);
nonempty_list_to_json(_TypeInfo, Type, Data, _Config) ->
    {error, [sp_error:type_mismatch(Type, Data)]}.

-spec list_to_json(
    TypeInfo :: spectra:type_info(),
    ListType :: #sp_list{},
    Data :: [dynamic()],
    Config :: spectra:sp_config()
) ->
    {ok, [json:encode_value()]} | {error, [spectra:error()]}.
list_to_json(TypeInfo, #sp_list{type = Type} = ListType, Data, Config) when is_list(Data) ->
    try
        case
            spectra_util:fold_until_error(
                fun(Item, {Nr, Acc}) ->
                    case to_json(TypeInfo, Type, Item, Config) of
                        {ok, Json} ->
                            {ok, {Nr + 1, [Json | Acc]}};
                        {error, Errs} ->
                            Errs2 =
                                lists:map(
                                    fun(Err) -> sp_error:append_location(Err, Nr) end,
                                    Errs
                                ),
                            {error, Errs2}
                    end
                end,
                {1, []},
                Data
            )
        of
            {ok, {_Nr, Json}} ->
                {ok, lists:reverse(Json)};
            {error, _} = Err ->
                Err
        end
    catch
        error:{improper_list, _ImproperTail} ->
            {error, [sp_error:type_mismatch(ListType, Data)]}
    end.

-spec map_to_json(
    TypeInfo :: spectra:type_info(),
    MapFieldTypes :: #sp_map{},
    Data :: map(),
    Config :: spectra:sp_config()
) ->
    {ok, json:encode_value()} | {error, [spectra:error()]}.
map_to_json(TypeInfo, Map, Data, Config) ->
    Fields = spectra_util:drop_struct_field(Map),
    case map_fields_to_json(TypeInfo, Fields, maps:remove('__struct__', Data), Config) of
        {ok, MapFields} ->
            {ok, maps:from_list(MapFields)};
        {error, Errors} ->
            {error, Errors}
    end.

-spec map_fields_to_json(
    TypeInfo :: spectra:type_info(),
    MapFieldTypes :: [spectra:map_field()],
    Data :: map(),
    Config :: spectra:sp_config()
) ->
    {ok, [{binary(), json:encode_value()}]} | {error, [spectra:error()]}.
map_fields_to_json(TypeInfo, MapFieldTypes, Data, Config) ->
    %% Two-phase processing: all literal fields (assoc and exact) first, then typed fields
    {LiteralFields, TypedFields} = lists:partition(
        fun
            (#literal_map_field{}) -> true;
            (_) -> false
        end,
        MapFieldTypes
    ),

    case
        spectra_util:fold_until_error(
            fun map_literal_field_to_json/3,
            {TypeInfo, Data, Config},
            {[], []},
            LiteralFields
        )
    of
        {ok, {LiteralMapFields, ConsumedKeys}} ->
            case TypedFields of
                [] ->
                    {ok, LiteralMapFields};
                _ ->
                    %% Phase 2: Process typed fields with remaining data entries
                    LiteralBinaryNames =
                        #{
                            BN => true
                         || #literal_map_field{binary_name = BN} <- LiteralFields
                        },
                    RemainingDataList = maps:to_list(maps:without(ConsumedKeys, Data)),
                    case
                        spectra_util:fold_until_error(
                            fun map_typed_field_to_json/3,
                            {TypeInfo, LiteralBinaryNames, Config},
                            {[], RemainingDataList},
                            TypedFields
                        )
                    of
                        {ok, {TypedMapFields, _}} ->
                            {ok, TypedMapFields ++ LiteralMapFields};
                        {error, _} = Err ->
                            Err
                    end
            end;
        {error, _} = Err ->
            Err
    end.

-spec map_literal_field_to_json(
    {spectra:type_info(), map(), spectra:sp_config()},
    #literal_map_field{},
    {[{binary(), json:encode_value()}], [atom() | integer()]}
) ->
    {ok, {[{binary(), json:encode_value()}], [atom() | integer()]}} | {error, [spectra:error()]}.
map_literal_field_to_json({TypeInfo, Data, Config}, Type, {FieldsAcc, ConsumedKeys}) ->
    #literal_map_field{
        kind = Kind,
        name = FieldName,
        binary_name = BinaryFieldName,
        val_type = FieldType,
        missing = Missing
    } = Type,
    case Data of
        #{FieldName := FieldData} ->
            case
                (FieldData =:= nil orelse FieldData =:= undefined) andalso
                    is_missing(Missing, TypeInfo, FieldType, FieldData, Config)
            of
                true ->
                    {ok,
                        {
                            add_missing_field(BinaryFieldName, FieldsAcc, Config),
                            [FieldName | ConsumedKeys]
                        }};
                false ->
                    case to_json(TypeInfo, FieldType, FieldData, Config) of
                        {ok, FieldJson} ->
                            {ok,
                                {
                                    [{BinaryFieldName, FieldJson} | FieldsAcc],
                                    [FieldName | ConsumedKeys]
                                }};
                        {error, Errs} ->
                            {error, append_error_location(Errs, FieldName)}
                    end
            end;
        #{} ->
            case Kind of
                assoc ->
                    {ok, {FieldsAcc, ConsumedKeys}};
                exact ->
                    case can_be_missing(Missing, TypeInfo, FieldType, Config) of
                        {true, _} ->
                            {ok, {
                                add_missing_field(BinaryFieldName, FieldsAcc, Config),
                                ConsumedKeys
                            }};
                        false ->
                            Remainder = maps:without(ConsumedKeys, Data),
                            {error, [sp_error:missing_data(Type, Remainder, [FieldName])]}
                    end
            end
    end.

-spec map_typed_field_to_json(
    {spectra:type_info(), #{binary() => true}, spectra:sp_config()},
    #typed_map_field{},
    {[{json:encode_value(), json:encode_value()}], [{dynamic(), dynamic()}]}
) ->
    {ok, {[{json:encode_value(), json:encode_value()}], [{dynamic(), dynamic()}]}}
    | {error, [spectra:error()]}.
map_typed_field_to_json(
    {TypeInfo, LiteralBinaryNames, Config},
    #typed_map_field{kind = assoc, key_type = KeyType, val_type = ValueType},
    {FieldsAcc, CurrentRemainingDataList}
) ->
    case
        map_typed_field_to_json_list(
            TypeInfo, KeyType, ValueType, LiteralBinaryNames, CurrentRemainingDataList, Config
        )
    of
        {ok, {NewFields, NextRemainingDataList}} ->
            {ok, {lists:reverse(NewFields, FieldsAcc), NextRemainingDataList}};
        {error, _} = Err ->
            Err
    end;
map_typed_field_to_json(
    {TypeInfo, LiteralBinaryNames, Config},
    #typed_map_field{kind = exact, key_type = KeyType, val_type = ValueType} = Type,
    {FieldsAcc, CurrentRemainingDataList}
) ->
    case
        map_typed_field_to_json_list(
            TypeInfo, KeyType, ValueType, LiteralBinaryNames, CurrentRemainingDataList, Config
        )
    of
        {ok, {NewFields, NextRemainingDataList}} ->
            case NewFields of
                [] ->
                    Remainder = maps:from_list(CurrentRemainingDataList),
                    {error, [sp_error:not_matched_fields(Type, Remainder)]};
                _ ->
                    {ok, {lists:reverse(NewFields, FieldsAcc), NextRemainingDataList}}
            end;
        {error, _} = Err ->
            Err
    end.

-spec map_typed_field_to_json_list(
    TypeInfo :: spectra:type_info(),
    KeyType :: spectra:sp_type(),
    ValueType :: spectra:sp_type(),
    LiteralBinaryNames :: #{binary() => true},
    DataList :: [{dynamic(), dynamic()}],
    Config :: spectra:sp_config()
) ->
    {ok, {[{json:encode_value(), json:encode_value()}], [{dynamic(), dynamic()}]}}
    | {error, [spectra:error()]}.
map_typed_field_to_json_list(TypeInfo, KeyType, ValueType, LiteralBinaryNames, DataList, Config) ->
    Ctx = {TypeInfo, KeyType, ValueType, LiteralBinaryNames, Config},
    map_typed_field_to_json_loop(DataList, Ctx, unknown, unknown, [], []).

-type typed_map_encode_ctx() :: {
    spectra:type_info(),
    spectra:sp_type(),
    spectra:sp_type(),
    #{binary() => true},
    spectra:sp_config()
}.

-spec map_typed_field_to_json_loop(
    [{dynamic(), dynamic()}],
    typed_map_encode_ctx(),
    unknown | boolean(),
    unknown | boolean(),
    [{json:encode_value(), json:encode_value()}],
    [{dynamic(), dynamic()}]
) ->
    {ok, {[{json:encode_value(), json:encode_value()}], [{dynamic(), dynamic()}]}}
    | {error, [spectra:error()]}.
map_typed_field_to_json_loop([], _Ctx, _Undef, _Nil, FieldsAcc, RemainingAcc) ->
    {ok, {FieldsAcc, RemainingAcc}};
map_typed_field_to_json_loop(
    [{Key, Value} | Rest],
    {TypeInfo, KeyType, ValueType, LiteralBinaryNames, Config} = Ctx,
    Undef,
    Nil,
    FieldsAcc,
    RemainingAcc
) ->
    case to_json_map_key(TypeInfo, KeyType, Key, Config) of
        {ok, KeyJson} ->
            case maps:is_key(key_to_binary(KeyJson), LiteralBinaryNames) of
                true ->
                    {error, [
                        sp_error:type_mismatch(KeyType, Key, #{
                            message => <<"collides with literal field">>
                        })
                    ]};
                false when Value =:= undefined ->
                    Undef1 = cached_is_missing(Undef, TypeInfo, ValueType, undefined, Config),
                    case Undef1 of
                        true ->
                            map_typed_field_to_json_loop(
                                Rest,
                                Ctx,
                                true,
                                Nil,
                                add_missing_field(KeyJson, FieldsAcc, Config),
                                RemainingAcc
                            );
                        false ->
                            encode_typed_field_value(
                                Rest, Ctx, false, Nil, Key, KeyJson, Value, FieldsAcc, RemainingAcc
                            )
                    end;
                false when Value =:= nil ->
                    Nil1 = cached_is_missing(Nil, TypeInfo, ValueType, nil, Config),
                    case Nil1 of
                        true ->
                            map_typed_field_to_json_loop(
                                Rest,
                                Ctx,
                                Undef,
                                true,
                                add_missing_field(KeyJson, FieldsAcc, Config),
                                RemainingAcc
                            );
                        false ->
                            encode_typed_field_value(
                                Rest,
                                Ctx,
                                Undef,
                                false,
                                Key,
                                KeyJson,
                                Value,
                                FieldsAcc,
                                RemainingAcc
                            )
                    end;
                false ->
                    encode_typed_field_value(
                        Rest, Ctx, Undef, Nil, Key, KeyJson, Value, FieldsAcc, RemainingAcc
                    )
            end;
        {error, _Errs} ->
            map_typed_field_to_json_loop(
                Rest, Ctx, Undef, Nil, FieldsAcc, [{Key, Value} | RemainingAcc]
            )
    end.

-spec cached_is_missing(
    unknown | boolean(),
    spectra:type_info(),
    spectra:sp_type(),
    spectra:missing_value(),
    spectra:sp_config()
) -> boolean().
cached_is_missing(unknown, TypeInfo, ValueType, Value, Config) ->
    spectra_type:is_missing_value(TypeInfo, ValueType, Value, Config);
cached_is_missing(Known, _TypeInfo, _ValueType, _Value, _Config) ->
    Known.

-spec encode_typed_field_value(
    [{dynamic(), dynamic()}],
    typed_map_encode_ctx(),
    unknown | boolean(),
    unknown | boolean(),
    dynamic(),
    json:encode_value(),
    dynamic(),
    [{json:encode_value(), json:encode_value()}],
    [{dynamic(), dynamic()}]
) ->
    {ok, {[{json:encode_value(), json:encode_value()}], [{dynamic(), dynamic()}]}}
    | {error, [spectra:error()]}.
encode_typed_field_value(
    Rest,
    {TypeInfo, _KeyType, ValueType, _LiteralBinaryNames, Config} = Ctx,
    Undef,
    Nil,
    Key,
    KeyJson,
    Value,
    FieldsAcc,
    RemainingAcc
) ->
    case to_json(TypeInfo, ValueType, Value, Config) of
        {ok, ValueJson} ->
            map_typed_field_to_json_loop(
                Rest, Ctx, Undef, Nil, [{KeyJson, ValueJson} | FieldsAcc], RemainingAcc
            );
        {error, Errs} ->
            Errs2 = lists:map(
                fun(Err) -> sp_error:append_location(Err, Key) end,
                Errs
            ),
            {error, Errs2}
    end.

%% JSON object keys are always strings, so atom literals (including booleans,
%% `nil` and `undefined`) are written by name. The inverse of from_json_map_key/4.
-spec to_json_map_key(
    TypeInfo :: spectra:type_info(),
    KeyType :: spectra:sp_type(),
    Key :: dynamic(),
    Config :: spectra:sp_config()
) ->
    {ok, json:encode_value()} | {error, [spectra:error()]}.
to_json_map_key(TypeInfo, #sp_user_type_ref{} = Ref, Key, Config) ->
    Module = spectra_type_info:get_module(TypeInfo),
    case spectra_codec:try_codec_encode(json, TypeInfo, Module, type_ref(Ref), Ref, Key, Config) of
        continue ->
            {RefTypeInfo, Type} = resolve_ref(TypeInfo, Ref, Config),
            to_json_map_key(RefTypeInfo, Type, Key, Config);
        Result ->
            Result
    end;
to_json_map_key(TypeInfo, #sp_remote_type{mfargs = {Module, _, _}} = Ref, Key, Config) ->
    case spectra_codec:try_codec_encode(json, TypeInfo, Module, type_ref(Ref), Ref, Key, Config) of
        continue ->
            {RefTypeInfo, Type} = resolve_ref(TypeInfo, Ref, Config),
            to_json_map_key(RefTypeInfo, Type, Key, Config);
        Result ->
            Result
    end;
to_json_map_key(
    _TypeInfo, #sp_literal{value = Literal, binary_value = BinaryLiteral}, Literal, _Config
) when is_atom(Literal) ->
    {ok, BinaryLiteral};
to_json_map_key(TypeInfo, #sp_union{} = Type, Key, Config) ->
    union(fun to_json_map_key/4, TypeInfo, Type, Key, Config);
to_json_map_key(TypeInfo, KeyType, Key, Config) ->
    to_json(TypeInfo, KeyType, Key, Config).

-spec type_ref(#sp_user_type_ref{} | #sp_remote_type{}) -> {type, atom(), arity()}.
type_ref(#sp_user_type_ref{type_name = TypeName, arity = Arity}) ->
    {type, TypeName, Arity};
type_ref(#sp_remote_type{mfargs = {_Module, TypeName, _Args}, arity = Arity}) ->
    {type, TypeName, Arity}.

-spec resolve_ref(
    spectra:type_info(), #sp_user_type_ref{} | #sp_remote_type{}, spectra:sp_config()
) -> {spectra:type_info(), spectra:sp_type()}.
resolve_ref(TypeInfo, #sp_user_type_ref{variables = Args, meta = Meta} = Ref, _Config) ->
    {TypeInfo, resolve_ref_type(TypeInfo, Ref, Args, Meta)};
resolve_ref(_TypeInfo, #sp_remote_type{mfargs = {Module, _, Args}, meta = Meta} = Ref, Config) ->
    RemoteTypeInfo = spectra_module_types:get(Module, Config),
    {RemoteTypeInfo, resolve_ref_type(RemoteTypeInfo, Ref, Args, Meta)}.

-spec resolve_ref_type(
    spectra:type_info(),
    #sp_user_type_ref{} | #sp_remote_type{},
    [spectra:sp_type()],
    spectra:sp_type_meta()
) -> spectra:sp_type().
resolve_ref_type(TypeInfo, Ref, Args, Meta) ->
    {type, TypeName, Arity} = type_ref(Ref),
    Type = spectra_type_info:get_type(TypeInfo, TypeName, Arity),
    spectra_abstract_code:apply_ref_args(TypeInfo, Ref, Type, Args, Meta).

-spec record_to_json(
    TypeInfo :: spectra:type_info(),
    RecordType :: #sp_rec{},
    Record :: dynamic(),
    TypeArgs :: [{atom(), spectra:sp_type()}],
    Config :: spectra:sp_config()
) ->
    {ok, #{atom() => json:encode_value()}} | {error, [spectra:error()]}.
record_to_json(
    TypeInfo,
    #sp_rec{
        name = RecordName,
        fields = Fields,
        arity = Arity,
        meta = Meta
    },
    Record,
    TypeArgs,
    Config
) when
    is_tuple(Record) andalso
        element(1, Record) =:= RecordName andalso
        tuple_size(Record) =:= Arity
->
    ok = spectra_abstract_code:assert_unique_field_names(Meta),
    [RecordName | FieldsData] = tuple_to_list(Record),
    RecFieldTypes = spectra_util:record_replace_vars(Fields, TypeArgs),
    RecFieldTypesWithData0 = lists:zip(RecFieldTypes, FieldsData),
    RecFieldTypesWithData =
        case Meta of
            #{only := Only} ->
                [
                    {F, D}
                 || {#sp_rec_field{name = N} = F, D} <- RecFieldTypesWithData0,
                    lists:member(N, Only)
                ];
            _ ->
                RecFieldTypesWithData0
        end,
    do_record_to_json(TypeInfo, RecFieldTypesWithData, Config);
record_to_json(_TypeInfo, #sp_rec{meta = Meta} = RecordType, Record, TypeArgs, _Config) ->
    ok = spectra_abstract_code:assert_unique_field_names(Meta),
    {error, [sp_error:type_mismatch(RecordType, Record, #{type_args => TypeArgs})]}.

-spec do_record_to_json(
    spectra:type_info(),
    [{#sp_rec_field{}, Value :: dynamic()}],
    Config :: spectra:sp_config()
) ->
    {ok, #{atom() => json}} | {error, [spectra:error()]}.
do_record_to_json(TypeInfo, RecFieldTypesWithData, Config) ->
    Fun = fun(
        {
            #sp_rec_field{
                name = FieldName,
                binary_name = BinaryFieldName,
                type = FieldType,
                missing = Missing
            },
            RecordFieldData
        },
        FieldsAcc
    ) ->
        case
            (RecordFieldData =:= nil orelse RecordFieldData =:= undefined) andalso
                is_missing(Missing, TypeInfo, FieldType, RecordFieldData, Config)
        of
            true ->
                {ok, add_missing_field(BinaryFieldName, FieldsAcc, Config)};
            false ->
                case to_json(TypeInfo, FieldType, RecordFieldData, Config) of
                    {ok, FieldJson} ->
                        {ok, [{BinaryFieldName, FieldJson} | FieldsAcc]};
                    {error, Errors} ->
                        {error,
                            lists:map(
                                fun(Error) -> sp_error:append_location(Error, FieldName) end, Errors
                            )}
                end
        end
    end,

    case spectra_util:fold_until_error(Fun, [], RecFieldTypesWithData) of
        {ok, Fields} ->
            {ok, maps:from_list(Fields)};
        {error, _} = Err ->
            Err
    end.

-spec can_be_missing(
    spectra_type:missing_info(),
    spectra:type_info(),
    spectra:sp_type(),
    spectra:sp_config()
) -> {true, spectra:missing_value()} | false.
can_be_missing(none, _TypeInfo, _Type, _Config) ->
    false;
can_be_missing(undefined, _TypeInfo, _Type, _Config) ->
    {true, undefined};
can_be_missing(both_undefined, _TypeInfo, _Type, _Config) ->
    {true, undefined};
can_be_missing(nil, _TypeInfo, _Type, _Config) ->
    {true, nil};
can_be_missing(both_nil, _TypeInfo, _Type, _Config) ->
    {true, nil};
can_be_missing(dynamic, TypeInfo, Type, Config) ->
    spectra_type:can_be_missing(TypeInfo, Type, Config).

-spec is_missing(
    spectra_type:missing_info(),
    spectra:type_info(),
    spectra:sp_type(),
    spectra:missing_value(),
    spectra:sp_config()
) -> boolean().
is_missing(none, _TypeInfo, _Type, _Value, _Config) ->
    false;
is_missing(both_undefined, _TypeInfo, _Type, _Value, _Config) ->
    true;
is_missing(both_nil, _TypeInfo, _Type, _Value, _Config) ->
    true;
is_missing(undefined, _TypeInfo, _Type, Value, _Config) ->
    Value =:= undefined;
is_missing(nil, _TypeInfo, _Type, Value, _Config) ->
    Value =:= nil;
is_missing(dynamic, TypeInfo, Type, Value, Config) ->
    spectra_type:is_missing_value(TypeInfo, Type, Value, Config).

-spec add_missing_field(Key, [{Key, json:encode_value()}], spectra:sp_config()) ->
    [{Key, json:encode_value()}].
add_missing_field(Key, Fields, #sp_config{nil_fields = null}) ->
    [{Key, null} | Fields];
add_missing_field(_Key, Fields, #sp_config{nil_fields = NilFields}) when
    NilFields =:= omit; NilFields =:= omit_or_null
->
    Fields.

-doc """
Decodes `Json` into an Erlang term according to `Type`.

The inverse of `to_json/4`. Binary map keys become atom keys, binary atom
values are converted via `binary_to_existing_atom/2`, JSON `null` maps to
`nil` or `undefined` where the type allows it, and JSON arrays become lists.

Returns `{ok, Term}` on success or `{error, Errors}` with structured errors.
""".
-spec from_json(
    TypeInfo :: spectra:type_info(),
    Type :: spectra:sp_type(),
    Json :: json:decode_value(),
    Config :: spectra:sp_config()
) ->
    {ok, dynamic()} | {error, [spectra:error()]}.
from_json(TypeInfo, Type, Json, Config) ->
    do_from_json(TypeInfo, Type, Json, Config).

-spec do_from_json(
    TypeInfo :: spectra:type_info(),
    Type :: spectra:sp_type(),
    Json :: json:decode_value(),
    Config :: spectra:sp_config()
) ->
    {ok, dynamic()} | {error, [spectra:error()]}.
do_from_json(
    TypeInfo,
    #sp_user_type_ref{type_name = TypeName, arity = Arity} = UserTypeRef,
    Json,
    Config
) when
    is_atom(TypeName)
->
    TypeRef = {type, TypeName, Arity},
    Module = spectra_type_info:get_module(TypeInfo),
    case
        spectra_codec:try_codec_decode(json, TypeInfo, Module, TypeRef, UserTypeRef, Json, Config)
    of
        continue ->
            {RefTypeInfo, Type} = resolve_ref(TypeInfo, UserTypeRef, Config),
            do_from_json(RefTypeInfo, Type, Json, Config);
        Result ->
            Result
    end;
do_from_json(
    TypeInfo,
    #sp_remote_type{mfargs = {Module, TypeName, _Args}, arity = TypeArity} = RemoteRef,
    Json,
    Config
) ->
    TypeRef = {type, TypeName, TypeArity},
    case spectra_codec:try_codec_decode(json, TypeInfo, Module, TypeRef, RemoteRef, Json, Config) of
        continue ->
            {RefTypeInfo, Type} = resolve_ref(TypeInfo, RemoteRef, Config),
            do_from_json(RefTypeInfo, Type, Json, Config);
        Result ->
            Result
    end;
do_from_json(TypeInfo, #sp_rec{} = Rec, Json, Config) ->
    record_from_json(TypeInfo, Rec, Json, [], Config);
do_from_json(
    TypeInfo,
    #sp_rec_ref{record_name = RecordName, field_types = TypeArgs} = RecordRef,
    Json,
    Config
) when
    is_atom(RecordName)
->
    TypeRef = {record, RecordName},
    Module = spectra_type_info:get_module(TypeInfo),
    case spectra_codec:try_codec_decode(json, TypeInfo, Module, TypeRef, RecordRef, Json, Config) of
        continue ->
            RecordType0 = spectra_type_info:get_record(TypeInfo, RecordName),
            #sp_rec{} =
                RecordType = spectra_abstract_code:apply_ref_meta(
                    RecordType0, RecordRef#sp_rec_ref.meta
                ),
            record_from_json(TypeInfo, RecordType, Json, TypeArgs, Config);
        Result ->
            Result
    end;
do_from_json(TypeInfo, #sp_map{} = Type, Json, Config) ->
    map_from_json(TypeInfo, Type, Json, Config);
do_from_json(TypeInfo, #sp_nonempty_list{} = Type, Data, Config) ->
    nonempty_list_from_json(TypeInfo, Type, Data, Config);
do_from_json(TypeInfo, #sp_list{type = ListType} = Type, Data, Config) ->
    list_from_json(TypeInfo, ListType, Data, Type, Config);
do_from_json(_TypeInfo, #sp_simple_type{type = NotSupported} = T, _Value, _Config) when
    NotSupported =:= pid orelse
        NotSupported =:= port orelse
        NotSupported =:= reference orelse
        NotSupported =:= bitstring orelse
        NotSupported =:= nonempty_bitstring orelse
        NotSupported =:= none
->
    erlang:error({type_not_supported, T});
do_from_json(_TypeInfo, #sp_simple_type{type = PrimaryType} = Type, Json, Config) ->
    case check_type_from_json(PrimaryType, Json, Config) of
        {true, NewValue} when
            PrimaryType =:= binary orelse
                PrimaryType =:= nonempty_binary orelse
                PrimaryType =:= string orelse
                PrimaryType =:= nonempty_string
        ->
            case spectra_util:validate_string_params(Type, NewValue) of
                ok -> {ok, NewValue};
                {error, _} = Err -> Err
            end;
        {true, NewValue} ->
            {ok, NewValue};
        {error, Ctx} ->
            {error, [sp_error:type_mismatch(Type, Json, Ctx)]};
        false ->
            {error, [sp_error:type_mismatch(Type, Json)]}
    end;
do_from_json(_TypeInfo, #sp_literal{value = Literal}, Literal, _Config) ->
    {ok, Literal};
do_from_json(_TypeInfo, #sp_literal{} = Type, Value, _Config) ->
    case try_convert_to_literal(Type, Value) of
        {ok, Literal} ->
            {ok, Literal};
        false ->
            {error, [sp_error:type_mismatch(Type, Value)]}
    end;
do_from_json(TypeInfo, #sp_union{meta = #{discriminator := _}} = Type, Json, Config) ->
    disc_from_json(TypeInfo, Type, Json, Config);
do_from_json(TypeInfo, #sp_union{} = Type, Json, Config) ->
    union(fun do_from_json/4, TypeInfo, Type, Json, Config);
do_from_json(
    _TypeInfo,
    #sp_range{
        type = integer,
        lower_bound = Min,
        upper_bound = Max
    },
    Value,
    _Config
) when
    Min =< Value, Value =< Max, is_integer(Value)
->
    {ok, Value};
do_from_json(
    _TypeInfo,
    #sp_range{
        type = integer,
        lower_bound = _Min,
        upper_bound = _Max
    } =
        Range,
    Value,
    _Config
) when
    is_integer(Value)
->
    {error, [sp_error:type_mismatch(Range, Value)]};
do_from_json(_TypeInfo, #sp_maybe_improper_list{} = Type, _Value, _Config) ->
    erlang:error({type_not_supported, Type});
do_from_json(_TypeInfo, #sp_nonempty_improper_list{} = Type, _Value, _Config) ->
    erlang:error({type_not_supported, Type});
do_from_json(_TypeInfo, #sp_function{} = Type, _Value, _Config) ->
    erlang:error({type_not_supported, Type});
do_from_json(_TypeInfo, #sp_tuple{} = Type, _Value, _Config) ->
    erlang:error({type_not_supported, Type});
do_from_json(_TypeInfo, Type, Value, _Config) ->
    {error, [sp_error:type_mismatch(Type, Value)]}.

-spec try_convert_to_literal(
    Type :: #sp_literal{},
    Value :: dynamic()
) -> {ok, atom()} | false.
try_convert_to_literal(
    #sp_literal{value = LiteralValue}, null
) when LiteralValue =:= nil orelse LiteralValue =:= undefined ->
    {ok, LiteralValue};
try_convert_to_literal(
    #sp_literal{value = LiteralValue, binary_value = BinaryLiteralValue}, Value
) when
    is_atom(LiteralValue),
    not is_boolean(LiteralValue),
    LiteralValue =/= nil,
    LiteralValue =/= undefined,
    Value =:= BinaryLiteralValue
->
    {ok, LiteralValue};
try_convert_to_literal(#sp_literal{}, _Value) ->
    false.

nonempty_list_from_json(TypeInfo, #sp_nonempty_list{type = ListType} = Type, Data, Config) when
    is_list(Data) andalso Data =/= []
->
    list_from_json(TypeInfo, ListType, Data, Type, Config);
nonempty_list_from_json(_TypeInfo, Type, Data, _Config) ->
    {error, [sp_error:type_mismatch(Type, Data)]}.

list_from_json(TypeInfo, Type, Data, ListType, Config) when is_list(Data) ->
    try
        case
            spectra_util:fold_until_error(
                fun(Item, {Nr, Acc}) ->
                    case do_from_json(TypeInfo, Type, Item, Config) of
                        {ok, Json} ->
                            {ok, {Nr + 1, [Json | Acc]}};
                        {error, Errs} ->
                            Errs2 =
                                lists:map(
                                    fun(Err) -> sp_error:append_location(Err, Nr) end,
                                    Errs
                                ),
                            {error, Errs2}
                    end
                end,
                {1, []},
                Data
            )
        of
            {ok, {_Nr, Json}} ->
                {ok, lists:reverse(Json)};
            {error, _} = Err ->
                Err
        end
    catch
        error:{improper_list, _ImproperTail} ->
            %% Improper lists cannot be decoded from JSON
            {error, [sp_error:type_mismatch(ListType, Data)]}
    end;
list_from_json(_TypeInfo, _ListType, Data, Type, _Config) ->
    {error, [sp_error:type_mismatch(Type, Data)]}.

-spec string_from_json(binary()) -> {true, string()} | {error, #{message := binary()}}.
string_from_json(Json) ->
    case unicode:characters_to_list(Json) of
        StringValue when is_list(StringValue) ->
            {true, StringValue};
        _Other ->
            {error, #{message => <<"unicode conversion failed">>}}
    end.

check_type_from_json(string, Json, _Config) when is_binary(Json) ->
    string_from_json(Json);
check_type_from_json(nonempty_string, Json, _Config) when is_binary(Json), byte_size(Json) > 0 ->
    string_from_json(Json);
check_type_from_json(iodata, Json, _Config) when is_binary(Json) ->
    {true, Json};
check_type_from_json(iolist, Json, _Config) when is_binary(Json) ->
    {true, [Json]};
check_type_from_json(atom, Json, _Config) when is_binary(Json) ->
    try
        {true, binary_to_existing_atom(Json, utf8)}
    catch
        error:badarg ->
            false
    end;
check_type_from_json(float, Json, Config) ->
    spectra_util:decode_float(Json, Config);
check_type_from_json(map, Json, _Config) when is_map(Json) ->
    {true, Json};
check_type_from_json(Type, Json, _Config) ->
    check_type(Type, Json).

check_type_to_json(iodata, Json) when is_binary(Json) ->
    {true, Json};
check_type_to_json(iodata, Json) when is_list(Json) ->
    iolist_to_json(Json);
check_type_to_json(iolist, Json) when is_list(Json) ->
    iolist_to_json(Json);
check_type_to_json(nonempty_string, Json) when is_list(Json), Json =/= [] ->
    do_string_to_json(Json);
check_type_to_json(string, Json) when is_list(Json) ->
    do_string_to_json(Json);
%% The schema of atom() allows only strings, and a bare nil is written as null.
check_type_to_json(atom, nil) ->
    {true, <<"nil">>};
check_type_to_json(Type, Json) ->
    check_type(Type, Json).

%% A list typed as iodata/iolist is only valid if it is a proper iolist.
%% `iolist_to_binary/1` raises badarg on malformed input (e.g. `[-1]`, `[256]`),
%% so catch it and report `false`, which the caller turns into a type_mismatch.
iolist_to_json(Json) ->
    try
        {true, iolist_to_binary(Json)}
    catch
        error:badarg ->
            false
    end.

check_type(integer, Json) when is_integer(Json) ->
    {true, Json};
check_type(boolean, Json) when is_boolean(Json) ->
    {true, Json};
check_type(float, Json) when is_float(Json) ->
    {true, Json};
check_type(number, Json) when is_integer(Json) orelse is_float(Json) ->
    {true, Json};
check_type(non_neg_integer, Json) when is_integer(Json) andalso Json >= 0 ->
    {true, Json};
check_type(pos_integer, Json) when is_integer(Json) andalso Json > 0 ->
    {true, Json};
check_type(neg_integer, Json) when is_integer(Json) andalso Json < 0 ->
    {true, Json};
check_type(binary, Json) when is_binary(Json) ->
    validate_utf8_binary(Json);
check_type(nonempty_binary, Json) when is_binary(Json), byte_size(Json) > 0 ->
    validate_utf8_binary(Json);
check_type(atom, Json) when is_atom(Json) ->
    {true, Json};
check_type(term, Json) ->
    {true, Json};
check_type(map, Json) when is_map(Json) ->
    {true, Json};
check_type(_Type, _Json) ->
    false.

-spec validate_utf8_binary(binary()) -> {true, binary()} | {error, #{message := binary()}}.
validate_utf8_binary(Bin) ->
    case unicode:characters_to_binary(Bin, utf8) of
        ValidBin when is_binary(ValidBin) ->
            {true, ValidBin};
        {error, _, _} ->
            {error, #{message => <<"invalid utf8">>}};
        {incomplete, _, _} ->
            {error, #{message => <<"incomplete utf8">>}}
    end.

-spec do_string_to_json(list()) -> {true, binary()} | {error, #{message := binary()}} | false.
do_string_to_json(Json) ->
    try unicode:characters_to_binary(Json) of
        {Err, _, _} when Err =:= error orelse Err =:= incomplete ->
            {error, #{message => <<"non printable">>}};
        Bin when is_binary(Bin) ->
            {true, Bin}
    catch
        error:badarg ->
            false
    end.

union(Fun, TypeInfo, #sp_union{types = Types} = T, Json, Config) ->
    case do_first(Fun, TypeInfo, Types, Json, Config, []) of
        {error, UnionErrors} ->
            {error, [union_error(T, Json, UnionErrors)]};
        Result ->
            Result
    end.

-spec disc_to_json(spectra:type_info(), #sp_union{}, dynamic(), spectra:sp_config()) ->
    {ok, json:encode_value()} | {error, [spectra:error()]}.
disc_to_json(TypeInfo, Type, Data, Config) ->
    case resolve_discriminator(TypeInfo, Type, Config) of
        #{
            mode := field,
            property := PropName,
            missing_types := MissingTypes,
            allowed_tags := AllowedTags,
            encode_maps := EncodeMaps,
            encode_records := EncodeRecords
        } ->
            case MissingTypes =/= [] andalso (Data =:= undefined orelse Data =:= nil) of
                true ->
                    try_missing_members(fun to_json/4, TypeInfo, Type, MissingTypes, Data, Config);
                false when is_map(Data) ->
                    disc_map_to_json(
                        TypeInfo, Type, PropName, Data, EncodeMaps, AllowedTags, Config
                    );
                false when is_tuple(Data), tuple_size(Data) >= 1 ->
                    disc_record_to_json(TypeInfo, Type, Data, EncodeRecords, Config);
                false ->
                    {error, [sp_error:type_mismatch(Type, Data)]}
            end;
        #{
            mode := injected,
            property := PropName,
            missing_types := MissingTypes,
            encode_records := EncodeRecords,
            encode_structs := EncodeStructs
        } ->
            case MissingTypes =/= [] andalso (Data =:= undefined orelse Data =:= nil) of
                true ->
                    try_missing_members(fun to_json/4, TypeInfo, Type, MissingTypes, Data, Config);
                false when is_tuple(Data), tuple_size(Data) >= 1 ->
                    RecKey = {element(1, Data), tuple_size(Data)},
                    case EncodeRecords of
                        #{RecKey := {TagBin, Member}} ->
                            encode_with_injected_tag(
                                TypeInfo, Member, Data, PropName, TagBin, Config
                            );
                        #{} ->
                            {error, [sp_error:type_mismatch(Type, Data)]}
                    end;
                false when is_map(Data) ->
                    case Data of
                        #{'__struct__' := StructName} ->
                            case EncodeStructs of
                                #{StructName := {TagBin, Member}} ->
                                    encode_with_injected_tag(
                                        TypeInfo, Member, Data, PropName, TagBin, Config
                                    );
                                #{} ->
                                    {error, [sp_error:type_mismatch(Type, Data)]}
                            end;
                        #{} ->
                            {error, [sp_error:type_mismatch(Type, Data)]}
                    end;
                false ->
                    {error, [sp_error:type_mismatch(Type, Data)]}
            end
    end.

-spec encode_with_injected_tag(
    spectra:type_info(),
    spectra:sp_type(),
    dynamic(),
    binary(),
    binary(),
    spectra:sp_config()
) -> {ok, json:encode_value()} | {error, [spectra:error()]}.
encode_with_injected_tag(TypeInfo, Member, Data, PropName, TagBin, Config) ->
    case to_json(TypeInfo, Member, Data, Config) of
        {ok, EncodedMap} when is_map(EncodedMap) ->
            case [K || K <- maps:keys(EncodedMap), key_to_binary(K) =:= PropName] of
                [] ->
                    {ok, EncodedMap#{PropName => TagBin}};
                [Key | _] ->
                    {error, [
                        sp_error:append_location(
                            sp_error:type_mismatch(Member, maps:get(Key, EncodedMap)), Key
                        )
                    ]}
            end;
        {ok, _Other} ->
            erlang:error({invalid_discriminator, {member_encoded_to_non_object, PropName, Member}});
        {error, _} = Err ->
            Err
    end.

%% Typed map fields keep their Erlang keys until json:encode/1 runs.
-spec key_to_binary(json:encode_value()) -> binary().
key_to_binary(Key) when is_binary(Key) -> Key;
key_to_binary(Key) when is_atom(Key) -> atom_to_binary(Key, utf8);
key_to_binary(Key) when is_integer(Key) -> integer_to_binary(Key);
key_to_binary(Key) -> iolist_to_binary(json:encode(Key)).

-spec disc_map_to_json(
    spectra:type_info(),
    #sp_union{},
    binary(),
    map(),
    #{atom() | integer() => {#{atom() => spectra:sp_type()}, [binary()]}},
    [binary()],
    spectra:sp_config()
) ->
    {ok, json:encode_value()} | {error, [spectra:error()]}.
disc_map_to_json(_TypeInfo, Type, _PropName, Data, EncodeMaps, _AllowedTags, _Config) when
    map_size(EncodeMaps) =:= 0
->
    {error, [sp_error:type_mismatch(Type, Data)]};
disc_map_to_json(TypeInfo, Type, _PropName, Data, EncodeMaps, _AllowedTags, Config) when
    map_size(EncodeMaps) =:= 1
->
    [{FieldName, {AtomToMember, FieldAllowedTags}}] = maps:to_list(EncodeMaps),
    case Data of
        #{FieldName := TagAtom} ->
            case AtomToMember of
                #{TagAtom := Member} ->
                    to_json(TypeInfo, Member, Data, Config);
                #{} ->
                    {error, [
                        sp_error:append_location(
                            sp_error:type_mismatch(Type, TagAtom, #{
                                allowed_values => FieldAllowedTags
                            }),
                            FieldName
                        )
                    ]}
            end;
        #{} ->
            {error, [sp_error:missing_data(Type, Data, [FieldName])]}
    end;
disc_map_to_json(TypeInfo, Type, PropName, Data, EncodeMaps, AllowedTags, Config) ->
    Entries = maps:to_list(EncodeMaps),
    Matches = lists:filtermap(
        fun({FieldName, {AtomToMember, _FieldTags}}) ->
            case Data of
                #{FieldName := TagAtom} ->
                    case AtomToMember of
                        #{TagAtom := Member} -> {true, Member};
                        #{} -> false
                    end;
                #{} ->
                    false
            end
        end,
        Entries
    ),
    case Matches of
        [SingleMember] ->
            to_json(TypeInfo, SingleMember, Data, Config);
        [_ | _] ->
            union(fun to_json/4, TypeInfo, Type, Data, Config);
        [] ->
            Present = lists:filtermap(
                fun({FieldName, {_AtomToMember, FieldTags}}) ->
                    case Data of
                        #{FieldName := TagVal} -> {true, {FieldName, TagVal, FieldTags}};
                        #{} -> false
                    end
                end,
                Entries
            ),
            case Present of
                [] ->
                    {error, [sp_error:missing_data(Type, Data, [PropName])]};
                [{FieldName, TagVal, FieldAllowedTags}] ->
                    {error, [
                        sp_error:append_location(
                            sp_error:type_mismatch(Type, TagVal, #{
                                allowed_values => FieldAllowedTags
                            }),
                            FieldName
                        )
                    ]};
                [_ | _] ->
                    MapTagSet = lists:foldl(
                        fun({_FN, {_A2M, FieldTags}}, Acc) ->
                            lists:foldl(fun(T, S) -> S#{T => true} end, Acc, FieldTags)
                        end,
                        #{},
                        Entries
                    ),
                    MapAllowedTags = [T || T <- AllowedTags, is_map_key(T, MapTagSet)],
                    {error, [
                        sp_error:type_mismatch(Type, Data, #{allowed_values => MapAllowedTags})
                    ]}
            end
    end.

-spec disc_record_to_json(
    spectra:type_info(),
    #sp_union{},
    tuple(),
    #{
        {atom(), pos_integer()} =>
            #{pos_integer() => {atom(), #{atom() => spectra:sp_type()}, [binary()]}}
    },
    spectra:sp_config()
) ->
    {ok, json:encode_value()} | {error, [spectra:error()]}.
disc_record_to_json(TypeInfo, Type, Data, EncodeRecords, Config) ->
    RecKey = {element(1, Data), tuple_size(Data)},
    case EncodeRecords of
        #{RecKey := IndexMap} when map_size(IndexMap) =:= 1 ->
            [{Idx, {FieldName, AtomToMember, RecAllowedTags}}] = maps:to_list(IndexMap),
            TagAtom = element(Idx, Data),
            case AtomToMember of
                #{TagAtom := Member} ->
                    to_json(TypeInfo, Member, Data, Config);
                #{} ->
                    {error, [
                        sp_error:append_location(
                            sp_error:type_mismatch(Type, TagAtom, #{
                                allowed_values => RecAllowedTags
                            }),
                            FieldName
                        )
                    ]}
            end;
        #{RecKey := IndexMap} ->
            Entries = maps:to_list(IndexMap),
            Matches = lists:filtermap(
                fun({Idx, {_FieldName, AtomToMember, _RecTags}}) ->
                    TagAtom = element(Idx, Data),
                    case AtomToMember of
                        #{TagAtom := Member} -> {true, Member};
                        #{} -> false
                    end
                end,
                Entries
            ),
            case Matches of
                [SingleMember] ->
                    to_json(TypeInfo, SingleMember, Data, Config);
                [_ | _] ->
                    union(fun to_json/4, TypeInfo, Type, Data, Config);
                [] ->
                    AllRecTags = lists:uniq(
                        lists:append([Ts || {_Idx, {_FN, _A2M, Ts}} <- Entries])
                    ),
                    {error, [
                        sp_error:type_mismatch(Type, Data, #{allowed_values => AllRecTags})
                    ]}
            end;
        #{} ->
            {error, [sp_error:type_mismatch(Type, Data)]}
    end.

-spec disc_from_json(spectra:type_info(), #sp_union{}, json:decode_value(), spectra:sp_config()) ->
    {ok, dynamic()} | {error, [spectra:error()]}.
disc_from_json(TypeInfo, Type, Json, Config) ->
    #{
        mode := Mode,
        property := PropName,
        missing_types := MissingTypes,
        allowed_tags := AllowedTags,
        decode_map := DecodeMap
    } = resolve_discriminator(TypeInfo, Type, Config),
    case
        MissingTypes =/= [] andalso (Json =:= null orelse Json =:= undefined orelse Json =:= nil)
    of
        true ->
            try_missing_members(fun do_from_json/4, TypeInfo, Type, MissingTypes, Json, Config);
        false when is_map(Json) ->
            case Json of
                #{PropName := TagValue} ->
                    case DecodeMap of
                        #{TagValue := Member} ->
                            MemberJson =
                                case Mode of
                                    field -> Json;
                                    injected -> maps:remove(PropName, Json)
                                end,
                            do_from_json(TypeInfo, Member, MemberJson, Config);
                        #{} ->
                            {error, [
                                sp_error:append_location(
                                    sp_error:type_mismatch(Type, TagValue, #{
                                        allowed_values => AllowedTags
                                    }),
                                    PropName
                                )
                            ]}
                    end;
                #{} ->
                    {error, [sp_error:missing_data(Type, Json, [PropName])]}
            end;
        false ->
            {error, [sp_error:type_mismatch(Type, Json)]}
    end.

-spec try_missing_members(
    fun(
        (spectra:type_info(), spectra:sp_type(), dynamic(), spectra:sp_config()) ->
            {ok, dynamic()} | {error, [spectra:error()]}
    ),
    spectra:type_info(),
    #sp_union{},
    [spectra:sp_type()],
    dynamic(),
    spectra:sp_config()
) ->
    {ok, dynamic()} | {error, [spectra:error()]}.
try_missing_members(Fun, TypeInfo, Type, MissingTypes, Value, Config) ->
    case do_first(Fun, TypeInfo, MissingTypes, Value, Config, []) of
        {ok, _} = Ok -> Ok;
        {error, _} -> {error, [sp_error:type_mismatch(Type, Value)]}
    end.

-spec resolve_discriminator(spectra:type_info(), #sp_union{}, spectra:sp_config()) ->
    spectra_discriminator:runtime_info().
resolve_discriminator(TypeInfo, Type, Config) ->
    case spectra_discriminator:resolve(TypeInfo, Type, Config) of
        {ok, Info} -> Info;
        {error, Reason} -> erlang:error({invalid_discriminator, Reason})
    end.

%% A union of only literals is an enum: one mismatch listing the allowed values
%% says more than one literal mismatch per member.
union_error(#sp_union{types = Types} = T, Json, UnionErrors) ->
    case lists:all(fun(Type) -> is_record(Type, sp_literal) end, Types) of
        true ->
            AllowedValues = lists:map(fun literal_json_value/1, Types),
            sp_error:type_mismatch(T, Json, #{allowed_values => AllowedValues});
        false ->
            sp_error:no_match(T, Json, UnionErrors)
    end.

literal_json_value(#sp_literal{value = Value}) when Value =:= nil orelse Value =:= undefined ->
    null;
literal_json_value(#sp_literal{value = Value}) when is_boolean(Value) ->
    Value;
literal_json_value(#sp_literal{value = Value, binary_value = BinaryValue}) when is_atom(Value) ->
    BinaryValue;
literal_json_value(#sp_literal{value = Value}) ->
    Value.

do_first(_Fun, _TypeInfo, [], _Json, _Config, Errors) ->
    {error, lists:reverse(Errors)};
do_first(Fun, TypeInfo, [Type | Rest], Json, Config, ErrorsAcc) ->
    case Fun(TypeInfo, Type, Json, Config) of
        {ok, Result} ->
            {ok, Result};
        {error, Errors} ->
            do_first(Fun, TypeInfo, Rest, Json, Config, [{Type, Errors} | ErrorsAcc])
    end.

-spec map_from_json(
    spectra:type_info(),
    #sp_map{},
    json:decode_value(),
    spectra:sp_config()
) ->
    {ok, #{json:encode_value() => json:encode_value()}}
    | {error, [spectra:error()]}.
map_from_json(
    TypeInfo,
    #sp_map{fields = MapFieldType, struct_name = StructName, meta = Meta} = MapType,
    Json,
    Config
) when
    is_map(Json)
->
    ok = spectra_abstract_code:assert_unique_field_names(Meta),
    %% Raises for a required `__struct__`. An optional one stays, so that it is
    %% rejected below when it is in the JSON.
    _ = spectra_util:drop_struct_field(MapType),
    Defaults =
        case StructName of
            undefined -> undefined;
            _ -> StructName:'__struct__'()
        end,
    %% Phase 1: Process all literal fields, tracking consumed keys
    {LiteralFields, TypedFields} = lists:partition(
        fun
            (#literal_map_field{}) -> true;
            (_) -> false
        end,
        MapFieldType
    ),

    BuildResult = fun(AllFields) ->
        Decoded = maps:from_list(AllFields),
        case Defaults of
            undefined -> {ok, Decoded};
            _ -> {ok, maps:merge(Defaults, Decoded)}
        end
    end,
    case
        spectra_util:fold_until_error(
            fun map_literal_field_from_json/3,
            {TypeInfo, Json, Defaults, Config},
            {[], []},
            LiteralFields
        )
    of
        {ok, {LiteralMapFields, ConsumedKeys}} ->
            case TypedFields of
                [] ->
                    case check_unknown_fields_map(MapType, ConsumedKeys, Json, Config) of
                        ok -> BuildResult(LiteralMapFields);
                        {error, _} = Err -> Err
                    end;
                _ ->
                    %% Phase 2: Process typed fields with remaining JSON entries
                    LiteralNames = #{N => true || #literal_map_field{name = N} <- LiteralFields},
                    RemainingJsonList = maps:to_list(maps:without(ConsumedKeys, Json)),
                    case
                        spectra_util:fold_until_error(
                            fun map_typed_field_from_json/3,
                            {TypeInfo, LiteralNames, Config},
                            {[], RemainingJsonList},
                            TypedFields
                        )
                    of
                        {ok, {TypedMapFields, FinalRemainingJsonList}} ->
                            case
                                check_unknown_fields_list(MapType, FinalRemainingJsonList, Config)
                            of
                                ok -> BuildResult(TypedMapFields ++ LiteralMapFields);
                                {error, _} = Err -> Err
                            end;
                        {error, _} = Err ->
                            Err
                    end
            end;
        {error, _} = Err ->
            Err
    end;
map_from_json(_TypeInfo, #sp_map{meta = Meta} = MapType, Json, _Config) ->
    ok = spectra_abstract_code:assert_unique_field_names(Meta),
    %% Return error when Json is not a map
    {error, [sp_error:type_mismatch(MapType, Json)]}.

-spec map_literal_field_from_json(
    {spectra:type_info(), map(), undefined | map(), spectra:sp_config()},
    #literal_map_field{},
    {[{atom() | integer(), dynamic()}], [binary()]}
) ->
    {ok, {[{atom() | integer(), dynamic()}], [binary()]}} | {error, [spectra:error()]}.
map_literal_field_from_json(
    {_TypeInfo, Json, _Defaults, _Config},
    #literal_map_field{
        kind = assoc,
        name = '__struct__',
        binary_name = BinaryName,
        val_type = FieldType
    },
    {FieldsAcc, ConsumedKeys}
) ->
    case Json of
        #{BinaryName := FieldData} ->
            {error, [
                sp_error:append_location(
                    sp_error:type_mismatch(FieldType, FieldData, #{
                        message => <<"reserved key">>
                    }),
                    '__struct__'
                )
            ]};
        #{} ->
            {ok, {FieldsAcc, ConsumedKeys}}
    end;
map_literal_field_from_json(
    {TypeInfo, Json, Defaults, Config},
    #literal_map_field{
        kind = Kind,
        name = FieldName,
        binary_name = BinaryName,
        val_type = FieldType,
        missing = Missing
    } =
        Type,
    {FieldsAcc, ConsumedKeys}
) ->
    case Json of
        #{BinaryName := FieldData} ->
            case do_from_json(TypeInfo, FieldType, FieldData, Config) of
                {ok, FieldJson} ->
                    {ok, {[{FieldName, FieldJson} | FieldsAcc], [BinaryName | ConsumedKeys]}};
                {error, Errs} ->
                    {error, append_error_location(Errs, FieldName)}
            end;
        #{} ->
            case Kind of
                assoc ->
                    {ok, {FieldsAcc, ConsumedKeys}};
                exact ->
                    case can_be_missing(Missing, TypeInfo, FieldType, Config) of
                        {true, MissingValue} when Defaults =:= undefined ->
                            {ok, {[{FieldName, MissingValue} | FieldsAcc], ConsumedKeys}};
                        {true, _} ->
                            {ok, {FieldsAcc, ConsumedKeys}};
                        false ->
                            case struct_default_value(Defaults, FieldName) of
                                {ok, _} ->
                                    {ok, {FieldsAcc, ConsumedKeys}};
                                error ->
                                    Remainder = maps:without(ConsumedKeys, Json),
                                    {error, [sp_error:missing_data(Type, Remainder, [FieldName])]}
                            end
                    end
            end
    end.

-spec map_typed_field_from_json(
    {spectra:type_info(), #{atom() | integer() => true}, spectra:sp_config()},
    #typed_map_field{},
    {[{dynamic(), dynamic()}], [{binary(), json:decode_value()}]}
) ->
    {ok, {[{dynamic(), dynamic()}], [{binary(), json:decode_value()}]}}
    | {error, [spectra:error()]}.
map_typed_field_from_json(
    {TypeInfo, LiteralNames, Config},
    #typed_map_field{kind = assoc, key_type = KeyType, val_type = ValueType},
    {FieldsAcc, CurrentRemainingJsonList}
) ->
    case
        map_field_type_from_json_list(
            TypeInfo, LiteralNames, KeyType, ValueType, CurrentRemainingJsonList, Config
        )
    of
        {ok, {NewFields, NextRemainingJsonList}} ->
            {ok, {NewFields ++ FieldsAcc, NextRemainingJsonList}};
        {error, Reason} ->
            {error, Reason}
    end;
map_typed_field_from_json(
    {TypeInfo, LiteralNames, Config},
    #typed_map_field{kind = exact, key_type = KeyType, val_type = ValueType} = Type,
    {FieldsAcc, CurrentRemainingJsonList}
) ->
    case
        map_field_type_from_json_list(
            TypeInfo, LiteralNames, KeyType, ValueType, CurrentRemainingJsonList, Config
        )
    of
        {ok, {NewFields, NextRemainingJsonList}} ->
            case NewFields of
                [] ->
                    Remainder = maps:from_list(CurrentRemainingJsonList),
                    {error, [sp_error:not_matched_fields(Type, Remainder)]};
                _ ->
                    {ok, {NewFields ++ FieldsAcc, NextRemainingJsonList}}
            end;
        {error, _} = Err ->
            Err
    end.

-spec field_default_value(#sp_rec_field{}) -> term().
field_default_value(#sp_rec_field{default = {value, V}}) -> V;
field_default_value(#sp_rec_field{default = undefined}) -> undefined.

-spec struct_default_value(undefined | map(), atom() | integer()) -> {ok, term()} | error.
struct_default_value(undefined, _FieldName) ->
    error;
struct_default_value(Defaults, FieldName) ->
    case Defaults of
        #{FieldName := V} when V =/= nil, V =/= undefined -> {ok, V};
        #{} -> error
    end.

-spec append_error_location([spectra:error()], atom() | integer()) -> [spectra:error()].
append_error_location(Errors, FieldName) ->
    lists:map(fun(Err) -> sp_error:append_location(Err, FieldName) end, Errors).

map_field_type_from_json_list(TypeInfo, LiteralNames, KeyType, ValueType, JsonList, Config) ->
    spectra_util:fold_until_error(
        fun({Key, Value}, {FieldsAcc, RemainingAcc}) ->
            case from_json_map_key(TypeInfo, KeyType, Key, Config) of
                %% Untrusted JSON must never be able to inject keys that Elixir uses to
                %% mark structs, exceptions and Ecto metadata through an atom key type.
                {ok, ReservedKey} when
                    ReservedKey =:= '__struct__';
                    ReservedKey =:= '__exception__';
                    ReservedKey =:= '__meta__'
                ->
                    {error, [
                        sp_error:type_mismatch(KeyType, Key, #{message => <<"reserved key">>})
                    ]};
                %% A renamed literal field's original Erlang key must not bypass its type check
                %% via a typed atom key branch.
                {ok, KeyJson} when is_map_key(KeyJson, LiteralNames) ->
                    {ok, {FieldsAcc, [{Key, Value} | RemainingAcc]}};
                {ok, KeyJson} ->
                    case do_from_json(TypeInfo, ValueType, Value, Config) of
                        {ok, ValueJson} ->
                            {ok, {
                                [{KeyJson, ValueJson} | FieldsAcc],
                                RemainingAcc
                            }};
                        {error, Errs} ->
                            Errs2 =
                                lists:map(
                                    fun(Err) ->
                                        sp_error:append_location(Err, Key)
                                    end,
                                    Errs
                                ),
                            {error, Errs2}
                    end;
                {error, _Errs} ->
                    {ok, {FieldsAcc, [{Key, Value} | RemainingAcc]}}
            end
        end,
        {[], []},
        JsonList
    ).

-spec from_json_map_key(
    TypeInfo :: spectra:type_info(),
    KeyType :: spectra:sp_type(),
    Key :: json:decode_value(),
    Config :: spectra:sp_config()
) ->
    {ok, dynamic()} | {error, [spectra:error()]}.
from_json_map_key(TypeInfo, #sp_user_type_ref{} = Ref, Key, Config) ->
    Module = spectra_type_info:get_module(TypeInfo),
    case spectra_codec:try_codec_decode(json, TypeInfo, Module, type_ref(Ref), Ref, Key, Config) of
        continue ->
            {RefTypeInfo, Type} = resolve_ref(TypeInfo, Ref, Config),
            from_json_map_key(RefTypeInfo, Type, Key, Config);
        Result ->
            Result
    end;
from_json_map_key(TypeInfo, #sp_remote_type{mfargs = {Module, _, _}} = Ref, Key, Config) ->
    case spectra_codec:try_codec_decode(json, TypeInfo, Module, type_ref(Ref), Ref, Key, Config) of
        continue ->
            {RefTypeInfo, Type} = resolve_ref(TypeInfo, Ref, Config),
            from_json_map_key(RefTypeInfo, Type, Key, Config);
        Result ->
            Result
    end;
from_json_map_key(_TypeInfo, #sp_literal{value = Literal}, Literal, _Config) ->
    {ok, Literal};
from_json_map_key(
    _TypeInfo, #sp_literal{value = Literal, binary_value = BinaryLiteral}, Key, _Config
) when Literal =/= [], Key =:= BinaryLiteral ->
    {ok, Literal};
from_json_map_key(_TypeInfo, #sp_literal{} = Type, Key, _Config) ->
    {error, [sp_error:type_mismatch(Type, Key)]};
from_json_map_key(TypeInfo, #sp_union{} = Type, Key, Config) ->
    union(fun from_json_map_key/4, TypeInfo, Type, Key, Config);
from_json_map_key(TypeInfo, KeyType, Key, Config) ->
    do_from_json(TypeInfo, KeyType, Key, Config).

-spec record_from_json(
    TypeInfo :: spectra:type_info(),
    RecordType :: #sp_rec{},
    Json :: json:decode_value(),
    TypeArgs :: [spectra:record_field_arg()],
    Config :: spectra:sp_config()
) ->
    {ok, dynamic()} | {error, [spectra:error()]}.
record_from_json(
    TypeInfo, #sp_rec{meta = Meta} = ARec, Json, TypeArgs, Config
) ->
    ok = spectra_abstract_code:assert_unique_field_names(Meta),
    RecordInfo = spectra_util:record_replace_vars(ARec#sp_rec.fields, TypeArgs),
    NewRec = ARec#sp_rec{fields = RecordInfo},
    do_record_from_json(TypeInfo, NewRec, Json, Config).

-spec do_record_from_json(
    TypeInfo :: spectra:type_info(),
    #sp_rec{},
    Json :: json:decode_value(),
    Config :: spectra:sp_config()
) ->
    {ok, dynamic()} | {error, [spectra:error()]}.
do_record_from_json(
    TypeInfo,
    #sp_rec{name = RecordName, fields = RecordInfo, meta = Meta} = RecType,
    Json,
    Config
) when
    is_map(Json)
->
    Only = maps:get(only, Meta, all),
    Fun = fun(
        #sp_rec_field{
            name = FieldName, binary_name = BinaryName, type = FieldType, missing = Missing
        } = Type,
        {FieldsAcc, ConsumedFields}
    ) ->
        IsIncluded = Only =:= all orelse lists:member(FieldName, Only),
        case IsIncluded of
            false ->
                {ok, {[field_default_value(Type) | FieldsAcc], ConsumedFields}};
            true ->
                case Json of
                    #{BinaryName := RecordFieldData} ->
                        case do_from_json(TypeInfo, FieldType, RecordFieldData, Config) of
                            {ok, FieldJson} ->
                                {ok, {[FieldJson | FieldsAcc], [BinaryName | ConsumedFields]}};
                            {error, Errs} ->
                                Errs2 =
                                    lists:map(
                                        fun(Err) -> sp_error:append_location(Err, FieldName) end,
                                        Errs
                                    ),
                                {error, Errs2}
                        end;
                    #{} ->
                        case can_be_missing(Missing, TypeInfo, FieldType, Config) of
                            {true, MissingValue} ->
                                {ok, {[MissingValue | FieldsAcc], ConsumedFields}};
                            false ->
                                RemainingJson = maps:without(ConsumedFields, Json),
                                {error, [sp_error:missing_data(Type, RemainingJson, [FieldName])]}
                        end
                end
        end
    end,
    case spectra_util:fold_until_error(Fun, {[], []}, RecordInfo) of
        {ok, {Fields, ConsumedFields}} ->
            case check_unknown_fields_map(RecType, ConsumedFields, Json, Config) of
                ok -> {ok, list_to_tuple([RecordName | lists:reverse(Fields)])};
                {error, _} = Err -> Err
            end;
        {error, Errs} ->
            {error, Errs}
    end;
do_record_from_json(_TypeInfo, Type, Json, _Config) ->
    {error, [sp_error:type_mismatch(Type, Json)]}.

-spec check_unknown_fields_map(
    #sp_rec{} | #sp_map{},
    [binary()],
    #{binary() => json:decode_value()},
    spectra:sp_config()
) -> ok | {error, [spectra:error()]}.
check_unknown_fields_map(_Type, _ConsumedKeys, _Json, #sp_config{unknown_fields = ignore}) ->
    ok;
check_unknown_fields_map(
    Type, ConsumedKeys, Json, #sp_config{unknown_fields = reject} = Config
) ->
    case all_keys_consumed(Type, ConsumedKeys, Json) of
        true ->
            ok;
        false ->
            check_unknown_fields_list(
                Type, maps:to_list(maps:without(ConsumedKeys, Json)), Config
            )
    end.

-spec all_keys_consumed(
    #sp_rec{} | #sp_map{},
    [binary()],
    #{binary() => json:decode_value()}
) -> boolean().
all_keys_consumed(#sp_rec{}, ConsumedKeys, Json) ->
    map_size(Json) =:= length(ConsumedKeys);
all_keys_consumed(#sp_map{}, ConsumedKeys, Json) ->
    Len = length(ConsumedKeys),
    map_size(Json) =:= Len andalso all_distinct(ConsumedKeys, Len).

-spec all_distinct([binary()], non_neg_integer()) -> boolean().
all_distinct(List, Len) when Len =< 16 ->
    no_duplicates(List);
all_distinct(List, Len) ->
    length(lists:usort(List)) =:= Len.

-spec no_duplicates([binary()]) -> boolean().
no_duplicates([]) ->
    true;
no_duplicates([H | T]) ->
    not lists:member(H, T) andalso no_duplicates(T).

-spec check_unknown_fields_list(
    #sp_rec{} | #sp_map{},
    [{binary(), json:decode_value()}],
    spectra:sp_config()
) -> ok | {error, [spectra:error()]}.
check_unknown_fields_list(_Type, _RemainingList, #sp_config{unknown_fields = ignore}) ->
    ok;
check_unknown_fields_list(_Type, [], _Config) ->
    ok;
check_unknown_fields_list(Type, RemainingList, #sp_config{unknown_fields = reject}) ->
    Errors = [
        sp_error:unknown_field(Type, Value, [Key])
     || {Key, Value} <- lists:sort(RemainingList)
    ],
    {error, Errors}.
