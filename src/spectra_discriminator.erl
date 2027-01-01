-module(spectra_discriminator).

-include("../include/spectra_internal.hrl").

-export([resolve/3, resolve_openapi/3, format_reason/1]).

-export_type([
    runtime_info/0,
    field_runtime_info/0,
    injected_runtime_info/0,
    openapi_info/0,
    openapi_member/0,
    error_reason/0
]).

-type openapi_member() :: {TagBin :: binary(), module(), spectra:sp_type_reference()}.
-type openapi_info() :: #{
    mode := field | injected,
    property := binary(),
    missing_types := [spectra:sp_type()],
    members := [openapi_member()]
}.
-type encode_atom_map() :: #{atom() => spectra:sp_type()}.
-type encode_map_entry() :: {encode_atom_map(), [binary()]}.
-type encode_record_slot() :: {atom(), encode_atom_map(), [binary()]}.
-type encode_record_index_map() :: #{pos_integer() => encode_record_slot()}.
-type field_runtime_info() :: #{
    mode := field,
    property := binary(),
    missing_types := [spectra:sp_type()],
    allowed_tags := [binary()],
    non_missing_members := [spectra:sp_type()],
    decode_map := #{binary() => spectra:sp_type()},
    encode_maps := #{atom() | integer() => encode_map_entry()},
    encode_records := #{{atom(), pos_integer()} => encode_record_index_map()}
}.
-type injected_runtime_info() :: #{
    mode := injected,
    property := binary(),
    missing_types := [spectra:sp_type()],
    allowed_tags := [binary()],
    tagged_members := [{binary(), spectra:sp_type()}],
    decode_map := #{binary() => spectra:sp_type()},
    encode_records := #{{atom(), pos_integer()} => {binary(), spectra:sp_type()}},
    encode_structs := #{atom() => {binary(), spectra:sp_type()}}
}.
-type runtime_info() :: field_runtime_info() | injected_runtime_info().
-type error_reason() ::
    {invalid_config, term()}
    | {empty_union, binary()}
    | {member_not_named_ref, binary(), spectra:sp_type()}
    | {member_ref_has_transforms, binary(), spectra:sp_type()}
    | {member_uses_codec, binary(), spectra:sp_type()}
    | {member_not_object, binary(), spectra:sp_type()}
    | {member_not_record, binary(), spectra:sp_type()}
    | {member_not_struct, binary(), spectra:sp_type()}
    | {member_not_record_or_struct, binary(), spectra:sp_type()}
    | {missing_property, binary(), spectra:sp_type()}
    | {optional_property, binary(), spectra:sp_type()}
    | {non_literal_property, binary(), spectra:sp_type(), spectra:sp_type()}
    | {property_collision, binary(), spectra:sp_type()}
    | {duplicate_record_or_struct, binary(), {atom(), pos_integer()} | atom(), spectra:sp_type(),
        spectra:sp_type()}
    | {unused_mapping_entry, binary(), binary(), spectra:discriminator_mapping_target()}
    | {ambiguous_mapping_target, binary(), binary(), spectra:discriminator_mapping_target()}
    | {duplicate_mapping_target, binary(), spectra:discriminator_mapping_target(), binary(),
        binary()}
    | {unmapped_member, binary(), spectra:sp_type()}
    | {duplicate_tag, binary(), binary(), spectra:sp_type(), spectra:sp_type()}
    | {member_encoded_to_non_object, binary(), spectra:sp_type()}.

-type named_ref() :: undefined | {module(), spectra:sp_type_reference()}.
-type deps() :: #{module() => true}.
-type visited_key() :: {module(), {type, atom(), arity()}, [spectra:sp_type()]}.
-type visited() :: #{visited_key() => true}.
-type runtime_obj_key() :: {record, {atom(), pos_integer()}} | {struct, atom()}.

-type extracted_field_member() ::
    {map, atom() | integer(), atom(), binary(), spectra:sp_type(), named_ref()}
    | {record, atom(), pos_integer(), pos_integer(), atom(), atom(), binary(), spectra:sp_type(),
        named_ref()}.

-type extracted_injected_member() ::
    {
        pos_integer(),
        runtime_obj_key(),
        module(),
        binary(),
        spectra:sp_type(),
        named_ref()
    }.

-doc """
Resolves and validates a discriminated `#sp_union{}` for runtime JSON dispatch
and standalone JSON Schema generation.
""".
-spec resolve(spectra:type_info(), #sp_union{}, spectra:sp_config()) ->
    {ok, runtime_info()} | {error, error_reason()}.
resolve(TypeInfo, #sp_union{} = Union, Config) ->
    resolve_with_mode(runtime, TypeInfo, Union, Config).

-doc """
Resolves and validates a discriminated `#sp_union{}` for OpenAPI 3.1 output.
Every non-missing member must be an unparameterized named type or record
reference without alias-site `only` or `field_aliases` transforms.
""".
-spec resolve_openapi(spectra:type_info(), #sp_union{}, spectra:sp_config()) ->
    {ok, openapi_info()} | {error, error_reason()}.
resolve_openapi(TypeInfo, #sp_union{} = Union, Config) ->
    resolve_with_mode(openapi, TypeInfo, Union, Config).

-spec resolve_with_mode(
    runtime | openapi, spectra:type_info(), #sp_union{}, spectra:sp_config()
) ->
    {ok, dynamic()} | {error, error_reason()}.
resolve_with_mode(Mode, TypeInfo, #sp_union{meta = Meta} = Union, Config) ->
    case Meta of
        #{discriminator := Disc} ->
            case spectra_abstract_code:validate_discriminator_config(Disc) of
                {ok, Property, Source} ->
                    resolve_cached(Mode, Property, Source, TypeInfo, Union, Config);
                error ->
                    {error, {invalid_config, Disc}}
            end;
        #{} ->
            {error, {invalid_config, undefined}}
    end.

-spec resolve_cached(
    runtime | openapi,
    binary(),
    spectra:discriminator_source(),
    spectra:type_info(),
    #sp_union{},
    spectra:sp_config()
) ->
    {ok, dynamic()} | {error, error_reason()}.
resolve_cached(Mode, Property, Source, TypeInfo, Union, Config) ->
    case cache_key(Mode, TypeInfo, Union, Config) of
        none ->
            strip_deps(compute_info(Mode, Property, Source, TypeInfo, Union, Config));
        Key ->
            resolve_local(Mode, Key, Property, Source, TypeInfo, Union, Config)
    end.

-spec resolve_persistent(
    term(),
    runtime | openapi,
    term(),
    binary(),
    spectra:discriminator_source(),
    spectra:type_info(),
    #sp_union{},
    spectra:sp_config()
) -> {ok, dynamic()} | {error, error_reason()}.
resolve_persistent(EpochBefore, Mode, Key, Property, Source, TypeInfo, Union, Config) ->
    case spectra_module_types:get_persistent_discriminator(Key) of
        {ok, {CachedInfo, _Deps}} ->
            {ok, CachedInfo};
        error ->
            case compute_info(Mode, Property, Source, TypeInfo, Union, Config) of
                {ok, Info, Deps} ->
                    case spectra_module_types:clear_epoch() of
                        EpochBefore ->
                            ok = spectra_module_types:put_persistent_discriminator(
                                Key, {Info, Deps}
                            ),
                            case spectra_module_types:clear_epoch() of
                                EpochBefore ->
                                    ok;
                                _ ->
                                    spectra_module_types:erase_persistent_discriminator(Key)
                            end;
                        _ ->
                            ok
                    end,
                    {ok, Info};
                {error, _} = Err ->
                    Err
            end
    end.

%% The per-call cache comes first also in persistent mode: comparing TypeInfo with
%% the persistent copy is slow when the caller passed its own type_info().
-spec resolve_local(
    runtime | openapi,
    term(),
    binary(),
    spectra:discriminator_source(),
    spectra:type_info(),
    #sp_union{},
    spectra:sp_config()
) -> {ok, dynamic()} | {error, error_reason()}.
resolve_local(Mode, Key, Property, Source, TypeInfo, Union, Config) ->
    case spectra_module_types:is_discriminator_cache_active() of
        false ->
            resolve_uncached(Mode, Key, Property, Source, TypeInfo, Union, Config);
        true ->
            case spectra_module_types:get_discriminator_cache() of
                #{Key := {CachedTI, CachedInfo}} when CachedTI =:= TypeInfo ->
                    {ok, CachedInfo};
                #{} ->
                    case resolve_uncached(Mode, Key, Property, Source, TypeInfo, Union, Config) of
                        {ok, Info} ->
                            FreshCache = spectra_module_types:get_discriminator_cache(),
                            ok = spectra_module_types:put_discriminator_cache(
                                FreshCache#{Key => {TypeInfo, Info}}
                            ),
                            {ok, Info};
                        {error, _} = Err ->
                            Err
                    end
            end
    end.

-spec resolve_uncached(
    runtime | openapi,
    term(),
    binary(),
    spectra:discriminator_source(),
    spectra:type_info(),
    #sp_union{},
    spectra:sp_config()
) -> {ok, dynamic()} | {error, error_reason()}.
resolve_uncached(Mode, Key, Property, Source, TypeInfo, Union, Config) ->
    Mod = spectra_type_info:get_module(TypeInfo),
    %% Read before is_persistent/2, so that a clear/1 after that check is noticed
    Epoch = spectra_module_types:clear_epoch(),
    case
        Config#sp_config.module_types_cache =:= persistent andalso
            spectra_module_types:is_persistent(Mod, TypeInfo)
    of
        true ->
            resolve_persistent(Epoch, Mode, Key, Property, Source, TypeInfo, Union, Config);
        false ->
            strip_deps(compute_info(Mode, Property, Source, TypeInfo, Union, Config))
    end.

-spec strip_deps({ok, dynamic(), deps()} | {error, error_reason()}) ->
    {ok, dynamic()} | {error, error_reason()}.
strip_deps({ok, Info, _Deps}) -> {ok, Info};
strip_deps({error, _} = Err) -> Err.

-spec cache_key(
    runtime | openapi, spectra:type_info(), #sp_union{}, spectra:sp_config()
) ->
    none
    | {
        runtime | openapi,
        module(),
        #sp_union{},
        #{spectra:codec_key() => module()},
        spectra:field_case()
    }.
cache_key(
    Mode,
    TypeInfo,
    #sp_union{meta = #{name := _}} = Union,
    #sp_config{
        module_types_cache = CacheMode,
        field_case = FieldCase
    } = Config
) when
    CacheMode =:= local; CacheMode =:= persistent
->
    case CacheMode =:= persistent orelse spectra_module_types:is_discriminator_cache_active() of
        true ->
            {Mode, spectra_type_info:get_module(TypeInfo), Union, Config#sp_config.codecs,
                FieldCase};
        false ->
            none
    end;
cache_key(_Mode, _TypeInfo, _Union, _Config) ->
    none.

-spec compute_info(
    runtime | openapi,
    binary(),
    spectra:discriminator_source(),
    spectra:type_info(),
    #sp_union{},
    spectra:sp_config()
) ->
    {ok, dynamic(), deps()} | {error, error_reason()}.
compute_info(Mode, Property, Source, TypeInfo, #sp_union{types = Types}, Config) ->
    InitDeps = #{spectra_type_info:get_module(TypeInfo) => true},
    {MissingTypes, ObjectMembers, Deps1} = partition_missing(
        TypeInfo, Types, Config, InitDeps
    ),
    case ObjectMembers of
        [] ->
            {error, {empty_union, Property}};
        [_ | _] when Source =:= field ->
            compute_field_info(
                Mode, Property, TypeInfo, MissingTypes, ObjectMembers, Config, Deps1
            );
        [_ | _] ->
            compute_injected_info(
                Mode, Property, Source, TypeInfo, MissingTypes, ObjectMembers, Config, Deps1
            )
    end.

-spec partition_missing(spectra:type_info(), [spectra:sp_type()], spectra:sp_config(), deps()) ->
    {[spectra:sp_type()], [spectra:sp_type()], deps()}.
partition_missing(TypeInfo, Types, Config, Deps0) ->
    {MissingRev, ObjectsRev, Deps} = lists:foldl(
        fun(T, {M, O, D0}) ->
            case is_missing_type(TypeInfo, T, Config, #{}, D0) of
                {true, D1} -> {[T | M], O, D1};
                {false, D1} -> {M, [T | O], D1}
            end
        end,
        {[], [], Deps0},
        Types
    ),
    {lists:reverse(MissingRev), lists:reverse(ObjectsRev), Deps}.

-spec compute_field_info(
    runtime | openapi,
    binary(),
    spectra:type_info(),
    [spectra:sp_type()],
    [spectra:sp_type()],
    spectra:sp_config(),
    deps()
) -> {ok, field_runtime_info() | openapi_info(), deps()} | {error, error_reason()}.
compute_field_info(Mode, Property, TypeInfo, MissingTypes, ObjectMembers, Config, Deps0) ->
    case extract_field_members(Mode, Property, TypeInfo, ObjectMembers, Config, Deps0, []) of
        {error, _} = Err ->
            Err;
        {ok, Extracted, Deps1} ->
            case
                check_distinct_tags(
                    Property, [{B, M} || E <- Extracted, {B, M} <- [field_entry_tag_member(E)]], #{}
                )
            of
                {error, _} = Err ->
                    Err;
                ok ->
                    {ok, build_field_info(Mode, Property, MissingTypes, ObjectMembers, Extracted),
                        Deps1}
            end
    end.

-spec compute_injected_info(
    runtime | openapi,
    binary(),
    record_name | struct_name | #{binary() => spectra:discriminator_mapping_target()},
    spectra:type_info(),
    [spectra:sp_type()],
    [spectra:sp_type()],
    spectra:sp_config(),
    deps()
) -> {ok, injected_runtime_info() | openapi_info(), deps()} | {error, error_reason()}.
compute_injected_info(Mode, Property, Source, TypeInfo, MissingTypes, ObjectMembers, Config, Deps0) ->
    case
        extract_injected_members(
            Mode, Property, Source, TypeInfo, ObjectMembers, 1, Config, Deps0, []
        )
    of
        {error, _} = Err ->
            Err;
        {ok, Extracted, Deps1} ->
            case check_distinct_runtime_keys(Property, Extracted, #{}) of
                {error, _} = Err ->
                    Err;
                ok ->
                    case assign_injected_tags(Property, Source, TypeInfo, Extracted) of
                        {error, _} = Err ->
                            Err;
                        {ok, TaggedEntries} ->
                            TagPairs = [
                                {Bin, Member}
                             || {_, _, _, Bin, Member, _} <- TaggedEntries
                            ],
                            case check_distinct_tags(Property, TagPairs, #{}) of
                                {error, _} = Err ->
                                    Err;
                                ok ->
                                    {ok,
                                        build_injected_info(
                                            Mode, Property, MissingTypes, TaggedEntries
                                        ),
                                        Deps1}
                            end
                    end
            end
    end.

-spec extract_field_members(
    runtime | openapi,
    binary(),
    spectra:type_info(),
    [spectra:sp_type()],
    spectra:sp_config(),
    deps(),
    [extracted_field_member()]
) -> {ok, [extracted_field_member()], deps()} | {error, error_reason()}.
extract_field_members(_Mode, _Property, _TypeInfo, [], _Config, Deps, Acc) ->
    {ok, lists:reverse(Acc), Deps};
extract_field_members(Mode, Property, TypeInfo, [Member | Rest], Config, Deps0, Acc) ->
    case named_ref_for_mode(Mode, Property, TypeInfo, Member) of
        {error, _} = Err ->
            Err;
        {ok, MaybeNamedRef} ->
            case resolve_to_object(TypeInfo, Member, Member, Property, Config, #{}, Deps0) of
                {error, _} = Err ->
                    Err;
                {ok, ObjTI, Obj, Deps1} ->
                    case
                        extract_object_tag(
                            ObjTI, Obj, Member, MaybeNamedRef, Property, Config, Deps1
                        )
                    of
                        {ok, Extracted, Deps2} ->
                            extract_field_members(
                                Mode, Property, TypeInfo, Rest, Config, Deps2, [Extracted | Acc]
                            );
                        {error, _} = Err ->
                            Err
                    end
            end
    end.

-spec extract_injected_members(
    runtime | openapi,
    binary(),
    record_name | struct_name | #{binary() => spectra:discriminator_mapping_target()},
    spectra:type_info(),
    [spectra:sp_type()],
    pos_integer(),
    spectra:sp_config(),
    deps(),
    [extracted_injected_member()]
) -> {ok, [extracted_injected_member()], deps()} | {error, error_reason()}.
extract_injected_members(_Mode, _Property, _Source, _TypeInfo, [], _Idx, _Config, Deps, Acc) ->
    {ok, lists:reverse(Acc), Deps};
extract_injected_members(
    Mode, Property, Source, TypeInfo, [Member | Rest], Idx, Config, Deps0, Acc
) ->
    case named_ref_for_mode(Mode, Property, TypeInfo, Member) of
        {error, _} = Err ->
            Err;
        {ok, MaybeNamedRef} ->
            case resolve_to_object(TypeInfo, Member, Member, Property, Config, #{}, Deps0) of
                {error, _} = Err ->
                    Err;
                {ok, ObjTI, Obj, Deps1} ->
                    ObjMod = spectra_type_info:get_module(ObjTI),
                    case validate_injected_object(Source, Property, Obj, Member) of
                        {ok, RuntimeKey, DefaultTag} ->
                            Entry = {Idx, RuntimeKey, ObjMod, DefaultTag, Member, MaybeNamedRef},
                            extract_injected_members(
                                Mode,
                                Property,
                                Source,
                                TypeInfo,
                                Rest,
                                Idx + 1,
                                Config,
                                Deps1,
                                [Entry | Acc]
                            );
                        {error, _} = Err ->
                            Err
                    end
            end
    end.

-spec validate_injected_object(
    record_name | struct_name | map(), binary(), #sp_map{} | #sp_rec{}, spectra:sp_type()
) -> {ok, runtime_obj_key(), binary()} | {error, error_reason()}.
validate_injected_object(
    record_name,
    Property,
    #sp_rec{name = RecName, arity = Arity, fields = Fields, meta = Meta},
    OrigMember
) ->
    case rec_has_property(Property, Fields, Meta) of
        true ->
            {error, {property_collision, Property, OrigMember}};
        false ->
            {ok, {record, {RecName, Arity}}, atom_to_binary(RecName, utf8)}
    end;
validate_injected_object(record_name, Property, #sp_map{}, OrigMember) ->
    {error, {member_not_record, Property, OrigMember}};
validate_injected_object(
    struct_name, Property, #sp_map{struct_name = StructName, fields = Fields}, OrigMember
) when StructName =/= undefined ->
    case find_map_field(Property, Fields) of
        {ok, _} ->
            {error, {property_collision, Property, OrigMember}};
        error ->
            {ok, {struct, StructName}, struct_name_to_tag(StructName)}
    end;
validate_injected_object(struct_name, Property, _Other, OrigMember) ->
    {error, {member_not_struct, Property, OrigMember}};
validate_injected_object(
    RouterMap,
    Property,
    #sp_rec{name = RecName, arity = Arity, fields = Fields, meta = Meta},
    OrigMember
) when is_map(RouterMap) ->
    case rec_has_property(Property, Fields, Meta) of
        true ->
            {error, {property_collision, Property, OrigMember}};
        false ->
            {ok, {record, {RecName, Arity}}, <<>>}
    end;
validate_injected_object(
    RouterMap, Property, #sp_map{struct_name = StructName, fields = Fields}, OrigMember
) when is_map(RouterMap), StructName =/= undefined ->
    case find_map_field(Property, Fields) of
        {ok, _} ->
            {error, {property_collision, Property, OrigMember}};
        error ->
            {ok, {struct, StructName}, <<>>}
    end;
validate_injected_object(RouterMap, Property, #sp_map{struct_name = undefined}, OrigMember) when
    is_map(RouterMap)
->
    {error, {member_not_record_or_struct, Property, OrigMember}}.

-spec rec_has_property(binary(), [#sp_rec_field{}], spectra:sp_type_meta()) -> boolean().
rec_has_property(Property, Fields, Meta) ->
    Only = maps:get(only, Meta, all),
    lists:any(
        fun(#sp_rec_field{name = Name, binary_name = BinName}) ->
            BinName =:= Property andalso (Only =:= all orelse lists:member(Name, Only))
        end,
        Fields
    ).

-spec struct_name_to_tag(atom()) -> binary().
struct_name_to_tag(StructName) ->
    LastSeg = lists:last(string:split(atom_to_list(StructName), ".", all)),
    Bin = unicode:characters_to_binary(camel_to_snake(LastSeg, undefined, [])),
    true = is_binary(Bin),
    Bin.

-spec camel_to_snake(string(), undefined | char(), [char()]) -> string().
camel_to_snake([], _Prev, Acc) ->
    lists:reverse(Acc);
camel_to_snake([C | Rest], Prev, Acc) when C >= $A, C =< $Z ->
    NeedsUnderscore =
        case {Prev, Rest} of
            {undefined, _} ->
                false;
            {P, _} when P >= $a, P =< $z ->
                true;
            {P, _} when P >= $0, P =< $9 ->
                true;
            {P, [Next | _]} when P >= $A, P =< $Z, Next >= $a, Next =< $z ->
                true;
            _ ->
                false
        end,
    Lower = C + 32,
    NewAcc =
        case NeedsUnderscore of
            true -> [Lower, $_ | Acc];
            false -> [Lower | Acc]
        end,
    camel_to_snake(Rest, C, NewAcc);
camel_to_snake([C | Rest], _Prev, Acc) ->
    camel_to_snake(Rest, C, [C | Acc]).

-spec check_distinct_runtime_keys(binary(), [extracted_injected_member()], map()) ->
    ok | {error, error_reason()}.
check_distinct_runtime_keys(_Property, [], _Seen) ->
    ok;
check_distinct_runtime_keys(
    Property, [{_Idx, RuntimeKey, _Mod, _Tag, Member, _Ref} | Rest], Seen
) ->
    case Seen of
        #{RuntimeKey := PrevMember} ->
            {_, BareKey} = RuntimeKey,
            {error, {duplicate_record_or_struct, Property, BareKey, PrevMember, Member}};
        #{} ->
            check_distinct_runtime_keys(Property, Rest, Seen#{RuntimeKey => Member})
    end.

-spec assign_injected_tags(
    binary(),
    record_name | struct_name | #{binary() => spectra:discriminator_mapping_target()},
    spectra:type_info(),
    [extracted_injected_member()]
) -> {ok, [extracted_injected_member()]} | {error, error_reason()}.
assign_injected_tags(_Property, Source, _TypeInfo, Extracted) when
    Source =:= record_name; Source =:= struct_name
->
    {ok, Extracted};
assign_injected_tags(Property, RouterMap, TypeInfo, Extracted) when is_map(RouterMap) ->
    UnionMod = spectra_type_info:get_module(TypeInfo),
    SortedEntries = lists:sort(maps:to_list(RouterMap)),
    case match_router_entries(Property, UnionMod, Extracted, SortedEntries, #{}) of
        {error, _} = Err ->
            Err;
        {ok, IdxToTag} ->
            assign_tags_in_order(Property, Extracted, IdxToTag, [])
    end.

-spec match_router_entries(
    binary(),
    module(),
    [extracted_injected_member()],
    [{binary(), spectra:discriminator_mapping_target()}],
    #{pos_integer() => binary()}
) -> {ok, #{pos_integer() => binary()}} | {error, error_reason()}.
match_router_entries(_Property, _UnionMod, _Extracted, [], IdxToTag) ->
    {ok, IdxToTag};
match_router_entries(Property, UnionMod, Extracted, [{TagBin, Target} | Rest], IdxToTag) ->
    Matches = [
        Idx
     || {Idx, _, _, _, _, _} = Entry <- Extracted,
        entry_matches_target(Target, UnionMod, Entry)
    ],
    case Matches of
        [] ->
            {error, {unused_mapping_entry, Property, TagBin, Target}};
        [_, _ | _] ->
            {error, {ambiguous_mapping_target, Property, TagBin, Target}};
        [Idx] ->
            case IdxToTag of
                #{Idx := PrevTag} ->
                    {error, {duplicate_mapping_target, Property, Target, PrevTag, TagBin}};
                #{} ->
                    match_router_entries(
                        Property, UnionMod, Extracted, Rest, IdxToTag#{Idx => TagBin}
                    )
            end
    end.

-spec entry_matches_target(
    spectra:discriminator_mapping_target(), module(), extracted_injected_member()
) -> boolean().
entry_matches_target(
    {Mod, {type, Name, 0}}, UnionMod, {_Idx, _Key, _ObjMod, _Tag, OrigMember, _Ref}
) ->
    case OrigMember of
        #sp_remote_type{mfargs = {Mod, Name, []}, arity = 0} ->
            true;
        #sp_user_type_ref{type_name = Name, variables = [], arity = 0} when Mod =:= UnionMod ->
            true;
        _ ->
            false
    end;
entry_matches_target(
    {Mod, {record, RecName}}, _UnionMod, {_Idx, RuntimeKey, ObjMod, _Tag, _OrigMember, _Ref}
) ->
    ObjMod =:= Mod andalso
        case RuntimeKey of
            {record, {RecName, _}} -> true;
            _ -> false
        end;
entry_matches_target(
    {record, RecName}, UnionMod, {_Idx, RuntimeKey, ObjMod, _Tag, _OrigMember, _Ref}
) ->
    ObjMod =:= UnionMod andalso
        case RuntimeKey of
            {record, {RecName, _}} -> true;
            _ -> false
        end;
entry_matches_target(
    {Mod, Name}, UnionMod, {_Idx, RuntimeKey, ObjMod, _Tag, OrigMember, _Ref}
) when is_atom(Mod), is_atom(Name) ->
    (case OrigMember of
        #sp_remote_type{mfargs = {Mod, Name, []}, arity = 0} ->
            true;
        #sp_user_type_ref{type_name = Name, variables = [], arity = 0} when Mod =:= UnionMod ->
            true;
        _ ->
            false
    end) orelse
        (ObjMod =:= Mod andalso
            case RuntimeKey of
                {record, {Name, _}} -> true;
                _ -> false
            end);
entry_matches_target(
    {type, Name, 0}, _UnionMod, {_Idx, _Key, _ObjMod, _Tag, OrigMember, _Ref}
) ->
    case OrigMember of
        #sp_user_type_ref{type_name = Name, variables = [], arity = 0} -> true;
        _ -> false
    end;
entry_matches_target(Atom, _UnionMod, {_Idx, RuntimeKey, _ObjMod, _Tag, OrigMember, _Ref}) when
    is_atom(Atom)
->
    case RuntimeKey of
        {struct, Atom} ->
            true;
        {record, {Atom, _}} ->
            true;
        _ ->
            false
    end orelse
        case OrigMember of
            #sp_user_type_ref{type_name = Atom, variables = [], arity = 0} -> true;
            _ -> false
        end.

-spec assign_tags_in_order(
    binary(),
    [extracted_injected_member()],
    #{pos_integer() => binary()},
    [extracted_injected_member()]
) -> {ok, [extracted_injected_member()]} | {error, error_reason()}.
assign_tags_in_order(_Property, [], _IdxToTag, Acc) ->
    {ok, lists:reverse(Acc)};
assign_tags_in_order(
    Property, [{Idx, Key, ObjMod, _DefaultTag, Member, Ref} | Rest], IdxToTag, Acc
) ->
    case IdxToTag of
        #{Idx := TagBin} ->
            assign_tags_in_order(
                Property, Rest, IdxToTag, [{Idx, Key, ObjMod, TagBin, Member, Ref} | Acc]
            );
        #{} ->
            {error, {unmapped_member, Property, Member}}
    end.

-spec named_ref_for_mode(
    runtime | openapi, binary(), spectra:type_info(), spectra:sp_type()
) -> {ok, named_ref()} | {error, error_reason()}.
named_ref_for_mode(runtime, _Property, _TypeInfo, _Member) ->
    {ok, undefined};
named_ref_for_mode(
    openapi,
    Property,
    TypeInfo,
    #sp_user_type_ref{type_name = Name, variables = [], arity = 0, meta = RefMeta} = Member
) ->
    case has_ref_transforms(RefMeta) of
        true ->
            {error, {member_ref_has_transforms, Property, Member}};
        false ->
            {ok, {spectra_type_info:get_module(TypeInfo), {type, Name, 0}}}
    end;
named_ref_for_mode(
    openapi,
    Property,
    _TypeInfo,
    #sp_remote_type{mfargs = {RemoteMod, Name, []}, arity = 0, meta = RefMeta} = Member
) ->
    case has_ref_transforms(RefMeta) of
        true ->
            {error, {member_ref_has_transforms, Property, Member}};
        false ->
            {ok, {RemoteMod, {type, Name, 0}}}
    end;
named_ref_for_mode(
    openapi,
    Property,
    TypeInfo,
    #sp_rec_ref{record_name = RecName, field_types = [], meta = RefMeta} = Member
) ->
    case has_ref_transforms(RefMeta) of
        true ->
            {error, {member_ref_has_transforms, Property, Member}};
        false ->
            {ok, {spectra_type_info:get_module(TypeInfo), {record, RecName}}}
    end;
named_ref_for_mode(openapi, Property, _TypeInfo, Member) ->
    {error, {member_not_named_ref, Property, Member}}.

-spec has_ref_transforms(spectra:sp_type_meta()) -> boolean().
has_ref_transforms(Meta) ->
    maps:is_key(only, Meta) orelse maps:is_key(field_aliases, Meta) orelse
        maps:is_key(field_case, Meta).

-spec resolve_to_object(
    spectra:type_info(),
    spectra:sp_type(),
    spectra:sp_type(),
    binary(),
    spectra:sp_config(),
    visited(),
    deps()
) -> {ok, spectra:type_info(), #sp_map{} | #sp_rec{}, deps()} | {error, error_reason()}.
resolve_to_object(CurrTI, Ref, OrigMember, Property, Config, Visited, Deps0) when
    is_record(Ref, sp_user_type_ref); is_record(Ref, sp_remote_type)
->
    case expand_type_ref(CurrTI, Ref, Config, Visited, Deps0) of
        {ok, TargetTI, Resolved, Visited1, Deps1} ->
            resolve_to_object(TargetTI, Resolved, OrigMember, Property, Config, Visited1, Deps1);
        {codec, _Deps1} ->
            {error, {member_uses_codec, Property, OrigMember}};
        {cycle, _Deps1} ->
            {error, {member_not_object, Property, OrigMember}}
    end;
resolve_to_object(
    CurrTI,
    #sp_rec_ref{record_name = RecName, field_types = FieldTypes, meta = RefMeta} = Ref,
    OrigMember,
    Property,
    Config,
    _Visited,
    Deps0
) ->
    Mod = spectra_type_info:get_module(CurrTI),
    TypeRef = {record, RecName},
    case has_active_codec(CurrTI, Mod, TypeRef, Ref, Config, Deps0) of
        {true, _Deps1} ->
            {error, {member_uses_codec, Property, OrigMember}};
        {false, Deps1} ->
            Rec0 = spectra_type_info:get_record(CurrTI, RecName),
            #sp_rec{fields = Fields, meta = RecMeta} =
                Rec1 = spectra_abstract_code:apply_ref_meta(Rec0, RefMeta),
            ok = spectra_abstract_code:assert_unique_field_names(RecMeta),
            Rec2 = Rec1#sp_rec{fields = spectra_util:record_replace_vars(Fields, FieldTypes)},
            {ok, CurrTI, Rec2, Deps1}
    end;
resolve_to_object(
    CurrTI, #sp_type_with_variables{type = Inner}, OrigMember, Property, Config, Visited, Deps
) ->
    resolve_to_object(CurrTI, Inner, OrigMember, Property, Config, Visited, Deps);
resolve_to_object(
    CurrTI, #sp_map{meta = Meta} = Map, _OrigMember, _Property, _Config, _Visited, Deps
) ->
    ok = spectra_abstract_code:assert_unique_field_names(Meta),
    {ok, CurrTI, Map, Deps};
resolve_to_object(
    CurrTI, #sp_rec{meta = Meta} = Rec, _OrigMember, _Property, _Config, _Visited, Deps
) ->
    ok = spectra_abstract_code:assert_unique_field_names(Meta),
    {ok, CurrTI, Rec, Deps};
resolve_to_object(_CurrTI, _Other, OrigMember, Property, _Config, _Visited, _Deps) ->
    {error, {member_not_object, Property, OrigMember}}.

%% Follows one type reference, unless a codec handles it or it was followed before.
-spec expand_type_ref(
    spectra:type_info(),
    #sp_user_type_ref{} | #sp_remote_type{},
    spectra:sp_config(),
    visited(),
    deps()
) ->
    {ok, spectra:type_info(), spectra:sp_type(), visited(), deps()}
    | {codec, deps()}
    | {cycle, deps()}.
expand_type_ref(
    CurrTI,
    #sp_user_type_ref{type_name = Name, variables = Args, arity = Arity, meta = Meta} = Ref,
    Config,
    Visited,
    Deps
) ->
    Mod = spectra_type_info:get_module(CurrTI),
    expand_type_ref(CurrTI, Ref, {Mod, {type, Name, Arity}, Args}, Meta, Config, Visited, Deps);
expand_type_ref(
    CurrTI,
    #sp_remote_type{mfargs = {Mod, Name, Args}, arity = Arity, meta = Meta} = Ref,
    Config,
    Visited,
    Deps
) ->
    expand_type_ref(CurrTI, Ref, {Mod, {type, Name, Arity}, Args}, Meta, Config, Visited, Deps).

-spec expand_type_ref(
    spectra:type_info(),
    #sp_user_type_ref{} | #sp_remote_type{},
    visited_key(),
    spectra:sp_type_meta(),
    spectra:sp_config(),
    visited(),
    deps()
) ->
    {ok, spectra:type_info(), spectra:sp_type(), visited(), deps()}
    | {codec, deps()}
    | {cycle, deps()}.
expand_type_ref(
    CurrTI, Ref, {Mod, {type, Name, Arity} = TypeRef, Args} = Key, Meta, Config, Visited, Deps0
) ->
    case has_active_codec(CurrTI, Mod, TypeRef, Ref, Config, Deps0) of
        {true, Deps1} ->
            {codec, Deps1};
        {false, Deps1} when is_map_key(Key, Visited) ->
            {cycle, Deps1};
        {false, Deps1} ->
            TargetTI =
                case Ref of
                    #sp_user_type_ref{} -> CurrTI;
                    #sp_remote_type{} -> spectra_module_types:get(Mod, Config)
                end,
            Type = spectra_type_info:get_type(TargetTI, Name, Arity),
            Resolved = spectra_abstract_code:apply_ref_args(TargetTI, Ref, Type, Args, Meta),
            {ok, TargetTI, Resolved, Visited#{Key => true}, Deps1#{Mod => true}}
    end.

-spec extract_object_tag(
    spectra:type_info(),
    #sp_map{} | #sp_rec{},
    spectra:sp_type(),
    named_ref(),
    binary(),
    spectra:sp_config(),
    deps()
) -> {ok, extracted_field_member(), deps()} | {error, error_reason()}.
extract_object_tag(
    ObjTI, #sp_map{fields = Fields}, OrigMember, MaybeNamedRef, Property, Config, Deps0
) ->
    case find_map_field(Property, Fields) of
        error ->
            {error, {missing_property, Property, OrigMember}};
        {ok, #literal_map_field{kind = assoc}} ->
            {error, {optional_property, Property, OrigMember}};
        {ok, #literal_map_field{kind = exact, name = FieldName, val_type = FieldType}} ->
            case spectra_type:can_be_missing(ObjTI, FieldType, Config) of
                {true, _} ->
                    {error, {optional_property, Property, OrigMember}};
                false ->
                    case extract_tag_literal(ObjTI, FieldType, Config, #{}, Deps0) of
                        {ok, Atom, Bin, Deps1} ->
                            {ok, {map, FieldName, Atom, Bin, OrigMember, MaybeNamedRef}, Deps1};
                        error ->
                            {error, {non_literal_property, Property, OrigMember, FieldType}}
                    end
            end
    end;
extract_object_tag(
    ObjTI,
    #sp_rec{name = RecName, arity = Arity, fields = Fields, meta = Meta},
    OrigMember,
    MaybeNamedRef,
    Property,
    Config,
    Deps0
) ->
    Only = maps:get(only, Meta, all),
    IndexedFields = [
        {Idx, Field}
     || {Idx, #sp_rec_field{name = Name} = Field} <- lists:enumerate(2, Fields),
        Only =:= all orelse lists:member(Name, Only)
    ],
    case find_rec_field(Property, IndexedFields) of
        error ->
            {error, {missing_property, Property, OrigMember}};
        {ok, TupleIndex, #sp_rec_field{name = FieldName, type = FieldType}} ->
            case spectra_type:can_be_missing(ObjTI, FieldType, Config) of
                {true, _} ->
                    {error, {optional_property, Property, OrigMember}};
                false ->
                    case extract_tag_literal(ObjTI, FieldType, Config, #{}, Deps0) of
                        {ok, Atom, Bin, Deps1} ->
                            {ok,
                                {record, RecName, Arity, TupleIndex, FieldName, Atom, Bin,
                                    OrigMember, MaybeNamedRef},
                                Deps1};
                        error ->
                            {error, {non_literal_property, Property, OrigMember, FieldType}}
                    end
            end
    end.

-spec find_map_field(binary(), [spectra:map_field()]) -> {ok, #literal_map_field{}} | error.
find_map_field(_Property, []) ->
    error;
find_map_field(Property, [#literal_map_field{binary_name = Property} = Field | _]) ->
    {ok, Field};
find_map_field(Property, [_ | Rest]) ->
    find_map_field(Property, Rest).

-spec find_rec_field(binary(), [{pos_integer(), #sp_rec_field{}}]) ->
    {ok, pos_integer(), #sp_rec_field{}} | error.
find_rec_field(_Property, []) ->
    error;
find_rec_field(Property, [{Idx, #sp_rec_field{binary_name = Property} = Field} | _]) ->
    {ok, Idx, Field};
find_rec_field(Property, [_ | Rest]) ->
    find_rec_field(Property, Rest).

-spec extract_tag_literal(
    spectra:type_info(), spectra:sp_type(), spectra:sp_config(), visited(), deps()
) -> {ok, atom(), binary(), deps()} | error.
extract_tag_literal(
    _TypeInfo,
    #sp_literal{value = Atom, binary_value = Bin},
    _Config,
    _Visited,
    Deps
) when is_atom(Atom), Atom =/= undefined, Atom =/= nil, not is_boolean(Atom) ->
    {ok, Atom, Bin, Deps};
extract_tag_literal(TypeInfo, Ref, Config, Visited, Deps0) when
    is_record(Ref, sp_user_type_ref); is_record(Ref, sp_remote_type)
->
    case expand_type_ref(TypeInfo, Ref, Config, Visited, Deps0) of
        {ok, TargetTI, Resolved, Visited1, Deps1} ->
            extract_tag_literal(TargetTI, Resolved, Config, Visited1, Deps1);
        {codec, _Deps1} ->
            error;
        {cycle, _Deps1} ->
            error
    end;
extract_tag_literal(_TypeInfo, _Type, _Config, _Visited, _Deps) ->
    error.

-spec check_distinct_tags(
    binary(), [{binary(), spectra:sp_type()}], #{binary() => spectra:sp_type()}
) -> ok | {error, error_reason()}.
check_distinct_tags(_Property, [], _Seen) ->
    ok;
check_distinct_tags(Property, [{Bin, Member} | Rest], Seen) ->
    case Seen of
        #{Bin := PrevMember} ->
            {error, {duplicate_tag, Property, Bin, PrevMember, Member}};
        #{} ->
            check_distinct_tags(Property, Rest, Seen#{Bin => Member})
    end.

-spec field_entry_tag_member(extracted_field_member()) -> {binary(), spectra:sp_type()}.
field_entry_tag_member({map, _FieldName, _Atom, Bin, Member, _Ref}) ->
    {Bin, Member};
field_entry_tag_member({record, _RecName, _Arity, _Idx, _FieldName, _Atom, Bin, Member, _Ref}) ->
    {Bin, Member}.

-spec build_field_info(
    runtime | openapi,
    binary(),
    [spectra:sp_type()],
    [spectra:sp_type()],
    [extracted_field_member()]
) -> field_runtime_info() | openapi_info().
build_field_info(openapi, Property, MissingTypes, _ObjectMembers, Extracted) ->
    Members = [
        {Bin, Mod, TypeRef}
     || Entry <- Extracted,
        {Bin, {Mod, TypeRef}} <- [field_entry_openapi_member(Entry)]
    ],
    #{
        mode => field,
        property => Property,
        missing_types => MissingTypes,
        members => Members
    };
build_field_info(runtime, Property, MissingTypes, ObjectMembers, Extracted) ->
    {AllowedTagsRev, DecodeMap, EncodeMapsRev, EncodeRecordsRev} = lists:foldl(
        fun add_field_runtime_entry/2,
        {[], #{}, #{}, #{}},
        Extracted
    ),
    EncodeMaps = maps:map(
        fun(_FieldName, {AtomMap, TagsRev}) -> {AtomMap, lists:reverse(TagsRev)} end,
        EncodeMapsRev
    ),
    EncodeRecords = maps:map(
        fun(_RecKey, IndexMap) ->
            maps:map(
                fun(_Idx, {FieldName, AtomMap, TagsRev}) ->
                    {FieldName, AtomMap, lists:reverse(TagsRev)}
                end,
                IndexMap
            )
        end,
        EncodeRecordsRev
    ),
    #{
        mode => field,
        property => Property,
        missing_types => MissingTypes,
        allowed_tags => lists:reverse(AllowedTagsRev),
        non_missing_members => ObjectMembers,
        decode_map => DecodeMap,
        encode_maps => EncodeMaps,
        encode_records => EncodeRecords
    }.

-spec field_entry_openapi_member(extracted_field_member()) ->
    {binary(), {module(), spectra:sp_type_reference()}}.
field_entry_openapi_member({map, _FN, _Atom, Bin, _Member, {Mod, Ref}}) ->
    {Bin, {Mod, Ref}};
field_entry_openapi_member({record, _RN, _Arity, _Idx, _FN, _Atom, Bin, _Member, {Mod, Ref}}) ->
    {Bin, {Mod, Ref}}.

-spec add_field_runtime_entry(
    extracted_field_member(),
    {
        [binary()],
        #{binary() => spectra:sp_type()},
        #{atom() | integer() => {encode_atom_map(), [binary()]}},
        #{{atom(), pos_integer()} => #{pos_integer() => {atom(), encode_atom_map(), [binary()]}}}
    }
) ->
    {
        [binary()],
        #{binary() => spectra:sp_type()},
        #{atom() | integer() => {encode_atom_map(), [binary()]}},
        #{{atom(), pos_integer()} => #{pos_integer() => {atom(), encode_atom_map(), [binary()]}}}
    }.
add_field_runtime_entry(
    {map, FieldName, Atom, Bin, Member, _Ref},
    {AllowedTags, DecodeMap, EncodeMaps, EncodeRecords}
) ->
    {AtomMap, FieldTags} = maps:get(FieldName, EncodeMaps, {#{}, []}),
    {
        [Bin | AllowedTags],
        DecodeMap#{Bin => Member},
        EncodeMaps#{FieldName => {AtomMap#{Atom => Member}, [Bin | FieldTags]}},
        EncodeRecords
    };
add_field_runtime_entry(
    {record, RecName, Arity, TupleIndex, FieldName, Atom, Bin, Member, _Ref},
    {AllowedTags, DecodeMap, EncodeMaps, EncodeRecords}
) ->
    RecKey = {RecName, Arity},
    IndexMap = maps:get(RecKey, EncodeRecords, #{}),
    {_, AtomMap, RecTags} = maps:get(TupleIndex, IndexMap, {FieldName, #{}, []}),
    {
        [Bin | AllowedTags],
        DecodeMap#{Bin => Member},
        EncodeMaps,
        EncodeRecords#{
            RecKey => IndexMap#{
                TupleIndex => {FieldName, AtomMap#{Atom => Member}, [Bin | RecTags]}
            }
        }
    }.

-spec build_injected_info(
    runtime | openapi,
    binary(),
    [spectra:sp_type()],
    [extracted_injected_member()]
) -> injected_runtime_info() | openapi_info().
build_injected_info(openapi, Property, MissingTypes, TaggedEntries) ->
    Members = [
        {Bin, Mod, TypeRef}
     || {_Idx, _Key, _ObjMod, Bin, _Member, {Mod, TypeRef}} <- TaggedEntries
    ],
    #{
        mode => injected,
        property => Property,
        missing_types => MissingTypes,
        members => Members
    };
build_injected_info(runtime, Property, MissingTypes, TaggedEntries) ->
    {AllowedTagsRev, TaggedMembersRev, DecodeMap, EncodeRecords, EncodeStructs} = lists:foldl(
        fun
            (
                {_Idx, {record, RecKey}, _ObjMod, Bin, Member, _Ref},
                {Tags, TMembers, Dec, Recs, Structs}
            ) ->
                {
                    [Bin | Tags],
                    [{Bin, Member} | TMembers],
                    Dec#{Bin => Member},
                    Recs#{RecKey => {Bin, Member}},
                    Structs
                };
            (
                {_Idx, {struct, StructName}, _ObjMod, Bin, Member, _Ref},
                {Tags, TMembers, Dec, Recs, Structs}
            ) ->
                {
                    [Bin | Tags],
                    [{Bin, Member} | TMembers],
                    Dec#{Bin => Member},
                    Recs,
                    Structs#{StructName => {Bin, Member}}
                }
        end,
        {[], [], #{}, #{}, #{}},
        TaggedEntries
    ),
    #{
        mode => injected,
        property => Property,
        missing_types => MissingTypes,
        allowed_tags => lists:reverse(AllowedTagsRev),
        tagged_members => lists:reverse(TaggedMembersRev),
        decode_map => DecodeMap,
        encode_records => EncodeRecords,
        encode_structs => EncodeStructs
    }.

-spec is_missing_type(
    spectra:type_info(), spectra:sp_type(), spectra:sp_config(), visited(), deps()
) -> {boolean(), deps()}.
is_missing_type(_TypeInfo, #sp_literal{value = Value}, _Config, _Visited, Deps) when
    Value =:= undefined orelse Value =:= nil
->
    {true, Deps};
is_missing_type(TypeInfo, Ref, Config, Visited, Deps0) when
    is_record(Ref, sp_user_type_ref); is_record(Ref, sp_remote_type)
->
    case expand_type_ref(TypeInfo, Ref, Config, Visited, Deps0) of
        {ok, TargetTI, Resolved, Visited1, Deps1} ->
            is_missing_type(TargetTI, Resolved, Config, Visited1, Deps1);
        {codec, Deps1} ->
            {false, Deps1};
        {cycle, Deps1} ->
            {false, Deps1}
    end;
is_missing_type(TypeInfo, #sp_union{types = [_ | _] = SubTypes}, Config, Visited, Deps0) ->
    all_missing(TypeInfo, SubTypes, Config, Visited, Deps0);
is_missing_type(_TypeInfo, _Type, _Config, _Visited, Deps) ->
    {false, Deps}.

-spec all_missing(
    spectra:type_info(), [spectra:sp_type()], spectra:sp_config(), visited(), deps()
) -> {boolean(), deps()}.
all_missing(_TypeInfo, [], _Config, _Visited, Deps) ->
    {true, Deps};
all_missing(TypeInfo, [T | Rest], Config, Visited, Deps0) ->
    case is_missing_type(TypeInfo, T, Config, Visited, Deps0) of
        {true, Deps1} -> all_missing(TypeInfo, Rest, Config, Visited, Deps1);
        {false, Deps1} -> {false, Deps1}
    end.

-spec has_active_codec(
    spectra:type_info(),
    module(),
    spectra:sp_type_reference(),
    spectra:sp_type(),
    spectra:sp_config(),
    deps()
) -> {boolean(), deps()}.
has_active_codec(CurrTI, TargetMod, TargetTypeRef, RefNode, Config, Deps0) ->
    case find_codec_module(CurrTI, TargetMod, TargetTypeRef, Config, Deps0) of
        {error, Deps1} ->
            {false, Deps1};
        {{ok, CodecMod}, Deps1} ->
            Deps2 = Deps1#{CodecMod => true},
            _ = code:ensure_loaded(CodecMod),
            Active =
                case erlang:function_exported(CodecMod, schema, 5) of
                    true ->
                        CodecMod:schema(
                            json_schema, CurrTI, TargetTypeRef, RefNode, Config
                        ) =/= continue;
                    false ->
                        true
                end,
            {Active, Deps2}
    end.

-spec find_codec_module(
    spectra:type_info(),
    module(),
    spectra:sp_type_reference(),
    spectra:sp_config(),
    deps()
) -> {{ok, module()} | error, deps()}.
find_codec_module(CurrTI, TargetMod, TargetTypeRef, Config, Deps0) ->
    case Config#sp_config.codecs of
        #{{TargetMod, TargetTypeRef} := CodecMod} ->
            {{ok, CodecMod}, Deps0};
        #{} ->
            case spectra_type_info:get_module(CurrTI) of
                TargetMod ->
                    {spectra_type_info:find_local_codec(CurrTI), Deps0};
                _ ->
                    TargetTI = spectra_module_types:get(TargetMod, Config),
                    Deps1 = Deps0#{TargetMod => true},
                    {spectra_type_info:find_local_codec(TargetTI), Deps1}
            end
    end.

-doc "Describes the reason of an `invalid_discriminator` error in a readable way.".
-spec format_reason(term()) -> unicode:chardata().
format_reason({invalid_config, Disc}) ->
    io_lib:format("invalid discriminator configuration: ~tp", [Disc]);
format_reason({empty_union, Property}) ->
    io_lib:format(
        "discriminated union for property ~ts has no non-missing members",
        [Property]
    );
format_reason({member_not_named_ref, Property, Member}) ->
    io_lib:format(
        "discriminated union for property ~ts requires every member to be an "
        "unparameterized named type or record reference, got: ~tp",
        [Property, Member]
    );
format_reason({member_ref_has_transforms, Property, Member}) ->
    io_lib:format(
        "discriminated union for property ~ts does not allow only, field_aliases, or field_case "
        "on member reference: ~tp",
        [Property, Member]
    );
format_reason({member_uses_codec, Property, Member}) ->
    io_lib:format(
        "discriminated union for property ~ts cannot include a member handled by a custom codec: ~tp",
        [Property, Member]
    );
format_reason({member_not_object, Property, Member}) ->
    io_lib:format(
        "discriminated union for property ~ts requires every member to resolve to a "
        "map or record, got: ~tp",
        [Property, Member]
    );
format_reason({member_not_record, Property, Member}) ->
    io_lib:format(
        "discriminated union for property ~ts with source record_name requires every "
        "member to resolve to an Erlang record, got: ~tp",
        [Property, Member]
    );
format_reason({member_not_struct, Property, Member}) ->
    io_lib:format(
        "discriminated union for property ~ts with source struct_name requires every "
        "member to resolve to an Elixir struct, got: ~tp",
        [Property, Member]
    );
format_reason({member_not_record_or_struct, Property, Member}) ->
    io_lib:format(
        "discriminated union for property ~ts with a router map source requires every "
        "member to resolve to an Erlang record or Elixir struct, got: ~tp",
        [Property, Member]
    );
format_reason({missing_property, Property, Member}) ->
    io_lib:format(
        "discriminated union member ~tp is missing required discriminator property ~ts",
        [Member, Property]
    );
format_reason({optional_property, Property, Member}) ->
    io_lib:format(
        "discriminated union member ~tp has optional or nullable discriminator property ~ts",
        [Member, Property]
    );
format_reason({non_literal_property, Property, Member, FieldType}) ->
    io_lib:format(
        "discriminated union member ~tp must have a single non-boolean atom literal for "
        "discriminator property ~ts, got: ~tp",
        [Member, Property, FieldType]
    );
format_reason({property_collision, Property, Member}) ->
    io_lib:format(
        "discriminated union member ~tp already defines a field named ~ts, which collides "
        "with the injected discriminator property",
        [Member, Property]
    );
format_reason({duplicate_record_or_struct, Property, Key, Member1, Member2}) ->
    io_lib:format(
        "discriminated union for property ~ts has duplicate record or struct ~tp in ~tp and ~tp",
        [Property, Key, Member1, Member2]
    );
format_reason({unused_mapping_entry, Property, Tag, Target}) ->
    io_lib:format(
        "discriminated union router map for property ~ts maps tag ~ts to ~tp, which matches "
        "no union member",
        [Property, Tag, Target]
    );
format_reason({ambiguous_mapping_target, Property, Tag, Target}) ->
    io_lib:format(
        "discriminated union router map for property ~ts maps tag ~ts to ~tp, which matches "
        "more than one union member",
        [Property, Tag, Target]
    );
format_reason({duplicate_mapping_target, Property, Target, Tag1, Tag2}) ->
    io_lib:format(
        "discriminated union router map for property ~ts maps target ~tp to both ~ts and ~ts",
        [Property, Target, Tag1, Tag2]
    );
format_reason({unmapped_member, Property, Member}) ->
    io_lib:format(
        "discriminated union router map for property ~ts has no tag mapping for member ~tp",
        [Property, Member]
    );
format_reason({duplicate_tag, Property, Tag, Member1, Member2}) ->
    io_lib:format(
        "discriminated union for property ~ts has duplicate tag ~ts in ~tp and ~tp",
        [Property, Tag, Member1, Member2]
    );
format_reason({member_encoded_to_non_object, Property, Member}) ->
    io_lib:format(
        "discriminated union member ~tp for property ~ts must encode to a JSON object",
        [Member, Property]
    ).
