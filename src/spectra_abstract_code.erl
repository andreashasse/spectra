-module(spectra_abstract_code).

-include("../include/spectra_internal.hrl").

-export([
    types_in_module/1,
    types_in_module_path/1,
    types_in_forms/2,
    apply_only/2,
    apply_field_aliases/2,
    apply_default_field_case/2,
    apply_default_field_case_to_type_info/2,
    assert_unique_field_names/1,
    apply_ref_meta/2,
    apply_ref_args/5,
    attach_type_doc/2,
    validate_discriminator_config/1
]).
-ignore_xref([
    types_in_module_path/1,
    apply_only/2,
    apply_field_aliases/2,
    apply_ref_meta/2,
    attach_type_doc/2
]).

-define(TYPE_INFO_FUNCTION, '__spectra_type_info__').

-define(is_primary_type(PrimaryType),
    PrimaryType =:= string orelse
        PrimaryType =:= nonempty_string orelse
        PrimaryType =:= integer orelse
        PrimaryType =:= boolean orelse
        PrimaryType =:= atom orelse
        PrimaryType =:= float orelse
        PrimaryType =:= binary orelse
        PrimaryType =:= nonempty_binary orelse
        PrimaryType =:= number orelse
        PrimaryType =:= term
).
-define(is_predefined_int_range(_Type),
    _Type =:= non_neg_integer orelse _Type =:= neg_integer orelse _Type =:= pos_integer
).

%% Due to erl_parse:af_wild_attribute() I can't use some of the types.
-type erl_parse__af_field_decl() :: term().

-spec types_in_module(atom()) -> spectra:type_info().
types_in_module(Module) ->
    case code:which(Module) of
        cover_compiled ->
            {_, _, FilePath} = code:get_object_code(Module),
            types_in_module_path(FilePath);
        Error when Error =:= non_existing orelse Error =:= preloaded ->
            erlang:error({module_types_not_found, Module, Error});
        FilePath ->
            types_in_module_path(FilePath)
    end.

-spec types_in_module_path(file:filename()) -> spectra:type_info().
types_in_module_path(FilePath) ->
    case beam_lib:chunks(FilePath, [abstract_code]) of
        {ok, {Module, [{abstract_code, {_, Forms}}]}} ->
            types_in_forms(Module, Forms);
        {ok, {Module, [{abstract_code, no_abstract_code}]}} ->
            erlang:error({module_not_compiled_with_debug_info, Module, FilePath});
        {error, beam_lib, Reason} ->
            erlang:error({beam_lib_error, FilePath, Reason})
    end.

-spec types_in_forms(module(), [erl_parse:abstract_form() | erl_parse:form_info()]) ->
    spectra:type_info().
types_in_forms(Module, Forms) ->
    %% Process the original form stream so any -spectra(...) doc attribute
    %% preceding __spectra_type_info__/0 is consumed normally, then drop the
    %% generated entry so the extracted type_info is identical whether or
    %% not spectra_transform was applied.
    ExtractedNamedTypes = process_forms_with_docs(Forms),
    NamedTypes = [T || T <- ExtractedNamedTypes, not is_generated_type_info_named_type(T)],
    Behaviours = [
        B
     || {attribute, _, Attr, B} <- Forms,
        Attr =:= behaviour orelse Attr =:= behavior
    ],
    IsBehaviour =
        lists:member(spectra_codec, Behaviours) orelse
            lists:member('Elixir.Spectral.Codec', Behaviours),
    build_type_info(Module, IsBehaviour, NamedTypes).

-spec is_generated_type_info_named_type(term()) -> boolean().
is_generated_type_info_named_type({{function, ?TYPE_INFO_FUNCTION, 0}, _}) ->
    true;
is_generated_type_info_named_type(_) ->
    false.

-spec process_forms_with_docs(list()) -> [type_form_result()].
process_forms_with_docs(Forms) ->
    process_forms_with_docs(Forms, undefined, []).

-spec process_forms_with_docs(list(), undefined | map(), [type_form_result()]) ->
    [type_form_result()].
process_forms_with_docs([], PendingDoc, NamedTypes) ->
    case PendingDoc of
        undefined ->
            lists:reverse(NamedTypes);
        _ ->
            erlang:error({orphaned_spectra, PendingDoc})
    end;
process_forms_with_docs([{attribute, _, spectra, DocMap} | Rest], PendingDoc, NamedTypes) when
    is_map(DocMap)
->
    case PendingDoc of
        undefined ->
            process_forms_with_docs(Rest, DocMap, NamedTypes);
        _ ->
            erlang:error({orphaned_spectra, PendingDoc})
    end;
process_forms_with_docs([Form | Rest], PendingDoc, NamedTypes) ->
    case type_in_form(Form) of
        {true, TypeWithKey} ->
            process_type_form(TypeWithKey, PendingDoc, Rest, NamedTypes);
        false ->
            process_forms_with_docs(Rest, PendingDoc, NamedTypes)
    end.

-spec process_type_form(type_form_result(), undefined | map(), list(), [type_form_result()]) ->
    [type_form_result()].
process_type_form(TypeWithKey, PendingDoc, Rest, NamedTypes) ->
    case {PendingDoc, TypeWithKey} of
        {undefined, _} ->
            process_forms_with_docs(Rest, undefined, [TypeWithKey | NamedTypes]);
        {_, _} ->
            TypeInfoWithDoc = attach_doc(TypeWithKey, PendingDoc),
            process_forms_with_docs(Rest, undefined, [TypeInfoWithDoc | NamedTypes])
    end.

-spec attach_doc(type_form_result(), map()) -> type_form_result().
attach_doc({{type, _Name, _Arity} = Key, Type}, DocMap) ->
    {Key, attach_type_doc(Type, DocMap)};
attach_doc({{record, _Name} = Key, Record}, DocMap) ->
    {Key, attach_type_doc(Record, DocMap)};
attach_doc({{function, _Name, _Arity} = Key, FuncSpecs}, DocMap) ->
    Doc = spectra_type:normalize_function_doc(DocMap),
    Tagged = [
        FS#sp_function_spec{meta = (FS#sp_function_spec.meta)#{doc => Doc}}
     || FS <- FuncSpecs
    ],
    {Key, Tagged}.

-doc """
Applies a `-spectra()` annotation map to a type or record.

Handles every key that is valid before a type or record: `only`, `field_aliases`,
`field_case`, `discriminator`, `component_name`, `type_parameters` and the doc fields. Raises
`{invalid_spectra_field, Key, Value}` for an unknown key or an invalid value.
Libraries that collect annotations themselves, such as Spectral, call this so that
they support the same keys as `-spectra()`.
""".
-spec attach_type_doc(spectra:sp_type(), map()) -> spectra:sp_type().
attach_type_doc(Type, DocMap) ->
    FinalType = apply_ref_meta(Type, validated_structural_meta(DocMap)),
    WithDisc = apply_discriminator(FinalType, DocMap),
    WithName = apply_component_name(WithDisc, DocMap),
    CleanDocMap = maps:without(
        [field_aliases, field_case, only, type_parameters, discriminator, component_name], DocMap
    ),
    apply_type_parameters(spectra_type:add_doc_to_type(WithName, CleanDocMap), DocMap).

-spec apply_component_name(spectra:sp_type(), map()) -> spectra:sp_type().
apply_component_name(Type, #{component_name := Name}) ->
    %% The characters OpenAPI allows in the keys of components/schemas
    case is_binary(Name) andalso re:run(Name, <<"\\A[A-Za-z0-9._-]+\\z">>, [{capture, none}]) of
        match -> spectra_type:update_meta(Type, #{component_name => Name});
        _ -> erlang:error({invalid_spectra_field, component_name, Name})
    end;
apply_component_name(Type, #{}) ->
    Type.

-spec apply_discriminator(spectra:sp_type(), map()) -> spectra:sp_type().
apply_discriminator(Type, #{discriminator := Disc}) ->
    ValidatedDisc = validate_discriminator(Disc),
    case Type of
        #sp_union{} ->
            spectra_type:update_meta(Type, #{discriminator => ValidatedDisc});
        #sp_type_with_variables{type = #sp_union{}} ->
            erlang:error({invalid_spectra_field, discriminator, {parameterized_union, Type}});
        _ ->
            erlang:error({invalid_spectra_field, discriminator, {not_a_union, Type}})
    end;
apply_discriminator(Type, #{}) ->
    Type.

-spec validate_discriminator(term()) -> spectra:discriminator().
validate_discriminator(Disc) ->
    case validate_discriminator_config(Disc) of
        {ok, Property, Source} ->
            #{property => Property, source => Source};
        error ->
            erlang:error({invalid_spectra_field, discriminator, Disc})
    end.

-spec validate_discriminator_config(term()) ->
    {ok, binary(), spectra:discriminator_source()} | error.
validate_discriminator_config(#{property := Property, source := Source} = Disc) when
    map_size(Disc) =:= 2,
    is_binary(Property),
    byte_size(Property) > 0,
    (Source =:= field orelse Source =:= record_name orelse Source =:= struct_name)
->
    {ok, Property, Source};
validate_discriminator_config(#{property := Property, source := Source} = Disc) when
    map_size(Disc) =:= 2,
    is_binary(Property),
    byte_size(Property) > 0,
    is_map(Source),
    map_size(Source) > 0
->
    case validate_discriminator_mapping(Source) of
        {ok, ValidatedSource} -> {ok, Property, ValidatedSource};
        error -> error
    end;
validate_discriminator_config(_Disc) ->
    error.

-spec validate_discriminator_mapping(map()) ->
    {ok, #{binary() => spectra:discriminator_mapping_target()}} | error.
validate_discriminator_mapping(Mapping) ->
    maps:fold(
        fun
            (K, V, {ok, Acc}) when is_binary(K), byte_size(K) > 0 ->
                case validate_mapping_target(V) of
                    {ok, Target} -> {ok, Acc#{K => Target}};
                    error -> error
                end;
            (_K, _V, _Acc) ->
                error
        end,
        {ok, #{}},
        Mapping
    ).

-spec validate_mapping_target(term()) -> {ok, spectra:discriminator_mapping_target()} | error.
validate_mapping_target(V) when is_atom(V) ->
    {ok, V};
validate_mapping_target({type, Name, 0} = Target) when is_atom(Name) ->
    {ok, Target};
validate_mapping_target({record, Name} = Target) when is_atom(Name) ->
    {ok, Target};
validate_mapping_target({Mod, Name} = Target) when is_atom(Mod), is_atom(Name) ->
    {ok, Target};
validate_mapping_target({Mod, {type, Name, 0}} = Target) when
    is_atom(Mod), is_atom(Name)
->
    {ok, Target};
validate_mapping_target({Mod, {record, Name}} = Target) when
    is_atom(Mod), is_atom(Name)
->
    {ok, Target};
validate_mapping_target(_V) ->
    error.

-spec validated_structural_meta(map()) -> spectra:sp_type_meta().
validated_structural_meta(DocMap) ->
    M0 =
        case DocMap of
            #{only := Only} -> #{only => validate_only(Only)};
            #{} -> #{}
        end,
    M1 =
        case DocMap of
            #{field_case := FC} -> M0#{field_case => validate_field_case(FC)};
            #{} -> M0
        end,
    case DocMap of
        #{field_aliases := Aliases} -> M1#{field_aliases => validate_field_aliases(Aliases)};
        #{} -> M1
    end.

-spec validate_only([atom()]) -> [atom()].
validate_only(Only) when is_list(Only) ->
    case lists:all(fun erlang:is_atom/1, Only) of
        true -> Only;
        false -> erlang:error({invalid_spectra_field, only, Only})
    end;
validate_only(Only) ->
    erlang:error({invalid_spectra_field, only, Only}).

-spec validate_field_case(term()) -> spectra:field_case().
validate_field_case(none) -> none;
validate_field_case(camel) -> camel;
validate_field_case(Value) -> erlang:error({invalid_spectra_field, field_case, Value}).

-spec validate_field_aliases(term()) -> #{atom() | integer() => binary()}.
validate_field_aliases(Aliases) when is_map(Aliases) ->
    maps:fold(
        fun
            (K, V, Acc) when (is_atom(K) orelse is_integer(K)), is_binary(V) -> Acc#{K => V};
            (K, V, _Acc) -> erlang:error({invalid_spectra_field, field_aliases, {K, V}})
        end,
        #{},
        Aliases
    );
validate_field_aliases(Aliases) ->
    erlang:error({invalid_spectra_field, field_aliases, Aliases}).

-spec apply_field_aliases(spectra:sp_type(), #{atom() | integer() => binary()}) ->
    spectra:sp_type().
apply_field_aliases(Type, Aliases) ->
    apply_field_naming(Type, undefined, Aliases).

-doc """
Raises `{invalid_spectra_field, field_case, {duplicate_json_name, Dup}}` when a
map or record carries a deferred collision recorded by `apply_default_field_case/2`.
""".
-spec assert_unique_field_names(spectra:sp_type_meta()) -> ok.
assert_unique_field_names(#{duplicate_json_name := Dup}) ->
    erlang:error({invalid_spectra_field, field_case, {duplicate_json_name, Dup}});
assert_unique_field_names(#{}) ->
    ok.

-spec apply_default_field_case_to_type_info(spectra:type_info(), spectra:field_case()) ->
    spectra:type_info().
apply_default_field_case_to_type_info(TypeInfo, none) ->
    TypeInfo;
apply_default_field_case_to_type_info(TypeInfo, FieldCase) ->
    case spectra_type_info:get_field_case(TypeInfo) of
        FieldCase ->
            TypeInfo;
        _ ->
            WithTypes = spectra_type_info:map_types(
                fun(T) -> apply_default_field_case(T, FieldCase) end, TypeInfo
            ),
            WithRecords = spectra_type_info:map_records(
                fun(R) ->
                    #sp_rec{} = apply_default_field_case(R, FieldCase)
                end,
                WithTypes
            ),
            spectra_type_info:set_field_case(WithRecords, FieldCase)
    end.

-spec apply_default_field_case(spectra:sp_type(), spectra:field_case()) -> spectra:sp_type().
apply_default_field_case(Type, none) ->
    Type;
apply_default_field_case(Type, FieldCase) ->
    case spectra_type:get_meta(Type) of
        #{field_case := _} ->
            Type;
        #{} ->
            Sub = map_subtypes(fun(T) -> apply_default_field_case(T, FieldCase) end, Type),
            name_fields(Sub, FieldCase, #{}, defer_collision)
    end.

-spec apply_field_naming(
    spectra:sp_type(),
    undefined | spectra:field_case(),
    #{atom() | integer() => binary()}
) -> spectra:sp_type().
apply_field_naming(Type, undefined, Aliases) when map_size(Aliases) =:= 0 ->
    Type;
apply_field_naming(#sp_union{types = Types} = Union, FieldCase, Aliases) ->
    Union#sp_union{types = [apply_field_naming(T, FieldCase, Aliases) || T <- Types]};
apply_field_naming(#sp_type_with_variables{type = Inner} = TWV, FieldCase, Aliases) ->
    TWV#sp_type_with_variables{type = apply_field_naming(Inner, FieldCase, Aliases)};
apply_field_naming(Ref, FieldCase, Aliases) when
    is_record(Ref, sp_remote_type);
    is_record(Ref, sp_user_type_ref);
    is_record(Ref, sp_rec_ref)
->
    Meta = spectra_type:get_meta(Ref),
    MergedAliases = maps:merge(maps:get(field_aliases, Meta, #{}), Aliases),
    NewRef = map_inline_field_case(Ref, FieldCase),
    spectra_type:set_meta(NewRef, store_naming_meta(Meta, FieldCase, MergedAliases));
apply_field_naming(Type, FieldCase, Aliases) ->
    name_fields(map_inline_field_case(Type, FieldCase), FieldCase, Aliases, strict).

-spec map_inline_field_case(spectra:sp_type(), undefined | spectra:field_case()) ->
    spectra:sp_type().
map_inline_field_case(Type, undefined) ->
    Type;
map_inline_field_case(Type, FieldCase) ->
    map_subtypes(fun(T) -> apply_inline_field_case(T, FieldCase) end, Type).

-spec apply_inline_field_case(spectra:sp_type(), spectra:field_case()) -> spectra:sp_type().
apply_inline_field_case(Type, FieldCase) ->
    name_fields(map_inline_field_case(Type, FieldCase), FieldCase, #{}, strict).

-spec map_subtypes(fun((spectra:sp_type()) -> spectra:sp_type()), spectra:sp_type()) ->
    spectra:sp_type().
map_subtypes(Fun, #sp_map{fields = Fields} = Map) ->
    Updated = [
        case F of
            #literal_map_field{val_type = VT} -> F#literal_map_field{val_type = Fun(VT)};
            #typed_map_field{val_type = VT} -> F#typed_map_field{val_type = Fun(VT)}
        end
     || F <- Fields
    ],
    Map#sp_map{fields = Updated};
map_subtypes(Fun, #sp_rec{fields = Fields, meta = Meta} = Rec) ->
    Only = maps:get(only, Meta, all),
    Updated = [
        case is_included_field(N, Only) of
            true -> F#sp_rec_field{type = Fun(T)};
            false -> F
        end
     || #sp_rec_field{name = N, type = T} = F <- Fields
    ],
    Rec#sp_rec{fields = Updated};
map_subtypes(Fun, #sp_union{types = Types} = Union) ->
    Union#sp_union{types = [Fun(T) || T <- Types]};
map_subtypes(Fun, #sp_type_with_variables{type = Inner} = TWV) ->
    TWV#sp_type_with_variables{type = Fun(Inner)};
map_subtypes(Fun, #sp_list{type = Elem} = List) ->
    List#sp_list{type = Fun(Elem)};
map_subtypes(Fun, #sp_nonempty_list{type = Elem} = List) ->
    List#sp_nonempty_list{type = Fun(Elem)};
map_subtypes(Fun, #sp_maybe_improper_list{elements = Elem, tail = Tail} = List) ->
    List#sp_maybe_improper_list{elements = Fun(Elem), tail = Fun(Tail)};
map_subtypes(Fun, #sp_nonempty_improper_list{elements = Elem, tail = Tail} = List) ->
    List#sp_nonempty_improper_list{elements = Fun(Elem), tail = Fun(Tail)};
map_subtypes(Fun, #sp_tuple{fields = Fields} = Tuple) when is_list(Fields) ->
    Tuple#sp_tuple{fields = [Fun(F) || F <- Fields]};
map_subtypes(Fun, #sp_remote_type{mfargs = {Mod, Name, Args}} = Remote) ->
    Remote#sp_remote_type{mfargs = {Mod, Name, [Fun(A) || A <- Args]}};
map_subtypes(Fun, #sp_user_type_ref{variables = Vars} = Ref) ->
    Ref#sp_user_type_ref{variables = [Fun(V) || V <- Vars]};
map_subtypes(Fun, #sp_rec_ref{field_types = FieldTypes} = RecRef) ->
    RecRef#sp_rec_ref{field_types = [{N, Fun(T)} || {N, T} <- FieldTypes]};
map_subtypes(_Fun, Other) ->
    Other.

-spec name_fields(
    spectra:sp_type(),
    undefined | spectra:field_case(),
    #{atom() | integer() => binary()},
    strict | defer_collision
) -> spectra:sp_type().
name_fields(#sp_map{fields = Fields, meta = Meta} = Map, FieldCase, Aliases, Mode) ->
    MergedAliases = maps:merge(maps:get(field_aliases, Meta, #{}), Aliases),
    OldNames = json_names(Map),
    Updated = [
        case F of
            #literal_map_field{name = N, binary_name = BN} ->
                F#literal_map_field{binary_name = binary_name(N, BN, FieldCase, MergedAliases)};
            #typed_map_field{} ->
                F
        end
     || F <- Fields
    ],
    UpdatedMap = Map#sp_map{fields = Updated},
    NewNames = json_names(UpdatedMap),
    NewMeta = update_field_naming_meta(Meta, FieldCase, MergedAliases, OldNames, NewNames, Mode),
    UpdatedMap#sp_map{meta = NewMeta};
name_fields(#sp_rec{fields = Fields, meta = Meta} = Rec, FieldCase, Aliases, Mode) ->
    MergedAliases = maps:merge(maps:get(field_aliases, Meta, #{}), Aliases),
    Only = maps:get(only, Meta, all),
    OldNames = json_names(Rec),
    Updated = [
        case is_included_field(N, Only) of
            true -> F#sp_rec_field{binary_name = binary_name(N, BN, FieldCase, MergedAliases)};
            false -> F
        end
     || #sp_rec_field{name = N, binary_name = BN} = F <- Fields
    ],
    UpdatedRec = Rec#sp_rec{fields = Updated},
    NewNames = json_names(UpdatedRec),
    NewMeta = update_field_naming_meta(Meta, FieldCase, MergedAliases, OldNames, NewNames, Mode),
    UpdatedRec#sp_rec{meta = NewMeta};
name_fields(Other, _FieldCase, _Aliases, _Mode) ->
    Other.

-spec json_names(#sp_map{} | #sp_rec{}) -> [binary()].
json_names(#sp_map{fields = Fields}) ->
    [BN || #literal_map_field{binary_name = BN} <- Fields];
json_names(#sp_rec{fields = Fields, meta = Meta}) ->
    Only = maps:get(only, Meta, all),
    [
        BN
     || #sp_rec_field{name = N, binary_name = BN} <- Fields,
        is_included_field(N, Only)
    ].

-spec update_field_naming_meta(
    spectra:sp_type_meta(),
    undefined | spectra:field_case(),
    #{atom() | integer() => binary()},
    [binary()],
    [binary()],
    strict | defer_collision
) -> spectra:sp_type_meta().
update_field_naming_meta(Meta, FieldCase, MergedAliases, OldNames, NewNames, Mode) ->
    BaseMeta = store_naming_meta(Meta, FieldCase, MergedAliases),
    case Mode of
        strict ->
            case duplicate_names(NewNames) of
                [] ->
                    maps:remove(duplicate_json_name, BaseMeta);
                [Dup | _] ->
                    ErrorField = error_field_for_dup(Dup, BaseMeta, MergedAliases),
                    erlang:error({invalid_spectra_field, ErrorField, {duplicate_json_name, Dup}})
            end;
        defer_collision when OldNames =:= NewNames ->
            BaseMeta;
        defer_collision ->
            apply_deferred_duplicate(
                BaseMeta, duplicate_names(NewNames) -- duplicate_names(OldNames)
            )
    end.

-spec is_included_field(atom(), [atom()] | all) -> boolean().
is_included_field(_Name, all) -> true;
is_included_field(Name, Only) -> lists:member(Name, Only).

-spec store_naming_meta(
    spectra:sp_type_meta(),
    undefined | spectra:field_case(),
    #{atom() | integer() => binary()}
) -> spectra:sp_type_meta().
store_naming_meta(Meta, FieldCase, Aliases) ->
    Meta1 =
        case FieldCase of
            undefined -> Meta;
            _ -> Meta#{field_case => FieldCase}
        end,
    case map_size(Aliases) of
        0 -> Meta1;
        _ -> Meta1#{field_aliases => Aliases}
    end.

-spec binary_name(
    atom() | integer(),
    binary(),
    undefined | spectra:field_case(),
    #{atom() | integer() => binary()}
) -> binary().
binary_name(Name, Current, FieldCase, Aliases) ->
    case Aliases of
        #{Name := Alias} -> Alias;
        #{} when FieldCase =:= undefined -> Current;
        #{} -> format_field_name(Name, FieldCase)
    end.

-spec format_field_name(atom() | integer(), spectra:field_case()) -> binary().
format_field_name(Name, camel) when is_atom(Name) -> to_camel_case(Name);
format_field_name(Name, _Case) when is_atom(Name) -> atom_to_binary(Name, utf8);
format_field_name(Name, _Case) when is_integer(Name) -> integer_to_binary(Name).

-spec to_camel_case(atom()) -> binary().
to_camel_case(Atom) ->
    Bin = atom_to_binary(Atom, utf8),
    case binary:match(Bin, <<"_">>) of
        nomatch -> Bin;
        _ -> camel_leading(Bin, <<>>)
    end.

-spec camel_leading(binary(), binary()) -> binary().
camel_leading(<<"_", Rest/binary>>, Acc) ->
    camel_leading(Rest, <<Acc/binary, "_">>);
camel_leading(Rest, Acc) ->
    camel_body(Rest, Acc).

-spec camel_body(binary(), binary()) -> binary().
camel_body(<<>>, Acc) ->
    Acc;
camel_body(<<"_", Rest/binary>>, Acc) ->
    camel_after_underscore(Rest, 1, Acc);
camel_body(<<C/utf8, Rest/binary>>, Acc) ->
    camel_body(Rest, <<Acc/binary, C/utf8>>).

-spec camel_after_underscore(binary(), pos_integer(), binary()) -> binary().
camel_after_underscore(<<>>, Count, Acc) ->
    <<Acc/binary, (binary:copy(<<"_">>, Count))/binary>>;
camel_after_underscore(<<"_", Rest/binary>>, Count, Acc) ->
    camel_after_underscore(Rest, Count + 1, Acc);
camel_after_underscore(<<C/utf8, Rest/binary>>, _Count, Acc) ->
    Upper = uppercase_char(C),
    camel_body(Rest, <<Acc/binary, Upper/binary>>).

-spec uppercase_char(char()) -> binary().
uppercase_char(C) when C >= $a, C =< $z ->
    <<(C - 32)>>;
uppercase_char(C) when C < 128 ->
    <<C>>;
uppercase_char(C) ->
    case unicode:characters_to_binary(string:uppercase([C])) of
        Bin when is_binary(Bin) -> Bin
    end.

-spec duplicate_names([binary()]) -> [binary()].
duplicate_names(Names) ->
    Sorted = lists:sort(Names),
    lists:usort(Sorted -- lists:usort(Sorted)).

-spec apply_deferred_duplicate(spectra:sp_type_meta(), [binary()]) -> spectra:sp_type_meta().
apply_deferred_duplicate(Meta, []) ->
    maps:remove(duplicate_json_name, Meta);
apply_deferred_duplicate(Meta, [Dup | _]) ->
    Meta#{duplicate_json_name => Dup}.

-spec error_field_for_dup(
    binary(), spectra:sp_type_meta(), #{atom() | integer() => binary()}
) -> field_aliases | field_case.
error_field_for_dup(Dup, BaseMeta, MergedAliases) ->
    case
        maps:is_key(field_case, BaseMeta) andalso
            not lists:member(Dup, maps:values(MergedAliases))
    of
        true -> field_case;
        false -> field_aliases
    end.

-doc """
Filters the fields of a map type to only those named in `Only`.

Propagates through `#sp_union{}` members so that types like `MyStruct | nil`
work correctly. For `#sp_user_type_ref{}` and `#sp_remote_type{}` nodes the
filter list is stored in the node's `meta` map and applied after the type is
resolved at encode/decode/schema time.

**Note:** When `only` is used, the produced or accepted maps may not fully conform
to the declared Erlang type. This is intentional.
""".
-spec intersect_only([atom()], [atom()] | all) -> [atom()].
intersect_only(New, all) -> New;
intersect_only(New, Existing) -> [F || F <- New, lists:member(F, Existing)].

-spec apply_only(spectra:sp_type(), [atom()]) -> spectra:sp_type().
apply_only(#sp_map{fields = Fields, meta = Meta} = Map, Only) ->
    FilteredMap = Map#sp_map{
        fields = [F || #literal_map_field{name = N} = F <- Fields, lists:member(N, Only)]
    },
    NewMeta = recheck_deferred_duplicate(Meta, json_names(FilteredMap)),
    FilteredMap#sp_map{meta = NewMeta};
apply_only(#sp_rec{meta = Meta} = Rec, Only) ->
    Intersected = intersect_only(Only, maps:get(only, Meta, all)),
    UpdatedRec = Rec#sp_rec{meta = Meta#{only => Intersected}},
    NewMeta = recheck_deferred_duplicate(Meta#{only => Intersected}, json_names(UpdatedRec)),
    UpdatedRec#sp_rec{meta = NewMeta};
apply_only(#sp_union{types = Types} = Union, Only) ->
    Union#sp_union{types = [apply_only(T, Only) || T <- Types]};
apply_only(#sp_type_with_variables{type = Inner} = TypeWithVars, Only) ->
    TypeWithVars#sp_type_with_variables{type = apply_only(Inner, Only)};
apply_only(#sp_remote_type{meta = Meta} = Remote, Only) ->
    Intersected = intersect_only(Only, maps:get(only, Meta, all)),
    Remote#sp_remote_type{meta = Meta#{only => Intersected}};
apply_only(#sp_user_type_ref{meta = Meta} = Ref, Only) ->
    Intersected = intersect_only(Only, maps:get(only, Meta, all)),
    Ref#sp_user_type_ref{meta = Meta#{only => Intersected}};
apply_only(#sp_rec_ref{meta = Meta} = RecRef, Only) ->
    Intersected = intersect_only(Only, maps:get(only, Meta, all)),
    RecRef#sp_rec_ref{meta = Meta#{only => Intersected}};
apply_only(Other, _Only) ->
    Other.

-spec recheck_deferred_duplicate(spectra:sp_type_meta(), [binary()]) -> spectra:sp_type_meta().
recheck_deferred_duplicate(#{duplicate_json_name := _} = Meta, Names) ->
    apply_deferred_duplicate(Meta, duplicate_names(Names));
recheck_deferred_duplicate(Meta, _Names) ->
    Meta.

-doc "Applies all structural transforms stored in a type-ref meta map (`only`, `field_case`, `field_aliases`) to a resolved type. Call after resolving a `#sp_user_type_ref{}`, `#sp_remote_type{}`, or `#sp_rec_ref{}` to honour transforms declared at the alias site.".
-spec apply_ref_meta(spectra:sp_type(), spectra:sp_type_meta()) -> spectra:sp_type().
apply_ref_meta(Type, Meta) ->
    OnlyFiltered =
        case Meta of
            #{only := Only} -> apply_only(Type, Only);
            _ -> Type
        end,
    FieldCase = maps:get(field_case, Meta, undefined),
    Aliases = maps:get(field_aliases, Meta, #{}),
    apply_field_naming(OnlyFiltered, FieldCase, Aliases).

-doc """
Applies `Meta` (`only`, `field_case`, `field_aliases`) and type arguments `Args`
to the target `Type` of a user or remote type reference.

Applies `Meta` before substituting `Args` so `field_case` does not rewrite
keys inside substituted argument types, then re-applies `only` and
`field_aliases` after substitution so they still take effect when the target
body is a bare type variable (such as `-type opt(T) :: T | undefined.`).
""".
-spec apply_ref_args(
    spectra:type_info(),
    #sp_user_type_ref{} | #sp_remote_type{},
    spectra:sp_type(),
    [spectra:sp_type()],
    spectra:sp_type_meta()
) -> spectra:sp_type().
apply_ref_args(_TypeInfo, Ref, TargetType, [], Meta) ->
    spectra_type:propagate_params(Ref, apply_ref_meta(TargetType, Meta));
apply_ref_args(TypeInfo, Ref, TargetType, Args, Meta) ->
    Target1 = apply_ref_meta(TargetType, Meta),
    Target2 = spectra_util:apply_args(TypeInfo, Target1, Args),
    Target3 = apply_ref_meta(Target2, maps:with([only, field_aliases], Meta)),
    spectra_type:propagate_params(Ref, Target3).

-spec apply_type_parameters(spectra:sp_type(), map()) -> spectra:sp_type().
apply_type_parameters(Type, #{type_parameters := Params}) ->
    spectra_type:update_meta(Type, #{parameters => Params});
apply_type_parameters(Type, #{}) ->
    Type.

build_type_info(Module, IsBehaviour, NamedTypes) ->
    TypeInfo = lists:foldl(
        fun build_type_info_fold/2, spectra_type_info:new(Module, IsBehaviour), NamedTypes
    ),
    precompute_missing_info(TypeInfo).

-spec precompute_missing_info(spectra:type_info()) -> spectra:type_info().
precompute_missing_info(TypeInfo) ->
    WithTypes = spectra_type_info:map_types(
        fun(T) -> populate_missing(TypeInfo, T) end, TypeInfo
    ),
    spectra_type_info:map_records(
        fun(R) -> #sp_rec{} = populate_missing(TypeInfo, R) end, WithTypes
    ).

-spec populate_missing(spectra:type_info(), spectra:sp_type()) -> spectra:sp_type().
populate_missing(TypeInfo, #sp_map{fields = Fields} = Map) ->
    Updated = [
        case F of
            #literal_map_field{val_type = VT} ->
                F#literal_map_field{
                    val_type = populate_missing(TypeInfo, VT),
                    missing = spectra_type:static_missing_info(TypeInfo, VT)
                };
            #typed_map_field{key_type = KT, val_type = VT} ->
                F#typed_map_field{
                    key_type = populate_missing(TypeInfo, KT),
                    val_type = populate_missing(TypeInfo, VT)
                }
        end
     || F <- Fields
    ],
    Map#sp_map{fields = Updated};
populate_missing(TypeInfo, #sp_rec{fields = Fields} = Rec) ->
    Updated = [
        F#sp_rec_field{
            type = populate_missing(TypeInfo, T),
            missing = spectra_type:static_missing_info(TypeInfo, T)
        }
     || #sp_rec_field{type = T} = F <- Fields
    ],
    Rec#sp_rec{fields = Updated};
populate_missing(TypeInfo, #sp_union{types = Types} = Union) ->
    Union#sp_union{types = [populate_missing(TypeInfo, T) || T <- Types]};
populate_missing(TypeInfo, #sp_type_with_variables{type = Inner} = TWV) ->
    TWV#sp_type_with_variables{type = populate_missing(TypeInfo, Inner)};
populate_missing(TypeInfo, #sp_list{type = Elem} = List) ->
    List#sp_list{type = populate_missing(TypeInfo, Elem)};
populate_missing(TypeInfo, #sp_nonempty_list{type = Elem} = List) ->
    List#sp_nonempty_list{type = populate_missing(TypeInfo, Elem)};
populate_missing(TypeInfo, #sp_maybe_improper_list{elements = Elem, tail = Tail} = List) ->
    List#sp_maybe_improper_list{
        elements = populate_missing(TypeInfo, Elem),
        tail = populate_missing(TypeInfo, Tail)
    };
populate_missing(TypeInfo, #sp_nonempty_improper_list{elements = Elem, tail = Tail} = List) ->
    List#sp_nonempty_improper_list{
        elements = populate_missing(TypeInfo, Elem),
        tail = populate_missing(TypeInfo, Tail)
    };
populate_missing(TypeInfo, #sp_tuple{fields = Fields} = Tuple) when is_list(Fields) ->
    Tuple#sp_tuple{fields = [populate_missing(TypeInfo, F) || F <- Fields]};
populate_missing(TypeInfo, #sp_function{args = any, return = Return} = Func) ->
    Func#sp_function{return = populate_missing(TypeInfo, Return)};
populate_missing(TypeInfo, #sp_function{args = Args, return = Return} = Func) when is_list(Args) ->
    Func#sp_function{
        args = [populate_missing(TypeInfo, A) || A <- Args],
        return = populate_missing(TypeInfo, Return)
    };
populate_missing(TypeInfo, #sp_remote_type{mfargs = {Mod, Name, Args}} = Remote) ->
    Remote#sp_remote_type{mfargs = {Mod, Name, [populate_missing(TypeInfo, A) || A <- Args]}};
populate_missing(TypeInfo, #sp_user_type_ref{variables = Vars} = Ref) ->
    Ref#sp_user_type_ref{variables = [populate_missing(TypeInfo, V) || V <- Vars]};
populate_missing(TypeInfo, #sp_rec_ref{field_types = FieldTypes} = RecRef) ->
    RecRef#sp_rec_ref{field_types = [{N, populate_missing(TypeInfo, T)} || {N, T} <- FieldTypes]};
populate_missing(_TypeInfo, Other) ->
    Other.

build_type_info_fold({{type, Name, Arity}, Type}, TypeInfo) ->
    TaggedType = spectra_type:update_meta(Type, #{name => {type, Name, Arity}}),
    spectra_type_info:add_type(TypeInfo, Name, Arity, TaggedType);
build_type_info_fold({{record, Name}, Record}, TypeInfo) ->
    #sp_rec{} = TaggedRecord = spectra_type:update_meta(Record, #{name => {record, Name}}),
    spectra_type_info:add_record(TypeInfo, Name, TaggedRecord);
build_type_info_fold({{function, Name, Arity}, FuncSpec}, TypeInfo) ->
    spectra_type_info:add_function(TypeInfo, Name, Arity, FuncSpec).

-spec type_in_form(erl_parse:abstract_form() | erl_parse:form_info()) ->
    false | {true, type_form_result()}.
-type type_form_result() ::
    {{type, atom(), arity()}, spectra:sp_type()}
    | {{record, atom()}, spectra:sp_type()}
    | {{function, atom(), arity()}, [spectra:sp_function_spec()]}.

type_in_form({attribute, _, record, {RecordName, Fields}}) when
    is_list(Fields) andalso is_atom(RecordName)
->
    FieldInfos = lists:map(fun record_field_info/1, Fields),
    {true,
        {{record, RecordName}, #sp_rec{
            name = RecordName,
            fields = FieldInfos,
            arity = length(FieldInfos) + 1
        }}};
type_in_form({attribute, _, TypeOrOpaque, {TypeName, {_, _, record, Attrs}, [] = Args}}) when
    is_atom(TypeName) andalso
        (TypeOrOpaque =:= type orelse TypeOrOpaque =:= opaque orelse TypeOrOpaque =:= nominal)
->
    %% FIXME: Sort out why this function clause differs from all others.
    true = is_list(Attrs),
    {RecordName, FieldTypes} = record_field_types(Attrs),
    TypeArity = length(Args),
    Record = #sp_rec_ref{record_name = RecordName, field_types = FieldTypes},
    {true, {{type, TypeName, TypeArity}, Record}};
type_in_form({attribute, _, TypeOrOpaque, {TypeName, Type, Args}}) when
    is_atom(TypeName) andalso
        is_list(Args) andalso
        (TypeOrOpaque =:= type orelse TypeOrOpaque =:= opaque orelse TypeOrOpaque =:= nominal)
->
    [FieldInfo] = field_info_to_type(Type),
    Vars = lists:map(fun({var, _, VarName}) when is_atom(VarName) -> VarName end, Args),
    TypeArity = length(Args),
    case Vars of
        [] ->
            {true, {{type, TypeName, TypeArity}, FieldInfo}};
        _ ->
            {true,
                {{type, TypeName, TypeArity}, #sp_type_with_variables{type = FieldInfo, vars = Vars}}}
    end;
type_in_form({attribute, _, spec, {{FunctionName, Arity}, FunctionTypes}}) when
    is_atom(FunctionName) andalso is_integer(Arity) andalso is_list(FunctionTypes)
->
    ProcessedSpecs =
        lists:map(
            fun(FuncType) ->
                case FuncType of
                    {type, _, 'fun', [{type, _, product, Args}, ReturnType]} when
                        is_list(Args)
                    ->
                        ArgTypes =
                            lists:map(
                                fun(Arg) ->
                                    [ArgType] = field_info_to_type(Arg),
                                    ArgType
                                end,
                                Args
                            ),
                        [ReturnTypeProcessed] = field_info_to_type(ReturnType),
                        #sp_function_spec{args = ArgTypes, return = ReturnTypeProcessed};
                    {type, _, bounded_fun, [
                        {type, _, 'fun', [{type, _, product, Args}, ReturnType]}, Constraints
                    ]} when
                        is_list(Args) andalso is_list(Constraints)
                    ->
                        ConstraintMap = bound_fun_constraints(Constraints),
                        ArgTypes =
                            lists:map(
                                fun(Arg) ->
                                    [ArgType] =
                                        field_info_to_type(
                                            bound_fun_substitute_vars(
                                                Arg,
                                                ConstraintMap
                                            )
                                        ),
                                    ArgType
                                end,
                                Args
                            ),
                        [ReturnTypeProcessed] =
                            field_info_to_type(
                                bound_fun_substitute_vars(
                                    ReturnType,
                                    ConstraintMap
                                )
                            ),
                        #sp_function_spec{args = ArgTypes, return = ReturnTypeProcessed}
                end
            end,
            FunctionTypes
        ),
    {true, {{function, FunctionName, Arity}, ProcessedSpecs}};
type_in_form({attribute, _, spec, Spec}) ->
    error({bug_spec_not_handled, Spec});
type_in_form({attribute, _, TypeOrOpaque, _} = T) when
    TypeOrOpaque =:= opaque orelse TypeOrOpaque =:= type orelse TypeOrOpaque =:= nominal
->
    error({not_supported, T});
type_in_form(_) ->
    false.

-spec record_field_types(list()) -> {atom(), [spectra:record_field_arg()]}.
record_field_types(Attrs) ->
    [{atom, _, RecordName} | FieldInfo] = Attrs,
    true = is_atom(RecordName),
    FieldTypes =
        lists:map(
            fun({type, _, field_type, [{atom, _, FieldName}, RowFieldInfo]}) when
                is_atom(FieldName)
            ->
                [FieldType] = field_info_to_type(RowFieldInfo),
                {FieldName, FieldType}
            end,
            FieldInfo
        ),
    {RecordName, FieldTypes}.

-spec field_info_to_type(term()) -> [spectra:sp_type()].
field_info_to_type({ann_type, _, [{var, _, _VarName}, Type]}) ->
    field_info_to_type(Type);
field_info_to_type({atom, _, Value}) when is_atom(Value) ->
    [#sp_literal{value = Value, binary_value = atom_to_binary(Value, utf8)}];
field_info_to_type({char, _, Value}) when is_integer(Value) ->
    [#sp_literal{value = Value, binary_value = integer_to_binary(Value)}];
field_info_to_type({integer, _, Value}) when is_integer(Value) ->
    [#sp_literal{value = Value, binary_value = integer_to_binary(Value)}];
field_info_to_type(Op) when element(1, Op) =:= op ->
    Value = spectra_safe_erl_eval:integer_value(Op),
    [#sp_literal{value = Value, binary_value = integer_to_binary(Value)}];
field_info_to_type({var, _, VarName}) when is_atom(VarName) ->
    [#sp_var{name = VarName}];
field_info_to_type({remote_type, _, [{atom, _, Module}, {atom, _, Type}, Args]}) when
    is_atom(Module) andalso is_atom(Type) andalso is_list(Args)
->
    MyArgs =
        lists:map(
            fun(Arg) ->
                [ArgType] = field_info_to_type(Arg),
                ArgType
            end,
            Args
        ),
    [#sp_remote_type{mfargs = {Module, Type, MyArgs}, arity = length(MyArgs)}];
field_info_to_type({Type, _, map, any}) when
    Type =:= type orelse Type =:= opaque orelse Type =:= nominal
->
    MapFields =
        [
            #typed_map_field{
                kind = assoc,
                key_type = #sp_simple_type{type = term},
                val_type = #sp_simple_type{type = term}
            }
        ],
    [#sp_map{fields = MapFields, struct_name = undefined}];
field_info_to_type({Type, _, tuple, any}) when
    Type =:= type orelse Type =:= opaque orelse Type =:= nominal
->
    [#sp_tuple{fields = any}];
field_info_to_type({user_type, _, Type, TypeAttrs}) when
    is_atom(Type) andalso is_list(TypeAttrs)
->
    TAttrs = lists:flatmap(fun field_info_to_type/1, TypeAttrs),
    [#sp_user_type_ref{type_name = Type, variables = TAttrs, arity = length(TAttrs)}];
field_info_to_type({TypeOrOpaque, _, Type, TypeAttrs}) when
    is_list(TypeAttrs) andalso
        (TypeOrOpaque =:= type orelse TypeOrOpaque =:= opaque orelse TypeOrOpaque =:= nominal)
->
    case Type of
        record ->
            {SubTypeRecordName, FieldTypes} = record_field_types(TypeAttrs),
            [#sp_rec_ref{record_name = SubTypeRecordName, field_types = FieldTypes}];
        map ->
            MapFields = lists:flatmap(fun map_field_info/1, TypeAttrs),
            {StructName, NewMapFields} = extract_struct_name(MapFields),
            [#sp_map{fields = NewMapFields, struct_name = StructName}];
        tuple ->
            TupleFields = lists:flatmap(fun field_info_to_type/1, TypeAttrs),
            [#sp_tuple{fields = TupleFields}];
        union ->
            UnionFields = lists:flatmap(fun field_info_to_type/1, TypeAttrs),
            [#sp_union{types = UnionFields}];
        Fun when Fun =:= 'fun' orelse Fun =:= function ->
            case TypeAttrs of
                [] ->
                    [#sp_function{args = any, return = #sp_simple_type{type = term}}];
                [{type, _, any}, ReturnType] ->
                    [AReturnType] = field_info_to_type(ReturnType),
                    [#sp_function{args = any, return = AReturnType}];
                [{type, _, product, FunArgTypes}, ReturnType] ->
                    true = is_list(FunArgTypes),
                    AFunArgTypes = lists:flatmap(fun field_info_to_type/1, FunArgTypes),
                    [AReturnType] = field_info_to_type(ReturnType),
                    [#sp_function{args = AFunArgTypes, return = AReturnType}]
            end;
        arity ->
            [
                #sp_range{
                    type = integer,
                    lower_bound = 0,
                    upper_bound = 255
                }
            ];
        byte ->
            [
                #sp_range{
                    type = integer,
                    lower_bound = 0,
                    upper_bound = 255
                }
            ];
        char ->
            [
                #sp_range{
                    type = integer,
                    lower_bound = 0,
                    upper_bound = 16#10ffff
                }
            ];
        mfa ->
            [
                #sp_tuple{
                    fields =
                        [
                            #sp_simple_type{type = atom},
                            #sp_simple_type{type = atom},
                            #sp_range{
                                type = integer,
                                lower_bound = 0,
                                upper_bound = 255
                            }
                        ]
                }
            ];
        any ->
            [#sp_simple_type{type = term}];
        timeout ->
            [
                #sp_union{
                    types =
                        [
                            #sp_simple_type{type = non_neg_integer},
                            #sp_literal{value = infinity, binary_value = <<"infinity">>}
                        ]
                }
            ];
        pid ->
            [#sp_simple_type{type = pid}];
        iodata ->
            [#sp_simple_type{type = iodata}];
        iolist ->
            [#sp_simple_type{type = iolist}];
        port ->
            [#sp_simple_type{type = port}];
        reference ->
            [#sp_simple_type{type = reference}];
        node ->
            [#sp_simple_type{type = atom}];
        identifier ->
            [
                #sp_union{
                    types =
                        [
                            #sp_simple_type{type = pid},
                            #sp_simple_type{type = port},
                            #sp_simple_type{type = reference}
                        ]
                }
            ];
        range ->
            [MinValue, MaxValue] = TypeAttrs,
            Min = spectra_safe_erl_eval:integer_value(MinValue),
            Max = spectra_safe_erl_eval:integer_value(MaxValue),
            [
                #sp_range{
                    type = integer,
                    lower_bound = Min,
                    upper_bound = Max
                }
            ];
        list ->
            case lists:flatmap(fun field_info_to_type/1, TypeAttrs) of
                [ListType] ->
                    [#sp_list{type = ListType}];
                [] ->
                    [#sp_list{type = #sp_simple_type{type = term}}]
            end;
        nonempty_list ->
            case lists:flatmap(fun field_info_to_type/1, TypeAttrs) of
                [ListType] ->
                    [#sp_nonempty_list{type = ListType}];
                [] ->
                    [#sp_nonempty_list{type = #sp_simple_type{type = term}}]
            end;
        maybe_improper_list ->
            case lists:flatmap(fun field_info_to_type/1, TypeAttrs) of
                [Elements, Tail] ->
                    [#sp_maybe_improper_list{elements = Elements, tail = Tail}];
                [] ->
                    [
                        #sp_maybe_improper_list{
                            elements = #sp_simple_type{type = term},
                            tail = #sp_simple_type{type = term}
                        }
                    ]
            end;
        nonempty_improper_list ->
            [Elements, Tail] = lists:flatmap(fun field_info_to_type/1, TypeAttrs),
            [#sp_nonempty_improper_list{elements = Elements, tail = Tail}];
        nonempty_maybe_improper_list ->
            case lists:flatmap(fun field_info_to_type/1, TypeAttrs) of
                [Elements, Tail] ->
                    [
                        #sp_nonempty_improper_list{
                            elements = Elements,
                            tail = #sp_union{
                                types = [Tail, #sp_literal{value = [], binary_value = <<"[]">>}]
                            }
                        }
                    ];
                [] ->
                    [
                        #sp_nonempty_improper_list{
                            elements = #sp_simple_type{type = term},
                            tail = #sp_simple_type{type = term}
                        }
                    ]
            end;
        module ->
            [#sp_simple_type{type = atom}];
        PrimaryType when ?is_primary_type(PrimaryType) ->
            [#sp_simple_type{type = PrimaryType}];
        PartailRangeInteger when ?is_predefined_int_range(PartailRangeInteger) ->
            [#sp_simple_type{type = PartailRangeInteger}];
        bitstring ->
            [#sp_simple_type{type = bitstring}];
        nonempty_bitstring ->
            [#sp_simple_type{type = nonempty_bitstring}];
        dynamic ->
            [#sp_simple_type{type = term}];
        nil ->
            %% FIXME: Need to investigate nil. is this the same nil as in elixir?
            [#sp_literal{value = [], binary_value = <<"[]">>}];
        none ->
            [#sp_simple_type{type = none}];
        no_return ->
            [#sp_simple_type{type = none}]
    end.

-spec map_field_info(term()) ->
    [spectra:map_field()].
map_field_info({_TypeOfType, _, Type, [KeyFieldInfo, ValueFieldInfo]}) ->
    Kind =
        case Type of
            map_field_assoc ->
                assoc;
            map_field_exact ->
                exact
        end,
    [ValueType] = field_info_to_type(ValueFieldInfo),
    case field_info_to_type(KeyFieldInfo) of
        [#sp_literal{value = MapFieldName, binary_value = BinaryName}] when
            is_atom(MapFieldName) orelse is_integer(MapFieldName)
        ->
            [
                #literal_map_field{
                    kind = Kind,
                    name = MapFieldName,
                    binary_name = BinaryName,
                    val_type = ValueType
                }
            ];
        [KeyType] ->
            [
                #typed_map_field{
                    kind = Kind,
                    key_type = KeyType,
                    val_type = ValueType
                }
            ]
    end.

-spec record_field_info(erl_parse__af_field_decl()) -> #sp_rec_field{}.
record_field_info({record_field, _, {atom, _, FieldName}, Default}) when
    is_atom(FieldName)
->
    #sp_rec_field{
        name = FieldName,
        binary_name = atom_to_binary(FieldName, utf8),
        type = #sp_simple_type{type = term},
        default = spectra_safe_erl_eval:eval_record_default(Default)
    };
record_field_info({record_field, _, {atom, _, FieldName}}) when is_atom(FieldName) ->
    #sp_rec_field{
        name = FieldName,
        binary_name = atom_to_binary(FieldName, utf8),
        type = #sp_simple_type{type = term}
    };
record_field_info({typed_record_field, {record_field, _, {atom, _, FieldName}}, Type}) when
    is_atom(FieldName)
->
    [TypeInfo] = field_info_to_type(Type),
    #sp_rec_field{
        name = FieldName,
        binary_name = atom_to_binary(FieldName, utf8),
        type = TypeInfo
    };
record_field_info(
    {typed_record_field, {record_field, _, {atom, _, FieldName}, Default}, Type}
) when
    is_atom(FieldName)
->
    [TypeInfo] = field_info_to_type(Type),
    #sp_rec_field{
        name = FieldName,
        binary_name = atom_to_binary(FieldName, utf8),
        type = TypeInfo,
        default = spectra_safe_erl_eval:eval_record_default(Default)
    }.

%% Helper functions for bounded_fun handling
-spec bound_fun_constraints(list()) -> #{atom() => term()}.
bound_fun_constraints(Constraints) ->
    lists:foldl(fun bound_fun_constraint_aux/2, #{}, Constraints).

bound_fun_constraint_aux(
    {type, _, constraint, [{atom, _, is_subtype}, [{var, _, VarName}, TypeDef]]},
    Acc
) when
    is_atom(VarName)
->
    Acc#{VarName => TypeDef};
bound_fun_constraint_aux(Constraint, _Acc) ->
    error({unsupported_constraint, Constraint}).

-spec bound_fun_substitute_vars(term(), #{atom() => term()}) -> term().
bound_fun_substitute_vars(Term, ConstraintMap) ->
    bound_fun_substitute_vars(Term, ConstraintMap, #{}).

-spec bound_fun_substitute_vars(term(), #{atom() => term()}, #{atom() => true}) -> term().
bound_fun_substitute_vars({var, _, VarName} = Var, ConstraintMap, Visited) when
    is_atom(VarName)
->
    case Visited of
        #{VarName := true} ->
            Var;
        #{} ->
            case ConstraintMap of
                #{VarName := TypeDef} ->
                    bound_fun_substitute_vars(
                        TypeDef, ConstraintMap, Visited#{VarName => true}
                    );
                #{} ->
                    Var
            end
    end;
bound_fun_substitute_vars({ann_type, Anno, [Var, Type]}, ConstraintMap, Visited) ->
    {ann_type, Anno, [Var, bound_fun_substitute_vars(Type, ConstraintMap, Visited)]};
bound_fun_substitute_vars({type, Anno, TypeName, Args}, ConstraintMap, Visited) when
    is_list(Args)
->
    {type, Anno, TypeName, [
        bound_fun_substitute_vars(Arg, ConstraintMap, Visited)
     || Arg <- Args
    ]};
bound_fun_substitute_vars({user_type, Anno, TypeName, Args}, ConstraintMap, Visited) when
    is_list(Args)
->
    {user_type, Anno, TypeName, [
        bound_fun_substitute_vars(Arg, ConstraintMap, Visited)
     || Arg <- Args
    ]};
bound_fun_substitute_vars({remote_type, Anno, [Mod, Name, Args]}, ConstraintMap, Visited) when
    is_list(Args)
->
    {remote_type, Anno, [
        Mod,
        Name,
        [bound_fun_substitute_vars(Arg, ConstraintMap, Visited) || Arg <- Args]
    ]};
bound_fun_substitute_vars(Term, _ConstraintMap, _Visited) ->
    Term.

%% Helper function to extract struct name from map fields for Elixir structs
-spec extract_struct_name([spectra:map_field()]) ->
    {undefined | atom(), [spectra:map_field()]}.
extract_struct_name(MapFields) ->
    case
        lists:partition(
            fun
                (#literal_map_field{name = '__struct__', kind = exact}) ->
                    true;
                (#literal_map_field{name = '__struct__', kind = assoc}) ->
                    true;
                (_) ->
                    false
            end,
            MapFields
        )
    of
        {[#literal_map_field{val_type = #sp_literal{value = SName}}], OtherMapFields} when
            is_atom(SName) andalso SName =/= undefined
        ->
            {SName, OtherMapFields};
        {_, _} ->
            {undefined, MapFields}
    end.
