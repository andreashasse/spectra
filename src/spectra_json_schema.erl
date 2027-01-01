-module(spectra_json_schema).

-export([
    to_schema/3,
    to_schema_ref/4,
    add_schema_version/1,
    new_state/3,
    to_schema_with_state/4,
    to_inline_schema_with_state/4,
    to_component_schema/4,
    component_ref_name/2,
    component_def_key/2,
    discover_component_refs/3,
    get_defs/1,
    get_ref_names/1,
    rewrite_schema_refs/2
]).

-ignore_xref([to_schema/3, add_schema_version/1]).

-include("../include/spectra_internal.hrl").

-define(SCHEMA_STATE_KEY, {?MODULE, active_schema_state}).

-type named_ref_key() ::
    {module(), {type, atom(), arity()}, [spectra:sp_type()], spectra:sp_type_meta()}
    | {module(), {record, atom()}, [spectra:record_field_arg()], spectra:sp_type_meta()}.
-type ref_key() ::
    named_ref_key()
    | {tagged, SchemaName :: binary(), Property :: binary(), Tag :: binary(), named_ref_key()}.
%% A named schema: a type or record, or the copy of a discriminated union member
%% that has the injected tag.
-type component_ref() ::
    {ref, module(), spectra:sp_type_reference()}
    | {tagged, SchemaName :: binary(), Property :: binary(), Tag :: binary(), module(),
        spectra:sp_type_reference()}.
-type discriminator_object() :: #{
    propertyName := binary(),
    mapping := #{binary() => binary()}
}.
-type config_key() ::
    {spectra:nil_fields(), boolean(), spectra:unknown_fields(), spectra:field_case()}.
-type def_key() :: {ref_key(), config_key()}.
%% Called only when a definition needs a name, since it can load the type's module.
-type name_source() :: fun(() -> binary()).
-type active_entry() :: {pos_integer(), non_neg_integer(), name_source()}.
-type visited_key() :: {module(), spectra:sp_type_reference(), [spectra:sp_type()]}.
-type visited_set() :: #{visited_key() => true}.
-type schema_result() :: json_schema_object() | unguarded_cycle.
-type missing_status() :: missing | cycle | false.

-record(schema_state, {
    ref_prefix = <<"#/$defs/">> :: binary(),
    depth = 0 :: non_neg_integer(),
    container_depth = 0 :: non_neg_integer(),
    inside_container = false :: boolean(),
    min_back_depth = infinity :: pos_integer() | infinity,
    active = #{} :: #{def_key() => active_entry()},
    component_names = #{} :: #{def_key() => binary()},
    ref_names = #{} :: #{def_key() => binary()},
    used_names = #{} :: #{binary() => true},
    defs = #{} :: #{binary() => json_schema_object()},
    %% True below a union, also through references, unlike inside_container
    in_union = false :: boolean(),
    %% True while a codec builds a schema
    in_codec = false :: boolean(),
    %% Refs to discriminated unions that already allow null
    nullable_refs = #{} :: #{binary() => true},
    %% The refs found so far while discover_component_refs/3 runs
    discovered = undefined :: undefined | [component_ref()]
}).
-type schema_state() :: #schema_state{}.

-type json_schema_object() :: #{
    '$ref' => binary(),
    '$defs' => #{binary() => json_schema_object()},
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
    '$ref' => binary(),
    '$defs' => #{binary() => json_schema_object()},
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
    discriminator => discriminator_object(),
    properties => #{binary() => json_schema_object()},
    required => [binary()],
    additionalProperties => boolean() | json_schema_object(),
    propertyNames => json_schema_object()
}.

-export_type([
    json_schema/0,
    json_schema_object/0,
    schema_state/0,
    component_ref/0,
    config_key/0,
    def_key/0,
    ref_key/0
]).

%% API

-doc """
Generates a JSON Schema object for `Type` using `Config` for codec and cache settings.
Discriminated unions emit `oneOf` with inlined members and no `discriminator`.
""".
-spec to_schema(spectra:type_info(), spectra:sp_type(), spectra:sp_config()) ->
    json_schema_object().
to_schema(TypeInfo, Type, Config) ->
    run_with_ambient_state(fun(State0) ->
        to_schema_with_state(TypeInfo, Type, Config, State0)
    end).

-doc "Generates a JSON Schema object for a named type or record reference, dispatching codecs within the shared schema state.".
-spec to_schema_ref(
    spectra:type_info(), spectra:sp_type_reference(), spectra:sp_type(), spectra:sp_config()
) ->
    json_schema_object().
to_schema_ref(TypeInfo, TypeRef, SpType, Config) ->
    run_with_ambient_state(fun(State0) ->
        to_ref_or_codec_schema(TypeInfo, TypeRef, SpType, Config, State0)
    end).

-spec run_with_ambient_state(
    fun((schema_state()) -> {json_schema_object(), schema_state()})
) ->
    json_schema_object().
run_with_ambient_state(Fun) ->
    case get(?SCHEMA_STATE_KEY) of
        undefined ->
            State0 = new_state(<<"#/$defs/">>, #{}, #{}),
            {Schema, State1} = Fun(State0),
            attach_defs(Schema, State1#schema_state.defs);
        #schema_state{} = AmbientState ->
            erase(?SCHEMA_STATE_KEY),
            try Fun(AmbientState) of
                {Schema, State1} ->
                    put(?SCHEMA_STATE_KEY, State1),
                    Schema
            catch
                Class:Reason:Stacktrace ->
                    put(?SCHEMA_STATE_KEY, AmbientState),
                    erlang:raise(Class, Reason, Stacktrace)
            end
    end.

-spec schema_def_name(spectra:type_info(), spectra:sp_type_reference()) -> binary().
schema_def_name(TypeInfo, TypeRef) ->
    Type =
        case TypeRef of
            {type, Name, Arity} -> spectra_type_info:get_type(TypeInfo, Name, Arity);
            {record, Name} -> spectra_type_info:get_record(TypeInfo, Name)
        end,
    case spectra_type:get_meta(Type) of
        #{component_name := ComponentName} -> ComponentName;
        #{} -> default_def_name(spectra_type_info:get_module(TypeInfo), TypeRef)
    end.

%% The name of a type that TypeInfo's module refers to. A type with a registered
%% codec can be in a module without debug_info, so that module is not loaded.
-spec referenced_def_name(
    spectra:type_info(), module(), spectra:sp_type_reference(), spectra:sp_config()
) -> binary().
referenced_def_name(TypeInfo, Module, TypeRef, #sp_config{codecs = Codecs} = Config) ->
    case spectra_type_info:get_module(TypeInfo) of
        Module ->
            schema_def_name(TypeInfo, TypeRef);
        _ when is_map_key({Module, TypeRef}, Codecs) ->
            default_def_name(Module, TypeRef);
        _ ->
            schema_def_name(spectra_module_types:get(Module, Config), TypeRef)
    end.

-spec name_source(
    spectra:type_info(), module(), spectra:sp_type_reference(), spectra:sp_config()
) -> name_source().
name_source(TypeInfo, Module, TypeRef, Config) ->
    fun() -> referenced_def_name(TypeInfo, Module, TypeRef, Config) end.

-spec default_def_name(module(), spectra:sp_type_reference()) -> binary().
default_def_name(Module, {type, t, 0}) ->
    ModuleStr = atom_to_list(Module),
    Parts = string:split(ModuleStr, ".", all),
    LastPart = lists:last(Parts),
    sanitize_def_name(capitalize_word(LastPart));
default_def_name(_Module, TypeRef) ->
    type_ref_to_def_name(TypeRef).

-spec config_key(spectra:sp_config()) -> config_key().
config_key(#sp_config{
    nil_fields = NilFields,
    missing_value_as_null = MissingAsNull,
    unknown_fields = UnknownFields,
    field_case = FieldCase
}) ->
    {NilFields, MissingAsNull, UnknownFields, FieldCase}.

-spec new_state(binary(), #{def_key() => binary()}, #{binary() => true}) -> schema_state().
new_state(RefPrefix, ComponentNames, UsedNames) ->
    #schema_state{
        ref_prefix = RefPrefix,
        component_names = ComponentNames,
        used_names = UsedNames
    }.

-spec get_defs(schema_state()) -> #{binary() => json_schema_object()}.
get_defs(#schema_state{defs = Defs}) ->
    Defs.

-spec get_ref_names(schema_state()) -> #{def_key() => binary()}.
get_ref_names(#schema_state{ref_names = RefNames}) ->
    RefNames.

-spec to_schema_with_state(
    spectra:type_info(), spectra:sp_type(), spectra:sp_config(), schema_state()
) ->
    {json_schema_object(), schema_state()}.
to_schema_with_state(TypeInfo, Type, Config, State) ->
    PreparedType = spectra_abstract_code:apply_default_field_case(
        Type, Config#sp_config.field_case
    ),
    {Result, State1} =
        case spectra_type:get_meta(PreparedType) of
            #{name := TypeRef} ->
                Module = spectra_type_info:get_module(TypeInfo),
                RootKey = {Module, TypeRef, [], #{}},
                expand_ref(
                    RootKey,
                    name_source(TypeInfo, Module, TypeRef, Config),
                    PreparedType,
                    Config,
                    State,
                    fun(St) -> to_schema_for_sp_type(TypeInfo, PreparedType, Config, St) end
                );
            _ ->
                to_schema_for_sp_type(TypeInfo, PreparedType, Config, State)
        end,
    {unwrap_schema(Result, PreparedType), State1}.

-spec to_inline_schema_with_state(
    spectra:type_info(), spectra:sp_type_or_ref(), spectra:sp_config(), schema_state()
) ->
    {json_schema_object(), schema_state()}.
to_inline_schema_with_state(TypeInfo, {type, Name, Arity} = TypeRef, Config, State) ->
    Type = spectra_type_info:get_type(TypeInfo, Name, Arity),
    to_ref_or_codec_schema(TypeInfo, TypeRef, Type, Config, State);
to_inline_schema_with_state(TypeInfo, {record, RecordName} = TypeRef, Config, State) ->
    Record = spectra_type_info:get_record(TypeInfo, RecordName),
    to_ref_or_codec_schema(TypeInfo, TypeRef, Record, Config, State);
to_inline_schema_with_state(TypeInfo, SpType, Config, State) ->
    to_schema_with_state(TypeInfo, SpType, Config, State).

-spec to_ref_or_codec_schema(
    spectra:type_info(),
    spectra:sp_type_reference(),
    spectra:sp_type(),
    spectra:sp_config(),
    schema_state()
) ->
    {json_schema_object(), schema_state()}.
to_ref_or_codec_schema(TypeInfo, TypeRef, SpType, Config, State) ->
    Module = spectra_type_info:get_module(TypeInfo),
    RootKey = {Module, TypeRef, [], #{}},
    {Result, State1} = expand_maybe_codec_ref(
        TypeInfo,
        Module,
        TypeRef,
        SpType,
        RootKey,
        name_source(TypeInfo, Module, TypeRef, Config),
        Config,
        State,
        fun(St) -> to_schema_for_sp_type(TypeInfo, SpType, Config, St) end
    ),
    {unwrap_schema(Result, SpType), State1}.

-spec to_component_schema(component_ref(), binary(), spectra:sp_config(), schema_state()) ->
    {json_schema_object(), schema_state()}.
to_component_schema(CompRef, ComponentName, Config, State) ->
    {Module, TypeRef} =
        case CompRef of
            {ref, M, R} -> {M, R};
            {tagged, _SchemaName, _Property, _Tag, M, R} -> {M, R}
        end,
    TypeInfo = spectra_module_types:get(Module, Config),
    SpType =
        case TypeRef of
            {type, Name, Arity} ->
                spectra_type_info:get_type(TypeInfo, Name, Arity);
            {record, RecordName} ->
                spectra_type_info:get_record(TypeInfo, RecordName)
        end,
    RootDefKey = component_def_key(CompRef, Config),
    case {State#schema_state.ref_names, State#schema_state.defs} of
        {#{RootDefKey := ComponentName}, #{ComponentName := ExistingSchema}} ->
            {ExistingSchema, State};
        _ ->
            ExpandFun =
                case CompRef of
                    {ref, _, _} ->
                        fun(St) ->
                            component_root_schema(
                                TypeInfo, Module, TypeRef, SpType, ComponentName, Config, St
                            )
                        end;
                    {tagged, _, Property, Tag, _, _} ->
                        fun(St) ->
                            tagged_member_schema(TypeInfo, SpType, Property, Tag, Config, St)
                        end
                end,
            expand_component_root(RootDefKey, ComponentName, State, ExpandFun)
    end.

-spec component_ref_name(component_ref(), spectra:sp_config()) -> binary().
component_ref_name({ref, Module, TypeRef}, Config) ->
    schema_def_name(spectra_module_types:get(Module, Config), TypeRef);
component_ref_name({tagged, SchemaName, _Property, _Tag, _Module, _TypeRef}, _Config) ->
    SchemaName.

-spec component_def_key(component_ref(), spectra:sp_config()) -> def_key().
component_def_key({ref, Module, TypeRef}, Config) ->
    {{Module, TypeRef, [], #{}}, config_key(Config)};
component_def_key({tagged, SchemaName, Property, Tag, Module, TypeRef}, Config) ->
    {{tagged, SchemaName, Property, Tag, {Module, TypeRef, [], #{}}}, config_key(Config)}.

-doc """
Returns the components that the OpenAPI schema of a component or an inline body
type refers to because of a discriminated union.
""".
-spec discover_component_refs(
    component_ref() | {module(), spectra:sp_type()}, spectra:sp_config(), binary()
) -> [component_ref()].
discover_component_refs(Target, Config, RefPrefix) ->
    State = (new_state(RefPrefix, #{}, #{}))#schema_state{discovered = []},
    {_Schema, State1} =
        case Target of
            {Module, Type} ->
                TypeInfo = spectra_module_types:get(Module, Config),
                to_schema_with_state(TypeInfo, Type, Config, State);
            CompRef ->
                to_component_schema(CompRef, component_ref_name(CompRef, Config), Config, State)
        end,
    case State1#schema_state.discovered of
        Found when is_list(Found) -> lists:usort(Found)
    end.

-spec with_active_frame(
    def_key(),
    name_source(),
    schema_state(),
    fun((schema_state()) -> {Result, schema_state()})
) ->
    {Result, pos_integer(), pos_integer() | infinity, boolean(), schema_state()}.
with_active_frame(DefKey, NameSource, State, Fun) ->
    MyDepth = State#schema_state.depth + 1,
    MyContainerDepth = State#schema_state.container_depth,
    ParentMinBack = State#schema_state.min_back_depth,
    EnteredFromContainer = State#schema_state.inside_container,
    State1 = State#schema_state{
        depth = MyDepth,
        inside_container = false,
        min_back_depth = infinity,
        active = (State#schema_state.active)#{
            DefKey => {MyDepth, MyContainerDepth, NameSource}
        }
    },
    {Result, State2} = Fun(State1),
    ChildMinBack = State2#schema_state.min_back_depth,
    PropagatedMinBack = propagate_min_back(ChildMinBack, MyDepth),
    State3 = State2#schema_state{
        depth = MyDepth - 1,
        inside_container = EnteredFromContainer,
        min_back_depth = min_depth(ParentMinBack, PropagatedMinBack),
        active = maps:remove(DefKey, State2#schema_state.active)
    },
    {Result, MyDepth, ChildMinBack, EnteredFromContainer, State3}.

-spec store_def_ref(binary(), json_schema_object(), schema_state()) ->
    {json_schema_object(), schema_state()}.
store_def_ref(DefName, Schema, State) ->
    RefPrefix = State#schema_state.ref_prefix,
    State1 = State#schema_state{defs = (State#schema_state.defs)#{DefName => Schema}},
    {#{'$ref' => <<RefPrefix/binary, DefName/binary>>}, State1}.

-spec in_container(schema_state(), fun((schema_state()) -> {Result, schema_state()})) ->
    {Result, schema_state()}.
in_container(State, Fun) ->
    State1 = State#schema_state{
        container_depth = State#schema_state.container_depth + 1,
        inside_container = true
    },
    {Result, State2} = Fun(State1),
    State3 = State2#schema_state{
        container_depth = State#schema_state.container_depth,
        inside_container = State#schema_state.inside_container
    },
    {Result, State3}.

-spec component_root_schema(
    spectra:type_info(),
    module(),
    spectra:sp_type_reference(),
    spectra:sp_type(),
    binary(),
    spectra:sp_config(),
    schema_state()
) ->
    {json_schema_object(), schema_state()}.
component_root_schema(TypeInfo, Module, TypeRef, SpType, ComponentName, Config, State) ->
    case try_codec_schema_with_state(TypeInfo, Module, TypeRef, SpType, Config, State) of
        {ok, CodecSchema, StCodec} ->
            {maps:remove('$schema', CodecSchema), StCodec};
        {continue, StContinue} ->
            StMarked = mark_nullable_union(TypeInfo, SpType, ComponentName, Config, StContinue),
            {Res, StExp} = to_schema_for_sp_type(TypeInfo, SpType, Config, StMarked),
            {unwrap_schema(Res, SpType), StExp}
    end.

-spec expand_component_root(
    def_key(),
    binary(),
    schema_state(),
    fun((schema_state()) -> {json_schema_object(), schema_state()})
) ->
    {json_schema_object(), schema_state()}.
expand_component_root(RootDefKey, ComponentName, State, ExpandFun) ->
    {RawSchema, _MyDepth, _ChildMinBack, _EnteredFromContainer, State1} = with_active_frame(
        RootDefKey, fun() -> ComponentName end, State, ExpandFun
    ),
    case State1#schema_state.ref_names of
        #{RootDefKey := DefName} ->
            {_, State2} = store_def_ref(DefName, RawSchema, State1),
            {RawSchema, State2};
        #{} ->
            {RawSchema, State1}
    end.

-spec attach_defs(json_schema_object(), #{binary() => json_schema_object()}) ->
    json_schema_object().
attach_defs(Schema, Defs) when map_size(Defs) =:= 0 ->
    Schema;
attach_defs(Schema, Defs) ->
    Schema#{'$defs' => Defs}.

-spec unwrap_schema(schema_result(), spectra:sp_type()) -> json_schema_object().
unwrap_schema(unguarded_cycle, Type) ->
    erlang:error({type_not_supported, Type});
unwrap_schema(Schema, _Type) ->
    Schema.

-spec structural_meta(spectra:sp_type_meta()) -> spectra:sp_type_meta().
structural_meta(Meta) ->
    maps:with([only, field_aliases, field_case, parameters], Meta).

-spec type_ref_to_def_name(spectra:sp_type_reference()) -> binary().
type_ref_to_def_name({type, TypeName, Arity}) ->
    sanitize_def_name([pascal_case_atom(TypeName), integer_to_list(Arity)]);
type_ref_to_def_name({record, RecordName}) ->
    sanitize_def_name(pascal_case_atom(RecordName)).

-spec pascal_case_atom(atom()) -> [unicode:chardata()].
pascal_case_atom(Atom) ->
    Words = string:split(atom_to_list(Atom), "_", all),
    lists:map(fun capitalize_word/1, Words).

capitalize_word([]) ->
    [];
capitalize_word([First | Rest]) ->
    [string:uppercase([First]) | Rest].

-spec sanitize_def_name(unicode:chardata()) -> binary().
sanitize_def_name(Chardata) ->
    Utf8 =
        case unicode:characters_to_binary(Chardata) of
            Bin when is_binary(Bin) -> Bin
        end,
    Sanitized = <<<<(sanitize_byte(B))/binary>> || <<B>> <= Utf8>>,
    case Sanitized of
        <<>> -> <<"Def">>;
        _ -> Sanitized
    end.

-spec sanitize_byte(byte()) -> binary().
sanitize_byte(B) when
    (B >= $A andalso B =< $Z) orelse
        (B >= $a andalso B =< $z) orelse
        (B >= $0 andalso B =< $9) orelse
        B =:= $. orelse
        B =:= $_ orelse
        B =:= $-
->
    <<B>>;
sanitize_byte(B) ->
    Hi = hex_digit(B bsr 4),
    Lo = hex_digit(B band 16#0F),
    <<"_x", Hi, Lo>>.

-spec hex_digit(0..15) -> byte().
hex_digit(N) when N < 10 -> $0 + N;
hex_digit(N) -> $A + (N - 10).

-spec allocate_def_name(def_key(), name_source(), schema_state()) -> {binary(), schema_state()}.
allocate_def_name(DefKey, NameSource, State) ->
    Name =
        case State#schema_state.component_names of
            #{DefKey := ComponentName} ->
                ComponentName;
            #{} ->
                BaseName = NameSource(),
                pick_unique_name(BaseName, State#schema_state.used_names)
        end,
    State1 = State#schema_state{
        ref_names = (State#schema_state.ref_names)#{DefKey => Name},
        used_names = (State#schema_state.used_names)#{Name => true}
    },
    {Name, State1}.

-spec pick_unique_name(binary(), #{binary() => true}) -> binary().
pick_unique_name(BaseName, UsedNames) ->
    case maps:is_key(BaseName, UsedNames) of
        false -> BaseName;
        true -> pick_unique_name(BaseName, UsedNames, 2)
    end.

-spec pick_unique_name(binary(), #{binary() => true}, pos_integer()) -> binary().
pick_unique_name(BaseName, UsedNames, N) ->
    Candidate = <<BaseName/binary, "_", (integer_to_binary(N))/binary>>,
    case maps:is_key(Candidate, UsedNames) of
        false -> Candidate;
        true -> pick_unique_name(BaseName, UsedNames, N + 1)
    end.

-spec min_depth(pos_integer() | infinity, pos_integer() | infinity) -> pos_integer() | infinity.
min_depth(infinity, B) -> B;
min_depth(A, infinity) -> A;
min_depth(A, B) -> min(A, B).

-spec propagate_min_back(pos_integer() | infinity, pos_integer()) -> pos_integer() | infinity.
propagate_min_back(ChildMinBack, MyDepth) when is_integer(ChildMinBack), ChildMinBack < MyDepth ->
    ChildMinBack;
propagate_min_back(_ChildMinBack, _MyDepth) ->
    infinity.

-spec is_bare_ref(json_schema_object()) -> boolean().
is_bare_ref(#{'$ref' := _} = M) when map_size(M) =:= 1 -> true;
is_bare_ref(_) -> false.

-spec expand_maybe_codec_ref(
    spectra:type_info(),
    module(),
    spectra:sp_type_reference(),
    spectra:sp_type(),
    ref_key(),
    name_source(),
    spectra:sp_config(),
    schema_state(),
    fun((schema_state()) -> {schema_result() | {component, json_schema_object()}, schema_state()})
) ->
    {schema_result(), schema_state()}.
expand_maybe_codec_ref(
    TypeInfo, Module, TypeRef, TargetType, RefKey, NameSource, Config, State, ExpandFun
) ->
    DefKey = {RefKey, config_key(Config)},
    case check_ref_cache_or_cycle(DefKey, TargetType, State) of
        {hit, Result, State1} ->
            {Result, State1};
        miss ->
            {TagResult, MyDepth, ChildMinBack, EnteredFromContainer, State1} = with_active_frame(
                DefKey,
                NameSource,
                State,
                fun(St) ->
                    case
                        try_codec_schema_with_state(
                            TypeInfo, Module, TypeRef, TargetType, Config, St
                        )
                    of
                        {ok, CodecSchema, StCodec} ->
                            {{codec, CodecSchema}, StCodec};
                        {continue, StContinue} ->
                            ExpandFun(StContinue)
                    end
                end
            ),
            finalize_ref(
                TagResult, DefKey, NameSource, MyDepth, ChildMinBack, EnteredFromContainer, State1
            )
    end.

-spec expand_ref(
    ref_key(),
    name_source(),
    spectra:sp_type(),
    spectra:sp_config(),
    schema_state(),
    fun((schema_state()) -> {schema_result(), schema_state()})
) ->
    {schema_result(), schema_state()}.
expand_ref(RefKey, NameSource, TargetType, Config, State, ExpandFun) ->
    DefKey = {RefKey, config_key(Config)},
    case check_ref_cache_or_cycle(DefKey, TargetType, State) of
        {hit, Result, State1} ->
            {Result, State1};
        miss ->
            {Result, MyDepth, ChildMinBack, EnteredFromContainer, State1} = with_active_frame(
                DefKey, NameSource, State, ExpandFun
            ),
            finalize_ref(
                Result, DefKey, NameSource, MyDepth, ChildMinBack, EnteredFromContainer, State1
            )
    end.

-spec check_ref_cache_or_cycle(
    def_key(), spectra:sp_type(), schema_state()
) ->
    {hit, schema_result(), schema_state()} | miss.
check_ref_cache_or_cycle(DefKey, TargetType, State) ->
    RefPrefix = State#schema_state.ref_prefix,
    case {State#schema_state.ref_names, State#schema_state.active} of
        {#{DefKey := DefName}, #{DefKey := {AncestorDepth, AncestorContainerDepth, _}}} ->
            case State#schema_state.container_depth =:= AncestorContainerDepth of
                true ->
                    {hit, unguarded_cycle, State};
                false ->
                    State1 = State#schema_state{
                        min_back_depth = min_depth(State#schema_state.min_back_depth, AncestorDepth)
                    },
                    {hit, #{'$ref' => <<RefPrefix/binary, DefName/binary>>}, State1}
            end;
        {#{DefKey := DefName}, _} ->
            {hit, #{'$ref' => <<RefPrefix/binary, DefName/binary>>}, State};
        {_, #{DefKey := {AncestorDepth, AncestorContainerDepth, ActiveNameSource}}} ->
            case State#schema_state.container_depth =:= AncestorContainerDepth of
                true ->
                    {hit, unguarded_cycle, State};
                false ->
                    {DefName, State1} = allocate_def_name(DefKey, ActiveNameSource, State),
                    State2 = State1#schema_state{
                        min_back_depth = min_depth(
                            State1#schema_state.min_back_depth, AncestorDepth
                        )
                    },
                    {hit, #{'$ref' => <<RefPrefix/binary, DefName/binary>>}, State2}
            end;
        _ ->
            case is_growing_args_def_key(DefKey, State#schema_state.active) of
                true -> erlang:error({type_not_supported, TargetType});
                false -> miss
            end
    end.

-spec finalize_ref(
    schema_result() | {codec | component, json_schema_object()},
    def_key(),
    name_source(),
    pos_integer(),
    pos_integer() | infinity,
    boolean(),
    schema_state()
) ->
    {schema_result(), schema_state()}.
finalize_ref({codec, CodecSchema}, DefKey, _NameSource, _MyDepth, _ChildMinBack, _Entered, State) ->
    case State#schema_state.ref_names of
        #{DefKey := DefName} -> store_def_ref(DefName, CodecSchema, State);
        #{} -> {CodecSchema, State}
    end;
finalize_ref({component, Ref}, _DefKey, _NameSource, _MyDepth, _ChildMinBack, _Entered, State) ->
    {Ref, State};
finalize_ref(unguarded_cycle, _DefKey, _NameSource, _MyDepth, _ChildMinBack, _Entered, State) ->
    {unguarded_cycle, State};
finalize_ref(Schema, DefKey, NameSource, MyDepth, ChildMinBack, EnteredFromContainer, State) ->
    case State#schema_state.ref_names of
        #{DefKey := DefName} ->
            store_def_ref(DefName, Schema, State);
        #{} when
            is_integer(ChildMinBack),
            ChildMinBack < MyDepth,
            EnteredFromContainer
        ->
            case is_bare_ref(Schema) of
                true ->
                    {Schema, State};
                false ->
                    {DefName, State1} = allocate_def_name(DefKey, NameSource, State),
                    store_def_ref(DefName, Schema, State1)
            end;
        #{} ->
            {Schema, State}
    end.

-spec try_codec_schema_with_state(
    spectra:type_info(),
    module(),
    spectra:sp_type_reference(),
    spectra:sp_type(),
    spectra:sp_config(),
    schema_state()
) ->
    {ok, json_schema_object(), schema_state()} | {continue, schema_state()}.
try_codec_schema_with_state(TypeInfo, Module, TypeRef, TargetType, Config, State) ->
    CodecState = State#schema_state{
        container_depth = State#schema_state.container_depth + 1,
        inside_container = true,
        in_codec = true
    },
    Prev = put(?SCHEMA_STATE_KEY, CodecState),
    try
        spectra_codec:try_codec_schema(json_schema, TypeInfo, Module, TypeRef, TargetType, Config)
    of
        continue ->
            {continue, State};
        RawSchema ->
            State1 =
                case get(?SCHEMA_STATE_KEY) of
                    #schema_state{} = Updated -> Updated;
                    undefined -> CodecState
                end,
            StateRestored = State1#schema_state{
                container_depth = State#schema_state.container_depth,
                inside_container = State#schema_state.inside_container,
                in_codec = State#schema_state.in_codec
            },
            {HoistedSchema, State2} = hoist_external_defs(RawSchema, StateRestored),
            {ok, HoistedSchema, State2}
    after
        case Prev of
            undefined -> erase(?SCHEMA_STATE_KEY);
            _ -> put(?SCHEMA_STATE_KEY, Prev)
        end
    end.

-spec hoist_external_defs(dynamic(), schema_state()) ->
    {dynamic(), schema_state()}.
hoist_external_defs(Schema, State) when is_map(Schema) ->
    {ExtDefsAtom, Schema1} = take_defs_key('$defs', Schema),
    {ExtDefsBin, Schema2} = take_defs_key(<<"$defs">>, Schema1),
    ExtDefs = maps:merge(ExtDefsAtom, ExtDefsBin),
    case map_size(ExtDefs) =:= 0 of
        true ->
            hoist_schema_children(Schema2, State);
        false ->
            RefPrefix = State#schema_state.ref_prefix,
            {Entries, RewriteMap, UsedNames} = lists:foldl(
                fun({ExtKey, ExtDef}, {AccEntries, AccRewrite, AccUsed}) ->
                    ExtNameBin = def_key_to_binary(ExtKey),
                    NewName = pick_unique_name(sanitize_def_name(ExtNameBin), AccUsed),
                    OldRef = <<"#/$defs/", ExtNameBin/binary>>,
                    NewRef = <<RefPrefix/binary, NewName/binary>>,
                    {
                        [{NewName, ExtDef} | AccEntries],
                        AccRewrite#{OldRef => NewRef},
                        AccUsed#{NewName => true}
                    }
                end,
                {[], #{}, State#schema_state.used_names},
                lists:sort(maps:to_list(ExtDefs))
            ),
            State1 = State#schema_state{used_names = UsedNames},
            RewrittenSchema = rewrite_schema_refs(Schema2, RewriteMap),
            {FinalSchema, State2} = hoist_schema_children(RewrittenSchema, State1),
            State3 = lists:foldl(
                fun({NewName, ExtDef}, St) ->
                    RewrittenDef = rewrite_schema_refs(ExtDef, RewriteMap),
                    {FinalDef, St1} = hoist_external_defs(RewrittenDef, St),
                    St1#schema_state{defs = (St1#schema_state.defs)#{NewName => FinalDef}}
                end,
                State2,
                lists:reverse(Entries)
            ),
            {FinalSchema, State3}
    end;
hoist_external_defs(Schema, State) ->
    {Schema, State}.

-spec take_defs_key('$defs' | binary(), map()) -> {map(), map()}.
take_defs_key(Key, Map) ->
    case maps:take(Key, Map) of
        {Defs, Rest} when is_map(Defs) -> {Defs, Rest};
        error -> {#{}, Map}
    end.

-spec def_key_to_binary(atom() | binary()) -> binary().
def_key_to_binary(Key) when is_binary(Key) -> Key;
def_key_to_binary(Key) when is_atom(Key) -> atom_to_binary(Key, utf8).

-spec rewrite_schema_refs(dynamic(), #{binary() => binary()}) -> dynamic().
rewrite_schema_refs(Map, RewriteMap) when is_map(Map) ->
    maps:map(
        fun
            (Key, Ref) when (Key =:= '$ref' orelse Key =:= <<"$ref">>), is_binary(Ref) ->
                maps:get(Ref, RewriteMap, Ref);
            (discriminator, #{mapping := Mapping} = Discriminator) ->
                Discriminator#{
                    mapping := maps:map(
                        fun(_Tag, Ref) -> maps:get(Ref, RewriteMap, Ref) end, Mapping
                    )
                };
            (Key, Value) when
                Key =:= enum;
                Key =:= <<"enum">>;
                Key =:= examples;
                Key =:= <<"examples">>;
                Key =:= const;
                Key =:= <<"const">>
            ->
                Value;
            (_Key, Value) ->
                rewrite_schema_refs(Value, RewriteMap)
        end,
        Map
    );
rewrite_schema_refs(List, RewriteMap) when is_list(List) ->
    [rewrite_schema_refs(Elem, RewriteMap) || Elem <- List];
rewrite_schema_refs(Other, _RewriteMap) ->
    Other.

-spec hoist_schema_children(map(), schema_state()) -> {map(), schema_state()}.
hoist_schema_children(Map, State) ->
    {Entries, State1} = lists:foldl(
        fun({Key, Val}, {Acc, St}) ->
            case Key of
                K when
                    K =:= enum;
                    K =:= <<"enum">>;
                    K =:= examples;
                    K =:= <<"examples">>;
                    K =:= const;
                    K =:= <<"const">>
                ->
                    {[{Key, Val} | Acc], St};
                K when (K =:= properties orelse K =:= <<"properties">>), is_map(Val) ->
                    {NewProps, St1} = hoist_map_values(Val, St),
                    {[{Key, NewProps} | Acc], St1};
                _ when is_map(Val) ->
                    {NewVal, St1} = hoist_external_defs(Val, St),
                    {[{Key, NewVal} | Acc], St1};
                _ when is_list(Val) ->
                    {NewVal, St1} = lists:mapfoldl(fun hoist_external_defs/2, St, Val),
                    {[{Key, NewVal} | Acc], St1};
                _ ->
                    {[{Key, Val} | Acc], St}
            end
        end,
        {[], State},
        lists:sort(maps:to_list(Map))
    ),
    {maps:from_list(Entries), State1}.

-spec hoist_map_values(map(), schema_state()) -> {map(), schema_state()}.
hoist_map_values(Map, State) ->
    {Entries, State1} = lists:foldl(
        fun({Key, Val}, {Acc, St}) ->
            {NewVal, St1} = hoist_external_defs(Val, St),
            {[{Key, NewVal} | Acc], St1}
        end,
        {[], State},
        lists:sort(maps:to_list(Map))
    ),
    {maps:from_list(Entries), State1}.

-spec is_growing_args_def_key(def_key(), #{def_key() => active_entry()}) -> boolean().
is_growing_args_def_key({{Module, {type, _, _} = TypeRef, [_ | _] = Args, _Meta}, _}, Active) ->
    PrevArgsList = [
        PrevArgs
     || {{M, {type, _, _} = TR, PrevArgs, _}, _} <- maps:keys(Active),
        M =:= Module,
        TR =:= TypeRef
    ],
    has_growing_args(Args, PrevArgsList);
is_growing_args_def_key(_DefKey, _Active) ->
    false.

-spec is_growing_args_visited(
    module(), spectra:sp_type_reference(), [spectra:sp_type()], visited_set()
) -> boolean().
is_growing_args_visited(Module, {type, _, _} = TypeRef, [_ | _] = Args, Visited) ->
    PrevArgsList = [
        PrevArgs
     || {M, TR, PrevArgs} <- maps:keys(Visited),
        M =:= Module,
        TR =:= TypeRef
    ],
    has_growing_args(Args, PrevArgsList);
is_growing_args_visited(_Module, _TypeRef, _Args, _Visited) ->
    false.

-spec has_growing_args([spectra:sp_type()], [[spectra:sp_type()]]) -> boolean().
has_growing_args(Args, PrevArgsList) ->
    CurSize = args_size(Args),
    Sizes = lists:usort([args_size(PrevArgs) || PrevArgs <- PrevArgsList]),
    length([S || S <- Sizes, S < CurSize]) >= 2.

-spec args_size([spectra:sp_type()]) -> non_neg_integer().
args_size(Args) ->
    lists:sum([type_size(A) || A <- Args]).

-spec type_size(spectra:sp_type()) -> pos_integer().
type_size(#sp_simple_type{}) ->
    1;
type_size(#sp_literal{}) ->
    1;
type_size(#sp_var{}) ->
    1;
type_size(#sp_range{}) ->
    1;
type_size(#sp_list{type = T}) ->
    1 + type_size(T);
type_size(#sp_nonempty_list{type = T}) ->
    1 + type_size(T);
type_size(#sp_maybe_improper_list{elements = E, tail = T}) ->
    1 + type_size(E) + type_size(T);
type_size(#sp_nonempty_improper_list{elements = E, tail = T}) ->
    1 + type_size(E) + type_size(T);
type_size(#sp_tuple{fields = any}) ->
    1;
type_size(#sp_tuple{fields = Fields}) when is_list(Fields) ->
    1 + args_size(Fields);
type_size(#sp_union{types = Types}) ->
    1 + args_size(Types);
type_size(#sp_map{fields = Fields}) ->
    1 + lists:sum([map_field_size(F) || F <- Fields]);
type_size(#sp_rec{fields = Fields}) ->
    1 + lists:sum([type_size(T) || #sp_rec_field{type = T} <- Fields]);
type_size(#sp_rec_ref{field_types = FieldTypes}) ->
    1 + lists:sum([type_size(T) || {_, T} <- FieldTypes]);
type_size(#sp_user_type_ref{variables = Args}) ->
    1 + args_size(Args);
type_size(#sp_remote_type{mfargs = {_, _, Args}}) ->
    1 + args_size(Args);
type_size(#sp_type_with_variables{type = T}) ->
    1 + type_size(T);
type_size(#sp_function{args = any, return = R}) ->
    1 + type_size(R);
type_size(#sp_function{args = Args, return = R}) when is_list(Args) ->
    1 + args_size(Args) + type_size(R).

-spec map_field_size(spectra:map_field()) -> pos_integer().
map_field_size(#literal_map_field{val_type = ValType}) ->
    1 + type_size(ValType);
map_field_size(#typed_map_field{key_type = KeyType, val_type = ValType}) ->
    1 + type_size(KeyType) + type_size(ValType).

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
    spectra:type_info(), spectra:sp_type(), spectra:sp_config(), schema_state()
) ->
    {schema_result(), schema_state()}.
to_schema_for_sp_type(TypeInfo, Type, Config, State) ->
    case do_to_schema(TypeInfo, Type, Config, State) of
        {unguarded_cycle, State1} ->
            {unguarded_cycle, State1};
        {Schema, #schema_state{discovered = undefined} = State1} ->
            {merge_type_doc_into_schema(TypeInfo, Type, Schema, Config), State1};
        {Schema, State1} ->
            {Schema, State1}
    end.

-spec do_to_schema(
    TypeInfo :: spectra:type_info(),
    Type :: spectra:sp_type(),
    Config :: spectra:sp_config(),
    State :: schema_state()
) ->
    {schema_result(), schema_state()}.
do_to_schema(
    TypeInfo,
    #sp_user_type_ref{type_name = N, variables = Args, arity = Arity, meta = Meta} = UserTypeRef,
    Config,
    State
) ->
    TypeRef = {type, N, Arity},
    Module = spectra_type_info:get_module(TypeInfo),
    RefKey = {Module, TypeRef, Args, structural_meta(Meta)},
    expand_maybe_codec_ref(
        TypeInfo,
        Module,
        TypeRef,
        UserTypeRef,
        RefKey,
        name_source(TypeInfo, Module, TypeRef, Config),
        Config,
        State,
        fun(St) ->
            expand_type_ref(TypeInfo, UserTypeRef, {Module, TypeRef}, RefKey, Config, St)
        end
    );
do_to_schema(
    TypeInfo,
    #sp_remote_type{mfargs = {Mod, TypeName, Args}, arity = Arity, meta = Meta} = RemoteRef,
    Config,
    State
) ->
    TypeRef = {type, TypeName, Arity},
    RefKey = {Mod, TypeRef, Args, structural_meta(Meta)},
    expand_maybe_codec_ref(
        TypeInfo,
        Mod,
        TypeRef,
        RemoteRef,
        RefKey,
        name_source(TypeInfo, Mod, TypeRef, Config),
        Config,
        State,
        fun(St) ->
            expand_type_ref(TypeInfo, RemoteRef, {Mod, TypeRef}, RefKey, Config, St)
        end
    );
do_to_schema(
    TypeInfo,
    #sp_rec_ref{record_name = N, field_types = FieldTypes, meta = Meta} = RecordRef,
    Config,
    State
) ->
    TypeRef = {record, N},
    Module = spectra_type_info:get_module(TypeInfo),
    RefKey = {Module, TypeRef, FieldTypes, structural_meta(Meta)},
    expand_maybe_codec_ref(
        TypeInfo,
        Module,
        TypeRef,
        RecordRef,
        RefKey,
        name_source(TypeInfo, Module, TypeRef, Config),
        Config,
        State,
        fun(St) ->
            record_ref_to_schema(TypeInfo, RecordRef, Config, St)
        end
    );
%% Simple types
do_to_schema(_TypeInfo, #sp_simple_type{type = integer}, _Config, State) ->
    {#{type => <<"integer">>}, State};
do_to_schema(_TypeInfo, #sp_simple_type{type = string} = Type, _Config, State) ->
    {apply_string_constraints(#{type => <<"string">>}, Type), State};
do_to_schema(_TypeInfo, #sp_simple_type{type = iodata}, _Config, State) ->
    {#{type => <<"string">>}, State};
do_to_schema(_TypeInfo, #sp_simple_type{type = iolist}, _Config, State) ->
    {#{type => <<"string">>}, State};
do_to_schema(_TypeInfo, #sp_simple_type{type = boolean}, _Config, State) ->
    {#{type => <<"boolean">>}, State};
do_to_schema(_TypeInfo, #sp_simple_type{type = number}, _Config, State) ->
    {#{type => <<"number">>}, State};
do_to_schema(_TypeInfo, #sp_simple_type{type = float}, _Config, State) ->
    {#{type => <<"number">>, format => <<"float">>}, State};
do_to_schema(_TypeInfo, #sp_simple_type{type = atom}, _Config, State) ->
    {#{type => <<"string">>}, State};
do_to_schema(_TypeInfo, #sp_simple_type{type = binary} = Type, _Config, State) ->
    {apply_string_constraints(#{type => <<"string">>}, Type), State};
do_to_schema(_TypeInfo, #sp_simple_type{type = nonempty_binary} = Type, _Config, State) ->
    {apply_string_constraints(#{type => <<"string">>, minLength => 1}, Type), State};
do_to_schema(_TypeInfo, #sp_simple_type{type = nonempty_string} = Type, _Config, State) ->
    {apply_string_constraints(#{type => <<"string">>, minLength => 1}, Type), State};
do_to_schema(_TypeInfo, #sp_simple_type{type = pos_integer}, _Config, State) ->
    {#{type => <<"integer">>, minimum => 1}, State};
do_to_schema(_TypeInfo, #sp_simple_type{type = non_neg_integer}, _Config, State) ->
    {#{type => <<"integer">>, minimum => 0}, State};
do_to_schema(_TypeInfo, #sp_simple_type{type = neg_integer}, _Config, State) ->
    {#{type => <<"integer">>, maximum => -1}, State};
do_to_schema(_TypeInfo, #sp_simple_type{type = term}, _Config, State) ->
    % any type
    {#{}, State};
do_to_schema(_TypeInfo, #sp_simple_type{type = map}, _Config, State) ->
    % generic map type - allows any keys and values
    {#{type => <<"object">>}, State};
%% Range types
do_to_schema(
    _TypeInfo,
    #sp_range{
        type = integer,
        lower_bound = Min,
        upper_bound = Max
    },
    _Config,
    State
) ->
    {
        #{
            type => <<"integer">>,
            minimum => Min,
            maximum => Max
        },
        State
    };
%% Literal types
do_to_schema(_TypeInfo, #sp_literal{value = Value}, _Config, State) when
    Value =:= undefined orelse Value =:= nil
->
    {#{type => <<"null">>}, State};
do_to_schema(_TypeInfo, #sp_literal{value = Value}, _Config, State) when
    is_boolean(Value) orelse is_integer(Value)
->
    {#{enum => [Value]}, State};
do_to_schema(_TypeInfo, #sp_literal{value = Value, binary_value = BinaryValue}, _Config, State) when
    is_atom(Value)
->
    {#{enum => [BinaryValue]}, State};
do_to_schema(_TypeInfo, #sp_literal{value = []}, _Config, State) ->
    {#{enum => [[]]}, State};
do_to_schema(_TypeInfo, #sp_literal{} = Type, _Config, _State) ->
    erlang:error({type_not_supported, Type});
%% List types
do_to_schema(TypeInfo, #sp_list{type = ItemType}, Config, State) ->
    {ItemSchema, State1} = list_item_schema(TypeInfo, ItemType, Config, State),
    {#{type => <<"array">>, items => ItemSchema}, State1};
do_to_schema(TypeInfo, #sp_nonempty_list{type = ItemType}, Config, State) ->
    {ItemSchema, State1} = list_item_schema(TypeInfo, ItemType, Config, State),
    {
        #{
            type => <<"array">>,
            items => ItemSchema,
            minItems => 1
        },
        State1
    };
%% Union types
do_to_schema(TypeInfo, #sp_union{meta = #{discriminator := _}} = Union, Config, State) ->
    in_union(State, fun(St) -> discriminated_union_schema(TypeInfo, Union, Config, St) end);
do_to_schema(TypeInfo, #sp_union{types = Types}, Config, State) ->
    in_union(State, fun(State1) ->
        case lists:partition(fun(T) -> is_missing_type(TypeInfo, T, Config) end, Types) of
            {[], NonMissingTypes} ->
                union_schema(TypeInfo, NonMissingTypes, Config, State1);
            {[_ | _], []} ->
                {#{type => <<"null">>}, State1};
            {[_ | _], [SingleType]} ->
                case to_schema_for_sp_type(TypeInfo, SingleType, Config, State1) of
                    {unguarded_cycle, St} -> {unguarded_cycle, St};
                    {Schema, St} -> {missing_value_schema(Schema, Config, St), St}
                end;
            {[_ | _], OtherTypes} ->
                case union_schema(TypeInfo, OtherTypes, Config, State1) of
                    {unguarded_cycle, St} -> {unguarded_cycle, St};
                    {Schema, St} -> {missing_value_schema(Schema, Config, St), St}
                end
        end
    end);
%% Map types
do_to_schema(TypeInfo, #sp_map{meta = Meta} = Map, Config, State) ->
    ok = spectra_abstract_code:assert_unique_field_names(Meta),
    map_fields_to_schema(TypeInfo, spectra_util:drop_struct_field(Map), Config, State);
%% Record types
do_to_schema(TypeInfo, #sp_rec{} = RecordInfo, Config, State) ->
    record_to_schema_internal(TypeInfo, RecordInfo, Config, State);
%% Unsupported types
do_to_schema(_TypeInfo, #sp_simple_type{type = NotSupported} = Type, _Config, _State) when
    NotSupported =:= pid orelse
        NotSupported =:= port orelse
        NotSupported =:= reference orelse
        NotSupported =:= bitstring orelse
        NotSupported =:= nonempty_bitstring orelse
        NotSupported =:= none
->
    erlang:error({type_not_supported, Type});
do_to_schema(_TypeInfo, #sp_tuple{} = Type, _Config, _State) ->
    erlang:error({type_not_supported, Type});
do_to_schema(_TypeInfo, #sp_function{} = Type, _Config, _State) ->
    erlang:error({type_not_supported, Type});
do_to_schema(_TypeInfo, #sp_maybe_improper_list{} = Type, _Config, _State) ->
    erlang:error({type_not_supported, Type});
do_to_schema(_TypeInfo, #sp_nonempty_improper_list{} = Type, _Config, _State) ->
    erlang:error({type_not_supported, Type}).

%% Helper functions

-spec in_union(schema_state(), fun((schema_state()) -> {schema_result(), schema_state()})) ->
    {schema_result(), schema_state()}.
in_union(State, Fun) ->
    {Result, State1} = Fun(State#schema_state{inside_container = true, in_union = true}),
    {Result, State1#schema_state{
        inside_container = State#schema_state.inside_container,
        in_union = State#schema_state.in_union
    }}.

-spec resolve_type_ref(
    spectra:type_info(), #sp_user_type_ref{} | #sp_remote_type{}, spectra:sp_config()
) -> {spectra:type_info(), Target :: spectra:sp_type(), Resolved :: spectra:sp_type()}.
resolve_type_ref(
    TypeInfo,
    #sp_user_type_ref{type_name = Name, variables = Args, arity = Arity, meta = Meta} = Ref,
    _Config
) ->
    resolve_type_ref(TypeInfo, Ref, Name, Arity, Args, Meta);
resolve_type_ref(
    _TypeInfo,
    #sp_remote_type{mfargs = {Mod, Name, Args}, arity = Arity, meta = Meta} = Ref,
    Config
) ->
    resolve_type_ref(spectra_module_types:get(Mod, Config), Ref, Name, Arity, Args, Meta).

-spec resolve_type_ref(
    spectra:type_info(),
    #sp_user_type_ref{} | #sp_remote_type{},
    atom(),
    arity(),
    [spectra:sp_type()],
    spectra:sp_type_meta()
) -> {spectra:type_info(), Target :: spectra:sp_type(), Resolved :: spectra:sp_type()}.
resolve_type_ref(TargetTypeInfo, Ref, Name, Arity, Args, Meta) ->
    Target = spectra_type_info:get_type(TargetTypeInfo, Name, Arity),
    Resolved = spectra_abstract_code:apply_ref_args(
        TargetTypeInfo, Ref, Target, Args, Meta
    ),
    {TargetTypeInfo, Target, Resolved}.

-spec expand_type_ref(
    spectra:type_info(),
    #sp_user_type_ref{} | #sp_remote_type{},
    {module(), spectra:sp_type_reference()},
    ref_key(),
    spectra:sp_config(),
    schema_state()
) -> {schema_result() | {component, json_schema_object()}, schema_state()}.
expand_type_ref(TypeInfo, Ref, {Module, TypeRef}, RefKey, Config, State) ->
    {TargetTypeInfo, Target, Resolved} = resolve_type_ref(TypeInfo, Ref, Config),
    CompRef = {ref, Module, TypeRef},
    IsNested = State#schema_state.container_depth > 0 orelse State#schema_state.in_union,
    case Target of
        #sp_union{meta = #{discriminator := _}} when
            IsNested, RefKey =:= {Module, TypeRef, [], #{}}
        ->
            case component_refs_to_schemas([CompRef], Config, State) of
                {[#{'$ref' := <<_/binary>>} = Schema], State1} ->
                    State2 = mark_nullable_union(
                        TargetTypeInfo,
                        Target,
                        component_name(CompRef, Config, State),
                        Config,
                        State1
                    ),
                    {{component, Schema}, State2};
                error ->
                    to_schema_for_sp_type(TargetTypeInfo, Resolved, Config, State)
            end;
        _ ->
            to_schema_for_sp_type(TargetTypeInfo, Resolved, Config, State)
    end.

-spec record_ref_to_schema(
    spectra:type_info(), #sp_rec_ref{}, spectra:sp_config(), schema_state()
) -> {json_schema_object(), schema_state()}.
record_ref_to_schema(
    TypeInfo, #sp_rec_ref{record_name = N, field_types = FieldTypes, meta = Meta}, Config, State
) ->
    RecordType0 = spectra_type_info:get_record(TypeInfo, N),
    #sp_rec{fields = Fields} =
        RecordType1 = spectra_abstract_code:apply_ref_meta(RecordType0, Meta),
    RecordType = RecordType1#sp_rec{
        fields = spectra_util:record_replace_vars(Fields, FieldTypes)
    },
    {Schema, State1} = record_to_schema_internal(TypeInfo, RecordType, Config, State),
    case State1#schema_state.discovered of
        undefined ->
            {
                merge_base_record_doc_into_schema(TypeInfo, RecordType, FieldTypes, Schema, Config),
                State1
            };
        _ ->
            {Schema, State1}
    end.

%% The name of a component that the OpenAPI output has. A parameter or header
%% has no components for its unions, and neither has a standalone JSON Schema.
-spec component_name(component_ref(), spectra:sp_config(), schema_state()) -> binary() | undefined.
component_name(_CompRef, #sp_config{missing_value_as_null = false}, _State) ->
    undefined;
component_name(CompRef, Config, #schema_state{discovered = undefined, component_names = Names}) ->
    maps:get(component_def_key(CompRef, Config), Names, undefined);
component_name(CompRef, Config, _State) ->
    component_ref_name(CompRef, Config).

-spec component_refs_to_schemas([component_ref()], spectra:sp_config(), schema_state()) ->
    {[json_schema_object()], schema_state()} | error.
component_refs_to_schemas(CompRefs, Config, #schema_state{ref_prefix = RefPrefix} = State) ->
    Names = [component_name(CompRef, Config, State) || CompRef <- CompRefs],
    case lists:member(undefined, Names) of
        true ->
            error;
        false ->
            Refs = [#{'$ref' => <<RefPrefix/binary, Name/binary>>} || <<Name/binary>> <- Names],
            State1 =
                case State#schema_state.discovered of
                    undefined -> State;
                    Found -> State#schema_state{discovered = CompRefs ++ Found}
                end,
            {Refs, State1}
    end.

-spec mark_nullable_union(
    spectra:type_info(),
    spectra:sp_type(),
    binary() | undefined,
    spectra:sp_config(),
    schema_state()
) -> schema_state().
mark_nullable_union(
    TypeInfo, #sp_union{meta = #{discriminator := _}} = Union, <<Name/binary>>, Config, State
) ->
    case
        missing_value_allows_null(Config) andalso
            spectra_discriminator:resolve_openapi(TypeInfo, Union, Config)
    of
        {ok, #{missing_types := [_ | _]}} ->
            Ref = <<(State#schema_state.ref_prefix)/binary, Name/binary>>,
            State#schema_state{nullable_refs = (State#schema_state.nullable_refs)#{Ref => true}};
        _ ->
            State
    end;
mark_nullable_union(_TypeInfo, _Type, _Name, _Config, State) ->
    State.

-spec discriminated_union_schema(
    spectra:type_info(), #sp_union{}, spectra:sp_config(), schema_state()
) -> {json_schema_object(), schema_state()}.
discriminated_union_schema(TypeInfo, Union, #sp_config{missing_value_as_null = false} = Config, St) ->
    inline_discriminated_union(TypeInfo, Union, Config, St);
discriminated_union_schema(
    TypeInfo, Union, Config, #schema_state{discovered = undefined, component_names = Names} = St
) when map_size(Names) =:= 0 ->
    inline_discriminated_union(TypeInfo, Union, Config, St);
discriminated_union_schema(TypeInfo, Union, Config, State) ->
    case spectra_discriminator:resolve_openapi(TypeInfo, Union, Config) of
        {ok, Info} ->
            component_discriminated_union(TypeInfo, Union, Info, Config, State);
        {error, _} when State#schema_state.in_codec ->
            %% A codec asks for a JSON Schema, where members do not need a name
            inline_discriminated_union(TypeInfo, Union, Config, State);
        {error, Reason} ->
            erlang:error({invalid_discriminator, Reason})
    end.

-spec component_discriminated_union(
    spectra:type_info(),
    #sp_union{},
    spectra_discriminator:openapi_info(),
    spectra:sp_config(),
    schema_state()
) -> {json_schema_object(), schema_state()}.
component_discriminated_union(TypeInfo, Union, Info, Config, State) ->
    #{property := Property, missing_types := MissingTypes, members := Members} = Info,
    CompRefs =
        case Info of
            #{mode := field} -> [{ref, Mod, Ref} || {_Tag, Mod, Ref} <- Members];
            #{mode := injected} -> tagged_component_refs(TypeInfo, Union, Property, Members, Config)
        end,
    case component_refs_to_schemas(CompRefs, Config, State) of
        error ->
            inline_discriminated_union(TypeInfo, Union, Config, State);
        {Refs, State1} ->
            Mapping =
                #{
                    Tag => Ref
                 || {{Tag, _, _}, #{'$ref' := Ref}} <- lists:zip(Members, Refs)
                },
            Schema = #{
                oneOf => Refs, discriminator => #{propertyName => Property, mapping => Mapping}
            },
            {union_with_missing(Schema, MissingTypes, Config, State1), State1}
    end.

-spec inline_discriminated_union(
    spectra:type_info(), #sp_union{}, spectra:sp_config(), schema_state()
) -> {json_schema_object(), schema_state()}.
inline_discriminated_union(TypeInfo, Union, Config, State) ->
    Info =
        case spectra_discriminator:resolve(TypeInfo, Union, Config) of
            {ok, RuntimeInfo} -> RuntimeInfo;
            {error, Reason} -> erlang:error({invalid_discriminator, Reason})
        end,
    #{missing_types := MissingTypes} = Info,
    {Schemas, State1} =
        case Info of
            #{mode := field, non_missing_members := Members} ->
                lists:mapfoldl(
                    fun(Member, St) ->
                        {Schema, St1} = to_schema_for_sp_type(TypeInfo, Member, Config, St),
                        {unwrap_schema(Schema, Member), St1}
                    end,
                    State,
                    Members
                );
            #{mode := injected, property := Property, tagged_members := Members} ->
                UnionName = union_component_name(TypeInfo, Union, Property),
                lists:mapfoldl(
                    fun({Tag, Member}, St) ->
                        inline_tagged_member(
                            TypeInfo, Member, UnionName, Property, Tag, Config, St
                        )
                    end,
                    State,
                    Members
                )
        end,
    {union_with_missing(#{oneOf => Schemas}, MissingTypes, Config, State1), State1}.

-spec union_with_missing(
    json_schema_object(), [spectra:sp_type()], spectra:sp_config(), schema_state()
) -> json_schema_object().
union_with_missing(Schema, [], _Config, _State) -> Schema;
union_with_missing(Schema, [_ | _], Config, State) -> missing_value_schema(Schema, Config, State).

-spec tagged_component_refs(
    spectra:type_info(),
    #sp_union{},
    binary(),
    [spectra_discriminator:openapi_member()],
    spectra:sp_config()
) -> [component_ref()].
tagged_component_refs(TypeInfo, Union, Property, Members, Config) ->
    UnionName = union_component_name(TypeInfo, Union, Property),
    Names = [referenced_def_name(TypeInfo, Mod, Ref, Config) || {_Tag, Mod, Ref} <- Members],
    [
        begin
            Suffix =
                case [N || N <- Names, N =:= Name] of
                    [_] -> <<>>;
                    [_ | _] -> pascal_case_identifier(Tag)
                end,
            {tagged, <<UnionName/binary, Name/binary, Suffix/binary>>, Property, Tag, Mod, Ref}
        end
     || {{Tag, Mod, Ref}, Name} <- lists:zip(Members, Names)
    ].

%% The tagged copy of a member is a schema of its own, so that a recursive member
%% does not get the tag where it is used outside the union.
-spec inline_tagged_member(
    spectra:type_info(),
    spectra:sp_type(),
    binary(),
    binary(),
    binary(),
    spectra:sp_config(),
    schema_state()
) -> {json_schema_object(), schema_state()}.
inline_tagged_member(TypeInfo, Member, UnionName, Property, Tag, Config, State) ->
    ExpandFun = fun(St) ->
        tagged_member_schema(TypeInfo, Member, Property, Tag, Config, St)
    end,
    case member_ref_key(TypeInfo, Member) of
        undefined ->
            ExpandFun(State);
        MemberKey ->
            {Module, TypeRef, _Args, _Meta} = MemberKey,
            MemberName = referenced_def_name(TypeInfo, Module, TypeRef, Config),
            Name = <<UnionName/binary, MemberName/binary>>,
            {Schema, State1} = expand_ref(
                {tagged, Name, Property, Tag, MemberKey},
                fun() -> Name end,
                Member,
                Config,
                State,
                ExpandFun
            ),
            {unwrap_schema(Schema, Member), State1}
    end.

-spec member_ref_key(spectra:type_info(), spectra:sp_type()) ->
    named_ref_key() | undefined.
member_ref_key(
    TypeInfo, #sp_user_type_ref{type_name = Name, variables = Args, arity = Arity, meta = Meta}
) ->
    {spectra_type_info:get_module(TypeInfo), {type, Name, Arity}, Args, structural_meta(Meta)};
member_ref_key(
    _TypeInfo, #sp_remote_type{mfargs = {Module, Name, Args}, arity = Arity, meta = Meta}
) ->
    {Module, {type, Name, Arity}, Args, structural_meta(Meta)};
member_ref_key(TypeInfo, #sp_rec_ref{record_name = Name, field_types = FieldTypes, meta = Meta}) ->
    {spectra_type_info:get_module(TypeInfo), {record, Name}, FieldTypes, structural_meta(Meta)};
member_ref_key(_TypeInfo, _Type) ->
    undefined.

-spec tagged_member_schema(
    spectra:type_info(), spectra:sp_type(), binary(), binary(), spectra:sp_config(), schema_state()
) -> {json_schema_object(), schema_state()}.
tagged_member_schema(TypeInfo, Member, Property, Tag, Config, State) ->
    {Schema, State1} = member_object_schema(TypeInfo, Member, Config, State),
    {inject_discriminator_property(Schema, Property, Tag), State1}.

%% Follows the references of a member to its map or record without the $ref that a
%% recursive type can give. spectra_discriminator already made sure that the
%% references end in an object and that no codec handles them.
-spec member_object_schema(
    spectra:type_info(), spectra:sp_type(), spectra:sp_config(), schema_state()
) -> {json_schema_object(), schema_state()}.
member_object_schema(TypeInfo, Member, Config, State) ->
    {Schema, State1} =
        case Member of
            #sp_rec_ref{} ->
                record_ref_to_schema(TypeInfo, Member, Config, State);
            _ when is_record(Member, sp_user_type_ref); is_record(Member, sp_remote_type) ->
                {TargetTypeInfo, _Target, Resolved} = resolve_type_ref(TypeInfo, Member, Config),
                member_object_schema(TargetTypeInfo, Resolved, Config, State);
            _ ->
                {ObjectSchema, St} = do_to_schema(TypeInfo, Member, Config, State),
                {unwrap_schema(ObjectSchema, Member), St}
        end,
    case State1#schema_state.discovered of
        undefined -> {merge_type_doc_into_schema(TypeInfo, Member, Schema, Config), State1};
        _ -> {Schema, State1}
    end.

%% Adds the tag as a required property, also to the examples.
-spec inject_discriminator_property(json_schema_object(), binary(), binary()) ->
    json_schema_object().
inject_discriminator_property(Schema, Property, Tag) ->
    TagName = #{enum => [Property]},
    Tagged = Schema#{
        properties => (maps:get(properties, Schema, #{}))#{Property => #{enum => [Tag]}},
        required => [Property | maps:get(required, Schema, [])]
    },
    maps:map(
        fun
            (propertyNames, #{anyOf := Schemas}) ->
                any_of_schemas([TagName | Schemas]);
            (propertyNames, KeySchema) ->
                any_of_schemas([TagName, KeySchema]);
            (examples, Examples) ->
                [Example#{Property => Tag} || #{} = Example <- Examples];
            (_Key, Value) ->
                Value
        end,
        Tagged
    ).

-spec union_component_name(spectra:type_info(), #sp_union{}, binary()) -> binary().
union_component_name(TypeInfo, #sp_union{meta = #{name := UnionRef}}, _Property) ->
    schema_def_name(TypeInfo, UnionRef);
union_component_name(_TypeInfo, #sp_union{}, Property) ->
    case pascal_case_identifier(Property) of
        <<>> -> <<"Union">>;
        Name -> Name
    end.

-spec pascal_case_identifier(binary()) -> binary().
pascal_case_identifier(Bin) ->
    Words = re:split(Bin, <<"[^A-Za-z0-9]+">>, [{return, list}]),
    sanitize_words(lists:map(fun capitalize_word/1, Words)).

-spec sanitize_words([unicode:chardata()]) -> binary().
sanitize_words(Words) ->
    case unicode:characters_to_binary(Words) of
        Bin when is_binary(Bin) -> Bin
    end.

-spec union_schema(spectra:type_info(), [spectra:sp_type()], spectra:sp_config(), schema_state()) ->
    {schema_result(), schema_state()}.
union_schema(TypeInfo, Types, Config, State) ->
    case try_generate_enum_schema(Types, TypeInfo, Config, State) of
        not_all_literals ->
            generate_anyof_schema(TypeInfo, Types, Config, State);
        EnumSchema ->
            {EnumSchema, State}
    end.

-spec is_missing_type(spectra:type_info(), spectra:sp_type(), spectra:sp_config()) -> boolean().
is_missing_type(TypeInfo, Type, Config) ->
    is_missing_type_status(TypeInfo, Type, Config, #{}) =:= missing.

-spec is_missing_type_status(
    spectra:type_info(), spectra:sp_type(), spectra:sp_config(), visited_set()
) -> missing_status().
is_missing_type_status(_TypeInfo, #sp_literal{value = Value}, _Config, _Visited) when
    Value =:= undefined orelse Value =:= nil
->
    missing;
is_missing_type_status(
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
                    cycle;
                false ->
                    case is_growing_args_visited(Module, TypeRef, Args, Visited) of
                        true ->
                            false;
                        false ->
                            Type = spectra_type_info:get_type(TypeInfo, Name, Arity),
                            TypeWithoutVars = spectra_util:apply_args(TypeInfo, Type, Args),
                            is_missing_type_status(
                                TypeInfo, TypeWithoutVars, Config, Visited#{Key => true}
                            )
                    end
            end;
        _Schema ->
            false
    end;
is_missing_type_status(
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
                    cycle;
                false ->
                    case is_growing_args_visited(Mod, TypeRef, Args, Visited) of
                        true ->
                            false;
                        false ->
                            RemoteTypeInfo = spectra_module_types:get(Mod, Config),
                            RemoteType = spectra_type_info:get_type(RemoteTypeInfo, Name, Arity),
                            TypeResolved = spectra_util:apply_args(
                                RemoteTypeInfo, RemoteType, Args
                            ),
                            is_missing_type_status(
                                RemoteTypeInfo, TypeResolved, Config, Visited#{Key => true}
                            )
                    end
            end;
        _Schema ->
            false
    end;
is_missing_type_status(TypeInfo, #sp_union{types = [_ | _] = SubTypes}, Config, Visited) ->
    lists:foldl(
        fun
            (_T, false) ->
                false;
            (T, Acc) ->
                case is_missing_type_status(TypeInfo, T, Config, Visited) of
                    false -> false;
                    missing -> missing;
                    cycle -> Acc
                end
        end,
        cycle,
        SubTypes
    );
is_missing_type_status(_TypeInfo, _Type, _Config, _Visited) ->
    false.

%% A union with the missing value is encoded as null when it is not a field,
%% for example as a whole body. With `nil_fields = omit`, and for an OpenAPI
%% parameter or header, the schema stays as it was before null was allowed.
-spec missing_value_schema(json_schema_object(), spectra:sp_config(), schema_state()) ->
    json_schema_object().
missing_value_schema(Schema, Config, State) ->
    case missing_value_allows_null(Config) of
        true -> allow_null(Schema, State);
        false -> Schema
    end.

-spec missing_value_allows_null(spectra:sp_config()) -> boolean().
missing_value_allows_null(#sp_config{missing_value_as_null = false}) -> false;
missing_value_allows_null(#sp_config{nil_fields = omit}) -> false;
missing_value_allows_null(#sp_config{nil_fields = null}) -> true;
missing_value_allows_null(#sp_config{nil_fields = omit_or_null}) -> true.

%% A list item that holds the missing value is encoded as null, since a list
%% has no key to leave out.
-spec list_item_schema(
    spectra:type_info(), spectra:sp_type(), spectra:sp_config(), schema_state()
) ->
    {json_schema_object(), schema_state()}.
list_item_schema(TypeInfo, ItemType, Config, State) ->
    {RawSchema, State1} = in_container(
        State, fun(St) -> to_schema_for_sp_type(TypeInfo, ItemType, Config, St) end
    ),
    ItemSchema = unwrap_schema(RawSchema, ItemType),
    case spectra_type:can_be_missing(TypeInfo, ItemType, Config) of
        {true, _} -> {allow_null(ItemSchema, State1), State1};
        false -> {ItemSchema, State1}
    end.

%% Check if a type can be used as a JSON object key (must be string-like)
-spec can_be_json_key(spectra:type_info(), spectra:sp_type(), spectra:sp_config()) -> boolean().
can_be_json_key(TypeInfo, Type, Config) ->
    can_be_json_key(TypeInfo, Type, Config, #{}).

-spec can_be_json_key(
    spectra:type_info(), spectra:sp_type(), spectra:sp_config(), visited_set()
) -> boolean().
can_be_json_key(_TypeInfo, #sp_simple_type{type = Type}, _Config, _Visited) when
    Type =:= string orelse
        Type =:= binary orelse
        Type =:= nonempty_string orelse
        Type =:= nonempty_binary orelse
        Type =:= atom
->
    true;
can_be_json_key(_TypeInfo, #sp_literal{value = Value}, _Config, _Visited) when is_atom(Value) ->
    true;
can_be_json_key(TypeInfo, #sp_union{types = Types}, Config, Visited) ->
    lists:all(fun(T) -> can_be_json_key(TypeInfo, T, Config, Visited) end, Types);
can_be_json_key(
    TypeInfo,
    #sp_user_type_ref{type_name = TypeName, variables = TypeArgs, arity = TypeArity} = UserTypeRef,
    Config,
    Visited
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
            Key = {Module, TypeRef, TypeArgs},
            case
                maps:is_key(Key, Visited) orelse
                    is_growing_args_visited(Module, TypeRef, TypeArgs, Visited)
            of
                true ->
                    false;
                false ->
                    Type = spectra_type_info:get_type(TypeInfo, TypeName, TypeArity),
                    TypeResolved = spectra_type:propagate_params(
                        UserTypeRef, spectra_util:apply_args(TypeInfo, Type, TypeArgs)
                    ),
                    can_be_json_key(TypeInfo, TypeResolved, Config, Visited#{Key => true})
            end
    end;
can_be_json_key(
    TypeInfo,
    #sp_remote_type{mfargs = {Module, TypeName, Args}, arity = TypeArity} = RemoteRef,
    Config,
    Visited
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
            Key = {Module, TypeRef, Args},
            case
                maps:is_key(Key, Visited) orelse
                    is_growing_args_visited(Module, TypeRef, Args, Visited)
            of
                true ->
                    false;
                false ->
                    RemoteTypeInfo = spectra_module_types:get(Module, Config),
                    Type = spectra_type_info:get_type(RemoteTypeInfo, TypeName, TypeArity),
                    TypeResolved = spectra_type:propagate_params(
                        RemoteRef, spectra_util:apply_args(RemoteTypeInfo, Type, Args)
                    ),
                    can_be_json_key(RemoteTypeInfo, TypeResolved, Config, Visited#{Key => true})
            end
    end;
can_be_json_key(TypeInfo, #sp_rec_ref{record_name = RecordName} = RecordRef, Config, _Visited) ->
    TypeRef = {record, RecordName},
    Module = spectra_type_info:get_module(TypeInfo),
    codec_key_schema_class(
        spectra_codec:try_codec_schema(json_schema, TypeInfo, Module, TypeRef, RecordRef, Config)
    ) =:= string;
can_be_json_key(_TypeInfo, _Type, _Config, _Visited) ->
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
    spectra:type_info(), [spectra:map_field()], spectra:sp_config(), schema_state()
) ->
    {json_schema_object(), schema_state()}.
map_fields_to_schema(TypeInfo, Fields, Config, State) ->
    {{Properties, Required, KeySchemas, ValueSchemas}, State1} = in_container(
        State,
        fun(St) ->
            {P, R, KS, VS, St1} = process_map_fields(
                TypeInfo, Fields, #{}, [], [], [], Config, St
            ),
            {{P, R, KS, VS}, St1}
        end
    ),
    Schema = lists:foldl(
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
    ),
    {Schema, State1}.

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
    schema_state()
) ->
    {
        #{binary() => json_schema_object()},
        [binary()],
        [json_schema_object()],
        [json_schema_object()],
        schema_state()
    }.
process_map_fields(_TypeInfo, [], Properties, Required, KeySchemas, ValueSchemas, _Config, State) ->
    {Properties, Required, lists:reverse(KeySchemas), lists:reverse(ValueSchemas), State};
process_map_fields(
    TypeInfo,
    [#literal_map_field{kind = Kind, binary_name = BinaryName, val_type = FieldType} | Rest],
    Properties,
    Required,
    KeySchemas,
    ValueSchemas,
    Config,
    State
) ->
    Missing = spectra_type:can_be_missing(TypeInfo, FieldType, Config),
    {FieldSchema, State1} = field_schema(TypeInfo, FieldType, Missing, Config, State),
    NewProperties = Properties#{BinaryName => FieldSchema},
    %% Optional (`=>`) fields are never required: the encoder leaves an absent
    %% key out. Exact (`:=`) fields follow the same rule as record fields.
    NewRequired =
        case Kind =:= exact andalso is_field_required(Missing, Config) of
            true -> [BinaryName | Required];
            false -> Required
        end,
    process_map_fields(
        TypeInfo, Rest, NewProperties, NewRequired, KeySchemas, ValueSchemas, Config, State1
    );
process_map_fields(
    TypeInfo,
    [#typed_map_field{key_type = KeyType, val_type = ValType} = Field | Rest],
    Properties,
    Required,
    KeySchemas,
    ValueSchemas,
    Config,
    State
) ->
    case can_be_json_key(TypeInfo, KeyType, Config) of
        false ->
            erlang:error({type_not_supported, Field});
        true ->
            {RawKeySchema, State1} = do_to_schema(TypeInfo, KeyType, Config, State),
            KeySchema = literal_key_schema(
                TypeInfo, KeyType, unwrap_schema(RawKeySchema, KeyType), Config
            ),
            Missing = spectra_type:can_be_missing(TypeInfo, ValType, Config),
            {ValueSchema, State2} = field_schema(TypeInfo, ValType, Missing, Config, State1),
            process_map_fields(
                TypeInfo,
                Rest,
                Properties,
                Required,
                [KeySchema | KeySchemas],
                [ValueSchema | ValueSchemas],
                Config,
                State2
            )
    end.

%% JSON object keys are always strings, so literal keys are listed by their
%% string form (`"true"`), not by their JSON value (`true`).
-spec literal_key_schema(
    spectra:type_info(), spectra:sp_type(), json_schema_object(), spectra:sp_config()
) -> json_schema_object().
literal_key_schema(TypeInfo, KeyType, KeySchema, Config) ->
    case expand_to_literals(KeyType, TypeInfo, Config) of
        {ok, Literals} ->
            Names = lists:uniq([Name || #sp_literal{binary_value = Name} <- Literals]),
            (maps:remove(anyOf, KeySchema))#{type => <<"string">>, enum => Names};
        {error, not_all_literals} ->
            KeySchema
    end.

-spec record_to_schema_internal(
    spectra:type_info(), #sp_rec{}, spectra:sp_config(), schema_state()
) ->
    {json_schema_object(), schema_state()}.
record_to_schema_internal(TypeInfo, #sp_rec{} = Record, Config, State) ->
    in_container(
        State, fun(St) -> record_fields_to_schema(TypeInfo, Record, Config, St) end
    ).

-spec record_fields_to_schema(spectra:type_info(), #sp_rec{}, spectra:sp_config(), schema_state()) ->
    {json_schema_object(), schema_state()}.
record_fields_to_schema(TypeInfo, #sp_rec{fields = Fields, meta = Meta}, Config, State) ->
    ok = spectra_abstract_code:assert_unique_field_names(Meta),
    FilteredFields =
        case Meta of
            #{only := Only} -> [F || #sp_rec_field{name = N} = F <- Fields, lists:member(N, Only)];
            _ -> Fields
        end,
    {Properties, Required, State1} = process_record_fields(
        TypeInfo, FilteredFields, #{}, [], Config, State
    ),
    Base = #{
        type => <<"object">>,
        properties => Properties,
        required => Required
    },
    Schema = map_add_if_not_value(
        Base, additionalProperties, additional_properties([], Config), undefined
    ),
    {Schema, State1}.

-spec process_record_fields(
    spectra:type_info(),
    [#sp_rec_field{}],
    map(),
    [binary()],
    spectra:sp_config(),
    schema_state()
) ->
    {map(), [binary()], schema_state()}.
process_record_fields(_TypeInfo, [], Properties, Required, _Config, State) ->
    {Properties, lists:reverse(Required), State};
process_record_fields(
    TypeInfo,
    [#sp_rec_field{binary_name = BinaryName, type = FieldType} | Rest],
    Properties,
    Required,
    Config,
    State
) ->
    Missing = spectra_type:can_be_missing(TypeInfo, FieldType, Config),
    {FieldSchema, State1} = field_schema(TypeInfo, FieldType, Missing, Config, State),
    NewProperties = Properties#{BinaryName => FieldSchema},
    NewRequired =
        case is_field_required(Missing, Config) of
            true -> [BinaryName | Required];
            false -> Required
        end,
    process_record_fields(TypeInfo, Rest, NewProperties, NewRequired, Config, State1).

%% A field whose type can be missing is required only with `nil_fields = null`,
%% where it is always written. Its schema allows null unless `nil_fields = omit`,
%% where the missing value is always left out.
-spec field_schema(
    spectra:type_info(),
    spectra:sp_type(),
    {true, spectra:missing_value()} | false,
    spectra:sp_config(),
    schema_state()
) -> {json_schema_object(), schema_state()}.
field_schema(
    TypeInfo, FieldType, {true, _}, #sp_config{nil_fields = NilFields} = Config, State
) when
    NilFields =:= null; NilFields =:= omit_or_null
->
    {RawSchema, State1} = to_schema_for_sp_type(TypeInfo, FieldType, Config, State),
    {allow_null(unwrap_schema(RawSchema, FieldType), State1), State1};
field_schema(TypeInfo, FieldType, _Missing, Config, State) ->
    {RawSchema, State1} = to_schema_for_sp_type(TypeInfo, FieldType, Config, State),
    {unwrap_schema(RawSchema, FieldType), State1}.

-spec is_field_required({true, spectra:missing_value()} | false, spectra:sp_config()) ->
    boolean().
is_field_required(false, _Config) -> true;
is_field_required({true, _}, #sp_config{nil_fields = NilFields}) -> NilFields =:= null.

-spec allow_null(json_schema_object(), schema_state()) -> json_schema_object().
allow_null(Schema, #schema_state{nullable_refs = NullableRefs}) ->
    case allows_null(Schema, NullableRefs) of
        true -> Schema;
        false -> add_null(Schema)
    end.

-spec allows_null(json_schema_object(), #{binary() => true}) -> boolean().
allows_null(#{'$ref' := Ref}, NullableRefs) ->
    is_map_key(Ref, NullableRefs);
allows_null(#{type := Types}, _NullableRefs) when is_list(Types) ->
    lists:member(<<"null">>, Types);
allows_null(#{enum := Values}, _NullableRefs) ->
    lists:member(null, Values);
allows_null(#{anyOf := Schemas}, NullableRefs) ->
    lists:any(fun(S) -> allows_null(S, NullableRefs) end, Schemas);
allows_null(#{type := <<"null">>}, _NullableRefs) ->
    true;
allows_null(_Schema, _NullableRefs) ->
    false.

-spec add_null(json_schema_object()) -> json_schema_object().
add_null(#{type := Type} = Schema) when is_binary(Type), not is_map_key(enum, Schema) ->
    Schema#{type => [Type, <<"null">>]};
add_null(#{anyOf := Schemas} = Schema) when map_size(Schema) =:= 1 ->
    #{anyOf => Schemas ++ [#{type => <<"null">>}]};
add_null(Schema) ->
    #{anyOf => [Schema, #{type => <<"null">>}]}.

-spec generate_anyof_schema(
    spectra:type_info(), [spectra:sp_type()], spectra:sp_config(), schema_state()
) ->
    {schema_result(), schema_state()}.
generate_anyof_schema(TypeInfo, Types, Config, State) ->
    {Results, State1} = lists:mapfoldl(
        fun(T, St) -> to_schema_for_sp_type(TypeInfo, T, Config, St) end,
        State,
        Types
    ),
    case [S || S <- Results, S =/= unguarded_cycle] of
        [] -> {unguarded_cycle, State1};
        [_ | _] = ConcreteSchemas -> {any_of_schemas(ConcreteSchemas), State1}
    end.

try_generate_enum_schema(Types, TypeInfo, Config, State) ->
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
                {[], []} ->
                    not_all_literals;
                {[_ | _], []} ->
                    #{type => <<"null">>};
                {[], _} ->
                    literals_to_enum_schema(NonMissingLits);
                {[_ | _], [_ | _]} ->
                    case literals_to_enum_schema(NonMissingLits) of
                        not_all_literals -> not_all_literals;
                        EnumSchema -> missing_value_schema(EnumSchema, Config, State)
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
expand_to_literals(Type, TypeInfo, Config) ->
    expand_to_literals(Type, TypeInfo, Config, #{}).

-spec expand_to_literals(
    spectra:sp_type(), spectra:type_info(), spectra:sp_config(), visited_set()
) ->
    {ok, [spectra:sp_type()]} | {error, not_all_literals}.
expand_to_literals(#sp_literal{} = Literal, _TypeInfo, _Config, _Visited) ->
    {ok, [Literal]};
%% Resolve remote types
expand_to_literals(
    #sp_remote_type{mfargs = {Module, TypeName, Args}, arity = TypeArity} = RemoteRef,
    TypeInfo,
    Config,
    Visited
) ->
    TypeRef = {type, TypeName, TypeArity},
    case
        spectra_codec:try_codec_schema(json_schema, TypeInfo, Module, TypeRef, RemoteRef, Config)
    of
        continue ->
            Key = {Module, TypeRef, Args},
            case maps:is_key(Key, Visited) of
                true ->
                    {ok, []};
                false ->
                    case is_growing_args_visited(Module, TypeRef, Args, Visited) of
                        true ->
                            {error, not_all_literals};
                        false ->
                            RemoteTypeInfo = spectra_module_types:get(Module, Config),
                            Type = spectra_type_info:get_type(RemoteTypeInfo, TypeName, TypeArity),
                            TypeResolved = spectra_type:propagate_params(
                                RemoteRef, spectra_util:apply_args(RemoteTypeInfo, Type, Args)
                            ),
                            expand_to_literals(
                                TypeResolved, RemoteTypeInfo, Config, Visited#{Key => true}
                            )
                    end
            end;
        _Schema ->
            {error, not_all_literals}
    end;
%% Resolve user type references
expand_to_literals(
    #sp_user_type_ref{type_name = TypeName, variables = TypeArgs, arity = TypeArity} = UserTypeRef,
    TypeInfo,
    Config,
    Visited
) ->
    TypeRef = {type, TypeName, TypeArity},
    Module = spectra_type_info:get_module(TypeInfo),
    case
        spectra_codec:try_codec_schema(
            json_schema, TypeInfo, Module, TypeRef, UserTypeRef, Config
        )
    of
        continue ->
            Key = {Module, TypeRef, TypeArgs},
            case maps:is_key(Key, Visited) of
                true ->
                    {ok, []};
                false ->
                    case is_growing_args_visited(Module, TypeRef, TypeArgs, Visited) of
                        true ->
                            {error, not_all_literals};
                        false ->
                            Type = spectra_type_info:get_type(TypeInfo, TypeName, TypeArity),
                            TypeResolved = spectra_type:propagate_params(
                                UserTypeRef, spectra_util:apply_args(TypeInfo, Type, TypeArgs)
                            ),
                            expand_to_literals(
                                TypeResolved, TypeInfo, Config, Visited#{Key => true}
                            )
                    end
            end;
        _Schema ->
            {error, not_all_literals}
    end;
%% Flatten unions - all members must expand to literals
expand_to_literals(#sp_union{types = UnionTypes}, TypeInfo, Config, Visited) ->
    case
        spectra_util:map_until_error(
            fun(T) -> expand_to_literals(T, TypeInfo, Config, Visited) end,
            UnionTypes
        )
    of
        {ok, LiteralLists} ->
            {ok, lists:append(LiteralLists)};
        {error, not_all_literals} ->
            {error, not_all_literals}
    end;
%% Anything else cannot be expanded to literals
expand_to_literals(_Type, _TypeInfo, _Config, _Visited) ->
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
    spectra:type_info(), spectra:sp_type(), json_schema_object(), spectra:sp_config()
) ->
    json_schema_object().
merge_type_doc_into_schema(TypeInfo, Type, Schema, Config) ->
    case get_inline_doc(Type) of
        {ok, Doc} ->
            maps:merge(Schema, normalize_doc_for_json_schema(TypeInfo, Type, Doc, strict, Config));
        error ->
            Schema
    end.

-spec merge_base_record_doc_into_schema(
    spectra:type_info(),
    #sp_rec{},
    [spectra:record_field_arg()],
    json_schema_object(),
    spectra:sp_config()
) ->
    json_schema_object().
merge_base_record_doc_into_schema(TypeInfo, RecordType, [], Schema, Config) ->
    merge_type_doc_into_schema(TypeInfo, RecordType, Schema, Config);
merge_base_record_doc_into_schema(TypeInfo, RecordType, [_ | _], Schema, Config) ->
    case get_inline_doc(RecordType) of
        {ok, Doc} ->
            maps:merge(
                Schema, normalize_doc_for_json_schema(TypeInfo, RecordType, Doc, filter, Config)
            );
        error ->
            Schema
    end.

-spec normalize_doc_for_json_schema(
    spectra:type_info(), spectra:sp_type(), spectra:type_doc(), strict | filter, spectra:sp_config()
) -> json_schema_object().
normalize_doc_for_json_schema(TypeInfo, Type, Doc, ExampleMode, Config) ->
    maps:fold(
        fun
            (title, Value, Acc) when is_binary(Value) ->
                Acc#{title => Value};
            (description, Value, Acc) when is_binary(Value) ->
                Acc#{description => Value};
            (deprecated, Value, Acc) when is_boolean(Value) ->
                Acc#{deprecated => Value};
            (examples, ExampleTerms, Acc) when is_list(ExampleTerms) ->
                add_converted_examples(TypeInfo, Type, ExampleTerms, ExampleMode, Acc, Config);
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
