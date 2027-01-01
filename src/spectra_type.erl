-module(spectra_type).

-moduledoc """
Utility functions for inspecting and manipulating `sp_type()` values.

Provides uniform meta-data access across all concrete type records
(`#sp_simple_type{}`, `#sp_union{}`, `#sp_rec{}`, etc.), optional-value
detection, and normalisation of `-spectra()` doc annotations.
""".

-include("../include/spectra_internal.hrl").

-export([
    can_be_missing/2,
    can_be_missing/3,
    is_missing_value/3,
    is_missing_value/4,
    static_missing_info/2,
    get_meta/1,
    set_meta/2,
    update_meta/2,
    parameters/1,
    propagate_params/2,
    type_args/1,
    add_doc_to_type/2,
    normalize_doc/1,
    normalize_function_doc/1
]).

-export_type([missing_info/0]).

%% Functions meant to be used by external libraries like Spectral
-ignore_xref([
    can_be_missing/2,
    is_missing_value/3,
    get_meta/1,
    set_meta/2,
    update_meta/2,
    parameters/1,
    type_args/1,
    add_doc_to_type/2,
    normalize_doc/1,
    normalize_function_doc/1
]).

-type missing_info() ::
    dynamic
    | none
    | undefined
    | nil
    | both_undefined
    | both_nil.

-type visited_map() :: #{{module(), spectra:sp_type_reference()} => true}.
-type var_env() :: #{
    atom() => {spectra:type_info(), spectra:sp_type(), var_env(), boolean()}
}.
-record(missing_ctx, {
    config :: spectra:sp_config(),
    var_env = #{} :: var_env(),
    crossed_remote = false :: boolean(),
    visited = #{} :: visited_map()
}).

-define(MAX_MISSING_STEPS, 128).

-doc """
Checks whether `Type` can hold an absent value (`nil` or `undefined`).

Equivalent to calling `can_be_missing/3` with `spectra:get_config()`.
""".
-doc #{
    equiv => can_be_missing(TypeInfo, Type, spectra:get_config())
}.
-spec can_be_missing(
    TypeInfo :: spectra:type_info(), Type :: spectra:sp_type()
) ->
    {true, spectra:missing_value()} | false.
can_be_missing(TypeInfo, Type) ->
    Config = spectra:get_config(),
    spectra_module_types:with_local_cache(
        Config, fun() -> can_be_missing(TypeInfo, Type, Config) end
    ).

-doc """
Checks whether `Type` can hold an absent value (`nil` or `undefined`).

Returns `{true, MissingValue}` when the type is, or expands to, a literal
`nil` or `undefined` (possibly inside a union, user type ref, parameterized
type, or remote type). Direct missing literals in unions are checked before
expanding references. Type arguments are bound lazily in the caller's module
context. For remote types (and aliases reached through them), skips expansion
when a codec is registered in `Config#sp_config.codecs` (so modules without
`debug_info` are not inspected) or when the remote module implements
`spectra_codec`. Stops on cycles or after exhausting a shared step budget of
128 expansions across branches. Returns `false` otherwise.
Used during encode/decode to skip optional fields whose value matches the
missing sentinel.
""".
-spec can_be_missing(
    TypeInfo :: spectra:type_info(),
    Type :: spectra:sp_type(),
    Config :: spectra:sp_config()
) ->
    {true, spectra:missing_value()} | false.
can_be_missing(TypeInfo, Type, Config) ->
    {Result, _Budget} = can_be_missing(
        TypeInfo, Type, #missing_ctx{config = Config}, ?MAX_MISSING_STEPS
    ),
    Result.

-spec can_be_missing(
    TypeInfo :: spectra:type_info(),
    Type :: spectra:sp_type(),
    Ctx :: #missing_ctx{},
    Budget :: non_neg_integer()
) ->
    {{true, spectra:missing_value()} | false, non_neg_integer()}.
can_be_missing(TypeInfo, Type, Ctx, Budget) ->
    case Type of
        #sp_var{name = Name} ->
            case Ctx#missing_ctx.var_env of
                #{Name := {ArgTypeInfo, ArgType, ArgVarEnv, ArgCrossedRemote}} ->
                    can_be_missing(
                        ArgTypeInfo,
                        ArgType,
                        Ctx#missing_ctx{var_env = ArgVarEnv, crossed_remote = ArgCrossedRemote},
                        Budget
                    );
                #{} ->
                    {false, Budget}
            end;
        #sp_type_with_variables{type = Type2} ->
            can_be_missing(TypeInfo, Type2, Ctx, Budget);
        #sp_union{types = Types} ->
            union_missing_value(TypeInfo, Types, Ctx, Budget);
        #sp_literal{value = LiteralValue} when
            LiteralValue =:= nil orelse LiteralValue =:= undefined
        ->
            {{true, LiteralValue}, Budget};
        #sp_user_type_ref{} = Ref ->
            case resolve_ref(TypeInfo, Ref, Ctx, Budget) of
                {ok, NextTypeInfo, Resolved, NextCtx, NextBudget} ->
                    can_be_missing(NextTypeInfo, Resolved, NextCtx, NextBudget);
                {stop, NextBudget} ->
                    {false, NextBudget}
            end;
        #sp_remote_type{} = Ref ->
            case resolve_ref(TypeInfo, Ref, Ctx, Budget) of
                {ok, NextTypeInfo, Resolved, NextCtx, NextBudget} ->
                    can_be_missing(NextTypeInfo, Resolved, NextCtx, NextBudget);
                {stop, NextBudget} ->
                    {false, NextBudget}
            end;
        _ ->
            {false, Budget}
    end.

-spec union_missing_value(
    TypeInfo :: spectra:type_info(),
    Types :: [spectra:sp_type()],
    Ctx :: #missing_ctx{},
    Budget :: non_neg_integer()
) -> {{true, spectra:missing_value()} | false, non_neg_integer()}.
union_missing_value(TypeInfo, Types, Ctx, Budget) ->
    RevTypes = lists:reverse(Types),
    case find_direct_missing_literal(RevTypes, Ctx) of
        {true, _} = Missing ->
            {Missing, Budget};
        false ->
            find_union_missing_value(TypeInfo, RevTypes, Ctx, Budget)
    end.

-spec find_direct_missing_literal([spectra:sp_type()], #missing_ctx{}) ->
    {true, spectra:missing_value()} | false.
find_direct_missing_literal([], _Ctx) ->
    false;
find_direct_missing_literal([Type | Rest], Ctx) ->
    case direct_missing_literal(Type, Ctx#missing_ctx.var_env) of
        {true, _} = Missing ->
            Missing;
        false ->
            find_direct_missing_literal(Rest, Ctx)
    end.

-spec direct_missing_literal(spectra:sp_type(), var_env()) ->
    {true, spectra:missing_value()} | false.
direct_missing_literal(#sp_literal{value = Value}, _VarEnv) when
    Value =:= nil orelse Value =:= undefined
->
    {true, Value};
direct_missing_literal(#sp_var{name = Name}, VarEnv) ->
    case VarEnv of
        #{Name := {_ArgTypeInfo, ArgType, ArgVarEnv, _ArgCrossedRemote}} ->
            direct_missing_literal(ArgType, ArgVarEnv);
        #{} ->
            false
    end;
direct_missing_literal(_, _VarEnv) ->
    false.

-spec find_union_missing_value(
    spectra:type_info(), [spectra:sp_type()], #missing_ctx{}, non_neg_integer()
) -> {{true, spectra:missing_value()} | false, non_neg_integer()}.
find_union_missing_value(_TypeInfo, [], _Ctx, Budget) ->
    {false, Budget};
find_union_missing_value(_TypeInfo, _Types, _Ctx, 0) ->
    {false, 0};
find_union_missing_value(TypeInfo, [Type | Rest], Ctx, Budget) ->
    case can_be_missing(TypeInfo, Type, Ctx, Budget) of
        {{true, _} = Missing, NextBudget} ->
            {Missing, NextBudget};
        {false, NextBudget} ->
            find_union_missing_value(TypeInfo, Rest, Ctx, NextBudget)
    end.

-doc """
Checks whether `Value` is a missing sentinel (`nil` or `undefined`) allowed by `Type`.

Equivalent to calling `is_missing_value/4` with `spectra:get_config()`.
""".
-doc #{
    equiv => is_missing_value(TypeInfo, Type, Value, spectra:get_config())
}.
-spec is_missing_value(
    TypeInfo :: spectra:type_info(), Type :: spectra:sp_type(), Value :: dynamic()
) -> boolean().
is_missing_value(TypeInfo, Type, Value) ->
    Config = spectra:get_config(),
    spectra_module_types:with_local_cache(
        Config, fun() -> is_missing_value(TypeInfo, Type, Value, Config) end
    ).

-doc """
Checks whether `Value` is a missing sentinel (`nil` or `undefined`) allowed by `Type`.

Unlike `can_be_missing/3`, which picks one sentinel for decoding absent
fields, this returns `true` for any missing literal present in `Type` so
encoding handles types like `integer() | undefined | nil` consistently.
Direct missing literals in unions are checked before expanding references.
Type arguments are bound lazily in the caller's module context. For remote
types (and aliases reached through them), skips expansion when a codec is
registered in `Config#sp_config.codecs` or when the remote module implements
`spectra_codec`. Stops on cycles or after exhausting a shared step budget of
128 expansions across branches.
""".
-spec is_missing_value(
    TypeInfo :: spectra:type_info(),
    Type :: spectra:sp_type(),
    Value :: dynamic(),
    Config :: spectra:sp_config()
) -> boolean().
is_missing_value(TypeInfo, Type, Value, Config) when Value =:= nil orelse Value =:= undefined ->
    {Result, _Budget} = is_missing_value(
        TypeInfo, Type, Value, #missing_ctx{config = Config}, ?MAX_MISSING_STEPS
    ),
    Result;
is_missing_value(_TypeInfo, _Type, _Value, _Config) ->
    false.

-spec is_missing_value(
    TypeInfo :: spectra:type_info(),
    Type :: spectra:sp_type(),
    Value :: spectra:missing_value(),
    Ctx :: #missing_ctx{},
    Budget :: non_neg_integer()
) -> {boolean(), non_neg_integer()}.
is_missing_value(TypeInfo, Type, Value, Ctx, Budget) ->
    case Type of
        #sp_var{name = Name} ->
            case Ctx#missing_ctx.var_env of
                #{Name := {ArgTypeInfo, ArgType, ArgVarEnv, ArgCrossedRemote}} ->
                    is_missing_value(
                        ArgTypeInfo,
                        ArgType,
                        Value,
                        Ctx#missing_ctx{var_env = ArgVarEnv, crossed_remote = ArgCrossedRemote},
                        Budget
                    );
                #{} ->
                    {false, Budget}
            end;
        #sp_type_with_variables{type = Type2} ->
            is_missing_value(TypeInfo, Type2, Value, Ctx, Budget);
        #sp_union{types = Types} ->
            union_is_missing_value(TypeInfo, Types, Value, Ctx, Budget);
        #sp_literal{value = Value} ->
            {true, Budget};
        #sp_user_type_ref{} = Ref ->
            case resolve_ref(TypeInfo, Ref, Ctx, Budget) of
                {ok, NextTypeInfo, Resolved, NextCtx, NextBudget} ->
                    is_missing_value(NextTypeInfo, Resolved, Value, NextCtx, NextBudget);
                {stop, NextBudget} ->
                    {false, NextBudget}
            end;
        #sp_remote_type{} = Ref ->
            case resolve_ref(TypeInfo, Ref, Ctx, Budget) of
                {ok, NextTypeInfo, Resolved, NextCtx, NextBudget} ->
                    is_missing_value(NextTypeInfo, Resolved, Value, NextCtx, NextBudget);
                {stop, NextBudget} ->
                    {false, NextBudget}
            end;
        _ ->
            {false, Budget}
    end.

-spec union_is_missing_value(
    spectra:type_info(),
    [spectra:sp_type()],
    spectra:missing_value(),
    #missing_ctx{},
    non_neg_integer()
) -> {boolean(), non_neg_integer()}.
union_is_missing_value(TypeInfo, Types, Value, Ctx, Budget) ->
    VarEnv = Ctx#missing_ctx.var_env,
    case
        lists:any(
            fun(T) -> direct_missing_literal(T, VarEnv) =:= {true, Value} end,
            Types
        )
    of
        true ->
            {true, Budget};
        false ->
            find_union_is_missing_value(TypeInfo, Types, Value, Ctx, Budget)
    end.

-spec find_union_is_missing_value(
    spectra:type_info(),
    [spectra:sp_type()],
    spectra:missing_value(),
    #missing_ctx{},
    non_neg_integer()
) -> {boolean(), non_neg_integer()}.
find_union_is_missing_value(_TypeInfo, [], _Value, _Ctx, Budget) ->
    {false, Budget};
find_union_is_missing_value(_TypeInfo, _Types, _Value, _Ctx, 0) ->
    {false, 0};
find_union_is_missing_value(TypeInfo, [Type | Rest], Value, Ctx, Budget) ->
    case is_missing_value(TypeInfo, Type, Value, Ctx, Budget) of
        {true, NextBudget} ->
            {true, NextBudget};
        {false, NextBudget} ->
            find_union_is_missing_value(TypeInfo, Rest, Value, Ctx, NextBudget)
    end.

-spec resolve_ref(
    spectra:type_info(),
    #sp_user_type_ref{} | #sp_remote_type{},
    #missing_ctx{},
    non_neg_integer()
) ->
    {ok, spectra:type_info(), spectra:sp_type(), #missing_ctx{}, non_neg_integer()}
    | {stop, non_neg_integer()}.
resolve_ref(_TypeInfo, _Ref, _Ctx, 0) ->
    {stop, 0};
resolve_ref(
    TypeInfo,
    #sp_user_type_ref{type_name = TypeName, variables = Args, arity = TypeArity},
    #missing_ctx{
        config = Config,
        var_env = VarEnv,
        crossed_remote = CrossedRemote,
        visited = Visited
    } = Ctx,
    Budget
) ->
    Module = spectra_type_info:get_module(TypeInfo),
    TypeRef = {type, TypeName, TypeArity},
    %% Only stop on Config#sp_config.codecs when reached through a remote type;
    %% local refs from the starting module may handle other formats or return `continue`.
    case
        (CrossedRemote andalso maps:is_key({Module, TypeRef}, Config#sp_config.codecs)) orelse
            (Args =:= [] andalso maps:is_key({Module, TypeRef}, Visited))
    of
        true ->
            {stop, Budget};
        false ->
            RefType = spectra_type_info:get_type(TypeInfo, TypeName, TypeArity),
            {Inner, NewVarEnv} = bind_vars(RefType, Args, TypeInfo, VarEnv, CrossedRemote),
            NewVisited = mark_visited(Module, TypeRef, Args, Visited),
            {ok, TypeInfo, Inner, Ctx#missing_ctx{var_env = NewVarEnv, visited = NewVisited},
                Budget - 1}
    end;
resolve_ref(
    TypeInfo,
    #sp_remote_type{mfargs = {Mod, TypeName, Args}, arity = TypeArity},
    #missing_ctx{
        config = Config,
        var_env = VarEnv,
        crossed_remote = CrossedRemote,
        visited = Visited
    } = Ctx,
    Budget
) ->
    TypeRef = {type, TypeName, TypeArity},
    case
        maps:is_key({Mod, TypeRef}, Config#sp_config.codecs) orelse
            (Args =:= [] andalso maps:is_key({Mod, TypeRef}, Visited))
    of
        true ->
            {stop, Budget};
        false ->
            RemoteTypeInfo = spectra_module_types:get(Mod, Config),
            case spectra_type_info:find_local_codec(RemoteTypeInfo) of
                {ok, _} ->
                    {stop, Budget};
                error ->
                    RemoteType = spectra_type_info:get_type(RemoteTypeInfo, TypeName, TypeArity),
                    {Inner, NewVarEnv} = bind_vars(
                        RemoteType, Args, TypeInfo, VarEnv, CrossedRemote
                    ),
                    NewVisited = mark_visited(Mod, TypeRef, Args, Visited),
                    NextCtx = Ctx#missing_ctx{
                        var_env = NewVarEnv,
                        crossed_remote = true,
                        visited = NewVisited
                    },
                    {ok, RemoteTypeInfo, Inner, NextCtx, Budget - 1}
            end
    end.

-spec bind_vars(
    spectra:sp_type(),
    [spectra:sp_type()],
    spectra:type_info(),
    var_env(),
    boolean()
) -> {spectra:sp_type(), var_env()}.
bind_vars(Type, [], _CallerTypeInfo, _CallerVarEnv, _CallerCrossedRemote) ->
    {Type, #{}};
bind_vars(
    #sp_type_with_variables{vars = VarNames, type = Inner},
    Args,
    CallerTypeInfo,
    CallerVarEnv,
    CallerCrossedRemote
) ->
    VarEnv =
        #{
            VarName => {CallerTypeInfo, Arg, CallerVarEnv, CallerCrossedRemote}
         || {VarName, Arg} <- lists:zip(VarNames, Args)
        },
    {Inner, VarEnv}.

-doc """
Precomputes static missing-value metadata for `Type` within `TypeInfo`.

Returns `dynamic` when determining missing-ness depends on a remote type,
unbound type variable, missing local reference, or exceeds the step budget;
otherwise returns a concrete summary equivalent to `can_be_missing/3` and
`is_missing_value/4`.
""".
-spec static_missing_info(spectra:type_info(), spectra:sp_type()) -> missing_info().
static_missing_info(TypeInfo, Type) ->
    case static_can_be_missing(TypeInfo, Type, #{}, #{}, ?MAX_MISSING_STEPS) of
        {dynamic, _Budget} ->
            dynamic;
        {false, _Budget} ->
            none;
        {{true, undefined}, _Budget} ->
            static_missing_pair(TypeInfo, Type, undefined, nil, undefined, both_undefined);
        {{true, nil}, _Budget} ->
            static_missing_pair(TypeInfo, Type, nil, undefined, nil, both_nil)
    end.

-spec static_missing_pair(
    spectra:type_info(),
    spectra:sp_type(),
    spectra:missing_value(),
    spectra:missing_value(),
    missing_info(),
    missing_info()
) -> missing_info().
static_missing_pair(TypeInfo, Type, Primary, Secondary, OnlyPrimary, Both) ->
    case static_is_missing_value(TypeInfo, Type, Primary, #{}, #{}, ?MAX_MISSING_STEPS) of
        {true, _} ->
            case static_is_missing_value(TypeInfo, Type, Secondary, #{}, #{}, ?MAX_MISSING_STEPS) of
                {true, _} -> Both;
                {false, _} -> OnlyPrimary;
                {dynamic, _} -> dynamic
            end;
        _ ->
            dynamic
    end.

-type static_var_env() :: #{atom() => {spectra:sp_type(), static_var_env()}}.

-spec static_can_be_missing(
    spectra:type_info(), spectra:sp_type(), static_var_env(), visited_map(), non_neg_integer()
) -> {{true, spectra:missing_value()} | false | dynamic, non_neg_integer()}.
static_can_be_missing(TypeInfo, Type, VarEnv, Visited, Budget) ->
    case Type of
        #sp_var{name = Name} ->
            case VarEnv of
                #{Name := {ArgType, ArgVarEnv}} ->
                    static_can_be_missing(TypeInfo, ArgType, ArgVarEnv, Visited, Budget);
                #{} ->
                    {dynamic, Budget}
            end;
        #sp_type_with_variables{type = Type2} ->
            static_can_be_missing(TypeInfo, Type2, VarEnv, Visited, Budget);
        #sp_union{types = Types} ->
            RevTypes = lists:reverse(Types),
            case static_find_direct_missing(RevTypes, VarEnv) of
                {true, _} = Missing ->
                    {Missing, Budget};
                dynamic ->
                    {dynamic, Budget};
                false ->
                    static_find_union_missing(TypeInfo, RevTypes, VarEnv, Visited, Budget)
            end;
        #sp_literal{value = LiteralValue} when
            LiteralValue =:= nil orelse LiteralValue =:= undefined
        ->
            {{true, LiteralValue}, Budget};
        #sp_user_type_ref{} = Ref ->
            case static_resolve_ref(TypeInfo, Ref, VarEnv, Visited, Budget) of
                {ok, Resolved, NextVarEnv, NextVisited, NextBudget} ->
                    static_can_be_missing(TypeInfo, Resolved, NextVarEnv, NextVisited, NextBudget);
                {stop, Result, NextBudget} ->
                    {Result, NextBudget}
            end;
        #sp_remote_type{} ->
            {dynamic, Budget};
        _ ->
            {false, Budget}
    end.

-spec static_find_direct_missing([spectra:sp_type()], static_var_env()) ->
    {true, spectra:missing_value()} | false | dynamic.
static_find_direct_missing([], _VarEnv) ->
    false;
static_find_direct_missing([Type | Rest], VarEnv) ->
    case static_direct_missing_literal(Type, VarEnv) of
        false ->
            static_find_direct_missing(Rest, VarEnv);
        Result ->
            Result
    end.

-spec static_direct_missing_literal(spectra:sp_type(), static_var_env()) ->
    {true, spectra:missing_value()} | false | dynamic.
static_direct_missing_literal(#sp_literal{value = Value}, _VarEnv) when
    Value =:= nil orelse Value =:= undefined
->
    {true, Value};
static_direct_missing_literal(#sp_var{name = Name}, VarEnv) ->
    case VarEnv of
        #{Name := {ArgType, ArgVarEnv}} ->
            static_direct_missing_literal(ArgType, ArgVarEnv);
        #{} ->
            dynamic
    end;
static_direct_missing_literal(_, _VarEnv) ->
    false.

-spec static_find_union_missing(
    spectra:type_info(), [spectra:sp_type()], static_var_env(), visited_map(), non_neg_integer()
) -> {{true, spectra:missing_value()} | false | dynamic, non_neg_integer()}.
static_find_union_missing(_TypeInfo, [], _VarEnv, _Visited, Budget) ->
    {false, Budget};
static_find_union_missing(_TypeInfo, _Types, _VarEnv, _Visited, 0) ->
    {dynamic, 0};
static_find_union_missing(TypeInfo, [Type | Rest], VarEnv, Visited, Budget) ->
    case static_can_be_missing(TypeInfo, Type, VarEnv, Visited, Budget) of
        {false, NextBudget} ->
            static_find_union_missing(TypeInfo, Rest, VarEnv, Visited, NextBudget);
        Result ->
            Result
    end.

-spec static_is_missing_value(
    spectra:type_info(),
    spectra:sp_type(),
    spectra:missing_value(),
    static_var_env(),
    visited_map(),
    non_neg_integer()
) -> {boolean() | dynamic, non_neg_integer()}.
static_is_missing_value(TypeInfo, Type, Value, VarEnv, Visited, Budget) ->
    case Type of
        #sp_var{name = Name} ->
            case VarEnv of
                #{Name := {ArgType, ArgVarEnv}} ->
                    static_is_missing_value(TypeInfo, ArgType, Value, ArgVarEnv, Visited, Budget);
                #{} ->
                    {dynamic, Budget}
            end;
        #sp_type_with_variables{type = Type2} ->
            static_is_missing_value(TypeInfo, Type2, Value, VarEnv, Visited, Budget);
        #sp_union{types = Types} ->
            case static_union_has_direct(Types, Value, VarEnv) of
                true ->
                    {true, Budget};
                dynamic ->
                    {dynamic, Budget};
                false ->
                    static_find_union_is_missing(TypeInfo, Types, Value, VarEnv, Visited, Budget)
            end;
        #sp_literal{value = Value} ->
            {true, Budget};
        #sp_user_type_ref{} = Ref ->
            case static_resolve_ref(TypeInfo, Ref, VarEnv, Visited, Budget) of
                {ok, Resolved, NextVarEnv, NextVisited, NextBudget} ->
                    static_is_missing_value(
                        TypeInfo, Resolved, Value, NextVarEnv, NextVisited, NextBudget
                    );
                {stop, Result, NextBudget} ->
                    {Result, NextBudget}
            end;
        #sp_remote_type{} ->
            {dynamic, Budget};
        _ ->
            {false, Budget}
    end.

-spec static_union_has_direct([spectra:sp_type()], spectra:missing_value(), static_var_env()) ->
    boolean() | dynamic.
static_union_has_direct(Types, Value, VarEnv) ->
    static_union_has_direct(Types, Value, VarEnv, false).

-spec static_union_has_direct(
    [spectra:sp_type()], spectra:missing_value(), static_var_env(), boolean()
) -> boolean() | dynamic.
static_union_has_direct([], _Value, _VarEnv, SawDynamic) ->
    case SawDynamic of
        true -> dynamic;
        false -> false
    end;
static_union_has_direct([Type | Rest], Value, VarEnv, SawDynamic) ->
    case static_direct_missing_literal(Type, VarEnv) of
        {true, Value} ->
            true;
        dynamic ->
            static_union_has_direct(Rest, Value, VarEnv, true);
        _ ->
            static_union_has_direct(Rest, Value, VarEnv, SawDynamic)
    end.

-spec static_find_union_is_missing(
    spectra:type_info(),
    [spectra:sp_type()],
    spectra:missing_value(),
    static_var_env(),
    visited_map(),
    non_neg_integer()
) -> {boolean() | dynamic, non_neg_integer()}.
static_find_union_is_missing(_TypeInfo, [], _Value, _VarEnv, _Visited, Budget) ->
    {false, Budget};
static_find_union_is_missing(_TypeInfo, _Types, _Value, _VarEnv, _Visited, 0) ->
    {dynamic, 0};
static_find_union_is_missing(TypeInfo, [Type | Rest], Value, VarEnv, Visited, Budget) ->
    case static_is_missing_value(TypeInfo, Type, Value, VarEnv, Visited, Budget) of
        {false, NextBudget} ->
            static_find_union_is_missing(TypeInfo, Rest, Value, VarEnv, Visited, NextBudget);
        Result ->
            Result
    end.

-spec static_resolve_ref(
    spectra:type_info(), #sp_user_type_ref{}, static_var_env(), visited_map(), non_neg_integer()
) ->
    {ok, spectra:sp_type(), static_var_env(), visited_map(), non_neg_integer()}
    | {stop, false | dynamic, non_neg_integer()}.
static_resolve_ref(_TypeInfo, _Ref, _VarEnv, _Visited, 0) ->
    {stop, dynamic, 0};
static_resolve_ref(
    TypeInfo,
    #sp_user_type_ref{type_name = TypeName, variables = Args, arity = TypeArity},
    VarEnv,
    Visited,
    Budget
) ->
    Module = spectra_type_info:get_module(TypeInfo),
    TypeRef = {type, TypeName, TypeArity},
    case Args =:= [] andalso maps:is_key({Module, TypeRef}, Visited) of
        true ->
            {stop, false, Budget};
        false ->
            case spectra_type_info:find_type(TypeInfo, TypeName, TypeArity) of
                error ->
                    {stop, dynamic, Budget};
                {ok, RefType} ->
                    case static_bind_vars(RefType, Args, VarEnv) of
                        {ok, Inner, NewVarEnv} ->
                            NewVisited = mark_visited(Module, TypeRef, Args, Visited),
                            {ok, Inner, NewVarEnv, NewVisited, Budget - 1};
                        error ->
                            {stop, dynamic, Budget}
                    end
            end
    end.

-spec static_bind_vars(spectra:sp_type(), [spectra:sp_type()], static_var_env()) ->
    {ok, spectra:sp_type(), static_var_env()} | error.
static_bind_vars(Type, [], _CallerVarEnv) ->
    {ok, Type, #{}};
static_bind_vars(#sp_type_with_variables{vars = VarNames, type = Inner}, Args, CallerVarEnv) when
    length(VarNames) =:= length(Args)
->
    NewVarEnv = #{VarName => {Arg, CallerVarEnv} || {VarName, Arg} <- lists:zip(VarNames, Args)},
    {ok, Inner, NewVarEnv};
static_bind_vars(_Type, _Args, _CallerVarEnv) ->
    error.

-spec mark_visited(module(), spectra:sp_type_reference(), [spectra:sp_type()], visited_map()) ->
    visited_map().
mark_visited(Module, TypeRef, [], Visited) ->
    Visited#{{Module, TypeRef} => true};
mark_visited(_Module, _TypeRef, [_ | _], Visited) ->
    Visited.

-doc "Extracts the meta map from any `sp_type()` record.".
-spec get_meta(spectra:sp_type()) -> spectra:sp_type_meta().
get_meta(#sp_simple_type{meta = Meta}) -> Meta;
get_meta(#sp_tuple{meta = Meta}) -> Meta;
get_meta(#sp_map{meta = Meta}) -> Meta;
get_meta(#sp_rec{meta = Meta}) -> Meta;
get_meta(#sp_type_with_variables{meta = Meta}) -> Meta;
get_meta(#sp_function{meta = Meta}) -> Meta;
get_meta(#sp_union{meta = Meta}) -> Meta;
get_meta(#sp_literal{meta = Meta}) -> Meta;
get_meta(#sp_rec_ref{meta = Meta}) -> Meta;
get_meta(#sp_remote_type{meta = Meta}) -> Meta;
get_meta(#sp_maybe_improper_list{meta = Meta}) -> Meta;
get_meta(#sp_nonempty_improper_list{meta = Meta}) -> Meta;
get_meta(#sp_user_type_ref{meta = Meta}) -> Meta;
get_meta(#sp_var{meta = Meta}) -> Meta;
get_meta(#sp_range{meta = Meta}) -> Meta;
get_meta(#sp_list{meta = Meta}) -> Meta;
get_meta(#sp_nonempty_list{meta = Meta}) -> Meta.

-doc "Returns a copy of `Type` with its meta map replaced by `Meta`.".
-spec set_meta(spectra:sp_type(), spectra:sp_type_meta()) -> spectra:sp_type().
set_meta(#sp_simple_type{} = T, Meta) -> T#sp_simple_type{meta = Meta};
set_meta(#sp_tuple{} = T, Meta) -> T#sp_tuple{meta = Meta};
set_meta(#sp_map{} = T, Meta) -> T#sp_map{meta = Meta};
set_meta(#sp_rec{} = T, Meta) -> T#sp_rec{meta = Meta};
set_meta(#sp_type_with_variables{} = T, Meta) -> T#sp_type_with_variables{meta = Meta};
set_meta(#sp_function{} = T, Meta) -> T#sp_function{meta = Meta};
set_meta(#sp_union{} = T, Meta) -> T#sp_union{meta = Meta};
set_meta(#sp_literal{} = T, Meta) -> T#sp_literal{meta = Meta};
set_meta(#sp_rec_ref{} = T, Meta) -> T#sp_rec_ref{meta = Meta};
set_meta(#sp_remote_type{} = T, Meta) -> T#sp_remote_type{meta = Meta};
set_meta(#sp_maybe_improper_list{} = T, Meta) -> T#sp_maybe_improper_list{meta = Meta};
set_meta(#sp_nonempty_improper_list{} = T, Meta) -> T#sp_nonempty_improper_list{meta = Meta};
set_meta(#sp_user_type_ref{} = T, Meta) -> T#sp_user_type_ref{meta = Meta};
set_meta(#sp_var{} = T, Meta) -> T#sp_var{meta = Meta};
set_meta(#sp_range{} = T, Meta) -> T#sp_range{meta = Meta};
set_meta(#sp_list{} = T, Meta) -> T#sp_list{meta = Meta};
set_meta(#sp_nonempty_list{} = T, Meta) -> T#sp_nonempty_list{meta = Meta}.

-doc "Merges `Updates` into the existing meta map of `Type`, returning the updated type. Existing keys not present in `Updates` are preserved; keys in `Updates` overwrite existing ones.".
-spec update_meta(spectra:sp_type(), spectra:sp_type_meta()) -> spectra:sp_type().
update_meta(Type, Updates) ->
    set_meta(Type, maps:merge(get_meta(Type), Updates)).

-doc "Returns the `parameters` entry from the type's meta map, or `undefined` if absent. Used for string constraints such as `min_length`, `max_length`, and `pattern`.".
-spec parameters(spectra:sp_type()) -> term().
parameters(Type) ->
    maps:get(parameters, get_meta(Type), undefined).

-doc "If `From` carries `parameters` in its meta, copies them into `To`'s meta. Used when following a local or remote type alias to preserve string constraints (e.g. `bounded :: String.t()` with `min_length`).".
-spec propagate_params(spectra:sp_type(), spectra:sp_type()) -> spectra:sp_type().
propagate_params(From, To) ->
    case parameters(From) of
        undefined -> To;
        Params -> update_meta(To, #{parameters => Params})
    end.

-doc "Extracts the type-variable bindings from an `sp_type()` node. Returns the list of concrete type arguments for `#sp_user_type_ref{}` and `#sp_remote_type{}`, or `[]` for all other types.".
-spec type_args(spectra:sp_type()) -> [spectra:sp_type()].
type_args(#sp_user_type_ref{variables = Vars}) -> Vars;
type_args(#sp_remote_type{mfargs = {_, _, Args}}) -> Args;
type_args(_) -> [].

-doc "Attaches a normalised doc map (from a `-spectra()` attribute) to `Type`.".
-spec add_doc_to_type(spectra:sp_type(), map()) -> spectra:sp_type().
add_doc_to_type(Type, DocMap) ->
    Doc = normalize_doc(DocMap),
    update_meta(Type, #{doc => Doc}).

-doc "Validates and normalises a raw `-spectra()` annotation map into a `type_doc()`. Raises `{invalid_spectra_field, Key, Value}` on unknown or ill-typed fields.".
-spec normalize_doc(map()) -> spectra:type_doc().
normalize_doc(DocMap) ->
    maps:fold(fun add_doc_field/3, #{}, DocMap).

-spec add_doc_field(atom(), term(), spectra:type_doc()) -> spectra:type_doc().
add_doc_field(title, Value, Acc) when is_binary(Value) ->
    Acc#{title => Value};
add_doc_field(description, Value, Acc) when is_binary(Value) ->
    Acc#{description => Value};
add_doc_field(deprecated, Value, Acc) when is_boolean(Value) ->
    Acc#{deprecated => Value};
add_doc_field(examples, Value, Acc) when is_list(Value) ->
    Acc#{examples => Value};
add_doc_field(examples_function, {Module, Function, Args} = MFA, Acc) when
    is_atom(Module), is_atom(Function), is_list(Args)
->
    Acc#{examples_function => MFA};
add_doc_field(Key, Value, _Acc) ->
    erlang:error({invalid_spectra_field, Key, Value}).

-doc "Like `normalize_doc/1` but for function-level `-spectra()` annotations. Accepts `summary`, `description`, `deprecated`, and `tags`.".
-spec normalize_function_doc(map()) -> spectra:function_doc().
normalize_function_doc(DocMap) ->
    maps:fold(fun add_function_doc_field/3, #{}, DocMap).

-spec add_function_doc_field(atom(), term(), spectra:function_doc()) -> spectra:function_doc().
add_function_doc_field(summary, Value, Acc) when is_binary(Value) ->
    Acc#{summary => Value};
add_function_doc_field(description, Value, Acc) when is_binary(Value) ->
    Acc#{description => Value};
add_function_doc_field(deprecated, Value, Acc) when is_boolean(Value) ->
    Acc#{deprecated => Value};
add_function_doc_field(tags, Value, Acc) when is_list(Value) ->
    Acc#{tags => [validate_tag(Value, Tag) || Tag <- Value]};
add_function_doc_field(Key, Value, _Acc) ->
    erlang:error({invalid_spectra_field, Key, Value}).

-spec validate_tag(term(), term()) -> binary().
validate_tag(_Tags, Tag) when is_binary(Tag) ->
    Tag;
validate_tag(Tags, _Tag) ->
    erlang:error({invalid_spectra_field, tags, Tags}).
