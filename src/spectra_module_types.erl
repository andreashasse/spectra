-module(spectra_module_types).

-include("../include/spectra_internal.hrl").

-export([
    get/2,
    is_persistent/2,
    clear/1,
    clear_epoch/0,
    clear_local/0,
    with_local_cache/2,
    is_discriminator_cache_active/0,
    get_discriminator_cache/0,
    put_discriminator_cache/1,
    get_persistent_discriminator/1,
    put_persistent_discriminator/2,
    erase_persistent_discriminator/1
]).

%% Meant to be used when doing manual testing.
-ignore_xref([clear/1, clear_local/0]).

-define(TYPE_INFO_FUNCTION, '__spectra_type_info__').
-define(LOCAL_CACHE_KEY, {?MODULE, local_cache}).
-define(LOCAL_CACHE_ACTIVE_KEY, {?MODULE, local_cache_active}).
-define(DISC_CACHE_KEY, {spectra_discriminator, local_cache}).
-define(DISC_CACHE_ACTIVE_KEY, {spectra_discriminator, cache_active}).
-define(DISC_PERS_TAG, {spectra_discriminator, pers}).
-define(CLEAR_EPOCH_KEY, {?MODULE, clear_epoch}).

%% API

-doc """
Resolves type information for `Module` using the cache mode and default
`field_case` policy from `Config`.

When `Config#sp_config.module_types_cache` is `persistent` the prepared result
is cached in `persistent_term` alongside `field_case` and returned on subsequent
calls without re-extracting abstract code or regenerating field names.

When the cache mode is `local` the prepared result is cached in the process
dictionary under a single key `{spectra_module_types, local_cache}` which holds
a map of `#{module() => type_info()}`. Wrap top-level
operations in `with_local_cache/2` so nested calls reuse the cache and only the
outermost call clears it.

When the cache mode is `none` type information is always re-extracted and
prepared.
""".
-spec get(Module :: module(), Config :: spectra:sp_config()) -> spectra:type_info().
get(Module, #sp_config{module_types_cache = persistent, field_case = FieldCase}) ->
    persistent_cached_type_info(Module, FieldCase);
get(Module, #sp_config{module_types_cache = local, field_case = FieldCase}) ->
    local_cached_type_info(Module, FieldCase);
get(Module, #sp_config{module_types_cache = none, field_case = FieldCase}) ->
    fetch_and_prepare_type_info(Module, FieldCase).

-doc "Returns `true` if `TypeInfo` is the persistently cached `type_info()` for `Module`.".
-spec is_persistent(Module :: module(), TypeInfo :: spectra:type_info()) -> boolean().
is_persistent(Module, TypeInfo) ->
    persistent_term:get({?MODULE, pers_types, Module}, undefined) =:= TypeInfo.

-doc "Removes the persistent cache entry for `Module` and any cached discriminators depending on it.".
-spec clear(Module :: module()) -> ok.
clear(Module) ->
    persistent_term:erase({?MODULE, pers_types, Module}),
    persistent_term:put(?CLEAR_EPOCH_KEY, make_ref()),
    lists:foreach(
        fun
            ({{?DISC_PERS_TAG, _} = Key, {_Info, Deps}}) when
                is_map(Deps), is_map_key(Module, Deps)
            ->
                persistent_term:erase(Key);
            (_) ->
                ok
        end,
        persistent_term:get()
    ),
    ok.

-spec clear_epoch() -> term().
clear_epoch() ->
    persistent_term:get(?CLEAR_EPOCH_KEY, init).

-spec get_persistent_discriminator(term()) -> {ok, term()} | error.
get_persistent_discriminator(Key) ->
    case persistent_term:get({?DISC_PERS_TAG, Key}, undefined) of
        undefined -> error;
        Value -> {ok, Value}
    end.

-spec put_persistent_discriminator(term(), term()) -> ok.
put_persistent_discriminator(Key, Value) ->
    persistent_term:put({?DISC_PERS_TAG, Key}, Value),
    ok.

-spec erase_persistent_discriminator(term()) -> ok.
erase_persistent_discriminator(Key) ->
    _ = persistent_term:erase({?DISC_PERS_TAG, Key}),
    ok.

-doc "Removes all local (process-dictionary) cache entries for the calling process.".
-spec clear_local() -> ok.
clear_local() ->
    erlang:erase(?LOCAL_CACHE_KEY),
    erlang:erase(?DISC_CACHE_KEY),
    ok.

-spec is_discriminator_cache_active() -> boolean().
is_discriminator_cache_active() ->
    erlang:get(?DISC_CACHE_ACTIVE_KEY) =:= true.

-spec get_discriminator_cache() -> map().
get_discriminator_cache() ->
    case erlang:get(?DISC_CACHE_KEY) of
        undefined -> #{};
        Map -> Map
    end.

-spec put_discriminator_cache(map()) -> ok.
put_discriminator_cache(Cache) ->
    erlang:put(?DISC_CACHE_KEY, Cache),
    ok.

-doc """
Executes `Fun` within a local-cache scope when `Config#sp_config.module_types_cache`
is `local`, and activates the per-call discriminator cache for `local` and
`persistent` modes.

Nested calls reuse the active caches and leave cleanup to the outermost
call, so re-entrant `spectra` calls (e.g. from custom codecs or
`examples_function`) do not wipe the outer call's cache.
""".
-spec with_local_cache(Config :: spectra:sp_config(), Fun :: fun(() -> Result)) -> Result.
with_local_cache(#sp_config{module_types_cache = local}, Fun) ->
    case erlang:get(?LOCAL_CACHE_ACTIVE_KEY) of
        true ->
            with_discriminator_cache(Fun);
        _ ->
            erlang:put(?LOCAL_CACHE_ACTIVE_KEY, true),
            try
                with_discriminator_cache(Fun)
            after
                erlang:erase(?LOCAL_CACHE_ACTIVE_KEY),
                erlang:erase(?LOCAL_CACHE_KEY)
            end
    end;
with_local_cache(#sp_config{module_types_cache = persistent}, Fun) ->
    with_discriminator_cache(Fun);
with_local_cache(_Config, Fun) ->
    Fun().

-spec with_discriminator_cache(Fun :: fun(() -> Result)) -> Result.
with_discriminator_cache(Fun) ->
    case erlang:get(?DISC_CACHE_ACTIVE_KEY) of
        true ->
            Fun();
        _ ->
            erlang:put(?DISC_CACHE_ACTIVE_KEY, true),
            try
                Fun()
            after
                erlang:erase(?DISC_CACHE_ACTIVE_KEY),
                erlang:erase(?DISC_CACHE_KEY)
            end
    end.

%% INTERNAL

-spec persistent_cached_type_info(Module :: module(), FieldCase :: spectra:field_case()) ->
    spectra:type_info().
persistent_cached_type_info(Module, FieldCase) ->
    case pers_type(Module, FieldCase) of
        {ok, TypeInfo} ->
            TypeInfo;
        error ->
            TypeInfo = fetch_and_prepare_type_info(Module, FieldCase),
            pers_types_set(Module, TypeInfo),
            TypeInfo
    end.

-spec local_cached_type_info(Module :: module(), FieldCase :: spectra:field_case()) ->
    spectra:type_info().
local_cached_type_info(Module, FieldCase) ->
    Cache =
        case erlang:get(?LOCAL_CACHE_KEY) of
            undefined -> #{};
            Map -> Map
        end,
    case Cache of
        #{Module := #type_info{field_case = FieldCase} = TypeInfo} ->
            TypeInfo;
        #{} ->
            TypeInfo = fetch_and_prepare_type_info(Module, FieldCase),
            erlang:put(?LOCAL_CACHE_KEY, Cache#{Module => TypeInfo}),
            TypeInfo
    end.

-spec fetch_and_prepare_type_info(Module :: module(), FieldCase :: spectra:field_case()) ->
    spectra:type_info().
fetch_and_prepare_type_info(Module, FieldCase) ->
    spectra_abstract_code:apply_default_field_case_to_type_info(fetch_type_info(Module), FieldCase).

-spec fetch_type_info(Module :: module()) -> spectra:type_info().
fetch_type_info(Module) ->
    case code:ensure_loaded(Module) of
        {module, Module} ->
            ok;
        {error, Reason} ->
            erlang:error({module_types_not_found, Module, Reason})
    end,
    case erlang:function_exported(Module, ?TYPE_INFO_FUNCTION, 0) of
        true ->
            apply(Module, ?TYPE_INFO_FUNCTION, []);
        false ->
            spectra_abstract_code:types_in_module(Module)
    end.

-spec pers_type(Module :: module(), FieldCase :: spectra:field_case()) ->
    {ok, spectra:type_info()} | error.
pers_type(Module, FieldCase) ->
    case persistent_term:get({?MODULE, pers_types, Module}, undefined) of
        #type_info{field_case = FieldCase} = TypeInfo -> {ok, TypeInfo};
        _ -> error
    end.

-spec pers_types_set(Module :: module(), TypeInfo :: spectra:type_info()) -> ok.
pers_types_set(Module, TypeInfo) ->
    persistent_term:put({?MODULE, pers_types, Module}, TypeInfo).
