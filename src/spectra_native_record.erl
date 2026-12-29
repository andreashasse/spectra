-module(spectra_native_record).

-moduledoc """
Runtime access to native records (EEP-79, OTP 29+).

These functions need OTP 29 both when spectra is compiled and when it runs. If
spectra was compiled on an older release they raise
`{native_records_not_supported, {spectra_compiled_on_otp, Release}}`, also when
that build runs on OTP 29. Recompile spectra on OTP 29 to fix it.
""".

-export([field_values/4, defaults/2, create/3]).

-if(?OTP_RELEASE >= 29).

-doc """
Returns the values of `FieldNames` in `Term`, or `error` if `Term` isn't the
native record `Name` of `Module` with exactly those fields.

A native record keeps the definition it was built with, so a value from before a
code upgrade can have other fields than the current definition.
""".
-spec field_values(
    Term :: dynamic(), Module :: module(), Name :: atom(), FieldNames :: [atom()]
) -> {ok, [dynamic()]} | error.
field_values(Term, Module, Name, FieldNames) ->
    case
        erlang:is_record(Term, Module, Name) andalso
            lists:sort(records:get_field_names(Term)) =:= lists:sort(FieldNames)
    of
        true -> {ok, [records:get(FieldName, Term) || FieldName <- FieldNames]};
        false -> error
    end.

-doc "Returns the default values in the definition of the native record, for the fields that have one.".
-spec defaults(Module :: module(), Name :: atom()) -> #{atom() => dynamic()}.
defaults(Module, Name) ->
    {_Options, Definition} = definition(Module, Name),
    #{FieldName => Default || {FieldName, Default} <- Definition}.

-doc """
Creates the native record `Name` defined in `Module`.

`records:create/4` ignores the module's definition, so the definition is read
with `records:get_definition/2`: its `is_exported` option is used, and the
field names must match `Fields`. They differ if `Fields` comes from type
information that doesn't match the loaded code, for example a `persistent`
`module_types_cache` entry from before a code upgrade. This raises
`native_record_definition_mismatch`; `spectra_module_types:clear/1` removes the
stale entry.
""".
-spec create(Module :: module(), Name :: atom(), Fields :: [{atom(), dynamic()}]) -> dynamic().
create(Module, Name, Fields) ->
    {Options, Definition} = definition(Module, Name),
    DefinedNames = [definition_field_name(D) || D <- Definition],
    case [F || {F, _} <- Fields] of
        DefinedNames ->
            records:create(Module, Name, Fields, Options);
        FieldNames ->
            erlang:error(
                {native_record_definition_mismatch, Module, Name, DefinedNames, FieldNames}
            )
    end.

%% records:get_definition/2 only sees loaded modules.
-spec definition(module(), atom()) ->
    {#{is_exported := boolean()}, [{atom(), dynamic()} | atom()]}.
definition(Module, Name) ->
    {module, Module} = code:ensure_loaded(Module),
    records:get_definition(Module, Name).

-spec definition_field_name({atom(), dynamic()} | atom()) -> atom().
definition_field_name({FieldName, _Default}) -> FieldName;
definition_field_name(FieldName) when is_atom(FieldName) -> FieldName.

-else.

-define(NOT_SUPPORTED, {native_records_not_supported, {spectra_compiled_on_otp, ?OTP_RELEASE}}).

-spec field_values(
    Term :: dynamic(), Module :: module(), Name :: atom(), FieldNames :: [atom()]
) -> no_return().
field_values(Term, Module, Name, FieldNames) ->
    erlang:error(?NOT_SUPPORTED, [Term, Module, Name, FieldNames]).

-spec defaults(Module :: module(), Name :: atom()) -> no_return().
defaults(Module, Name) ->
    erlang:error(?NOT_SUPPORTED, [Module, Name]).

-spec create(Module :: module(), Name :: atom(), Fields :: [{atom(), dynamic()}]) -> no_return().
create(Module, Name, Fields) ->
    erlang:error(?NOT_SUPPORTED, [Module, Name, Fields]).

-endif.
