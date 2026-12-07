-module(spectra_native_record).

-moduledoc """
Runtime access to native records (EEP-79, OTP 29+).

On older OTP releases native records cannot exist, so a type with a native
record is never extracted and these functions are never reached; they raise
`native_records_not_supported` if they are.
""".

-export([is_native_record/3, get/2, create/3]).

-if(?OTP_RELEASE >= 29).

-doc "Returns `true` if `Term` is a native record named `Name` defined in `Module`.".
-spec is_native_record(Term :: dynamic(), Module :: module(), Name :: atom()) -> boolean().
is_native_record(Term, Module, Name) ->
    erlang:is_record(Term, Module, Name).

-doc "Returns the value of `Field` in the native record `Record`.".
-spec get(Field :: atom(), Record :: dynamic()) -> dynamic().
get(Field, Record) ->
    records:get(Field, Record).

-doc """
Creates the native record `Name` defined in `Module`.

`records:create/4` ignores the module's definition, so the definition is read
with `records:get_definition/2`: its `is_exported` option is used, and the
field names must match the ones spectra extracted from the abstract code
(they differ only if the loaded code does not match the beam file on disk).
""".
-spec create(Module :: module(), Name :: atom(), Fields :: [{atom(), dynamic()}]) -> dynamic().
create(Module, Name, Fields) ->
    {Options, Definition} = records:get_definition(Module, Name),
    DefinedNames = [definition_field_name(D) || D <- Definition],
    case [F || {F, _} <- Fields] of
        DefinedNames ->
            records:create(Module, Name, Fields, Options);
        FieldNames ->
            erlang:error(
                {native_record_definition_mismatch, Module, Name, DefinedNames, FieldNames}
            )
    end.

-spec definition_field_name({atom(), dynamic()} | atom()) -> atom().
definition_field_name({FieldName, _Default}) -> FieldName;
definition_field_name(FieldName) when is_atom(FieldName) -> FieldName.

-else.

-spec is_native_record(Term :: dynamic(), Module :: module(), Name :: atom()) -> no_return().
is_native_record(Term, Module, Name) ->
    erlang:error(native_records_not_supported, [Term, Module, Name]).

-spec get(Field :: atom(), Record :: dynamic()) -> no_return().
get(Field, Record) ->
    erlang:error(native_records_not_supported, [Field, Record]).

-spec create(Module :: module(), Name :: atom(), Fields :: [{atom(), dynamic()}]) -> no_return().
create(Module, Name, Fields) ->
    erlang:error(native_records_not_supported, [Module, Name, Fields]).

-endif.
