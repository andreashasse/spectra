-module(native_record_forms_test).

%% Hand-built abstract forms, since native record syntax doesn't parse before
%% OTP 29. test_native_records/ has the tests that use the syntax.

-include_lib("eunit/include/eunit.hrl").

-define(A, 1).
-define(INTEGER, {type, ?A, integer, []}).

field_types_on_remote_record_not_supported_test_() ->
    Remote = remote_record(other, point, [field_type(x)]),
    [
        ?_assertError(
            {not_supported, {native_record_field_types, other, point}},
            type_info([type_form(t, Type)])
        )
     || Type <- [Remote, {type, ?A, list, [Remote]}]
    ].

field_types_on_imported_record_not_supported_test() ->
    ?assertError(
        {not_supported, {native_record_field_types, other, point}},
        type_info([
            {attribute, ?A, import_record, {other, [point]}},
            type_form(t, {type, ?A, record, [{atom, ?A, point}, field_type(x)]})
        ])
    ).

record_type_defined_by_module_test() ->
    TypeInfo = type_info([
        type_form(record, ?INTEGER),
        type_form(t, {type, ?A, list, [{type, ?A, record, []}]})
    ]),
    ?assertEqual({ok, [1]}, spectra:decode(json, TypeInfo, t, [1], [pre_decoded])).

builtin_record_type_not_supported_test() ->
    TypeInfo = type_info([type_form(t, {type, ?A, record, []})]),
    ?assertError({type_not_supported, _}, spectra:decode(json, TypeInfo, t, 1, [pre_decoded])).

-if(?OTP_RELEASE < 29).

compiled_on_older_otp_test() ->
    TypeInfo = type_info([
        {attribute, ?A, native_record,
            {point, [{typed_record_field, {record_field, ?A, {atom, ?A, x}}, ?INTEGER}]}},
        type_form(point, {type, ?A, record, [{atom, ?A, point}]})
    ]),
    Error = {native_records_not_supported, {spectra_compiled_on_otp, ?OTP_RELEASE}},
    ?assertError(Error, spectra:encode(json, TypeInfo, point, {point, 1}, [pre_encoded])),
    ?assertError(
        Error, spectra:decode(json, TypeInfo, point, #{<<"x">> => 1}, [pre_decoded])
    ).

-endif.

type_info(Forms) ->
    spectra_abstract_code:types_in_forms(native_record_forms, Forms).

type_form(Name, Type) ->
    {attribute, ?A, type, {Name, Type, []}}.

remote_record(Module, Name, FieldTypes) ->
    {type, ?A, record, [{tuple, ?A, [{atom, ?A, Module}, {atom, ?A, Name}]} | FieldTypes]}.

field_type(Name) ->
    {type, ?A, field_type, [{atom, ?A, Name}, ?INTEGER]}.
