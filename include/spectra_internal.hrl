-record(sp_simple_type, {
    type :: spectra:simple_types(),
    meta = #{} :: spectra:sp_type_meta()
}).
-record(sp_tuple, {
    fields :: any | [spectra:sp_type()],
    meta = #{} :: spectra:sp_type_meta()
}).
-record(sp_map, {
    fields :: [spectra:map_field()],
    struct_name :: undefined | atom(),
    meta = #{} :: spectra:sp_type_meta()
}).
-record(sp_rec_field, {
    name :: atom(),
    binary_name :: binary(),
    type :: spectra:sp_type(),
    default = undefined :: undefined | {value, term()},
    %% Reset to `dynamic` when replacing `type`; stale values silently produce wrong JSON.
    missing = dynamic :: spectra_type:missing_info()
}).
-record(sp_rec, {
    name :: atom(),
    fields :: [#sp_rec_field{}],
    arity :: pos_integer(),
    meta = #{} :: spectra:sp_type_meta()
}).
-record(sp_type_with_variables, {
    type :: spectra:sp_type(),
    vars :: [atom()],
    meta = #{} :: spectra:sp_type_meta()
}).
-record(sp_function, {
    args :: any | [spectra:sp_type()],
    return :: spectra:sp_type(),
    meta = #{} :: spectra:sp_type_meta()
}).
-record(sp_union, {
    types :: [spectra:sp_type()],
    meta = #{} :: spectra:sp_type_meta()
}).
-record(sp_literal, {
    value :: spectra:literal_value(),
    binary_value :: binary(),
    meta = #{} :: spectra:sp_type_meta()
}).
-record(sp_rec_ref, {
    record_name :: spectra:user_type_name(),
    field_types :: [spectra:record_field_arg()],
    meta = #{} :: spectra:sp_type_meta()
}).
-record(sp_remote_type, {
    mfargs :: {module(), atom(), [spectra:sp_type()]},
    arity :: arity(),
    meta = #{} :: spectra:sp_type_meta()
}).
-record(sp_maybe_improper_list, {
    elements :: spectra:sp_type(),
    tail :: spectra:sp_type(),
    meta = #{} :: spectra:sp_type_meta()
}).
-record(sp_nonempty_improper_list, {
    elements :: spectra:sp_type(),
    tail :: spectra:sp_type(),
    meta = #{} :: spectra:sp_type_meta()
}).
-record(sp_user_type_ref, {
    type_name :: spectra:user_type_name(),
    variables :: [spectra:sp_type()],
    arity :: arity(),
    meta = #{} :: spectra:sp_type_meta()
}).
-record(sp_var, {
    name :: atom(),
    meta = #{} :: spectra:sp_type_meta()
}).
-record(sp_range, {
    type :: integer,
    lower_bound :: integer(),
    upper_bound :: integer(),
    meta = #{} :: spectra:sp_type_meta()
}).
-record(sp_list, {
    type :: spectra:sp_type(),
    meta = #{} :: spectra:sp_type_meta()
}).
-record(sp_nonempty_list, {
    type :: spectra:sp_type(),
    meta = #{} :: spectra:sp_type_meta()
}).
-record(sp_function_spec, {
    args :: [spectra:sp_type()],
    return :: spectra:sp_type(),
    meta = #{} :: spectra:sp_function_spec_meta()
}).
-record(literal_map_field, {
    kind :: assoc | exact,
    name :: atom() | integer(),
    binary_name :: binary(),
    val_type :: spectra:sp_type(),
    %% Reset to `dynamic` when replacing `val_type`; stale values silently produce wrong JSON.
    missing = dynamic :: spectra_type:missing_info()
}).
-record(typed_map_field, {
    kind :: assoc | exact,
    key_type :: spectra:sp_type(),
    val_type :: spectra:sp_type(),
    %% Reset to `dynamic` when replacing `val_type`; stale values silently produce wrong JSON.
    missing = dynamic :: spectra_type:missing_info()
}).
%% Runtime configuration snapshot — read once at the spectra.erl entry point and
%% threaded through all format modules to avoid repeated application:get_env calls.
-record(sp_config, {
    module_types_cache = local :: spectra:module_types_cache(),
    codecs = #{} :: #{spectra:codec_key() => module()},
    nil_fields = omit_or_null :: spectra:nil_fields(),
    float_decoding = allow_integers :: spectra:float_decoding(),
    quoted_booleans = reject :: spectra:quoted_booleans(),
    unknown_fields = ignore :: spectra:unknown_fields(),
    field_case = none :: spectra:field_case(),
    %% false for an OpenAPI parameter or header, whose value is never JSON null:
    %% a union with the missing value then gets the schema of its other members.
    missing_value_as_null = true :: boolean()
}).

%% New structured type information
-record(type_info, {
    module :: module(),
    types = #{} :: #{spectra_type_info:type_key() => spectra:sp_type()},
    records = #{} :: #{atom() => #sp_rec{}},
    functions = #{} :: #{spectra_type_info:function_key() => [#sp_function_spec{}]},
    implements_codec = false :: boolean(),
    field_case = none :: spectra:field_case()
}).
