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
    default = undefined :: undefined | {value, term()}
}).
-record(sp_rec, {
    name :: atom(),
    fields :: [#sp_rec_field{}],
    arity :: pos_integer(),
    %% undefined for a tuple record; for a native record (OTP 29+), the module that defines it.
    native_module = undefined :: undefined | module(),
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
    %% undefined for a record in the module being resolved; set for a remote
    %% native record reference (`#mod:name{}`) or an imported native record.
    module = undefined :: undefined | module(),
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
    val_type :: spectra:sp_type()
}).
-record(typed_map_field, {
    kind :: assoc | exact,
    key_type :: spectra:sp_type(),
    val_type :: spectra:sp_type()
}).
%% Runtime configuration snapshot — read once at the spectra.erl entry point and
%% threaded through all format modules to avoid repeated application:get_env calls.
-record(sp_config, {
    module_types_cache = local :: spectra:module_types_cache(),
    codecs = #{} :: #{spectra:codec_key() => module()},
    nil_fields = omit_or_null :: spectra:nil_fields(),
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
    implements_codec = false :: boolean()
}).
