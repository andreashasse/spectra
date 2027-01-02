-module(spectra).

-moduledoc """
Public API for type-safe encoding, decoding, and JSON Schema generation.

Encodes and decodes Erlang terms against Erlang types and records extracted
from BEAM `debug_info` (or injected by `spectra_transform`), and generates
JSON Schema (draft 2020-12) documents for those types.

Supported formats are `json`, `binary_string`, and `string` for
`encode/4,5` and `decode/4,5`, and `json_schema` for `schema/3,4`.
See `spectra_openapi` for OpenAPI 3.1 document generation and `spectra_codec`
for extending spectra with custom codecs.
""".

-export([
    decode/4, decode/5, encode/4, encode/5, schema/3, schema/4, get_config/0, format_error/2
]).

-ignore_xref([
    decode/4, decode/5, encode/4, encode/5, schema/3, schema/4, get_config/0, format_error/2
]).

-include("../include/spectra.hrl").
-include("../include/spectra_internal.hrl").

-type sp_config() :: #sp_config{}.
-type type_info() :: spectra_type_info:type_info().
-type var_type() :: {VarName :: atom(), sp_type()}.
-type user_type_name() :: atom().
-type record_field_arg() :: {FieldName :: atom(), sp_type()}.
-type type_doc() :: #{
    title => binary(),
    description => binary(),
    deprecated => boolean(),
    examples => [dynamic()],
    examples_function => {module(), atom(), [term()]}
}.

-type function_doc() :: #{
    summary => binary(),
    description => binary(),
    deprecated => boolean(),
    tags => [binary()]
}.

-type discriminator_mapping_target() ::
    atom()
    | sp_type_reference()
    | {module(), atom()}
    | {module(), sp_type_reference()}.
-type discriminator_source() ::
    field
    | record_name
    | struct_name
    | #{binary() => discriminator_mapping_target()}.
-type discriminator() :: #{
    property := binary(),
    source := discriminator_source()
}.

-type sp_type_meta() :: #{
    doc => type_doc(),
    name => sp_type_reference(),
    parameters => term(),
    only => [atom()],
    field_aliases => #{atom() | integer() => binary()},
    field_case => field_case(),
    duplicate_json_name => binary(),
    discriminator => discriminator(),
    component_name => binary()
}.

-type sp_function_spec_meta() :: #{
    doc => function_doc()
}.

-doc """
Internal representation of an Erlang type extracted by `spectra_abstract_code`.

Each record variant corresponds to a built-in, compound, literal, record,
variable, or reference type node carried through encoding, decoding, and
schema generation.
""".
%% iolist and iodata are aliases, but are so complex, so it is easier to handle them as separate types
-type sp_type() ::
    #sp_simple_type{}
    | #sp_rec_ref{}
    | #sp_user_type_ref{}
    | #sp_var{}
    | #sp_map{}
    | #sp_rec{}
    | #sp_tuple{}
    | #sp_type_with_variables{}
    | #sp_function{}
    | #sp_union{}
    | #sp_literal{}
    | #sp_range{}
    | #sp_list{}
    | #sp_nonempty_list{}
    | #sp_maybe_improper_list{}
    | #sp_nonempty_improper_list{}
    | #sp_remote_type{}.
-type map_field() :: #literal_map_field{} | #typed_map_field{}.
-type sp_type_reference() ::
    {type, Name :: atom(), Arity :: arity()} | {record, Name :: atom()}.
-type error() :: #sp_error{}.
-type sp_type_or_ref() :: sp_type() | sp_type_reference().
-type sp_function_spec() :: #sp_function_spec{}.
%undefined in erlang, nil in elixir
-type missing_value() :: undefined | nil.
-type literal_value() :: integer() | atom() | [].
-type record_field() :: #sp_rec_field{}.
-type decode_option() ::
    pre_decoded
    | {pre_decoded, boolean()}
    | {float_decoding, float_decoding()}
    | {quoted_booleans, quoted_booleans()}
    | {unknown_fields, unknown_fields()}.
-type encode_option() :: pre_encoded | {pre_encoded, boolean()} | {nil_fields, omit | null}.
-type schema_option() ::
    pre_encoded | {pre_encoded, boolean()} | {unknown_fields, unknown_fields()}.
-type codec_key() :: {module(), sp_type_reference()}.
-type module_types_cache() :: persistent | local | none.
-doc """
How a field whose type can be missing (`T | undefined`, `T | nil`) is handled
when its value is the missing marker. Set it with `{spectra, [{nil_fields, Value}]}`.

- `omit_or_null` (the default): the schema leaves the field out of `required`
  and allows `null` for it. Encoding leaves the field out, unless the
  `encode/5` call passes `{nil_fields, null}`, which writes it as `null`.
- `omit`: the schema leaves the field out of `required` and does not allow
  `null`. Encoding leaves the field out. Passing `{nil_fields, null}` to
  `encode/5` raises `badarg`.
- `null`: the schema lists the field in `required` and allows `null`.
  Encoding writes the field as `null`. Passing `{nil_fields, omit}` to
  `encode/5` raises `badarg`.

A per-call `{nil_fields, Value}` that equals the setting is always allowed.
A whole value whose type can be missing encodes the missing value as `null`;
its schema allows `null` unless the setting is `omit`.
""".
-type nil_fields() :: omit_or_null | omit | null.
-doc """
How decoding handles whole numbers for `float()`, in all formats. Set it with
`{spectra, [{float_decoding, Value}]}` or per call via `decode/5`.

- `allow_integers` (the default): whole numbers (such as `1`)
  are accepted for `float()` and converted with `float/1`, matching the
  generated JSON Schema (`{"type": "number", "format": "float"}`). Because
  union members are tried in declaration order, a `float()` branch (or
  record/map with `float()` fields) appearing before an integer branch will
  match whole numbers as floats. Integers outside IEEE-754 float range still
  return a `type_mismatch` error.
- `strict`: `float()` only accepts numbers with a decimal point or an exponent
  and rejects whole numbers with `type_mismatch`.

Encoding `float()` always requires an Erlang float regardless of this setting.
""".
-type float_decoding() :: allow_integers | strict.
-doc """
How decoding JSON handles the strings `"true"` and `"false"` for `boolean()` and
the literal types `true` and `false`. Set it with
`{spectra, [{quoted_booleans, Value}]}` or per call via `decode/5`.

- `reject` (the default): only JSON booleans are accepted.
- `accept`: the strings `"true"` and `"false"` are also accepted. Because union
  members are tried in declaration order, `boolean() | binary()` decodes
  `"true"` as `true`, and `binary() | boolean()` decodes it as `<<"true">>`.

Encoding always writes JSON booleans, and schemas do not list the strings.
""".
-type quoted_booleans() :: accept | reject.
-doc """
How unknown object keys are handled when decoding JSON objects and generating
JSON Schemas / OpenAPI schemas. Set it with `{spectra, [{unknown_fields, Value}]}`,
or override per call with `{unknown_fields, Value}` on `decode/5` and `schema/4`.

- `ignore` (the default): extra keys are ignored when decoding, and records,
  literal-only maps, and structs omit `additionalProperties` in their schemas.
- `reject`: extra keys fail decoding with `#sp_error{type = unknown_field}`
  whose `location` carries the binary key, and records, literal-only maps, and
  structs emit `"additionalProperties": false` in their schemas.

Maps with typed fields keep their value-schema `additionalProperties`. Under
`reject`, decoding also rejects any key that matches no literal or typed field
(including, for `#{atom() => T}`, keys that are not existing atoms, which JSON
Schema cannot express). OpenAPI generation follows the application setting.
""".
-type unknown_fields() :: ignore | reject.
-doc """
Naming policy applied to atom field names in records and maps. Set it per type
or record with `-spectra(#{field_case => Value})`, or as an application setting
with `{spectra, [{field_case, Value}]}`.

- `none` (the default): field names stay `atom_to_binary(Name, utf8)` unchanged.
  Setting `field_case => none` on a type or record opts it out of an app-env
  `camel` setting.
- `camel`: converts snake_case atom field names to camelCase (for example
  `user_id` to `<<"userId">>`), preserving leading/trailing underscores and
  leaving integer keys unchanged. Explicit `field_aliases` always win over
  `field_case`.

Precedence is `field_aliases > per-type field_case > app-env field_case > none`.
With `module_types_cache = persistent`, app-env `field_case` and direct
`-record(...)` or `-type t() :: #{...}` annotations compute field names once
on cache fill or extraction. Annotating a type or record reference alias (such
as `-type user() :: #user{}`) re-applies `field_case` when the reference is
resolved. A `type_info()` passed directly is transformed on each call when the
setting is `camel`, unless it is already prepared. Treat the app-env `field_case` setting
as boot-time configuration, because changing it at runtime replaces
`persistent_term` entries.
""".
-type field_case() :: none | camel.
-type binary_string_decode_opts() :: map().
-type binary_string_encode_opts() :: map().
-doc """
Return type for codec `encode/6` callbacks. See `spectra_codec`.
""".
-type codec_encode_result() :: {ok, dynamic()} | {error, [error()]} | continue.
-doc """
Return type for codec `decode/6` callbacks. See `spectra_codec`.
""".
-type codec_decode_result() :: {ok, dynamic()} | {error, [error()]} | continue.
%% Internal type definitions moved from spectra_internal.hrl

-type simple_types() ::
    string
    | nonempty_string
    | integer
    | non_neg_integer
    | neg_integer
    | pos_integer
    | float
    | number
    | boolean
    | binary
    | nonempty_binary
    | bitstring
    | nonempty_bitstring
    | atom
    | term
    | reference
    | pid
    | port
    | iolist
    | iodata
    | none
    | map.

-export_type([
    sp_type/0,
    sp_type_reference/0,
    sp_type_or_ref/0,
    var_type/0,
    type_info/0,
    type_doc/0,
    function_doc/0,
    sp_type_meta/0,
    discriminator/0,
    discriminator_source/0,
    discriminator_mapping_target/0,
    sp_function_spec_meta/0,
    record_field_arg/0,
    error/0,
    map_field/0,
    user_type_name/0,
    sp_function_spec/0,
    missing_value/0,
    simple_types/0,
    literal_value/0,
    record_field/0,
    decode_option/0,
    encode_option/0,
    binary_string_decode_opts/0,
    binary_string_encode_opts/0,
    codec_encode_result/0,
    codec_decode_result/0,
    codec_key/0,
    module_types_cache/0,
    nil_fields/0,
    float_decoding/0,
    quoted_booleans/0,
    unknown_fields/0,
    field_case/0,
    schema_option/0,
    sp_config/0
]).

-doc """
Decodes data from the specified format into an Erlang term based on type information.

The function validates the decoded data against the type specification and returns
an error if the data doesn't match the expected type.

### Example:

```
-module(my_module).
-type user_id() :: pos_integer().
-type status() :: active | inactive | pending.
-record(user, {id :: user_id(), name :: binary(), age :: integer(), status :: status()}).

1> spectra:decode(json, my_module, user_id, <<"123">>).
{ok, 123}

2> spectra:decode(json, my_module, user, <<"{\"id\":42,\"name\":\"Bob\",\"age\":25, \"status\":\"active\"}">>).
{ok, #user{id = 42, name = <<"Bob">>, age = 25, status = active}}

3> spectra:decode(binary_string, my_module, status, <<"active">>).
{ok, active}

4> spectra:decode(json, my_module, user_id, <<"\"not_a_number\"">>).
{error, [#sp_error{type = type_mismatch, ...}]}
```
""".
-spec decode(
    Format :: atom(),
    ModuleOrTypeinfo :: module() | type_info(),
    TypeOrRef :: atom() | sp_type_or_ref(),
    Data :: dynamic()
) ->
    {ok, dynamic()} | {error, [error()]}.
decode(Format, ModuleOrTypeinfo, TypeOrRef, Data) ->
    decode(Format, ModuleOrTypeinfo, TypeOrRef, Data, []).

-doc """
Decodes data from the specified format into an Erlang term based on type information.

Accepts an options list. Supported options:
- `pre_decoded`: The input is already a decoded term (e.g. a JSON map from a web framework).
  Skips the deserialization step and passes the value directly to the type decoder.
- `{float_decoding, allow_integers | strict}`: How decoding handles whole
  numbers for `float()` for this call only (nested values included). Overrides the
  `float_decoding` application setting (see `t:float_decoding/0`). Raises `badarg`
  when the value is not `allow_integers` or `strict`.
- `{quoted_booleans, accept | reject}`: Whether decoding JSON accepts the strings
  `"true"` and `"false"` as booleans, for this call only. Overrides the
  `quoted_booleans` application setting (see `t:quoted_booleans/0`). Raises
  `badarg` when the value is not `accept` or `reject`.
- `{unknown_fields, ignore | reject}`: Overrides the `unknown_fields` application
  setting for this call only (see `t:unknown_fields/0`). Raises `badarg` when the
  value is not `ignore` or `reject`. The error's stack frame holds the arity
  instead of the arguments, so `Data` is not logged.

### Example:

```
1> DecodedJson = #{<<"id">> => 42, <<"name">> => <<"Bob">>}.
2> spectra:decode(json, my_module, user, DecodedJson, [pre_decoded]).
{ok, #user{id = 42, name = <<"Bob">>}}
```
""".
-spec decode(
    Format :: atom(),
    ModuleOrTypeinfo :: module() | type_info(),
    TypeOrRef :: atom() | sp_type_or_ref(),
    Data :: dynamic(),
    Options :: [decode_option()]
) ->
    {ok, dynamic()} | {error, [error()]}.
decode(Format, ModuleOrTypeInfo, TypeOrRef, Data, Options) ->
    Config =
        case decode_config(get_config(), Options) of
            {ok, DecodeConfig} ->
                DecodeConfig;
            {error, Cause} ->
                erlang:error(badarg, none, [{error_info, #{module => ?MODULE, cause => Cause}}])
        end,
    with_type_info(ModuleOrTypeInfo, Config, fun(TypeInfo) ->
        do_decode(Format, TypeInfo, TypeOrRef, Data, Options, Config)
    end).

-spec decode_config(sp_config(), [decode_option()]) ->
    {ok, sp_config()}
    | {error, {float_decoding | quoted_booleans | unknown_fields, {invalid_option, term()}}}.
decode_config(Config, Options) ->
    maybe
        {ok, Config1} ?= unknown_fields_config(Config, Options),
        {ok, Config2} ?= float_decoding_config(Config1, Options),
        quoted_booleans_config(Config2, Options)
    end.

-spec do_decode(
    Format :: atom(),
    TypeInfo :: type_info(),
    TypeOrRef :: atom() | sp_type_or_ref(),
    Data :: dynamic(),
    Options :: [decode_option()],
    Config :: sp_config()
) ->
    {ok, dynamic()} | {error, [error()]}.
do_decode(Format, TypeInfo, RefAtom, Data, Options, Config) when is_atom(RefAtom) ->
    TypeRef = spectra_util:normalize_type_ref(TypeInfo, RefAtom),
    do_decode(Format, TypeInfo, TypeRef, Data, Options, Config);
do_decode(Format, TypeInfo, {type, _, _} = TypeRef, Data, Options, Config) ->
    SpType = resolve_type_ref(TypeInfo, TypeRef),
    decode_with_codec(Format, TypeInfo, {ok, TypeRef}, SpType, Data, Options, Config);
do_decode(Format, TypeInfo, {record, _} = TypeRef, Data, Options, Config) ->
    SpType = resolve_type_ref(TypeInfo, TypeRef),
    decode_with_codec(Format, TypeInfo, {ok, TypeRef}, SpType, Data, Options, Config);
do_decode(Format, TypeInfo, SpType, Data, Options, Config) ->
    decode_with_codec(
        Format,
        TypeInfo,
        type_ref_from_meta(SpType),
        with_default_field_case(SpType, Config),
        Data,
        Options,
        Config
    ).

-spec decode_with_codec(
    Format :: atom(),
    TypeInfo :: type_info(),
    MaybeTypeRef :: {ok, sp_type_reference()} | error,
    SpType :: sp_type(),
    Data :: dynamic(),
    Options :: [decode_option()],
    Config :: sp_config()
) ->
    {ok, dynamic()} | {error, [error()]}.
decode_with_codec(Format, TypeInfo, MaybeTypeRef, SpType, Data, Options, Config) ->
    case prepare_decode_input(Format, Data, Options) of
        {ok, PreparedData} ->
            case MaybeTypeRef of
                {ok, TypeRef} ->
                    maybe_codec_decode(Format, TypeInfo, TypeRef, SpType, PreparedData, Config);
                error ->
                    default_decode(Format, TypeInfo, SpType, PreparedData, Config)
            end;
        {error, _} = Err ->
            Err
    end.

-spec prepare_decode_input(
    Format :: atom(),
    Data :: dynamic(),
    Options :: [decode_option()]
) ->
    {ok, dynamic()} | {error, [error()]}.
prepare_decode_input(json, Data, Options) ->
    case proplists:get_value(pre_decoded, Options, false) of
        false when is_binary(Data) ->
            json_decode(Data);
        false ->
            {error, [
                #sp_error{
                    location = [],
                    type = decode_error,
                    ctx = #{
                        value => Data,
                        message => <<"expected binary when pre_decoded option is not set">>
                    }
                }
            ]};
        true ->
            {ok, Data}
    end;
prepare_decode_input(_Format, Data, _Options) ->
    {ok, Data}.

-spec default_decode(
    Format :: atom(),
    TypeInfo :: type_info(),
    Type :: sp_type(),
    Data :: dynamic(),
    Config :: sp_config()
) ->
    {ok, dynamic()} | {error, [error()]}.
default_decode(json, Typeinfo, Type, Data, Config) ->
    spectra_json:from_json(Typeinfo, Type, Data, Config);
default_decode(binary_string, Typeinfo, TypeOrRef, Binary, Config) when
    is_binary(Binary)
->
    spectra_binary_string:from_binary_string(Typeinfo, TypeOrRef, Binary, #{}, Config);
default_decode(string, Typeinfo, TypeOrRef, String, Config) when is_list(String) ->
    spectra_string:from_string(Typeinfo, TypeOrRef, String, Config).

-doc """
Encodes an Erlang term to the specified format based on type information.

The function validates the Erlang term against the type specification before encoding
and returns an error if the data doesn't match the expected type.

### Example:

```
-module(my_module).
-type user_id() :: pos_integer().
-type status() :: active | inactive | pending.
-record(user, {id :: user_id(), name :: binary(), age :: integer(), status :: status()}).

1> spectra:encode(json, my_module, user_id, 123).
{ok, <<"123">>}

2> User = #user{id = 42, name = <<"Bob">>, age = 25, status = active}.
3> spectra:encode(json, my_module, user, User).
{ok, <<"{\"id\":42,\"name\":\"Bob\",\"age\":25, \"status\":\"active\"}">>}

4> spectra:encode(json, my_module, user_id, -5).
{error, [#sp_error{type = type_mismatch, ...}]}
```
""".
-spec encode(
    Format :: atom(),
    ModuleOrTypeinfo :: module() | type_info(),
    TypeOrRef :: atom() | sp_type_or_ref(),
    Data :: dynamic()
) ->
    {ok, dynamic()} | {error, [error()]}.
encode(Format, ModuleOrTypeinfo, TypeOrRef, Data) ->
    encode(Format, ModuleOrTypeinfo, TypeOrRef, Data, []).

-doc """
Encodes an Erlang term to the specified format based on type information.

Accepts an options list. Supported options:
- `pre_encoded`: Skip the final serialization step and return the intermediate
  term instead of bytes. For JSON, this returns a map/list/scalar instead of a binary.
- `{nil_fields, null | omit}`: How to encode a field whose type can be missing
  and whose value is the missing marker, for this call only (nested values
  included). `null` writes it as JSON `null`, `omit` leaves it out. The schema
  does not change, it follows the `nil_fields` application setting (see
  `t:nil_fields/0`), so the option must give output that schema accepts.
  Raises `badarg` when the value is not `null` or `omit`, for `null` when the
  setting is `omit` (the schema does not allow `null`), and for `omit` when
  the setting is `null` (the schema requires the field). The error's stack
  frame holds the arity instead of the arguments, so `Data` is not logged.

### Example:

```
1> spectra:encode(json, my_module, user, #user{id = 42, name = <<"Bob">>}, [pre_encoded]).
{ok, #{<<"id">> => 42, <<"name">> => <<"Bob">>}}
```
""".
-spec encode(
    Format :: atom(),
    ModuleOrTypeinfo :: module() | type_info(),
    TypeOrRef :: atom() | sp_type_or_ref(),
    Data :: dynamic(),
    Options :: [encode_option()]
) ->
    {ok, dynamic()} | {error, [error()]}.
encode(Format, ModuleOrTypeinfo, TypeOrRef, Data, Options) ->
    Config =
        case encode_config(get_config(), Options) of
            {ok, EncodeConfig} ->
                EncodeConfig;
            {error, Cause} ->
                %% The arity stands in for the arguments, so that Data, which
                %% can hold personal data, does not end up in logged stack traces.
                erlang:error(badarg, none, [{error_info, #{module => ?MODULE, cause => Cause}}])
        end,
    with_type_info(ModuleOrTypeinfo, Config, fun(TypeInfo) ->
        do_encode(Format, TypeInfo, TypeOrRef, Data, Options, Config)
    end).

-spec encode_config(sp_config(), [encode_option()]) ->
    {ok, sp_config()} | {error, {nil_fields, term()}}.
encode_config(Config, Options) ->
    case {proplists:get_value(nil_fields, Options), Config#sp_config.nil_fields} of
        {undefined, _} ->
            {ok, Config};
        {null, omit} ->
            {error, {nil_fields, null_with_omit_setting}};
        {omit, null} ->
            {error, {nil_fields, omit_with_null_setting}};
        {Value, _} when Value =:= null; Value =:= omit ->
            {ok, Config#sp_config{nil_fields = Value}};
        {Value, _} ->
            {error, {nil_fields, {invalid_option, Value}}}
    end.

-spec do_encode(
    Format :: atom(),
    TypeInfo :: type_info(),
    TypeOrRef :: atom() | sp_type_or_ref(),
    Data :: dynamic(),
    Options :: [encode_option()],
    Config :: sp_config()
) ->
    {ok, dynamic()} | {error, [error()]}.
do_encode(Format, TypeInfo, TypeAtom, Data, Options, Config) when is_atom(TypeAtom) ->
    TypeRef = spectra_util:normalize_type_ref(TypeInfo, TypeAtom),
    do_encode(Format, TypeInfo, TypeRef, Data, Options, Config);
do_encode(Format, TypeInfo, {type, _, _} = TypeRef, Data, Options, Config) ->
    SpType = resolve_type_ref(TypeInfo, TypeRef),
    encode_with_codec(Format, TypeInfo, {ok, TypeRef}, SpType, Data, Options, Config);
do_encode(Format, TypeInfo, {record, _} = TypeRef, Data, Options, Config) ->
    SpType = resolve_type_ref(TypeInfo, TypeRef),
    encode_with_codec(Format, TypeInfo, {ok, TypeRef}, SpType, Data, Options, Config);
do_encode(Format, TypeInfo, SpType, Data, Options, Config) ->
    encode_with_codec(
        Format,
        TypeInfo,
        type_ref_from_meta(SpType),
        with_default_field_case(SpType, Config),
        Data,
        Options,
        Config
    ).

-spec encode_with_codec(
    Format :: atom(),
    TypeInfo :: type_info(),
    MaybeTypeRef :: {ok, sp_type_reference()} | error,
    SpType :: sp_type(),
    Data :: dynamic(),
    Options :: [encode_option()],
    Config :: sp_config()
) ->
    {ok, dynamic()} | {error, [error()]}.
encode_with_codec(Format, TypeInfo, MaybeTypeRef, SpType, Data, Options, Config) ->
    Result =
        case MaybeTypeRef of
            {ok, TypeRef} ->
                maybe_codec_encode(Format, TypeInfo, TypeRef, SpType, Data, Config);
            error ->
                default_encode(Format, TypeInfo, SpType, Data, Config)
        end,
    finalize_encode(Format, Result, Options).

-spec finalize_encode(
    Format :: atom(),
    Result :: {ok, dynamic()} | {error, [error()]},
    Options :: [encode_option()]
) ->
    {ok, dynamic()} | {error, [error()]}.
finalize_encode(json, {ok, Json}, Options) ->
    case proplists:get_value(pre_encoded, Options, false) of
        false -> {ok, json_encode(Json)};
        true -> {ok, Json}
    end;
finalize_encode(_Format, Result, _Options) ->
    Result.

-spec default_encode(
    Format :: atom(),
    TypeInfo :: type_info(),
    SpType :: sp_type(),
    Data :: dynamic(),
    Config :: sp_config()
) ->
    {ok, dynamic()} | {error, [error()]}.
default_encode(json, Typeinfo, TypeOrRef, Data, Config) ->
    spectra_json:to_json(Typeinfo, TypeOrRef, Data, Config);
default_encode(binary_string, Typeinfo, TypeOrRef, Data, Config) ->
    spectra_binary_string:to_binary_string(Typeinfo, TypeOrRef, Data, #{}, Config);
default_encode(string, Typeinfo, TypeOrRef, Data, Config) ->
    spectra_string:to_string(Typeinfo, TypeOrRef, Data, Config).

-doc """
Generates a schema for the specified type in the given format.

Equivalent to calling schema/4 with an empty options list.

### Example:

```
-module(my_module).
-type user_id() :: pos_integer().
-type status() :: active | inactive | pending.
-record(user, {id :: user_id(), name :: binary(), age :: integer(), status :: status()}).

1> spectra:schema(json_schema, my_module, user).
<<"{\"type\":\"object\",\"properties\":{\"id\":{\"type\":\"integer\"},...}}">>

2> spectra:schema(json_schema, my_module, status).
<<"{\"type\":\"string\",\"enum\":[\"active\",\"inactive\",\"pending\"]}">>

3> spectra:schema(json_schema, my_module, {type, user_id, 0}).
<<"{\"type\":\"integer\",\"minimum\":1}">>
```
""".
-doc #{
    equiv => schema(Format, ModuleOrTypeinfo, TypeOrRef, [])
}.
-spec schema(
    Format :: atom(),
    ModuleOrTypeinfo :: module() | type_info(),
    TypeOrRef :: atom() | sp_type_or_ref()
) ->
    iodata() | dynamic().
schema(Format, ModuleOrTypeinfo, TypeOrRef) ->
    schema(Format, ModuleOrTypeinfo, TypeOrRef, []).

-doc """
Generates a schema for the specified type in the given format.

Accepts an options list. Supported options:
- `pre_encoded`: Skip the final JSON encoding step and return the raw schema map
  instead of encoded `iodata()`. Useful for inspecting or manipulating the schema
  before serialisation.
- `{unknown_fields, ignore | reject}`: Overrides the `unknown_fields` application
  setting for this call only (see `t:unknown_fields/0`). Raises `badarg` when the
  value is not `ignore` or `reject`.

### Example:

```
1> spectra:schema(json_schema, my_module, user, [pre_encoded]).
#{<<"type">> => <<"object">>, <<"properties">> => #{...}}
```
""".
-spec schema(
    Format :: atom(),
    ModuleOrTypeinfo :: module() | type_info(),
    TypeOrRef :: atom() | sp_type_or_ref(),
    Options :: [schema_option()]
) ->
    iodata() | dynamic().
schema(Format, ModuleOrTypeInfo, TypeOrRef, Options) ->
    Config =
        case unknown_fields_config(get_config(), Options) of
            {ok, SchemaConfig} ->
                SchemaConfig;
            {error, Cause} ->
                erlang:error(badarg, none, [{error_info, #{module => ?MODULE, cause => Cause}}])
        end,
    with_type_info(ModuleOrTypeInfo, Config, fun(TypeInfo) ->
        do_schema(Format, TypeInfo, TypeOrRef, Options, Config)
    end).

-spec resolve_type_ref(type_info(), sp_type_reference()) -> sp_type().
resolve_type_ref(TypeInfo, {type, TypeName, TypeArity}) ->
    Type = spectra_type_info:get_type(TypeInfo, TypeName, TypeArity),
    spectra_util:type_replace_vars(TypeInfo, Type, #{});
resolve_type_ref(TypeInfo, {record, RecordName}) ->
    spectra_type_info:get_record(TypeInfo, RecordName).

-spec maybe_codec_schema(atom(), type_info(), sp_type_reference(), sp_type(), sp_config()) ->
    spectra_json_schema:json_schema_object().
maybe_codec_schema(json_schema, TypeInfo, TypeRef, SpType, Config) ->
    spectra_json_schema:to_schema_ref(TypeInfo, TypeRef, SpType, Config);
maybe_codec_schema(Format, TypeInfo, TypeRef, SpType, Config) ->
    Module = spectra_type_info:get_module(TypeInfo),
    case spectra_codec:try_codec_schema(Format, TypeInfo, Module, TypeRef, SpType, Config) of
        continue -> default_schema(Format, TypeInfo, SpType, Config);
        Schema -> Schema
    end.

-spec default_schema(atom(), type_info(), sp_type(), sp_config()) ->
    spectra_json_schema:json_schema_object().
default_schema(json_schema, TypeInfo, SpType, Config) ->
    spectra_json_schema:to_schema(TypeInfo, SpType, Config);
default_schema(Format, _TypeInfo, _SpType, _Config) ->
    erlang:error({unsupported_format, Format}).

-spec finalize_schema(atom(), spectra_json_schema:json_schema(), [schema_option()]) ->
    iodata() | dynamic().
finalize_schema(json_schema, SchemaMap, Options) ->
    case proplists:get_value(pre_encoded, Options, false) of
        true -> SchemaMap;
        false -> json_encode(SchemaMap)
    end;
finalize_schema(Format, _SchemaMap, _Options) ->
    erlang:error({unsupported_format, Format}).

-spec maybe_codec_decode(
    Format :: atom(),
    TypeInfo :: type_info(),
    TypeRef :: sp_type_reference(),
    SpType :: sp_type(),
    Data :: dynamic(),
    Config :: sp_config()
) -> {ok, dynamic()} | {error, [error()]}.
maybe_codec_decode(Format, TypeInfo, TypeRef, SpType, Data, Config) ->
    Module = spectra_type_info:get_module(TypeInfo),
    case
        spectra_codec:try_codec_decode(
            Format,
            TypeInfo,
            Module,
            TypeRef,
            SpType,
            Data,
            Config
        )
    of
        continue -> default_decode(Format, TypeInfo, SpType, Data, Config);
        Result -> Result
    end.

-spec maybe_codec_encode(
    Format :: atom(),
    TypeInfo :: type_info(),
    TypeRef :: sp_type_reference(),
    SpType :: sp_type(),
    Data :: dynamic(),
    Config :: sp_config()
) -> {ok, dynamic()} | {error, [error()]}.
maybe_codec_encode(Format, TypeInfo, TypeRef, SpType, Data, Config) ->
    Module = spectra_type_info:get_module(TypeInfo),
    case
        spectra_codec:try_codec_encode(
            Format,
            TypeInfo,
            Module,
            TypeRef,
            SpType,
            Data,
            Config
        )
    of
        continue -> default_encode(Format, TypeInfo, SpType, Data, Config);
        Result -> Result
    end.

-spec do_schema(atom(), type_info(), atom() | sp_type_or_ref(), [schema_option()], sp_config()) ->
    iodata() | map().
do_schema(Format, TypeInfo, TypeAtom, Options, Config) when is_atom(TypeAtom) ->
    TypeRef = spectra_util:normalize_type_ref(TypeInfo, TypeAtom),
    do_schema(Format, TypeInfo, TypeRef, Options, Config);
do_schema(Format, TypeInfo, {type, _, _} = TypeRef, Options, Config) ->
    do_schema_ref(Format, TypeInfo, TypeRef, Options, Config);
do_schema(Format, TypeInfo, {record, _} = TypeRef, Options, Config) ->
    do_schema_ref(Format, TypeInfo, TypeRef, Options, Config);
do_schema(json_schema, TypeInfo, SpType, Options, Config) ->
    PreparedType = with_default_field_case(SpType, Config),
    SchemaMap =
        case type_ref_from_meta(SpType) of
            {ok, TypeRef} ->
                maybe_codec_schema(json_schema, TypeInfo, TypeRef, PreparedType, Config);
            error ->
                default_schema(json_schema, TypeInfo, PreparedType, Config)
        end,
    finalize_schema(json_schema, spectra_json_schema:add_schema_version(SchemaMap), Options);
do_schema(Format, TypeInfo, SpType, Options, Config) ->
    PreparedType = with_default_field_case(SpType, Config),
    SchemaMap =
        case type_ref_from_meta(SpType) of
            {ok, TypeRef} -> maybe_codec_schema(Format, TypeInfo, TypeRef, PreparedType, Config);
            error -> default_schema(Format, TypeInfo, PreparedType, Config)
        end,
    finalize_schema(Format, SchemaMap, Options).

-spec do_schema_ref(atom(), type_info(), sp_type_reference(), [schema_option()], sp_config()) ->
    iodata() | map().
do_schema_ref(json_schema, TypeInfo, TypeRef, Options, Config) ->
    SpType = resolve_type_ref(TypeInfo, TypeRef),
    SchemaMap = spectra_json_schema:add_schema_version(
        maybe_codec_schema(json_schema, TypeInfo, TypeRef, SpType, Config)
    ),
    finalize_schema(json_schema, SchemaMap, Options);
do_schema_ref(Format, TypeInfo, TypeRef, Options, Config) ->
    SpType = resolve_type_ref(TypeInfo, TypeRef),
    SchemaMap = maybe_codec_schema(Format, TypeInfo, TypeRef, SpType, Config),
    finalize_schema(Format, SchemaMap, Options).

-spec with_default_field_case(sp_type(), sp_config()) -> sp_type().
with_default_field_case(SpType, #sp_config{field_case = FieldCase}) ->
    spectra_abstract_code:apply_default_field_case(SpType, FieldCase).

-spec type_ref_from_meta(sp_type()) -> {ok, sp_type_reference()} | error.
type_ref_from_meta(SpType) ->
    case spectra_type:get_meta(SpType) of
        #{name := TypeRef} -> {ok, TypeRef};
        #{} -> error
    end.

-spec with_type_info(
    module() | type_info(),
    sp_config(),
    fun((type_info()) -> Result)
) -> Result.
with_type_info(ModuleOrTypeInfo, Config, Fun) ->
    try
        spectra_module_types:with_local_cache(Config, fun() ->
            TypeInfo =
                case is_atom(ModuleOrTypeInfo) of
                    true ->
                        spectra_module_types:get(ModuleOrTypeInfo, Config);
                    false ->
                        spectra_abstract_code:apply_default_field_case_to_type_info(
                            ModuleOrTypeInfo, Config#sp_config.field_case
                        )
                end,
            Fun(TypeInfo)
        end)
    catch
        error:{invalid_discriminator, _} = Cause ->
            erlang:error(badarg, none, [{error_info, #{module => ?MODULE, cause => Cause}}])
    end.

-spec unknown_fields_config(sp_config(), [decode_option() | schema_option()]) ->
    {ok, sp_config()} | {error, {unknown_fields, {invalid_option, term()}}}.
unknown_fields_config(Config, Options) ->
    case proplists:get_value(unknown_fields, Options, Config#sp_config.unknown_fields) of
        Value when Value =:= ignore; Value =:= reject ->
            {ok, Config#sp_config{unknown_fields = Value}};
        Value ->
            {error, {unknown_fields, {invalid_option, Value}}}
    end.

-spec float_decoding_config(sp_config(), [decode_option()]) ->
    {ok, sp_config()} | {error, {float_decoding, {invalid_option, term()}}}.
float_decoding_config(Config, Options) ->
    case proplists:get_value(float_decoding, Options, Config#sp_config.float_decoding) of
        Value when Value =:= allow_integers; Value =:= strict ->
            {ok, Config#sp_config{float_decoding = Value}};
        Value ->
            {error, {float_decoding, {invalid_option, Value}}}
    end.

-spec quoted_booleans_config(sp_config(), [decode_option()]) ->
    {ok, sp_config()} | {error, {quoted_booleans, {invalid_option, term()}}}.
quoted_booleans_config(Config, Options) ->
    case proplists:get_value(quoted_booleans, Options, Config#sp_config.quoted_booleans) of
        Value when Value =:= accept; Value =:= reject ->
            {ok, Config#sp_config{quoted_booleans = Value}};
        Value ->
            {error, {quoted_booleans, {invalid_option, Value}}}
    end.

-spec get_config() -> sp_config().
get_config() ->
    #sp_config{
        module_types_cache = valid_module_types_cache(
            application:get_env(spectra, module_types_cache, local)
        ),
        codecs = application:get_env(spectra, codecs, #{}),
        nil_fields = valid_nil_fields(application:get_env(spectra, nil_fields, omit_or_null)),
        float_decoding = valid_float_decoding(
            application:get_env(spectra, float_decoding, allow_integers)
        ),
        quoted_booleans = valid_quoted_booleans(
            application:get_env(spectra, quoted_booleans, reject)
        ),
        unknown_fields = valid_unknown_fields(application:get_env(spectra, unknown_fields, ignore)),
        field_case = valid_field_case(application:get_env(spectra, field_case, none))
    }.

-spec valid_module_types_cache(term()) -> module_types_cache().
valid_module_types_cache(persistent) -> persistent;
valid_module_types_cache(local) -> local;
valid_module_types_cache(none) -> none;
valid_module_types_cache(Value) -> erlang:error({invalid_config, module_types_cache, Value}).

-spec valid_nil_fields(term()) -> nil_fields().
valid_nil_fields(omit_or_null) -> omit_or_null;
valid_nil_fields(omit) -> omit;
valid_nil_fields(null) -> null;
valid_nil_fields(Value) -> erlang:error({invalid_config, nil_fields, Value}).

-spec valid_float_decoding(term()) -> float_decoding().
valid_float_decoding(allow_integers) -> allow_integers;
valid_float_decoding(strict) -> strict;
valid_float_decoding(Value) -> erlang:error({invalid_config, float_decoding, Value}).

-spec valid_quoted_booleans(term()) -> quoted_booleans().
valid_quoted_booleans(accept) -> accept;
valid_quoted_booleans(reject) -> reject;
valid_quoted_booleans(Value) -> erlang:error({invalid_config, quoted_booleans, Value}).

-spec valid_unknown_fields(term()) -> unknown_fields().
valid_unknown_fields(ignore) -> ignore;
valid_unknown_fields(reject) -> reject;
valid_unknown_fields(Value) -> erlang:error({invalid_config, unknown_fields, Value}).

-spec valid_field_case(term()) -> field_case().
valid_field_case(none) -> none;
valid_field_case(camel) -> camel;
valid_field_case(Value) -> erlang:error({invalid_config, field_case, Value}).

-doc """
Formats the `badarg` errors raised by `encode/5` for an invalid `nil_fields`
option, by `decode/5` for an invalid `float_decoding` or `quoted_booleans`
option, and by `decode/5` and `schema/4` for an invalid `unknown_fields` option.
Also formats the `badarg` that all three raise for an invalid discriminated union.
Called by `erl_error` and by Elixir to build the error message.
""".
-spec format_error(Reason :: term(), StackTrace :: erlang:stacktrace()) ->
    #{pos_integer() | general => unicode:chardata()}.
format_error(badarg, [{_M, _F, Arity, Info} | _]) when is_integer(Arity), Arity > 0 ->
    #{cause := Cause} = proplists:get_value(error_info, Info),
    case Cause of
        {invalid_discriminator, Reason} ->
            #{general => spectra_discriminator:format_reason(Reason)};
        _ ->
            #{Arity => format_cause(Cause)}
    end.

-spec format_cause({nil_fields | float_decoding | quoted_booleans | unknown_fields, term()}) ->
    unicode:chardata().
format_cause({nil_fields, null_with_omit_setting}) ->
    <<
        "{nil_fields, null} is not allowed when the nil_fields setting is omit, "
        "because that schema does not allow null"
    >>;
format_cause({nil_fields, omit_with_null_setting}) ->
    <<
        "{nil_fields, omit} is not allowed when the nil_fields setting is null, "
        "because that schema requires the fields that would be left out"
    >>;
format_cause({nil_fields, {invalid_option, Value}}) ->
    io_lib:format("the nil_fields option must be null or omit, got: ~tp", [Value]);
format_cause({float_decoding, {invalid_option, Value}}) ->
    io_lib:format(
        "the float_decoding option must be allow_integers or strict, got: ~tp", [Value]
    );
format_cause({quoted_booleans, {invalid_option, Value}}) ->
    io_lib:format("the quoted_booleans option must be accept or reject, got: ~tp", [Value]);
format_cause({unknown_fields, {invalid_option, Value}}) ->
    io_lib:format("the unknown_fields option must be ignore or reject, got: ~tp", [Value]).

%% Elixir's nil is JSON null, also inside term() values and codec output.
-spec json_encode(json:encode_value()) -> iodata().
json_encode(Json) ->
    json:encode(Json, fun
        (nil, _Encode) -> <<"null">>;
        (Value, Encode) -> json:encode_value(Value, Encode)
    end).

json_decode(Binary) ->
    try
        {ok, json:decode(Binary)}
    catch
        ErrType:Reason ->
            {error, [
                #sp_error{
                    location = [],
                    type = decode_error,
                    ctx = #{err_type => ErrType, err_reason => Reason}
                }
            ]}
    end.
