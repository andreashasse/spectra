# Spectra

A data validation library for Erlang inspired by Pydantic.
Spectra provides type-safe data serialization and deserialization for Erlang records and types. Currently the focus is on JSON.

- **Type-safe conversion**: Convert typed Erlang values to/from external formats such as JSON, making sure the data conforms to the type.
- **OpenAPI documentation**: Generate OpenAPI 3.1 specifications from your type definitions
- **Detailed errors**: Get error messages with location information when validation fails
- **Support for complex scenarios**: Handles unions, records, atoms, nested structures, ...


## Installation and Requirements

**Requires Erlang/OTP 27 or later** - Spectra uses the native `json` module introduced in OTP 27.

Add spectra to your rebar.config dependencies:

```erlang
{deps, [
    {spectra, "~> 0.17.2"}
]}.
```

By default, spectra reads type information from `debug_info` in compiled BEAM files. Rebar3 enables `debug_info` by default in development profiles. See [Running without `debug_info`](#running-without-debug_info) if you need to strip it in production.

### Running without `debug_info`

Some release tools strip `debug_info` from BEAM files to reduce binary size. If you cannot keep `debug_info`, you must compensate for every module whose types you encode or decode:

1. **Your own modules** — add `-compile({parse_transform, spectra_transform}).` to each module. This injects `__spectra_type_info__/0` at compile time, embedding the type information directly into the module so it survives stripping. See the [Parse Transform](#parse-transform-no-debug_info-required) section for details.

2. **Dependency and OTP modules** — write a [custom codec](#custom-codecs) for every type from those modules that you encode or decode, and register it via `{spectra, [{codecs, ...}]}` in your sys.config.

If any type is encountered that has neither `debug_info` nor a registered codec, spectra will raise a configuration error at runtime.

## Data (de)serialization and schemas

Here's how to use spectra for JSON serialization and deserialization:

```erlang
-module(user).

-export([from_json/1, to_json/1, json_schema/0]).

-record(user, {name, age, role}).

-type role() :: admin | member.
-type user() :: #user{
    name :: binary(),
    age :: non_neg_integer(),
    role :: role()
}.

-spec from_json(binary()) -> {ok, user()} | {error, [spectra:error()]}.
from_json(Json) ->
    spectra:decode(json, ?MODULE, user, Json).

-spec to_json(user()) -> {ok, iodata()} | {error, [spectra:error()]}.
to_json(User) ->
    spectra:encode(json, ?MODULE, user, User).

-spec json_schema() -> iodata().
json_schema() ->
    spectra:schema(json_schema, ?MODULE, user).
```

### Using the user module in the shell

```erlang
%% Compile the user module (note: You need debug info)
c("user.erl", [debug_info]).

%% Load the record defs into the shell.
rr(user).

User = #user{name = <<"Alice">>, age = 30, role = admin}.

{ok, JsonIO} = user:to_json(User).
Json = iolist_to_binary(JsonIO).
{ok, User} = user:from_json(Json).
iolist_to_binary(user:json_schema()).
```

### Data Serialization API

These are the main functions for JSON serialization and deserialization:

```erlang
spectra:encode(Format, Module, Type, Value) ->
    {ok, iodata()} | {error, [spectra:error()]}.
spectra:decode(Format, Module, Type, JsonBinary) ->
    {ok, Value} | {error, [spectra:error()]}.

```

Where:
- `Format` is `json`, `binary_string`, or `string`
- `Module` is the module where the type/record is defined (or a `type_info()` for advanced usage)
- `Type` is either:
  - an atom: spectra will look for a type of arity 0 or a record with that name
  - `{type, TypeName, Arity}` for user-defined types (e.g., `{type, my_type, 0}`)
  - `{record, RecordName}` for records (e.g., `{record, user}`)
  - a `spectra:sp_type()` directly, for advanced usage (e.g. when you have already resolved the type via `spectra_abstract_code`)

The `binary_string` and `string` formats decode a single value from a binary or string — useful for query parameters and path variables:

```erlang
-type role() :: admin | member.
-type page() :: 1..100.

spectra:decode(binary_string, ?MODULE, role, <<"admin">>).
%% => {ok, admin}

spectra:decode(binary_string, ?MODULE, page, <<"5">>).
%% => {ok, 5}
```

They also enforce `type_parameters` string constraints (`min_length`, `max_length`, `pattern`) and raise `{type_not_supported, Type}` for composite types (maps, records, lists, tuples, functions, improper lists).

### Schema API

```erlang
spectra:schema(Format, Module, Type) -> Schema :: iodata().
spectra:schema(Format, Module, Type, Options) -> Schema :: iodata() | map().
```

Where `Format` is `json_schema`. The `Module` and `Type` arguments are the same as above.

### Options

All three functions accept an optional `Options` list as the last argument. `encode` also accepts `{nil_fields, null | omit}` (see [Encoding missing values as `null`](#encoding-missing-values-as-null)), `decode` accepts `{float_decoding, allow_integers | strict}` (see [Decoding `float()`](#decoding-float)), and `decode` and `schema` accept `{unknown_fields, ignore | reject}` (see [Extra Fields in JSON (Deserialization)](#extra-fields-in-json-deserialization)). Two options skip the outer serialization layer — useful when integrating with a web framework that handles JSON encoding/decoding:

| Option | Function | Effect |
|--------|----------|--------|
| `pre_decoded` | `decode` | Input is already a parsed term — skips `json:decode/1` |
| `pre_encoded` | `encode`, `schema` | Returns a term instead of `iodata()` — skips `json:encode/1` |

```erlang
%% Input already decoded by a web framework
{ok, User} = spectra:decode(json, my_module, user, DecodedJson, [pre_decoded]),

%% Get a term instead of iodata
{ok, JsonTerm} = spectra:encode(json, my_module, user, User, [pre_encoded]),
SchemaMap = spectra:schema(json_schema, my_module, user, [pre_encoded]).
```

## Custom Codecs

Custom codecs let you override how spectra encodes, decodes, and generates schemas for specific types. Eg, the JSON format differ from their Erlang structure (e.g. a `{X, Y}` tuple serialised as a `[X, Y]` array)

### Implementing a Codec

Implement the `spectra_codec` behaviour in your module. Codec callbacks receive a type reference: `{type, Name, Arity}` for named types (declared with `-type name() :: ...`) and `{record, Name}` for records. Return `continue` for any type reference your codec does not own — spectra falls through to its default structural encoder/decoder.

```erlang
-module(my_geo_codec).
-behaviour(spectra_codec).

-export([encode/6, decode/6, schema/5]).

%% point() is an opaque type: {X, Y} tuple serialised as a JSON [X, Y] array.
-type point() :: {float(), float()}.
-export_type([point/0]).

encode(json, _CallerTypeInfo, {type, point, 0}, _TargetType, {X, Y}, _Config) when is_number(X), is_number(Y) ->
    {ok, [X, Y]};
encode(json, _CallerTypeInfo, {type, point, 0}, _TargetType, Data, _Config) ->
    {error, [sp_error:type_mismatch({type, point, 0}, Data)]};
encode(_Format, _CallerTypeInfo, _TargetTypeRef, _TargetType, _Data, _Config) ->
    continue.

decode(json, _CallerTypeInfo, {type, point, 0}, _TargetType, [X, Y], _Config) when is_number(X), is_number(Y) ->
    {ok, {X, Y}};
decode(json, _CallerTypeInfo, {type, point, 0}, _TargetType, Data, _Config) ->
    {error, [sp_error:type_mismatch({type, point, 0}, Data)]};
decode(_Format, _CallerTypeInfo, _TargetTypeRef, _TargetType, _Input, _Config) ->
    continue.

schema(json_schema, _CallerTypeInfo, {type, point, 0}, _TargetType, _Config) ->
    #{type => <<"array">>, items => #{type => <<"number">>}, minItems => 2, maxItems => 2};
schema(_Format, _CallerTypeInfo, _TargetTypeRef, _TargetType, _Config) ->
    continue.
```

For types your codec owns, return `{error, [sp_error:type_mismatch(TypeRef, Data)]}` when the data does not match — this allows spectra to correctly handle union types like `point() | undefined` by trying the next alternative instead of crashing on structural encoding of an opaque type.

The `schema/5` callback is optional — you do not need to export it if you only support formats that don't have a schema. However, generating a JSON Schema (including literal-union enum checks) for a type whose codec omits `schema/5` raises `{schema_not_implemented, Codec, TypeRef}`, and a codec without `schema/5` cannot be used in a module with discriminated union members.

### Types in the Same Module (No Configuration)

If a module declares `-behaviour(spectra_codec)`, spectra automatically uses it as the codec for all named types defined in that module — no application environment configuration required. The `my_geo_codec` example above works this way: `point()` is defined in the same module that implements the behaviour.

### Types from Other Modules (App Environment)

To use a codec for a named type defined in another module (e.g., from a dependency), register it in the application environment:

```erlang
%% sys.config
{spectra, [
    {codecs, #{
        {calendar, {type, datetime, 0}} => my_datetime_codec
    }}
]}
```

The key is a `spectra:codec_key()` — a `{Module, TypeRef}` tuple identifying the type's owning module. `TypeRef` can be:
- `{type, TypeName, Arity}` for user-defined types (e.g., `{calendar, {type, datetime, 0}}`)
- `{record, RecordName}` for records (e.g., `{my_module, {record, my_record}}`)

Alternatively, if the other module itself implements `-behaviour(spectra_codec)`, spectra automatically uses it as the codec for all types defined in that module — no app environment entry is required. This applies to third-party modules that have adopted the `spectra_codec` behaviour themselves.

### The `TargetType` Argument

The `TargetType` argument (4th position) is the type node from the traversal at the point where the codec was invoked. For generic types (`#sp_user_type_ref{}` / `#sp_remote_type{}`), this node carries the **concrete type-variable bindings**. Call `spectra_type:type_args/1` to extract them. For a field typed as `dict:dict(binary(), integer())` the codec receives the remote-type node and can extract `[BinaryType, IntegerType]` to recursively encode/decode keys and values.

Values supplied via `-spectra(#{type_parameters => ...})` are **not** propagated onto reference nodes (`#sp_user_type_ref{}` / `#sp_remote_type{}`), so `spectra_type:parameters(TargetType)` returns `undefined` during mid-traversal dispatch. It only returns the configured value when `TargetType` is the resolved type definition (when invoked directly from `spectra:encode/decode/schema`). Conversely, `spectra_type:type_args/1` returns `[]` on those direct top-level calls.

See [`spectra_dict_codec`](src/spectra_dict_codec.erl) for a complete example of a codec that uses `spectra_type:type_args/1` to handle a parameterised type.

## Built-in Codecs

Spectra ships with opt-in codecs for common OTP types. None are active by default — register them in the application environment.

### spectra_dict_codec

Encodes `dict:dict(Key, Value)` as a JSON object. Keys must encode to binary strings when encoding to JSON. `Key` and `Value` types are resolved from the type-variable bindings at each usage site. Non-dict values return a `type_mismatch` error on encode, and value encode/decode errors preserve key paths in `#sp_error.location`.

```erlang
{spectra, [
    {codecs, #{
        {dict, {type, dict, 2}} => spectra_dict_codec
    }}
]}
```

```erlang
-type word_counts() :: dict:dict(binary(), non_neg_integer()).

D = dict:from_list([{<<"hello">>, 3}, {<<"world">>, 1}]),
{ok, Json} = spectra:encode(json, my_module, word_counts, D).
%% iolist_to_binary(Json) => <<"{\"hello\":3,\"world\":1}">>

{ok, D2} = spectra:decode(json, my_module, word_counts, iolist_to_binary(Json)).
```

### spectra_calendar_codec

Encodes `calendar:datetime()` and `calendar:date()` as ISO 8601 strings. Register only the types you use:

```erlang
{spectra, [
    {codecs, #{
        {calendar, {type, datetime, 0}} => spectra_calendar_codec,
        {calendar, {type, date, 0}} => spectra_calendar_codec
    }}
]}
```

| Type | JSON representation | JSON Schema format |
|---|---|---|
| `calendar:datetime()` | `"2024-01-15T10:30:00Z"` | `date-time` |
| `calendar:date()` | `"2024-01-15"` | `date` |

`calendar:datetime()` has no timezone — values are treated as UTC. Encoding validates dates, times, and `0..9999` year bounds and always appends `Z`; decoding requires ASCII digits (rejecting leading `+`/`-` signs) and `Z`, rejecting other offsets. If you need full timezone support, use a dedicated datetime library and implement a custom `spectra_codec` for it.

```erlang
-type event() :: #{title => binary(), at => calendar:datetime()}.

{ok, Json} = spectra:encode(json, my_module, event,
    #{title => <<"Party">>, at => {{2024, 1, 15}, {18, 30, 0}}}).
%% iolist_to_binary(Json) => <<"{\"title\":\"Party\",\"at\":\"2024-01-15T18:30:00Z\"}">>
```

## Type Parameters

The `-spectra()` attribute accepts a `type_parameters` key that serves two purposes: it is stored in the type's metadata (readable via `spectra_type:parameters/1` when a codec receives the resolved type definition), and for built-in string/binary types it enables structural constraints — no custom codec required.

### String and Binary Constraints

For `binary()`, `nonempty_binary()`, `string()`, and `nonempty_string()` types you can apply structural constraints directly via `type_parameters` — **no custom codec required**. The value must be a map with any combination of the following keys:

| Key | JSON Schema keyword | Validated at encode/decode? | Notes |
|---|---|---|---|
| `min_length` | `minLength` | yes | Codepoint count (Unicode), not byte count |
| `max_length` | `maxLength` | yes | Codepoint count (Unicode), not byte count |
| `pattern` | `pattern` | yes | Erlang `re` regular expression (PCRE-style syntax; `unicode`/`ucp` enabled for Unicode character properties) |
| `format` | `format` | no | Schema annotation only |

The `pattern` constraint uses PCRE-style syntax and enables `unicode` and `ucp` options for Unicode character properties (e.g., `\w` matches letters beyond ASCII). An invalid or unbalanced regex pattern is a **developer error** and raises `{invalid_string_pattern, Pattern, Reason}` at runtime — this is not a validation error but a bug in the type definition.

```erlang
-spectra(#{type_parameters => #{min_length => 2, max_length => 64}}).
-type username() :: binary().

-spectra(#{type_parameters => #{pattern => <<"^[a-z0-9_]+$">>, format => <<"hostname">>}}).
-type slug() :: binary().
```

Decoding enforces the constraints and returns a validation error on failure:

```erlang
spectra:decode(json, my_module, username, <<"\"x\"">>).
%% => {error, [#sp_error{...}]}   %% too short

spectra:decode(json, my_module, username, <<"\"alice\"">>).
%% => {ok, <<"alice">>}
```

The generated JSON Schema reflects the constraints:

```erlang
spectra:schema(json_schema, my_module, slug, [pre_encoded]).
%% => #{'$schema' => <<"https://json-schema.org/draft/2020-12/schema">>,
%%      type => <<"string">>, pattern => <<"^[a-z0-9_]+$">>, format => <<"hostname">>}
```

Encoding (`to_json`) also validates constraints — an error is returned if the Erlang value violates `min_length`, `max_length`, or `pattern`. Both `binary()` and `nonempty_binary()` also validate UTF-8 encoding.

`nonempty_binary()` and `nonempty_string()` already imply `minLength: 1` in the schema; a `min_length` parameter overrides this baseline value.

Constraints are preserved across both local and remote type aliases that resolve to a string/binary type (across JSON, `binary_string`, `string`, and JSON Schema) — for example, Elixir's `String.t()`:

```erlang
-spectra(#{type_parameters => #{min_length => 1, max_length => 255}}).
-type name() :: 'Elixir.String':t().
```

Unknown keys in the `type_parameters` map crash with `{invalid_string_constraint, Key, Value}`, and non-map `type_parameters` on a string/binary type (when no codec handles it) crash with `{invalid_string_constraints, Params}`.

### Codec Configuration

The `type_parameters` value is stored in the type definition's metadata and can be read via `spectra_type:parameters(TargetType)` inside `encode/6`, `decode/6`, and `schema/5` when `TargetType` is the resolved type definition (i.e. when invoked directly from `spectra:encode/decode/schema`). This lets you reuse a single codec across multiple types that differ only by configuration.

For example, a prefixed-ID codec where each type carries its own expected prefix:

```erlang
-module(prefixed_id_codec).
-behaviour(spectra_codec).

-export([encode/6, decode/6, schema/5]).

%% The Erlang value is the raw ID (without prefix); the wire format includes the prefix.

-spectra(#{type_parameters => <<"user:">>}).
-type user_id() :: binary().

-spectra(#{type_parameters => <<"org:">>}).
-type org_id() :: binary().

-export_type([user_id/0, org_id/0]).

%% Strips the prefix on decode, re-attaches it on encode.
decode(json, _CallerTypeInfo, TypeRef, TargetType, Data, Config) when
    (TypeRef =:= {type, user_id, 0} orelse TypeRef =:= {type, org_id, 0}), is_binary(Data)
->
    Prefix = get_prefix(TypeRef, TargetType, Config),
    PrefixLen = byte_size(Prefix),
    case Data of
        <<Prefix:PrefixLen/binary, Rest/binary>> -> {ok, Rest};
        _ -> {error, [sp_error:type_mismatch(TypeRef, Data)]}
    end;
decode(json, _CallerTypeInfo, TypeRef, _TargetType, Data, _Config) when
    TypeRef =:= {type, user_id, 0} orelse TypeRef =:= {type, org_id, 0}
->
    {error, [sp_error:type_mismatch(TypeRef, Data)]};
decode(_Format, _CallerTypeInfo, _TypeRef, _TargetType, _Data, _Config) ->
    continue.

encode(json, _CallerTypeInfo, TypeRef, TargetType, Data, Config) when
    (TypeRef =:= {type, user_id, 0} orelse TypeRef =:= {type, org_id, 0}), is_binary(Data)
->
    Prefix = get_prefix(TypeRef, TargetType, Config),
    {ok, <<Prefix/binary, Data/binary>>};
encode(json, _CallerTypeInfo, TypeRef, _TargetType, Data, _Config) when
    TypeRef =:= {type, user_id, 0} orelse TypeRef =:= {type, org_id, 0}
->
    {error, [sp_error:type_mismatch(TypeRef, Data)]};
encode(_Format, _CallerTypeInfo, _TypeRef, _TargetType, _Data, _Config) ->
    continue.

schema(json_schema, _CallerTypeInfo, TypeRef, TargetType, Config) when
    TypeRef =:= {type, user_id, 0} orelse TypeRef =:= {type, org_id, 0}
->
    Prefix = get_prefix(TypeRef, TargetType, Config),
    #{type => <<"string">>, pattern => <<"^", Prefix/binary>>};
schema(_Format, _CallerTypeInfo, _TypeRef, _TargetType, _Config) ->
    continue.

%% Reads type_parameters from TargetType on top-level calls; mid-traversal,
%% TargetType is a reference node without type_parameters, so look up the
%% defining module's type definition instead.
get_prefix({type, Name, Arity}, TargetType, Config) ->
    case spectra_type:parameters(TargetType) of
        Prefix when is_binary(Prefix) ->
            Prefix;
        undefined ->
            TypeInfo = spectra_module_types:get(?MODULE, Config),
            spectra_type:parameters(spectra_type_info:get_type(TypeInfo, Name, Arity))
    end.
```

```erlang
spectra:decode(json, prefixed_id_codec, user_id, <<"\"user:abc123\"">>).
%% => {ok, <<"abc123">>}

spectra:decode(json, prefixed_id_codec, user_id, <<"\"org:abc123\"">>).
%% => {error, [#sp_error{...}]}

spectra:encode(json, prefixed_id_codec, user_id, <<"abc123">>).
%% => {ok, <<"\"user:abc123\"">>}   %% iodata; pass [pre_encoded] for <<"user:abc123">>

spectra:schema(json_schema, prefixed_id_codec, org_id, [pre_encoded]).
%% => #{'$schema' => <<"https://json-schema.org/draft/2020-12/schema">>,
%%      type => <<"string">>, pattern => <<"^org:">>}
```

When `type_parameters` is not set on a type, `spectra_type:parameters(TargetType)` returns `undefined`.

Parameters belong to the **type definition**, not the usage site. Because `type_parameters` is **not** propagated onto reference nodes (`#sp_user_type_ref{}` / `#sp_remote_type{}`), `spectra_type:parameters(TargetType)` returns `undefined` during mid-traversal dispatch (when the type appears inside a map, record, list, or union); it is only reliable when `TargetType` is the resolved type definition (top-level `spectra:encode/decode/schema` calls). See `spectra_codec` for details.

## Documentation and Examples in Schemas

The `-spectra()` attribute annotates types, records, and function specs with metadata. The valid keys differ depending on what follows the attribute.

**Before a type or record:**

| Key | Type | Description |
|-----|------|-------------|
| `title` | `binary()` | Short display name |
| `description` | `binary()` | Longer description |
| `deprecated` | `boolean()` | Marks the type as deprecated |
| `examples` | `[term()]` | Example values (use tuple syntax for records) |
| `examples_function` | `{module(), atom(), [term()]}` | MFA returning example values — avoids tuple syntax for records |
| `type_parameters` | `term()` | Stored in type metadata (readable via `spectra_type:parameters/1` on resolved type definitions); also enables string/binary constraints (see [Type Parameters](#type-parameters)) |
| `field_aliases` | `#{atom() \| integer() => binary()}` | Map Erlang field names to different JSON key names (see [Field Aliases with `field_aliases`](#field-aliases-with-field_aliases)) |
| `field_case` | `none \| camel` | Convert atom field names from snake_case to camelCase (see [Field Naming Policy with `field_case`](#field-naming-policy-with-field_case)) |
| `only` | `[atom()]` | Restrict encoding, decoding, and schema to the listed field names (see [Field Filtering with `only`](#field-filtering-with-only)) |
| `discriminator` | `#{property := binary(), source := field \| record_name \| struct_name \| #{binary() => Target}}` | Emit OpenAPI 3.1 `oneOf` + `discriminator` and dispatch JSON encode/decode directly on the tag (see [Discriminated Unions with `discriminator`](#discriminated-unions-with-discriminator)) |
| `component_name` | `binary()` | Name of the type in OpenAPI `components/schemas` and JSON Schema `$defs` (see [Component Names](#component-names)) |

**Before a `-spec` declaration:**

| Key | Type | Description |
|-----|------|-------------|
| `summary` | `binary()` | Short one-line summary |
| `description` | `binary()` | Longer description |
| `deprecated` | `boolean()` | Marks the function as deprecated |
| `tags` | `[binary()]` | Tags for grouping the operation in OpenAPI |

Note that types use `title` while function specs use `summary` — there is no `title` for functions, and no `summary` for types.

```erlang
-spectra(#{
    title => <<"User Status">>,
    description => <<"Current status of the user account">>,
    examples => [active, inactive]
}).
-type status() :: active | inactive | pending.

-spectra(#{
    title => <<"User Record">>,
    description => <<"A user in the system">>,
    examples => [
        {user, 1, <<"Alice">>, active},
        {user, 42, <<"Bob">>, inactive}
    ]
}).
-record(user, {
    id :: non_neg_integer(),
    name :: binary(),
    status :: status()
}).
```

**Note:** When using examples with records, you must use tuple syntax (e.g., `{user, 1, <<"Alice">>, active}`), which can be error-prone.
For better maintainability, especially with records, use the `examples_function` field to be able to use record syntax and programmatically generate examples:

```erlang
-record(person, {
    name :: binary(),
    age :: non_neg_integer()
}).

-spectra(#{
    title => <<"Person">>,
    description => <<"A person with name and age">>,
    examples_function => {?MODULE, person_examples, []}
}).
-type person_type() :: #person{}.

person_examples() ->
    [
        #person{name = <<"Alice">>, age = 30},
        #person{name = <<"Bob">>, age = 25}
    ].
```

The function specified in `examples_function` must be exported.

Annotations follow the type wherever it is used. A type annotated with `title`,
`description`, `deprecated`, `examples` or `examples_function` carries that
metadata into every schema it is inlined into — map field values, record
fields, union branches, list elements and remote types — not only when it is
the type schema generation starts from:

```erlang
-spectra(#{title => <<"Payer">>, deprecated => true}).
-type payer() :: binary().

%% properties.payer in this schema gets both the title and deprecated => true
-type request() :: #{payer := payer()}.
```

When a type alias and the type it resolves to annotate the same key, the
annotation written nearest the use site wins; keys only one of them sets are
kept from both.

Two positions do not carry the annotation:

- A union whose members all resolve to literals collapses into a single `enum`
  schema, so an annotation on a member type of such a union is dropped. There
  is no per-member sub-schema to attach it to. An annotation on the union type
  itself is kept.
- A type handled by a [custom codec](#custom-codecs) gets its schema from the
  codec, and an annotation on that type is dropped. This applies wherever the
  type appears, including when schema generation starts from it. An annotation
  on a plain type that *aliases* a codec-handled type is kept, and is merged
  over the schema the codec produced.

Because the annotation now reaches every position a type appears in, `examples`
are validated and converted at each of them, and an `examples_function` is
called once per position. An example that does not encode as its own type
raises `{invalid_example, ...}` from schema generation. On a narrowed record
alias (such as `#user{status :: active}`), inherited `examples` and
`examples_function` entries from the base record are filtered to those matching
the overridden field types (omitting `examples` if none match), while an
alias's own examples still validate strictly.

## Field Filtering with `only`

The `only` key in the `-spectra()` attribute restricts which fields are included when encoding, decoding, and generating schemas for a map or record type. It works for plain Erlang maps, Elixir structs, and Erlang records (directly on `-record(...)` or via a record type alias), similarly to Jason's `only` option.

```erlang
-spectra(#{only => [name, age]}).
-type t() :: #{
    name := binary(),
    age := non_neg_integer(),
    email := binary() | undefined,
    password_hash := binary()
}.
```

With this definition:

- **Encoding**: only `name` and `age` appear in the JSON output — `email` and `password_hash` are omitted even if present in the input map.
- **Decoding**: only `name` and `age` are read from the JSON input. For Elixir structs, excluded fields are populated from the struct's default values (via `__struct__/0`). For Erlang records, excluded fields are populated from their declared record default when it is a literal constant (atoms, numbers, binaries, strings, tuples, lists, and maps whose elements are all literals); defaults that involve function calls or other expressions fall back to `undefined`. Fields with no declared default also receive `undefined`. Under the default `unknown_fields` setting (`ignore`), extra fields in the JSON for excluded fields are silently ignored; under `reject`, they fail with `unknown_field`.
- **Schema**: the generated schema includes only `name` and `age` as properties.

The `only` filter propagates through union types, so `t() | undefined` works as expected — the map member is filtered and the `undefined` literal is left unchanged.

> **Note:** When `only` is used, mandatory (`:=`) fields that are excluded will be absent from
> decoded plain maps, and absent from the encoded JSON — the result does not fully conform to the
> declared Erlang type. This is intentional: `only` is an opt-in escape hatch for controlling the
> external representation independently of the internal type. Dialyzer will not warn about this.

## Field Aliases with `field_aliases`

The `field_aliases` key in the `-spectra()` attribute renames fields in the external (JSON) representation without changing the Erlang field names. It is useful for mapping snake_case Erlang conventions to camelCase JSON conventions, or any other name transformation.

```erlang
-spectra(#{field_aliases => #{first_name => <<"firstName">>, last_name => <<"lastName">>}}).
-record(person, {first_name :: binary(), last_name :: binary()}).
```

With this definition:

- **Encoding**: `#person{first_name = <<"Alice">>, last_name = <<"Smith">>}` encodes to `{"firstName":"Alice","lastName":"Smith"}`
- **Decoding**: expects `<<"firstName">>` and `<<"lastName">>` in the JSON — the original atom name is rejected
- **Schema**: the generated schema uses `firstName` and `lastName` as property names

`field_aliases` works for both records and maps (including integer-keyed maps).

## Field Naming Policy with `field_case`

The `field_case` key in the `-spectra()` attribute transforms atom field names automatically without listing every field in `field_aliases`. Supported values are `none` (the default) and `camel`.

```erlang
-record(user, {user_id :: binary(), display_name :: binary()}).

-spectra(#{field_case => camel}).
-type user() :: #user{}.
```

With this definition, encode, decode, JSON Schema, and OpenAPI all use `userId` and `displayName`. When decoding, original snake_case keys are treated as unknown fields: required fields fail with `missing_data`, while optional fields are ignored unless `unknown_fields` is `reject`. Leading and trailing underscores are preserved (for example, `_id` stays `_id`, `_user_id` becomes `_userId`), integer map keys are unchanged, and `field_case` applies to inline nested maps and lists of inline maps inside the annotated type while leaving separate named type references, nested `#record{}` references (such as `[#user{}]`), and bare type variables (`-type opt(T) :: T | undefined`) to their own policy. For recursive records, annotate the `-record(...)` itself, use a self-recursive type alias, or set the `field_case` application environment variable.

Explicit `field_aliases` always win per field — including a self-alias such as `keep_snake => <<"keep_snake">>` or an alias that resolves a camelCase collision. `field_case` can also be combined with `only` (applied first, so excluded fields are untouched and do not trigger collision errors). Set `-spectra(#{field_case => none}).` on a type or record to opt it out of the application-wide setting.

Explicit `-spectra(#{field_case => camel}).` annotations raise `{invalid_spectra_field, field_case, {duplicate_json_name, Name}}` at extraction time when two included fields map to the same JSON name. Under the app-env `camel` setting, colliding types raise the same error when used, so unrelated types in the same module continue working and alias-site `field_case => none`, `only`, or `field_aliases` can resolve the collision.

Precedence is `field_aliases > per-type field_case > app-env field_case > none`.

## Discriminated Unions with `discriminator`

Annotate a non-parameterized union type with `discriminator => #{property => Prop, source => Source}` to emit OpenAPI 3.1 `oneOf` + `discriminator` and dispatch JSON encode/decode directly on the tag value:

| `source` | Members | Wire tag | OpenAPI member components |
|---|---|---|---|
| `field` | Maps, records, or Elixir structs with a required single non-boolean, non-`nil`/`undefined` atom literal field under `Prop` (respecting `field_aliases`) | The field's literal atom name | Reuses the member component names (`Circle0`, `Square0`) |
| `record_name` | Erlang records (must not already define `Prop`) | `atom_to_binary(RecName, utf8)` | Separate tagged components (`Shape0Circle`, `Shape0Square`) |
| `struct_name` | Elixir structs (must not already define `Prop`) | Snake-cased last module segment (e.g. `MyApp.CircleShape` → `<<"circle_shape">>`; existing underscores are not doubled, so `A_Ab` → `<<"a_ab">>`) | Separate tagged components (`ShapeCircleShape`) |
| `#{<<"tag">> => Target}` | Exhaustive 1-to-1 router map for Erlang records and/or Elixir structs (`Target` is `atom()`, `{type, Name, 0}`, `{record, Name}`, `{Mod, Name}`, `{Mod, {type, Name, 0}}`, or `{Mod, {record, Name}}`) | The router map's binary key | Separate tagged components (`Shape0Circle`) |

```erlang
%% Existing literal tag field on maps/records/structs
-type circle() :: #{type := circle, radius := number()}.
-type square() :: #{type := square, side := number()}.
-spectra(#{discriminator => #{property => <<"type">>, source => field}}).
-type shape() :: circle() | square().

%% Injected tag from record name (no tag field on the record)
-record(rect, {w :: number(), h :: number()}).
-record(dot, {x :: number(), y :: number()}).
-spectra(#{discriminator => #{property => <<"kind">>, source => record_name}}).
-type geom() :: #rect{} | #dot{}.

%% Exhaustive router map for records and/or Elixir structs
-spectra(#{discriminator => #{property => <<"kind">>, source => #{<<"r">> => rect, <<"d">> => dot}}}).
-type geom_mapped() :: #rect{} | #dot{}.
```

- **OpenAPI 3.1**: emits `oneOf` with `$ref`s to the member component schemas plus `discriminator: {"propertyName": ..., "mapping": ...}`. Every non-missing member must be an unparameterized named type or record reference without alias-site `only`, `field_aliases`, or `field_case` transforms (and not handled by a custom codec). For `record_name`, `struct_name`, and router maps, tagged member components are always separate (e.g. `Geom0Rect`) so standalone `Rect` stays untagged; members with the same name also get the tag as a suffix (e.g. `Item0CircleV1Circle`). Component name collisions and invalid definitions raise `badarg` from `spectra_openapi`.
- **Parameters, headers, and standalone JSON Schema 2020-12**: `spectra:schema(json_schema, ...)` and OpenAPI parameters/response headers inline `oneOf` with no `discriminator`, and with a `$ref` only for recursive types (injecting `Prop` for `record_name`, `struct_name`, and router maps).
- **JSON encode/decode**: `spectra:decode/4` and `spectra:encode/4` dispatch directly on the tag. Injected modes (`record_name`, `struct_name`, router map) strip `Prop` before decoding the record/struct (so `unknown_fields = reject` only rejects truly unknown keys) and inject `Prop => Tag` when encoding. `pre_decoded` JSON inputs must use binary string tag values. A wrong field value reports only the selected member's error (instead of `no_match` across all branches); an unknown or non-matching tag reports `type_mismatch` with `allowed_values` at the tag field location; a missing tag reports `missing_data`.
- **Alias transforms & codecs**: in `field` mode, applying `only` or `field_aliases` on an alias of a discriminated union raises `badarg` at runtime if the tag field is dropped or renamed. In injected modes, `field_aliases` on an alias works unless it renames a field to `Prop` (`property_collision`). Codec-backed members are rejected; a codec module without `schema/5` is treated as active and rejected, and a codec module implementing `schema/5` (including a local codec sharing a module with a discriminated union) must return `continue` for non-codec types because `schema/5` is called during discriminator resolution (including during `encode`/`decode`).
- **Caching**: resolved discriminator metadata is cached for the duration of each top-level call in `local` mode, and persistently in `persistent_term` in `persistent` mode (invalidated by `spectra_module_types:clear/1` for the union's module, any transitive remote dependency, or any checked codec module).
- **Nullable unions**: unions including `undefined` or `nil` (such as `circle() | square() | undefined`) decode `null` to the missing atom, encode it as `null`, and emit nullable schemas respecting `nil_fields` and `spectra_openapi:with_nil_fields/2` (`Nullable` component splitting).

## OpenAPI Spec

Spectra can generate complete [OpenAPI 3.1](https://spec.openapis.org/oas/v3.1.0) specifications from your type definitions.

**Most users should not use this API directly.** Instead, use a web server integration library that wraps it — for example [elli_openapi](https://github.com/andreashasse/elli_openapi) for Elli. The builder API below is intended for authors of such libraries.

### OpenAPI Builder API

```erlang
%% Create a base endpoint
spectra_openapi:endpoint(Method, Path) ->
    endpoint_spec().

%% Create an endpoint with OpenAPI operation documentation
spectra_openapi:endpoint(Method, Path, Doc) ->
    endpoint_spec().

%% Build a response, then add it to an endpoint.
%% StatusCode is an integer 100..599 or a range <<"1XX">> .. <<"5XX">>
spectra_openapi:response(StatusCode, Description) ->
    response_spec().
spectra_openapi:response_with_body(Response, Module, Schema) ->
    response_spec().
spectra_openapi:response_with_body(Response, Module, Schema, ContentType) ->
    response_spec().
spectra_openapi:response_with_header(Response, HeaderName, Module, HeaderSpec) ->
    response_spec().
spectra_openapi:add_response(Endpoint, Response) ->
    endpoint_spec().

%% Add request body (content type defaults to application/json)
spectra_openapi:with_request_body(Endpoint, Module, Schema) ->
    endpoint_spec().
%% Add request body with a custom content type (must be a binary)
spectra_openapi:with_request_body(Endpoint, Module, Schema, ContentType :: binary()) ->
    endpoint_spec().

%% Add parameters (path, query, header, cookie)
spectra_openapi:with_parameter(Endpoint, Module, ParameterSpec) ->
    endpoint_spec().

%% Create a webhook, keyed by event name instead of a URL path
spectra_openapi:webhook(Name, Method) ->
    webhook_spec().
spectra_openapi:webhook(Name, Method, Doc) ->
    webhook_spec().

%% Generate complete OpenAPI spec (returns encoded JSON iodata)
spectra_openapi:endpoints_to_openapi(Metadata, Endpoints) ->
    {ok, json:encode_value() | iodata()} | {error, [spectra:error()]}.

%% Generate complete OpenAPI spec with options
spectra_openapi:endpoints_to_openapi(Metadata, Endpoints, Options) ->
    {ok, json:encode_value() | iodata()} | {error, [spectra:error()]}.

%% Document a webhook payload that writes every missing value as null
spectra_openapi:with_nil_fields(Webhook, null) ->
    webhook_spec().

%% Generate complete OpenAPI spec including webhooks
spectra_openapi:to_openapi(Metadata, Endpoints, Webhooks, Options) ->
    {ok, json:encode_value() | iodata()} | {error, [spectra:error()]}.
```

The `Options` list has type `spectra_openapi:openapi_option()` (`pre_encoded | {pre_encoded, boolean()}`). `unknown_fields` follows the application setting rather than a per-call option:

| Options | Return value on success |
|---------|------------------------|
| `[]` or `[{pre_encoded, false}]` (default) | `{ok, iodata()}` — an encoded JSON binary |
| `[pre_encoded]` or `[{pre_encoded, true}]` | `{ok, json:encode_value()}` — a decoded map |

`endpoints_to_openapi/2,3` and `to_openapi/4` raise `badarg` if two body types map to the same component name with different schemas, if two endpoints share `{Path, Method}` or two webhooks share `{Name, Method}`, or if a discriminated union definition or `with_nil_fields/2` configuration is invalid.

```erlang
%% Default: get encoded JSON iodata, e.g. to write to a file or HTTP response
{ok, Json} = spectra_openapi:endpoints_to_openapi(Meta, Endpoints),
file:write_file("openapi.json", Json).

%% Get a decoded map for inspection or further processing
{ok, Spec} = spectra_openapi:endpoints_to_openapi(Meta, Endpoints, [pre_encoded]),
```

The `Doc` map in `endpoint/3` can contain any of the following OpenAPI operation fields:
- `summary` — short summary of the endpoint (binary)
- `description` — detailed description (binary)
- `operationId` — unique identifier for the operation (binary)
- `tags` — list of tags for grouping (list of binaries)
- `deprecated` — whether the endpoint is deprecated (boolean)
- `externalDocs` — external documentation link (map with `url` and optional `description`)
- `security` — list of [Security Requirement Objects](https://spec.openapis.org/oas/v3.1.0#security-requirement-object) for this operation alone, overriding the global `security` default. `[]` opts the operation out of the global requirement entirely. Works on webhooks as well as endpoints, which is how an API can authenticate inbound calls one way and sign its outgoing webhooks another.

```erlang
spectra_openapi:endpoint(get, <<"/users">>, #{
    summary => <<"List users">>,
    description => <<"Returns all users in the system">>,
    operationId => <<"listUsers">>,
    tags => [<<"users">>]
}).
```

The `ParameterSpec` map in `with_parameter/3` supports the following fields:
- `name` — parameter name (binary, required)
- `in` — parameter location: `path | query | header | cookie` (required)
- `required` — whether the parameter is required (boolean, required)
- `schema` — type reference or direct type (`atom() | spectra:sp_type_or_ref()`, required)

For `with_request_body`, `description` is sourced automatically from the `-spectra()` annotation on the schema type (OpenAPI Request Body objects have no `deprecated` field). For `with_parameter` and `response_with_header`, both `description` and `deprecated` are sourced automatically from the `-spectra()` annotation. There is no parameter for overriding them at the call site — annotate the type instead:

```erlang
-spectra(#{description => <<"User to create">>}).
-type create_user_request() :: #create_user_request{}.
```

### Component Names

A type in a request or response body gets a name in `components/schemas` from its type name and arity (`user/0` becomes `User0`). A `t/0` type, as is common in Elixir, gets the last part of its module name, so `MyApp.A.User.t()` and `MyApp.B.User.t()` both become `User`. Two different schemas with the same name raise `badarg`. Set `component_name` to choose the name:

```erlang
-spectra(#{component_name => <<"AdminUser">>}).
-type user() :: #{admin := boolean()}.
```

The name can have the characters `A-Z a-z 0-9 . _ -`; other values raise `{invalid_spectra_field, component_name, Value}`. It also replaces the default name in names built from it, such as `AdminUserNullable` and the tagged members of a discriminated union.

### Webhooks

> **Note:** The author of this library has not reviewed the webhook support. Treat it as experimental.

OpenAPI 3.1 [webhooks](https://spec.openapis.org/oas/v3.1.0#oasWebhooks) describe requests your API *sends out*, rather than requests it receives. Build them with `webhook/2,3` and pass them to `to_openapi/4`; they are emitted under the spec's top-level `webhooks` key.

A webhook is keyed by an **event name** instead of a URL path, because the consumer owns the URL your API calls. The direction is inverted relative to an endpoint: the request body is the payload your API *sends*, and the responses describe what the consumer is expected to *return*.

```erlang
Webhook0 = spectra_openapi:webhook(<<"userCreated">>, post, #{
    summary => <<"Sent when a user is created">>
}),
Webhook1 = spectra_openapi:with_request_body(Webhook0, my_module, {type, user, 0}),
Webhook = spectra_openapi:add_response(
    Webhook1, spectra_openapi:response(200, <<"Acknowledged">>)
),
{ok, Json} = spectra_openapi:to_openapi(Meta, Endpoints, [Webhook], []).
```

Notes:
- Responses, request bodies and parameters use the same `add_response/2`, `with_request_body/3,4` and `with_parameter/3` functions as endpoints.
- Only `header` and `cookie` parameters are allowed. `path` and `query` raise an error — the consumer owns the URL, so there is nothing for your API to template into.
- Responses are optional, matching OpenAPI 3.1.
- One event name can carry several methods; a webhook value is a Path Item Object, exactly like a `paths` entry.
- Webhook schemas share `components/schemas` with endpoints, so a type used by both is emitted once.
- If the code that sends a webhook encodes the payload with `{nil_fields, null}`, call `with_nil_fields(Webhook, null)` so that the payload schema says the same. Every field whose type can be missing is then listed in `required` and allows `null`, nested types included. Headers and responses do not change. The payload type keeps its normal schema name. If the same type is also used somewhere without this option, the webhook gets a second schema with `Nullable` added to the name, such as `PaymentNullable`. If that name is already taken, `to_openapi/4` raises `badarg`. With the `nil_fields` setting `null` the option changes nothing. With the setting `omit`, `to_openapi/4` raises `badarg`, because that setting does not allow `{nil_fields, null}` when encoding.
- A global `security` requirement (below) is emitted at the top level and therefore applies to webhook operations too, per OpenAPI — even though its meaning is inverted there, since it would describe your API authenticating *to* the consumer. Override it by giving the webhook its own `security` in its `Doc` map, or `security => []` to opt out entirely:

```erlang
%% The API authenticates callers with a bearer token; its webhooks are signed
%% with an HMAC header instead.
Meta = #{
    title => <<"My API">>, version => <<"1.0.0">>,
    security_schemes => #{
        <<"bearer_auth">> => #{type => <<"http">>, scheme => <<"bearer">>},
        <<"webhook_signature">> =>
            #{type => <<"apiKey">>, in => <<"header">>, name => <<"x-signature">>}
    },
    security => [#{<<"bearer_auth">> => []}]
},
Webhook = spectra_openapi:webhook(<<"userCreated">>, post, #{
    security => [#{<<"webhook_signature">> => []}]
}).
```

The `Metadata` map in `endpoints_to_openapi/2,3` and `to_openapi/4` supports the following fields:
- `title` — API title (binary, required)
- `version` — API version (binary, required)
- `summary` — short summary of the API (binary)
- `description` — longer description of the API (binary)
- `terms_of_service` — URL to the terms of service (binary)
- `contact` — contact information map with optional `name`, `url`, `email` fields (binary values)
- `license` — license map with required `name` and optional `url` or `identifier` (binary values)
- `servers` — list of server objects, each with required `url` and optional `description` (binary values)
- `security_schemes` — map of named [Security Scheme Objects](https://spec.openapis.org/oas/v3.1.0#security-scheme-object), emitted under `components.securitySchemes`. This is what makes Swagger UI render the **Authorize** button. Values are passed through as JSON, so any scheme type works (`apiKey`, `http`/`bearer`, `oauth2`, `openIdConnect`), e.g. `#{<<"bearer_auth">> => #{type => <<"http">>, scheme => <<"bearer">>, bearerFormat => <<"JWT">>}}`
- `security` — list of [Security Requirement Objects](https://spec.openapis.org/oas/v3.1.0#security-requirement-object) emitted at the top level as the global default applied to every operation, e.g. `[#{<<"bearer_auth">> => []}]` (the list holds required scopes, empty for `apiKey`/`http`)


## Error Handling

Spectra uses two different error handling strategies depending on the type of error:

### Returned Errors (`{error, [spectra:error()]}`)

Data validation errors are returned as `{error, [#sp_error{}]}` tuples. These occur when input data doesn't match the expected type during encoding/decoding.

Example:
```erlang
BadSourceJson = <<"[{\"number\":\"+1-555-123-4567\",\"verified\":{\"source\":\"a_bad_source\",\"confidence\":\"high\"},\"sms_capable\":true}]">>.

{error, [#sp_error{...}]} = json_to_contacts(BadSourceJson).
```

`#sp_error{}` contains:

- `location` — list of field names / 1-based list indices / binary keys (for typed maps and `unknown_field` errors) tracing the path from the root to the failing value, e.g. `[contacts, 1, verified, source]`
- `type` — one of:
  - `type_mismatch` — value did not match the expected type; for a union of only literals (an enum such as `red | green | blue`) `ctx` also has `allowed_values`
  - `missing_data` — a required field was absent
  - `unknown_field` — an unexpected key was present in a JSON object when `unknown_fields` is `reject`; `location` contains the binary key
  - `not_matched_fields` — an exact typed-map field had no matching keys in the data (for example an empty map for `#{binary() := binary()}`); `ctx` carries a `message` suggesting an optional key (`=>`) instead
  - `no_match` — no branch of a union type matched (sub-errors per branch are in `ctx`, in the order the branches are declared)
- `ctx` — map with at least `#{type => ExpectedType, value => ActualValue}`; for `no_match` also includes `#{errors => [{BranchType, [#sp_error{}]}]}`

### Raised Exceptions

Configuration and structural errors raise exceptions. These occur when:
- Module not found, not loaded, or not compiled with `debug_info`
- Type or record not found in module (e.g., `{type_or_record_not_found, TypeName}`)
- Unsupported type used (e.g., `pid()`, `port()`, `tuple()`)
- Invalid discriminated union (`badarg`, with the cause in the formatted message)

These errors indicate a problem with your application's configuration or type definitions, not with the data being processed.

### Extra Fields in JSON (Deserialization)

By default (`unknown_fields` set to `ignore`), when **deserializing JSON into Erlang** (using `spectra:decode/4,5`), extra fields that are not defined in the type are **silently ignored** for maps, records, and structs, and schemas for records, literal-only maps, and structs omit `additionalProperties`. This lenient behavior allows for flexible API evolution and backwards compatibility.

Example:
```erlang
-type user() :: #{name := binary(), age := integer()}.

%% JSON with extra fields is accepted by default
Json = <<"{\"name\":\"Alice\",\"age\":30,\"extra\":\"ignored\"}">>,
{ok, #{name := <<"Alice">>, age := 30}} = spectra:decode(json, ?MODULE, user, Json).
```

To reject unknown keys on decode and emit `"additionalProperties": false` in schemas, set `{spectra, [{unknown_fields, reject}]}` in the application environment, or pass `{unknown_fields, reject}` per call to `spectra:decode/5` and `spectra:schema/4`:

```erlang
{error, [#sp_error{type = unknown_field, location = [<<"extra">>]}]} =
    spectra:decode(json, ?MODULE, user, Json, [{unknown_fields, reject}]),

#{additionalProperties := false} =
    spectra:schema(json_schema, ?MODULE, user, [pre_encoded, {unknown_fields, reject}]).
```

Per-call `{unknown_fields, ignore}` overrides the `reject` application setting. OpenAPI generation follows the application setting. Maps with typed fields keep their value-schema `additionalProperties`. Under `reject`, decoding also rejects any key that matches no literal or typed field (including, for `#{atom() => T}`, keys that are not existing atoms, which JSON Schema cannot express). Unknown keys stay as binaries in `#sp_error.location` (no atoms are created).

**Note:** The `not_matched_fields` error is still raised during **serialization** (Erlang → JSON) when encoding data with exact typed map fields that don't match the provided data structure.

## Special Handling

### `undefined` and `nil` Values

The atoms `undefined` and `nil` have special handling in JSON serialization to represent missing or null values.

**Encoding (Erlang → JSON):**
- Fields with `undefined` or `nil` values are omitted from the JSON output
- Example: `#{name => <<"John">>, email => undefined}` encodes to `{"name":"John"}`
- Pass `{nil_fields, null}` to `spectra:encode/5`, or set `nil_fields` to `null`, to write them as JSON `null` instead (see below)

#### Encoding missing values as `null`

A field "can be missing" when its type includes `undefined` (or `nil` in Elixir), such as `binary() | undefined` or `String.t() | nil`. The `nil_fields` application setting decides how the schema describes such a field and how the encoder writes it when it holds the missing value:

| `nil_fields` | Schema | Encoding | Allowed `{nil_fields, _}` option |
|---|---|---|---|
| `omit_or_null` (default) | not required, allows `null` | left out, or `null` when the call passes `{nil_fields, null}` | `null`, `omit` |
| `omit` | not required, does not allow `null` | left out | `omit` |
| `null` | required, allows `null` | `null` | `null` |

```erlang
%% sys.config
{spectra, [{nil_fields, null}]}
```

```elixir
# config/config.exs
config :spectra, :nil_fields, :null
```

The default schema accepts both forms, so one API can leave the field out for some clients and send `null` to others. Choose per call:

```erlang
{ok, Json} = spectra:encode(json, my_module, user, User, [{nil_fields, null}]).
```

The option applies to the whole value, nested records, maps and lists included. `{nil_fields, omit}` leaves missing values out for that call. The option changes only the encoding: the schema, and the OpenAPI spec, always follow the application setting. So the option must produce output that this schema accepts. Any other combination raises `badarg` (`ArgumentError` in Elixir): `{nil_fields, null}` with the setting `omit` (the schema does not allow `null`), `{nil_fields, omit}` with the setting `null` (the schema requires the field), and an option value other than `null` or `omit`. The error does not include the encoded data.

The OpenAPI spec has one exception: a webhook payload marked with `spectra_openapi:with_nil_fields/2` follows `{nil_fields, null}` instead of the setting (see [Webhooks](#webhooks)). The `badarg` rules above still apply to the `encode/5` call.

To keep the schema spectra 0.16 and earlier generated by default, where a field that can be missing does not allow `null`, set `{spectra, [{nil_fields, omit}]}`.

When `null` applies, either from the setting or from the option:

| Field | Value is the missing value | Value is absent from the map |
|---|---|---|
| Record or struct field | `null` | — |
| `:=` map field | `null` | `null` |
| `=>` map field | `null` | left out |
| Typed map value (`#{binary() => T \| undefined}`) | `null` | — |

A whole value whose type can be missing, such as a body of type `integer() | undefined`, encodes the missing value as `null`, and so does a list element. Its schema allows `null` under `omit_or_null` and `null`, except as an OpenAPI parameter or response header: their value is never `null`, and `required: false` says they can be left out.

With the setting `null`, record, struct and `:=` map fields are listed in `required`; `=>` map fields are not. A typed map's `additionalProperties` allows `null` under `omit_or_null` and `null`. A schema allows `null` as `"type": ["string", "null"]` when the field has a single plain type, and as `"anyOf": [..., {"type": "null"}]` otherwise. Fields whose type cannot be missing, and values that are not the missing value, encode as before. Decoding is the same for all settings: a field that can be missing accepts both an absent key and `null`.

**Decoding (JSON → Erlang):**

The behavior depends on whether fields are mandatory (`:=`) or optional (`=>`):

**Mandatory fields** (`:=`), **record fields**, and **Elixir struct fields**:
- Missing JSON fields decode to `undefined` or `nil` if the type includes that literal
- Explicit JSON `null` values also decode to `undefined` or `nil` if the type includes that literal
- Example with type `#{email := binary() | undefined}`:
  - `{}` (missing field) → `#{email => undefined}`
  - `{"email": null}` → `#{email => undefined}`
  - `{"email": "test@example.com"}` → `#{email => <<"test@example.com">>}`

**Optional fields** (`=>`):
- Missing JSON fields result in the key being absent from the map entirely
- Explicit JSON `null` values decode to `undefined` or `nil` if the type includes that literal
- Example with type `#{email => binary() | undefined}`:
  - `{}` (missing field) → `#{}` (key absent)
  - `{"email": null}` → `#{email => undefined}` (key present)
  - `{"email": "test@example.com"}` → `#{email => <<"test@example.com">>}` (key present)

**Note on record and struct fields**: Erlang record fields and Elixir struct fields behave the same as mandatory map fields (`:=`). When a field is missing from JSON, it will be filled with `undefined` or `nil` if the field type includes that literal. For example, a record field `email :: binary() | undefined` will decode `{}` to a record with `email = undefined`.

**Note**: If a union type includes both `undefined` and `nil` (e.g., `integer() | undefined | nil`), direct missing literals in the union are checked before expanding aliases, and otherwise the last one encountered wins. For predictable behavior, include only one missing value literal in your type definitions. The `nil` atom is primarily for Elixir interoperability.

### Literal Values

Types written with literal `true` or `false` (such as `true`, `true | false`, or `true | binary()`) encode as JSON booleans (`true` / `false`) and reject quoted JSON strings (`"true"`, `"false"`) in value position on decode. In standalone JSON Schemas, single `true` / `false` literals emit `{"enum": [true]}` / `{"enum": [false]}` (while `true | false` emits `{"type": "boolean", "enum": [true, false]}`). Integer literals, `nil`, `undefined`, and `[]` likewise reject quoted JSON strings in value position. Typed atom/boolean literal map keys (such as `#{true | false => binary()}` or `#{nil | active => binary()}`) continue to match their JSON string key forms and emit string `enum` values under `propertyNames`; integer literal keys in typed maps decode from their string key forms, but are rejected by JSON Schema generation with `{type_not_supported, Field}`.

### Recursive Types

JSON Schema and OpenAPI 3.1 generation support recursive and mutually recursive types (including records, maps, unions, local/remote aliases, parameterized recursive types, and recursion through custom codecs such as `spectra_dict_codec`). Recursive definitions are hoisted into `$defs` (standalone JSON Schema) or `components/schemas` (OpenAPI 3.1) and referenced with `$ref`; non-recursive schemas stay unchanged. Non-regular growing-argument recursion (such as `grow(T) :: #{v := T, n => grow([T])}`) and completely uninhabited cycles raise `{type_not_supported, Type}`.

### Maps with Typed and Literal Fields

When a map has both typed fields (e.g., `binary() => integer()`) and exact literal fields (`:=`), the literal fields take precedence for their specific keys. For predictable behavior, use exact fields (`:=`) for literal values.

When decoding JSON into a map with an atom key type (such as `#{atom() => V}`), the reserved keys `__struct__`, `__exception__`, and `__meta__` are rejected with a `type_mismatch` whose `message` is `<<"reserved key">>`.

### Decoding `float()`

JSON has no separate integer and float types (e.g. JavaScript `JSON.stringify(1.0)` produces `"1"`), and Spectra's generated JSON Schema for `float()` (`{"type": "number", "format": "float"}`) accepts whole numbers. By default, decoding `float()` accepts whole numbers and converts them with `float/1` (integers outside IEEE-754 float range still return `type_mismatch`). Encoding `float()` always requires an Erlang float.

The `binary_string` and `string` formats follow the same rules, so `"1"` decodes as `1.0`. For `float()` and `number()` they also accept an exponent without a decimal point, such as `"1e3"`.

Because union members are tried in declaration order, under `allow_integers` a `float()` branch (or a record/map with `float()` fields) appearing before an integer branch will match whole numbers as floats (converting them with `float/1`, which can lose precision for integers beyond `2^53`). For example, `float() | integer()` decodes `1` as `1.0`, and `#a{v :: float()} | #b{v :: integer()}` decodes `{"v": 3}` as `#a{v = 3.0}`. Put integer branches before float branches, use `number()`, or set `float_decoding` to `strict` if you want whole numbers to match the integer branch.

The `float_decoding` application setting controls this globally:

| `float_decoding` | Decoding for `float()` |
|---|---|
| `allow_integers` (default) | Accepts whole numbers and converts them with `float/1` |
| `strict` | Accepts only numbers with a decimal point or an exponent; rejects whole numbers with `type_mismatch` |

```erlang
%% sys.config
{spectra, [{float_decoding, strict}]}
```

```elixir
# config/config.exs
config :spectra, :float_decoding, :strict
```

You can also override the setting per call via `spectra:decode/5`:

```erlang
spectra:decode(json, my_module, pos, Json, [{float_decoding, strict}]).
```

The option applies to the whole value, nested records, maps and lists included. Passing a value other than `allow_integers` or `strict` raises `badarg` (`ArgumentError` in Elixir) without including the decoded data in the stack trace. An unknown application setting raises `{invalid_config, float_decoding, Value}`.

### `term()` | `any()`

When using types with `term`, `spectra_json` will not reject any data, which means it can return data that `json.erl` cannot convert to JSON. The atom `nil` inside a `term()` value, or inside the output of a codec, is written as JSON `null`.


### Char

Char is currently handled as integer, which is probably not what you want. Try to not use the char type for now. This is documented in `test/char_test.erl`.

### Unsupported Types

Each format supports a subset of Erlang types. For JSON serialization and schema, the following raise `{type_not_supported, Type}`:
- `maybe_improper_list()`, `nonempty_maybe_improper_list()`, `nonempty_improper_list()`
- `pid()`, `port()`, `reference()` - Cannot be serialized to JSON
- `tuple()`, `bitstring()`, `nonempty_bitstring()` - Not JSON-compatible
- Function types - Cannot be serialized
- Maps with a required `'__struct__'` key that is not one struct name, such as Elixir's `struct()` - Decoding never takes a struct name from the JSON, so it cannot give a value of the type. An optional `'__struct__'` key is left out of the JSON and the schema, and decoding rejects `'__struct__'` in JSON with a `<<"reserved key">>` type mismatch

The `binary_string` and `string` formats also raise `{type_not_supported, Type}` for composite types (maps, records, lists, tuples, functions, and improper lists).

It would be interesting to add support for key value lists, but as it isn't a native type in erlang, I haven't gotten around to it yet.

## Parse Transform (no `debug_info` required)

By default, spectra reads each module's `abstract_code` chunk at runtime to extract type information, which requires compilation with `debug_info`. As an alternative, opt individual modules into the `spectra_transform` parse transform. It injects a `__spectra_type_info__/0` function that returns the precomputed `spectra:type_info()` value, so spectra never needs to read `abstract_code`.

When to prefer the parse transform:

- **Releases without `debug_info`** — the transform bakes the type info into the module itself, so stripping debug info from the release BEAMs does not break spectra.
- **Hot code reloading** — type info travels with the loaded module, so a reload updates the types atomically. In particular, it avoids stale entries in the `persistent` [`module_types_cache`](#module_types_cache) that would otherwise need explicit clearing via `spectra_module_types:clear/1`.
- **Matching behaviour between test and prod** — the recommended cache settings differ (`persistent` in prod, `local` elsewhere), so test and production can behave differently. With the parse transform the type info is always a plain function call, independent of the cache setting, so both environments behave identically.

Opt in per module:

```erlang
-module(my_module).
-compile({parse_transform, spectra_transform}).

-export([...]).
-export_type([my_type/0]).

-type my_type() :: binary().
```

The transform detects what you have written by hand and only injects what's missing — the `-export` attribute, the `-spec`, and/or the function body. A hand-written `__spectra_type_info__/0` always takes precedence, so you can override or stub it if needed.

## Configuration

### Application Environment Variables

You can configure spectra behavior using application environment variables:

#### `module_types_cache`
- **Type**: `persistent | local | none`
- **Default**: `local`
- **Description**: Controls caching of extracted type information for modules.
  - `persistent` — stores type info in `persistent_term`, shared across all processes. Fastest for read-heavy workloads. Writes are expensive and trigger a global GC scan.
  - `local` — stores type info in the calling process's dictionary for the duration of a single `spectra:decode/encode/schema` call (nested/re-entrant calls reuse the active cache and only the outermost call clears it). Useful for request-scoped caching without the global write cost of `persistent_term`.
  - `none` — no caching; type info is always re-extracted from BEAM debug info.
- **Note**: With `persistent`, cached type info remains until you explicitly clear it with `spectra_module_types:clear/1`. With `local`, the cache only exists for a single `spectra:decode/encode/schema` call and is automatically cleared when that call returns, so type changes are picked up on the next call.
- **Recommendation**: Use `persistent` in production systems where no hot code reloading is done. Use `local` when you want per-call caching without affecting other processes.

Example configuration in `sys.config`:

```erlang
{spectra, [
    {module_types_cache, local}
]}.
```

#### `unknown_fields`
- **Type**: `ignore | reject`
- **Default**: `ignore`
- **Description**: Controls how extra JSON object keys are handled when decoding JSON objects and generating JSON Schemas / OpenAPI schemas.
  - `ignore` — extra keys are silently ignored on decode, and records, literal-only maps, and structs omit `additionalProperties` in their schemas.
  - `reject` — extra keys fail decoding with `#sp_error{type = unknown_field}` (keeping the unknown key as a binary in `location`), and records, literal-only maps, and structs emit `"additionalProperties": false` in their schemas.
- Can be overridden per call with `{unknown_fields, ignore | reject}` on `spectra:decode/5` and `spectra:schema/4`. OpenAPI generation follows this application setting.

#### `field_case`
- **Type**: `none | camel`
- **Default**: `none`
- **Description**: Default naming policy applied to atom field names across modules for encoding, decoding, JSON Schema, and OpenAPI generation.
  - `none` — field names keep their Erlang spelling (`atom_to_binary(Name, utf8)`).
  - `camel` — converts snake_case atom field names to camelCase (`user_id` -> `<<"userId">>`). Explicit `field_aliases` and per-type `-spectra(#{field_case => none | camel}).` annotations take precedence.
- With `module_types_cache = persistent`, app-env `field_case` and direct `-record(...)` or `-type t() :: #{...}` annotations compute field names once on cache fill or extraction (zero per-call name regeneration). Annotating a reference alias such as `-type user() :: #user{}` re-applies `field_case` when the reference is resolved. With `local`, each module's `type_info()` is transformed once per top-level call. Treat this as a boot-time setting, because changing it at runtime replaces `persistent_term` entries.

## Related Projects

- **[elli_openapi](https://hex.pm/packages/elli_openapi)** - elli middleware for automatic OpenAPI spec generation and validation using spectra
- **[spectral](https://hex.pm/packages/spectral)** - Elixir wrapper for spectra
- **[phoenix_spectral](https://hex.pm/packages/phoenix_spectral)** - Phoenix integration for spectral

## Development Status

This library is under active development. The core API is stabilising — breaking changes will be noted in the changelog.

## Contributing

Contributions are welcome! Please feel free to submit issues and pull requests.
