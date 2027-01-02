# Changelog

All notable changes to this project will be documented in this file.

The format is based on [Keep a Changelog](https://keepachangelog.com/en/1.0.0/),
and this project adheres to [Semantic Versioning](https://semver.org/spec/v2.0.0.html).

## [Unreleased]

### Added
- `-spectra(#{component_name => <<"AdminUser">>})` on a type or record sets its name in OpenAPI `components/schemas` and JSON Schema `$defs`. Use it when two types get the same default name, such as `MyApp.A.User.t()` and `MyApp.B.User.t()`.
- `spectra_abstract_code:attach_type_doc/2` is exported. It applies every type-level `-spectra()` key, so libraries such as Spectral do not need their own copy.
- Explicit discriminated union support via `-spectra(#{discriminator => #{property => Binary, source => Source}}).` supporting four modes: `field` (existing required single non-boolean atom literal field on maps, records, or Elixir structs), `record_name` (injected Erlang record name), `struct_name` (injected snake-cased last segment of Elixir struct module name), and an exhaustive 1-to-1 router map `#{Binary => Target}` for Erlang records and/or Elixir structs. OpenAPI 3.1 emits `oneOf` with `$ref` members and `discriminator` (`propertyName` and `mapping`), using separate tagged components (e.g. `Shape0Circle`) for injected modes so standalone schemas stay untagged; standalone JSON Schema 2020-12 and OpenAPI parameters/headers inline `oneOf` without `discriminator` (with `$ref` only for recursive types). JSON decode and encode dispatch directly on the tag with targeted single-member errors, `unknown_fields = reject` strips injected tags on decode, and `persistent` mode caches resolved discriminator metadata in `persistent_term` (cleared by `spectra_module_types:clear/1`).
- `field_case` naming policy (`none | camel`, default `none`) via `-spectra(#{field_case => none | camel})` on types/records and the `{spectra, [{field_case, none | camel}]}` application environment setting. Precedence is `field_aliases > per-type field_case > app-env field_case > none`, applied consistently across encode, decode, JSON Schema, and OpenAPI generation. Colliding JSON field names raise `{invalid_spectra_field, field_case, {duplicate_json_name, Name}}` (or `field_aliases` when an explicit alias causes the collision), at extraction time for explicit annotations or when a colliding type is used under the app-env setting.
- `float_decoding` application setting (`{spectra, [{float_decoding, allow_integers | strict}]}`, default `allow_integers`) and matching per-call `spectra:decode/5` option `{float_decoding, allow_integers | strict}` to control whether decoding accepts whole numbers for `float()`. An unknown application setting raises `{invalid_config, float_decoding, Value}`, and an unknown per-call option (including `{float_decoding, undefined}`) raises `badarg` (`ArgumentError` in Elixir) without including `Data` in the stack frame.
- `decode_quoted_booleans` application setting (`{spectra, [{decode_quoted_booleans, boolean()}]}`, default `false`) and matching per-call `spectra:decode/5` option. With `true`, decoding JSON accepts the strings `"true"` and `"false"` for `boolean()` and the literal types `true` and `false`. Use it to read JSON that older versions wrote.
- Opt-in rejection of unknown JSON object keys via `{spectra, [{unknown_fields, ignore | reject}]}` (default `ignore`), with per-call `{unknown_fields, ignore | reject}` overrides on `spectra:decode/5` and `spectra:schema/4`. Under `reject`, decoding returns `#sp_error{type = unknown_field}` with the unexpected key kept as a binary in `location` (sorted deterministically, without creating atoms), and JSON Schema / OpenAPI schemas emit `"additionalProperties": false` for records, literal-only maps, and structs. OpenAPI generation follows the application setting. Invalid option values raise `badarg` with `spectra:format_error/2` (without including decoded data in stack traces); invalid app env values raise `{invalid_config, unknown_fields, Value}`.

### Changed
- **Breaking**: `nil` inside codec output and `term()` values now encodes as JSON `null` instead of the string `"nil"`. Map keys and `atom()` values keep their name (`"nil"`), as the schema of `atom()` requires; with `pre_encoded`, an `atom()` value `nil` is now `<<"nil">>`.
- **Breaking**: Map types with a required `'__struct__'` key that is not one struct name (such as Elixir's `struct()`) now raise `{type_not_supported, Type}` for JSON encode, decode, and schema. Before, encoding and the schema had the key, but decoding always rejected it. An optional `'__struct__'` key is left out of the encoded output and the schema.
- **Breaking**: Types that spell out `true` or `false` as literals (such as `true`, `true | false`, or `true | binary()`) now encode as JSON booleans (`true` / `false`) instead of JSON strings (`"true"` / `"false"`), emit `{"enum": [true]}` / `{"enum": [false]}` in standalone JSON Schemas (matching unions and `allowed_values`), and no longer accept quoted JSON strings (`"true"`, `"false"`) in value position on decode. Integer literals, `nil`, and `undefined` also no longer decode from quoted JSON strings (`"1"`, `"nil"`, `"undefined"`) in value position, while typed atom/boolean literal map keys (such as `#{true | false => binary()}` and `#{nil | active => binary()}`) continue to match their JSON string key forms, which `propertyNames` now lists (`{"type": "string", "enum": ["true", "false"]}`) instead of the JSON booleans that no key could match. Types using `boolean()` are unaffected: they already encoded as JSON booleans and rejected quoted strings. Data that older versions encoded as `"true"` / `"false"` for literal types now returns a `type_mismatch` error on decode, unless another union member accepts the string: with `true | binary()`, `"true"` now decodes as `<<"true">>` instead of `true`. To read such data, set `{spectra, [{decode_quoted_booleans, true}]}` (`config :spectra, :decode_quoted_booleans, true` in Elixir).
- **Breaking:** Decoding JSON for `float()` now accepts whole-number JSON values (such as `1`, `0`, `-42`) by default (`float_decoding = allow_integers`) and converts them with `float/1`, matching the generated JSON Schema (`{"type": "number", "format": "float"}`). Integers outside IEEE-754 float range still return a `type_mismatch` error, and encoding `float()` still requires an Erlang float. Because union members are tried in declaration order, a `float()` member (or a record/map with `float()` fields) appearing before an integer member (such as `float() | integer()` or `#a{v :: float()} | #b{v :: integer()}`) now matches whole numbers as floats instead of falling through to the integer member. To keep the previous behavior, set `{spectra, [{float_decoding, strict}]}` (`config :spectra, :float_decoding, :strict` in Elixir), pass `{float_decoding, strict}` to `decode/5`, or put integer branches before float branches.
- **Breaking:** The `binary_string` and `string` formats now follow `float_decoding` too: by default `"1"` decodes for `float()` as `1.0` instead of returning `type_mismatch`. As in JSON, `float() | integer()` now decodes `"1"` as `1.0` instead of `1`, and `float() | binary()` as `1.0` instead of `<<"1">>`.
- Literal-only map and struct JSON Schemas no longer emit `"additionalProperties": false` in the default `ignore` mode, matching decode behavior and records; both records and literal-only maps/structs emit `"additionalProperties": false` when `unknown_fields` is `reject`.
- `#sp_error.type` adds `unknown_field`, with unexpected JSON keys reported as `binary()` elements in `#sp_error.location`.
- `#type_info{}` adds a `field_case` field and `#sp_rec_field{}`, `#literal_map_field{}`, and `#typed_map_field{}` add a `missing` field; modules precompiled with `spectra_transform` from an older Spectra version must be recompiled.
- `spectra_openapi:endpoints_to_openapi/3` and `spectra_openapi:to_openapi/4` `Options` are now typed as `spectra_openapi:openapi_option()` (`pre_encoded | {pre_encoded, boolean()}`), since `unknown_fields` follows the application setting.
- `spectra_binary_string` and `spectra_string` now raise `{type_not_supported, Type}` for unsupported composite types (`#sp_map{}`, `#sp_rec{}`, `#sp_rec_ref{}`, `#sp_list{}`, `#sp_nonempty_list{}`, `#sp_tuple{}`, `#sp_function{}`, `#sp_maybe_improper_list{}`, `#sp_nonempty_improper_list{}`) instead of returning `type_mismatch`. This also breaks previously working unions where a composite branch precedes a matching branch (for example, `#{a := integer()} | binary()` with `<<"x">>` now raises instead of returning `{ok, <<"x">>}`).
- `spectra_binary_string` and `spectra_string` now enforce `type_parameters` string constraints (`min_length`, `max_length`, `pattern`; `format` remains schema-only) consistently with `spectra_json`.
- Local and remote type aliases now propagate `type_parameters` consistently across JSON encode, JSON decode, JSON Schema generation, `binary_string`, and `string` (previously `spectra_json` and `spectra_json_schema` propagated them only for remote aliases, `spectra_binary_string` only on remote decode, and `spectra_string` not at all). Consequently, non-map `type_parameters` (such as codec parameters like `<<"user:">>`) on `binary()`/`string()` types when a codec returns `continue` now raise `{invalid_string_constraints, Params}` across `binary_string`, `string`, and local JSON aliases, matching direct JSON types.
- `spectra_openapi:endpoints_to_openapi/2,3` and `spectra_openapi:to_openapi/4` now raise `badarg` when two body types from different modules map to the same OpenAPI component name with different schemas, or when two endpoints share the same `{Path, Method}` or two webhooks share the same `{Name, Method}` (previously, conflicting component names silently overwrote earlier definitions and duplicate operations silently kept the first one). Identical schemas (such as a re-exported type alias) continue to share one component, and parameter-only types do not trigger name clashes.
- `spectra_openapi:response/2` now restricts integer status codes to `100..599` (matching `http_status_code()`); out-of-range integers such as `-1` or `999` now raise `function_clause`.

### Fixed
- `null` in the `examples` and `enum` values of OpenAPI schemas is written as JSON `null`, not as the string `"null"`.
- In maps combining optional literal fields with a typed atom key branch (such as `#{user_id => integer(), atom() => binary()}` under `field_case => camel` or `field_aliases`), decoding JSON with the literal field's original Erlang key (e.g. `{"user_id": "evil"}`) no longer matches the typed branch and bypasses the literal field's type check; it is now treated as an unknown key (ignored under `unknown_fields = ignore`, rejected under `reject`), and encoding a typed key whose JSON wire name collides with a literal field now returns `type_mismatch` instead of emitting duplicate JSON keys.
- The `binary_string` and `string` formats now accept numbers with an exponent but no decimal point (such as `"1e3"` and `"1E-2"`) for `float()` and `number()`, as JSON does. In a union such as `number() | binary()`, they now match the number.
- Integers with more digits than Erlang supports now return `type_mismatch` in the `binary_string` and `string` formats instead of raising `system_limit`.
- `nil` and `undefined` literal map keys (such as `#{nil | active => binary()}`) now encode by name (`{"nil": ...}`) instead of as `"null"`, so they round-trip. Previously, decoding the encoded map silently dropped the entry.
- JSON Schema and OpenAPI 3.1 generation no longer loops infinitely on recursive or mutually recursive types (records, maps, unions, local/remote aliases, parameterized recursive types, and recursion through custom codecs such as `spectra_dict_codec`). Recursive definitions are hoisted into `$defs` (standalone JSON Schema) or `components/schemas` (OpenAPI 3.1) and referenced with `$ref`, leaving non-recursive schemas unchanged. All members of a recursive cycle reached inside a container are hoisted to avoid exponential expansion, codecs share the active schema state (and any `$defs` returned by a custom codec are hoisted and rewritten to the active ref prefix), definition names are generated lazily with Unicode handling and sanitized to `[A-Za-z0-9._-]`, identical recursive wrapper components share a single OpenAPI schema, duplicate parameter-only auxiliary definitions are collapsed, and lifted parameter/header `description`/`deprecated` fields are removed from non-body component schemas. Static traversals (map key validation, literal enum expansion, and OpenAPI doc resolution) now detect cycles, unguarded missing-only cycles emit `{"type": "null"}`, unguarded recursive literal unions collapse to their concrete enum/union members, and non-regular growing-argument recursion (such as `grow(T) :: #{v := T, n => grow([T])}`) and aliases that only point to each other (`a() :: b()`, `b() :: a()`) raise `{type_not_supported, Type}`.
- `spectra_type:can_be_missing/2,3` and `spectra_type:is_missing_value/3,4` now resolve `#sp_remote_type{}` and parameterized type arguments (bound lazily in the caller's module context), check direct missing literals in unions before expanding references (so `undefined | alias_to_nil()` now decodes an absent field as `undefined` rather than `nil`, avoiding unnecessary resolution of remote union members), stop on cycles or after exhausting a shared step budget of 128 expansions across branches, and respect both `Config#sp_config.codecs` for remote types/aliases (avoiding `debug_info` errors) and remote `-behaviour(spectra_codec)` modules. `spectra_json` and `spectra_json_schema` now pass `Config`, and absent optional (`=>`) map fields skip missing-value checks.
- Re-entrant `spectra:encode/4,5`, `spectra:decode/4,5`, `spectra:schema/3,4`, and `spectra_openapi:to_openapi/4` calls (e.g. from custom codecs or `examples_function`) no longer wipe the outer call's `local` module-types cache; ownership is tracked by `spectra_module_types:with_local_cache/2` so only the outermost call clears the cache.
- `spectra_binary_string` and `spectra_string` now report `#sp_literal{}` (instead of `#sp_simple_type{}`) on literal decode mismatches, compare against `#sp_literal.binary_value` in `spectra_binary_string` (with integer-parse fallback for forms like `<<"+42">>`), drop the unreachable `is_boolean` clause in literal encode, and return `type_mismatch` errors instead of crashing on invalid/improper lists or empty nested lists (`[""]`) for string types.
- Updated `#sp_error.location`, `sp_error:missing_data/3`, and `sp_error:append_location/2` type specs to include `binary()` for binary JSON map keys.
- Non-literal `__struct__` fields in map types (such as Elixir `struct()` or `'__struct__' := mod_a | mod_b`) no longer crash type extraction. Encoding strips `__struct__` for all map types, and decoding rejects `__struct__` in JSON with a `reserved key` type mismatch for map types with an optional `__struct__` field (only concrete Elixir struct types populate `__struct__` from `Module:'__struct__'()`).
- `spectra_abstract_code` now substitutes `when`-constraint variables recursively inside compound AST nodes in `bounded_fun` specs (including chained constraints and `ann_type`), with cycle protection.
- `spectra_abstract_code` now supports the built-in `nonempty_maybe_improper_list/0,2` type (mapped to `#sp_nonempty_improper_list{}`) and recognizes the American `-behavior(...)` attribute spelling alongside `-behaviour(...)`.
- Negative, constant-expression, and character integer map keys (e.g. `#{-1 := binary()}`, `#{$a := binary()}`) are now extracted as literal map fields instead of typed map fields, while `[]` stays a typed map field.
- `-spectra(#{only => [...]})` is now accepted directly on `-record(...)` declarations (applied before `field_aliases`).
- Unary `-`/`+` and constant float arithmetic expressions in record defaults now evaluate to their numeric values instead of falling back to `undefined`.
- `spectra_transform` now exports `format_error/1` so the Erlang compiler formats `missing_module_attribute` and `{transform_failed, ...}` diagnostics cleanly.
- `spectra_openapi` no longer crashes when a response body, request body, or list item is a parameterized remote type (arity > 0), such as `dict:dict(binary(), non_neg_integer())` or `pagination:page(user:user())`; parameterized remote types are now inlined with their concrete type arguments and codec dispatch instead of being hoisted into `components/schemas` without arguments. (Local type arguments defined in the calling module remain a pre-existing limitation of `spectra_json_schema`.)
- `spectra_openapi:with_parameter/3` now preserves the order in which parameters are added instead of emitting them in reverse order.
- Request bodies whose type is a list of a zero-arity remote type now emit `{"type": "array", "items": {"$ref": "#/components/schemas/..."}}` instead of inlining the item schema and leaving an unreferenced component (and create/reference a `Nullable` component when mixed with `with_nil_fields/2`).
- `spectra_openapi` now merges `-spectra()` doc annotations along the full alias resolution chain (local, remote, and record aliases) instead of stopping at the first alias with any doc key, so partial overrides (e.g. overriding only `title`) still inherit and lift `description` and `deprecated` without duplicating them inside `schema`.
- Widened `Schema` `-spec`s and types in `spectra_openapi` (`with_request_body/3,4`, `response_with_body/3,4`, `parameter_input_spec()`, `response_header_input_spec()`, and related spec types) from `spectra:sp_type_or_ref()` to `atom() | spectra:sp_type_or_ref()` to match runtime support.
- `spectra_dict_codec`: encoding a non-dict now returns a `type_mismatch` error instead of crashing (`error:function_clause`, `error:badarg`, or `error:{badrecord, Data}`), value encode/decode errors preserve key paths in `#sp_error.location`, and non-JSON formats/other type refs return `continue`.
- `spectra_calendar_codec`: encoding now validates dates, times, and `0..9999` year bounds (replacing `io_lib:format/2` with direct binary formatting), decoding requires ASCII digits (rejecting leading `+`/`-` signs), and non-JSON formats/other type refs return `continue`.
- Fixed JSON Schema generation and JSON encoding for unions with missing literals (`undefined` / `nil`) and overlapping literal enums. Unions with multiple missing literals (such as `integer() | undefined | nil`) and missing-only unions (such as `undefined | nil`) no longer crash with `case_clause`; missing-only literals and unions now emit `{"type": "null"}`, and JSON encoding omits any missing marker allowed by a field's type under `nil_fields = omit` and `omit_or_null` instead of only omitting one of them. Aliased missing literals (such as `-type a() :: undefined.` in `a() | b()`, `integer() | a()`, or `active | inactive | a()`) now resolve as missing values, emitting valid `"type": "null"` instead of invalid `"type": null` or `"enum": [null]` and respecting `nil_fields = omit` and OpenAPI parameter/header schemas. Overlapping literal unions now deduplicate `enum` values while preserving first-occurrence order.
- When a record type alias overrides field types (e.g. `#user{status :: active}`), JSON Schema and OpenAPI generation now filter inherited base-record `examples` and `examples_function` entries against the overridden field types, keeping only examples that still conform (and omitting `examples` if none conform) instead of crashing with `invalid_example`. This fixes narrowing aliases referenced through outer aliases or unions (such as `#v{status :: active} | #v{status :: inactive}`), while unmodified record references (`#user{}`) and an alias's own `examples`/`examples_function` continue to validate strictly.
- Fixed `spectra_util:type_replace_vars/3` to substitute type variables recursively and preserve `-spectra()` metadata on parameterized types (such as `-type box(T) :: #{v := T}`), including merging overrides when an alias annotates the same key.
- `binary()` and `nonempty_binary()` now validate UTF-8 encoding in JSON encode/decode, and `min_length` / `max_length` count Unicode codepoints instead of grapheme clusters or bytes.
- Top-level `spectra:encode/4,5` and `spectra:decode/4,5` calls for types handled by a custom `spectra_codec` now apply JSON encoding (`json:encode/1`) and JSON decoding (`json:decode/1`) according to the `pre_encoded` and `pre_decoded` options. Previously, top-level codec calls bypassed both steps, causing `decode` without `pre_decoded` to pass raw JSON binaries (and non-binary terms) directly to the codec and `encode` without `pre_encoded` to return unencoded Erlang terms (such as unquoted binaries for `spectra_calendar_codec`) instead of JSON `iodata()`.
- JSON Schema generation now checks custom `spectra_codec` registrations before expanding union branches into enum literals (`expand_to_literals/3`) and when validating typed map keys (`can_be_json_key/3`). This fixes `{module_not_compiled_with_debug_info, Module}` crashes for app-env remote codecs in modules without `debug_info`, prevents codec-backed literal types in unions from collapsing into raw Erlang atom literals, accepts string-encoded codecs as map keys (rejecting clearly non-string codecs while falling back to the underlying type for ambiguous schemas such as `#{format => <<"uuid">>}` or `#{}`), and preserves `type_parameters` across remote key aliases. A literal union referencing a type in a codec module that omits the optional `schema/5` callback now raises `{schema_not_implemented, Codec, TypeRef}` instead of bypassing the codec, matching direct schema generation.

## [0.17.2] - 2026-12-07

### Added
- A function-level `-spectra(#{tags => [<<"partner">>]})` annotation accepts `tags`, a list of binaries. Code that builds an endpoint from the function's doc, as Spectral's `endpoint/5` does, now gets the tags on the operation. A `tags` value that is not a list of binaries raises `{invalid_spectra_field, tags, Value}`.

## [0.17.1] - 2026-11-24

### Security
- Decoding JSON into a map type with an atom key type (`#{atom() => V}`) now rejects the keys `__struct__`, `__exception__` and `__meta__` with a type mismatch whose `message` is `<<"reserved key">>`. Elixir uses these keys to mark structs, exceptions and Ecto metadata. Before, untrusted JSON could produce a map carrying them: `{"__struct__": "Elixir.Foo"}` decoded with `#{atom() => atom()}` gave `#{'__struct__' => 'Elixir.Foo'}`, which Elixir code treats as a `Foo` struct. Atoms that already exist in the VM are accepted, and these three always do on Elixir, so `binary_to_existing_atom` was no protection. Spectra itself never acts on such a map, and no exploitation is known, but code that decodes untrusted JSON into such types and then handles the result as a struct, or inspects or enumerates it, should upgrade. Records, maps with fixed field names and struct types were not affected. A struct type's own `__struct__` field still comes from the type, never from the JSON.

## [0.17.0] - 2026-10-31

### Added
- `spectra:encode/5` accepts `{nil_fields, null | omit}`. It sets, for that call only, whether a field whose type can be missing (`T | undefined`, `T | nil`) and whose value is the missing value is written as `null` or left out, nested values included. The schema does not change, so only options whose output the schema accepts are allowed: `null` or `omit` with the default setting `omit_or_null`, and the value that equals the setting otherwise. `{nil_fields, null}` with the setting `omit`, `{nil_fields, omit}` with the setting `null`, and an unknown option value raise `badarg` (`ArgumentError` in Elixir). The error does not include the data being encoded.
- `spectra_openapi:with_nil_fields(Webhook, null)` marks a webhook whose payload is encoded with `{nil_fields, null}`. Its payload schema lists every field whose type can be missing in `required` and allows `null`, nested types included. The payload type keeps its schema name, unless the same type is also used without the option. Then the webhook gets a second schema with `Nullable` added to the name. `to_openapi/4` raises `badarg` when the `nil_fields` setting is `omit`, or when that second name is already taken. With the setting `null`, the option changes nothing.

### Changed
- The `nil_fields` application setting has a new default, `omit_or_null`. The JSON Schema and OpenAPI schema of a field whose type can be missing now allow `null` (`"type": [T, "null"]`, or `anyOf` with `{"type": "null"}`), and so does `additionalProperties` of a typed map whose value can be missing. The field stays out of `required`, and encoding still leaves it out unless the call passes `{nil_fields, null}`. To keep the old schema, set `{spectra, [{nil_fields, omit}]}` (`config :spectra, :nil_fields, :omit` in Elixir). The setting `null` is unchanged.
- The `Options` of `spectra_openapi:endpoints_to_openapi/3` and `spectra_openapi:to_openapi/4` are typed as `spectra:schema_option()`, since `nil_fields` does not apply to the spec.

### Fixed
- A missing value (`nil` / `undefined`) outside a field, such as an element of `[integer() | nil]` or a whole value of type `integer() | undefined`, is now encoded as JSON `null` instead of the string `"nil"`. The JSON Schema of such a list item allows `null`, and so does the schema of a union with `nil` / `undefined`, such as a body or OpenAPI component of that type, unless `nil_fields` is `omit`. OpenAPI parameters (path, query, header, cookie) and response headers are excluded: their value is never JSON `null`, and `required: false` already says they can be left out, so their schema, and a component that only parameters use, is the same as in 0.16.0.
- A documented OpenAPI parameter or response header no longer repeats its `description` and `deprecated` inside its `schema`; they appear only on the parameter or header.
- The `message` in an error's `ctx` is now always a binary instead of sometimes a charlist (struct mismatch, `not_matched_fields`, non-binary input without `pre_decoded`, dict keys, string conversion).

## [0.16.0] - 2026-10-30

### Added
- `spectra_openapi:response/2` accepts the OpenAPI 3.1 status code ranges `<<"1XX">>` to `<<"5XX">>` besides integer status codes.
- `nil_fields` application setting (`{spectra, [{nil_fields, null}]}`, or `config :spectra, :nil_fields, :null` in Elixir). With `null`, a field whose type can be missing (`T | undefined`, `T | nil`) and whose value is the missing value is encoded as JSON `null` instead of being left out, and its schema lists it in `required` and allows `null` (`"type": [T, "null"]` for a plain type, `anyOf` with `{"type": "null"}` otherwise). Optional `=>` map keys that are absent from the data stay absent and stay out of `required`. A typed map value that can be missing, such as in `#{binary() => binary() | undefined}`, is also encoded as `null`, and `additionalProperties` allows `null`. The default, `omit`, leaves encode output and schemas unchanged. An unknown value raises `{invalid_config, nil_fields, Value}`.

### Changed
- A value that matches no member of a union of only literals (an enum such as `red | green | blue`) now gives one `type_mismatch` error whose `ctx` has `allowed_values` (the JSON values a client may send, such as `<<"red">>` and `null`), instead of a `no_match` error with one sub-error per literal. JSON only.

### Fixed
- The per-branch errors of a `no_match` union error are now in the order the branches are declared, not reversed.
- The JSON Schema of a typed map, such as `#{binary() => integer()}`, now describes its values: `additionalProperties` holds the value schema instead of `true` (an `anyOf` when the map has several typed fields, still `true` for `term()` values). When the map has no literal fields and its key type is constrained, such as a union of atoms, the key schema is emitted as `propertyNames`.
- A `not_matched_fields` error, such as an empty map given to `#{binary() := binary()}` (Elixir `%{String.t() => String.t()}`), now has a `message` in its `ctx` explaining that the map needs a matching key and that an optional key (`=>` / `optional(...)`) allows an empty map.
- JSON Schema generation no longer crashes with `type_not_supported` on a typed map whose key is a remote string type, such as Elixir `%{optional(String.t()) => String.t()}` or Erlang `#{unicode:unicode_binary() => binary()}`.

## [0.15.0] - 2026-10-30

### Added
- Per-operation OpenAPI `security`. The `Doc` map given to `spectra_openapi:endpoint/3` and `spectra_openapi:webhook/3` now accepts a `security` key holding a list of [Security Requirement Objects](https://spec.openapis.org/oas/v3.1.0#security-requirement-object), emitted on that operation alone and overriding the global `security` default; `security => []` opts the operation out of the global requirement entirely. This is what lets an API authenticate inbound calls one way and sign its outgoing webhooks another — previously a global requirement decorated every webhook operation with no way to override it.
- OpenAPI 3.1 webhooks. New `spectra_openapi:webhook/2,3` builds a webhook specification, and new `spectra_openapi:to_openapi/4` generates a spec from both endpoints and webhooks, emitting the latter under the document's top-level [`webhooks`](https://spec.openapis.org/oas/v3.1.0#oasWebhooks) key. A webhook is keyed by an event name rather than a URL path, because the consumer owns the URL; the direction is inverted relative to an endpoint, so the request body is the payload the API sends and the responses describe what the consumer returns. `add_response/2`, `with_request_body/3,4` and `with_parameter/3` accept webhooks as well as endpoints, and webhook schemas share `components/schemas` with endpoints. `with_parameter/3` raises `{parameter_location_not_supported_on_webhook, Name, In}` for `path` and `query` parameters, which can never be satisfied on a webhook. `endpoints_to_openapi/2,3` are unchanged and emit no `webhooks` key. The author has not reviewed the webhook support yet.

## [0.14.2] - 2026-10-01

### Fixed
- A union of `undefined` (or `nil`) with two or more non-literal types, such as `binary() | string() | undefined`, put the missing value into its JSON Schema as `anyOf: [..., {enum: [null]}]`. The value is never encoded as `null`: in a record field or map value it is left out, and the field is already not `required`. The union now gets the same schema as without the `undefined`, as `T | undefined` already did, from @baronbosse (#196). Thank you!
- Union members with identical schemas are no longer repeated in `anyOf`, and a union whose members all produce the same schema is that schema rather than a one-armed `anyOf`. `binary() | string()` is `{"type": "string"}` instead of `anyOf: [{"type": "string"}, {"type": "string"}]`, from @baronbosse (#196). Thank you!

## [0.14.1] - 2026-09-14

### Fixed
- Encoding a struct type (a map type with a `__struct__` field, e.g. from Elixir) with non-map data (a string, integer, list, or atom) crashed with a raw `badmap` error instead of returning `{error, [spectra:error()]}`. Plain map types, list types, record types, and decoding were unaffected — only the struct branch of `to_json/4` was missing its `is_map/1` guard.

## [0.14.0] - 2026-09-11

### Fixed
- `-spectra()` doc annotations (`title`, `description`, `deprecated`, `examples`, `examples_function`) are no longer dropped when a type is inlined into another schema. Only the type that schema generation was entered with kept its annotations. Every type resolved while inlining lost them silently, so `deprecated => true` on a type used as a map field produced nothing in the output. This covers map field values, record fields, union branches, list and non-empty list elements, optional map values, and remote types from other modules.
- `type_parameters` were unaffected and keep working alongside a doc annotation on the same type.

### Changed
- Generated JSON Schema and OpenAPI output changes for annotated sub-schemas: nested properties now carry the titles, descriptions, deprecation flags and examples their types declare.
- Where a type alias and the type it resolves to set the same key, the annotation nearest the use site wins. This matches how an alias of a documented record already behaved.
- `examples` on an annotated type are now validated and converted at every position the type is inlined into, not only when it is the entry point. An example that does not encode as its own type raises `{invalid_example, Type, Term, Errors}`, which previously surfaced only if that type was used as an entry point.
- `examples_function` is likewise invoked once per position the type appears in, rather than once per schema. Keep it cheap and free of side effects.

Three positions still cannot carry a nested annotation, all unchanged by this release: a union whose members all resolve to literals (it collapses to one `enum` schema), a type whose schema comes from a custom codec, and a parameterized type such as `-type box(T) :: ...`. See the README for details.

## [0.13.4] - 2026-06-14

### Fixed
- Encoding an `iolist()` or `iodata()` value that is not a valid iolist (e.g. a list containing a byte outside `0..255` such as `[-1]` or `[256]`) now returns a structured `{error, [spectra:error()]}` instead of crashing with a raw `badarg` from `erlang:iolist_to_binary/1`. This also fixes a union-disambiguation inconsistency where such a value produced a different exception type from JSON encoding than from schema generation.

## [0.13.3] - 2026-06-14

### Fixed
- JSON schema no longer marks nilable exact map/struct fields as required. The schema generator treated every exact (`:=`) map field as required based on the field kind alone, so a field whose type can be missing (e.g. `field | nil` / `field | undefined`) — including Elixir struct fields, which all emit as exact — was wrongly listed in `required` even though the decoder tolerates its absence. An exact field is now required only when its type cannot be missing, matching the decoder and the record schema path.

## [0.13.2] - 2026-06-12

### Added
- OpenAPI security schemes. `spectra_openapi:endpoints_to_openapi/2,3` now accepts two optional metadata keys: `security_schemes` (a map of named [Security Scheme Objects](https://spec.openapis.org/oas/v3.1.0#security-scheme-object), emitted under `components.securitySchemes`) and `security` (a list of [Security Requirement Objects](https://spec.openapis.org/oas/v3.1.0#security-requirement-object), emitted at the top level). This is what makes Swagger UI render the **Authorize** button. Scheme values are passed through as JSON values (like schemas), so any scheme type works — `apiKey`, `http`/`bearer`, `oauth2`, `openIdConnect`.

## [0.13.1] - 2026-05-07

### Added
- Fields excluded by the `only` filter on records now receive their Erlang record default value (e.g. `age = 1`) instead of always being set to `undefined`. Included fields remain mandatory and unchanged.

### Fixed
- `field_aliases` and `only` transforms declared with `-spectra()` are now correctly propagated when the type body is a type reference (`-type t() :: other_type()`, remote types, or record refs). Previously these transforms were silently dropped at the reference boundary.

## [0.13.0] - 2026-05-07

### Added
- `field_aliases` support in the `-spectra()` attribute for records and map types. Use `field_aliases => #{internal_name => <<"external_name">>}` to rename fields in JSON, OpenAPI, and other encoded formats without changing the Erlang record or map key names.

## [0.12.1] - 2026-04-24

### Fixed
- `#{}` (empty-map type) in JSON encode/decode now accepts any map input again — additional fields are silently dropped, matching the behaviour of other literal-field maps. The overly strict rejection introduced in 0.12.0 caused valid use-cases (unconstrained map types) to fail unexpectedly.

## [0.12.0] - 2026-04-24

### Added
- Custom codec can now operate on remote types from modules compiled without `debug_info`. Previously this required debug info to be present; now spectra falls back gracefully and the codec handles decoding directly.

### Changed
- **Breaking**: Custom codec callback signatures have changed. All three callbacks (`encode`, `decode`, `schema`) now receive `CallerTypeInfo :: spectra:type_info()` instead of a bare `Module :: atom()`, and a new `TargetTypeRef :: spectra:sp_type_reference()` argument is added before `TargetType`. The arities are: `encode/6`, `decode/6`, `schema/5`. The argument order is `(Format, CallerTypeInfo, TargetTypeRef, TargetType, Data, Config)` for `encode`/`decode` and `(Format, CallerTypeInfo, TargetTypeRef, TargetType, Config)` for `schema`. The separate `Params` argument no longer exists; type-variable bindings are carried on `TargetType` and accessible via `spectra_type:type_args/1`. Update all custom codec modules to the new signatures.

## [0.11.4] - 2026-04-20

### Added
- `spectra_transform`: a compile-time parse transform that embeds type info directly into a module as an exported `__spectra_type_info__/0` function. Opt in per module with `-compile({parse_transform, spectra_transform}).`. This removes the runtime `beam_lib` overhead for modules that use it; the existing fallback remains unchanged, so adoption is gradual.

### Fixed
- `#{}` (empty-map type) in JSON encode/decode now correctly rejects non-empty maps. Previously it silently accepted and discarded all keys, which caused incorrect union disambiguation — for example, a record's JSON object could decode as `#{}` instead of the record.

## [0.11.3] - 2026-04-19

### Fixed
- `spectra_binary_string` and `spectra_string` now use UTF-8 consistently in both directions when converting between strings and binaries. Previously encode used UTF-8 but decode used raw bytes (latin1), so a non-ASCII value did not roundtrip — e.g. encoding `[233]` (`é`) produced `<<195, 169>>`, which decoded back as `[195, 169]`. Invalid UTF-8 input now returns a structured error instead of silently producing garbage.
- `spectra_json_schema` now emits `anyOf` instead of `oneOf` for union types. `oneOf` requires exactly one branch to match, which rejected values in overlapping unions (e.g. `non_neg_integer() | integer()`, where a positive integer matches both branches). `anyOf` matches Erlang's union semantics of "matches at least one branch".

### Changed
- Expanded property-based test coverage for JSON, string, and binary_string roundtrips and schema validation

## [0.11.2] - 2026-04-17

 ### Changed
 - Optimized JSON traversal hot paths for improved performance

 ### Fixed
 - Configured regex module to support Unicode and UCP for pattern constraints

 ## [0.11.1] - 2026-04-14

### Changed
- Optimized JSON traversal performance in `spectra_json` encoding and decoding
- Improved internal consumed keys handling using map matching and list-based structures

## [0.11.0] - 2026-04-12

### Added
- `module_types_cache` configuration with `local`, `persistent`, and `none` modes for controlling how module type information is cached.
- A shared internal config path so encoding, decoding, schema generation, and OpenAPI generation use the same resolved runtime configuration throughout a call.

### Changed
- **Breaking**: Custom codec callbacks now receive an extra config argument. `encode` and `decode` move from arity 6 to 7, and `schema` moves from arity 5 to 6.
- **Breaking**: The old `use_module_types_cache` boolean option is replaced by `module_types_cache`.

## [0.10.0] - 2026-04-08

### Added
- **Elixir struct defaults on decode**: When decoding JSON into an Elixir struct type, `Module:__struct__/0` is called to retrieve field defaults. Missing JSON fields now use the struct's own default value instead of erroring — matching how Elixir itself handles struct initialisation. A field absent from JSON still errors if its declared type does not allow `nil`/`undefined` and the struct's default for that field is `nil` (i.e. no explicit default was set).
- **`only` field-filtering in `-spectra()` attribute**: New `only => [field1, field2]` key restricts which fields are included during encoding, decoding, and schema generation — similar to Jason's `only` option. Filtering is applied at type-extraction time, so no changes are needed in encode/decode/schema modules. Propagates through union types (e.g. `MyStruct | nil`) but does not follow user-type or remote-type references.

## [0.9.4] - 2026-04-02

### Fixed
- **OpenAPI component generation bypasses codec `schema/5`**: When a codec-backed named type or record was referenced as an OpenAPI component via `endpoints_to_openapi`, the codec's `schema/5` callback was never called — the structural schema was generated instead.

## [0.9.3] - 2026-04-01

### Added
- **`spectra_type:update_meta/2`**: New helper that updates a type's metadata map in one call, reducing the boilerplate of paired `get_meta`/`set_meta` calls.
- **`make lint`**: New lint target using `elp lint --rebar --read-config` (also added to CI).

### Changed
- `#sp_user_type_ref{}` and `#sp_remote_type{}` internal records now cache `arity` directly, eliminating repeated `length/1` calls across all serialization and deserialization modules.

## [0.9.2] - 2026-03-27

### Added
- **`spectra_calendar_codec`**: Built-in codec for `calendar:datetime()` and `calendar:date()`. Serialises to/from ISO 8601 strings (`"YYYY-MM-DDTHH:MM:SS"` and `"YYYY-MM-DD"`). Opt-in via the application environment, same pattern as `spectra_dict_codec`.

## [0.9.1] - 2026-03-26

### Fixed
- String/binary constraints (`min_length`, `max_length`, `pattern`) are now correctly enforced when the type body is a remote type alias that resolves to a string/binary type (e.g. Elixir's `String.t()`). Previously the constraints were silently ignored.

## [0.9.0] - 2026-03-24

### Added
- **`spectra_dict_codec`**: Built-in codec for encoding and decoding `dict:dict()` values. Register it via the app env or `-behaviour(spectra_codec)` like any other codec. Mostly to show that codecs can be implemented for types with arity > 0.

### Changed
- **Breaking**: `spectra_codec` callbacks now receive an additional `SpType :: spectra:sp_type()` argument. `encode` and `decode` are now arity 6; `schema` is now arity 5. Existing codec modules must add this argument to all callback clauses. Use `spectra_type:type_args/1` on `SpType` to access concrete type-variable bindings at the call site.

## [0.8.2] - 2026-03-21

### Changed
- README: added reference tables documenting all valid `-spectra()` attribute keys for types/records and function specs, including the `title` vs `summary` distinction.

## [0.8.1] - 2026-03-21

### Added
- **Exported OpenAPI types**: `spectra_openapi` now exports `endpoint_spec/0`, `endpoint_doc/0`, `response_spec/0`, `parameter_spec/0`, `parameter_input_spec/0`, `http_method/0`, `http_status_code/0`, and `openapi_metadata/0`.
- **`parameter_input_spec/0`**: New type for the map passed to `with_parameter/3`. Distinct from the internal `parameter_spec/0` (which includes `module`) — the function merges `module` in automatically.

### Changed
- README overhauled: simpler introductory example, cleaner API reference, restructured Custom Codecs section, added `binary_string`/`string` format example.

## [0.8.0] - 2026-03-19

### Added
- **Custom codecs**: New `spectra_codec` behaviour with `encode/4`, `decode/4`, and optional `schema/4` callbacks. Register codecs via the application environment (`{spectra, [{codecs, #{...}}]}`) or by declaring `-behaviour(spectra_codec)` on the type's own module.
- **Type parameters**: Types can now carry a `type_parameters` field in their `-spectra()` attribute. The value is passed as the 4th argument to codec callbacks, allowing a single codec module to handle multiple parameterised variants.
- **Auto-populate `description` and `deprecated` from type annotations**: Parameters, request bodies, and response headers that reference a type with a `-spectra()` doc annotation now automatically inherit `description` and `deprecated`. Explicit values on the spec still take precedence.
- **Plain atom type refs in `spectra_openapi`**: `spectra_openapi` functions now accept plain atoms as type references (e.g. `user` instead of `{type, user, 0}`), matching the behaviour of `spectra.erl`.

### Changed
- **Breaking**: `with_request_body/4` fourth argument changed from an opts map (`#{content_type => ..., description => ...}`) to a plain `content_type` binary. Pass `description` via the type's `-spectra()` annotation instead.

### Fixed
- **`type_doc/2` now follows type references**: The internal `type_doc/2` function in `spectra_openapi` previously returned an empty description whenever the resolved type was an `#sp_user_type_ref{}` or `#sp_remote_type{}`. It now follows the reference to the underlying type to retrieve its description. Local annotations on the alias take precedence — the reference is only followed when the alias itself carries no `-spectra` doc.

## [0.7.0] - 2026-03-04

### Added
- **`description` and `deprecated` fields for OpenAPI parameters**: `parameter_spec()` now accepts `description => binary()` and `deprecated => boolean()` fields, propagated into the generated OpenAPI output.
- **`description` for request body specs**: `request_body_spec()` now accepts a `description` field.
- **`deprecated` for response header specs**: `header_spec()` now accepts a `deprecated => boolean()` field.
- **Extended `openapi_metadata()`**: Supports additional `info` fields and a top-level `servers` list for multi-server OpenAPI documents.

### Changed
- **Breaking**: `with_request_body/3,4` now takes the schema as the third positional argument. Optional metadata (`content_type`, `description`) is passed as a fourth `Opts` map. Update calls from `with_request_body(E, Method, #{schema => S})` to `with_request_body(E, Method, S)`.

## [0.6.0] - 2026-03-04

### Added
- **`-spectra` attribute for function specs**: You can now annotate `-spec` declarations with a `-spectra()` attribute to attach metadata to functions. The `function_doc()` type supports `summary`, `description`, and `deprecated` fields (distinct from the `type_doc()` fields used for types and records).

### Fixed
- `#sp_union{}` `types` field was declared with a default value instead of a type annotation, which could cause subtle runtime issues.

## [0.5.1] - 2026-03-02

### Added
- **`pre_decoded` / `pre_encoded` options** for `decode/5` and `encode/5`: pass `[pre_decoded]` to skip JSON parsing when your input is already a decoded term, or `[pre_encoded]` to get back a `json:encode_value()` term instead of `iodata()` from `encode/5`.
- **`spectra_openapi:endpoints_to_openapi/3`**: new overload that accepts encode options (e.g. `[pre_encoded]`) for the generated OpenAPI document.

### Changed
- `__spectra_type_info__/0` calls are now cached in `persistent_term` alongside abstract-code lookups, reducing repeated reflection overhead.

## [0.5.0] - 2026-02-26

### Added
- **JSON schema documentation**: Types can now carry `title` and `description` metadata via the `spectra` attribute, which is propagated into generated JSON Schema and OpenAPI output
- **`__spectra_type_info__/0` protocol**: Modules can now expose its `type_info` by exporting the `__spectra_type_info__/0` function. This is an implementation detail in the library. It will be used to pair documentation with types in Elixir, and can later be used for performance and to handle hot code reloading better.

## [0.4.0] - 2026-01-27

### Changed
- **Breaking**: `spectra:schema/3` now returns schema values directly instead of `{ok, Schema}` or `{error, Reason}` tuples.

## [0.3.2] - 2026-01-25

### Changed
- Improved documentation and clarified OTP 27 requirement

## [0.3.0] - 2026-01-20

### Changed
- Upgraded JSON Schema from draft-07 to 2020-12 specification with proper `$schema` field support
- Upgraded OpenAPI spec generation from 3.0 to 3.1 (which natively uses JSON Schema 2020-12)
- Improved remote type handling in enums and parameterized types
- Simplified error handling implementation in preparation for better error messages
- Enhanced null/optional handling with clearer documentation and dedicated tests for undefined/nil behavior in mandatory vs optional map fields

### Internal
- Refactored type utilities into `spectra_util.erl` with renamed functions for consistency
- New tests for typed map fields, parameterized remote types, and enum remote types
- Property-based testing for JSON encoding/schema/decoding consistency (`test/prop_json_encode_schema_consistency.erl`)
- Python validators for JSON Schema 2020-12 and OpenAPI 3.1 standards compliance
- Development tooling improvements including updated `.tool-versions` and enhanced `Makefile` with release safeguards
- Major code simplification in `spectra_binary_string.erl`, `spectra_json.erl`, and `spectra_string.erl`
- Created `sp_error.erl` module for consolidated error handling

## [0.2.0] - 2025-12-14

### Changed
- **Breaking**: Extra fields in JSON objects are now ignored during deserialization instead of causing a `not_matched_fields` error. This affects map, struct (elixir) and record deserialization.

### Notes
- The old strict validation behavior has been commented out with a TODO to potentially add it back as a configuration option in the future
