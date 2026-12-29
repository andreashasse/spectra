-module(codec_literal_union_module).

-behaviour(spectra_codec).

-record(rec_key, {id :: binary()}).
-record(arr_rec, {x :: integer()}).
-record(ambig_rec, {id :: binary()}).
-record(plain_rec, {id :: binary()}).

-type level() :: low | high.
-type key_code() :: red | blue.
-type tag() :: alpha | beta.
-type level_or_status() :: active | level().
-type extended_tag() :: tag() | gamma.
-type nested_level_union() :: level_or_status() | inactive.
-type level_map() :: #{level() => binary()}.
-type key_code_map() :: #{key_code() => integer()}.
-type tag_map() :: #{tag() => integer()}.
-type rec_key_map() :: #{#rec_key{} => integer()}.
-type arr_rec_map() :: #{#arr_rec{} => integer()}.
-type ambig_rec_map() :: #{#ambig_rec{} => integer()}.
-type plain_rec_map() :: #{#plain_rec{} => integer()}.

-type format_only_id() :: binary().
-type format_only_id_map() :: #{format_only_id() => integer()}.
-type empty_schema_id() :: binary().
-type empty_schema_id_map() :: #{empty_schema_id() => integer()}.
-opaque empty_schema_pair() :: {integer(), integer()}.
-type empty_schema_pair_map() :: #{empty_schema_pair() => integer()}.
-opaque const_str_key() :: {const_key, binary()}.
-type const_str_key_map() :: #{const_str_key() => integer()}.
-type const_int_key() :: binary().
-type const_int_key_map() :: #{const_int_key() => integer()}.
-opaque type_list_str_key() :: {tl_key, binary()}.
-type type_list_str_key_map() :: #{type_list_str_key() => integer()}.
-type type_list_nullable_key() :: binary().
-type type_list_nullable_key_map() :: #{type_list_nullable_key() => integer()}.
-opaque enum_str_key() :: {enum_key, atom()}.
-type enum_str_key_map() :: #{enum_str_key() => integer()}.
-type enum_mixed_key() :: binary().
-type enum_mixed_key_map() :: #{enum_mixed_key() => integer()}.
-opaque anyof_str_key() :: {anyof_key, atom()}.
-type anyof_str_key_map() :: #{anyof_str_key() => integer()}.
-type anyof_mixed_key() :: binary().
-type anyof_mixed_key_map() :: #{anyof_mixed_key() => integer()}.
-type anyof_unknown_key() :: binary().
-type anyof_unknown_key_map() :: #{anyof_unknown_key() => integer()}.
-type anyof_empty_key() :: binary().
-type anyof_empty_key_map() :: #{anyof_empty_key() => integer()}.
-opaque oneof_str_key() :: {oneof_key, atom()}.
-type oneof_str_key_map() :: #{oneof_str_key() => integer()}.
-type oneof_int_key() :: binary().
-type oneof_int_key_map() :: #{oneof_int_key() => integer()}.
-opaque param_key() :: {param_key, binary()}.
-type param_key_alias() :: param_key().

-export_type([
    level/0,
    key_code/0,
    tag/0,
    level_or_status/0,
    extended_tag/0,
    nested_level_union/0,
    level_map/0,
    key_code_map/0,
    tag_map/0,
    rec_key_map/0,
    arr_rec_map/0,
    ambig_rec_map/0,
    plain_rec_map/0,
    format_only_id/0,
    format_only_id_map/0,
    empty_schema_id/0,
    empty_schema_id_map/0,
    empty_schema_pair/0,
    empty_schema_pair_map/0,
    const_str_key/0,
    const_str_key_map/0,
    const_int_key/0,
    const_int_key_map/0,
    type_list_str_key/0,
    type_list_str_key_map/0,
    type_list_nullable_key/0,
    type_list_nullable_key_map/0,
    enum_str_key/0,
    enum_str_key_map/0,
    enum_mixed_key/0,
    enum_mixed_key_map/0,
    anyof_str_key/0,
    anyof_str_key_map/0,
    anyof_mixed_key/0,
    anyof_mixed_key_map/0,
    anyof_unknown_key/0,
    anyof_unknown_key_map/0,
    anyof_empty_key/0,
    anyof_empty_key_map/0,
    oneof_str_key/0,
    oneof_str_key_map/0,
    oneof_int_key/0,
    oneof_int_key_map/0,
    param_key/0,
    param_key_alias/0
]).
-export([encode/6, decode/6, schema/5]).

-spec encode(
    atom(),
    spectra:type_info(),
    spectra:sp_type_reference(),
    spectra:sp_type(),
    dynamic(),
    spectra:sp_config()
) ->
    spectra:codec_encode_result().
encode(_, _CallerTypeInfo, {type, level, 0}, _TargetType, low, _Config) ->
    {ok, 1};
encode(_, _CallerTypeInfo, {type, level, 0}, _TargetType, high, _Config) ->
    {ok, 2};
encode(_, _CallerTypeInfo, {type, level, 0}, _TargetType, Data, _Config) ->
    {error, [sp_error:type_mismatch({type, level, 0}, Data)]};
encode(_, _CallerTypeInfo, {type, key_code, 0}, _TargetType, red, _Config) ->
    {ok, <<"code_red">>};
encode(_, _CallerTypeInfo, {type, key_code, 0}, _TargetType, blue, _Config) ->
    {ok, <<"code_blue">>};
encode(_, _CallerTypeInfo, {type, key_code, 0}, _TargetType, Data, _Config) ->
    {error, [sp_error:type_mismatch({type, key_code, 0}, Data)]};
encode(_, _CallerTypeInfo, {type, format_only_id, 0}, _TargetType, Bin, _Config) when
    is_binary(Bin)
->
    {ok, Bin};
encode(_, _CallerTypeInfo, {type, format_only_id, 0}, _TargetType, Data, _Config) ->
    {error, [sp_error:type_mismatch({type, format_only_id, 0}, Data)]};
encode(_, _, _, _, _, _) ->
    continue.

-spec decode(
    atom(),
    spectra:type_info(),
    spectra:sp_type_reference(),
    spectra:sp_type(),
    dynamic(),
    spectra:sp_config()
) ->
    spectra:codec_decode_result().
decode(_, _CallerTypeInfo, {type, level, 0}, _TargetType, 1, _Config) ->
    {ok, low};
decode(_, _CallerTypeInfo, {type, level, 0}, _TargetType, 2, _Config) ->
    {ok, high};
decode(_, _CallerTypeInfo, {type, level, 0}, _TargetType, Data, _Config) ->
    {error, [sp_error:type_mismatch({type, level, 0}, Data)]};
decode(_, _CallerTypeInfo, {type, key_code, 0}, _TargetType, <<"code_red">>, _Config) ->
    {ok, red};
decode(_, _CallerTypeInfo, {type, key_code, 0}, _TargetType, <<"code_blue">>, _Config) ->
    {ok, blue};
decode(_, _CallerTypeInfo, {type, key_code, 0}, _TargetType, Data, _Config) ->
    {error, [sp_error:type_mismatch({type, key_code, 0}, Data)]};
decode(_, _CallerTypeInfo, {type, format_only_id, 0}, _TargetType, Bin, _Config) when
    is_binary(Bin)
->
    {ok, Bin};
decode(_, _CallerTypeInfo, {type, format_only_id, 0}, _TargetType, Data, _Config) ->
    {error, [sp_error:type_mismatch({type, format_only_id, 0}, Data)]};
decode(_, _, _, _, _, _) ->
    continue.

-spec schema(
    atom(), spectra:type_info(), spectra:sp_type_reference(), spectra:sp_type(), spectra:sp_config()
) ->
    map() | continue.
schema(json_schema, _CallerTypeInfo, {type, level, 0}, _TargetType, _Config) ->
    #{type => <<"integer">>, enum => [1, 2]};
schema(json_schema, _CallerTypeInfo, {type, key_code, 0}, _TargetType, _Config) ->
    #{type => <<"string">>, pattern => <<"^code_(red|blue)$">>};
schema(json_schema, _CallerTypeInfo, {record, rec_key}, _TargetType, _Config) ->
    #{type => <<"string">>, pattern => <<"^rk_">>};
schema(json_schema, _CallerTypeInfo, {record, arr_rec}, _TargetType, _Config) ->
    #{type => <<"array">>, items => #{type => <<"integer">>}};
schema(json_schema, _CallerTypeInfo, {record, ambig_rec}, _TargetType, _Config) ->
    #{};
schema(json_schema, _CallerTypeInfo, {type, format_only_id, 0}, _TargetType, _Config) ->
    #{format => <<"uuid">>};
schema(json_schema, _CallerTypeInfo, {type, empty_schema_id, 0}, _TargetType, _Config) ->
    #{};
schema(json_schema, _CallerTypeInfo, {type, empty_schema_pair, 0}, _TargetType, _Config) ->
    #{};
schema(json_schema, _CallerTypeInfo, {type, const_str_key, 0}, _TargetType, _Config) ->
    #{const => <<"fixed">>};
schema(json_schema, _CallerTypeInfo, {type, const_int_key, 0}, _TargetType, _Config) ->
    #{const => 42};
schema(json_schema, _CallerTypeInfo, {type, type_list_str_key, 0}, _TargetType, _Config) ->
    #{type => [<<"string">>]};
schema(json_schema, _CallerTypeInfo, {type, type_list_nullable_key, 0}, _TargetType, _Config) ->
    #{type => [<<"string">>, <<"null">>]};
schema(json_schema, _CallerTypeInfo, {type, enum_str_key, 0}, _TargetType, _Config) ->
    #{enum => [<<"x">>, <<"y">>]};
schema(json_schema, _CallerTypeInfo, {type, enum_mixed_key, 0}, _TargetType, _Config) ->
    #{enum => [<<"x">>, 1]};
schema(json_schema, _CallerTypeInfo, {type, anyof_str_key, 0}, _TargetType, _Config) ->
    #{anyOf => [#{type => <<"string">>}, #{const => <<"x">>}]};
schema(json_schema, _CallerTypeInfo, {type, anyof_mixed_key, 0}, _TargetType, _Config) ->
    #{anyOf => [#{type => <<"string">>}, #{type => <<"integer">>}]};
schema(json_schema, _CallerTypeInfo, {type, anyof_unknown_key, 0}, _TargetType, _Config) ->
    #{anyOf => [#{type => <<"string">>}, #{format => <<"uuid">>}]};
schema(json_schema, _CallerTypeInfo, {type, anyof_empty_key, 0}, _TargetType, _Config) ->
    #{anyOf => []};
schema(json_schema, _CallerTypeInfo, {type, oneof_str_key, 0}, _TargetType, _Config) ->
    #{oneOf => [#{type => <<"string">>}, #{enum => [<<"x">>]}]};
schema(json_schema, _CallerTypeInfo, {type, oneof_int_key, 0}, _TargetType, _Config) ->
    #{oneOf => [#{type => <<"integer">>}, #{type => <<"boolean">>}]};
schema(json_schema, _CallerTypeInfo, {type, param_key, 0}, TargetType, _Config) ->
    case spectra_type:parameters(TargetType) of
        #{pattern := Pat} -> #{type => <<"string">>, pattern => Pat};
        _ -> #{type => <<"integer">>}
    end;
schema(_, _, _, _, _) ->
    continue.
