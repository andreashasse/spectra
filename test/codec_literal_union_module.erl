-module(codec_literal_union_module).

-behaviour(spectra_codec).

-type level() :: low | high.
-type key_code() :: red | blue.
-type tag() :: alpha | beta.
-type level_or_status() :: active | level().
-type extended_tag() :: tag() | gamma.
-type level_map() :: #{level() => binary()}.
-type key_code_map() :: #{key_code() => integer()}.
-type tag_map() :: #{tag() => integer()}.

-export_type([
    level/0,
    key_code/0,
    tag/0,
    level_or_status/0,
    extended_tag/0,
    level_map/0,
    key_code_map/0,
    tag_map/0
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
decode(_, _, _, _, _, _) ->
    continue.

-spec schema(
    atom(), spectra:type_info(), spectra:sp_type_reference(), spectra:sp_type(), spectra:sp_config()
) ->
    spectra_json_schema:json_schema_object() | continue.
schema(json_schema, _CallerTypeInfo, {type, level, 0}, _TargetType, _Config) ->
    #{type => <<"integer">>, enum => [1, 2]};
schema(json_schema, _CallerTypeInfo, {type, key_code, 0}, _TargetType, _Config) ->
    #{type => <<"string">>, pattern => <<"^code_(red|blue)$">>};
schema(_, _, _, _, _) ->
    continue.
