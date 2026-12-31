-module(codec_token_schema_codec).

-behaviour(spectra_codec).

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
encode(_, _CallerTypeInfo, {type, token, 0}, _TargetType, {token, Bin}, _Config) when
    is_binary(Bin)
->
    {ok, Bin};
encode(_, _CallerTypeInfo, {type, token, 0}, _TargetType, Data, _Config) ->
    {error, [sp_error:type_mismatch({type, token, 0}, Data)]}.

-spec decode(
    atom(),
    spectra:type_info(),
    spectra:sp_type_reference(),
    spectra:sp_type(),
    dynamic(),
    spectra:sp_config()
) ->
    spectra:codec_decode_result().
decode(_, _CallerTypeInfo, {type, token, 0}, _TargetType, Bin, _Config) when is_binary(Bin) ->
    {ok, {token, Bin}};
decode(_, _CallerTypeInfo, {type, token, 0}, _TargetType, Data, _Config) ->
    {error, [sp_error:type_mismatch({type, token, 0}, Data)]}.

-spec schema(
    atom(), spectra:type_info(), spectra:sp_type_reference(), spectra:sp_type(), spectra:sp_config()
) ->
    spectra_json_schema:json_schema_object().
schema(json_schema, _CallerTypeInfo, {type, token, 0}, _TargetType, _Config) ->
    #{type => <<"string">>}.
