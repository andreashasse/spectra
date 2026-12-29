-module(missing_remote_codec_helper).

-behaviour(spectra_codec).

-include("../include/spectra.hrl").

-type custom_maybe() :: binary() | undefined.

-export_type([custom_maybe/0]).
-export([encode/6, decode/6, schema/5]).

-spec encode(
    atom(),
    spectra:type_info(),
    spectra:sp_type_reference(),
    spectra:sp_type(),
    dynamic(),
    spectra:sp_config()
) -> spectra:codec_encode_result().
encode(json, _CallerTypeInfo, {type, TypeName, 0}, _TargetType, undefined, _Config) when
    TypeName =:= custom_maybe orelse TypeName =:= codec_alias_inner
->
    {ok, <<"NONE">>};
encode(json, _CallerTypeInfo, {type, TypeName, 0}, _TargetType, Bin, _Config) when
    (TypeName =:= custom_maybe orelse TypeName =:= codec_alias_inner) andalso is_binary(Bin)
->
    {ok, Bin};
encode(json, _CallerTypeInfo, {type, TypeName, 0}, _TargetType, Data, _Config) when
    TypeName =:= custom_maybe orelse TypeName =:= codec_alias_inner
->
    {error, [sp_error:type_mismatch({type, TypeName, 0}, Data)]};
encode(_, _, _, _, _, _) ->
    continue.

-spec decode(
    atom(),
    spectra:type_info(),
    spectra:sp_type_reference(),
    spectra:sp_type(),
    dynamic(),
    spectra:sp_config()
) -> spectra:codec_decode_result().
decode(json, _CallerTypeInfo, {type, TypeName, 0}, _TargetType, <<"NONE">>, _Config) when
    TypeName =:= custom_maybe orelse TypeName =:= codec_alias_inner
->
    {ok, undefined};
decode(json, _CallerTypeInfo, {type, TypeName, 0}, _TargetType, Bin, _Config) when
    (TypeName =:= custom_maybe orelse TypeName =:= codec_alias_inner) andalso is_binary(Bin)
->
    {ok, Bin};
decode(json, _CallerTypeInfo, {type, TypeName, 0}, _TargetType, Data, _Config) when
    TypeName =:= custom_maybe orelse TypeName =:= codec_alias_inner
->
    {error, [sp_error:type_mismatch({type, TypeName, 0}, Data)]};
decode(_, _, _, _, _, _) ->
    continue.

-spec schema(
    atom(), spectra:type_info(), spectra:sp_type_reference(), spectra:sp_type(), spectra:sp_config()
) -> map() | continue.
schema(json_schema, _CallerTypeInfo, {type, TypeName, 0}, _TargetType, _Config) when
    TypeName =:= custom_maybe orelse TypeName =:= codec_alias_inner
->
    #{type => <<"string">>};
schema(_, _, _, _, _) ->
    continue.
