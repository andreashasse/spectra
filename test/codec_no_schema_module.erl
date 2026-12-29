-module(codec_no_schema_module).

%% Module that implements spectra_codec but NOT the optional schema/3 callback.
-behaviour(spectra_codec).

-include("../include/spectra.hrl").

-opaque point() :: {float(), float()}.
-type level() :: low | high.

-export_type([point/0, level/0]).
-export([encode/6, decode/6]).

-spec encode(
    atom(),
    spectra:type_info(),
    spectra:sp_type_reference(),
    spectra:sp_type(),
    dynamic(),
    spectra:sp_config()
) ->
    spectra:codec_encode_result().
encode(_, _CallerTypeInfo, {type, point, 0}, _TargetType, {X, Y}, _Config) when
    is_number(X), is_number(Y)
->
    {ok, [X, Y]};
encode(_, _CallerTypeInfo, {type, point, 0}, _TargetType, Data, _Config) ->
    {error, [sp_error:type_mismatch({type, point, 0}, Data)]}.

-spec decode(
    atom(),
    spectra:type_info(),
    spectra:sp_type_reference(),
    spectra:sp_type(),
    dynamic(),
    spectra:sp_config()
) ->
    spectra:codec_decode_result().
decode(_, _CallerTypeInfo, {type, point, 0}, _TargetType, [X, Y], _Config) when
    is_number(X), is_number(Y)
->
    {ok, {X, Y}};
decode(_, _CallerTypeInfo, {type, point, 0}, _TargetType, Data, _Config) ->
    {error, [sp_error:type_mismatch({type, point, 0}, Data)]}.
