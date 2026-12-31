-module(codec_american_behavior_module).

-behavior(spectra_codec).

-opaque tag() :: {tag, binary()}.

-export_type([tag/0]).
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
encode(_, _CallerTypeInfo, {type, tag, 0}, _TargetType, {tag, Bin}, _Config) when is_binary(Bin) ->
    {ok, <<"tag:", Bin/binary>>};
encode(_, _CallerTypeInfo, {type, tag, 0}, _TargetType, Data, _Config) ->
    {error, [sp_error:type_mismatch({type, tag, 0}, Data)]};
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
decode(_, _CallerTypeInfo, {type, tag, 0}, _TargetType, <<"tag:", Bin/binary>>, _Config) ->
    {ok, {tag, Bin}};
decode(_, _CallerTypeInfo, {type, tag, 0}, _TargetType, Data, _Config) ->
    {error, [sp_error:type_mismatch({type, tag, 0}, Data)]};
decode(_, _, _, _, _, _) ->
    continue.
