-module(stored_true_codec).
-behaviour(spectra_codec).

-export([encode/6, decode/6, schema/5]).

-type yes() :: true.
-export_type([yes/0]).

encode(_Format, _CallerTypeInfo, _TargetTypeRef, _TargetType, _Data, _Config) ->
    continue.

decode(json, _CallerTypeInfo, {type, yes, 0}, _TargetType, <<"true">>, _Config) ->
    {ok, true};
decode(_Format, _CallerTypeInfo, _TargetTypeRef, _TargetType, _Input, _Config) ->
    continue.

schema(_Format, _CallerTypeInfo, _TargetTypeRef, _TargetType, _Config) ->
    continue.
