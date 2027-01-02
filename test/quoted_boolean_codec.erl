-module(quoted_boolean_codec).
-behaviour(spectra_codec).

-export([encode/6, decode/6, schema/5]).

-type yes() :: true.
-type no() :: false.
-export_type([yes/0, no/0]).

encode(_Format, _CallerTypeInfo, _TargetTypeRef, _TargetType, _Data, _Config) ->
    continue.

decode(json, _CallerTypeInfo, {type, yes, 0}, _TargetType, <<"true">>, _Config) ->
    {ok, true};
decode(json, _CallerTypeInfo, {type, no, 0}, _TargetType, <<"false">>, _Config) ->
    {ok, false};
decode(_Format, _CallerTypeInfo, _TargetTypeRef, _TargetType, _Input, _Config) ->
    continue.

schema(_Format, _CallerTypeInfo, _TargetTypeRef, _TargetType, _Config) ->
    continue.
