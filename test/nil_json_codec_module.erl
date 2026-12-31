-module(nil_json_codec_module).

-behaviour(spectra_codec).

-export([encode/6, decode/6, schema/5]).

-compile(nowarn_unused_type).

-type t() :: map().

encode(json, _CallerTypeInfo, {type, t, 0}, _TargetType, Data, _Config) ->
    {ok, Data}.

decode(json, _CallerTypeInfo, {type, t, 0}, _TargetType, Data, _Config) ->
    {ok, Data}.

schema(json_schema, _CallerTypeInfo, {type, t, 0}, _TargetType, _Config) ->
    #{type => <<"object">>, examples => [#{a => nil}]}.
