-module(native_record_codec).

-behaviour(spectra_codec).

-export([encode/6, decode/6, schema/5]).

-export_record([token]).

-record #token{value :: binary()}.

encode(json, _TypeInfo, {record, token}, _Type, #token{value = Value}, _Config) ->
    {ok, Value};
encode(_, _, _, _, _, _) ->
    continue.

decode(json, _TypeInfo, {record, token}, _Type, Value, _Config) when is_binary(Value) ->
    {ok, #token{value = Value}};
decode(_, _, _, _, _, _) ->
    continue.

schema(json_schema, _TypeInfo, {record, token}, _Type, _Config) ->
    #{type => <<"string">>};
schema(_, _, _, _, _) ->
    continue.
