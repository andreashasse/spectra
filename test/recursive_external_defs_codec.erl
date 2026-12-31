-module(recursive_external_defs_codec).

-behaviour(spectra_codec).

-export([encode/6, decode/6, schema/5]).

encode(json, _TypeInfo, _TypeRef, _Type, Data, _Config) ->
    {ok, Data}.

decode(json, _TypeInfo, _TypeRef, _Type, Data, _Config) ->
    {ok, Data}.

schema(json_schema, _TypeInfo, _TypeRef, _Type, _Config) ->
    #{
        '$defs' => #{
            <<"NodeT0">> => #{
                type => <<"object">>,
                properties => #{
                    <<"value">> => #{type => <<"integer">>},
                    <<"next">> => #{'$ref' => <<"#/$defs/NodeT0">>}
                },
                required => [<<"value">>]
            }
        },
        '$ref' => <<"#/$defs/NodeT0">>
    }.
