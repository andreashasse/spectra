-module(spectra_calendar_codec).

-moduledoc """
Built-in codec for `calendar:datetime()` and `calendar:date()`.

Serialises to ISO 8601 strings and parses them back:
- `calendar:datetime()` ↔ `"YYYY-MM-DDTHH:MM:SSZ"` (e.g. `"2024-01-15T10:30:00Z"`)
- `calendar:date()` ↔ `"YYYY-MM-DD"` (e.g. `"2024-01-15"`)

`calendar:datetime()` carries no timezone information — values are treated as
UTC. Encoding validates dates, times, and `0..9999` year bounds and always
appends `Z`; decoding requires ASCII digits (rejecting leading `+`/`-` signs)
and the `Z` suffix, rejecting any other offset (e.g. `+01:00`).

If you need full timezone support, use a dedicated datetime library (e.g.
[`qdate`](https://hex.pm/packages/qdate) or
[`calendar_extended`](https://hex.pm/packages/calendar_extended)) and implement
a custom `spectra_codec` behaviour for it.

## Registering

Not active by default. Add to the application environment:

```erlang
{spectra, [
    {codecs, #{
        {calendar, {type, datetime, 0}} => spectra_calendar_codec,
        {calendar, {type, date, 0}} => spectra_calendar_codec
    }}
]}
```

Register only the types you use — registering both is fine, and each is
independent.

## Example

```erlang
-type meeting() :: #{title => binary(), at => calendar:datetime()}.

DT = {{2024, 1, 15}, {10, 30, 0}},
{ok, Encoded} = spectra:encode(json, my_module, meeting, #{title => <<"Standup">>, at => DT}).
%% iolist_to_binary(Encoded) => <<"{\"title\":\"Standup\",\"at\":\"2024-01-15T10:30:00Z\"}">>

{ok, Decoded} = spectra:decode(json, my_module, meeting, iolist_to_binary(Encoded)).
%% => {ok, #{title => <<"Standup">>, at => {{2024,1,15},{10,30,0}}}}
```
""".

-behaviour(spectra_codec).

-export([encode/6, decode/6, schema/5]).

-define(IS_DIGIT(C), (C >= $0 andalso C =< $9)).

-spec encode(
    atom(),
    spectra:type_info(),
    spectra:sp_type_reference(),
    spectra:sp_type(),
    dynamic(),
    spectra:sp_config()
) ->
    spectra:codec_encode_result().
encode(
    json,
    _CallerTypeInfo,
    {type, datetime, 0} = TargetTypeRef,
    _TargetType,
    {{Y, Mo, D} = Date, {H, Mi, S} = Time} = Data,
    _Config
) when
    is_integer(Y),
    is_integer(Mo),
    is_integer(D),
    is_integer(H),
    is_integer(Mi),
    is_integer(S)
->
    case valid_date(Date) andalso valid_time(Time) of
        true -> {ok, format_datetime(Data)};
        false -> {error, [sp_error:type_mismatch(TargetTypeRef, Data)]}
    end;
encode(json, _CallerTypeInfo, {type, datetime, 0} = TargetTypeRef, _TargetType, Data, _Config) ->
    {error, [sp_error:type_mismatch(TargetTypeRef, Data)]};
encode(
    json, _CallerTypeInfo, {type, date, 0} = TargetTypeRef, _TargetType, {Y, Mo, D} = Data, _Config
) when
    is_integer(Y), is_integer(Mo), is_integer(D)
->
    case valid_date(Data) of
        true -> {ok, format_date(Data)};
        false -> {error, [sp_error:type_mismatch(TargetTypeRef, Data)]}
    end;
encode(json, _CallerTypeInfo, {type, date, 0} = TargetTypeRef, _TargetType, Data, _Config) ->
    {error, [sp_error:type_mismatch(TargetTypeRef, Data)]};
encode(_Format, _CallerTypeInfo, _TargetTypeRef, _TargetType, _Data, _Config) ->
    continue.

-spec decode(
    atom(),
    spectra:type_info(),
    spectra:sp_type_reference(),
    spectra:sp_type(),
    term(),
    spectra:sp_config()
) ->
    spectra:codec_decode_result().
decode(json, _CallerTypeInfo, {type, datetime, 0}, _TargetType, Bin, _Config) when
    is_binary(Bin)
->
    case parse_datetime(Bin) of
        {ok, DT} -> {ok, DT};
        error -> {error, [sp_error:type_mismatch({type, datetime, 0}, Bin)]}
    end;
decode(json, _CallerTypeInfo, {type, datetime, 0} = TargetTypeRef, _TargetType, Data, _Config) ->
    {error, [sp_error:type_mismatch(TargetTypeRef, Data)]};
decode(json, _CallerTypeInfo, {type, date, 0}, _TargetType, Bin, _Config) when is_binary(Bin) ->
    case parse_date(Bin) of
        {ok, D} -> {ok, D};
        error -> {error, [sp_error:type_mismatch({type, date, 0}, Bin)]}
    end;
decode(json, _CallerTypeInfo, {type, date, 0} = TargetTypeRef, _TargetType, Data, _Config) ->
    {error, [sp_error:type_mismatch(TargetTypeRef, Data)]};
decode(_Format, _CallerTypeInfo, _TargetTypeRef, _TargetType, _Data, _Config) ->
    continue.

-spec schema(
    atom(), spectra:type_info(), spectra:sp_type_reference(), spectra:sp_type(), spectra:sp_config()
) ->
    map() | continue.
schema(json_schema, _CallerTypeInfo, {type, datetime, 0}, _TargetType, _Config) ->
    #{type => <<"string">>, format => <<"date-time">>};
schema(json_schema, _CallerTypeInfo, {type, date, 0}, _TargetType, _Config) ->
    #{type => <<"string">>, format => <<"date">>};
schema(_Format, _CallerTypeInfo, _TargetTypeRef, _TargetType, _Config) ->
    continue.

%% Internal helpers

-spec format_datetime(calendar:datetime()) -> binary().
format_datetime({{Y, Mo, D}, {H, Mi, S}}) ->
    <<
        (Y div 1000 + $0),
        (Y div 100 rem 10 + $0),
        (Y div 10 rem 10 + $0),
        (Y rem 10 + $0),
        $-,
        (Mo div 10 + $0),
        (Mo rem 10 + $0),
        $-,
        (D div 10 + $0),
        (D rem 10 + $0),
        $T,
        (H div 10 + $0),
        (H rem 10 + $0),
        $:,
        (Mi div 10 + $0),
        (Mi rem 10 + $0),
        $:,
        (S div 10 + $0),
        (S rem 10 + $0),
        $Z
    >>.

-spec format_date(calendar:date()) -> binary().
format_date({Y, Mo, D}) ->
    <<
        (Y div 1000 + $0),
        (Y div 100 rem 10 + $0),
        (Y div 10 rem 10 + $0),
        (Y rem 10 + $0),
        $-,
        (Mo div 10 + $0),
        (Mo rem 10 + $0),
        $-,
        (D div 10 + $0),
        (D rem 10 + $0)
    >>.

-spec parse_datetime(binary()) -> {ok, calendar:datetime()} | error.
parse_datetime(
    <<Y1, Y2, Y3, Y4, $-, Mo1, Mo2, $-, D1, D2, $T, H1, H2, $:, Mi1, Mi2, $:, S1, S2, $Z>>
) when
    ?IS_DIGIT(Y1),
    ?IS_DIGIT(Y2),
    ?IS_DIGIT(Y3),
    ?IS_DIGIT(Y4),
    ?IS_DIGIT(Mo1),
    ?IS_DIGIT(Mo2),
    ?IS_DIGIT(D1),
    ?IS_DIGIT(D2),
    ?IS_DIGIT(H1),
    ?IS_DIGIT(H2),
    ?IS_DIGIT(Mi1),
    ?IS_DIGIT(Mi2),
    ?IS_DIGIT(S1),
    ?IS_DIGIT(S2)
->
    Date = {digits4(Y1, Y2, Y3, Y4), digits2(Mo1, Mo2), digits2(D1, D2)},
    Time = {digits2(H1, H2), digits2(Mi1, Mi2), digits2(S1, S2)},
    case valid_date(Date) andalso valid_time(Time) of
        true -> {ok, {Date, Time}};
        false -> error
    end;
parse_datetime(_) ->
    error.

-spec parse_date(binary()) -> {ok, calendar:date()} | error.
parse_date(<<Y1, Y2, Y3, Y4, $-, Mo1, Mo2, $-, D1, D2>>) when
    ?IS_DIGIT(Y1),
    ?IS_DIGIT(Y2),
    ?IS_DIGIT(Y3),
    ?IS_DIGIT(Y4),
    ?IS_DIGIT(Mo1),
    ?IS_DIGIT(Mo2),
    ?IS_DIGIT(D1),
    ?IS_DIGIT(D2)
->
    Date = {digits4(Y1, Y2, Y3, Y4), digits2(Mo1, Mo2), digits2(D1, D2)},
    case valid_date(Date) of
        true -> {ok, Date};
        false -> error
    end;
parse_date(_) ->
    error.

-spec digits2(byte(), byte()) -> integer().
digits2(D1, D2) ->
    (D1 - $0) * 10 + (D2 - $0).

-spec digits4(byte(), byte(), byte(), byte()) -> integer().
digits4(D1, D2, D3, D4) ->
    (D1 - $0) * 1000 + (D2 - $0) * 100 + (D3 - $0) * 10 + (D4 - $0).

-spec valid_date(calendar:date()) -> boolean().
valid_date({Y, _Mo, _D} = Date) ->
    Y >= 0 andalso Y =< 9999 andalso calendar:valid_date(Date).

-spec valid_time(calendar:time()) -> boolean().
valid_time({H, Mi, S}) ->
    H >= 0 andalso H =< 23 andalso
        Mi >= 0 andalso Mi =< 59 andalso
        S >= 0 andalso S =< 59.
