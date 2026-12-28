-module(calendar_codec_test).

-compile(nowarn_missing_spec).

-include_lib("eunit/include/eunit.hrl").
-include("../include/spectra.hrl").

datetime_codec_test_() ->
    {foreach,
        fun() ->
            application:set_env(spectra, codecs, #{
                {calendar, {type, datetime, 0}} => spectra_calendar_codec
            })
        end,
        fun(_) -> application:unset_env(spectra, codecs) end, [
            fun(_) -> fun datetime_encode/0 end,
            fun(_) -> fun datetime_encode_bad_value/0 end,
            fun(_) -> fun datetime_decode/0 end,
            fun(_) -> fun datetime_decode_bad_string/0 end,
            fun(_) -> fun datetime_decode_non_binary/0 end,
            fun(_) -> fun datetime_decode_missing_timezone/0 end,
            fun(_) -> fun datetime_decode_non_digit_bytes/0 end,
            fun(_) -> fun datetime_decode_invalid_month/0 end,
            fun(_) -> fun datetime_decode_invalid_time/0 end,
            fun(_) -> fun datetime_schema/0 end,
            fun(_) -> fun datetime_roundtrip/0 end,
            fun(_) -> fun datetime_wire_roundtrip/0 end,
            fun(_) -> fun datetime_top_level_json/0 end
        ]}.

date_codec_test_() ->
    {foreach,
        fun() ->
            application:set_env(spectra, codecs, #{
                {calendar, {type, date, 0}} => spectra_calendar_codec
            })
        end,
        fun(_) -> application:unset_env(spectra, codecs) end, [
            fun(_) -> fun date_encode/0 end,
            fun(_) -> fun date_encode_bad_value/0 end,
            fun(_) -> fun date_decode/0 end,
            fun(_) -> fun date_decode_bad_string/0 end,
            fun(_) -> fun date_decode_non_digit_bytes/0 end,
            fun(_) -> fun date_decode_invalid_month/0 end,
            fun(_) -> fun date_schema/0 end,
            fun(_) -> fun date_roundtrip/0 end,
            fun(_) -> fun date_wire_roundtrip/0 end,
            fun(_) -> fun date_top_level_json/0 end
        ]}.

%% -----------------------------------------------------------------------
%% calendar:datetime()
%% -----------------------------------------------------------------------

datetime_encode() ->
    ?assertEqual(
        {ok, #{<<"title">> => <<"Party">>, <<"at">> => <<"2024-01-15T10:30:00Z">>}},
        spectra:encode(
            json,
            calendar_codec_module,
            {type, event, 0},
            #{title => <<"Party">>, at => {{2024, 1, 15}, {10, 30, 0}}},
            [pre_encoded]
        )
    ).

datetime_encode_bad_value() ->
    ?assertMatch(
        {error, [_]},
        spectra:encode(
            json,
            calendar_codec_module,
            {type, event, 0},
            #{title => <<"Party">>, at => not_a_datetime},
            [pre_encoded]
        )
    ).

datetime_decode() ->
    ?assertEqual(
        {ok, #{title => <<"Party">>, at => {{2024, 1, 15}, {10, 30, 0}}}},
        spectra:decode(
            json,
            calendar_codec_module,
            {type, event, 0},
            #{<<"title">> => <<"Party">>, <<"at">> => <<"2024-01-15T10:30:00Z">>},
            [pre_decoded]
        )
    ).

datetime_decode_bad_string() ->
    ?assertMatch(
        {error, [_]},
        spectra:decode(
            json,
            calendar_codec_module,
            {type, event, 0},
            #{<<"title">> => <<"Party">>, <<"at">> => <<"not-a-date">>},
            [pre_decoded]
        )
    ).

datetime_decode_non_binary() ->
    ?assertMatch(
        {error, [_]},
        spectra:decode(
            json,
            calendar_codec_module,
            {type, event, 0},
            #{<<"title">> => <<"Party">>, <<"at">> => 12345},
            [pre_decoded]
        )
    ).

datetime_decode_missing_timezone() ->
    %% datetime without Z must be rejected
    ?assertMatch(
        {error, [_]},
        spectra:decode(
            json,
            calendar_codec_module,
            {type, event, 0},
            #{<<"title">> => <<"Party">>, <<"at">> => <<"2024-01-15T10:30:00">>},
            [pre_decoded]
        )
    ).

datetime_decode_non_digit_bytes() ->
    %% "2024-0a-15T10:30:00" has a non-digit byte — must return error, not crash
    ?assertMatch(
        {error, [_]},
        spectra:decode(
            json,
            calendar_codec_module,
            {type, event, 0},
            #{<<"title">> => <<"Party">>, <<"at">> => <<"2024-0a-15T10:30:00Z">>},
            [pre_decoded]
        )
    ).

datetime_decode_invalid_month() ->
    %% "2024-99-01" is the right shape but an out-of-range month
    ?assertMatch(
        {error, [_]},
        spectra:decode(
            json,
            calendar_codec_module,
            {type, event, 0},
            #{<<"title">> => <<"Party">>, <<"at">> => <<"2024-99-01T00:00:00Z">>},
            [pre_decoded]
        )
    ).

datetime_decode_invalid_time() ->
    %% "25:00:00" is out of range for hours
    ?assertMatch(
        {error, [_]},
        spectra:decode(
            json,
            calendar_codec_module,
            {type, event, 0},
            #{<<"title">> => <<"Party">>, <<"at">> => <<"2024-01-15T25:00:00Z">>},
            [pre_decoded]
        )
    ).

datetime_schema() ->
    Schema = spectra:schema(json_schema, calendar_codec_module, {type, event, 0}, [pre_encoded]),
    ?assertMatch(
        #{properties := #{<<"at">> := #{type := <<"string">>, format := <<"date-time">>}}},
        Schema
    ).

datetime_roundtrip() ->
    DT = {{2024, 6, 1}, {18, 0, 0}},
    Event = #{title => <<"Summer party">>, at => DT},
    {ok, Encoded} = spectra:encode(
        json, calendar_codec_module, {type, event, 0}, Event, [pre_encoded]
    ),
    ?assertEqual(
        {ok, Event},
        spectra:decode(json, calendar_codec_module, {type, event, 0}, Encoded, [pre_decoded])
    ).

datetime_wire_roundtrip() ->
    DT = {{2024, 6, 1}, {18, 0, 0}},
    Event = #{title => <<"Summer party">>, at => DT},
    {ok, Encoded} = spectra:encode(json, calendar_codec_module, {type, event, 0}, Event),
    ?assertEqual(
        {ok, Event},
        spectra:decode(json, calendar_codec_module, {type, event, 0}, iolist_to_binary(Encoded))
    ).

datetime_top_level_json() ->
    DT = {{2024, 1, 15}, {10, 30, 0}},
    {ok, Encoded} = spectra:encode(json, calendar, {type, datetime, 0}, DT),
    JsonBin = iolist_to_binary(Encoded),
    ?assertEqual(<<"\"2024-01-15T10:30:00Z\"">>, JsonBin),
    ?assertEqual(
        {ok, DT},
        spectra:decode(json, calendar, {type, datetime, 0}, JsonBin)
    ),
    ?assertMatch(
        {error, [#sp_error{location = [], type = decode_error}]},
        spectra:decode(json, calendar, {type, datetime, 0}, <<"2024-01-15T10:30:00Z">>)
    ).

%% -----------------------------------------------------------------------
%% calendar:date()
%% -----------------------------------------------------------------------

date_encode() ->
    ?assertEqual(
        {ok, #{<<"title">> => <<"Dentist">>, <<"on">> => <<"2024-03-20">>}},
        spectra:encode(
            json,
            calendar_codec_module,
            {type, appointment, 0},
            #{title => <<"Dentist">>, on => {2024, 3, 20}},
            [pre_encoded]
        )
    ).

date_encode_bad_value() ->
    ?assertMatch(
        {error, [_]},
        spectra:encode(
            json,
            calendar_codec_module,
            {type, appointment, 0},
            #{title => <<"Dentist">>, on => not_a_date},
            [pre_encoded]
        )
    ).

date_decode() ->
    ?assertEqual(
        {ok, #{title => <<"Dentist">>, on => {2024, 3, 20}}},
        spectra:decode(
            json,
            calendar_codec_module,
            {type, appointment, 0},
            #{<<"title">> => <<"Dentist">>, <<"on">> => <<"2024-03-20">>},
            [pre_decoded]
        )
    ).

date_decode_bad_string() ->
    ?assertMatch(
        {error, [_]},
        spectra:decode(
            json,
            calendar_codec_module,
            {type, appointment, 0},
            #{<<"title">> => <<"Dentist">>, <<"on">> => <<"not-a-date">>},
            [pre_decoded]
        )
    ).

date_decode_non_digit_bytes() ->
    %% "2024-0a-15" has a non-digit byte — must return error, not crash
    ?assertMatch(
        {error, [_]},
        spectra:decode(
            json,
            calendar_codec_module,
            {type, appointment, 0},
            #{<<"title">> => <<"Dentist">>, <<"on">> => <<"2024-0a-15">>},
            [pre_decoded]
        )
    ).

date_decode_invalid_month() ->
    %% month 99 is out of range
    ?assertMatch(
        {error, [_]},
        spectra:decode(
            json,
            calendar_codec_module,
            {type, appointment, 0},
            #{<<"title">> => <<"Dentist">>, <<"on">> => <<"2024-99-01">>},
            [pre_decoded]
        )
    ).

date_schema() ->
    Schema = spectra:schema(
        json_schema, calendar_codec_module, {type, appointment, 0}, [pre_encoded]
    ),
    ?assertMatch(
        #{properties := #{<<"on">> := #{type := <<"string">>, format := <<"date">>}}},
        Schema
    ).

date_roundtrip() ->
    Date = {2024, 12, 25},
    Appt = #{title => <<"Christmas">>, on => Date},
    {ok, Encoded} = spectra:encode(
        json, calendar_codec_module, {type, appointment, 0}, Appt, [pre_encoded]
    ),
    ?assertEqual(
        {ok, Appt},
        spectra:decode(
            json, calendar_codec_module, {type, appointment, 0}, Encoded, [pre_decoded]
        )
    ).

date_wire_roundtrip() ->
    Date = {2024, 12, 25},
    Appt = #{title => <<"Christmas">>, on => Date},
    {ok, Encoded} = spectra:encode(json, calendar_codec_module, {type, appointment, 0}, Appt),
    ?assertEqual(
        {ok, Appt},
        spectra:decode(
            json, calendar_codec_module, {type, appointment, 0}, iolist_to_binary(Encoded)
        )
    ).

date_top_level_json() ->
    Date = {2024, 3, 20},
    {ok, Encoded} = spectra:encode(json, calendar, {type, date, 0}, Date),
    JsonBin = iolist_to_binary(Encoded),
    ?assertEqual(<<"\"2024-03-20\"">>, JsonBin),
    ?assertEqual(
        {ok, Date},
        spectra:decode(json, calendar, {type, date, 0}, JsonBin)
    ),
    ?assertMatch(
        {error, [#sp_error{location = [], type = decode_error}]},
        spectra:decode(json, calendar, {type, date, 0}, <<"2024-03-20">>)
    ).
