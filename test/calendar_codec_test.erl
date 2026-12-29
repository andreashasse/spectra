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
            fun(_) -> fun datetime_encode_invalid_date/0 end,
            fun(_) -> fun datetime_encode_invalid_time/0 end,
            fun(_) -> fun datetime_encode_year_bounds/0 end,
            fun(_) -> fun datetime_decode/0 end,
            fun(_) -> fun datetime_decode_bad_string/0 end,
            fun(_) -> fun datetime_decode_non_binary/0 end,
            fun(_) -> fun datetime_decode_missing_timezone/0 end,
            fun(_) -> fun datetime_decode_non_digit_bytes/0 end,
            fun(_) -> fun datetime_decode_signed_components/0 end,
            fun(_) -> fun datetime_decode_invalid_month/0 end,
            fun(_) -> fun datetime_decode_invalid_time/0 end,
            fun(_) -> fun datetime_decode_year_bounds/0 end,
            fun(_) -> fun datetime_schema/0 end,
            fun(_) -> fun datetime_roundtrip/0 end,
            fun(_) -> fun datetime_wire_roundtrip/0 end,
            fun(_) -> fun datetime_top_level_json/0 end,
            fun(_) -> fun datetime_non_json_format_returns_continue/0 end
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
            fun(_) -> fun date_encode_invalid_date/0 end,
            fun(_) -> fun date_encode_year_bounds/0 end,
            fun(_) -> fun date_decode/0 end,
            fun(_) -> fun date_decode_bad_string/0 end,
            fun(_) -> fun date_decode_non_digit_bytes/0 end,
            fun(_) -> fun date_decode_signed_components/0 end,
            fun(_) -> fun date_decode_invalid_month/0 end,
            fun(_) -> fun date_decode_year_bounds/0 end,
            fun(_) -> fun date_schema/0 end,
            fun(_) -> fun date_roundtrip/0 end,
            fun(_) -> fun date_wire_roundtrip/0 end,
            fun(_) -> fun date_top_level_json/0 end,
            fun(_) -> fun date_non_json_format_returns_continue/0 end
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

datetime_encode_invalid_date() ->
    lists:foreach(
        fun(BadDT) ->
            ?assertMatch(
                {error, [#sp_error{type = type_mismatch, location = [at]}]},
                spectra:encode(
                    json,
                    calendar_codec_module,
                    {type, event, 0},
                    #{title => <<"Party">>, at => BadDT},
                    [pre_encoded]
                )
            )
        end,
        [
            {{2024, 2, 30}, {10, 30, 0}},
            {{2023, 2, 29}, {10, 30, 0}},
            {{2024, 13, 1}, {0, 0, 0}},
            {{2024, 0, 1}, {0, 0, 0}},
            {{2024, 1, 0}, {0, 0, 0}}
        ]
    ).

datetime_encode_invalid_time() ->
    lists:foreach(
        fun(BadDT) ->
            ?assertMatch(
                {error, [#sp_error{type = type_mismatch, location = [at]}]},
                spectra:encode(
                    json,
                    calendar_codec_module,
                    {type, event, 0},
                    #{title => <<"Party">>, at => BadDT},
                    [pre_encoded]
                )
            )
        end,
        [
            {{2024, 1, 15}, {99, 99, 99}},
            {{2024, 1, 15}, {24, 0, 0}},
            {{2024, 1, 15}, {10, 60, 0}},
            {{2024, 1, 15}, {10, 30, 60}},
            {{2024, 1, 15}, {-1, 0, 0}},
            {{2024, 1, 15}, {0, -1, 0}},
            {{2024, 1, 15}, {0, 0, -1}}
        ]
    ).

datetime_encode_year_bounds() ->
    ?assertEqual(
        {ok, #{<<"title">> => <<"Start">>, <<"at">> => <<"0000-01-01T00:00:00Z">>}},
        spectra:encode(
            json,
            calendar_codec_module,
            {type, event, 0},
            #{title => <<"Start">>, at => {{0, 1, 1}, {0, 0, 0}}},
            [pre_encoded]
        )
    ),
    ?assertEqual(
        {ok, #{<<"title">> => <<"End">>, <<"at">> => <<"9999-12-31T23:59:59Z">>}},
        spectra:encode(
            json,
            calendar_codec_module,
            {type, event, 0},
            #{title => <<"End">>, at => {{9999, 12, 31}, {23, 59, 59}}},
            [pre_encoded]
        )
    ),
    ?assertEqual(
        {ok, #{<<"title">> => <<"Leap">>, <<"at">> => <<"2024-02-29T12:00:00Z">>}},
        spectra:encode(
            json,
            calendar_codec_module,
            {type, event, 0},
            #{title => <<"Leap">>, at => {{2024, 2, 29}, {12, 0, 0}}},
            [pre_encoded]
        )
    ),
    lists:foreach(
        fun(BadDT) ->
            ?assertMatch(
                {error, [#sp_error{type = type_mismatch, location = [at]}]},
                spectra:encode(
                    json,
                    calendar_codec_module,
                    {type, event, 0},
                    #{title => <<"Bad">>, at => BadDT},
                    [pre_encoded]
                )
            )
        end,
        [
            {{10000, 1, 1}, {0, 0, 0}},
            {{-1, 1, 1}, {0, 0, 0}}
        ]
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

datetime_decode_signed_components() ->
    lists:foreach(
        fun(BadStr) ->
            ?assertMatch(
                {error, [#sp_error{type = type_mismatch, location = [at]}]},
                spectra:decode(
                    json,
                    calendar_codec_module,
                    {type, event, 0},
                    #{<<"title">> => <<"Party">>, <<"at">> => BadStr},
                    [pre_decoded]
                )
            )
        end,
        [
            <<"+024-+1-+5T+0:+0:+0Z">>,
            <<"-001-01-01T00:00:00Z">>,
            <<"2024-+1-+5T00:00:00Z">>,
            <<"2024-01-15T-1:00:00Z">>,
            <<"2024-01-15T+1:+0:+0Z">>
        ]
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

datetime_decode_year_bounds() ->
    ?assertEqual(
        {ok, #{title => <<"Start">>, at => {{0, 1, 1}, {0, 0, 0}}}},
        spectra:decode(
            json,
            calendar_codec_module,
            {type, event, 0},
            #{<<"title">> => <<"Start">>, <<"at">> => <<"0000-01-01T00:00:00Z">>},
            [pre_decoded]
        )
    ),
    ?assertEqual(
        {ok, #{title => <<"End">>, at => {{9999, 12, 31}, {23, 59, 59}}}},
        spectra:decode(
            json,
            calendar_codec_module,
            {type, event, 0},
            #{<<"title">> => <<"End">>, <<"at">> => <<"9999-12-31T23:59:59Z">>},
            [pre_decoded]
        )
    ),
    ?assertEqual(
        {ok, #{title => <<"Leap">>, at => {{2024, 2, 29}, {12, 0, 0}}}},
        spectra:decode(
            json,
            calendar_codec_module,
            {type, event, 0},
            #{<<"title">> => <<"Leap">>, <<"at">> => <<"2024-02-29T12:00:00Z">>},
            [pre_decoded]
        )
    ),
    ?assertMatch(
        {error, [#sp_error{type = type_mismatch, location = [at]}]},
        spectra:decode(
            json,
            calendar_codec_module,
            {type, event, 0},
            #{<<"title">> => <<"NonLeap">>, <<"at">> => <<"2023-02-29T12:00:00Z">>},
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

datetime_non_json_format_returns_continue() ->
    TypeInfo = spectra_abstract_code:types_in_module(calendar_codec_module),
    Type = spectra_type_info:get_type(TypeInfo, event, 0),
    Config = spectra:get_config(),
    DT = {{2024, 1, 15}, {10, 30, 0}},
    ?assertEqual(
        continue,
        spectra_calendar_codec:encode(
            binary_string, TypeInfo, {type, datetime, 0}, Type, DT, Config
        )
    ),
    ?assertEqual(
        continue,
        spectra_calendar_codec:decode(
            string, TypeInfo, {type, datetime, 0}, Type, <<"2024-01-15T10:30:00Z">>, Config
        )
    ),
    ?assertEqual(
        continue,
        spectra_calendar_codec:schema(openapi, TypeInfo, {type, datetime, 0}, Type, Config)
    ),
    ?assertEqual(
        continue,
        spectra_calendar_codec:encode(json, TypeInfo, {type, other, 0}, Type, DT, Config)
    ),
    ?assertEqual(
        continue,
        spectra_calendar_codec:decode(json, TypeInfo, {type, other, 0}, Type, <<"x">>, Config)
    ),
    ?assertEqual(
        continue,
        spectra_calendar_codec:schema(json_schema, TypeInfo, {type, other, 0}, Type, Config)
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

date_encode_invalid_date() ->
    lists:foreach(
        fun(BadDate) ->
            ?assertMatch(
                {error, [#sp_error{type = type_mismatch, location = [on]}]},
                spectra:encode(
                    json,
                    calendar_codec_module,
                    {type, appointment, 0},
                    #{title => <<"Dentist">>, on => BadDate},
                    [pre_encoded]
                )
            )
        end,
        [
            {2024, 2, 30},
            {2023, 2, 29},
            {2024, 13, 1},
            {2024, 0, 1},
            {2024, 1, 0}
        ]
    ).

date_encode_year_bounds() ->
    ?assertEqual(
        {ok, #{<<"title">> => <<"Start">>, <<"on">> => <<"0000-01-01">>}},
        spectra:encode(
            json,
            calendar_codec_module,
            {type, appointment, 0},
            #{title => <<"Start">>, on => {0, 1, 1}},
            [pre_encoded]
        )
    ),
    ?assertEqual(
        {ok, #{<<"title">> => <<"End">>, <<"on">> => <<"9999-12-31">>}},
        spectra:encode(
            json,
            calendar_codec_module,
            {type, appointment, 0},
            #{title => <<"End">>, on => {9999, 12, 31}},
            [pre_encoded]
        )
    ),
    ?assertEqual(
        {ok, #{<<"title">> => <<"Leap">>, <<"on">> => <<"2024-02-29">>}},
        spectra:encode(
            json,
            calendar_codec_module,
            {type, appointment, 0},
            #{title => <<"Leap">>, on => {2024, 2, 29}},
            [pre_encoded]
        )
    ),
    lists:foreach(
        fun(BadDate) ->
            ?assertMatch(
                {error, [#sp_error{type = type_mismatch, location = [on]}]},
                spectra:encode(
                    json,
                    calendar_codec_module,
                    {type, appointment, 0},
                    #{title => <<"Bad">>, on => BadDate},
                    [pre_encoded]
                )
            )
        end,
        [
            {10000, 1, 1},
            {-1, 1, 1}
        ]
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

date_decode_signed_components() ->
    lists:foreach(
        fun(BadStr) ->
            ?assertMatch(
                {error, [#sp_error{type = type_mismatch, location = [on]}]},
                spectra:decode(
                    json,
                    calendar_codec_module,
                    {type, appointment, 0},
                    #{<<"title">> => <<"Dentist">>, <<"on">> => BadStr},
                    [pre_decoded]
                )
            )
        end,
        [
            <<"2024-+1-+5">>,
            <<"+024-01-05">>,
            <<"-001-01-01">>
        ]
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

date_decode_year_bounds() ->
    ?assertEqual(
        {ok, #{title => <<"Start">>, on => {0, 1, 1}}},
        spectra:decode(
            json,
            calendar_codec_module,
            {type, appointment, 0},
            #{<<"title">> => <<"Start">>, <<"on">> => <<"0000-01-01">>},
            [pre_decoded]
        )
    ),
    ?assertEqual(
        {ok, #{title => <<"End">>, on => {9999, 12, 31}}},
        spectra:decode(
            json,
            calendar_codec_module,
            {type, appointment, 0},
            #{<<"title">> => <<"End">>, <<"on">> => <<"9999-12-31">>},
            [pre_decoded]
        )
    ),
    ?assertEqual(
        {ok, #{title => <<"Leap">>, on => {2024, 2, 29}}},
        spectra:decode(
            json,
            calendar_codec_module,
            {type, appointment, 0},
            #{<<"title">> => <<"Leap">>, <<"on">> => <<"2024-02-29">>},
            [pre_decoded]
        )
    ),
    ?assertMatch(
        {error, [#sp_error{type = type_mismatch, location = [on]}]},
        spectra:decode(
            json,
            calendar_codec_module,
            {type, appointment, 0},
            #{<<"title">> => <<"NonLeap">>, <<"on">> => <<"2023-02-29">>},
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

date_non_json_format_returns_continue() ->
    TypeInfo = spectra_abstract_code:types_in_module(calendar_codec_module),
    Type = spectra_type_info:get_type(TypeInfo, appointment, 0),
    Config = spectra:get_config(),
    Date = {2024, 3, 20},
    ?assertEqual(
        continue,
        spectra_calendar_codec:encode(binary_string, TypeInfo, {type, date, 0}, Type, Date, Config)
    ),
    ?assertEqual(
        continue,
        spectra_calendar_codec:decode(
            string, TypeInfo, {type, date, 0}, Type, <<"2024-03-20">>, Config
        )
    ),
    ?assertEqual(
        continue,
        spectra_calendar_codec:schema(openapi, TypeInfo, {type, date, 0}, Type, Config)
    ),
    ?assertEqual(
        continue,
        spectra_calendar_codec:encode(json, TypeInfo, {type, other, 0}, Type, Date, Config)
    ),
    ?assertEqual(
        continue,
        spectra_calendar_codec:decode(json, TypeInfo, {type, other, 0}, Type, <<"x">>, Config)
    ),
    ?assertEqual(
        continue,
        spectra_calendar_codec:schema(json_schema, TypeInfo, {type, other, 0}, Type, Config)
    ).
