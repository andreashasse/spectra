-module(string_constraints_test).

-compile(nowarn_missing_spec).

-include_lib("eunit/include/eunit.hrl").

-include("../include/spectra.hrl").
-include("../include/spectra_internal.hrl").

%% -----------------------------------------------------------------------
%% JSON Schema generation — constraints appear in output
%% -----------------------------------------------------------------------

schema_pattern_test() ->
    Schema = spectra:schema(json_schema, string_constraints_module, {type, lowercase_binary, 0}, [
        pre_encoded
    ]),
    ?assertMatch(#{type := <<"string">>, pattern := <<"^[a-z]+$">>}, Schema).

schema_min_max_length_test() ->
    Schema = spectra:schema(json_schema, string_constraints_module, {type, bounded_binary, 0}, [
        pre_encoded
    ]),
    ?assertMatch(#{type := <<"string">>, minLength := 2, maxLength := 5}, Schema).

schema_format_test() ->
    Schema = spectra:schema(json_schema, string_constraints_module, {type, date_binary, 0}, [
        pre_encoded
    ]),
    ?assertMatch(#{type := <<"string">>, format := <<"date">>}, Schema).

schema_nonempty_min_length_overrides_baseline_test() ->
    Schema = spectra:schema(json_schema, string_constraints_module, {type, long_nonempty, 0}, [
        pre_encoded
    ]),
    %% min_length => 3 from params overrides the nonempty_binary baseline of 1
    ?assertMatch(#{type := <<"string">>, minLength := 3}, Schema).

schema_all_constraints_test() ->
    Schema = spectra:schema(json_schema, string_constraints_module, {type, full_constraints, 0}, [
        pre_encoded
    ]),
    ?assertMatch(
        #{
            type := <<"string">>,
            pattern := <<"^[a-z]+$">>,
            minLength := 2,
            maxLength := 10,
            format := <<"identifier">>
        },
        Schema
    ).

%% -----------------------------------------------------------------------
%% Decode — pattern validation
%% -----------------------------------------------------------------------

decode_pattern_match_test() ->
    ?assertEqual(
        {ok, <<"hello">>},
        spectra:decode(json, string_constraints_module, {type, lowercase_binary, 0}, <<"hello">>, [
            pre_decoded
        ])
    ).

decode_pattern_no_match_test() ->
    ?assertMatch(
        {error, [_]},
        spectra:decode(json, string_constraints_module, {type, lowercase_binary, 0}, <<"Hello">>, [
            pre_decoded
        ])
    ).

decode_unicode_pattern_match_test() ->
    ?assertEqual(
        {ok, <<"ä"/utf8>>},
        spectra:decode(
            json, string_constraints_module, {type, single_char_binary, 0}, <<"ä"/utf8>>, [
                pre_decoded
            ]
        )
    ).

decode_ucp_pattern_match_test() ->
    ?assertEqual(
        {ok, <<"münchen"/utf8>>},
        spectra:decode(
            json, string_constraints_module, {type, ucp_word_binary, 0}, <<"münchen"/utf8>>, [
                pre_decoded
            ]
        )
    ).

encode_unicode_pattern_match_test() ->
    ?assertEqual(
        {ok, <<"ä"/utf8>>},
        spectra:encode(
            json, string_constraints_module, {type, single_char_binary, 0}, <<"ä"/utf8>>, [
                pre_encoded
            ]
        )
    ).

encode_ucp_pattern_match_test() ->
    ?assertEqual(
        {ok, <<"münchen"/utf8>>},
        spectra:encode(
            json, string_constraints_module, {type, ucp_word_binary, 0}, <<"münchen"/utf8>>, [
                pre_encoded
            ]
        )
    ).

%% -----------------------------------------------------------------------
%% Decode — min/max length validation
%% -----------------------------------------------------------------------

decode_within_bounds_test() ->
    ?assertEqual(
        {ok, <<"abc">>},
        spectra:decode(json, string_constraints_module, {type, bounded_binary, 0}, <<"abc">>, [
            pre_decoded
        ])
    ).

decode_too_short_test() ->
    ?assertMatch(
        {error, [_]},
        spectra:decode(json, string_constraints_module, {type, bounded_binary, 0}, <<"a">>, [
            pre_decoded
        ])
    ).

decode_too_long_test() ->
    ?assertMatch(
        {error, [_]},
        spectra:decode(
            json, string_constraints_module, {type, bounded_binary, 0}, <<"toolong">>, [pre_decoded]
        )
    ).

%% -----------------------------------------------------------------------
%% Decode — string() type (codepoint length)
%% -----------------------------------------------------------------------

decode_digit_string_match_test() ->
    %% "123" in JSON becomes the string "123" after from_json; pattern ^\d+$ should match
    ?assertMatch(
        {ok, _},
        spectra:decode(json, string_constraints_module, {type, digit_string, 0}, <<"123">>, [
            pre_decoded
        ])
    ).

decode_digit_string_no_match_test() ->
    ?assertMatch(
        {error, [_]},
        spectra:decode(json, string_constraints_module, {type, digit_string, 0}, <<"abc">>, [
            pre_decoded
        ])
    ).

%% -----------------------------------------------------------------------
%% Decode — format is schema-only, no runtime effect
%% -----------------------------------------------------------------------

decode_format_no_runtime_effect_test() ->
    %% "not-a-date" would fail a real date validator, but format is schema-only
    ?assertEqual(
        {ok, <<"not-a-date">>},
        spectra:decode(json, string_constraints_module, {type, date_binary, 0}, <<"not-a-date">>, [
            pre_decoded
        ])
    ).

%% -----------------------------------------------------------------------
%% Unknown constraint key crashes
%% -----------------------------------------------------------------------

unknown_constraint_key_crashes_test() ->
    Code =
        "-module(bad_constraints_module).\n"
        "-compile([nowarn_unused_type]).\n"
        "-spectra(#{type_parameters => #{unknown_key => 1}}).\n"
        "-type my_binary() :: binary().\n",
    {ok, bad_constraints_module, BeamBinary} = spectra_test_compile:compile_module(Code),
    TempFile = spectra_test_compile:temp_beam_path("bad_constraints_module"),
    ok = file:write_file(TempFile, BeamBinary),
    try
        %% Loading the module succeeds; error occurs at decode/schema time
        {module, bad_constraints_module} = code:load_binary(
            bad_constraints_module, TempFile, BeamBinary
        ),
        TypeInfo = spectra_abstract_code:types_in_module(bad_constraints_module),
        {ok, Type} = spectra_type_info:find_type(TypeInfo, my_binary, 0),
        ?assertError(
            {invalid_string_constraint, unknown_key, 1},
            spectra_test_util:from_json(TypeInfo, Type, <<"hello">>)
        )
    after
        code:purge(bad_constraints_module),
        code:delete(bad_constraints_module),
        file:delete(TempFile)
    end.

%% -----------------------------------------------------------------------
%% Encode — constraints are validated on encode, not just decode
%% -----------------------------------------------------------------------

encode_pattern_match_test() ->
    ?assertEqual(
        {ok, <<"hello">>},
        spectra:encode(json, string_constraints_module, {type, lowercase_binary, 0}, <<"hello">>, [
            pre_encoded
        ])
    ).

encode_pattern_no_match_test() ->
    ?assertMatch(
        {error, [_]},
        spectra:encode(json, string_constraints_module, {type, lowercase_binary, 0}, <<"Hello">>, [
            pre_encoded
        ])
    ).

encode_too_short_test() ->
    ?assertMatch(
        {error, [_]},
        spectra:encode(json, string_constraints_module, {type, bounded_binary, 0}, <<"a">>, [
            pre_encoded
        ])
    ).

encode_too_long_test() ->
    ?assertMatch(
        {error, [_]},
        spectra:encode(
            json, string_constraints_module, {type, bounded_binary, 0}, <<"toolong">>, [pre_encoded]
        )
    ).

encode_within_bounds_test() ->
    ?assertEqual(
        {ok, <<"abc">>},
        spectra:encode(json, string_constraints_module, {type, bounded_binary, 0}, <<"abc">>, [
            pre_encoded
        ])
    ).

%% -----------------------------------------------------------------------
%% Remote type aliases — constraints survive #sp_remote_type{} resolution
%% -----------------------------------------------------------------------

schema_remote_min_max_test() ->
    Schema = spectra:schema(json_schema, string_constraints_module, {type, bounded_remote, 0}, [
        pre_encoded
    ]),
    ?assertMatch(#{type := <<"string">>, minLength := 2, maxLength := 5}, Schema).

schema_remote_pattern_test() ->
    Schema = spectra:schema(json_schema, string_constraints_module, {type, pattern_remote, 0}, [
        pre_encoded
    ]),
    ?assertMatch(#{type := <<"string">>, pattern := <<"^[a-z]+$">>}, Schema).

decode_remote_within_bounds_test() ->
    ?assertEqual(
        {ok, <<"abc">>},
        spectra:decode(json, string_constraints_module, {type, bounded_remote, 0}, <<"abc">>, [
            pre_decoded
        ])
    ).

decode_remote_too_short_test() ->
    ?assertMatch(
        {error, [_]},
        spectra:decode(json, string_constraints_module, {type, bounded_remote, 0}, <<"a">>, [
            pre_decoded
        ])
    ).

decode_remote_pattern_match_test() ->
    ?assertEqual(
        {ok, <<"hello">>},
        spectra:decode(json, string_constraints_module, {type, pattern_remote, 0}, <<"hello">>, [
            pre_decoded
        ])
    ).

decode_remote_pattern_no_match_test() ->
    ?assertMatch(
        {error, [_]},
        spectra:decode(json, string_constraints_module, {type, pattern_remote, 0}, <<"Hello">>, [
            pre_decoded
        ])
    ).

encode_remote_within_bounds_test() ->
    ?assertEqual(
        {ok, <<"abc">>},
        spectra:encode(json, string_constraints_module, {type, bounded_remote, 0}, <<"abc">>, [
            pre_encoded
        ])
    ).

encode_remote_too_short_test() ->
    ?assertMatch(
        {error, [_]},
        spectra:encode(json, string_constraints_module, {type, bounded_remote, 0}, <<"a">>, [
            pre_encoded
        ])
    ).

%% -----------------------------------------------------------------------
%% Error handling — invalid UTF-8 and invalid regex patterns
%% -----------------------------------------------------------------------

decode_pattern_invalid_utf8_returns_error_test() ->
    %% Bare 0xFF is not valid UTF-8; should return {error, [...]}, not crash
    InvalidUtf8 = <<255>>,
    ?assertMatch(
        {error, [_]},
        spectra:decode(
            json, string_constraints_module, {type, lowercase_binary, 0}, InvalidUtf8, [pre_decoded]
        )
    ).

encode_pattern_invalid_utf8_returns_error_test() ->
    %% Bare 0xFF is not valid UTF-8; should return {error, [...]}, not crash
    InvalidUtf8 = <<255>>,
    ?assertMatch(
        {error, [_]},
        spectra:encode(
            json, string_constraints_module, {type, lowercase_binary, 0}, InvalidUtf8, [pre_encoded]
        )
    ).

decode_pattern_invalid_regex_returns_specific_error_test() ->
    ?assertError(
        {invalid_string_pattern, <<"[invalid">>, _},
        spectra:decode(
            json, string_constraints_module, {type, invalid_pattern_binary, 0}, <<"anything">>, [
                pre_decoded
            ]
        )
    ).

encode_pattern_invalid_regex_returns_specific_error_test() ->
    ?assertError(
        {invalid_string_pattern, <<"[invalid">>, _},
        spectra:encode(
            json, string_constraints_module, {type, invalid_pattern_binary, 0}, <<"anything">>, [
                pre_encoded
            ]
        )
    ).

%% -----------------------------------------------------------------------
%% Codepoint length validation — binary()
%% -----------------------------------------------------------------------

binary_crlf_counts_two_codepoints_test() ->
    Crlf = <<"\r\n">>,
    {ok, Encoded} = spectra:encode(json, string_constraints_module, bounded_binary, Crlf),
    ?assertMatch(
        {
            {ok, Crlf},
            {ok, Crlf},
            {ok, Crlf},
            {error, [#sp_error{type = type_mismatch, ctx = #{max_length := 1}}]},
            {error, [#sp_error{type = type_mismatch, ctx = #{max_length := 1}}]},
            {error, [#sp_error{type = type_mismatch, ctx = #{max_length := 1}}]},
            {error, [#sp_error{type = type_mismatch, ctx = #{max_length := 1}}]}
        },
        {
            spectra:encode(json, string_constraints_module, bounded_binary, Crlf, [pre_encoded]),
            spectra:decode(
                json, string_constraints_module, bounded_binary, iolist_to_binary(Encoded)
            ),
            spectra:decode(json, string_constraints_module, bounded_binary, Crlf, [pre_decoded]),
            spectra:encode(json, string_constraints_module, single_codepoint_binary, Crlf),
            spectra:encode(json, string_constraints_module, single_codepoint_binary, Crlf, [
                pre_encoded
            ]),
            spectra:decode(
                json,
                string_constraints_module,
                single_codepoint_binary,
                iolist_to_binary(Encoded)
            ),
            spectra:decode(json, string_constraints_module, single_codepoint_binary, Crlf, [
                pre_decoded
            ])
        }
    ).

binary_combining_accent_counts_two_codepoints_test() ->
    Combining = <<"e", 16#0301/utf8>>,
    {ok, Encoded} = spectra:encode(json, string_constraints_module, bounded_binary, Combining),
    Wire = iolist_to_binary(Encoded),
    ?assertMatch(
        {
            {ok, Combining},
            {ok, Combining},
            {ok, Combining},
            {error, [#sp_error{type = type_mismatch, ctx = #{max_length := 1}}]},
            {error, [#sp_error{type = type_mismatch, ctx = #{max_length := 1}}]},
            {error, [#sp_error{type = type_mismatch, ctx = #{max_length := 1}}]},
            {error, [#sp_error{type = type_mismatch, ctx = #{max_length := 1}}]}
        },
        {
            spectra:encode(json, string_constraints_module, bounded_binary, Combining, [
                pre_encoded
            ]),
            spectra:decode(json, string_constraints_module, bounded_binary, Wire),
            spectra:decode(json, string_constraints_module, bounded_binary, Combining, [
                pre_decoded
            ]),
            spectra:encode(json, string_constraints_module, single_codepoint_binary, Combining),
            spectra:encode(json, string_constraints_module, single_codepoint_binary, Combining, [
                pre_encoded
            ]),
            spectra:decode(json, string_constraints_module, single_codepoint_binary, Wire),
            spectra:decode(json, string_constraints_module, single_codepoint_binary, Combining, [
                pre_decoded
            ])
        }
    ).

binary_multibyte_single_codepoints_count_one_test() ->
    AcuteE = <<"é"/utf8>>,
    Emoji = <<"😀"/utf8>>,
    {ok, EncodedE} = spectra:encode(
        json, string_constraints_module, single_codepoint_binary, AcuteE
    ),
    {ok, EncodedEmoji} = spectra:encode(
        json, string_constraints_module, single_codepoint_binary, Emoji
    ),
    WireE = iolist_to_binary(EncodedE),
    WireEmoji = iolist_to_binary(EncodedEmoji),
    ?assertMatch(
        {
            {ok, AcuteE},
            {ok, AcuteE},
            {ok, AcuteE},
            {ok, Emoji},
            {ok, Emoji},
            {ok, Emoji},
            {error, [#sp_error{type = type_mismatch, ctx = #{min_length := 2}}]},
            {error, [#sp_error{type = type_mismatch, ctx = #{min_length := 2}}]},
            {error, [#sp_error{type = type_mismatch, ctx = #{min_length := 2}}]},
            {error, [#sp_error{type = type_mismatch, ctx = #{min_length := 2}}]}
        },
        {
            spectra:encode(json, string_constraints_module, single_codepoint_binary, AcuteE, [
                pre_encoded
            ]),
            spectra:decode(json, string_constraints_module, single_codepoint_binary, WireE),
            spectra:decode(json, string_constraints_module, single_codepoint_binary, AcuteE, [
                pre_decoded
            ]),
            spectra:encode(json, string_constraints_module, single_codepoint_binary, Emoji, [
                pre_encoded
            ]),
            spectra:decode(json, string_constraints_module, single_codepoint_binary, WireEmoji),
            spectra:decode(json, string_constraints_module, single_codepoint_binary, Emoji, [
                pre_decoded
            ]),
            spectra:encode(json, string_constraints_module, bounded_binary, AcuteE),
            spectra:decode(json, string_constraints_module, bounded_binary, WireE),
            spectra:encode(json, string_constraints_module, bounded_binary, Emoji),
            spectra:decode(json, string_constraints_module, bounded_binary, WireEmoji)
        }
    ).

binary_zwj_emoji_counts_seven_codepoints_test() ->
    Family = <<"👨‍👩‍👧‍👦"/utf8>>,
    {ok, Encoded} = spectra:encode(json, string_constraints_module, exact_seven_binary, Family),
    Wire = iolist_to_binary(Encoded),
    ?assertMatch(
        {
            {ok, Family},
            {ok, Family},
            {ok, Family},
            {error, [#sp_error{type = type_mismatch, ctx = #{max_length := 5}}]},
            {error, [#sp_error{type = type_mismatch, ctx = #{max_length := 5}}]},
            {error, [#sp_error{type = type_mismatch, ctx = #{max_length := 5}}]},
            {error, [#sp_error{type = type_mismatch, ctx = #{max_length := 5}}]},
            {error, [#sp_error{type = type_mismatch, ctx = #{max_length := 1}}]},
            {error, [#sp_error{type = type_mismatch, ctx = #{max_length := 1}}]}
        },
        {
            spectra:encode(json, string_constraints_module, exact_seven_binary, Family, [
                pre_encoded
            ]),
            spectra:decode(json, string_constraints_module, exact_seven_binary, Wire),
            spectra:decode(json, string_constraints_module, exact_seven_binary, Family, [
                pre_decoded
            ]),
            spectra:encode(json, string_constraints_module, bounded_binary, Family),
            spectra:encode(json, string_constraints_module, bounded_binary, Family, [pre_encoded]),
            spectra:decode(json, string_constraints_module, bounded_binary, Wire),
            spectra:decode(json, string_constraints_module, bounded_binary, Family, [pre_decoded]),
            spectra:encode(json, string_constraints_module, single_codepoint_binary, Family),
            spectra:decode(json, string_constraints_module, single_codepoint_binary, Wire)
        }
    ).

%% -----------------------------------------------------------------------
%% Codepoint length validation — string()
%% -----------------------------------------------------------------------

string_crlf_counts_two_codepoints_test() ->
    Str = "\r\n",
    Bin = <<"\r\n">>,
    ?assertMatch(
        {
            {ok, Bin},
            {ok, Str},
            {error, [#sp_error{type = type_mismatch, ctx = #{max_length := 1}}]},
            {error, [#sp_error{type = type_mismatch, ctx = #{max_length := 1}}]}
        },
        {
            spectra:encode(json, string_constraints_module, bounded_string, Str, [pre_encoded]),
            spectra:decode(json, string_constraints_module, bounded_string, Bin, [pre_decoded]),
            spectra:encode(json, string_constraints_module, single_codepoint_string, Str, [
                pre_encoded
            ]),
            spectra:decode(json, string_constraints_module, single_codepoint_string, Bin, [
                pre_decoded
            ])
        }
    ).

string_combining_accent_counts_two_codepoints_test() ->
    Str = [$e, 16#0301],
    Bin = <<"e", 16#0301/utf8>>,
    ?assertMatch(
        {
            {ok, Bin},
            {ok, Str},
            {error, [#sp_error{type = type_mismatch, ctx = #{max_length := 1}}]},
            {error, [#sp_error{type = type_mismatch, ctx = #{max_length := 1}}]}
        },
        {
            spectra:encode(json, string_constraints_module, bounded_string, Str, [pre_encoded]),
            spectra:decode(json, string_constraints_module, bounded_string, Bin, [pre_decoded]),
            spectra:encode(json, string_constraints_module, single_codepoint_string, Str, [
                pre_encoded
            ]),
            spectra:decode(json, string_constraints_module, single_codepoint_string, Bin, [
                pre_decoded
            ])
        }
    ).

string_multibyte_single_codepoint_counts_one_test() ->
    Str = [16#E9],
    Bin = <<"é"/utf8>>,
    ?assertMatch(
        {
            {ok, Bin},
            {ok, Str},
            {error, [#sp_error{type = type_mismatch, ctx = #{min_length := 2}}]},
            {error, [#sp_error{type = type_mismatch, ctx = #{min_length := 2}}]}
        },
        {
            spectra:encode(json, string_constraints_module, single_codepoint_string, Str, [
                pre_encoded
            ]),
            spectra:decode(json, string_constraints_module, single_codepoint_string, Bin, [
                pre_decoded
            ]),
            spectra:encode(json, string_constraints_module, bounded_string, Str, [pre_encoded]),
            spectra:decode(json, string_constraints_module, bounded_string, Bin, [pre_decoded])
        }
    ).

string_zwj_emoji_counts_seven_codepoints_test() ->
    Str = [16#1F468, 16#200D, 16#1F469, 16#200D, 16#1F467, 16#200D, 16#1F466],
    Bin = <<"👨‍👩‍👧‍👦"/utf8>>,
    ?assertMatch(
        {
            {ok, Bin},
            {ok, Str},
            {error, [#sp_error{type = type_mismatch, ctx = #{max_length := 5}}]},
            {error, [#sp_error{type = type_mismatch, ctx = #{max_length := 5}}]}
        },
        {
            spectra:encode(json, string_constraints_module, exact_seven_string, Str, [
                pre_encoded
            ]),
            spectra:decode(json, string_constraints_module, exact_seven_string, Bin, [
                pre_decoded
            ]),
            spectra:encode(json, string_constraints_module, bounded_string, Str, [pre_encoded]),
            spectra:decode(json, string_constraints_module, bounded_string, Bin, [pre_decoded])
        }
    ).

%% -----------------------------------------------------------------------
%% Invalid and incomplete UTF-8 binaries
%% -----------------------------------------------------------------------

plain_binary_invalid_utf8_returns_error_test() ->
    Invalid = <<255>>,
    Incomplete = <<194>>,
    Overlong = <<192, 175>>,
    Surrogate = <<237, 160, 128>>,
    Embedded = <<"ok", 255>>,
    ?assertMatch(
        {
            {error, [#sp_error{type = type_mismatch, ctx = #{message := <<"invalid utf8">>}}]},
            {error, [#sp_error{type = type_mismatch, ctx = #{message := <<"invalid utf8">>}}]},
            {error, [#sp_error{type = type_mismatch, ctx = #{message := <<"invalid utf8">>}}]},
            {error, [#sp_error{type = type_mismatch, ctx = #{message := <<"incomplete utf8">>}}]},
            {error, [#sp_error{type = type_mismatch, ctx = #{message := <<"incomplete utf8">>}}]},
            {error, [#sp_error{type = type_mismatch, ctx = #{message := <<"incomplete utf8">>}}]},
            {error, [#sp_error{type = type_mismatch, ctx = #{message := <<"invalid utf8">>}}]},
            {error, [#sp_error{type = type_mismatch, ctx = #{message := <<"invalid utf8">>}}]},
            {error, [#sp_error{type = type_mismatch, ctx = #{message := <<"invalid utf8">>}}]},
            {error, [#sp_error{type = type_mismatch, ctx = #{message := <<"invalid utf8">>}}]},
            {error, [#sp_error{type = type_mismatch, ctx = #{message := <<"invalid utf8">>}}]},
            {error, [#sp_error{type = type_mismatch, ctx = #{message := <<"invalid utf8">>}}]}
        },
        {
            spectra:encode(json, string_constraints_module, plain_binary, Invalid),
            spectra:encode(json, string_constraints_module, plain_binary, Invalid, [pre_encoded]),
            spectra:decode(json, string_constraints_module, plain_binary, Invalid, [pre_decoded]),
            spectra:encode(json, string_constraints_module, plain_binary, Incomplete),
            spectra:encode(json, string_constraints_module, plain_binary, Incomplete, [
                pre_encoded
            ]),
            spectra:decode(json, string_constraints_module, plain_binary, Incomplete, [
                pre_decoded
            ]),
            spectra:encode(json, string_constraints_module, plain_binary, Overlong),
            spectra:decode(json, string_constraints_module, plain_binary, Overlong, [pre_decoded]),
            spectra:encode(json, string_constraints_module, plain_binary, Surrogate),
            spectra:decode(json, string_constraints_module, plain_binary, Surrogate, [pre_decoded]),
            spectra:encode(json, string_constraints_module, plain_binary, Embedded),
            spectra:decode(json, string_constraints_module, plain_binary, Embedded, [pre_decoded])
        }
    ).

plain_binary_valid_utf8_roundtrip_test() ->
    Values = [<<>>, <<"hello">>, <<"héllo 世界 🌍"/utf8>>],
    lists:foreach(
        fun(V) ->
            {ok, Encoded} = spectra:encode(json, string_constraints_module, plain_binary, V),
            ?assertEqual(
                {ok, V},
                spectra:decode(
                    json, string_constraints_module, plain_binary, iolist_to_binary(Encoded)
                )
            )
        end,
        Values
    ).

nonempty_binary_invalid_utf8_and_empty_return_error_test() ->
    Invalid = <<255>>,
    Incomplete = <<194>>,
    ?assertMatch(
        {
            {error, [#sp_error{type = type_mismatch, ctx = #{message := <<"invalid utf8">>}}]},
            {error, [#sp_error{type = type_mismatch, ctx = #{message := <<"invalid utf8">>}}]},
            {error, [#sp_error{type = type_mismatch, ctx = #{message := <<"invalid utf8">>}}]},
            {error, [#sp_error{type = type_mismatch, ctx = #{message := <<"incomplete utf8">>}}]},
            {error, [#sp_error{type = type_mismatch, ctx = #{message := <<"incomplete utf8">>}}]},
            {error, [#sp_error{type = type_mismatch, ctx = #{message := <<"incomplete utf8">>}}]},
            {error, [#sp_error{type = type_mismatch}]},
            {error, [#sp_error{type = type_mismatch}]}
        },
        {
            spectra:encode(json, string_constraints_module, plain_nonempty_binary, Invalid),
            spectra:encode(json, string_constraints_module, plain_nonempty_binary, Invalid, [
                pre_encoded
            ]),
            spectra:decode(json, string_constraints_module, plain_nonempty_binary, Invalid, [
                pre_decoded
            ]),
            spectra:encode(json, string_constraints_module, plain_nonempty_binary, Incomplete),
            spectra:encode(json, string_constraints_module, plain_nonempty_binary, Incomplete, [
                pre_encoded
            ]),
            spectra:decode(json, string_constraints_module, plain_nonempty_binary, Incomplete, [
                pre_decoded
            ]),
            spectra:encode(json, string_constraints_module, plain_nonempty_binary, <<>>),
            spectra:decode(json, string_constraints_module, plain_nonempty_binary, <<>>, [
                pre_decoded
            ])
        }
    ).

bounded_binary_invalid_utf8_returns_error_test() ->
    Invalid = <<255, 255>>,
    Incomplete = <<"a", 194>>,
    ?assertMatch(
        {
            {error, [#sp_error{type = type_mismatch}]},
            {error, [#sp_error{type = type_mismatch}]},
            {error, [#sp_error{type = type_mismatch}]},
            {error, [#sp_error{type = type_mismatch}]},
            {error, [#sp_error{type = type_mismatch}]},
            {error, [#sp_error{type = type_mismatch}]}
        },
        {
            spectra:encode(json, string_constraints_module, bounded_binary, Invalid),
            spectra:encode(json, string_constraints_module, bounded_binary, Invalid, [pre_encoded]),
            spectra:decode(json, string_constraints_module, bounded_binary, Invalid, [pre_decoded]),
            spectra:encode(json, string_constraints_module, bounded_binary, Incomplete),
            spectra:encode(json, string_constraints_module, bounded_binary, Incomplete, [
                pre_encoded
            ]),
            spectra:decode(json, string_constraints_module, bounded_binary, Incomplete, [
                pre_decoded
            ])
        }
    ).

nested_binary_map_invalid_utf8_reports_location_test() ->
    ?assertMatch(
        {error, [
            #sp_error{
                location = [text],
                type = type_mismatch,
                ctx = #{message := <<"invalid utf8">>}
            }
        ]},
        spectra:encode(json, string_constraints_module, binary_map, #{text => <<255>>})
    ).

%% -----------------------------------------------------------------------
%% binary_string & string formats — string constraints enforcement
%% -----------------------------------------------------------------------

binary_string_constraints_test() ->
    FamilyBin = <<"👨‍👩‍👧‍👦"/utf8>>,
    ?assertMatch(
        {
            {ok, <<"hello">>},
            {ok, <<"hello">>},
            {error, [#sp_error{type = type_mismatch, ctx = #{pattern := <<"^[a-z]+$">>}}]},
            {error, [#sp_error{type = type_mismatch, ctx = #{pattern := <<"^[a-z]+$">>}}]},
            {ok, <<"abc">>},
            {ok, <<"abc">>},
            {error, [#sp_error{type = type_mismatch, ctx = #{min_length := 2}}]},
            {error, [#sp_error{type = type_mismatch, ctx = #{min_length := 2}}]},
            {error, [#sp_error{type = type_mismatch, ctx = #{max_length := 5}}]},
            {error, [#sp_error{type = type_mismatch, ctx = #{max_length := 5}}]},
            {ok, <<"not-a-date">>},
            {ok, <<"not-a-date">>},
            {ok, <<"abc">>},
            {ok, <<"abc">>},
            {error, [#sp_error{type = type_mismatch, ctx = #{min_length := 2}}]},
            {error, [#sp_error{type = type_mismatch, ctx = #{min_length := 2}}]},
            {ok, <<"abc">>},
            {ok, <<"abc">>},
            {error, [#sp_error{type = type_mismatch, ctx = #{min_length := 2}}]},
            {error, [#sp_error{type = type_mismatch, ctx = #{min_length := 2}}]},
            {ok, <<"hello">>},
            {ok, <<"hello">>},
            {error, [#sp_error{type = type_mismatch, ctx = #{pattern := <<"^[a-z]+$">>}}]},
            {error, [#sp_error{type = type_mismatch, ctx = #{pattern := <<"^[a-z]+$">>}}]},
            {ok, <<"é"/utf8>>},
            {ok, <<"é"/utf8>>},
            {ok, FamilyBin},
            {ok, FamilyBin},
            {error, [#sp_error{type = type_mismatch, ctx = #{message := <<"invalid utf8">>}}]},
            {error, [#sp_error{type = type_mismatch, ctx = #{message := <<"invalid utf8">>}}]}
        },
        {
            spectra:decode(binary_string, string_constraints_module, lowercase_binary, <<"hello">>),
            spectra:encode(binary_string, string_constraints_module, lowercase_binary, <<"hello">>),
            spectra:decode(binary_string, string_constraints_module, lowercase_binary, <<"Hello">>),
            spectra:encode(binary_string, string_constraints_module, lowercase_binary, <<"Hello">>),
            spectra:decode(binary_string, string_constraints_module, bounded_binary, <<"abc">>),
            spectra:encode(binary_string, string_constraints_module, bounded_binary, <<"abc">>),
            spectra:decode(binary_string, string_constraints_module, bounded_binary, <<"a">>),
            spectra:encode(binary_string, string_constraints_module, bounded_binary, <<"a">>),
            spectra:decode(binary_string, string_constraints_module, bounded_binary, <<"toolong">>),
            spectra:encode(binary_string, string_constraints_module, bounded_binary, <<"toolong">>),
            spectra:decode(binary_string, string_constraints_module, date_binary, <<"not-a-date">>),
            spectra:encode(binary_string, string_constraints_module, date_binary, <<"not-a-date">>),
            spectra:decode(binary_string, string_constraints_module, bounded_local, <<"abc">>),
            spectra:encode(binary_string, string_constraints_module, bounded_local, <<"abc">>),
            spectra:decode(binary_string, string_constraints_module, bounded_local, <<"a">>),
            spectra:encode(binary_string, string_constraints_module, bounded_local, <<"a">>),
            spectra:decode(binary_string, string_constraints_module, bounded_remote, <<"abc">>),
            spectra:encode(binary_string, string_constraints_module, bounded_remote, <<"abc">>),
            spectra:decode(binary_string, string_constraints_module, bounded_remote, <<"a">>),
            spectra:encode(binary_string, string_constraints_module, bounded_remote, <<"a">>),
            spectra:decode(binary_string, string_constraints_module, pattern_remote, <<"hello">>),
            spectra:encode(binary_string, string_constraints_module, pattern_remote, <<"hello">>),
            spectra:decode(binary_string, string_constraints_module, pattern_remote, <<"Hello">>),
            spectra:encode(binary_string, string_constraints_module, pattern_remote, <<"Hello">>),
            spectra:decode(
                binary_string, string_constraints_module, single_codepoint_binary, <<"é"/utf8>>
            ),
            spectra:encode(
                binary_string, string_constraints_module, single_codepoint_binary, <<"é"/utf8>>
            ),
            spectra:decode(
                binary_string, string_constraints_module, exact_seven_binary, FamilyBin
            ),
            spectra:encode(
                binary_string, string_constraints_module, exact_seven_binary, FamilyBin
            ),
            spectra:decode(binary_string, string_constraints_module, bounded_binary, <<255, 255>>),
            spectra:encode(binary_string, string_constraints_module, bounded_binary, <<255, 255>>)
        }
    ),
    ?assertError(
        {invalid_string_pattern, <<"[invalid">>, _},
        spectra:decode(
            binary_string, string_constraints_module, invalid_pattern_binary, <<"anything">>
        )
    ),
    ?assertError(
        {invalid_string_pattern, <<"[invalid">>, _},
        spectra:encode(
            binary_string, string_constraints_module, invalid_pattern_binary, <<"anything">>
        )
    ).

string_format_constraints_test() ->
    FamilyStr = [16#1F468, 16#200D, 16#1F469, 16#200D, 16#1F467, 16#200D, 16#1F466],
    FamilyBin = <<"👨‍👩‍👧‍👦"/utf8>>,
    ?assertMatch(
        {
            {ok, <<"hello">>},
            {ok, "hello"},
            {error, [#sp_error{type = type_mismatch, ctx = #{pattern := <<"^[a-z]+$">>}}]},
            {error, [#sp_error{type = type_mismatch, ctx = #{pattern := <<"^[a-z]+$">>}}]},
            {ok, <<"abc">>},
            {ok, "abc"},
            {error, [#sp_error{type = type_mismatch, ctx = #{min_length := 2}}]},
            {error, [#sp_error{type = type_mismatch, ctx = #{min_length := 2}}]},
            {error, [#sp_error{type = type_mismatch, ctx = #{max_length := 5}}]},
            {error, [#sp_error{type = type_mismatch, ctx = #{max_length := 5}}]},
            {ok, <<"not-a-date">>},
            {ok, "not-a-date"},
            {ok, <<"abc">>},
            {ok, "abc"},
            {error, [#sp_error{type = type_mismatch, ctx = #{min_length := 2}}]},
            {error, [#sp_error{type = type_mismatch, ctx = #{min_length := 2}}]},
            {ok, <<"abc">>},
            {ok, "abc"},
            {error, [#sp_error{type = type_mismatch, ctx = #{min_length := 2}}]},
            {error, [#sp_error{type = type_mismatch, ctx = #{min_length := 2}}]},
            {ok, <<"hello">>},
            {ok, "hello"},
            {error, [#sp_error{type = type_mismatch, ctx = #{pattern := <<"^[a-z]+$">>}}]},
            {error, [#sp_error{type = type_mismatch, ctx = #{pattern := <<"^[a-z]+$">>}}]},
            {ok, "123"},
            {ok, "123"},
            {error, [#sp_error{type = type_mismatch, ctx = #{pattern := <<"^\\d+$">>}}]},
            {error, [#sp_error{type = type_mismatch, ctx = #{pattern := <<"^\\d+$">>}}]},
            {ok, [16#E9]},
            {ok, [16#E9]},
            {ok, FamilyStr},
            {ok, FamilyStr},
            {error, [#sp_error{type = type_mismatch, ctx = #{reason := invalid_utf8}}]}
        },
        {
            spectra:decode(string, string_constraints_module, lowercase_binary, "hello"),
            spectra:encode(string, string_constraints_module, lowercase_binary, <<"hello">>),
            spectra:decode(string, string_constraints_module, lowercase_binary, "Hello"),
            spectra:encode(string, string_constraints_module, lowercase_binary, <<"Hello">>),
            spectra:decode(string, string_constraints_module, bounded_binary, "abc"),
            spectra:encode(string, string_constraints_module, bounded_binary, <<"abc">>),
            spectra:decode(string, string_constraints_module, bounded_binary, "a"),
            spectra:encode(string, string_constraints_module, bounded_binary, <<"a">>),
            spectra:decode(string, string_constraints_module, bounded_binary, "toolong"),
            spectra:encode(string, string_constraints_module, bounded_binary, <<"toolong">>),
            spectra:decode(string, string_constraints_module, date_binary, "not-a-date"),
            spectra:encode(string, string_constraints_module, date_binary, <<"not-a-date">>),
            spectra:decode(string, string_constraints_module, bounded_local, "abc"),
            spectra:encode(string, string_constraints_module, bounded_local, <<"abc">>),
            spectra:decode(string, string_constraints_module, bounded_local, "a"),
            spectra:encode(string, string_constraints_module, bounded_local, <<"a">>),
            spectra:decode(string, string_constraints_module, bounded_remote, "abc"),
            spectra:encode(string, string_constraints_module, bounded_remote, <<"abc">>),
            spectra:decode(string, string_constraints_module, bounded_remote, "a"),
            spectra:encode(string, string_constraints_module, bounded_remote, <<"a">>),
            spectra:decode(string, string_constraints_module, pattern_remote, "hello"),
            spectra:encode(string, string_constraints_module, pattern_remote, <<"hello">>),
            spectra:decode(string, string_constraints_module, pattern_remote, "Hello"),
            spectra:encode(string, string_constraints_module, pattern_remote, <<"Hello">>),
            spectra:decode(string, string_constraints_module, digit_string, "123"),
            spectra:encode(string, string_constraints_module, digit_string, "123"),
            spectra:decode(string, string_constraints_module, digit_string, "abc"),
            spectra:encode(string, string_constraints_module, digit_string, "abc"),
            spectra:decode(string, string_constraints_module, single_codepoint_string, [16#E9]),
            spectra:encode(string, string_constraints_module, single_codepoint_string, [16#E9]),
            spectra:decode(string, string_constraints_module, exact_seven_string, FamilyStr),
            spectra:encode(string, string_constraints_module, exact_seven_string, FamilyStr),
            spectra:encode(string, string_constraints_module, bounded_binary, <<255, 255>>)
        }
    ),
    ?assertMatch(
        {ok, FamilyBin},
        spectra:decode(string, string_constraints_module, exact_seven_binary, FamilyStr)
    ),
    ?assertError(
        {invalid_string_pattern, <<"[invalid">>, _},
        spectra:decode(string, string_constraints_module, invalid_pattern_binary, "anything")
    ),
    ?assertError(
        {invalid_string_pattern, <<"[invalid">>, _},
        spectra:encode(string, string_constraints_module, invalid_pattern_binary, <<"anything">>)
    ).

%% -----------------------------------------------------------------------
%% Local alias propagation in JSON and JSON Schema (H3)
%% -----------------------------------------------------------------------

local_alias_constraints_json_and_schema_test() ->
    ?assertMatch(
        {
            #{type := <<"string">>, minLength := 2, maxLength := 5},
            {ok, <<"abc">>},
            {error, [#sp_error{type = type_mismatch, ctx = #{min_length := 2}}]},
            {error, [#sp_error{type = type_mismatch, ctx = #{max_length := 5}}]},
            {ok, <<"abc">>},
            {error, [#sp_error{type = type_mismatch, ctx = #{min_length := 2}}]},
            {error, [#sp_error{type = type_mismatch, ctx = #{max_length := 5}}]}
        },
        {
            spectra:schema(json_schema, string_constraints_module, bounded_local, [pre_encoded]),
            spectra:decode(json, string_constraints_module, bounded_local, <<"abc">>, [
                pre_decoded
            ]),
            spectra:decode(json, string_constraints_module, bounded_local, <<"a">>, [pre_decoded]),
            spectra:decode(json, string_constraints_module, bounded_local, <<"toolong">>, [
                pre_decoded
            ]),
            spectra:encode(json, string_constraints_module, bounded_local, <<"abc">>, [
                pre_encoded
            ]),
            spectra:encode(json, string_constraints_module, bounded_local, <<"a">>, [pre_encoded]),
            spectra:encode(json, string_constraints_module, bounded_local, <<"toolong">>, [
                pre_encoded
            ])
        }
    ).

%% -----------------------------------------------------------------------
%% Invalid/improper/nested lists return type_mismatch instead of crashing (M1)
%% -----------------------------------------------------------------------

invalid_string_lists_return_error_test() ->
    ?assertMatch(
        {
            {error, [#sp_error{type = type_mismatch}]},
            {error, [#sp_error{type = type_mismatch}]},
            {error, [#sp_error{type = type_mismatch}]},
            {error, [#sp_error{type = type_mismatch}]},
            {error, [#sp_error{type = type_mismatch, ctx = #{min_length := 2}}]},
            {ok, "ab"},
            {error, [#sp_error{type = type_mismatch}]},
            {error, [#sp_error{type = type_mismatch}]},
            {error, [#sp_error{type = type_mismatch}]},
            {error, [#sp_error{type = type_mismatch}]},
            {error, [#sp_error{type = type_mismatch}]},
            {error, [#sp_error{type = type_mismatch}]}
        },
        {
            spectra:decode(string, string_constraints_module, bounded_string, [$a | $b]),
            spectra:encode(string, string_constraints_module, bounded_string, [$a | $b]),
            spectra:decode(string, string_constraints_module, digit_string, [foo]),
            spectra:encode(string, string_constraints_module, digit_string, [foo]),
            spectra:decode(string, string_constraints_module, bounded_string, ["a"]),
            spectra:decode(string, string_constraints_module, bounded_string, ["ab"]),
            spectra:decode(string, string_constraints_module, plain_nonempty_binary, [""]),
            spectra:encode(binary_string, string_constraints_module, bounded_string, [$a | $b]),
            spectra:encode(binary_string, string_constraints_module, bounded_string, [foo]),
            spectra:decode(string, spectra_string_test, my_nonempty_string, [""]),
            spectra:encode(string, spectra_string_test, my_nonempty_string, [""]),
            spectra:encode(binary_string, spectra_string_test, my_nonempty_string, [""])
        }
    ).
