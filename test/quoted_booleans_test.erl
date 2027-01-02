-module(quoted_booleans_test).

-include_lib("eunit/include/eunit.hrl").

-include("../include/spectra.hrl").

-compile(nowarn_unused_type).

-type yes() :: true.
-type no() :: false.
-type literals() :: true | false.
-type flag() :: boolean().
-type maybe_yes() :: true | undefined.
-type flag_or_binary() :: boolean() | binary().
-type binary_or_flag() :: binary() | boolean().
-type yes_or_binary() :: true | binary().
-type text() :: binary().
-type name() :: atom().
-type anything() :: term().
-type flags() :: [boolean()].
-type nested() :: #{v := #{w := true | undefined}}.
-type by_flag() :: #{boolean() => integer()}.
-type by_literal() :: #{true | false => integer()}.

-record(user, {active :: boolean(), consent :: true | undefined}).

-define(ACCEPT, [{decode_quoted_booleans, true}]).
-define(REJECT, [{decode_quoted_booleans, false}]).

with_setting(Value, Tests) ->
    {setup,
        fun() ->
            Previous = application:get_env(spectra, decode_quoted_booleans),
            ok = set(Value),
            Previous
        end,
        fun
            (undefined) -> ok = set(unset);
            ({ok, Previous}) -> ok = set(Previous)
        end, Tests}.

set(unset) -> application:unset_env(spectra, decode_quoted_booleans);
set(Value) -> application:set_env(spectra, decode_quoted_booleans, Value).

quoted_booleans_test_() ->
    [
        with_setting(unset, [
            fun() -> rejects([]) end,
            fun() -> accepts(?ACCEPT) end,
            fun() -> accepts([decode_quoted_booleans]) end,
            fun accept_keeps_other_values/0,
            fun accept_works_with_pre_decoded_and_type_info/0,
            fun accept_combines_with_other_options/0,
            fun accept_covers_map_keys/0,
            fun encode_and_schema_do_not_change/0,
            fun invalid_option_raises_badarg/0
        ]),
        with_setting(false, [
            fun() -> rejects([]) end,
            fun() -> accepts(?ACCEPT) end
        ]),
        with_setting(true, [
            fun() -> accepts([]) end,
            fun() -> rejects(?REJECT) end,
            fun encode_and_schema_do_not_change/0
        ]),
        with_setting(bogus, [fun invalid_setting_raises_invalid_config/0])
    ].

decode(Type, Json, Options) ->
    spectra:decode(json, ?MODULE, Type, Json, Options).

accepts(Options) ->
    [
        ?assertEqual({Type, Json, {ok, Expected}}, {Type, Json, decode(Type, Json, Options)})
     || {Type, Json, Expected} <- [
            {yes, ~b("true"), true},
            {no, ~b("false"), false},
            {literals, ~b("true"), true},
            {literals, ~b("false"), false},
            {flag, ~b("true"), true},
            {flag, ~b("false"), false},
            {maybe_yes, ~b("true"), true},
            {flags, ~b(["true", false, "false"]), [true, false, false]},
            {nested, ~b({"v": {"w": "true"}}), #{v => #{w => true}}},
            {user, ~b({"active": "false", "consent": "true"}), #user{
                active = false, consent = true
            }},
            %% The first member of a union that matches gives the value.
            {flag_or_binary, ~b("true"), true},
            {yes_or_binary, ~b("true"), true},
            {yes_or_binary, ~b("false"), ~"false"},
            {binary_or_flag, ~b("true"), ~"true"}
        ]
    ].

rejects(Options) ->
    [
        ?assertMatch(
            {Type, Json, {error, [#sp_error{type = type_mismatch}]}},
            {Type, Json, decode(Type, Json, Options)}
        )
     || {Type, Json} <- [
            {yes, ~b("true")},
            {no, ~b("false")},
            {literals, ~b("true")},
            {flag, ~b("true")},
            {flag, ~b("false")},
            {flags, ~b(["true"])}
        ]
    ],
    ?assertEqual({ok, ~"true"}, decode(flag_or_binary, ~b("true"), Options)),
    ?assertEqual({ok, ~"true"}, decode(yes_or_binary, ~b("true"), Options)).

accept_keeps_other_values() ->
    [
        ?assertEqual({Type, Json, {ok, Expected}}, {Type, Json, decode(Type, Json, ?ACCEPT)})
     || {Type, Json, Expected} <- [
            {yes, ~b(true), true},
            {no, ~b(false), false},
            {flag, ~b(true), true},
            {maybe_yes, ~b(null), undefined},
            {text, ~b("true"), ~"true"},
            {name, ~b("true"), true},
            {anything, ~b("true"), ~"true"}
        ]
    ],
    [
        ?assertMatch(
            {Type, Json, {error, [#sp_error{} | _]}}, {Type, Json, decode(Type, Json, ?ACCEPT)}
        )
     || {Type, Json} <- [
            {yes, ~b("false")},
            {yes, ~b(false)},
            {no, ~b("true")},
            {flag, ~b("TRUE")},
            {flag, ~b("yes")},
            {flag, ~b("")},
            {flag, ~b(1)},
            {flag, ~b(null)}
        ]
    ].

accept_works_with_pre_decoded_and_type_info() ->
    ?assertEqual({ok, true}, decode(flag, ~"true", [pre_decoded | ?ACCEPT])),
    TypeInfo = spectra_abstract_code:types_in_module(?MODULE),
    ?assertEqual({ok, true}, spectra:decode(json, TypeInfo, yes, ~b("true"), ?ACCEPT)).

accept_combines_with_other_options() ->
    Options = [{float_decoding, strict}, {unknown_fields, reject} | ?ACCEPT],
    ?assertEqual(
        {ok, #user{active = true, consent = undefined}},
        decode(user, ~b({"active": "true"}), Options)
    ),
    ?assertMatch(
        {error, [#sp_error{location = [~"x"], type = unknown_field}]},
        decode(user, ~b({"active": "true", "x": 1}), Options)
    ).

%% A JSON object key is always a string.
accept_covers_map_keys() ->
    Json = ~b({"true": 1, "false": 2}),
    Map = #{true => 1, false => 2},
    ?assertEqual({ok, Map}, decode(by_literal, Json, ?ACCEPT)),
    ?assertEqual({ok, Map}, decode(by_literal, Json, [])),
    ?assertEqual({ok, Map}, decode(by_flag, Json, ?ACCEPT)).

encode_and_schema_do_not_change() ->
    [
        begin
            {ok, Json} = spectra:encode(json, ?MODULE, Type, Value),
            ?assertEqual(Expected, iolist_to_binary(Json))
        end
     || {Type, Value, Expected} <- [
            {yes, true, ~b(true)}, {no, false, ~b(false)}, {flag, true, ~b(true)}
        ]
    ],
    Schema = json:decode(iolist_to_binary(spectra:schema(json_schema, ?MODULE, flag))),
    ?assertMatch(#{~"type" := ~"boolean"}, Schema),
    ?assertEqual(false, maps:is_key(~"oneOf", Schema)).

invalid_setting_raises_invalid_config() ->
    ?assertError(
        {invalid_config, decode_quoted_booleans, bogus},
        spectra:decode(json, ?MODULE, flag, ~b(true))
    ).

invalid_option_raises_badarg() ->
    Data = ~b("secret"),
    [
        try decode(flag, Data, Options) of
            Result -> erlang:error({expected_badarg, Options, Result})
        catch
            error:badarg:Stacktrace ->
                ?assertMatch([{spectra, decode, 5, _} | _], Stacktrace),
                #{5 := Message} = spectra:format_error(badarg, Stacktrace),
                ?assertEqual(
                    "the decode_quoted_booleans option must be true or false, got: " ++ Got,
                    unicode:characters_to_list(Message)
                )
        end
     || {Options, Got} <- [
            {[{decode_quoted_booleans, bogus}], "bogus"},
            {[{decode_quoted_booleans, undefined}], "undefined"}
        ]
    ].
