-module(discriminator_test).

-include_lib("eunit/include/eunit.hrl").

-include("../include/spectra.hrl").

-compile([nowarn_unused_type, nowarn_unused_record]).

%% Basic map union (issue #214)
-type circle() :: #{type := circle, radius := number()}.
-type square() :: #{type := square, side := number()}.

-spectra(#{
    title => <<"Shape">>,
    description => <<"A geometric shape">>,
    examples => [#{type => circle, radius => 3}],
    discriminator => #{property => <<"type">>, source => field}
}).
-type shape() :: circle() | square().

%% Record members & mixed map/record union
-record(rec_circle, {type :: circle, radius :: number()}).
-record(rec_square, {type :: square, side :: number()}).

-spectra(#{discriminator => #{property => <<"type">>, source => field}}).
-type rec_shape() :: #rec_circle{} | #rec_square{}.

-spectra(#{discriminator => #{property => <<"type">>, source => field}}).
-type mixed_shape() :: circle() | #rec_square{}.

%% Single record wrapped by named type aliases with field overrides
-record(ev, {kind :: atom(), payload :: binary()}).
-type login_ev() :: #ev{kind :: login}.
-type logout_ev() :: #ev{kind :: logout}.

-spectra(#{discriminator => #{property => <<"kind">>, source => field}}).
-type event() :: login_ev() | logout_ev().

%% Remote member types and alias chains
-type local_tag_circle() :: discriminator_remote_types:tag_circle().
-type aliased_circle() :: #{type := local_tag_circle(), radius := number()}.

-spectra(#{discriminator => #{property => <<"type">>, source => field}}).
-type remote_shape() :: discriminator_remote_types:circle() | discriminator_remote_types:square().

-spectra(#{discriminator => #{property => <<"type">>, source => field}}).
-type alias_chain_shape() :: aliased_circle() | discriminator_remote_types:square().

-type remote_shape_list() :: [discriminator_remote_types:shape()].
-type remote_tree_alias() :: discriminator_remote_types:tree().

%% field_aliases and only on members
-spectra(#{field_aliases => #{kind => <<"type">>}}).
-type kind_circle() :: #{kind := circle, radius := number()}.

-spectra(#{field_aliases => #{tag => <<"type">>}}).
-type tag_square() :: #{tag := square, side := number()}.

-spectra(#{discriminator => #{property => <<"type">>, source => field}}).
-type aliased_field_shape() :: kind_circle() | tag_square().

%% Record with only excluding an earlier field (checks true tuple index on encode)
-spectra(#{only => [kind, side]}).
-record(shifted_square, {ignored :: binary(), kind :: square, side :: number()}).

-spectra(#{field_aliases => #{kind => <<"type">>}}).
-type shifted_square_ref() :: #shifted_square{}.

-spectra(#{discriminator => #{property => <<"type">>, source => field}}).
-type shifted_record_shape() :: kind_circle() | shifted_square_ref().

%% Integer-keyed map field aliased to <<"type">>
-spectra(#{field_aliases => #{1 => <<"type">>}}).
-type int_key_circle() :: #{1 := circle, radius := number()}.

-spectra(#{discriminator => #{property => <<"type">>, source => field}}).
-type int_key_shape() :: int_key_circle() | square().

%% Nullable discriminated unions
-spectra(#{discriminator => #{property => <<"type">>, source => field}}).
-type maybe_shape_undef() :: circle() | square() | undefined.

-spectra(#{discriminator => #{property => <<"type">>, source => field}}).
-type maybe_shape_nil() :: circle() | square() | nil.

-type alias_maybe_shape() :: maybe_shape_undef().
-type box(T) :: #{value := T}.

-type shape_holder() :: #{
    main := shape(),
    extras := [shape()],
    opt := maybe_shape_undef(),
    opt_alias := alias_maybe_shape(),
    opt_list := [maybe_shape_undef()]
}.

-type nested_undef_holder() :: #{
    item := maybe_shape_undef() | undefined
}.

-type maybe_shape_or_int() :: maybe_shape_undef() | integer().
-type maybe_shape_or_int_holder() :: #{
    val := maybe_shape_or_int(),
    items := [maybe_shape_or_int()],
    boxed := box(maybe_shape_undef())
}.

%% Alias transforms on a discriminated union
-spectra(#{only => [radius]}).
-type shape_only_drops_tag() :: shape().

-spectra(#{field_aliases => #{type => <<"kind">>}}).
-type shape_renamed_tag() :: shape().

%% Union whose member holds another discriminated union
-type wrapped_shape() :: #{type := wrapped, inner := shape()}.
-type plain_leaf() :: #{type := plain, value := integer()}.
-spectra(#{discriminator => #{property => <<"type">>, source => field}}).
-type outer_disc_union() :: wrapped_shape() | plain_leaf().

%% Re-export of remote discriminated union
-type reexported_shape() :: discriminator_remote_types:shape().

%% Nullable-field members for with_nil_fields webhook tests
-type null_circle() :: #{type := circle, radius := number(), label := binary() | undefined}.
-type null_square() :: #{type := square, side := number(), note := binary() | undefined}.

-spectra(#{discriminator => #{property => <<"type">>, source => field}}).
-type null_shape() :: null_circle() | null_square().

-type null_container_a() :: #{a := null_shape()}.
-type null_container_b() :: #{b := null_shape()}.

%% For parameter-only holder test
-type param_shape_holder() :: #{s := shape()}.

%% For container error path unwinding
-type shape_list_container() :: #{shapes := [shape()]}.

%% For record-only tag exclusion test
-spectra(#{only => [side]}).
-record(rec_no_tag, {type :: square, side :: number()}).

-spectra(#{discriminator => #{property => <<"type">>, source => field}}).
-type rec_tag_excluded_union() :: circle() | #rec_no_tag{}.

%% Step 2: source => record_name
-spectra(#{examples => [{rn_circle, 3, <<"red">>}]}).
-record(rn_circle, {radius :: number(), color :: binary() | undefined}).
-record(rn_square, {side :: number()}).

-spectra(#{
    examples => [{rn_circle, 5, undefined}],
    discriminator => #{property => <<"type">>, source => record_name}
}).
-type rn_shape() :: #rn_circle{} | #rn_square{}.

-spectra(#{discriminator => #{property => <<"type">>, source => record_name}}).
-type rn_maybe_shape() :: #rn_circle{} | #rn_square{} | undefined.

-record(rn_leaf, {value :: integer()}).
-record(rn_branch, {children :: [rn_tree()]}).

-spectra(#{discriminator => #{property => <<"type">>, source => record_name}}).
-type rn_tree() :: #rn_leaf{} | #rn_branch{}.

-spectra(#{only => [side]}).
-record(rn_only_drops_type, {type :: atom(), side :: number()}).

-spectra(#{discriminator => #{property => <<"type">>, source => record_name}}).
-type rn_only_safe_union() :: #rn_circle{} | #rn_only_drops_type{}.

%% Step 2: router map on records
-spectra(#{
    discriminator => #{
        property => <<"kind">>,
        source => #{
            <<"c">> => rn_circle,
            <<"s">> => {record, rn_square}
        }
    }
}).
-type rn_router_shape() :: #rn_circle{} | #rn_square{}.

-type rn_circle_alias() :: #rn_circle{}.
-spectra(#{
    discriminator => #{
        property => <<"kind">>,
        source => #{
            <<"local_alias">> => {type, rn_circle_alias, 0},
            <<"local_rec">> => {?MODULE, rn_square},
            <<"remote_rec">> => {discriminator_remote_types, {record, ext_rec}}
        }
    }
}).
-type rn_router_target_forms() ::
    rn_circle_alias() | #rn_square{} | discriminator_remote_types:ext_rec().

%% Records without fields
-record(ping, {}).
-record(pong, {}).

-spectra(#{discriminator => #{property => <<"kind">>, source => record_name}}).
-type empty_rec_union() :: #ping{} | #pong{}.

-spectra(#{
    discriminator => #{property => <<"kind">>, source => #{<<"i">> => ping, <<"o">> => pong}}
}).
-type empty_rec_router() :: #ping{} | #pong{}.

%% Injected unions in containers and in another union
-type rn_container() :: #{
    items := [rn_shape()],
    mixed := rn_shape() | integer(),
    router := rn_router_shape(),
    'maybe' := rn_maybe_shape()
}.

%% Alias of a discriminated union that changes the resolved union
-spectra(#{field_aliases => #{radius => <<"r">>, side => <<"s">>}}).
-type aliased_rn_shape() :: rn_shape().
-type both_rn_shapes() :: #{a := rn_shape(), b := aliased_rn_shape()}.

%% Invalid structural discriminator unions (valid extraction, invalid resolution)
-spectra(#{discriminator => #{property => <<"type">>, source => field}}).
-type empty_disc_union() :: undefined | nil.

-spectra(#{discriminator => #{property => <<"type">>, source => field}}).
-type inline_member_union() :: #{type := circle, radius := number()} | square().

-type tagged(Tag, Val) :: #{type := Tag, val := Val}.
-spectra(#{discriminator => #{property => <<"type">>, source => field}}).
-type param_member_union() :: tagged(circle, number()) | square().

-spectra(#{discriminator => #{property => <<"kind">>, source => field}}).
-type inline_rec_override_union() :: #ev{kind :: login} | #ev{kind :: logout}.

-spectra(#{only => [type], discriminator => #{property => <<"type">>, source => field}}).
-type union_with_only() :: circle() | square().

-spectra(#{
    field_aliases => #{type => <<"kind">>},
    discriminator => #{property => <<"kind">>, source => field}
}).
-type union_with_field_aliases() :: circle() | square().

-type non_obj_member() :: integer().
-spectra(#{discriminator => #{property => <<"type">>, source => field}}).
-type non_obj_union() :: circle() | non_obj_member().

-type nested_inner_union() :: circle() | square().
-spectra(#{discriminator => #{property => <<"type">>, source => field}}).
-type nested_union_member() :: nested_inner_union() | #rec_square{}.

-type missing_prop_member() :: #{side := number()}.
-spectra(#{discriminator => #{property => <<"type">>, source => field}}).
-type missing_prop_union() :: circle() | missing_prop_member().

-type opt_prop_member() :: #{type => square, side := number()}.
-spectra(#{discriminator => #{property => <<"type">>, source => field}}).
-type opt_prop_union() :: circle() | opt_prop_member().

-type nullable_prop_member() :: #{type := square | undefined, side := number()}.
-spectra(#{discriminator => #{property => <<"type">>, source => field}}).
-type nullable_prop_union() :: circle() | nullable_prop_member().

-type non_lit_binary_member() :: #{type := binary(), side := number()}.
-spectra(#{discriminator => #{property => <<"type">>, source => field}}).
-type non_lit_binary_union() :: circle() | non_lit_binary_member().

-type multi_lit_member() :: #{type := square | oval, side := number()}.
-spectra(#{discriminator => #{property => <<"type">>, source => field}}).
-type multi_lit_union() :: circle() | multi_lit_member().

-type int_lit_member() :: #{type := 1, side := number()}.
-spectra(#{discriminator => #{property => <<"type">>, source => field}}).
-type int_lit_union() :: circle() | int_lit_member().

-type bool_lit_member() :: #{type := true, side := number()}.
-spectra(#{discriminator => #{property => <<"type">>, source => field}}).
-type bool_lit_union() :: circle() | bool_lit_member().

-type undef_lit_member() :: #{type := undefined, side := number()}.
-spectra(#{discriminator => #{property => <<"type">>, source => field}}).
-type undef_lit_union() :: circle() | undef_lit_member().

-type nil_list_lit_member() :: #{type := [], side := number()}.
-spectra(#{discriminator => #{property => <<"type">>, source => field}}).
-type nil_list_lit_union() :: circle() | nil_list_lit_member().

-type dup_circle() :: #{type := circle, diameter := number()}.
-spectra(#{discriminator => #{property => <<"type">>, source => field}}).
-type duplicate_tag_union() :: circle() | dup_circle().

-type cyclic_a() :: cyclic_b().
-type cyclic_b() :: cyclic_a().
-spectra(#{discriminator => #{property => <<"type">>, source => field}}).
-type cyclic_member_union() :: circle() | cyclic_a().

%% Negative cases for record_name, struct_name, and router map
-spectra(#{discriminator => #{property => <<"type">>, source => record_name}}).
-type rn_with_plain_map() :: #rn_circle{} | circle().

-spectra(#{discriminator => #{property => <<"type">>, source => struct_name}}).
-type sn_with_record() :: #rn_circle{} | #rn_square{}.

-spectra(#{discriminator => #{property => <<"type">>, source => struct_name}}).
-type sn_with_plain_map() :: circle() | square().

-spectra(#{discriminator => #{property => <<"type">>, source => #{<<"c">> => rn_circle}}}).
-type router_with_plain_map() :: circle() | square().

-record(rn_has_type, {type :: atom(), v :: integer()}).
-spectra(#{discriminator => #{property => <<"type">>, source => record_name}}).
-type rn_prop_collision() :: #rn_circle{} | #rn_has_type{}.

-spectra(#{field_aliases => #{kind => <<"type">>}}).
-record(rn_aliased_type, {kind :: atom(), v :: integer()}).
-spectra(#{discriminator => #{property => <<"type">>, source => record_name}}).
-type rn_alias_prop_collision() :: #rn_circle{} | #rn_aliased_type{}.

-type rn_circle_alias_b() :: #rn_circle{}.
-spectra(#{discriminator => #{property => <<"type">>, source => record_name}}).
-type rn_dup_record() :: rn_circle_alias() | rn_circle_alias_b().

-spectra(#{
    discriminator => #{
        property => <<"kind">>, source => #{<<"c">> => rn_circle, <<"x">> => rn_leaf}
    }
}).
-type router_unused_entry() :: #rn_circle{} | #rn_square{}.

-spectra(#{
    discriminator => #{
        property => <<"kind">>, source => #{<<"c">> => rn_circle, <<"s">> => rn_circle}
    }
}).
-type router_dup_target() :: #rn_circle{} | #rn_square{}.

-spectra(#{discriminator => #{property => <<"kind">>, source => #{<<"c">> => rn_circle}}}).
-type router_unmapped_member() :: #rn_circle{} | #rn_square{}.

%% ---------------------------------------------------------------------------
%% Helpers
%% ---------------------------------------------------------------------------

json_roundtrip(Term) ->
    json:decode(iolist_to_binary(json:encode(Term))).

make_openapi(Endpoints) ->
    make_openapi(Endpoints, []).

make_openapi(Endpoints, Webhooks) ->
    {ok, Spec} = spectra_openapi:to_openapi(
        #{title => <<"Discriminator Test API">>, version => <<"1.0.0">>},
        Endpoints,
        Webhooks,
        [pre_encoded]
    ),
    json_roundtrip(Spec).

response_endpoint(Path, Mod, Schema) ->
    spectra_openapi:add_response(
        spectra_openapi:endpoint(get, Path),
        spectra_openapi:response_with_body(
            spectra_openapi:response(200, <<"OK">>), Mod, Schema
        )
    ).

assert_valid_openapi(Spec) ->
    case openapi_validator_helper:validate_openapi_3_1(Spec) of
        ok -> ok;
        {skip, Reason} -> io:format("Skipping OpenAPI validation: ~p~n", [Reason]);
        {error, Err} -> ?assertEqual(ok, {error, Err})
    end.

assert_openapi_badarg(Fun, ExpectedSubstrings) ->
    try Fun() of
        Result ->
            ?assert(false, io_lib:format("Expected badarg, got: ~p", [Result]))
    catch
        error:badarg:Stacktrace ->
            #{general := Message} = spectra_openapi:format_error(badarg, Stacktrace),
            BinMessage = unicode:characters_to_binary(Message),
            lists:foreach(
                fun(Expected) ->
                    ?assertNotEqual(nomatch, binary:match(BinMessage, Expected), BinMessage)
                end,
                ExpectedSubstrings
            )
    end.

assert_invalid_discriminator(ErrorTag, Fun) ->
    try Fun() of
        Result ->
            ?assert(
                false,
                io_lib:format("Expected invalid_discriminator ~p, got: ~p", [ErrorTag, Result])
            )
    catch
        error:badarg:Stack ->
            [{_Module, _Function, _Arity, Info} | _] = Stack,
            #{cause := {invalid_discriminator, Reason}} = proplists:get_value(error_info, Info),
            ?assertEqual(ErrorTag, element(1, Reason)),
            #{general := Message} = spectra:format_error(badarg, Stack),
            ?assertMatch(<<_, _/binary>>, unicode:characters_to_binary(Message))
    end.

assert_no_ref_or_discriminator(Term) when is_map(Term) ->
    ?assertNot(maps:is_key(<<"$ref">>, Term)),
    ?assertNot(maps:is_key(<<"discriminator">>, Term)),
    lists:foreach(fun assert_no_ref_or_discriminator/1, maps:values(Term));
assert_no_ref_or_discriminator(Term) when is_list(Term) ->
    lists:foreach(fun assert_no_ref_or_discriminator/1, Term);
assert_no_ref_or_discriminator(_Other) ->
    ok.

with_env(Key, Value, Fun) ->
    Prev = application:get_env(spectra, Key),
    case Value of
        unset -> application:unset_env(spectra, Key);
        _ -> application:set_env(spectra, Key, Value)
    end,
    try
        Fun()
    after
        case Prev of
            undefined -> application:unset_env(spectra, Key);
            {ok, OldVal} -> application:set_env(spectra, Key, OldVal)
        end
    end.

compile_and_load(Name, Source) ->
    {ok, Mod, Bin} = spectra_test_compile:compile_module(Source),
    Path = spectra_test_compile:temp_beam_path(Name),
    ok = file:write_file(Path, Bin),
    {module, Mod} = code:load_binary(Mod, Path, Bin),
    {Mod, Path}.

unload_and_delete(Mod, Path) ->
    code:purge(Mod),
    code:delete(Mod),
    file:delete(Path).

compile_error_for_source(Name, Source) ->
    {ok, _Mod, Bin} = spectra_test_compile:compile_module(Source),
    Path = spectra_test_compile:temp_beam_path(Name),
    ok = file:write_file(Path, Bin),
    try spectra_abstract_code:types_in_module_path(Path) of
        Result -> ?assert(false, io_lib:format("Expected error, got: ~p", [Result]))
    catch
        error:Reason -> Reason
    after
        file:delete(Path)
    end.

%% ---------------------------------------------------------------------------
%% Basic map union (issue #214) — OpenAPI 3.1 + standalone JSON Schema
%% ---------------------------------------------------------------------------

basic_map_union_openapi_and_json_schema_test() ->
    Spec = make_openapi([response_endpoint(<<"/shape">>, ?MODULE, {type, shape, 0})]),
    #{<<"components">> := #{<<"schemas">> := Schemas}} = Spec,
    ?assertMatch(
        #{
            <<"Shape0">> := #{
                <<"title">> := <<"Shape">>,
                <<"description">> := <<"A geometric shape">>,
                <<"examples">> := [#{<<"type">> := <<"circle">>, <<"radius">> := 3}],
                <<"oneOf">> := [
                    #{<<"$ref">> := <<"#/components/schemas/Circle0">>},
                    #{<<"$ref">> := <<"#/components/schemas/Square0">>}
                ],
                <<"discriminator">> := #{
                    <<"propertyName">> := <<"type">>,
                    <<"mapping">> := #{
                        <<"circle">> := <<"#/components/schemas/Circle0">>,
                        <<"square">> := <<"#/components/schemas/Square0">>
                    }
                }
            },
            <<"Circle0">> := #{<<"type">> := <<"object">>},
            <<"Square0">> := #{<<"type">> := <<"object">>}
        },
        Schemas
    ),
    assert_valid_openapi(Spec),

    JsonSchema = json_roundtrip(
        spectra:schema(json_schema, ?MODULE, {type, shape, 0}, [pre_encoded])
    ),
    ?assertMatch(
        #{
            <<"$schema">> := <<"https://json-schema.org/draft/2020-12/schema">>,
            <<"title">> := <<"Shape">>,
            <<"description">> := <<"A geometric shape">>,
            <<"examples">> := [#{<<"type">> := <<"circle">>, <<"radius">> := 3}],
            <<"oneOf">> := [
                #{
                    <<"type">> := <<"object">>,
                    <<"properties">> := #{
                        <<"type">> := #{<<"enum">> := [<<"circle">>]},
                        <<"radius">> := #{<<"type">> := <<"number">>}
                    }
                },
                #{
                    <<"type">> := <<"object">>,
                    <<"properties">> := #{
                        <<"type">> := #{<<"enum">> := [<<"square">>]},
                        <<"side">> := #{<<"type">> := <<"number">>}
                    }
                }
            ]
        },
        JsonSchema
    ),
    assert_no_ref_or_discriminator(JsonSchema),
    json_schema_validator_helper:validate_or_skip(JsonSchema).

%% ---------------------------------------------------------------------------
%% Records, mixed map/record, and record-alias overrides (source => field)
%% ---------------------------------------------------------------------------

record_and_mixed_unions_test() ->
    Spec = make_openapi([
        response_endpoint(<<"/rec">>, ?MODULE, {type, rec_shape, 0}),
        response_endpoint(<<"/mixed">>, ?MODULE, {type, mixed_shape, 0}),
        response_endpoint(<<"/event">>, ?MODULE, {type, event, 0})
    ]),
    #{<<"components">> := #{<<"schemas">> := Schemas}} = Spec,
    ?assertMatch(
        #{
            <<"RecShape0">> := #{
                <<"oneOf">> := [
                    #{<<"$ref">> := <<"#/components/schemas/RecCircle">>},
                    #{<<"$ref">> := <<"#/components/schemas/RecSquare">>}
                ],
                <<"discriminator">> := #{
                    <<"propertyName">> := <<"type">>,
                    <<"mapping">> := #{
                        <<"circle">> := <<"#/components/schemas/RecCircle">>,
                        <<"square">> := <<"#/components/schemas/RecSquare">>
                    }
                }
            },
            <<"MixedShape0">> := #{
                <<"oneOf">> := [
                    #{<<"$ref">> := <<"#/components/schemas/Circle0">>},
                    #{<<"$ref">> := <<"#/components/schemas/RecSquare">>}
                ],
                <<"discriminator">> := #{
                    <<"propertyName">> := <<"type">>,
                    <<"mapping">> := #{
                        <<"circle">> := <<"#/components/schemas/Circle0">>,
                        <<"square">> := <<"#/components/schemas/RecSquare">>
                    }
                }
            },
            <<"Event0">> := #{
                <<"oneOf">> := [
                    #{<<"$ref">> := <<"#/components/schemas/LoginEv0">>},
                    #{<<"$ref">> := <<"#/components/schemas/LogoutEv0">>}
                ],
                <<"discriminator">> := #{
                    <<"propertyName">> := <<"kind">>,
                    <<"mapping">> := #{
                        <<"login">> := <<"#/components/schemas/LoginEv0">>,
                        <<"logout">> := <<"#/components/schemas/LogoutEv0">>
                    }
                }
            }
        },
        Schemas
    ),
    assert_valid_openapi(Spec),

    ?assertEqual(
        {ok, #rec_circle{type = circle, radius = 2}},
        spectra:decode(json, ?MODULE, rec_shape, <<"{\"type\":\"circle\",\"radius\":2}">>)
    ),
    ?assertEqual(
        {ok, #{<<"type">> => <<"square">>, <<"side">> => 4}},
        spectra:encode(json, ?MODULE, rec_shape, #rec_square{type = square, side = 4}, [pre_encoded])
    ),
    ?assertEqual(
        {ok, #{type => circle, radius => 1}},
        spectra:decode(json, ?MODULE, mixed_shape, <<"{\"type\":\"circle\",\"radius\":1}">>)
    ),
    ?assertEqual(
        {ok, #rec_square{type = square, side = 3}},
        spectra:decode(json, ?MODULE, mixed_shape, <<"{\"type\":\"square\",\"side\":3}">>)
    ),
    ?assertEqual(
        {ok, #{<<"type">> => <<"circle">>, <<"radius">> => 1}},
        spectra:encode(json, ?MODULE, mixed_shape, #{type => circle, radius => 1}, [pre_encoded])
    ),
    ?assertEqual(
        {ok, #{<<"type">> => <<"square">>, <<"side">> => 3}},
        spectra:encode(
            json, ?MODULE, mixed_shape, #rec_square{type = square, side = 3}, [pre_encoded]
        )
    ),
    ?assertEqual(
        {ok, #ev{kind = login, payload = <<"tok">>}},
        spectra:decode(json, ?MODULE, event, <<"{\"kind\":\"login\",\"payload\":\"tok\"}">>)
    ),
    ?assertEqual(
        {ok, #{<<"kind">> => <<"logout">>, <<"payload">> => <<"bye">>}},
        spectra:encode(json, ?MODULE, event, #ev{kind = logout, payload = <<"bye">>}, [pre_encoded])
    ).

%% ---------------------------------------------------------------------------
%% Elixir struct members (source => field)
%% ---------------------------------------------------------------------------

elixir_struct_members_test() ->
    {CircleMod, CirclePath} = compile_and_load(
        "disc_circle",
        "-module('Elixir.DiscShapes.Circle').\n"
        "-export(['__struct__'/0]).\n"
        "-export_type([t/0]).\n"
        "'__struct__'() -> #{'__struct__' => 'Elixir.DiscShapes.Circle', type => circle, radius => 0}.\n"
        "-type t() :: #{'__struct__' := 'Elixir.DiscShapes.Circle', type := circle, radius := number()}.\n"
    ),
    {SquareMod, SquarePath} = compile_and_load(
        "disc_square",
        "-module('Elixir.DiscShapes.Square').\n"
        "-export(['__struct__'/0]).\n"
        "-export_type([t/0]).\n"
        "'__struct__'() -> #{'__struct__' => 'Elixir.DiscShapes.Square', type => square, side => 0}.\n"
        "-type t() :: #{'__struct__' := 'Elixir.DiscShapes.Square', type := square, side := number()}.\n"
    ),
    {ShapeMod, ShapePath} = compile_and_load(
        "disc_shape",
        "-module('Elixir.DiscShapes.Shape').\n"
        "-export_type([t/0]).\n"
        "-spectra(#{discriminator => #{property => <<\"type\">>, source => field}}).\n"
        "-type t() :: 'Elixir.DiscShapes.Circle':t() | 'Elixir.DiscShapes.Square':t().\n"
    ),
    try
        Spec = make_openapi([response_endpoint(<<"/elixir-shape">>, ShapeMod, {type, t, 0})]),
        #{<<"components">> := #{<<"schemas">> := Schemas}} = Spec,
        ?assertMatch(
            #{
                <<"Shape">> := #{
                    <<"oneOf">> := [
                        #{<<"$ref">> := <<"#/components/schemas/Circle">>},
                        #{<<"$ref">> := <<"#/components/schemas/Square">>}
                    ],
                    <<"discriminator">> := #{
                        <<"propertyName">> := <<"type">>,
                        <<"mapping">> := #{
                            <<"circle">> := <<"#/components/schemas/Circle">>,
                            <<"square">> := <<"#/components/schemas/Square">>
                        }
                    }
                },
                <<"Circle">> := #{<<"type">> := <<"object">>},
                <<"Square">> := #{<<"type">> := <<"object">>}
            },
            Schemas
        ),
        assert_valid_openapi(Spec),
        ?assertEqual(
            {ok, #{'__struct__' => CircleMod, type => circle, radius => 5}},
            spectra:decode(json, ShapeMod, t, <<"{\"type\":\"circle\",\"radius\":5}">>)
        ),
        ?assertEqual(
            {ok, #{<<"type">> => <<"square">>, <<"side">> => 9}},
            spectra:encode(
                json,
                ShapeMod,
                t,
                #{'__struct__' => SquareMod, type => square, side => 9},
                [pre_encoded]
            )
        )
    after
        unload_and_delete(ShapeMod, ShapePath),
        unload_and_delete(SquareMod, SquarePath),
        unload_and_delete(CircleMod, CirclePath)
    end.

%% ---------------------------------------------------------------------------
%% Remote member types, alias chains, and outer union containing inner union
%% ---------------------------------------------------------------------------

remote_and_nested_disc_member_test() ->
    Spec = make_openapi([
        response_endpoint(<<"/remote">>, ?MODULE, {type, remote_shape, 0}),
        response_endpoint(<<"/alias-chain">>, ?MODULE, {type, alias_chain_shape, 0}),
        response_endpoint(<<"/outer">>, ?MODULE, {type, outer_disc_union, 0}),
        response_endpoint(<<"/remote-maybe">>, discriminator_remote_types, {type, maybe_shape, 0}),
        response_endpoint(
            <<"/remote-reexport">>, discriminator_remote_types, {type, reexported_shape, 0}
        )
    ]),
    #{<<"components">> := #{<<"schemas">> := Schemas}} = Spec,
    ?assertMatch(
        #{
            <<"RemoteShape0">> := #{
                <<"oneOf">> := [
                    #{<<"$ref">> := <<"#/components/schemas/Circle0">>},
                    #{<<"$ref">> := <<"#/components/schemas/Square0">>}
                ]
            },
            <<"AliasChainShape0">> := #{
                <<"oneOf">> := [
                    #{<<"$ref">> := <<"#/components/schemas/AliasedCircle0">>},
                    #{<<"$ref">> := <<"#/components/schemas/Square0">>}
                ]
            },
            <<"OuterDiscUnion0">> := #{
                <<"oneOf">> := [
                    #{<<"$ref">> := <<"#/components/schemas/WrappedShape0">>},
                    #{<<"$ref">> := <<"#/components/schemas/PlainLeaf0">>}
                ]
            },
            <<"WrappedShape0">> := #{
                <<"properties">> := #{
                    <<"inner">> := #{<<"$ref">> := <<"#/components/schemas/Shape0">>}
                }
            },
            <<"Shape0">> := #{<<"oneOf">> := _, <<"discriminator">> := _},
            <<"MaybeShape0">> := #{
                <<"anyOf">> := [
                    #{<<"oneOf">> := _, <<"discriminator">> := _},
                    #{<<"type">> := <<"null">>}
                ]
            },
            <<"ReexportedShape0">> := #{<<"oneOf">> := _, <<"discriminator">> := _}
        },
        Schemas
    ),
    assert_valid_openapi(Spec),
    ?assertEqual(
        {ok, #{type => circle, radius => 7}},
        spectra:decode(json, ?MODULE, alias_chain_shape, <<"{\"type\":\"circle\",\"radius\":7}">>)
    ),
    OuterJson = <<"{\"type\":\"wrapped\",\"inner\":{\"type\":\"square\",\"side\":3}}">>,
    ?assertEqual(
        {ok, #{type => wrapped, inner => #{type => square, side => 3}}},
        spectra:decode(json, ?MODULE, outer_disc_union, OuterJson)
    ),
    OuterSchema = json_roundtrip(
        spectra:schema(json_schema, ?MODULE, {type, outer_disc_union, 0}, [pre_encoded])
    ),
    assert_no_ref_or_discriminator(OuterSchema),
    json_schema_validator_helper:validate_or_skip(OuterSchema).

%% ---------------------------------------------------------------------------
%% field_aliases, record only (true tuple index), and integer-keyed map
%% ---------------------------------------------------------------------------

field_aliases_and_only_on_members_test() ->
    Spec = make_openapi([
        response_endpoint(<<"/aliased">>, ?MODULE, {type, aliased_field_shape, 0}),
        response_endpoint(<<"/shifted">>, ?MODULE, {type, shifted_record_shape, 0}),
        response_endpoint(<<"/int-key">>, ?MODULE, {type, int_key_shape, 0})
    ]),
    assert_valid_openapi(Spec),

    ?assertEqual(
        {ok, #{kind => circle, radius => 3}},
        spectra:decode(json, ?MODULE, aliased_field_shape, <<"{\"type\":\"circle\",\"radius\":3}">>)
    ),
    ?assertEqual(
        {ok, #{tag => square, side => 4}},
        spectra:decode(json, ?MODULE, aliased_field_shape, <<"{\"type\":\"square\",\"side\":4}">>)
    ),
    ?assertEqual(
        {ok, #{<<"type">> => <<"circle">>, <<"radius">> => 3}},
        spectra:encode(json, ?MODULE, aliased_field_shape, #{kind => circle, radius => 3}, [
            pre_encoded
        ])
    ),
    ?assertEqual(
        {ok, #{<<"type">> => <<"square">>, <<"side">> => 4}},
        spectra:encode(json, ?MODULE, aliased_field_shape, #{tag => square, side => 4}, [
            pre_encoded
        ])
    ),

    %% Record with only excluding earlier field 'ignored'
    ?assertEqual(
        {ok, #{<<"type">> => <<"square">>, <<"side">> => 6}},
        spectra:encode(
            json,
            ?MODULE,
            shifted_record_shape,
            #shifted_square{ignored = <<"drop_me">>, kind = square, side = 6},
            [pre_encoded]
        )
    ),
    ?assertEqual(
        {ok, #shifted_square{ignored = undefined, kind = square, side = 6}},
        spectra:decode(json, ?MODULE, shifted_record_shape, <<"{\"type\":\"square\",\"side\":6}">>)
    ),

    %% Integer-keyed map field aliased to <<"type">>
    ?assertEqual(
        {ok, #{1 => circle, radius => 9}},
        spectra:decode(json, ?MODULE, int_key_shape, <<"{\"type\":\"circle\",\"radius\":9}">>)
    ),
    ?assertEqual(
        {ok, #{<<"type">> => <<"circle">>, <<"radius">> => 9}},
        spectra:encode(json, ?MODULE, int_key_shape, #{1 => circle, radius => 9}, [pre_encoded])
    ).

%% ---------------------------------------------------------------------------
%% Nullable discriminated unions under all nil_fields settings + no double null
%% ---------------------------------------------------------------------------

nullable_discriminated_union_test_() ->
    [
        fun() -> nullable_under_setting(omit_or_null) end,
        fun() -> nullable_under_setting(null) end,
        fun() -> nullable_under_setting(omit) end
    ].

nullable_under_setting(Setting) ->
    with_env(nil_fields, Setting, fun() ->
        Spec = make_openapi([
            response_endpoint(<<"/maybe-undef">>, ?MODULE, {type, maybe_shape_undef, 0}),
            response_endpoint(<<"/maybe-nil">>, ?MODULE, {type, maybe_shape_nil, 0}),
            response_endpoint(<<"/holder">>, ?MODULE, {type, shape_holder, 0}),
            response_endpoint(<<"/nested-undef">>, ?MODULE, {type, nested_undef_holder, 0}),
            response_endpoint(<<"/maybe-or-int">>, ?MODULE, {type, maybe_shape_or_int, 0}),
            response_endpoint(
                <<"/maybe-or-int-holder">>, ?MODULE, {type, maybe_shape_or_int_holder, 0}
            )
        ]),
        #{<<"components">> := #{<<"schemas">> := Schemas}} = Spec,
        #{
            <<"MaybeShapeUndef0">> := MaybeUndefSchema,
            <<"ShapeHolder0">> := HolderSchema,
            <<"NestedUndefHolder0">> := NestedUndefSchema,
            <<"MaybeShapeOrIntHolder0">> := OrIntHolderSchema
        } = Schemas,
        #{<<"properties">> := HolderProps} = HolderSchema,
        #{<<"properties">> := NestedProps} = NestedUndefSchema,
        #{<<"properties">> := OrIntProps} = OrIntHolderSchema,
        case Setting of
            omit ->
                ?assertMatch(#{<<"oneOf">> := _, <<"discriminator">> := _}, MaybeUndefSchema),
                ?assertEqual(
                    #{<<"$ref">> => <<"#/components/schemas/MaybeShapeUndef0">>},
                    maps:get(<<"opt">>, HolderProps)
                ),
                ?assertEqual(
                    #{
                        <<"type">> => <<"array">>,
                        <<"items">> => #{
                            <<"anyOf">> => [
                                #{<<"$ref">> => <<"#/components/schemas/MaybeShapeUndef0">>},
                                #{<<"type">> => <<"null">>}
                            ]
                        }
                    },
                    maps:get(<<"opt_list">>, HolderProps)
                );
            _ ->
                ?assertMatch(
                    #{
                        <<"anyOf">> := [
                            #{<<"oneOf">> := _, <<"discriminator">> := _},
                            #{<<"type">> := <<"null">>}
                        ]
                    },
                    MaybeUndefSchema
                ),
                ?assertEqual(
                    #{<<"$ref">> => <<"#/components/schemas/MaybeShapeUndef0">>},
                    maps:get(<<"opt">>, HolderProps)
                ),
                ?assertEqual(
                    #{<<"$ref">> => <<"#/components/schemas/MaybeShapeUndef0">>},
                    maps:get(<<"opt_alias">>, HolderProps)
                ),
                ?assertEqual(
                    #{
                        <<"type">> => <<"array">>,
                        <<"items">> => #{
                            <<"$ref">> => <<"#/components/schemas/MaybeShapeUndef0">>
                        }
                    },
                    maps:get(<<"opt_list">>, HolderProps)
                ),
                ?assertEqual(
                    #{<<"$ref">> => <<"#/components/schemas/MaybeShapeUndef0">>},
                    maps:get(<<"item">>, NestedProps)
                ),
                %% maybe_shape() | integer() and box(maybe_shape()) must NOT add extra null
                ?assertEqual(
                    #{
                        <<"anyOf">> => [
                            #{<<"$ref">> => <<"#/components/schemas/MaybeShapeUndef0">>},
                            #{<<"type">> => <<"integer">>}
                        ]
                    },
                    maps:get(<<"val">>, OrIntProps)
                ),
                ?assertEqual(
                    #{
                        <<"type">> => <<"array">>,
                        <<"items">> => #{
                            <<"anyOf">> => [
                                #{<<"$ref">> => <<"#/components/schemas/MaybeShapeUndef0">>},
                                #{<<"type">> => <<"integer">>}
                            ]
                        }
                    },
                    maps:get(<<"items">>, OrIntProps)
                ),
                ExpectedBox =
                    case Setting of
                        null ->
                            #{
                                <<"type">> => <<"object">>,
                                <<"properties">> => #{
                                    <<"value">> => #{
                                        <<"$ref">> => <<"#/components/schemas/MaybeShapeUndef0">>
                                    }
                                },
                                <<"required">> => [<<"value">>]
                            };
                        omit_or_null ->
                            #{
                                <<"type">> => <<"object">>,
                                <<"properties">> => #{
                                    <<"value">> => #{
                                        <<"$ref">> => <<"#/components/schemas/MaybeShapeUndef0">>
                                    }
                                }
                            }
                    end,
                ?assertEqual(ExpectedBox, maps:get(<<"boxed">>, OrIntProps))
        end,
        assert_valid_openapi(Spec),

        ?assertEqual(
            {ok, undefined},
            spectra:decode(json, ?MODULE, maybe_shape_undef, <<"null">>)
        ),
        ?assertEqual(
            {ok, nil},
            spectra:decode(json, ?MODULE, maybe_shape_nil, <<"null">>)
        ),
        ?assertEqual(
            {ok, <<"null">>},
            spectra:encode(json, ?MODULE, maybe_shape_undef, undefined)
        ),
        ?assertEqual(
            {ok, <<"null">>},
            spectra:encode(json, ?MODULE, maybe_shape_nil, nil)
        ),
        ?assertMatch(
            {error, [#sp_error{type = type_mismatch}]},
            spectra:encode(json, ?MODULE, maybe_shape_undef, nil, [pre_encoded])
        ),
        ?assertMatch(
            {error, [#sp_error{type = type_mismatch}]},
            spectra:decode(json, ?MODULE, maybe_shape_undef, nil, [pre_decoded])
        )
    end).

%% ---------------------------------------------------------------------------
%% Nested, recursive, re-exported, direct bodies, and parameter-only / headers
%% ---------------------------------------------------------------------------

nested_and_recursive_discriminated_unions_test() ->
    TI = spectra_abstract_code:types_in_module(?MODULE),
    DirectListBody = spectra_type_info:get_type(TI, remote_shape_list, 0),
    DirectTreeBody = spectra_type_info:get_type(TI, remote_tree_alias, 0),
    Spec = make_openapi([
        response_endpoint(<<"/tree">>, discriminator_remote_types, {type, tree, 0}),
        response_endpoint(<<"/direct-list">>, ?MODULE, DirectListBody),
        response_endpoint(<<"/direct-tree">>, ?MODULE, DirectTreeBody),
        response_endpoint(<<"/reexport">>, ?MODULE, {type, reexported_shape, 0})
    ]),
    #{<<"components">> := #{<<"schemas">> := Schemas}} = Spec,
    ?assertMatch(
        #{
            <<"Tree0">> := #{
                <<"oneOf">> := [
                    #{<<"$ref">> := <<"#/components/schemas/Leaf0">>},
                    #{<<"$ref">> := <<"#/components/schemas/Branch0">>}
                ]
            },
            <<"Branch0">> := #{
                <<"properties">> := #{
                    <<"children">> := #{
                        <<"type">> := <<"array">>,
                        <<"items">> := #{<<"$ref">> := <<"#/components/schemas/Tree0">>}
                    }
                }
            },
            <<"Shape0">> := #{<<"oneOf">> := _, <<"discriminator">> := _},
            <<"ReexportedShape0">> := #{<<"oneOf">> := _, <<"discriminator">> := _}
        },
        Schemas
    ),
    assert_valid_openapi(Spec),

    Tree = #{
        type => branch,
        children => [
            #{type => leaf, value => 1},
            #{type => branch, children => [#{type => leaf, value => 2}]}
        ]
    },
    {ok, Encoded} = spectra:encode(json, discriminator_remote_types, tree, Tree),
    ?assertEqual(
        {ok, Tree},
        spectra:decode(json, discriminator_remote_types, tree, iolist_to_binary(Encoded))
    ).

direct_inline_discriminated_union_body_test() ->
    TI = spectra_abstract_code:types_in_module(?MODULE),
    ShapeType = spectra_type_info:get_type(TI, shape, 0),
    Spec = make_openapi([response_endpoint(<<"/inline-body">>, ?MODULE, ShapeType)]),
    #{
        <<"paths">> := #{
            <<"/inline-body">> := #{
                <<"get">> := #{
                    <<"responses">> := #{
                        <<"200">> := #{
                            <<"content">> := #{
                                <<"application/json">> := #{<<"schema">> := InlineSchema}
                            }
                        }
                    }
                }
            }
        },
        <<"components">> := #{<<"schemas">> := Schemas}
    } = Spec,
    ?assertMatch(
        #{
            <<"oneOf">> := [
                #{<<"$ref">> := <<"#/components/schemas/Circle0">>},
                #{<<"$ref">> := <<"#/components/schemas/Square0">>}
            ],
            <<"discriminator">> := #{<<"propertyName">> := <<"type">>}
        },
        InlineSchema
    ),
    ?assertEqual([<<"Circle0">>, <<"Square0">>], lists:sort(maps:keys(Schemas))),
    assert_valid_openapi(Spec).

parameter_only_and_header_inline_without_dangling_refs_test() ->
    ParamEp = spectra_openapi:add_response(
        spectra_openapi:with_parameter(
            spectra_openapi:endpoint(get, <<"/param-shape">>),
            ?MODULE,
            #{name => <<"s">>, in => query, required => false, schema => {type, shape, 0}}
        ),
        spectra_openapi:response_with_body(
            spectra_openapi:response(200, <<"OK">>), ?MODULE, {type, square, 0}
        )
    ),
    ParamHolderEp = spectra_openapi:add_response(
        spectra_openapi:with_parameter(
            spectra_openapi:endpoint(get, <<"/param-holder">>),
            ?MODULE,
            #{
                name => <<"h">>,
                in => query,
                required => false,
                schema => {type, param_shape_holder, 0}
            }
        ),
        spectra_openapi:response_with_header(
            spectra_openapi:response(200, <<"OK">>),
            <<"X-Shape">>,
            ?MODULE,
            #{required => false, schema => {type, shape, 0}}
        )
    ),
    Spec = make_openapi([ParamEp, ParamHolderEp]),
    #{<<"components">> := #{<<"schemas">> := Schemas}} = Spec,
    assert_no_ref_or_discriminator(maps:get(<<"Shape0">>, Schemas)),
    assert_no_ref_or_discriminator(maps:get(<<"ParamShapeHolder0">>, Schemas)),
    assert_valid_openapi(Spec).

invalid_discriminator_in_param_or_header_raises_badarg_test() ->
    ParamEp = spectra_openapi:add_response(
        spectra_openapi:with_parameter(
            spectra_openapi:endpoint(get, <<"/bad-param">>),
            ?MODULE,
            #{
                name => <<"bad">>,
                in => query,
                required => false,
                schema => {type, duplicate_tag_union, 0}
            }
        ),
        spectra_openapi:response(200, <<"OK">>)
    ),
    assert_openapi_badarg(
        fun() -> make_openapi([ParamEp]) end,
        [<<"duplicate tag">>]
    ),
    HeaderEp = spectra_openapi:add_response(
        spectra_openapi:endpoint(get, <<"/bad-header">>),
        spectra_openapi:response_with_header(
            spectra_openapi:response(200, <<"OK">>),
            <<"X-Bad">>,
            ?MODULE,
            #{required => false, schema => {type, duplicate_tag_union, 0}}
        )
    ),
    assert_openapi_badarg(
        fun() -> make_openapi([HeaderEp]) end,
        [<<"duplicate tag">>]
    ).

%% ---------------------------------------------------------------------------
%% with_nil_fields webhook component splitting (field + record_name)
%% ---------------------------------------------------------------------------

webhook_null_fields_split_test_() ->
    [
        fun null_only_webhook_uses_plain_names/0,
        fun mixed_endpoint_and_null_webhook_splits_union_and_members/0,
        fun partial_mix_endpoint_circle_webhook_union/0,
        fun partial_mix_endpoint_union_webhook_circle/0,
        fun mixed_containers_split_cleanly/0,
        fun identical_nullable_components_deduplicate/0,
        fun nullable_member_name_clash_raises/0
    ].

null_webhook(Name, Schema) ->
    spectra_openapi:with_nil_fields(
        spectra_openapi:with_request_body(
            spectra_openapi:webhook(Name, post), ?MODULE, Schema
        ),
        null
    ).

null_only_webhook_uses_plain_names() ->
    with_env(nil_fields, omit_or_null, fun() ->
        Spec = make_openapi([], [null_webhook(<<"shapeSent">>, {type, null_shape, 0})]),
        #{<<"components">> := #{<<"schemas">> := Schemas}} = Spec,
        ?assertEqual(
            [<<"NullCircle0">>, <<"NullShape0">>, <<"NullSquare0">>],
            lists:sort(maps:keys(Schemas))
        ),
        #{<<"NullCircle0">> := Circle, <<"NullSquare0">> := Square} = Schemas,
        ?assertEqual(
            [<<"label">>, <<"radius">>, <<"type">>],
            lists:sort(maps:get(<<"required">>, Circle))
        ),
        ?assertEqual(
            [<<"note">>, <<"side">>, <<"type">>],
            lists:sort(maps:get(<<"required">>, Square))
        ),
        assert_valid_openapi(Spec)
    end).

mixed_endpoint_and_null_webhook_splits_union_and_members() ->
    with_env(nil_fields, omit_or_null, fun() ->
        Spec = make_openapi(
            [response_endpoint(<<"/null-shape">>, ?MODULE, {type, null_shape, 0})],
            [null_webhook(<<"shapeSent">>, {type, null_shape, 0})]
        ),
        #{<<"components">> := #{<<"schemas">> := Schemas}} = Spec,
        ?assertEqual(
            [
                <<"NullCircle0">>,
                <<"NullCircle0Nullable">>,
                <<"NullShape0">>,
                <<"NullShape0Nullable">>,
                <<"NullSquare0">>,
                <<"NullSquare0Nullable">>
            ],
            lists:sort(maps:keys(Schemas))
        ),
        #{
            <<"NullShape0">> := PlainShape,
            <<"NullShape0Nullable">> := NullShape,
            <<"NullCircle0">> := PlainCircle,
            <<"NullCircle0Nullable">> := NullCircle
        } = Schemas,
        ?assertMatch(
            #{
                <<"oneOf">> := [
                    #{<<"$ref">> := <<"#/components/schemas/NullCircle0">>},
                    #{<<"$ref">> := <<"#/components/schemas/NullSquare0">>}
                ]
            },
            PlainShape
        ),
        ?assertMatch(
            #{
                <<"oneOf">> := [
                    #{<<"$ref">> := <<"#/components/schemas/NullCircle0Nullable">>},
                    #{<<"$ref">> := <<"#/components/schemas/NullSquare0Nullable">>}
                ]
            },
            NullShape
        ),
        ?assertEqual([<<"radius">>, <<"type">>], lists:sort(maps:get(<<"required">>, PlainCircle))),
        ?assertEqual(
            [<<"label">>, <<"radius">>, <<"type">>],
            lists:sort(maps:get(<<"required">>, NullCircle))
        ),
        assert_valid_openapi(Spec)
    end).

partial_mix_endpoint_circle_webhook_union() ->
    with_env(nil_fields, omit_or_null, fun() ->
        Spec = make_openapi(
            [response_endpoint(<<"/circle">>, ?MODULE, {type, null_circle, 0})],
            [null_webhook(<<"shapeSent">>, {type, null_shape, 0})]
        ),
        #{<<"components">> := #{<<"schemas">> := Schemas}} = Spec,
        ?assertEqual(
            [<<"NullCircle0">>, <<"NullCircle0Nullable">>, <<"NullShape0">>, <<"NullSquare0">>],
            lists:sort(maps:keys(Schemas))
        ),
        #{<<"NullShape0">> := ShapeSchema, <<"NullSquare0">> := SquareSchema} = Schemas,
        ?assertMatch(
            #{
                <<"oneOf">> := [
                    #{<<"$ref">> := <<"#/components/schemas/NullCircle0Nullable">>},
                    #{<<"$ref">> := <<"#/components/schemas/NullSquare0">>}
                ]
            },
            ShapeSchema
        ),
        ?assertEqual(
            [<<"note">>, <<"side">>, <<"type">>], lists:sort(maps:get(<<"required">>, SquareSchema))
        ),
        assert_valid_openapi(Spec)
    end).

partial_mix_endpoint_union_webhook_circle() ->
    with_env(nil_fields, omit_or_null, fun() ->
        Spec = make_openapi(
            [response_endpoint(<<"/null-shape">>, ?MODULE, {type, null_shape, 0})],
            [null_webhook(<<"circleSent">>, {type, null_circle, 0})]
        ),
        #{<<"components">> := #{<<"schemas">> := Schemas}} = Spec,
        ?assertEqual(
            [<<"NullCircle0">>, <<"NullCircle0Nullable">>, <<"NullShape0">>, <<"NullSquare0">>],
            lists:sort(maps:keys(Schemas))
        ),
        assert_valid_openapi(Spec)
    end).

mixed_containers_split_cleanly() ->
    with_env(nil_fields, omit_or_null, fun() ->
        Spec = make_openapi(
            [response_endpoint(<<"/a">>, ?MODULE, {type, null_container_a, 0})],
            [null_webhook(<<"bSent">>, {type, null_container_b, 0})]
        ),
        #{<<"components">> := #{<<"schemas">> := Schemas}} = Spec,
        ?assertMatch(
            #{
                <<"NullContainerA0">> := #{
                    <<"properties">> := #{
                        <<"a">> := #{<<"$ref">> := <<"#/components/schemas/NullShape0">>}
                    }
                },
                <<"NullContainerB0">> := #{
                    <<"properties">> := #{
                        <<"b">> := #{<<"$ref">> := <<"#/components/schemas/NullShape0Nullable">>}
                    }
                }
            },
            Schemas
        ),
        assert_valid_openapi(Spec)
    end).

identical_nullable_components_deduplicate() ->
    SrcA =
        "-module(disc_dup_null_a).\n"
        "-export_type([circle/0, square/0, shape/0]).\n"
        "-type circle() :: #{type := circle, r := number(), note := binary() | undefined}.\n"
        "-type square() :: #{type := square, s := number()}.\n"
        "-spectra(#{discriminator => #{property => <<\"type\">>, source => field}}).\n"
        "-type shape() :: circle() | square().\n",
    SrcB =
        "-module(disc_dup_null_b).\n"
        "-export_type([circle/0, square/0, shape/0]).\n"
        "-type circle() :: #{type := circle, r := number(), note := binary() | undefined}.\n"
        "-type square() :: #{type := square, s := number()}.\n"
        "-spectra(#{discriminator => #{property => <<\"type\">>, source => field}}).\n"
        "-type shape() :: circle() | square().\n",
    {ModA, PathA} = compile_and_load("disc_dup_null_a", SrcA),
    {ModB, PathB} = compile_and_load("disc_dup_null_b", SrcB),
    try
        with_env(nil_fields, omit_or_null, fun() ->
            WA = spectra_openapi:with_nil_fields(
                spectra_openapi:with_request_body(
                    spectra_openapi:webhook(<<"a">>, post), ModA, {type, shape, 0}
                ),
                null
            ),
            WB = spectra_openapi:with_nil_fields(
                spectra_openapi:with_request_body(
                    spectra_openapi:webhook(<<"b">>, post), ModB, {type, shape, 0}
                ),
                null
            ),
            Spec = make_openapi(
                [
                    response_endpoint(<<"/a">>, ModA, {type, shape, 0}),
                    response_endpoint(<<"/b">>, ModB, {type, shape, 0})
                ],
                [WA, WB]
            ),
            #{<<"components">> := #{<<"schemas">> := Schemas}} = Spec,
            ?assertEqual(
                [
                    <<"Circle0">>,
                    <<"Circle0Nullable">>,
                    <<"Shape0">>,
                    <<"Shape0Nullable">>,
                    <<"Square0">>,
                    <<"Square0Nullable">>
                ],
                lists:sort(maps:keys(Schemas))
            ),
            assert_valid_openapi(Spec)
        end)
    after
        unload_and_delete(ModB, PathB),
        unload_and_delete(ModA, PathA)
    end.

nullable_member_name_clash_raises() ->
    {ClashMod, ClashPath} = compile_and_load(
        "disc_null_clash",
        "-module(disc_null_clash).\n"
        "-export_type([null_circle0_nullable/0]).\n"
        "-record(null_circle0_nullable, {x :: integer()}).\n"
        "-type null_circle0_nullable() :: #{x := integer()}.\n"
    ),
    try
        with_env(nil_fields, omit_or_null, fun() ->
            assert_openapi_badarg(
                fun() ->
                    spectra_openapi:to_openapi(
                        #{title => <<"API">>, version => <<"1.0.0">>},
                        [
                            response_endpoint(<<"/null-shape">>, ?MODULE, {type, null_shape, 0}),
                            response_endpoint(
                                <<"/clash">>, ClashMod, {record, null_circle0_nullable}
                            )
                        ],
                        [null_webhook(<<"shapeSent">>, {type, null_shape, 0})],
                        [pre_encoded]
                    )
                end,
                [<<"NullCircle0Nullable">>]
            )
        end)
    after
        unload_and_delete(ClashMod, ClashPath)
    end.

%% ---------------------------------------------------------------------------
%% Step 2: source => record_name (Erlang records)
%% ---------------------------------------------------------------------------

record_name_discriminator_test() ->
    Spec = make_openapi([
        response_endpoint(<<"/rn-shape">>, ?MODULE, {type, rn_shape, 0}),
        response_endpoint(<<"/standalone-circle">>, ?MODULE, {record, rn_circle}),
        response_endpoint(<<"/rn-maybe">>, ?MODULE, {type, rn_maybe_shape, 0}),
        response_endpoint(<<"/rn-tree">>, ?MODULE, {type, rn_tree, 0})
    ]),
    #{<<"components">> := #{<<"schemas">> := Schemas}} = Spec,
    ?assertMatch(
        #{
            <<"RnShape0">> := #{
                <<"examples">> := [#{<<"type">> := <<"rn_circle">>, <<"radius">> := 5}],
                <<"oneOf">> := [
                    #{<<"$ref">> := <<"#/components/schemas/RnShape0RnCircle">>},
                    #{<<"$ref">> := <<"#/components/schemas/RnShape0RnSquare">>}
                ],
                <<"discriminator">> := #{
                    <<"propertyName">> := <<"type">>,
                    <<"mapping">> := #{
                        <<"rn_circle">> := <<"#/components/schemas/RnShape0RnCircle">>,
                        <<"rn_square">> := <<"#/components/schemas/RnShape0RnSquare">>
                    }
                }
            },
            <<"RnShape0RnCircle">> := #{
                <<"properties">> := #{
                    <<"type">> := #{<<"enum">> := [<<"rn_circle">>]},
                    <<"radius">> := #{<<"type">> := <<"number">>}
                },
                <<"examples">> := [#{<<"type">> := <<"rn_circle">>, <<"radius">> := 3}]
            },
            <<"RnShape0RnSquare">> := #{
                <<"properties">> := #{
                    <<"type">> := #{<<"enum">> := [<<"rn_square">>]},
                    <<"side">> := #{<<"type">> := <<"number">>}
                }
            },
            <<"RnCircle">> := #{<<"properties">> := _},
            <<"RnMaybeShape0">> := #{
                <<"anyOf">> := [
                    #{<<"oneOf">> := _, <<"discriminator">> := _},
                    #{<<"type">> := <<"null">>}
                ]
            },
            <<"RnTree0RnBranch">> := #{
                <<"properties">> := #{
                    <<"type">> := #{<<"enum">> := [<<"rn_branch">>]},
                    <<"children">> := #{
                        <<"type">> := <<"array">>,
                        <<"items">> := #{<<"$ref">> := <<"#/components/schemas/RnTree0">>}
                    }
                }
            }
        },
        Schemas
    ),
    %% Standalone RnCircle stays untagged
    #{<<"RnCircle">> := #{<<"properties">> := StandaloneProps}} = Schemas,
    ?assertNot(maps:is_key(<<"type">>, StandaloneProps)),
    assert_valid_openapi(Spec),

    %% Standalone JSON Schema injects type into oneOf branches, not standalone record
    JsonSchema = json_roundtrip(
        spectra:schema(json_schema, ?MODULE, {type, rn_shape, 0}, [pre_encoded])
    ),
    assert_no_ref_or_discriminator(JsonSchema),
    ?assertMatch(
        #{
            <<"oneOf">> := [
                #{
                    <<"properties">> := #{
                        <<"type">> := #{<<"enum">> := [<<"rn_circle">>]},
                        <<"radius">> := #{<<"type">> := <<"number">>}
                    }
                },
                #{
                    <<"properties">> := #{
                        <<"type">> := #{<<"enum">> := [<<"rn_square">>]},
                        <<"side">> := #{<<"type">> := <<"number">>}
                    }
                }
            ]
        },
        JsonSchema
    ),
    json_schema_validator_helper:validate_or_skip(JsonSchema),
    StandaloneSchema = json_roundtrip(
        spectra:schema(json_schema, ?MODULE, rn_circle, [pre_encoded])
    ),
    ?assertNot(maps:is_key(<<"type">>, maps:get(<<"properties">>, StandaloneSchema))),

    %% Encode / decode round-trip including recursive tree and only excluding type
    ?assertEqual(
        {ok, #{<<"type">> => <<"rn_circle">>, <<"radius">> => 4}},
        spectra:encode(json, ?MODULE, rn_shape, #rn_circle{radius = 4, color = undefined}, [
            pre_encoded
        ])
    ),
    ?assertEqual(
        {ok, #rn_circle{radius = 4, color = undefined}},
        spectra:decode(json, ?MODULE, rn_shape, <<"{\"type\":\"rn_circle\",\"radius\":4}">>)
    ),
    ?assertEqual(
        {ok, undefined},
        spectra:decode(json, ?MODULE, rn_maybe_shape, <<"null">>)
    ),
    ?assertEqual(
        {ok, <<"null">>},
        spectra:encode(json, ?MODULE, rn_maybe_shape, undefined)
    ),
    Tree = #rn_branch{
        children = [#rn_leaf{value = 1}, #rn_branch{children = [#rn_leaf{value = 2}]}]
    },
    {ok, TreeJson} = spectra:encode(json, ?MODULE, rn_tree, Tree),
    ?assertEqual({ok, Tree}, spectra:decode(json, ?MODULE, rn_tree, iolist_to_binary(TreeJson))),

    %% only excluding a field named 'type' prevents property collision
    ?assertEqual(
        {ok, #rn_only_drops_type{type = undefined, side = 7}},
        spectra:decode(
            json,
            ?MODULE,
            rn_only_safe_union,
            <<"{\"type\":\"rn_only_drops_type\",\"side\":7}">>
        )
    ),
    ?assertEqual(
        {ok, #{<<"type">> => <<"rn_only_drops_type">>, <<"side">> => 7}},
        spectra:encode(
            json,
            ?MODULE,
            rn_only_safe_union,
            #rn_only_drops_type{type = ignored, side = 7},
            [pre_encoded]
        )
    ).

record_name_unknown_fields_and_webhook_split_test() ->
    with_env(unknown_fields, reject, fun() ->
        Spec = make_openapi([response_endpoint(<<"/rn-shape">>, ?MODULE, {type, rn_shape, 0})]),
        #{<<"components">> := #{<<"schemas">> := #{<<"RnShape0RnSquare">> := Square}}} = Spec,
        ?assertEqual(false, maps:get(<<"additionalProperties">>, Square)),
        assert_valid_openapi(Spec)
    end),
    %% Injected tag is stripped before decoding the record, so reject accepts valid payload
    ?assertEqual(
        {ok, #rn_square{side = 5}},
        spectra:decode(
            json,
            ?MODULE,
            rn_shape,
            <<"{\"type\":\"rn_square\",\"side\":5}">>,
            [{unknown_fields, reject}]
        )
    ),
    ?assertMatch(
        {error, [#sp_error{type = unknown_field, location = [<<"extra">>]}]},
        spectra:decode(
            json,
            ?MODULE,
            rn_shape,
            <<"{\"type\":\"rn_square\",\"side\":5,\"extra\":1}">>,
            [{unknown_fields, reject}]
        )
    ),

    %% Standalone json schema with unknown_fields = reject
    Standalone = json_roundtrip(
        spectra:schema(json_schema, ?MODULE, shape, [pre_encoded, {unknown_fields, reject}])
    ),
    #{<<"oneOf">> := [C, S]} = Standalone,
    ?assertEqual(false, maps:get(<<"additionalProperties">>, C)),
    ?assertEqual(false, maps:get(<<"additionalProperties">>, S)),
    assert_no_ref_or_discriminator(Standalone),

    %% with_nil_fields webhook split on record_name union
    with_env(nil_fields, omit_or_null, fun() ->
        NullOnly = make_openapi([], [null_webhook(<<"rnSent">>, {type, rn_shape, 0})]),
        #{<<"components">> := #{<<"schemas">> := NullOnlySchemas}} = NullOnly,
        ?assertEqual(
            [<<"RnShape0">>, <<"RnShape0RnCircle">>, <<"RnShape0RnSquare">>],
            lists:sort(maps:keys(NullOnlySchemas))
        ),
        assert_valid_openapi(NullOnly),

        Mixed = make_openapi(
            [
                response_endpoint(<<"/rn-shape">>, ?MODULE, {type, rn_shape, 0}),
                response_endpoint(<<"/circle">>, ?MODULE, {record, rn_circle})
            ],
            [null_webhook(<<"rnSent">>, {type, rn_shape, 0})]
        ),
        #{<<"components">> := #{<<"schemas">> := MixedSchemas}} = Mixed,
        ?assertEqual(
            [
                <<"RnCircle">>,
                <<"RnShape0">>,
                <<"RnShape0Nullable">>,
                <<"RnShape0RnCircle">>,
                <<"RnShape0RnCircleNullable">>,
                <<"RnShape0RnSquare">>,
                <<"RnShape0RnSquareNullable">>
            ],
            lists:sort(maps:keys(MixedSchemas))
        ),
        assert_valid_openapi(Mixed)
    end).

%% ---------------------------------------------------------------------------
%% Step 2: source => struct_name (Elixir structs, snake_case tags)
%% ---------------------------------------------------------------------------

struct_name_discriminator_test() ->
    Mods = [
        compile_and_load(
            "disc_sn_circle_shape",
            "-module('Elixir.DiscSn.CircleShape').\n"
            "-export(['__struct__'/0]).\n"
            "-export_type([t/0]).\n"
            "'__struct__'() -> #{'__struct__' => 'Elixir.DiscSn.CircleShape', radius => 0}.\n"
            "-type t() :: #{'__struct__' := 'Elixir.DiscSn.CircleShape', radius := number()}.\n"
        ),
        compile_and_load(
            "disc_sn_http_request",
            "-module('Elixir.DiscSn.HTTPRequest').\n"
            "-export(['__struct__'/0]).\n"
            "-export_type([t/0]).\n"
            "'__struct__'() -> #{'__struct__' => 'Elixir.DiscSn.HTTPRequest', path => <<>>}.\n"
            "-type t() :: #{'__struct__' := 'Elixir.DiscSn.HTTPRequest', path := binary()}.\n"
        ),
        compile_and_load(
            "disc_sn_user_id",
            "-module('Elixir.DiscSn.UserID').\n"
            "-export(['__struct__'/0]).\n"
            "-export_type([t/0]).\n"
            "'__struct__'() -> #{'__struct__' => 'Elixir.DiscSn.UserID', id => 0}.\n"
            "-type t() :: #{'__struct__' := 'Elixir.DiscSn.UserID', id := integer()}.\n"
        ),
        compile_and_load(
            "disc_sn_v2_circle",
            "-module('Elixir.DiscSn.V2Circle').\n"
            "-export(['__struct__'/0]).\n"
            "-export_type([t/0]).\n"
            "'__struct__'() -> #{'__struct__' => 'Elixir.DiscSn.V2Circle', d => 0}.\n"
            "-type t() :: #{'__struct__' := 'Elixir.DiscSn.V2Circle', d := number()}.\n"
        ),
        compile_and_load(
            "disc_sn_union",
            "-module('Elixir.DiscSn.Item').\n"
            "-export_type([t/0]).\n"
            "-spectra(#{discriminator => #{property => <<\"kind\">>, source => struct_name}}).\n"
            "-type t() :: 'Elixir.DiscSn.CircleShape':t() | 'Elixir.DiscSn.HTTPRequest':t() | 'Elixir.DiscSn.UserID':t() | 'Elixir.DiscSn.V2Circle':t().\n"
        )
    ],
    [{CMod, _}, {HMod, _}, {UMod, _}, {VMod, _}, {UnionMod, _}] = Mods,
    try
        Spec = make_openapi([response_endpoint(<<"/sn-item">>, UnionMod, {type, t, 0})]),
        #{<<"components">> := #{<<"schemas">> := Schemas}} = Spec,
        ?assertMatch(
            #{
                <<"Item">> := #{
                    <<"discriminator">> := #{
                        <<"propertyName">> := <<"kind">>,
                        <<"mapping">> := #{
                            <<"circle_shape">> := <<"#/components/schemas/ItemCircleShape">>,
                            <<"http_request">> := <<"#/components/schemas/ItemHTTPRequest">>,
                            <<"user_id">> := <<"#/components/schemas/ItemUserID">>,
                            <<"v2_circle">> := <<"#/components/schemas/ItemV2Circle">>
                        }
                    }
                }
            },
            Schemas
        ),
        assert_valid_openapi(Spec),
        lists:foreach(
            fun({_Mod, Term, JsonBin}) ->
                ?assertEqual(
                    {ok, Term},
                    spectra:decode(json, UnionMod, t, JsonBin, [{unknown_fields, reject}])
                ),
                ?assertEqual(
                    {ok, json:decode(JsonBin)},
                    spectra:encode(json, UnionMod, t, Term, [pre_encoded])
                )
            end,
            [
                {CMod, #{'__struct__' => CMod, radius => 3},
                    <<"{\"kind\":\"circle_shape\",\"radius\":3}">>},
                {HMod, #{'__struct__' => HMod, path => <<"/a">>},
                    <<"{\"kind\":\"http_request\",\"path\":\"/a\"}">>},
                {UMod, #{'__struct__' => UMod, id => 7}, <<"{\"kind\":\"user_id\",\"id\":7}">>},
                {VMod, #{'__struct__' => VMod, d => 9}, <<"{\"kind\":\"v2_circle\",\"d\":9}">>}
            ]
        )
    after
        lists:foreach(fun({M, P}) -> unload_and_delete(M, P) end, lists:reverse(Mods))
    end.

%% ---------------------------------------------------------------------------
%% Step 2: exhaustive router map source => #{<<"tag">> => Target}
%% ---------------------------------------------------------------------------

router_map_discriminator_test() ->
    %% Records + target forms
    Spec = make_openapi([
        response_endpoint(<<"/router">>, ?MODULE, {type, rn_router_shape, 0}),
        response_endpoint(<<"/router-forms">>, ?MODULE, {type, rn_router_target_forms, 0})
    ]),
    #{<<"components">> := #{<<"schemas">> := Schemas}} = Spec,
    ?assertMatch(
        #{
            <<"RnRouterShape0">> := #{
                <<"discriminator">> := #{
                    <<"propertyName">> := <<"kind">>,
                    <<"mapping">> := #{
                        <<"c">> := <<"#/components/schemas/RnRouterShape0RnCircle">>,
                        <<"s">> := <<"#/components/schemas/RnRouterShape0RnSquare">>
                    }
                }
            },
            <<"RnRouterTargetForms0">> := #{
                <<"discriminator">> := #{
                    <<"propertyName">> := <<"kind">>,
                    <<"mapping">> := #{
                        <<"local_alias">> :=
                            <<"#/components/schemas/RnRouterTargetForms0RnCircleAlias0">>,
                        <<"local_rec">> := <<"#/components/schemas/RnRouterTargetForms0RnSquare">>,
                        <<"remote_rec">> := <<"#/components/schemas/RnRouterTargetForms0ExtRec0">>
                    }
                }
            }
        },
        Schemas
    ),
    assert_valid_openapi(Spec),
    ?assertEqual(
        {ok, #{<<"kind">> => <<"c">>, <<"radius">> => 2}},
        spectra:encode(json, ?MODULE, rn_router_shape, #rn_circle{radius = 2, color = undefined}, [
            pre_encoded
        ])
    ),
    ?assertEqual(
        {ok, #rn_square{side = 8}},
        spectra:decode(
            json,
            ?MODULE,
            rn_router_shape,
            <<"{\"kind\":\"s\",\"side\":8}">>,
            [{unknown_fields, reject}]
        )
    ),
    ?assertEqual(
        {ok, {ext_rec, 42}},
        spectra:decode(
            json,
            ?MODULE,
            rn_router_target_forms,
            <<"{\"kind\":\"remote_rec\",\"val\":42}">>
        )
    ),

    %% Elixir struct disambiguation (V1.Circle vs V2.Circle) + mixed Erlang record
    Mods = [
        compile_and_load(
            "disc_v1_circle",
            "-module('Elixir.DiscV1.Circle').\n"
            "-export(['__struct__'/0]).\n"
            "-export_type([t/0]).\n"
            "'__struct__'() -> #{'__struct__' => 'Elixir.DiscV1.Circle', r => 0}.\n"
            "-type t() :: #{'__struct__' := 'Elixir.DiscV1.Circle', r := number()}.\n"
        ),
        compile_and_load(
            "disc_v2_circle",
            "-module('Elixir.DiscV2.Circle').\n"
            "-export(['__struct__'/0]).\n"
            "-export_type([t/0]).\n"
            "'__struct__'() -> #{'__struct__' => 'Elixir.DiscV2.Circle', radius => 0}.\n"
            "-type t() :: #{'__struct__' := 'Elixir.DiscV2.Circle', radius := number()}.\n"
        ),
        compile_and_load(
            "disc_router_mix",
            "-module(disc_router_mix).\n"
            "-export_type([item/0]).\n"
            "-record(box, {w :: number()}).\n"
            "-spectra(#{discriminator => #{property => <<\"kind\">>, source => #{<<\"v1_circle\">> => 'Elixir.DiscV1.Circle', <<\"v2_circle\">> => {'Elixir.DiscV2.Circle', {type, t, 0}}, <<\"box\">> => box}}}).\n"
            "-type item() :: 'Elixir.DiscV1.Circle':t() | 'Elixir.DiscV2.Circle':t() | #box{}.\n"
        )
    ],
    [{V1Mod, _}, {V2Mod, _}, {MixMod, _}] = Mods,
    try
        ?assertEqual(
            {ok, #{'__struct__' => V1Mod, r => 1}},
            spectra:decode(json, MixMod, item, <<"{\"kind\":\"v1_circle\",\"r\":1}">>)
        ),
        ?assertEqual(
            {ok, #{'__struct__' => V2Mod, radius => 2}},
            spectra:decode(json, MixMod, item, <<"{\"kind\":\"v2_circle\",\"radius\":2}">>)
        ),
        ?assertEqual(
            {ok, {box, 3}},
            spectra:decode(json, MixMod, item, <<"{\"kind\":\"box\",\"w\":3}">>)
        ),
        ?assertEqual(
            {ok, #{<<"kind">> => <<"v1_circle">>, <<"r">> => 1}},
            spectra:encode(json, MixMod, item, #{'__struct__' => V1Mod, r => 1}, [pre_encoded])
        ),
        ?assertEqual(
            {ok, #{<<"kind">> => <<"box">>, <<"w">> => 3}},
            spectra:encode(json, MixMod, item, {box, 3}, [pre_encoded])
        ),
        MixSpec = make_openapi([response_endpoint(<<"/mix">>, MixMod, {type, item, 0})]),
        ?assertMatch(
            #{
                <<"components">> := #{
                    <<"schemas">> := #{
                        <<"Item0">> := #{
                            <<"discriminator">> := #{
                                <<"mapping">> := #{
                                    <<"v1_circle">> :=
                                        <<"#/components/schemas/Item0CircleV1Circle">>,
                                    <<"v2_circle">> :=
                                        <<"#/components/schemas/Item0CircleV2Circle">>,
                                    <<"box">> := <<"#/components/schemas/Item0Box">>
                                }
                            }
                        },
                        <<"Item0CircleV1Circle">> := #{<<"properties">> := #{<<"r">> := _}},
                        <<"Item0CircleV2Circle">> := #{<<"properties">> := #{<<"radius">> := _}}
                    }
                }
            },
            MixSpec
        ),
        assert_valid_openapi(MixSpec)
    after
        lists:foreach(fun({M, P}) -> unload_and_delete(M, P) end, lists:reverse(Mods))
    end.

%% ---------------------------------------------------------------------------
%% Injected modes: empty records, containers, parameters and schema agreement
%% ---------------------------------------------------------------------------

empty_record_members_roundtrip_test() ->
    lists:foreach(
        fun({Type, Record, Tag}) ->
            Json = #{<<"kind">> => Tag},
            ?assertEqual(
                {ok, Json}, spectra:encode(json, ?MODULE, Type, Record, [pre_encoded])
            ),
            ?assertEqual(
                {ok, Record}, spectra:decode(json, ?MODULE, Type, Json, [pre_decoded])
            )
        end,
        [
            {empty_rec_union, #ping{}, <<"ping">>},
            {empty_rec_union, #pong{}, <<"pong">>},
            {empty_rec_router, #ping{}, <<"i">>},
            {empty_rec_router, #pong{}, <<"o">>}
        ]
    ).

injected_unions_in_containers_params_and_headers_test() ->
    ParamEp = spectra_openapi:add_response(
        spectra_openapi:with_parameter(
            spectra_openapi:endpoint(get, <<"/rn-param">>),
            ?MODULE,
            #{name => <<"s">>, in => query, required => false, schema => {type, rn_shape, 0}}
        ),
        spectra_openapi:response_with_header(
            spectra_openapi:response(200, <<"OK">>),
            <<"X-Shape">>,
            ?MODULE,
            #{required => false, schema => {type, rn_router_shape, 0}}
        )
    ),
    ParamSpec = make_openapi([ParamEp]),
    #{<<"components">> := #{<<"schemas">> := #{<<"RnShape0">> := ParamSchema}}} = ParamSpec,
    assert_no_ref_or_discriminator(ParamSchema),
    assert_valid_openapi(ParamSpec),

    Spec = make_openapi([response_endpoint(<<"/c">>, ?MODULE, {type, rn_container, 0})]),
    #{<<"components">> := #{<<"schemas">> := #{<<"RnContainer0">> := Container}}} = Spec,
    ShapeRef = #{<<"$ref">> => <<"#/components/schemas/RnShape0">>},
    ?assertMatch(
        #{
            <<"properties">> := #{
                <<"items">> := #{<<"items">> := ShapeRef},
                <<"mixed">> := #{<<"anyOf">> := [ShapeRef, #{<<"type">> := <<"integer">>}]},
                <<"router">> := #{<<"$ref">> := <<"#/components/schemas/RnRouterShape0">>},
                <<"maybe">> := #{<<"$ref">> := <<"#/components/schemas/RnMaybeShape0">>}
            }
        },
        Container
    ),
    assert_valid_openapi(Spec),

    Value = #{
        items => [#rn_square{side = 1}, #rn_circle{radius = 2}],
        mixed => 3,
        router => #rn_square{side = 4},
        'maybe' => undefined
    },
    {ok, Json} = spectra:encode(json, ?MODULE, rn_container, Value),
    ?assertEqual({ok, Value}, spectra:decode(json, ?MODULE, rn_container, iolist_to_binary(Json))),
    assert_matches_schema(rn_container, json:decode(iolist_to_binary(Json)), []),
    assert_matches_schema(
        rn_shape, #{<<"type">> => <<"rn_square">>, <<"side">> => 1}, [{unknown_fields, reject}]
    ).

assert_matches_schema(Type, Json, Options) ->
    Schema = json_roundtrip(
        spectra:schema(json_schema, ?MODULE, {type, Type, 0}, [pre_encoded | Options])
    ),
    JesseSchema = without_examples(Schema#{
        <<"$schema">> := <<"http://json-schema.org/draft-06/schema#">>
    }),
    ?assertEqual({ok, Json}, jesse:validate_with_schema(JesseSchema, Json)).

%% jesse rejects non-array values under a draft-06 schema that has examples
without_examples(Term) when is_map(Term) ->
    maps:map(fun(_K, V) -> without_examples(V) end, maps:remove(<<"examples">>, Term));
without_examples(Term) when is_list(Term) ->
    lists:map(fun without_examples/1, Term);
without_examples(Term) ->
    Term.

injected_tag_does_not_overwrite_typed_key_test() ->
    Mods = [
        compile_and_load(
            "disc_typed_atom_key",
            "-module('Elixir.DiscTyped.AtomKey').\n"
            "-export_type([t/0]).\n"
            "-type t() :: #{'__struct__' := 'Elixir.DiscTyped.AtomKey', atom() => integer()}.\n"
        ),
        compile_and_load(
            "disc_typed_bin_key",
            "-module('Elixir.DiscTyped.BinKey').\n"
            "-export_type([t/0]).\n"
            "-type t() :: #{'__struct__' := 'Elixir.DiscTyped.BinKey', binary() => integer()}.\n"
        ),
        compile_and_load(
            "disc_typed_union",
            "-module(disc_typed_union).\n"
            "-export_type([u/0]).\n"
            "-spectra(#{discriminator => #{property => <<\"kind\">>, source => struct_name}}).\n"
            "-type u() :: 'Elixir.DiscTyped.AtomKey':t() | 'Elixir.DiscTyped.BinKey':t().\n"
        )
    ],
    Encode = fun(Struct, Key) ->
        spectra:encode(json, disc_typed_union, u, #{'__struct__' => Struct, Key => 3})
    end,
    try
        ?assertMatch({ok, _}, Encode('Elixir.DiscTyped.AtomKey', other)),
        ?assertMatch({ok, _}, Encode('Elixir.DiscTyped.BinKey', <<"other">>)),
        ?assertMatch(
            {error, [#sp_error{type = type_mismatch, location = [kind], ctx = #{value := 3}}]},
            Encode('Elixir.DiscTyped.AtomKey', kind)
        ),
        ?assertMatch(
            {error, [#sp_error{type = type_mismatch, location = [<<"kind">>], ctx = #{value := 3}}]},
            Encode('Elixir.DiscTyped.BinKey', <<"kind">>)
        )
    after
        lists:foreach(fun({M, P}) -> unload_and_delete(M, P) end, Mods)
    end.

nullable_codec_schema_with_one_of_still_gets_null_branch_test() ->
    {CodecMod, Path} = compile_and_load(
        "disc_one_of_codec",
        "-module(disc_one_of_codec).\n"
        "-export([encode/6, decode/6, schema/5]).\n"
        "-export_type([oc/0, holder/0]).\n"
        "-type oc() :: binary().\n"
        "-type holder() :: #{f := oc() | undefined}.\n"
        "encode(_F, _TI, _Ref, _T, _D, _C) -> continue.\n"
        "decode(_F, _TI, _Ref, _T, _D, _C) -> continue.\n"
        "schema(_F, _TI, {type, oc, 0}, _T, _C) -> #{oneOf => [#{type => <<\"null\">>}, #{type => [<<\"string\">>, <<\"null\">>]}]}; schema(_F, _TI, _Ref, _T, _C) -> continue.\n"
    ),
    try
        with_env(codecs, #{{CodecMod, {type, oc, 0}} => CodecMod}, fun() ->
            ?assertMatch(
                #{properties := #{<<"f">> := #{anyOf := [#{oneOf := _}, #{type := <<"null">>}]}}},
                spectra:schema(json_schema, CodecMod, holder, [pre_encoded])
            )
        end)
    after
        unload_and_delete(CodecMod, Path)
    end.

tagged_component_name_clash_raises_test() ->
    {ClashMod, Path} = compile_and_load(
        "disc_tagged_clash",
        "-module(disc_tagged_clash).\n"
        "-record(rn_shape0_rn_circle, {x :: integer()}).\n"
    ),
    try
        assert_openapi_badarg(
            fun() ->
                make_openapi([
                    response_endpoint(<<"/shape">>, ?MODULE, {type, rn_shape, 0}),
                    response_endpoint(<<"/clash">>, ClashMod, {record, rn_shape0_rn_circle})
                ])
            end,
            [<<"RnShape0RnCircle">>]
        )
    after
        unload_and_delete(ClashMod, Path)
    end.

injected_tag_is_allowed_by_property_names_test() ->
    Mods = [
        compile_and_load(
            "disc_pn_open",
            "-module('Elixir.DiscPn.Open').\n"
            "-export(['__struct__'/0]).\n"
            "-export_type([t/0]).\n"
            "'__struct__'() -> #{'__struct__' => 'Elixir.DiscPn.Open', a => 0}.\n"
            "-type t() :: #{'__struct__' := 'Elixir.DiscPn.Open', a := integer(), op | clo => integer()}.\n"
        ),
        compile_and_load(
            "disc_pn_union",
            "-module(disc_pn_union).\n"
            "-export_type([u/0]).\n"
            "-spectra(#{discriminator => #{property => <<\"kind\">>, source => struct_name}}).\n"
            "-type u() :: 'Elixir.DiscPn.Open':t() | undefined | 'Elixir.DiscPn.Open2':t().\n"
        ),
        compile_and_load(
            "disc_pn_open2",
            "-module('Elixir.DiscPn.Open2').\n"
            "-export_type([t/0]).\n"
            "-type t() :: #{'__struct__' := 'Elixir.DiscPn.Open2', b := integer()}.\n"
        )
    ],
    try
        Schema = json_roundtrip(
            spectra:schema(json_schema, disc_pn_union, {type, u, 0}, [
                pre_encoded, {unknown_fields, reject}
            ])
        ),
        ?assertMatch(
            #{
                <<"anyOf">> := [
                    #{
                        <<"oneOf">> := [
                            #{
                                <<"propertyNames">> := #{
                                    <<"anyOf">> := [#{<<"enum">> := [<<"kind">>]} | _]
                                }
                            },
                            _
                        ]
                    }
                    | _
                ]
            },
            Schema
        )
    after
        lists:foreach(fun({M, P}) -> unload_and_delete(M, P) end, Mods)
    end.

%% ---------------------------------------------------------------------------
%% unknown_fields = reject and spectra_transform (field, record_name, router)
%% ---------------------------------------------------------------------------

unknown_fields_and_parse_transform_test() ->
    with_env(unknown_fields, reject, fun() ->
        Spec = make_openapi([response_endpoint(<<"/shape">>, ?MODULE, {type, shape, 0})]),
        #{<<"components">> := #{<<"schemas">> := Schemas}} = Spec,
        #{<<"Shape0">> := ShapeSchema, <<"Circle0">> := CircleSchema} = Schemas,
        ?assertNot(maps:is_key(<<"additionalProperties">>, ShapeSchema)),
        ?assertEqual(false, maps:get(<<"additionalProperties">>, CircleSchema)),
        assert_valid_openapi(Spec)
    end),
    ?assertMatch(
        {error, [#sp_error{type = unknown_field, location = [<<"extra">>]}]},
        spectra:decode(
            json,
            ?MODULE,
            shape,
            <<"{\"type\":\"circle\",\"radius\":3,\"extra\":1}">>,
            [{unknown_fields, reject}]
        )
    ),

    SpecTx = make_openapi([
        response_endpoint(<<"/tx-field">>, discriminator_transform_types, {type, shape, 0}),
        response_endpoint(<<"/tx-rn">>, discriminator_transform_types, {type, rn_shape, 0}),
        response_endpoint(<<"/tx-router">>, discriminator_transform_types, {type, router_shape, 0})
    ]),
    assert_valid_openapi(SpecTx),
    ?assertEqual(
        {ok, #{type => square, side => 2}},
        spectra:decode(
            json, discriminator_transform_types, shape, <<"{\"type\":\"square\",\"side\":2}">>
        )
    ),
    ?assertEqual(
        {ok, {tx_a, 5}},
        spectra:decode(
            json, discriminator_transform_types, rn_shape, <<"{\"kind\":\"tx_a\",\"v\":5}">>
        )
    ),
    ?assertEqual(
        {ok, #{<<"kind">> => <<"alpha">>, <<"v">> => 5}},
        spectra:encode(json, discriminator_transform_types, router_shape, {tx_a, 5}, [pre_encoded])
    ).

%% ---------------------------------------------------------------------------
%% JSON dispatch, error precision, alias transforms, and pre_decoded atoms
%% ---------------------------------------------------------------------------

json_dispatch_errors_test() ->
    %% Wrong field on selected member returns single-member error, NOT no_match
    ?assertMatch(
        {error, [#sp_error{type = type_mismatch, location = [radius], ctx = #{value := <<"bad">>}}]},
        spectra:decode(json, ?MODULE, shape, <<"{\"type\":\"circle\",\"radius\":\"bad\"}">>)
    ),
    %% Unknown tag & non-string tag
    ?assertMatch(
        {error, [
            #sp_error{
                type = type_mismatch,
                location = [<<"type">>],
                ctx = #{value := <<"triangle">>, allowed_values := [<<"circle">>, <<"square">>]}
            }
        ]},
        spectra:decode(json, ?MODULE, shape, <<"{\"type\":\"triangle\"}">>)
    ),
    ?assertMatch(
        {error, [
            #sp_error{
                type = type_mismatch,
                location = [<<"type">>],
                ctx = #{value := 123, allowed_values := [<<"circle">>, <<"square">>]}
            }
        ]},
        spectra:decode(json, ?MODULE, shape, <<"{\"type\":123}">>)
    ),
    %% pre_decoded atom tag is rejected (binary string required)
    ?assertMatch(
        {error, [
            #sp_error{
                type = type_mismatch,
                location = [<<"type">>],
                ctx = #{value := circle, allowed_values := [<<"circle">>, <<"square">>]}
            }
        ]},
        spectra:decode(json, ?MODULE, shape, #{<<"type">> => circle, <<"radius">> => 1}, [
            pre_decoded
        ])
    ),
    %% Missing tag & non-object JSON
    ?assertMatch(
        {error, [#sp_error{type = missing_data, location = [<<"type">>]}]},
        spectra:decode(json, ?MODULE, shape, <<"{\"radius\":5}">>)
    ),
    lists:foreach(
        fun(Bad) ->
            ?assertMatch(
                {error, [#sp_error{type = type_mismatch, location = []}]},
                spectra:decode(json, ?MODULE, shape, Bad)
            )
        end,
        [<<"42">>, <<"\"hi\"">>, <<"null">>, <<"[]">>]
    ),
    %% Nested error path unwinding
    ?assertMatch(
        {error, [#sp_error{type = type_mismatch, location = [shapes, 2, radius]}]},
        spectra:decode(
            json,
            ?MODULE,
            shape_list_container,
            <<"{\"shapes\":[{\"type\":\"square\",\"side\":1},{\"type\":\"circle\",\"radius\":\"oops\"}]}">>
        )
    ),
    ?assertMatch(
        {error, [#sp_error{type = type_mismatch, location = [shapes, 2, <<"type">>]}]},
        spectra:decode(
            json,
            ?MODULE,
            shape_list_container,
            <<"{\"shapes\":[{\"type\":\"square\",\"side\":1},{\"type\":\"hexagon\"}]}">>
        )
    ),
    %% Encode errors (per-field allowed_values on mixed map/record)
    ?assertMatch(
        {error, [
            #sp_error{
                type = type_mismatch,
                location = [type],
                ctx = #{value := square, allowed_values := [<<"circle">>]}
            }
        ]},
        spectra:encode(json, ?MODULE, mixed_shape, #{type => square, side => 1}, [pre_encoded])
    ),
    ?assertMatch(
        {error, [
            #sp_error{
                type = type_mismatch,
                location = [type],
                ctx = #{value := circle, allowed_values := [<<"square">>]}
            }
        ]},
        spectra:encode(json, ?MODULE, mixed_shape, #rec_square{type = circle, side = 1}, [
            pre_encoded
        ])
    ),
    %% Multi-aliased map encode errors
    ?assertMatch(
        {error, [#sp_error{type = missing_data, location = [<<"type">>]}]},
        spectra:encode(json, ?MODULE, aliased_field_shape, #{radius => 3}, [pre_encoded])
    ),
    ?assertMatch(
        {error, [
            #sp_error{
                type = type_mismatch,
                location = [kind],
                ctx = #{value := triangle, allowed_values := [<<"circle">>]}
            }
        ]},
        spectra:encode(json, ?MODULE, aliased_field_shape, #{kind => triangle, radius => 3}, [
            pre_encoded
        ])
    ),
    ?assertMatch(
        {error, [
            #sp_error{
                type = type_mismatch,
                location = [],
                ctx = #{allowed_values := [<<"circle">>, <<"square">>]}
            }
        ]},
        spectra:encode(
            json, ?MODULE, aliased_field_shape, #{kind => bad1, tag => bad2}, [pre_encoded]
        )
    ),
    %% Injected mode encode errors
    ?assertMatch(
        {error, [#sp_error{type = type_mismatch, location = [radius]}]},
        spectra:encode(json, ?MODULE, rn_shape, #rn_circle{radius = <<"bad">>, color = undefined}, [
            pre_encoded
        ])
    ),
    ?assertMatch(
        {error, [#sp_error{type = type_mismatch, location = []}]},
        spectra:encode(json, ?MODULE, rn_shape, {unknown_rec, 1}, [pre_encoded])
    ),
    ?assertMatch(
        {error, [#sp_error{type = type_mismatch, location = []}]},
        spectra:encode(json, ?MODULE, rn_shape, {rn_circle, 1}, [pre_encoded])
    ),
    ?assertMatch(
        {error, [#sp_error{type = type_mismatch, location = []}]},
        spectra:encode(json, ?MODULE, rn_shape, #{radius => 1}, [pre_encoded])
    ),
    %% Alias transforms on a discriminated union at runtime
    assert_invalid_discriminator(
        missing_property,
        fun() -> spectra:decode(json, ?MODULE, shape_only_drops_tag, <<"{\"radius\":1}">>) end
    ),
    assert_invalid_discriminator(
        missing_property,
        fun() -> spectra:decode(json, ?MODULE, shape_renamed_tag, <<"{\"kind\":\"circle\"}">>) end
    ).

%% ---------------------------------------------------------------------------
%% Cache modes, persistent cache invalidation, nested calls, and cleanup
%% ---------------------------------------------------------------------------

cache_modes_and_persistent_invalidation_test() ->
    Items = [
        case I rem 2 of
            0 -> #{<<"type">> => <<"circle">>, <<"radius">> => I};
            1 -> #{<<"type">> => <<"square">>, <<"side">> => I}
        end
     || I <- lists:seq(1, 50)
    ],
    Payload = #{<<"shapes">> => Items},
    lists:foreach(
        fun(Mode) ->
            with_env(module_types_cache, Mode, fun() ->
                spectra_module_types:clear_local(),
                {ok, #{shapes := Decoded}} = spectra:decode(
                    json, ?MODULE, shape_list_container, Payload, [pre_decoded]
                ),
                ?assertEqual(50, length(Decoded)),
                {ok, _} = spectra:encode(
                    json, ?MODULE, shape_list_container, #{shapes => Decoded}, [pre_encoded]
                ),
                ?assertEqual(undefined, erlang:get({spectra_module_types, local_cache})),
                ?assertEqual(undefined, erlang:get({spectra_module_types, local_cache_active})),
                ?assertEqual(undefined, erlang:get({spectra_discriminator, local_cache})),
                ?assertEqual(undefined, erlang:get({spectra_discriminator, cache_active}))
            end)
        end,
        [local, persistent, none]
    ),

    %% Persistent cache stores entry and clears when remote dependency is cleared
    with_env(module_types_cache, persistent, fun() ->
        spectra_module_types:clear(?MODULE),
        spectra_module_types:clear(discriminator_remote_types),
        {ok, _} = spectra:decode(
            json, ?MODULE, remote_shape, <<"{\"type\":\"circle\",\"radius\":1}">>
        ),
        ?assertMatch([_], persistent_discriminators()),
        ok = spectra_module_types:clear(discriminator_remote_types),
        ?assertEqual([], persistent_discriminators()),
        spectra_module_types:clear(?MODULE)
    end),

    %% A union and an alias that changes it have separate persistent entries
    with_env(module_types_cache, persistent, fun() ->
        Value = #{a => #rn_square{side = 1}, b => #rn_square{side = 2}},
        Expected =
            {ok, #{
                <<"a">> => #{<<"type">> => <<"rn_square">>, <<"side">> => 1},
                <<"b">> => #{<<"type">> => <<"rn_square">>, <<"s">> => 2}
            }},
        Encode = fun() -> spectra:encode(json, ?MODULE, both_rn_shapes, Value, [pre_encoded]) end,
        ?assertEqual(Expected, Encode()),
        Entries = persistent_discriminators(),
        ?assertMatch([_, _], Entries),
        ?assertEqual(Expected, Encode()),
        ?assertEqual(Entries, persistent_discriminators()),
        spectra_module_types:clear(?MODULE)
    end),

    %% Exceptions leave no stale process dict keys
    with_env(module_types_cache, local, fun() ->
        spectra_module_types:clear_local(),
        ?assertError(
            badarg,
            spectra:decode(json, ?MODULE, duplicate_tag_union, <<"{}">>)
        ),
        ?assertEqual(undefined, erlang:get({spectra_module_types, local_cache})),
        ?assertEqual(undefined, erlang:get({spectra_module_types, local_cache_active})),
        ?assertEqual(undefined, erlang:get({spectra_discriminator, local_cache})),
        ?assertEqual(undefined, erlang:get({spectra_discriminator, cache_active}))
    end).

persistent_discriminators() ->
    lists:sort([Entry || {{{spectra_discriminator, pers}, _}, _} = Entry <- persistent_term:get()]).

persistent_codec_invalidation_test() ->
    CodecSource = fun(SchemaResult) ->
        "-module(disc_swap_codec).\n"
        "-export([encode/6, decode/6, schema/5]).\n"
        "encode(_F, _TI, _Ref, _T, _D, _C) -> continue.\n"
        "decode(_F, _TI, _Ref, _T, _D, _C) -> continue.\n"
        "schema(_F, _TI, _Ref, _T, _C) -> " ++ SchemaResult ++ ".\n"
    end,
    Decode = fun() ->
        spectra:decode(json, ?MODULE, shape, <<"{\"type\":\"circle\",\"radius\":1}">>)
    end,
    {CodecMod, ContinuePath} = compile_and_load("disc_swap_codec", CodecSource("continue")),
    try
        with_env(codecs, #{{?MODULE, {type, circle, 0}} => CodecMod}, fun() ->
            with_env(module_types_cache, persistent, fun() ->
                ?assertMatch({ok, _}, Decode()),
                {CodecMod, ActivePath} = compile_and_load("disc_swap_codec2", CodecSource("#{}")),
                try
                    ok = spectra_module_types:clear(CodecMod),
                    assert_invalid_discriminator(member_uses_codec, Decode)
                after
                    file:delete(ActivePath)
                end
            end)
        end)
    after
        spectra_module_types:clear(?MODULE),
        unload_and_delete(CodecMod, ContinuePath)
    end.

codec_with_continue_schema_but_non_object_encode_test() ->
    {CodecMod, Path} = compile_and_load(
        "disc_bad_codec",
        "-module(disc_bad_codec).\n"
        "-export([encode/6, decode/6, schema/5]).\n"
        "encode(_F, _TI, _Ref, _T, _D, _C) -> {ok, <<\"str\">>}.\n"
        "decode(_F, _TI, _Ref, _T, _D, _C) -> continue.\n"
        "schema(_F, _TI, _Ref, _T, _C) -> continue.\n"
    ),
    try
        with_env(codecs, #{{?MODULE, {record, rn_square}} => CodecMod}, fun() ->
            assert_invalid_discriminator(
                member_encoded_to_non_object,
                fun() -> spectra:encode(json, ?MODULE, rn_shape, #rn_square{side = 1}) end
            )
        end)
    after
        unload_and_delete(CodecMod, Path)
    end.

%% ---------------------------------------------------------------------------
%% Codec interactions (including Rev1 Major #2 & Rev2 Majors #1, #2)
%% ---------------------------------------------------------------------------

codec_continue_and_missing_schema_test() ->
    {ContMod, ContPath} = compile_and_load(
        "disc_cont_codec",
        "-module(disc_cont_codec).\n"
        "-behaviour(spectra_codec).\n"
        "-export([encode/6, decode/6, schema/5]).\n"
        "-export_type([undef_alias/0, maybe_int/0, circle/0, square/0, shape/0]).\n"
        "-type undef_alias() :: undefined.\n"
        "-type maybe_int() :: undef_alias() | integer().\n"
        "-type circle() :: #{type := circle, radius := number()}.\n"
        "-type square() :: #{type := square, side := number()}.\n"
        "-spectra(#{discriminator => #{property => <<\"type\">>, source => field}}).\n"
        "-type shape() :: circle() | square().\n"
        "encode(_F, _TI, _Ref, _T, _D, _C) -> continue.\n"
        "decode(_F, _TI, _Ref, _T, _D, _C) -> continue.\n"
        "schema(_F, _TI, _Ref, _T, _C) -> continue.\n"
    ),
    {NoSchemaMod, NoSchemaPath} = compile_and_load(
        "disc_no_schema_codec",
        "-module(disc_no_schema_codec).\n"
        "-behaviour(spectra_codec).\n"
        "-export([encode/6, decode/6]).\n"
        "-export_type([circle/0, square/0, shape/0]).\n"
        "-type circle() :: #{type := circle, radius := number()}.\n"
        "-type square() :: #{type := square, side := number()}.\n"
        "-spectra(#{discriminator => #{property => <<\"type\">>, source => field}}).\n"
        "-type shape() :: circle() | square().\n"
        "encode(_F, _TI, {type, circle, 0}, _T, D, _C) -> {ok, D}; encode(_F, _TI, _Ref, _T, _D, _C) -> continue.\n"
        "decode(_F, _TI, {type, circle, 0}, _T, D, _C) -> {ok, D}; decode(_F, _TI, _Ref, _T, _D, _C) -> continue.\n"
    ),
    {LocalCodecMod, LocalCodecPath} = compile_and_load(
        "disc_local_codec",
        "-module(disc_local_codec).\n"
        "-behaviour(spectra_codec).\n"
        "-export([encode/6, decode/6, schema/5]).\n"
        "-export_type([circle/0, square/0, shape/0]).\n"
        "-type circle() :: #{type := circle, radius := number()}.\n"
        "-type square() :: #{type := square, side := number()}.\n"
        "-spectra(#{discriminator => #{property => <<\"type\">>, source => field}}).\n"
        "-type shape() :: circle() | square().\n"
        "encode(_F, _TI, {type, circle, 0}, _T, D, _C) -> {ok, D}; encode(_F, _TI, _Ref, _T, _D, _C) -> continue.\n"
        "decode(_F, _TI, {type, circle, 0}, _T, D, _C) -> {ok, D}; decode(_F, _TI, _Ref, _T, _D, _C) -> continue.\n"
        "schema(json_schema, _TI, {type, circle, 0}, _T, _C) -> #{type => <<\"object\">>}; schema(_F, _TI, _Ref, _T, _C) -> continue.\n"
    ),
    try
        %% Global continue codec must preserve plain union schemas across all nil_fields settings
        GlobalCont = #{
            {ContMod, {type, undef_alias, 0}} => ContMod,
            {ContMod, {type, circle, 0}} => ContMod
        },
        with_env(codecs, GlobalCont, fun() ->
            with_env(nil_fields, omit, fun() ->
                Schema = spectra:schema(json_schema, ContMod, maybe_int, [pre_encoded]),
                ?assertEqual(#{type => <<"integer">>}, maps:remove('$schema', Schema))
            end),
            lists:foreach(
                fun(Setting) ->
                    with_env(nil_fields, Setting, fun() ->
                        Schema = spectra:schema(json_schema, ContMod, maybe_int, [pre_encoded]),
                        ?assertEqual(
                            #{type => [<<"integer">>, <<"null">>]}, maps:remove('$schema', Schema)
                        )
                    end)
                end,
                [omit_or_null, null]
            ),
            %% Global and local continue codecs are accepted on discriminated union members
            ?assertEqual(
                {ok, #{type => circle, radius => 1}},
                spectra:decode(json, ContMod, shape, <<"{\"type\":\"circle\",\"radius\":1}">>)
            ),
            Spec = make_openapi([response_endpoint(<<"/cont">>, ContMod, {type, shape, 0})]),
            assert_valid_openapi(Spec)
        end),

        %% Local codec without schema/5 is rejected instead of breaking round trips
        assert_invalid_discriminator(
            member_uses_codec,
            fun() ->
                spectra:decode(
                    json, NoSchemaMod, shape, <<"{\"type\":\"circle\",\"radius\":1}">>
                )
            end
        ),
        ?assertError(
            {schema_not_implemented, NoSchemaMod, {type, shape, 0}},
            make_openapi([response_endpoint(<<"/noschema">>, NoSchemaMod, {type, shape, 0})])
        ),

        %% Global codec without schema/5 is also rejected
        with_env(codecs, #{{ContMod, {type, circle, 0}} => NoSchemaMod}, fun() ->
            assert_invalid_discriminator(
                member_uses_codec,
                fun() ->
                    spectra:decode(json, ContMod, shape, <<"{\"type\":\"circle\",\"radius\":1}">>)
                end
            ),
            assert_openapi_badarg(
                fun() ->
                    make_openapi([response_endpoint(<<"/noschema-ext">>, ContMod, {type, shape, 0})])
                end,
                [<<"custom codec">>]
            )
        end),

        %% Active local and global codecs with schema/5 returning a schema are rejected
        assert_openapi_badarg(
            fun() ->
                make_openapi([response_endpoint(<<"/codec">>, LocalCodecMod, {type, shape, 0})])
            end,
            [<<"custom codec">>]
        ),
        assert_invalid_discriminator(
            member_uses_codec,
            fun() ->
                spectra:decode(
                    json, LocalCodecMod, shape, <<"{\"type\":\"circle\",\"radius\":1}">>
                )
            end
        ),
        with_env(codecs, #{{ContMod, {type, circle, 0}} => LocalCodecMod}, fun() ->
            assert_openapi_badarg(
                fun() ->
                    make_openapi([response_endpoint(<<"/ext">>, ContMod, {type, shape, 0})])
                end,
                [<<"custom codec">>]
            )
        end)
    after
        unload_and_delete(LocalCodecMod, LocalCodecPath),
        unload_and_delete(NoSchemaMod, NoSchemaPath),
        unload_and_delete(ContMod, ContPath)
    end.

%% ---------------------------------------------------------------------------
%% Negative: extraction-time validation errors
%% ---------------------------------------------------------------------------

extraction_validation_errors_test() ->
    BadConfigs = [
        {"not_a_map", "type"},
        {"empty_prop", "#{property => <<>>, source => field}"},
        {"atom_prop", "#{property => type, source => field}"},
        {"bad_source", "#{property => <<\"type\">>, source => invalid}"},
        {"missing_source", "#{property => <<\"type\">>}"},
        {"missing_prop", "#{source => field}"},
        {"extra_key", "#{property => <<\"type\">>, source => field, extra => true}"},
        {"empty_router", "#{property => <<\"type\">>, source => #{}}"},
        {"router_empty_key", "#{property => <<\"type\">>, source => #{<<>> => a}}"},
        {"router_atom_key", "#{property => <<\"type\">>, source => #{a => a}}"},
        {"router_bad_target_int", "#{property => <<\"type\">>, source => #{<<\"a\">> => 42}}"},
        {"router_bad_target_arity",
            "#{property => <<\"type\">>, source => #{<<\"a\">> => {type, a, 1}}}"},
        {"router_bad_target_tuple",
            "#{property => <<\"type\">>, source => #{<<\"a\">> => {a, b, c}}}"}
    ],
    lists:foreach(
        fun({Label, DiscExpr}) ->
            ModName = "disc_bad_cfg_" ++ Label,
            Src =
                "-module(" ++ ModName ++
                    ").\n"
                    "-compile(nowarn_unused_type).\n"
                    "-type a() :: #{type := a}.\n"
                    "-type b() :: #{type := b}.\n"
                    "-spectra(#{discriminator => " ++ DiscExpr ++
                    "}).\n"
                    "-type u() :: a() | b().\n",
            ?assertMatch(
                {invalid_spectra_field, discriminator, _},
                compile_error_for_source(ModName, Src)
            )
        end,
        BadConfigs
    ),
    NonUnions = [
        {"simple", "-type t() :: integer().\n"},
        {"map", "-type t() :: #{type := a}.\n"},
        {"record", "-record(r, {type :: a}).\n"},
        {"user_ref", "-type a() :: #{type := a}.\n-type t() :: a().\n"}
    ],
    lists:foreach(
        fun({Label, Decl}) ->
            ModName = "disc_non_union_" ++ Label,
            Src =
                "-module(" ++ ModName ++
                    ").\n"
                    "-compile([nowarn_unused_type, nowarn_unused_record]).\n"
                    "-spectra(#{discriminator => #{property => <<\"type\">>, source => field}}).\n" ++
                    Decl,
            ?assertMatch(
                {invalid_spectra_field, discriminator, {not_a_union, _}},
                compile_error_for_source(ModName, Src)
            )
        end,
        NonUnions
    ),
    ParamUnionSrc =
        "-module(disc_param_union).\n"
        "-compile(nowarn_unused_type).\n"
        "-spectra(#{discriminator => #{property => <<\"type\">>, source => field}}).\n"
        "-type u(T) :: #{type := a, v := T} | #{type := b, v := T}.\n",
    ?assertMatch(
        {invalid_spectra_field, discriminator, {parameterized_union, _}},
        compile_error_for_source("disc_param_union", ParamUnionSrc)
    ),
    SpecSrc =
        "-module(disc_bad_spec).\n"
        "-spectra(#{discriminator => #{property => <<\"type\">>, source => field}}).\n"
        "-spec f(integer()) -> integer().\n"
        "f(X) -> X.\n",
    ?assertMatch(
        {invalid_spectra_field, discriminator, _},
        compile_error_for_source("disc_bad_spec", SpecSrc)
    ).

%% ---------------------------------------------------------------------------
%% Negative: OpenAPI-only validation errors & component name collisions
%% ---------------------------------------------------------------------------

openapi_only_errors_test() ->
    Cases = [
        {inline_member_union, <<"unparameterized named type">>},
        {param_member_union, <<"unparameterized named type">>},
        {inline_rec_override_union, <<"unparameterized named type">>},
        {union_with_only, <<"only, field_aliases, or field_case">>},
        {union_with_field_aliases, <<"only, field_aliases, or field_case">>}
    ],
    lists:foreach(
        fun({TypeName, Expected}) ->
            assert_openapi_badarg(
                fun() ->
                    make_openapi([response_endpoint(<<"/bad">>, ?MODULE, {type, TypeName, 0})])
                end,
                [Expected]
            )
        end,
        Cases
    ).

member_component_name_collision_test() ->
    {ModA, PathA} = compile_and_load(
        "disc_clash_a",
        "-module(disc_clash_a).\n"
        "-export_type([circle/0]).\n"
        "-type circle() :: #{type := circle, radius := number()}.\n"
    ),
    {ModB, PathB} = compile_and_load(
        "disc_clash_b",
        "-module(disc_clash_b).\n"
        "-export_type([circle/0]).\n"
        "-type circle() :: #{type := other, diameter := number()}.\n"
    ),
    {UnionMod, UnionPath} = compile_and_load(
        "disc_clash_union",
        "-module(disc_clash_union).\n"
        "-export_type([shape/0]).\n"
        "-spectra(#{discriminator => #{property => <<\"type\">>, source => field}}).\n"
        "-type shape() :: disc_clash_a:circle() | disc_clash_b:circle().\n"
    ),
    try
        assert_openapi_badarg(
            fun() ->
                make_openapi([response_endpoint(<<"/clash">>, UnionMod, {type, shape, 0})])
            end,
            [<<"Circle0">>, <<"disc_clash_a">>, <<"disc_clash_b">>]
        )
    after
        unload_and_delete(UnionMod, UnionPath),
        unload_and_delete(ModB, PathB),
        unload_and_delete(ModA, PathA)
    end.

%% ---------------------------------------------------------------------------
%% Negative: structural errors (OpenAPI + runtime + schema) for all 4 sources
%% ---------------------------------------------------------------------------

structural_invalid_discriminator_errors_test() ->
    Cases = [
        {empty_disc_union, empty_union, <<"no non-missing members">>},
        {non_obj_union, member_not_object, <<"resolve to a map or record">>},
        {nested_union_member, member_not_object, <<"resolve to a map or record">>},
        {missing_prop_union, missing_property, <<"missing required discriminator property">>},
        {rec_tag_excluded_union, missing_property, <<"missing required discriminator property">>},
        {opt_prop_union, optional_property, <<"optional or nullable discriminator property">>},
        {nullable_prop_union, optional_property, <<"optional or nullable discriminator property">>},
        {non_lit_binary_union, non_literal_property, <<"single non-boolean atom literal">>},
        {multi_lit_union, non_literal_property, <<"single non-boolean atom literal">>},
        {int_lit_union, non_literal_property, <<"single non-boolean atom literal">>},
        {bool_lit_union, non_literal_property, <<"single non-boolean atom literal">>},
        {undef_lit_union, optional_property, <<"optional or nullable discriminator property">>},
        {nil_list_lit_union, non_literal_property, <<"single non-boolean atom literal">>},
        {duplicate_tag_union, duplicate_tag, <<"duplicate tag">>},
        {cyclic_member_union, member_not_object, <<"resolve to a map or record">>},
        {rn_with_plain_map, member_not_record, <<"Erlang record">>},
        {sn_with_record, member_not_struct, <<"Elixir struct">>},
        {sn_with_plain_map, member_not_struct, <<"Elixir struct">>},
        {router_with_plain_map, member_not_record_or_struct, <<"Erlang record or Elixir struct">>},
        {rn_prop_collision, property_collision, <<"collides with the injected discriminator">>},
        {rn_alias_prop_collision, property_collision,
            <<"collides with the injected discriminator">>},
        {rn_dup_record, duplicate_record_or_struct, <<"duplicate record or struct">>},
        {router_unused_entry, unused_mapping_entry, <<"matches no union member">>},
        {router_dup_target, duplicate_mapping_target, <<"maps target">>},
        {router_unmapped_member, unmapped_member, <<"no tag mapping for member">>}
    ],
    lists:foreach(
        fun({TypeName, ErrorTag, OpenApiSubstr}) ->
            assert_openapi_badarg(
                fun() ->
                    make_openapi([response_endpoint(<<"/bad">>, ?MODULE, {type, TypeName, 0})])
                end,
                [OpenApiSubstr]
            ),
            assert_invalid_discriminator(
                ErrorTag, fun() -> spectra:decode(json, ?MODULE, TypeName, <<"{}">>) end
            ),
            assert_invalid_discriminator(
                ErrorTag,
                fun() -> spectra:encode(json, ?MODULE, TypeName, #{}, [pre_encoded]) end
            ),
            assert_invalid_discriminator(
                ErrorTag,
                fun() -> spectra:schema(json_schema, ?MODULE, TypeName, [pre_encoded]) end
            )
        end,
        Cases
    ).

struct_name_and_router_negative_cases_test() ->
    Mods = [
        compile_and_load(
            "disc_neg_v1_circle",
            "-module('Elixir.DiscNegV1.Circle').\n"
            "-export(['__struct__'/0]).\n"
            "-export_type([t/0]).\n"
            "'__struct__'() -> #{'__struct__' => 'Elixir.DiscNegV1.Circle', r => 0}.\n"
            "-type t() :: #{'__struct__' := 'Elixir.DiscNegV1.Circle', r := number()}.\n"
        ),
        compile_and_load(
            "disc_neg_v2_circle",
            "-module('Elixir.DiscNegV2.Circle').\n"
            "-export(['__struct__'/0]).\n"
            "-export_type([t/0]).\n"
            "'__struct__'() -> #{'__struct__' => 'Elixir.DiscNegV2.Circle', r => 0}.\n"
            "-type t() :: #{'__struct__' := 'Elixir.DiscNegV2.Circle', r := number()}.\n"
        ),
        compile_and_load(
            "disc_neg_collision",
            "-module('Elixir.DiscNeg.HasKind').\n"
            "-export(['__struct__'/0]).\n"
            "-export_type([t/0]).\n"
            "'__struct__'() -> #{'__struct__' => 'Elixir.DiscNeg.HasKind', kind => <<>>}.\n"
            "-type t() :: #{'__struct__' := 'Elixir.DiscNeg.HasKind', kind := binary()}.\n"
        ),
        compile_and_load(
            "disc_neg_unions",
            "-module(disc_neg_unions).\n"
            "-export_type([dup_sn/0, coll_sn/0, rn_with_struct/0]).\n"
            "-record(r1, {x :: integer()}).\n"
            "-spectra(#{discriminator => #{property => <<\"kind\">>, source => struct_name}}).\n"
            "-type dup_sn() :: 'Elixir.DiscNegV1.Circle':t() | 'Elixir.DiscNegV2.Circle':t().\n"
            "-spectra(#{discriminator => #{property => <<\"kind\">>, source => struct_name}}).\n"
            "-type coll_sn() :: 'Elixir.DiscNeg.HasKind':t() | 'Elixir.DiscNegV1.Circle':t().\n"
            "-spectra(#{discriminator => #{property => <<\"kind\">>, source => record_name}}).\n"
            "-type rn_with_struct() :: 'Elixir.DiscNegV1.Circle':t() | #r1{}.\n"
        ),
        compile_and_load(
            "disc_neg_ambig_mod",
            "-module(disc_neg_ambig_mod).\n"
            "-export_type([r1/0]).\n"
            "-record(r1, {y :: integer(), z :: integer()}).\n"
            "-type r1() :: #r1{}.\n"
        ),
        compile_and_load(
            "disc_neg_ambig_use",
            "-module(disc_neg_ambig_use).\n"
            "-export_type([u/0]).\n"
            "-record(r1, {x :: integer()}).\n"
            "-spectra(#{discriminator => #{property => <<\"kind\">>, source => #{<<\"x\">> => r1}}}).\n"
            "-type u() :: #r1{} | disc_neg_ambig_mod:r1().\n"
        )
    ],
    try
        assert_invalid_discriminator(
            duplicate_tag, fun() -> spectra:decode(json, disc_neg_unions, dup_sn, <<"{}">>) end
        ),
        assert_invalid_discriminator(
            property_collision,
            fun() -> spectra:decode(json, disc_neg_unions, coll_sn, <<"{}">>) end
        ),
        assert_invalid_discriminator(
            member_not_record,
            fun() -> spectra:decode(json, disc_neg_unions, rn_with_struct, <<"{}">>) end
        ),
        assert_invalid_discriminator(
            ambiguous_mapping_target,
            fun() -> spectra:decode(json, disc_neg_ambig_use, u, <<"{}">>) end
        ),
        assert_openapi_badarg(
            fun() ->
                make_openapi([response_endpoint(<<"/ambig">>, disc_neg_ambig_use, {type, u, 0})])
            end,
            [<<"more than one union member">>]
        )
    after
        lists:foreach(fun({M, P}) -> unload_and_delete(M, P) end, lists:reverse(Mods))
    end.

invalid_discriminator_is_formatted_outside_openapi_test_() ->
    Secret = <<"secret">>,
    Calls = [
        {"encode", fun() ->
            spectra:encode(json, ?MODULE, duplicate_tag_union, #{type => Secret})
        end},
        {"decode", fun() ->
            spectra:decode(json, ?MODULE, duplicate_tag_union, #{<<"type">> => Secret}, [
                pre_decoded
            ])
        end},
        {"schema", fun() -> spectra:schema(json_schema, ?MODULE, duplicate_tag_union) end}
    ],
    [{Name, fun() -> assert_formatted_without_data(Secret, Call) end} || {Name, Call} <- Calls].

assert_formatted_without_data(Secret, Call) ->
    try Call() of
        Result -> error({expected_badarg, Result})
    catch
        error:badarg:Stack ->
            Text = unicode:characters_to_binary(erl_error:format_exception(error, badarg, Stack)),
            ?assertNotEqual(nomatch, binary:match(Text, <<"has duplicate tag">>)),
            ?assertEqual(nomatch, binary:match(Text, Secret))
    end.
