-module(field_case_test).

-include_lib("eunit/include/eunit.hrl").
-include("../include/spectra.hrl").

-compile([nowarn_unused_type, nowarn_unused_record]).

-export([example_users/0]).

-define(SKIP_IF_NO_ELIXIR(Body),
    case code:is_loaded('Elixir.TestUserStruct') of
        false ->
            case code:load_file('Elixir.TestUserStruct') of
                {error, _} -> ok;
                {module, _} -> Body
            end;
        {file, _} ->
            Body
    end
).

-record(user, {user_id :: binary(), display_name :: binary()}).

-spectra(#{field_case => camel}).
-type camel_user() :: #user{}.

-spectra(#{field_case => camel}).
-record(camel_rec, {user_id :: binary(), display_name :: binary()}).

-spectra(#{field_case => none}).
-type none_over_camel_rec() :: #camel_rec{}.

-record(plain_user, {user_id :: binary(), display_name :: binary()}).

-spectra(#{field_case => none}).
-record(opt_out_rec, {user_id :: binary(), display_name :: binary()}).

-spectra(#{field_case => none}).
-type opt_out_map() :: #{
    user_id := binary(),
    nested_meta := #{created_at := binary()}
}.

-spectra(#{field_case => none}).
-type opt_out_union() :: #{user_id := binary()} | undefined.

-spectra(#{field_case => none}).
-type opt_out_list() :: [#{item_id := integer()}].

-spectra(#{field_case => none}).
-type opt_out_rec_ref() :: #plain_user{}.

-spectra(#{field_case => none}).
-type opt_out_remote_ref() :: field_case_remote_a:profile().

-spectra(#{field_case => camel}).
-type camel_map() :: #{
    first_name := binary(),
    nick_name => binary(),
    middle_name := binary() | undefined,
    1 := binary()
}.

-spectra(#{field_case => camel}).
-type camel_user_or_undefined() :: #user{} | undefined.

-spectra(#{field_case => camel}).
-type camel_map_or_nil() :: #{user_id := binary()} | nil.

-spectra(#{field_case => camel}).
-type camel_page(T) :: #{page_items := [T], total_count := non_neg_integer()}.
-type camel_page_plain_user() :: camel_page(#plain_user{}).

-type generic_page(T) :: #{page_items := [T], total_count := non_neg_integer()}.

-spectra(#{field_case => camel}).
-type inst_camel_page() :: generic_page(#{item_id := integer()}).

-spectra(#{field_case => camel}).
-type wrap_gen(T) :: generic_page(T).

-spectra(#{field_case => none}).
-type caller_none_over_wrap() :: #{w_w := wrap_gen(#{item_id := integer()})}.

-type base_snake() :: #{first_name := binary(), last_name := binary()}.

-spectra(#{field_case => camel}).
-type local_camel_alias() :: base_snake().

-spectra(#{field_case => none}).
-type chained_camel_to_none() :: local_camel_alias().

-spectra(#{field_case => none}).
-type local_none_alias() :: base_snake().

-spectra(#{field_case => camel}).
-type chained_none_to_camel() :: local_none_alias().

-type inner_snake_type() :: #{inner_snake := binary()}.

-spectra(#{field_case => camel}).
-type nested_order() :: #{
    order_id := binary(),
    meta_info := #{created_at := binary()},
    line_items := [#{unit_price := integer()}],
    nonempty_items := nonempty_list(#{unit_cost := integer()}),
    user_list := [#plain_user{}],
    typed_meta := #{binary() => #{inner_key := integer()}},
    raw_ref := inner_snake_type()
}.

-record(box, {payload :: term(), box_id :: integer()}).

-spectra(#{field_case => camel}).
-type camel_box() :: #box{payload :: #{inner_key := binary()}}.

-type box_step1() :: #box{payload :: #{inner_key := binary()}}.

-spectra(#{field_case => camel}).
-type box_step2() :: box_step1().

-spectra(#{field_case => camel}).
-type param_camel_box(T) :: #box{payload :: T}.
-type use_param_camel_box() :: param_camel_box(#{inner_key := integer()}).

-spectra(#{field_case => none}).
-type param_none_box(T) :: #box{payload :: T}.
-type use_param_none_box() :: param_none_box(#{inner_key := integer()}).

-spectra(#{
    title => <<"Camel User">>,
    description => <<"A user with camelCase fields">>,
    field_case => camel,
    examples => [{user, <<"u1">>, <<"Alice">>}],
    examples_function => {?MODULE, example_users, []}
}).
-type documented_camel_user() :: #user{}.

-spectra(#{
    title => <<"Camel Map Examples">>,
    field_case => camel,
    examples => [#{user_id => <<"u1">>}]
}).
-type documented_camel_map() :: #{user_id := binary()}.

-spectra(#{
    field_case => camel,
    field_aliases => #{
        display_name => <<"name">>,
        keep_snake => <<"keep_snake">>
    }
}).
-type camel_with_aliases() :: #{
    user_id := binary(),
    display_name := binary(),
    keep_snake := binary()
}.

-spectra(#{
    field_case => camel,
    field_aliases => #{foo_bar => <<"fb">>}
}).
-type camel_disambiguated() :: #{foo_bar := binary(), 'fooBar' := binary()}.

-spectra(#{only => [user_id, foo_bar], field_case => camel}).
-type camel_only_map() :: #{user_id := binary(), foo_bar := binary(), 'fooBar' := binary()}.

-spectra(#{only => [user_id, foo_bar], field_case => camel}).
-record(camel_only_rec, {
    user_id :: binary(),
    foo_bar :: binary(),
    'fooBar' = <<"ignored">> :: binary()
}).

-spectra(#{only => [user_id]}).
-type only_of_camel_rec() :: #camel_rec{}.

-spectra(#{field_case => camel}).
-record(only_ref_base, {
    user_id :: binary(),
    display_name :: binary()
}).

-spectra(#{only => [user_id]}).
-type only_ref_of_camel() :: #only_ref_base{}.

-spectra(#{field_case => camel}).
-type mixed_literal_atom_map() :: #{user_id => integer(), atom() => binary()}.

-spectra(#{field_aliases => #{user_id => <<"uid">>}}).
-type aliased_literal_atom_map() :: #{user_id => integer(), atom() => binary()}.

-spectra(#{field_case => camel}).
-record(camel_tree_node, {
    node_id :: binary(),
    child_node :: #camel_tree_node{} | undefined
}).

-record(raw_rec_tree, {node_id :: binary(), child_node :: #raw_rec_tree{} | undefined}).

-spectra(#{field_case => camel}).
-type shallow_camel_tree() :: #raw_rec_tree{}.

-record(tree_node, {node_id :: binary(), child_node :: term()}).

-spectra(#{field_case => camel}).
-type camel_tree() :: #tree_node{child_node :: camel_tree() | undefined}.

-type snake_tree() :: #tree_node{child_node :: snake_tree() | undefined}.

-type dual_tree() :: #{camel_root := camel_tree(), snake_root := snake_tree()}.

-spectra(#{field_case => camel}).
-type edge_cases_map() :: #{
    id := integer(),
    user_id := integer(),
    first_middle_last := integer(),
    a_b_c := integer(),
    v2_api := integer(),
    address_line_1 := integer(),
    item_1_name := integer(),
    'user_ID' := integer(),
    '_id' := integer(),
    '__typename' := integer(),
    '_user_id' := integer(),
    'type_' := integer(),
    'user_id_' := integer(),
    '_' := integer(),
    '___' := integer(),
    'user_über' := integer(),
    1 := integer()
}.

-spectra(#{field_case => camel}).
-type edge_cases_extra_map() :: #{
    'userId' := integer(),
    'foo__bar' := integer()
}.

-type dup_non_renamed() :: #{1 := integer(), '1' := integer()}.
-type dup_with_renamed() :: #{1 := integer(), '1' := integer(), user_id := integer()}.

-type opt(T) :: T | undefined.
-type id(T) :: T.

-spectra(#{only => [user_id]}).
-type only_opt_user() :: opt(#user{}).

-spectra(#{only => [user_id]}).
-type only_id_map() :: id(#{user_id := binary(), password := binary()}).

-spectra(#{field_aliases => #{user_id => <<"uid">>}}).
-type alias_opt_user() :: opt(#user{}).

-spectra(#{field_aliases => #{user_id => <<"uid">>}}).
-type alias_id_map() :: id(#{user_id := binary(), password := binary()}).

-spectra(#{field_case => camel}).
-type disc_created_ev() :: #{event_type := created, user_id := binary()}.
-spectra(#{field_case => camel}).
-type disc_deleted_ev() :: #{event_type := deleted, item_id := binary()}.
-spectra(#{discriminator => #{property => <<"eventType">>, source => field}}).
-type disc_field_event() :: disc_created_ev() | disc_deleted_ev().

-spectra(#{field_case => camel}).
-record(disc_rec_a, {user_id :: binary()}).
-spectra(#{field_case => camel}).
-record(disc_rec_b, {item_id :: binary()}).
-spectra(#{discriminator => #{property => <<"kind">>, source => record_name}}).
-type disc_rec_event() :: #disc_rec_a{} | #disc_rec_b{}.

-type raw_disc_a() :: #{event_type := a, user_id := binary()}.
-type raw_disc_b() :: #{event_type := b, item_id := binary()}.
-spectra(#{field_case => camel, discriminator => #{property => <<"eventType">>, source => field}}).
-type disc_union_with_alias_fc() :: raw_disc_a() | raw_disc_b().

-spectra(#{discriminator => #{property => <<"eventType">>, source => field}}).
-type app_env_disc_field_event() :: raw_disc_a() | raw_disc_b().

-record(plain_disc_a, {user_id :: binary()}).
-record(plain_disc_b, {item_id :: binary()}).
-spectra(#{discriminator => #{property => <<"kind">>, source => record_name}}).
-type app_env_disc_rec_event() :: #plain_disc_a{} | #plain_disc_b{}.

example_users() ->
    [#user{user_id = <<"u1">>, display_name = <<"Alice">>}].

%% ---------------------------------------------------------------------------
%% Test helpers
%% ---------------------------------------------------------------------------

assert_roundtrip(Mod, Type, Value, Json) ->
    ?assertEqual(
        {ok, Json},
        spectra:encode(json, Mod, Type, Value, [pre_encoded])
    ),
    ?assertEqual(
        {ok, Value},
        spectra:decode(json, Mod, Type, Json, [pre_decoded])
    ).

assert_roundtrip_and_schema(Mod, Type, Value, Json) ->
    assert_roundtrip(Mod, Type, Value, Json),
    #{properties := Props} = spectra:schema(json_schema, Mod, Type, [pre_encoded]),
    ?assertEqual(lists:sort(maps:keys(Json)), lists:sort(maps:keys(Props))).

with_env(EnvPairs, Tests) ->
    {setup,
        fun() ->
            Previous = [{K, application:get_env(spectra, K)} || {K, _} <- EnvPairs],
            lists:foreach(
                fun
                    ({K, unset}) -> application:unset_env(spectra, K);
                    ({K, V}) -> application:set_env(spectra, K, V)
                end,
                EnvPairs
            ),
            Previous
        end,
        fun(Previous) ->
            lists:foreach(
                fun
                    ({K, undefined}) -> application:unset_env(spectra, K);
                    ({K, {ok, OldV}}) -> application:set_env(spectra, K, OldV)
                end,
                Previous
            ),
            spectra_module_types:clear(field_case_cache_helper),
            spectra_module_types:clear_local()
        end,
        Tests}.

with_compiled_module(ModName, Code, Fun) ->
    {ok, ModName, BeamBinary} = spectra_test_compile:compile_module(Code),
    TempFile = spectra_test_compile:temp_beam_path(atom_to_list(ModName)),
    ok = file:write_file(TempFile, BeamBinary),
    try
        Fun(TempFile)
    after
        file:delete(TempFile)
    end.

compile_and_extract(ModName, Code) ->
    with_compiled_module(ModName, Code, fun spectra_abstract_code:types_in_module_path/1).

%% ---------------------------------------------------------------------------
%% Per-type field_case => camel tests
%% ---------------------------------------------------------------------------

record_ref_repro_test() ->
    User = #user{user_id = <<"u1">>, display_name = <<"A">>},
    Json = <<"{\"userId\":\"u1\",\"displayName\":\"A\"}">>,
    ?assertEqual({ok, User}, spectra:decode(json, ?MODULE, camel_user, Json)),
    {ok, Encoded} = spectra:encode(json, ?MODULE, camel_user, User),
    ?assertEqual(
        #{<<"userId">> => <<"u1">>, <<"displayName">> => <<"A">>},
        json:decode(iolist_to_binary(Encoded))
    ),
    ?assertMatch(
        {error, [#sp_error{location = [user_id], type = missing_data}]},
        spectra:decode(
            json,
            ?MODULE,
            camel_user,
            #{<<"user_id">> => <<"u1">>, <<"display_name">> => <<"A">>},
            [pre_decoded]
        )
    ),
    Schema = spectra:schema(json_schema, ?MODULE, camel_user, [pre_encoded]),
    ?assertMatch(
        #{
            type := <<"object">>,
            properties := #{
                <<"userId">> := #{type := <<"string">>},
                <<"displayName">> := #{type := <<"string">>}
            },
            required := [<<"userId">>, <<"displayName">>]
        },
        Schema
    ).

direct_record_and_opt_out_ref_test() ->
    Rec = #camel_rec{user_id = <<"u2">>, display_name = <<"Bob">>},
    CamelJson = #{<<"userId">> => <<"u2">>, <<"displayName">> => <<"Bob">>},
    SnakeJson = #{<<"user_id">> => <<"u2">>, <<"display_name">> => <<"Bob">>},
    assert_roundtrip_and_schema(?MODULE, {record, camel_rec}, Rec, CamelJson),
    assert_roundtrip_and_schema(?MODULE, none_over_camel_rec, Rec, SnakeJson),
    ?assertMatch(
        {error, [#sp_error{location = [user_id], type = missing_data}]},
        spectra:decode(json, ?MODULE, {record, camel_rec}, SnakeJson, [pre_decoded])
    ).

map_optional_and_int_keys_test() ->
    Value = #{first_name => <<"Alice">>, middle_name => undefined, 1 => <<"one">>},
    Expected = #{<<"firstName">> => <<"Alice">>, <<"1">> => <<"one">>},
    assert_roundtrip(?MODULE, camel_map, Value, Expected),
    WithOptional = #{
        first_name => <<"Alice">>,
        nick_name => <<"Ali">>,
        middle_name => <<"M">>,
        1 => <<"one">>
    },
    ExpectedOptional = #{
        <<"firstName">> => <<"Alice">>,
        <<"nickName">> => <<"Ali">>,
        <<"middleName">> => <<"M">>,
        <<"1">> => <<"one">>
    },
    assert_roundtrip_and_schema(?MODULE, camel_map, WithOptional, ExpectedOptional),
    %% Snake-case optional keys are treated as unknown fields.
    ?assertEqual(
        {ok, #{first_name => <<"Alice">>, middle_name => undefined, 1 => <<"one">>}},
        spectra:decode(
            json,
            ?MODULE,
            camel_map,
            #{<<"firstName">> => <<"Alice">>, <<"nick_name">> => <<"Ali">>, <<"1">> => <<"one">>},
            [pre_decoded]
        )
    ),
    ?assertMatch(
        {error, [#sp_error{type = unknown_field, location = [<<"nick_name">>]}]},
        spectra:decode(
            json,
            ?MODULE,
            camel_map,
            #{<<"firstName">> => <<"Alice">>, <<"nick_name">> => <<"Ali">>, <<"1">> => <<"one">>},
            [pre_decoded, {unknown_fields, reject}]
        )
    ).

union_types_test() ->
    User = #user{user_id = <<"u1">>, display_name = <<"A">>},
    UserJson = #{<<"userId">> => <<"u1">>, <<"displayName">> => <<"A">>},
    assert_roundtrip(?MODULE, camel_user_or_undefined, User, UserJson),
    ?assertEqual(
        {ok, undefined},
        spectra:decode(json, ?MODULE, camel_user_or_undefined, null, [pre_decoded])
    ),
    ?assertMatch(
        #{properties := #{<<"userId">> := _, <<"displayName">> := _}},
        spectra:schema(json_schema, ?MODULE, camel_user_or_undefined, [pre_encoded])
    ),
    MapVal = #{user_id => <<"u9">>},
    MapJson = #{<<"userId">> => <<"u9">>},
    assert_roundtrip(?MODULE, camel_map_or_nil, MapVal, MapJson),
    ?assertEqual(
        {ok, nil},
        spectra:decode(json, ?MODULE, camel_map_or_nil, null, [pre_decoded])
    ),
    ?assertMatch(
        #{properties := #{<<"userId">> := _}},
        spectra:schema(json_schema, ?MODULE, camel_map_or_nil, [pre_encoded])
    ).

parameterized_types_test() ->
    PageVal = #{
        page_items => [#plain_user{user_id = <<"u1">>, display_name = <<"A">>}],
        total_count => 1
    },
    PageJson = #{
        <<"pageItems">> => [#{<<"user_id">> => <<"u1">>, <<"display_name">> => <<"A">>}],
        <<"totalCount">> => 1
    },
    assert_roundtrip_and_schema(?MODULE, camel_page_plain_user, PageVal, PageJson),
    InstVal = #{page_items => [#{item_id => 7}], total_count => 1},
    InstJson = #{<<"pageItems">> => [#{<<"itemId">> => 7}], <<"totalCount">> => 1},
    assert_roundtrip_and_schema(?MODULE, inst_camel_page, InstVal, InstJson),
    WrapVal = #{w_w => #{page_items => [#{item_id => 7}], total_count => 1}},
    WrapJson = #{<<"w_w">> => #{<<"pageItems">> => [#{<<"item_id">> => 7}], <<"totalCount">> => 1}},
    assert_roundtrip_and_schema(?MODULE, caller_none_over_wrap, WrapVal, WrapJson),
    ?assertMatch(
        #{
            properties := #{
                <<"w_w">> := #{
                    properties := #{
                        <<"pageItems">> := #{items := #{properties := #{<<"item_id">> := _}}}
                    }
                }
            }
        },
        spectra:schema(json_schema, ?MODULE, caller_none_over_wrap, [pre_encoded])
    ).

chained_local_and_remote_aliases_test() ->
    Value = #{first_name => <<"Alice">>, last_name => <<"Smith">>},
    CamelJson = #{<<"firstName">> => <<"Alice">>, <<"lastName">> => <<"Smith">>},
    SnakeJson = #{<<"first_name">> => <<"Alice">>, <<"last_name">> => <<"Smith">>},
    assert_roundtrip_and_schema(?MODULE, local_camel_alias, Value, CamelJson),
    assert_roundtrip_and_schema(?MODULE, chained_camel_to_none, Value, SnakeJson),
    assert_roundtrip_and_schema(?MODULE, chained_none_to_camel, Value, CamelJson),
    assert_roundtrip(field_case_remote_b, opted_out_profile, Value, SnakeJson),
    ?assertMatch(
        #{properties := #{<<"first_name">> := _, <<"last_name">> := _}},
        spectra:schema(json_schema, field_case_remote_b, opted_out_profile, [pre_encoded])
    ),
    assert_roundtrip(field_case_remote_b, camel_profile, Value, CamelJson),
    ?assertEqual(
        {ok, undefined},
        spectra:decode(json, field_case_remote_b, camel_profile, null, [pre_decoded])
    ).

inline_nested_maps_lists_and_typed_values_test() ->
    Value = #{
        order_id => <<"o1">>,
        meta_info => #{created_at => <<"2027-01-01">>},
        line_items => [#{unit_price => 42}],
        nonempty_items => [#{unit_cost => 10}],
        user_list => [#plain_user{user_id = <<"u1">>, display_name = <<"A">>}],
        typed_meta => #{<<"k">> => #{inner_key => 3}},
        raw_ref => #{inner_snake => <<"keep">>}
    },
    Expected = #{
        <<"orderId">> => <<"o1">>,
        <<"metaInfo">> => #{<<"createdAt">> => <<"2027-01-01">>},
        <<"lineItems">> => [#{<<"unitPrice">> => 42}],
        <<"nonemptyItems">> => [#{<<"unitCost">> => 10}],
        <<"userList">> => [#{<<"user_id">> => <<"u1">>, <<"display_name">> => <<"A">>}],
        <<"typedMeta">> => #{<<"k">> => #{<<"innerKey">> => 3}},
        <<"rawRef">> => #{<<"inner_snake">> => <<"keep">>}
    },
    assert_roundtrip_and_schema(?MODULE, nested_order, Value, Expected),
    Schema = spectra:schema(json_schema, ?MODULE, nested_order, [pre_encoded]),
    ?assertMatch(
        #{
            properties := #{
                <<"metaInfo">> := #{properties := #{<<"createdAt">> := _}},
                <<"lineItems">> := #{items := #{properties := #{<<"unitPrice">> := _}}},
                <<"nonemptyItems">> := #{items := #{properties := #{<<"unitCost">> := _}}},
                <<"userList">> := #{
                    items := #{properties := #{<<"user_id">> := _, <<"display_name">> := _}}
                },
                <<"typedMeta">> := #{
                    additionalProperties := #{properties := #{<<"innerKey">> := _}}
                },
                <<"rawRef">> := #{properties := #{<<"inner_snake">> := _}}
            }
        },
        Schema
    ).

record_field_override_test() ->
    Value = #box{payload = #{inner_key => <<"v">>}, box_id = 5},
    Expected = #{<<"payload">> => #{<<"innerKey">> => <<"v">>}, <<"boxId">> => 5},
    assert_roundtrip_and_schema(?MODULE, camel_box, Value, Expected),
    assert_roundtrip_and_schema(?MODULE, box_step2, Value, Expected),
    ParamVal = #box{payload = #{inner_key => 1}, box_id = 5},
    ParamJson = #{<<"payload">> => #{<<"inner_key">> => 1}, <<"boxId">> => 5},
    assert_roundtrip_and_schema(?MODULE, use_param_camel_box, ParamVal, ParamJson),
    ?assertMatch(
        #{properties := #{<<"payload">> := #{properties := #{<<"inner_key">> := _}}}},
        spectra:schema(json_schema, ?MODULE, use_param_camel_box, [pre_encoded])
    ).

combined_with_docs_and_examples_test() ->
    Schema = spectra:schema(json_schema, ?MODULE, documented_camel_user, [pre_encoded]),
    ?assertMatch(
        #{
            title := <<"Camel User">>,
            description := <<"A user with camelCase fields">>,
            properties := #{<<"userId">> := _, <<"displayName">> := _},
            examples := [#{<<"userId">> := <<"u1">>, <<"displayName">> := <<"Alice">>}]
        },
        Schema
    ),
    MapSchema = spectra:schema(json_schema, ?MODULE, documented_camel_map, [pre_encoded]),
    ?assertMatch(
        #{
            title := <<"Camel Map Examples">>,
            properties := #{<<"userId">> := _},
            examples := [#{<<"userId">> := <<"u1">>}]
        },
        MapSchema
    ).

combined_with_field_aliases_test() ->
    Value = #{user_id => <<"u1">>, display_name => <<"Alice">>, keep_snake => <<"stay">>},
    Expected = #{
        <<"userId">> => <<"u1">>, <<"name">> => <<"Alice">>, <<"keep_snake">> => <<"stay">>
    },
    assert_roundtrip_and_schema(?MODULE, camel_with_aliases, Value, Expected),
    DisambVal = #{foo_bar => <<"1">>, 'fooBar' => <<"2">>},
    DisambJson = #{<<"fb">> => <<"1">>, <<"fooBar">> => <<"2">>},
    assert_roundtrip_and_schema(?MODULE, camel_disambiguated, DisambVal, DisambJson).

combined_with_only_test() ->
    MapVal = #{user_id => <<"u1">>, foo_bar => <<"ok">>, 'fooBar' => <<"ignored">>},
    MapJson = #{<<"userId">> => <<"u1">>, <<"fooBar">> => <<"ok">>},
    ?assertEqual(
        {ok, MapJson}, spectra:encode(json, ?MODULE, camel_only_map, MapVal, [pre_encoded])
    ),
    ?assertEqual(
        {ok, #{user_id => <<"u1">>, foo_bar => <<"ok">>}},
        spectra:decode(json, ?MODULE, camel_only_map, MapJson, [pre_decoded])
    ),
    ?assertMatch(
        #{properties := #{<<"userId">> := _, <<"fooBar">> := _}},
        spectra:schema(json_schema, ?MODULE, camel_only_map, [pre_encoded])
    ),
    RecVal = #camel_only_rec{user_id = <<"u1">>, foo_bar = <<"ok">>},
    assert_roundtrip_and_schema(?MODULE, {record, camel_only_rec}, RecVal, MapJson),
    CamelRec = #camel_rec{user_id = <<"u1">>, display_name = <<"Alice">>},
    ?assertEqual(
        {ok, #{<<"userId">> => <<"u1">>}},
        spectra:encode(json, ?MODULE, only_of_camel_rec, CamelRec, [pre_encoded])
    ),
    ?assertEqual(
        {ok, #camel_rec{user_id = <<"u1">>, display_name = undefined}},
        spectra:decode(json, ?MODULE, only_of_camel_rec, #{<<"userId">> => <<"u1">>}, [pre_decoded])
    ),
    OnlyRefBase = #only_ref_base{user_id = <<"u1">>, display_name = <<"Alice">>},
    ?assertEqual(
        {ok, #{<<"userId">> => <<"u1">>}},
        spectra:encode(json, ?MODULE, only_ref_of_camel, OnlyRefBase, [pre_encoded])
    ),
    ?assertEqual(
        {ok, #only_ref_base{user_id = <<"u1">>, display_name = undefined}},
        spectra:decode(json, ?MODULE, only_ref_of_camel, #{<<"userId">> => <<"u1">>}, [pre_decoded])
    ).

mixed_literal_atom_map_blocks_original_key_bypass_test() ->
    lists:foreach(
        fun(TypeName) ->
            ?assertEqual(
                {ok, #{}},
                spectra:decode(
                    json, ?MODULE, TypeName, #{<<"user_id">> => <<"evil">>}, [pre_decoded]
                )
            ),
            ?assertMatch(
                {error, [#sp_error{type = unknown_field, location = [<<"user_id">>]}]},
                spectra:decode(
                    json,
                    ?MODULE,
                    TypeName,
                    #{<<"user_id">> => <<"evil">>},
                    [pre_decoded, {unknown_fields, reject}]
                )
            )
        end,
        [mixed_literal_atom_map, aliased_literal_atom_map]
    ),
    ?assertEqual(
        {ok, #{user_id => 42, other_key => <<"ok">>}},
        spectra:decode(
            json,
            ?MODULE,
            mixed_literal_atom_map,
            #{<<"userId">> => 42, <<"other_key">> => <<"ok">>},
            [pre_decoded]
        )
    ),
    ?assertMatch(
        {error, [#sp_error{type = type_mismatch}]},
        spectra:encode(
            json,
            ?MODULE,
            mixed_literal_atom_map,
            #{user_id => 1, 'userId' => <<"x">>},
            [pre_encoded]
        )
    ),
    ?assertMatch(
        {error, [#sp_error{type = type_mismatch}]},
        spectra:encode(
            json,
            ?MODULE,
            mixed_literal_atom_map,
            #{'userId' => <<"x">>},
            [pre_encoded]
        )
    ),
    ?assertMatch(
        {error, [#sp_error{type = type_mismatch}]},
        spectra:encode(
            json,
            ?MODULE,
            aliased_literal_atom_map,
            #{user_id => 1, uid => <<"x">>},
            [pre_encoded]
        )
    ),
    ?assertEqual(
        {ok, #{<<"userId">> => 1, other_key => <<"ok">>}},
        spectra:encode(
            json,
            ?MODULE,
            mixed_literal_atom_map,
            #{user_id => 1, other_key => <<"ok">>},
            [pre_encoded]
        )
    ).

bare_var_wrapper_preserves_only_and_aliases_test() ->
    User = #user{user_id = <<"u1">>, display_name = <<"secret">>},
    ?assertEqual(
        {ok, #{<<"user_id">> => <<"u1">>}},
        spectra:encode(json, ?MODULE, only_opt_user, User, [pre_encoded])
    ),
    ?assertEqual(
        {ok, #user{user_id = <<"u1">>, display_name = undefined}},
        spectra:decode(json, ?MODULE, only_opt_user, #{<<"user_id">> => <<"u1">>}, [pre_decoded])
    ),
    ?assertEqual(
        {ok, undefined},
        spectra:decode(json, ?MODULE, only_opt_user, null, [pre_decoded])
    ),
    ?assertMatch(
        #{properties := OptUserProps, required := [<<"user_id">>]} when
            map_size(OptUserProps) =:= 1,
        spectra:schema(json_schema, ?MODULE, only_opt_user, [pre_encoded])
    ),
    SecretMap = #{user_id => <<"u1">>, password => <<"secret">>},
    ?assertEqual(
        {ok, #{<<"user_id">> => <<"u1">>}},
        spectra:encode(json, ?MODULE, only_id_map, SecretMap, [pre_encoded])
    ),
    ?assertEqual(
        {ok, #{user_id => <<"u1">>}},
        spectra:decode(json, ?MODULE, only_id_map, #{<<"user_id">> => <<"u1">>}, [pre_decoded])
    ),
    ?assertMatch(
        #{properties := IdMapProps, required := [<<"user_id">>]} when map_size(IdMapProps) =:= 1,
        spectra:schema(json_schema, ?MODULE, only_id_map, [pre_encoded])
    ),
    AliasedUserJson = #{<<"uid">> => <<"u1">>, <<"display_name">> => <<"secret">>},
    assert_roundtrip(?MODULE, alias_opt_user, User, AliasedUserJson),
    ?assertMatch(
        #{properties := #{<<"uid">> := _, <<"display_name">> := _}},
        spectra:schema(json_schema, ?MODULE, alias_opt_user, [pre_encoded])
    ),
    assert_roundtrip_and_schema(
        ?MODULE,
        alias_id_map,
        SecretMap,
        #{<<"uid">> => <<"u1">>, <<"password">> => <<"secret">>}
    ),
    RemoteSecretMap = #{first_name => <<"Alice">>, password => <<"secret">>},
    ?assertEqual(
        {ok, #{<<"first_name">> => <<"Alice">>}},
        spectra:encode(json, field_case_remote_b, only_remote_opt_profile, RemoteSecretMap, [
            pre_encoded
        ])
    ),
    ?assertEqual(
        {ok, #{first_name => <<"Alice">>}},
        spectra:decode(
            json,
            field_case_remote_b,
            only_remote_opt_profile,
            #{<<"first_name">> => <<"Alice">>},
            [pre_decoded]
        )
    ),
    ?assertEqual(
        {ok, undefined},
        spectra:decode(json, field_case_remote_b, only_remote_opt_profile, null, [pre_decoded])
    ),
    ?assertMatch(
        #{properties := RemoteOptProps, required := [<<"first_name">>]} when
            map_size(RemoteOptProps) =:= 1,
        spectra:schema(json_schema, field_case_remote_b, only_remote_opt_profile, [pre_encoded])
    ),
    assert_roundtrip_and_schema(
        field_case_remote_b,
        alias_remote_id_profile,
        #{first_name => <<"Alice">>, last_name => <<"Smith">>},
        #{<<"first">> => <<"Alice">>, <<"last_name">> => <<"Smith">>}
    ).

unknown_fields_reject_with_camel_test() ->
    Json = #{<<"userId">> => <<"u1">>, <<"displayName">> => <<"A">>},
    ?assertMatch(
        {ok, #user{user_id = <<"u1">>, display_name = <<"A">>}},
        spectra:decode(json, ?MODULE, camel_user, Json, [pre_decoded, {unknown_fields, reject}])
    ),
    ?assertMatch(
        {error, [#sp_error{type = unknown_field, location = [<<"user_id">>]}]},
        spectra:decode(
            json,
            ?MODULE,
            camel_user,
            Json#{<<"user_id">> => <<"extra">>},
            [pre_decoded, {unknown_fields, reject}]
        )
    ),
    Schema = spectra:schema(json_schema, ?MODULE, camel_user, [
        pre_encoded, {unknown_fields, reject}
    ]),
    ?assertMatch(#{additionalProperties := false}, Schema).

recursive_types_distinct_defs_test() ->
    DirectTree = #camel_tree_node{
        node_id = <<"n1">>,
        child_node = #camel_tree_node{node_id = <<"n2">>, child_node = undefined}
    },
    CamelJson = #{
        <<"nodeId">> => <<"n1">>,
        <<"childNode">> => #{<<"nodeId">> => <<"n2">>}
    },
    assert_roundtrip(?MODULE, {record, camel_tree_node}, DirectTree, CamelJson),
    #{'$defs' := DirectDefs} = spectra:schema(json_schema, ?MODULE, {record, camel_tree_node}, [
        pre_encoded
    ]),
    ?assertEqual(
        [[<<"childNode">>, <<"nodeId">>]],
        [lists:sort(maps:keys(maps:get(properties, D))) || D <- maps:values(DirectDefs)]
    ),
    %% Alias-site camel on an unannotated recursive record only converts the top level.
    RawTree = #raw_rec_tree{
        node_id = <<"n1">>,
        child_node = #raw_rec_tree{node_id = <<"n2">>, child_node = undefined}
    },
    ?assertEqual(
        {ok, #{<<"nodeId">> => <<"n1">>, <<"childNode">> => #{<<"node_id">> => <<"n2">>}}},
        spectra:encode(json, ?MODULE, shallow_camel_tree, RawTree, [pre_encoded])
    ),
    Tree = #tree_node{
        node_id = <<"n1">>,
        child_node = #tree_node{node_id = <<"n2">>, child_node = undefined}
    },
    assert_roundtrip(?MODULE, camel_tree, Tree, CamelJson),
    Schema = spectra:schema(json_schema, ?MODULE, dual_tree, [pre_encoded]),
    #{'$defs' := Defs, properties := Props} = Schema,
    ?assertMatch(#{<<"camel_root">> := _, <<"snake_root">> := _}, Props),
    ?assertEqual(2, map_size(Defs)),
    DefPropKeys = lists:sort([
        lists:sort(maps:keys(maps:get(properties, D)))
     || D <- maps:values(Defs)
    ]),
    ?assertEqual(
        [[<<"childNode">>, <<"nodeId">>], [<<"child_node">>, <<"node_id">>]],
        DefPropKeys
    ).

edge_cases_conversion_test() ->
    Input = #{
        id => 1,
        user_id => 2,
        first_middle_last => 3,
        a_b_c => 4,
        v2_api => 5,
        address_line_1 => 6,
        item_1_name => 7,
        'user_ID' => 8,
        '_id' => 9,
        '__typename' => 10,
        '_user_id' => 11,
        'type_' => 12,
        'user_id_' => 13,
        '_' => 14,
        '___' => 15,
        'user_über' => 16,
        1 => 17
    },
    Expected = #{
        <<"id">> => 1,
        <<"userId">> => 2,
        <<"firstMiddleLast">> => 3,
        <<"aBC">> => 4,
        <<"v2Api">> => 5,
        <<"addressLine1">> => 6,
        <<"item1Name">> => 7,
        <<"userID">> => 8,
        <<"_id">> => 9,
        <<"__typename">> => 10,
        <<"_userId">> => 11,
        <<"type_">> => 12,
        <<"userId_">> => 13,
        <<"_">> => 14,
        <<"___">> => 15,
        <<"userÜber"/utf8>> => 16,
        <<"1">> => 17
    },
    assert_roundtrip_and_schema(?MODULE, edge_cases_map, Input, Expected),
    assert_roundtrip_and_schema(
        ?MODULE,
        edge_cases_extra_map,
        #{'userId' => 1, 'foo__bar' => 2},
        #{<<"userId">> => 1, <<"fooBar">> => 2}
    ).

openapi_per_type_camel_test() ->
    Resp = spectra_openapi:response_with_body(
        spectra_openapi:response(200, <<"ok">>),
        ?MODULE,
        {type, camel_user, 0}
    ),
    Endpoint = spectra_openapi:add_response(
        spectra_openapi:endpoint(get, <<"/users">>, #{operationId => <<"getUsers">>}),
        Resp
    ),
    {ok, Spec} = spectra_openapi:endpoints_to_openapi(
        #{title => <<"Test">>, version => <<"1.0.0">>},
        [Endpoint],
        [pre_encoded]
    ),
    ?assertMatch(
        #{
            <<"components">> := #{
                <<"schemas">> := #{
                    <<"CamelUser0">> := #{
                        properties := #{<<"userId">> := _, <<"displayName">> := _},
                        required := [<<"userId">>, <<"displayName">>]
                    }
                }
            }
        },
        Spec
    ).

spectra_transform_camel_test() ->
    User = {user_rec, <<"u1">>, <<"Alice">>},
    Json = #{<<"userId">> => <<"u1">>, <<"displayName">> => <<"Alice">>},
    assert_roundtrip_and_schema(field_case_transform_helper, user, User, Json).

discriminator_per_member_camel_test() ->
    CreatedVal = #{event_type => created, user_id => <<"u1">>},
    CreatedJson = #{<<"eventType">> => <<"created">>, <<"userId">> => <<"u1">>},
    assert_roundtrip(?MODULE, disc_field_event, CreatedVal, CreatedJson),
    ?assertMatch(
        #{
            oneOf := [
                #{properties := #{<<"eventType">> := _, <<"userId">> := _}},
                #{properties := #{<<"eventType">> := _, <<"itemId">> := _}}
            ]
        },
        spectra:schema(json_schema, ?MODULE, disc_field_event, [pre_encoded])
    ),
    FieldEndpoint = spectra_openapi:add_response(
        spectra_openapi:endpoint(get, <<"/events">>, #{operationId => <<"getEvents">>}),
        spectra_openapi:response_with_body(
            spectra_openapi:response(200, <<"ok">>), ?MODULE, {type, disc_field_event, 0}
        )
    ),
    {ok, FieldSpec} = spectra_openapi:endpoints_to_openapi(
        #{title => <<"Disc">>, version => <<"1.0.0">>}, [FieldEndpoint], [pre_encoded]
    ),
    ?assertMatch(
        #{
            <<"components">> := #{
                <<"schemas">> := #{
                    <<"DiscCreatedEv0">> := #{
                        properties := #{<<"eventType">> := _, <<"userId">> := _}
                    },
                    <<"DiscDeletedEv0">> := #{
                        properties := #{<<"eventType">> := _, <<"itemId">> := _}
                    },
                    <<"DiscFieldEvent0">> := #{
                        discriminator := #{
                            propertyName := <<"eventType">>,
                            mapping := #{
                                <<"created">> := <<"#/components/schemas/DiscCreatedEv0">>,
                                <<"deleted">> := <<"#/components/schemas/DiscDeletedEv0">>
                            }
                        }
                    }
                }
            }
        },
        FieldSpec
    ),
    RecVal = #disc_rec_a{user_id = <<"u1">>},
    RecJson = #{<<"kind">> => <<"disc_rec_a">>, <<"userId">> => <<"u1">>},
    assert_roundtrip(?MODULE, disc_rec_event, RecVal, RecJson),
    ?assertMatch(
        #{
            oneOf := [
                #{properties := #{<<"kind">> := _, <<"userId">> := _}},
                #{properties := #{<<"kind">> := _, <<"itemId">> := _}}
            ]
        },
        spectra:schema(json_schema, ?MODULE, disc_rec_event, [pre_encoded])
    ),
    RecEndpoint = spectra_openapi:add_response(
        spectra_openapi:endpoint(get, <<"/rec-events">>, #{operationId => <<"getRecEvents">>}),
        spectra_openapi:response_with_body(
            spectra_openapi:response(200, <<"ok">>), ?MODULE, {type, disc_rec_event, 0}
        )
    ),
    {ok, RecSpec} = spectra_openapi:endpoints_to_openapi(
        #{title => <<"DiscRec">>, version => <<"1.0.0">>}, [RecEndpoint], [pre_encoded]
    ),
    ?assertMatch(
        #{
            <<"components">> := #{
                <<"schemas">> := #{
                    <<"DiscRecEvent0DiscRecA">> := #{
                        properties := #{<<"kind">> := _, <<"userId">> := _}
                    },
                    <<"DiscRecEvent0DiscRecB">> := #{
                        properties := #{<<"kind">> := _, <<"itemId">> := _}
                    },
                    <<"DiscRecEvent0">> := #{
                        discriminator := #{
                            propertyName := <<"kind">>,
                            mapping := #{
                                <<"disc_rec_a">> :=
                                    <<"#/components/schemas/DiscRecEvent0DiscRecA">>,
                                <<"disc_rec_b">> :=
                                    <<"#/components/schemas/DiscRecEvent0DiscRecB">>
                            }
                        }
                    }
                }
            }
        },
        RecSpec
    ).

discriminator_alias_site_camel_test() ->
    Val = #{event_type => a, user_id => <<"u1">>},
    Json = #{<<"eventType">> => <<"a">>, <<"userId">> => <<"u1">>},
    assert_roundtrip(?MODULE, disc_union_with_alias_fc, Val, Json),
    ?assertMatch(
        #{
            oneOf := [
                #{properties := #{<<"eventType">> := _, <<"userId">> := _}},
                #{properties := #{<<"eventType">> := _, <<"itemId">> := _}}
            ]
        },
        spectra:schema(json_schema, ?MODULE, disc_union_with_alias_fc, [pre_encoded])
    ),
    Endpoint = spectra_openapi:add_response(
        spectra_openapi:endpoint(get, <<"/alias-disc">>, #{operationId => <<"getAliasDisc">>}),
        spectra_openapi:response_with_body(
            spectra_openapi:response(200, <<"ok">>), ?MODULE, {type, disc_union_with_alias_fc, 0}
        )
    ),
    ?assertError(
        badarg,
        spectra_openapi:endpoints_to_openapi(
            #{title => <<"AliasDisc">>, version => <<"1.0.0">>}, [Endpoint], [pre_encoded]
        )
    ).

discriminator_persistent_cache_field_case_toggle_test_() ->
    with_env(
        [{module_types_cache, persistent}, {field_case, camel}],
        [
            fun() ->
                spectra_module_types:clear(?MODULE),
                try
                    Val = #{event_type => a, user_id => <<"u1">>},
                    Json = #{<<"eventType">> => <<"a">>, <<"userId">> => <<"u1">>},
                    ?assertEqual(
                        {ok, Json},
                        spectra:encode(json, ?MODULE, app_env_disc_field_event, Val, [pre_encoded])
                    ),
                    application:set_env(spectra, field_case, none),
                    ?assertError(
                        badarg,
                        spectra:encode(json, ?MODULE, app_env_disc_field_event, Val, [pre_encoded])
                    ),
                    application:set_env(spectra, field_case, camel),
                    ?assertEqual(
                        {ok, Json},
                        spectra:encode(json, ?MODULE, app_env_disc_field_event, Val, [pre_encoded])
                    )
                after
                    spectra_module_types:clear(?MODULE)
                end
            end
        ]
    ).

%% ---------------------------------------------------------------------------
%% App-env {spectra, [{field_case, camel}]} tests
%% ---------------------------------------------------------------------------

app_env_camel_test_() ->
    with_env(
        [{field_case, camel}],
        [
            fun app_env_transforms_plain_record_and_map/0,
            fun app_env_preserves_non_renamed_and_preexisting_duplicates/0,
            fun app_env_respects_opt_outs/0,
            fun app_env_preserves_field_aliases/0,
            fun app_env_param_none_box_matches_schema/0,
            fun app_env_applies_to_direct_type_info_and_sp_type/0,
            fun app_env_works_with_spectra_transform/0,
            fun app_env_unknown_fields_reject/0,
            fun app_env_elixir_struct_unaffected/0,
            fun app_env_openapi_inline_param_header_and_webhook/0,
            fun app_env_discriminator_field_and_record_name/0,
            fun app_env_deferred_collision_and_rescues/0
        ]
    ).

app_env_transforms_plain_record_and_map() ->
    Rec = #plain_user{user_id = <<"u1">>, display_name = <<"Alice">>},
    RecJson = #{<<"userId">> => <<"u1">>, <<"displayName">> => <<"Alice">>},
    assert_roundtrip_and_schema(?MODULE, {record, plain_user}, Rec, RecJson),
    MapVal = #{first_name => <<"Alice">>, last_name => <<"Smith">>},
    MapJson = #{<<"firstName">> => <<"Alice">>, <<"lastName">> => <<"Smith">>},
    assert_roundtrip_and_schema(?MODULE, base_snake, MapVal, MapJson),
    assert_roundtrip(field_case_remote_a, profile, MapVal, MapJson).

app_env_preserves_non_renamed_and_preexisting_duplicates() ->
    ?assertEqual(
        {ok, #{<<"1">> => 1}},
        spectra:encode(json, ?MODULE, dup_non_renamed, #{1 => 1, '1' => 1}, [pre_encoded])
    ),
    ?assertEqual(
        {ok, #{<<"1">> => 1, <<"userId">> => 2}},
        spectra:encode(
            json,
            ?MODULE,
            dup_with_renamed,
            #{1 => 1, '1' => 1, user_id => 2},
            [pre_encoded]
        )
    ),
    ?assertMatch(
        #{properties := #{<<"1">> := _, <<"userId">> := _}},
        spectra:schema(json_schema, ?MODULE, dup_with_renamed, [pre_encoded])
    ).

app_env_respects_opt_outs() ->
    Rec = #opt_out_rec{user_id = <<"u1">>, display_name = <<"Alice">>},
    SnakeRec = #{<<"user_id">> => <<"u1">>, <<"display_name">> => <<"Alice">>},
    assert_roundtrip_and_schema(?MODULE, {record, opt_out_rec}, Rec, SnakeRec),
    MapVal = #{user_id => <<"u1">>, nested_meta => #{created_at => <<"now">>}},
    SnakeMap = #{<<"user_id">> => <<"u1">>, <<"nested_meta">> => #{<<"created_at">> => <<"now">>}},
    assert_roundtrip_and_schema(?MODULE, opt_out_map, MapVal, SnakeMap),
    assert_roundtrip(?MODULE, opt_out_union, #{user_id => <<"u1">>}, #{<<"user_id">> => <<"u1">>}),
    assert_roundtrip(?MODULE, opt_out_list, [#{item_id => 1}], [#{<<"item_id">> => 1}]),
    PlainUser = #plain_user{user_id = <<"u1">>, display_name = <<"Alice">>},
    assert_roundtrip_and_schema(?MODULE, opt_out_rec_ref, PlainUser, SnakeRec),
    Profile = #{first_name => <<"Alice">>, last_name => <<"Smith">>},
    SnakeProfile = #{<<"first_name">> => <<"Alice">>, <<"last_name">> => <<"Smith">>},
    assert_roundtrip(?MODULE, opt_out_remote_ref, Profile, SnakeProfile),
    assert_roundtrip_and_schema(field_case_remote_a, opted_out, Profile, SnakeProfile).

app_env_preserves_field_aliases() ->
    Profile = #{first_name => <<"Alice">>, last_name => <<"Smith">>},
    assert_roundtrip_and_schema(
        field_case_remote_a,
        aliased_profile,
        Profile,
        #{<<"first">> => <<"Alice">>, <<"lastName">> => <<"Smith">>}
    ),
    SelfAliasVal = #{user_id => <<"u1">>, display_name => <<"Alice">>, keep_snake => <<"stay">>},
    assert_roundtrip_and_schema(
        ?MODULE,
        camel_with_aliases,
        SelfAliasVal,
        #{<<"userId">> => <<"u1">>, <<"name">> => <<"Alice">>, <<"keep_snake">> => <<"stay">>}
    ).

app_env_param_none_box_matches_schema() ->
    ParamVal = #box{payload = #{inner_key => 1}, box_id = 5},
    ParamJson = #{<<"payload">> => #{<<"innerKey">> => 1}, <<"box_id">> => 5},
    assert_roundtrip_and_schema(?MODULE, use_param_none_box, ParamVal, ParamJson),
    ?assertMatch(
        #{properties := #{<<"payload">> := #{properties := #{<<"innerKey">> := _}}}},
        spectra:schema(json_schema, ?MODULE, use_param_none_box, [pre_encoded])
    ).

app_env_applies_to_direct_type_info_and_sp_type() ->
    TypeInfo = spectra_abstract_code:types_in_module(?MODULE),
    Rec = #plain_user{user_id = <<"u1">>, display_name = <<"Alice">>},
    assert_roundtrip_and_schema(
        TypeInfo, {record, plain_user}, Rec, #{
            <<"userId">> => <<"u1">>, <<"displayName">> => <<"Alice">>
        }
    ),
    SpType = spectra_type_info:get_type(TypeInfo, base_snake, 0),
    assert_roundtrip_and_schema(
        TypeInfo,
        SpType,
        #{first_name => <<"A">>, last_name => <<"B">>},
        #{<<"firstName">> => <<"A">>, <<"lastName">> => <<"B">>}
    ).

app_env_works_with_spectra_transform() ->
    User = {user_rec, <<"u1">>, <<"Alice">>},
    assert_roundtrip_and_schema(
        field_case_transform_helper,
        opted_out_user,
        User,
        #{<<"user_id">> => <<"u1">>, <<"display_name">> => <<"Alice">>}
    ),
    assert_roundtrip_and_schema(
        field_case_transform_helper,
        user,
        User,
        #{<<"userId">> => <<"u1">>, <<"displayName">> => <<"Alice">>}
    ).

app_env_unknown_fields_reject() ->
    application:set_env(spectra, unknown_fields, reject),
    try
        ?assertMatch(
            {error, [#sp_error{type = unknown_field, location = [<<"user_id">>]}]},
            spectra:decode(
                json,
                ?MODULE,
                {record, plain_user},
                #{<<"userId">> => <<"u1">>, <<"displayName">> => <<"A">>, <<"user_id">> => <<"x">>},
                [pre_decoded]
            )
        )
    after
        application:unset_env(spectra, unknown_fields)
    end.

app_env_elixir_struct_unaffected() ->
    ?SKIP_IF_NO_ELIXIR(begin
        TypeInfo = spectra_abstract_code:types_in_module(elixir_test_user_struct_types),
        StructType = spectra_type_info:get_type(TypeInfo, t, 0),
        Struct = maps:merge(
            'Elixir.TestUserStruct':'__struct__'(),
            #{name => <<"Alice">>, age => 30, email => <<"a@b">>}
        ),
        Json = #{
            <<"name">> => <<"Alice">>, <<"age">> => 30, <<"email">> => <<"a@b">>, <<"score">> => 100
        },
        assert_roundtrip(TypeInfo, StructType, Struct, Json)
    end).

app_env_openapi_inline_param_header_and_webhook() ->
    TypeInfo = spectra_abstract_code:types_in_module(?MODULE),
    InlineType = spectra_type_info:get_type(TypeInfo, base_snake, 0),
    MetaType = spectra_type_info:get_type(TypeInfo, inner_snake_type, 0),
    Req = spectra_openapi:with_request_body(
        spectra_openapi:with_parameter(
            spectra_openapi:endpoint(post, <<"/users">>, #{operationId => <<"createUser">>}),
            ?MODULE,
            #{name => <<"filter">>, in => query, required => false, schema => MetaType}
        ),
        ?MODULE,
        InlineType
    ),
    Endpoint = spectra_openapi:add_response(
        Req,
        spectra_openapi:response_with_header(
            spectra_openapi:response_with_body(
                spectra_openapi:response(200, <<"ok">>),
                ?MODULE,
                {record, plain_user}
            ),
            <<"X-Meta">>,
            ?MODULE,
            #{schema => MetaType}
        )
    ),
    Webhook = spectra_openapi:add_response(
        spectra_openapi:with_request_body(
            spectra_openapi:webhook(<<"userCreated">>, post),
            ?MODULE,
            InlineType
        ),
        spectra_openapi:response(204, <<"Ack">>)
    ),
    {ok, Spec} = spectra_openapi:to_openapi(
        #{
            title => <<"API">>,
            version => <<"1.0.0">>,
            terms_of_service => <<"https://example.com">>
        },
        [Endpoint],
        [Webhook],
        [pre_encoded]
    ),
    ?assertMatch(
        #{
            <<"info">> := #{<<"termsOfService">> := <<"https://example.com">>},
            <<"paths">> := #{
                <<"/users">> := #{
                    <<"post">> := #{
                        <<"operationId">> := <<"createUser">>,
                        <<"parameters">> := [
                            #{<<"schema">> := #{properties := #{<<"innerSnake">> := _}}}
                        ],
                        <<"requestBody">> := #{
                            <<"content">> := #{
                                <<"application/json">> := #{
                                    <<"schema">> := #{
                                        properties := #{<<"firstName">> := _, <<"lastName">> := _}
                                    }
                                }
                            }
                        },
                        <<"responses">> := #{
                            <<"200">> := #{
                                <<"headers">> := #{
                                    <<"X-Meta">> := #{
                                        <<"schema">> := #{properties := #{<<"innerSnake">> := _}}
                                    }
                                }
                            }
                        }
                    }
                }
            },
            <<"webhooks">> := #{
                <<"userCreated">> := #{
                    <<"post">> := #{
                        <<"requestBody">> := #{
                            <<"content">> := #{
                                <<"application/json">> := #{
                                    <<"schema">> := #{
                                        properties := #{<<"firstName">> := _, <<"lastName">> := _}
                                    }
                                }
                            }
                        }
                    }
                }
            },
            <<"components">> := #{
                <<"schemas">> := #{
                    <<"PlainUser">> := #{
                        properties := #{<<"userId">> := _, <<"displayName">> := _},
                        required := [<<"userId">>, <<"displayName">>]
                    }
                }
            }
        },
        Spec
    ).

app_env_discriminator_field_and_record_name() ->
    FieldVal = #{event_type => a, user_id => <<"u1">>},
    FieldJson = #{<<"eventType">> => <<"a">>, <<"userId">> => <<"u1">>},
    assert_roundtrip(?MODULE, app_env_disc_field_event, FieldVal, FieldJson),
    ?assertMatch(
        #{
            oneOf := [
                #{properties := #{<<"eventType">> := _, <<"userId">> := _}},
                #{properties := #{<<"eventType">> := _, <<"itemId">> := _}}
            ]
        },
        spectra:schema(json_schema, ?MODULE, app_env_disc_field_event, [pre_encoded])
    ),
    FieldEndpoint = spectra_openapi:add_response(
        spectra_openapi:endpoint(get, <<"/app-events">>, #{operationId => <<"getAppEvents">>}),
        spectra_openapi:response_with_body(
            spectra_openapi:response(200, <<"ok">>), ?MODULE, {type, app_env_disc_field_event, 0}
        )
    ),
    {ok, FieldSpec} = spectra_openapi:endpoints_to_openapi(
        #{title => <<"AppDisc">>, version => <<"1.0.0">>}, [FieldEndpoint], [pre_encoded]
    ),
    ?assertMatch(
        #{
            <<"components">> := #{
                <<"schemas">> := #{
                    <<"RawDiscA0">> := #{properties := #{<<"eventType">> := _, <<"userId">> := _}},
                    <<"RawDiscB0">> := #{properties := #{<<"eventType">> := _, <<"itemId">> := _}},
                    <<"AppEnvDiscFieldEvent0">> := #{
                        discriminator := #{propertyName := <<"eventType">>}
                    }
                }
            }
        },
        FieldSpec
    ),
    RecVal = #plain_disc_a{user_id = <<"u1">>},
    RecJson = #{<<"kind">> => <<"plain_disc_a">>, <<"userId">> => <<"u1">>},
    assert_roundtrip(?MODULE, app_env_disc_rec_event, RecVal, RecJson),
    ?assertMatch(
        #{
            oneOf := [
                #{properties := #{<<"kind">> := _, <<"userId">> := _}},
                #{properties := #{<<"kind">> := _, <<"itemId">> := _}}
            ]
        },
        spectra:schema(json_schema, ?MODULE, app_env_disc_rec_event, [pre_encoded])
    ),
    RecEndpoint = spectra_openapi:add_response(
        spectra_openapi:endpoint(get, <<"/app-rec">>, #{operationId => <<"getAppRec">>}),
        spectra_openapi:response_with_body(
            spectra_openapi:response(200, <<"ok">>), ?MODULE, {type, app_env_disc_rec_event, 0}
        )
    ),
    {ok, RecSpec} = spectra_openapi:endpoints_to_openapi(
        #{title => <<"AppDiscRec">>, version => <<"1.0.0">>}, [RecEndpoint], [pre_encoded]
    ),
    ?assertMatch(
        #{
            <<"components">> := #{
                <<"schemas">> := #{
                    <<"AppEnvDiscRecEvent0PlainDiscA">> := #{
                        properties := #{<<"kind">> := _, <<"userId">> := _}
                    },
                    <<"AppEnvDiscRecEvent0PlainDiscB">> := #{
                        properties := #{<<"kind">> := _, <<"itemId">> := _}
                    },
                    <<"AppEnvDiscRecEvent0">> := #{
                        discriminator := #{propertyName := <<"kind">>}
                    }
                }
            }
        },
        RecSpec
    ).

app_env_deferred_collision_and_rescues() ->
    Code =
        "-module(fc_deferred_collision_mod).\n"
        "-compile([nowarn_unused_type, nowarn_unused_record]).\n"
        "-export_type([ok_t/0, bad_map/0, bad_rec/0, rescue_none/0, rescue_only/0, rescue_alias/0, rescue_rec_only/0]).\n"
        "-type ok_t() :: #{user_id := binary()}.\n"
        "-type bad_map() :: #{foo_bar := binary(), 'fooBar' := binary()}.\n"
        "-record(bad_rec, {foo_bar :: binary(), 'fooBar' = <<\"x\">> :: binary()}).\n"
        "-type bad_rec() :: #bad_rec{}.\n"
        "-spectra(#{field_case => none}).\n"
        "-type rescue_none() :: bad_map().\n"
        "-spectra(#{only => [foo_bar]}).\n"
        "-type rescue_only() :: bad_map().\n"
        "-spectra(#{field_aliases => #{foo_bar => <<\"fb\">>}}).\n"
        "-type rescue_alias() :: bad_map().\n"
        "-spectra(#{only => [foo_bar]}).\n"
        "-type rescue_rec_only() :: #bad_rec{}.\n",
    with_compiled_module(fc_deferred_collision_mod, Code, fun(TempFile) ->
        TypeInfo = spectra_abstract_code:types_in_module_path(TempFile),
        assert_roundtrip_and_schema(
            TypeInfo, ok_t, #{user_id => <<"u1">>}, #{<<"userId">> => <<"u1">>}
        ),
        lists:foreach(
            fun(Fun) ->
                ?assertError(
                    {invalid_spectra_field, field_case, {duplicate_json_name, <<"fooBar">>}},
                    Fun()
                )
            end,
            [
                fun() -> spectra:encode(json, TypeInfo, bad_map, not_a_map, [pre_encoded]) end,
                fun() -> spectra:decode(json, TypeInfo, bad_map, not_a_map, [pre_decoded]) end,
                fun() -> spectra:schema(json_schema, TypeInfo, bad_map, [pre_encoded]) end,
                fun() -> spectra:encode(json, TypeInfo, bad_rec, not_a_record, [pre_encoded]) end,
                fun() -> spectra:decode(json, TypeInfo, bad_rec, #{}, [pre_decoded]) end,
                fun() -> spectra:schema(json_schema, TypeInfo, bad_rec, [pre_encoded]) end
            ]
        ),
        assert_roundtrip_and_schema(
            TypeInfo,
            rescue_none,
            #{foo_bar => <<"1">>, 'fooBar' => <<"2">>},
            #{<<"foo_bar">> => <<"1">>, <<"fooBar">> => <<"2">>}
        ),
        ?assertEqual(
            {ok, #{<<"fooBar">> => <<"1">>}},
            spectra:encode(
                json, TypeInfo, rescue_only, #{foo_bar => <<"1">>, 'fooBar' => <<"2">>}, [
                    pre_encoded
                ]
            )
        ),
        ?assertEqual(
            {ok, #{foo_bar => <<"1">>}},
            spectra:decode(json, TypeInfo, rescue_only, #{<<"fooBar">> => <<"1">>}, [pre_decoded])
        ),
        ?assertMatch(
            #{properties := #{<<"fooBar">> := _}},
            spectra:schema(json_schema, TypeInfo, rescue_only, [pre_encoded])
        ),
        assert_roundtrip_and_schema(
            TypeInfo,
            rescue_alias,
            #{foo_bar => <<"1">>, 'fooBar' => <<"2">>},
            #{<<"fb">> => <<"1">>, <<"fooBar">> => <<"2">>}
        ),
        ?assertEqual(
            {ok, #{<<"fooBar">> => <<"1">>}},
            spectra:encode(
                json, TypeInfo, rescue_rec_only, {bad_rec, <<"1">>, <<"2">>}, [pre_encoded]
            )
        ),
        ?assertEqual(
            {ok, {bad_rec, <<"1">>, <<"x">>}},
            spectra:decode(
                json, TypeInfo, rescue_rec_only, #{<<"fooBar">> => <<"1">>}, [pre_decoded]
            )
        )
    end).

%% ---------------------------------------------------------------------------
%% Cache behavior tests
%% ---------------------------------------------------------------------------

persistent_cache_test_() ->
    with_env(
        [{module_types_cache, persistent}, {field_case, none}],
        [
            fun() ->
                spectra_module_types:clear(field_case_cache_helper),
                field_case_cache_helper:reset_count(),
                User = {user_rec, <<"u1">>, <<"A">>},
                ?assertEqual(
                    {ok, #{<<"user_id">> => <<"u1">>, <<"display_name">> => <<"A">>}},
                    spectra:encode(json, field_case_cache_helper, user, User, [pre_encoded])
                ),
                ?assertEqual(1, field_case_cache_helper:fetch_count()),
                ?assertEqual(
                    {ok, #{<<"user_id">> => <<"u1">>, <<"display_name">> => <<"A">>}},
                    spectra:encode(json, field_case_cache_helper, user, User, [pre_encoded])
                ),
                ?assertEqual(1, field_case_cache_helper:fetch_count()),

                application:set_env(spectra, field_case, camel),
                ?assertEqual(
                    {ok, #{<<"userId">> => <<"u1">>, <<"displayName">> => <<"A">>}},
                    spectra:encode(json, field_case_cache_helper, user, User, [pre_encoded])
                ),
                ?assertEqual(2, field_case_cache_helper:fetch_count()),
                ?assertEqual(
                    {ok, #{<<"userId">> => <<"u1">>, <<"displayName">> => <<"A">>}},
                    spectra:encode(json, field_case_cache_helper, user, User, [pre_encoded])
                ),
                ?assertEqual(2, field_case_cache_helper:fetch_count()),

                application:set_env(spectra, field_case, none),
                ?assertEqual(
                    {ok, #{<<"user_id">> => <<"u1">>, <<"display_name">> => <<"A">>}},
                    spectra:encode(json, field_case_cache_helper, user, User, [pre_encoded])
                ),
                ?assertEqual(3, field_case_cache_helper:fetch_count())
            end
        ]
    ).

local_cache_test_() ->
    with_env(
        [{module_types_cache, local}, {field_case, none}],
        [
            fun() ->
                field_case_cache_helper:reset_count(),
                User = {user_rec, <<"u1">>, <<"A">>},
                Pair = #{first_user => User, second_user => User},
                SnakeUser = #{<<"user_id">> => <<"u1">>, <<"display_name">> => <<"A">>},
                CamelUser = #{<<"userId">> => <<"u1">>, <<"displayName">> => <<"A">>},
                ?assertEqual(
                    {ok, #{<<"first_user">> => SnakeUser, <<"second_user">> => SnakeUser}},
                    spectra:encode(json, field_case_cache_helper, pair, Pair, [pre_encoded])
                ),
                ?assertEqual(1, field_case_cache_helper:fetch_count()),
                application:set_env(spectra, field_case, camel),
                ?assertEqual(
                    {ok, #{<<"firstUser">> => CamelUser, <<"secondUser">> => CamelUser}},
                    spectra:encode(json, field_case_cache_helper, pair, Pair, [pre_encoded])
                ),
                ?assertEqual(2, field_case_cache_helper:fetch_count())
            end
        ]
    ).

none_cache_test_() ->
    with_env(
        [{module_types_cache, none}, {field_case, camel}],
        [
            fun() ->
                User = {user_rec, <<"u1">>, <<"A">>},
                ?assertEqual(
                    {ok, #{<<"userId">> => <<"u1">>, <<"displayName">> => <<"A">>}},
                    spectra:encode(json, field_case_cache_helper, user, User, [pre_encoded])
                )
            end
        ]
    ).

invalid_app_env_test_() ->
    with_env(
        [{field_case, pascal}],
        [
            fun() ->
                ?assertError(
                    {invalid_config, field_case, pascal},
                    spectra:get_config()
                )
            end
        ]
    ).

%% ---------------------------------------------------------------------------
%% Negative / error tests
%% ---------------------------------------------------------------------------

invalid_field_case_value_test() ->
    Code =
        "-module(bad_field_case_val).\n"
        "-compile(nowarn_unused_type).\n"
        "-spectra(#{field_case => pascal}).\n"
        "-type t() :: #{user_id := binary()}.\n",
    ?assertError(
        {invalid_spectra_field, field_case, pascal},
        compile_and_extract(bad_field_case_val, Code)
    ),
    CodeBin =
        "-module(bad_field_case_bin).\n"
        "-compile(nowarn_unused_type).\n"
        "-spectra(#{field_case => <<\"camel\">>}).\n"
        "-type t() :: #{user_id := binary()}.\n",
    ?assertError(
        {invalid_spectra_field, field_case, <<"camel">>},
        compile_and_extract(bad_field_case_bin, CodeBin)
    ).

field_case_on_spec_errors_test() ->
    Code =
        "-module(bad_field_case_spec).\n"
        "-spectra(#{field_case => camel}).\n"
        "-spec f(integer()) -> integer().\n"
        "f(X) -> X.\n",
    ?assertError(
        {invalid_spectra_field, field_case, camel},
        compile_and_extract(bad_field_case_spec, Code)
    ).

duplicate_json_name_from_field_case_test() ->
    MapCode =
        "-module(bad_fc_dup_map).\n"
        "-compile(nowarn_unused_type).\n"
        "-spectra(#{field_case => camel}).\n"
        "-type t() :: #{foo_bar := binary(), 'fooBar' := binary()}.\n",
    ?assertError(
        {invalid_spectra_field, field_case, {duplicate_json_name, <<"fooBar">>}},
        compile_and_extract(bad_fc_dup_map, MapCode)
    ),
    RecCode =
        "-module(bad_fc_dup_rec).\n"
        "-compile(nowarn_unused_record).\n"
        "-spectra(#{field_case => camel}).\n"
        "-record(r, {foo_bar :: binary(), 'fooBar' :: binary()}).\n",
    ?assertError(
        {invalid_spectra_field, field_case, {duplicate_json_name, <<"fooBar">>}},
        compile_and_extract(bad_fc_dup_rec, RecCode)
    ),
    UnderscoreCode =
        "-module(bad_fc_dup_underscore).\n"
        "-compile(nowarn_unused_type).\n"
        "-spectra(#{field_case => camel}).\n"
        "-type t() :: #{foo_bar := binary(), foo__bar := binary()}.\n",
    ?assertError(
        {invalid_spectra_field, field_case, {duplicate_json_name, <<"fooBar">>}},
        compile_and_extract(bad_fc_dup_underscore, UnderscoreCode)
    ).

duplicate_json_name_attribution_test() ->
    AliasCollisionCode =
        "-module(bad_fc_alias_dup).\n"
        "-compile(nowarn_unused_type).\n"
        "-spectra(#{field_case => camel, field_aliases => #{first_name => <<\"userId\">>}}).\n"
        "-type t() :: #{first_name := binary(), user_id := binary()}.\n",
    ?assertError(
        {invalid_spectra_field, field_aliases, {duplicate_json_name, <<"userId">>}},
        compile_and_extract(bad_fc_alias_dup, AliasCollisionCode)
    ),
    UnrelatedAliasCode =
        "-module(bad_fc_unrelated_alias_dup).\n"
        "-compile(nowarn_unused_type).\n"
        "-spectra(#{field_case => camel, field_aliases => #{other => <<\"o\">>}}).\n"
        "-type t() :: #{other := binary(), foo_bar := binary(), 'fooBar' := binary()}.\n",
    ?assertError(
        {invalid_spectra_field, field_case, {duplicate_json_name, <<"fooBar">>}},
        compile_and_extract(bad_fc_unrelated_alias_dup, UnrelatedAliasCode)
    ),
    AliasOnlyDupCode =
        "-module(bad_alias_only_preexisting_dup).\n"
        "-compile(nowarn_unused_type).\n"
        "-spectra(#{field_aliases => #{other => <<\"o\">>}}).\n"
        "-type t() :: #{1 := integer(), '1' := integer(), other := binary()}.\n",
    ?assertError(
        {invalid_spectra_field, field_aliases, {duplicate_json_name, <<"1">>}},
        compile_and_extract(bad_alias_only_preexisting_dup, AliasOnlyDupCode)
    ).
