-module(nominal_test).

-include_lib("eunit/include/eunit.hrl").

-include("../include/spectra_internal.hrl").

-compile(nowarn_unused_type).

%% Regular type (not nominal)
-type user_id() :: pos_integer().

%% Use -nominal for OTP 28+, -type for older versions
-if(?OTP_RELEASE >= 28).
-nominal person() :: #{id := user_id(), name => binary(), age => pos_integer()}.
-else.
-type person() :: #{id := user_id(), name => binary(), age => pos_integer()}.
-endif.

-record(my_rec, {id :: user_id(), data}).

-if(?OTP_RELEASE >= 28).
-nominal my_rec_t() :: #my_rec{data :: person()}.
-else.
-type my_rec_t() :: #my_rec{data :: person()}.
-endif.

-export_type([user_id/0, person/0, my_rec_t/0]).

simple_test() ->
    TypeInfo = spectra_abstract_code:types_in_module(?MODULE),

    UserIdType = spectra_type_info:get_type(TypeInfo, user_id, 0),
    ?assertMatch(#sp_simple_type{type = pos_integer}, UserIdType),

    PersonType = spectra_type_info:get_type(TypeInfo, person, 0),
    ?assertMatch(
        #sp_map{
            fields =
                [
                    #literal_map_field{
                        kind = exact,
                        name = id,
                        binary_name = <<"id">>,
                        val_type = #sp_user_type_ref{type_name = user_id, variables = []}
                    },
                    #literal_map_field{
                        kind = assoc,
                        name = name,
                        binary_name = <<"name">>,
                        val_type = #sp_simple_type{type = binary}
                    },
                    #literal_map_field{
                        kind = assoc,
                        name = age,
                        binary_name = <<"age">>,
                        val_type = #sp_simple_type{type = pos_integer}
                    }
                ]
        },
        PersonType
    ),
    Person = #{id => 1, name => <<"John">>, age => 42},
    ?assertEqual(
        {ok, #{<<"id">> => 1, <<"name">> => <<"John">>, <<"age">> => 42}},
        spectra:encode(json, ?MODULE, {type, person, 0}, Person, [pre_encoded])
    ),
    ?assertEqual(
        {ok, Person},
        spectra:decode(
            json,
            ?MODULE,
            {type, person, 0},
            #{<<"id">> => 1, <<"name">> => <<"John">>, <<"age">> => 42},
            [pre_decoded]
        )
    ),

    {ok, MyRecRecord} = spectra_type_info:find_record(TypeInfo, my_rec),
    ?assertEqual(
        #sp_rec{
            name = my_rec,
            fields =
                [
                    #sp_rec_field{
                        name = id,
                        binary_name = <<"id">>,
                        type = #sp_user_type_ref{type_name = user_id, variables = [], arity = 0},
                        missing = none
                    },
                    #sp_rec_field{
                        name = data,
                        binary_name = <<"data">>,
                        type = #sp_simple_type{type = term},
                        missing = none
                    }
                ],
            arity = 3,
            meta = #{name => {record, my_rec}}
        },
        MyRecRecord
    ),
    MyRecTType = spectra_type_info:get_type(TypeInfo, my_rec_t, 0),
    ?assertMatch(
        #sp_rec_ref{
            record_name = my_rec,
            field_types =
                [{data, #sp_user_type_ref{type_name = person, variables = []}}]
        },
        MyRecTType
    ),

    ?assertEqual(
        {ok, #{
            <<"id">> => 1, <<"data">> => #{<<"id">> => 2, <<"name">> => <<"John">>, <<"age">> => 42}
        }},
        spectra:encode(
            json,
            ?MODULE,
            {type, my_rec_t, 0},
            #my_rec{id = 1, data = #{id => 2, name => <<"John">>, age => 42}},
            [pre_encoded]
        )
    ),
    ?assertEqual(
        {ok, #my_rec{id = 1, data = #{id => 2, name => <<"John">>, age => 42}}},
        spectra:decode(
            json,
            ?MODULE,
            {type, my_rec_t, 0},
            #{
                <<"id">> => 1,
                <<"data">> =>
                    #{<<"id">> => 2, <<"name">> => <<"John">>, <<"age">> => 42}
            },
            [pre_decoded]
        )
    ).
