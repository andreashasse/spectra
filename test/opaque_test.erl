-module(opaque_test).

-include_lib("eunit/include/eunit.hrl").

-include("../include/spectra_internal.hrl").

-compile(nowarn_unused_type).

-opaque person() :: #{name => binary(), age => pos_integer()}.

-record(my_rec, {id :: integer(), data}).

-opaque my_rec_t() :: #my_rec{data :: person()}.

-export_type([person/0, my_rec_t/0]).

simple_test() ->
    TypeInfo = spectra_abstract_code:types_in_module(?MODULE),

    %% Normal opaque type
    PersonType = spectra_type_info:get_type(TypeInfo, person, 0),
    ?assertMatch(
        #sp_map{
            fields =
                [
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
    Person = #{name => <<"John">>, age => 42},
    ?assertEqual(
        {ok, #{<<"name">> => <<"John">>, <<"age">> => 42}},
        spectra:encode(json, ?MODULE, {type, person, 0}, Person, [pre_encoded])
    ),
    ?assertEqual(
        {ok, Person},
        spectra:decode(
            json, ?MODULE, {type, person, 0}, #{<<"name">> => <<"John">>, <<"age">> => 42}, [
                pre_decoded
            ]
        )
    ),

    %% Opaque record type
    {ok, MyRecRecord} = spectra_type_info:find_record(TypeInfo, my_rec),
    ?assertEqual(
        #sp_rec{
            name = my_rec,
            fields =
                [
                    #sp_rec_field{
                        name = id,
                        binary_name = <<"id">>,
                        type = #sp_simple_type{type = integer},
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
        {ok, #{<<"id">> => 1, <<"data">> => #{<<"name">> => <<"John">>, <<"age">> => 42}}},
        spectra:encode(
            json,
            ?MODULE,
            {type, my_rec_t, 0},
            #my_rec{id = 1, data = #{name => <<"John">>, age => 42}},
            [pre_encoded]
        )
    ),
    ?assertEqual(
        {ok, #my_rec{id = 1, data = #{name => <<"John">>, age => 42}}},
        spectra:decode(
            json,
            ?MODULE,
            {type, my_rec_t, 0},
            #{
                <<"id">> => 1,
                <<"data">> =>
                    #{<<"name">> => <<"John">>, <<"age">> => 42}
            },
            [pre_decoded]
        )
    ).
