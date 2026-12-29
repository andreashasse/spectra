-module(same_type_name_test).

-include_lib("eunit/include/eunit.hrl").

-include("../include/spectra.hrl").
-include("../include/spectra_internal.hrl").

-type map_result() :: result(#{atom() => integer()}).
%-type map_result_2() :: result(#{atom() => integer()}, atom()).
-type result(OkType) :: OkType | error.

%-type result(OkType, ErrorType) :: OkType | ErrorType.

type_in_form_test() ->
    TypeInfo = spectra_abstract_code:types_in_module(?MODULE),
    MapResultType = spectra_type_info:get_type(TypeInfo, map_result, 0),
    ?assertMatch(
        #sp_user_type_ref{
            type_name = result,
            variables =
                [
                    #sp_map{
                        fields =
                            [
                                #typed_map_field{
                                    kind = assoc,
                                    key_type = #sp_simple_type{type = atom},
                                    val_type = #sp_simple_type{type = integer}
                                }
                            ]
                    }
                ]
        },
        MapResultType
    ),
    ResultType = spectra_type_info:get_type(TypeInfo, result, 1),
    ?assertMatch(
        #sp_type_with_variables{
            type =
                #sp_union{
                    types =
                        [
                            #sp_var{name = 'OkType'},
                            #sp_literal{value = error, binary_value = <<"error">>}
                        ]
                },
            vars = ['OkType']
        },
        ResultType
    ).

map1_to_json_test() ->
    ?assertEqual({ok, #{a1 => 1}}, to_json_result_1(#{a1 => 1})),
    ?assertEqual({ok, <<"error">>}, to_json_result_1(error)).

map1_from_json_test() ->
    ?assertEqual({ok, #{a1 => 1}}, from_json_result_1(#{a1 => 1})),
    ?assertEqual({ok, error}, from_json_result_1(<<"error">>)).

map1_to_json_bad_test() ->
    TypeInfo = spectra_abstract_code:types_in_module(?MODULE),
    #sp_user_type_ref{type_name = result, variables = [OkType]} =
        spectra_type_info:get_type(TypeInfo, map_result, 0),
    #sp_type_with_variables{
        type = #sp_union{types = [_UnionType1, UnionType2]}, meta = ResultMeta
    } =
        spectra_type_info:get_type(TypeInfo, result, 1),
    % _UnionType1 is OkType (var), UnionType2 is error literal
    MapType = OkType,
    ErrorLiteral = UnionType2,
    UnionType = #sp_union{types = [MapType, ErrorLiteral], meta = ResultMeta},
    ?assertEqual(
        {error, [
            sp_error:no_match(
                UnionType,
                #{a1 => hej},
                [
                    {
                        MapType,
                        [
                            sp_error:append_location(
                                sp_error:type_mismatch(#sp_simple_type{type = integer}, hej),
                                a1
                            )
                        ]
                    },
                    {ErrorLiteral, [sp_error:type_mismatch(ErrorLiteral, #{a1 => hej})]}
                ]
            )
        ]},
        to_json_result_1(#{a1 => hej})
    ),
    ?assertEqual(
        {error, [
            sp_error:no_match(
                UnionType,
                pelle,
                [
                    {MapType, [sp_error:type_mismatch(MapType, pelle)]},
                    {ErrorLiteral, [sp_error:type_mismatch(ErrorLiteral, pelle)]}
                ]
            )
        ]},
        to_json_result_1(pelle)
    ).

map1_from_json_bad_test() ->
    TypeInfo = spectra_abstract_code:types_in_module(?MODULE),
    #sp_user_type_ref{type_name = result, variables = [OkType]} =
        spectra_type_info:get_type(TypeInfo, map_result, 0),
    #sp_type_with_variables{
        type = #sp_union{types = [_UnionType1, UnionType2]}, meta = ResultMeta
    } =
        spectra_type_info:get_type(TypeInfo, result, 1),
    % _UnionType1 is OkType (var), UnionType2 is error literal
    MapType = OkType,
    ErrorLiteral = UnionType2,
    UnionType = #sp_union{types = [MapType, ErrorLiteral], meta = ResultMeta},
    ?assertEqual(
        {error, [
            sp_error:no_match(
                UnionType,
                #{a1 => hej},
                [
                    {
                        MapType,
                        [
                            sp_error:append_location(
                                sp_error:type_mismatch(#sp_simple_type{type = integer}, hej),
                                a1
                            )
                        ]
                    },
                    {ErrorLiteral, [sp_error:type_mismatch(ErrorLiteral, #{a1 => hej})]}
                ]
            )
        ]},
        from_json_result_1(#{a1 => hej})
    ),
    ?assertEqual(
        {error, [
            sp_error:no_match(
                UnionType,
                pelle,
                [
                    {MapType, [sp_error:type_mismatch(MapType, pelle)]},
                    {ErrorLiteral, [sp_error:type_mismatch(ErrorLiteral, pelle)]}
                ]
            )
        ]},
        from_json_result_1(pelle)
    ).

-spec from_json_result_1(term()) -> map_result().
from_json_result_1(Data) ->
    spectra:decode(json, ?MODULE, {type, map_result, 0}, Data, [pre_decoded]).

-spec to_json_result_1(map_result()) -> json:encode_value().
to_json_result_1(Data) ->
    spectra:encode(json, ?MODULE, {type, map_result, 0}, Data, [pre_encoded]).
