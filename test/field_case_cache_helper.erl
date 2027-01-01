-module(field_case_cache_helper).

-export(['__spectra_type_info__'/0, fetch_count/0, reset_count/0]).
-export_type([user/0, pair/0]).

-record(user_rec, {user_id :: binary(), display_name :: binary()}).
-type user() :: #user_rec{}.
-type pair() :: #{
    first_user := field_case_cache_helper:user(),
    second_user := field_case_cache_helper:user()
}.

'__spectra_type_info__'() ->
    Count = fetch_count(),
    erlang:put({?MODULE, fetch_count}, Count + 1),
    spectra_abstract_code:types_in_module(?MODULE).

fetch_count() ->
    case erlang:get({?MODULE, fetch_count}) of
        undefined -> 0;
        N -> N
    end.

reset_count() ->
    erlang:erase({?MODULE, fetch_count}),
    ok.
