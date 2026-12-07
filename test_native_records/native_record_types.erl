-module(native_record_types).

-export([make_hidden/1]).

-export_record([point, shape]).

-record #point{x :: integer(), y = 0 :: integer()}.
-record #shape{name :: binary(), origin :: #point{}, tags = [] :: [atom()]}.
-record #hidden{a :: integer()}.

-type point() :: #point{}.
-type shape() :: #shape{}.
-type maybe_point() :: #point{} | undefined.
-type any_record() :: record().

-export_type([point/0, shape/0, maybe_point/0, any_record/0]).

make_hidden(A) ->
    #hidden{a = A}.
