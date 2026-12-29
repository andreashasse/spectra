-module(native_record_types).

-export([make_hidden/1, make_defaults/2]).

-export_record([point, shape]).

-record #point{x :: integer(), y = 0 :: integer()}.
-record #shape{name :: binary(), origin :: #point{}, tags = [] :: [atom()]}.
-record #hidden{a :: integer()}.
-record #defaults{
    x :: integer(),
    sum = 2 * 20 + 1 :: integer(),
    product = 1.5 * 2 :: float(),
    negated = not true :: boolean(),
    none :: integer()
}.

-type point() :: #point{}.
-type shape() :: #shape{}.
-type maybe_point() :: #point{} | undefined.
-type any_record() :: record().
-spectra(#{only => [x]}).
-type only_x() :: #defaults{}.

-export_type([point/0, shape/0, maybe_point/0, any_record/0, only_x/0]).

make_hidden(A) ->
    #hidden{a = A}.

make_defaults(X, None) ->
    #defaults{x = X, none = None}.
