-module(native_record_consumer).

-export_record([line, point]).

-record #line{from :: #native_record_types:point{}, to :: #native_record_types:point{}}.
%% Same name as native_record_types' point, different module.
-record #point{x :: integer(), y :: integer()}.

-type line() :: #line{}.
-type remote_point() :: #native_record_types:point{}.
-type points() :: [#native_record_types:point{}].
-type boxed_point() :: parameterized_remote_helper:list_wrapper(#point{}).
-type boxed_remote_point() :: parameterized_remote_helper:list_wrapper(#native_record_types:point{}).
-type by_token() :: #{#native_record_codec:token{} => integer()}.
-type by_point() :: #{#native_record_types:point{} => integer()}.

-export_type([
    line/0,
    remote_point/0,
    points/0,
    boxed_point/0,
    boxed_remote_point/0,
    by_token/0,
    by_point/0
]).
