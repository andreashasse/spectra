-module(native_record_consumer).

-export_record([line, point]).

-record #line{from :: #native_record_types:point{}, to :: #native_record_types:point{}}.
%% Same name as native_record_types' point, different module.
-record #point{x :: integer(), y :: integer()}.

-type line() :: #line{}.
-type remote_point() :: #native_record_types:point{}.
-type points() :: [#native_record_types:point{}].

-export_type([line/0, remote_point/0, points/0]).
