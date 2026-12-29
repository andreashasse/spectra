-module(recursive_remote_b).

-export_type([b/0]).

-type b() :: #{label := binary(), a => recursive_remote_a:a()}.
