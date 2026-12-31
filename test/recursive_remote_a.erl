-module(recursive_remote_a).

-export_type([a/0]).

-type a() :: #{val := integer(), b => recursive_remote_b:b()}.
