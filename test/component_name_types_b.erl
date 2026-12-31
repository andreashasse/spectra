-module(component_name_types_b).

-compile(nowarn_unused_type).

-type user() :: #{email := binary()}.

-spectra(#{component_name => <<"AdminUser">>}).
-type clash() :: #{b := integer()}.

-spectra(#{component_name => <<"Rectangle">>}).
-record(rect, {w :: integer()}).
-record(dot, {x :: integer()}).

-type circle() :: #{type := circle, radius := integer()}.

-spectra(#{
    component_name => <<"Shape">>, discriminator => #{property => <<"kind">>, source => record_name}
}).
-type geometry() :: #rect{} | #dot{}.

-spectra(#{discriminator => #{property => <<"type">>, source => field}}).
-type figure() :: circle() | named_square().

-spectra(#{component_name => <<"Square">>}).
-type named_square() :: #{type := square, side := integer()}.

-type tree_user() :: #{tree := component_name_types_a:node_t()}.
