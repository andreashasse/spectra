% elp:ignore L0002 - ELP cannot run the spectra_transform parse_transform
-module(discriminator_transform_types).

-compile({parse_transform, spectra_transform}).

-export_type([circle/0, square/0, shape/0, rn_shape/0, router_shape/0]).

-record(tx_a, {v :: integer()}).
-record(tx_b, {s :: binary()}).

-type circle() :: #{type := circle, radius := number()}.
-type square() :: #{type := square, side := number()}.

-spectra(#{discriminator => #{property => <<"type">>, source => field}}).
-type shape() :: circle() | square().

-spectra(#{discriminator => #{property => <<"kind">>, source => record_name}}).
-type rn_shape() :: #tx_a{} | #tx_b{}.

-spectra(#{
    discriminator => #{
        property => <<"kind">>,
        source => #{<<"alpha">> => tx_a, <<"beta">> => {record, tx_b}}
    }
}).
-type router_shape() :: #tx_a{} | #tx_b{}.
