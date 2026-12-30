-module(discriminator_remote_types).

-export_type([
    circle/0,
    square/0,
    shape/0,
    tag_circle/0,
    leaf/0,
    branch/0,
    tree/0,
    maybe_shape/0,
    reexported_shape/0,
    ext_rec/0
]).

-record(ext_rec, {val :: integer()}).

-type tag_circle() :: circle.
-type circle() :: #{type := circle, radius := number()}.
-type square() :: #{type := square, side := number()}.
-type ext_rec() :: #ext_rec{}.

-spectra(#{discriminator => #{property => <<"type">>, source => field}}).
-type shape() :: circle() | square().

-spectra(#{discriminator => #{property => <<"type">>, source => field}}).
-type maybe_shape() :: circle() | square() | undefined.

-type reexported_shape() :: shape().

-type leaf() :: #{type := leaf, value := integer()}.
-type branch() :: #{type := branch, children := [tree()]}.

-spectra(#{discriminator => #{property => <<"type">>, source => field}}).
-type tree() :: leaf() | branch().
