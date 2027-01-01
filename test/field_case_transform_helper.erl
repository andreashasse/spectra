% elp:ignore L0002 - ELP cannot run the spectra_transform parse_transform
-module(field_case_transform_helper).

-compile({parse_transform, spectra_transform}).

-export_type([user/0, opted_out_user/0]).

-record(user_rec, {user_id :: binary(), display_name :: binary()}).

-spectra(#{field_case => camel}).
-type user() :: #user_rec{}.

-spectra(#{field_case => none}).
-type opted_out_user() :: #user_rec{}.
