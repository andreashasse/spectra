-module(field_case_remote_a).

-export_type([profile/0, opted_out/0, aliased_profile/0, opt/1, id/1]).

-type profile() :: #{first_name := binary(), last_name := binary()} | undefined.

-spectra(#{field_case => none}).
-type opted_out() :: #{first_name := binary(), last_name := binary()}.

-spectra(#{field_aliases => #{first_name => <<"first">>}}).
-type aliased_profile() :: #{first_name := binary(), last_name := binary()}.

-type opt(T) :: T | undefined.
-type id(T) :: T.
