-module(field_case_remote_b).

-export_type([
    camel_profile/0,
    opted_out_profile/0,
    camel_with_def_alias/0,
    only_remote_opt_profile/0,
    alias_remote_id_profile/0
]).

-spectra(#{field_case => camel}).
-type camel_profile() :: field_case_remote_a:profile().

-spectra(#{field_case => none}).
-type opted_out_profile() :: field_case_remote_a:profile().

-spectra(#{field_case => camel}).
-type camel_with_def_alias() :: field_case_remote_a:aliased_profile().

-spectra(#{only => [first_name]}).
-type only_remote_opt_profile() :: field_case_remote_a:opt(#{
    first_name := binary(), password := binary()
}).

-spectra(#{field_aliases => #{first_name => <<"first">>}}).
-type alias_remote_id_profile() :: field_case_remote_a:id(#{
    first_name := binary(), last_name := binary()
}).
