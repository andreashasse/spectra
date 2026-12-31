-module(component_name_types_a).

-compile(nowarn_unused_type).

-spectra(#{component_name => <<"AdminUser">>, title => <<"Admin">>}).
-type user() :: #{admin := boolean()}.

-type plain() :: #{a := integer()}.

-spectra(#{component_name => <<"Tree">>}).
-type node_t() :: #{value := integer(), children := [node_t()]}.
