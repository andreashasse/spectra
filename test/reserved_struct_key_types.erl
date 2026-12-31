-module(reserved_struct_key_types).

-export_type([
    atom_to_term/0,
    atom_to_atom/0,
    atom_key_with_literal/0,
    my_atom_alias/0,
    allowed_mods/0,
    generic_struct/0,
    aliased_atom_struct/0,
    optional_atom_struct/0,
    allowed_struct_union/0,
    aliased_struct_union/0,
    undefined_struct_key/0,
    plain_map/0
]).

-type atom_to_term() :: #{atom() => term()}.
-type atom_to_atom() :: #{atom() => atom()}.
-type atom_key_with_literal() :: #{name := binary(), atom() => binary()}.
-type my_atom_alias() :: atom().
-type allowed_mods() :: mod_a | mod_b.
-type generic_struct() :: #{'__struct__' := atom(), atom() => any()}.
-type aliased_atom_struct() :: #{'__struct__' := my_atom_alias(), name := binary()}.
-type optional_atom_struct() :: #{'__struct__' => atom(), name := binary()}.
-type allowed_struct_union() :: #{'__struct__' := mod_a | mod_b, name := binary()}.
-type aliased_struct_union() :: #{'__struct__' := allowed_mods(), name := binary()}.
-type undefined_struct_key() :: #{'__struct__' := undefined, name := binary()}.
-type plain_map() :: map().
