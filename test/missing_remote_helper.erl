-module(missing_remote_helper).

-compile(nowarn_unused_type).

-type nullable_binary() :: binary() | undefined.
-type nullable_nil() :: binary() | nil.
-type required_binary() :: binary().
-type box(T) :: T.
-type opt_box(T) :: integer() | T.
-type recursive_opt() :: recursive_opt() | undefined.
-type recursive_req() :: recursive_req() | integer().
-type non_regular(T) :: T | non_regular([T]).
-type codec_alias_outer() :: codec_alias_inner().
-type codec_alias_inner() :: binary() | undefined.
-type shadowed_name() :: undefined.
-type wrap_map(T) :: #{x := T}.
-type branching_non_regular(T) ::
    branching_non_regular([T]) | branching_non_regular({T}) | integer().

-export_type([
    nullable_binary/0,
    nullable_nil/0,
    required_binary/0,
    box/1,
    opt_box/1,
    recursive_opt/0,
    recursive_req/0,
    non_regular/1,
    codec_alias_outer/0,
    codec_alias_inner/0,
    shadowed_name/0,
    wrap_map/1,
    branching_non_regular/1
]).
