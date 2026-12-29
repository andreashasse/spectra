-module(codec_literal_union_consumer).

-type remote_level_or_status() :: active | codec_literal_union_module:level().
-type remote_extended_tag() :: codec_literal_union_module:tag() | delta.
-type remote_level_map() :: #{codec_literal_union_module:level() => binary()}.
-type remote_key_code_map() :: #{codec_literal_union_module:key_code() => integer()}.
-type remote_tag_map() :: #{codec_literal_union_module:tag() => integer()}.
-type level() :: low | high.
-type local_level_or_status() :: active | level().
-type local_level_map() :: #{level() => binary()}.
-type remote_no_schema_union() :: active | codec_no_schema_module:point().
-type calendar_key_map() :: #{calendar:date() => integer()}.

-export_type([
    remote_level_or_status/0,
    remote_extended_tag/0,
    remote_level_map/0,
    remote_key_code_map/0,
    remote_tag_map/0,
    level/0,
    local_level_or_status/0,
    local_level_map/0,
    remote_no_schema_union/0,
    calendar_key_map/0
]).
