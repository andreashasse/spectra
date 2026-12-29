-module(native_record_importer).

-import_record(native_record_types, [point]).

-type path() :: [#point{}].

-export_type([path/0]).
