-module(spectra_util).

-export([
    test_abs_code/1,
    apply_args/3,
    decode_float/2,
    fold_until_error/3,
    fold_until_error/4,
    map_until_error/2,
    normalize_type_ref/2,
    parse_float/1,
    type_replace_vars/3,
    record_replace_vars/2,
    drop_struct_field/1,
    validate_string_params/2
]).

-ignore_xref([test_abs_code/1]).

-ifdef(TEST).

-include_lib("eunit/include/eunit.hrl").

-endif.

-include_lib("spectra/include/spectra.hrl").
-include("../include/spectra_internal.hrl").

-ifdef(TEST).

not_handled_modules_test() ->
    Modules = erlang:loaded(),
    Errors =
        lists:filtermap(
            fun(Module) ->
                case test_abs_code(Module) of
                    {ok, _Types} ->
                        false;
                    {error, [#sp_error{} | _]} ->
                        false;
                    {error, {error, {beam_lib_error, _ModuleName, _Details}, _Stack}} ->
                        false;
                    {error, {error, {module_types_not_found, _ModuleName, _State}, _Stack}} ->
                        false;
                    {error, Reason} ->
                        {true, {Module, Reason}}
                end
            end,
            Modules
        ),
    ?assertEqual([], Errors).

-endif.

%% Applies the `float_decoding` setting to a decoded number.
-spec decode_float(dynamic(), spectra:sp_config()) -> {true, float()} | false.
decode_float(Value, _Config) when is_float(Value) ->
    {true, Value};
decode_float(Value, #sp_config{float_decoding = allow_integers}) when is_integer(Value) ->
    try
        {true, float(Value)}
    catch
        error:badarg ->
            false
    end;
decode_float(_Value, _Config) ->
    false.

%% `list_to_float/1` that also accepts an exponent without a decimal point, as
%% JSON does. Raises `badarg` when the string is not a float.
-spec parse_float(string()) -> float().
parse_float(String) ->
    list_to_float(add_decimal_point(String)).

add_decimal_point([Char | Rest]) when Char >= $0, Char =< $9; Char =:= $-; Char =:= $+ ->
    [Char | add_decimal_point(Rest)];
add_decimal_point([Char | Rest]) when Char =:= $e; Char =:= $E ->
    [$., $0, $e | Rest];
add_decimal_point(Rest) ->
    Rest.

-spec test_abs_code(module()) ->
    {ok, spectra:type_info()} | {error, {atom(), term(), erlang:stacktrace()}}.
test_abs_code(Module) ->
    try
        {ok, spectra_abstract_code:types_in_module(Module)}
    catch
        Class:Reason:Stacktrace ->
            {error, {Class, Reason, Stacktrace}}
    end.

-spec apply_args(spectra:type_info(), spectra:sp_type(), [spectra:sp_type()]) ->
    spectra:sp_type().
apply_args(_TypeInfo, Type, []) ->
    Type;
apply_args(TypeInfo, Type, TypeArgs) when is_list(TypeArgs) ->
    ArgNames = arg_names(Type),
    NamedTypes =
        maps:from_list(
            lists:zip(ArgNames, TypeArgs)
        ),
    type_replace_vars(TypeInfo, Type, NamedTypes).

arg_names(#sp_type_with_variables{vars = Args}) ->
    Args;
arg_names(_) ->
    [].

-spec fold_until_error(
    Fun ::
        fun(
            (Elem :: dynamic(), Acc :: dynamic()) ->
                {error, Err :: dynamic()} | {ok, Acc :: dynamic()}
        ),
    Acc :: dynamic(),
    List :: [Elem :: dynamic()]
) ->
    {ok, Acc :: dynamic()} | {error, Err :: dynamic()}.
fold_until_error(Fun, Acc, [H | T]) ->
    case Fun(H, Acc) of
        {error, _} = Error ->
            Error;
        {ok, NewAcc} ->
            fold_until_error(Fun, NewAcc, T)
    end;
fold_until_error(Fun, Acc, []) when is_function(Fun, 2) ->
    {ok, Acc};
fold_until_error(Fun, _Acc, ImproperList) when is_function(Fun, 2) ->
    erlang:error({improper_list, ImproperList}).

-spec fold_until_error(
    Fun ::
        fun(
            (Context :: dynamic(), Elem :: dynamic(), Acc :: dynamic()) ->
                {error, Err :: dynamic()} | {ok, Acc :: dynamic()}
        ),
    Context :: dynamic(),
    Acc :: dynamic(),
    List :: [Elem :: dynamic()]
) ->
    {ok, Acc :: dynamic()} | {error, Err :: dynamic()}.
fold_until_error(Fun, Context, Acc, [H | T]) ->
    case Fun(Context, H, Acc) of
        {error, _} = Error ->
            Error;
        {ok, NewAcc} ->
            fold_until_error(Fun, Context, NewAcc, T)
    end;
fold_until_error(Fun, _Context, Acc, []) when is_function(Fun, 3) ->
    {ok, Acc};
fold_until_error(Fun, _Context, _Acc, ImproperList) when is_function(Fun, 3) ->
    erlang:error({improper_list, ImproperList}).

-spec map_until_error(
    fun((Elem :: dynamic()) -> {error, Err :: dynamic()} | {ok, ResElem :: dynamic()}),
    [Elem :: dynamic()]
) ->
    {ok, [ResElem :: dynamic()]} | {error, Err :: dynamic()}.
map_until_error(Fun, List) when is_function(Fun, 1) ->
    map_until_error(Fun, List, []).

map_until_error(Fun, [], Acc) when is_function(Fun, 1) ->
    {ok, lists:reverse(Acc)};
map_until_error(Fun, [H | T], Acc) ->
    case Fun(H) of
        {error, _} = Error ->
            Error;
        {ok, Value} ->
            map_until_error(Fun, T, [Value | Acc])
    end.

-spec record_replace_vars(
    RecordInfo :: [#sp_rec_field{}],
    TypeArgs :: [spectra:record_field_arg()]
) -> [#sp_rec_field{}].
record_replace_vars(RecordInfo, TypeArgs) ->
    lists:foldl(
        fun({FieldName, Type}, Fields) ->
            lists:map(
                fun
                    (#sp_rec_field{name = Name} = Field) when Name =:= FieldName ->
                        Field#sp_rec_field{type = Type, missing = dynamic};
                    (Field) ->
                        Field
                end,
                Fields
            )
        end,
        RecordInfo,
        TypeArgs
    ).

-spec normalize_type_ref(spectra:type_info(), spectra:sp_type_or_ref() | atom()) ->
    spectra:sp_type_or_ref().
normalize_type_ref(_TypeInfo, TypeOrRef) when not is_atom(TypeOrRef) ->
    TypeOrRef;
normalize_type_ref(TypeInfo, Atom) ->
    case spectra_type_info:find_type(TypeInfo, Atom, 0) of
        {ok, _} ->
            {type, Atom, 0};
        error ->
            case spectra_type_info:find_record(TypeInfo, Atom) of
                {ok, _} ->
                    {record, Atom};
                error ->
                    erlang:error({type_or_record_not_found, Atom})
            end
    end.

-spec type_replace_vars(
    TypeInfo :: spectra:type_info(),
    Type :: spectra:sp_type(),
    NamedTypes :: #{atom() => spectra:sp_type()}
) ->
    spectra:sp_type().
type_replace_vars(TypeInfo, Type, NamedTypes) ->
    {Result, _Changed} = do_type_replace_vars(TypeInfo, Type, NamedTypes),
    Result.

-spec do_type_replace_vars(
    TypeInfo :: spectra:type_info(),
    Type :: spectra:sp_type(),
    NamedTypes :: #{atom() => spectra:sp_type()}
) ->
    {spectra:sp_type(), boolean()}.
do_type_replace_vars(_TypeInfo, #sp_var{name = Name, meta = VarMeta}, NamedTypes) ->
    case NamedTypes of
        #{Name := Type} ->
            {merge_meta(Type, VarMeta), true};
        #{} ->
            erlang:error({type_variable_not_found, Name})
    end;
do_type_replace_vars(TypeInfo, #sp_type_with_variables{type = Type, meta = Meta}, NamedTypes) ->
    {Replaced, _Changed} = do_type_replace_vars(TypeInfo, Type, NamedTypes),
    {merge_meta(Replaced, Meta), true};
do_type_replace_vars(TypeInfo, #sp_map{fields = Fields} = Map, NamedTypes) ->
    case replace_map_fields(TypeInfo, Fields, NamedTypes) of
        {_NewFields, false} -> {Map, false};
        {NewFields, true} -> {Map#sp_map{fields = NewFields}, true}
    end;
do_type_replace_vars(TypeInfo, #sp_rec{fields = Fields} = Rec, NamedTypes) ->
    case replace_rec_fields(TypeInfo, Fields, NamedTypes) of
        {_NewFields, false} -> {Rec, false};
        {NewFields, true} -> {Rec#sp_rec{fields = NewFields}, true}
    end;
do_type_replace_vars(TypeInfo, #sp_rec_ref{field_types = FieldTypes} = RecRef, NamedTypes) ->
    case replace_rec_ref_fields(TypeInfo, FieldTypes, NamedTypes) of
        {_NewFieldTypes, false} -> {RecRef, false};
        {NewFieldTypes, true} -> {RecRef#sp_rec_ref{field_types = NewFieldTypes}, true}
    end;
do_type_replace_vars(
    TypeInfo, #sp_user_type_ref{variables = Variables} = UserTypeRef, NamedTypes
) ->
    case replace_type_list(TypeInfo, Variables, NamedTypes) of
        {_NewVars, false} -> {UserTypeRef, false};
        {NewVars, true} -> {UserTypeRef#sp_user_type_ref{variables = NewVars}, true}
    end;
do_type_replace_vars(
    TypeInfo, #sp_remote_type{mfargs = {Module, TypeName, Args}} = RemoteType, NamedTypes
) ->
    case replace_type_list(TypeInfo, Args, NamedTypes) of
        {_ResolvedArgs, false} ->
            {RemoteType, false};
        {ResolvedArgs, true} ->
            {
                RemoteType#sp_remote_type{
                    mfargs = {Module, TypeName, ResolvedArgs}, arity = length(ResolvedArgs)
                },
                true
            }
    end;
do_type_replace_vars(_TypeInfo, #sp_tuple{fields = any} = Tuple, _NamedTypes) ->
    {Tuple, false};
do_type_replace_vars(TypeInfo, #sp_tuple{fields = Fields} = Tuple, NamedTypes) when
    is_list(Fields)
->
    case replace_type_list(TypeInfo, Fields, NamedTypes) of
        {_NewFields, false} -> {Tuple, false};
        {NewFields, true} -> {Tuple#sp_tuple{fields = NewFields}, true}
    end;
do_type_replace_vars(TypeInfo, #sp_function{args = any, return = Return} = Func, NamedTypes) ->
    case do_type_replace_vars(TypeInfo, Return, NamedTypes) of
        {_NewReturn, false} -> {Func, false};
        {NewReturn, true} -> {Func#sp_function{return = NewReturn}, true}
    end;
do_type_replace_vars(TypeInfo, #sp_function{args = Args, return = Return} = Func, NamedTypes) when
    is_list(Args)
->
    {NewArgs, ArgsChanged} = replace_type_list(TypeInfo, Args, NamedTypes),
    {NewReturn, RetChanged} = do_type_replace_vars(TypeInfo, Return, NamedTypes),
    case ArgsChanged orelse RetChanged of
        false -> {Func, false};
        true -> {Func#sp_function{args = NewArgs, return = NewReturn}, true}
    end;
do_type_replace_vars(TypeInfo, #sp_union{types = Types} = Union, NamedTypes) ->
    case replace_type_list(TypeInfo, Types, NamedTypes) of
        {_NewTypes, false} -> {Union, false};
        {NewTypes, true} -> {Union#sp_union{types = NewTypes}, true}
    end;
do_type_replace_vars(TypeInfo, #sp_list{type = ItemType} = List, NamedTypes) ->
    case do_type_replace_vars(TypeInfo, ItemType, NamedTypes) of
        {_NewItemType, false} -> {List, false};
        {NewItemType, true} -> {List#sp_list{type = NewItemType}, true}
    end;
do_type_replace_vars(TypeInfo, #sp_nonempty_list{type = ItemType} = List, NamedTypes) ->
    case do_type_replace_vars(TypeInfo, ItemType, NamedTypes) of
        {_NewItemType, false} -> {List, false};
        {NewItemType, true} -> {List#sp_nonempty_list{type = NewItemType}, true}
    end;
do_type_replace_vars(
    TypeInfo, #sp_maybe_improper_list{elements = Elements, tail = Tail} = List, NamedTypes
) ->
    {NewElements, ElemChanged} = do_type_replace_vars(TypeInfo, Elements, NamedTypes),
    {NewTail, TailChanged} = do_type_replace_vars(TypeInfo, Tail, NamedTypes),
    case ElemChanged orelse TailChanged of
        false -> {List, false};
        true -> {List#sp_maybe_improper_list{elements = NewElements, tail = NewTail}, true}
    end;
do_type_replace_vars(
    TypeInfo, #sp_nonempty_improper_list{elements = Elements, tail = Tail} = List, NamedTypes
) ->
    {NewElements, ElemChanged} = do_type_replace_vars(TypeInfo, Elements, NamedTypes),
    {NewTail, TailChanged} = do_type_replace_vars(TypeInfo, Tail, NamedTypes),
    case ElemChanged orelse TailChanged of
        false -> {List, false};
        true -> {List#sp_nonempty_improper_list{elements = NewElements, tail = NewTail}, true}
    end;
do_type_replace_vars(_TypeInfo, #sp_simple_type{} = Type, _NamedTypes) ->
    {Type, false};
do_type_replace_vars(_TypeInfo, #sp_literal{} = Type, _NamedTypes) ->
    {Type, false};
do_type_replace_vars(_TypeInfo, #sp_range{} = Type, _NamedTypes) ->
    {Type, false}.

-spec replace_type_list(
    spectra:type_info(), [spectra:sp_type()], #{atom() => spectra:sp_type()}
) -> {[spectra:sp_type()], boolean()}.
replace_type_list(_TypeInfo, [], _NamedTypes) ->
    {[], false};
replace_type_list(TypeInfo, [H | T] = List, NamedTypes) ->
    {NewH, HChanged} = do_type_replace_vars(TypeInfo, H, NamedTypes),
    {NewT, TChanged} = replace_type_list(TypeInfo, T, NamedTypes),
    case HChanged orelse TChanged of
        false -> {List, false};
        true -> {[NewH | NewT], true}
    end.

-spec replace_map_fields(
    spectra:type_info(), [spectra:map_field()], #{atom() => spectra:sp_type()}
) -> {[spectra:map_field()], boolean()}.
replace_map_fields(_TypeInfo, [], _NamedTypes) ->
    {[], false};
replace_map_fields(TypeInfo, [Field | Rest] = List, NamedTypes) ->
    {NewField, FieldChanged} =
        case Field of
            #literal_map_field{val_type = FieldType} ->
                case do_type_replace_vars(TypeInfo, FieldType, NamedTypes) of
                    {_NewFieldType, false} ->
                        {Field, false};
                    {NewFieldType, true} ->
                        {Field#literal_map_field{val_type = NewFieldType, missing = dynamic}, true}
                end;
            #typed_map_field{key_type = KeyType, val_type = ValueType} ->
                {NewKeyType, KeyChanged} = do_type_replace_vars(TypeInfo, KeyType, NamedTypes),
                {NewValueType, ValChanged} = do_type_replace_vars(TypeInfo, ValueType, NamedTypes),
                case KeyChanged orelse ValChanged of
                    false ->
                        {Field, false};
                    true ->
                        {
                            Field#typed_map_field{key_type = NewKeyType, val_type = NewValueType},
                            true
                        }
                end
        end,
    {NewRest, RestChanged} = replace_map_fields(TypeInfo, Rest, NamedTypes),
    case FieldChanged orelse RestChanged of
        false -> {List, false};
        true -> {[NewField | NewRest], true}
    end.

-spec replace_rec_fields(
    spectra:type_info(), [#sp_rec_field{}], #{atom() => spectra:sp_type()}
) -> {[#sp_rec_field{}], boolean()}.
replace_rec_fields(_TypeInfo, [], _NamedTypes) ->
    {[], false};
replace_rec_fields(TypeInfo, [#sp_rec_field{type = NType} = Field | Rest] = List, NamedTypes) ->
    {NewField, FieldChanged} =
        case do_type_replace_vars(TypeInfo, NType, NamedTypes) of
            {_NewType, false} ->
                {Field, false};
            {NewType, true} ->
                {Field#sp_rec_field{type = NewType, missing = dynamic}, true}
        end,
    {NewRest, RestChanged} = replace_rec_fields(TypeInfo, Rest, NamedTypes),
    case FieldChanged orelse RestChanged of
        false -> {List, false};
        true -> {[NewField | NewRest], true}
    end.

-spec replace_rec_ref_fields(
    spectra:type_info(), [spectra:record_field_arg()], #{atom() => spectra:sp_type()}
) -> {[spectra:record_field_arg()], boolean()}.
replace_rec_ref_fields(_TypeInfo, [], _NamedTypes) ->
    {[], false};
replace_rec_ref_fields(TypeInfo, [{FieldName, FieldType} = Entry | Rest] = List, NamedTypes) ->
    {NewEntry, EntryChanged} =
        case do_type_replace_vars(TypeInfo, FieldType, NamedTypes) of
            {_NewFieldType, false} -> {Entry, false};
            {NewFieldType, true} -> {{FieldName, NewFieldType}, true}
        end,
    {NewRest, RestChanged} = replace_rec_ref_fields(TypeInfo, Rest, NamedTypes),
    case EntryChanged orelse RestChanged of
        false -> {List, false};
        true -> {[NewEntry | NewRest], true}
    end.

-doc """
Returns the fields of a map type without `__struct__`, which is never part of the JSON.

Raises `type_not_supported` when a field other than a concrete Elixir struct name
is required for `__struct__`, as in Elixir's `struct()`: decoding must not take a
struct name from the JSON, so it can never give a value of that type.
""".
-spec drop_struct_field(#sp_map{}) -> [spectra:map_field()].
drop_struct_field(#sp_map{fields = Fields} = Map) ->
    lists:filter(
        fun
            (#literal_map_field{name = '__struct__', kind = exact}) ->
                erlang:error({type_not_supported, Map});
            (#literal_map_field{name = '__struct__', kind = assoc}) ->
                false;
            (_Field) ->
                true
        end,
        Fields
    ).

-spec merge_meta(spectra:sp_type(), spectra:sp_type_meta()) -> spectra:sp_type().
merge_meta(Type, ExtraMeta) when map_size(ExtraMeta) =:= 0 ->
    Type;
merge_meta(Type, ExtraMeta) ->
    BaseMeta = spectra_type:get_meta(Type),
    Merged0 = maps:merge(BaseMeta, ExtraMeta),
    Merged =
        case {BaseMeta, ExtraMeta} of
            {#{doc := BaseDoc}, #{doc := ExtraDoc}} ->
                Merged0#{doc => maps:merge(BaseDoc, ExtraDoc)};
            {_, #{doc := ExtraDoc}} when map_size(ExtraDoc) =:= 0 ->
                maps:remove(doc, Merged0);
            _ ->
                Merged0
        end,
    spectra_type:set_meta(Type, Merged).

-spec validate_string_params(
    Type :: #sp_simple_type{},
    Value :: binary() | string()
) -> ok | {error, [spectra:error()]}.
validate_string_params(Type, Value) ->
    case spectra_type:parameters(Type) of
        undefined ->
            ok;
        Params when is_map(Params) ->
            case
                fold_until_error(
                    fun(Param, V) -> validate_string_param(Type, Param, V) end,
                    Value,
                    maps:to_list(Params)
                )
            of
                {ok, _} -> ok;
                {error, _} = Err -> Err
            end;
        Params ->
            erlang:error({invalid_string_constraints, Params})
    end.

-spec validate_string_param(
    Type :: #sp_simple_type{},
    Param :: {term(), term()},
    Value :: binary() | string()
) -> {ok, binary() | string()} | {error, [spectra:error()]}.
validate_string_param(Type, {min_length, MinLen}, V) when is_integer(MinLen), MinLen >= 0 ->
    case codepoint_length(V) of
        {ok, Len} when Len >= MinLen ->
            {ok, V};
        {ok, _Len} ->
            {error, [sp_error:type_mismatch(Type, V, #{min_length => MinLen})]};
        error ->
            {error, [sp_error:type_mismatch(Type, V, #{message => <<"invalid utf8">>})]}
    end;
validate_string_param(Type, {max_length, MaxLen}, V) when is_integer(MaxLen), MaxLen >= 0 ->
    case codepoint_length(V) of
        {ok, Len} when Len =< MaxLen ->
            {ok, V};
        {ok, _Len} ->
            {error, [sp_error:type_mismatch(Type, V, #{max_length => MaxLen})]};
        error ->
            {error, [sp_error:type_mismatch(Type, V, #{message => <<"invalid utf8">>})]}
    end;
validate_string_param(Type, {pattern, Pat}, V) when is_binary(Pat) ->
    case to_binary_for_pattern(Type, Pat, V) of
        {ok, Bin} ->
            try
                case re:run(Bin, Pat, [{capture, none}, unicode, ucp]) of
                    match ->
                        {ok, V};
                    nomatch ->
                        {error, [sp_error:type_mismatch(Type, V, #{pattern => Pat})]};
                    {error, Reason} ->
                        erlang:error({invalid_string_pattern, Pat, Reason})
                end
            catch
                error:badarg ->
                    erlang:error({invalid_string_pattern, Pat, badarg})
            end;
        {error, _} = Err ->
            Err
    end;
validate_string_param(_Type, {format, _Format}, V) ->
    %% format is schema-only metadata; no runtime validation
    {ok, V};
validate_string_param(_Type, {Key, Val}, _V) ->
    erlang:error({invalid_string_constraint, Key, Val}).

-spec codepoint_length(binary() | string()) -> {ok, non_neg_integer()} | error.
codepoint_length(Bin) when is_binary(Bin) ->
    count_utf8_codepoints(Bin, 0);
codepoint_length(Str) when is_list(Str) ->
    {ok, length(Str)}.

-spec count_utf8_codepoints(binary(), non_neg_integer()) -> {ok, non_neg_integer()} | error.
count_utf8_codepoints(<<>>, Acc) ->
    {ok, Acc};
count_utf8_codepoints(<<_/utf8, Rest/binary>>, Acc) ->
    count_utf8_codepoints(Rest, Acc + 1);
count_utf8_codepoints(_Invalid, _Acc) ->
    error.

-spec to_binary_for_pattern(
    Type :: #sp_simple_type{},
    Pat :: binary(),
    Value :: dynamic()
) -> {ok, binary()} | {error, [spectra:error()]}.
to_binary_for_pattern(Type, Pat, V) when is_binary(V) ->
    case unicode:characters_to_binary(V) of
        Bin when is_binary(Bin) -> {ok, Bin};
        _ -> {error, [sp_error:type_mismatch(Type, V, #{pattern => Pat})]}
    end;
to_binary_for_pattern(Type, Pat, V) when is_list(V) ->
    case unicode:characters_to_binary(V) of
        Bin when is_binary(Bin) -> {ok, Bin};
        _ -> {error, [sp_error:type_mismatch(Type, V, #{pattern => Pat})]}
    end.
