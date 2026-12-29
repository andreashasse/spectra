-module(spectra_util).

-export([
    test_abs_code/1,
    apply_args/3,
    fold_until_error/3,
    fold_until_error/4,
    map_until_error/2,
    normalize_type_ref/2,
    type_replace_vars/3,
    record_replace_vars/2,
    record_ref_type_info/3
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
                        Field#sp_rec_field{type = Type};
                    (Field) ->
                        Field
                end,
                Fields
            )
        end,
        RecordInfo,
        TypeArgs
    ).

-doc """
Returns the type info that `RecordRef` is resolved in: `TypeInfo` itself for a
record in the same module, or the defining module's type info for a native
record defined in another module.
""".
-spec record_ref_type_info(spectra:type_info(), #sp_rec_ref{}, spectra:sp_config()) ->
    spectra:type_info().
record_ref_type_info(TypeInfo, #sp_rec_ref{module = undefined}, _Config) ->
    TypeInfo;
record_ref_type_info(TypeInfo, #sp_rec_ref{module = Module}, Config) ->
    case spectra_type_info:get_module(TypeInfo) of
        Module -> TypeInfo;
        _ -> spectra_module_types:get(Module, Config)
    end.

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
type_replace_vars(_TypeInfo, #sp_var{name = Name, meta = VarMeta}, NamedTypes) ->
    case NamedTypes of
        #{Name := Type} ->
            merge_meta(Type, VarMeta);
        #{} ->
            erlang:error({type_variable_not_found, Name})
    end;
type_replace_vars(TypeInfo, #sp_type_with_variables{type = Type, meta = Meta}, NamedTypes) ->
    Replaced = type_replace_vars(TypeInfo, Type, NamedTypes),
    merge_meta(Replaced, Meta);
type_replace_vars(TypeInfo, #sp_map{fields = Fields} = Map, NamedTypes) ->
    Map#sp_map{
        fields =
            lists:map(
                fun
                    (#literal_map_field{val_type = FieldType} = Field) ->
                        Field#literal_map_field{
                            val_type = type_replace_vars(TypeInfo, FieldType, NamedTypes)
                        };
                    (#typed_map_field{key_type = KeyType, val_type = ValueType} = Field) ->
                        Field#typed_map_field{
                            key_type = type_replace_vars(TypeInfo, KeyType, NamedTypes),
                            val_type = type_replace_vars(TypeInfo, ValueType, NamedTypes)
                        }
                end,
                Fields
            )
    };
type_replace_vars(TypeInfo, #sp_rec{fields = Fields} = Rec, NamedTypes) ->
    Rec#sp_rec{
        fields =
            lists:map(
                fun(#sp_rec_field{type = NType} = Field) ->
                    Field#sp_rec_field{
                        type = type_replace_vars(TypeInfo, NType, NamedTypes)
                    }
                end,
                Fields
            )
    };
type_replace_vars(TypeInfo, #sp_rec_ref{field_types = FieldTypes} = RecRef, NamedTypes) ->
    RecRef#sp_rec_ref{
        field_types = [
            {FieldName, type_replace_vars(TypeInfo, FieldType, NamedTypes)}
         || {FieldName, FieldType} <- FieldTypes
        ]
    };
type_replace_vars(TypeInfo, #sp_user_type_ref{variables = Variables} = UserTypeRef, NamedTypes) ->
    UserTypeRef#sp_user_type_ref{
        variables = lists:map(
            fun(Var) -> type_replace_vars(TypeInfo, Var, NamedTypes) end,
            Variables
        )
    };
type_replace_vars(
    TypeInfo, #sp_remote_type{mfargs = {Module, TypeName, Args}} = RemoteType, NamedTypes
) ->
    ResolvedArgs = lists:map(
        fun(Arg) -> type_replace_vars(TypeInfo, Arg, NamedTypes) end,
        Args
    ),
    RemoteType#sp_remote_type{
        mfargs = {Module, TypeName, ResolvedArgs}, arity = length(ResolvedArgs)
    };
type_replace_vars(_TypeInfo, #sp_tuple{fields = any} = Tuple, _NamedTypes) ->
    Tuple;
type_replace_vars(TypeInfo, #sp_tuple{fields = Fields} = Tuple, NamedTypes) when is_list(Fields) ->
    Tuple#sp_tuple{
        fields = lists:map(
            fun(Field) -> type_replace_vars(TypeInfo, Field, NamedTypes) end,
            Fields
        )
    };
type_replace_vars(TypeInfo, #sp_function{args = any, return = Return} = Func, NamedTypes) ->
    Func#sp_function{return = type_replace_vars(TypeInfo, Return, NamedTypes)};
type_replace_vars(TypeInfo, #sp_function{args = Args, return = Return} = Func, NamedTypes) when
    is_list(Args)
->
    Func#sp_function{
        args = lists:map(
            fun(Arg) -> type_replace_vars(TypeInfo, Arg, NamedTypes) end,
            Args
        ),
        return = type_replace_vars(TypeInfo, Return, NamedTypes)
    };
type_replace_vars(TypeInfo, #sp_union{types = Types} = Union, NamedTypes) ->
    Union#sp_union{
        types =
            lists:map(
                fun(T) -> type_replace_vars(TypeInfo, T, NamedTypes) end,
                Types
            )
    };
type_replace_vars(TypeInfo, #sp_list{type = ItemType} = List, NamedTypes) ->
    List#sp_list{
        type = type_replace_vars(TypeInfo, ItemType, NamedTypes)
    };
type_replace_vars(TypeInfo, #sp_nonempty_list{type = ItemType} = List, NamedTypes) ->
    List#sp_nonempty_list{
        type = type_replace_vars(TypeInfo, ItemType, NamedTypes)
    };
type_replace_vars(
    TypeInfo, #sp_maybe_improper_list{elements = Elements, tail = Tail} = List, NamedTypes
) ->
    List#sp_maybe_improper_list{
        elements = type_replace_vars(TypeInfo, Elements, NamedTypes),
        tail = type_replace_vars(TypeInfo, Tail, NamedTypes)
    };
type_replace_vars(
    TypeInfo, #sp_nonempty_improper_list{elements = Elements, tail = Tail} = List, NamedTypes
) ->
    List#sp_nonempty_improper_list{
        elements = type_replace_vars(TypeInfo, Elements, NamedTypes),
        tail = type_replace_vars(TypeInfo, Tail, NamedTypes)
    };
type_replace_vars(_TypeInfo, #sp_simple_type{} = Type, _NamedTypes) ->
    Type;
type_replace_vars(_TypeInfo, #sp_literal{} = Type, _NamedTypes) ->
    Type;
type_replace_vars(_TypeInfo, #sp_range{} = Type, _NamedTypes) ->
    Type.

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
