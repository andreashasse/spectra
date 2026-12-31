-module(spectra_binary_string).

-export([
    from_binary_string/5,
    to_binary_string/5
]).

-ignore_xref([
    {spectra_binary_string, from_binary_string, 5},
    {spectra_binary_string, to_binary_string, 5}
]).

-include("../include/spectra_internal.hrl").

%% API

-doc """
Converts a binary string value to an Erlang value based on a type specification.

This function validates the given binary string value against the specified type definition
and converts it to the corresponding Erlang value.

### Returns
{ok, ErlangValue} if conversion succeeds, or {error, Errors} if validation fails
""".
-doc #{
    params =>
        #{
            "BinaryString" => "The binary string value to convert to Erlang format",
            "Config" => "Runtime configuration",
            "Opts" => "Decode options",
            "Type" => "The type specification (spectra:sp_type())",
            "TypeInfo" => "The type information containing type definitions"
        }
}.

-spec from_binary_string(
    TypeInfo :: spectra:type_info(),
    Type :: spectra:sp_type(),
    BinaryString :: dynamic(),
    Opts :: spectra:binary_string_decode_opts(),
    Config :: spectra:sp_config()
) ->
    {ok, dynamic()} | {error, [spectra:error()]}.
from_binary_string(
    TypeInfo,
    #sp_user_type_ref{type_name = N, variables = Args, arity = Arity} = UserTypeRef,
    BinaryString,
    Opts,
    Config
) ->
    TypeRef = {type, N, Arity},
    Module = spectra_type_info:get_module(TypeInfo),
    case
        spectra_codec:try_codec_decode(
            binary_string, TypeInfo, Module, TypeRef, UserTypeRef, BinaryString, Config
        )
    of
        continue ->
            Type = spectra_type_info:get_type(TypeInfo, N, Arity),
            TypeWithoutVars = spectra_type:propagate_params(
                UserTypeRef, spectra_util:apply_args(TypeInfo, Type, Args)
            ),
            from_binary_string(TypeInfo, TypeWithoutVars, BinaryString, Opts, Config);
        Result ->
            Result
    end;
from_binary_string(
    TypeInfo,
    #sp_remote_type{mfargs = {Module, TypeName, Args}, arity = TypeArity} = RemoteRef,
    BinaryString,
    Opts,
    Config
) ->
    TypeRef = {type, TypeName, TypeArity},
    case
        spectra_codec:try_codec_decode(
            binary_string, TypeInfo, Module, TypeRef, RemoteRef, BinaryString, Config
        )
    of
        continue ->
            RemoteTypeInfo = spectra_module_types:get(Module, Config),
            RemoteType = spectra_type_info:get_type(RemoteTypeInfo, TypeName, TypeArity),
            TypeResolved = spectra_type:propagate_params(
                RemoteRef, spectra_util:apply_args(RemoteTypeInfo, RemoteType, Args)
            ),
            from_binary_string(RemoteTypeInfo, TypeResolved, BinaryString, Opts, Config);
        Result ->
            Result
    end;
from_binary_string(
    TypeInfo, #sp_rec_ref{record_name = RecordName} = RecordRef, BinaryString, _Opts, Config
) ->
    TypeRef = {record, RecordName},
    Module = spectra_type_info:get_module(TypeInfo),
    case
        spectra_codec:try_codec_decode(
            binary_string, TypeInfo, Module, TypeRef, RecordRef, BinaryString, Config
        )
    of
        continue ->
            RecordType = spectra_type_info:get_record(TypeInfo, RecordName),
            erlang:error({type_not_supported, RecordType});
        Result ->
            Result
    end;
from_binary_string(
    _TypeInfo, #sp_simple_type{type = NotSupported} = T, _BinaryString, _Opts, _Config
) when
    NotSupported =:= pid orelse
        NotSupported =:= port orelse
        NotSupported =:= reference orelse
        NotSupported =:= bitstring orelse
        NotSupported =:= nonempty_bitstring orelse
        NotSupported =:= none
->
    erlang:error({type_not_supported, T});
from_binary_string(_TypeInfo, #sp_simple_type{type = float}, BinaryString, _Opts, Config) ->
    maybe
        {ok, Number} ?= convert_binary_string_to_type(number, BinaryString),
        {true, Float} ?= spectra_util:decode_float(Number, Config),
        {ok, Float}
    else
        _ -> {error, [sp_error:type_mismatch(#sp_simple_type{type = float}, BinaryString)]}
    end;
from_binary_string(
    _TypeInfo, #sp_simple_type{type = PrimaryType} = Type, BinaryString, _Opts, _Config
) ->
    case convert_binary_string_to_type(PrimaryType, BinaryString) of
        {ok, Value} when
            PrimaryType =:= binary orelse
                PrimaryType =:= nonempty_binary orelse
                PrimaryType =:= string orelse
                PrimaryType =:= nonempty_string
        ->
            case spectra_util:validate_string_params(Type, Value) of
                ok -> {ok, Value};
                {error, _} = Err -> Err
            end;
        Other ->
            Other
    end;
from_binary_string(
    _TypeInfo,
    #sp_range{
        type = integer,
        lower_bound = Min,
        upper_bound = Max
    } =
        Range,
    BinaryString,
    _Opts,
    _Config
) ->
    case convert_binary_string_to_type(integer, BinaryString) of
        {ok, Value} when Min =< Value, Value =< Max ->
            {ok, Value};
        {ok, Value} when is_integer(Value) ->
            {error, [sp_error:type_mismatch(Range, Value)]};
        {error, Reason} ->
            {error, Reason}
    end;
from_binary_string(_TypeInfo, #sp_literal{} = Type, BinaryString, _Opts, _Config) ->
    try_convert_binary_string_to_literal(Type, BinaryString);
from_binary_string(TypeInfo, #sp_union{} = Type, BinaryString, Opts, Config) ->
    union(fun from_binary_string/5, TypeInfo, Type, BinaryString, Opts, Config);
from_binary_string(_TypeInfo, #sp_rec{} = T, _BinaryString, _Opts, _Config) ->
    erlang:error({type_not_supported, T});
from_binary_string(_TypeInfo, #sp_map{} = T, _BinaryString, _Opts, _Config) ->
    erlang:error({type_not_supported, T});
from_binary_string(_TypeInfo, #sp_list{} = T, _BinaryString, _Opts, _Config) ->
    erlang:error({type_not_supported, T});
from_binary_string(_TypeInfo, #sp_nonempty_list{} = T, _BinaryString, _Opts, _Config) ->
    erlang:error({type_not_supported, T});
from_binary_string(_TypeInfo, #sp_tuple{} = T, _BinaryString, _Opts, _Config) ->
    erlang:error({type_not_supported, T});
from_binary_string(_TypeInfo, #sp_function{} = T, _BinaryString, _Opts, _Config) ->
    erlang:error({type_not_supported, T});
from_binary_string(_TypeInfo, #sp_maybe_improper_list{} = T, _BinaryString, _Opts, _Config) ->
    erlang:error({type_not_supported, T});
from_binary_string(_TypeInfo, #sp_nonempty_improper_list{} = T, _BinaryString, _Opts, _Config) ->
    erlang:error({type_not_supported, T});
from_binary_string(_TypeInfo, Type, BinaryString, _Opts, _Config) ->
    {error, [sp_error:type_mismatch(Type, BinaryString)]}.

-doc """
Converts an Erlang value to a binary string based on a type specification.

This function validates the given Erlang value against the specified type definition
and converts it to a binary string representation.

### Returns
{ok, BinaryString} if conversion succeeds, or {error, Errors} if validation fails
""".
-doc #{
    params =>
        #{
            "Data" => "The Erlang value to convert to binary string format",
            "Config" => "Runtime configuration",
            "Opts" => "Encode options",
            "Type" => "The type specification (spectra:sp_type())",
            "TypeInfo" => "The type information containing type definitions"
        }
}.

-spec to_binary_string(
    TypeInfo :: spectra:type_info(),
    Type :: spectra:sp_type(),
    Data :: dynamic(),
    Opts :: spectra:binary_string_encode_opts(),
    Config :: spectra:sp_config()
) ->
    {ok, binary()} | {error, [spectra:error()]}.
to_binary_string(
    TypeInfo,
    #sp_user_type_ref{type_name = TypeName, variables = Args, arity = Arity} = UserTypeRef,
    Data,
    Opts,
    Config
) ->
    TypeRef = {type, TypeName, Arity},
    Module = spectra_type_info:get_module(TypeInfo),
    case
        spectra_codec:try_codec_encode(
            binary_string, TypeInfo, Module, TypeRef, UserTypeRef, Data, Config
        )
    of
        continue ->
            Type = spectra_type_info:get_type(TypeInfo, TypeName, Arity),
            TypeWithoutVars = spectra_type:propagate_params(
                UserTypeRef, spectra_util:apply_args(TypeInfo, Type, Args)
            ),
            to_binary_string(TypeInfo, TypeWithoutVars, Data, Opts, Config);
        Result ->
            Result
    end;
to_binary_string(
    TypeInfo,
    #sp_remote_type{mfargs = {Module, TypeName, Args}, arity = TypeArity} = RemoteRef,
    Data,
    Opts,
    Config
) ->
    TypeRef = {type, TypeName, TypeArity},
    case
        spectra_codec:try_codec_encode(
            binary_string, TypeInfo, Module, TypeRef, RemoteRef, Data, Config
        )
    of
        continue ->
            RemoteTypeInfo = spectra_module_types:get(Module, Config),
            RemoteType = spectra_type_info:get_type(RemoteTypeInfo, TypeName, TypeArity),
            TypeResolved = spectra_type:propagate_params(
                RemoteRef, spectra_util:apply_args(RemoteTypeInfo, RemoteType, Args)
            ),
            to_binary_string(RemoteTypeInfo, TypeResolved, Data, Opts, Config);
        Result ->
            Result
    end;
to_binary_string(TypeInfo, #sp_rec_ref{record_name = RecordName} = RecordRef, Data, _Opts, Config) ->
    TypeRef = {record, RecordName},
    Module = spectra_type_info:get_module(TypeInfo),
    case
        spectra_codec:try_codec_encode(
            binary_string, TypeInfo, Module, TypeRef, RecordRef, Data, Config
        )
    of
        continue ->
            RecordType = spectra_type_info:get_record(TypeInfo, RecordName),
            erlang:error({type_not_supported, RecordType});
        Result ->
            Result
    end;
to_binary_string(_TypeInfo, #sp_simple_type{type = NotSupported} = T, _Data, _Opts, _Config) when
    NotSupported =:= pid orelse
        NotSupported =:= port orelse
        NotSupported =:= reference orelse
        NotSupported =:= bitstring orelse
        NotSupported =:= nonempty_bitstring orelse
        NotSupported =:= none
->
    erlang:error({type_not_supported, T});
to_binary_string(_TypeInfo, #sp_simple_type{type = PrimaryType} = Type, Data, _Opts, _Config) ->
    case convert_type_to_binary_string(PrimaryType, Data) of
        {ok, BinaryString} when
            PrimaryType =:= binary orelse
                PrimaryType =:= nonempty_binary orelse
                PrimaryType =:= string orelse
                PrimaryType =:= nonempty_string
        ->
            case spectra_util:validate_string_params(Type, BinaryString) of
                ok -> {ok, BinaryString};
                {error, _} = Err -> Err
            end;
        Other ->
            Other
    end;
to_binary_string(
    _TypeInfo,
    #sp_range{
        type = integer,
        lower_bound = Min,
        upper_bound = Max
    } =
        Range,
    Data,
    _Opts,
    _Config
) ->
    case convert_type_to_binary_string(integer, Data) of
        {ok, BinaryString} when Min =< Data, Data =< Max ->
            {ok, BinaryString};
        {ok, _BinaryString} when is_integer(Data) ->
            {error, [sp_error:type_mismatch(Range, Data)]};
        {error, Reason} ->
            {error, Reason}
    end;
to_binary_string(_TypeInfo, #sp_literal{} = Type, Data, _Opts, _Config) ->
    try_convert_literal_to_binary_string(Type, Data);
to_binary_string(TypeInfo, #sp_union{} = Type, Data, Opts, Config) ->
    union_to_binary_string(TypeInfo, Type, Data, Opts, Config);
to_binary_string(_TypeInfo, #sp_rec{} = T, _Data, _Opts, _Config) ->
    erlang:error({type_not_supported, T});
to_binary_string(_TypeInfo, #sp_map{} = T, _Data, _Opts, _Config) ->
    erlang:error({type_not_supported, T});
to_binary_string(_TypeInfo, #sp_list{} = T, _Data, _Opts, _Config) ->
    erlang:error({type_not_supported, T});
to_binary_string(_TypeInfo, #sp_nonempty_list{} = T, _Data, _Opts, _Config) ->
    erlang:error({type_not_supported, T});
to_binary_string(_TypeInfo, #sp_tuple{} = T, _Data, _Opts, _Config) ->
    erlang:error({type_not_supported, T});
to_binary_string(_TypeInfo, #sp_function{} = T, _Data, _Opts, _Config) ->
    erlang:error({type_not_supported, T});
to_binary_string(_TypeInfo, #sp_maybe_improper_list{} = T, _Data, _Opts, _Config) ->
    erlang:error({type_not_supported, T});
to_binary_string(_TypeInfo, #sp_nonempty_improper_list{} = T, _Data, _Opts, _Config) ->
    erlang:error({type_not_supported, T});
to_binary_string(_TypeInfo, Type, Data, _Opts, _Config) ->
    {error, [sp_error:type_mismatch(Type, Data)]}.

%% INTERNAL

-spec convert_binary_string_to_type(Type :: spectra:simple_types(), BinaryString :: dynamic()) ->
    {ok, dynamic()} | {error, [spectra:error()]}.
convert_binary_string_to_type(Type, BinaryString) when is_binary(BinaryString) ->
    do_convert_binary_string_to_type(Type, BinaryString);
convert_binary_string_to_type(Type, NonBinary) ->
    {error, [sp_error:type_mismatch(#sp_simple_type{type = Type}, NonBinary)]}.

-spec decode_utf8_string(string | nonempty_string, binary()) ->
    {ok, string()} | {error, [spectra:error()]}.
decode_utf8_string(Type, BinaryString) ->
    case unicode:characters_to_list(BinaryString, utf8) of
        Chars when is_list(Chars) ->
            {ok, Chars};
        {error, Decoded, Rest} ->
            {error, [
                sp_error:type_mismatch(
                    #sp_simple_type{type = Type},
                    BinaryString,
                    #{reason => invalid_utf8, decoded => Decoded, rest => Rest}
                )
            ]};
        {incomplete, Decoded, Rest} ->
            {error, [
                sp_error:type_mismatch(
                    #sp_simple_type{type = Type},
                    BinaryString,
                    #{reason => incomplete_utf8, decoded => Decoded, rest => Rest}
                )
            ]}
    end.

-spec do_convert_binary_string_to_type(Type :: spectra:simple_types(), BinaryString :: binary()) ->
    {ok, dynamic()} | {error, [spectra:error()]}.
do_convert_binary_string_to_type(integer, BinaryString) ->
    try
        {ok, binary_to_integer(BinaryString)}
    catch
        error:Reason when Reason =:= badarg; Reason =:= system_limit ->
            {error, [sp_error:type_mismatch(#sp_simple_type{type = integer}, BinaryString)]}
    end;
do_convert_binary_string_to_type(float, BinaryString) ->
    try
        {ok, spectra_util:parse_float(binary_to_list(BinaryString))}
    catch
        error:badarg ->
            {error, [sp_error:type_mismatch(#sp_simple_type{type = float}, BinaryString)]}
    end;
do_convert_binary_string_to_type(number, BinaryString) ->
    case do_convert_binary_string_to_type(integer, BinaryString) of
        {ok, _} = Result ->
            Result;
        {error, _} ->
            do_convert_binary_string_to_type(float, BinaryString)
    end;
do_convert_binary_string_to_type(boolean, <<"true">>) ->
    {ok, true};
do_convert_binary_string_to_type(boolean, <<"false">>) ->
    {ok, false};
do_convert_binary_string_to_type(boolean, BinaryString) ->
    {error, [sp_error:type_mismatch(#sp_simple_type{type = boolean}, BinaryString)]};
do_convert_binary_string_to_type(atom, BinaryString) ->
    try
        {ok, binary_to_existing_atom(BinaryString, utf8)}
    catch
        error:badarg ->
            {error, [sp_error:type_mismatch(#sp_simple_type{type = atom}, BinaryString)]}
    end;
do_convert_binary_string_to_type(string, BinaryString) ->
    decode_utf8_string(string, BinaryString);
do_convert_binary_string_to_type(nonempty_string, BinaryString) when
    BinaryString =/= <<>>
->
    decode_utf8_string(nonempty_string, BinaryString);
do_convert_binary_string_to_type(nonempty_string, <<>>) ->
    {error, [sp_error:type_mismatch(#sp_simple_type{type = nonempty_string}, <<>>)]};
do_convert_binary_string_to_type(binary, BinaryString) ->
    {ok, BinaryString};
do_convert_binary_string_to_type(nonempty_binary, BinaryString) when
    BinaryString =/= <<>>
->
    {ok, BinaryString};
do_convert_binary_string_to_type(nonempty_binary, <<>>) ->
    {error, [sp_error:type_mismatch(#sp_simple_type{type = nonempty_binary}, <<>>)]};
do_convert_binary_string_to_type(non_neg_integer, BinaryString) ->
    case do_convert_binary_string_to_type(integer, BinaryString) of
        {ok, Value} when Value >= 0 ->
            {ok, Value};
        {ok, Value} ->
            {error, [sp_error:type_mismatch(#sp_simple_type{type = non_neg_integer}, Value)]};
        {error, Reason} ->
            {error, Reason}
    end;
do_convert_binary_string_to_type(pos_integer, BinaryString) ->
    case do_convert_binary_string_to_type(integer, BinaryString) of
        {ok, Value} when Value > 0 ->
            {ok, Value};
        {ok, Value} ->
            {error, [sp_error:type_mismatch(#sp_simple_type{type = pos_integer}, Value)]};
        {error, Reason} ->
            {error, Reason}
    end;
do_convert_binary_string_to_type(neg_integer, BinaryString) ->
    case do_convert_binary_string_to_type(integer, BinaryString) of
        {ok, Value} when Value < 0 ->
            {ok, Value};
        {ok, Value} ->
            {error, [sp_error:type_mismatch(#sp_simple_type{type = neg_integer}, Value)]};
        {error, Reason} ->
            {error, Reason}
    end;
do_convert_binary_string_to_type(Type, BinaryString) ->
    {error, [sp_error:type_mismatch(#sp_simple_type{type = Type}, BinaryString)]}.

-spec try_convert_binary_string_to_literal(
    Type :: #sp_literal{}, BinaryString :: dynamic()
) ->
    {ok, spectra:literal_value()} | {error, [spectra:error()]}.
try_convert_binary_string_to_literal(
    #sp_literal{value = Literal, binary_value = BinaryValue}, BinaryString
) when
    (is_atom(Literal) orelse is_integer(Literal)),
    is_binary(BinaryString),
    BinaryString =:= BinaryValue
->
    {ok, Literal};
try_convert_binary_string_to_literal(
    #sp_literal{value = Literal} = Type, BinaryString
) when is_integer(Literal), is_binary(BinaryString) ->
    case convert_binary_string_to_type(integer, BinaryString) of
        {ok, Literal} ->
            {ok, Literal};
        _ ->
            {error, [sp_error:type_mismatch(Type, BinaryString)]}
    end;
try_convert_binary_string_to_literal(#sp_literal{} = Type, BinaryString) ->
    {error, [sp_error:type_mismatch(Type, BinaryString)]}.

union(Fun, TypeInfo, #sp_union{types = Types} = T, BinaryString, Opts, Config) ->
    case do_first(Fun, TypeInfo, Types, BinaryString, Opts, Config, []) of
        {error, UnionErrors} ->
            {error, [sp_error:no_match(T, BinaryString, UnionErrors)]};
        Result ->
            Result
    end.

do_first(_Fun, _TypeInfo, [], _BinaryString, _Opts, _Config, Errors) ->
    {error, lists:reverse(Errors)};
do_first(Fun, TypeInfo, [Type | Rest], BinaryString, Opts, Config, ErrorsAcc) ->
    case Fun(TypeInfo, Type, BinaryString, Opts, Config) of
        {ok, Result} ->
            {ok, Result};
        {error, Errors} ->
            do_first(Fun, TypeInfo, Rest, BinaryString, Opts, Config, [{Type, Errors} | ErrorsAcc])
    end.

convert_type_to_binary_string(integer, Data) when is_integer(Data) ->
    {ok, integer_to_binary(Data)};
convert_type_to_binary_string(integer, Data) ->
    {error, [sp_error:type_mismatch(#sp_simple_type{type = integer}, Data)]};
convert_type_to_binary_string(float, Data) when is_float(Data) ->
    {ok, float_to_binary(Data)};
convert_type_to_binary_string(float, Data) ->
    {error, [sp_error:type_mismatch(#sp_simple_type{type = float}, Data)]};
convert_type_to_binary_string(number, Data) when is_number(Data) ->
    if
        is_integer(Data) ->
            {ok, integer_to_binary(Data)};
        is_float(Data) ->
            {ok, float_to_binary(Data)}
    end;
convert_type_to_binary_string(number, Data) ->
    {error, [sp_error:type_mismatch(#sp_simple_type{type = number}, Data)]};
convert_type_to_binary_string(boolean, true) ->
    {ok, <<"true">>};
convert_type_to_binary_string(boolean, false) ->
    {ok, <<"false">>};
convert_type_to_binary_string(boolean, Data) ->
    {error, [sp_error:type_mismatch(#sp_simple_type{type = boolean}, Data)]};
convert_type_to_binary_string(atom, Data) when is_atom(Data) ->
    {ok, atom_to_binary(Data, utf8)};
convert_type_to_binary_string(atom, Data) ->
    {error, [sp_error:type_mismatch(#sp_simple_type{type = atom}, Data)]};
convert_type_to_binary_string(string, Data) when is_list(Data) ->
    try unicode:characters_to_binary(Data) of
        DataBinary when is_binary(DataBinary) ->
            {ok, DataBinary};
        _Other ->
            {error, [sp_error:type_mismatch(#sp_simple_type{type = string}, Data)]}
    catch
        error:badarg ->
            {error, [sp_error:type_mismatch(#sp_simple_type{type = string}, Data)]}
    end;
convert_type_to_binary_string(string, Data) ->
    {error, [sp_error:type_mismatch(#sp_simple_type{type = string}, Data)]};
convert_type_to_binary_string(nonempty_string, Data) when is_list(Data), Data =/= [] ->
    try unicode:characters_to_binary(Data) of
        DataBinary when is_binary(DataBinary), DataBinary =/= <<>> ->
            {ok, DataBinary};
        _Other ->
            {error, [sp_error:type_mismatch(#sp_simple_type{type = nonempty_string}, Data)]}
    catch
        error:badarg ->
            {error, [sp_error:type_mismatch(#sp_simple_type{type = nonempty_string}, Data)]}
    end;
convert_type_to_binary_string(nonempty_string, Data) ->
    {error, [sp_error:type_mismatch(#sp_simple_type{type = nonempty_string}, Data)]};
convert_type_to_binary_string(binary, Data) when is_binary(Data) ->
    {ok, Data};
convert_type_to_binary_string(binary, Data) ->
    {error, [sp_error:type_mismatch(#sp_simple_type{type = binary}, Data)]};
convert_type_to_binary_string(nonempty_binary, Data) when
    is_binary(Data), Data =/= <<>>
->
    {ok, Data};
convert_type_to_binary_string(nonempty_binary, Data) ->
    {error, [sp_error:type_mismatch(#sp_simple_type{type = nonempty_binary}, Data)]};
convert_type_to_binary_string(non_neg_integer, Data) when is_integer(Data), Data >= 0 ->
    {ok, integer_to_binary(Data)};
convert_type_to_binary_string(non_neg_integer, Data) ->
    {error, [sp_error:type_mismatch(#sp_simple_type{type = non_neg_integer}, Data)]};
convert_type_to_binary_string(pos_integer, Data) when is_integer(Data), Data > 0 ->
    {ok, integer_to_binary(Data)};
convert_type_to_binary_string(pos_integer, Data) ->
    {error, [sp_error:type_mismatch(#sp_simple_type{type = pos_integer}, Data)]};
convert_type_to_binary_string(neg_integer, Data) when is_integer(Data), Data < 0 ->
    {ok, integer_to_binary(Data)};
convert_type_to_binary_string(neg_integer, Data) ->
    {error, [sp_error:type_mismatch(#sp_simple_type{type = neg_integer}, Data)]};
convert_type_to_binary_string(Type, Data) ->
    {error, [sp_error:type_mismatch(#sp_simple_type{type = Type}, Data)]}.

-spec try_convert_literal_to_binary_string(Literal :: #sp_literal{}, Data :: dynamic()) ->
    {ok, binary()} | {error, [spectra:error()]}.
try_convert_literal_to_binary_string(
    #sp_literal{value = Literal, binary_value = BinaryValue}, Literal
) when is_atom(Literal) orelse is_integer(Literal) ->
    {ok, BinaryValue};
try_convert_literal_to_binary_string(#sp_literal{} = Type, Data) ->
    {error, [sp_error:type_mismatch(Type, Data)]}.

union_to_binary_string(TypeInfo, #sp_union{types = Types} = T, Data, Opts, Config) ->
    case do_first_to_binary_string(TypeInfo, Types, Data, Opts, Config, []) of
        {error, UnionErrors} ->
            {error, [sp_error:no_match(T, Data, UnionErrors)]};
        Result ->
            Result
    end.

do_first_to_binary_string(_TypeInfo, [], _Data, _Opts, _Config, Errors) ->
    {error, lists:reverse(Errors)};
do_first_to_binary_string(TypeInfo, [Type | Rest], Data, Opts, Config, ErrorsAcc) ->
    case to_binary_string(TypeInfo, Type, Data, Opts, Config) of
        {ok, Result} ->
            {ok, Result};
        {error, Errors} ->
            do_first_to_binary_string(TypeInfo, Rest, Data, Opts, Config, [
                {Type, Errors} | ErrorsAcc
            ])
    end.
