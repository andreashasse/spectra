-module(sp_type_generators).

-include_lib("proper/include/proper.hrl").

-include("../include/spectra_internal.hrl").

-export([
    sp_type/0,
    sp_simple_type/0,
    sp_tuple/0,
    sp_map/0,
    sp_rec/0,
    sp_type_with_variables/0,
    sp_function/0,
    sp_union/0,
    sp_literal/0,
    sp_rec_ref/0,
    sp_remote_type/0,
    sp_maybe_improper_list/0,
    sp_nonempty_improper_list/0,
    sp_user_type_ref/0,
    sp_var/0,
    sp_range/0,
    sp_list/0,
    sp_nonempty_list/0,
    map_field/0
]).

%% Simple type generator
simple_type_atom() ->
    frequency([
        {10, integer},
        {10, non_neg_integer},
        {10, neg_integer},
        {10, pos_integer},
        {10, float},
        {10, number},
        {10, boolean},
        {10, atom},
        {10, string},
        {10, nonempty_string},
        {10, binary},
        {10, nonempty_binary},
        {1, bitstring},
        {1, nonempty_bitstring},
        {1, term},
        {1, reference},
        {1, pid},
        {1, port},
        {10, iolist},
        {10, iodata},
        {10, map}
    ]).

sp_simple_type() ->
    ?LET(Type, simple_type_atom(), #sp_simple_type{type = Type}).

%% Tuple generator
sp_tuple() ->
    ?SIZED(Size, sp_tuple(Size)).

sp_tuple(Size) ->
    ?LET(
        Len,
        choose(0, Size),
        oneof([
            #sp_tuple{fields = any},
            ?LET(
                Fields,
                vector(Len, sp_type(Size)),
                shrink_tuple_gen(Fields)
            )
        ])
    ).

%% Generator for tuples with shrinking support
shrink_tuple_gen([]) ->
    #sp_tuple{fields = []};
shrink_tuple_gen(Fields) ->
    ?SHRINK(
        #sp_tuple{fields = Fields},
        % Try simpler tuple with 'any' fields, then individual field types
        [exactly(#sp_tuple{fields = any})] ++ [exactly(F) || F <- Fields]
    ).

%% Binary field name generator — usually the atom default, occasionally a camelCase alias
my_json_field_name() ->
    frequency([
        {3, ?LET(A, my_atom(), atom_to_binary(A, utf8))},
        {1,
            oneof([
                <<"firstName">>,
                <<"lastName">>,
                <<"userId">>,
                <<"itemId">>,
                <<"createdAt">>,
                <<"updatedAt">>
            ])}
    ]).

%% Map field generator
map_field() ->
    ?SIZED(Size, map_field(Size)).

map_field(Size) ->
    oneof([
        ?LET(
            {Name, BinaryName, Type},
            {my_atom(), my_json_field_name(), sp_type(Size)},
            #literal_map_field{
                kind = assoc,
                name = Name,
                binary_name = BinaryName,
                val_type = Type
            }
        ),
        ?LET(
            {Name, BinaryName, Type},
            {my_atom(), my_json_field_name(), sp_type(Size)},
            #literal_map_field{
                kind = exact,
                name = Name,
                binary_name = BinaryName,
                val_type = Type
            }
        ),
        ?LET(
            {KeyType, ValueType},
            {sp_type(Size), sp_type(Size)},
            #typed_map_field{
                kind = assoc,
                key_type = KeyType,
                val_type = ValueType
            }
        ),
        ?LET(
            {KeyType, ValueType},
            {sp_type(Size), sp_type(Size)},
            #typed_map_field{
                kind = exact,
                key_type = KeyType,
                val_type = ValueType
            }
        )
    ]).

%% Map generator
sp_map() ->
    ?SIZED(Size, sp_map(Size)).

sp_map(Size) ->
    ?LET(
        Len,
        choose(0, Size),
        ?LET(
            Fields0,
            vector(Len, map_field(Size)),
            shrink_map_gen(
                dedupe_by(fun map_field_bin_key/1, dedupe_by(fun map_field_key/1, Fields0))
            )
        )
    ).

map_field_key(#literal_map_field{name = Name}) -> {literal, Name};
map_field_key(#typed_map_field{key_type = KT}) -> {typed, KT}.

map_field_bin_key(#literal_map_field{binary_name = BN}) -> {literal_bin, BN};
map_field_bin_key(#typed_map_field{key_type = KT}) -> {typed, KT}.

%% Generator for maps with shrinking support
shrink_map_gen([]) ->
    #sp_map{fields = []};
shrink_map_gen(_Fields) ->
    % Always try empty map as simpler alternative
    ?SHRINK(
        #sp_map{fields = _Fields},
        [exactly(#sp_map{fields = []})]
    ).

%% Record generator
sp_rec() ->
    ?SIZED(Size, sp_rec(Size)).

sp_rec_field(Size) ->
    ?LET(
        {FieldName, BinaryName, FieldType},
        {my_atom(), my_json_field_name(), sp_type(Size)},
        #sp_rec_field{
            name = FieldName,
            binary_name = BinaryName,
            type = FieldType
        }
    ).

sp_rec(Size) ->
    ?LET(
        Len,
        choose(1, max(1, Size)),
        ?LET(
            {Name, Fields0},
            {my_atom(), non_empty(vector(Len, sp_rec_field(Size)))},
            begin
                Fields1 = dedupe_by(fun(#sp_rec_field{name = FN}) -> FN end, Fields0),
                Fields = dedupe_by(fun(#sp_rec_field{binary_name = BN}) -> BN end, Fields1),
                #sp_rec{
                    name = Name,
                    fields = Fields,
                    % Arity is number of fields + 1 for the tag
                    arity = length(Fields) + 1
                }
            end
        )
    ).

dedupe_by(KeyFun, List) ->
    {Unique, _Seen} =
        lists:foldl(
            fun(Item, {Acc, Seen}) ->
                Key = KeyFun(Item),
                case sets:is_element(Key, Seen) of
                    true -> {Acc, Seen};
                    false -> {[Item | Acc], sets:add_element(Key, Seen)}
                end
            end,
            {[], sets:new()},
            List
        ),
    lists:reverse(Unique).

%% Type with variables generator
sp_type_with_variables() ->
    ?SIZED(Size, sp_type_with_variables(Size)).

sp_type_with_variables(Size) ->
    ?LET(
        Len,
        choose(1, max(1, Size)),
        ?LET(
            {Type, Vars},
            {sp_type(Size), vector(Len, my_atom())},
            #sp_type_with_variables{type = Type, vars = Vars}
        )
    ).

%% Function generator
sp_function() ->
    ?SIZED(Size, sp_function(Size)).

sp_function(Size) ->
    oneof([
        ?LET(Return, sp_type(Size), #sp_function{args = any, return = Return}),
        ?LET(
            {Args, Return},
            {sp_type(Size), sp_type(Size)},
            #sp_function{args = Args, return = Return}
        )
    ]).

%% Union generator
sp_union() ->
    ?SIZED(Size, sp_union(Size)).

sp_union(Size) ->
    ?LET(
        Len,
        choose(1, max(1, Size)),
        ?LET(
            Types,
            non_empty(vector(Len, sp_type(Size))),
            shrink_union_gen(Types)
        )
    ).

%% Generator for unions with shrinking support
%% When shrinking, try each individual type from the union (unwrap union wrapper)
shrink_union_gen([SingleType]) ->
    % If we only have one type, just return it (unwrap the union)
    SingleType;
shrink_union_gen(Types) ->
    % Build the union, but provide shrinking alternatives
    ?SHRINK(
        #sp_union{types = Types},
        % Try each individual type from the union (unwrap union to single type)
        [exactly(T) || T <- Types]
    ).

%% Literal generator
sp_literal() ->
    ?SIZED(Size, sp_literal(Size)).

sp_literal(_Size) ->
    ?LET(
        Value,
        oneof([
            integer(),
            boolean(),
            my_atom(),
            []
        ]),
        #sp_literal{value = Value, binary_value = literal_binary_value(Value)}
    ).

literal_binary_value(V) when is_atom(V) -> atom_to_binary(V, utf8);
literal_binary_value(V) when is_integer(V) -> integer_to_binary(V);
literal_binary_value([]) -> <<"[]">>.

%% Record reference generator
record_field(Size) ->
    ?LET({FieldName, Type}, {my_atom(), sp_type(Size)}, {FieldName, Type}).

sp_rec_ref() ->
    ?SIZED(Size, sp_rec_ref(Size)).

sp_rec_ref(Size) ->
    ?LET(
        Len,
        choose(0, Size),
        ?LET(
            FieldTypes,
            vector(Len, record_field(Size)),
            #sp_rec_ref{
                record_name = known_record_name(),
                field_types = FieldTypes
            }
        )
    ).

known_record_name() ->
    oneof([my_record, user_record, data_record]).

%% Remote type generator
sp_remote_type() ->
    ?SIZED(Size, sp_remote_type(Size)).

sp_remote_type(Size) ->
    oneof([
        sp_plain_remote_type(Size),
        sp_codec_remote_type()
    ]).

sp_plain_remote_type(Size) ->
    ?LET(
        Len,
        choose(0, Size),
        ?LET(
            Args,
            vector(Len, sp_type(Size)),
            #sp_remote_type{
                mfargs = {known_plain_module(), known_plain_type_name(), Args},
                arity = length(Args)
            }
        )
    ).

%% Remote types backed by a codec module — no args needed, module provides the codec
sp_codec_remote_type() ->
    oneof([
        #sp_remote_type{mfargs = {codec_geo_module, point, []}, arity = 0}
    ]).

known_plain_module() ->
    %% Use prop_json_encode_schema_consistency as it's guaranteed to be loaded
    prop_json_encode_schema_consistency.

%% Maybe improper list generator
sp_maybe_improper_list() ->
    ?SIZED(Size, sp_maybe_improper_list(Size)).

sp_maybe_improper_list(Size) ->
    Childsize = Size div 2,
    ?LET(
        {Elements, Tail},
        {sp_type(Childsize), sp_type(Childsize)},
        ?SHRINK(
            #sp_maybe_improper_list{elements = Elements, tail = Tail},
            [exactly(#sp_list{type = Elements}), exactly(Elements)]
        )
    ).

%% Nonempty improper list generator
sp_nonempty_improper_list() ->
    ?SIZED(Size, sp_nonempty_improper_list(Size)).

sp_nonempty_improper_list(Size) ->
    ?LET(
        {Elements, Tail},
        {sp_type(Size), sp_type(Size)},
        ?SHRINK(
            #sp_nonempty_improper_list{elements = Elements, tail = Tail},
            [exactly(#sp_maybe_improper_list{elements = Elements, tail = Tail}), exactly(Elements)]
        )
    ).

%% User type reference generator
sp_user_type_ref() ->
    ?SIZED(Size, sp_user_type_ref(Size)).

sp_user_type_ref(Size) ->
    ?LET(
        Len,
        choose(0, Size),
        ?LET(
            Variables,
            vector(Len, sp_type(Size)),
            #sp_user_type_ref{
                type_name = known_plain_type_name(),
                variables = Variables,
                arity = length(Variables)
            }
        )
    ).

known_plain_type_name() ->
    oneof([my_type, my_string_type, my_int_type]).

%% Variable generator
sp_var() ->
    ?LET(Name, my_atom(), #sp_var{name = Name}).

%% Range generator
sp_range() ->
    ?LET(
        {Lower, Upper},
        {integer(), integer()},
        #sp_range{
            type = integer,
            lower_bound = min(Lower, Upper),
            upper_bound = max(Lower, Upper)
        }
    ).

%% List generator
sp_list() ->
    ?SIZED(Size, sp_list(Size)).

sp_list(Size) ->
    ?LET(
        Type,
        sp_type(Size),
        ?SHRINK(#sp_list{type = Type}, [exactly(Type)])
    ).

%% Nonempty list generator
sp_nonempty_list() ->
    ?SIZED(Size, sp_nonempty_list(Size)).

sp_nonempty_list(Size) ->
    ?LET(
        Type,
        sp_type(Size),
        ?SHRINK(
            #sp_nonempty_list{type = Type},
            [exactly(#sp_list{type = Type}), exactly(Type)]
        )
    ).

%% Main sp_type generator - generates any possible sp_type() value
sp_type() ->
    ?SIZED(Size, sp_type(Size)).

sp_type(0) ->
    oneof([sp_simple_type(), sp_literal(1), sp_range()]);
sp_type(Size) ->
    ChildSize = Size div 2,
    frequency([
        {10, sp_simple_type()},
        {10, sp_literal(Size)},
        {10, sp_range()},
        %{10, sp_var()}, FIXME: Need to understand this better.
        {1, sp_tuple(ChildSize)},
        {10, sp_map(ChildSize)},
        {10, sp_rec(ChildSize)},
        %{10, sp_type_with_variables(ChildSize)}, FIXME: Need to generate this better
        {1, sp_function(ChildSize)},
        {10, sp_union(ChildSize)},
        {1, sp_rec_ref(ChildSize)},
        {1, sp_remote_type(ChildSize)},
        {10, sp_maybe_improper_list(ChildSize)},
        {10, sp_nonempty_improper_list(ChildSize)},
        %{1, sp_user_type_ref(ChildSize)}, FIXME: Need to generate this better
        {10, sp_list(ChildSize)},
        {10, sp_nonempty_list(ChildSize)}
    ]).

my_atom() ->
    oneof([atom1, atom2, atom3, atom4, atom5]).
