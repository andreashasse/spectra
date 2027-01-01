-module(perf_benchmark).

-compile(nowarn_unused_type).

-export([run/0]).

-type position() :: 'Developer' | 'Manager' | 'Analyst' | 'Designer'.
-type department() :: 'Marketing' | 'Sales' | 'IT' | 'Finance' | 'HR'.
-type project_status() :: 'Ongoing' | 'Completed' | 'On Hold'.
-type task_status() :: 'Pending' | 'In Progress' | 'Done'.
-type subtask_status() :: 'Not Started' | 'In Progress' | 'Completed'.
-type relation() :: 'Spouse' | 'Child' | 'Parent'.

%% Maps with optional fields
-type contact() :: #{
    email => binary(),
    phone => binary()
}.

-type family_member() :: #{
    relation := relation(),
    name := binary(),
    age => pos_integer(),
    contact := contact()
}.

%% Records for structured data
-record(address, {
    street :: binary(),
    city :: binary(),
    zip_code :: binary(),
    country :: binary()
}).

-record(work_history_entry, {
    company :: binary(),
    role :: binary(),
    duration :: binary()
}).

-record(subtask, {
    subtask_id :: binary(),
    name :: binary(),
    status :: subtask_status()
}).

-record(task, {
    task_id :: binary(),
    description :: binary(),
    status :: task_status(),
    subtasks :: [#subtask{}]
}).

-record(project, {
    project_id :: binary(),
    name :: binary(),
    status :: project_status(),
    tasks :: [#task{}]
}).

-record(employee, {
    employee_id :: pos_integer(),
    name :: binary(),
    age :: pos_integer(),
    position :: position(),
    department :: department(),
    manager :: binary(),
    contact :: contact(),
    address :: #address{},
    family :: [family_member()],
    work_history :: [#work_history_entry{}],
    projects :: [#project{}]
}).

-type employees() :: [#employee{}].

%% Nullable records/maps and typed maps exercising missing-value checks
-type alias_undef() :: undefined.
-type opt_bin() :: binary() | undefined.
-type opt_aliased() :: binary() | alias_undef().
-type opt_both() :: binary() | nil | undefined.

-record(nullable_profile, {
    id :: pos_integer(),
    nickname :: opt_bin(),
    bio :: binary() | undefined,
    notes :: opt_aliased(),
    fallback :: opt_both(),
    manager_note :: binary() | nil,
    secondary_email :: opt_aliased(),
    badge :: integer() | undefined,
    tag :: binary() | undefined,
    label :: binary() | nil
}).

-type nullable_profiles() :: [#nullable_profile{}].

-type nullable_profile_map() :: #{
    id := pos_integer(),
    nickname := opt_bin(),
    bio := binary() | undefined,
    notes := opt_aliased(),
    fallback := opt_both(),
    manager_note := binary() | nil,
    secondary_email := opt_aliased(),
    badge := integer() | undefined,
    tag := binary() | undefined,
    label := binary() | nil
}.

-type nullable_profile_maps() :: [nullable_profile_map()].
-type nullable_metadata() :: #{binary() => opt_aliased()}.

run() ->
    {ok, _} = application:ensure_all_started(spectra),
    application:set_env(spectra, module_types_cache, persistent),
    io:format("~n=== Spectra Performance Benchmark ===~n"),
    io:format("Loading sample data from test/sample10k.json...~n"),

    {ok, JsonBinary} = file:read_file("test/sample10k.json"),
    Size = byte_size(JsonBinary),
    io:format("File size: ~p bytes (~.2f KB)~n~n", [Size, Size / 1024]),

    % First decode to get the Erlang data for encoding benchmark
    {ok, Employees} = spectra:decode(json, ?MODULE, employees, JsonBinary),

    % Run decode benchmark
    io:format("=== JSON Decode Benchmark ===~n"),
    run_decode_benchmark(JsonBinary),

    % Run encode benchmark
    io:format("~n=== JSON Encode Benchmark ===~n"),
    run_encode_benchmark(Employees),

    % Nullable records/maps and typed map benchmarks
    AbsentJson = iolist_to_binary(json:encode([#{<<"id">> => I} || I <- lists:seq(1, 100)])),
    {ok, NullProfiles} = spectra:decode(json, ?MODULE, nullable_profiles, AbsentJson),
    PresentMaps = [
        #{
            id => I,
            nickname => <<"nick">>,
            bio => <<"bio">>,
            notes => <<"notes">>,
            fallback => <<"fb">>,
            manager_note => <<"mgr">>,
            secondary_email => <<"a@b.com">>,
            badge => 42,
            tag => <<"t">>,
            label => <<"lbl">>
        }
     || I <- lists:seq(1, 100)
    ],
    TypedMap =
        #{
            integer_to_binary(I) =>
                case I rem 5 of
                    0 -> <<"value">>;
                    _ -> undefined
                end
         || I <- lists:seq(1, 500)
        },

    io:format("~n=== Nullable Records Decode (absent fields, 100 items) ===~n"),
    run_benchmark(
        fun() -> {ok, _} = spectra:decode(json, ?MODULE, nullable_profiles, AbsentJson) end,
        "decode"
    ),

    io:format("~n=== Nullable Records Encode (nil/undefined fields, 100 items) ===~n"),
    run_benchmark(
        fun() -> {ok, _} = spectra:encode(json, ?MODULE, nullable_profiles, NullProfiles) end,
        "encode"
    ),

    io:format("~n=== Nullable Maps Encode (present non-nil fields, 100 items) ===~n"),
    run_benchmark(
        fun() -> {ok, _} = spectra:encode(json, ?MODULE, nullable_profile_maps, PresentMaps) end,
        "encode"
    ),

    io:format("~n=== Typed Map Encode (500 entries, 400 undefined + 100 binary) ===~n"),
    run_benchmark(
        fun() -> {ok, _} = spectra:encode(json, ?MODULE, nullable_metadata, TypedMap) end,
        "encode"
    ),

    ok.

run_decode_benchmark(JsonBinary) ->
    DecodeFun = fun() ->
        {ok, _} = spectra:decode(json, ?MODULE, employees, JsonBinary)
    end,
    run_benchmark(DecodeFun, "decode").

run_encode_benchmark(Employees) ->
    EncodeFun = fun() ->
        {ok, _} = spectra:encode(json, ?MODULE, employees, Employees)
    end,
    run_benchmark(EncodeFun, "encode").

run_benchmark(Fun, Operation) ->
    % Warm up
    io:format("Warming up (5 iterations)...~n"),
    _ = [Fun() || _ <- lists:seq(1, 5)],
    erlang:garbage_collect(),

    % Run benchmark
    Iterations = 1000,
    io:format("Running benchmark (~p iterations)...~n", [Iterations]),

    Times = [
        begin
            {Time, _Result} = timer:tc(Fun),
            Time
        end
     || _ <- lists:seq(1, Iterations)
    ],

    SortedTimes = lists:sort(Times),
    MinTime = lists:min(Times),
    MaxTime = lists:max(Times),
    MeanTime = lists:sum(Times) / length(Times),
    MedianTime = lists:nth(length(Times) div 2, SortedTimes),

    Variance = lists:sum([math:pow(T - MeanTime, 2) || T <- Times]) / length(Times),
    StdDev = math:sqrt(Variance),

    io:format("~n--- Results ---~n"),
    io:format("Mean time:   ~.3f ms~n", [MeanTime / 1000]),
    io:format("Median time: ~.3f ms~n", [MedianTime / 1000]),
    io:format("Min time:    ~.3f ms~n", [MinTime / 1000]),
    io:format("Max time:    ~.3f ms~n", [MaxTime / 1000]),
    io:format("Std dev:     ~.3f ms~n", [StdDev / 1000]),
    io:format("Throughput:  ~.2f ~ss/sec~n", [1000000 / MeanTime, Operation]),

    ok.
