-module(nova_once).
-moduledoc false.

-export([init/0, first/1, per_interval/2, forget/1]).

-define(MAX_KEYS, 10000).

-doc """
Creates the table the keys are kept in. `nova_sup` calls it when Nova starts,
so that the table lives as long as Nova does. The first call to `first/1` or
`per_interval/2` creates it when it is not there, as in a test that runs
without Nova.
""".
-spec init() -> ok.
init() ->
    _ = table(),
    ok.

-doc """
Whether this is the first call with `Key` since Nova started. A caller logs
when it is, so that what every request can cause is logged once. A key is
built from code or configuration, never from a request: the table holds at
most 10000 keys, and once it is full every call is told `false`.
""".
-spec first(Key :: term()) -> boolean().
first(Key) ->
    Table = table(),
    ets:info(Table, size) < ?MAX_KEYS andalso ets:insert_new(Table, {{first, Key}}).

-doc """
Whether a caller may log about `Key` now: `{true, Skipped}` for the first
call and then once every `Interval` milliseconds on the node, `false` in
between. `Skipped` is the number of calls that were told `false` since the
last `true`. For what a request can cause over and over, where the first
occurrence is not the only one worth a line.
""".
-spec per_interval(Key :: term(), Interval :: pos_integer()) -> {true, Skipped :: non_neg_integer()} | false.
per_interval(Key, Interval) ->
    Now = erlang:monotonic_time(millisecond),
    Cell = cell(Key, Now - Interval),
    Last = atomics:get(Cell, 1),
    case Now - Last >= Interval andalso atomics:compare_exchange(Cell, 1, Last, Now) =:= ok of
        true ->
            {true, atomics:exchange(Cell, 2, 0)};
        false ->
            atomics:add(Cell, 2, 1),
            false
    end.

-doc """
Forgets every call with `Key`, so that the next one is the first again. For
the tests of what is logged once.
""".
-spec forget(Key :: term()) -> ok.
forget(Key) ->
    Table = table(),
    true = ets:delete(Table, {first, Key}),
    true = ets:delete(Table, {interval, Key}),
    ok.

-spec cell(term(), integer()) -> atomics:atomics_ref().
cell(Key, Last) ->
    Table = table(),
    case stored_cell(Table, Key) of
        undefined ->
            Cell = atomics:new(2, [{signed, true}]),
            atomics:put(Cell, 1, Last),
            case ets:insert_new(Table, {{interval, Key}, Cell}) of
                true -> Cell;
                false -> stored_cell(Table, Key)
            end;
        Cell ->
            Cell
    end.

-spec stored_cell(atom(), term()) -> dynamic().
stored_cell(Table, Key) ->
    ets:lookup_element(Table, {interval, Key}, 2, undefined).

table() ->
    case ets:whereis(?MODULE) of
        undefined -> new_table();
        _Tid -> ?MODULE
    end.

new_table() ->
    try
        ets:new(?MODULE, [named_table, public, set, {read_concurrency, true}, {write_concurrency, true}])
    catch
        error:badarg -> ?MODULE
    end.
