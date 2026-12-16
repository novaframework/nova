-module(nova_once).
-moduledoc false.

-export([init/0, first/1, forget/1]).

-define(MAX_KEYS, 10000).

-doc """
Creates the table the keys are kept in. `nova_sup` calls it when Nova starts,
so that the table lives as long as Nova does. The first call to `first/1`
creates it when it is not there, as in a test that runs without Nova.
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
Forgets every call with `Key`, so that the next one is the first again. For
the tests of what is logged once.
""".
-spec forget(Key :: term()) -> ok.
forget(Key) ->
    true = ets:delete(table(), {first, Key}),
    ok.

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
