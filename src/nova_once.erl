-module(nova_once).
-moduledoc false.

-export([init/0, first/1, forget/1]).

-define(MAX_KEYS, 10000).

-doc """
Creates the table the keys are kept in. `nova_sup` calls it when Nova starts,
so that the table lives as long as Nova does. The first call to `first/1`
creates it when it is not there, as in a test that runs without Nova. A table
that another process made before Nova started is made again, owned by the
caller, so that it does not go when that process does.
""".
-spec init() -> ok.
init() ->
    Self = self(),
    case ets:info(?MODULE, owner) of
        Self ->
            ok;
        undefined ->
            _ = new_table(),
            ok;
        _Other ->
            true = ets:delete(?MODULE),
            _ = new_table(),
            ok
    end.

-doc """
Whether this is the first call with `Key` since Nova started. A caller logs
when it is, so that what every request can cause is logged once. A key is
built from code or configuration, never from a request: once the table holds
10000 keys every new key is told `false`. Callers that ask at the moment it
fills up can each add one more. A table that has just gone tells `true`, so
that a warning is logged rather than lost.
""".
-spec first(Key :: term()) -> boolean().
first(Key) ->
    Table = table(),
    case ets:info(Table, size) of
        Size when is_integer(Size), Size < ?MAX_KEYS -> ets:insert_new(Table, {{first, Key}});
        Size when is_integer(Size) -> false;
        undefined -> true
    end.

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
