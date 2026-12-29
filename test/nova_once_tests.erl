-module(nova_once_tests).
-include_lib("eunit/include/eunit.hrl").

first_test() ->
    Key = {?MODULE, make_ref()},
    Other = {?MODULE, make_ref()},
    try
        ?assert(nova_once:first(Key)),
        ?assertNot(nova_once:first(Key)),
        ?assert(nova_once:first(Other)),
        ?assertNot(nova_once:first(Key))
    after
        nova_once:forget(Key),
        nova_once:forget(Other)
    end.

forget_test() ->
    Key = {?MODULE, make_ref()},
    ?assert(nova_once:first(Key)),
    ok = nova_once:forget(Key),
    ?assert(nova_once:first(Key)),
    ok = nova_once:forget(Key),
    ok = nova_once:forget(Key).

%% Keys never go into persistent_term, so adding one copies nothing.
no_persistent_term_test() ->
    Key = {?MODULE, make_ref()},
    Before = persistent_term:info(),
    try
        ?assert(nova_once:first(Key)),
        ?assertEqual(Before, persistent_term:info())
    after
        nova_once:forget(Key)
    end.

%% A full table tells every new key false and keeps the keys it has.
full_test() ->
    ok = nova_once:init(),
    Room = case ets:info(nova_once, size) of Size when is_integer(Size) -> 10000 - Size end,
    Keys = [{?MODULE, full, N} || N <- lists:seq(1, Room)],
    Late = {?MODULE, make_ref()},
    try
        ?assert(lists:all(fun nova_once:first/1, Keys)),
        ?assertNot(nova_once:first(Late)),
        ?assertNot(nova_once:first(hd(Keys)))
    after
        lists:foreach(fun nova_once:forget/1, [Late | Keys])
    end,
    ?assert(nova_once:first(Late)),
    nova_once:forget(Late).

%% Two processes asking at the same moment: exactly one is told true.
concurrent_test() ->
    Key = {?MODULE, make_ref()},
    Self = self(),
    try
        [spawn(fun() -> Self ! {first, nova_once:first(Key)} end) || _ <- lists:seq(1, 50)],
        Answers = [receive {first, Answer} -> Answer end || _ <- lists:seq(1, 50)],
        ?assertEqual(1, length([true || true <- Answers]))
    after
        nova_once:forget(Key)
    end.

%% A table that a process made before Nova started is taken over by init/0,
%% and keeps its keys when that process goes.
init_takes_table_test() ->
    Self = self(),
    true = ets:whereis(nova_once) =:= undefined orelse ets:delete(nova_once),
    Key = {?MODULE, make_ref()},
    Maker = spawn(fun() -> nova_once:first({?MODULE, made}), Self ! made, receive stop -> ok end end),
    receive made -> ok end,
    ?assertEqual(Maker, ets:info(nova_once, owner)),
    ok = nova_once:init(),
    ?assertEqual(Self, ets:info(nova_once, owner)),
    ?assert(nova_once:first(Key)),
    Ref = monitor(process, Maker),
    Maker ! stop,
    receive {'DOWN', Ref, process, Maker, _} -> ok end,
    ?assertNot(nova_once:first(Key)),
    ok = nova_once:init(),
    ?assertNot(nova_once:first(Key)),
    nova_once:forget(Key).
