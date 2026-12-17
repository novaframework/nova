%%% nova:drain/0 against nova_test_app on a real listener, restarted for
%%% every case since the drain stops it. /slow holds a request in flight
%%% until the case lets it reply.
-module(nova_drain_SUITE).

-export([all/0, init_per_testcase/2, end_per_testcase/2]).
%% A stream handler under nova_stream_h, for stream_commands_close_too.
-export([init/3, info/3]).

-export([
         keep_alive_closes_after_next_response/1,
         router_and_crash_responses_close_too/1,
         stream_commands_close_too/1,
         http1_request_in_flight_completes/1,
         http2_request_in_flight_completes/1,
         refuses_new_connections/1,
         kills_connections_after_timeout/1,
         closes_across_supervisors_at_once/1,
         drains_every_listener/1,
         listener_options_set_goaway_complete_timeout/1,
         forgets_drained_listeners/1,
         drain_outlives_its_caller/1,
         new_listener_does_not_close/1,
         second_drain_waits_for_the_first/1,
         listener_removed_while_draining/1,
         refuses_to_start_with_bad_settings/1,
         window_ends_after_its_time/1,
         serves_during_delay/1,
         drains_once/1
        ]).

-include_lib("common_test/include/ct.hrl").
-include_lib("stdlib/include/assert.hrl").

-define(MAX_STREAM_ID, 16#7fffffff).

all() ->
    [
     keep_alive_closes_after_next_response,
     router_and_crash_responses_close_too,
     stream_commands_close_too,
     http1_request_in_flight_completes,
     http2_request_in_flight_completes,
     refuses_new_connections,
     kills_connections_after_timeout,
     closes_across_supervisors_at_once,
     drains_every_listener,
     listener_options_set_goaway_complete_timeout,
     forgets_drained_listeners,
     drain_outlives_its_caller,
     new_listener_does_not_close,
     second_drain_waits_for_the_first,
     listener_removed_while_draining,
     refuses_to_start_with_bad_settings,
     window_ends_after_its_time,
     serves_during_delay,
     drains_once
    ].

init_per_testcase(_TestCase, Config) ->
    Port = free_port(),
    application:load(nova),
    application:set_env(nova, bootstrap_application, nova_test_app),
    application:set_env(nova, cowboy_configuration, #{port => Port}),
    application:set_env(nova, environment, test),
    application:set_env(nova, plugins, []),
    persistent_term:put(nova_test_app_plugin, counters:new(2, [write_concurrency])),
    {ok, _} = application:ensure_all_started(nova_test_app),
    {ok, _} = application:ensure_all_started(gun),
    %% /slow tells this process when a request is in flight.
    application:set_env(nova_test_app, slow_notify, self()),
    [Listener] = nova_sup:listeners(),
    [{port, Port}, {listener, Listener} | Config].

end_per_testcase(_TestCase, _Config) ->
    application:stop(nova_test_app),
    application:unset_env(nova_test_app, slow_notify),
    application:stop(nova),
    %% A case that failed mid-drain would leave it set for the next one.
    _ = persistent_term:erase({nova_drain, closing, nova_listener}),
    _ = [application:unset_env(nova, Key)
         || Key <- [shutdown_delay, shutdown_close_window, shutdown_drain_timeout]],
    %% As in nova_full_app_SUITE: these outlive application:stop/1.
    _ = persistent_term:erase(nova_test_app_plugin),
    _ = persistent_term:erase(nova_dispatch),
    _ = persistent_term:erase(nova_apps),
    ok.

%%====================================================================
%% Cases
%%====================================================================

keep_alive_closes_after_next_response(Config) ->
    Conn = gun_open(Config, http),
    {200, Headers0} = get(Conn, "/"),
    ?assertEqual(false, lists:keyfind(<<"connection">>, 1, Headers0)),
    %% A long window, which ends once no connections are left.
    Drain = start_drain(#{window => 5000}),
    await_closing(Config),
    %% The idle connection is still open, so a request already on its way
    %% gets a response, which closes the connection.
    {200, Headers} = get(Conn, "/"),
    ?assertEqual({<<"connection">>, <<"close">>}, lists:keyfind(<<"connection">>, 1, Headers)),
    ?assertMatch({gun_down, Conn, http, _, []}, await_down(Conn)),
    ?assertMatch(Ms when Ms < 3000, await_drain(Drain)),
    %% A listener started again later on the same ref mustn't close.
    ?assertNot(nova_drain:closing(?config(listener, Config))).

router_and_crash_responses_close_too(Config) ->
    %% nova_stream_h sees the responses no controller returns, too.
    NotFound = gun_open(Config, http),
    Crash = gun_open(Config, http),
    Drain = start_drain(#{window => 5000}),
    await_closing(Config),
    {404, Headers404} = get(NotFound, "/no/such/route"),
    ?assertEqual({<<"connection">>, <<"close">>}, lists:keyfind(<<"connection">>, 1, Headers404)),
    {500, Headers500} = get(Crash, "/crash"),
    ?assertEqual({<<"connection">>, <<"close">>}, lists:keyfind(<<"connection">>, 1, Headers500)),
    _ = await_down(NotFound),
    _ = await_down(Crash),
    ?assertMatch(Ms when Ms < 3000, await_drain(Drain)).

%% A streamed reply starts with a headers command, and Cowboy answers for a
%% request process that died with an error_response. Neither comes from a
%% controller, so this calls nova_stream_h with a stream handler under it.
stream_commands_close_too(Config) ->
    %% An open connection keeps the drain in its close window.
    Conn = gun_open(Config, http),
    Drain = start_drain(#{window => 5000}),
    await_closing(Config),
    Req = #{ref => ?config(listener, Config), headers => #{}},
    {[], State} = nova_stream_h:init(1, Req, #{stream_handlers => [?MODULE]}),
    Commands = [{headers, 200, #{}}, {error_response, 500, #{}, <<>>}, stop],
    {Closing, _} = nova_stream_h:info(1, {commands, Commands}, State),
    ?assertEqual([{headers, 200, #{<<"connection">> => <<"close">>}},
                  {error_response, 500, #{<<"connection">> => <<"close">>}, <<>>},
                  stop],
                 Closing),
    gun:close(Conn),
    _ = await_drain(Drain).

init(_StreamID, _Req, _Opts) ->
    {[], undefined}.

info(_StreamID, {commands, Commands}, State) ->
    {Commands, State}.

http1_request_in_flight_completes(Config) ->
    Busy = gun_open(Config, http),
    Idle = gun_open(Config, http),
    StreamRef = gun:get(Busy, "/slow"),
    Handler = await_in_flight(),
    T0 = erlang:monotonic_time(millisecond),
    Drain = start_drain(#{window => 0, timeout => 10000}),
    %% With no window, the idle connection is closed at once, not killed at
    %% the timeout, while the busy one finishes its request.
    ?assertMatch({gun_down, Idle, http, _, []}, await_down(Idle)),
    ?assert(erlang:monotonic_time(millisecond) - T0 < 5000),
    Handler ! reply,
    {response, nofin, 200, _Headers} = gun:await(Busy, StreamRef),
    ?assertEqual({ok, <<"done">>}, gun:await_body(Busy, StreamRef)),
    ?assertMatch({gun_down, Busy, http, _, []}, await_down(Busy)),
    ?assertMatch(Ms when Ms < 5000, await_drain(Drain)).

http2_request_in_flight_completes(Config) ->
    Conn = gun_open(Config, http2),
    StreamRef = gun:get(Conn, "/slow"),
    Handler = await_in_flight(),
    Drain = start_drain(#{window => 0, timeout => 10000}),
    %% Longer than the 4 s Cowboy allows after GOAWAY by default
    %% (1 s goaway_initial_timeout plus 3 s goaway_complete_timeout).
    timer:sleep(4500),
    Handler ! reply,
    {response, nofin, 200, Headers} = gun:await(Conn, StreamRef),
    ?assertEqual({ok, <<"done">>}, gun:await_body(Conn, StreamRef)),
    %% HTTP/2 has no connection header.
    ?assertEqual(false, lists:keyfind(<<"connection">>, 1, Headers)),
    %% The connection closes once its stream is done, not at the timeout.
    ?assertMatch({gun_down, Conn, http2, _, []}, await_down(Conn)),
    ?assertMatch(Ms when Ms < 8000, await_drain(Drain)).

refuses_new_connections(Config) ->
    Conn = gun_open(Config, http),
    StreamRef = gun:get(Conn, "/slow"),
    Handler = await_in_flight(),
    Drain = start_drain(#{window => 5000}),
    await_closing(Config),
    ?assertEqual({error, econnrefused},
                 gen_tcp:connect("localhost", ?config(port, Config), [binary])),
    Handler ! reply,
    ?assertMatch({response, nofin, 200, _}, gun:await(Conn, StreamRef)),
    _ = await_drain(Drain).

kills_connections_after_timeout(Config) ->
    Conn = gun_open(Config, http2),
    StreamRef = gun:get(Conn, "/slow"),
    Handler = await_in_flight(),
    HandlerMon = monitor(process, Handler),
    %% The handler never replies.
    Drain = start_drain(#{window => 500, timeout => 500}),
    %% The timeout starts when the window ends.
    ?assertMatch(Ms when Ms >= 1000 andalso Ms < 3000, await_drain(Drain)),
    ?assertMatch({gun_down, Conn, http2, _, [StreamRef]}, await_down(Conn)),
    receive
        {'DOWN', HandlerMon, process, Handler, _} -> ok
    after 1000 -> ct:fail(handler_still_running)
    end.

closes_across_supervisors_at_once(Config) ->
    %% Ranch spreads connections over its connection supervisors and stops
    %% those one at a time. An idle HTTP/2 connection whose client ignores
    %% GOAWAY takes about 2 s to close (1 s goaway_initial_timeout, 1 s
    %% linger). gun would close on GOAWAY, so these are raw clients.
    Socks = [h2c_connect(Config) || _ <- lists:seq(1, 30)],
    await_connections(Config, 30),
    case lists:usort([conns_sup(Pid) || Pid <- connections(Config)]) of
        [_] ->
            {skip, "Ranch put every connection on one connection supervisor"};
        _Sups ->
            Drain = start_drain(#{window => 0, timeout => 10000}),
            _ = [?assertEqual(closed, recv_until_closed(Sock)) || Sock <- Socks],
            %% One supervisor at a time would take at least 2 x 2 s.
            ?assertMatch(Ms when Ms < 3500, await_drain(Drain))
    end.

drains_every_listener(Config) ->
    Port = free_port(),
    {ok, nova_test_sub_app, _Host, Port} =
        nova_sup:add_application(nova_test_sub_app, #{port => Port}),
    [Sub] = nova_sup:listeners() -- [?config(listener, Config)],
    SubConfig = [{port, Port}, {listener, Sub} | Config],
    try
        Conn = gun_open(Config, http),
        SubConn = gun_open(SubConfig, http),
        Drain = start_drain(#{window => 5000}),
        await_closing(Config),
        await_closing(SubConfig),
        {200, Headers} = get(Conn, "/"),
        {200, SubHeaders} = get(SubConn, "/hello"),
        ?assertEqual({<<"connection">>, <<"close">>}, lists:keyfind(<<"connection">>, 1, Headers)),
        ?assertEqual({<<"connection">>, <<"close">>}, lists:keyfind(<<"connection">>, 1, SubHeaders)),
        _ = await_drain(Drain),
        ?assertError(_, ranch:get_status(?config(listener, Config))),
        ?assertError(_, ranch:get_status(Sub))
    after
        %% Ranch, not Nova, owns the listener, so a failed drain would
        %% leave it running into the next case.
        _ = cowboy:stop_listener(Sub)
    end.

listener_options_set_goaway_complete_timeout(Config) ->
    %% The suite starts Nova without shutdown_drain_timeout, so its default.
    ?assertMatch(#{goaway_complete_timeout := 15000},
                 ranch:get_protocol_options(?config(listener, Config))),
    Port = free_port(),
    {ok, nova_test_sub_app, _Host, Port} =
        nova_sup:add_application(nova_test_sub_app,
                                 #{port => Port, options => #{goaway_complete_timeout => 1000}}),
    try
        [Sub] = nova_sup:listeners() -- [?config(listener, Config)],
        ?assertMatch(#{goaway_complete_timeout := 1000}, ranch:get_protocol_options(Sub))
    after
        nova_sup:remove_application(nova_test_sub_app)
    end.

forgets_drained_listeners(Config) ->
    SubPort = free_port(),
    {ok, nova_test_sub_app, _, SubPort} =
        nova_sup:add_application(nova_test_sub_app, #{port => SubPort}),
    Drain = start_drain(#{window => 0}),
    _ = await_drain(Drain),
    ?assertEqual([], nova_sup:listeners()),
    %% Its routing table is gone too, so adding the application again
    %% compiles its routes afresh instead of merging into the old ones.
    ?assertEqual(undefined,
                 persistent_term:get({nova_dispatch, nova_test_sub_app, SubPort}, undefined)),
    %% The drained port takes a new listener instead of the stopped one.
    Port = ?config(port, Config),
    {ok, nova_test_sub_app, _Host, Port} =
        nova_sup:add_application(nova_test_sub_app, #{port => Port}),
    try
        [Sub] = nova_sup:listeners(),
        ?assertMatch(running, ranch:get_status(Sub)),
        Conn = gun_open([{listener, Sub} | Config], http),
        ?assertMatch({200, _}, get(Conn, "/hello"))
    after
        nova_sup:remove_application(nova_test_sub_app)
    end.

drain_outlives_its_caller(Config) ->
    Conn = gun_open(Config, http),
    StreamRef = gun:get(Conn, "/slow"),
    Handler = await_in_flight(),
    Drain = start_drain(#{window => 5000}),
    await_closing(Config),
    unlink(Drain),
    exit(Drain, kill),
    Handler ! reply,
    ?assertMatch({response, nofin, 200, _}, gun:await(Conn, StreamRef)),
    %% The drain finishes anyway: it stops the listener and then clears the
    %% flag, so wait for both.
    wait_until(fun() ->
                       nova_sup:listeners() =:= [] andalso
                           not nova_drain:closing(?config(listener, Config))
               end, drain_not_finished).

new_listener_does_not_close(Config) ->
    Port = free_port(),
    Ref = {nova_listener, nova_test_sub_app, Port},
    %% As a drain killed before its after clause ran would leave it.
    persistent_term:put({nova_drain, closing, Ref}, true),
    {ok, nova_test_sub_app, _Host, Port} =
        nova_sup:add_application(nova_test_sub_app, #{port => Port}),
    try
        Conn = gun_open([{port, Port}, {listener, Ref} | Config], http),
        {200, Headers} = get(Conn, "/hello"),
        ?assertEqual(false, lists:keyfind(<<"connection">>, 1, Headers))
    after
        _ = persistent_term:erase({nova_drain, closing, Ref}),
        nova_sup:remove_application(nova_test_sub_app)
    end.

second_drain_waits_for_the_first(Config) ->
    Conn = gun_open(Config, http),
    StreamRef = gun:get(Conn, "/slow"),
    Handler = await_in_flight(),
    First = start_drain(#{window => 5000}),
    await_closing(Config),
    %% Run on its own, this one would kill the request at once.
    Second = start_drain(#{window => 0, timeout => 0}),
    timer:sleep(500),
    %% It is waiting for the first drain, not running one of its own.
    ?assertEqual({current_function, {nova_drain, await, 1}},
                 process_info(Second, current_function)),
    Handler ! reply,
    ?assertMatch({response, nofin, 200, _}, gun:await(Conn, StreamRef)),
    _ = await_drain(First),
    _ = await_drain(Second).

listener_removed_while_draining(Config) ->
    Port = free_port(),
    {ok, nova_test_sub_app, _Host, Port} =
        nova_sup:add_application(nova_test_sub_app, #{port => Port}),
    Conn = gun_open(Config, http),
    StreamRef = gun:get(Conn, "/slow"),
    Handler = await_in_flight(),
    Drain = start_drain(#{window => 5000}),
    await_closing(Config),
    ok = nova_sup:remove_application(nova_test_sub_app),
    timer:sleep(200),
    Handler ! reply,
    ?assertMatch({response, nofin, 200, _}, gun:await(Conn, StreamRef)),
    %% The drain carries on with the listener that is left.
    _ = await_drain(Drain),
    ?assertEqual([], nova_sup:listeners()).

refuses_to_start_with_bad_settings(_Config) ->
    ok = application:stop(nova_test_app),
    ok = application:stop(nova),
    Bad = [{shutdown_close_window, "6000"},
           {shutdown_delay, -1},
           {shutdown_drain_timeout, infinity}],
    [begin
         application:set_env(nova, Key, Value),
         try
             ?assertMatch({error, {nova, {{invalid_shutdown_setting, Key, Value}, _}}},
                          application:ensure_all_started(nova))
         after
             %% Had Nova started, its drain at stop would crash on the bad
             %% setting and leave the listener running into the next suites.
             application:stop(nova),
             cowboy:stop_listener(nova_listener),
             application:unset_env(nova, Key)
         end
     end || {Key, Value} <- Bad].

window_ends_after_its_time(Config) ->
    %% A connection that sends nothing more stays open for the whole window
    %% and is closed after it.
    Conn = gun_open(Config, http),
    Drain = start_drain(#{window => 1000}),
    ?assertMatch(Ms when Ms >= 1000 andalso Ms < 3000, await_drain(Drain)),
    ?assertMatch({gun_down, Conn, http, _, []}, await_down(Conn)).

serves_during_delay(Config) ->
    Drain = start_drain(#{delay => 1000, window => 0}),
    timer:sleep(200),
    Conn = gun_open(Config, http),
    {200, Headers} = get(Conn, "/"),
    %% The listener isn't draining yet.
    ?assertEqual(false, lists:keyfind(<<"connection">>, 1, Headers)),
    ?assertMatch(Ms when Ms >= 1000, await_drain(Drain)).

drains_once(_Config) ->
    %% As when an application calls nova:drain/0 from its prep_stop/1: Nova's
    %% own drain then has nothing left to do, and doesn't wait again.
    ?assertMatch(Ms when Ms >= 2000, await_drain(start_drain(#{delay => 2000}))),
    T0 = erlang:monotonic_time(millisecond),
    ok = application:stop(nova_test_app),
    ok = application:stop(nova),
    ?assert(erlang:monotonic_time(millisecond) - T0 < 1000).

%%====================================================================
%% Helpers
%%====================================================================

%% Runs nova:drain/0 with these shutdown_* settings in another process, as
%% the case has to act while it runs.
start_drain(Opts) ->
    application:set_env(nova, shutdown_delay, maps:get(delay, Opts, 0)),
    application:set_env(nova, shutdown_close_window, maps:get(window, Opts, 5000)),
    application:set_env(nova, shutdown_drain_timeout, maps:get(timeout, Opts, 5000)),
    Self = self(),
    spawn_link(fun() ->
                       T0 = erlang:monotonic_time(millisecond),
                       ok = nova:drain(),
                       Self ! {drained, self(), erlang:monotonic_time(millisecond) - T0}
               end).

await_drain(Drain) ->
    receive
        {drained, Drain, Ms} -> Ms
    after 15000 -> ct:fail(drain_still_running)
    end.

%% The drain starts closing right after it suspends the listener.
await_closing(Config) ->
    wait_until(fun() -> nova_drain:closing(?config(listener, Config)) end, not_closing).

gun_open(Config, Protocol) ->
    Before = length(connections(Config)),
    {ok, Conn} = gun:open("localhost", ?config(port, Config),
                          #{protocols => [Protocol], retry => 0}),
    {ok, Protocol} = gun:await_up(Conn),
    %% gun is up once TCP is, which can be before Ranch has accepted the
    %% connection. A drain started in between would not see it.
    await_connections(Config, Before + 1),
    Conn.

get(Conn, Path) ->
    StreamRef = gun:get(Conn, Path),
    case gun:await(Conn, StreamRef) of
        {response, fin, Status, Headers} ->
            {Status, Headers};
        {response, nofin, Status, Headers} ->
            {ok, _} = gun:await_body(Conn, StreamRef),
            {Status, Headers}
    end.

await_down(Conn) ->
    receive
        Down = {gun_down, Conn, _, _, _} -> Down
    after 5000 -> ct:fail(connection_still_up)
    end.

await_in_flight() ->
    receive
        {in_flight, Handler} -> Handler
    after 5000 -> ct:fail(no_request_in_flight)
    end.

connections(Config) ->
    ranch:procs(?config(listener, Config), connections).

await_connections(Config, N) ->
    wait_until(fun() -> length(connections(Config)) >= N end, {connections_not_accepted, N}).

wait_until(Fun, Failure) ->
    wait_until(Fun, Failure, erlang:monotonic_time(millisecond) + 5000).

wait_until(Fun, Failure, Deadline) ->
    case Fun() of
        true ->
            ok;
        false ->
            case erlang:monotonic_time(millisecond) >= Deadline of
                true -> ct:fail(Failure);
                false -> timer:sleep(10), wait_until(Fun, Failure, Deadline)
            end
    end.

conns_sup(Pid) ->
    {dictionary, Dict} = process_info(Pid, dictionary),
    [Sup | _] = proplists:get_value('$ancestors', Dict),
    Sup.

%% An HTTP/2 connection with prior knowledge: the preface and SETTINGS. The
%% server's frames are left unread until recv_until_closed/1.
h2c_connect(Config) ->
    {ok, Sock} = gen_tcp:connect("localhost", ?config(port, Config), [binary, {active, false}]),
    ok = gen_tcp:send(Sock, [<<"PRI * HTTP/2.0\r\n\r\nSM\r\n\r\n">>, cow_http2:settings(#{})]),
    Sock.

recv_until_closed(Sock) ->
    case gen_tcp:recv(Sock, 0, 5000) of
        {ok, _Data} -> recv_until_closed(Sock);
        {error, closed} -> closed
    end.

free_port() ->
    {ok, Socket} = gen_tcp:listen(0, [{reuseaddr, true}]),
    {ok, Port} = inet:port(Socket),
    ok = gen_tcp:close(Socket),
    Port.
