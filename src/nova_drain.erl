-module(nova_drain).
-moduledoc false.
%% Graceful shutdown of Nova's listeners, for nova:drain/0 and
%% nova_app:prep_stop/1. See the graceful shutdown guide.

-include_lib("kernel/include/logger.hrl").

-export([
         drain/0,
         drain_timeout/0,
         check_config/0,
         closing/1,
         stop_closing/1
        ]).

%% The shutdown_* keys of the nova application, in milliseconds.
-type opts() :: #{delay := non_neg_integer(),
                  window := non_neg_integer(),
                  timeout := non_neg_integer()}.

%%--------------------------------------------------------------------
%% Drains every listener Nova has started that still exists, with the
%% `shutdown_delay`, `shutdown_close_window` and `shutdown_drain_timeout` of
%% the `nova` application. A no-op when they have all been stopped already.
%%
%% Runs in a process of its own, so the drain finishes even if the caller is
%% killed, as a request handler calling it is when the drain closes its
%% connection. Otherwise the listeners would stay suspended.
%%
%% That process registers as nova_drain. A call while a drain runs waits for
%% it instead of starting a second one, which would stop the listeners and
%% clear the closing flag while the first is still in its window.
-spec drain() -> ok.
drain() ->
    Opts = #{delay => application:get_env(nova, shutdown_delay, 0),
             window => application:get_env(nova, shutdown_close_window, 6000),
             timeout => drain_timeout()},
    await(spawn_monitor(fun() -> run(Opts) end)).

%%--------------------------------------------------------------------
%% The `shutdown_drain_timeout` of the `nova` application, in milliseconds.
%% nova_sup also uses it for Cowboy's goaway_complete_timeout.
-spec drain_timeout() -> non_neg_integer().
drain_timeout() ->
    application:get_env(nova, shutdown_drain_timeout, 15000).

%%--------------------------------------------------------------------
%% Checks the shutdown_* settings that are set, for nova_app to call when Nova
%% starts. A bad value would otherwise only show at shutdown, by crashing the
%% drain and leaving the listeners undrained.
-spec check_config() -> ok | {error, {invalid_shutdown_setting, atom(), term()}}.
check_config() ->
    Keys = [shutdown_delay, shutdown_close_window, shutdown_drain_timeout],
    case [{Key, Value} || Key <- Keys,
                          {ok, Value} <- [application:get_env(nova, Key)],
                          not (is_integer(Value) andalso Value >= 0)] of
        [] -> ok;
        [{Key, Value} | _] -> {error, {invalid_shutdown_setting, Key, Value}}
    end.

%%--------------------------------------------------------------------
%% Drains the listeners among `Listeners` that still exist.
%%
%% 1. Keeps serving for `delay` ms, so load balancers can stop routing here.
%% 2. Stops accepting new connections.
%% 3. Waits until no connections are left, but no longer than `window` ms.
%%    Meanwhile `nova_stream_h` adds `connection: close` to every HTTP/1.1
%%    response, so keep-alive connections close after their next response
%%    instead of between two requests.
%% 4. Asks every connection left to close, all at once. HTTP/2 sends GOAWAY and
%%    lets its open streams finish, for longer than `timeout` by default (see
%%    goaway_complete_timeout in nova_sup). HTTP/1.1 finishes its current
%%    request, or closes at once if idle.
%% 5. Kills the connections still open `timeout` ms after step 4 started, so
%%    the requests still running then get `timeout` to finish. Then stops the
%%    listeners.
-spec drain([ranch:ref()], opts()) -> ok.
drain(Listeners0, #{delay := Delay, window := Window, timeout := Timeout}) ->
    case [Listener || Listener <- Listeners0, exists(Listener)] of
        [] ->
            ok;
        Listeners ->
            case Delay > 0 of
                true ->
                    ?LOG_NOTICE(#{msg => <<"Graceful shutdown started">>, delay_ms => Delay}),
                    timer:sleep(Delay);
                false ->
                    ok
            end,
            ?LOG_NOTICE(#{msg => <<"Suspending listeners">>, listeners => Listeners}),
            [suspend(Listener) || Listener <- Listeners],
            Start = erlang:monotonic_time(millisecond),
            [start_closing(Listener) || Listener <- Listeners],
            try
                await_no_connections(Listeners, Start + Window),
                Deadline = erlang:monotonic_time(millisecond) + Timeout,
                Conns = connections(Listeners),
                ?LOG_NOTICE(#{msg => <<"Closing connections">>, connections => length(Conns)}),
                case close_connections(Conns, Deadline) of
                    [] ->
                        ok;
                    Killed ->
                        ?LOG_WARNING(#{msg => <<"Drain timeout reached, killed connections">>,
                                       connections => length(Killed), timeout_ms => Timeout})
                end,
                ?LOG_NOTICE(#{msg => <<"Stopping listeners">>,
                              drain_ms => erlang:monotonic_time(millisecond) - Start}),
                [nova_sup:stop_listener(Listener) || Listener <- Listeners]
            after
                [stop_closing(Listener) || Listener <- Listeners]
            end,
            ok
    end.

%%--------------------------------------------------------------------
%% Whether responses on the listener should close their connection.
-spec closing(ranch:ref()) -> boolean().
closing(Listener) ->
    persistent_term:get(closing_key(Listener), false).

%%--------------------------------------------------------------------
%% Stops adding `connection: close` on the listener. nova_sup also calls it
%% when it starts a listener, as listener names are reused and a drain killed
%% before its after clause ran would leave the flag set.
-spec stop_closing(ranch:ref()) -> ok.
stop_closing(Listener) ->
    _ = persistent_term:erase(closing_key(Listener)),
    ok.

%%====================================================================
%% Internal functions
%%====================================================================

run(Opts) ->
    try register(?MODULE, self()) of
        true -> drain(nova_sup:listeners(), Opts)
    catch
        error:badarg ->
            case whereis(?MODULE) of
                undefined -> ok;
                Pid -> await({Pid, monitor(process, Pid)})
            end
    end.

await({Pid, Monitor}) ->
    receive
        {'DOWN', Monitor, process, Pid, normal} ->
            ok;
        %% The drain we waited for ended before we monitored it.
        {'DOWN', Monitor, process, Pid, noproc} ->
            ok;
        {'DOWN', Monitor, process, Pid, Reason} ->
            ?LOG_WARNING(#{msg => <<"Drain did not finish">>, reason => Reason}),
            ok
    end.

%% A listener can already be gone, if the application was removed at runtime
%% or drained before.
exists(Listener) ->
    try ranch:get_status(Listener) of
        _Status -> true
    catch
        _Class:_Reason -> false
    end.

%% remove_application/1 can stop a listener while it is drained, so neither
%% suspending a listener nor listing its connections may end the drain early.
suspend(Listener) ->
    try ranch:suspend_listener(Listener) of
        _Result -> ok
    catch
        _Class:_Reason -> ok
    end.

connections(Listeners) ->
    lists:append([procs(Listener) || Listener <- Listeners]).

%% ranch:procs/2 is specified to return undefined and restarting too.
procs(Listener) ->
    try ranch:procs(Listener, connections) of
        Procs -> [Pid || Pid <- Procs, is_pid(Pid)]
    catch
        _Class:_Reason -> []
    end.

start_closing(Listener) ->
    persistent_term:put(closing_key(Listener), true).

closing_key(Listener) ->
    {?MODULE, closing, Listener}.

await_no_connections(Listeners, Until) ->
    case connections(Listeners) =:= [] orelse erlang:monotonic_time(millisecond) >= Until of
        true ->
            ok;
        false ->
            timer:sleep(100),
            await_no_connections(Listeners, Until)
    end.

%% Asks all connections to close at once, waits until Deadline for them to
%% go, then kills the rest and returns them. Stopping the listener would close
%% them too, but Ranch 2 does that one connection supervisor at a time,
%% waiting for each.
close_connections(Pids, Deadline) ->
    Monitors = maps:from_list([{monitor(process, Pid), Pid} || Pid <- Pids]),
    Timeout = max(0, Deadline - erlang:monotonic_time(millisecond)),
    %% sys:terminate/3 makes a Cowboy connection close gracefully, just as a
    %% shutdown from its supervisor does. The call blocks until the connection
    %% has taken the message, so each call gets its own process.
    _ = [spawn(fun() -> ask_to_close(Pid, Timeout) end) || Pid <- Pids],
    Left = await_down(Monitors, Deadline),
    _ = [exit(Pid, kill) || Pid <- Left],
    Left.

ask_to_close(Pid, Timeout) ->
    try
        sys:terminate(Pid, shutdown, Timeout)
    catch
        exit:_ -> ok
    end.

await_down(Monitors, _Deadline) when map_size(Monitors) =:= 0 ->
    [];
await_down(Monitors, Deadline) ->
    Wait = max(0, Deadline - erlang:monotonic_time(millisecond)),
    receive
        {'DOWN', Mon, process, _, _} when is_map_key(Mon, Monitors) ->
            await_down(maps:remove(Mon, Monitors), Deadline)
    after Wait ->
            _ = [demonitor(Mon, [flush]) || Mon <- maps:keys(Monitors)],
            maps:values(Monitors)
    end.
