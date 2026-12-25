%%%-------------------------------------------------------------------
-module(nova_app).
-moduledoc "Nova application behaviour callback".

-behaviour(application).

%% Application callbacks
-export([start/2, prep_stop/1, stop/1]).

%%====================================================================
%% API
%%====================================================================

-doc false.
start(_StartType, _StartArgs) ->
    case nova_drain:check_config() of
        ok -> nova_sup:start_link();
        {error, Reason} -> {error, Reason}
    end.

%% Drains the listeners that are still running. An application that calls
%% nova:drain/0 from its own prep_stop/1 has drained them already.
-doc false.
prep_stop(State) ->
    nova_drain:drain(),
    State.

-doc false.
stop(_State) ->
    ok.
