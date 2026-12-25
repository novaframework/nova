%%%-------------------------------------------------------------------
%%% Copyright (C) 2020, Niclas Axelsson
%%% Created : 12 Feb 2020 by Niclas Axelsson <niclas@burbas.se>
%%%-------------------------------------------------------------------
-module(nova_handlers).
-moduledoc """
Registry of the handlers that turn a controller's return value into a response.

When a controller returns a tuple, Nova looks up the handler registered under the tuple's first element and calls it as `Handler(Return, Callback, Req)`: the whole return value, the controller fun that produced it, and the Cowboy request. Plugins that stop a request with a controller-style return go through the same lookup. Nova registers handlers for `json`, `ok`, `view`, `status`, `redirect`, `sendfile` and `ws` when this server starts.

A custom handler is a function of arity 3:

```erlang
%% my_handler.erl
-export([init/0, handle_console/3]).

init() ->
    nova_handlers:register_handler(console, fun my_handler:handle_console/3).

handle_console({console, Format, Args}, Callback, Req) ->
    {module, Module} = erlang:fun_info(Callback, module),
    {name, Function} = erlang:fun_info(Callback, name),
    io:format("~p:~p returned console output~n", [Module, Function]),
    io:format(Format, Args),
    {ok, cowboy_req:set_resp_body(<<"ok">>, Req#{resp_status_code => 200})}.
```

Call `init/0` from your application, for example its supervisor, before requests arrive. A controller can then return `{console, Format, Args}` and Nova calls `my_handler:handle_console/3`.

A handler must return `{ok, Req}`. Nova replies with the status in the request's `resp_status_code` (200 if unset) and whatever headers and body the handler set on `Req`. Any other return is treated as a crash, which for a controller return renders a 500 page.

The `ws` handler is the exception: it takes two arguments, the controller's return and the websocket state, and returns what Cowboy expects from a websocket callback.
""".

-behaviour(gen_server).

%% API
-export([
         start_link/0,
         register_handler/2,
         unregister_handler/1,
         get_handler/1
        ]).

%% gen_server callbacks
-export([
         init/1,
         handle_call/3,
         handle_cast/2,
         handle_info/2,
         terminate/2,
         code_change/3,
         format_status/1
        ]).

-include_lib("kernel/include/logger.hrl").

-define(SERVER, ?MODULE).

-define(HANDLERS_TABLE, nova_handlers_table).

-doc "What a handler returns: `{ok, Req}`, or for the `ws` handler the updated websocket state, or `{stop, State}` to close the connection.".
-type handler_return() :: {ok, Req :: cowboy_req:req()} |
                          nova_ws_handler:nova_ws_state() |
                          {stop, nova_ws_handler:nova_ws_state()}.

-export_type([handler_return/0]).

-doc "A registered handler: a `{Module, Function}` pair or a fun.".
-type handler_callback() :: {Module :: atom(), Function :: atom()} |
                            fun((...) -> handler_return()).

-record(state, {

               }).

%%%===================================================================
%%% API
%%%===================================================================

%%--------------------------------------------------------------------
%% Starts the server
-doc false.
-spec start_link() -> {ok, Pid :: pid()} |
                      {error, Error :: {already_started, pid()}} |
                      {error, Error :: term()} |
                      ignore.
start_link() ->
    gen_server:start_link({local, ?SERVER}, ?MODULE, [], []).


%%--------------------------------------------------------------------
-doc """
Registers a new handler. This can then be used in a nova controller by returning a tuple where the first element is the name of the handler.

A fun is stored as given; a `{Module, Function}` pair is stored as `fun Module:Function/3`. Any other callback, such as a bare module name, is refused with `{error, invalid_callback}`.

Otherwise registration is asynchronous and returns `ok`. If a handler is already registered under `Handle` the existing one is kept and an error is logged.
""".
-spec register_handler(Handle :: atom(), Callback :: handler_callback()) ->
                              ok | {error, invalid_callback}.
register_handler(Handle, Callback) ->
    case to_fun(Callback) of
        {ok, _Fun} ->
            gen_server:cast(?SERVER, {register_handler, Handle, Callback});
        error ->
            ?LOG_ERROR(#{msg => ~"Invalid handler callback", handler => Handle, callback => Callback}),
            {error, invalid_callback}
    end.

%%--------------------------------------------------------------------
-doc "Unregisters a handler and makes it unavailable for all controllers.".
-spec unregister_handler(Handle :: atom()) -> ok.
unregister_handler(Handle) ->
    ok = gen_server:call(?SERVER, {unregister_handler, Handle}),
    ok.

%%--------------------------------------------------------------------
-doc "Fetches the handler identified with 'Handle' and returns the callback function for it.".
-spec get_handler(Handle :: atom()) -> {ok, Callback :: handler_callback()} |
                                       {error, not_found}.
get_handler(Handle) ->
    case ets:lookup(?HANDLERS_TABLE, Handle) of
        [] ->
            {error, not_found};
        [{Handle, Callback}] when is_function(Callback) ->
            {ok, Callback}
    end.

%%%===================================================================
%%% gen_server callbacks
%%%===================================================================

%%--------------------------------------------------------------------
%% Initializes the server
-doc false.
-spec init(Args :: term()) -> {ok, State :: term()} |
                              {ok, State :: term(), Timeout :: timeout()} |
                              {ok, State :: term(), hibernate} |
                              {stop, Reason :: term()} |
                              ignore.
init([]) ->
    process_flag(trap_exit, true),
    ets:new(?HANDLERS_TABLE, [named_table, set, protected]),
    %% Inserted directly rather than cast to ourselves: register_handler/2 is
    %% asynchronous, so the defaults would not be guaranteed to exist when
    %% start_link/0 returns.
    ets:insert(?HANDLERS_TABLE, [{json, fun nova_basic_handler:handle_json/3},
                                 {ok, fun nova_basic_handler:handle_ok/3},
                                 {status, fun nova_basic_handler:handle_status/3},
                                 {redirect, fun nova_basic_handler:handle_redirect/3},
                                 {sendfile, fun nova_basic_handler:handle_sendfile/3},
                                 {ws, fun nova_basic_handler:handle_ws/2},
                                 {view, fun nova_basic_handler:handle_view/3}]),
    {ok, #state{}}.

%%--------------------------------------------------------------------
%% Handling call messages
-doc false.
-spec handle_call(Request :: term(), From :: {pid(), term()}, State :: term()) ->
                         {reply, Reply :: term(), NewState :: term()} |
                         {reply, Reply :: term(), NewState :: term(), Timeout :: timeout()} |
                         {reply, Reply :: term(), NewState :: term(), hibernate} |
                         {noreply, NewState :: term()} |
                         {noreply, NewState :: term(), Timeout :: timeout()} |
                         {noreply, NewState :: term(), hibernate} |
                         {stop, Reason :: term(), Reply :: term(), NewState :: term()} |
                         {stop, Reason :: term(), NewState :: term()}.
handle_call({unregister_handler, Handle}, _From, State) ->
    ets:delete(?HANDLERS_TABLE, Handle),
    ?LOG_DEBUG(#{action => <<"Removed handler">>, handler => Handle}),
    {reply, ok, State};

handle_call(_Request, _From, State) ->
    Reply = ok,
    {reply, Reply, State}.

%%--------------------------------------------------------------------
%% Handling cast messages
-doc false.
-spec handle_cast(Request :: term(), State :: term()) ->
                         {noreply, NewState :: term()} |
                         {noreply, NewState :: term(), Timeout :: timeout()} |
                         {noreply, NewState :: term(), hibernate} |
                         {stop, Reason :: term(), NewState :: term()}.
handle_cast({register_handler, Handle, Callback}, State) ->
    case {to_fun(Callback), ets:lookup(?HANDLERS_TABLE, Handle)} of
        {error, _} ->
            ?LOG_ERROR(#{msg => ~"Invalid handler callback", handler => Handle, callback => Callback}),
            {noreply, State};
        {{ok, Fun}, []} ->
            ?LOG_DEBUG(#{action => <<"Registered handler">>, handler => Handle}),
            ets:insert(?HANDLERS_TABLE, {Handle, Fun}),
            {noreply, State};
        {{ok, _Fun}, _} ->
            ?LOG_ERROR(#{msg => <<"Another handler is already registered on that name">>, handler => Handle}),
            {noreply, State}
    end;
handle_cast(_Request, State) ->
    {noreply, State}.

%%--------------------------------------------------------------------
%% Handling all non call/cast messages
-doc false.
-spec handle_info(Info :: timeout() | term(), State :: term()) ->
                         {noreply, NewState :: term()} |
                         {noreply, NewState :: term(), Timeout :: timeout()} |
                         {noreply, NewState :: term(), hibernate} |
                         {stop, Reason :: normal | term(), NewState :: term()}.
handle_info(_Info, State) ->
    {noreply, State}.

%%--------------------------------------------------------------------
%% This function is called by a gen_server when it is about to
%% terminate. It should be the opposite of Module:init/1 and do any
%% necessary cleaning up. When it returns, the gen_server terminates
%% with Reason. The return value is ignored.
-doc false.
-spec terminate(Reason :: normal | shutdown | {shutdown, term()} | term(),
                State :: term()) -> any().
terminate(_Reason, _State) ->
    ok.

%%--------------------------------------------------------------------
%% Convert process state when code is changed
-doc false.
-spec code_change(OldVsn :: term() | {down, term()},
                  State :: term(),
                  Extra :: term()) -> {ok, NewState :: term()} |
                                      {error, Reason :: term()}.
code_change(_OldVsn, State, _Extra) ->
    {ok, State}.

%%--------------------------------------------------------------------
%% This function is called for changing the form and appearance
%% of gen_server status when it is returned from sys:get_status/1,2
%% or when it appears in termination error logs.
-doc false.
-spec format_status(Status) -> NewStatus when Status :: #{'log'=>[any()], 'message'=>_, 'reason'=>_, 'state'=>_},
                                              NewStatus :: #{'log'=>[any()], 'message'=>_, 'reason'=>_, 'state'=>_}.
format_status(Status) ->
    Status.

%%%===================================================================
%%% Internal functions
%%%===================================================================

to_fun(Callback) when is_function(Callback) ->
    {ok, Callback};
to_fun({Module, Function}) when is_atom(Module), is_atom(Function) ->
    {ok, fun Module:Function/3};
to_fun(_Callback) ->
    error.
