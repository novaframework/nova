%%%-------------------------------------------------------------------
%%% Copyright (C) 2020, Niclas Axelsson
%%% Created : 12 Feb 2020 by Niclas Axelsson <niclas@burbas.se>
-module(nova_plugin).
-moduledoc """
Behaviour for plugins. A plugin runs before the controller (`pre_request`), after it (`post_request`), or both, as configured in the `plugins` list of the Nova configuration or of a route group. See the [plugins](plugins.md) guide.

A plugin implements `c:pre_request/4` and/or `c:post_request/4`, plus `c:plugin_info/0`. Both request callbacks get the Cowboy request, the middleware environment, the options given in the configuration and the plugin's state, and return one of:

* `{ok, Req, State}`: continue with the next plugin.
* `{ok, Reply, Req, State}`: set `Reply` (see `t:reply/0`) as the response and continue.
* `{stop, Req, State}`: end the request here. The plugin must already have sent a response, for example with `cowboy_req:reply/4`.
* `{stop, Reply, Req, State}`: end the request with `Reply` as the response. A `pre_request` plugin can also stop with anything a controller can return.
* `{error, Reason}`: end the request with a 500 page.
* `{break, Req, State}` and `{break, Reply, Req, State}`: deprecated aliases of the `stop` returns above, which they behave exactly like. Nova logs a warning the first time a plugin module returns one. Return `stop` instead.

The `State` in the return is stored and passed to the plugin's next call, on any request. It starts as what `c:init/0` returns, or `#{}` if the plugin has no `init/0`.
""".

-doc "The phase a plugin runs in: before or after the controller.".
-type request_type() :: pre_request | post_request.
-export_type([request_type/0, reply/0]).

-doc "A response a plugin can return to answer the request itself. The status defaults to 200 and the headers to none.".
-type reply() :: {reply, Body :: binary()} |
                 {reply, Status :: integer(), Body :: binary()} |
                 {reply, Status :: integer(), Headers :: [{binary(), binary()}], Body :: binary()}.

-doc """
Start function for the plugin. This function is called when the plugin is started
and will return a state that will be passed to the other functions during
the life cycle of the plugin. The state can be any term.
""".
-callback init() -> State :: nova:state().
-optional_callbacks([init/0]).

-doc """
Stop function for the plugin. This function is called when the application is stopped.
It takes a state as argument and should return ok.
""".
-callback stop(State :: nova:state()) -> ok.
-optional_callbacks([stop/1]).

-doc """
Called before the controller. It can modify the request and the plugin's state, and returns one of the values listed in the module documentation.

`{stop, Return, Req, NewState}` with any return a controller can give, such as
`{json, ...}`, `{status, ...}`, `{ok, ...}`, `{view, ...}`, `{redirect, ...}` or
`{sendfile, ...}`, answers the request the way that controller return would. A
plugin's `{ok, ...}` and `{view, ...}` look up the view of the plugin module.
Every registered handler is called, so what a handler supports is up to its
implementer. A return with no registered handler is a `500`.
""".
-callback pre_request(Req :: cowboy_req:req(), Env :: any(),
                      Options :: map(), PluginState :: any()) ->
    {ok, Req0 :: cowboy_req:req(), NewState :: any()} |
    {ok, Reply :: reply(), Req0 :: cowboy_req:req(), NewState :: any()} |
    {break, Req0 :: cowboy_req:req(), NewState :: any()} |
    {break, Reply :: reply(), Req0 :: cowboy_req:req(), NewState :: any()} |
    {stop, Req0 :: cowboy_req:req(), NewState :: any()} |
    {stop, Reply :: reply(), Req0 :: cowboy_req:req(), NewState :: any()} |
    {stop, ControllerReturn :: tuple(), Req0 :: cowboy_req:req(), NewState :: any()} |
    {error, Reason :: term()}.
-optional_callbacks([pre_request/4]).

-doc """
Called after the controller has answered. It returns one of the values listed in the module documentation, except a controller return. The controller has normally sent the response already, so a `Reply` no longer changes it.
""".
-callback post_request(Req :: cowboy_req:req(), Env :: any(),
                       Options :: map(), PluginState :: any()) ->
    {ok, Req0 :: cowboy_req:req(), NewState :: any()} |
    {ok, Reply :: reply(), Req0 :: cowboy_req:req(), NewState :: any()} |
    {break, Req0 :: cowboy_req:req(), NewState :: any()} |
    {break, Reply :: reply(), Req0 :: cowboy_req:req(), NewState :: any()} |
    {stop, Req0 :: cowboy_req:req(), NewState :: any()} |
    {stop, Reply :: reply(), Req0 :: cowboy_req:req(), NewState :: any()} |
    {error, Reason :: term()}.
-optional_callbacks([post_request/4]).

-doc """
This function should return information about the plugin. The information is used
in the documentation and in the plugin-listing.
""".
-callback plugin_info() -> #{title := binary(),
                            version := binary(),
                            url := binary(),
                            authors := [binary()],
                            description := binary(),
                            requires => [PluginName :: binary() |
                                                       {PluginName :: binary(), Version :: binary()}],
                             options => [{Key :: atom(), OptionDescription :: binary()}]}.
