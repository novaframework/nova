%%%-------------------------------------------------------------------
%%% Copyright (C) 2020, Niclas Axelsson
%%% Created : 12 Feb 2020 by Niclas Axelsson <niclas@burbas.se>
-module(nova_plugin).
-moduledoc """
Plugins can be run at two different times; either in the beginning or at the end of a request. They can modify both the actual request or the nova-state. A plugin is implemented with the nova_plugin behaviour and needs to implement three different functions: pre_request/2, post_request/2 and plugin_info/0.

A plugin can return either \{ok, NewState\}, \{break, NewState\}, \{stop, NewState\}, \{error, Reason\}.

\{ok, NewState\} will continue the normal execution with the NewState.

\{break, NewState\} breaks the execution of the current plugin-chain. This means that if a pre_request-plugin returns the break-statement the rest of the plugins in that chain will be skipped.

\{stop, NewState\} stops the execution. The plugin is responsible in this case for returning a proper response to the client.

\{error, Reason\} will stop the execution and call the nova_error plugin, resulting in a 500 response back to the user. If debug mode is enabled the reason will be returned in the 500-response.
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
This function is called before the request is processed. It can modify the request
and the nova-state. It takes a state and a map of options as arguments and should return
either `{ok, NewState}`, `{break, NewState}`, `{stop, NewState}`, or `{error, Reason}`.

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
This function is called after the request is processed. It can modify the request.
It takes a state and a map of options as arguments and should return
either `{ok, NewState}`, `{break, NewState}`, `{stop, NewState}` or `{error, Reason}`.
The state is only used if there's another plugin invoked after this one.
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
