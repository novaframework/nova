-module(nova_plugin_handler).
-moduledoc false.
-behaviour(cowboy_middleware).

-export([
         execute/2
        ]).

-include_lib("kernel/include/logger.hrl").

execute(Req = #{plugins := Plugins}, Env = #{plugin_state := pre_request}) ->
    %% This is a post plugin
    PostPlugins = proplists:get_value(post_request, Plugins, []),
    run_plugins(PostPlugins, post_request, Req, Env);
execute(Req = #{plugins := Plugins}, Env) ->
    %% Determine which pre-plugin this is
    PrePlugins = proplists:get_value(pre_request, Plugins, []),
    run_plugins(PrePlugins, pre_request, Req, Env);
execute(Req, Env) ->
    %% The router could not find any match for us
    {ok, Req, Env}.


run_plugins([], Callback, Req, Env) ->
    {ok, Req, Env#{plugin_state => Callback}};
run_plugins([{Module, Options}|Tl], Callback, Req, Env) when is_atom(Module) ->
    run_plugins([{fun Module:Callback/1, Options}|Tl], Callback, Req, Env);
run_plugins([{Callback, Options}|Tl], CallbackType, Req, Env) when is_function(Callback) ->
    %% Fetch state
    State =
        case nova_plugin_manager:get_state(Callback) of
            {ok, State0} ->
                State0;
            {error, _Reason} ->
                undefined
        end,

    try Callback(Req, Env, Options, State) of
        {break, Req0, _} = Break ->
            deprecated_break(Callback),
            set_state(Callback, Break),
            {stop, Req0};
        {break, Reply, Req0, _} = Break ->
            deprecated_break(Callback),
            set_state(Callback, Break),
            Req1 = stop_reply(Reply, Callback, CallbackType, Req0),
            {stop, nova_handler:reply(Req1)};
        {error, Reason} ->
            {module, Plugin} = erlang:fun_info(Callback, module),
            ?LOG_ERROR(#{msg => ~"Plugin returned an error", plugin => Plugin, reason => Reason}),
            plugin_failed(Req#{crash_info => #{class => error, reason => Reason}}, CallbackType, Env);
        Result ->
            set_state(Callback, Result),
            case Result of
                {ok, Req0, _State0} ->
                    run_plugins(Tl, CallbackType, Req0, Env);
                {ok, Reply, Req0, _State0} ->
                    Req1 = handle_reply(Reply, Req0),
                    run_plugins(Tl, CallbackType, Req1, Env);
                {stop, Req0, _State0} ->
                    {stop, Req0};
                {stop, Reply, Req0, _State0} ->
                    Req1 = stop_reply(Reply, Callback, CallbackType, Req0),
                    {stop, nova_handler:reply(Req1)}
            end
    catch
        Class:Reason:Stacktrace ->
            ?LOG_ERROR(#{msg => <<"Plugin crashed">>, class => Class, reason => Reason, stacktrace => Stacktrace}),
            Req0 = Req#{crash_info => #{class => Class,
                                        reason => Reason,
                                        stacktrace => Stacktrace}},
            plugin_failed(Req0, CallbackType, Env)
    end.

deprecated_break(Callback) ->
    {module, Plugin} = erlang:fun_info(Callback, module),
    Key = {?MODULE, break_warned, Plugin},
    case persistent_term:get(Key, false) of
        true ->
            ok;
        false ->
            persistent_term:put(Key, true),
            ?LOG_WARNING(#{msg => ~"Plugin returned break, which is deprecated and behaves like stop. Return stop instead",
                           plugin => Plugin})
    end.

plugin_failed(Req, CallbackType, Env) ->
    {ok, Req0, Env0} = nova_router:render_status_page('_', 500, #{}, Req, Env),
    {ok, Req0, Env0#{plugin_state => CallbackType}}.

handle_reply({reply, Body}, Req) ->
    handle_reply({reply, 200, #{}, Body}, Req);
handle_reply({reply, Status, Body}, Req) ->
    handle_reply({reply, Status, #{}, Body}, Req);
handle_reply({reply, Status, Headers, Body}, Req) ->
    Req0 = cowboy_req:set_resp_headers(Headers, Req),
    Req1 = cowboy_req:set_resp_body(Body, Req0),
    Req1#{resp_status_code => Status};
handle_reply(_, Req) ->
    Req.

stop_reply(Reply, _Callback, _CallbackType, Req) when element(1, Reply) =:= reply ->
    handle_reply(Reply, Req);
stop_reply(Reply, Callback, pre_request, Req) when is_tuple(Reply), tuple_size(Reply) > 0 ->
    case nova_handlers:get_handler(element(1, Reply)) of
        {ok, Handler} when is_function(Handler, 3) ->
            {ok, Req0} = Handler(Reply, Callback, Req),
            Req0;
        _ ->
            {module, Plugin} = erlang:fun_info(Callback, module),
            ?LOG_ERROR(#{msg => <<"Plugin stopped with an unsupported return">>, plugin => Plugin, return => Reply}),
            Req#{resp_status_code => 500}
    end;
stop_reply(Reply, _Callback, _CallbackType, Req) ->
    handle_reply(Reply, Req).



set_state(Callback, Return) when is_function(Callback) ->
    ReturnList = erlang:tuple_to_list(Return),
    State = lists:last(ReturnList),
    nova_plugin_manager:set_state(Callback, State).
