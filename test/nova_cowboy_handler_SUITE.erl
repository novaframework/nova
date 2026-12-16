%%% Tests that plain cowboy handlers, as well as handlers using cowboy's
%%% sub-protocols (eg cowboy_loop), can be routed through nova with
%%% protocol => cowboy.
-module(nova_cowboy_handler_SUITE).

-include_lib("common_test/include/ct.hrl").

-export([all/0,
         init_per_suite/1,
         end_per_suite/1,
         regular_route_still_works/1,
         plain_cowboy_handler/1,
         loop_cowboy_handler/1,
         handler_arguments/1,
         streaming_handler/1,
         method_restriction/1,
         plugin_crash_skips_handler/1]).

-define(PORT, 10080).

all() ->
    [regular_route_still_works,
     plain_cowboy_handler,
     loop_cowboy_handler,
     handler_arguments,
     streaming_handler,
     method_restriction,
     plugin_crash_skips_handler].

init_per_suite(Config) ->
    application:load(nova),
    application:set_env(nova, bootstrap_application, base_app),
    application:set_env(nova, cowboy_configuration, #{port => ?PORT}),
    {ok, _} = application:ensure_all_started(nova),
    {ok, _} = application:ensure_all_started(inets),
    Config.

end_per_suite(_Config) ->
    application:stop(nova),
    %% delete_dispatch/1 deliberately never clears the default nova_dispatch
    %% table (it belongs to the bootstrap listener for the life of the
    %% node), so a stale route here would otherwise leak into whichever
    %% suite boots nova next.
    _ = persistent_term:erase(nova_dispatch),
    _ = persistent_term:erase(nova_apps),
    ok.

%% Sanity check - ordinary nova routes are unaffected.
regular_route_still_works(_Config) ->
    {200, Body} = request(get, "/base"),
    {ok, #{<<"app">> := <<"base">>}} = thoas:decode(list_to_binary(Body)),
    ok.

%% A basic cowboy handler replying directly from init/2.
plain_cowboy_handler(_Config) ->
    {200, "plain-ok"} = request(get, "/plain"),
    ok.

%% A cowboy_loop handler - the sub-protocol upgrade returned from
%% init/2 is honored.
loop_cowboy_handler(_Config) ->
    {200, "loop-ok"} = request(get, "/loop"),
    ok.

%% The arguments-option is passed as state to Handler:init/2.
handler_arguments(_Config) ->
    {200, "loop-args-ok"} = request(get, "/loop-args"),
    ok.

%% A handler streaming its response in several chunks with
%% cowboy_req:stream_reply/3 and cowboy_req:stream_body/3.
streaming_handler(_Config) ->
    {200, "chunk1chunk2chunk3done"} = request(get, "/stream"),
    ok.

%% The methods-option restricts cowboy-routes just like regular routes.
method_restriction(_Config) ->
    {405, _} = request(post, "/plain"),
    ok.

%% A crashing pre_request plugin answers with the 500 status page and the
%% cowboy handler does not run.
plugin_crash_skips_handler(_Config) ->
    {500, Body} = request(get, "/crashing-plugin/plain"),
    false = lists:prefix("plain-ok", Body),
    ok.

%%%%%%%%%%%%%%%%%%%%%%%%
%% Helpers            %%
%%%%%%%%%%%%%%%%%%%%%%%%

request(get, Path) ->
    do_request(get, {url(Path), []});
request(post, Path) ->
    do_request(post, {url(Path), [], "text/plain", ""}).

do_request(Method, Request) ->
    {ok, {{_, Status, _}, _Headers, Body}} = httpc:request(Method, Request, [], []),
    {Status, Body}.

url(Path) ->
    "http://127.0.0.1:" ++ integer_to_list(?PORT) ++ Path.
