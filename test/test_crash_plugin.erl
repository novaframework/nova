%%% A pre_request plugin that always crashes, for nova_cowboy_handler_SUITE.
-module(test_crash_plugin).
-behaviour(nova_plugin).

-export([pre_request/4, post_request/4, plugin_info/0]).

pre_request(_Req, _Env, _Options, _State) ->
    error(plugin_crashed_on_purpose).

post_request(Req, _Env, _Options, State) ->
    {ok, Req, State}.

plugin_info() ->
    #{title => <<"test_crash_plugin">>,
      version => <<"1.0.0">>,
      url => <<"https://github.com/novaframework/nova">>,
      authors => [<<"Nova team <info@novaframework.org>">>],
      description => <<"Test plugin that crashes in pre_request">>,
      options => []}.
