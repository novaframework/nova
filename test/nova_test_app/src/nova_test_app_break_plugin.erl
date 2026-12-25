%%% Answers every request with {break, Reply, Req, State}, so the suite can
%%% check that a break ends the request like a stop.
-module(nova_test_app_break_plugin).
-behaviour(nova_plugin).

-export([
         pre_request/4,
         post_request/4,
         plugin_info/0
        ]).

pre_request(Req, _Env, #{reply := Reply}, State) ->
    {break, Reply, Req, State}.

post_request(Req, _Env, _Options, State) ->
    {ok, Req, State}.

plugin_info() ->
    #{
      title => <<"nova_test_app_break_plugin">>,
      version => <<"1.0.0">>,
      url => <<"https://github.com/novaframework/nova">>,
      authors => [<<"Nova team <info@novaframework.org>">>],
      description => <<"Test plugin that answers with a break">>,
      options => [{reply, <<"The reply to break with">>}]
     }.
