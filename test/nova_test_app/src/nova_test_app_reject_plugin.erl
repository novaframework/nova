%%% Answers every request with the controller return named by its options, so
%%% the suite can check how Nova answers a plugin stop.
-module(nova_test_app_reject_plugin).
-behaviour(nova_plugin).

-export([
         pre_request/4,
         post_request/4,
         plugin_info/0
        ]).

pre_request(Req, _Env, #{answer := Answer}, State) ->
    {stop, Answer, Req, State}.

post_request(Req, _Env, _Options, State) ->
    {ok, Req, State}.

plugin_info() ->
    #{
      title => <<"nova_test_app_reject_plugin">>,
      version => <<"1.0.0">>,
      url => <<"https://github.com/novaframework/nova">>,
      authors => [<<"Nova team <info@novaframework.org>">>],
      description => <<"Test plugin that answers with a controller return">>,
      options => [{answer, <<"The controller return to answer with">>}]
     }.
