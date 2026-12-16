-module(nova_redact).
-export([
	 filter/2
	]).

%% Use this formatter with:
%% {kernel, [{logger, [{filters, log, [{redact, {fun redact_filter:filter/2, [password, token]}}]}]}]}

%% Config = list of keys to redact. Like [{password, <<"password">>}] etc
filter(#{msg := Msg, meta := Meta} = Event, Keys) ->
    Event#{msg := redact_msg(Msg, Keys),
           meta := redact(Meta, Keys)}.

redact_msg({report, R}, Keys) -> 
    {report, redact(R, Keys)};
redact_msg({Fmt, Args}, Keys) when is_list(Args) -> 
    {Fmt, [redact(A, Keys) || A <- Args]};
redact_msg(Other, _Keys) -> 
    Other.

redact(M, Keys) when is_map(M) ->
    maps:map(fun(K, V) ->
		     case lists:member(K, Keys) of
			 true  -> <<"[REDACTED]">>;
			 false -> redact(V, Keys)
		     end
             end, M);
redact({K, _V}, Keys) when is_atom(K); is_binary(K) ->
    case lists:member(K, Keys) of
        true -> 
	    {K, <<"[REDACTED]">>};
        false -> 
	    {K, redact(_V, Keys)}
    end;
redact(L, Keys) when is_list(L) ->
    [redact(E, Keys) || E <- L];
redact(T, Keys) when is_tuple(T) ->
    list_to_tuple(redact(tuple_to_list(T), Keys));
redact(Other, _Keys) ->
    Other.
