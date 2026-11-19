-module(nova_stream_h).
-moduledoc false.
-behavior(cowboy_stream).

-export([
         init/3,
         data/4,
         info/3,
         terminate/3,
         early_error/5
        ]).

-record(state, {
                next :: any(),
                req,
                ref :: ranch:ref()
               }).

-type state() :: #state{}.

-spec init(cowboy_stream:streamid(), cowboy_req:req(), cowboy:opts())
          -> {cowboy_stream:commands(), state()}.
init(StreamID, Req, Opts) ->
    Req0 =
        case nova_session:enabled() of
            true ->
                case session_cookie(Req) of
                    present -> Req;
                    absent ->
                        {ok, SessionId} = nova_session:generate_session_id(),
                        ReqWithCookie = cowboy_req:set_resp_cookie(nova_session:cookie_name(), SessionId, Req,
                                                                   nova_session:cookie_opts(Req)),
                        ReqWithCookie#{nova_session_id => SessionId};
                    unparsable ->
                        {ok, SessionId} = nova_session:generate_session_id(),
                        Req#{nova_session_id => SessionId}
                end;
            _ ->
                Req
        end,
    %% Set the correct server-header information
    Req1 = cowboy_req:set_resp_header(<<"server">>, <<"Cowboy/Nova">>, Req0),
    {Commands, Next} = cowboy_stream:init(StreamID, Req1, Opts),
    State = #state{req = Req0, next = Next, ref = maps:get(ref, Req)},
    {close_when_draining(Commands, State), State}.

%% parse_cookies/1 exits on a malformed Cookie header, and Cowboy would then
%% log the whole request, Authorization included. Such a request gets a session
%% id but no cookie: the client may hold a valid session cookie Nova cannot
%% read, and a new one would overwrite it on every request.
session_cookie(Req) ->
    try lists:keymember(nova_session:cookie_name(), 1, cowboy_req:parse_cookies(Req)) of
        true -> present;
        false -> absent
    catch
        exit:{request_error, _, _} -> unparsable
    end.

-spec data(cowboy_stream:streamid(), cowboy_stream:fin(), cowboy_req:resp_body(), State)
          -> {cowboy_stream:commands(), State} when State::state().
data(StreamID, IsFin, Data, State = #state{next = Next}) ->
    {Commands, Next0} = cowboy_stream:data(StreamID, IsFin, Data, Next),
    {close_when_draining(Commands, State), State#state{next = Next0}}.

-spec info(cowboy_stream:streamid(), any(), State)
          -> {cowboy_stream:commands(), State} when State::state().
info(StreamID, {response, Code, _Headers, _Body} = Info, State = #state{next = Next})
  when is_integer(Code) ->
    {Commands, Next0} = cowboy_stream:info(StreamID, Info, Next),
    {close_when_draining(Commands, State), State#state{next = Next0}};
info(StreamID, Info, State = #state{next = Next}) ->
    {Commands, Next0} = cowboy_stream:info(StreamID, Info, Next),
    {close_when_draining(Commands, State), State#state{next = Next0}}.

-spec terminate(cowboy_stream:streamid(), cowboy_stream:reason(), state()) -> any().
terminate(StreamID, Reason, #state{next = Next}) ->
    cowboy_stream:terminate(StreamID, Reason, Next).

%% While nova_drain drains the listener, every response gets
%% `connection: close`, so an HTTP/1.1 keep-alive connection closes after its
%% next response instead of being cut off between two requests. The commands
%% come from the stream handlers listed after this one, so this also covers
%% responses no controller returns: the router's 404s, the 500 for a crashed
%% handler, and Cowboy's own error response when a request process dies.
%% Cowboy drops the header on HTTP/2, where GOAWAY does this job.
close_when_draining(Commands, #state{ref = Ref}) ->
    case nova_drain:closing(Ref) of
        true -> [close_connection(Command) || Command <- Commands];
        false -> Commands
    end.

close_connection({response, Status, Headers, Body}) ->
    {response, Status, Headers#{<<"connection">> => <<"close">>}, Body};
close_connection({headers, Status, Headers}) ->
    {headers, Status, Headers#{<<"connection">> => <<"close">>}};
close_connection({error_response, Status, Headers, Body}) ->
    {error_response, Status, Headers#{<<"connection">> => <<"close">>}, Body};
close_connection(Command) ->
    Command.

-spec early_error(cowboy_stream:streamid(), cowboy_stream:reason(),
                  cowboy_stream:partial_req(), Resp, cowboy:opts())
                 -> Resp
                        when Resp::cowboy_stream:resp_command().
early_error(StreamID, Reason, PartialReq, {_, _Status, _Headers, _} = Resp, Opts) ->
    cowboy_stream:early_error(StreamID, Reason, PartialReq, Resp, Opts).
