%%%-------------------------------------------------------------------
-module(nova_multipart_handler).
-moduledoc """
Behaviour for a `nova_multipart_plugin` file sink, configured as `{Mod, InitArgs}`. Chunks arrive straight off the socket, so a handler that writes each one away keeps memory flat regardless of upload size.

Every field of `part_info()` is client controlled. Never build a filesystem path from `filename` and never trust `content_type`.
""".

-export_type([part_info/0]).

-doc "The headers of a file part, as sent by the client.".
-type part_info() :: #{name := binary(),
                        filename := binary(),
                        content_type := binary()}.

-doc """
Called when a file part starts, with the part's headers and the `InitArgs` from the plugin's `handler` option.

`{reject, Reason}` answers 400 (the part is unacceptable), `{error, Reason}` answers 500 (the sink failed). Neither leads to `c:handle_data/2` or `c:handle_end/1`. An exception or any other return is treated as `{error, handler_crashed}`.
""".
-callback init(PartInfo :: part_info(), InitArgs :: term()) ->
    {ok, HandlerState :: term()} | {reject, Reason :: term()} | {error, Reason :: term()}.

-doc """
Called with each chunk of the part's body, in order.

`{error, Reason}` aborts the part: `c:handle_abort/2` runs and the client gets 500.
""".
-callback handle_data(Data :: binary(), HandlerState :: term()) ->
    {ok, NewHandlerState :: term()} | {error, Reason :: term()}.

-doc """
Called after the last chunk of the part.

`Result` ends up under `result` in the request's `files` list. `{error, Reason}` makes `c:handle_abort/2` run and the client get 500.
""".
-callback handle_end(HandlerState :: term()) ->
    {ok, Result :: term()} | {error, Reason :: term()}.

-doc """
Cleanup for a part abandoned mid-stream: a size limit or the read deadline was hit, the body could not be read, or `c:handle_data/2` or `c:handle_end/1` failed. `Reason` says which.

Must not raise. An exception is caught and logged, and the request is answered as it would have been.
""".
-callback handle_abort(Reason :: term(), HandlerState :: term()) -> ok.
