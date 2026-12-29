%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
%%% This module is copied from https://github.com/kivra/jsonformat
%%%
%%% What is changed is that we don't use jsx but the json library in Nova
%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%

-module(nova_jsonlogger).
-moduledoc "Custom formatter for the Erlang OTP logger application which outputs single-line JSON formatted data".
%%%_* Exports ==========================================================
-export([format/2,
         system_time_to_iso8601/1,
         system_time_to_iso8601_nano/1]).

%%%_* Types ============================================================
-doc """
Formatter configuration, given as the `config` of a logger handler's formatter.

* `new_line`: append a line terminator to every event. Defaults to `false`.
* `new_line_type`: the terminator: `nl` or `unix` (`\n`, the default), `crlf` or `windows` (`\r\n`), `cr` or `macos9` (`\r`).
* `key_mapping`: rename keys in the output, applied after metadata is merged in.
* `format_funs`: a fun per key, applied to that key's value after `key_mapping`.
* `meta_without`: metadata keys to drop. Defaults to `[report_cb]`.
* `meta_with`: if set, only these metadata keys are kept, after `meta_without` is applied.
""".
-type config() :: #{
    new_line => boolean(),
    new_line_type => nl | crlf | cr | unix | windows | macos9,
    key_mapping => #{atom() => atom()},
    format_funs => #{atom() => fun((_) -> _)},
    meta_with => [atom()],
    meta_without => [atom()]
}.

-export_type([config/0]).

%%%_* Macros ===========================================================
%%%_* Options ----------------------------------------------------------
-define(NEW_LINE, false).

%%%_* Code =============================================================
%%%_ * API -------------------------------------------------------------
-doc """
Formats a log event as a single line of JSON, as the logger formatter callback.

The event's report (a map or key-value list), string, or format and arguments become a JSON object together with the event's metadata and `level`; a string or formatted message is put under `text`. Values that JSON cannot represent, such as pids and tuples, are rendered as strings. Encoding uses the module in Nova's `json_lib` environment key, `thoas` by default.
""".
-spec format(logger:log_event(), config()) -> unicode:chardata().
format(
    #{msg := {report, #{format := Format, args := Args, label := {error_logger, _}}}} = Map, Config
) ->
    Report = #{text => io_lib:format(Format, Args)},
    format(Map#{msg := {report, Report}}, Config);
format(#{level := Level, msg := {report, Msg}, meta := Meta}, Config) when is_map(Msg) ->
    Data0 = merge_meta(Msg, Meta#{level => Level}, Config),
    Data1 = apply_key_mapping(Data0, Config),
    Data2 = apply_format_funs(Data1, Config),
    encode(pre_encode(Data2, Config), Config);
format(Map = #{msg := {report, KeyVal}}, Config) when is_list(KeyVal) ->
    format(Map#{msg := {report, maps:from_list(KeyVal)}}, Config);
format(Map = #{msg := {string, String}}, Config) ->
    Report = #{text => unicode:characters_to_binary(String)},
    format(Map#{msg := {report, Report}}, Config);
format(Map = #{msg := {Format, Terms}}, Config) ->
    format(Map#{msg := {string, io_lib:format(Format, Terms)}}, Config).

-doc "Converts a system time in microseconds, such as a `logger:timestamp()`, to an RFC 3339 timestamp in UTC.".
-spec system_time_to_iso8601(integer()) -> binary().
system_time_to_iso8601(Epoch) ->
    system_time_to_iso8601(Epoch, microsecond).

-doc "Converts a system time in microseconds to an RFC 3339 timestamp in UTC with nanosecond precision.".
-spec system_time_to_iso8601_nano(integer()) -> binary().
system_time_to_iso8601_nano(Epoch) ->
    system_time_to_iso8601(1000 * Epoch, nanosecond).

-spec system_time_to_iso8601(integer(), erlang:time_unit()) -> binary().
system_time_to_iso8601(Epoch, Unit) ->
    binary:list_to_bin(calendar:system_time_to_rfc3339(Epoch, [{unit, Unit}, {offset, "Z"}])).

%%%_* Private functions ================================================
pre_encode(Data, Config) ->
    maps:fold(
        fun
            (K, V, Acc) when is_map(V) ->
                Acc#{jsonify_key(K) => pre_encode(V, Config)};
            % assume list of maps
            (K, Vs, Acc) when is_list(Vs), is_map(hd(Vs)) ->
                Acc#{jsonify_key(K) => [pre_encode(V, Config) || V <- Vs, is_map(V)]};
            (K, V, Acc) ->
                Acc#{jsonify_key(K) => jsonify(V)}
        end,
        maps:new(),
        Data
    ).

merge_meta(Msg, Meta0, Config) ->
    Meta1 = meta_without(Meta0, Config),
    Meta2 = meta_with(Meta1, Config),
    maps:merge(Msg, Meta2).

encode(Data, Config) ->
    JsonLib = nova:get_env(json_lib, thoas),
    Json = JsonLib:encode(Data),
    case new_line(Config) of
        true -> [Json, new_line_type(Config)];
        false -> Json
    end.

jsonify_key(K) when is_atom(K); is_binary(K) -> K;
jsonify_key(K) when is_list(K) ->
    case jsonify(K) of
        S when is_binary(S) -> S;
        _ -> unicode:characters_to_binary(io_lib:format("~0p", [K]))
    end;
jsonify_key(K) -> jsonify(K).

jsonify(A) when is_atom(A) -> A;
jsonify(B) when is_binary(B) -> B;
jsonify(I) when is_integer(I) -> I;
jsonify(F) when is_float(F) -> F;
jsonify(B) when is_boolean(B) -> B;
jsonify(P) when is_pid(P) -> jsonify(pid_to_list(P));
jsonify(P) when is_port(P) -> jsonify(port_to_list(P));
jsonify(F) when is_function(F) -> jsonify(erlang:fun_to_list(F));
jsonify(L) when is_list(L) ->
    case is_proper_list(L) of
        false ->
            jsonify_fallback(L);
        true ->
            jsonify_list(L)
    end;
jsonify({M, F, A}) when is_atom(M), is_atom(F), is_integer(A) ->
    <<(atom_to_binary(M, utf8))/binary, $:, (atom_to_binary(F, utf8))/binary, $/, (integer_to_binary(A))/binary>>;
jsonify(Any) ->
    jsonify_fallback(Any).

jsonify_fallback(Term) ->
    unicode:characters_to_binary(io_lib:format("~0p", [Term])).

jsonify_list(L) ->
    case io_lib:printable_unicode_list(L) of
        true ->
            try list_to_binary(L) of
                B ->
                    case unicode:characters_to_binary(B, utf8, utf8) of
                        B -> B;
                        _ -> unicode:characters_to_binary(L)
                    end
            catch
                error:badarg -> unicode:characters_to_binary(L)
            end;
        false ->
            case all_integers(L) of
                true -> jsonify_integer_list(L);
                false -> [jsonify(V) || V <- L]
            end
    end.

jsonify_integer_list(L) ->
    try list_to_binary(L) of
        B ->
            case is_printable_utf8(B) of
                true -> B;
                false -> [jsonify(V) || V <- L]
            end
    catch
        error:badarg -> [jsonify(V) || V <- L]
    end.

is_printable_utf8(B) ->
    case unicode:characters_to_list(B, utf8) of
        L when is_list(L) -> io_lib:printable_unicode_list(L);
        _ -> false
    end.

is_proper_list([]) ->
    true;
is_proper_list([_ | T]) ->
    is_proper_list(T);
is_proper_list(_) ->
    false.

all_integers([]) ->
    true;
all_integers([I | T]) when is_integer(I) ->
    all_integers(T);
all_integers(_) ->
    false.

apply_format_funs(Data, #{format_funs := Callbacks}) ->
    maps:fold(
        fun
            (K, Fun, Acc) when is_map_key(K, Data) -> maps:update_with(K, Fun, Acc);
            (_, _, Acc) -> Acc
        end,
        Data,
        Callbacks
    );
apply_format_funs(Data, _) ->
    Data.

apply_key_mapping(Data, #{key_mapping := Mapping}) ->
    DataOnlyMapped =
        maps:fold(
            fun
                (K, V, Acc) when is_map_key(K, Data) -> Acc#{V => maps:get(K, Data)};
                (_, _, Acc) -> Acc
            end,
            #{},
            Mapping
        ),
    DataNoMapped = maps:without(maps:keys(Mapping), Data),
    maps:merge(DataNoMapped, DataOnlyMapped);
apply_key_mapping(Data, _) ->
    Data.

new_line(Config) -> maps:get(new_line, Config, ?NEW_LINE).

new_line_type(#{new_line_type := nl}) -> <<"\n">>;
new_line_type(#{new_line_type := unix}) -> <<"\n">>;
new_line_type(#{new_line_type := crlf}) -> <<"\r\n">>;
new_line_type(#{new_line_type := windows}) -> <<"\r\n">>;
new_line_type(#{new_line_type := cr}) -> <<"\r">>;
new_line_type(#{new_line_type := macos9}) -> <<"\r">>;
new_line_type(_Default) -> <<"\n">>.

meta_without(Meta, Config) ->
    maps:without(maps:get(meta_without, Config, [report_cb]), Meta).

meta_with(Meta, #{meta_with := Ks}) ->
    maps:with(Ks, Meta);
meta_with(Meta, _ConfigNotPresent) ->
    Meta.

%%%_* Tests ============================================================
-ifdef(TEST).
-include_lib("eunit/include/eunit.hrl").

-define(assertJSONEqual(Expected, Actual),
    ?assertEqual(thoas:decode(Expected), thoas:decode(Actual))
).

format_test() ->
    ?assertJSONEqual(
        <<"{\"level\":\"alert\",\"text\":\"derp\"}">>,
        format(#{level => alert, msg => {string, "derp"}, meta => #{}}, #{})
    ),
    ?assertJSONEqual(
        <<"{\"herp\":\"derp\",\"level\":\"alert\"}">>,
        format(#{level => alert, msg => {report, #{herp => derp}}, meta => #{}}, #{})
    ).

format_funs_test() ->
    Config1 = #{
        format_funs => #{
            time => fun(Epoch) -> Epoch + 1 end,
            level => fun(alert) -> info end
        }
    },
    ?assertJSONEqual(
        <<"{\"level\":\"info\",\"text\":\"derp\",\"time\":2}">>,
        format(#{level => alert, msg => {string, "derp"}, meta => #{time => 1}}, Config1)
    ),

    Config2 = #{
        format_funs => #{
            time => fun(Epoch) -> Epoch + 1 end,
            foobar => fun(alert) -> info end
        }
    },
    ?assertJSONEqual(
        <<"{\"level\":\"alert\",\"text\":\"derp\",\"time\":2}">>,
        format(#{level => alert, msg => {string, "derp"}, meta => #{time => 1}}, Config2)
    ).

key_mapping_test() ->
    Config1 = #{
        key_mapping => #{
            level => lvl,
            text => message
        }
    },
    ?assertJSONEqual(
        <<"{\"lvl\":\"alert\",\"message\":\"derp\"}">>,
        format(#{level => alert, msg => {string, "derp"}, meta => #{}}, Config1)
    ),

    Config2 = #{
        key_mapping => #{
            level => lvl,
            text => level
        }
    },
    ?assertJSONEqual(
        <<"{\"level\":\"derp\",\"lvl\":\"alert\"}">>,
        format(#{level => alert, msg => {string, "derp"}, meta => #{}}, Config2)
    ),

    Config3 = #{
        key_mapping => #{
            level => lvl,
            foobar => level
        }
    },
    ?assertJSONEqual(
        <<"{\"lvl\":\"alert\",\"text\":\"derp\"}">>,
        format(#{level => alert, msg => {string, "derp"}, meta => #{}}, Config3)
    ),

    Config4 = #{
        key_mapping => #{time => timestamp},
        format_funs => #{timestamp => fun(T) -> T + 1 end}
    },
    ?assertJSONEqual(
        <<"{\"level\":\"alert\",\"text\":\"derp\",\"timestamp\":2}">>,
        format(#{level => alert, msg => {string, "derp"}, meta => #{time => 1}}, Config4)
    ).

list_format_test() ->
    ErrorReport =
        #{
            level => error,
            meta => #{time => 1},
            msg => {report, #{report => [{hej, "hopp"}]}}
        },
    ?assertJSONEqual(
        <<"{\"level\":\"error\",\"report\":[\"{hej,\\\"hopp\\\"}\"],\"time\":1}">>,
        format(ErrorReport, #{})
    ).

meta_without_test() ->
    Error = #{
        level => info,
        msg => {report, #{answer => 42}},
        meta => #{secret => xyz}
    },
    ?assertEqual(
        {ok, #{
            <<"answer">> => 42,
            <<"level">> => <<"info">>,
            <<"secret">> => <<"xyz">>
        }},
        thoas:decode(format(Error, #{}))
    ),
    Config2 = #{meta_without => [secret]},
    ?assertEqual(
        {ok, #{
            <<"answer">> => 42,
            <<"level">> => <<"info">>
        }},
        thoas:decode(format(Error, Config2))
    ),
    ok.

meta_with_test() ->
    Error = #{
        level => info,
        msg => {report, #{answer => 42}},
        meta => #{secret => xyz}
    },
    ?assertEqual(
        {ok, #{
            <<"answer">> => 42,
            <<"level">> => <<"info">>,
            <<"secret">> => <<"xyz">>
        }},
        thoas:decode(format(Error, #{}))
    ),
    Config2 = #{meta_with => [level]},
    ?assertEqual(
        {ok, #{
            <<"answer">> => 42,
            <<"level">> => <<"info">>
        }},
        thoas:decode(format(Error, Config2))
    ),
    ok.

newline_test() ->
    ConfigDefault = #{new_line => true},
    ?assertEqual(
        [<<"{\"level\":\"alert\",\"text\":\"derp\"}">>, <<"\n">>],
        format(#{level => alert, msg => {string, "derp"}, meta => #{}}, ConfigDefault)
    ),
    ConfigCRLF = #{
        new_line_type => crlf,
        new_line => true
    },
    ?assertEqual(
        [<<"{\"level\":\"alert\",\"text\":\"derp\"}">>, <<"\r\n">>],
        format(#{level => alert, msg => {string, "derp"}, meta => #{}}, ConfigCRLF)
    ).

newline_types_test() ->
    Base = #{level => alert, msg => {string, "x"}, meta => #{}},
    %% nl
    ?assertEqual(<<"\n">>, lists:last(format(Base, #{new_line => true, new_line_type => nl}))),
    %% unix
    ?assertEqual(<<"\n">>, lists:last(format(Base, #{new_line => true, new_line_type => unix}))),
    %% crlf
    ?assertEqual(<<"\r\n">>, lists:last(format(Base, #{new_line => true, new_line_type => crlf}))),
    %% windows
    ?assertEqual(<<"\r\n">>, lists:last(format(Base, #{new_line => true, new_line_type => windows}))),
    %% cr
    ?assertEqual(<<"\r">>, lists:last(format(Base, #{new_line => true, new_line_type => cr}))),
    %% macos9
    ?assertEqual(<<"\r">>, lists:last(format(Base, #{new_line => true, new_line_type => macos9}))),
    %% default (no new_line_type specified)
    ?assertEqual(<<"\n">>, lists:last(format(Base, #{new_line => true}))).

no_newline_test() ->
    Base = #{level => alert, msg => {string, "x"}, meta => #{}},
    Result = format(Base, #{}),
    ?assert(is_binary(Result)).

jsonify_types_test() ->
    %% atom
    ?assertEqual(hello, jsonify(hello)),
    %% binary
    ?assertEqual(<<"bin">>, jsonify(<<"bin">>)),
    %% integer
    ?assertEqual(42, jsonify(42)),
    %% float
    ?assertEqual(3.14, jsonify(3.14)),
    %% boolean
    ?assertEqual(true, jsonify(true)),
    ?assertEqual(false, jsonify(false)),
    %% pid
    ?assert(is_binary(jsonify(self()))),
    %% function
    ?assert(is_binary(jsonify(fun erlang:self/0))),
    %% list (string)
    ?assertEqual(<<"hello">>, jsonify("hello")),
    %% list (non-string) becomes a JSON array with each element jsonified
    ?assertEqual([<<"{a,b}">>], jsonify([{a, b}])),
    %% MFA tuple
    ?assertEqual(<<"lists:reverse/1">>, jsonify({lists, reverse, 1})),
    %% arbitrary term
    ?assert(is_binary(jsonify(make_ref()))).

jsonify_list_values_test() ->
    %% printable charlists remain JSON strings
    ?assertEqual(<<"hello">>, jsonify("hello")),
    %% lists of binaries become JSON arrays (not concatenated iodata)
    ?assertEqual([<<"https://a/tsr">>, <<"https://b/tsr">>],
                 jsonify([<<"https://a/tsr">>, <<"https://b/tsr">>])),
    %% integer lists become JSON arrays (not raw bytes)
    ?assertEqual([1, 2, 3], jsonify([1, 2, 3])),
    %% nested printable charlists become a JSON array of strings
    ?assertEqual([<<"ab">>, <<"cd">>], jsonify(["ab", "cd"])),
    %% UTF-8 byte lists (binary_to_list result) remain JSON strings
    ?assertEqual(<<"café"/utf8>>, jsonify(binary_to_list(<<"café"/utf8>>))),
    ?assertEqual(<<"Привет"/utf8>>, jsonify(binary_to_list(<<"Привет"/utf8>>))),
    %% a flat integer list that is valid printable UTF-8 stays a JSON string
    ?assertEqual(<<"П"/utf8>>, jsonify([208, 159])),
    %% an improper list falls back to the ~0p string
    ?assert(is_binary(jsonify([1 | 2]))),
    Event = #{level => info,
              msg => {report, #{urls => [<<"https://a/tsr">>, <<"https://b/tsr">>]}},
              meta => #{}},
    {ok, Decoded} = thoas:decode(format(Event, #{})),
    ?assertEqual([<<"https://a/tsr">>, <<"https://b/tsr">>], maps:get(<<"urls">>, Decoded)).

jsonify_key_test() ->
    Event = #{level => info, msg => {report, #{[1, 2, 3] => value}}, meta => #{}},
    {ok, Decoded} = thoas:decode(format(Event, #{})),
    ?assertEqual(<<"value">>, maps:get(<<"[1,2,3]">>, Decoded)),
    ?assert(maps:is_key(<<"[1,2,3]">>, Decoded)).

format_keyval_list_test() ->
    Event = #{level => info, msg => {report, [{key, <<"val">>}]}, meta => #{}},
    {ok, Decoded} = thoas:decode(format(Event, #{})),
    ?assertEqual(<<"val">>, maps:get(<<"key">>, Decoded)).

format_format_terms_test() ->
    Event = #{level => info, msg => {"hello ~s", ["world"]}, meta => #{}},
    {ok, Decoded} = thoas:decode(format(Event, #{})),
    ?assertEqual(<<"hello world">>, maps:get(<<"text">>, Decoded)).

format_error_logger_test() ->
    Event = #{level => error,
              msg => {report, #{format => "error: ~p", args => [bad], label => {error_logger, error}}},
              meta => #{}},
    {ok, Decoded} = thoas:decode(format(Event, #{})),
    ?assert(maps:is_key(<<"text">>, Decoded)).

nested_map_test() ->
    Event = #{level => info, msg => {report, #{outer => #{inner => value}}}, meta => #{}},
    {ok, Decoded} = thoas:decode(format(Event, #{})),
    ?assertEqual(#{<<"inner">> => <<"value">>}, maps:get(<<"outer">>, Decoded)).

list_of_maps_test() ->
    Event = #{level => info, msg => {report, #{items => [#{a => 1}, #{b => 2}]}}, meta => #{}},
    {ok, Decoded} = thoas:decode(format(Event, #{})),
    ?assertEqual([#{<<"a">> => 1}, #{<<"b">> => 2}], maps:get(<<"items">>, Decoded)).

system_time_to_iso8601_test() ->
    Epoch = erlang:system_time(microsecond),
    Result = system_time_to_iso8601(Epoch),
    ?assert(is_binary(Result)),
    ?assert(byte_size(Result) > 10).

system_time_to_iso8601_nano_test() ->
    Epoch = erlang:system_time(microsecond),
    Result = system_time_to_iso8601_nano(Epoch),
    ?assert(is_binary(Result)),
    ?assert(byte_size(Result) > 10).

format_port_test() ->
    %% Ports are jsonified as binaries
    Port = hd(erlang:ports()),
    Result = jsonify(Port),
    ?assert(is_binary(Result)).

-endif.
