-module(nova_handlers_tests).
-include_lib("eunit/include/eunit.hrl").

-define(SETUP, fun setup/0).
-define(CLEANUP, fun cleanup/1).

setup() ->
    {ok, Pid} = nova_handlers:start_link(),
    Pid.

cleanup(Pid) ->
    gen_server:stop(Pid).

%%====================================================================
%% Default handlers registered on init
%%====================================================================

default_json_handler_test_() ->
    {setup, ?SETUP, ?CLEANUP, fun() ->
        {ok, Handler} = nova_handlers:get_handler(json),
        ?assert(is_function(Handler))
    end}.

default_ok_handler_test_() ->
    {setup, ?SETUP, ?CLEANUP, fun() ->
        {ok, Handler} = nova_handlers:get_handler(ok),
        ?assert(is_function(Handler))
    end}.

default_status_handler_test_() ->
    {setup, ?SETUP, ?CLEANUP, fun() ->
        {ok, Handler} = nova_handlers:get_handler(status),
        ?assert(is_function(Handler))
    end}.

default_redirect_handler_test_() ->
    {setup, ?SETUP, ?CLEANUP, fun() ->
        {ok, Handler} = nova_handlers:get_handler(redirect),
        ?assert(is_function(Handler))
    end}.

default_sendfile_handler_test_() ->
    {setup, ?SETUP, ?CLEANUP, fun() ->
        {ok, Handler} = nova_handlers:get_handler(sendfile),
        ?assert(is_function(Handler))
    end}.

default_ws_handler_test_() ->
    {setup, ?SETUP, ?CLEANUP, fun() ->
        {ok, Handler} = nova_handlers:get_handler(ws),
        ?assert(is_function(Handler))
    end}.

default_view_handler_test_() ->
    {setup, ?SETUP, ?CLEANUP, fun() ->
        {ok, Handler} = nova_handlers:get_handler(view),
        ?assert(is_function(Handler))
    end}.

%%====================================================================
%% get_handler/1
%%====================================================================

get_handler_not_found_test_() ->
    {setup, ?SETUP, ?CLEANUP, fun() ->
        ?assertEqual({error, not_found}, nova_handlers:get_handler(nonexistent))
    end}.

%%====================================================================
%% register_handler/2
%%====================================================================

register_custom_handler_test_() ->
    {setup, ?SETUP, ?CLEANUP, fun() ->
        CustomFun = fun(_RetObj, _Callback, _Req) -> {ok, #{}} end,
        nova_handlers:register_handler(custom, CustomFun),
        _ = sys:get_state(nova_handlers),
        {ok, Handler} = nova_handlers:get_handler(custom),
        ?assertEqual(CustomFun, Handler)
    end}.

register_duplicate_handler_test_() ->
    {setup, ?SETUP, ?CLEANUP, fun() ->
        Fun1 = fun(_RetObj, _Callback, _Req) -> {ok, #{a => 1}} end,
        Fun2 = fun(_RetObj, _Callback, _Req) -> {ok, #{b => 2}} end,
        nova_handlers:register_handler(dup_test, Fun1),
        _ = sys:get_state(nova_handlers),
        %% Second registration should be rejected (already exists)
        nova_handlers:register_handler(dup_test, Fun2),
        _ = sys:get_state(nova_handlers),
        {ok, Handler} = nova_handlers:get_handler(dup_test),
        ?assertEqual(Fun1, Handler)
    end}.

register_mfa_handler_test_() ->
    {setup, ?SETUP, ?CLEANUP, fun() ->
        nova_handlers:register_handler(mfa_test, {lists, sublist}),
        _ = sys:get_state(nova_handlers),
        {ok, Handler} = nova_handlers:get_handler(mfa_test),
        ?assert(is_function(Handler, 3)),
        ?assertEqual([b], Handler([a, b, c], 2, 1))
    end}.

register_invalid_callback_test_() ->
    {setup, ?SETUP, ?CLEANUP, fun() ->
        Pid = whereis(nova_handlers),
        Fun = fun(_RetObj, _Callback, _Req) -> {ok, #{}} end,
        ok = nova_handlers:register_handler(kept, Fun),
        ?assertEqual({error, invalid_callback}, nova_handlers:register_handler(bad, my_handler_module)),
        _ = sys:get_state(nova_handlers),
        ?assertEqual(Pid, whereis(nova_handlers)),
        ?assertEqual({error, not_found}, nova_handlers:get_handler(bad)),
        ?assertEqual({ok, Fun}, nova_handlers:get_handler(kept))
    end}.

cast_invalid_callback_test_() ->
    {setup, ?SETUP, ?CLEANUP, fun() ->
        Pid = whereis(nova_handlers),
        gen_server:cast(nova_handlers, {register_handler, bad, {"not", "atoms"}}),
        _ = sys:get_state(nova_handlers),
        ?assertEqual(Pid, whereis(nova_handlers)),
        ?assertEqual({error, not_found}, nova_handlers:get_handler(bad))
    end}.

%%====================================================================
%% unregister_handler/1
%%====================================================================

unregister_handler_test_() ->
    {setup, ?SETUP, ?CLEANUP, fun() ->
        CustomFun = fun(_RetObj, _Callback, _Req) -> ok end,
        nova_handlers:register_handler(to_remove, CustomFun),
        _ = sys:get_state(nova_handlers),
        ?assertMatch({ok, _}, nova_handlers:get_handler(to_remove)),
        ok = nova_handlers:unregister_handler(to_remove),
        ?assertEqual({error, not_found}, nova_handlers:get_handler(to_remove))
    end}.

%%====================================================================
%% format_status/1
%%====================================================================

format_status_test_() ->
    {setup, ?SETUP, ?CLEANUP, fun() ->
        Status = #{state => test, log => [], message => none, reason => none},
        ?assertEqual(Status, nova_handlers:format_status(Status))
    end}.

%%====================================================================
%% code_change/3
%%====================================================================

code_change_test_() ->
    {setup, ?SETUP, ?CLEANUP, fun() ->
        ?assertEqual({ok, my_state}, nova_handlers:code_change("1.0", my_state, []))
    end}.
