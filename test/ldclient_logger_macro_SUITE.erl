-module(ldclient_logger_macro_SUITE).

-include_lib("common_test/include/ct.hrl").
-include_lib("ldclient/src/ldclient_logger.hrl").

%% ct functions
-export([all/0]).
-export([init_per_suite/1]).
-export([end_per_suite/1]).
-export([init_per_testcase/2]).
-export([end_per_testcase/2]).

%% Tests
-export([
    dropped_event_does_not_evaluate_its_arguments/1,
    allowed_event_has_the_location_of_the_call/1
]).

%%====================================================================
%% ct functions
%%====================================================================

all() ->
    [
        dropped_event_does_not_evaluate_its_arguments,
        allowed_event_has_the_location_of_the_call
    ].

init_per_suite(Config) ->
    case application:load(ldclient) of
        ok -> ok;
        {error, {already_loaded, ldclient}} -> ok
    end,
    Config.

end_per_suite(_) ->
    ok.

init_per_testcase(_, Config) ->
    #{level := PrimaryLevel} = logger:get_primary_config(),
    ok = logger:set_primary_config(level, notice),
    %% ldclient_logger_forward sends each event to the registered process.
    ok = application:set_env(ldclient, logger, ldclient_logger_forward),
    true = register(ldclient_logger_events, self()),
    [{primary_level, PrimaryLevel} | Config].

end_per_testcase(_, Config) ->
    ok = application:unset_env(ldclient, logger),
    _ = catch unregister(ldclient_logger_events),
    ok = logger:unset_module_level(?MODULE),
    ok = logger:set_primary_config(level, ?config(primary_level, Config)).

%%====================================================================
%% Tests
%%====================================================================

%% The macro checks the level for the calling module before it evaluates
%% the format arguments.
dropped_event_does_not_evaluate_its_arguments(_) ->
    ?LD_LOG_INFO("Value ~p", [self() ! evaluated]),
    [] = messages(),
    ok = logger:set_module_level(?MODULE, info),
    ?LD_LOG_INFO("Value ~p", [self() ! evaluated]),
    [evaluated, {forwarded_log, _, {info, "Value ~p", [evaluated], _}}] = messages().

allowed_event_has_the_location_of_the_call(_) ->
    Line = ?LINE, ?LD_LOG_WARNING("Value ~p", [1]),
    Self = self(),
    [{forwarded_log, Self, {warning, "Value ~p", [1], Metadata}}] = messages(),
    #{mfa := {?MODULE, allowed_event_has_the_location_of_the_call, 1}, file := ?FILE, line := Line} = Metadata.

%%====================================================================
%% Helpers
%%====================================================================

messages() ->
    receive
        Message -> [Message | messages()]
    after 0 ->
        []
    end.
