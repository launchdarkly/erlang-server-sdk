-module(ldclient_logger_SUITE).

-include_lib("common_test/include/ct.hrl").

%% ct functions
-export([all/0]).
-export([init_per_suite/1]).
-export([end_per_suite/1]).
-export([init_per_testcase/2]).
-export([end_per_testcase/2]).

%% Tests
-export([
    info_logs_are_filtered_at_the_default_level/1,
    application_level_enables_info_logs/1,
    application_level_filters_warnings/1
]).

%% logger handler callback
-export([log/2]).

-define(HANDLER_ID, ldclient_logger_test_handler).
-define(UNKNOWN_FLAG_WARNING, "Unknown feature flag ~p; returning default value").

%%====================================================================
%% ct functions
%%====================================================================

all() ->
    [
        info_logs_are_filtered_at_the_default_level,
        application_level_enables_info_logs,
        application_level_filters_warnings
    ].

init_per_suite(Config) ->
    {ok, _} = application:ensure_all_started(ldclient),
    Config.

end_per_suite(_) ->
    ok = application:stop(ldclient).

init_per_testcase(_, Config) ->
    %% Use the primary level that a node has when nothing configures logger.
    #{level := PrimaryLevel} = logger:get_primary_config(),
    ok = logger:set_primary_config(level, notice),
    ok = logger:add_handler(?HANDLER_ID, ?MODULE, #{config => #{parent => self()}}),
    [{primary_level, PrimaryLevel} | Config].

end_per_testcase(_, Config) ->
    ldclient:stop_all_instances(),
    ok = logger:remove_handler(?HANDLER_ID),
    ok = logger:unset_application_level(ldclient),
    ok = logger:set_primary_config(level, ?config(primary_level, Config)),
    ok.

%%====================================================================
%% Tests
%%====================================================================

info_logs_are_filtered_at_the_default_level(_) ->
    start_instance(),
    [] = [Event || {info, _, _} = Event <- collect_sdk_events()].

application_level_enables_info_logs(_) ->
    ok = logger:set_application_level(ldclient, info),
    start_instance(),
    InfoEvents = [Event || {info, _, _} = Event <- collect_sdk_events()],
    true = length(InfoEvents) > 0,
    %% Each event names the SDK module that logged it.
    true = lists:all(fun({info, Module, _}) -> is_sdk_module(Module) end, InfoEvents).

application_level_filters_warnings(_) ->
    start_instance(),
    Context = ldclient_context:new(<<"user-key">>),
    false = ldclient:variation(<<"missing-flag">>, Context, false),
    1 = count_unknown_flag_warnings(collect_sdk_events()),
    ok = logger:set_application_level(ldclient, error),
    false = ldclient:variation(<<"missing-flag">>, Context, false),
    0 = count_unknown_flag_warnings(collect_sdk_events()).

%%====================================================================
%% Helpers
%%====================================================================

start_instance() ->
    Options = #{
        send_events => false,
        feature_store => ldclient_storage_map,
        datasource => testdata
    },
    ok = ldclient:start_instance("", Options).

count_unknown_flag_warnings(Events) ->
    length([Event || {warning, _, {?UNKNOWN_FLAG_WARNING, _}} = Event <- Events]).

is_sdk_module(Module) ->
    lists:prefix("ldclient", atom_to_list(Module)).

%% Returns the SDK events the handler received as {Level, Module, Msg} tuples.
collect_sdk_events() ->
    collect_sdk_events([]).

collect_sdk_events(Acc) ->
    receive
        {log, Event} -> collect_sdk_events([Event | Acc])
    after 500 ->
        lists:reverse(Acc)
    end.

%%====================================================================
%% logger handler callback
%%====================================================================

log(#{level := Level, msg := Msg, meta := #{domain := [ldclient]} = Meta}, #{config := #{parent := Parent}}) ->
    Module = case Meta of
        #{mfa := {M, _F, _A}} -> M;
        _ -> undefined
    end,
    Parent ! {log, {Level, Module, Msg}},
    ok;
log(_Event, _Config) ->
    ok.
