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
    application_level_filters_warnings/1,
    module_level_applies_to_one_module/1,
    sdk_warnings_reach_the_default_handler_without_a_domain/1,
    sdk_modules_log_only_through_ldclient_logger/1
]).

%% logger handler callback
-export([log/2]).

-define(HANDLER_ID, ldclient_logger_test_handler).
-define(UNKNOWN_FLAG_WARNING, "Unknown feature flag ~p; returning default value").
-define(UNKNOWN_EXTENSION_WARNING,
    "File had unrecognized file extension. Valid extensions are .yaml and .json. File: ~p").

%%====================================================================
%% ct functions
%%====================================================================

all() ->
    [
        info_logs_are_filtered_at_the_default_level,
        application_level_enables_info_logs,
        application_level_filters_warnings,
        module_level_applies_to_one_module,
        sdk_warnings_reach_the_default_handler_without_a_domain,
        sdk_modules_log_only_through_ldclient_logger
    ].

init_per_suite(Config) ->
    {ok, _} = application:ensure_all_started(ldclient),
    [{default_handler_filters, default_handler_filters()} | Config].

end_per_suite(_) ->
    ok = application:stop(ldclient).

init_per_testcase(_, Config) ->
    %% Use the primary level that a node has when nothing configures logger.
    #{level := PrimaryLevel} = logger:get_primary_config(),
    ok = logger:set_primary_config(level, notice),
    %% The test handler has the filters of the OTP default handler, so it
    %% receives the events that the default handler prints.
    HandlerConfig = ?config(default_handler_filters, Config),
    ok = logger:add_handler(?HANDLER_ID, ?MODULE, HandlerConfig#{config => #{parent => self()}}),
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

%% The primary level is notice. The application level lets the info events
%% of the SDK through, so the default logger must not drop them.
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

module_level_applies_to_one_module(_) ->
    ok = logger:set_module_level(ldclient_instance_sup, info),
    start_instance(),
    Context = ldclient_context:new(<<"user-key">>),
    false = ldclient:variation(<<"missing-flag">>, Context, false),
    Events = collect_sdk_events(),
    [ldclient_instance_sup] = lists:usort([Module || {info, Module, _} <- Events]),
    1 = count_unknown_flag_warnings(Events),
    ok = logger:set_module_level(ldclient_eval, error),
    false = ldclient:variation(<<"missing-flag">>, Context, false),
    %% A warning from another SDK module still appears.
    _ = ldclient_config:parse_options("", #{context_keys_capacity => 0}),
    LaterEvents = collect_sdk_events(),
    0 = count_unknown_flag_warnings(LaterEvents),
    [ldclient_config] = [Module || {warning, Module, _} <- LaterEvents].

%% The OTP default handler prints an event only if it has no domain, or an
%% OTP domain. The event keeps the location of the call in the SDK.
sdk_warnings_reach_the_default_handler_without_a_domain(Config) ->
    start_instance(),
    %% The evaluation logs its warning in the calling process.
    false = ldclient:variation(<<"missing-flag">>, ldclient_context:new(<<"user-key">>), false),
    [{warning, {?UNKNOWN_FLAG_WARNING, [<<"missing-flag">>]}, EvalMeta}] =
        [{Level, Msg, Meta} || {Level, ldclient_eval, Msg, Meta} <- collect_sdk_log_events()],
    #{mfa := {ldclient_eval, maybe_warn_unknown_flag, 2}, file := EvalFile, line := EvalLine} = EvalMeta,
    "ldclient_eval.erl" = filename:basename(EvalFile),
    true = is_integer(EvalLine),
    false = maps:is_key(domain, EvalMeta),
    %% The file data source logs its warning in an SDK process.
    start_file_instance(Config),
    [{warning, {?UNKNOWN_EXTENSION_WARNING, _}, FileMeta}] =
        [{Level, Msg, Meta} || {Level, ldclient_update_file_server, Msg, Meta} <- collect_sdk_log_events()],
    #{mfa := {ldclient_update_file_server, read_file, 2}, pid := FileServer} = FileMeta,
    true = FileServer =/= self(),
    false = maps:is_key(domain, FileMeta).

%% SDK modules log only through the SDK log macros. Only ldclient_logger
%% calls OTP logger to log an event.
sdk_modules_log_only_through_ldclient_logger(_) ->
    {ok, Modules} = application:get_key(ldclient, modules),
    true = lists:member(ldclient_eval, Modules),
    [] = [{Module, Import} || Module <- Modules, Module =/= ldclient_logger,
        Import <- imports(Module), is_log_call(Import)].

%%====================================================================
%% Helpers
%%====================================================================

%% Returns the filters of the OTP default handler on a node that has no
%% logger configuration.
default_handler_filters() ->
    {ok, Peer, _Node} = peer:start_link(#{connection => standard_io}),
    try
        {ok, #{filters := Filters, filter_default := FilterDefault}} =
            peer:call(Peer, logger, get_handler_config, [default]),
        #{filters => Filters, filter_default => FilterDefault}
    after
        peer:stop(Peer)
    end.

start_instance() ->
    Options = #{
        send_events => false,
        feature_store => ldclient_storage_map,
        datasource => testdata
    },
    ok = ldclient:start_instance("", Options).

%% The file data source logs a warning for a file without a known
%% extension. The SDK reads the file in its update processor.
start_file_instance(Config) ->
    Path = filename:join(?config(priv_dir, Config), "flags.txt"),
    ok = file:write_file(Path, <<"{}">>),
    ok = ldclient:start_instance("", file_instance, #{
        send_events => false,
        feature_store => ldclient_storage_map,
        file_datasource => true,
        file_paths => [Path]
    }).

count_unknown_flag_warnings(Events) ->
    length([Event || {warning, _, {?UNKNOWN_FLAG_WARNING, _}} = Event <- Events]).

is_sdk_module(Module) ->
    lists:prefix("ldclient", atom_to_list(Module)).

imports(Module) ->
    {ok, {Module, [{imports, Imports}]}} = beam_lib:chunks(code:which(Module), [imports]),
    Imports.

%% The SDK log macros call logger:allow/2 to check the level.
is_log_call({logger, allow, 2}) -> false;
is_log_call({logger, _, _}) -> true;
is_log_call({error_logger, _, _}) -> true;
is_log_call(_) -> false.

%% Returns the SDK events the handler received as {Level, Module, Msg} tuples.
collect_sdk_events() ->
    [{Level, Module, Msg} || {Level, Module, Msg, _Meta} <- collect_sdk_log_events()].

%% Returns the SDK events the handler received as {Level, Module, Msg, Meta}
%% tuples.
collect_sdk_log_events() ->
    collect_sdk_log_events([]).

collect_sdk_log_events(Acc) ->
    receive
        {log, {_, Module, _, _} = Event} ->
            case is_sdk_module(Module) of
                true -> collect_sdk_log_events([Event | Acc]);
                false -> collect_sdk_log_events(Acc)
            end
    after 500 ->
        lists:reverse(Acc)
    end.

%%====================================================================
%% logger handler callback
%%====================================================================

log(#{level := Level, msg := Msg, meta := Meta}, #{config := #{parent := Parent}}) ->
    Module = case Meta of
        #{mfa := {M, _F, _A}} -> M;
        _ -> undefined
    end,
    Parent ! {log, {Level, Module, Msg, Meta}},
    ok.
