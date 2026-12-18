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
    reserved_attribute_warning_names_the_attributes/1,
    application_level_enables_info_logs/1,
    application_level_filters_warnings/1,
    module_level_applies_to_one_module/1,
    sdk_warnings_reach_the_default_handler_without_a_domain/1,
    sdk_modules_log_only_through_ldclient_logger/1,
    custom_logger_receives_events_with_the_location/1,
    custom_logger_is_loaded_when_needed/1,
    raising_logger_does_not_stop_sdk_processes/1,
    invalid_logger_setting_uses_the_default/1,
    invalid_logger_setting_logs_a_warning_at_start/1,
    invalid_context_for_an_event_logs_a_warning/1,
    invalid_context_for_an_evaluation_logs_a_warning/1,
    invalid_context_for_all_flags_state_logs_one_warning/1,
    name_that_is_not_a_string_logs_one_warning/1
]).

%% logger handler callback
-export([log/2]).

-define(HANDLER_ID, ldclient_logger_test_handler).
%% The test logger modules send their messages to this name.
-define(EVENTS, ldclient_logger_events).
-define(UNKNOWN_FLAG_WARNING, "Unknown feature flag ~p; returning default value").
-define(UNKNOWN_EXTENSION_WARNING,
    "File had unrecognized file extension. Valid extensions are .yaml and .json. File: ~p").
-define(CAPACITY_WARNING,
    "Exceeded event queue capacity (~b) for ~p: dropped ~b events since the last flush."
    " Increase events_capacity to avoid dropping events.").
-define(INVALID_CONTEXT_WARNING, "~p called with an invalid context (~s); the SDK does not send an event").
-define(INVALID_CONTEXT_EVALUATION_WARNING, "Flag ~p evaluated with an invalid context (~s); returning default value").
-define(INVALID_CONTEXT_ALL_FLAGS_STATE_WARNING,
    "all_flags_state called with an invalid context (~s); returning an invalid state").
-define(INVALID_CONTEXT_ALL_FLAGS_VALUES_WARNING,
    "all_flags_state called with an invalid context (~s); returning no flag values").

%%====================================================================
%% ct functions
%%====================================================================

all() ->
    [
        info_logs_are_filtered_at_the_default_level,
        reserved_attribute_warning_names_the_attributes,
        application_level_enables_info_logs,
        application_level_filters_warnings,
        module_level_applies_to_one_module,
        sdk_warnings_reach_the_default_handler_without_a_domain,
        sdk_modules_log_only_through_ldclient_logger,
        custom_logger_receives_events_with_the_location,
        custom_logger_is_loaded_when_needed,
        raising_logger_does_not_stop_sdk_processes,
        invalid_logger_setting_uses_the_default,
        invalid_logger_setting_logs_a_warning_at_start,
        invalid_context_for_an_event_logs_a_warning,
        invalid_context_for_an_evaluation_logs_a_warning,
        invalid_context_for_all_flags_state_logs_one_warning,
        name_that_is_not_a_string_logs_one_warning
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
    true = register(?EVENTS, self()),
    [{primary_level, PrimaryLevel} | Config].

end_per_testcase(_, Config) ->
    ldclient:stop_all_instances(),
    ok = application:unset_env(ldclient, logger),
    _ = catch unregister(?EVENTS),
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

%% For a context that uses reserved names in its attributes map, each call logs one warning. The warning
%% gives the reserved names for each kind.
reserved_attribute_warning_names_the_attributes(_) ->
    start_instance(),
    {ok, Flag} = ldclient_testdata:flag(<<"known-flag">>),
    ok = ldclient_testdata:update(Flag),
    Single = #{kind => <<"user">>, key => <<"user-key">>, attributes => #{<<"key">> => <<"other-key">>}},
    Multi = #{
        kind => <<"multi">>,
        <<"user">> => #{key => <<"user-key">>, attributes => #{name => <<"Sandy">>, <<"email">> => <<"e">>}},
        <<"org">> => #{key => <<"org-key">>, attributes => #{<<"kind">> => <<"x">>, <<"_meta">> => #{}}}
    },
    SingleDescription = <<"the attributes map of the \"user\" context uses reserved names: key">>,
    MultiDescription = <<"in the multi-context, the attributes map of the \"org\" context uses reserved names: "
        "kind, _meta; the attributes map of the \"user\" context uses reserved names: name">>,
    Options = #{with_reasons => true, client_side_only => false},
    _ = collect_sdk_events(),
    lists:foreach(fun({Context, Description}) ->
        lists:foreach(fun({Call, Warning}) ->
            _ = Call(Context),
            {[Warning], Description} =
                {[{Module, Format, Args} || {warning, Module, {Format, Args}} <- collect_sdk_events()], Description}
        end, [
            {fun(C) -> ldclient:variation(<<"known-flag">>, C, false) end,
                {ldclient_eval, ?INVALID_CONTEXT_EVALUATION_WARNING, [<<"known-flag">>, Description]}},
            {fun(C) -> ldclient:variation_detail(<<"missing-flag">>, C, false) end,
                {ldclient_eval, ?INVALID_CONTEXT_EVALUATION_WARNING, [<<"missing-flag">>, Description]}},
            {fun(C) -> ldclient:all_flags_state(C) end,
                {ldclient_eval, ?INVALID_CONTEXT_ALL_FLAGS_VALUES_WARNING, [Description]}},
            {fun(C) -> ldclient:all_flags_state(C, Options, default) end,
                {ldclient_eval, ?INVALID_CONTEXT_ALL_FLAGS_STATE_WARNING, [Description]}},
            {fun(C) -> ldclient:identify(C) end,
                {ldclient, ?INVALID_CONTEXT_WARNING, [identify, Description]}},
            {fun(C) -> ldclient:track(<<"event-key">>, C, #{}) end,
                {ldclient, ?INVALID_CONTEXT_WARNING, [track, Description]}},
            {fun(C) -> ldclient:track_metric(<<"event-key">>, C, #{}, 1) end,
                {ldclient, ?INVALID_CONTEXT_WARNING, [track_metric, Description]}}
        ])
    end, [{Single, SingleDescription}, {Multi, MultiDescription}]),
    %% A valid context with a nested object that uses these names logs no warning.
    Nested = #{kind => <<"user">>, key => <<"user-key">>, attributes => #{<<"address">> => #{<<"key">> => <<"a">>}}},
    true = ldclient:variation(<<"known-flag">>, Nested, false),
    [] = [Event || {warning, _, _} = Event <- collect_sdk_events()].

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

%% A direct call to OTP logger or error_logger does not use the logger
%% setting. Only ldclient_logger calls OTP logger to log an event.
sdk_modules_log_only_through_ldclient_logger(_) ->
    {ok, Modules} = application:get_key(ldclient, modules),
    true = lists:member(ldclient_eval, Modules),
    [] = [{Module, Import} || Module <- Modules, Module =/= ldclient_logger,
        Import <- imports(Module), is_log_call(Import)].

custom_logger_receives_events_with_the_location(_) ->
    start_instance(),
    ok = application:set_env(ldclient, logger, ldclient_logger_forward),
    Context = ldclient_context:new(<<"user-key">>),
    false = ldclient:variation(<<"missing-flag">>, Context, false),
    Self = self(),
    [{Self, {warning, ?UNKNOWN_FLAG_WARNING, [<<"missing-flag">>], Meta}}] = forwarded_events(),
    [file, line, mfa] = lists:sort(maps:keys(Meta)),
    #{mfa := {ldclient_eval, maybe_warn_unknown_flag, 2}, file := File, line := Line} = Meta,
    "ldclient_eval.erl" = filename:basename(File),
    true = is_integer(Line),
    %% The custom logger replaces the default logger.
    0 = count_unknown_flag_warnings(collect_sdk_events()),
    %% The SDK checks the level before it calls the custom logger.
    ok = logger:set_application_level(ldclient, error),
    false = ldclient:variation(<<"missing-flag">>, Context, false),
    [] = forwarded_events(),
    ok = logger:unset_application_level(ldclient),
    %% A change to the setting applies to the next event.
    ok = application:unset_env(ldclient, logger),
    false = ldclient:variation(<<"missing-flag">>, Context, false),
    [] = forwarded_events(),
    1 = count_unknown_flag_warnings(collect_sdk_events()).

%% In interactive mode, a module is loaded when it is first called. The SDK
%% loads a custom logger module that is not loaded yet.
custom_logger_is_loaded_when_needed(_) ->
    start_instance(),
    {module, ldclient_logger_forward} = code:ensure_loaded(ldclient_logger_forward),
    _ = code:purge(ldclient_logger_forward),
    true = code:delete(ldclient_logger_forward),
    _ = code:purge(ldclient_logger_forward),
    false = erlang:module_loaded(ldclient_logger_forward),
    ok = application:set_env(ldclient, logger, ldclient_logger_forward),
    false = ldclient:variation(<<"missing-flag">>, ldclient_context:new(<<"user-key">>), false),
    [{_, {warning, ?UNKNOWN_FLAG_WARNING, [<<"missing-flag">>], _}}] = forwarded_events(),
    0 = count_unknown_flag_warnings(collect_sdk_events()).

%% The SDK catches an exception from a custom logger in its own processes
%% and in the processes that call it. It logs the event and the exception
%% through OTP logger.
raising_logger_does_not_stop_sdk_processes(Config) ->
    start_instance(),
    ok = application:set_env(ldclient, logger, ldclient_logger_raise),
    %% An evaluation completes in the calling process.
    false = ldclient:variation(<<"missing-flag">>, ldclient_context:new(<<"user-key">>), false),
    Self = self(),
    ok = receive_raising_log(Self, ?UNKNOWN_FLAG_WARNING),
    %% A data source process continues.
    start_file_instance(Config),
    FileServer = receive_raising_log(?UNKNOWN_EXTENSION_WARNING),
    _ = sys:get_state(FileServer),
    %% The event server continues. The buffer holds one event, so the flush
    %% reports the second event as dropped.
    EventSink = start_event_sink(),
    ok = ldclient:start_instance("", events_instance, #{
        send_events => true,
        events_capacity => 1,
        events_inbox_capacity => 100,
        events_dispatcher => ldclient_event_dispatch_test,
        feature_store => ldclient_storage_map,
        datasource => testdata
    }),
    ok = ldclient:identify(ldclient_context:new(<<"context-1">>), events_instance),
    ok = ldclient:identify(ldclient_context:new(<<"context-2">>), events_instance),
    ok = ldclient_event_server:flush(events_instance),
    EventServer = whereis(ldclient_event_server_events_instance),
    ok = receive_raising_log(EventServer, ?CAPACITY_WARNING),
    _ = sys:get_state(EventServer),
    ok = ldclient:stop_instance(events_instance),
    exit(EventSink, kill),
    %% The default handler gets each event, and an error for each exception.
    Events = collect_sdk_log_events(),
    1 = count_unknown_flag_warnings([{Level, Module, Msg} || {Level, Module, Msg, _} <- Events]),
    [_] = [ok || {warning, ldclient_update_file_server, {?UNKNOWN_EXTENSION_WARNING, _}, _} <- Events],
    Failures = [Args || {error, ldclient_logger, {_Format, Args}, _} <- Events],
    true = length(Failures) >= 3,
    true = lists:all(fun([ldclient_logger_raise, error, logger_failed, _Stacktrace]) -> true end, Failures).

invalid_logger_setting_uses_the_default(_) ->
    start_instance(),
    Context = ldclient_context:new(<<"user-key">>),
    lists:foreach(fun(Value) ->
        ok = application:set_env(ldclient, logger, Value),
        false = ldclient:variation(<<"missing-flag">>, Context, false),
        {1, Value} = {count_unknown_flag_warnings(collect_sdk_events()), Value}
    end, [
        %% No module has this name.
        ldclient_no_such_logger_module,
        %% These modules do not export log/4.
        lists,
        ldclient_logger,
        %% These values are not module names.
        "ldclient_logger_forward",
        {ldclient_logger_forward}
    ]),
    [] = forwarded_events().

invalid_logger_setting_logs_a_warning_at_start(_) ->
    ok = application:stop(ldclient),
    ok = application:set_env(ldclient, logger, ldclient_no_such_logger_module),
    ok = application:start(ldclient),
    [{warning, ldclient_logger, {_, [ldclient_no_such_logger_module]}}] =
        [Event || {_, ldclient_logger, _} = Event <- collect_sdk_events()],
    %% A valid setting logs no warning.
    ok = application:stop(ldclient),
    ok = application:set_env(ldclient, logger, ldclient_logger_forward),
    ok = application:start(ldclient),
    [] = [Event || {_, ldclient_logger, _} = Event <- collect_sdk_events()],
    [] = [Args || {_, {_, _, Args, #{mfa := {ldclient_logger, _, _}}}} <- forwarded_events()].

%% The warning says why the context is not valid.
invalid_context_for_an_event_logs_a_warning(_) ->
    start_instance(),
    %% A map without a kind is not a valid context.
    MapWithoutKind = #{key => <<"user-key">>},
    ok = ldclient:identify(MapWithoutKind),
    ok = ldclient:track(<<"event-key">>, MapWithoutKind, #{}),
    ok = ldclient:track_metric(<<"event-key">>, MapWithoutKind, #{}, 1),
    ok = ldclient:identify(#{kind => <<"user">>, key => <<>>}),
    [
        {identify, <<"the context has no kind">>},
        {track, <<"the context has no kind">>},
        {track_metric, <<"the context has no kind">>},
        {identify, <<"the context key is empty">>}
    ] = [{Function, Description} ||
        {warning, ldclient, {?INVALID_CONTEXT_WARNING, [Function, Description]}} <- collect_sdk_events()].

invalid_context_for_an_evaluation_logs_a_warning(_) ->
    start_instance(),
    false = ldclient:variation(<<"missing-flag">>, #{key => <<"user-key">>}, false),
    false = ldclient:variation(<<"missing-flag">>, #{kind => <<"user">>, key => <<>>}, false),
    [
        {<<"missing-flag">>, <<"the context has no kind">>},
        {<<"missing-flag">>, <<"the context key is empty">>}
    ] = [{FlagKey, Description} ||
        {warning, ldclient_eval, {?INVALID_CONTEXT_EVALUATION_WARNING, [FlagKey, Description]}} <- collect_sdk_events()].

%% For an invalid context, each all_flags_state call logs one warning that says why the context
%% is not valid. The SDK does not evaluate the flags, so it logs no warning for each flag.
invalid_context_for_all_flags_state_logs_one_warning(_) ->
    start_instance(),
    lists:foreach(fun(FlagKey) ->
        {ok, Flag} = ldclient_testdata:flag(FlagKey),
        ok = ldclient_testdata:update(ldclient_flagbuilder:on(true, Flag))
    end, [<<"flag-a">>, <<"flag-b">>]),
    #{flag_values := #{<<"flag-a">> := true, <<"flag-b">> := true}} =
        ldclient:all_flags_state(ldclient_context:new(<<"user-key">>)),
    Options = #{with_reasons => true, client_side_only => false},
    _ = collect_sdk_events(),
    Cases = [
        {#{key => <<"user-key">>}, <<"the context has no kind">>},
        {#{kind => <<"user">>, key => <<>>}, <<"the context key is empty">>},
        {#{kind => <<"bad$kind">>, key => <<"user-key">>}, <<"the context kind has characters that are not allowed">>},
        {#{kind => <<"multi">>, <<"user">> => #{key => <<"user-key">>}, <<"org">> => #{key => <<>>}},
            <<"in the multi-context, the context key is empty">>}
    ],
    lists:foreach(fun({Context, Description}) ->
        _ = ldclient:all_flags_state(Context),
        _ = ldclient:all_flags_state(Context, default),
        _ = ldclient:all_flags_state(Context, Options, default),
        {[
            {ldclient_eval, ?INVALID_CONTEXT_ALL_FLAGS_VALUES_WARNING, [Description]},
            {ldclient_eval, ?INVALID_CONTEXT_ALL_FLAGS_VALUES_WARNING, [Description]},
            {ldclient_eval, ?INVALID_CONTEXT_ALL_FLAGS_STATE_WARNING, [Description]}
        ], Context} = {[{Module, Format, Args} || {warning, Module, {Format, Args}} <- collect_sdk_events()], Context}
    end, Cases),
    %% An offline client returns its result before it checks the context.
    ok = ldclient:start_instance("", offline_instance, #{offline => true, send_events => false,
        feature_store => ldclient_storage_map, datasource => testdata}),
    _ = collect_sdk_events(),
    #{flag_values := Values} = ldclient:all_flags_state(#{key => <<"user-key">>}, offline_instance),
    0 = map_size(Values),
    #{<<"$valid">> := false} = ldclient:all_flags_state(#{key => <<"user-key">>}, Options, offline_instance),
    [] = [Event || {warning, _, _} = Event <- collect_sdk_events()].

%% For a context with a name that is not a string, each call logs one warning. The warning says why the
%% context is not valid. It does not contain the name.
name_that_is_not_a_string_logs_one_warning(_) ->
    start_instance(),
    {ok, Flag} = ldclient_testdata:flag(<<"known-flag">>),
    ok = ldclient_testdata:update(Flag),
    Options = #{with_reasons => true, client_side_only => false},
    Calls = [
        {fun(C) -> ldclient:variation(<<"known-flag">>, C, false) end,
            fun(D) -> {ldclient_eval, ?INVALID_CONTEXT_EVALUATION_WARNING, [<<"known-flag">>, D]} end},
        {fun(C) -> ldclient:variation_detail(<<"missing-flag">>, C, false) end,
            fun(D) -> {ldclient_eval, ?INVALID_CONTEXT_EVALUATION_WARNING, [<<"missing-flag">>, D]} end},
        {fun(C) -> ldclient:all_flags_state(C) end,
            fun(D) -> {ldclient_eval, ?INVALID_CONTEXT_ALL_FLAGS_VALUES_WARNING, [D]} end},
        {fun(C) -> ldclient:all_flags_state(C, Options, default) end,
            fun(D) -> {ldclient_eval, ?INVALID_CONTEXT_ALL_FLAGS_STATE_WARNING, [D]} end},
        {fun(C) -> ldclient:identify(C) end,
            fun(D) -> {ldclient, ?INVALID_CONTEXT_WARNING, [identify, D]} end},
        {fun(C) -> ldclient:track(<<"event-key">>, C, #{}) end,
            fun(D) -> {ldclient, ?INVALID_CONTEXT_WARNING, [track, D]} end},
        {fun(C) -> ldclient:track_metric(<<"event-key">>, C, #{}, 1) end,
            fun(D) -> {ldclient, ?INVALID_CONTEXT_WARNING, [track_metric, D]} end}
    ],
    Cases = lists:flatmap(fun(Name) ->
        [
            {ldclient_context:set(name, Name, ldclient_context:new(<<"user-key">>)),
                <<"the name of the \"user\" context is not a string">>},
            {ldclient_context:set(<<"org">>, name, Name, ldclient_context:new_multi_from([
                ldclient_context:new(<<"user-key">>),
                ldclient_context:new(<<"org-key">>, <<"org">>)
            ])),
                <<"in the multi-context, the name of the \"org\" context is not a string">>}
        ]
    end, ['Sandy-Name-Value', "Sandy-Name-Value", #{<<"first">> => <<"Sandy-Name-Value">>}, 98765]),
    _ = collect_sdk_events(),
    lists:foreach(fun({Context, Description}) ->
        lists:foreach(fun({Call, _}) -> _ = Call(Context) end, Calls),
        Expected = [{warning, Module, {Format, Args}} || {_, Warning} <- Calls,
            {Module, Format, Args} <- [Warning(Description)]],
        {Expected, Context} = {collect_sdk_events(), Context},
        lists:foreach(fun({warning, _, {Format, Args}}) ->
            Text = lists:flatten(io_lib:format(Format, Args)),
            {nomatch, Text} = {string:find(Text, "Sandy-Name-Value"), Text},
            {nomatch, Text} = {string:find(Text, "98765"), Text}
        end, Expected)
    end, Cases),
    %% A binary name is valid. A null, nil or undefined name is the same as no name. The calls log no warning.
    lists:foreach(fun(Name) ->
        Context = ldclient_context:set(name, Name, ldclient_context:new(<<"user-key">>)),
        Multi = ldclient_context:set(<<"org">>, name, Name, ldclient_context:new_multi_from([
            ldclient_context:new(<<"user-key">>),
            ldclient_context:new(<<"org-key">>, <<"org">>)
        ])),
        lists:foreach(fun(C) ->
            true = ldclient:variation(<<"known-flag">>, C, false),
            ok = ldclient:identify(C)
        end, [Context, Multi])
    end, [<<"Sandy">>, null, nil, undefined]),
    [] = collect_sdk_events().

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

%% The test dispatcher sends each payload to a process with this name.
start_event_sink() ->
    Sink = spawn(fun Loop() -> receive _ -> Loop() end end),
    true = register(ldclient_test_events, Sink),
    Sink.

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

%% Returns the events that ldclient_logger_forward received, as
%% {CallingProcess, {Level, Format, Args, Metadata}} tuples.
forwarded_events() ->
    forwarded_events([]).

forwarded_events(Acc) ->
    receive
        {forwarded_log, Pid, Event} -> forwarded_events([{Pid, Event} | Acc])
    after 500 ->
        lists:reverse(Acc)
    end.

%% Waits until ldclient_logger_raise is called for the format, and returns
%% the process that called it.
receive_raising_log(Format) ->
    receive
        {raising_log, Pid, {warning, Format}} -> Pid
    after 5000 ->
        ct:fail({no_logger_call, Format})
    end.

receive_raising_log(Pid, Format) ->
    receive
        {raising_log, Pid, {warning, Format}} -> ok
    after 5000 ->
        ct:fail({no_logger_call, Pid, Format})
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
