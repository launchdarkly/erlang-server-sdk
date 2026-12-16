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
    invalid_context_for_an_event_logs_a_warning/1,
    invalid_context_for_an_evaluation_logs_a_warning/1,
    invalid_context_for_all_flags_state_logs_one_warning/1
]).

%% logger handler callback
-export([log/2]).

-define(HANDLER_ID, ldclient_logger_test_handler).
-define(UNKNOWN_FLAG_WARNING, "Unknown feature flag ~p; returning default value").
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
        invalid_context_for_an_event_logs_a_warning,
        invalid_context_for_an_evaluation_logs_a_warning,
        invalid_context_for_all_flags_state_logs_one_warning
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
