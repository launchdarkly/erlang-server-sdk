-module(ldclient_sdk_key_logging_SUITE).

-include_lib("common_test/include/ct.hrl").

%% ct functions
-export([all/0]).
-export([init_per_suite/1]).
-export([end_per_suite/1]).
-export([init_per_testcase/2]).
-export([end_per_testcase/2]).

%% Tests
-export([
    format_status_poll_server_redacts_sdk_key/1,
    format_status_event_process_server_redacts_sdk_key/1,
    event_dispatch_httpc_error_does_not_log_sdk_key/1,
    streaming_connection_error_does_not_log_sdk_key/1,
    failed_start_does_not_log_the_settings/1,
    start_interrupted_by_an_exit_of_ldclient_sup_does_not_log_the_settings/1
]).

%% logger handler callback
-export([log/2]).

%%====================================================================
%% ct functions
%%====================================================================

all() ->
    [
        format_status_poll_server_redacts_sdk_key,
        format_status_event_process_server_redacts_sdk_key,
        event_dispatch_httpc_error_does_not_log_sdk_key,
        streaming_connection_error_does_not_log_sdk_key,
        failed_start_does_not_log_the_settings,
        start_interrupted_by_an_exit_of_ldclient_sup_does_not_log_the_settings
    ].

init_per_suite(Config) ->
    {ok, _} = application:ensure_all_started(ldclient),
    Config.

end_per_suite(_) ->
    ok = application:stop(ldclient).

init_per_testcase(_, Config) ->
    % Install a custom logger handler to capture logs
    HandlerId = ldclient_sdk_key_test_handler,
    ok = logger:add_handler(HandlerId, ?MODULE, #{config => #{parent => self()}}),
    Config.

end_per_testcase(_, _Config) ->
    HandlerId = ldclient_sdk_key_test_handler,
    ok = logger:remove_handler(HandlerId),
    ok.

%%====================================================================
%% Tests
%%====================================================================

%% Test that format_status for polling server redacts the SDK key
format_status_poll_server_redacts_sdk_key(_) ->
    SdkKey = "sdk-test-key-12345",
    State = #{
        sdk_key => SdkKey,
        feature_store => ldclient_storage_map,
        storage_tag => test,
        requestor => ldclient_update_requestor_httpc,
        requestor_state => #{},
        poll_uri => "http://example.com",
        poll_interval => 30000
    },

    % Call format_status as the gen_server would
    FormattedStatus = ldclient_update_poll_server:format_status(#{state => State}),

    % Extract the formatted state
    #{state := FormattedState} = FormattedStatus,

    % Verify SDK key is redacted
    "[REDACTED]" = maps:get(sdk_key, FormattedState),

    % Verify the formatted status doesn't contain the actual SDK key
    StatusStr = lists:flatten(io_lib:format("~p", [FormattedStatus])),
    nomatch = string:find(StatusStr, SdkKey).

%% Test that format_status for event process server redacts the SDK key
format_status_event_process_server_redacts_sdk_key(_) ->
    SdkKey = "sdk-test-key-67890",
    State = #{
        sdk_key => SdkKey,
        dispatcher => ldclient_event_dispatch_httpc,
        global_private_attributes => [],
        events_uri => "http://example.com/events",
        tag => test,
        dispatcher_state => #{}
    },

    % Call format_status as the gen_server would
    FormattedStatus = ldclient_event_process_server:format_status(#{state => State}),

    % Extract the formatted state
    #{state := FormattedState} = FormattedStatus,

    % Verify SDK key is redacted
    "[REDACTED]" = maps:get(sdk_key, FormattedState),

    % Verify the formatted status doesn't contain the actual SDK key
    StatusStr = lists:flatten(io_lib:format("~p", [FormattedStatus])),
    nomatch = string:find(StatusStr, SdkKey).

%% Test that event dispatch httpc errors don't log SDK keys
event_dispatch_httpc_error_does_not_log_sdk_key(Config) ->
    SdkKey = "sdk-test-event-key-with-newline\n",

    % Start bookish_spork to mock HTTP endpoint that will fail
    {ok, _} = bookish_spork:start_server(),

    % Configure spork to respond with connection error by not responding at all
    % We'll let the request timeout

    Tag = test_event_dispatch,
    Options = #{
        base_uri => "http://localhost:32002",
        events_uri => "http://localhost:32002",
        stream => false,
        offline => true,
        send_events => true,
        http_options => #{connect_timeout => 100}
    },

    ok = ldclient_config:register(Tag, ldclient_config:parse_options(SdkKey, Options)),

    % Initialize the dispatcher
    State = ldclient_event_dispatch_httpc:init(Tag, SdkKey),

    % Clear any existing messages
    flush_messages(),

    % Try to send events to a non-responding endpoint
    Result = ldclient_event_dispatch_httpc:send(State, <<"[]">>, [], uuid:get_v4(), "http://localhost:32002/events"),

    % Should get an error
    {error, _, SafeReason} = Result,

    % Verify the error reason doesn't contain the SDK key
    nomatch = string:find(SafeReason, SdkKey),
    nomatch = string:find(SafeReason, "sdk-test-event-key"),

    % Stop bookish_spork
    bookish_spork:stop_server(),

    ldclient_config:unregister(Tag).

%% Test that streaming connection errors don't log SDK keys
streaming_connection_error_does_not_log_sdk_key(_) ->
    SdkKey = "sdk-test-stream-key",

    % Test the format_shotgun_error function with various error types
    ErrorScenarios = [
        {gun_error, connection_refused},
        {shutdown, closed},
        timeout,
        econnrefused,
        nxdomain
    ],

    lists:foreach(fun(Error) ->
        SafeError = ldclient_key_redaction:format_shotgun_error(Error),
        % Verify the safe error doesn't contain any SDK key pattern
        nomatch = string:find(SafeError, SdkKey),
        % Verify it's a safe error message
        true = is_list(SafeError)
    end, ErrorScenarios).

%% A start writes the settings to a table of the ldclient application. When
%% the application does not run, the start exits with a reason that names
%% the tag, not the settings. The settings hold the SDK key and the Redis
%% password. The stack trace has no arguments, and it has the frames of the
%% caller. The test catches one exit. A second exit ends a proc_lib process,
%% which writes a crash report.
failed_start_does_not_log_the_settings(_) ->
    SdkKey = "sdk-start-key-2468",
    RedisPassword = "redis-pass-1357",
    Options = #{redis_password => RedisPassword},
    ok = application:stop(ldclient),
    try
        {Reason, Stacktrace} =
            try ldclient:start_instance(SdkKey, start_tag, Options) of
                Result -> ct:fail("The start returned ~p", [Result])
            catch
                exit:R:S -> {R, S}
            end,
        {noproc, {ldclient_config, {register, start_tag}}} = Reason,
        [] = [Frame || {_, _, Arguments, _} = Frame <- Stacktrace, not is_integer(Arguments)],
        true = lists:member({?MODULE, failed_start_does_not_log_the_settings},
            [{M, F} || {M, F, _, _} <- Stacktrace]),
        flush_messages(),
        {Pid, Ref} = proc_lib:spawn_opt(fun() -> ldclient:start_instance(SdkKey, start_tag, Options) end, [monitor]),
        receive
            {'DOWN', Ref, process, Pid, Exit} ->
                {noproc, {ldclient_config, {register, start_tag}}} = Exit
        after 5000 ->
            ct:fail("The process that starts the instance did not exit")
        end,
        Logs = collect_logs(),
        true = lists:any(fun(Log) -> string:find(Log, "start_tag") =/= nomatch end, Logs),
        [] = [Log || Log <- Logs, string:find(Log, SdkKey) =/= nomatch orelse string:find(Log, RedisPassword) =/= nomatch]
    after
        {ok, _} = application:ensure_all_started(ldclient)
    end.

%% A start wrote its settings and waits for ldclient_sup. The test suspends
%% ldclient_sup, so the start waits between these steps. Then ldclient_sup
%% exits, and the ldclient application stops. The start exits, and the
%% process that called it writes a crash report. No log event holds the
%% settings.
start_interrupted_by_an_exit_of_ldclient_sup_does_not_log_the_settings(_) ->
    SdkKey = "sdk-interrupted-key-1357",
    RedisPassword = "redis-interrupted-pass-2468",
    Options = #{redis_password => RedisPassword},
    flush_messages(),
    Sup = whereis(ldclient_sup),
    ok = sys:suspend(Sup),
    {Pid, Ref} = proc_lib:spawn_opt(
        fun() -> ldclient:start_instance(SdkKey, interrupted_tag, Options) end, [monitor]),
    try
        ok = wait_until_start_queued(Sup, 1000),
        true = lists:member(interrupted_tag, ldclient_config:get_registered_tags())
    after
        exit(Sup, kill)
    end,
    receive
        {'DOWN', Ref, process, Pid, _Exit} -> ok
    after 5000 ->
        ct:fail("The process that starts the instance did not exit")
    end,
    Logs = collect_logs(),
    [] = [Log || Log <- Logs, string:find(Log, SdkKey) =/= nomatch orelse string:find(Log, RedisPassword) =/= nomatch],
    ok = wait_until_stopped(ldclient, 500),
    {ok, _} = application:ensure_all_started(ldclient),
    false = lists:member(interrupted_tag, ldclient_config:get_registered_tags()).

%%====================================================================
%% Helper functions
%%====================================================================

%% Wait until the queue of the supervisor holds a start_child call.
wait_until_start_queued(_Sup, 0) ->
    ct:fail("ldclient_sup has no start_child call in its queue");
wait_until_start_queued(Sup, Retries) ->
    {messages, Messages} = process_info(Sup, messages),
    case [Request || {'$gen_call', _, {start_child, _} = Request} <- Messages] of
        [_ | _] ->
            ok;
        [] ->
            timer:sleep(5),
            wait_until_start_queued(Sup, Retries - 1)
    end.

wait_until_stopped(App, 0) ->
    ct:fail("~p did not stop", [App]);
wait_until_stopped(App, Retries) ->
    case lists:keymember(App, 1, application:which_applications()) of
        false ->
            ok;
        true ->
            timer:sleep(10),
            wait_until_stopped(App, Retries - 1)
    end.

%% Get the text of the log events that the handler sent to this process.
collect_logs() ->
    receive
        {log, _Level, Text} -> [lists:flatten(Text) | collect_logs()]
    after 500 ->
        []
    end.

flush_messages() ->
    receive
        _ -> flush_messages()
    after 0 ->
        ok
    end.

%%====================================================================
%% logger handler callback
%%====================================================================

log(#{level := Level, msg := Msg}, #{config := #{parent := Parent}}) ->
    FormattedMsg = case Msg of
        {string, S} -> S;
        {report, Report} -> io_lib:format("~p", [Report]);
        {Format, Args} -> io_lib:format(Format, Args)
    end,
    Parent ! {log, Level, FormattedMsg},
    ok.
