-module(ldclient_event_compression_SUITE).

-include_lib("common_test/include/ct.hrl").

%% ct functions
-export([all/0]).
-export([init_per_suite/1]).
-export([end_per_suite/1]).
-export([init_per_testcase/2]).
-export([end_per_testcase/2]).

%% Tests
-export([
    events_are_compressed_by_default/1,
    events_are_not_compressed_when_compression_is_off/1,
    a_retry_sends_the_compressed_body_without_compressing_it_again/1,
    a_retry_sends_the_same_plain_body/1,
    a_redispatch_after_a_worker_exit_sends_the_same_bytes/1,
    flush_size_is_the_json_size_before_compression/1,
    a_dispatcher_without_send_5_fails_the_start/1
]).

-define(TAG, compression).

%%====================================================================
%% ct functions
%%====================================================================

all() ->
    [
        events_are_compressed_by_default,
        events_are_not_compressed_when_compression_is_off,
        a_retry_sends_the_compressed_body_without_compressing_it_again,
        a_retry_sends_the_same_plain_body,
        a_redispatch_after_a_worker_exit_sends_the_same_bytes,
        flush_size_is_the_json_size_before_compression,
        a_dispatcher_without_send_5_fails_the_start
    ].

init_per_suite(Config) ->
    {ok, _} = application:ensure_all_started(ldclient),
    Config.

end_per_suite(_) ->
    ok = application:stop(ldclient).

%% The capture dispatcher sends each payload to the test case process.
init_per_testcase(_, Config) ->
    true = register(ldclient_test_events, self()),
    Config.

end_per_testcase(_, _Config) ->
    _ = (catch ldclient:stop_instance(?TAG)),
    ok = ldclient_event_dispatch_capture:reset(?TAG),
    _ = (catch unregister(ldclient_test_events)),
    ok.

%%====================================================================
%% Tests
%%====================================================================

%% By default the pipeline compresses the JSON of a batch with gzip. It gives
%% the dispatcher the Content-Encoding header that tells the receiver so.
events_are_compressed_by_default(_) ->
    ok = start_instance(#{}),
    ok = send_identify_events([<<"user-1">>]),
    {Body, Headers, _PayloadId} = next_dispatch(),
    [{"Content-Encoding", "gzip"}] = Headers,
    <<16#1f, 16#8b, _/binary>> = Body,
    [<<"user-1">>] = context_keys(zlib:gunzip(Body)).

events_are_not_compressed_when_compression_is_off(_) ->
    ok = start_instance(#{compress_events => false}),
    ok = send_identify_events([<<"user-1">>]),
    {Body, Headers, _PayloadId} = next_dispatch(),
    [] = Headers,
    [<<"user-1">>] = context_keys(Body).

%% A batch that gets a temporary failure is sent once more. The retry has the
%% same body, headers and payload ID as the first attempt. The worker keeps the
%% compressed body for the retry, so it compresses the batch only once.
a_retry_sends_the_compressed_body_without_compressing_it_again(_) ->
    ok = ldclient_event_dispatch_capture:fail_first_attempts(?TAG),
    ok = start_instance(#{}),
    {First, Retry, GzipCalls} = first_attempt_and_retry(),
    First = Retry,
    {Body, [{"Content-Encoding", "gzip"}], _PayloadId} = First,
    [<<"user-1">>] = context_keys(zlib:gunzip(Body)),
    1 = GzipCalls.

a_retry_sends_the_same_plain_body(_) ->
    ok = ldclient_event_dispatch_capture:fail_first_attempts(?TAG),
    ok = start_instance(#{compress_events => false}),
    {First, Retry, GzipCalls} = first_attempt_and_retry(),
    First = Retry,
    {Body, [], _PayloadId} = First,
    [<<"user-1">>] = context_keys(Body),
    0 = GzipCalls.

%% When a worker exits during a send, the event server gives the batch to
%% another worker. That worker encodes and compresses the batch again. The
%% request has the same body bytes, headers and payload ID as the first one.
a_redispatch_after_a_worker_exit_sends_the_same_bytes(_) ->
    ok = ldclient_event_dispatch_capture:crash_once(?TAG),
    ok = start_instance(#{}),
    ok = send_identify_events([<<"user-1">>]),
    First = next_dispatch(),
    Redispatch = next_dispatch(),
    First = Redispatch,
    {Body, [{"Content-Encoding", "gzip"}], _PayloadId} = First,
    [<<"user-1">>] = context_keys(zlib:gunzip(Body)).

%% The size measurement of the flush telemetry is the size of the JSON before
%% compression, not the size of the body that the dispatcher sends.
flush_size_is_the_json_size_before_compression(_) ->
    HandlerId = {?MODULE, flush_size},
    Self = self(),
    ok = telemetry:attach(
        HandlerId,
        [ldclient, events, flush],
        fun(_Event, Measurements, #{tag := Tag}, _Config) -> Self ! {flush, Tag, Measurements} end,
        undefined
    ),
    try
        ok = start_instance(#{}),
        Keys = [<<"user-", (integer_to_binary(N))/binary>> || N <- lists:seq(1, 20)],
        ok = send_identify_events(Keys),
        {Body, [{"Content-Encoding", "gzip"}], _PayloadId} = next_dispatch(),
        Json = zlib:gunzip(Body),
        receive
            {flush, ?TAG, #{size := Size}} ->
                Size = byte_size(Json),
                true = byte_size(Body) < Size
        after 5000 ->
            ct:fail("Expected a [ldclient, events, flush] telemetry event")
        end
    after
        telemetry:detach(HandlerId)
    end.

%% A dispatcher that has `send/4' and no `send/5' cannot send the batches
%% that the pipeline encodes. The instance does not start with it. The error
%% names the module and the missing function. The SDK does not call the
%% dispatcher, and the settings of the instance are removed.
a_dispatcher_without_send_5_fails_the_start(_) ->
    {error, start_failed, Reason} = start_instance(#{events_dispatcher => ldclient_event_dispatch_send4}),
    true = contains(Reason, {invalid_events_dispatcher, ldclient_event_dispatch_send4, {missing_callback, {send, 5}}}),
    false = lists:member(?TAG, ldclient_config:get_registered_tags()),
    true = lists:keymember(ldclient, 1, application:which_applications()),
    receive
        {send4_dispatcher_called, Function, ?TAG} -> ct:fail({dispatcher_called, Function})
    after 0 ->
        ok
    end.

%%====================================================================
%% Helpers
%%====================================================================

%% An instance with one reporter worker, which sends its events only on a
%% flush.
start_instance(Options) ->
    ldclient:start_instance("", ?TAG, maps:merge(#{
        stream => false,
        events_dispatcher => ldclient_event_dispatch_capture,
        polling_update_requestor => ldclient_update_requestor_test,
        events_flush_interval => 60000,
        events_flush_workers => 1
    }, Options)).

send_identify_events(Keys) ->
    lists:foreach(fun(Key) ->
        ok = ldclient_event_server:add_event(?TAG, ldclient_event:new_identify(ldclient_context:new(Key)), #{})
    end, Keys),
    ldclient_event_server:flush(?TAG).

next_dispatch() ->
    receive
        {dispatched, ?TAG, Body, Headers, PayloadId} -> {Body, Headers, PayloadId}
    after 5000 ->
        ct:fail("The dispatcher did not get a payload")
    end.

%% Whether `Term' holds `Part' at any depth. A start failure reason is nested
%% in the reasons of the supervisors that started the instance.
contains(Part, Part) ->
    true;
contains(Term, Part) when is_tuple(Term) ->
    contains(tuple_to_list(Term), Part);
contains([Head | Tail], Part) ->
    contains(Head, Part) orelse contains(Tail, Part);
contains(_, _) ->
    false.

context_keys(Json) ->
    [Key || #{<<"kind">> := <<"identify">>, <<"context">> := #{<<"key">> := Key}} <- jsx:decode(Json, [return_maps])].

%% Send one identify event, and get the first attempt, the retry, and the
%% number of times that the worker called `zlib:gzip/1' for them.
first_attempt_and_retry() ->
    [Worker] = [Pid || {_, Pid, _, _} <- supervisor:which_children(ldclient_event_worker_sup:get_sup_name(?TAG)),
                       is_pid(Pid)],
    1 = erlang:trace_pattern({zlib, gzip, 1}, true, [global]),
    1 = erlang:trace(Worker, true, [call]),
    try
        ok = send_identify_events([<<"user-1">>]),
        First = next_dispatch(),
        Retry = next_dispatch(),
        {First, Retry, gzip_calls(Worker)}
    after
        _ = erlang:trace(Worker, false, [call]),
        _ = erlang:trace_pattern({zlib, gzip, 1}, false, [global])
    end.

%% The trace messages of the worker arrive apart from its other messages.
%% `erlang:trace_delivered/1' makes sure that all of them are in the mailbox.
gzip_calls(Worker) ->
    Ref = erlang:trace_delivered(Worker),
    receive
        {trace_delivered, Worker, Ref} -> ok
    after 5000 ->
        ct:fail("The trace messages of the worker were not delivered")
    end,
    count_gzip_calls(Worker, 0).

count_gzip_calls(Worker, Count) ->
    receive
        {trace, Worker, call, {zlib, gzip, [_]}} -> count_gzip_calls(Worker, Count + 1)
    after 0 ->
        Count
    end.
