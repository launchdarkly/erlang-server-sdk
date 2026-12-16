-module(ldclient_event_server_SUITE).

-include_lib("common_test/include/ct.hrl").

%% ct functions
-export([all/0]).
-export([init_per_suite/1]).
-export([end_per_suite/1]).
-export([init_per_testcase/2]).
-export([end_per_testcase/2]).

%% Tests
-export([
    add_event_is_cast/1,
    identify_and_custom_at_capacity_are_dropped_by_the_server/1,
    pool_uses_multiple_workers/1,
    flush_while_every_worker_is_busy_is_deferred/1,
    retries_transient_failures_once/1,
    emits_published_telemetry/1,
    offline_instance_does_not_send/1,
    preserves_summary_when_shedding/1,
    permanent_failures_are_not_retried/1,
    flush_not_extended_by_new_events/1,
    flush_does_not_overshoot_window/1,
    flush_returns_without_waiting_for_delivery/1,
    default_pool_size/1,
    feature_requests_shed_when_inbox_full/1,
    flush_sends_one_payload_by_default/1,
    worker_exit_mid_batch_redispatches/1,
    invalid_options_fall_back_to_defaults/1,
    capacity_drops_reported_once_per_flush/1,
    unencodable_events_do_not_lose_the_batch/1,
    emits_flush_telemetry_on_success/1,
    emits_flush_telemetry_once_after_retry/1,
    function_clause_terms_do_not_lose_the_batch/1,
    unencodable_default_keeps_the_summary/1,
    gate_is_closed_while_the_pool_starts/1,
    gate_closes_on_crash_and_counters_are_erased_on_stop/1,
    drops_counted_during_a_restart_are_reported_by_the_next_incarnation/1,
    failed_flush_telemetry_carries_the_status_code/1,
    start_instance_fails_cleanly_when_no_worker_can_start/1,
    drops_are_reported_when_the_pool_fails_to_start/1,
    a_flush_during_an_open_window_feeds_it_instead_of_reopening/1,
    failed_flush_telemetry_keeps_the_last_response_status_code/1,
    non_integer_status_codes_are_not_reported/1,
    start_instance_during_a_restart_keeps_the_instance/1,
    pool_never_exceeds_its_size/1,
    capacity_drops_are_reported_when_the_server_restarts/1,
    published_counts_only_sent_events/1,
    unencodable_drop_reported_once_across_retry/1,
    a_worker_lost_before_its_retry_has_its_batch_resent/1,
    a_batch_resent_during_the_retry_delay_is_not_retried_again/1,
    a_worker_lost_during_its_retry_has_its_batch_dropped/1,
    unformattable_events_do_not_lose_the_batch/1,
    worker_crash_reports_do_not_contain_the_sdk_key/1,
    worker_status_does_not_contain_the_sdk_key/1,
    an_idle_worker_hibernates_and_sends_the_next_batch/1,
    flush_with_a_timeout_returns_after_delivery/1,
    flush_with_a_timeout_returns_timeout_and_delivery_continues/1,
    flush_with_a_timeout_waits_for_the_retry/1,
    flush_with_a_timeout_waits_for_a_resent_batch_and_ends_when_it_is_dropped/1,
    flush_with_a_timeout_waits_while_a_lost_batch_waits_for_a_worker/1,
    flush_with_a_timeout_returns_ok_when_the_event_server_is_gone/1,
    flush_with_a_timeout_returns_ok_when_there_is_nothing_to_deliver/1,
    flush_with_a_timeout_waits_for_an_earlier_window/1,
    flush_with_a_timeout_waits_for_a_deferred_window/1,
    flush_with_a_timeout_during_an_open_window_waits_for_that_window/1,
    flush_with_a_timeout_waits_for_the_summary_of_later_evaluations/1,
    flush_with_a_timeout_waits_for_an_earlier_window_on_another_worker/1,
    flush_with_a_timeout_does_not_wait_for_a_later_window/1,
    flush_with_a_timeout_waits_for_an_open_window_without_a_worker/1,
    callers_that_stopped_waiting_are_forgotten/1,
    callers_that_stopped_waiting_before_the_request_arrived_are_not_kept/1,
    flush_rejects_a_timeout_outside_its_range/1,
    async_flush_does_not_wait_for_the_event_server/1,
    flush_with_a_timeout_from_the_event_server_exits/1
]).

%% logger handler used to capture crash reports
-export([log/2]).

%%====================================================================
%% ct functions
%%====================================================================

all() ->
    [
        add_event_is_cast,
        identify_and_custom_at_capacity_are_dropped_by_the_server,
        pool_uses_multiple_workers,
        flush_while_every_worker_is_busy_is_deferred,
        retries_transient_failures_once,
        emits_published_telemetry,
        offline_instance_does_not_send,
        preserves_summary_when_shedding,
        permanent_failures_are_not_retried,
        flush_not_extended_by_new_events,
        flush_does_not_overshoot_window,
        flush_returns_without_waiting_for_delivery,
        default_pool_size,
        feature_requests_shed_when_inbox_full,
        flush_sends_one_payload_by_default,
        worker_exit_mid_batch_redispatches,
        invalid_options_fall_back_to_defaults,
        capacity_drops_reported_once_per_flush,
        unencodable_events_do_not_lose_the_batch,
        emits_flush_telemetry_on_success,
        emits_flush_telemetry_once_after_retry,
        function_clause_terms_do_not_lose_the_batch,
        unencodable_default_keeps_the_summary,
        gate_is_closed_while_the_pool_starts,
        gate_closes_on_crash_and_counters_are_erased_on_stop,
        drops_counted_during_a_restart_are_reported_by_the_next_incarnation,
        failed_flush_telemetry_carries_the_status_code,
        start_instance_fails_cleanly_when_no_worker_can_start,
        drops_are_reported_when_the_pool_fails_to_start,
        a_flush_during_an_open_window_feeds_it_instead_of_reopening,
        failed_flush_telemetry_keeps_the_last_response_status_code,
        non_integer_status_codes_are_not_reported,
        start_instance_during_a_restart_keeps_the_instance,
        pool_never_exceeds_its_size,
        capacity_drops_are_reported_when_the_server_restarts,
        published_counts_only_sent_events,
        unencodable_drop_reported_once_across_retry,
        a_worker_lost_before_its_retry_has_its_batch_resent,
        a_batch_resent_during_the_retry_delay_is_not_retried_again,
        a_worker_lost_during_its_retry_has_its_batch_dropped,
        unformattable_events_do_not_lose_the_batch,
        worker_crash_reports_do_not_contain_the_sdk_key,
        worker_status_does_not_contain_the_sdk_key,
        an_idle_worker_hibernates_and_sends_the_next_batch,
        flush_with_a_timeout_returns_after_delivery,
        flush_with_a_timeout_returns_timeout_and_delivery_continues,
        flush_with_a_timeout_waits_for_the_retry,
        flush_with_a_timeout_waits_for_a_resent_batch_and_ends_when_it_is_dropped,
        flush_with_a_timeout_waits_while_a_lost_batch_waits_for_a_worker,
        flush_with_a_timeout_returns_ok_when_the_event_server_is_gone,
        flush_with_a_timeout_returns_ok_when_there_is_nothing_to_deliver,
        flush_with_a_timeout_waits_for_an_earlier_window,
        flush_with_a_timeout_waits_for_a_deferred_window,
        flush_with_a_timeout_during_an_open_window_waits_for_that_window,
        flush_with_a_timeout_waits_for_the_summary_of_later_evaluations,
        flush_with_a_timeout_waits_for_an_earlier_window_on_another_worker,
        flush_with_a_timeout_does_not_wait_for_a_later_window,
        flush_with_a_timeout_waits_for_an_open_window_without_a_worker,
        callers_that_stopped_waiting_are_forgotten,
        callers_that_stopped_waiting_before_the_request_arrived_are_not_kept,
        flush_rejects_a_timeout_outside_its_range,
        async_flush_does_not_wait_for_the_event_server,
        flush_with_a_timeout_from_the_event_server_exits
    ].

init_per_suite(Config) ->
    {ok, _} = application:ensure_all_started(ldclient),
    ok = ldclient_events_dispatcher_mock:install(#{
        shedder => ldclient_event_dispatch_test,
        pooler => ldclient_event_dispatch_test,
        busy_pool => ldclient_event_dispatch_slow,
        failing => ldclient_event_dispatch_test,
        publisher => ldclient_event_dispatch_test,
        offline_events => ldclient_event_dispatch_test,
        summary_shedder => ldclient_event_dispatch_test,
        permanent_failing => ldclient_event_dispatch_permanent,
        flush_failing => ldclient_event_dispatch_test,
        slow_flush => ldclient_event_dispatch_slow,
        slow_flush_batch => ldclient_event_dispatch_slow,
        inbox_bound => ldclient_event_dispatch_test,
        single_payload => ldclient_event_dispatch_test,
        crash_once => ldclient_event_dispatch_crash_once,
        bad_options => ldclient_event_dispatch_test,
        defaults => ldclient_event_dispatch_test
    }),
    Options = #{
        stream => false,
        polling_update_requestor => ldclient_update_requestor_test,
        events_capacity => 1,
        events_inbox_capacity => 1000,
        events_flush_interval => 60000
    },
    ldclient:start_instance("", shedder, Options),
    PoolOptions = #{
        stream => false,
        polling_update_requestor => ldclient_update_requestor_test,
        events_capacity => 100,
        events_flush_interval => 60000,
        events_flush_workers => 3,
        events_batch_size => 1
    },
    ldclient:start_instance("", pooler, PoolOptions),
    BusyPoolOptions = #{
        stream => false,
        polling_update_requestor => ldclient_update_requestor_test,
        events_capacity => 100,
        events_flush_interval => 60000,
        events_flush_workers => 1,
        events_batch_size => 1
    },
    ldclient:start_instance("", busy_pool, BusyPoolOptions),
    FailingOptions = #{
        stream => false,
        polling_update_requestor => ldclient_update_requestor_test,
        events_capacity => 100,
        events_flush_interval => 60000,
        events_flush_workers => 1
    },
    ldclient:start_instance("sdk-key-events-fail", failing, FailingOptions),
    PublisherOptions = #{
        stream => false,
        polling_update_requestor => ldclient_update_requestor_test,
        events_capacity => 100,
        events_flush_interval => 60000
    },
    ldclient:start_instance("", publisher, PublisherOptions),
    OfflineOptions = #{
        stream => false,
        offline => true,
        polling_update_requestor => ldclient_update_requestor_test,
        events_capacity => 100,
        events_flush_interval => 60000
    },
    ldclient:start_instance("", offline_events, OfflineOptions),
    SummaryOptions = #{
        stream => false,
        polling_update_requestor => ldclient_update_requestor_test,
        events_capacity => 1,
        events_inbox_capacity => 1000,
        events_flush_interval => 60000
    },
    ldclient:start_instance("", summary_shedder, SummaryOptions),
    PermanentOptions = #{
        stream => false,
        polling_update_requestor => ldclient_update_requestor_test,
        events_capacity => 100,
        events_flush_interval => 60000
    },
    ldclient:start_instance("", permanent_failing, PermanentOptions),
    FlushFailingOptions = #{
        stream => false,
        polling_update_requestor => ldclient_update_requestor_test,
        events_capacity => 100,
        events_flush_interval => 60000,
        events_flush_workers => 1
    },
    ldclient:start_instance("sdk-key-events-fail", flush_failing, FlushFailingOptions),
    SlowFlushOptions = #{
        stream => false,
        polling_update_requestor => ldclient_update_requestor_test,
        events_capacity => 100,
        events_flush_interval => 60000,
        events_batch_size => 1,
        events_flush_workers => 1
    },
    ldclient:start_instance("", slow_flush, SlowFlushOptions),
    SlowBatchOptions = #{
        stream => false,
        polling_update_requestor => ldclient_update_requestor_test,
        events_capacity => 100,
        events_flush_interval => 60000,
        events_batch_size => 2,
        events_flush_workers => 1
    },
    ldclient:start_instance("", slow_flush_batch, SlowBatchOptions),
    InboxOptions = #{
        stream => false,
        polling_update_requestor => ldclient_update_requestor_test,
        events_capacity => 100,
        events_inbox_capacity => 5,
        events_flush_interval => 60000,
        %% keep the housekeeping tick (which also resyncs the queue counter) out
        %% of the test's suspend window
        events_housekeeping_interval_ms => 60000
    },
    ldclient:start_instance("", inbox_bound, InboxOptions),
    SinglePayloadOptions = #{
        stream => false,
        polling_update_requestor => ldclient_update_requestor_test,
        events_capacity => 500,
        events_flush_interval => 60000
    },
    ldclient:start_instance("", single_payload, SinglePayloadOptions),
    CrashOnceOptions = #{
        stream => false,
        polling_update_requestor => ldclient_update_requestor_test,
        events_capacity => 100,
        events_flush_interval => 60000,
        events_housekeeping_interval_ms => 50,
        events_flush_workers => 1
    },
    ldclient:start_instance("", crash_once, CrashOnceOptions),
    BadOptions = #{
        stream => false,
        polling_update_requestor => ldclient_update_requestor_test,
        events_capacity => 0,
        events_flush_interval => 1 bsl 52,
        events_flush_workers => 100000,
        events_batch_size => 0,
        events_inbox_capacity => foo,
        events_housekeeping_interval_ms => 0,
        events_request_timeout => 1 bsl 50,
        context_keys_capacity => -3
    },
    ldclient:start_instance("", bad_options, BadOptions),
    DefaultsOptions = #{
        stream => false,
        polling_update_requestor => ldclient_update_requestor_test,
        events_capacity => 100,
        events_flush_interval => 60000
    },
    ldclient:start_instance("", defaults, DefaultsOptions),
    Config.

end_per_suite(_) ->
    ok = application:stop(ldclient),
    ok = ldclient_events_dispatcher_mock:uninstall().

init_per_testcase(_, Config) ->
    Config.

end_per_testcase(_, Config) ->
    _ = catch unregister(ldclient_test_events),
    Config.

%%====================================================================
%% Tests
%%====================================================================

%% add_event/3 must not block the caller: it is a cast, so it returns ok even
%% when there is no event server process for the given tag.
add_event_is_cast(_) ->
    Event = identify_event(<<"no-server">>),
    ok = ldclient_event_server:add_event(no_such_tag, Event, #{}).

%% Below the inbox bound no kind of event is shed at the caller: identify and
%% custom events that arrive at a full buffer reach the event server and are
%% dropped there, as capacity drops, like the full-fidelity events of an
%% evaluation.
identify_and_custom_at_capacity_are_dropped_by_the_server(_) ->
    Tag = shedder,
    HandlerId = {?MODULE, identify_and_custom_at_capacity_are_dropped_by_the_server, self()},
    Self = self(),
    ok = telemetry:attach_many(
        HandlerId,
        [[ldclient, events, dropped], [ldclient, events, shed]],
        fun([ldclient, events, Name], Measurements, Metadata, _Config) ->
            Self ! {Name, Measurements, Metadata}
        end,
        undefined
    ),
    register_event_forwarding_process(),
    try
        ok = ldclient_event_server:add_event(Tag, identify_event(<<"first">>), #{}),
        wait_for_event_count(Tag, 1),
        ok = ldclient_event_server:add_event(Tag, identify_event(<<"second">>), #{}),
        %% The context was noticed by the first identify, so no index event.
        Custom = ldclient_event:new_custom(<<"metric">>, ldclient_context:new(<<"first">>), undefined),
        ok = ldclient_event_server:add_event(Tag, Custom, #{}),
        ok = ldclient_event_server:flush(Tag),
        receive
            {dropped, #{count := 2}, #{tag := Tag, reason := capacity}} -> ok
        after 1000 ->
            ct:fail("Expected the identify and custom events to be dropped at capacity")
        end,
        receive
            {shed, _, #{tag := Tag}} -> ct:fail("Nothing should have been shed at the caller")
        after 100 ->
            ok
        end,
        {ActualEvents, _PayloadId} = receive_events(),
        %% Only the first event made it into the buffer.
        1 = length(ActualEvents),
        #{<<"context">> := #{<<"key">> := <<"first">>}} = hd(ActualEvents)
    after
        telemetry:detach(HandlerId)
    end.

%% The pool dispatches batches across multiple workers concurrently. With a
%% batch size of 1 and three workers, a flush of three events fans out into
%% three independent payloads (delivery order is not guaranteed).
pool_uses_multiple_workers(_) ->
    Tag = pooler,
    SupName = ldclient_event_worker_sup:get_sup_name(Tag),
    3 = length(supervisor:which_children(SupName)),
    register_collector(),
    Keys = [<<"a">>, <<"b">>, <<"c">>],
    [ok = ldclient_event_server:add_event(Tag, identify_event(K), #{}) || K <- Keys],
    wait_for_event_count(Tag, 3),
    ok = ldclient_event_server:flush(Tag),
    Payloads = collect_payloads(3),
    GotKeys = lists:sort([K || Payload <- Payloads, #{<<"context">> := #{<<"key">> := K}} <- Payload]),
    Keys = GotKeys.

%% The pool has a fixed size. A flush that finds every worker busy is deferred
%% (reported as flush_skipped) and runs as soon as a worker is free, so the
%% events stay buffered meanwhile and no worker is ever added. A flush with
%% nothing to send is a no-op and is not reported.
flush_while_every_worker_is_busy_is_deferred(_) ->
    Tag = busy_pool,
    SupName = ldclient_event_worker_sup:get_sup_name(Tag),
    ServerName = list_to_atom("ldclient_event_server_" ++ atom_to_list(Tag)),
    HandlerId = {?MODULE, flush_while_every_worker_is_busy_is_deferred, self()},
    Self = self(),
    ok = telemetry:attach(
        HandlerId,
        [ldclient, events, flush_skipped],
        fun(_Event, Measurements, Metadata, _Config) ->
            Self ! {flush_skipped, Measurements, Metadata}
        end,
        undefined
    ),
    register_collector(),
    try
        1 = length(supervisor:which_children(SupName)),
        ok = ldclient_event_server:add_event(Tag, identify_event(<<"busy1">>), #{}),
        wait_for_event_count(Tag, 1),
        %% The only worker takes this window (200 ms dispatcher).
        ok = ldclient_event_server:flush(Tag),
        %% Nothing to send: a no-op, not a skip.
        ok = ldclient_event_server:flush(Tag),
        receive
            {flush_skipped, _, _} -> ct:fail("A flush with nothing to send must not be reported as skipped")
        after 100 ->
            ok
        end,
        ok = ldclient_event_server:add_event(Tag, identify_event(<<"busy2">>), #{}),
        wait_for_event_count(Tag, 1),
        %% Every worker is busy: this flush is deferred and busy2 stays buffered.
        ok = ldclient_event_server:flush(Tag),
        receive
            {flush_skipped, #{count := 1}, #{tag := Tag}} -> ok
        after 1000 ->
            ct:fail("Expected the flush to be deferred while the only worker was busy")
        end,
        #{event_count := 1, deferred_flush := true} = sys:get_state(ServerName),
        1 = length(supervisor:which_children(SupName)),
        _ = collect_payload_with_key(<<"busy1">>, 3000),
        %% The worker is free again: the deferred flush runs by itself.
        _ = collect_payload_with_key(<<"busy2">>, 3000),
        #{deferred_flush := false} = sys:get_state(ServerName),
        1 = length(supervisor:which_children(SupName))
    after
        telemetry:detach(HandlerId)
    end.

%% Transient dispatch failures are retried exactly once and reported through
%% telemetry.
retries_transient_failures_once(_) ->
    Tag = failing,
    HandlerId = {?MODULE, retries_transient_failures_once, self()},
    Self = self(),
    ok = telemetry:attach(
        HandlerId,
        [ldclient, events, send_error],
        fun(_Event, _Measurements, Metadata, _Config) ->
            Self ! {send_error, maps:get(type, Metadata)}
        end,
        undefined
    ),
    register_collector(),
    try
        ok = ldclient_event_server:add_event(Tag, identify_event(<<"retry">>), #{}),
        wait_for_event_count(Tag, 1),
        ok = ldclient_event_server:flush(Tag),
        receive
            {send_error, temporary} -> ok
        after 1000 ->
            ct:fail("Expected a temporary send_error telemetry event")
        end,
        %% The first attempt and the retry are both dispatched; delivery order
        %% and timing are not asserted, only that a retry happens.
        2 = length(collect_payloads(2))
    after
        telemetry:detach(HandlerId),
        %% This instance fails its sends forever and would keep retrying into
        %% later tests, so stop it once the assertion is done.
        _ = ldclient:stop_instance(failing)
    end.

%% Successful dispatches are reported with the number of events delivered, so a
%% "published events" counter metric can be derived from telemetry alone.
emits_published_telemetry(_) ->
    Tag = publisher,
    HandlerId = {?MODULE, emits_published_telemetry, self()},
    Self = self(),
    ok = telemetry:attach(
        HandlerId,
        [ldclient, events, published],
        fun(_Event, Measurements, Metadata, _Config) ->
            Self ! {published, Measurements, Metadata}
        end,
        undefined
    ),
    register_collector(),
    try
        Keys = [<<"pub1">>, <<"pub2">>],
        [ok = ldclient_event_server:add_event(Tag, identify_event(K), #{}) || K <- Keys],
        wait_for_event_count(Tag, 2),
        ok = ldclient_event_server:flush(Tag),
        _ = collect_payloads(1),
        receive
            {published, #{count := 2}, #{tag := Tag}} -> ok
        after 1000 ->
            ct:fail("Expected a published telemetry event with count 2")
        end
    after
        telemetry:detach(HandlerId)
    end.

%% Each delivered batch emits one flush event with count, size and duration, so
%% a recorder can derive flush count, batch size, flush duration and sent
%% metrics from telemetry alone.
emits_flush_telemetry_on_success(_) ->
    Tag = publisher,
    HandlerId = {?MODULE, emits_flush_telemetry_on_success, self()},
    Self = self(),
    ok = telemetry:attach(
        HandlerId,
        [ldclient, events, flush],
        fun(_Event, Measurements, Metadata, _Config) ->
            Self ! {flush_event, Measurements, Metadata}
        end,
        undefined
    ),
    register_collector(),
    try
        Keys = [<<"fl1">>, <<"fl2">>],
        [ok = ldclient_event_server:add_event(Tag, identify_event(K), #{}) || K <- Keys],
        wait_for_event_count(Tag, 2),
        ok = ldclient_event_server:flush(Tag),
        _ = collect_payloads(1),
        receive
            {flush_event, Measurements, #{tag := Tag, outcome := succeeded}} ->
                2 = maps:get(count, Measurements),
                true = (maps:get(size, Measurements) > 0),
                true = (maps:get(duration, Measurements) >= 0)
        after 1000 ->
            ct:fail("Expected a succeeded [ldclient, events, flush] telemetry event")
        end
    after
        telemetry:detach(HandlerId)
    end.

%% A batch that fails after its retry emits exactly one flush event, whose
%% duration covers both attempts.
emits_flush_telemetry_once_after_retry(_) ->
    Tag = flush_failing,
    HandlerId = {?MODULE, emits_flush_telemetry_once_after_retry, self()},
    Self = self(),
    ok = telemetry:attach(
        HandlerId,
        [ldclient, events, flush],
        fun(_Event, Measurements, Metadata, _Config) ->
            Self ! {flush_event, Measurements, Metadata}
        end,
        undefined
    ),
    register_collector(),
    try
        ok = ldclient_event_server:add_event(Tag, identify_event(<<"flfail">>), #{}),
        wait_for_event_count(Tag, 1),
        ok = ldclient_event_server:flush(Tag),
        %% Two dispatch attempts, but only one flush event for the batch.
        _ = collect_payloads(2),
        receive
            {flush_event, Measurements, #{tag := Tag, outcome := failed}} ->
                1 = maps:get(count, Measurements),
                true = (maps:get(duration, Measurements) >= 0)
        after 2000 ->
            ct:fail("Expected a failed [ldclient, events, flush] telemetry event")
        end,
        receive
            {flush_event, _M, #{tag := Tag}} ->
                ct:fail("flush event emitted more than once for a batch")
        after 500 ->
            ok
        end
    after
        telemetry:detach(HandlerId)
    end.

%% Offline instances must not buffer or send events, although ingestion is a
%% cast handled asynchronously.
offline_instance_does_not_send(_) ->
    Tag = offline_events,
    register_collector(),
    ok = ldclient_event_server:add_event(Tag, identify_event(<<"offline">>), #{}),
    ok = ldclient_event_server:flush(Tag),
    receive
        {EventsBin, _PayloadId} when is_binary(EventsBin) ->
            ct:fail("Offline instance sent events")
    after 500 ->
        ok
    end.

%% Shedding must not lose summary analytics: full-fidelity feature events can be
%% dropped at capacity, but every evaluation still counts toward the summary.
preserves_summary_when_shedding(_) ->
    Tag = summary_shedder,
    register_collector(),
    {_Key, _Json, FlagMap} = ldclient_test_utils:get_simple_flag(),
    Flag = ldclient_flag:new(FlagMap),
    Events = [
        ldclient_event:new_flag_eval(
            5,
            <<"variation-value-5">>,
            <<"default-value">>,
            ldclient_context:new(Key),
            target_match,
            Flag
        )
     || Key <- [<<"s1">>, <<"s2">>, <<"s3">>]
    ],
    [ok = ldclient_event_server:add_event(Tag, E, #{include_reasons => true}) || E <- Events],
    ok = ldclient_event_server:flush(Tag),
    Payloads = collect_payloads(1),
    [Summary|_] = [E || E <- hd(Payloads), maps:get(<<"kind">>, E) =:= <<"summary">>],
    #{<<"features">> := #{<<"abc">> := #{<<"counters">> := [Counter]}}} = Summary,
    3 = maps:get(<<"count">>, Counter).

%% Permanent failures (for example 401/403) are dropped, not retried, so retry
%% timers cannot accumulate without bound.
permanent_failures_are_not_retried(_) ->
    Tag = permanent_failing,
    HandlerId = {?MODULE, permanent_failures_are_not_retried, self()},
    Self = self(),
    ok = telemetry:attach(
        HandlerId,
        [ldclient, events, send_error],
        fun(_Event, _Measurements, Metadata, _Config) ->
            Self ! {send_error, maps:get(type, Metadata)}
        end,
        undefined
    ),
    register_collector(),
    try
        ok = ldclient_event_server:add_event(Tag, identify_event(<<"perm">>), #{}),
        wait_for_event_count(Tag, 1),
        ok = ldclient_event_server:flush(Tag),
        receive
            {send_error, permanent} -> ok
        after 1000 ->
            ct:fail("Expected a permanent send_error telemetry event")
        end,
        _ = collect_payload_with_key(<<"perm">>, 2000),
        %% No retry of this event should be attempted.
        ok = wait_for_no_event(<<"perm">>, 1500)
    after
        telemetry:detach(HandlerId)
    end.

%% A flush only covers the events buffered when it started. Events that arrive
%% while it is dispatching must not extend it, or a flush under sustained
%% evaluations could block indefinitely.
flush_not_extended_by_new_events(_) ->
    Tag = slow_flush,
    register_collector(),
    [ok = ldclient_event_server:add_event(Tag, identify_event(K), #{}) || K <- [<<"f1">>, <<"f2">>, <<"f3">>]],
    Self = self(),
    _Flusher = spawn(fun() ->
        ok = ldclient_event_server:flush(Tag),
        Self ! flush_done
    end),
    wait_until_flushing(Tag),
    %% These arrive after the flush started and belong to the next window.
    [ok = ldclient_event_server:add_event(Tag, identify_event(K), #{}) || K <- [<<"f4">>, <<"f5">>, <<"f6">>]],
    receive
        flush_done -> ok
    after 5000 ->
        ct:fail("Flush was extended by events that arrived after it started")
    end,
    Payloads = collect_payloads(3),
    GotKeys = lists:sort([K || P <- Payloads, #{<<"context">> := #{<<"key">> := K}} <- P]),
    [<<"f1">>, <<"f2">>, <<"f3">>] = GotKeys,
    ok = wait_for_no_event(<<"f4">>, 500).

%% A flush must not pull more than the events captured at the start of the
%% window, even when a batch would otherwise span into events that arrived
%% after the window began.
flush_does_not_overshoot_window(_) ->
    Tag = slow_flush_batch,
    register_collector(),
    [ok = ldclient_event_server:add_event(Tag, identify_event(K), #{}) || K <- [<<"g1">>, <<"g2">>, <<"g3">>]],
    Self = self(),
    _Flusher = spawn(fun() ->
        ok = ldclient_event_server:flush(Tag),
        Self ! flush_done
    end),
    wait_until_flushing(Tag),
    %% These arrive after the window started; the second batch would otherwise
    %% be filled from here.
    [ok = ldclient_event_server:add_event(Tag, identify_event(K), #{}) || K <- [<<"g4">>, <<"g5">>]],
    receive
        flush_done -> ok
    after 5000 ->
        ct:fail("Flush did not complete")
    end,
    Payloads = collect_payloads(2),
    GotKeys = lists:sort([K || P <- Payloads, #{<<"context">> := #{<<"key">> := K}} <- P]),
    [<<"g1">>, <<"g2">>, <<"g3">>] = GotKeys,
    ok = wait_for_no_event(<<"g4">>, 500).

%% The default reporter pool matches the other server SDKs: 5 workers, fixed.
default_pool_size(_) ->
    SupName = ldclient_event_worker_sup:get_sup_name(defaults),
    5 = length(supervisor:which_children(SupName)),
    5 = ldclient_config:get_value(defaults, events_flush_workers).

%% flush/1 opens the window and returns; it must not wait for the HTTP requests
%% of the window to complete, so a slow endpoint cannot block the caller.
flush_returns_without_waiting_for_delivery(_) ->
    Tag = slow_flush,
    register_collector(),
    [ok = ldclient_event_server:add_event(Tag, identify_event(K), #{}) || K <- [<<"w1">>, <<"w2">>, <<"w3">>]],
    wait_for_event_count(Tag, 3),
    T0 = erlang:monotonic_time(millisecond),
    ok = ldclient_event_server:flush(Tag),
    Elapsed = erlang:monotonic_time(millisecond) - T0,
    %% Three batches of one at 200 ms each would take ~600 ms if flush waited.
    true = Elapsed < 150,
    %% The instance is shared with the window tests, so other keys may be
    %% delivered too; only require that ours arrive.
    [_ = collect_payload_with_key(K, 3000) || K <- [<<"w1">>, <<"w2">>, <<"w3">>]],
    ok.

%% Feature requests are admitted while the event server keeps up, but once the
%% number of queued casts reaches the inbox bound they are shed too, so the
%% mailbox is bounded under ingress overload. The sheds are reported in one
%% shed event at the next flush, and not as dropped.
feature_requests_shed_when_inbox_full(_) ->
    Tag = inbox_bound,
    HandlerId = {?MODULE, feature_requests_shed_when_inbox_full, self()},
    Self = self(),
    ok = telemetry:attach_many(
        HandlerId,
        [[ldclient, events, dropped], [ldclient, events, shed]],
        fun([ldclient, events, Name], Measurements, Metadata, _Config) ->
            Self ! {Name, Measurements, Metadata}
        end,
        undefined
    ),
    register_collector(),
    ServerName = list_to_atom("ldclient_event_server_" ++ atom_to_list(Tag)),
    try
        {_Key, _Json, FlagMap} = ldclient_test_utils:get_simple_flag(),
        Flag = ldclient_flag:new(FlagMap),
        Eval = fun(Key) ->
            ldclient_event:new_flag_eval(5, <<"v">>, <<"d">>, ldclient_context:new(Key), target_match, Flag)
        end,
        %% Freeze the server so nothing is dequeued while we cast.
        ok = sys:suspend(ServerName),
        [ok = ldclient_event_server:add_event(Tag, Eval(<<"i", (integer_to_binary(N))/binary>>), #{}) || N <- lists:seq(1, 10)],
        {message_queue_len, Queued} = process_info(whereis(ServerName), message_queue_len),
        ok = sys:resume(ServerName),
        %% Five casts were admitted; a flush or housekeeping timer may also be queued.
        true = Queued >= 5,
        %% Let the server take the queued casts. A flush request is admitted
        %% like an event, so it is discarded while the queue is at its bound.
        _ = sys:get_state(ServerName),
        ok = ldclient_event_server:flush(Tag),
        receive
            {shed, #{count := 5}, #{tag := Tag}} -> ok
        after 1000 ->
            ct:fail("Expected the five shed feature requests in one shed event")
        end,
        %% Shed events are not counted as dropped (nothing reached capacity).
        receive
            {dropped, _, #{tag := Tag}} = Dropped -> ct:fail("Unexpected ~p", [Dropped])
        after 100 ->
            ok
        end,
        Payloads = collect_payloads(1),
        [Summary|_] = [E || E <- hd(Payloads), maps:get(<<"kind">>, E) =:= <<"summary">>],
        #{<<"features">> := #{<<"abc">> := #{<<"counters">> := [Counter]}}} = Summary,
        5 = maps:get(<<"count">>, Counter)
    after
        telemetry:detach(HandlerId)
    end.

%% With the default batch size a flush is one request.
flush_sends_one_payload_by_default(_) ->
    Tag = single_payload,
    register_collector(),
    Keys = [<<"sp", (integer_to_binary(N))/binary>> || N <- lists:seq(1, 250)],
    [ok = ldclient_event_server:add_event(Tag, identify_event(K), #{}) || K <- Keys],
    wait_for_event_count(Tag, 250),
    ok = ldclient_event_server:flush(Tag),
    [Payload] = collect_payloads(1),
    250 = length(Payload),
    receive
        {EventsBin, _} when is_binary(EventsBin) -> ct:fail("Flush was split into more than one request")
    after 500 ->
        ok
    end.

%% A batch whose worker crashes mid-send is handed to a replacement worker once
%% instead of being lost.
worker_exit_mid_batch_redispatches(_) ->
    Tag = crash_once,
    register_collector(),
    ok = ldclient_event_server:add_event(Tag, identify_event(<<"crash">>), #{}),
    wait_for_event_count(Tag, 1),
    ok = ldclient_event_server:flush(Tag),
    %% First attempt: the dispatcher forwards the payload and the worker dies.
    {_, PayloadId1} = collect_payload_and_id_with_key(<<"crash">>, 3000),
    %% Second attempt from a replacement worker reuses the same payload id, so
    %% the service can deduplicate if the first request did get through.
    {_, PayloadId2} = collect_payload_and_id_with_key(<<"crash">>, 3000),
    PayloadId1 = PayloadId2,
    SupName = ldclient_event_worker_sup:get_sup_name(Tag),
    wait_for_worker_count(SupName, 1, 100).

%% Invalid pipeline options are replaced by their defaults, not passed through.
invalid_options_fall_back_to_defaults(_) ->
    Tag = bad_options,
    10000 = ldclient_config:get_value(Tag, events_capacity),
    30000 = ldclient_config:get_value(Tag, events_flush_interval),
    5 = ldclient_config:get_value(Tag, events_flush_workers),
    10000 = ldclient_config:get_value(Tag, events_batch_size),
    10000 = ldclient_config:get_value(Tag, events_inbox_capacity),
    1000 = ldclient_config:get_value(Tag, events_housekeeping_interval_ms),
    30000 = ldclient_config:get_value(Tag, events_request_timeout),
    1000 = ldclient_config:get_value(Tag, context_keys_capacity),
    SupName = ldclient_event_worker_sup:get_sup_name(Tag),
    5 = length(supervisor:which_children(SupName)).

%% Events dropped at capacity are reported with a single telemetry event (and a
%% single log line) per flush window, not with one warning per event.
capacity_drops_reported_once_per_flush(_) ->
    Tag = summary_shedder,
    HandlerId = {?MODULE, capacity_drops_reported_once_per_flush, self()},
    Self = self(),
    ok = telemetry:attach(
        HandlerId,
        [ldclient, events, dropped],
        fun(_Event, Measurements, Metadata, _Config) ->
            Self ! {dropped, Measurements, Metadata}
        end,
        undefined
    ),
    register_collector(),
    try
        %% Feature requests are not shed at the caller (below the inbox bound),
        %% so with capacity 1 their index/feature payloads are dropped inside
        %% the server.
        {_Key, _Json, FlagMap} = ldclient_test_utils:get_simple_flag(),
        Flag = ldclient_flag:new(FlagMap),
        Events = [
            ldclient_event:new_flag_eval(5, <<"v">>, <<"d">>, ldclient_context:new(Key), target_match, Flag)
         || Key <- [<<"d1">>, <<"d2">>, <<"d3">>, <<"d4">>, <<"d5">>]
        ],
        [ok = ldclient_event_server:add_event(Tag, E, #{}) || E <- Events],
        wait_for_event_count(Tag, 1),
        ok = ldclient_event_server:flush(Tag),
        _ = collect_payloads(1),
        receive
            {dropped, #{count := Count}, #{tag := Tag}} when Count >= 1 -> ok
        after 1000 ->
            ct:fail("Expected a dropped telemetry event")
        end,
        receive
            {dropped, _, _} -> ct:fail("Drops were reported more than once for one window")
        after 200 ->
            ok
        end
    after
        telemetry:detach(HandlerId)
    end.

%% An event whose data cannot be encoded as JSON is dropped (and reported) on
%% its own; the rest of the batch and the summary are still delivered.
unencodable_events_do_not_lose_the_batch(_) ->
    Tag = publisher,
    HandlerId = {?MODULE, unencodable_events_do_not_lose_the_batch, self()},
    Self = self(),
    ok = telemetry:attach(
        HandlerId,
        [ldclient, events, dropped],
        fun(_Event, Measurements, Metadata, _Config) ->
            Self ! {dropped, Measurements, Metadata}
        end,
        undefined
    ),
    register_collector(),
    try
        Ctx = ldclient_context:new(<<"enc-bad">>),
        Bad = ldclient_event:new_custom(<<"bad-data">>, Ctx, #{<<"v">> => {not_json, 1}}),
        ok = ldclient_event_server:add_event(Tag, identify_event(<<"enc-ok">>), #{}),
        ok = ldclient_event_server:add_event(Tag, Bad, #{}),
        wait_for_event_count(Tag, 3),
        ok = ldclient_event_server:flush(Tag),
        Payload = collect_payload_with_key(<<"enc-ok">>, 3000),
        [] = [E || #{<<"kind">> := <<"custom">>} = E <- Payload],
        receive
            {dropped, #{count := 1}, #{tag := Tag, reason := unencodable}} -> ok
        after 1000 ->
            ct:fail("Expected a dropped telemetry event for the unencodable custom event")
        end
    after
        telemetry:detach(HandlerId)
    end.

%% jsx raises function_clause, not badarg, for a map whose key is a string, a
%% float or a tuple, and for an improper list. Those must be dropped per event
%% exactly like badarg terms.
function_clause_terms_do_not_lose_the_batch(_) ->
    Tag = publisher,
    HandlerId = {?MODULE, function_clause_terms_do_not_lose_the_batch, self()},
    Self = self(),
    ok = telemetry:attach(
        HandlerId,
        [ldclient, events, dropped],
        fun(_Event, Measurements, Metadata, _Config) ->
            Self ! {dropped, Measurements, Metadata}
        end,
        undefined
    ),
    register_collector(),
    try
        Ctx = ldclient_context:new(<<"fc-bad">>),
        Bad = ldclient_event:new_custom(<<"bad-data">>, Ctx, #{"plan" => <<"pro">>}),
        ok = ldclient_event_server:add_event(Tag, identify_event(<<"fc-ok">>), #{}),
        ok = ldclient_event_server:add_event(Tag, Bad, #{}),
        wait_for_event_count(Tag, 3),
        ok = ldclient_event_server:flush(Tag),
        Payload = collect_payload_with_key(<<"fc-ok">>, 3000),
        [] = [E || #{<<"kind">> := <<"custom">>} = E <- Payload],
        receive
            {dropped, #{count := 1}, #{tag := Tag, reason := unencodable}} -> ok
        after 1000 ->
            ct:fail("Expected a dropped telemetry event for the unencodable custom event")
        end
    after
        telemetry:detach(HandlerId)
    end.

%% The summary is one output event for every flag in the window. An
%% application-supplied default that is not JSON must not take all of those
%% counters with it: it is sent as null instead.
unencodable_default_keeps_the_summary(_) ->
    Tag = publisher,
    HandlerId = {?MODULE, unencodable_default_keeps_the_summary, self()},
    Self = self(),
    ok = telemetry:attach(
        HandlerId,
        [ldclient, events, dropped],
        fun(_Event, Measurements, Metadata, _Config) ->
            Self ! {dropped, Measurements, Metadata}
        end,
        undefined
    ),
    register_collector(),
    try
        Ctx = ldclient_context:new(<<"def-ok">>),
        BadDefault = #{"a" => 1},
        Eval = ldclient_event:new_for_unknown_flag(<<"abc">>, Ctx, BadDefault, {error, flag_not_found}),
        ok = ldclient_event_server:add_event(Tag, Eval, #{}),
        ok = ldclient_event_server:add_event(Tag, identify_event(<<"def-ok">>), #{}),
        wait_for_event_count(Tag, 2),
        ok = ldclient_event_server:flush(Tag),
        Payload = collect_payload_with_key(<<"def-ok">>, 3000),
        [#{<<"features">> := #{<<"abc">> := Feature}}] = [E || #{<<"kind">> := <<"summary">>} = E <- Payload],
        #{<<"default">> := null, <<"counters">> := [#{<<"value">> := null, <<"count">> := 1}]} = Feature,
        receive
            {dropped, _, #{reason := unencodable}} -> ct:fail("Nothing should have been dropped")
        after 300 ->
            ok
        end
    after
        telemetry:detach(HandlerId)
    end.

%% The server is registered before init/1 runs, and callers admit without
%% counting while no counters are published. The counters are therefore
%% published first with the gate closed, so a cast arriving while the pool
%% starts is shed instead of queueing uncounted; the gate opens once a worker
%% exists.
gate_is_closed_while_the_pool_starts(_) ->
    Tag = slow_init,
    ok = ldclient_events_dispatcher_mock:add(Tag, ldclient_event_dispatch_slow_init),
    Key = {ldclient_event_server_counters, Tag},
    HandlerId = {?MODULE, gate_is_closed_while_the_pool_starts, self()},
    Self = self(),
    ok = telemetry:attach_many(
        HandlerId,
        [[ldclient, events, dropped], [ldclient, events, shed]],
        fun([ldclient, events, Name], Measurements, Metadata, _Config) ->
            Self ! {Name, Measurements, Metadata}
        end,
        undefined
    ),
    register_collector(),
    _Starter = spawn_link(fun() ->
        Options = instance_options(#{events_inbox_capacity => 50}),
        Self ! {started, ldclient:start_instance("", Tag, Options)}
    end),
    try
        {Ref, 50} = wait_for_counters(Key, 300),
        50 = counters:get(Ref, 1),
        ok = ldclient_event_server:add_event(Tag, identify_event(<<"during-init">>), #{}),
        %% Shed at the caller: counted, not queued.
        1 = counters:get(Ref, 2),
        receive
            {started, ok} -> ok
        after 5000 ->
            ct:fail("start_instance did not complete")
        end,
        true = counters:get(Ref, 1) < 50,
        ok = ldclient_event_server:add_event(Tag, identify_event(<<"after-init">>), #{}),
        wait_for_event_count(Tag, 1),
        ok = ldclient_event_server:flush(Tag),
        receive
            {shed, #{count := 1}, #{tag := Tag}} -> ok
        after 1000 ->
            ct:fail("Expected the cast made during init to be reported as shed")
        end,
        _ = collect_payload_with_key(<<"after-init">>, 3000)
    after
        telemetry:detach(HandlerId),
        _ = (catch ldclient:stop_instance(Tag))
    end.

gate_closes_on_crash_and_counters_are_erased_on_stop(_) ->
    Tag = gate,
    ok = ldclient_events_dispatcher_mock:add(Tag, ldclient_event_dispatch_test),
    Key = {ldclient_event_server_counters, Tag},
    ServerName = list_to_atom("ldclient_event_server_" ++ atom_to_list(Tag)),
    ok = ldclient:start_instance("", Tag, instance_options(#{events_inbox_capacity => 100, events_housekeeping_interval_ms => 50})),
    register_collector(),
    try
        {Ref1, 100} = persistent_term:get(Key),
        Pid1 = whereis(ServerName),
        %% An event without a context crashes the handler.
        ok = gen_server:cast(ServerName, {add_event, #{type => identify}, Tag, #{}}),
        _Pid2 = wait_new_pid(ServerName, Pid1, 300),
        %% The crashed incarnation left its counters published with the gate
        %% closed, so callers shed meanwhile; the new incarnation reuses them
        %% and reopens the gate once it has a worker.
        {Ref1, 100} = persistent_term:get(Key),
        true = counters:get(Ref1, 1) < 100,
        %% Reservations leaked by callers that died between their add and their
        %% cast are clamped back to the real mailbox length on the next tick.
        counters:add(Ref1, 1, 7),
        timer:sleep(200),
        true = counters:get(Ref1, 1) =< 1,
        ok = ldclient_event_server:add_event(Tag, identify_event(<<"gate-user">>), #{}),
        wait_for_event_count(Tag, 1),
        ok = ldclient_event_server:flush(Tag),
        _ = collect_payload_with_key(<<"gate-user">>, 3000)
    after
        ok = ldclient:stop_instance(Tag)
    end,
    undefined = persistent_term:get(Key, undefined).

%% Callers shed against the counters a crashed incarnation left published. The
%% next incarnation reuses them, so every drop counted meanwhile (including by
%% a caller that read the counters just before the restart) is reported by its
%% first flush, and nothing is lost in a hand-over.
drops_counted_during_a_restart_are_reported_by_the_next_incarnation(_) ->
    Tag = carry_over,
    ok = ldclient_events_dispatcher_mock:add(Tag, ldclient_event_dispatch_test),
    Key = {ldclient_event_server_counters, Tag},
    HandlerId = {?MODULE, drops_counted_during_a_restart_are_reported_by_the_next_incarnation, self()},
    Self = self(),
    ok = telemetry:attach_many(
        HandlerId,
        [[ldclient, events, dropped], [ldclient, events, shed]],
        fun([ldclient, events, Name], Measurements, Metadata, _Config) ->
            Self ! {Name, Measurements, Metadata}
        end,
        undefined
    ),
    %% What a crashed incarnation leaves behind: its counters, gate closed, with
    %% the drops counted by callers since its last report.
    Previous = counters:new(2, [write_concurrency]),
    counters:put(Previous, 1, 100),
    counters:add(Previous, 2, 4),
    persistent_term:put(Key, {Previous, 100}),
    register_collector(),
    try
        ok = ldclient:start_instance("", Tag, instance_options(#{events_inbox_capacity => 100})),
        {Previous, 100} = persistent_term:get(Key),
        %% A caller that still holds the previous counters counts into the same place.
        counters:add(Previous, 2, 1),
        ok = ldclient_event_server:flush(Tag),
        receive
            {shed, #{count := 5}, #{tag := Tag}} -> ok
        after 1000 ->
            ct:fail("Expected the sheds counted for the previous incarnation to be reported")
        end
    after
        telemetry:detach(HandlerId),
        _ = (catch ldclient:stop_instance(Tag)),
        _ = persistent_term:erase(Key)
    end.

%% Without a single reporter worker the event server refuses to start, and the
%% failure surfaces as an error from start_instance rather than a crash in the
%% caller; what the attempt set up (the dispatcher's resources, the counters,
%% the registered settings) is released, and the application keeps running.
start_instance_fails_cleanly_when_no_worker_can_start(_) ->
    Tag = no_workers,
    ok = ldclient_events_dispatcher_mock:add(Tag, ldclient_event_dispatch_controlled),
    register_collector(),
    Children = length(supervisor:which_children(ldclient_sup)),
    ok = ldclient_event_dispatch_controlled:reset(Tag),
    ok = ldclient_event_dispatch_controlled:set(Tag, init_fail, true),
    Options = instance_options(#{}),
    {error, start_failed, _Reason} = ldclient:start_instance("", Tag, Options),
    ok = ldclient_event_dispatch_controlled:reset(Tag),
    receive
        {dispatcher_stopped, Tag} -> ok
    after 1000 ->
        ct:fail("Expected the dispatcher to be stopped when the event server failed to start")
    end,
    undefined = persistent_term:get({ldclient_event_server_counters, Tag}, undefined),
    false = lists:member(Tag, ldclient_config:get_registered_tags()),
    Children = length(supervisor:which_children(ldclient_sup)),
    true = lists:keymember(ldclient, 1, application:which_applications()),
    %% Another instance in the same application is unaffected.
    ok = ldclient_event_server:add_event(publisher, identify_event(<<"still-up">>), #{}),
    ok = ldclient_event_server:flush(publisher),
    _ = collect_payload_with_key(<<"still-up">>, 3000).

%% Drops counted while a restart attempt runs are reported even when that
%% attempt fails, instead of vanishing with the counters it erases.
drops_are_reported_when_the_pool_fails_to_start(_) ->
    Tag = no_workers_drops,
    ok = ldclient_events_dispatcher_mock:add(Tag, ldclient_event_dispatch_controlled),
    Key = {ldclient_event_server_counters, Tag},
    HandlerId = {?MODULE, drops_are_reported_when_the_pool_fails_to_start, self()},
    Self = self(),
    ok = telemetry:attach_many(
        HandlerId,
        [[ldclient, events, dropped], [ldclient, events, shed]],
        fun([ldclient, events, Name], Measurements, Metadata, _Config) ->
            Self ! {Name, Measurements, Metadata}
        end,
        undefined
    ),
    Previous = counters:new(2, [write_concurrency]),
    counters:put(Previous, 1, 100),
    counters:add(Previous, 2, 4),
    persistent_term:put(Key, {Previous, 100}),
    register_collector(),
    ok = ldclient_event_dispatch_controlled:reset(Tag),
    ok = ldclient_event_dispatch_controlled:set(Tag, init_fail, true),
    try
        Options = instance_options(#{events_inbox_capacity => 100}),
        {error, start_failed, _} = ldclient:start_instance("", Tag, Options),
        receive
            {shed, #{count := 4}, #{tag := Tag}} -> ok
        after 1000 ->
            ct:fail("Expected the drops counted before the failed start to be reported")
        end,
        undefined = persistent_term:get(Key, undefined)
    after
        telemetry:detach(HandlerId),
        ok = ldclient_event_dispatch_controlled:reset(Tag),
        _ = persistent_term:erase(Key)
    end.

%% While a window is open with batches waiting for a worker, a flush that
%% manages to start a replacement for a worker lost earlier hands the waiting
%% batches to it and defers itself, instead of reopening the window.
a_flush_during_an_open_window_feeds_it_instead_of_reopening(_) ->
    Tag = reopen,
    ok = ldclient_events_dispatcher_mock:add(Tag, ldclient_event_dispatch_controlled),
    HandlerId = {?MODULE, a_flush_during_an_open_window_feeds_it_instead_of_reopening, self()},
    Self = self(),
    ok = telemetry:attach(
        HandlerId,
        [ldclient, events, flush_skipped],
        fun(_Event, Measurements, Metadata, _Config) ->
            Self ! {flush_skipped, Measurements, Metadata}
        end,
        undefined
    ),
    register_collector(),
    ok = ldclient_event_dispatch_controlled:reset(Tag),
    ok = ldclient_event_dispatch_controlled:set(Tag, send_delay_ms, 400),
    WorkerSup = ldclient_event_worker_sup:get_sup_name(Tag),
    Keys = [<<"w1">>, <<"w2">>, <<"w3">>, <<"w4">>, <<"w5">>],
    try
        ok = ldclient:start_instance("", Tag, instance_options(#{
            events_flush_workers => 2,
            events_batch_size => 1
        })),
        %% Lose a worker while its replacement cannot start: the pool is one short.
        ok = ldclient_event_dispatch_controlled:set(Tag, init_fail, true),
        [Victim | _] = worker_pids(WorkerSup),
        exit(Victim, kill),
        wait_until(fun() -> length(worker_pids(WorkerSup)) =:= 1 end, 200),
        [ok = ldclient_event_server:add_event(Tag, identify_event(K), #{}) || K <- lists:sublist(Keys, 3)],
        wait_for_event_count(Tag, 3),
        %% The window opens; the one worker takes w1 and w2, w3 wait for it.
        ok = ldclient_event_server:flush(Tag),
        wait_for_event_count(Tag, 2),
        ok = ldclient_event_dispatch_controlled:set(Tag, init_fail, false),
        [ok = ldclient_event_server:add_event(Tag, identify_event(K), #{}) || K <- lists:nthtail(3, Keys)],
        wait_for_event_count(Tag, 4),
        %% This flush starts the replacement. It must feed the open window and defer.
        ok = ldclient_event_server:flush(Tag),
        receive
            {flush_skipped, #{count := 1}, #{tag := Tag}} -> ok
        after 1000 ->
            ct:fail("Expected the flush against an open window to be deferred")
        end,
        Payloads = collect_payloads(5),
        Delivered = lists:sort([event_context_key(E) || P <- Payloads, E <- P]),
        Delivered = lists:sort(Keys),
        receive
            {flush_skipped, _, #{tag := Tag}} -> ct:fail("The deferred flush was skipped again")
        after 200 ->
            ok
        end,
        2 = length(worker_pids(WorkerSup))
    after
        telemetry:detach(HandlerId),
        _ = (catch ldclient:stop_instance(Tag)),
        ok = ldclient_event_dispatch_controlled:reset(Tag)
    end.

%% When the retry gets no response, the failed flush reports the status code
%% of the last response received, the first attempt's.
failed_flush_telemetry_keeps_the_last_response_status_code(_) ->
    Tag = status_then_network,
    ok = ldclient_events_dispatcher_mock:add(Tag, ldclient_event_dispatch_test),
    HandlerId = {?MODULE, failed_flush_telemetry_keeps_the_last_response_status_code, self()},
    Self = self(),
    ok = telemetry:attach_many(
        HandlerId,
        [[ldclient, events, flush], [ldclient, events, send_error]],
        fun([ldclient, events, Name], Measurements, Metadata, _Config) ->
            Self ! {Name, Measurements, Metadata}
        end,
        undefined
    ),
    register_collector(),
    try
        ok = ldclient:start_instance("sdk-key-events-503-then-network", Tag, instance_options(#{})),
        ok = ldclient_event_server:add_event(Tag, identify_event(<<"status-kept">>), #{}),
        wait_for_event_count(Tag, 1),
        ok = ldclient_event_server:flush(Tag),
        _ = collect_payloads(2),
        receive
            {send_error, _, #{tag := Tag, status_code := 503}} -> ok
        after 1000 ->
            ct:fail("Expected the first attempt's send_error to carry 503")
        end,
        receive
            {send_error, _, #{tag := Tag} = Second} -> false = maps:is_key(status_code, Second)
        after 1000 ->
            ct:fail("Expected the retry's send_error without a status code")
        end,
        receive
            {flush, #{count := 1}, #{tag := Tag, outcome := failed, status_code := 503}} -> ok
        after 2000 ->
            ct:fail("Expected the failed flush to carry the first attempt's 503")
        end
    after
        telemetry:detach(HandlerId),
        _ = (catch ldclient:stop_instance(Tag))
    end.

%% A dispatcher that reports something other than an HTTP status code does not
%% get it into the telemetry metadata, where handlers expect an integer.
non_integer_status_codes_are_not_reported(_) ->
    Tag = bad_status,
    ok = ldclient_events_dispatcher_mock:add(Tag, ldclient_event_dispatch_test),
    HandlerId = {?MODULE, non_integer_status_codes_are_not_reported, self()},
    Self = self(),
    ok = telemetry:attach_many(
        HandlerId,
        [[ldclient, events, flush], [ldclient, events, send_error]],
        fun([ldclient, events, Name], Measurements, Metadata, _Config) ->
            Self ! {Name, Measurements, Metadata}
        end,
        undefined
    ),
    register_collector(),
    try
        ok = ldclient:start_instance("sdk-key-events-bad-status", Tag, instance_options(#{})),
        ok = ldclient_event_server:add_event(Tag, identify_event(<<"bad-status">>), #{}),
        wait_for_event_count(Tag, 1),
        ok = ldclient_event_server:flush(Tag),
        _ = collect_payloads(2),
        receive
            {send_error, _, #{tag := Tag, type := temporary} = Meta} -> false = maps:is_key(status_code, Meta)
        after 1000 ->
            ct:fail("Expected a send_error telemetry event")
        end,
        receive
            {flush, _, #{tag := Tag, outcome := failed} = FlushMeta} -> false = maps:is_key(status_code, FlushMeta)
        after 2000 ->
            ct:fail("Expected a failed flush telemetry event")
        end
    after
        telemetry:detach(HandlerId),
        _ = (catch ldclient:stop_instance(Tag))
    end.

%% While ldclient_sup is restarting an instance whose event server cannot
%% start, start_instance for the same tag reports it as already started and
%% leaves its settings alone, so the instance recovers once the cause clears.
%% Kept last: it spends a few of ldclient_sup's restarts.
start_instance_during_a_restart_keeps_the_instance(_) ->
    Tag = restarting_instance,
    ok = ldclient_events_dispatcher_mock:add(Tag, ldclient_event_dispatch_controlled),
    SupName = list_to_atom("ldclient_instance_" ++ atom_to_list(Tag)),
    ServerName = list_to_atom("ldclient_event_server_" ++ atom_to_list(Tag)),
    register_collector(),
    ok = ldclient_event_dispatch_controlled:reset(Tag),
    Options = instance_options(#{}),
    ok = ldclient:start_instance("", Tag, Options),
    try
        %% Every restart of the event server now fails, slowly. The failure
        %% escalates through the event and instance supervisors to ldclient_sup,
        %% which holds the instance as `restarting' while each attempt runs.
        ok = ldclient_event_dispatch_controlled:set(Tag, init_fail, true),
        ok = ldclient_event_dispatch_controlled:set(Tag, init_delay_ms, 200),
        gen_server:cast(ServerName, {add_event, #{type => identify}, Tag, #{}}),
        wait_until(fun() -> instance_restarting(SupName) end, 1000),
        Result = ldclient:start_instance("", Tag, Options),
        %% The cause of the failures is gone.
        ok = ldclient_event_dispatch_controlled:set(Tag, init_fail, false),
        ok = ldclient_event_dispatch_controlled:set(Tag, init_delay_ms, 0),
        {error, already_started, restarting} = Result,
        true = lists:member(Tag, ldclient_config:get_registered_tags()),
        %% Recovered: the event server is up and has opened its gate.
        wait_until(fun() -> is_pid(whereis(ServerName)) andalso gate_open(Tag, 1000) end, 500),
        true = lists:keymember(ldclient, 1, application:which_applications()),
        ok = ldclient_event_server:add_event(Tag, identify_event(<<"recovered">>), #{}),
        wait_for_event_count(Tag, 1),
        ok = ldclient_event_server:flush(Tag),
        _ = collect_payload_with_key(<<"recovered">>, 3000)
    after
        _ = (catch ldclient:stop_instance(Tag)),
        ok = ldclient_event_dispatch_controlled:reset(Tag)
    end.

gate_open(Tag, InboxCapacity) ->
    case persistent_term:get({ldclient_event_server_counters, Tag}, undefined) of
        {Ref, _} -> counters:get(Ref, 1) < InboxCapacity;
        undefined -> false
    end.

instance_restarting(SupName) ->
    [restarting] =:= [Pid || {Id, Pid, _, _} <- supervisor:which_children(ldclient_sup), Id =:= SupName].

worker_pids(WorkerSup) ->
    [Pid || {_, Pid, _, _} <- supervisor:which_children(WorkerSup), is_pid(Pid)].

%% A dispatcher that received an HTTP error response reports its status code,
%% which the send_error and flush telemetry carry so a metrics handler can
%% attribute failures to it.
failed_flush_telemetry_carries_the_status_code(_) ->
    Tag = status_code,
    ok = ldclient_events_dispatcher_mock:add(Tag, ldclient_event_dispatch_test),
    HandlerId = {?MODULE, failed_flush_telemetry_carries_the_status_code, self()},
    Self = self(),
    ok = telemetry:attach_many(
        HandlerId,
        [[ldclient, events, flush], [ldclient, events, send_error]],
        fun([ldclient, events, Name], Measurements, Metadata, _Config) ->
            Self ! {Name, Measurements, Metadata}
        end,
        undefined
    ),
    register_collector(),
    try
        ok = ldclient:start_instance("sdk-key-events-503", Tag, instance_options(#{})),
        ok = ldclient_event_server:add_event(Tag, identify_event(<<"status">>), #{}),
        wait_for_event_count(Tag, 1),
        ok = ldclient_event_server:flush(Tag),
        %% The attempt and its retry both fail with a 503.
        _ = collect_payloads(2),
        receive
            {send_error, #{count := 1}, #{tag := Tag, type := temporary, status_code := 503}} -> ok
        after 1000 ->
            ct:fail("Expected a send_error telemetry event with status_code 503")
        end,
        receive
            {flush, #{count := 1}, #{tag := Tag, outcome := failed, status_code := 503}} -> ok
        after 2000 ->
            ct:fail("Expected a failed flush telemetry event with status_code 503")
        end
    after
        telemetry:detach(HandlerId),
        _ = (catch ldclient:stop_instance(Tag))
    end.

%% The pool never has more live workers than events_flush_workers, even while
%% workers are busy with slow requests and holding retries.
pool_never_exceeds_its_size(_) ->
    Tag = pool_bound,
    ok = ldclient_events_dispatcher_mock:add(Tag, ldclient_event_dispatch_slow_fail),
    Size = 2,
    ok = ldclient:start_instance("", Tag, instance_options(#{
        events_batch_size => 1,
        events_flush_workers => Size,
        events_housekeeping_interval_ms => 20
    })),
    register_collector(),
    SupName = ldclient_event_worker_sup:get_sup_name(Tag),
    Self = self(),
    Sampler = spawn_link(fun() -> live_sampler(SupName, 0, Self) end),
    try
        lists:foreach(fun(I) ->
            ok = ldclient_event_server:add_event(Tag, identify_event(<<"wa", (integer_to_binary(I))/binary>>), #{}),
            wait_for_event_count(Tag, 1),
            ok = ldclient_event_server:flush(Tag),
            timer:sleep(10),
            ok = ldclient_event_server:add_event(Tag, identify_event(<<"wb", (integer_to_binary(I))/binary>>), #{}),
            timer:sleep(10),
            ok = ldclient_event_server:flush(Tag),
            timer:sleep(700)
        end, lists:seq(1, 4)),
        Sampler ! {stop, self()},
        MaxLive = receive {live, Live} -> Live after 2000 -> ct:fail("sampler did not report") end,
        ct:pal("events_flush_workers=~b; most live worker processes observed: ~b", [Size, MaxLive]),
        true = MaxLive =< Size
    after
        ok = ldclient:stop_instance(Tag)
    end.

%% Drops are reported once per flush window. A window that ends with the
%% server crashing instead of flushing must still report them.
capacity_drops_are_reported_when_the_server_restarts(_) ->
    Tag = drop_restart,
    ok = ldclient_events_dispatcher_mock:add(Tag, ldclient_event_dispatch_test),
    ServerName = list_to_atom("ldclient_event_server_" ++ atom_to_list(Tag)),
    HandlerId = {?MODULE, capacity_drops_are_reported_when_the_server_restarts, self()},
    Self = self(),
    ok = telemetry:attach(
        HandlerId,
        [ldclient, events, dropped],
        fun(_Event, Measurements, Metadata, _Config) ->
            Self ! {dropped, Measurements, Metadata}
        end,
        undefined
    ),
    ok = ldclient:start_instance("", Tag, instance_options(#{events_capacity => 2, events_housekeeping_interval_ms => 50})),
    try
        {_Key, _Json, FlagMap} = ldclient_test_utils:get_simple_flag(),
        Flag = ldclient_flag:new(FlagMap),
        lists:foreach(fun(I) ->
            Ctx = ldclient_context:new(<<"x", (integer_to_binary(I))/binary>>),
            ok = ldclient_event_server:add_event(Tag, ldclient_event:new_flag_eval(5, <<"v">>, <<"d">>, Ctx, target_match, Flag), #{})
        end, lists:seq(1, 10)),
        ok = wait_until(fun() -> maps:get(dropped, sys:get_state(ServerName)) > 0 end, 100),
        Dropped = maps:get(dropped, sys:get_state(ServerName)),
        Pid1 = whereis(ServerName),
        ok = gen_server:cast(ServerName, {add_event, #{type => identify}, Tag, #{}}),
        _ = wait_new_pid(ServerName, Pid1, 300),
        receive
            {dropped, #{count := Dropped}, #{tag := Tag, reason := capacity}} -> ok
        after 1000 ->
            ct:fail("~b drops counted before the restart were never reported", [Dropped])
        end
    after
        telemetry:detach(HandlerId),
        ok = ldclient:stop_instance(Tag)
    end.

%% `published` counts the events that were actually in the request, after
%% unencodable ones were dropped; a batch with nothing left to send publishes
%% nothing.
published_counts_only_sent_events(_) ->
    Tag = publisher,
    HandlerId = {?MODULE, published_counts_only_sent_events, self()},
    Self = self(),
    ok = telemetry:attach(
        HandlerId,
        [ldclient, events, published],
        fun(_Event, Measurements, Metadata, _Config) ->
            Self ! {published, Measurements, Metadata}
        end,
        undefined
    ),
    register_collector(),
    try
        Ctx = ldclient_context:new(<<"pub-bad">>),
        Bad = ldclient_event:new_custom(<<"bad-data">>, Ctx, #{<<"v">> => {not_json, 1}}),
        ok = ldclient_event_server:add_event(Tag, identify_event(<<"pub-ok">>), #{}),
        ok = ldclient_event_server:add_event(Tag, Bad, #{}),
        %% identify + custom + the custom event's index event
        wait_for_event_count(Tag, 3),
        ok = ldclient_event_server:flush(Tag),
        Payload = collect_payload_with_key(<<"pub-ok">>, 3000),
        Sent = length(Payload),
        receive
            {published, #{count := Sent}, #{tag := Tag}} -> ok
        after 1000 ->
            ct:fail("Expected a published count of ~b", [Sent])
        end,
        %% The context has been seen, so this batch holds only the bad event.
        ok = ldclient_event_server:add_event(Tag, Bad, #{}),
        wait_for_event_count(Tag, 1),
        ok = ldclient_event_server:flush(Tag),
        receive
            {published, Measurements, _} -> ct:fail("Nothing was sent, but published reported ~p", [Measurements])
        after 500 ->
            ok
        end
    after
        telemetry:detach(HandlerId)
    end.

%% The retry resends the bytes of the first attempt, so an unencodable event
%% is dropped and reported exactly once per batch.
unencodable_drop_reported_once_across_retry(_) ->
    Tag = retry_once,
    ok = ldclient_events_dispatcher_mock:add(Tag, ldclient_event_dispatch_test),
    HandlerId = {?MODULE, unencodable_drop_reported_once_across_retry, self()},
    Self = self(),
    ok = telemetry:attach(
        HandlerId,
        [ldclient, events, dropped],
        fun(_Event, Measurements, Metadata, _Config) ->
            Self ! {dropped, Measurements, Metadata}
        end,
        undefined
    ),
    ok = ldclient:start_instance("sdk-key-events-fail", Tag, instance_options(#{})),
    register_collector(),
    try
        Ctx = ldclient_context:new(<<"retry-bad">>),
        Bad = ldclient_event:new_custom(<<"bad-data">>, Ctx, #{"plan" => <<"pro">>}),
        ok = ldclient_event_server:add_event(Tag, identify_event(<<"retry-ok">>), #{}),
        ok = ldclient_event_server:add_event(Tag, Bad, #{}),
        wait_for_event_count(Tag, 3),
        ok = ldclient_event_server:flush(Tag),
        %% Both the attempt and the retry (one second later) fail.
        _ = collect_payload_with_key(<<"retry-ok">>, 3000),
        _ = collect_payload_with_key(<<"retry-ok">>, 3000),
        timer:sleep(200),
        1 = count_dropped_reports(0)
    after
        telemetry:detach(HandlerId),
        ok = ldclient:stop_instance(Tag)
    end.

count_dropped_reports(Acc) ->
    receive
        {dropped, _, #{reason := unencodable}} -> count_dropped_reports(Acc + 1)
    after 0 ->
        Acc
    end.

%% A worker whose first attempt failed temporarily keeps its batch outstanding
%% until the retry resolves: if the worker exits while the retry is pending,
%% the event server still holds the batch and sends it again, with the same
%% payload id.
a_worker_lost_before_its_retry_has_its_batch_resent(_) ->
    Tag = retry_lost,
    ok = ldclient_events_dispatcher_mock:add(Tag, ldclient_event_dispatch_controlled),
    HandlerId = {?MODULE, a_worker_lost_before_its_retry_has_its_batch_resent, self()},
    Self = self(),
    ok = telemetry:attach(
        HandlerId,
        [ldclient, events, send_error],
        fun(_Event, Measurements, Metadata, _Config) ->
            Self ! {send_error, Measurements, Metadata}
        end,
        undefined
    ),
    ok = ldclient_event_dispatch_controlled:reset(Tag),
    ok = ldclient_event_dispatch_controlled:set(Tag, send_result, {error, temporary, "simulated outage"}),
    register_collector(),
    ok = ldclient:start_instance("", Tag, instance_options(#{})),
    try
        ok = ldclient_event_server:add_event(Tag, identify_event(<<"retry-lost">>), #{}),
        wait_for_event_count(Tag, 1),
        ok = ldclient_event_server:flush(Tag),
        %% The first attempt fails; the worker schedules its retry a second later.
        {_, PayloadId} = collect_payload_and_id_with_key(<<"retry-lost">>, 3000),
        receive
            {send_error, _, #{tag := Tag, type := temporary}} -> ok
        after 3000 ->
            ct:fail("Expected the first attempt to fail temporarily")
        end,
        ok = ldclient_event_dispatch_controlled:set(Tag, send_result, {ok, 0}),
        [Worker] = worker_pids(ldclient_event_worker_sup:get_sup_name(Tag)),
        %% Let the worker finish handling the failed attempt, then lose it while
        %% its retry is pending.
        _ = sys:get_state(Worker),
        exit(Worker, kill),
        {_, PayloadId} = collect_payload_and_id_with_key(<<"retry-lost">>, 3000)
    after
        telemetry:detach(HandlerId),
        _ = (catch ldclient:stop_instance(Tag)),
        ok = ldclient_event_dispatch_controlled:reset(Tag)
    end.

%% A batch sent again because its worker exited during the retry delay has
%% already had its first attempt, so the resend is its retry: when the resend
%% fails too, the batch is not sent a third time.
a_batch_resent_during_the_retry_delay_is_not_retried_again(_) ->
    Tag = resent_once,
    ok = ldclient_events_dispatcher_mock:add(Tag, ldclient_event_dispatch_controlled),
    HandlerId = {?MODULE, a_batch_resent_during_the_retry_delay_is_not_retried_again, self()},
    ok = attach_send_errors(HandlerId),
    ok = ldclient_event_dispatch_controlled:reset(Tag),
    ok = ldclient_event_dispatch_controlled:set(Tag, send_result, {error, temporary, "simulated outage"}),
    register_collector(),
    ok = ldclient:start_instance("", Tag, instance_options(#{})),
    try
        ok = ldclient_event_server:add_event(Tag, identify_event(<<"resent-once">>), #{}),
        wait_for_event_count(Tag, 1),
        ok = ldclient_event_server:flush(Tag),
        {_, PayloadId} = collect_payload_and_id_with_key(<<"resent-once">>, 3000),
        ok = receive_send_error(Tag, temporary),
        [Worker] = worker_pids(ldclient_event_worker_sup:get_sup_name(Tag)),
        %% Let the worker finish handling the failed attempt, then lose it while
        %% its retry is pending.
        _ = sys:get_state(Worker),
        exit(Worker, kill),
        {_, PayloadId} = collect_payload_and_id_with_key(<<"resent-once">>, 3000),
        ok = receive_send_error(Tag, temporary),
        wait_for_no_event(<<"resent-once">>, 2500)
    after
        telemetry:detach(HandlerId),
        _ = (catch ldclient:stop_instance(Tag)),
        ok = ldclient_event_dispatch_controlled:reset(Tag)
    end.

%% A worker lost while its retry is in flight has made both of the batch's
%% attempts, so the batch is reported as dropped instead of sent a third time.
a_worker_lost_during_its_retry_has_its_batch_dropped(_) ->
    Tag = retry_in_flight_lost,
    ok = ldclient_events_dispatcher_mock:add(Tag, ldclient_event_dispatch_controlled),
    HandlerId = {?MODULE, a_worker_lost_during_its_retry_has_its_batch_dropped, self()},
    ok = attach_send_errors(HandlerId),
    ok = ldclient_event_dispatch_controlled:reset(Tag),
    ok = ldclient_event_dispatch_controlled:set(Tag, send_result, {error, temporary, "simulated outage"}),
    ok = ldclient_event_dispatch_controlled:set(Tag, send_delay_ms, 1000),
    register_collector(),
    ok = ldclient:start_instance("", Tag, instance_options(#{})),
    try
        ok = ldclient_event_server:add_event(Tag, identify_event(<<"retry-in-flight">>), #{}),
        wait_for_event_count(Tag, 1),
        ok = ldclient_event_server:flush(Tag),
        {_, _PayloadId} = collect_payload_and_id_with_key(<<"retry-in-flight">>, 4000),
        ok = receive_send_error(Tag, temporary),
        [Worker] = worker_pids(ldclient_event_worker_sup:get_sup_name(Tag)),
        %% The controlled dispatcher sleeps before it answers, so the worker is
        %% in timer:sleep/1 only while its retry is in flight.
        wait_until(fun() ->
            process_info(Worker, current_function) =:= {current_function, {timer, sleep, 1}}
        end, 300),
        exit(Worker, kill),
        ok = receive_send_error(Tag, worker_exit),
        wait_for_no_event(<<"retry-in-flight">>, 2500)
    after
        telemetry:detach(HandlerId),
        _ = (catch ldclient:stop_instance(Tag)),
        ok = ldclient_event_dispatch_controlled:reset(Tag)
    end.

%% An event that cannot be formatted for delivery (here the index event of a
%% context with an attribute holding a map with an integer key) is dropped and
%% reported; the rest of the batch and the summary are still sent.
unformattable_events_do_not_lose_the_batch(_) ->
    Tag = publisher,
    HandlerId = {?MODULE, unformattable_events_do_not_lose_the_batch, self()},
    Self = self(),
    ok = telemetry:attach(
        HandlerId,
        [ldclient, events, dropped],
        fun(_Event, Measurements, Metadata, _Config) ->
            Self ! {dropped, Measurements, Metadata}
        end,
        undefined
    ),
    register_collector(),
    try
        BadContext = ldclient_context:new_from_map(#{key => <<"fmt-bad">>, kind => <<"user">>, <<"obj">> => #{1 => 2}}),
        true = ldclient_context:is_valid(BadContext),
        Eval = ldclient_event:new_for_unknown_flag(<<"fmt-flag">>, BadContext, false, {error, flag_not_found}),
        ok = ldclient_event_server:add_event(Tag, Eval, #{}),
        ok = ldclient_event_server:add_event(Tag, identify_event(<<"fmt-ok">>), #{}),
        wait_for_event_count(Tag, 2),
        ok = ldclient_event_server:flush(Tag),
        Payload = collect_payload_with_key(<<"fmt-ok">>, 3000),
        [] = [E || E <- Payload, event_context_key(E) =:= <<"fmt-bad">>],
        [#{<<"features">> := #{<<"fmt-flag">> := #{<<"counters">> := [#{<<"count">> := 1}]}}}] =
            [E || #{<<"kind">> := <<"summary">>} = E <- Payload],
        receive
            {dropped, #{count := 1}, #{tag := Tag, reason := unencodable}} -> ok
        after 1000 ->
            ct:fail("Expected a dropped telemetry event for the event that could not be formatted")
        end
    after
        telemetry:detach(HandlerId)
    end.

%% A reporter worker's crash report shows its state without the SDK key,
%% although the dispatcher keeps the key in its state.
worker_crash_reports_do_not_contain_the_sdk_key(_) ->
    Tag = crash_report_key,
    ok = ldclient_events_dispatcher_mock:add(Tag, ldclient_event_dispatch_crash_once),
    SdkKey = "sdk-key-crash-report-5f0c2e",
    HandlerId = crash_report_capture,
    ok = logger:add_handler(HandlerId, ?MODULE, #{config => #{pid => self()}}),
    register_collector(),
    ok = ldclient:start_instance(SdkKey, Tag, instance_options(#{})),
    try
        [Worker] = worker_pids(ldclient_event_worker_sup:get_sup_name(Tag)),
        ok = ldclient_event_server:add_event(Tag, identify_event(<<"crash-report">>), #{}),
        wait_for_event_count(Tag, 1),
        ok = ldclient_event_server:flush(Tag),
        %% The dispatcher crashes the worker on its first send; the batch is then
        %% sent again by a replacement worker.
        {_, PayloadId} = collect_payload_and_id_with_key(<<"crash-report">>, 3000),
        {_, PayloadId} = collect_payload_and_id_with_key(<<"crash-report">>, 3000),
        %% The test update requestor fails on unknown SDK keys, so only the
        %% worker's own reports are checked.
        Logged = [E || #{meta := #{pid := Pid}} = E <- collect_log_events(500), Pid =:= Worker],
        [Report] = [R || #{msg := {report, #{label := {gen_server, terminate}} = R}} <- Logged],
        true = contains(maps:get(state, Report), "/bulk"),
        [] = [E || E <- Logged, contains(E, SdkKey)]
    after
        _ = logger:remove_handler(HandlerId),
        _ = (catch ldclient:stop_instance(Tag)),
        _ = persistent_term:erase({ldclient_event_dispatch_crash_once, Tag})
    end.

%% The httpc dispatcher keeps the SDK key in its request headers. A worker's
%% status, formatted like its crash report, shows its state without the key.
%% The suite names no test dispatcher for this tag, so the instance uses the
%% httpc dispatcher.
worker_status_does_not_contain_the_sdk_key(_) ->
    Tag = status_key,
    SdkKey = "sdk-key-status-8d41a7",
    ok = ldclient:start_instance(SdkKey, Tag, instance_options(#{})),
    try
        ldclient_event_dispatch_httpc = ldclient_config:get_value(Tag, events_dispatcher),
        [Worker] = worker_pids(ldclient_event_worker_sup:get_sup_name(Tag)),
        Status = sys:get_status(Worker),
        true = contains(Status, "/bulk"),
        false = contains(Status, SdkKey)
    after
        _ = (catch ldclient:stop_instance(Tag))
    end.

%% A worker that is idle after a batch hibernates, so it does not keep the
%% memory it used for that batch. A hibernated worker wakes up for the next
%% batch and sends it.
an_idle_worker_hibernates_and_sends_the_next_batch(_) ->
    Tag = hibernating_worker,
    ok = ldclient_events_dispatcher_mock:add(Tag, ldclient_event_dispatch_test),
    register_collector(),
    ok = ldclient:start_instance("", Tag, instance_options(#{})),
    try
        [Worker] = worker_pids(ldclient_event_worker_sup:get_sup_name(Tag)),
        lists:foreach(fun(Key) ->
            ok = ldclient_event_server:add_event(Tag, identify_event(Key), #{}),
            wait_for_event_count(Tag, 1),
            ok = ldclient_event_server:flush(Tag),
            _ = collect_payload_with_key(Key, 3000),
            ok = wait_until_hibernated(Worker, 40)
        end, [<<"hibernate-1">>, <<"hibernate-2">>])
    after
        _ = (catch ldclient:stop_instance(Tag))
    end.

%% A flush with a timeout returns after its events are delivered. The reply
%% comes when the delivery ends, not at a later housekeeping tick.
flush_with_a_timeout_returns_after_delivery(_) ->
    Tag = wait_delivered,
    true = register(ldclient_test_events, self()),
    %% No housekeeping tick during the test.
    ok = start_controlled(Tag, #{send_delay_ms => 200}, #{events_housekeeping_interval_ms => 60000}),
    try
        ok = ldclient_event_server:add_event(Tag, identify_event(<<"wait-delivered">>), #{}),
        %% Flush, and wait for the delivery, which takes 200 ms.
        ok = ldclient:flush(5000, Tag),
        %% The payload was sent before the call returned.
        _ = collect_payload_with_key(<<"wait-delivered">>, 0)
    after
        stop_controlled(Tag)
    end.

%% A flush whose timeout expires before the delivery is complete returns an
%% error, and the delivery continues.
flush_with_a_timeout_returns_timeout_and_delivery_continues(_) ->
    Tag = wait_timeout,
    true = register(ldclient_test_events, self()),
    ok = start_controlled(Tag, #{gate_keys => [<<"wait-timeout">>]}),
    try
        ok = ldclient_event_server:add_event(Tag, identify_event(<<"wait-timeout">>), #{}),
        %% The send waits at the gate, so the delivery cannot end during the wait.
        {error, timeout} = ldclient:flush(50, Tag),
        %% Let the send continue. The payload is still sent.
        Gate = ldclient_event_dispatch_controlled:await_gate(Tag),
        ok = ldclient_event_dispatch_controlled:release(Gate),
        _ = collect_payload_with_key(<<"wait-timeout">>, 3000)
    after
        stop_controlled(Tag)
    end.

%% A batch that fails temporarily is complete only after its retry, so the
%% wait includes both attempts.
flush_with_a_timeout_waits_for_the_retry(_) ->
    Tag = wait_retry,
    true = register(ldclient_test_events, self()),
    ok = start_controlled(Tag, #{send_result => {error, temporary, "simulated outage"}}),
    try
        ok = ldclient_event_server:add_event(Tag, identify_event(<<"wait-retry">>), #{}),
        %% Both attempts fail. The retry starts one second after the first attempt.
        ok = ldclient:flush(5000, Tag),
        %% Both attempts were made before the call returned.
        _ = collect_payload_with_key(<<"wait-retry">>, 0),
        _ = collect_payload_with_key(<<"wait-retry">>, 0)
    after
        stop_controlled(Tag)
    end.

%% When a worker exits during the first attempt, the batch is sent again and
%% the wait continues. When the worker of the second attempt exits too, the
%% batch is dropped and the wait ends.
flush_with_a_timeout_waits_for_a_resent_batch_and_ends_when_it_is_dropped(_) ->
    Tag = wait_lost,
    ServerName = list_to_atom("ldclient_event_server_" ++ atom_to_list(Tag)),
    Self = self(),
    true = register(ldclient_test_events, self()),
    %% No housekeeping tick during the test, so only the worker exit can end the wait.
    ok = start_controlled(Tag, #{send_delay_ms => 60000}, #{events_housekeeping_interval_ms => 60000}),
    try
        ok = ldclient_event_server:add_event(Tag, identify_event(<<"wait-lost">>), #{}),
        _Caller = spawn_link(fun() -> Self ! {flush_result, ldclient:flush(30000, Tag)} end),
        ok = wait_until(fun() -> waiter_count(ServerName) =:= 1 end, 100),
        [First] = maps:keys(maps:get(busy_workers, sys:get_state(ServerName))),

        %% Stop the worker of the first attempt.
        exit(First, kill),
        ok = wait_until(fun() -> not maps:is_key(First, maps:get(busy_workers, sys:get_state(ServerName))) end, 100),
        %% The batch is sent again by a new worker, and the caller still waits.
        [Second] = maps:keys(maps:get(busy_workers, sys:get_state(ServerName))),
        1 = waiter_count(ServerName),

        %% Stop the worker of the second attempt.
        exit(Second, kill),
        %% The batch is dropped, and the caller gets its reply long before its timeout.
        receive
            {flush_result, Result} -> ok = Result
        after 2000 ->
            ct:fail("The wait did not end when the batch was dropped")
        end
    after
        stop_controlled(Tag)
    end.

%% A batch whose worker exits waits to be sent again while no new worker can
%% start. The caller keeps waiting until the batch is sent.
flush_with_a_timeout_waits_while_a_lost_batch_waits_for_a_worker(_) ->
    Tag = wait_no_worker,
    ServerName = list_to_atom("ldclient_event_server_" ++ atom_to_list(Tag)),
    Self = self(),
    true = register(ldclient_test_events, self()),
    ok = start_controlled(Tag, #{send_delay_ms => 60000}, #{events_housekeeping_interval_ms => 50}),
    try
        ok = ldclient_event_server:add_event(Tag, identify_event(<<"wait-no-worker">>), #{}),
        _Caller = spawn_link(fun() -> Self ! {flush_result, ldclient:flush(30000, Tag)} end),
        ok = wait_until(fun() -> waiter_count(ServerName) =:= 1 end, 100),
        [Worker] = maps:keys(maps:get(busy_workers, sys:get_state(ServerName))),

        %% Stop the worker while no new worker can start.
        ok = ldclient_event_dispatch_controlled:set(Tag, init_fail, true),
        exit(Worker, kill),
        ok = wait_until(fun() -> maps:get(retry_batches, sys:get_state(ServerName)) =/= [] end, 100),
        %% The batch waits to be sent again, and the caller still waits.
        1 = waiter_count(ServerName),

        %% Let a new worker start, and send the batch without delay.
        ok = ldclient_event_dispatch_controlled:set(Tag, send_delay_ms, 0),
        ok = ldclient_event_dispatch_controlled:set(Tag, init_fail, false),
        %% The caller gets its reply after the batch is sent.
        receive
            {flush_result, Result} -> ok = Result
        after 3000 ->
            ct:fail("The wait did not end when the batch was sent again")
        end,
        _ = collect_payload_with_key(<<"wait-no-worker">>, 0)
    after
        stop_controlled(Tag)
    end.

%% A flush with a timeout returns ok when the event server is not running, or
%% when it exits during the wait, because the server then holds no events.
flush_with_a_timeout_returns_ok_when_the_event_server_is_gone(_) ->
    %% No instance has this tag.
    ok = ldclient:flush(1000, no_such_instance),
    Tag = wait_crash,
    ServerName = list_to_atom("ldclient_event_server_" ++ atom_to_list(Tag)),
    Self = self(),
    true = register(ldclient_test_events, self()),
    ok = start_controlled(Tag, #{send_delay_ms => 60000}),
    try
        ok = ldclient_event_server:add_event(Tag, identify_event(<<"wait-crash">>), #{}),
        _Caller = spawn_link(fun() -> Self ! {flush_result, ldclient:flush(30000, Tag)} end),
        ok = wait_until(fun() -> waiter_count(ServerName) =:= 1 end, 100),
        %% Kill the event server while the caller waits.
        exit(whereis(ServerName), kill),
        %% The caller gets ok long before its timeout.
        receive
            {flush_result, Result} -> ok = Result
        after 2000 ->
            ct:fail("The wait did not end when the event server exited")
        end
    after
        stop_controlled(Tag)
    end.

%% A flush with a timeout returns ok when nothing is buffered or in flight, and
%% when the instance is offline.
flush_with_a_timeout_returns_ok_when_there_is_nothing_to_deliver(_) ->
    Tag = wait_idle,
    ok = start_controlled(Tag, #{}),
    try
        %% Flush an instance that has no events.
        Result = ldclient:flush(1000, Tag),
        %% The call returns ok, not a timeout.
        ok = Result
    after
        stop_controlled(Tag)
    end,
    ok = ldclient_event_server:add_event(offline_events, identify_event(<<"wait-offline">>), #{}),
    ok = ldclient:flush(1000, offline_events).

%% A flush with a timeout waits for a window that is still in flight, also
%% when nothing new is buffered.
flush_with_a_timeout_waits_for_an_earlier_window(_) ->
    Tag = wait_earlier,
    ServerName = list_to_atom("ldclient_event_server_" ++ atom_to_list(Tag)),
    Self = self(),
    true = register(ldclient_test_events, self()),
    ok = start_controlled(Tag, #{gate_keys => [<<"wait-earlier">>]}),
    try
        ok = ldclient_event_server:add_event(Tag, identify_event(<<"wait-earlier">>), #{}),
        ok = ldclient:flush(async, Tag),
        %% The send waits at the gate, so the window stays in flight.
        Gate = ldclient_event_dispatch_controlled:await_gate(Tag),
        #{busy_workers := Busy, event_count := 0} = sys:get_state(ServerName),
        1 = map_size(Busy),

        %% Wait while the earlier window is in flight and nothing is buffered.
        _Caller = spawn_link(fun() -> Self ! {flush_result, ldclient:flush(5000, Tag)} end),
        ok = wait_until(fun() -> waiter_count(ServerName) =:= 1 end, 100),
        ok = ldclient_event_dispatch_controlled:release(Gate),
        receive
            {flush_result, Result} -> ok = Result
        after 2000 ->
            ct:fail("The wait did not end when the earlier window was delivered")
        end,
        %% The earlier window was delivered before the call returned.
        _ = collect_payload_with_key(<<"wait-earlier">>, 0)
    after
        stop_controlled(Tag)
    end.

%% Events buffered while every worker is busy go out in the next window. A
%% flush with a timeout waits for that window too.
flush_with_a_timeout_waits_for_a_deferred_window(_) ->
    Tag = wait_deferred,
    true = register(ldclient_test_events, self()),
    ok = start_controlled(Tag, #{send_delay_ms => 200}),
    try
        ok = ldclient_event_server:add_event(Tag, identify_event(<<"wait-deferred-1">>), #{}),
        ok = ldclient:flush(async, Tag),
        ok = ldclient_event_server:add_event(Tag, identify_event(<<"wait-deferred-2">>), #{}),
        %% Wait while the only worker sends the first window.
        ok = ldclient:flush(5000, Tag),
        %% Both windows were delivered before the call returned.
        _ = collect_payload_with_key(<<"wait-deferred-1">>, 0),
        _ = collect_payload_with_key(<<"wait-deferred-2">>, 0)
    after
        stop_controlled(Tag)
    end.

%% A flush during an open window, with no events after that window started,
%% waits for that window. The flush it defers finds nothing to send when the
%% window closes, so no other window opens.
flush_with_a_timeout_during_an_open_window_waits_for_that_window(_) ->
    Tag = wait_open_window,
    ServerName = list_to_atom("ldclient_event_server_" ++ atom_to_list(Tag)),
    Keys = [<<"wait-open-1">>, <<"wait-open-2">>, <<"wait-open-3">>],
    Self = self(),
    true = register(ldclient_test_events, self()),
    %% Each send waits at the gate until the test releases it.
    ok = start_controlled(Tag, #{gate_keys => Keys}, #{events_batch_size => 1}),
    try
        [ok = ldclient_event_server:add_event(Tag, identify_event(K), #{}) || K <- Keys],
        ok = ldclient:flush(async, Tag),
        First = ldclient_event_dispatch_controlled:await_gate(Tag),
        %% The first event is in flight. The other two wait in the open window.
        #{flushing := true, event_count := 2} = sys:get_state(ServerName),

        %% Wait during the open window.
        _Caller = spawn_link(fun() -> Self ! {flush_result, ldclient:flush(5000, Tag)} end),
        ok = wait_until(fun() -> waiter_count(ServerName) =:= 1 end, 100),
        %% Release the sends one at a time. The caller waits until the last
        %% event of the window is delivered.
        ok = ldclient_event_dispatch_controlled:release(First),
        lists:foreach(fun(_) ->
            Gate = ldclient_event_dispatch_controlled:await_gate(Tag),
            1 = waiter_count(ServerName),
            ok = ldclient_event_dispatch_controlled:release(Gate)
        end, tl(Keys)),
        %% The call returns ok after the whole window was delivered.
        receive
            {flush_result, Result} -> ok = Result
        after 2000 ->
            ct:fail("The wait did not end when the window was delivered")
        end,
        [_ = collect_payload_with_key(K, 0) || K <- Keys],
        #{window_id := 1} = sys:get_state(ServerName)
    after
        stop_controlled(Tag)
    end.

%% Evaluations counted while every worker is busy go out in the next window,
%% as a summary. A flush with a timeout waits for that summary too.
flush_with_a_timeout_waits_for_the_summary_of_later_evaluations(_) ->
    Tag = wait_summary,
    true = register(ldclient_test_events, self()),
    ok = start_controlled(Tag, #{send_delay_ms => 200}),
    try
        Context = ldclient_context:new(<<"wait-summary">>),
        ok = ldclient_event_server:add_event(Tag, ldclient_event:new_identify(Context), #{}),
        ok = ldclient:flush(async, Tag),
        %% The context is known and the flag does not track events, so the
        %% evaluation only adds to the summary.
        {_Key, _Json, FlagMap} = ldclient_test_utils:get_simple_flag(),
        Flag = ldclient_flag:new(FlagMap#{<<"trackEvents">> => false}),
        Eval = ldclient_event:new_flag_eval(5, <<"v">>, <<"d">>, Context, target_match, Flag),
        ok = ldclient_event_server:add_event(Tag, Eval, #{}),

        %% Wait while the only worker sends the identify event.
        ok = ldclient:flush(5000, Tag),
        %% The identify event and then the summary were sent before the call
        %% returned.
        _ = collect_payload_with_key(<<"wait-summary">>, 0),
        receive
            {EventsBin, _PayloadId} when is_binary(EventsBin) ->
                [#{<<"kind">> := <<"summary">>}] = jsx:decode(EventsBin, [return_maps])
        after 0 ->
            ct:fail("The summary was not sent before the call returned")
        end
    after
        stop_controlled(Tag)
    end.

%% A flush with a timeout waits for an earlier window that is in flight on
%% another worker, also when a later window is delivered first.
flush_with_a_timeout_waits_for_an_earlier_window_on_another_worker(_) ->
    Tag = wait_two_workers,
    ServerName = list_to_atom("ldclient_event_server_" ++ atom_to_list(Tag)),
    Self = self(),
    true = register(ldclient_test_events, self()),
    ok = start_controlled(Tag, #{gate_keys => [<<"wait-slow">>]}, #{events_flush_workers => 2}),
    try
        ok = ldclient_event_server:add_event(Tag, identify_event(<<"wait-slow">>), #{}),
        ok = ldclient:flush(async, Tag),
        %% The send of the first window waits at the gate.
        Gate = ldclient_event_dispatch_controlled:await_gate(Tag),
        %% A first caller waits for the first window.
        _First = spawn_link(fun() -> Self ! {first_result, ldclient:flush(5000, Tag)} end),
        ok = wait_until(fun() -> waiter_count(ServerName) =:= 1 end, 100),
        %% A second caller opens a second window on the other worker.
        ok = ldclient_event_server:add_event(Tag, identify_event(<<"wait-fast">>), #{}),
        _Second = spawn_link(fun() -> Self ! {second_result, ldclient:flush(5000, Tag)} end),
        %% The second window is delivered first, and its worker is free again.
        _ = collect_payload_with_key(<<"wait-fast">>, 2000),
        ok = wait_until(fun() -> map_size(maps:get(busy_workers, sys:get_state(ServerName))) =:= 1 end, 100),
        %% Both callers still wait, because the first window is in flight.
        2 = waiter_count(ServerName),

        ok = ldclient_event_dispatch_controlled:release(Gate),
        receive
            {first_result, FirstResult} -> ok = FirstResult
        after 2000 ->
            ct:fail("The first caller did not get its reply")
        end,
        %% The first window was delivered before the first caller got its reply.
        _ = collect_payload_with_key(<<"wait-slow">>, 0),
        receive
            {second_result, SecondResult} -> ok = SecondResult
        after 2000 ->
            ct:fail("The second caller did not get its reply")
        end
    after
        stop_controlled(Tag)
    end.

%% A flush with a timeout returns when its own window and the earlier windows
%% are delivered. A later window that is still in flight does not delay it.
flush_with_a_timeout_does_not_wait_for_a_later_window(_) ->
    Tag = wait_later,
    ServerName = list_to_atom("ldclient_event_server_" ++ atom_to_list(Tag)),
    Self = self(),
    true = register(ldclient_test_events, self()),
    Settings = #{gate_keys => [<<"wait-later-1">>], key_delays_ms => #{<<"wait-later-2">> => 60000}},
    ok = start_controlled(Tag, Settings, #{events_flush_workers => 2}),
    try
        ok = ldclient_event_server:add_event(Tag, identify_event(<<"wait-later-1">>), #{}),
        ok = ldclient:flush(async, Tag),
        %% The send of the first window waits at the gate.
        Gate = ldclient_event_dispatch_controlled:await_gate(Tag),
        _First = spawn_link(fun() -> Self ! {first_result, ldclient:flush(5000, Tag)} end),
        ok = wait_until(fun() -> waiter_count(ServerName) =:= 1 end, 100),
        %% Open a second window on the other worker, and wait for it in a second
        %% caller. Its delivery does not end during the test.
        ok = ldclient_event_server:add_event(Tag, identify_event(<<"wait-later-2">>), #{}),
        ok = ldclient:flush(async, Tag),
        _Second = spawn_link(fun() -> Self ! {second_result, ldclient:flush(30000, Tag)} end),
        ok = wait_until(fun() -> maps:is_key(2, maps:get(waiters, sys:get_state(ServerName))) end, 100),

        %% The first caller gets its reply when the first window is delivered.
        ok = ldclient_event_dispatch_controlled:release(Gate),
        receive
            {first_result, Result} -> ok = Result
        after 3000 ->
            ct:fail("The first caller did not get its reply")
        end,
        _ = collect_payload_with_key(<<"wait-later-1">>, 0),
        %% The second caller still waits.
        1 = waiter_count(ServerName)
    after
        stop_controlled(Tag)
    end.

%% An event that waits in an open window while no worker is alive is not
%% delivered yet, so a flush with a timeout waits for it.
flush_with_a_timeout_waits_for_an_open_window_without_a_worker(_) ->
    Tag = wait_open_no_worker,
    ServerName = list_to_atom("ldclient_event_server_" ++ atom_to_list(Tag)),
    Self = self(),
    true = register(ldclient_test_events, self()),
    %% No housekeeping tick during the test, so no worker starts on its own.
    Extra = #{events_batch_size => 1, events_housekeeping_interval_ms => 60000},
    ok = start_controlled(Tag, #{send_delay_ms => 60000}, Extra),
    try
        ok = ldclient_event_server:add_event(Tag, identify_event(<<"wait-open-dropped">>), #{}),
        ok = ldclient_event_server:add_event(Tag, identify_event(<<"wait-open-left">>), #{}),
        ok = ldclient:flush(async, Tag),
        %% Stop the worker of the first event two times, so that the event is
        %% dropped. No new worker can start after the second time.
        [First] = maps:keys(maps:get(busy_workers, sys:get_state(ServerName))),
        exit(First, kill),
        ok = wait_until(fun() -> not maps:is_key(First, maps:get(busy_workers, sys:get_state(ServerName))) end, 100),
        [Second] = maps:keys(maps:get(busy_workers, sys:get_state(ServerName))),
        ok = ldclient_event_dispatch_controlled:set(Tag, init_fail, true),
        exit(Second, kill),
        ok = wait_until(fun() -> maps:get(busy_workers, sys:get_state(ServerName)) =:= #{} end, 100),
        %% The second event waits in the open window.
        #{flushing := true, event_count := 1, retry_batches := []} = sys:get_state(ServerName),

        _Caller = spawn_link(fun() -> Self ! {flush_result, ldclient:flush(30000, Tag)} end),
        %% The caller waits.
        ok = wait_until(fun() -> waiter_count(ServerName) =:= 1 end, 100),
        %% Let a new worker start and send without delay. A flush starts it.
        ok = ldclient_event_dispatch_controlled:set(Tag, send_delay_ms, 0),
        ok = ldclient_event_dispatch_controlled:set(Tag, init_fail, false),
        ok = ldclient:flush(async, Tag),
        %% The caller gets its reply after the second event is sent.
        receive
            {flush_result, Result} -> ok = Result
        after 3000 ->
            ct:fail("The wait did not end when the event was sent")
        end,
        _ = collect_payload_with_key(<<"wait-open-left">>, 0)
    after
        stop_controlled(Tag)
    end.

%% The event server forgets a caller whose timeout expired, before the
%% delivery that the caller waited for is complete.
callers_that_stopped_waiting_are_forgotten(_) ->
    Tag = wait_expired,
    ServerName = list_to_atom("ldclient_event_server_" ++ atom_to_list(Tag)),
    true = register(ldclient_test_events, self()),
    ok = start_controlled(Tag, #{send_delay_ms => 60000}, #{events_housekeeping_interval_ms => 20}),
    try
        ok = ldclient_event_server:add_event(Tag, identify_event(<<"wait-expired">>), #{}),
        {error, timeout} = ldclient:flush(50, Tag),
        %% Let housekeeping run.
        ok = wait_until(fun() -> waiter_count(ServerName) =:= 0 end, 100),
        %% The waiter is gone while its batch is still in flight.
        #{busy_workers := Busy} = sys:get_state(ServerName),
        1 = map_size(Busy)
    after
        stop_controlled(Tag)
    end.

%% A request that arrives after its caller stopped waiting starts the flush,
%% but the event server does not keep the caller.
callers_that_stopped_waiting_before_the_request_arrived_are_not_kept(_) ->
    Tag = wait_arrived_late,
    ServerName = list_to_atom("ldclient_event_server_" ++ atom_to_list(Tag)),
    true = register(ldclient_test_events, self()),
    ok = start_controlled(Tag, #{send_delay_ms => 60000}, #{events_housekeeping_interval_ms => 60000}),
    try
        ok = ldclient_event_server:add_event(Tag, identify_event(<<"wait-arrived-late">>), #{}),
        ok = sys:suspend(ServerName),
        try
            %% The timeout expires while the event server takes no messages.
            {error, timeout} = ldclient:flush(50, Tag)
        after
            ok = sys:resume(ServerName)
        end,
        %% The request started a flush, and no caller is kept for it.
        #{busy_workers := Busy} = sys:get_state(ServerName),
        1 = map_size(Busy),
        0 = waiter_count(ServerName)
    after
        stop_controlled(Tag)
    end.

%% The wait is limited: the timeout must be an integer number of milliseconds
%% from 1 to 4294967295, the largest timeout that receive accepts.
flush_rejects_a_timeout_outside_its_range(_) ->
    Rejected = [0, -1, 1.5, infinity, sync, 16#100000000],
    [{'EXIT', {function_clause, _}} = (catch ldclient:flush(Wait, defaults)) || Wait <- Rejected],
    {'EXIT', {function_clause, _}} = (catch ldclient:flush(infinity)),
    %% The largest timeout is accepted.
    Tag = wait_largest,
    ok = start_controlled(Tag, #{}),
    try
        ok = ldclient:flush(16#FFFFFFFF, Tag)
    after
        stop_controlled(Tag)
    end.

%% An async flush is a cast, so it returns while the event server takes no
%% messages. It is admitted like an event: it counts as a queued cast, and it
%% is discarded, without counting as a shed event, when the queue is at its
%% bound.
async_flush_does_not_wait_for_the_event_server(_) ->
    Tag = async_cast,
    ServerName = list_to_atom("ldclient_event_server_" ++ atom_to_list(Tag)),
    ok = start_controlled(Tag, #{}, #{events_inbox_capacity => 2, events_housekeeping_interval_ms => 60000}),
    {Ref, 2} = persistent_term:get({ldclient_event_server_counters, Tag}),
    ok = sys:suspend(ServerName),
    try
        %% Request three flushes from a server that takes no messages.
        [ok = ldclient:flush(async, Tag) || _ <- lists:seq(1, 3)],
        %% Two requests are queued. The third found the queue at its bound.
        {message_queue_len, 2} = process_info(whereis(ServerName), message_queue_len),
        2 = counters:get(Ref, 1),
        0 = counters:get(Ref, 2)
    after
        ok = sys:resume(ServerName),
        stop_controlled(Tag)
    end.

%% A telemetry handler of an event that the event server emits runs in the
%% event server. A flush with a timeout from there exits with calling_self.
flush_with_a_timeout_from_the_event_server_exits(_) ->
    Tag = wait_self,
    HandlerId = {?MODULE, flush_with_a_timeout_from_the_event_server_exits, self()},
    Self = self(),
    ok = telemetry:attach(
        HandlerId,
        [ldclient, events, flush_skipped],
        fun
            (_Event, _Measurements, #{tag := T}, _Config) when T =:= Tag ->
                Self ! {handler_result, (catch ldclient:flush(1000, Tag))};
            (_Event, _Measurements, _Metadata, _Config) ->
                ok
        end,
        undefined
    ),
    true = register(ldclient_test_events, self()),
    ok = start_controlled(Tag, #{gate_keys => [<<"wait-self-1">>]}),
    try
        ok = ldclient_event_server:add_event(Tag, identify_event(<<"wait-self-1">>), #{}),
        ok = ldclient:flush(async, Tag),
        %% The first send waits at the gate until the instance stops, so the
        %% only worker stays busy.
        _ = ldclient_event_dispatch_controlled:await_gate(Tag),
        ok = ldclient_event_server:add_event(Tag, identify_event(<<"wait-self-2">>), #{}),
        %% The only worker is busy, so this flush is deferred and the handler runs.
        ok = ldclient:flush(async, Tag),
        %% The call in the handler exits instead of returning.
        receive
            {handler_result, {'EXIT', {calling_self, _}}} -> ok;
            {handler_result, Other} -> ct:fail("Expected calling_self, got ~p", [Other])
        after 2000 ->
            ct:fail("The flush_skipped handler did not run")
        end
    after
        telemetry:detach(HandlerId),
        stop_controlled(Tag)
    end.

%%====================================================================
%% Helpers
%%====================================================================

%% Start an instance with one worker and a dispatcher that the test controls.
start_controlled(Tag, Settings) ->
    start_controlled(Tag, Settings, #{}).

start_controlled(Tag, Settings, Extra) ->
    ok = ldclient_events_dispatcher_mock:add(Tag, ldclient_event_dispatch_controlled),
    ok = ldclient_event_dispatch_controlled:reset(Tag),
    maps:foreach(fun(Key, Value) -> ok = ldclient_event_dispatch_controlled:set(Tag, Key, Value) end, Settings),
    ldclient:start_instance("", Tag, instance_options(Extra)).

stop_controlled(Tag) ->
    _ = (catch ldclient:stop_instance(Tag)),
    ok = ldclient_event_dispatch_controlled:reset(Tag).

%% The number of callers that wait for a flush.
waiter_count(ServerName) ->
    #{waiters := Waiters} = sys:get_state(ServerName),
    lists:sum([length(Callers) || Callers <- maps:values(Waiters)]).

%% A hibernated gen_server waits in erlang:hibernate/3 on OTP 27 and in
%% gen_server:loop_hibernate/4 on OTP 28 and later.
wait_until_hibernated(Pid, 0) ->
    ct:fail("Worker did not hibernate: ~p", [erlang:process_info(Pid, current_function)]);
wait_until_hibernated(Pid, Retries) ->
    case erlang:process_info(Pid, current_function) of
        {current_function, F} when F =:= {erlang, hibernate, 3};
                                   F =:= {gen_server, loop_hibernate, 4} ->
            ok;
        _ ->
            timer:sleep(50),
            wait_until_hibernated(Pid, Retries - 1)
    end.

%% logger handler callback: forward every log event to the test process.
log(LogEvent, #{config := #{pid := Pid}}) ->
    Pid ! {log_event, LogEvent},
    ok.

collect_log_events(QuietMs) ->
    collect_log_events(QuietMs, []).

collect_log_events(QuietMs, Acc) ->
    receive
        {log_event, LogEvent} -> collect_log_events(QuietMs, [LogEvent | Acc])
    after QuietMs ->
        lists:reverse(Acc)
    end.

contains(Term, String) ->
    string:find(lists:flatten(io_lib:format("~p", [Term])), String) =/= nomatch.

attach_send_errors(HandlerId) ->
    Self = self(),
    telemetry:attach(
        HandlerId,
        [ldclient, events, send_error],
        fun(_Event, Measurements, Metadata, _Config) ->
            Self ! {send_error, Measurements, Metadata}
        end,
        undefined
    ).

receive_send_error(Tag, Type) ->
    receive
        {send_error, _, #{tag := Tag, type := Type}} -> ok
    after 3000 ->
        ct:fail("Expected a send_error telemetry event of type ~p", [Type])
    end.

identify_event(Key) ->
    ldclient_event:new_identify(ldclient_context:new(Key)).

wait_for_event_count(Tag, Expected) ->
    ServerName = list_to_atom("ldclient_event_server_" ++ atom_to_list(Tag)),
    wait_for_event_count(ServerName, Expected, 50).

wait_for_event_count(_ServerName, _Expected, 0) ->
    ct:fail("Event server did not buffer the expected event");
wait_for_event_count(ServerName, Expected, Retries) ->
    case sys:get_state(ServerName) of
        #{event_count := Count} when Count >= Expected ->
            ok;
        _ ->
            timer:sleep(10),
            wait_for_event_count(ServerName, Expected, Retries - 1)
    end.

wait_until_flushing(Tag) ->
    ServerName = list_to_atom("ldclient_event_server_" ++ atom_to_list(Tag)),
    wait_until_flushing(ServerName, 200).

wait_until_flushing(_ServerName, 0) ->
    ct:fail("Event server never entered a flush window");
wait_until_flushing(ServerName, Retries) ->
    case sys:get_state(ServerName) of
        #{flushing := true} ->
            ok;
        _ ->
            timer:sleep(5),
            wait_until_flushing(ServerName, Retries - 1)
    end.

wait_for_worker_count(_SupName, _Expected, 0) ->
    ct:fail("Worker pool did not reach the expected size");
wait_for_worker_count(SupName, Expected, Retries) ->
    case length(supervisor:which_children(SupName)) of
        Expected ->
            ok;
        _ ->
            timer:sleep(10),
            wait_for_worker_count(SupName, Expected, Retries - 1)
    end.

register_event_forwarding_process() ->
    TestPid = self(),
    ErPid = spawn(fun() -> receive ErEvents -> TestPid ! ErEvents end end),
    true = register(ldclient_test_events, ErPid).

register_collector() ->
    TestPid = self(),
    _ = catch unregister(ldclient_test_events),
    Collector = spawn(fun() -> collector_loop(TestPid) end),
    true = register(ldclient_test_events, Collector).

collector_loop(TestPid) ->
    receive
        Msg ->
            TestPid ! Msg,
            collector_loop(TestPid)
    end.

collect_payloads(Count) ->
    collect_payloads(Count, []).

collect_payloads(0, Acc) ->
    Acc;
collect_payloads(Count, Acc) ->
    receive
        {EventsBin, _PayloadId} when is_binary(EventsBin) ->
            collect_payloads(Count - 1, [jsx:decode(EventsBin, [return_maps])|Acc])
    after 2000 ->
        ct:fail("Did not receive ~b payloads", [Count])
    end.

%% Wait for a payload containing an event for `Key', ignoring payloads from
%% other instances/tests.
collect_payload_with_key(Key, Timeout) ->
    Deadline = erlang:monotonic_time(millisecond) + Timeout,
    collect_payload_with_key(Key, Deadline, Timeout).

collect_payload_with_key(Key, Deadline, Timeout) ->
    Remaining = max(0, Deadline - erlang:monotonic_time(millisecond)),
    receive
        {EventsBin, _PayloadId} when is_binary(EventsBin) ->
            Payload = jsx:decode(EventsBin, [return_maps]),
            case lists:any(fun(E) -> event_context_key(E) =:= Key end, Payload) of
                true -> Payload;
                false -> collect_payload_with_key(Key, Deadline, Timeout)
            end
    after Remaining ->
        ct:fail("Did not receive a payload for key ~p within ~bms", [Key, Timeout])
    end.

%% Like collect_payload_with_key/2 but also returns the payload id.
collect_payload_and_id_with_key(Key, Timeout) ->
    Deadline = erlang:monotonic_time(millisecond) + Timeout,
    collect_payload_and_id_with_key(Key, Deadline, Timeout).

collect_payload_and_id_with_key(Key, Deadline, Timeout) ->
    Remaining = max(0, Deadline - erlang:monotonic_time(millisecond)),
    receive
        {EventsBin, PayloadId} when is_binary(EventsBin) ->
            Payload = jsx:decode(EventsBin, [return_maps]),
            case lists:any(fun(E) -> event_context_key(E) =:= Key end, Payload) of
                true -> {Payload, PayloadId};
                false -> collect_payload_and_id_with_key(Key, Deadline, Timeout)
            end
    after Remaining ->
        ct:fail("Did not receive a payload for key ~p within ~bms", [Key, Timeout])
    end.

wait_for_no_event(Key, Timeout) ->
    Deadline = erlang:monotonic_time(millisecond) + Timeout,
    wait_for_no_event_loop(Key, Deadline).

wait_for_no_event_loop(Key, Deadline) ->
    Remaining = max(0, Deadline - erlang:monotonic_time(millisecond)),
    receive
        {EventsBin, _PayloadId} when is_binary(EventsBin) ->
            Payload = jsx:decode(EventsBin, [return_maps]),
            case lists:any(fun(E) -> event_context_key(E) =:= Key end, Payload) of
                true -> ct:fail("Event ~p was retried", [Key]);
                false -> wait_for_no_event_loop(Key, Deadline)
            end
    after Remaining ->
        ok
    end.

event_context_key(#{<<"context">> := #{<<"key">> := Key}}) -> Key;
event_context_key(_) -> undefined.

receive_events() ->
    receive
        {EventsReceived, PayloadIdReceived} ->
            ActualEvents = jsx:decode(EventsReceived, [return_maps]),
            {ActualEvents, PayloadIdReceived}
    after 2000 ->
        ct:fail("Did not receive events")
    end.

instance_options(Extra) ->
    maps:merge(#{
        stream => false,
        polling_update_requestor => ldclient_update_requestor_test,
        events_capacity => 100,
        events_inbox_capacity => 1000,
        events_flush_interval => 60000,
        events_flush_workers => 1
    }, Extra).

wait_for_counters(_Key, 0) ->
    ct:fail("The event server did not publish its counters");
wait_for_counters(Key, Retries) ->
    case persistent_term:get(Key, undefined) of
        undefined -> timer:sleep(10), wait_for_counters(Key, Retries - 1);
        Counters -> Counters
    end.

wait_new_pid(_Name, _Old, 0) ->
    ct:fail("The event server was not restarted");
wait_new_pid(Name, Old, Retries) ->
    case whereis(Name) of
        Pid when is_pid(Pid), Pid =/= Old -> Pid;
        _ -> timer:sleep(10), wait_new_pid(Name, Old, Retries - 1)
    end.

wait_until(_Fun, 0) ->
    ct:fail("Condition not met in time");
wait_until(Fun, Retries) ->
    case Fun() of
        true -> ok;
        false -> timer:sleep(10), wait_until(Fun, Retries - 1)
    end.

live_sampler(SupName, MaxLive, Parent) ->
    receive
        {stop, From} -> From ! {live, MaxLive}
    after 5 ->
        Live = proplists:get_value(active, supervisor:count_children(SupName)),
        live_sampler(SupName, max(MaxLive, Live), Parent)
    end.
