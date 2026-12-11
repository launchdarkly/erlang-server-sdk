%%-------------------------------------------------------------------
%% @doc Event server
%% @private
%% @end
%%-------------------------------------------------------------------
-module(ldclient_event_server).

-include_lib("kernel/include/logger.hrl").

-behaviour(gen_server).

%% Supervision
-export([start_link/1, init/1]).

%% Behavior callbacks
-export([code_change/3, handle_call/3, handle_cast/2, handle_info/2, terminate/2, format_status/1]).

%% API
-export([add_event/3, flush/1, flush_and_wait/2]).

-type state() :: #{
    tag := atom(),
    buffer := ldclient_event_buffer:buffer(),
    event_count := non_neg_integer(),
    counters_ref := counters:counters_ref(),
    summary_event := summary_event(),
    pending_summaries := [summary_event()],
    capacity := pos_integer(),
    inbox_capacity := pos_integer(),
    batch_size := pos_integer(),
    flush_interval := pos_integer(),
    timer_ref := reference(),
    flushing := boolean(),
    flush_remaining := non_neg_integer(),
    deferred_flush := boolean(),
    window_id := window_id(),
    waiters := #{window_id() => [waiter()]},
    dropped := non_neg_integer(),
    idle_workers := [pid()],
    busy_workers := #{pid() => in_flight()},
    retry_batches := [{[ldclient_event:event()], summary_event() | undefined, uuid:uuid(), window_id()}],
    pool_size := pos_integer(),
    housekeeping_interval_ms := pos_integer(),
    housekeeping_timer_ref := reference(),
    worker_monitors := #{reference() => pid()},
    offline := boolean(),
    send_events := boolean(),
    context_cache := ldclient_context_cache:cache(),
    context_keys_capacity := pos_integer()
}.

%% A batch handed to a worker, kept until the worker reports back so that it can
%% be re-dispatched once if the worker exits mid-send. The payload id travels with
%% it so a re-dispatch reuses the same `X-LaunchDarkly-Payload-ID' and the
%% service can deduplicate a request that was in fact delivered. `Attempt' is 0
%% while the batch may still be sent twice, and 1 once its second attempt has
%% started: the worker is retrying it, or it was re-dispatched after a worker
%% exit. A batch at attempt 1 whose worker exits is dropped. `WindowId' is the
%% flush window that the batch belongs to.
-type in_flight() :: {[ldclient_event:event()], summary_event() | undefined, Attempt :: 0 | 1, uuid:uuid(), window_id()}.

%% Flush windows are numbered from 1 in the order they open. 0 means that no
%% window has opened yet.
-type window_id() :: non_neg_integer().

%% A caller of `flush_and_wait/2', kept under the window that it waits for. It
%% gets its reply when that window is closed and no batch of that window, or
%% of an earlier window, is still to be delivered. `Deadline' is the monotonic
%% time in milliseconds at which the caller stops waiting.
-type waiter() :: {From :: gen_server:from(), Deadline :: integer()}.

-type summary_event() :: #{} | #{
    counters := counters(),
    start_date := non_neg_integer(),
    end_date := non_neg_integer(),
    context_kinds := #{
        flag_key := [ldclient_context:kind_value()]
    }
}.

-type counters() :: #{
    counter_key() => counter_value()
}.

-type counter_key() :: #{
    key := ldclient_flag:key(),
    variation := non_neg_integer(),
    version := non_neg_integer()
}.

-type counter_value() :: #{
    count := non_neg_integer(),
    flag_value := ldclient_eval:result_value(),
    flag_default := term()
}.

-type options() :: #{
    include_reasons => boolean()
}.

-export_type([summary_event/0]).
-export_type([counters/0]).
-export_type([counter_key/0]).
-export_type([counter_value/0]).

%% Key used to publish the caller-side admission counters for a tag. Callers
%% read them without a message to the event server, so that load can be shed
%% before the server's mailbox grows.
-define(COUNTERS_KEY, ldclient_event_server_counters).
%% Counter slots: casts queued in the mailbox, and events the callers shed
%% (discarded without casting them) since the last report.
-define(INFLIGHT, 1).
-define(SHED, 2).
-define(COUNTER_SLOTS, 2).

%%===================================================================
%% API
%%===================================================================

%% @doc Add an event to the buffer
%%
%% Events are not sent immediately. They are kept in buffer up to configured
%% size and flushed at configured interval.
%%
%% This call never blocks the caller: the event is cast to the event server.
%% Admission is decided from a shared counter published by the event server,
%% the number of casts still queued in its mailbox. Every kind of event is shed
%% once the queued casts reach the inbox bound (`events_capacity'), i.e. the
%% event server is already a full buffer behind; this bounds its mailbox, as
%% the input queue of the other SDKs does. Below that bound every event reaches
%% the event server, so every evaluation is counted in the summary even while
%% full-fidelity events are dropped at `events_capacity'.
%%
%% A shed event is counted in the shared counters and reported by the event
%% server with the next flush, as `[ldclient, events, shed]', so that nothing
%% but a counter increment runs on the caller's side while the pipeline is
%% overloaded.
%% @end
-spec add_event(Tag :: atom(), Event :: ldclient_event:event(), Options :: options()) ->
    ok.
add_event(Tag, #{type := _} = Event, Options) when is_atom(Tag) ->
    case admit(Tag) of
        {ok, undefined} ->
            cast_event(Tag, Event, Options);
        {ok, Ref} ->
            counters:add(Ref, ?INFLIGHT, 1),
            cast_event(Tag, Event, Options);
        {shed, Ref} ->
            counters:add(Ref, ?SHED, 1)
    end.

-spec cast_event(Tag :: atom(), Event :: ldclient_event:event(), Options :: options()) -> ok.
cast_event(Tag, Event, Options) ->
    ServerName = get_local_reg_name(Tag),
    gen_server:cast(ServerName, {add_event, Event, Tag, Options}).

%% @doc Request a flush of the buffered events, and do not wait.
%%
%% The request is a cast, so this call never blocks the caller. The request
%% goes through the same admission as an event. When the queued casts reach the
%% inbox bound, the request is discarded and the next scheduled flush sends the
%% events, as in the Go and Java SDKs. A discarded request is not counted as a
%% shed event. A cast from a caller arrives after the events that the same
%% caller added before, so the flush includes those events.
%% @end
-spec flush(Tag :: atom()) -> ok.
flush(Tag) when is_atom(Tag) ->
    case admit(Tag) of
        {ok, undefined} ->
            cast_flush(Tag);
        {ok, Ref} ->
            counters:add(Ref, ?INFLIGHT, 1),
            cast_flush(Tag);
        {shed, _Ref} ->
            ok
    end.

-spec cast_flush(Tag :: atom()) -> ok.
cast_flush(Tag) ->
    gen_server:cast(get_local_reg_name(Tag), {flush, Tag}).

%% @doc Flush the buffered events, and wait until their delivery is complete.
%%
%% The delivery is complete when each batch with events that were buffered
%% before the call is delivered, or dropped after its last attempt. The
%% function then returns `ok'. If `Timeout' milliseconds pass first, it returns
%% `{error, timeout}' and the delivery continues.
%%
%% The caller's own call timeout limits the wait, so a stalled or crashed
%% worker cannot keep the caller waiting longer. Only this server keeps the
%% caller's reply address, so the caller monitors the only process that can
%% fail to reply. If this server is not running, stops or crashes, the function
%% returns `ok', because the server then holds no events. A call from this
%% server's own process exits with `calling_self'. `Timeout' is at most
%% 4294967295, the largest timeout that `receive' accepts.
%% @end
-spec flush_and_wait(Tag :: atom(), Timeout :: 1..4294967295) -> ok | {error, timeout}.
flush_and_wait(Tag, Timeout) when is_atom(Tag), is_integer(Timeout), Timeout > 0, Timeout =< 16#FFFFFFFF ->
    Deadline = erlang:monotonic_time(millisecond) + Timeout,
    try
        gen_server:call(get_local_reg_name(Tag), {flush_and_wait, Deadline}, Timeout)
    catch
        exit:{timeout, {gen_server, call, _}} ->
            {error, timeout};
        exit:{Reason, {gen_server, call, _}} when Reason =/= calling_self ->
            ok
    end.

%%===================================================================
%% Supervision
%%===================================================================

%% @doc Starts the server
%%
%% @end
-spec start_link(Tag :: atom()) ->
    {ok, Pid :: pid()} | ignore | {error, Reason :: term()}.
start_link(Tag) ->
    ServerName = get_local_reg_name(Tag),
    ?LOG_INFO("Starting event storage server for ~p with name ~p", [Tag, ServerName], #{domain => [ldclient]}),
    gen_server:start_link({local, ServerName}, ?MODULE, [Tag], []).

-spec init(Args :: term()) ->
    {ok, State :: state()} | {ok, State :: state(), timeout() | hibernate} |
    {stop, Reason :: term()} | ignore.
init([Tag]) ->
    FlushInterval = ldclient_config:get_value(Tag, events_flush_interval),
    Capacity = ldclient_config:get_value(Tag, events_capacity),
    InboxCapacity = ldclient_config:get_value(Tag, events_inbox_capacity),
    BatchSize = ldclient_config:get_value(Tag, events_batch_size),
    PoolSize = ldclient_config:get_value(Tag, events_flush_workers),
    HousekeepingInterval = ldclient_config:get_value(Tag, events_housekeeping_interval_ms),
    TimerRef = erlang:send_after(FlushInterval, self(), {flush, Tag}),
    OfflineMode = ldclient:is_offline(Tag),
    SendEvents = ldclient_config:get_value(Tag, send_events),
    Buffer = ldclient_event_buffer:new(),
    _ = ets:new(
        ldclient_event_process_server:ets_table_name(Tag),
        [set, named_table, public, {read_concurrency, true}]
    ),
    CountersRef = counters_ref(Tag, InboxCapacity),
    % Need to trap exit so supervisor:terminate_child calls terminate callback
    process_flag(trap_exit, true),
    State = #{
        tag => Tag,
        buffer => Buffer,
        event_count => 0,
        counters_ref => CountersRef,
        summary_event => #{},
        pending_summaries => [],
        capacity => Capacity,
        inbox_capacity => InboxCapacity,
        batch_size => BatchSize,
        flush_interval => FlushInterval,
        timer_ref => TimerRef,
        flushing => false,
        flush_remaining => 0,
        deferred_flush => false,
        window_id => 0,
        waiters => #{},
        dropped => 0,
        idle_workers => [],
        busy_workers => #{},
        retry_batches => [],
        pool_size => PoolSize,
        housekeeping_interval_ms => HousekeepingInterval,
        housekeeping_timer_ref => erlang:send_after(HousekeepingInterval, self(), housekeeping),
        worker_monitors => #{},
        offline => OfflineMode,
        send_events => SendEvents,
        %% Seen-context set for index-event dedup: ETS owned by this process, no
        %% message round trip per event.
        context_cache => ldclient_context_cache:new(),
        context_keys_capacity => ldclient_config:get_value(Tag, context_keys_capacity)
    },
    %% The server is registered before `init/1' runs and callers admit without
    %% counting while no counters are published, so publish them first, with
    %% the gate closed: callers shed for the few milliseconds the pool takes to
    %% start instead of filling the mailbox uncounted (`counters_ref/3'). The
    %% forced resync below opens the gate once there is a worker to deliver to.
    %% Any workers left over from a previous incarnation are stale.
    ok = ldclient_event_worker_sup:stop_all(Tag),
    InitialState = start_workers(State, PoolSize),
    case maps:get(idle_workers, InitialState) of
        [] ->
            %% Without a single reporter nothing would ever be sent; fail loudly
            %% instead of accepting events into a pool that cannot deliver them.
            _ = ldclient_event_buffer:delete(Buffer),
            %% Drops counted while this attempt ran would otherwise vanish with
            %% the counters.
            _ = report_dropped(State),
            _ = erase_counters(State),
            _ = stop_dispatcher(Tag),
            {stop, {event_workers_unavailable, Tag}};
        _ ->
            %% Casts that arrived before the counters were published were not
            %% counted; start from the real mailbox length.
            _ = resync_inflight(InitialState, force),
            ok = emit_pool_size(InitialState, initial),
            {ok, InitialState}
    end.

%%===================================================================
%% Behavior callbacks
%%===================================================================

-type from() :: {pid(), term()}.
-spec handle_call(Request :: term(), From :: from(), State :: state()) ->
    {reply, Reply :: term(), NewState :: state()} |
    {noreply, NewState :: state()} |
    {stop, normal, {error, atom(), term()}, state()}.
handle_call(_Request, _From, #{offline := true} = State) ->
    {reply, ok, State};
handle_call(_Request, _From, #{send_events := false} = State) ->
    {reply, ok, State};
handle_call({flush_and_wait, Deadline}, From, State) ->
    State1 = start_flush(State, explicit),
    case Deadline > erlang:monotonic_time(millisecond) of
        true ->
            %% The reply is sent from `settle_waiters/1', now if nothing is left
            %% to deliver, or when the last batch that the caller waits for is
            %% resolved.
            {noreply, settle_waiters(add_waiter(target_window(State1), From, Deadline, State1))};
        false ->
            %% The caller stopped waiting before the request arrived. The
            %% caller discards a late reply, so do not add it as a waiter.
            {noreply, State1}
    end;
handle_call(_Request, _From, State) ->
    {reply, ok, State}.

handle_cast({add_event, _Event, _Tag, _Options} = Msg, State) ->
    %% One queued cast has been taken off the mailbox.
    ok = dequeued(State),
    handle_add_event(Msg, State);
handle_cast({flush, _Tag}, State) ->
    ok = dequeued(State),
    handle_flush(State);
handle_cast(_Request, State) ->
    {noreply, State}.

-spec handle_flush(state()) -> {noreply, state()}.
handle_flush(#{offline := true} = State) ->
    {noreply, State};
handle_flush(#{send_events := false} = State) ->
    {noreply, State};
handle_flush(State) ->
    {noreply, start_flush(State, explicit)}.

-spec handle_add_event(term(), state()) -> {noreply, state()}.
handle_add_event(_Msg, #{offline := true} = State) ->
    {noreply, State};
handle_add_event(_Msg, #{send_events := false} = State) ->
    {noreply, State};
handle_add_event({add_event, Event, Tag, Options}, #{buffer := Buffer, event_count := Count, summary_event := SummaryEvent, capacity := Capacity, dropped := Dropped, context_cache := Cache, context_keys_capacity := KeysCapacity} = State) ->
    {Added, NewSummaryEvent, NewCount, NewDropped, NewCache} = add_event(Tag, Event, Options, SummaryEvent, Count, Capacity, Dropped, Cache, KeysCapacity),
    lists:foreach(fun(E) -> ok = ldclient_event_buffer:insert(Buffer, E) end, lists:reverse(Added)),
    {noreply, State#{event_count := NewCount, summary_event := NewSummaryEvent, dropped := NewDropped, context_cache := NewCache}}.

handle_info({flush, _Tag}, State) ->
    {noreply, start_flush(State, timer)};
handle_info(housekeeping, #{housekeeping_interval_ms := Interval} = State) ->
    %% Clamp the queued cast counter to the real mailbox length, replace any
    %% worker that could not be (re)started earlier, and resume dispatching to a
    %% worker that appeared.
    Before = live_workers(State),
    State1 = ensure_workers(resync_inflight(State)),
    case live_workers(State1) > Before of
        true -> ok = emit_pool_size(State1, up);
        false -> ok
    end,
    %% Also forget the callers that stopped waiting.
    State2 = settle_waiters(expire_waiters(maybe_start_deferred(maybe_drain(State1)))),
    Ref = erlang:send_after(Interval, self(), housekeeping),
    {noreply, State2#{housekeeping_timer_ref := Ref}};
handle_info({worker_retrying, Pid}, #{busy_workers := Busy} = State) ->
    case Busy of
        #{Pid := {Batch, Summary, _Attempt, PayloadId, WindowId}} ->
            {noreply, State#{busy_workers := Busy#{Pid := {Batch, Summary, 1, PayloadId, WindowId}}}};
        _ ->
            {noreply, State}
    end;
handle_info({worker_done, Pid}, #{busy_workers := Busy, idle_workers := Idle} = State) ->
    State1 = State#{busy_workers := maps:remove(Pid, Busy), idle_workers := [Pid|Idle]},
    {noreply, settle_waiters(maybe_start_deferred(maybe_drain(State1)))};
handle_info({'DOWN', Ref, process, Pid, Reason}, #{busy_workers := Busy} = State) ->
    State1 = requeue_lost_batch(maps:find(Pid, Busy), Reason, State),
    State2 = remove_worker(State1, Ref, Pid),
    State3 = ensure_workers(State2),
    case live_workers(State3) < live_workers(State) of
        true -> ok = emit_pool_size(State3, down);
        false -> ok
    end,
    %% A batch dropped with its worker resolves the batch, as `worker_done' does.
    {noreply, settle_waiters(maybe_start_deferred(maybe_drain(State3)))};
handle_info(_Info, State) ->
    {noreply, State}.

-spec terminate(Reason :: (normal | shutdown | {shutdown, term()} | term()),
    State :: state()) -> term().
terminate(Reason, #{timer_ref := TimerRef, housekeeping_timer_ref := HousekeepingTimerRef, buffer := Buffer, tag := Tag} = State) ->
    ?LOG_INFO("Terminating event service, reason: ~p", [Reason], #{domain => [ldclient]}),
    _ = erlang:cancel_timer(TimerRef),
    _ = erlang:cancel_timer(HousekeepingTimerRef),
    _ = ldclient_event_buffer:delete(Buffer),
    _ = ldclient_context_cache:delete(maps:get(context_cache, State)),
    %% Drops counted since the last flush would otherwise never be reported.
    _ = report_dropped(State),
    _ = stop_dispatcher(Tag),
    case Reason of
        normal -> _ = erase_counters(State);
        shutdown -> _ = erase_counters(State);
        {shutdown, _} -> _ = erase_counters(State);
        _ ->
            %% Abnormal exit: keep the published counters but close the gate, so
            %% callers shed while the crash report is written and the supervisor
            %% restarts the server. The new incarnation publishes fresh counters.
            close_gate(State)
    end,
    ok;
terminate(_Reason, _State) ->
    ok.

code_change(_OldVsn, State, _Extra) ->
    {ok, State}.

%% @doc Keep crash reports small: in-flight batches can hold a full buffer each.
%% @private
format_status(#{state := State} = Status) when is_map(State) ->
    Busy = maps:map(fun(_Pid, {Batch, _Summary, Attempt, _PayloadId, _WindowId}) ->
                        #{batch_size => length(Batch), attempt => Attempt}
                    end, maps:get(busy_workers, State, #{})),
    Waiters = maps:get(waiters, State, #{}),
    Status#{state => State#{
        busy_workers => Busy,
        retry_batches => #{count => length(maps:get(retry_batches, State, []))},
        waiters => #{count => lists:sum([length(Callers) || Callers <- maps:values(Waiters)])}
    }};
format_status(Status) ->
    Status.

%%===================================================================
%% Internal functions
%%===================================================================

%% Accumulator threaded through the per-event helpers: events to insert (newest
%% first), the buffered count, the number of events dropped at capacity, and the
%% seen-context cache (which may rotate on insert).
-type acc() :: {[ldclient_event:event()], non_neg_integer(), non_neg_integer(), ldclient_context_cache:cache()}.

-spec add_event(
    Tag :: atom(),
    Event :: ldclient_event:event(),
    Options :: options(),
    SummaryEvent :: summary_event(),
    Count :: non_neg_integer(),
    Capacity :: pos_integer(),
    Dropped :: non_neg_integer(),
    Cache :: ldclient_context_cache:cache(),
    KeysCapacity :: pos_integer()
) ->
    {[ldclient_event:event()], summary_event(), non_neg_integer(), non_neg_integer(), ldclient_context_cache:cache()}.
add_event(Tag, #{type := feature_request, context := Context, timestamp := Timestamp} = Event, Options, SummaryEvent, Count, Capacity, Dropped, Cache, KeysCapacity) ->
    AddFull = should_add_full_event(Event),
    AddDebug = should_add_debug_event(Event, Tag),
    NewSummaryEvent = add_feature_request_event(Event, SummaryEvent),
    Acc1 = maybe_add_index_event(Context, Timestamp, Capacity, KeysCapacity, {[], Count, Dropped, Cache}),
    Acc2 = maybe_add_feature_request_full_fidelity(AddFull, Event, Options, Capacity, Acc1),
    {Added, NewCount, NewDropped, NewCache} = maybe_add_debug_event(AddDebug, Event, Options, Capacity, Acc2),
    {Added, NewSummaryEvent, NewCount, NewDropped, NewCache};
add_event(_Tag, #{type := identify, context := Context} = Event, _Options, SummaryEvent, Count, Capacity, Dropped, Cache, KeysCapacity) ->
    % Notice the context, but do not conditionally add the index event.
    {_Seen, Cache1} = ldclient_context_cache:notice_context(Cache, Context, KeysCapacity),
    {Added, NewCount, NewDropped, NewCache} = add_raw_event(Event, Capacity, {[], Count, Dropped, Cache1}),
    {Added, SummaryEvent, NewCount, NewDropped, NewCache};
add_event(_Tag, #{type := custom, context := Context, timestamp := Timestamp} = Event, _Options, SummaryEvent, Count, Capacity, Dropped, Cache, KeysCapacity) ->
    Acc1 = maybe_add_index_event(Context, Timestamp, Capacity, KeysCapacity, {[], Count, Dropped, Cache}),
    {Added, NewCount, NewDropped, NewCache} = add_raw_event(Event, Capacity, Acc1),
    {Added, SummaryEvent, NewCount, NewDropped, NewCache}.

-spec add_raw_event(ldclient_event:event(), pos_integer(), acc()) -> acc().
add_raw_event(Event, Capacity, {Added, Count, Dropped, Cache}) when Count < Capacity ->
    {[Event|Added], Count + 1, Dropped, Cache};
add_raw_event(_, _Capacity, {Added, Count, Dropped, Cache}) ->
    %% Counted here and reported once per flush window (one log line and one
    %% telemetry event), so that a high evaluation rate cannot flood the log.
    {Added, Count, Dropped + 1, Cache}.

-spec add_feature_request_event(ldclient_event:event(), summary_event()) ->
    summary_event().
add_feature_request_event(
    #{
        timestamp := Timestamp,
        context := Context,
        data := #{
            key := Key,
            value := Value,
            default := Default,
            variation := Variation,
            version := Version
        }
    },
    SummaryEvent
) when map_size(SummaryEvent) == 0 ->
    SummaryEventKey = create_summary_event_key(Key, Variation, Version),
    SummaryEventValue = create_summary_event_value(Value, Default),
    #{
        start_date => Timestamp,
        end_date => Timestamp,
        counters => #{SummaryEventKey => SummaryEventValue},
        context_kinds => #{
            Key => ldclient_context:get_kinds(Context)
        }
    };
add_feature_request_event(
    #{
        timestamp := Timestamp,
        context := Context,
        data := #{
            key := Key,
            value := Value,
            default := Default,
            variation := Variation,
            version := Version
        }
    },
    #{
        start_date := CurrStartDate,
        end_date := CurrEndDate,
        counters := SummaryEventCounters,
        context_kinds := SummaryContextKinds
    } = SummaryEvent
) ->
    ContextKindsForKey = maps:get(Key, SummaryContextKinds, []),
    SummaryEventKey = create_summary_event_key(Key, Variation, Version),
    NewSummaryEvenValue = case maps:get(SummaryEventKey, SummaryEventCounters, undefined) of
        undefined ->
            create_summary_event_value(Value, Default);
        SummaryEventValue ->
            SummaryEventValue#{count := maps:get(count, SummaryEventValue) + 1}
    end,
    NewSummaryEventCounters = SummaryEventCounters#{SummaryEventKey => NewSummaryEvenValue},
    NewStartDate = if Timestamp < CurrStartDate -> Timestamp; true -> CurrStartDate end,
    NewEndDate = if Timestamp > CurrEndDate -> Timestamp; true -> CurrEndDate end,
    SummaryEvent#{
        counters => NewSummaryEventCounters,
        start_date => NewStartDate,
        end_date => NewEndDate,
        context_kinds => SummaryContextKinds#{
            Key => sets:to_list(sets:from_list(ldclient_context:get_kinds(Context) ++ ContextKindsForKey))
        }
    }.

-spec should_add_full_event(ldclient_event:event()) -> boolean().
should_add_full_event(#{data := #{trackEvents := true}}) -> true;
should_add_full_event(_) -> false.

-spec maybe_add_feature_request_full_fidelity(boolean(), ldclient_event:event(), options(), pos_integer(), acc()) -> acc().
maybe_add_feature_request_full_fidelity(true, Event, #{include_reasons := true}, Capacity, Acc) ->
    add_raw_event(Event, Capacity, Acc);
maybe_add_feature_request_full_fidelity(true, #{data := #{include_reason := true}} = Event, _Options, Capacity, Acc) ->
    add_raw_event(Event, Capacity, Acc);
maybe_add_feature_request_full_fidelity(true, Event, _Options, Capacity, Acc) ->
    add_raw_event(ldclient_event:strip_eval_reason(Event), Capacity, Acc);
maybe_add_feature_request_full_fidelity(false, _Event, _Options, _Capacity, Acc) ->
    Acc.

-spec maybe_add_index_event(ldclient_context:context(), non_neg_integer(), pos_integer(), pos_integer(), acc()) -> acc().
maybe_add_index_event(Context, Timestamp, Capacity, KeysCapacity, {Added, Count, Dropped, Cache}) ->
    case ldclient_context_cache:notice_context(Cache, Context, KeysCapacity) of
        {true, Cache1} -> {Added, Count, Dropped, Cache1};
        {false, Cache1} -> add_raw_event(ldclient_event:new_index(Context, Timestamp), Capacity, {Added, Count, Dropped, Cache1})
    end.

-spec should_add_debug_event(ldclient_event:event(), Tag :: atom()) -> boolean().
should_add_debug_event(#{data := #{debugEventsUntilDate := null}}, _Tag) -> false;
should_add_debug_event(#{data := #{debugEventsUntilDate := DebugDate}}, Tag) ->
    LastServerTime = ldclient_event_process_server:get_last_server_time(Tag),
    Now = erlang:system_time(milli_seconds),
    (DebugDate > Now) and (DebugDate >  LastServerTime).

-spec maybe_add_debug_event(boolean(), ldclient_event:event(), options(), pos_integer(), acc()) -> acc().
maybe_add_debug_event(false, _, _Options, _Capacity, Acc) -> Acc;
maybe_add_debug_event(true, #{data := EventData} = FeatureEvent, #{include_reasons := true}, Capacity, Acc) ->
    add_raw_event(FeatureEvent#{data := EventData#{debug => true}}, Capacity, Acc);
maybe_add_debug_event(true, #{data := EventData} = FeatureEvent, _Options, Capacity, Acc) ->
    add_raw_event(ldclient_event:strip_eval_reason(FeatureEvent#{data := EventData#{debug => true}}), Capacity, Acc).

-spec create_summary_event_key(ldclient_flag:key(), ldclient_flag:variation(), ldclient_flag:version()) ->
    counter_key().
create_summary_event_key(Key, Variation, Version) ->
    #{
        key => Key,
        variation => Variation,
        version => Version
    }.

-spec create_summary_event_value(ldclient_eval:result_value(), term()) ->
    counter_value().
create_summary_event_value(Value, Default) ->
    #{
        count => 1,
        flag_value => Value,
        flag_default => Default
    }.

-spec get_local_reg_name(Tag :: atom()) -> atom().
get_local_reg_name(Tag) ->
    list_to_atom("ldclient_event_server_" ++ atom_to_list(Tag)).

%% @doc Decide whether an incoming event may be cast to the event server, using
%% the counter of casts still queued in its mailbox. Every kind of event is
%% shed once the queued casts reach the inbox bound (`events_capacity', a
%% bounded input queue as in the reference SDKs).
%%
%% The persistent_term entry outlives an abnormal exit of the server with its
%% gate closed (see `terminate/2'), and the next incarnation reuses it (see
%% `counters_ref/2'); it is erased on a normal stop.
%% @end
-spec admit(Tag :: atom()) ->
    {ok, counters:counters_ref() | undefined} | {shed, counters:counters_ref()}.
admit(Tag) ->
    case persistent_term:get({?COUNTERS_KEY, Tag}, undefined) of
        undefined ->
            {ok, undefined};
        {Ref, InboxCapacity} ->
            case counters:get(Ref, ?INFLIGHT) >= InboxCapacity of
                true -> {shed, Ref};
                false -> {ok, Ref}
            end
    end.

%% @doc Take the drops the callers counted since the last report, leaving any
%% that are counted concurrently in place.
%% @end
-spec take_drops(counters:counters_ref(), pos_integer()) -> non_neg_integer().
take_drops(Ref, Slot) ->
    case counters:get(Ref, Slot) of
        Count when Count > 0 ->
            counters:sub(Ref, Slot, Count),
            Count;
        _ ->
            0
    end.

%% @doc The counters callers read for admission, published with the gate
%% closed. A crashed incarnation leaves its counters published and closed (see
%% `terminate/2'); they are reused, so the drops callers counted while the
%% server restarted are reported by the new incarnation's first flush without
%% any hand-over (a hand-over leaves a window in which callers count against
%% counters nobody reads again), and the `persistent_term' entry is not
%% replaced (a replacement scans every process heap). Fresh counters are
%% created otherwise, or when the bound changed.
%% @end
-spec counters_ref(Tag :: atom(), pos_integer()) -> counters:counters_ref().
counters_ref(Tag, InboxCapacity) ->
    case persistent_term:get({?COUNTERS_KEY, Tag}, undefined) of
        {Ref, InboxCapacity} ->
            counters:put(Ref, ?INFLIGHT, InboxCapacity),
            Ref;
        Previous ->
            Ref = counters:new(?COUNTER_SLOTS, [write_concurrency]),
            counters:put(Ref, ?INFLIGHT, InboxCapacity),
            persistent_term:put({?COUNTERS_KEY, Tag}, {Ref, InboxCapacity}),
            carry_over_drops(Previous, Ref),
            Ref
    end.

%% Counters published with another bound (not expected for one tag, whose
%% settings are fixed for its lifetime) are drained once the new ones are
%% published.
-spec carry_over_drops(undefined | {counters:counters_ref(), pos_integer()}, counters:counters_ref()) -> ok.
carry_over_drops(undefined, _NewRef) ->
    ok;
carry_over_drops({OldRef, _}, NewRef) ->
    counters:add(NewRef, ?SHED, take_drops(OldRef, ?SHED)).

%% @doc Account for one cast leaving the mailbox. Callers increment the slot
%% before casting; drift (casts to a dead server, counts from a previous
%% incarnation) is corrected by `resync_inflight/1' on every housekeeping tick.
%% @end
-spec dequeued(state()) -> ok.
dequeued(#{counters_ref := Ref}) ->
    counters:sub(Ref, ?INFLIGHT, 1).

%% @doc Keep the queued-cast counter honest. The mailbox length also counts the
%% few non-cast messages (`worker_done', timers, system messages), so periodic
%% resyncs only clamp the counter into `[0, Len]' instead of overwriting it; a
%% `force' resync (at startup) takes the mailbox length as is.
%% @end
-spec resync_inflight(state()) -> state().
resync_inflight(State) ->
    resync_inflight(State, clamp).

-spec resync_inflight(state(), clamp | force) -> state().
resync_inflight(#{counters_ref := Ref} = State, Mode) ->
    {message_queue_len, Len} = process_info(self(), message_queue_len),
    Current = counters:get(Ref, ?INFLIGHT),
    case Mode =:= force orelse Current < 0 orelse Current > Len of
        true -> counters:put(Ref, ?INFLIGHT, Len);
        false -> ok
    end,
    State.

%% @doc Let the dispatcher release what it set up for this instance (an httpc
%% profile, for example). The callback is optional.
%% @end
-spec stop_dispatcher(Tag :: atom()) -> ok.
stop_dispatcher(Tag) ->
    try
        Dispatcher = ldclient_config:get_value(Tag, events_dispatcher),
        _ = code:ensure_loaded(Dispatcher),
        case erlang:function_exported(Dispatcher, stop, 1) of
            true -> Dispatcher:stop(Tag);
            false -> ok
        end
    catch _:_ ->
        ok
    end.

%% @doc Make callers shed everything until a new incarnation publishes counters.
%% @end
-spec close_gate(state()) -> ok.
close_gate(#{counters_ref := Ref, inbox_capacity := InboxCapacity}) ->
    counters:put(Ref, ?INFLIGHT, InboxCapacity),
    ok.

-spec erase_counters(state()) -> boolean().
erase_counters(#{tag := Tag}) ->
    persistent_term:erase({?COUNTERS_KEY, Tag}).

%%===================================================================
%% Pool scheduling
%%===================================================================

%% @doc Start a flush, or defer it.
%%
%% A flush with nothing to send is a no-op. Otherwise, if a reporter worker is
%% idle a flush window is opened over everything buffered now; if every worker
%% is still busy with a previous request the flush is deferred and runs as soon
%% as a worker is free (one deferred flush at a time, like the single waiting
%% payload in the Go and Java SDKs). Meanwhile the events stay in the buffer and
%% the summary keeps accumulating; nothing is lost here, and the buffer's
%% capacity bound applies as always. Exited workers are replaced before the pool
%% is judged busy.
%%
%% The periodic timer is re-armed when it fired (`timer') and when an explicit
%% flush actually starts a window; a deferred or skipped explicit flush leaves
%% the schedule alone.
%% @end
-spec start_flush(state(), timer | explicit | deferred) -> state().
start_flush(State0, Trigger) ->
    State = report_dropped(resync_inflight(State0#{deferred_flush := false})),
    case has_work(State) of
        false ->
            rearm_if_timer(State, Trigger);
        true ->
            State1 = ensure_workers(State),
            case State1 of
                #{flushing := true} ->
                    %% A window is still open and `ensure_workers' has just
                    %% replaced a worker that could not be started earlier while
                    %% the window's batches wait. Feed the window instead of
                    %% reopening it, and run this flush when it completes.
                    defer_flush(rearm_if_timer(maybe_drain(State1), Trigger));
                #{idle_workers := []} ->
                    defer_flush(rearm_if_timer(State1, Trigger));
                _ ->
                    open_window(State1, Trigger)
            end
    end.

-spec has_work(state()) -> boolean().
has_work(#{event_count := Count, summary_event := SummaryEvent}) ->
    Count > 0 orelse map_size(SummaryEvent) > 0.

-spec rearm_if_timer(state(), timer | explicit | deferred) -> state().
rearm_if_timer(State, timer) -> rearm_flush_timer(State);
rearm_if_timer(State, _Trigger) -> State.

-spec rearm_flush_timer(state()) -> state().
rearm_flush_timer(#{tag := Tag, flush_interval := FlushInterval, timer_ref := TimerRef} = State) ->
    _ = erlang:cancel_timer(TimerRef),
    State#{timer_ref := erlang:send_after(FlushInterval, self(), {flush, Tag})}.

-spec defer_flush(state()) -> state().
defer_flush(#{tag := Tag} = State) ->
    telemetry:execute([ldclient, events, flush_skipped], #{count => 1}, #{tag => Tag}),
    State#{deferred_flush := true}.

%% @doc Run a deferred flush once a worker is idle and no window is open.
%% @end
-spec maybe_start_deferred(state()) -> state().
maybe_start_deferred(#{deferred_flush := true, flushing := false, retry_batches := [], idle_workers := [_|_]} = State) ->
    start_flush(State, deferred);
maybe_start_deferred(State) ->
    State.

-spec open_window(state(), timer | explicit | deferred) -> state().
open_window(#{summary_event := SummaryEvent, pending_summaries := Pending, event_count := Count, window_id := WindowId} = State0, Trigger) ->
    %% Re-arm the flush timer as soon as the window starts so a slow dispatcher
    %% cannot delay subsequent flushes.
    State = case Trigger of
        deferred -> State0;
        _ -> rearm_flush_timer(State0)
    end,
    NewPending = case map_size(SummaryEvent) of
        0 -> Pending;
        _ -> Pending ++ [SummaryEvent]
    end,
    %% Everything buffered now belongs to this window. A window is only opened
    %% when no other window is in progress (`start_flush/2' feeds an open one
    %% instead), so at most one summary is ever pending.
    drain(State#{
        summary_event := #{},
        pending_summaries := NewPending,
        flushing := true,
        flush_remaining := Count,
        window_id := WindowId + 1
    }).

%% @doc Report what was discarded since the previous report: the events dropped
%% here because the buffer was at `events_capacity', as
%% `[ldclient, events, dropped]' with reason `capacity', and the events the
%% callers shed because this server's queue was full, as
%% `[ldclient, events, shed]'. Shed events are not counted as dropped. One log
%% line and one telemetry event each, per window.
%% @end
-spec report_dropped(state()) -> state().
report_dropped(#{dropped := Dropped, counters_ref := Ref} = State) ->
    ok = report_capacity_drops(Dropped, State),
    ok = report_shed(take_drops(Ref, ?SHED), State),
    State#{dropped := 0}.

-spec report_capacity_drops(non_neg_integer(), state()) -> ok.
report_capacity_drops(0, _State) ->
    ok;
report_capacity_drops(Count, #{tag := Tag, capacity := Capacity}) ->
    telemetry:execute([ldclient, events, dropped], #{count => Count}, #{tag => Tag, reason => capacity}),
    ?LOG_WARNING(
        "Exceeded event queue capacity (~b) for ~p: dropped ~b events since the last flush. Increase events_capacity to avoid dropping events.",
        [Capacity, Tag, Count], #{domain => [ldclient]}).

-spec report_shed(non_neg_integer(), state()) -> ok.
report_shed(0, _State) ->
    ok;
report_shed(Count, #{tag := Tag, inbox_capacity := InboxCapacity}) ->
    telemetry:execute([ldclient, events, shed], #{count => Count}, #{tag => Tag}),
    ?LOG_WARNING(
        "Events for ~p are being produced faster than the event server can process them: ~b events were discarded before reaching it since the last flush (its queue was full at ~b events, or it was starting or restarting), and the evaluations among them are missing from the summary.",
        [Tag, Count, InboxCapacity], #{domain => [ldclient]}).

%% @doc Continue dispatching if a flush window is open or a batch is waiting to
%% be re-dispatched after its worker exited.
%% @end
-spec maybe_drain(state()) -> state().
maybe_drain(#{flushing := true} = State) -> drain(State);
maybe_drain(#{retry_batches := [_|_]} = State) -> drain(State);
maybe_drain(State) -> State.

%% @doc Hand out buffered batches to idle workers until there is no more work or
%% no worker is available. When the events captured at the start of the window
%% and their summary have been dispatched, the flush window is complete.
%% @end
-spec drain(state()) -> state().
drain(#{flush_remaining := 0, pending_summaries := [], retry_batches := []} = State) ->
    complete_flush(State);
drain(#{idle_workers := [Worker|Idle], retry_batches := [{Batch, Summary, PayloadId, WindowId}|Rest]} = State) ->
    %% A batch whose worker exited mid-send gets exactly one more attempt, with
    %% the same payload id.
    State1 = dispatch(Worker, Batch, Summary, 1, PayloadId, WindowId, State#{idle_workers := Idle, retry_batches := Rest}),
    drain(State1);
drain(#{idle_workers := [Worker|Idle], flush_remaining := Remaining, window_id := WindowId} = State) when Remaining > 0 ->
    case pop_batch(State) of
        {[], State1} ->
            %% Nothing left to pop even though the window is not closed. Close
            %% it rather than spin dispatching empty batches.
            drain(State1#{flush_remaining := 0});
        {Batch, State1} ->
            {Summary, NewPending} = take_summary(maps:get(pending_summaries, State1)),
            State2 = dispatch(Worker, Batch, Summary, 0, uuid:get_v4(), WindowId, State1#{idle_workers := Idle, pending_summaries := NewPending}),
            drain(State2)
    end;
drain(#{idle_workers := [Worker|Idle], flush_remaining := 0, pending_summaries := [Summary|Rest], window_id := WindowId} = State) ->
    State1 = dispatch(Worker, [], Summary, 0, uuid:get_v4(), WindowId, State#{idle_workers := Idle, pending_summaries := Rest}),
    drain(State1);
drain(State) ->
    %% No idle worker: the rest of the window waits for `worker_done' or a DOWN
    %% message. The pool has a fixed size, so nothing is started here.
    State.

-spec pop_batch(state()) -> {[ldclient_event:event()], state()}.
pop_batch(#{buffer := Buffer, batch_size := BatchSize, event_count := Count, flush_remaining := Remaining} = State) ->
    %% Never pop more than the events that belong to the current flush window.
    %% Events inserted after the window started sit at the tail of the buffer and
    %% must be left for the next window.
    Take = min(BatchSize, Remaining),
    Batch = ldclient_event_buffer:pop_batch(Buffer, Take),
    {Batch, State#{event_count := Count - length(Batch), flush_remaining := max(0, Remaining - length(Batch))}}.

-spec dispatch(pid(), [ldclient_event:event()], summary_event() | undefined, 0 | 1, uuid:uuid(), window_id(), state()) -> state().
dispatch(Worker, Batch, Summary, Attempt, PayloadId, WindowId, #{busy_workers := Busy} = State) ->
    ok = ldclient_event_process_server:send_batch(Worker, self(), Batch, Summary, PayloadId, Attempt),
    %% Keep the batch until the worker reports back so it is not lost if the
    %% worker exits (crash, or a cast that raced with the worker's exit).
    State#{busy_workers := Busy#{Worker => {Batch, Summary, Attempt, PayloadId, WindowId}}}.

-spec requeue_lost_batch({ok, in_flight()} | error, term(), state()) -> state().
requeue_lost_batch({ok, {Batch, Summary, 0, PayloadId, WindowId}}, Reason, #{retry_batches := Retry, tag := Tag} = State) ->
    ?LOG_WARNING("Event worker for ~p exited (~p) while sending a batch of ~b events; re-dispatching it once",
        [Tag, Reason, length(Batch)], #{domain => [ldclient]}),
    State#{retry_batches := Retry ++ [{Batch, Summary, PayloadId, WindowId}]};
requeue_lost_batch({ok, {Batch, _Summary, _Attempt, _PayloadId, _WindowId}}, Reason, #{tag := Tag} = State) ->
    telemetry:execute([ldclient, events, send_error], #{count => 1}, #{tag => Tag, type => worker_exit}),
    ?LOG_ERROR("Event worker for ~p exited (~p) during the last attempt to send a batch of ~b events; dropping it",
        [Tag, Reason, length(Batch)], #{domain => [ldclient]}),
    State;
requeue_lost_batch(error, _Reason, State) ->
    State.

-spec take_summary([summary_event()]) -> {summary_event() | undefined, [summary_event()]}.
take_summary([Summary|Rest]) -> {Summary, Rest};
take_summary([]) -> {undefined, []}.

%% @doc Close a flush window. Events buffered since the window started are left
%% in place (and their summary counts are kept in `summary_event') for the next
%% window, so completing a flush never discards ongoing evaluations.
%% @end
-spec complete_flush(state()) -> state().
complete_flush(State) ->
    State#{
        pending_summaries := [],
        flushing := false,
        flush_remaining := 0
    }.

%%===================================================================
%% Waiting for delivery
%%===================================================================

%% @doc The window that a new waiter waits for. Events and evaluations that no
%% window holds yet go out in the next window that opens. Otherwise each event
%% that was buffered before the call is in the latest window or in an earlier
%% one.
%% @end
-spec target_window(state()) -> window_id().
target_window(#{window_id := WindowId} = State) ->
    case has_unassigned_work(State) of
        true -> WindowId + 1;
        false -> WindowId
    end.

%% The events after the first `flush_remaining' events arrived after the open
%% window started, if a window is open. `summary_event' holds only the
%% evaluations that no window holds yet.
-spec has_unassigned_work(state()) -> boolean().
has_unassigned_work(#{event_count := Count, flush_remaining := Remaining, summary_event := SummaryEvent}) ->
    Count > Remaining orelse map_size(SummaryEvent) > 0.

-spec add_waiter(window_id(), gen_server:from(), integer(), state()) -> state().
add_waiter(WindowId, From, Deadline, #{waiters := Waiters} = State) ->
    Waiter = {From, Deadline},
    State#{waiters := maps:update_with(WindowId, fun(Callers) -> [Waiter|Callers] end, [Waiter], Waiters)}.

%% @doc Reply `ok' to each waiter whose window is complete. The waiters are
%% kept by window, so the work is in proportion to the windows that have
%% waiters and to the replies.
%% @end
-spec settle_waiters(state()) -> state().
settle_waiters(#{waiters := Waiters} = State) when map_size(Waiters) =:= 0 ->
    State;
settle_waiters(#{waiters := Waiters} = State) ->
    Complete = complete_through(State),
    Done = [WindowId || WindowId <- maps:keys(Waiters), WindowId =< Complete],
    Callers = [From || WindowId <- Done, {From, _Deadline} <- maps:get(WindowId, Waiters)],
    lists:foreach(fun(From) -> gen_server:reply(From, ok) end, Callers),
    State#{waiters := maps:without(Done, Waiters)}.

%% @doc The latest window that is complete together with all earlier windows. A
%% window is complete when it is closed and none of its batches is in flight
%% or waiting to be sent again.
%% @end
-spec complete_through(state()) -> window_id().
complete_through(#{window_id := WindowId, flushing := Flushing, busy_workers := Busy, retry_batches := Retry}) ->
    Closed = case Flushing of
        true -> WindowId - 1;
        false -> WindowId
    end,
    case [W || {_, _, _, _, W} <- maps:values(Busy)] ++ [W || {_, _, _, W} <- Retry] of
        [] -> Closed;
        Unresolved -> min(Closed, lists:min(Unresolved) - 1)
    end.

%% @doc Forget the waiters whose callers stopped waiting. The caller discards
%% a reply that arrives after its timeout, so this only releases memory.
%% @end
-spec expire_waiters(state()) -> state().
expire_waiters(#{waiters := Waiters} = State) when map_size(Waiters) =:= 0 ->
    State;
expire_waiters(#{waiters := Waiters} = State) ->
    Now = erlang:monotonic_time(millisecond),
    Live = maps:filtermap(fun(_WindowId, Callers) ->
                              case [Waiter || {_From, Deadline} = Waiter <- Callers, Deadline > Now] of
                                  [] -> false;
                                  Kept -> {true, Kept}
                              end
                          end, Waiters),
    State#{waiters := Live}.

%% @doc Every live worker, including one that is still attempting a retry.
%% @end
-spec live_workers(state()) -> non_neg_integer().
live_workers(#{worker_monitors := Monitors}) ->
    map_size(Monitors).

%% @doc Emit the current pool size. `direction' describes the transition that
%% produced this sample (`initial', `up' when a crashed worker was replaced,
%% `down' when a worker exited), while `workers' is the absolute value suitable
%% for a gauge metric.
%% @end
-spec emit_pool_size(state(), initial | up | down) -> ok.
emit_pool_size(#{tag := Tag, idle_workers := Idle, busy_workers := Busy}, Direction) ->
    telemetry:execute(
        [ldclient, events, pool_size],
        #{workers => length(Idle) + map_size(Busy)},
        #{tag => Tag, direction => Direction}
    ).

-spec start_workers(state(), integer()) -> state().
start_workers(State, Remaining) when Remaining =< 0 ->
    State;
start_workers(State, Remaining) ->
    start_workers(start_worker(State), Remaining - 1).

-spec start_worker(state()) -> state().
start_worker(#{tag := Tag, idle_workers := Idle, worker_monitors := Monitors} = State) ->
    %% The worker supervisor may itself be restarting; a failed start is retried
    %% on the next housekeeping tick by `ensure_workers/1' instead of crashing here.
    try ldclient_event_worker_sup:start_worker(Tag) of
        {ok, Pid} ->
            Ref = erlang:monitor(process, Pid),
            State#{idle_workers := [Pid|Idle], worker_monitors := Monitors#{Ref => Pid}};
        {error, Reason} ->
            ?LOG_ERROR("Could not start event worker for ~p: ~p", [Tag, Reason], #{domain => [ldclient]}),
            State
    catch
        exit:Reason ->
            ?LOG_ERROR("Could not start event worker for ~p: ~p", [Tag, Reason], #{domain => [ldclient]}),
            State
    end.

%% @doc Replace workers that exited (or could not be started earlier) so the
%% pool is back at its configured size.
%% @end
-spec ensure_workers(state()) -> state().
ensure_workers(#{pool_size := PoolSize} = State) ->
    Live = live_workers(State),
    case PoolSize > Live of
        true -> start_workers(State, PoolSize - Live);
        false -> State
    end.

-spec remove_worker(state(), reference(), pid()) -> state().
remove_worker(#{idle_workers := Idle, busy_workers := Busy, worker_monitors := Monitors} = State, Ref, Pid) ->
    State#{
        idle_workers := lists:delete(Pid, Idle),
        busy_workers := maps:remove(Pid, Busy),
        worker_monitors := maps:remove(Ref, Monitors)
    }.
