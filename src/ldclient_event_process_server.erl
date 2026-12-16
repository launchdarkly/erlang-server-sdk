%%-------------------------------------------------------------------
%% @doc Event processor server
%% @private
%% @end
%%-------------------------------------------------------------------

-module(ldclient_event_process_server).

-include_lib("kernel/include/logger.hrl").

-behaviour(gen_server).

%% Supervision
-export([start_link/1, init/1]).

%% Behavior callbacks
-export([code_change/3, handle_call/3, handle_cast/2, handle_info/2, terminate/2, format_status/1]).

%% API
-export([
    send_batch/6,
    get_last_server_time/1,
    ets_table_name/1
]).

%% Types
-type state() :: #{
    sdk_key := string(),
    dispatcher := atom(),
    global_private_attributes := ldclient_config:private_attributes(),
    events_uri := string(),
    tag := atom(),
    compress_events := boolean(),
    dispatcher_state := any()
}.

%% A batch ready for delivery. `body' and `headers' go to the dispatcher. The
%% retry sends the same body and headers. `count' and `json_size' (the size of
%% the JSON before compression) go to telemetry.
-type payload() :: #{
    body := binary(),
    headers := ldclient_event_dispatch:payload_headers(),
    count := pos_integer(),
    json_size := pos_integer()
}.


-define(TABLE_PREFIX, "event_process_state").

%% A temporary dispatch failure is retried once, after this delay. A permanent
%% failure is not retried.
-define(RETRY_DELAY_MS, 1000).

%% A worker that is idle for this long hibernates. Hibernation releases the
%% memory that the worker used to format, encode and compress its last batch,
%% which an idle process otherwise keeps. The time is shorter than the retry
%% delay, so a worker that waits to retry also releases that memory. A worker
%% that gets batches back to back does not hibernate between them.
-define(HIBERNATE_AFTER_MS, 500).

%%===================================================================
%% API
%%===================================================================

%% @doc Ask a reporter worker to format and dispatch a batch of events.
%%
%% `Owner' is notified with `{worker_done, self()}' once the batch is resolved:
%% delivered, or dropped after its retry or a permanent failure. Until then the
%% owner keeps the batch, so it can send it again if this worker exits, also
%% while a retry is pending. `SummaryEvent' is either
%% a summary event map or `undefined'. `PayloadId' is chosen by the owner so
%% that a batch re-dispatched after a worker exit keeps the same id.
%%
%% A batch is sent at most twice: once, and once more after a temporary
%% failure. `Attempt' is 0 for a batch that has not been sent yet, which the
%% worker retries once, and 1 for a batch sent again after a worker exit, which
%% is that second attempt and is not retried. Just before a retry the worker
%% sends `Owner' `{worker_retrying, self()}', so that a batch whose worker exits
%% during its retry is not sent a third time.
%% @end
-spec send_batch(Worker :: pid(), Owner :: pid(), Events :: [ldclient_event:event()],
                 SummaryEvent :: ldclient_event_server:summary_event() | undefined, PayloadId :: uuid:uuid(),
                 Attempt :: 0 | 1) ->
    ok.
send_batch(Worker, Owner, Events, SummaryEvent, PayloadId, Attempt) ->
    gen_server:cast(Worker, {send_batch, Owner, Events, SummaryEvent, PayloadId, Attempt}).

-spec get_last_server_time(Tag :: atom()) -> integer().
get_last_server_time(Tag) ->
    TableName = ets_table_name(Tag),
    case ets:info(TableName) of
        undefined ->
            0;
        _ ->
            case ets:lookup(TableName, last_known_server_time) of
                [] -> 0;
                [{last_known_server_time, LastKnownServerTime}] -> LastKnownServerTime
            end
    end.


%%===================================================================
%% Supervision
%%===================================================================

%% @doc Starts a reporter worker.
%%
%% Workers are unregistered: multiple workers exist per tag and the event
%% server addresses them directly by pid.
%% @end
-spec start_link(Tag :: atom()) ->
    {ok, Pid :: pid()} | ignore | {error, Reason :: term()}.
start_link(Tag) ->
    gen_server:start_link(?MODULE, [Tag], [{hibernate_after, ?HIBERNATE_AFTER_MS}]).

-spec init(Args :: term()) ->
    {ok, State :: state()} | {ok, State :: state(), timeout() | hibernate} |
    {stop, Reason :: term()} | ignore.
init([Tag]) ->
    SdkKey = ldclient_config:get_value(Tag, sdk_key),
    Dispatcher = ldclient_config:get_value(Tag, events_dispatcher),
    GlobalPrivateAttributes = ldclient_config:get_value(Tag, private_attributes),
    EventsUri = ldclient_config:get_value(Tag, events_uri) ++ "/bulk",
    State = #{
        sdk_key => SdkKey,
        dispatcher => Dispatcher,
        global_private_attributes => GlobalPrivateAttributes,
        events_uri => EventsUri,
        tag => Tag,
        compress_events => ldclient_config:get_value(Tag, compress_events),
        dispatcher_state =>  Dispatcher:init(Tag, SdkKey)
    },
    {ok, State}.

%%===================================================================
%% Behavior callbacks
%%===================================================================

-type from() :: {pid(), term()}.
-spec handle_call(Request :: term(), From :: from(), State :: state()) ->
    {reply, Reply :: term(), NewState :: state()} |
    {stop, normal, {error, atom(), term()}, state()}.
handle_call(_Request, _From, State) ->
    {reply, ok, State}.

-spec handle_cast(Request :: term(), State :: state()) ->
    {noreply, NewState :: state()}.
handle_cast({send_batch, Owner, Events, SummaryEvent, PayloadId, Attempt},
    #{global_private_attributes := GlobalPrivateAttributes, tag := Tag} = State) ->
    {FormattedSummaryEvent, SummaryDropped} = format_summary(SummaryEvent),
    {FormattedEvents, EventsDropped} = format_events(Events, GlobalPrivateAttributes),
    ok = report_unencodable(Tag, SummaryDropped + EventsDropped),
    OutputEvents = combine_events(FormattedEvents, FormattedSummaryEvent),
    StartTime = erlang:monotonic_time(),
    {noreply, do_send(Owner, OutputEvents, PayloadId, Attempt, StartTime, State)};
handle_cast(_Request, State) ->
    {noreply, State}.

handle_info({send, Owner, Payload, PayloadId, Attempt, StartTime, PreviousStatus}, State) ->
    %% The scheduled retry timer has fired; resend the same bytes. From here on
    %% the batch has made both of its attempts, which the owner needs to know if
    %% this worker exits before it reports back.
    _ = Owner ! {worker_retrying, self()},
    {noreply, attempt(Owner, Payload, PayloadId, Attempt, StartTime, PreviousStatus, State)};
handle_info(_Info, State) ->
    {noreply, State}.

-spec terminate(Reason :: (normal | shutdown | {shutdown, term()} | term()),
    State :: state()) -> term().
terminate(_Reason, _State) ->
    ok.

code_change(_OldVsn, State, _Extra) ->
    {ok, State}.

%% @doc Keep the SDK key out of crash reports and `sys:get_status/1'.
%% The dispatcher received the key in `init/2' and may keep it anywhere in its
%% state (the httpc dispatcher keeps it in its request headers), so that state
%% is replaced as a whole. The other keys of the status are returned unchanged:
%% `gen' discards the whole status if any is missing.
%% @private
%% @end
format_status(#{state := State} = Status) ->
    Status#{state => redact(State)};
format_status(Status) ->
    Status.

-spec redact(term()) -> term().
redact(#{} = State) ->
    State#{sdk_key => "[REDACTED]", dispatcher_state => "[REDACTED]"};
redact(State) ->
    State.

%%===================================================================
%% Internal functions
%%===================================================================

%% @doc Format the events of a batch for delivery, returning them with the
%% number of events that could not be formatted. Such an event (for example one
%% whose context holds an attribute value the context filter cannot walk) is
%% left out instead of crashing the worker and losing the whole batch, as
%% `encode/2' does for an event that is not JSON.
%% @end
-spec format_events([ldclient_event:event()], ldclient_config:private_attributes()) ->
    {[map()], non_neg_integer()}.
format_events(Events, GlobalPrivateAttributes) ->
    {FormattedEvents, Dropped} = lists:foldl(fun(Event, {Acc, N}) ->
        try format_event(Event, GlobalPrivateAttributes) of
            FormattedEvent -> {[FormattedEvent|Acc], N}
        catch
            error:_ -> {Acc, N + 1}
        end
    end, {[], 0}, Events),
    {lists:reverse(FormattedEvents), Dropped}.

-spec format_event(ldclient_event:event(), ldclient_config:private_attributes()) -> map().
format_event(
    #{
        type := feature_request,
        timestamp := Timestamp,
        context := Context,
        data := #{
            debug := Debug,
            key := Key,
            variation := Variation,
            value := Value,
            default := Default,
            version := Version,
            prereq_of := PrereqOf
        }
    } = Event,
    GlobalPrivateAttributes
) ->
    Kind = if Debug -> <<"debug">>; true -> <<"feature">> end,
    OutputEvent = maybe_set_prereq_of(PrereqOf, #{
        <<"kind">> => Kind,
        <<"creationDate">> => Timestamp,
        <<"key">> => Key,
        <<"variation">> => Variation,
        <<"value">> => Value,
        <<"default">> => Default,
        <<"version">> => Version
    }),
    format_event_set_context(Kind, Context, maybe_set_reason(Event, OutputEvent), GlobalPrivateAttributes);
format_event(#{type := identify, timestamp := Timestamp, context := Context}, GlobalPrivateAttributes) ->
    Kind = <<"identify">>,
    OutputEvent = #{
        <<"kind">> => Kind,
        <<"creationDate">> => Timestamp
    },
    format_event_set_context(Kind, Context, OutputEvent, GlobalPrivateAttributes);
format_event(#{type := index, timestamp := Timestamp, context := Context}, GlobalPrivateAttributes) ->
    Kind = <<"index">>,
    OutputEvent = #{
        <<"kind">> => Kind,
        <<"creationDate">> => Timestamp
    },
    format_event_set_context(Kind, Context, OutputEvent, GlobalPrivateAttributes);
format_event(#{type := custom, timestamp := Timestamp, key := Key, context := Context, data := Data} = Event, GlobalPrivateAttributes) ->
    Kind = <<"custom">>,
    OutputEvent = maybe_set_metric_value(Event, #{
        <<"kind">> => Kind,
        <<"creationDate">> => Timestamp,
        <<"key">> => Key,
        <<"data">> => Data
    }),
    format_event_set_context(Kind, Context, OutputEvent, GlobalPrivateAttributes);
format_event(#{type := custom, timestamp := Timestamp, key := Key, context := Context} = Event, GlobalPrivateAttributes) ->
    Kind = <<"custom">>,
    OutputEvent = maybe_set_metric_value(Event, #{
        <<"kind">> => Kind,
        <<"creationDate">> => Timestamp,
        <<"key">> => Key
    }),
    format_event_set_context(Kind, Context, OutputEvent, GlobalPrivateAttributes).

maybe_set_prereq_of(null, OutputEvent) -> OutputEvent;
maybe_set_prereq_of(PrereqOf, OutputEvent) -> OutputEvent#{<<"prereqOf">> => PrereqOf}.

-spec maybe_set_reason(ldclient_event:event(), #{binary() => any()}) -> #{binary() => any()}.
maybe_set_reason(#{data := #{eval_reason := EvalReason}}, OutputEvent) ->
    OutputEvent#{<<"reason">> => ldclient_eval_reason:format(EvalReason)};
maybe_set_reason(_Event, OutputEvent) ->
    OutputEvent.

-spec format_event_set_context(binary(), ldclient_context:context(), map(), ldclient_config:private_attributes()) -> map().
format_event_set_context(<<"feature">>, Context, OutputEvent, GlobalPrivateAttributes) ->
    OutputEvent#{
        <<"context">> => ldclient_context_filter:format_context_for_event_with_anonyous_redaction(GlobalPrivateAttributes, Context)
    };
format_event_set_context(<<"debug">>, Context, OutputEvent, GlobalPrivateAttributes) ->
    OutputEvent#{
        <<"context">> => ldclient_context_filter:format_context_for_event(GlobalPrivateAttributes, Context)
    };
format_event_set_context(<<"identify">>, Context, OutputEvent, GlobalPrivateAttributes) ->
    OutputEvent#{
        <<"context">> => ldclient_context_filter:format_context_for_event(GlobalPrivateAttributes, Context)
    };
format_event_set_context(<<"index">>, Context, OutputEvent, GlobalPrivateAttributes) ->
    OutputEvent#{
        <<"context">> => ldclient_context_filter:format_context_for_event(GlobalPrivateAttributes, Context)
    };
format_event_set_context(<<"custom">>, Context, OutputEvent, GlobalPrivateAttributes) ->
    OutputEvent#{<<"context">> => ldclient_context_filter:format_context_for_event_with_anonyous_redaction(GlobalPrivateAttributes, Context)}.

-spec maybe_set_metric_value(ldclient_event:event(), map()) -> map().
maybe_set_metric_value(#{metric_value := MetricValue}, OutputEvent) ->
    OutputEvent#{<<"metricValue">> => MetricValue};
maybe_set_metric_value(_, OutputEvent) ->
    OutputEvent.

%% The summary is built by the event server, so formatting it is not expected
%% to fail; if it does, the batch's other events are still sent.
-spec format_summary(ldclient_event_server:summary_event() | undefined) -> {map(), 0 | 1}.
format_summary(SummaryEvent) ->
    try
        {format_summary_event(SummaryEvent), 0}
    catch
        error:_ -> {#{}, 1}
    end.

-spec format_summary_event(ldclient_event_server:summary_event() | undefined) -> map().
format_summary_event(undefined) -> #{};
format_summary_event(SummaryEvent) when map_size(SummaryEvent) == 0 -> #{};
format_summary_event(#{start_date := StartDate, end_date := EndDate, counters := Counters, context_kinds := ContextKinds}) ->
    #{
        <<"kind">> => <<"summary">>,
        <<"startDate">> => StartDate,
        <<"endDate">> => EndDate,
        <<"features">> => format_summary_event_counters(Counters, ContextKinds)
    }.

-spec format_summary_event_counters(ldclient_event_server:counters(), map()) -> map().
format_summary_event_counters(Counters, ContextKinds) ->
    maps:fold(fun(CounterKey, CounterValue, Acc) ->
        format_summary_event_counters(CounterKey, CounterValue, ContextKinds, Acc) end, #{}, Counters).

-spec format_summary_event_counters(ldclient_event_server:counter_key(), ldclient_event_server:counter_value(), map(), map()) ->
    map().
format_summary_event_counters(
    #{
        key := FlagKey,
        variation := Variation,
        version := Version
    },
    #{
        count := Count,
        flag_value := FlagValue,
        flag_default := Default
    },
    ContextKinds,
    Acc
) ->
    FlagMap = maps:get(FlagKey, Acc, #{default => Default, counters => []}),
    CounterWithVersion = maybe_set_unknown(Version, #{
        value => FlagValue,
        count => Count
    }),
    CounterWithVariation = maybe_set_variation(Variation, CounterWithVersion),
    Counter = maybe_add_version(Version, CounterWithVariation),
    NewFlagMap = FlagMap#{
        counters => [Counter|maps:get(counters, FlagMap)],
        contextKinds => maps:get(FlagKey, ContextKinds)},
    Acc#{FlagKey => NewFlagMap}.

maybe_set_unknown(null = _Version, Counter) -> Counter#{unknown => true};
maybe_set_unknown(_Version, Counter) -> Counter.

maybe_set_variation(null, Counter) -> Counter;
maybe_set_variation(Variation, Counter) -> Counter#{variation => Variation}.

maybe_add_version(null, Counter) -> Counter;
maybe_add_version(Version, Counter) -> Counter#{version => Version}.

-spec combine_events(OutputEvents :: list(), OutputSummaryEvent :: map()) -> list().
combine_events([], OutputSummaryEvent) when map_size(OutputSummaryEvent) == 0 -> [];
combine_events(OutputEvents, OutputSummaryEvent) when map_size(OutputSummaryEvent) == 0 -> OutputEvents;
combine_events(OutputEvents, OutputSummaryEvent) -> [OutputSummaryEvent|OutputEvents].

-spec do_send(pid(), list(), uuid:uuid(), 0 | 1, integer(), state()) -> state().
do_send(Owner, OutputEvents, PayloadId, Attempt, StartTime, #{tag := Tag} = State) ->
    %% Encode and compress the batch once in this worker. The retry resends
    %% the same bytes, so this worker drops and reports an unencodable event
    %% only once, and the counts that it reports describe what it sends. If
    %% this worker exits during the send, the event server gives the batch to
    %% another worker. That worker encodes the batch again, to the same bytes.
    case encode(OutputEvents, Tag) of
        {ok, JsonEvents, Count} ->
            attempt(Owner, payload(JsonEvents, Count, State), PayloadId, Attempt, StartTime, undefined, State);
        empty ->
            done(Owner, State)
    end.

%% The pipeline chooses the encoding of the body, and gives the dispatcher the
%% headers that describe it. The dispatcher does not change the body.
-spec payload(JsonEvents :: binary(), Count :: pos_integer(), state()) -> payload().
payload(JsonEvents, Count, #{compress_events := true}) ->
    #{
        body => zlib:gzip(JsonEvents),
        headers => [{"Content-Encoding", "gzip"}],
        count => Count,
        json_size => byte_size(JsonEvents)
    };
payload(JsonEvents, Count, #{compress_events := false}) ->
    #{body => JsonEvents, headers => [], count => Count, json_size => byte_size(JsonEvents)}.

%% `PreviousStatus' is the status code of the first attempt's response, if it
%% had one, so that a batch whose retry got no response is still reported with
%% the status of the last response received.
-spec attempt(pid(), payload(), uuid:uuid(), non_neg_integer(), integer(), pos_integer() | undefined, state()) -> state().
attempt(Owner, Payload, PayloadId, Attempt, StartTime, PreviousStatus, State) ->
    #{
        dispatcher := Dispatcher,
        events_uri := Uri,
        dispatcher_state := DispatcherState,
        tag := Tag
    } = State,
    #{body := Body, headers := Headers, count := Count, json_size := Size} = Payload,
    case with_status(Dispatcher:send(DispatcherState, Body, Headers, PayloadId, Uri)) of
        {ok, Date} ->
            %% The table is owned by the event server and may already be gone
            %% while the instance is shutting down.
            _ = (catch ets:insert(ets_table_name(Tag), {last_known_server_time, Date})),
            emit_published(Tag, Count),
            emit_flush(Tag, Count, Size, StartTime, succeeded, undefined),
            done(Owner, State);
        {error, temporary, Reason, StatusCode} when Attempt =:= 0 ->
            emit_send_error(Tag, temporary, StatusCode),
            ?LOG_WARNING("Temporary error sending events (~p); retrying once", [Reason], #{domain => [ldclient]}),
            %% The batch stays outstanding (no `worker_done') until the retry
            %% resolves, so the owner can send it again if this worker exits.
            _ = erlang:send_after(?RETRY_DELAY_MS, self(), {send, Owner, Payload, PayloadId, 1, StartTime, StatusCode}),
            State;
        {error, temporary, Reason, StatusCode} ->
            emit_send_error(Tag, temporary, StatusCode),
            ?LOG_ERROR("Temporary error sending events (~p); retry failed, dropping batch", [Reason], #{domain => [ldclient]}),
            emit_flush(Tag, Count, Size, StartTime, failed, last_response(StatusCode, PreviousStatus)),
            done(Owner, State);
        {error, permanent, Reason, StatusCode} ->
            emit_send_error(Tag, permanent, StatusCode),
            ?LOG_ERROR("Permanent error sending events (~p); dropping batch", [Reason], #{domain => [ldclient]}),
            emit_flush(Tag, Count, Size, StartTime, failed, last_response(StatusCode, PreviousStatus)),
            done(Owner, State)
    end.

%% Tell the owner the batch is resolved, so it stops keeping it and may hand
%% this worker the next one.
-spec done(pid(), state()) -> state().
done(Owner, State) ->
    _ = Owner ! {worker_done, self()},
    State.

%% A dispatcher reports the status code of an HTTP error response; a failure
%% without a response (a network error or a timeout) has none. Anything that is
%% not an HTTP status code is ignored rather than handed to telemetry handlers.
-spec with_status(ldclient_event_dispatch:send_result()) ->
    {ok, integer()} | {error, temporary | permanent, string(), pos_integer() | undefined}.
with_status({error, Type, Reason}) ->
    {error, Type, Reason, undefined};
with_status({error, Type, Reason, StatusCode}) when is_integer(StatusCode), StatusCode >= 100, StatusCode =< 599 ->
    {error, Type, Reason, StatusCode};
with_status({error, Type, Reason, _NotAStatusCode}) ->
    {error, Type, Reason, undefined};
with_status(Result) ->
    Result.

%% The status of the last response received: the retry's if it got one, else
%% the first attempt's.
-spec last_response(pos_integer() | undefined, pos_integer() | undefined) -> pos_integer() | undefined.
last_response(undefined, PreviousStatus) -> PreviousStatus;
last_response(StatusCode, _PreviousStatus) -> StatusCode.

%% @doc Report one failed delivery attempt, with the HTTP status code when the
%% endpoint answered.
%% @end
-spec emit_send_error(atom(), temporary | permanent, pos_integer() | undefined) -> ok.
emit_send_error(Tag, Type, StatusCode) ->
    telemetry:execute([ldclient, events, send_error], #{count => 1}, with_status_code(#{tag => Tag, type => Type}, StatusCode)).

-spec with_status_code(map(), pos_integer() | undefined) -> map().
with_status_code(Metadata, undefined) -> Metadata;
with_status_code(Metadata, StatusCode) -> Metadata#{status_code => StatusCode}.

%% @doc Report how many events were delivered in a batch. Emitted once per
%% successful dispatch (including a successful retry) so it can back a
%% "published events" counter metric. `Count' is the number of events in the
%% request, after any unencodable ones were dropped.
%% @end
-spec emit_published(atom(), non_neg_integer()) -> ok.
emit_published(_Tag, 0) ->
    ok;
emit_published(Tag, Count) ->
    telemetry:execute(
        [ldclient, events, published],
        #{count => Count},
        #{tag => Tag}
    ).

%% @doc Report one delivery attempt per batch, including its retry. The
%% `duration' spans the first attempt through the retry so it can back flush
%% count, batch size, flush duration, sent and failed metrics. A failed batch
%% carries the `status_code' of the last response when the endpoint answered.
%% @end
-spec emit_flush(atom(), non_neg_integer(), non_neg_integer(), integer(), succeeded | failed, pos_integer() | undefined) -> ok.
emit_flush(_Tag, 0, _Size, _StartTime, _Outcome, _StatusCode) ->
    ok;
emit_flush(Tag, Count, Size, StartTime, Outcome, StatusCode) ->
    telemetry:execute(
        [ldclient, events, flush],
        #{
            count => Count,
            size => Size,
            duration => erlang:monotonic_time() - StartTime
        },
        with_status_code(#{tag => Tag, outcome => Outcome}, StatusCode)
    ).

%% @doc Encode a batch, returning the JSON and the number of events in it.
%% If a term in some event cannot be represented as JSON (for example a tuple
%% in custom event data, or a map with a key that is not a binary, atom or
%% integer), drop only those events and report them, instead of crashing the
%% worker and losing the whole batch. jsx raises `badarg' for some such terms
%% and `function_clause' for others, so every error is treated as "not JSON".
%% The summary is the one event that must survive: an unencodable
%% application-supplied default value is replaced by `null' there.
%% @end
-spec encode(OutputEvents :: [map()], Tag :: atom()) -> {ok, binary(), pos_integer()} | empty.
encode([], _Tag) ->
    empty;
encode(OutputEvents, Tag) ->
    try
        {ok, jsx:encode(OutputEvents), length(OutputEvents)}
    catch
        error:_ ->
            Sanitized = [sanitize_summary(E) || E <- OutputEvents],
            Encodable = [E || E <- Sanitized, is_encodable(E)],
            ok = report_unencodable(Tag, length(Sanitized) - length(Encodable)),
            case Encodable of
                [] -> empty;
                _ -> {ok, jsx:encode(Encodable), length(Encodable)}
            end
    end.

%% Report events left out of a batch because they could not be formatted or
%% encoded as JSON.
-spec report_unencodable(atom(), non_neg_integer()) -> ok.
report_unencodable(_Tag, 0) ->
    ok;
report_unencodable(Tag, Dropped) ->
    telemetry:execute([ldclient, events, dropped], #{count => Dropped}, #{tag => Tag, reason => unencodable}),
    ?LOG_ERROR("Dropped ~b events for ~p that could not be formatted or encoded as JSON", [Dropped, Tag], #{domain => [ldclient]}).

%% A summary carries, per flag, the default value the application passed to the
%% first evaluation of that flag in the window, and for an unknown flag (or a
%% flag with an invalid variation) that default is also the counter's value.
%% Those are the only parts of a summary the application controls; if one is
%% not JSON, send `null' in its place rather than lose every flag's counters.
-spec sanitize_summary(map()) -> map().
sanitize_summary(#{<<"kind">> := <<"summary">>, <<"features">> := Features} = Summary) ->
    Summary#{<<"features">> := maps:map(fun(_FlagKey, #{default := Default, counters := Counters} = Flag) ->
        Flag#{
            default := encodable_or_null(Default),
            counters := [Counter#{value := encodable_or_null(Value)} || #{value := Value} = Counter <- Counters]
        }
    end, Features)};
sanitize_summary(Event) ->
    Event.

-spec encodable_or_null(term()) -> term().
encodable_or_null(Term) ->
    case is_encodable(Term) of
        true -> Term;
        false -> null
    end.

-spec is_encodable(term()) -> boolean().
is_encodable(Term) ->
    try
        _ = jsx:encode(Term),
        true
    catch
        error:_ -> false
    end.

-spec ets_table_name(Tag :: atom()) -> atom().
ets_table_name(Tag) -> list_to_atom(?TABLE_PREFIX ++ atom_to_list(Tag)).
