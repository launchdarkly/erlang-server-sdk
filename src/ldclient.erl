%%-------------------------------------------------------------------
%% @doc `ldclient' module
%%
%% Acts as an interface to most common SDK functions: starting and stopping
%% client instances, and evaluating feature flags for contexts.
%%
%% Most use cases only need a single client instance for the lifetime of
%% their application. Consider using multiple instances only if you need to
%% simultaneously access more than one environment. Do not start an instance
%% every time you need to make a variation or other SDK call.
%%
%% == Analytics events ==
%%
%% Evaluations and the `identify' and `track' calls do not wait for the
%% delivery of analytics events. The SDK buffers the events and sends them
%% every `events_flush_interval' milliseconds. When the buffer holds
%% `events_capacity' events, the SDK drops new full-fidelity events, but the
%% summary event still counts their evaluations. When the SDK cannot accept
%% events, for example because they arrive faster than it can process them,
%% it discards new events of every kind. These are shed events. Use
%% `flush/1' or `flush/2' to send the buffered events now.
%%
%% == Telemetry ==
%%
%% The SDK emits these `telemetry' events. The metadata of each event contains
%% the instance `tag'. Durations are in native time units. Use
%% `erlang:convert_time_unit/3' to convert them.
%%
%% <ul>
%%   <li>`[ldclient, evaluation, stop]' - a flag evaluation completed.
%%       Measurement: `duration'. Metadata: `flag_key' and `variation' (the
%%       variation index, or `null').</li>
%%   <li>`[ldclient, events, flush]' - the SDK delivered or discarded a batch
%%       of events. Measurements: `count' (events in the batch), `size' (bytes
%%       of the JSON payload) and `duration' (the time to deliver the batch,
%%       retries included). Metadata: `outcome' (`succeeded' or `failed') and,
%%       after an HTTP error response, `status_code'. The SDK does not send a
%%       `failed' batch again.</li>
%%   <li>`[ldclient, events, published]' - the SDK delivered a batch of
%%       events. Measurement: `count'.</li>
%%   <li>`[ldclient, events, send_error]' - an attempt to deliver a batch
%%       failed. Measurement: `count' (`1'). Metadata: `type' (`temporary',
%%       `permanent' or `worker_exit') and, after an HTTP error response,
%%       `status_code'.</li>
%%   <li>`[ldclient, events, dropped]' - the number of events that the SDK
%%       discarded before delivery since the previous report, one report for
%%       each `reason'. Measurement: `count'. Metadata: `reason', which is
%%       `capacity' (the buffer was full, and the summary still counts the
%%       evaluations) or `unencodable' (the event could not be encoded as
%%       JSON).</li>
%%   <li>`[ldclient, events, shed]' - the number of shed events since the
%%       previous report. Measurement: `count'. The summary does not count
%%       the evaluations among them, and `dropped' does not include
%%       them.</li>
%%   <li>`[ldclient, events, flush_skipped]' - a flush found all delivery
%%       workers busy. The flush runs when a worker is free. Measurement:
%%       `count' (`1').</li>
%%   <li>`[ldclient, events, pool_size]' - the number of delivery workers
%%       changed. Measurement: `workers'. Metadata: `direction' (`initial',
%%       `up' or `down').</li>
%% </ul>
%% @end
%%-------------------------------------------------------------------

-module(ldclient).

-include_lib("kernel/include/logger.hrl").

%% API
-export([start_instance/1]).
-export([start_instance/2]).
-export([start_instance/3]).
-export([stop_all_instances/0]).
-export([stop_instance/0]).
-export([stop_instance/1]).
-export([is_offline/1]).
-export([initialized/1]).
-export([variation/3]).
-export([variation/4]).
-export([variation_detail/3]).
-export([variation_detail/4]).
-export([all_flags_state/1]).
-export([all_flags_state/2]).
-export([all_flags_state/3]).
-export([identify/1]).
-export([identify/2]).
-export([track/3]).
-export([track/4]).
-export([track_metric/4]).
-export([track_metric/5]).
-export([flush/1]).
-export([flush/2]).

%% Constants
-define(DEFAULT_INSTANCE_NAME, default).

%%===================================================================
%% API
%%===================================================================

%% @doc Start client with default options
%%
%% The SDK key is required to connect. Default streamer URL, storage backend
%% and instance name `default' will be used.
%% @end
-spec start_instance(SdkKey :: string()) -> ok | {error, atom(), term()}.
start_instance(SdkKey) ->
    start_instance(SdkKey, ?DEFAULT_INSTANCE_NAME).

%% @doc Start client with custom name or options
%%
%% When `TagOrOptions' is an atom, the instance is started with that name. When
%% it's a map, it can be used to start with custom options.
%% @end
-spec start_instance(SdkKey :: string(), TagOrOptions :: atom() | map()) ->
    ok | {error, atom(), term()}.
start_instance(SdkKey, Tag) when is_list(SdkKey), is_atom(Tag) ->
    start_instance(SdkKey, Tag, #{});
start_instance(SdkKey, Options) when is_list(SdkKey), is_map(Options) ->
    start_instance(SdkKey, ?DEFAULT_INSTANCE_NAME, Options).

%% @doc Start client with custom name and options
%%
%% Specify both custom client name and options when starting the client.
%%
%% Returns `{error, already_started, Pid}' when an instance with this tag is
%% running, and `{error, already_started, restarting}' while the instance
%% restarts. Returns `{error, start_failed, Reason}' when the instance cannot
%% start. In that case no part of the instance stays running.
%% @end
-spec start_instance(SdkKey :: string(), Tag :: atom(), Options :: map()) ->
    ok | {error, atom(), term()}.
start_instance(SdkKey, Tag, Options) when is_list(SdkKey), is_atom(Tag), is_map(Options) ->
    ldclient_instance:start(Tag, SdkKey, Options).

%% @doc Stop all client instances
%%
%% @end
-spec stop_all_instances() -> ok.
stop_all_instances() ->
    ldclient_instance:stop_all().

%% @doc Stop client instance
%%
%% Stops the default client instance.
%% @end
-spec stop_instance() -> ok | {error, not_found, term()}.
stop_instance() ->
    stop_instance(?DEFAULT_INSTANCE_NAME).

%% @doc Stop client with the custom name
%%
%% This is useful if a client instance was started with a custom name.
%% @end
-spec stop_instance(Tag :: atom()) -> ok | {error, not_found, term()}.
stop_instance(Tag) when is_atom(Tag) ->
    ldclient_instance:stop(Tag).

%% @doc Returns whether the LaunchDarkly client is in offline mode.
%%
%% In some situations, you might want to stop making remote calls to LaunchDarkly and 
%% fall back to default values for your feature flags, this tells you whether only default 
%% values will be returned.
%% @end
-spec is_offline(Tag :: atom()) -> boolean().
is_offline(Tag) ->
    ldclient_config:get_value(Tag, offline).

%% @doc Returns whether the LaunchDarkly client has initialized.
%%
%% If this value is true, it means the client has succeeded at some point in connecting to LaunchDarkly and
%% has received feature flag data. It could still have encountered a connection problem after that point, so
%% this does not guarantee that the flags are up to date. Alternatively, it could also mean that the client
%% is in offline mode.
%%
%% If this value is false, it means the client has not yet connected to LaunchDarkly, or has permanently
%% failed. In this state, feature flag evaluations will always return default values.
%% @end
-spec initialized(Tag :: atom()) -> boolean().
initialized(Tag) ->
    IsOffline = is_offline(Tag),
    UpdateProcessorInitialized = ldclient_instance:update_processor_initialized(Tag),
    IsOffline or UpdateProcessorInitialized.

%% @doc Evaluate given flag key for given context
%%
%% Evaluates the flag and returns the resulting variation value. The default
%% value will be returned in case of any errors.
%% @end
-spec variation(FlagKey :: binary(), Context :: ldclient_user:user() | ldclient_context:context(), DefaultValue :: ldclient_eval:result_value()) ->
    ldclient_eval:result_value().
variation(FlagKey, Context, DefaultValue) when is_binary(FlagKey), is_map(Context) ->
     variation(FlagKey, ensure_context(Context), DefaultValue, ?DEFAULT_INSTANCE_NAME).

%% @doc Evaluate given flag key for given context and given client instance
%%
%% Evaluates the flag and returns the resulting variation value. The default
%% value will be returned in case of any errors.
%% @end
-spec variation(FlagKey :: binary(), Context :: ldclient_user:user() | ldclient_context:context(), DefaultValue :: ldclient_eval:result_value(), Tag :: atom()) ->
    ldclient_eval:result_value().
variation(FlagKey, Context, DefaultValue, Tag) when is_binary(FlagKey), is_map(Context) ->
    % Get evaluation result detail
    Start = erlang:monotonic_time(),
    {{Index, Value, _Reason}, Events} = ldclient_eval:flag_key_for_context(Tag, FlagKey, ensure_context(Context), DefaultValue),
    ok = emit_evaluation_event(Tag, FlagKey, Index, erlang:monotonic_time() - Start),
    % Send events
    SendEventsFun = fun(Event) -> ldclient_event_server:add_event(Tag, Event, #{}) end,
    lists:foreach(SendEventsFun, Events),
    % Return evaluation result
    Value.

%% @doc Evaluate given flag key for given context
%%
%% Evaluates the flag and returns the result detail containing the variation
%% index, value, and reason why the specific result was chosen. The default
%% value will be returned in case of any errors.
%% @end
-spec variation_detail(FlagKey :: binary(), Context :: ldclient_user:user() | ldclient_context:context(), DefaultValue :: ldclient_eval:result_value()) ->
    ldclient_eval:detail().
variation_detail(FlagKey, Context, DefaultValue) when is_binary(FlagKey), is_map(Context) ->
    variation_detail(FlagKey, ensure_context(Context), DefaultValue, ?DEFAULT_INSTANCE_NAME).

%% @doc Evaluate given flag key for given context and given client instance
%%
%% Evaluates the flag and returns the result detail containing the variation
%% index, value, and reason why the specific result was chosen. The default
%% value will be returned in case of any errors.
%% @end
-spec variation_detail(FlagKey :: binary(), Context :: ldclient_user:user() | ldclient_context:context(), DefaultValue :: ldclient_eval:result_value(), Tag :: atom()) ->
    ldclient_eval:detail().
variation_detail(FlagKey, Context, DefaultValue, Tag) when is_binary(FlagKey), is_map(Context) ->
    % Get evaluation result detail
    Start = erlang:monotonic_time(),
    {Detail = {Index, _Value, _Reason}, Events} = ldclient_eval:flag_key_for_context(Tag, FlagKey, ensure_context(Context), DefaultValue),
    ok = emit_evaluation_event(Tag, FlagKey, Index, erlang:monotonic_time() - Start),
    % Send events
    SendEventsFun = fun(Event) -> ldclient_event_server:add_event(Tag, Event, #{include_reasons => true}) end,
    lists:foreach(SendEventsFun, Events),
    % Return evaluation detail
    Detail.

%% @doc Evaluate all flags for a given context and return their values
%%
%% Evaluates all existing flags, but does not create any events as a side
%% effect of the evaluation. It returns a map of flag keys to evaluated values.
%% @end
-spec all_flags_state(Context :: ldclient_user:user() | ldclient_context:context()) -> ldclient_eval:feature_flags_state().
all_flags_state(Context) ->
    all_flags_state(Context, ?DEFAULT_INSTANCE_NAME).

%% @doc Evaluate all flags for a given context and given client instance
%%
%% Evaluates all existing flags, but does not create any events as a side
%% effect of the evaluation. It returns a map of flag keys to evaluated values.
%% @end
-spec all_flags_state(Context :: ldclient_user:user() | ldclient_context:context(), Tag :: atom()) -> ldclient_eval:feature_flags_state().
all_flags_state(Context, Tag) ->
    ldclient_eval:all_flags_eval(ensure_context(Context), Tag).

%% @doc Returns an object that encapsulates the state of all feature flags for a given context.
%%
%% This includes the flag values, and also metadata that can be used on the front end.
%% The most common use case for this method is to bootstrap a set of client-side feature flags from a
%% back-end service.
%%
%% If you are not using this to boostrap a client, then you likely want all_flags_state/1 or all_flags_state/2.
%% @end
-spec all_flags_state(Context :: ldclient_user:user() | ldclient_context:context(),
    Options :: ldclient_eval:all_flags_state_options(), Tag :: atom()) -> ldclient_eval:feature_flags_state().
all_flags_state(Context, Options, Tag) ->
    ldclient_eval:all_flags_state(ensure_context(Context), Options, Tag).

%% @doc Identify reports details about a context
%%
%% This function uses the default client instance.
%% @end
-spec identify(Context :: ldclient_user:user() | ldclient_context:context()) -> ok.
identify(Context) ->
    identify(ensure_context(Context), ?DEFAULT_INSTANCE_NAME).

%% @doc Identify reports details about a context
%%
%% This is useful to report context to a specific client instance.
%% @end
-spec identify(Context :: ldclient_user:user() | ldclient_context:context(), Tag :: atom()) -> ok.
identify(Context, Tag) when is_atom(Tag) ->
    ConvertedContext = ensure_context(Context),
    when_is_valid_context(ConvertedContext, false, fun() ->
        Event = ldclient_event:new_identify(ConvertedContext),
        ldclient_event_server:add_event(Tag, Event, #{})
    end).

%% @doc Track reports that a context has performed an event
%%
%% Custom data can be attached to the event.
%% @end
-spec track(Key :: binary(), Context :: ldclient_user:user() | ldclient_context:context(), Data :: ldclient_event:event_data()) -> ok.
track(Key, Context, Data) when is_binary(Key), is_map(Data) ->
    track(Key, ensure_context(Context), Data, ?DEFAULT_INSTANCE_NAME).

%% @doc Track reports that a context has performed an event
%%
%% This is useful for specifying a specific client instance.
%% @end
-spec track(Key :: binary(), Context :: ldclient_user:user() | ldclient_context:context(), Data :: ldclient_event:event_data(), Tag :: atom()) -> ok.
track(Key, Context, Data, Tag) when is_atom(Tag), is_binary(Key) ->
    ConvertedContext = ensure_context(Context),
    when_is_valid_context(ConvertedContext, false, fun() ->
        Event = ldclient_event:new_custom(Key, ensure_context(Context), Data),
        ldclient_event_server:add_event(Tag, Event, #{})
    end).


%% @doc Reports that a context has performed an event, and associates it with a numeric value.
%%
%% This value is used by the LaunchDarkly experimentation feature in numeric custom metrics, and will also
%% be returned as part of the custom event for Data Export.
%%
%% Custom data can also be attached to the event.
%% @end
-spec track_metric(Key :: binary(), Context :: ldclient_user:user() | ldclient_context:context(), ldclient_event:event_data(), Metric :: number()) -> ok.
track_metric(Key, Context, Data, Metric) ->
    track_metric(Key, ensure_context(Context), Data, Metric, ?DEFAULT_INSTANCE_NAME).

%% @doc Reports that a context has performed an event, and associates it with a numeric value.
%%
%% This value is used by the LaunchDarkly experimentation feature in numeric custom metrics, and will also
%% be returned as part of the custom event for Data Export.
%%
%% Custom data can also be attached to the event.
%% @end
-spec track_metric(Key :: binary(), Context :: ldclient_user:user() | ldclient_context:context(), ldclient_event:event_data(), Metric :: number(), Tag :: atom()) -> ok.
track_metric(Key, Context, Data, Metric, Tag) ->
    ConvertedContext = ensure_context(Context),
    when_is_valid_context(ConvertedContext, false, fun() ->
        Event = ldclient_event:new_custom(Key, ensure_context(Context), Data, Metric),
        ldclient_event_server:add_event(Tag, Event, #{})
    end).

%% @doc Flush the buffered events of the default client instance
%%
%% See `flush/2'.
%% @end
-spec flush(Wait :: async) -> ok;
           (Timeout :: 1..4294967295) -> ok | {error, timeout}.
flush(Wait) ->
    flush(Wait, ?DEFAULT_INSTANCE_NAME).

%% @doc Flush the buffered events of a client instance
%%
%% Sends the buffered analytics events and the summary of flag evaluations now,
%% instead of at the end of the flush interval.
%%
%% With `async', the function returns immediately and does not wait for the
%% delivery. The flush request goes into the queue of requests that the SDK
%% has not processed yet. Evaluations and the `identify' and `track' calls also
%% put requests into this queue. If the queue is full, the SDK discards the
%% flush request. The next scheduled flush then sends the buffered events.
%%
%% With a timeout in milliseconds, the function waits until the delivery of
%% all analytics events that were buffered before the call is complete. It
%% then returns `ok'. A delivery is complete when it succeeds, or when it fails
%% and the SDK does not try it again. If the timeout expires first, the
%% function returns `{error, timeout}' and the delivery continues. The timeout
%% must be an integer from 1 to 4294967295, which is about 49.7 days. The
%% function also returns `ok' if the instance is not running, or if it stops
%% during the wait, because the instance then holds no analytics events.
%%
%% Do not call this function with a timeout from a handler of an
%% `[ldclient, events, ...]' `telemetry' event. The SDK emits these events in
%% its own processes. If the event server emits the event, the call exits with
%% `calling_self', and `telemetry' detaches a handler that does not catch the
%% exit. If an event worker emits the event, the call stops that worker from
%% sending events until the timeout expires.
%%
%% If the instance is offline, or `send_events' is `false', the function does
%% nothing and returns `ok'.
%% @end
-spec flush(Wait :: async, Tag :: atom()) -> ok;
           (Timeout :: 1..4294967295, Tag :: atom()) -> ok | {error, timeout}.
flush(async, Tag) when is_atom(Tag) ->
    ldclient_event_server:flush(Tag);
flush(Timeout, Tag) when is_integer(Timeout), Timeout > 0, Timeout =< 16#FFFFFFFF, is_atom(Tag) ->
    ldclient_event_server:flush_and_wait(Tag, Timeout).

%% @doc Take a context or a context and return a context.
%%
%% If the context cannot be converted, then
%% @end
-spec ensure_context(UserOrContext :: ldclient_user:user() | ldclient_context:context()) -> ldclient_context:context().
ensure_context(#{kind := _Kind} = ContextOrContext) -> ContextOrContext;
ensure_context(UserOrContext) ->
    case maps:is_key(key, UserOrContext) of
        %% We allow legacy users to have an empty key, but we log it.
        false -> ?LOG_WARNING("Context key is blank. Flag evaluation will proceed, but the context will not be stored in Launchdarkly", #{domain => [ldclient]});
        true -> ok
    end,
    ldclient_context:new_from_user(UserOrContext).

%% @doc High order function that calls a function when a context is valid, otherwise returns true.
%%
%% @end
-spec when_is_valid_context(Context :: ldclient_context:context(), AllowEmptyKey :: boolean(), Fun :: function()) -> ok.
when_is_valid_context(Context, AllowEmptyKey, Fun) ->
    case ldclient_context:is_valid(Context, AllowEmptyKey) of
        true -> Fun();
        false -> ok
    end.

%% @doc Emit the flag evaluation timing event.
%%
%% `Duration' is in native time units, the same convention as `telemetry:span/3'.
%% @private
%% @end
-spec emit_evaluation_event(
    Tag :: atom(),
    FlagKey :: binary(),
    VariationIndex :: non_neg_integer() | null,
    Duration :: integer()
) -> ok.
emit_evaluation_event(Tag, FlagKey, VariationIndex, Duration) ->
    telemetry:execute(
        [ldclient, evaluation, stop],
        #{duration => Duration},
        #{tag => Tag, flag_key => FlagKey, variation => VariationIndex}
    ).
