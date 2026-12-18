%%-------------------------------------------------------------------
%% @doc `ldclient_instance' module
%% @private
%% @end
%%-------------------------------------------------------------------

-module(ldclient_instance).

%% API
-export([start/3]).
-export([stop/1]).
-export([stop_all/0]).
-export([update_processor_initialized/1]).
-export([feature_store_initialized/1]).

-type options() :: #{
    base_uri => string(),
    stream_uri => string(),
    feature_store => atom(),
    events_uri => string(),
    events_capacity => pos_integer(),
    %% Maximum number of full-fidelity events held in the in-memory buffer
    %% before new events are dropped. Defaults to 10000.
    events_flush_interval => pos_integer(),
    %% How often, in milliseconds, the SDK sends the buffered events.
    %% Defaults to 30000.
    context_keys_capacity => pos_integer(),
    private_attributes => ldclient_config:private_attributes(),
    stream => boolean(),
    polling_interval => pos_integer(),
    polling_update_requestor => atom(),
    offline => boolean(),
    redis_host => string(),
    redis_port => pos_integer(),
    redis_database => integer(),
    redis_username => string() | undefined,
    redis_password => string(),
    redis_prefix => string(),
    redis_tls => [ssl:tls_option()] | undefined,
    use_ldd => boolean(),
    cache_ttl => integer(),
    send_events => boolean(),
    compress_events => boolean(),
    %% When true, the SDK compresses analytics event payloads with gzip.
    %% Defaults to true. Relay Proxy versions before 8.9 cannot accept
    %% compressed events. If you send events through the Relay Proxy, set
    %% this option to false.
    file_datasource => boolean(),
    file_paths => [string() | binary()],
    file_auto_update => boolean(),
    file_poll_interval => pos_integer(),
    file_allow_duplicate_keys => boolean(),
    http_options => ldclient_config:http_options(),
    testdata_tag => atom(),
    datasource => atom()
}.
%% Options for starting an SDK instance

-export_type([options/0]).

%%===================================================================
%% API
%%===================================================================

%% @doc Start a client instance
%%
%% @end
-spec start(Tag :: atom(), SdkKey :: string(), Options :: options()) ->
    ok | {error, already_started | start_failed, term()}.
start(Tag, SdkKey, Options) ->
    % Parse options into settings
    Settings = ldclient_config:parse_options(SdkKey, Options),
    ok = ldclient_config:register(Tag, Settings),
    % The instance supervisor starts all parts of the instance.
    case start_testdata_server(Settings) of
        ok -> start_child(Tag, Settings);
        {error, Reason} -> start_failed(Tag, Settings, Reason)
    end.

%% @doc Stop a client instance
%%
%% @end
-spec stop(Tag :: atom()) -> ok.
stop(Tag) when is_atom(Tag) ->
    FeatureStore = ldclient_config:get_value(Tag, feature_store),
    % The instance supervisor stops all parts of the instance.
    SupName = ldclient_instance_sup:name(Tag),
    ok = supervisor:terminate_child(ldclient_sup, SupName),
    ok = supervisor:delete_child(ldclient_sup, SupName),
    true = ldclient_update_processor_state:delete_states(Tag, FeatureStore),
    ldclient_config:unregister(Tag).

%% @doc Stop all client instances
%%
%% @end
-spec stop_all() -> ok.
stop_all() ->
    Tags = ldclient_config:get_registered_tags(),
    lists:foreach(fun stop/1, Tags).

%% @doc Whether an instance's update processor has initialized
%%
%% @end
-spec update_processor_initialized(Tag :: atom()) -> boolean().
update_processor_initialized(Tag) ->
    ldclient_update_processor_state:get_initialized_state(Tag).

%% @doc Whether an instance's feature store has initialized
%%
%% @end
-spec feature_store_initialized(Tag :: atom()) -> boolean().
feature_store_initialized(Tag) ->
    ldclient_update_processor_state:get_storage_initialized_state(Tag).

%%===================================================================
%% Internal functions
%%===================================================================

-spec start_child(Tag :: atom(), Settings :: map()) ->
    ok | {error, already_started | start_failed, term()}.
start_child(Tag, Settings) ->
    case supervisor:start_child(ldclient_sup, ldclient_instance_sup:child_spec(Tag)) of
        {ok, _} ->
            ok;
        {error, {already_started, Pid}} ->
            {error, already_started, Pid};
        {error, already_present} ->
            %% The instance exists but its supervisor is between restart
            %% attempts; it keeps its settings.
            {error, already_started, restarting};
        {error, Reason} ->
            start_failed(Tag, Settings, Reason)
    end.

%% Nothing of the instance exists once its supervisor failed to start,
%% except the settings registered above and the states.
-spec start_failed(Tag :: atom(), Settings :: map(), Reason :: term()) -> {error, start_failed, term()}.
start_failed(Tag, #{feature_store := FeatureStore}, Reason) ->
    true = ldclient_update_processor_state:delete_states(Tag, FeatureStore),
    ok = ldclient_config:unregister(Tag),
    {error, start_failed, Reason}.

%% A testdata data source sends the flags of a test data server to the
%% instance. The test data servers are children of ldclient_sup, and one
%% server can serve many instances. The update processor of the instance
%% cannot start the server, because it starts inside a call to ldclient_sup.
%% So the start adds the server first.
-spec start_testdata_server(Settings :: map()) -> ok | {error, term()}.
start_testdata_server(#{datasource := testdata, testdata_tag := TestDataTag}) ->
    case supervisor:start_child(ldclient_sup, ldclient_testdata:child_spec(TestDataTag, [])) of
        {ok, _} -> ok;
        {error, {already_started, _}} -> ok;
        {error, _} = Error -> Error
    end;
start_testdata_server(_Settings) ->
    ok.
