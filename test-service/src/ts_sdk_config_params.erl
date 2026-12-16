%-------------------------------------------------------------------
%% @doc `ts_sdk_config_params' module
%%
%% Parsers and types for configuration parameters.
%% @private
%% @end
%%-------------------------------------------------------------------

-module(ts_sdk_config_params).

-export([
    parse_config_params/1,
    to_ldclient_options/1
]).

-type sdk_config_params() :: #{
    credential => binary() | undefined,
    start_wait_time_ms => pos_integer() | undefined, %% TODO: Implement
    init_can_fail => boolean(), %% TODO: Implement
    streaming => sdk_config_streaming_params(),
    polling => sdk_config_polling_params(),
    events => sdk_config_event_params(),
    tags => sdk_config_tags_params(),
    tls => sdk_config_tls_params() | undefined,
    service_endpoints => sdk_config_service_endpoints_params(),
    persistent_data_store => sdk_config_persistent_data_store_params() | undefined
}.

%% The harness sends a persistent store only of the types in the service capabilities.
%% This service supports only Redis.
-type sdk_config_persistent_data_store_params() :: #{
    dsn := binary(),
    prefix := binary() | undefined,
    cache_mode := binary(),
    cache_ttl := non_neg_integer() | undefined
}.

-type sdk_config_service_endpoints_params() :: #{
    streaming => binary() | undefined,
    polling => binary() | undefined,
    events => binary() | undefined
}.

-type sdk_config_streaming_params() :: #{
    base_uri => binary() | undefined,
    initial_retry_delay_ms => pos_integer() | undefined %% Not supported
}.

-type sdk_config_polling_params() :: #{
    base_uri => binary() | undefined,
    poll_interval_ms => pos_integer() | undefined
}.

-type sdk_config_event_params() :: #{
    enabled => boolean(),
    base_uri => binary() | undefined,
    capacity => pos_integer() | undefined,
    enable_diagnostics => true | false | undefined, %% Not supported
    all_attributes_private => true | false | undefined,
    global_private_attributes => [any()] | undefined,
    flush_interval_ms => pos_integer() | undefined,
    enable_gzip => boolean() | undefined
}.

-type sdk_config_tags_params() :: #{
    application_id => binary() | undefined,
    application_version => binary() | undefined
}.

-type sdk_config_tls_params() :: #{
    skip_verify_peer => boolean(),
    custom_ca_file => binary() | undefined
}.

-export_type([sdk_config_params/0]).
-export_type([sdk_config_streaming_params/0]).
-export_type([sdk_config_event_params/0]).
-export_type([sdk_config_tags_params/0]).
-export_type([sdk_config_tls_params/0]).
-export_type([sdk_config_service_endpoints_params/0]).
-export_type([sdk_config_persistent_data_store_params/0]).

-spec null_to_undefined(Item :: any()) -> any().
null_to_undefined(null) -> undefined;
null_to_undefined(Item) -> Item.

-spec map_get_null_default(Name :: binary(), Map :: map(), Default :: any()) -> any().
map_get_null_default(Name, Map, Default) ->  null_to_undefined(maps:get(Name, Map, Default)).

-spec parse_config_params(Params :: map()) -> sdk_config_params().
parse_config_params(Params) ->
    Credential = map_get_null_default(<<"credential">>, Params, undefined),
    StartWaitTimeMS = map_get_null_default(<<"startWaitTimeMs">>, Params, undefined),
    InitCanFail = map_get_null_default(<<"initCanFail">>, Params, undefined),
    Streaming = parse_config_streaming_params(Params),
    Polling = parse_config_polling_params(Params),
    Events = parse_config_events_params(Params),
    Tags = parse_config_tag_params(Params),
    Tls = parse_config_tls_params(Params),
    ServiceEndpoints = parse_config_service_endpoints_params(Params),
    PersistentDataStore = parse_config_persistent_data_store_params(Params),
    #{
        credential => Credential,
        start_wait_time_ms => StartWaitTimeMS,
        init_can_fail => InitCanFail,
        streaming => Streaming,
        events => Events,
        tags => Tags,
        polling => Polling,
        tls => Tls,
        service_endpoints => ServiceEndpoints,
        persistent_data_store => PersistentDataStore
    }.

-spec parse_config_persistent_data_store_params(Params :: map()) ->
    sdk_config_persistent_data_store_params() | undefined.
parse_config_persistent_data_store_params(#{<<"persistentDataStore">> := #{
    <<"store">> := #{<<"type">> := <<"redis">>} = Store
} = StoreParams} = _Params) ->
    Cache = map_get_null_default(<<"cache">>, StoreParams, #{}),
    #{
        dsn => maps:get(<<"dsn">>, Store),
        prefix => map_get_null_default(<<"prefix">>, Store, undefined),
        cache_mode => map_get_null_default(<<"mode">>, Cache, undefined),
        cache_ttl => map_get_null_default(<<"ttl">>, Cache, undefined)
    };
parse_config_persistent_data_store_params(#{<<"persistentDataStore">> := #{
    <<"store">> := #{<<"type">> := Type}
}} = _Params) ->
    error({unsupported_persistent_store_type, Type});
parse_config_persistent_data_store_params(_Params) ->
    undefined.

-spec parse_config_service_endpoints_params(Params :: map()) -> sdk_config_service_endpoints_params().
parse_config_service_endpoints_params(#{<<"serviceEndpoints">> := Endpoints} = _Params) when is_map(Endpoints) ->
    #{
        streaming => map_get_null_default(<<"streaming">>, Endpoints, undefined),
        polling => map_get_null_default(<<"polling">>, Endpoints, undefined),
        events => map_get_null_default(<<"events">>, Endpoints, undefined)
    };
parse_config_service_endpoints_params(_Params) ->
    #{streaming => undefined, polling => undefined, events => undefined}.

-spec parse_config_tag_params(Params :: map()) -> sdk_config_tags_params().
parse_config_tag_params(#{<<"tags">> := Tags} = _Params) when is_map(Tags) ->
    ApplicationId = map_get_null_default(<<"applicationId">>, Tags, undefined),
    ApplicationVersion = map_get_null_default(<<"applicationVersion">>, Tags, undefined),
    #{
        application_id => ApplicationId,
        application_version => ApplicationVersion
    };
parse_config_tag_params(_Params) -> #{}.

-spec parse_config_streaming_params(Params :: map()) -> sdk_config_streaming_params().
parse_config_streaming_params(#{<<"streaming">> := StreamingParams} = _Params) when is_map(StreamingParams) ->
    BaseUri = map_get_null_default(<<"baseUri">>, StreamingParams, undefined),
    InitialRetryDelayMs = map_get_null_default(<<"initialRetryDelayMs">>, StreamingParams, undefined),
    #{
        base_uri => BaseUri,
        initial_retry_delay_ms => InitialRetryDelayMs
    };
parse_config_streaming_params(_Params) -> #{base_uri => undefined, initial_retry_delay_ms => undefined}.

-spec parse_config_polling_params(Params :: map()) -> sdk_config_polling_params().
parse_config_polling_params(#{<<"polling">> := StreamingParams} = _Params) when is_map(StreamingParams) ->
    BaseUri = map_get_null_default(<<"baseUri">>, StreamingParams, undefined),
    PollIntervalMs = map_get_null_default(<<"pollIntervalMs">>, StreamingParams, undefined),
    #{
        base_uri => BaseUri,
        poll_interval_ms => PollIntervalMs
    };
parse_config_polling_params(_Params) -> #{base_uri => undefined, poll_interval_ms => undefined}.

-spec parse_config_events_params(Params :: map()) -> sdk_config_event_params().

parse_config_events_params(#{<<"events">> := EventParams} = _Params) when EventParams =/= null  ->
    BaseUri = map_get_null_default(<<"baseUri">>, EventParams, undefined),
    Capacity = map_get_null_default(<<"capacity">>, EventParams, undefined),
    EnableDiagnostics = map_get_null_default(<<"enableDiagnostics">>, EventParams, undefined),
    AllAttributesPrivate = map_get_null_default(<<"allAttributesPrivate">>, EventParams, undefined),
    GlobalPrivateAttributes = map_get_null_default(<<"globalPrivateAttributes">>, EventParams, undefined),
    FlushIntervalMS = map_get_null_default(<<"flushIntervalMs">>, EventParams, undefined),
    EnableGzip = map_get_null_default(<<"enableGzip">>, EventParams, undefined),
    #{
        enabled => true,
        base_uri => BaseUri,
        capacity => Capacity,
        enable_diagnostics => EnableDiagnostics,
        all_attributes_private => AllAttributesPrivate,
        global_private_attributes => GlobalPrivateAttributes,
        flush_interval_ms => FlushIntervalMS,
        enable_gzip => EnableGzip
    };
%% Events are disabled when the events configuration is omitted or null.
parse_config_events_params(_Params) ->
    #{
        enabled => false,
        base_uri => undefined,
        capacity => undefined,
        enable_diagnostics => undefined,
        all_attributes_private => undefined,
        global_private_attributes => undefined,
        flush_interval_ms => undefined,
        enable_gzip => undefined
    }.

parse_config_tls_params(#{<<"tls">> := TlsParams} = _Params) when is_map(TlsParams) ->
    SkipVerifyPeer = map_get_null_default(<<"skipVerifyPeer">>, TlsParams, false),
    CustomCAFile = map_get_null_default(<<"customCAFile">>, TlsParams, undefined),
    #{
        skip_verify_peer => SkipVerifyPeer,
        custom_ca_file => CustomCAFile
    };
parse_config_tls_params(_Params) ->
    undefined.

-spec to_ldclient_options(Configuration :: sdk_config_params()) -> map().
to_ldclient_options(Configuration) ->
    WithServiceEndpoints = add_service_endpoints(Configuration, #{}),
    WithSendEvents = add_send_events(Configuration, WithServiceEndpoints),
    WithCompressEvents = add_compress_events(Configuration, WithSendEvents),
    WithEventsUri = add_events_uri(Configuration, WithCompressEvents),
    WithStreamUri = add_stream_uri(Configuration, WithEventsUri),
    WithEventsCapacity = add_events_capacity(Configuration, WithStreamUri),
    WithPrivateAttributes = add_private_attributes(Configuration, WithEventsCapacity),
    WithFlushInterval = add_events_flush_interval(Configuration, WithPrivateAttributes),
    WithStreamRetryDelay = add_stream_retry_delay(Configuration, WithFlushInterval),
    WithTags = add_tags_config(Configuration, WithStreamRetryDelay),
    WithPollingUri = add_polling_uri(Configuration, WithTags),
    WithPollingInterval = add_poll_interval(Configuration, WithPollingUri),
    WithTlsConfig = add_tls_config(Configuration, WithPollingInterval),
    WithPersistentStore = add_persistent_data_store(Configuration, WithTlsConfig),
    WithDaemonMode = add_daemon_mode(Configuration, WithPersistentStore),
    WithDaemonMode.

%% With a persistent store and no data source, the SDK reads only from the store.
-spec add_daemon_mode(Configuration :: sdk_config_params(), Options :: map()) -> map().
add_daemon_mode(#{
    persistent_data_store := #{},
    streaming := #{base_uri := undefined},
    polling := #{base_uri := undefined},
    service_endpoints := #{streaming := undefined, polling := undefined, events := undefined}
} = _Configuration, Options) ->
    Options#{use_ldd => true};
add_daemon_mode(_Configuration, Options) -> Options.

-spec add_persistent_data_store(Configuration :: sdk_config_params(), Options :: map()) -> map().
add_persistent_data_store(#{persistent_data_store := #{
    dsn := Dsn,
    prefix := Prefix,
    cache_mode := CacheMode,
    cache_ttl := CacheTtl
}} = _Configuration, Options) ->
    #{host := Host, port := Port} = uri_string:parse(Dsn),
    WithStore = Options#{
        feature_store => ldclient_storage_redis,
        redis_host => binary_to_list(Host),
        redis_port => Port,
        cache_ttl => to_cache_ttl(CacheMode, CacheTtl)
    },
    case Prefix of
        undefined -> WithStore;
        _ -> WithStore#{redis_prefix => binary_to_list(Prefix)}
    end;
add_persistent_data_store(_Configuration, Options) -> Options.

%% The SDK reads a cache TTL of 0 as no cache, and a negative TTL as a cache that never expires.
-spec to_cache_ttl(CacheMode :: binary() | undefined, CacheTtl :: non_neg_integer() | undefined) -> integer().
to_cache_ttl(<<"off">>, _CacheTtl) -> 0;
to_cache_ttl(<<"infinite">>, _CacheTtl) -> -1;
to_cache_ttl(<<"ttl">>, CacheTtl) when is_integer(CacheTtl) -> CacheTtl.

%% The service endpoints only set the base URIs. The per-component base URIs, which are
%% added after these, take precedence.
-spec add_service_endpoints(Configuration :: sdk_config_params(), Options :: map()) -> map().
add_service_endpoints(#{service_endpoints := Endpoints} = _Configuration, Options) ->
    lists:foldl(fun({Key, Option}, Acc) ->
        case maps:get(Key, Endpoints, undefined) of
            Uri when is_binary(Uri) -> Acc#{Option => binary_to_list(Uri)};
            _ -> Acc
        end
    end, Options, [{streaming, stream_uri}, {polling, base_uri}, {events, events_uri}]);
add_service_endpoints(_Configuration, Options) -> Options.

-spec add_send_events(Configuration :: sdk_config_params(), Options :: map()) -> map().
add_send_events(#{events := #{enabled := false}} = _Configuration, Options) ->
    Options#{send_events => false};
add_send_events(_Configuration, Options) -> Options.

%% The harness expects compressed events only when it sets enableGzip to true.
%% The SDK compresses events by default, so every other case turns it off.
-spec add_compress_events(Configuration :: sdk_config_params(), Options :: map()) -> map().
add_compress_events(#{events := #{enable_gzip := true}} = _Configuration, Options) ->
    Options#{compress_events => true};
add_compress_events(_Configuration, Options) ->
    Options#{compress_events => false}.

-spec add_stream_retry_delay(Configuration :: sdk_config_params(), Options:: map()) -> map().
add_stream_retry_delay(#{streaming := #{
    initial_retry_delay_ms := InitialRetryDelayMs
}} = _Configuration, Options) when is_integer(InitialRetryDelayMs) ->
    Options#{
        stream_initial_retry_delay_ms => InitialRetryDelayMs
    };
add_stream_retry_delay(_Configuration, Options) -> Options.

-spec add_stream_uri(Configuration :: sdk_config_params(), Options :: map()) -> map().
add_stream_uri(#{streaming := #{
    base_uri := BaseUri
}} = _SdkConfigParams, Options) when is_binary(BaseUri) ->
    Options#{stream_uri => binary_to_list(BaseUri), stream => true};
add_stream_uri(_SdkConfigParams, Options) -> Options.

-spec add_polling_uri(Configuration :: sdk_config_params(), Options :: map()) -> map().
add_polling_uri(#{polling := #{
    base_uri := BaseUri
}} = _SdkConfigParams, Options) when is_binary(BaseUri) ->
    Options#{base_uri => binary_to_list(BaseUri), stream => false};
add_polling_uri(_SdkConfigParams, Options) -> Options.

-spec add_poll_interval(Configuration :: sdk_config_params(), Options :: map()) -> map().
add_poll_interval(#{polling := #{
    poll_interval_ms := PollIntervalMs
}} = _SdkConfigParams, Options) when is_number(PollIntervalMs) ->
    Options#{polling_interval => PollIntervalMs/1000};
add_poll_interval(_SdkConfigParams, Options) -> Options.

-spec add_events_uri(Configuration :: sdk_config_params(), Options :: map()) -> map().
add_events_uri(#{events := #{
    base_uri := BaseUri
} = _EventParams} = _SdkConfigParams, Options) when is_binary(BaseUri) ->
    Options#{events_uri => binary_to_list(BaseUri)};
add_events_uri(_SdkConfigParams, Options) -> Options.

-spec add_events_capacity(Configuration :: sdk_config_params(), Options :: map()) -> map().
add_events_capacity(#{events := #{
    capacity := Capacity
}} = _SdkConfigParams, Options) when is_integer(Capacity) ->
    Options#{events_capacity => Capacity};
add_events_capacity(_SdkConfigParams, Options) -> Options.

-spec add_private_attributes(Configuration :: sdk_config_params(), Options :: map()) -> map().
add_private_attributes(#{events := #{
    all_attributes_private := AllAttributesPrivate
}} = _SdkConfigParams, Options) when is_boolean(AllAttributesPrivate) ->
    case AllAttributesPrivate of
        true -> Options#{private_attributes => all};
        false -> Options
    end;
add_private_attributes(#{events := #{
    global_private_attributes := GlobalPrivateAttributes
}} = _SdkConfigParams, Options) when is_list(GlobalPrivateAttributes) ->
    Options#{private_attributes => GlobalPrivateAttributes};
add_private_attributes(_SdkConfigParams, Options) -> Options.

-spec add_events_flush_interval(Configuration :: sdk_config_params(), Options :: map()) -> map().
add_events_flush_interval(#{events := #{
    flush_interval_ms := FlushInterval
}} = _SdkConfigParams, Options) when is_number(FlushInterval) ->
    Options#{events_flush_interval => FlushInterval};
add_events_flush_interval(_SdkConfigParams, Options) -> Options.

-spec add_tags_config(Configuration :: sdk_config_params(), Options :: map()) -> map().
add_tags_config(Config, Options) ->
    add_tag_application_version(Config,
        add_tag_application_id(Config, Options)).

add_tag_application_id(#{tags := #{application_id := ApplicationId}}  = _Configuration, Options)
    when ApplicationId =/= undefined ->
    Application = application_or_empty(Options),
    ApplicationWithId = Application#{id => ApplicationId},
    Options#{application => ApplicationWithId};
add_tag_application_id(_, Options) -> Options.

add_tag_application_version(#{tags := #{application_version := ApplicationVersion}}  = _Configuration, Options)
    when ApplicationVersion =/= undefined ->
    Application = application_or_empty(Options),
    ApplicationWithVersion = Application#{version => ApplicationVersion},
    Options#{application => ApplicationWithVersion};
add_tag_application_version(_, Options) -> Options.

application_or_empty(#{application := Application} = _Options) -> Application;
application_or_empty(_Options) -> #{}.

basic_tls_options(Options) ->
    Options#{
        http_options => #{
            tls_options => ldclient_config:tls_basic_options()
        }
    }.

%% Without a TLS configuration, the SDK uses the OTP defaults, which verify
%% the peer.
add_tls_config(#{tls := undefined} = _Configuration, Options) ->
    Options;
add_tls_config(#{tls := TlsOptions} = _Configuration, Options) ->
    WithBasicTls = basic_tls_options(Options),
    WithSkipVerifyPeer = add_skip_verify_peer(TlsOptions, WithBasicTls),
    add_custom_ca(TlsOptions, WithSkipVerifyPeer).

skip_verify_peer_to_option(true) -> verify_none;
skip_verify_peer_to_option(false) -> verify_peer.

add_skip_verify_peer(#{
    skip_verify_peer := SkipVerifyPeer
} = _TlsConfiguration, #{http_options := HttpOptions} = Options) ->
    TlsOptions = maps:get(tls_options, HttpOptions, []),
    Options#{
        http_options => HttpOptions#{
            tls_options => [{verify, skip_verify_peer_to_option(SkipVerifyPeer)} | proplists:delete(verify, TlsOptions)]
        }
    }.

add_custom_ca(#{custom_ca_file := undefined} = _TlsConfiguration, Options) ->
    Options;
add_custom_ca(#{custom_ca_file := CaCertFile} = _TlsConfiguration, #{http_options := HttpOptions} = Options) ->
    TlsOptions = maps:get(tls_options, HttpOptions, []),
    Options#{
        http_options => HttpOptions#{
            %% Remove cacerts and/or cacertfile from the options and then specify the cert file.
            tls_options => [{cacertfile, CaCertFile} | proplists:delete(cacerts, proplists:delete(cacertfile, TlsOptions))]
        }
    }.
