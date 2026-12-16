%%-------------------------------------------------------------------
%% @doc `ldclient_config' module
%%
%% Acts as a storage interface for SDK client instance settings.
%%
%% The settings of each instance are a row in an ETS table. The key of the
%% row is the instance tag. The ldclient application creates the table when
%% it starts, and the table exists until the application stops. Reads do not
%% call a process.
%% @end
%%-------------------------------------------------------------------

-module(ldclient_config).

-include("ldclient_logger.hrl").

%% API
-export([init/0]).
-export([parse_options/2]).
-export([get_registered_tags/0]).
-export([get_value/2]).
-export([get_registered_settings/1]).
-export([register/2]).
-export([unregister/1]).
-export([unregister/2]).
-export([get_user_agent/0]).
-export([get_event_schema/0]).
-export([tls_basic_linux_options/0]).
-export([tls_ca_certfile_options/1]).
-export([with_tls_revocation/1]).
-export([tls_basic_certifi_options/0]).
-export([tls_basic_options/0]).
-export([get_version/0]).

-type http_options() :: #{
    tls_options => [ssl:tls_client_option()] | undefined,
    connect_timeout => pos_integer() | undefined,
    custom_headers => [{Key :: string(), Value:: string()}] | undefined
}.

-type app_info() :: #{
    id => binary(),
    %% A unique identifier representing the application where the LaunchDarkly SDK is running.
    %%
    %% This can be specified as any string value, up to 64 characters in length, as long as it only uses the following
    %% characters: ASCII letters, ASCII digits, period, hyphen, underscore. A string containing any other characters
    %% will be ignored.
    %%
    %% Example: `authentication-service'
    version => binary()
    %% A unique identifier representing the version of the application where the LaunchDarkly SDK is running.
    %%
    %% This can be specified as any string value, up to 64 characters in length, as long as it only uses the following
    %% characters: ASCII letters, ASCII digits, period, hyphen, underscore. A string containing any other characters
    %% will be ignored.
    %%
    %% Example: `1.0.0' (standard version string) or `abcdef' (sha prefix)
}.
%% Information about the application where the LaunchDarkly SDK is running.

%% Types
-type instance() :: #{
    sdk_key => string(),
    base_uri => string(),
    events_uri => string(),
    stream_uri => string(),
    feature_store => atom(),
    events_capacity => pos_integer(),
    events_flush_interval => pos_integer(),
    events_dispatcher => atom(),
    %% Internal, not an option: the module that implements the
    %% `ldclient_event_dispatch' behaviour and delivers the event batches.
    %% Always `ldclient_event_dispatch_httpc'.
    events_inbox_capacity => pos_integer(),
    %% Internal, not a public option: number of queued (not yet processed)
    %% casts at which callers shed every event, including feature requests.
    %% Bounds the event server mailbox. Tied to `events_capacity'; read from
    %% the options only so that tests can set it.
    events_request_timeout => pos_integer(),
    %% Internal, not a public option: milliseconds a reporter worker allows
    %% for a request to the events endpoint (upload and response) before
    %% treating it as a temporary failure. Fixed at 30000, like the stream read
    %% timeout; read from the options only so that tests can shorten it.
    events_flush_workers => pos_integer(),
    %% Internal, not a public option: number of reporter workers, i.e. the
    %% maximum number of concurrent requests to the events endpoint. Fixed at
    %% 5; read from the options only so that tests can change the pool size
    %% (at most 1024). A flush that finds every worker busy is deferred until
    %% one is free.
    events_batch_size => pos_integer(),
    %% Internal, not a public option: maximum number of events dispatched per
    %% worker request. Tied to `events_capacity', so a flush is one request;
    %% read from the options only so that tests can split a flush across
    %% workers.
    events_housekeeping_interval_ms => pos_integer(),
    %% Internal, not a public option: how often, in milliseconds, the event
    %% server clamps its queue counter to its mailbox length and retries worker
    %% starts that failed. Fixed at 1000; read from the options only so that
    %% tests can shorten or suppress the tick.
    context_keys_capacity => pos_integer(),
    private_attributes => private_attributes(),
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
    cache_ttl => integer(), % Any negative integer is parsed as an infinite TTL, zero is parsed as testing mode
    use_ldd => boolean(),
    send_events => boolean(),
    compress_events => boolean(),
    file_datasource => boolean(),
    file_paths => [string() | binary()],
    file_auto_update => boolean(),
    file_poll_interval => pos_integer(),
    file_allow_duplicate_keys => boolean(),
    testdata_tag => atom(),
    datasource => poll | stream | file | testdata | undefined,
    http_options => http_options(),
    stream_initial_retry_delay_ms => non_neg_integer(),
    application => app_info(),
    instance_id => binary()
}.
% Settings stored for each running SDK instance

-type private_attributes() :: all | [ldclient_attribute_reference:attribute_reference()].

-export_type([private_attributes/0]).
-export_type([http_options/0]).
-export_type([instance/0]).

%% Constants
-define(DEFAULT_BASE_URI, "https://sdk.launchdarkly.com").
-define(DEFAULT_EVENTS_URI, "https://events.launchdarkly.com").
-define(DEFAULT_STREAM_URI, "https://stream.launchdarkly.com").
-define(DEFAULT_FEATURE_STORE, ldclient_storage_ets).
-define(DEFAULT_EVENTS_CAPACITY, 10000).
-define(DEFAULT_EVENTS_FLUSH_INTERVAL, 30000).
-define(EVENTS_DISPATCHER, ldclient_event_dispatch_httpc).
-define(DEFAULT_EVENTS_FLUSH_WORKERS, 5).
%% Upper bound for `events_flush_workers'.
-define(MAX_EVENTS_FLUSH_WORKERS, 1024).
-define(DEFAULT_EVENTS_REQUEST_TIMEOUT, 30000).
%% Largest millisecond interval accepted for timers and request timeouts.
-define(MAX_INTERVAL_MS, 16#FFFFFFFF).
-define(DEFAULT_EVENTS_HOUSEKEEPING_INTERVAL, 1000).
-define(DEFAULT_CONTEXT_KEYS_CAPACITY, 1000).
-define(DEFAULT_PRIVATE_ATTRIBUTES, []).
-define(DEFAULT_STREAM, true).
-define(DEFAULT_POLLING_UPDATE_REQUESTOR, ldclient_update_requestor_httpc).
-define(MINIMUM_POLLING_INTERVAL, 30).
-define(USER_AGENT, "ErlangClient").
-define(VERSION, "4.0.0-alpha.1"). %% x-release-please-version
-define(EVENT_SCHEMA, "4").
-define(DEFAULT_OFFLINE, false).
-define(DEFAULT_REDIS_HOST, "127.0.0.1").
-define(DEFAULT_REDIS_PORT, 6379).
-define(DEFAULT_REDIS_DATABASE, 0).
-define(DEFAULT_REDIS_USERNAME, undefined).
-define(DEFAULT_REDIS_PASSWORD, "").
-define(DEFAULT_REDIS_PREFIX, "launchdarkly").
-define(DEFAULT_REDIS_TLS, undefined).
-define(DEFAULT_CACHE_TTL, 15).
-define(DEFAULT_USE_LDD, false).
-define(DEFAULT_SEND_EVENTS, true).
-define(DEFAULT_COMPRESS_EVENTS, true).
-define(DEFAULT_FILE_DATASOURCE, false).
-define(DEFAULT_FILE_PATHS, []).
-define(DEFAULT_FILE_AUTO_UPDATE, false).
-define(DEFAULT_FILE_POLL_INTERVAL, 1000).
-define(DEFAULT_FILE_ALLOW_DUPLICATE_KEYS, false).
-define(DEFAULT_TESTDATA_TAG, default).
-define(DEFAULT_DATASOURCE, undefined).
-define(DEFAULT_STREAM_RETRY_DELAY, 1000).

-define(HTTP_DEFAULT_TLS_OPTIONS, undefined).
-define(HTTP_DEFAULT_CONNECT_TIMEOUT, 2000).
-define(HTTP_DEFAULT_CUSTOM_HEADERS, undefined).
-define(HTTP_DEFAULT_LINUX_CASTORE, "/etc/ssl/certs/ca-certificates.crt").


-define(APPLICATION_DEFAULT_OPTIONS, undefined).

%% The ETS table that holds the settings of each instance.
-define(SETTINGS_TABLE, ldclient_instance_settings).

-define(MAX_SUPPORTED_TLS_VERSION, 'tlsv1.3').
-define(SUPPORTED_TLS_VERSIONS, ['tlsv1.2', 'tlsv1.3']).

%%===================================================================
%% API
%%===================================================================

%% @doc Create the tables for instance settings and states
%%
%% The process that calls this function owns the tables. The ldclient
%% application calls it from its start function. That process exists until
%% the application stops, after the supervision tree has stopped.
%% @end
-spec init() -> ok.
init() ->
    ok = ldclient_update_processor_state:init(),
    _ = ets:new(?SETTINGS_TABLE, [set, public, named_table, {read_concurrency, true}]),
    ok.

%% @doc Parses given map of options
%% @private
%%
%% @end
-spec parse_options(SdkKey :: string(), Options :: map()) -> instance().
parse_options(SdkKey, Options) when is_list(SdkKey), is_map(Options) ->
    BaseUri = string:trim(maps:get(base_uri, Options, ?DEFAULT_BASE_URI), trailing, "/"),
    EventsUri = string:trim(maps:get(events_uri, Options, ?DEFAULT_EVENTS_URI), trailing, "/"),
    StreamUri = string:trim(maps:get(stream_uri, Options, ?DEFAULT_STREAM_URI), trailing, "/"),
    FeatureStore = maps:get(feature_store, Options, ?DEFAULT_FEATURE_STORE),
    EventsCapacity = pos_integer_option(events_capacity, Options, ?DEFAULT_EVENTS_CAPACITY),
    EventsFlushInterval = interval_option(events_flush_interval, Options, ?DEFAULT_EVENTS_FLUSH_INTERVAL),
    EventsInboxCapacity = pos_integer_option(events_inbox_capacity, Options, EventsCapacity),
    EventsFlushWorkers = bounded_integer_option(events_flush_workers, Options, ?DEFAULT_EVENTS_FLUSH_WORKERS, ?MAX_EVENTS_FLUSH_WORKERS),
    EventsRequestTimeout = interval_option(events_request_timeout, Options, ?DEFAULT_EVENTS_REQUEST_TIMEOUT),
    %% One payload per flush. Only tests split a flush into smaller requests.
    EventsBatchSize = pos_integer_option(events_batch_size, Options, EventsCapacity),
    EventsHousekeepingInterval = interval_option(events_housekeeping_interval_ms, Options, ?DEFAULT_EVENTS_HOUSEKEEPING_INTERVAL),
    ContextKeysCapacity = pos_integer_option(context_keys_capacity, Options, ?DEFAULT_CONTEXT_KEYS_CAPACITY),
    PrivateAttributes = maps:get(private_attributes, Options, ?DEFAULT_PRIVATE_ATTRIBUTES),
    Stream = maps:get(stream, Options, ?DEFAULT_STREAM),
    PollingUpdateRequestor = maps:get(polling_update_requestor, Options, ?DEFAULT_POLLING_UPDATE_REQUESTOR),
    OfflineMode = maps:get(offline, Options, ?DEFAULT_OFFLINE),
    UseLdd = maps:get(use_ldd, Options, ?DEFAULT_USE_LDD),
    PollingInterval = lists:max([
        ?MINIMUM_POLLING_INTERVAL,
        maps:get(polling_interval, Options, ?MINIMUM_POLLING_INTERVAL)
    ]),
    RedisHost = maps:get(redis_host, Options, ?DEFAULT_REDIS_HOST),
    RedisPort = maps:get(redis_port, Options, ?DEFAULT_REDIS_PORT),
    RedisDatabase = maps:get(redis_database, Options, ?DEFAULT_REDIS_DATABASE),
    RedisUsername = maps:get(redis_username, Options, ?DEFAULT_REDIS_USERNAME),
    RedisPassword = maps:get(redis_password, Options, ?DEFAULT_REDIS_PASSWORD),
    RedisPrefix = maps:get(redis_prefix, Options, ?DEFAULT_REDIS_PREFIX),
    CacheTtl = maps:get(cache_ttl, Options, ?DEFAULT_CACHE_TTL),
    SendEvents = maps:get(send_events, Options, ?DEFAULT_SEND_EVENTS),
    CompressEvents = boolean_option(compress_events, Options, ?DEFAULT_COMPRESS_EVENTS),
    FileDataSource = maps:get(file_datasource, Options, ?DEFAULT_FILE_DATASOURCE),
    FilePaths = maps:get(file_paths, Options, ?DEFAULT_FILE_PATHS),
    FileAutoUpdate = maps:get(file_auto_update, Options, ?DEFAULT_FILE_AUTO_UPDATE),
    FilePollInterval = maps:get(file_poll_interval, Options, ?DEFAULT_FILE_POLL_INTERVAL),
    FileAllowDuplicateKeys = maps:get(file_allow_duplicate_keys, Options, ?DEFAULT_FILE_ALLOW_DUPLICATE_KEYS),
    TestDataTag = maps:get(testdata_tag, Options, ?DEFAULT_TESTDATA_TAG),
    DataSource = maps:get(datasource, Options, ?DEFAULT_DATASOURCE),
    StreamInitialRetryDelayMs = maps:get(stream_initial_retry_delay_ms, Options, ?DEFAULT_STREAM_RETRY_DELAY),
    HttpOptions = parse_http_options(maps:get(http_options, Options, undefined)),
    AppInfo = parse_application_info(maps:get(application, Options, ?APPLICATION_DEFAULT_OPTIONS)),
    RedisTls = maps:get(redis_tls, Options, ?DEFAULT_REDIS_TLS),
    %% Each SDK instance gets a stable v4 UUID that is sent as the
    %% X-LaunchDarkly-Instance-Id header on every outbound request (polling,
    %% streaming, and events). It is generated once here in parse_options/2,
    %% which is called exactly once per ldclient_instance:start/3, and then
    %% stored in the per-instance settings so ldclient_headers can pick it up
    %% alongside the other default headers.
    InstanceId = uuid:uuid_to_string(uuid:get_v4(), binary_standard),
    #{
        sdk_key => SdkKey,
        base_uri => BaseUri,
        events_uri => EventsUri,
        stream_uri => StreamUri,
        feature_store => FeatureStore,
        events_capacity => EventsCapacity,
        events_flush_interval => EventsFlushInterval,
        events_dispatcher => ?EVENTS_DISPATCHER,
        events_inbox_capacity => EventsInboxCapacity,
        events_request_timeout => EventsRequestTimeout,
        events_flush_workers => EventsFlushWorkers,
        events_batch_size => EventsBatchSize,
        events_housekeeping_interval_ms => EventsHousekeepingInterval,
        context_keys_capacity => ContextKeysCapacity,
        private_attributes => parse_private_attributes(PrivateAttributes),
        stream => Stream,
        polling_update_requestor => PollingUpdateRequestor,
        offline => OfflineMode,
        polling_interval => PollingInterval,
        redis_host => RedisHost,
        redis_port => RedisPort,
        redis_database => RedisDatabase,
        redis_username => RedisUsername,
        redis_password => RedisPassword,
        redis_prefix => RedisPrefix,
        redis_tls => RedisTls,
        cache_ttl => CacheTtl,
        use_ldd => UseLdd,
        send_events => SendEvents,
        compress_events => CompressEvents,
        file_datasource => FileDataSource,
        file_paths => FilePaths,
        file_auto_update => FileAutoUpdate,
        file_poll_interval => FilePollInterval,
        file_allow_duplicate_keys => FileAllowDuplicateKeys,
        http_options => HttpOptions,
        testdata_tag => TestDataTag,
        datasource => DataSource,
        stream_initial_retry_delay_ms => StreamInitialRetryDelayMs,
        application => AppInfo,
        instance_id => InstanceId
    }.

%% @doc Get all registered tags
%%
%% @end
-spec get_registered_tags() -> [atom()].
get_registered_tags() ->
    ets:select(?SETTINGS_TABLE, [{{'$1', '_'}, [], ['$1']}]).

%% @doc Get a setting of an instance
%%
%% `Tag' is the instance tag. `Key' is the key of the setting. The call reads
%% the settings table and does not call a process. A tag that has no settings
%% raises `{badkey, Tag}'.
%% @end
-spec get_value(Tag :: atom(), Key :: atom()) -> undefined | term().
get_value(Tag, Key) when is_atom(Tag), is_atom(Key) ->
    case ets:lookup(?SETTINGS_TABLE, Tag) of
        [{Tag, Settings}] -> maps:get(Key, Settings);
        [] -> erlang:error({badkey, Tag})
    end.

%% @doc Get all settings of a tag
%%
%% @end
-spec get_registered_settings(Tag :: atom()) -> {ok, instance()} | error.
get_registered_settings(Tag) when is_atom(Tag) ->
    case ets:lookup(?SETTINGS_TABLE, Tag) of
        [{Tag, Settings}] -> {ok, Settings};
        [] -> error
    end.

%% @doc Register settings for a new client instance
%%
%% Writes the settings only if the tag has no settings. Otherwise returns
%% `{error, already_registered}' and does not change the settings of the tag.
%% If the ldclient application is not running, the call exits with
%% `{noproc, {ldclient_config, {register, Tag}}}'.
%% @end
-spec register(Tag :: atom(), Settings :: instance()) -> ok | {error, already_registered}.
register(Tag, Settings) when is_atom(Tag), is_map(Settings) ->
    %% A badarg error from ets would hold the settings in its stack trace.
    %% The settings hold the SDK key, so the exit reason names only the tag.
    Inserted =
        try
            ets:insert_new(?SETTINGS_TABLE, {Tag, Settings})
        catch
            error:badarg -> exit({noproc, {?MODULE, {register, Tag}}})
        end,
    case Inserted of
        true -> ok;
        false -> {error, already_registered}
    end.

%% @doc Unregister settings for a client instance
%%
%% @end
-spec unregister(Tag :: atom()) -> ok.
unregister(Tag) when is_atom(Tag) ->
    true = ets:delete(?SETTINGS_TABLE, Tag),
    ok.

%% @doc Unregister the settings of a client instance, only if they are the
%% given settings
%%
%% A start uses this function to remove the settings that it wrote, and no
%% settings that another start wrote. Each start writes a new instance id in
%% its settings, so the settings of two starts are never equal.
%% @end
-spec unregister(Tag :: atom(), Settings :: instance()) -> ok.
unregister(Tag, Settings) when is_atom(Tag), is_map(Settings) ->
    true = ets:delete_object(?SETTINGS_TABLE, {Tag, Settings}),
    ok.

-spec get_user_agent() -> string().
get_user_agent() ->
    ?USER_AGENT ++ "/" ++ ?VERSION.

-spec get_version() -> string().
get_version() ->
    ?VERSION.

-spec get_event_schema() -> string().
get_event_schema() ->
    ?EVENT_SCHEMA.

%% @doc Provide basic options for using TLS.
%% The trusted certificates come from the certificate store of the operating
%% system, through `public_key:cacerts_get/0'. The options verify the server
%% certificate and host name, and allow up to 3 intermediate certificates.
%% They enable TLS 1.2 and TLS 1.3. The cipher suites are the OTP default
%% suites, without the TLS 1.2 suites that do not use ECDHE key exchange and
%% without the suites that use SHA-1 for the MAC.
%%
%% @end
-spec tls_basic_options() -> [ssl:tls_client_option()].
tls_basic_options() ->
    CaCerts = public_key:cacerts_get(),
    [
        {cacerts, CaCerts}
        | tls_base_options()
    ].

%% @doc Provide basic options for using TLS with the default linux store.
%% This will try to use the a certificate store located at
%% /etc/ssl/certs/ca-certificates.crt.
%%
%% @end
-spec tls_basic_linux_options() -> [ssl:tls_client_option()].
tls_basic_linux_options() ->
    [
        {cacertfile, ?HTTP_DEFAULT_LINUX_CASTORE}
        | tls_base_options()].

%% @doc Provide basic options for using TLS with the given store.
%%
%% @end
-spec tls_ca_certfile_options(CaStorePath :: string()) -> [ssl:tls_client_option()].
tls_ca_certfile_options(CaStorePath) ->
    [
        {cacertfile, CaStorePath}
        | tls_base_options()].

%% @doc Append the specified TLS options with certificate revocation.
%% The crl_cache does not actually cache at this time, so this will
%% result in an additional request per TLS handshake.
%%
%% @end
-spec with_tls_revocation(Options :: [ssl:tls_client_option()]) -> [ssl:tls_client_option()].
with_tls_revocation(Options) ->
    [{crl_check, true},
        {crl_cache,
            {ssl_crl_cache,
                {internal, [{http, 1000}]}
            }
        } | Options].

%% Disable warnings for tls_basic_certifi_options because the dialyzer
%% cannot find certifi:cacerts.
-dialyzer({nowarn_function, [tls_basic_certifi_options/0]}).

%% @doc Provide basic TLS options using the bundled certifi store.
%%
%% @end
-spec tls_basic_certifi_options() -> [ssl:tls_client_option()].
tls_basic_certifi_options() ->
    CaCerts = certifi:cacerts(),
    [
        {cacerts, CaCerts}
        | tls_base_options()].

%%===================================================================
%% Internal functions
%%===================================================================

-spec parse_application_info(ApplicationInfoMap :: map()) -> app_info() | undefined.
parse_application_info(undefined) -> undefined;
parse_application_info(ApplicationInfoMap) ->
    Id = maps:get(id, ApplicationInfoMap, undefined),
    Version = maps:get(version, ApplicationInfoMap, undefined),
    set_valid_tag(version, Version,
        set_valid_tag(id, Id, undefined)).

-spec set_valid_tag(Key :: atom(), Value :: binary() | undefined, MapOrUndefined :: map() | undefined) -> app_info() | undefined.
set_valid_tag(_Key, _Value = undefined, MapOrUndefined) -> MapOrUndefined;
set_valid_tag(Key, Value, MapOrUndefined) ->
    case validate_tag_value(Value) of
        true ->
            case is_map(MapOrUndefined) of
                true -> MapOrUndefined#{Key => Value};
                false -> #{Key => Value}
            end;
        false ->
            ?LD_LOG_WARNING("The application ~p was invalid. Must only contain letters, numbers, ., _ or -,"
            " be 64 characters or less, and cannot be an empty string.", [Key]),
            MapOrUndefined
    end.

-spec parse_http_options(HttpOptionsMap :: map()) -> http_options().
parse_http_options(undefined) -> parse_http_options(#{});
parse_http_options(HttpOptionsMap) ->
    TlsOptions = maps:get(tls_options, HttpOptionsMap, ?HTTP_DEFAULT_TLS_OPTIONS),
    ConnectTimeout = maps:get(connect_timeout, HttpOptionsMap, ?HTTP_DEFAULT_CONNECT_TIMEOUT),
    CustomHeaders = maps:get(custom_headers, HttpOptionsMap, ?HTTP_DEFAULT_CUSTOM_HEADERS),
    #{
        tls_options => TlsOptions,
        connect_timeout => ConnectTimeout,
        custom_headers => CustomHeaders
    }.

-spec get_suites(TlsVersion :: ssl:protocol_version()) -> ssl:ciphers().
get_suites(TlsVersion) ->
    DefaultCipherSuites = ssl:cipher_suites(default, TlsVersion),
    ssl:filter_cipher_suites(DefaultCipherSuites, [
        {key_exchange, fun
                           (ecdhe_ecdsa) -> true;
                           (ecdhe_rsa) -> true;
                           %% TLS 1.3 ciphers will have 'any' as the key_exchange.
                           (any) -> true;
                           (_) -> false
                       end
        },
        {mac, fun
                  (sha) -> false;
                  (_) -> true
              end
        }
    ]).

-spec tls_base_options() -> [ssl:tls_client_option()].
tls_base_options() ->
    CipherSuites = get_suites(?MAX_SUPPORTED_TLS_VERSION),
    [{verify, verify_peer},
        {ciphers, CipherSuites},
        {depth, 3},
        %% Only include TLS versions we know we support.
        {versions, ?SUPPORTED_TLS_VERSIONS},
        {customize_hostname_check, [
            {match_fun, public_key:pkix_verify_hostname_match_fun(https)}
        ]}].

-spec validate_tag_value(Value :: binary() | undefined) -> boolean().
validate_tag_value(<<>>) -> false;
validate_tag_value(Value) when is_binary(Value) -> (byte_size(Value) =< 64) and valid_tag_chars(Value, true).

-spec valid_tag_chars(Value :: binary(), Valid :: boolean()) -> boolean().
valid_tag_chars(_Value, false) -> false;
valid_tag_chars(<<H, Remainder/binary>>, true) -> valid_tag_chars(Remainder, valid_tag_char(H));
valid_tag_chars(<<>>, true) -> true.

-spec valid_tag_char(Char :: integer()) -> boolean().
valid_tag_char($-) -> true;
valid_tag_char($.) -> true;
valid_tag_char($_) -> true;
valid_tag_char(H) ->
    ((H >= $0) and (H =< $9)) orelse %% Numbers
    ((H >= $A) and (H =< $Z)) orelse %% Capital letters
    ((H >= $a) and (H =< $z)). %% Lowercase letters

-spec parse_private_attributes(Attributes :: all | [binary() | ldclient_attribute_reference:attribute_reference()]) -> all | [ldclient_attribute_reference:attribute_reference()].
parse_private_attributes(all) -> all;
parse_private_attributes(Attributes) -> lists:map(fun ensure_attribute_reference/1, Attributes).

-spec ensure_attribute_reference(Attribute :: binary() | ldclient_attribute_reference:attribute_reference()) ->
    ldclient_attribute_reference:attribute_reference().
ensure_attribute_reference(Attribute) when is_binary(Attribute) -> ldclient_attribute_reference:new(Attribute);
ensure_attribute_reference(Attribute) -> Attribute.

%%===================================================================
%% Option validation
%%===================================================================

%% @doc Read an option that must be a positive integer; otherwise warn and use
%% the default. The pipeline uses these values as counts and bounds, so a value
%% that is not a positive integer is never passed through.
%% @private
-spec pos_integer_option(Key :: atom(), Options :: map(), Default :: pos_integer()) -> pos_integer().
pos_integer_option(Key, Options, Default) ->
    case maps:get(Key, Options, Default) of
        Value when is_integer(Value), Value >= 1 -> Value;
        Invalid -> warn_invalid_option(Key, Invalid, Default), Default
    end.

%%% @doc Read a millisecond interval or timeout: a positive integer no larger
%% than `?MAX_INTERVAL_MS' (about 49 days). Larger values are not usable as
%% timer or request timeouts (`erlang:send_after/3' raises on them and httpc
%% never answers), so they fall back to the default with a warning.
%% @private
-spec interval_option(Key :: atom(), Options :: map(), Default :: pos_integer()) -> pos_integer().
interval_option(Key, Options, Default) ->
    case maps:get(Key, Options, Default) of
        Value when is_integer(Value), Value >= 1, Value =< ?MAX_INTERVAL_MS -> Value;
        Invalid -> warn_invalid_option(Key, Invalid, Default), Default
    end.

%%% @doc Read an option that must be an integer in `[1, Max]'; otherwise warn and
%% use the default.
%% @private
-spec bounded_integer_option(Key :: atom(), Options :: map(), Default :: pos_integer(), Max :: pos_integer()) -> pos_integer().
bounded_integer_option(Key, Options, Default, Max) ->
    case maps:get(Key, Options, Default) of
        Value when is_integer(Value), Value >= 1, Value =< Max -> Value;
        Invalid -> warn_invalid_option(Key, Invalid, Default), Default
    end.

%% @doc Read an option that must be `true' or `false'; otherwise warn and use
%% the default.
%% @private
-spec boolean_option(Key :: atom(), Options :: map(), Default :: boolean()) -> boolean().
boolean_option(Key, Options, Default) ->
    case maps:get(Key, Options, Default) of
        Value when is_boolean(Value) -> Value;
        Invalid -> warn_invalid_option(Key, Invalid, Default), Default
    end.

-spec warn_invalid_option(atom(), term(), term()) -> ok.
warn_invalid_option(Key, Value, Default) ->
    ?LD_LOG_WARNING("Invalid value ~p for option ~p; using default ~p", [Value, Key, Default]),
    ok.
