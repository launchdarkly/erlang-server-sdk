%%-------------------------------------------------------------------
%% @doc Stream server
%% @private
%% @end
%%-------------------------------------------------------------------

-module(ldclient_update_stream_server).

-include_lib("kernel/include/logger.hrl").

-behaviour(gen_server).

%% Supervision
-export([start_link/1, init/1]).

%% Behavior callbacks
-export([code_change/3, handle_call/3, handle_cast/2, handle_info/2, terminate/2]).

-type state() :: #{
    conn := pid() | undefined,
    backoff := ldclient_backoff:backoff(),
    feature_store := atom(),
    storage_tag := atom(),
    stream_uri := string(),
    %% Try to use a proper type with Gun 2.0
    gun_options := any(),
    headers := map(),
    read_timeout_ms := pos_integer()
}.

-ifdef(TEST).
-compile(export_all).
-endif.

%% Maximum backoff delay of 30 seconds.
-define(MAX_BACKOFF_DELAY, 30000).

%% How long gun may wait for in-flight streams to finish when the streaming
%% connection is closed (gun's closing_timeout, which defaults to 15 seconds).
%% The SSE stream never finishes on its own, so without a small bound here the
%% TCP socket would stay open for the full default timeout after the client is
%% closed.
-define(STREAM_CLOSING_TIMEOUT_MS, 100).

%% Close and reconnect the stream when no bytes (heartbeats included) arrive for this
%% long. Five minutes, as in the Java and Go SDKs; the stream heartbeats at least every three.
-define(STREAM_READ_TIMEOUT_MS, 300000).

%%===================================================================
%% Supervision
%%===================================================================

%% @doc Starts the server
%%
%% @end
-spec start_link(Tag :: atom()) ->
    {ok, Pid :: pid()} | ignore | {error, Reason :: term()}.
start_link(Tag) ->
    ?LOG_INFO("Starting streaming update server for ~p", [Tag], #{domain => [ldclient]}),
    gen_server:start_link(?MODULE, [Tag], []).

-spec init(Args :: term()) ->
    {ok, State :: state()} | {ok, State :: state(), timeout() | hibernate} |
    {stop, Reason :: term()} | ignore.
init([Tag]) ->
    StreamUri = ldclient_config:get_value(Tag, stream_uri) ++ "/all",
    FeatureStore = ldclient_config:get_value(Tag, feature_store),
    HttpOptions = ldclient_config:get_value(Tag, http_options),
    InitialRetryDelay = ldclient_config:get_value(Tag, stream_initial_retry_delay_ms),
    ReadTimeoutMs = read_timeout_ms(),
    Backoff = ldclient_backoff:init(InitialRetryDelay, ?MAX_BACKOFF_DELAY, self(), listen),
    GunOptions = ldclient_http_options:gun_parse_http_options(HttpOptions),
    Headers = ldclient_http_options:gun_append_custom_headers(
        ldclient_headers:get_default_headers(Tag, binary_map), HttpOptions),
    % Need to trap exit so supervisor:terminate_child calls terminate callback
    process_flag(trap_exit, true),
    State = #{
        conn => undefined,
        backoff => Backoff,
        feature_store => FeatureStore,
        storage_tag => Tag,
        stream_uri => StreamUri,
        gun_options => GunOptions,
        headers => Headers,
        read_timeout_ms => ReadTimeoutMs
    },
    self() ! {listen},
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

handle_cast(_Request, State) ->
    {noreply, State}.

handle_info({listen}, #{stream_uri := Uri} = State) ->
    ?LOG_INFO("Starting streaming connection to URL: ~p", [Uri], #{domain => [ldclient]}),
    NewState = do_listen(State),
    {noreply, NewState};
handle_info({'DOWN', _Mref, process, ShotgunPid, Reason}, #{conn := ShotgunPid, backoff := Backoff} = State) ->
    NewBackoff = ldclient_backoff:fail(Backoff),
    _ = ldclient_backoff:fire(NewBackoff),
    % Reason from DOWN message could contain connection details with headers/SDK keys
    SafeReason = ldclient_key_redaction:format_shotgun_error(Reason),
    ?LOG_WARNING("Got DOWN message from shotgun pid with reason: ~s, will retry in ~p ms", [SafeReason, maps:get(current, NewBackoff)], #{domain => [ldclient]}),
    {noreply, State#{conn := undefined, backoff := NewBackoff}};
handle_info({timeout, _TimerRef, listen}, State) ->
    ?LOG_INFO("Reconnecting streaming connection...", #{domain => [ldclient]}),
    NewState = do_listen(State),
    {noreply, NewState};
handle_info(_Info, State) ->
    {noreply, State}.

-spec terminate(Reason :: (normal | shutdown | {shutdown, term()} | term()),
    State :: state()) -> term().
terminate(Reason, #{conn := undefined} = _State) ->
    ?LOG_INFO("Terminating, reason: ~p; Pid none", [Reason], #{domain => [ldclient]}),
    ok;
terminate(Reason, #{conn := ShotgunPid} = _State) ->
    ?LOG_INFO("Terminating streaming connection, reason: ~p; Pid ~p", [Reason, ShotgunPid], #{domain => [ldclient]}),
    ok = shotgun:close(ShotgunPid).

code_change(_OldVsn, State, _Extra) ->
    {ok, State}.

%%===================================================================
%% Internal functions
%%===================================================================

-spec do_listen(state()) -> state().
do_listen(#{
    feature_store := FeatureStore,
    storage_tag := Tag,
    stream_uri := Uri,
    backoff := Backoff,
    gun_options := GunOptions,
    headers := Headers,
    read_timeout_ms := ReadTimeoutMs
    } = State
) ->
    try do_listen(Uri, FeatureStore, Tag, GunOptions, Headers, ReadTimeoutMs) of
        {error, temporary, Reason} ->
            NewBackoff = do_listen_fail_backoff(Backoff, temporary, Reason),
            State#{backoff := NewBackoff};
        {error, permanent, Reason} ->
            % Reason here is already safe: either a sanitized string from format_shotgun_error
            % or an integer status code from the do_listen/6 method.
            ?LOG_ERROR("Stream encountered permanent error ~p, giving up", [Reason], #{domain => [ldclient]}),
            State;
        {ok, Pid} ->
            NewBackoff = ldclient_backoff:succeed(Backoff),
            State#{conn := Pid, backoff := NewBackoff}
        catch Code:_Reason ->
            % Don't pass raw exception reason as it could contain unsafe data
            NewBackoff = do_listen_fail_backoff(Backoff, Code, "unexpected exception"),
            State#{backoff := NewBackoff}
    end.

%% @doc Used for firing backoff before shotgun pid is monitored
%% @private
%%
%% @end
-spec do_listen_fail_backoff(ldclient_backoff:backoff(), atom(), term()) -> ldclient_backoff:backoff().
do_listen_fail_backoff(Backoff, Code, Reason) ->
    NewBackoff = ldclient_backoff:fail(Backoff),
    ?LOG_WARNING("Error establishing streaming connection (~p): ~p, will retry in ~p ms", [Code, Reason, maps:get(current, NewBackoff)], #{domain => [ldclient]}),
    _ = ldclient_backoff:fire(NewBackoff),
    NewBackoff.

%% @doc Connect to LaunchDarkly streaming endpoint
%% @private
%%
%% @end
-spec do_listen(string(), atom(), atom(), GunOpts :: any(), Headers :: [{string(), string()}], ReadTimeoutMs :: pos_integer()) -> {ok, pid()} | {error, atom(), term()}.
do_listen(Uri, FeatureStore, Tag, GunOpts, Headers, ReadTimeoutMs) ->
    {ok, {Scheme, Host, Port, Path, Query}} = ldclient_http:uri_parse(Uri),
    HttpOpts = maps:get(http_opts, GunOpts, #{}),
    StreamGunOpts = GunOpts#{http_opts => HttpOpts#{closing_timeout => ?STREAM_CLOSING_TIMEOUT_MS}},
    Opts = #{gun_opts => StreamGunOpts},
    case shotgun:open(Host, Port, Scheme, Opts) of
        {error, gun_open_failed} ->
            {error, temporary, "Could not open connection to host"};
        {error, gun_open_timeout} ->
            {error, temporary, "Connection timeout"};
        {ok, Pid} ->
            _ = monitor(process, Pid),
            F = fun(nofin, _Ref, Bin) ->
                    try
                        process_event(parse_shotgun_event(Bin), FeatureStore, Tag)
                    catch Code:_Reason ->
                        % Exception when processing event - don't log exception details
                        % as they could theoretically contain sensitive data
                        ?LOG_WARNING("Invalid SSE event error (~p)", [Code], #{domain => [ldclient]}),
                        shotgun:close(Pid)
                    end;
                (fin, _Ref, _Bin) ->
                    % Connection ended, close monitored shotgun client pid, so we can reconnect
                    ?LOG_WARNING("Streaming connection ended", #{domain => [ldclient]}),
                    shotgun:close(Pid)
                end,
            % On a read timeout shotgun exits with {shutdown, read_timeout}; the DOWN handler reconnects
            Options = #{
                async => true,
                async_mode => sse,
                handle_event => F,
                allow_reconnect => false,
                read_timeout => ReadTimeoutMs
            },
            case shotgun:get(Pid, Path ++ Query, Headers, Options) of
                {error, Reason} ->
                    shotgun:close(Pid),
                    SafeReason = ldclient_key_redaction:format_shotgun_error(Reason),
                    {error, temporary, SafeReason};
                {ok, #{status_code := StatusCode}} when StatusCode >= 400 ->
                    % Close the connection: nothing else does on this path, so the
                    % shotgun client and its connection would otherwise be left
                    % running during retry backoff.
                    shotgun:close(Pid),
                    {error, ldclient_http:is_http_error_code_recoverable(StatusCode), StatusCode};
                {ok, _Ref} ->
                    {ok, Pid}
            end
    end.

-spec read_timeout_ms() -> pos_integer().
-ifdef(TEST).
%% Tests shorten the timeout through the application env; it is not an SDK option.
read_timeout_ms() -> application:get_env(ldclient, stream_read_timeout_ms, ?STREAM_READ_TIMEOUT_MS).
-else.
read_timeout_ms() -> ?STREAM_READ_TIMEOUT_MS.
-endif.

%% @doc Processes server-sent event received from shotgun
%% @private
%%
%% @end
-spec process_event(shotgun:event(), FeatureStore :: atom(), Tag :: atom()) -> ok.
process_event(#{event := Event, data := Data}, FeatureStore, Tag) ->
    StorageDown = ldclient_update_processor_state:get_storage_initialized_state(Tag),
    case StorageDown of
        false -> ldclient_update_processor_state:set_storage_initialized_state(Tag, reload);
        _ -> ok
    end,
    EventOperation = get_event_operation(Event),
    DecodedData = decode_data(EventOperation, Data),
    ProcessResult = process_items(EventOperation, DecodedData, FeatureStore, Tag),
    true = ldclient_update_processor_state:set_initialized_state(Tag, true),
    ProcessResult.

-spec get_event_operation(Event :: binary()) -> ldclient_storage_engine:event_operation() | other.
get_event_operation(<<"put">>) -> put;
get_event_operation(<<"delete">>) -> delete;
get_event_operation(<<"patch">>) -> patch;
get_event_operation(_) -> other.

-spec decode_data(ldclient_storage_engine:event_operation() | other, binary()) -> map() | binary().
decode_data(other, Data) -> Data;
decode_data(_, Data) -> jsx:decode(Data, [return_maps]).

%% @doc Process a list of put, patch or delete items
%% @private
%%
%% @end
-spec process_items(EventOperation :: ldclient_storage_engine:event_operation(), Data :: map(), FeatureStore :: atom(), Tag :: atom()) -> ok.
process_items(put, Data, ldclient_storage_redis, Tag) ->
    [Flags, Segments] = get_put_items(Data),
    ?LOG_INFO("Received stream event with ~p flags and ~p segments", [maps:size(Flags), maps:size(Segments)], #{domain => [ldclient]}),
    ok = ldclient_storage_redis:upsert_clean(Tag, features, Flags),
    ok = ldclient_storage_redis:upsert_clean(Tag, segments, Segments),
    ok = ldclient_storage_redis:set_init(Tag);
process_items(put, Data, FeatureStore, Tag) ->
    [Flags, Segments] = get_put_items(Data),
    ?LOG_INFO("Received event with ~p flags and ~p segments", [maps:size(Flags), maps:size(Segments)], #{domain => [ldclient]}),
    ParsedFlags = maps:map(
        fun(_K, V) -> ldclient_flag:new(V) end
        , Flags),
    ParsedSegments = maps:map(
        fun(_K, V) -> ldclient_segment:new(V) end
        , Segments),
    ok = FeatureStore:upsert_clean(Tag, features, ParsedFlags),
    ok = FeatureStore:upsert_clean(Tag, segments, ParsedSegments);
process_items(patch, Data, FeatureStore, Tag) ->
    case get_patch_item(Data) of
        {Bucket, Key, Item, ParseFunction} ->
            ok = maybe_patch_item(FeatureStore, Tag, Bucket, Key, Item, ParseFunction);
        error ->
            #{<<"path">> := Path} = Data,
            ?LOG_WARNING("Unrecognized patch path ~p", [Path], #{domain => [ldclient]}),
            ok
    end;
process_items(delete, Data, FeatureStore, Tag) ->
    delete_items(Data, FeatureStore, Tag);
process_items(other, _, _, _) ->
    ok.

-spec get_put_items(Data :: map()) -> [map()].
get_put_items(#{<<"data">> := #{<<"flags">> := Flags, <<"segments">> := Segments}}) ->
    [Flags, Segments].

-spec get_patch_item(Data :: map()) -> {Bucket :: flags|segments, Key :: binary(), #{Key :: binary() => map()}, ParseFunction :: fun()} | error.
get_patch_item(#{<<"path">> := <<"/flags/",FlagKey/binary>>, <<"data">> := FlagMap}) ->
    {features, FlagKey, #{FlagKey => FlagMap}, fun ldclient_flag:new/1};
get_patch_item(#{<<"path">> := <<"/segments/",SegmentKey/binary>>, <<"data">> := SegmentMap}) ->
    {segments, SegmentKey, #{SegmentKey => SegmentMap}, fun ldclient_segment:new/1};
get_patch_item(_Data) ->
    error.

-spec delete_items(map(), atom(), atom()) -> ok.
delete_items(#{<<"path">> := <<"/flags/",Key/binary>>, <<"version">> := Version}, FeatureStore, Tag) when is_integer(Version) ->
    ok = maybe_delete_item(FeatureStore, Tag, features, Key, Version);
delete_items(#{<<"path">> := <<"/segments/",Key/binary>>, <<"version">> := Version}, FeatureStore, Tag) when is_integer(Version) ->
    ok = maybe_delete_item(FeatureStore, Tag, segments, Key, Version);
delete_items(#{<<"version">> := Version}, _FeatureStore, _Tag) when not is_integer(Version) ->
    %% The stream handler restarts the stream when the event fails.
    error(delete_version_not_integer);
delete_items(_Path, _FeatureStore, _Tag) ->
    ?LOG_ERROR("Invalid delete path", #{domain => [ldclient]}).

-spec maybe_patch_item(atom(), atom(), atom(), binary(), map(), fun()) -> ok.
maybe_patch_item(ldclient_storage_redis, Tag, Bucket, Key, Item, _ParseFunction) ->
    FlagMap = maps:get(Key, Item, #{}),
    NewVersion = maps:get(<<"version">>, FlagMap, 0),
    ok = case ldclient_storage_redis:get(Tag, Bucket, Key) of
        [] ->
            ldclient_storage_redis:upsert(Tag, Bucket, #{Key => FlagMap});
        [{Key, ExistingItem}] ->
            ExistingVersion = maps:get(version, ExistingItem, 0),
            Overwrite = (ExistingVersion == 0) or (NewVersion > ExistingVersion),
            if
                Overwrite -> ldclient_storage_redis:upsert(Tag, Bucket, #{Key => FlagMap});
                true -> ok
            end
    end;
maybe_patch_item(FeatureStore, Tag, Bucket, Key, Item, ParseFunction) ->
    FlagMap = maps:get(Key, Item, #{}),
    NewVersion = maps:get(<<"version">>, FlagMap, 0),
    ok = case FeatureStore:get(Tag, Bucket, Key) of
        [] ->
            FeatureStore:upsert(Tag, Bucket, #{Key => ParseFunction(FlagMap)});
        [{Key, ExistingItem}] ->
            ExistingVersion = maps:get(version, ExistingItem, 0),
            Overwrite = (ExistingVersion == 0) or (NewVersion > ExistingVersion),
            if
                Overwrite -> FeatureStore:upsert(Tag, Bucket, #{Key => ParseFunction(FlagMap)});
                true -> ok
            end
    end.

-spec maybe_delete_item(atom(), atom(), atom(), binary(), pos_integer()|undefined) -> ok.
maybe_delete_item(FeatureStore, Tag, Bucket, Key, NewVersion) ->
    case FeatureStore:get(Tag, Bucket, Key) of
        [] -> 
            NewDeletedFlag = ldclient_flag:new(#{<<"key">> => Key, <<"deleted">> => true, <<"version">> => NewVersion}),
            NewItem = #{Key => NewDeletedFlag},
            FeatureStore:upsert(Tag, Bucket, NewItem);
        [{Key, ExistingItem}] ->
            ExistingVersion = maps:get(version, ExistingItem, 0),
            Overwrite = (ExistingVersion == 0) or (NewVersion > ExistingVersion),
            if
                Overwrite ->
                    NewItem = #{Key => ExistingItem#{deleted => true, version => NewVersion}},
                    FeatureStore:upsert(Tag, Bucket, NewItem);
                true ->
                    ok
            end
    end.

%% @doc Fixed version of shotgun:parse_event/1
%% @private
%%
%% @end
-spec parse_shotgun_event(binary()) -> shotgun:event().
parse_shotgun_event(EventBin) ->
    shotgun:parse_event(EventBin).
