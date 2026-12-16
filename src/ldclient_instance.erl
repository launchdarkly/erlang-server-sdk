%%-------------------------------------------------------------------
%% @doc `ldclient_instance' module
%%
%% Starts and stops SDK instances.
%%
%% The settings of each tag are a row in an ETS table (see
%% `ldclient_config'). A start writes the row with `ets:insert_new/2', so a
%% start for a tag that has a row changes nothing and returns
%% `already_started' at once. Otherwise the start adds the instance
%% supervisor to `ldclient_sup' with one `supervisor:start_child/2' call. The
%% instance supervisor reads the settings by tag and starts all parts of the
%% instance as static children. If that call fails, the start removes the row
%% that it wrote.
%%
%% A stop removes the instance supervisor from `ldclient_sup' and then removes
%% the rows of the tag. Only the stop that removed the child removes the rows.
%% Thus a tag with a child in `ldclient_sup' always has its row, and only the
%% start that wrote a row or the stop of its instance removes the row.
%%
%% Each start, stop and stop of all instances runs in a new process that is
%% not linked to the caller. If the caller exits, that process still
%% completes, so no tag keeps a row without an instance.
%% @private
%% @end
%%-------------------------------------------------------------------

-module(ldclient_instance).

%% API
-export([start/3]).
-export([stop/1]).
-export([stop_all/0]).
-export([is_running/1]).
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
    Settings = ldclient_config:parse_options(SdkKey, Options),
    run_detached(fun() -> start_registered(Tag, Settings) end).

%% @doc Stop a client instance
%%
%% Returns `{error, not_found, Tag}' if the tag has no instance supervisor. A
%% tag whose start is still in progress has none yet.
%% @end
-spec stop(Tag :: atom()) -> ok | {error, not_found, atom()}.
stop(Tag) when is_atom(Tag) ->
    run_detached(fun() -> stop_child(Tag) end).

%% @doc Stop all client instances
%%
%% Stops the instance of each tag that has settings when the call starts.
%% @end
-spec stop_all() -> ok.
stop_all() ->
    run_detached(fun() ->
        lists:foreach(fun(Tag) -> _ = stop_child(Tag) end, ldclient_config:get_registered_tags())
    end).

%% @doc Whether the instance supervisor of a tag runs
%%
%% The supervisor does not run while `ldclient_sup' restarts it, and after it
%% stopped at its restart limit. In the second case, the tag keeps its
%% settings until a stop.
%% @end
-spec is_running(Tag :: atom()) -> boolean().
is_running(Tag) ->
    is_pid(whereis(ldclient_instance_sup:name(Tag))).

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

-spec start_registered(Tag :: atom(), Settings :: ldclient_config:instance()) ->
    ok | {error, already_started | start_failed, term()}.
start_registered(Tag, Settings) ->
    case ldclient_config:register(Tag, Settings) of
        ok ->
            start_child(Tag, Settings);
        {error, already_registered} ->
            already_started(Tag)
    end.

%% The tag has a row, so another start wrote it, or its instance runs or
%% stops. Return at once, without a call to ldclient_sup.
-spec already_started(Tag :: atom()) -> {error, already_started, pid() | restarting}.
already_started(Tag) ->
    case whereis(ldclient_instance_sup:name(Tag)) of
        Pid when is_pid(Pid) -> {error, already_started, Pid};
        undefined -> {error, already_started, restarting}
    end.

-spec start_child(Tag :: atom(), Settings :: ldclient_config:instance()) ->
    ok | {error, start_failed, term()}.
start_child(Tag, Settings) ->
    try
        case start_testdata_server(Settings) of
            ok -> supervisor:start_child(ldclient_sup, ldclient_instance_sup:child_spec(Tag));
            {error, _} = TestDataError -> TestDataError
        end
    of
        {ok, _Pid} ->
            ok;
        {error, Reason} ->
            ok = remove_rows(Tag, Settings),
            {error, start_failed, Reason}
    catch
        Class:Reason:Stacktrace ->
            %% For example, ldclient_sup stops because the application stops.
            _ = (catch remove_rows(Tag, Settings)),
            erlang:raise(Class, Reason, Stacktrace)
    end.

%% A testdata data source sends the flags of a test data server to the
%% instance. The test data servers are children of ldclient_sup, and one
%% server can serve many instances. The update processor of the instance
%% cannot start the server, because it starts inside a call to ldclient_sup.
%% So the start adds the server first.
-spec start_testdata_server(Settings :: ldclient_config:instance()) -> ok | {error, term()}.
start_testdata_server(#{datasource := testdata, testdata_tag := TestDataTag}) ->
    case supervisor:start_child(ldclient_sup, ldclient_testdata:child_spec(TestDataTag, [])) of
        {ok, _} -> ok;
        {error, {already_started, _}} -> ok;
        {error, _} = Error -> Error
    end;
start_testdata_server(_Settings) ->
    ok.

-spec stop_child(Tag :: atom()) -> ok | {error, not_found, atom()}.
stop_child(Tag) ->
    Id = ldclient_instance_sup:name(Tag),
    case supervisor:terminate_child(ldclient_sup, Id) of
        ok ->
            case supervisor:delete_child(ldclient_sup, Id) of
                ok ->
                    remove_rows(Tag);
                {error, not_found} ->
                    %% Another stop removed the child, and it removes the rows.
                    ok
            end;
        {error, not_found} ->
            {error, not_found, Tag}
    end.

%% Remove the settings and the states of a stopped instance.
-spec remove_rows(Tag :: atom()) -> ok.
remove_rows(Tag) ->
    case ldclient_config:get_registered_settings(Tag) of
        {ok, Settings} -> remove_rows(Tag, Settings);
        error -> ok
    end.

%% Remove the states first. Until the settings are gone, no other start can
%% use the tag and write new states.
-spec remove_rows(Tag :: atom(), Settings :: ldclient_config:instance()) -> ok.
remove_rows(Tag, #{feature_store := FeatureStore} = Settings) ->
    true = ldclient_update_processor_state:delete_states(Tag, FeatureStore),
    ldclient_config:unregister(Tag, Settings).

%% Run Fun in a new process and return its result. The process is not linked
%% to the caller, so an exit of the caller does not stop Fun in the middle.
%% The process uses the group leader of the ldclient application. Thus the
%% stop of the application of the caller does not stop it either.
%%
%% An error in Fun is raised again in the caller. The stack trace has the
%% frames of Fun and of the caller, without arguments, because an argument
%% can hold the settings of an instance.
-spec run_detached(Fun :: fun(() -> Result)) -> Result.
run_detached(Fun) ->
    GroupLeader = ldclient_group_leader(),
    {Pid, Ref} = spawn_monitor(fun() ->
        true = group_leader(GroupLeader, self()),
        exit({?MODULE, try {ok, Fun()} catch C:R:S -> {raised, C, R, S} end})
    end),
    receive
        {'DOWN', Ref, process, Pid, {?MODULE, {ok, Result}}} ->
            Result;
        {'DOWN', Ref, process, Pid, {?MODULE, {raised, Class, Reason, Stacktrace}}} ->
            {current_stacktrace, [_ | CallerStacktrace]} = process_info(self(), current_stacktrace),
            erlang:raise(Class, Reason, without_arguments(Stacktrace ++ CallerStacktrace));
        {'DOWN', Ref, process, Pid, Reason} ->
            exit(Reason)
    end.

-spec ldclient_group_leader() -> pid().
ldclient_group_leader() ->
    case whereis(ldclient_sup) of
        undefined ->
            group_leader();
        Sup ->
            case process_info(Sup, group_leader) of
                {group_leader, GroupLeader} -> GroupLeader;
                undefined -> group_leader()
            end
    end.

-spec without_arguments(Stacktrace :: [tuple()]) -> [tuple()].
without_arguments(Stacktrace) ->
    [{M, F, arity(A), L} || {M, F, A, L} <- Stacktrace].

-spec arity(Arguments :: arity() | list()) -> arity().
arity(Arguments) when is_list(Arguments) -> length(Arguments);
arity(Arity) -> Arity.
