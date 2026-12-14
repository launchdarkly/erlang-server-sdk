%%-------------------------------------------------------------------
%% @doc `ldclient_instance' module
%%
%% Starts and stops client instances. One registered process runs all
%% starts and stops, one at a time. Thus two calls never run at the same
%% time, and a call cannot see an instance that another call is still
%% starting or stopping. A start that raises an error after it starts the
%% supervisor of the instance can leave a partly started instance, and later
%% calls see that instance. Also, only this process writes the settings of
%% the instances.
%%
%% SDK extension code must not call start or stop while this process runs a
%% start or a stop. Examples of this code are a custom feature store, update
%% requestor, data source or event dispatcher. Such a call fails, or it waits
%% for the request that runs it and never returns. Then all later starts and
%% stops wait too.
%% @private
%% @end
%%-------------------------------------------------------------------

-module(ldclient_instance).

-behaviour(gen_server).

%% API
-export([start/3]).
-export([stop/1]).
-export([stop_all/0]).
-export([update_processor_initialized/1]).
-export([feature_store_initialized/1]).

%% Supervision
-export([start_link/0, init/1]).

%% Behavior callbacks
-export([handle_call/3, handle_cast/2]).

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
    events_dispatcher => atom(),
    %% Module implementing the `ldclient_event_dispatch' behaviour used to
    %% deliver event batches. Defaults to `ldclient_event_dispatch_httpc'.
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

-type state() :: #{}.

-type request() :: {start, Tag :: atom(), Settings :: map()} | {stop, Tag :: atom()} | stop_all.

-type reply() :: {ok, term()} | {exception, error | exit | throw, term(), erlang:stacktrace()}.

%%===================================================================
%% API
%%===================================================================

%% @doc Start a client instance
%%
%% A start for a tag that is running or restarting does not change the
%% settings of that instance.
%% @end
-spec start(Tag :: atom(), SdkKey :: string(), Options :: options()) ->
    ok | {error, already_started | start_failed, term()}.
start(Tag, SdkKey, Options) ->
    % Parse options into settings
    Settings = ldclient_config:parse_options(SdkKey, Options),
    call({start, Tag, Settings}).

%% @doc Stop a client instance
%%
%% @end
-spec stop(Tag :: atom()) -> ok.
stop(Tag) when is_atom(Tag) ->
    call({stop, Tag}).

%% @doc Stop all client instances
%%
%% @end
-spec stop_all() -> ok.
stop_all() ->
    call(stop_all).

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
%% Supervision
%%===================================================================

%% @doc Starts the server that starts and stops the client instances
%%
%% @end
-spec start_link() ->
    {ok, Pid :: pid()} | ignore | {error, Reason :: term()}.
start_link() ->
    gen_server:start_link({local, ?MODULE}, ?MODULE, [], []).

-spec init(Args :: term()) -> {ok, State :: state()}.
init([]) ->
    {ok, #{}}.

%%===================================================================
%% Behavior callbacks
%%===================================================================

-spec handle_call(Request :: term(), From :: gen_server:from(), State :: state()) ->
    {reply, Reply :: reply(), NewState :: state()}.
handle_call(Request, _From, State) ->
    %% The caller raises the exception of a failed request again. This
    %% process continues, so a failed request does not use up the restarts
    %% that ldclient_sup allows.
    Reply =
        try
            {ok, handle_request(Request)}
        catch
            Class:Reason:Stacktrace -> {exception, Class, Reason, Stacktrace}
        end,
    {reply, Reply, State}.

-spec handle_cast(Request :: term(), State :: state()) -> {noreply, NewState :: state()}.
handle_cast(_Request, State) ->
    {noreply, State}.

%%===================================================================
%% Internal functions
%%===================================================================

%% @doc Run a request in the instance server and return its result
%% @private
%%
%% The call has no timeout because the request waits for supervisors, and
%% supervisor calls have no timeout. An exception in the request occurs
%% again in the caller. Its stack trace has the frames of the request,
%% followed by the frames of the caller.
%%
%% When the call itself fails, for example because the ldclient application
%% is not running, `gen_server:call/3' exits with the request in its reason.
%% The request of a start holds the settings, which hold the SDK key and the
%% Redis password. So the caller exits with a reason that names only the
%% request and the tag.
%% @end
-spec call(Request :: request()) -> term().
call(Request) ->
    try gen_server:call(?MODULE, Request, infinity) of
        {ok, Result} ->
            Result;
        {exception, Class, Reason, Stacktrace} ->
            {current_stacktrace, CallerStacktrace} = process_info(self(), current_stacktrace),
            erlang:raise(Class, Reason, request_frames(Stacktrace) ++ CallerStacktrace)
    catch
        exit:{Reason, {gen_server, call, _}} ->
            exit({Reason, {?MODULE, request_name(Request)}})
    end.

%% The frames of a request, without the frames of the server loop below
%% `handle_call/3'. The stack trace of an exception has a limited depth, so
%% the frames of the caller would not fit after the frames of the loop.
-spec request_frames(Stacktrace :: erlang:stacktrace()) -> erlang:stacktrace().
request_frames(Stacktrace) ->
    {Request, Loop} = lists:splitwith(fun({Module, Function, _, _}) ->
        {Module, Function} =/= {?MODULE, handle_call}
    end, Stacktrace),
    Request ++ lists:sublist(Loop, 1).

-spec request_name(Request :: request()) -> {start | stop, Tag :: atom()} | stop_all.
request_name({start, Tag, _Settings}) -> {start, Tag};
request_name({stop, Tag}) -> {stop, Tag};
request_name(stop_all) -> stop_all.

-spec handle_request(Request :: request()) -> term().
handle_request({start, Tag, Settings}) ->
    do_start(Tag, Settings);
handle_request({stop, Tag}) ->
    do_stop(Tag);
handle_request(stop_all) ->
    lists:foreach(fun do_stop/1, ldclient_config:get_registered_tags()).

%% @doc Start a client instance if its tag is free
%% @private
%%
%% Only this process adds instances to `ldclient_sup'. Thus no other start
%% can claim the tag between this check and the start of the instance.
%% @end
-spec do_start(Tag :: atom(), Settings :: map()) ->
    ok | {error, already_started | start_failed, term()}.
do_start(Tag, Settings) ->
    SupName = get_ref_from_tag(instance, Tag),
    %% An instance that exists keeps its settings.
    case lists:keyfind(SupName, 1, supervisor:which_children(ldclient_sup)) of
        {SupName, Pid, _, _} when is_pid(Pid) ->
            {error, already_started, Pid};
        {SupName, _, _, _} ->
            %% The supervisor of the instance is between restart attempts.
            {error, already_started, restarting};
        false ->
            start_new(Tag, SupName, Settings)
    end.

%% @doc Start a client instance for a free tag
%% @private
%%
%% @end
-spec start_new(Tag :: atom(), SupName :: atom(), Settings :: map()) ->
    ok | {error, start_failed, term()}.
start_new(Tag, SupName, Settings) ->
    % The processes of the instance read the settings when they start
    ok = ldclient_config:register(Tag, Settings),
    % Start instance supervisor
    UpdateSupName = get_ref_from_tag(instance_stream, Tag),
    UpdateWorkerModule = get_update_processor(Settings),
    EventsSupName = get_ref_from_tag(instance_events, Tag),
    case
        supervisor:start_child(
            ldclient_sup,
            ldclient_instance_sup:child_spec(SupName, [
                SupName, UpdateSupName, UpdateWorkerModule, EventsSupName, Tag
            ])
        )
    of
        {ok, _} ->
            % Start storage backend
            true = ldclient_update_processor_state:create_storage_initialized_state(Tag, false),
            FeatureStore = maps:get(feature_store, Settings),
            ok = FeatureStore:init(SupName, Tag, []),
            % Start stream client
            true = ldclient_update_processor_state:create_initialized_state(Tag, false),
            start_updater(UpdateSupName, UpdateWorkerModule, Tag);
        {error, Reason} ->
            %% Nothing of the instance exists once its supervisor failed to
            %% start, except the settings registered above.
            ok = ldclient_config:unregister(Tag),
            {error, start_failed, Reason}
    end.

%% @doc Stop a client instance
%% @private
%%
%% @end
-spec do_stop(Tag :: atom()) -> ok.
do_stop(Tag) ->
    % TODO only stop stream instance if it's running
    % Terminate stream
    StreamSupName = get_ref_from_tag(instance_stream, Tag),
    ok = ldclient_updater:stop(StreamSupName),
    % Terminate storage
    FeatureStore = ldclient_config:get_value(Tag, feature_store),
    ok = FeatureStore:terminate(Tag),
    % Terminate instance supervisors
    SupName = get_ref_from_tag(instance, Tag),
    ok = supervisor:terminate_child(ldclient_sup, SupName),
    ok = supervisor:delete_child(ldclient_sup, SupName),
    ldclient_update_processor_state:delete_initialized_state(Tag),
    ldclient_update_processor_state:delete_storage_initialized_state(Tag),
    ldclient_update_processor_state:delete_warning_states(Tag),
    ldclient_config:unregister(Tag).

%% @doc Get a supervisor registration name for a given tag
%% @private
%%
%% @end
-spec get_ref_from_tag(atom(), Tag :: atom()) -> atom().
get_ref_from_tag(instance, Tag) when is_atom(Tag) ->
    list_to_atom("ldclient_instance_" ++ atom_to_list(Tag));
get_ref_from_tag(instance_stream, Tag) when is_atom(Tag) ->
    list_to_atom("ldclient_instance_stream_" ++ atom_to_list(Tag));
get_ref_from_tag(instance_events, Tag) when is_atom(Tag) ->
    list_to_atom("ldclient_instance_events_" ++ atom_to_list(Tag)).

%% @doc Initialize update processor client and start listening
%% @private
%%
%% @end
-spec start_updater(atom(), atom(), atom()) ->
    ok.
start_updater(UpdateSupName, UpdateWorkerModule, Tag) ->
    {ok, _Pid} = ldclient_updater:start(UpdateSupName, UpdateWorkerModule, Tag),
    ok.

%% @doc Get update processor module name depending on settings
%% @private
%%
%% @end
-spec get_update_processor(
    Settings :: #{
        stream := boolean(),
        offline := boolean(),
        use_ldd := boolean(),
        file_datasource := boolean(),
        datasource := atom(),
        _ => _
    }
) -> atom().
get_update_processor(#{offline := true}) ->
    ldclient_update_null_server;
get_update_processor(#{use_ldd := true}) ->
    ldclient_update_null_server;
get_update_processor(#{datasource := DataSource}) when DataSource /= undefined ->
    list_to_atom("ldclient_update_" ++ atom_to_list(DataSource) ++ "_server");
get_update_processor(#{file_datasource := true}) ->
    ldclient_update_file_server;
get_update_processor(#{stream := false}) ->
    ldclient_update_poll_server;
get_update_processor(#{stream := true}) ->
    ldclient_update_stream_server.
