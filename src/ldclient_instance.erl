%%-------------------------------------------------------------------
%% @doc `ldclient_instance' module
%%
%% Starts and stops client instances.
%%
%% A start or a stop must first get the claim of its tag from the instance
%% server. The instance server is a registered process. It gives the claim
%% of a tag to one start or stop at a time. The other starts and stops of
%% that tag wait for the claim, in the order of their calls. Starts and
%% stops of different tags do not wait for each other in this process.
%%
%% The process that calls start or stop does the work of its claim. It
%% starts or stops the supervisor of the instance, the feature store and the
%% data source. Thus SDK extension code, such as a custom feature store,
%% runs in that process and not in the instance server. The instance server
%% only writes the settings of the instances. It writes the settings of a
%% tag only for the process that has the claim of the tag.
%%
%% A tag has one of these states:
%% <ul>
%% <li>free: no claim, and `ldclient_sup' has no child for the tag.</li>
%% <li>running: no claim, and `ldclient_sup' has a child for the tag.</li>
%% <li>starting: a start has the claim.</li>
%% <li>stopping: a stop, or a cleanup after a stop or start that exited,
%% has the claim.</li>
%% </ul>
%% The instance server stores only the claims. The process that has a claim
%% gets the free or running state from `ldclient_sup'.
%%
%% The instance server monitors the process that has a claim. That process
%% can exit before it releases the claim. A start that did not register
%% settings owns no part of an instance, so its claim goes to the next
%% request. For any other claim, the server gives the claim to a new cleanup
%% process. The cleanup process stops the parts of the instance that exist,
%% and then the server removes the settings. Then the tag is free. The
%% cleanup process calls `terminate' of the feature store also when `init'
%% of the store did not run or did not complete. It also calls `terminate'
%% when a stop already called it, because the stop can exit during or after
%% `terminate'. The cleanup process ignores errors from `terminate'. It
%% traps exits, so the exit of a process that extension code links to it
%% does not stop it.
%%
%% Each write of the settings is a call to the application controller,
%% which does not answer while an application stops. The write then fails
%% after 5 seconds, and the start or stop exits with the reason
%% `settings_not_written'. The application controller can still apply the
%% write later. Thus after a failed write, a release with `remove' removes
%% the settings again.
%%
%% A start that raises an error after it starts the supervisor of the
%% instance can leave a partly started instance. Later calls see that
%% instance, and a stop removes it.
%%
%% `ldclient_sup' runs its own calls one at a time. Thus the steps of a
%% start or a stop that `ldclient_sup' runs still wait for the steps of
%% other tags. These steps add the supervisor of the instance and its first
%% children, such as the event dispatcher, and remove the supervisor.
%%
%% SDK extension code must not call start or stop. Examples of this code
%% are a custom feature store, update requestor, data source or event
%% dispatcher. A call for the tag that the code starts or stops waits for
%% its own claim and never returns. A call from code that `ldclient_sup'
%% runs waits for `ldclient_sup' and never returns.
%% @private
%% @end
%%-------------------------------------------------------------------

-module(ldclient_instance).

-behaviour(gen_server).

-include_lib("kernel/include/logger.hrl").

%% API
-export([start/3]).
-export([stop/1]).
-export([stop_all/0]).
-export([update_processor_initialized/1]).
-export([feature_store_initialized/1]).

%% Supervision
-export([start_link/0, init/1]).

%% Behavior callbacks
-export([handle_call/3, handle_cast/2, handle_info/2]).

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

-type kind() :: start | stop.
%% The kind of request that has a claim.

-type outcome() :: keep | remove.
%% What the instance server does with the settings of a tag when a claim
%% ends. A start claim removes only the settings that it registered.

-type request_name() :: {start | stop, Tag :: atom()} | stop_all.
%% The name of a request in the exit reason of a failed call.

-type claim() :: #{
    server := pid(),
    tag := atom(),
    ref := reference(),
    name := request_name()
}.
%% The claim of a tag, as the process that has it sees it.

-type holder() :: #{
    kind := kind(),
    ref := reference(),
    pid := pid(),
    monitor := reference(),
    registered := boolean()
}.
%% The claim of a tag, as the instance server sees it. `registered' is true
%% after the holder registers settings for the tag.

-type tag_state() :: #{
    holder := holder(),
    waiting := queue:queue({kind(), gen_server:from()})
}.

-type state() :: #{
    tags := #{atom() => tag_state()},
    monitors := #{reference() => atom()}
}.

-type request() ::
    {claim, Tag :: atom(), kind()}
    | {register, Tag :: atom(), Ref :: reference(), Settings :: map()}
    | {release, Tag :: atom(), Ref :: reference(), outcome()}.

-type write_result() :: ok | {error, settings_not_written}.
%% The reply to a register or release request. Only a request that writes
%% the settings can get the error.

%%===================================================================
%% API
%%===================================================================

%% @doc Start a client instance
%%
%% A start for a tag that is running or restarting does not change the
%% settings of that instance. A start for a tag that another start or stop
%% has claimed waits until that start or stop completes.
%% @end
-spec start(Tag :: atom(), SdkKey :: string(), Options :: options()) ->
    ok | {error, already_started | start_failed, term()}.
start(Tag, SdkKey, Options) ->
    % Parse options into settings
    Settings = ldclient_config:parse_options(SdkKey, Options),
    start_claimed(claim(Tag, start, {start, Tag}), Settings).

%% @doc Stop a client instance
%%
%% A stop for a tag that another start or stop has claimed waits until that
%% start or stop completes.
%% @end
-spec stop(Tag :: atom()) -> ok.
stop(Tag) when is_atom(Tag) ->
    stop_claimed(claim(Tag, stop, {stop, Tag})).

%% @doc Stop all client instances
%%
%% Stops each tag that has settings when this function starts. A tag that
%% has no settings when its stop gets the claim is not stopped.
%% @end
-spec stop_all() -> ok.
stop_all() ->
    lists:foreach(fun stop_registered/1, ldclient_config:get_registered_tags()).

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

%% @doc Starts the server that gives the claims of the tags
%%
%% @end
-spec start_link() ->
    {ok, Pid :: pid()} | ignore | {error, Reason :: term()}.
start_link() ->
    gen_server:start_link({local, ?MODULE}, ?MODULE, [], []).

-spec init(Args :: term()) -> {ok, State :: state()}.
init([]) ->
    {ok, #{tags => #{}, monitors => #{}}}.

%%===================================================================
%% Behavior callbacks
%%===================================================================

-spec handle_call(Request :: request(), From :: gen_server:from(), State :: state()) ->
    {reply, write_result(), NewState :: state()} | {noreply, NewState :: state()}.
handle_call({claim, Tag, Kind}, From, State = #{tags := Tags}) ->
    case Tags of
        #{Tag := TagState = #{waiting := Waiting}} ->
            NewTagState = TagState#{waiting := queue:in({Kind, From}, Waiting)},
            {noreply, State#{tags := Tags#{Tag := NewTagState}}};
        #{} ->
            {noreply, grant(Tag, Kind, From, queue:new(), State)}
    end;
handle_call({register, Tag, Ref, Settings}, _From, State) ->
    Holder = #{ref := Ref} = get_holder(Tag, State),
    Reply = write_settings(fun() -> ldclient_config:register(Tag, Settings) end),
    %% A failed write can still change the settings later. Thus the holder
    %% is registered also after a failed write.
    {reply, Reply, set_holder(Tag, Holder#{registered := true}, State)};
handle_call({release, Tag, Ref, Outcome}, _From, State = #{monitors := Monitors}) ->
    Holder = #{ref := Ref, monitor := Monitor} = get_holder(Tag, State),
    true = erlang:demonitor(Monitor, [flush]),
    Reply = apply_outcome(Tag, Holder, Outcome),
    {reply, Reply, next(Tag, State#{monitors := maps:remove(Monitor, Monitors)})}.

-spec handle_cast(Request :: term(), State :: state()) -> {noreply, NewState :: state()}.
handle_cast(_Request, State) ->
    {noreply, State}.

-spec handle_info(Info :: term(), State :: state()) -> {noreply, NewState :: state()}.
handle_info({'DOWN', Monitor, process, _Pid, _Reason}, State = #{monitors := Monitors}) ->
    case maps:take(Monitor, Monitors) of
        {Tag, NewMonitors} ->
            {noreply, holder_exited(Tag, State#{monitors := NewMonitors})};
        error ->
            {noreply, State}
    end;
handle_info(_Info, State) ->
    {noreply, State}.

%%===================================================================
%% Instance server
%%===================================================================

%% @doc Give the claim of a tag to the process of a request
%% @private
%%
%% The server monitors the process before the reply. A process that exited
%% already causes a `DOWN' message at once.
%% @end
-spec grant(Tag :: atom(), Kind :: kind(), From :: gen_server:from(),
    Waiting :: queue:queue({kind(), gen_server:from()}), State :: state()) -> state().
grant(Tag, Kind, From = {Pid, _}, Waiting, State = #{tags := Tags, monitors := Monitors}) ->
    Ref = make_ref(),
    Monitor = erlang:monitor(process, Pid),
    Holder = #{kind => Kind, ref => Ref, pid => Pid, monitor => Monitor, registered => false},
    ok = gen_server:reply(From, {ok, self(), Ref}),
    State#{
        tags := Tags#{Tag => #{holder => Holder, waiting => Waiting}},
        monitors := Monitors#{Monitor => Tag}
    }.

%% @doc Give the claim of a tag to the next request, or free the tag
%% @private
%%
%% @end
-spec next(Tag :: atom(), State :: state()) -> state().
next(Tag, State = #{tags := Tags}) ->
    #{Tag := #{waiting := Waiting}} = Tags,
    case queue:out(Waiting) of
        {{value, {Kind, From}}, Rest} ->
            grant(Tag, Kind, From, Rest, State);
        {empty, _} ->
            State#{tags := maps:remove(Tag, Tags)}
    end.

%% @doc Handle the exit of the process that has the claim of a tag
%% @private
%%
%% A start that did not register settings owns no part of an instance. Its
%% claim goes to the next request. Any other claim goes to a cleanup
%% process, which runs the remaining steps of a stop.
%% @end
-spec holder_exited(Tag :: atom(), State :: state()) -> state().
holder_exited(Tag, State = #{monitors := Monitors}) ->
    case get_holder(Tag, State) of
        #{kind := start, registered := false} ->
            next(Tag, State);
        Holder = #{kind := Kind, ref := Ref} ->
            ?LOG_WARNING("The ~p of instance ~p did not complete, because its process exited. The SDK stops the parts of the instance that exist.",
                [Kind, Tag], #{domain => [ldclient]}),
            Claim = #{server => self(), tag => Tag, ref => Ref, name => {stop, Tag}},
            {Pid, Monitor} = spawn_monitor(fun() -> cleanup(Claim) end),
            NewState = set_holder(Tag, Holder#{pid := Pid, monitor := Monitor}, State),
            NewState#{monitors := Monitors#{Monitor => Tag}}
    end.

-spec apply_outcome(Tag :: atom(), Holder :: holder(), Outcome :: outcome()) -> write_result().
apply_outcome(Tag, #{kind := stop}, remove) ->
    write_settings(fun() -> ldclient_config:unregister(Tag) end);
apply_outcome(Tag, #{kind := start, registered := true}, remove) ->
    write_settings(fun() -> ldclient_config:unregister(Tag) end);
apply_outcome(_Tag, _Holder, _Outcome) ->
    ok.

%% @doc Write the settings of the instances
%% @private
%%
%% The write calls the application controller, with a timeout of 5
%% seconds. Do not use the timeout `infinity'. While an application stops,
%% the application controller waits for the application, and the
%% application can wait for a stop in this server. Then the two would wait
%% for each other forever. A failed write does not stop this server,
%% because the server has the claims of all tags. The reply does not hold
%% the reason of the failure, because that reason holds the settings of all
%% instances.
%% @end
-spec write_settings(Write :: fun(() -> ok)) -> write_result().
write_settings(Write) ->
    try
        Write()
    catch
        _:_ -> {error, settings_not_written}
    end.

-spec get_holder(Tag :: atom(), State :: state()) -> holder().
get_holder(Tag, #{tags := Tags}) ->
    #{Tag := #{holder := Holder}} = Tags,
    Holder.

-spec set_holder(Tag :: atom(), Holder :: holder(), State :: state()) -> state().
set_holder(Tag, Holder, State = #{tags := Tags}) ->
    #{Tag := TagState} = Tags,
    State#{tags := Tags#{Tag := TagState#{holder := Holder}}}.

%%===================================================================
%% Claims
%%===================================================================

%% @doc Get the claim of a tag
%% @private
%%
%% Waits until no other start or stop has the claim of the tag.
%% @end
-spec claim(Tag :: atom(), Kind :: kind(), Name :: request_name()) -> claim().
claim(Tag, Kind, Name) ->
    {ok, Server, Ref} = call(?MODULE, {claim, Tag, Kind}, Name),
    #{server => Server, tag => Tag, ref => Ref, name => Name}.

%% @doc Register the settings of the tag of a claim
%% @private
%%
%% @end
-spec register_settings(Claim :: claim(), Settings :: map()) -> ok.
register_settings(#{server := Server, tag := Tag, ref := Ref, name := Name}, Settings) ->
    call(Server, {register, Tag, Ref, Settings}, Name).

%% @doc Release a claim
%% @private
%%
%% @end
-spec release(Claim :: claim(), Outcome :: outcome()) -> ok.
release(#{server := Server, tag := Tag, ref := Ref, name := Name}, Outcome) ->
    call(Server, {release, Tag, Ref, Outcome}, Name).

%% @doc Release a claim after an exception, and raise the exception again
%% @private
%%
%% A failed release does not hide the exception. A release fails when the
%% instance server exited, and then the claim does not exist. A release
%% also fails when the server cannot remove the settings, and then the
%% server ends the claim all the same.
%% @end
-spec release_and_raise(Claim :: claim(), Outcome :: outcome(),
    Class :: error | exit | throw, Reason :: term(), Stacktrace :: erlang:stacktrace()) -> no_return().
release_and_raise(Claim, Outcome, Class, Reason, Stacktrace) ->
    _ = catch release(Claim, Outcome),
    erlang:raise(Class, Reason, Stacktrace).

%% @doc Call the instance server
%% @private
%%
%% The call has no timeout. A claim waits for the start or stop that has
%% the claim of the tag, and that start or stop has no timeout.
%%
%% When the call fails, for example because the ldclient application is not
%% running, `gen_server:call/3' exits with the request in its reason. The
%% request to register settings holds the SDK key and the Redis password.
%% So the caller exits with a reason that names only the request and the
%% tag. When the server replies `{error, Reason}', the caller exits in the
%% same way.
%% @end
-spec call(Server :: pid() | atom(), Request :: request(), Name :: request_name()) -> term().
call(Server, Request, Name) ->
    try gen_server:call(Server, Request, infinity) of
        {error, Reason} ->
            exit({Reason, {?MODULE, Name}});
        Reply ->
            Reply
    catch
        exit:{Reason, {gen_server, call, _}} ->
            exit({Reason, {?MODULE, Name}})
    end.

%%===================================================================
%% Start and stop
%%===================================================================

%% @doc Start a client instance with the claim of its tag
%% @private
%%
%% Each step after the claim is in one of two `try' blocks, so a step that
%% raises releases the claim once. Before the supervisor of the instance
%% starts, no part of the instance exists. So the release removes the
%% settings that this start registered. After the supervisor starts, the
%% instance keeps its settings.
%% @end
-spec start_claimed(Claim :: claim(), Settings :: map()) ->
    ok | {error, already_started | start_failed, term()}.
start_claimed(Claim, Settings) ->
    try add_instance(Claim, Settings) of
        {started, Parts} ->
            start_parts(Claim, Settings, Parts);
        Error ->
            %% A start claim removes only the settings that it registered.
            %% Thus the release keeps the settings of a running instance.
            ok = release(Claim, remove),
            Error
    catch
        Class:Reason:Stacktrace ->
            release_and_raise(Claim, remove, Class, Reason, Stacktrace)
    end.

%% @doc Add the supervisor of an instance to ldclient_sup if the tag is free
%% @private
%%
%% An instance that exists keeps its settings.
%% @end
-spec add_instance(Claim :: claim(), Settings :: map()) ->
    {started, {SupName :: atom(), UpdateSupName :: atom(), UpdateWorkerModule :: atom()}}
    | {error, already_started | start_failed, term()}.
add_instance(Claim = #{tag := Tag}, Settings) ->
    SupName = get_ref_from_tag(instance, Tag),
    case lists:keyfind(SupName, 1, supervisor:which_children(ldclient_sup)) of
        {SupName, Pid, _, _} when is_pid(Pid) ->
            {error, already_started, Pid};
        {SupName, _, _, _} ->
            %% The supervisor of the instance is between restart attempts.
            {error, already_started, restarting};
        false ->
            % The processes of the instance read the settings when they start
            ok = register_settings(Claim, Settings),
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
                    {started, {SupName, UpdateSupName, UpdateWorkerModule}};
                {error, Reason} ->
                    %% Nothing of the instance exists once its supervisor
                    %% failed to start, except the settings registered above.
                    {error, start_failed, Reason}
            end
    end.

%% @doc Start the feature store and the data source of an instance
%% @private
%%
%% The supervisor of the instance exists, so the instance keeps its
%% settings when a step raises. The release after the steps is outside the
%% `try' block, so a failed release does not release the claim again.
%% @end
-spec start_parts(Claim :: claim(), Settings :: map(),
    Parts :: {SupName :: atom(), UpdateSupName :: atom(), UpdateWorkerModule :: atom()}) -> ok.
start_parts(Claim = #{tag := Tag}, Settings, {SupName, UpdateSupName, UpdateWorkerModule}) ->
    try
        % Start storage backend
        true = ldclient_update_processor_state:create_storage_initialized_state(Tag, false),
        FeatureStore = maps:get(feature_store, Settings),
        ok = FeatureStore:init(SupName, Tag, []),
        % Start stream client
        true = ldclient_update_processor_state:create_initialized_state(Tag, false),
        ok = start_updater(UpdateSupName, UpdateWorkerModule, Tag)
    catch
        Class:Reason:Stacktrace ->
            release_and_raise(Claim, keep, Class, Reason, Stacktrace)
    end,
    release(Claim, keep).

%% @doc Stop a client instance with the claim of its tag
%% @private
%%
%% A stop that raises keeps the settings, because a part of the instance
%% can still run. The release after the steps is outside the `try' block,
%% so a failed release does not release the claim again.
%% @end
-spec stop_claimed(Claim :: claim()) -> ok.
stop_claimed(Claim = #{tag := Tag}) ->
    try
        ok = stop_parts(Tag)
    catch
        Class:Reason:Stacktrace ->
            release_and_raise(Claim, keep, Class, Reason, Stacktrace)
    end,
    release(Claim, remove).

%% @doc Stop a client instance if its tag has settings
%% @private
%%
%% @end
-spec stop_registered(Tag :: atom()) -> ok.
stop_registered(Tag) ->
    Claim = claim(Tag, stop, stop_all),
    case lists:member(Tag, ldclient_config:get_registered_tags()) of
        true -> stop_claimed(Claim);
        false -> release(Claim, keep)
    end.

%% @doc Stop the parts of a client instance
%% @private
%%
%% @end
-spec stop_parts(Tag :: atom()) -> ok.
stop_parts(Tag) ->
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
    delete_states(Tag).

%% @doc Stop the parts of an instance whose claim holder exited
%% @private
%%
%% This function runs in a cleanup process that has the claim. The holder
%% could exit after any step of a start or a stop. So each step can fail,
%% and a failed step does not stop the next steps. The release removes the
%% settings.
%%
%% The holder can exit because the `terminate' of its feature store linked
%% it to a process that exited. The cleanup process runs that `terminate'
%% again. It traps exits, so the same link does not stop it. Otherwise the
%% server would start a new cleanup process for each exit, with no end.
%% @end
-spec cleanup(Claim :: claim()) -> ok.
cleanup(Claim = #{tag := Tag}) ->
    _ = process_flag(trap_exit, true),
    SupName = get_ref_from_tag(instance, Tag),
    %% The holder can exit inside its `start_child' call. Then this check
    %% finds the new child only if `ldclient_sup' gets that call before this
    %% `which_children' call. This order holds on a local node. But OTP
    %% promises the order of messages only from one sender to one receiver.
    case lists:keymember(SupName, 1, supervisor:which_children(ldclient_sup)) of
        true ->
            _ = catch ldclient_updater:stop(get_ref_from_tag(instance_stream, Tag)),
            _ = catch terminate_store(Tag),
            _ = supervisor:terminate_child(ldclient_sup, SupName),
            _ = supervisor:delete_child(ldclient_sup, SupName);
        false ->
            ok
    end,
    _ = catch delete_states(Tag),
    release(Claim, remove).

-spec terminate_store(Tag :: atom()) -> ok.
terminate_store(Tag) ->
    FeatureStore = ldclient_config:get_value(Tag, feature_store),
    FeatureStore:terminate(Tag).

%% @doc Delete the process states of an instance
%% @private
%%
%% The name of the storage state comes from the settings, so the settings
%% must exist.
%% @end
-spec delete_states(Tag :: atom()) -> ok.
delete_states(Tag) ->
    ldclient_update_processor_state:delete_initialized_state(Tag),
    ldclient_update_processor_state:delete_storage_initialized_state(Tag),
    ldclient_update_processor_state:delete_warning_states(Tag),
    ok.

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
