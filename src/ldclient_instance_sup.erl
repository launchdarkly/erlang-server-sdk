%%-------------------------------------------------------------------
%% @doc Instance supervisor
%%
%% Each SDK instance has one instance supervisor, which is a child of
%% `ldclient_sup'. The supervisor reads the settings of its tag and starts all
%% parts of the instance as static children, in this order: the processes of
%% the feature store, the update processor and the event processes. Thus a
%% restart of the supervisor starts the whole instance again.
%%
%% The strategy is `rest_for_one'. When a child of this supervisor exits, the
%% supervisor starts it again, and also the children after it. The update
%% processor writes to the store, and a restarted store can be empty. So a
%% restart of a store child also restarts the update processor, which loads
%% all flags again. The event supervisor is last, so its exit restarts only
%% the event processes. A restart of a store child or of the update
%% supervisor also restarts the event processes, and the events that they
%% buffer are lost.
%%
%% The update supervisor is `transient'. If the update processor exits too
%% often, the update supervisor stops with reason `shutdown', and this
%% supervisor does not start it again. The store and the event processes
%% continue, and the instance does not get flag updates. Without this rule,
%% an update processor that always fails restarts the whole instance until
%% this supervisor stops too. A stop and a start of the instance starts the
%% update processor again.
%%
%% This supervisor is a `transient' child of `ldclient_sup'. If its children
%% exit more often than it allows, it stops with reason `shutdown', and
%% `ldclient_sup' does not start it again. The application and the other
%% instances continue. The tag keeps its settings and its child in
%% `ldclient_sup' until a stop of the instance. Without this rule, a store or
%% event fault that persists restarts the instance until `ldclient_sup' stops
%% the application. If this supervisor exits for another reason, for example
%% a kill, `ldclient_sup' starts it again.
%% @private
%% @end
%%-------------------------------------------------------------------

-module(ldclient_instance_sup).

-include("ldclient_logger.hrl").

-behaviour(supervisor).

%% Supervision
-export([start_link/1, init/1, child_spec/1, name/1]).

%% Helper macro for declaring children of supervisor
-define(CHILD(Id, Module, Args, Type), {Id, {Module, start_link, Args}, permanent, 5000, Type, [Module]}).

%% How many times a start can wait for a process of an earlier instance
%% supervisor of the same tag, and how long it waits each time.
-define(START_ATTEMPTS, 10).
-define(EXIT_WAIT_MS, 5000).

%% @doc The child spec of the instance supervisor of a tag in `ldclient_sup'
%%
%% The spec holds only the tag. The supervisor reads the settings of the tag
%% when it starts.
%% @end
-spec child_spec(Tag :: atom()) -> supervisor:child_spec().
child_spec(Tag) ->
    #{
        id => name(Tag),
        start => {?MODULE, start_link, [Tag]},
        %% At its restart limit, this supervisor exits with reason
        %% `shutdown'. Then ldclient_sup does not start it again.
        restart => transient,
        %% Each child has its own shutdown time. The supervisor waits for all
        %% of them, so each child can clean up in its terminate callback.
        shutdown => infinity,
        type => supervisor,
        modules => [?MODULE]
    }.

%% @doc The registered name of the instance supervisor of a tag
%%
%% This name is also the child id in `ldclient_sup'.
%% @end
-spec name(Tag :: atom()) -> atom().
name(Tag) when is_atom(Tag) ->
    list_to_atom("ldclient_instance_" ++ atom_to_list(Tag)).

%%===================================================================
%% Supervision
%%===================================================================

-spec start_link(Tag :: atom()) ->
    {ok, Pid :: pid()} | ignore | {error, Reason :: term()}.
start_link(Tag) ->
    ?LD_LOG_INFO("Starting instance supervisor for ~p with name ~p", [Tag, name(Tag)]),
    start_link(Tag, ?START_ATTEMPTS).

%% A supervisor that is killed does not stop its children. They stop when
%% they get the exit signal, and some of them first run terminate callbacks.
%% Until then, they keep their registered names. So the restart of a killed
%% instance supervisor can find a name that a child of the old supervisor
%% still holds. Then the start waits until that process exits, and tries
%% again. Each wait is in ldclient_sup, so it delays other starts and stops.
%% Without the wait, ldclient_sup tries the restart again at once, and it can
%% use all of its restarts in a few milliseconds and stop the application.
%% The start waits only for a process whose parent is dead. A process with a
%% live parent, for example a child of another instance, does not exit soon.
-spec start_link(Tag :: atom(), Attempts :: pos_integer()) ->
    {ok, Pid :: pid()} | ignore | {error, Reason :: term()}.
start_link(Tag, Attempts) ->
    case supervisor:start_link({local, name(Tag)}, ?MODULE, Tag) of
        {error, Reason} = Error when Attempts > 1 ->
            case orphan(Reason) of
                {ok, Pid} ->
                    ok = wait_for_exit(Pid),
                    start_link(Tag, Attempts - 1);
                error ->
                    Error
            end;
        Result ->
            Result
    end.

-spec init(Tag :: atom()) ->
    {ok, {{supervisor:strategy(), non_neg_integer(), pos_integer()}, [supervisor:child_spec()]}}.
init(Tag) ->
    FeatureStore = ldclient_config:get_value(Tag, feature_store),
    UpdateWorkerModule = get_update_processor(Tag),
    %% The children start again, so they have not initialized yet.
    true = ldclient_update_processor_state:reset_states(Tag),
    UpdateSupName = list_to_atom("ldclient_instance_stream_" ++ atom_to_list(Tag)),
    EventSupName = list_to_atom("ldclient_instance_events_" ++ atom_to_list(Tag)),
    UpdateSup = {ldclient_update_sup, {ldclient_update_sup, start_link, [UpdateSupName, UpdateWorkerModule, Tag]},
        transient, 5000, supervisor, [ldclient_update_sup]},
    EventSup = ?CHILD(ldclient_event_sup, ldclient_event_sup, [EventSupName, Tag], supervisor),
    % Allow up to 10 restarts in 60 seconds before giving up.
    % This provides resilience for transient failures in child supervisors
    % (update processor, events, storage) while preventing infinite restart loops.
    {ok, {{rest_for_one, 10, 60}, FeatureStore:child_specs(Tag) ++ [UpdateSup, EventSup]}}.

%%===================================================================
%% Internal functions
%%===================================================================

%% @doc Find the process that holds a name that a child needs, if the parent
%% of that process is dead
%% @private
%%
%% @end
-spec orphan(Reason :: term()) -> {ok, pid()} | error.
orphan({already_started, Pid}) when is_pid(Pid) ->
    case process_info(Pid, parent) of
        {parent, Parent} when is_pid(Parent) ->
            case is_process_alive(Parent) of
                false -> {ok, Pid};
                true -> error
            end;
        undefined ->
            %% The process exited, so the start can try again.
            {ok, Pid};
        {parent, undefined} ->
            error
    end;
orphan({shutdown, {failed_to_start_child, _Id, Reason}}) ->
    orphan(Reason);
orphan(_Reason) ->
    error.

-spec wait_for_exit(Pid :: pid()) -> ok.
wait_for_exit(Pid) ->
    Ref = erlang:monitor(process, Pid),
    receive
        {'DOWN', Ref, process, Pid, _} -> ok
    after ?EXIT_WAIT_MS ->
        true = erlang:demonitor(Ref, [flush]),
        ok
    end.

%% @doc Get update processor module name depending on settings
%% @private
%%
%% @end
-spec get_update_processor(Tag :: atom()) -> atom().
get_update_processor(Tag) ->
    Keys = [offline, use_ldd, datasource, file_datasource, stream],
    get_update_processor_from(maps:from_list([{Key, ldclient_config:get_value(Tag, Key)} || Key <- Keys])).

-spec get_update_processor_from(
    Settings :: #{
        stream := boolean(),
        offline := boolean(),
        use_ldd := boolean(),
        file_datasource := boolean(),
        datasource := atom()
    }
) -> atom().
get_update_processor_from(#{offline := true}) ->
    ldclient_update_null_server;
get_update_processor_from(#{use_ldd := true}) ->
    ldclient_update_null_server;
get_update_processor_from(#{datasource := DataSource}) when DataSource /= undefined ->
    list_to_atom("ldclient_update_" ++ atom_to_list(DataSource) ++ "_server");
get_update_processor_from(#{file_datasource := true}) ->
    ldclient_update_file_server;
get_update_processor_from(#{stream := false}) ->
    ldclient_update_poll_server;
get_update_processor_from(#{stream := true}) ->
    ldclient_update_stream_server.
