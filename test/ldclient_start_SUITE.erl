-module(ldclient_start_SUITE).

-include_lib("common_test/include/ct.hrl").

-compile(export_all).

%%====================================================================
%% ct functions
%%====================================================================
all() ->
    [
        test_already_running_client,
        start_for_a_running_tag_keeps_its_settings,
        start_during_a_start_returns_already_started,
        start_during_a_failing_start_leaves_a_free_tag,
        concurrent_starts_for_different_tags_keep_both_settings,
        failed_start_keeps_the_settings_of_a_concurrent_start,
        stop_during_a_start_stops_the_started_instance,
        start_during_a_stop_returns_already_started,
        start_for_a_restarting_tag_keeps_its_settings,
        stop_for_a_tag_without_an_instance_returns_not_found,
        store_processes_run_in_the_instance_tree,
        linked_process_of_a_store_does_not_stop_shared_processes,
        caller_killed_during_a_start_completes_the_start,
        caller_killed_during_a_stop_completes_the_stop,
        stop_all_skips_a_tag_whose_start_fails,
        start_that_fails_in_the_instance_supervisor_leaves_a_free_tag,
        failed_store_terminate_completes_the_stop,
        killed_instance_supervisor_restarts_the_whole_instance,
        instance_at_its_restart_limit_stays_down_until_a_stop,
        stop_all_stops_an_instance_at_its_restart_limit,
        failing_update_processor_stops_without_a_restart_of_the_instance,
        store_name_of_another_instance_fails_the_start_at_once,
        application_stop_removes_the_settings_and_the_states
    ].

init_per_suite(Config) ->
    {ok, _} = application:ensure_all_started(ldclient),
    Config.

end_per_suite(_) ->
    ok = application:stop(ldclient).

init_per_testcase(_, Config) ->
    ok = ldclient:start_instance("", instance_options(#{})),
    Config.

end_per_testcase(_, _Config) ->
    ldclient:stop_all_instances().

%%====================================================================
%% Helpers
%%====================================================================

instance_options(Extra) ->
    maps:merge(#{
        send_events => false,
        feature_store => ldclient_storage_map,
        datasource => testdata
    }, Extra).

%% Options for an instance whose feature store can wait for the test.
store_options() ->
    instance_options(#{feature_store => ldclient_storage_gated}).

sup_name(Tag) ->
    list_to_atom("ldclient_instance_" ++ atom_to_list(Tag)).

start_async(Tag, SdkKey, Options) ->
    async(fun() -> ldclient:start_instance(SdkKey, Tag, Options) end).

%% Run Fun in a new process. Use await/1 to get its result.
async(Fun) ->
    spawn_monitor(fun() -> exit({result, Fun()}) end).

await({Pid, Ref}) ->
    receive
        {'DOWN', Ref, process, Pid, {result, Result}} -> Result;
        {'DOWN', Ref, process, Pid, Reason} -> {crashed, Reason}
    after 10000 ->
        ct:fail("~p did not return: ~p", [Pid, process_info(Pid, current_stacktrace)])
    end.

%% Wait for a message from the gated feature store. Returns the pid in the
%% message.
await_store(Message, Tag) ->
    receive
        {Message, Tag, Pid} -> Pid
    after 5000 ->
        ct:fail("The feature store of ~p did not send ~p", [Tag, Message])
    end.

%% Wait until the message queue of ldclient_sup holds a call whose request
%% matches Fun. ldclient_sup runs the start or stop that a gate holds, so the
%% call waits in the queue.
wait_until_queued(Fun) ->
    wait_until_queued(Fun, 1000).

wait_until_queued(_Fun, 0) ->
    ct:fail("ldclient_sup has no matching call in its queue");
wait_until_queued(Fun, Retries) ->
    {messages, Messages} = process_info(whereis(ldclient_sup), messages),
    case [Request || {'$gen_call', _From, Request} <- Messages, Fun(Request)] of
        [_ | _] ->
            ok;
        [] ->
            timer:sleep(5),
            wait_until_queued(Fun, Retries - 1)
    end.

%% A start with a testdata data source first adds the test data server, so
%% the first call of the start can have another child spec.
is_start() ->
    fun({start_child, _}) -> true; (_) -> false end.

is_stop_of(Tag) ->
    Id = sup_name(Tag),
    fun({terminate_child, ChildId}) -> ChildId =:= Id; (_) -> false end.

%% The tag has no settings, no states and no instance supervisor.
assert_free(Tag) ->
    SupName = sup_name(Tag),
    false = lists:member(Tag, ldclient_config:get_registered_tags()),
    false = lists:keymember(SupName, 1, supervisor:which_children(ldclient_sup)),
    undefined = whereis(SupName),
    [] = ets:lookup(ldclient_update_processor_initialization, Tag),
    [] = ets:match_object(ldclient_update_processor_initialization, {{Tag, '_'}, '_'}),
    ok.

%% Wait until the instance supervisor of a tag runs with a pid other than
%% OldPid. ldclient_sup answers `which_children' only after it completes a
%% restart attempt.
wait_until_restarted(Tag, OldPid) ->
    wait_until_restarted(Tag, OldPid, 1000).

wait_until_restarted(Tag, _OldPid, 0) ->
    ct:fail("ldclient_sup did not restart the instance of ~p", [Tag]);
wait_until_restarted(Tag, OldPid, Retries) ->
    Id = sup_name(Tag),
    case lists:keyfind(Id, 1, supervisor:which_children(ldclient_sup)) of
        {Id, Pid, _, _} when is_pid(Pid), Pid =/= OldPid ->
            Pid;
        _ ->
            timer:sleep(5),
            wait_until_restarted(Tag, OldPid, Retries - 1)
    end.

wait_until(Fun, Retries) ->
    case Fun() of
        true ->
            ok;
        false when Retries > 0 ->
            timer:sleep(10),
            wait_until(Fun, Retries - 1);
        false ->
            ct:fail("The condition did not become true")
    end.

%% The ids of the children of the instance supervisor that run.
running_children(Tag) ->
    [Id || {Id, Pid, _, _} <- supervisor:which_children(sup_name(Tag)), is_pid(Pid)].

set_flag(TestData, Value) ->
    {ok, Flag} = ldclient_testdata:flag(TestData, <<"flag">>),
    ok = ldclient_testdata:update(TestData, ldclient_flagbuilder:variation_for_all(Value, Flag)).

variation(Tag) ->
    ldclient:variation(<<"flag">>, ldclient_context:new(<<"user">>), default_value, Tag).

%% Evaluate until the flag has the value. A testdata update reaches the
%% store of the instance with a message.
wait_for_variation(Tag, Value) ->
    wait_until(fun() -> variation(Tag) =:= Value end, 300).

%%====================================================================
%% Tests
%%====================================================================

test_already_running_client(_) ->
    {error, already_started, _} = ldclient:start_instance("", instance_options(#{})).

%% A start for a running tag returns the running instance and does not
%% change the settings of that instance.
start_for_a_running_tag_keeps_its_settings(_) ->
    InstanceId = ldclient_config:get_value(default, instance_id),
    {error, already_started, Pid} =
        ldclient:start_instance("other-sdk-key", instance_options(#{offline => true})),
    Pid = whereis(ldclient_instance_default),
    "" = ldclient_config:get_value(default, sdk_key),
    InstanceId = ldclient_config:get_value(default, instance_id),
    false = ldclient:is_offline(default).

%% A start waits in the init of its feature store. A second start for the
%% same tag returns at once with the instance supervisor that starts. The
%% second start does not change the settings, and the first start succeeds.
start_during_a_start_returns_already_started(_) ->
    Tag = twice_started_tag,
    ok = ldclient_storage_gated:set_gate(Tag, init, self()),
    try
        First = start_async(Tag, "first-sdk-key", store_options()),
        Init = await_store(store_init, Tag),
        {error, already_started, Pid} =
            ldclient:start_instance("second-sdk-key", Tag, instance_options(#{offline => true})),
        Pid = whereis(sup_name(Tag)),
        Init ! {release, ok},
        ok = await(First),
        Pid = whereis(sup_name(Tag)),
        "first-sdk-key" = ldclient_config:get_value(Tag, sdk_key),
        false = ldclient:is_offline(Tag)
    after
        ldclient_storage_gated:clear_gates(Tag)
    end.

%% A second start for a tag returns at once while the first start of the
%% tag waits. Then the first start fails. It removes its own settings and
%% states, so the tag is free and can start again.
start_during_a_failing_start_leaves_a_free_tag(_) ->
    Tag = failing_twice_tag,
    ok = ldclient_storage_gated:set_gate(Tag, init, self()),
    try
        First = start_async(Tag, "first-sdk-key", store_options()),
        Init = await_store(store_init, Tag),
        {error, already_started, _} = ldclient:start_instance("second-sdk-key", Tag, instance_options(#{})),
        Init ! {release, fail},
        {error, start_failed, _} = await(First),
        ok = assert_free(Tag),
        ok = ldclient:start_instance("third-sdk-key", Tag, instance_options(#{})),
        "third-sdk-key" = ldclient_config:get_value(Tag, sdk_key)
    after
        ldclient_storage_gated:clear_gates(Tag)
    end.

%% Two starts for different tags keep the settings of both instances. The
%% first start waits in ldclient_sup, in the init of its feature store. The
%% second start writes its settings and waits for ldclient_sup.
concurrent_starts_for_different_tags_keep_both_settings(_) ->
    ok = ldclient_storage_gated:set_gate(first_tag, init, self()),
    try
        First = start_async(first_tag, "first-sdk-key", store_options()),
        Init = await_store(store_init, first_tag),
        Second = start_async(second_tag, "second-sdk-key", instance_options(#{})),
        ok = wait_until_queued(is_start()),
        "second-sdk-key" = ldclient_config:get_value(second_tag, sdk_key),
        Init ! {release, ok},
        ok = await(First),
        ok = await(Second),
        "first-sdk-key" = ldclient_config:get_value(first_tag, sdk_key),
        "second-sdk-key" = ldclient_config:get_value(second_tag, sdk_key)
    after
        ldclient_storage_gated:clear_gates(first_tag)
    end.

%% A start fails while a start for another tag waits for ldclient_sup. The
%% failure does not remove the settings of the other start, which succeeds.
failed_start_keeps_the_settings_of_a_concurrent_start(_) ->
    ok = ldclient_storage_gated:set_gate(failed_tag, init, self()),
    try
        Failed = start_async(failed_tag, "failed-sdk-key", store_options()),
        Init = await_store(store_init, failed_tag),
        Other = start_async(other_tag, "other-sdk-key", instance_options(#{})),
        ok = wait_until_queued(is_start()),
        Init ! {release, fail},
        {error, start_failed, _} = await(Failed),
        ok = await(Other),
        ok = assert_free(failed_tag),
        "other-sdk-key" = ldclient_config:get_value(other_tag, sdk_key),
        "" = ldclient_config:get_value(default, sdk_key)
    after
        ldclient_storage_gated:clear_gates(failed_tag)
    end.

%% A stop for a tag whose start waits in ldclient_sup waits for ldclient_sup
%% too. Then it stops the started instance, and the tag can start again.
stop_during_a_start_stops_the_started_instance(_) ->
    Tag = stopped_tag,
    ok = ldclient_storage_gated:set_gate(Tag, init, self()),
    try
        Starter = start_async(Tag, "sdk-key", store_options()),
        Init = await_store(store_init, Tag),
        Stopper = async(fun() -> ldclient:stop_instance(Tag) end),
        ok = wait_until_queued(is_stop_of(Tag)),
        Init ! {release, ok},
        ok = await(Starter),
        ok = await(Stopper),
        ok = assert_free(Tag),
        ok = ldclient:start_instance("sdk-key", Tag, instance_options(#{})),
        ok = ldclient:stop_instance(Tag)
    after
        ldclient_storage_gated:clear_gates(Tag)
    end.

%% A start for a tag whose stop waits in the terminate of its feature store
%% returns at once and does not change the settings. After the stop, the tag
%% is free and a new start succeeds.
start_during_a_stop_returns_already_started(_) ->
    Tag = restarted_tag,
    ok = ldclient:start_instance("first-sdk-key", Tag, store_options()),
    OldPid = whereis(sup_name(Tag)),
    ok = ldclient_storage_gated:set_gate(Tag, terminate, self()),
    try
        Stopper = async(fun() -> ldclient:stop_instance(Tag) end),
        Terminate = await_store(store_terminate, Tag),
        {error, already_started, OldPid} = ldclient:start_instance("second-sdk-key", Tag, instance_options(#{})),
        "first-sdk-key" = ldclient_config:get_value(Tag, sdk_key),
        Terminate ! {release, ok},
        ok = await(Stopper),
        ok = assert_free(Tag),
        ok = ldclient:start_instance("second-sdk-key", Tag, instance_options(#{})),
        "second-sdk-key" = ldclient_config:get_value(Tag, sdk_key)
    after
        ldclient_storage_gated:clear_gates(Tag)
    end.

%% A start for a tag whose instance supervisor waits for a restart returns
%% `restarting', and does not change the settings of that instance. The test
%% suspends ldclient_sup, so the restart waits until the test resumes it.
start_for_a_restarting_tag_keeps_its_settings(_) ->
    Tag = restarting_tag,
    ok = ldclient:start_instance("first-sdk-key", Tag, instance_options(#{})),
    OldPid = whereis(sup_name(Tag)),
    ok = sys:suspend(ldclient_sup),
    Result =
        try
            Ref = erlang:monitor(process, OldPid),
            exit(OldPid, kill),
            receive {'DOWN', Ref, process, OldPid, killed} -> ok end,
            ldclient:start_instance("second-sdk-key", Tag, instance_options(#{offline => true}))
        after
            ok = sys:resume(ldclient_sup)
        end,
    {error, already_started, restarting} = Result,
    "first-sdk-key" = ldclient_config:get_value(Tag, sdk_key),
    false = ldclient:is_offline(Tag),
    _ = wait_until_restarted(Tag, OldPid),
    ok = ldclient:stop_instance(Tag),
    ok = assert_free(Tag).

%% A stop for a tag without an instance returns an error and changes
%% nothing.
stop_for_a_tag_without_an_instance_returns_not_found(_) ->
    {error, not_found, never_started_tag} = ldclient:stop_instance(never_started_tag),
    "" = ldclient_config:get_value(default, sdk_key).

%% The processes of a feature store are children of the instance supervisor.
%% They do not run in the process that calls start or stop.
store_processes_run_in_the_instance_tree(_) ->
    Tag = tree_tag,
    ok = ldclient_storage_gated:set_gate(Tag, init, self()),
    try
        {StarterPid, _} = Starter = start_async(Tag, "sdk-key", store_options()),
        Gate = await_store(store_init, Tag),
        true = Gate =/= StarterPid,
        Gate ! {release, ok},
        ok = await(Starter),
        {ldclient_storage_gated, Gate, worker, _} =
            lists:keyfind(ldclient_storage_gated, 1, supervisor:which_children(sup_name(Tag))),
        [ldclient_storage_map_sup, ldclient_storage_gated, ldclient_update_sup, ldclient_event_sup] =
            [Id || {Id, _, _, _} <- lists:reverse(supervisor:which_children(sup_name(Tag)))],
        ok = ldclient_storage_gated:set_gate(Tag, terminate, self()),
        {StopperPid, _} = Stopper = async(fun() -> ldclient:stop_instance(Tag) end),
        Gate = await_store(store_terminate, Tag),
        true = Gate =/= StopperPid,
        Gate ! {release, ok},
        ok = await(Stopper)
    after
        ldclient_storage_gated:clear_gates(Tag)
    end.

%% The store links the process that reads its child specs to a process that
%% exits later. That process is the instance supervisor, which ignores the
%% exit of a process that is not its child. The test runs more rounds than
%% the restarts that ldclient_sup allows. Thus an exit that stopped a shared
%% process would stop the ldclient application.
linked_process_of_a_store_does_not_stop_shared_processes(_) ->
    Tag = linked_tag,
    Sup = whereis(ldclient_sup),
    lists:foreach(fun(_) -> ok = linked_store_round(Tag) end, lists:seq(1, 12)),
    Sup = whereis(ldclient_sup),
    true = lists:keymember(ldclient, 1, application:which_applications()).

linked_store_round(Tag) ->
    ok = ldclient_storage_gated:set_gate(Tag, link, self()),
    ok = ldclient:start_instance("sdk-key", Tag, store_options()),
    InstanceSup = whereis(sup_name(Tag)),
    {Caller, Linked} =
        receive
            {store_linked, Tag, C, L} -> {C, L}
        after 5000 ->
            ct:fail("The feature store of ~p did not link a process", [Tag])
        end,
    InstanceSup = Caller,
    Ref = erlang:monitor(process, Linked),
    Linked ! exit,
    receive {'DOWN', Ref, process, Linked, linked_process_exit} -> ok end,
    %% The instance supervisor got the exit and kept its children.
    _ = supervisor:which_children(InstanceSup),
    InstanceSup = whereis(sup_name(Tag)),
    ok = ldclient:stop_instance(Tag).

%% The process that calls start exits while the start waits in the init of
%% the feature store. The start runs in another process, so it completes.
%% The instance runs with the settings of that start, and a stop frees the
%% tag.
caller_killed_during_a_start_completes_the_start(_) ->
    Tag = killed_start_tag,
    ok = ldclient_storage_gated:set_gate(Tag, init, self()),
    try
        {StarterPid, _} = Starter = start_async(Tag, "first-sdk-key", store_options()),
        Init = await_store(store_init, Tag),
        exit(StarterPid, kill),
        {crashed, killed} = await(Starter),
        Init ! {release, ok},
        wait_until(fun() -> lists:member(ldclient_event_sup, running_children(Tag)) end, 300),
        "first-sdk-key" = ldclient_config:get_value(Tag, sdk_key),
        ok = ldclient:stop_instance(Tag),
        ok = assert_free(Tag),
        ok = ldclient:start_instance("second-sdk-key", Tag, instance_options(#{})),
        "second-sdk-key" = ldclient_config:get_value(Tag, sdk_key)
    after
        ldclient_storage_gated:clear_gates(Tag)
    end.

%% The process that calls stop exits while the stop waits in the terminate
%% of the feature store. The stop runs in another process, so it completes,
%% and the tag is free.
caller_killed_during_a_stop_completes_the_stop(_) ->
    Tag = killed_stop_tag,
    ok = ldclient:start_instance("first-sdk-key", Tag, store_options()),
    ok = ldclient_storage_gated:set_gate(Tag, terminate, self()),
    try
        {StopperPid, _} = Stopper = async(fun() -> ldclient:stop_instance(Tag) end),
        Terminate = await_store(store_terminate, Tag),
        exit(StopperPid, kill),
        {crashed, killed} = await(Stopper),
        Terminate ! {release, ok},
        wait_until(fun() -> not lists:member(Tag, ldclient_config:get_registered_tags()) end, 300),
        ok = assert_free(Tag),
        ok = ldclient:start_instance("second-sdk-key", Tag, store_options()),
        "second-sdk-key" = ldclient_config:get_value(Tag, sdk_key)
    after
        ldclient_storage_gated:clear_gates(Tag)
    end.

%% stop_all reads the tags that have settings, and a start of one tag is in
%% progress. The stop of that tag waits for ldclient_sup, which runs the
%% start. The start fails and removes its settings, so the stop finds no
%% instance and stop_all continues.
stop_all_skips_a_tag_whose_start_fails(_) ->
    Tag = failing_tag,
    ok = ldclient:stop_instance(default),
    ok = ldclient_storage_gated:set_gate(Tag, init, self()),
    try
        Starter = start_async(Tag, "sdk-key", store_options()),
        Init = await_store(store_init, Tag),
        [Tag] = ldclient_config:get_registered_tags(),
        StopAll = async(fun() -> ldclient:stop_all_instances() end),
        ok = wait_until_queued(is_stop_of(Tag)),
        Init ! {release, fail},
        {error, start_failed, _} = await(Starter),
        ok = await(StopAll),
        ok = assert_free(Tag)
    after
        ldclient_storage_gated:clear_gates(Tag)
    end.

%% A start that fails in the init of the instance supervisor leaves no part
%% of the instance. A data source that is not an atom makes the init fail,
%% after the start wrote its settings. The start removes those settings and
%% the states, and the tag is free.
start_that_fails_in_the_instance_supervisor_leaves_a_free_tag(_) ->
    Tag = raised_tag,
    {error, start_failed, _} =
        ldclient:start_instance("sdk-key", Tag, instance_options(#{datasource => "testdata"})),
    ok = assert_free(Tag),
    ok = ldclient:start_instance("sdk-key", Tag, instance_options(#{})),
    ok = ldclient:stop_instance(Tag).

%% The terminate of a store process raises an error during a stop. The
%% process exits, so the stop completes and frees the tag.
failed_store_terminate_completes_the_stop(_) ->
    Tag = failed_stop_tag,
    ok = ldclient:start_instance("first-sdk-key", Tag, store_options()),
    ok = ldclient_storage_gated:set_gate(Tag, terminate, self()),
    try
        Stopper = async(fun() -> ldclient:stop_instance(Tag) end),
        Terminate = await_store(store_terminate, Tag),
        Terminate ! {release, fail},
        ok = await(Stopper),
        ok = assert_free(Tag)
    after
        ldclient_storage_gated:clear_gates(Tag)
    end.

%% ldclient_sup restarts a killed instance supervisor. The restart starts
%% the store, the update processor and the event processes again. The
%% instance loads the flags of its file data source again, evaluates them
%% and gets updates.
killed_instance_supervisor_restarts_the_whole_instance(Config) ->
    Tag = killed_sup_tag,
    Path = filename:join(?config(priv_dir, Config), "killed_sup_flags.json"),
    ok = write_flag_file(Path, true),
    ok = ldclient:start_instance("sdk-key", Tag, #{
        send_events => false,
        feature_store => ldclient_storage_map,
        file_datasource => true,
        file_paths => [Path],
        file_auto_update => true,
        file_poll_interval => 100
    }),
    ok = wait_for_variation(Tag, true),
    Children = running_children(Tag),
    [ldclient_storage_map_sup, ldclient_update_sup, ldclient_event_sup] = lists:reverse(Children),
    OldPid = whereis(sup_name(Tag)),
    exit(OldPid, kill),
    _ = wait_until_restarted(Tag, OldPid),
    Children = running_children(Tag),
    [{ldclient_update_file_server, _, _, _}] = supervisor:which_children(ldclient_instance_stream_killed_sup_tag),
    ok = wait_for_variation(Tag, true),
    true = ldclient:initialized(Tag),
    false = ldclient:is_offline(Tag),
    ok = write_flag_file(Path, false),
    ok = wait_for_variation(Tag, false),
    ok = ldclient:stop_instance(Tag),
    ok = assert_free(Tag).

%% The file data source compares modification times in seconds, so a new
%% file needs a new second.
write_flag_file(Path, Value) ->
    timer:sleep(1100),
    file:write_file(Path, io_lib:format("{\"flagValues\": {\"flag\": ~p}}", [Value])).

%% The event supervisor of an instance exits more often than the instance
%% supervisor allows. The instance supervisor stops, and ldclient_sup does
%% not start it again. The application and the other instances continue. The
%% tag keeps its settings until a stop: initialized/1 returns false, an
%% evaluation returns the default value, and a start returns `restarting'.
%% A stop frees the tag, and a new start works.
instance_at_its_restart_limit_stays_down_until_a_stop(_) ->
    Tag = intensity_tag,
    TestData = intensity_testdata,
    Options = #{datasource => testdata, testdata_tag => TestData},
    ok = ldclient:start_instance("sdk-key", Tag, Options),
    ok = set_flag(TestData, true),
    ok = wait_for_variation(Tag, true),
    true = ldclient:initialized(Tag),
    Sup = whereis(ldclient_sup),
    DefaultSup = whereis(sup_name(default)),
    ok = stop_at_restart_limit(Tag),
    Sup = whereis(ldclient_sup),
    DefaultSup = whereis(sup_name(default)),
    true = lists:keymember(ldclient, 1, application:which_applications()),
    [default, Tag] = lists:sort(ldclient_config:get_registered_tags()),
    false = ldclient:initialized(Tag),
    false = ldclient:is_offline(Tag),
    default_value = variation(Tag),
    {null, default_value, {error, client_not_ready}} =
        ldclient:variation_detail(<<"flag">>, ldclient_context:new(<<"user">>), default_value, Tag),
    {error, already_started, restarting} = ldclient:start_instance("other-sdk-key", Tag, Options),
    "sdk-key" = ldclient_config:get_value(Tag, sdk_key),
    ok = ldclient:stop_instance(Tag),
    ok = assert_free(Tag),
    ok = ldclient:start_instance("sdk-key", Tag, Options),
    ok = set_flag(TestData, true),
    ok = wait_for_variation(Tag, true),
    true = ldclient:initialized(Tag),
    ok = ldclient:stop_instance(Tag),
    ok = assert_free(Tag).

%% stop_all_instances stops an instance that stopped at its restart limit,
%% and the instances that run.
stop_all_stops_an_instance_at_its_restart_limit(_) ->
    Tag = stop_all_intensity_tag,
    ok = ldclient:start_instance("sdk-key", Tag, #{datasource => testdata, testdata_tag => stop_all_testdata}),
    ok = stop_at_restart_limit(Tag),
    ok = ldclient:stop_all_instances(),
    ok = assert_free(Tag),
    ok = assert_free(default),
    true = lists:keymember(ldclient, 1, application:which_applications()).

%% Make the instance supervisor of a tag exceed its restart intensity, and
%% wait until it stops. ldclient_sup keeps the child without a process.
stop_at_restart_limit(Tag) ->
    OldPid = whereis(sup_name(Tag)),
    Ref = erlang:monitor(process, OldPid),
    ok = exceed_intensity(Tag, Ref, 20),
    receive {'DOWN', Ref, process, OldPid, shutdown} -> ok after 5000 -> ct:fail("No exit") end,
    Id = sup_name(Tag),
    [{Id, undefined, supervisor, _}] =
        [Child || {ChildId, _, _, _} = Child <- supervisor:which_children(ldclient_sup), ChildId =:= Id],
    undefined = whereis(Id),
    ok.

%% Each round kills the event server twice. The event supervisor allows one
%% restart, so it exits, and the instance supervisor starts it again.
exceed_intensity(_Tag, _Ref, 0) ->
    ct:fail("The instance supervisor did not exit");
exceed_intensity(Tag, Ref, Rounds) ->
    receive
        {'DOWN', Ref, process, _, _} = Down -> self() ! Down, ok
    after 0 ->
        EventSup = list_to_atom("ldclient_instance_events_" ++ atom_to_list(Tag)),
        Server = list_to_atom("ldclient_event_server_" ++ atom_to_list(Tag)),
        ok = wait_until(fun() -> is_pid(whereis(Server)) orelse whereis(sup_name(Tag)) =:= undefined end, 300),
        SupPid = whereis(EventSup),
        kill_twice(Server),
        case SupPid of
            undefined -> ok;
            _ -> wait_until(fun() -> not is_process_alive(SupPid) end, 300)
        end,
        exceed_intensity(Tag, Ref, Rounds - 1)
    end.

%% Kill the event server, wait for its restart, and kill it again.
kill_twice(Server) ->
    case whereis(Server) of
        undefined ->
            ok;
        Pid ->
            ok = kill(Pid),
            ok = wait_until(fun() ->
                case whereis(Server) of
                    undefined -> false;
                    NewPid -> NewPid =/= Pid
                end
            end, 300),
            kill(whereis(Server))
    end.

kill(Pid) ->
    Ref = erlang:monitor(process, Pid),
    exit(Pid, kill),
    receive {'DOWN', Ref, process, Pid, _} -> ok end.

%% An update processor that always fails stops after the restarts that the
%% update supervisor allows. The update supervisor does not start again. The
%% instance keeps its store and event processes, and ldclient_sup does not
%% restart the instance.
failing_update_processor_stops_without_a_restart_of_the_instance(_) ->
    Tag = failing_updates_tag,
    Sup = whereis(ldclient_sup),
    %% The test requestor fails for an SDK key that it does not know.
    ok = ldclient:start_instance("unknown-sdk-key", Tag, #{
        stream => false,
        send_events => false,
        polling_update_requestor => ldclient_update_requestor_test
    }),
    InstanceSup = whereis(sup_name(Tag)),
    ok = wait_until(fun() -> not lists:member(ldclient_update_sup, running_children(Tag)) end, 300),
    [ldclient_storage_ets_sup, ldclient_event_sup] = lists:reverse(running_children(Tag)),
    InstanceSup = whereis(sup_name(Tag)),
    Sup = whereis(ldclient_sup),
    default_value = variation(Tag),
    ok = ldclient:stop_instance(Tag),
    ok = assert_free(Tag),
    true = lists:keymember(ldclient, 1, application:which_applications()).

%% A store process of another instance holds a name that the store of this
%% instance needs. That process is not left from a killed supervisor, so the
%% start fails at once, and does not wait in ldclient_sup.
store_name_of_another_instance_fails_the_start_at_once(_) ->
    Options = instance_options(#{feature_store => ldclient_storage_fixed_name}),
    ok = ldclient:start_instance("sdk-key", first_named_tag, Options),
    T0 = erlang:monotonic_time(millisecond),
    {error, start_failed, _} = ldclient:start_instance("sdk-key", second_named_tag, Options),
    Elapsed = erlang:monotonic_time(millisecond) - T0,
    true = Elapsed < 1000,
    ok = assert_free(second_named_tag),
    true = is_pid(whereis(sup_name(first_named_tag))),
    ok = ldclient:stop_instance(first_named_tag).

%% An application stop stops the supervision tree first, and then calls
%% ldclient_app:stop/1. At that time the settings of the tags still exist.
%% Then the process that owns the settings and state tables exits, and the
%% tables go with it. A new start of the application has no tags.
application_stop_removes_the_settings_and_the_states(_) ->
    Self = self(),
    ok = ldclient:start_instance("sdk-key", app_stop_tag, instance_options(#{})),
    Owner = ets:info(ldclient_instance_settings, owner),
    Owner = ets:info(ldclient_update_processor_initialization, owner),
    Ref = erlang:monitor(process, Owner),
    ok = meck:new(ldclient_app, [passthrough]),
    try
        ok = meck:expect(ldclient_app, stop, fun(State) ->
            Self ! {app_stop, whereis(ldclient_sup), ets:lookup(ldclient_instance_settings, app_stop_tag)},
            meck:passthrough([State])
        end),
        ok = application:stop(ldclient)
    after
        meck:unload(ldclient_app)
    end,
    receive
        {app_stop, undefined, [{app_stop_tag, _}]} -> ok
    after 5000 ->
        ct:fail("ldclient_app:stop/1 did not run after the supervision tree stopped")
    end,
    receive {'DOWN', Ref, process, Owner, _} -> ok after 5000 -> ct:fail("The owner did not exit") end,
    undefined = ets:info(ldclient_instance_settings),
    undefined = ets:info(ldclient_update_processor_initialization),
    {ok, _} = application:ensure_all_started(ldclient),
    [] = ldclient_config:get_registered_tags().
