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
        concurrent_starts_for_different_tags_keep_both_settings,
        failed_start_keeps_the_settings_of_a_concurrent_start,
        stop_during_a_start_stops_the_started_instance,
        start_for_a_restarting_tag_keeps_its_settings,
        testdata_tag_can_have_the_name_of_the_instance_server,
        failed_request_raises_in_the_caller_and_the_server_continues,
        store_code_runs_in_the_caller,
        linked_process_of_a_store_does_not_stop_the_instance_server,
        other_tag_starts_and_stops_while_a_store_init_waits,
        start_during_a_start_returns_already_started,
        stop_during_a_store_init_stops_the_started_instance,
        start_during_a_stop_starts_after_the_stop,
        caller_killed_during_a_start_leaves_a_free_tag,
        caller_killed_during_a_stop_completes_the_stop,
        killed_waiting_start_does_not_take_the_claim,
        stop_all_skips_a_tag_whose_start_fails,
        failed_settings_write_of_a_start_removes_its_settings,
        linked_process_of_a_store_terminate_does_not_stop_the_cleanup,
        start_that_raises_before_its_supervisor_starts_leaves_a_free_tag,
        failed_stop_keeps_the_settings_and_a_second_stop_completes
    ].

init_per_suite(Config) ->
    {ok, _} = application:ensure_all_started(ldclient),
    Config.

end_per_suite(_) ->
    ok = application:stop(ldclient).

init_per_testcase(_, Config) ->
    ldclient:start_instance("", instance_options(#{})),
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

%% Options for an instance whose only event worker waits for the test in
%% the dispatcher init. The start of the instance waits too.
gated_options() ->
    instance_options(#{
        events_dispatcher => ldclient_event_dispatch_gated,
        events_flush_workers => 1
    }).

%% Options for an instance whose feature store can wait for the test.
store_options() ->
    instance_options(#{feature_store => ldclient_storage_gated}).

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

await_dispatcher_init(Tag) ->
    receive
        {dispatcher_init, Tag, Pid} -> Pid
    after 5000 ->
        ct:fail("The event dispatcher of ~p did not start", [Tag])
    end.

%% Wait until the process waits for the reply to a gen_server call.
wait_until_waiting_for_reply({Pid, _Ref}) ->
    wait_until_waiting_for_reply(Pid, 1000).

wait_until_waiting_for_reply(Pid, 0) ->
    ct:fail("~p did not wait for a reply: ~p", [Pid, process_info(Pid, current_stacktrace)]);
wait_until_waiting_for_reply(Pid, Retries) ->
    case process_info(Pid, [current_function, status]) of
        [{current_function, {gen, do_call, 4}}, {status, waiting}] ->
            ok;
        _ ->
            timer:sleep(5),
            wait_until_waiting_for_reply(Pid, Retries - 1)
    end.

%% Wait for a message from the gated feature store. Returns the pid in the
%% message.
await_store(Message, Tag) ->
    receive
        {Message, Tag, Pid} -> Pid
    after 5000 ->
        ct:fail("The feature store of ~p did not send ~p", [Tag, Message])
    end.

%% Wait until a process has sent a call to a registered server, and the call
%% waits in the message queue of that server.
wait_until_call_queued(Server, {Pid, _Ref}) ->
    wait_until_call_queued(Server, Pid, 1000).

wait_until_call_queued(Server, Pid, 0) ->
    ct:fail("~p has no call from ~p in its queue", [Server, Pid]);
wait_until_call_queued(Server, Pid, Retries) ->
    {messages, Messages} = process_info(whereis(Server), messages),
    case [From || {'$gen_call', {From, _}, _} <- Messages, From =:= Pid] of
        [_ | _] ->
            ok;
        [] ->
            timer:sleep(5),
            wait_until_call_queued(Server, Pid, Retries - 1)
    end.

%% Wait until N requests wait for the claim of a tag in the instance server.
wait_until_claim_waits(Tag, N) ->
    wait_until_claim_waits(Tag, N, 1000).

wait_until_claim_waits(Tag, N, 0) ->
    ct:fail("~p requests did not wait for the claim of ~p: ~p", [N, Tag, sys:get_state(ldclient_instance)]);
wait_until_claim_waits(Tag, N, Retries) ->
    #{tags := Tags} = sys:get_state(ldclient_instance),
    Waiting =
        case Tags of
            #{Tag := #{waiting := Queue}} -> queue:len(Queue);
            #{} -> 0
        end,
    case Waiting of
        N ->
            ok;
        _ ->
            timer:sleep(5),
            wait_until_claim_waits(Tag, N, Retries - 1)
    end.

%% The tags that have a claim in the instance server.
claimed_tags() ->
    #{tags := Tags} = sys:get_state(ldclient_instance),
    maps:keys(Tags).

%% The tag has no claim, no settings and no instance supervisor.
assert_free(Tag) ->
    SupName = list_to_atom("ldclient_instance_" ++ atom_to_list(Tag)),
    false = lists:member(Tag, claimed_tags()),
    false = lists:member(Tag, ldclient_config:get_registered_tags()),
    false = lists:keymember(SupName, 1, supervisor:which_children(ldclient_sup)),
    undefined = whereis(SupName),
    ok.

%% Wait until ldclient_sup has restarted a child. ldclient_sup answers
%% `which_children' only after it completes a restart attempt.
wait_until_restarted(Id, 0) ->
    ct:fail("ldclient_sup did not restart ~p", [Id]);
wait_until_restarted(Id, Retries) ->
    case lists:keyfind(Id, 1, supervisor:which_children(ldclient_sup)) of
        {Id, Pid, _, _} when is_pid(Pid) ->
            ok;
        _ ->
            timer:sleep(5),
            wait_until_restarted(Id, Retries - 1)
    end.

%% Wait until the message queue of the application controller holds N
%% writes of the instance settings from a process. A write whose call timed
%% out stays in the queue.
wait_until_writes_queued(Controller, Pid, N) ->
    wait_until_writes_queued(Controller, Pid, N, 2000).

wait_until_writes_queued(Controller, Pid, N, 0) ->
    ct:fail("~p did not send ~p writes to ~p: ~p",
        [Pid, N, Controller, process_info(Pid, current_stacktrace)]);
wait_until_writes_queued(Controller, Pid, N, Retries) ->
    {messages, Messages} = process_info(Controller, messages),
    Writes = [W || W = {'$gen_call', {From, _}, {set_env, ldclient, instances, _, _}} <- Messages, From =:= Pid],
    case length(Writes) of
        N ->
            ok;
        _ ->
            timer:sleep(5),
            wait_until_writes_queued(Controller, Pid, N, Retries - 1)
    end.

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

%% Two starts for different tags keep the settings of both instances. The
%% test suspends the application controller, which applies each write of
%% the settings. Thus the second start runs while the write of the first
%% start waits.
concurrent_starts_for_different_tags_keep_both_settings(_) ->
    Controller = whereis(application_controller),
    true = erlang:suspend_process(Controller),
    {First, Second} =
        try
            F = start_async(first_tag, "first-sdk-key", instance_options(#{})),
            ok = wait_until_waiting_for_reply(F),
            S = start_async(second_tag, "second-sdk-key", instance_options(#{})),
            ok = wait_until_waiting_for_reply(S),
            {F, S}
        after
            true = erlang:resume_process(Controller)
        end,
    ok = await(First),
    ok = await(Second),
    "first-sdk-key" = ldclient_config:get_value(first_tag, sdk_key),
    "second-sdk-key" = ldclient_config:get_value(second_tag, sdk_key).

%% A start fails while a second start for the same tag waits. The failure
%% does not remove the settings of the second start, which succeeds.
failed_start_keeps_the_settings_of_a_concurrent_start(_) ->
    Tag = raced_tag,
    ok = ldclient_event_dispatch_gated:set_gate(Tag, self()),
    try
        First = start_async(Tag, "first-sdk-key", gated_options()),
        Init = await_dispatcher_init(Tag),
        Second = start_async(Tag, "second-sdk-key", instance_options(#{})),
        ok = wait_until_claim_waits(Tag, 1),
        Init ! {release, fail},
        {error, start_failed, _} = await(First),
        ok = await(Second),
        true = lists:member(Tag, ldclient_config:get_registered_tags()),
        "second-sdk-key" = ldclient_config:get_value(Tag, sdk_key),
        false = ldclient:is_offline(Tag)
    after
        ldclient_event_dispatch_gated:clear_gate(Tag)
    end.

%% A stop for a tag that is starting waits until the start is complete.
%% Then it stops the instance, and the tag can start again.
stop_during_a_start_stops_the_started_instance(_) ->
    Tag = stopped_tag,
    ok = ldclient_event_dispatch_gated:set_gate(Tag, self()),
    try
        Starter = start_async(Tag, "sdk-key", gated_options()),
        Init = await_dispatcher_init(Tag),
        Stopper = async(fun() -> ldclient:stop_instance(Tag) end),
        ok = wait_until_claim_waits(Tag, 1),
        Init ! {release, ok},
        ok = await(Starter),
        ok = await(Stopper),
        false = lists:member(Tag, ldclient_config:get_registered_tags()),
        undefined = whereis(ldclient_instance_stopped_tag),
        ok = ldclient:start_instance("sdk-key", Tag, instance_options(#{})),
        ok = ldclient:stop_instance(Tag)
    after
        ldclient_event_dispatch_gated:clear_gate(Tag)
    end.

%% A start for a tag whose instance supervisor is between restart attempts
%% returns `restarting', and does not change the settings of that instance.
%% The test makes the restart of the supervisor wait in the dispatcher init.
%% The start asks ldclient_sup for its children while ldclient_sup waits.
%% Then the restart fails. ldclient_sup answers the start before it tries the
%% restart again, because the next attempt is a message after the request.
start_for_a_restarting_tag_keeps_its_settings(_) ->
    Tag = restarting_tag,
    ok = ldclient:start_instance("first-sdk-key", Tag, gated_options()),
    ok = ldclient_event_dispatch_gated:set_gate(Tag, self()),
    try
        ok = sys:terminate(ldclient_instance_restarting_tag, simulated_crash),
        Init = await_dispatcher_init(Tag),
        Starter = start_async(Tag, "second-sdk-key", instance_options(#{})),
        ok = wait_until_call_queued(ldclient_sup, Starter),
        Init ! {release, fail},
        {error, already_started, restarting} = await(Starter),
        "first-sdk-key" = ldclient_config:get_value(Tag, sdk_key),
        ok = wait_until_restarted(ldclient_instance_restarting_tag, 1000),
        ok = ldclient:stop_instance(Tag)
    after
        ldclient_event_dispatch_gated:clear_gate(Tag)
    end.

%% The testdata data source adds a child to ldclient_sup, and the child id is
%% the testdata tag. A testdata tag with the name of the instance server does
%% not collide with the child id of that server.
testdata_tag_can_have_the_name_of_the_instance_server(_) ->
    ok = ldclient:start_instance("sdk-key", collision_tag, instance_options(#{testdata_tag => ldclient_instance})),
    true = is_pid(whereis(ldclient_instance_collision_tag)),
    ok = ldclient:stop_instance(collision_tag).

%% This test checks how the instance server handles a request that raises an
%% error. A stop for a tag that never started is such a request. The error
%% occurs again in the caller, and its stack trace has the frames of the
%% caller. The instance server continues, so later starts and stops work.
failed_request_raises_in_the_caller_and_the_server_continues(_) ->
    Server = whereis(ldclient_instance),
    true = is_pid(Server),
    Stacktrace =
        try ldclient:stop_instance(never_started_tag) of
            Result -> ct:fail("The stop returned ~p", [Result])
        catch
            _:_:S -> S
        end,
    true = lists:member({?MODULE, failed_request_raises_in_the_caller_and_the_server_continues},
        [{M, F} || {M, F, _, _} <- Stacktrace]),
    Server = whereis(ldclient_instance),
    ok = ldclient:start_instance("sdk-key", later_tag, instance_options(#{})),
    ok = ldclient:stop_instance(later_tag).

%% The feature store of an instance starts and stops in the process that
%% calls start and stop, and not in the instance server.
store_code_runs_in_the_caller(_) ->
    Tag = caller_tag,
    ok = ldclient_storage_gated:set_gate(Tag, init, self()),
    try
        {StarterPid, _} = Starter = start_async(Tag, "sdk-key", store_options()),
        StarterPid = await_store(store_init, Tag),
        StarterPid ! {release, ok},
        ok = await(Starter),
        ok = ldclient_storage_gated:set_gate(Tag, terminate, self()),
        {StopperPid, _} = Stopper = async(fun() -> ldclient:stop_instance(Tag) end),
        StopperPid = await_store(store_terminate, Tag),
        StopperPid ! {release, ok},
        ok = await(Stopper)
    after
        ldclient_storage_gated:clear_gates(Tag)
    end.

%% The init of a feature store links the process that calls start to a new
%% process. That process exits after the start, so the exit stops the caller
%% of the start. The instance server keeps running. The test runs more
%% rounds than the restarts that ldclient_sup allows. Thus a server that
%% each exit stopped would stop the ldclient application.
linked_process_of_a_store_does_not_stop_the_instance_server(_) ->
    Tag = linked_tag,
    Server = whereis(ldclient_instance),
    lists:foreach(fun(_) -> ok = linked_store_round(Tag) end, lists:seq(1, 12)),
    Server = whereis(ldclient_instance),
    true = lists:keymember(ldclient, 1, application:which_applications()).

linked_store_round(Tag) ->
    Self = self(),
    ok = ldclient_storage_gated:set_gate(Tag, link, Self),
    {CallerPid, _} = Caller = async(fun() ->
        Self ! {started, self(), ldclient:start_instance("sdk-key", Tag, store_options())},
        receive never_sent -> ok end
    end),
    Linked = await_store(store_linked, Tag),
    receive
        {started, CallerPid, ok} -> ok
    after 5000 ->
        ct:fail("The start of ~p did not return", [Tag])
    end,
    Linked ! exit,
    {crashed, linked_process_exit} = await(Caller),
    ok = ldclient:stop_instance(Tag).

%% A start waits in the init of its feature store. During that time, a start
%% and a stop of another tag complete.
other_tag_starts_and_stops_while_a_store_init_waits(_) ->
    Tag = waiting_tag,
    ok = ldclient_storage_gated:set_gate(Tag, init, self()),
    try
        Starter = start_async(Tag, "waiting-sdk-key", store_options()),
        Init = await_store(store_init, Tag),
        ok = ldclient:start_instance("other-sdk-key", other_tag, instance_options(#{})),
        "other-sdk-key" = ldclient_config:get_value(other_tag, sdk_key),
        ok = ldclient:stop_instance(other_tag),
        ok = assert_free(other_tag),
        Init ! {release, ok},
        ok = await(Starter),
        "waiting-sdk-key" = ldclient_config:get_value(Tag, sdk_key)
    after
        ldclient_storage_gated:clear_gates(Tag)
    end.

%% A start for a tag that another start has claimed waits for that start.
%% That start succeeds, so the second start returns the instance and does
%% not change its settings.
start_during_a_start_returns_already_started(_) ->
    Tag = twice_started_tag,
    ok = ldclient_storage_gated:set_gate(Tag, init, self()),
    try
        First = start_async(Tag, "first-sdk-key", store_options()),
        Init = await_store(store_init, Tag),
        Second = start_async(Tag, "second-sdk-key", instance_options(#{offline => true})),
        ok = wait_until_claim_waits(Tag, 1),
        Init ! {release, ok},
        ok = await(First),
        {error, already_started, Pid} = await(Second),
        Pid = whereis(ldclient_instance_twice_started_tag),
        "first-sdk-key" = ldclient_config:get_value(Tag, sdk_key),
        false = ldclient:is_offline(Tag)
    after
        ldclient_storage_gated:clear_gates(Tag)
    end.

%% A stop for a tag that a start has claimed waits for the claim. The start
%% waits outside ldclient_sup, in the init of its feature store. The start
%% completes, and then the stop stops the instance.
stop_during_a_store_init_stops_the_started_instance(_) ->
    Tag = stopped_store_tag,
    ok = ldclient_storage_gated:set_gate(Tag, init, self()),
    try
        Starter = start_async(Tag, "sdk-key", store_options()),
        Init = await_store(store_init, Tag),
        Stopper = async(fun() -> ldclient:stop_instance(Tag) end),
        ok = wait_until_claim_waits(Tag, 1),
        Init ! {release, ok},
        ok = await(Starter),
        ok = await(Stopper),
        ok = assert_free(Tag)
    after
        ldclient_storage_gated:clear_gates(Tag)
    end.

%% A start for a tag that a stop has claimed waits until the stop completes.
%% Then it starts a new instance with its own settings.
start_during_a_stop_starts_after_the_stop(_) ->
    Tag = restarted_tag,
    ok = ldclient:start_instance("first-sdk-key", Tag, store_options()),
    OldPid = whereis(ldclient_instance_restarted_tag),
    ok = ldclient_storage_gated:set_gate(Tag, terminate, self()),
    try
        Stopper = async(fun() -> ldclient:stop_instance(Tag) end),
        Terminate = await_store(store_terminate, Tag),
        Starter = start_async(Tag, "second-sdk-key", instance_options(#{})),
        ok = wait_until_claim_waits(Tag, 1),
        Terminate ! {release, ok},
        ok = await(Stopper),
        ok = await(Starter),
        "second-sdk-key" = ldclient_config:get_value(Tag, sdk_key),
        NewPid = whereis(ldclient_instance_restarted_tag),
        true = is_pid(NewPid) andalso NewPid =/= OldPid
    after
        ldclient_storage_gated:clear_gates(Tag)
    end.

%% The process that calls start exits in the init of the feature store. The
%% instance server gives the claim to a cleanup process. The cleanup process
%% stops the parts of the instance that started, and the server removes the
%% settings. The stop of stop_all waits for the claim, so it returns after
%% the cleanup. The tag has no settings then, so stop_all does not stop it.
%% A new start of the tag succeeds, so the cleanup also removed the process
%% states of the instance.
caller_killed_during_a_start_leaves_a_free_tag(_) ->
    Tag = killed_start_tag,
    ok = ldclient_storage_gated:set_gate(Tag, init, self()),
    try
        {StarterPid, _} = Starter = start_async(Tag, "first-sdk-key", store_options()),
        StarterPid = await_store(store_init, Tag),
        true = is_pid(whereis(ldclient_instance_killed_start_tag)),
        "first-sdk-key" = ldclient_config:get_value(Tag, sdk_key),
        exit(StarterPid, kill),
        {crashed, killed} = await(Starter),
        ok = ldclient:stop_all_instances(),
        ok = assert_free(Tag),
        ok = ldclient:start_instance("second-sdk-key", Tag, store_options()),
        "second-sdk-key" = ldclient_config:get_value(Tag, sdk_key),
        ok = ldclient:stop_instance(Tag)
    after
        ldclient_storage_gated:clear_gates(Tag)
    end.

%% The process that calls stop exits in the terminate of the feature store.
%% A cleanup process completes the stop, and the server removes the
%% settings. Then the tag is free, and a new start succeeds.
caller_killed_during_a_stop_completes_the_stop(_) ->
    Tag = killed_stop_tag,
    ok = ldclient:start_instance("first-sdk-key", Tag, store_options()),
    ok = ldclient_storage_gated:set_gate(Tag, terminate, self()),
    try
        {StopperPid, _} = Stopper = async(fun() -> ldclient:stop_instance(Tag) end),
        StopperPid = await_store(store_terminate, Tag),
        exit(StopperPid, kill),
        {crashed, killed} = await(Stopper),
        ok = ldclient:stop_all_instances(),
        ok = assert_free(Tag),
        ok = ldclient:start_instance("second-sdk-key", Tag, store_options()),
        "second-sdk-key" = ldclient_config:get_value(Tag, sdk_key),
        ok = ldclient:stop_instance(Tag)
    after
        ldclient_storage_gated:clear_gates(Tag)
    end.

%% A start that waits for the claim exits before it gets the claim. The
%% start does nothing, and the instance of the first start keeps running
%% with its settings.
killed_waiting_start_does_not_take_the_claim(_) ->
    Tag = killed_waiting_tag,
    ok = ldclient_storage_gated:set_gate(Tag, init, self()),
    try
        First = start_async(Tag, "first-sdk-key", store_options()),
        Init = await_store(store_init, Tag),
        {SecondPid, _} = Second = start_async(Tag, "second-sdk-key", instance_options(#{})),
        ok = wait_until_claim_waits(Tag, 1),
        exit(SecondPid, kill),
        {crashed, killed} = await(Second),
        Init ! {release, ok},
        ok = await(First),
        "first-sdk-key" = ldclient_config:get_value(Tag, sdk_key),
        true = is_pid(whereis(ldclient_instance_killed_waiting_tag)),
        ok = ldclient:stop_instance(Tag),
        ok = assert_free(Tag)
    after
        ldclient_storage_gated:clear_gates(Tag)
    end.

%% stop_all reads the tags that have settings, and a start of one tag is in
%% progress. The stop of that tag waits for the claim, and then the start
%% fails and removes its settings. The tag has no settings when the stop
%% gets the claim, so stop_all does not stop it. The test stops the default
%% instance first. Its stop would wait for ldclient_sup, which runs the
%% dispatcher init of the start.
stop_all_skips_a_tag_whose_start_fails(_) ->
    Tag = failing_tag,
    ok = ldclient:stop_instance(default),
    ok = ldclient_event_dispatch_gated:set_gate(Tag, self()),
    try
        Starter = start_async(Tag, "sdk-key", gated_options()),
        Init = await_dispatcher_init(Tag),
        [Tag] = ldclient_config:get_registered_tags(),
        StopAll = async(fun() -> ldclient:stop_all_instances() end),
        ok = wait_until_claim_waits(Tag, 1),
        Init ! {release, fail},
        {error, start_failed, _} = await(Starter),
        ok = await(StopAll),
        ok = assert_free(Tag)
    after
        ldclient_event_dispatch_gated:clear_gate(Tag)
    end.

%% A start writes its settings with a call to the application controller.
%% The test suspends the application controller, so the write fails after
%% 5 seconds. The application controller can still apply that write later.
%% Thus the start removes its settings with a second write, and then it
%% raises an error. The test resumes the application controller after the
%% second write is in its queue. The application controller applies both
%% writes, so the tag has no settings. The instance server continues.
failed_settings_write_of_a_start_removes_its_settings(_) ->
    Tag = unwritten_tag,
    Server = whereis(ldclient_instance),
    Controller = whereis(application_controller),
    ok = sys:suspend(Controller),
    Starter =
        try
            S = start_async(Tag, "sdk-key", instance_options(#{})),
            ok = wait_until_writes_queued(Controller, Server, 2),
            S
        after
            ok = sys:resume(Controller)
        end,
    {crashed, {settings_not_written, {ldclient_instance, {start, Tag}}}} = await(Starter),
    Server = whereis(ldclient_instance),
    ok = assert_free(Tag),
    "" = ldclient_config:get_value(default, sdk_key),
    ok = ldclient:start_instance("sdk-key", Tag, instance_options(#{})),
    ok = ldclient:stop_instance(Tag).

%% The terminate of the feature store links the process that calls it to a
%% process that exits. Thus the process that calls stop exits in terminate.
%% A cleanup process runs terminate again. The cleanup process traps exits,
%% so the link does not stop it, and it completes the stop. No other cleanup
%% process runs terminate. The stop of stop_all waits for the claim, so it
%% returns after the cleanup.
linked_process_of_a_store_terminate_does_not_stop_the_cleanup(_) ->
    Tag = linked_stop_tag,
    ok = ldclient:start_instance("sdk-key", Tag, store_options()),
    ok = ldclient_storage_gated:set_gate(Tag, terminate_link, self()),
    try
        {StopperPid, _} = Stopper = async(fun() -> ldclient:stop_instance(Tag) end),
        StopperPid = await_store(store_terminate_linked, Tag),
        {crashed, linked_process_exit} = await(Stopper),
        CleanupPid = await_store(store_terminate_linked, Tag),
        true = CleanupPid =/= StopperPid,
        {StopAllPid, StopAllRef} = async(fun() -> ldclient:stop_all_instances() end),
        receive
            {store_terminate_linked, Tag, Pid} ->
                ct:fail("terminate of ~p ran again in ~p", [Tag, Pid]);
            {'DOWN', StopAllRef, process, StopAllPid, Result} ->
                {result, ok} = Result
        after 10000 ->
            ct:fail("stop_all did not return: ~p", [process_info(StopAllPid, current_stacktrace)])
        end,
        ok = assert_free(Tag)
    after
        ldclient_storage_gated:clear_gates(Tag)
    end.

%% A start that raises an error before the supervisor of its instance starts
%% leaves no part of the instance. A data source that is not an atom makes
%% the start raise at that step, after the start registered its settings.
%% The start removes those settings, and the tag is free.
start_that_raises_before_its_supervisor_starts_leaves_a_free_tag(_) ->
    Tag = raised_tag,
    {'EXIT', {badarg, _}} =
        (catch ldclient:start_instance("sdk-key", Tag, instance_options(#{datasource => "testdata"}))),
    ok = assert_free(Tag),
    ok = ldclient:start_instance("sdk-key", Tag, instance_options(#{})),
    ok = ldclient:stop_instance(Tag).

%% A stop raises an error in the terminate of the feature store. The stop
%% keeps the settings, because a part of the instance can still run. A
%% second stop completes, and then the tag is free.
failed_stop_keeps_the_settings_and_a_second_stop_completes(_) ->
    Tag = failed_stop_tag,
    ok = ldclient:start_instance("first-sdk-key", Tag, store_options()),
    ok = ldclient_storage_gated:set_gate(Tag, terminate, self()),
    try
        {StopperPid, _} = Stopper = async(fun() -> ldclient:stop_instance(Tag) end),
        StopperPid = await_store(store_terminate, Tag),
        StopperPid ! {release, fail},
        {crashed, {{store_call_failed, terminate}, _}} = await(Stopper),
        "first-sdk-key" = ldclient_config:get_value(Tag, sdk_key),
        ok = ldclient:stop_instance(Tag),
        ok = assert_free(Tag)
    after
        ldclient_storage_gated:clear_gates(Tag)
    end.
