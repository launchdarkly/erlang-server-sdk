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
        failed_request_raises_in_the_caller_and_the_server_continues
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
        ok = wait_until_waiting_for_reply(Second),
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
        ok = wait_until_waiting_for_reply(Stopper),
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
        ok = wait_until_waiting_for_reply(whereis(ldclient_instance), 1000),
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
