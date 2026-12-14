%%-------------------------------------------------------------------
%% @doc Test event dispatcher whose `init/2' can wait for the test.
%%
%% After `set_gate(Tag, Pid)', the next `init/2' for `Tag' sends
%% `{dispatcher_init, Tag, InitPid}' to `Pid'. It then waits for
%% `{release, ok}' or `{release, fail}'. If no release comes in 10 seconds,
%% `init/2' fails, so a test that fails before the release does not hold the
%% start of the instance. Each gate holds one `init/2' only. Other calls
%% behave like `ldclient_event_dispatch_test'.
%% @private
%% @end
%%-------------------------------------------------------------------

-module(ldclient_event_dispatch_gated).

-behaviour(ldclient_event_dispatch).

-export([init/2, send/4]).
-export([set_gate/2, clear_gate/1]).

-spec set_gate(Tag :: atom(), Pid :: pid()) -> ok.
set_gate(Tag, Pid) when is_atom(Tag), is_pid(Pid) ->
    persistent_term:put({?MODULE, Tag}, Pid).

-spec clear_gate(Tag :: atom()) -> ok.
clear_gate(Tag) when is_atom(Tag) ->
    _ = persistent_term:erase({?MODULE, Tag}),
    ok.

-spec init(Tag :: atom(), SdkKey :: string()) -> any().
init(Tag, SdkKey) ->
    case persistent_term:get({?MODULE, Tag}, undefined) of
        undefined ->
            ldclient_event_dispatch_test:init(Tag, SdkKey);
        Gate ->
            ok = clear_gate(Tag),
            Gate ! {dispatcher_init, Tag, self()},
            receive
                {release, ok} -> ldclient_event_dispatch_test:init(Tag, SdkKey);
                {release, fail} -> error(dispatcher_init_failed)
            after 10000 ->
                error(dispatcher_init_not_released)
            end
    end.

-spec send(State :: any(), OutputEvents :: list(), PayloadId :: uuid:uuid(), Uri :: string()) ->
    ldclient_event_dispatch:send_result().
send(State, OutputEvents, PayloadId, Uri) ->
    ldclient_event_dispatch_test:send(State, OutputEvents, PayloadId, Uri).
