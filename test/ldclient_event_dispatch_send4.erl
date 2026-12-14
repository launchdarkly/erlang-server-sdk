%%-------------------------------------------------------------------
%% @doc Test event dispatcher that has `init/2' and `send/4' and no
%% `send/5'. Like the SDK's own dispatcher, it keeps the SDK key in its state.
%% It tells the test case process about each call, so that tests can check
%% that the SDK never calls it.
%% @private
%% @end
%%-------------------------------------------------------------------

-module(ldclient_event_dispatch_send4).

-export([init/2, send/4]).

-spec init(Tag :: atom(), SdkKey :: string()) -> any().
init(Tag, SdkKey) ->
    _ = catch ldclient_test_events ! {send4_dispatcher_called, init, Tag},
    #{tag => Tag, sdk_key => SdkKey}.

-spec send(State :: any(), Body :: binary(), PayloadId :: uuid:uuid(), Uri :: string()) -> {ok, integer()}.
send(#{tag := Tag}, _Body, _PayloadId, _Uri) ->
    _ = catch ldclient_test_events ! {send4_dispatcher_called, send, Tag},
    {ok, 0}.
