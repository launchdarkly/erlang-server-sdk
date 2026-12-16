%%-------------------------------------------------------------------
%% @doc Test event dispatcher whose initialisation takes a while, so that the
%% event server's `init/1' (which starts the workers) is observably long.
%% Sending behaves like `ldclient_event_dispatch_test'.
%% @private
%% @end
%%-------------------------------------------------------------------

-module(ldclient_event_dispatch_slow_init).

-behaviour(ldclient_event_dispatch).

-export([init/2, send/5]).

-define(INIT_DELAY_MS, 300).

-spec init(Tag :: atom(), SdkKey :: string()) -> any().
init(Tag, SdkKey) ->
    timer:sleep(?INIT_DELAY_MS),
    ldclient_event_dispatch_test:init(Tag, SdkKey).

-spec send(State :: any(), Body :: binary(), Headers :: ldclient_event_dispatch:payload_headers(),
           PayloadId :: uuid:uuid(), Uri :: string()) ->
    ldclient_event_dispatch:send_result().
send(State, Body, Headers, PayloadId, Uri) ->
    ldclient_event_dispatch_test:send(State, Body, Headers, PayloadId, Uri).
