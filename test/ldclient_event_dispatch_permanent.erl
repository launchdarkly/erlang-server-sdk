%%-------------------------------------------------------------------
%% @doc Event dispatcher that always fails permanently, for tests.
%% @end
%%-------------------------------------------------------------------

-module(ldclient_event_dispatch_permanent).

-behaviour(ldclient_event_dispatch).

%% Behavior callbacks
-export([init/2, send/5]).

%%===================================================================
%% Behavior callbacks
%%===================================================================

-spec init(Tag :: atom(), SdkKey :: string()) -> any().
init(_Tag, SdkKey) ->
    #{sdk_key => SdkKey}.

-spec send(State :: any(), Body :: binary(), Headers :: ldclient_event_dispatch:payload_headers(),
           PayloadId :: uuid:uuid(), Uri :: string())
    -> {error, permanent, string()}.
send(_State, Body, Headers, PayloadId, _Uri) ->
    OutputEvents = ldclient_event_dispatch_test:decode_body(Body, Headers),
    ldclient_test_events ! {OutputEvents, PayloadId},
    {error, permanent, "Testing permanent event send failure."}.
