%%-------------------------------------------------------------------
%% @doc `ldclient_event_dispatch' module
%% @private
%% This is a behavior that event dispatchers must implement. It is used to send
%% event batches to LaunchDarkly. The event pipeline encodes each batch. The
%% dispatcher only delivers it. The SDK always uses
%% `ldclient_event_dispatch_httpc'. The dispatcher is not an option of the
%% SDK. Only the tests of the SDK use other dispatchers.
%% @end
%%-------------------------------------------------------------------

-module(ldclient_event_dispatch).

%% The result of one delivery attempt: the server time from the response on
%% success, or the failure class and a description. An HTTP error response is
%% reported with its status code, which the pipeline carries in its telemetry
%% (`[ldclient, events, flush]' and `[ldclient, events, send_error]').
-type send_result() ::
    {ok, ServerTime :: integer()}
    | {error, temporary | permanent, Reason :: string()}
    | {error, temporary | permanent, Reason :: string(), StatusCode :: pos_integer()}.

%% Headers that describe the body of a payload, for example
%% `{"Content-Encoding", "gzip"}' when the body is compressed. The list is
%% empty when the body is plain JSON.
-type payload_headers() :: [{Name :: string(), Value :: string()}].

-export_type([send_result/0, payload_headers/0]).

%% `send' must deliver one batch of events to `Uri' and return success or a
%% temporary or permanent failure. `Body' is the batch as a JSON array, in the
%% encoding that `Headers' give. The event pipeline chooses the encoding from
%% the `compress_events' option. The dispatcher must send `Body' and `Headers'
%% without changes. `PayloadId' identifies the batch. A retry of the batch has
%% the same `Body', `Headers' and `PayloadId'.
-callback send(State :: any(), Body :: binary(), Headers :: payload_headers(), PayloadId :: uuid:uuid(),
               Uri :: string()) ->
    send_result().

%% `init' should return an initial value for the `State' argument to `send'
-callback init(Tag :: atom(), SdkKey :: string()) -> any().

%% `stop' releases anything `init' set up per instance (for example an httpc
%% profile). It is called when the instance's event pipeline stops, including
%% after a failed start, and must tolerate being called more than once.
-callback stop(Tag :: atom()) -> ok.

-optional_callbacks([stop/1]).
