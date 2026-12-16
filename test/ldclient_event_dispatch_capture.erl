%%-------------------------------------------------------------------
%% @doc Test event dispatcher that forwards each body and its headers as it
%% gets them, so that tests can check the encoding of a payload. After
%% `fail_first_attempts/1' for a tag, it answers the first attempt of each
%% payload with a 503 and the retry with success. After `crash_once/1' for a
%% tag, the first send crashes the worker after it forwards the payload, and
%% later sends succeed.
%% @private
%% @end
%%-------------------------------------------------------------------

-module(ldclient_event_dispatch_capture).

-behaviour(ldclient_event_dispatch).

-export([init/2, send/5]).
-export([fail_first_attempts/1, crash_once/1, reset/1]).

-spec fail_first_attempts(Tag :: atom()) -> ok.
fail_first_attempts(Tag) ->
    persistent_term:put({?MODULE, Tag}, fail_first_attempts).

-spec crash_once(Tag :: atom()) -> ok.
crash_once(Tag) ->
    persistent_term:put({?MODULE, Tag}, crash_once).

-spec reset(Tag :: atom()) -> ok.
reset(Tag) ->
    _ = persistent_term:erase({?MODULE, Tag}),
    ok.

-spec init(Tag :: atom(), SdkKey :: string()) -> any().
init(Tag, _SdkKey) ->
    #{tag => Tag}.

-spec send(State :: any(), Body :: binary(), Headers :: ldclient_event_dispatch:payload_headers(),
           PayloadId :: uuid:uuid(), Uri :: string()) ->
    ldclient_event_dispatch:send_result().
send(#{tag := Tag}, Body, Headers, PayloadId, _Uri) ->
    ldclient_test_events ! {dispatched, Tag, Body, Headers, PayloadId},
    %% The attempt and its retry run in the same worker process.
    FirstAttempt = erlang:put({?MODULE, PayloadId}, sent) =:= undefined,
    case {persistent_term:get({?MODULE, Tag}, succeed), FirstAttempt} of
        {fail_first_attempts, true} ->
            {error, temporary, "Testing a 503 on the first attempt.", 503};
        {crash_once, _} ->
            %% A new worker gets the batch, so the mode is kept per tag, not
            %% in the process dictionary.
            persistent_term:put({?MODULE, Tag}, crashed),
            error(simulated_worker_crash);
        _ ->
            {ok, 0}
    end.
