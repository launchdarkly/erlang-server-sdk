-module(ldclient_event_dispatch_httpc_SUITE).

-include_lib("common_test/include/ct.hrl").

%% ct functions
-export([all/0]).
-export([init_per_suite/1]).
-export([end_per_suite/1]).
-export([init_per_testcase/2]).
-export([end_per_testcase/2]).

%% Tests
-export([
    authorization_header_set_on_request/1,
    custom_headers_appended/1,
    tls_request/1,
    handles_correct_rfc1123_dates/1,
    handles_incorrect_rfc1123_dates/1,
    handles_incorrect_date_types/1,
    handles_no_date_present/1,
    handle_date_in_headers/1,
    request_timeout_is_a_temporary_failure/1,
    requests_from_several_workers_run_in_parallel/1,
    stop_releases_the_instance_profile/1,
    error_responses_carry_the_status_code/1,
    init_works_without_the_default_httpc_profile/1,
    inherited_socket_options_are_kept/1,
    stalled_connections_are_released_after_the_request_timeout/1,
    stalled_tls_connections_are_released_after_the_request_timeout/1,
    send_puts_the_given_body_and_headers_on_the_request/1,
    a_custom_header_does_not_replace_a_payload_header/1,
    send_does_not_compress_the_body/1,
    retry_sends_the_same_compressed_body/1,
    retry_sends_the_same_uncompressed_body/1
]).

all() ->
    [
        authorization_header_set_on_request,
        custom_headers_appended,
        tls_request,
        handles_correct_rfc1123_dates,
        handles_incorrect_rfc1123_dates,
        handles_incorrect_date_types,
        handles_no_date_present,
        handle_date_in_headers,
        request_timeout_is_a_temporary_failure,
        requests_from_several_workers_run_in_parallel,
        stop_releases_the_instance_profile,
        error_responses_carry_the_status_code,
        init_works_without_the_default_httpc_profile,
        inherited_socket_options_are_kept,
        stalled_connections_are_released_after_the_request_timeout,
        stalled_tls_connections_are_released_after_the_request_timeout,
        send_puts_the_given_body_and_headers_on_the_request,
        a_custom_header_does_not_replace_a_payload_header,
        send_does_not_compress_the_body,
        retry_sends_the_same_compressed_body,
        retry_sends_the_same_uncompressed_body
    ].

init_per_suite(Config) ->
    %% Config registration needs the application's instance registry; make the
    %% suite independent of whichever suite ran before it.
    {ok, _} = application:ensure_all_started(ldclient),
    Config.

end_per_suite(_) ->
    ok = application:stop(ldclient).

init_per_testcase(_, Config) ->
    {ok, _} = bookish_spork:start_server(),
    Settings = ldclient_config:parse_options("sdk-key", #{}),
    ok = ldclient_config:register(default, Settings),
    CustomSettings = ldclient_config:parse_options("sdk-key", #{
        http_options => #{
            custom_headers => [
                {"Basic-String-Header", "String"},
                {"Binary-String-Header", "Binary"}
            ]}
    }),
    ok = ldclient_config:register(custom, CustomSettings),

    TlsSettings = ldclient_config:parse_options("sdk-key", #{
        http_options => #{
            tls_options => ldclient_config:tls_basic_options()
        }
    }),
    ok = ldclient_config:register(tls, TlsSettings),
    SlowSettings = ldclient_config:parse_options("sdk-key", #{events_request_timeout => 200}),
    ok = ldclient_config:register(slow_endpoint, SlowSettings),
    NoReadSettings = ldclient_config:parse_options("sdk-key", #{events_request_timeout => 500}),
    ok = ldclient_config:register(noread, NoReadSettings),
    NoReadTlsSettings = ldclient_config:parse_options("sdk-key", #{
        events_request_timeout => 500,
        http_options => #{tls_options => [{verify, verify_none}]}
    }),
    ok = ldclient_config:register(noread_tls, NoReadTlsSettings),
    Config.

end_per_testcase(_, _Config) ->
    lists:foreach(fun ldclient_config:unregister/1,
        [default, custom, tls, slow_endpoint, noread, noread_tls]),
    bookish_spork:stop_server().

%%====================================================================
%% Helpers
%%====================================================================

-define(MOCK_URI, "http://localhost:32002").

-define(EVENTS_JSON, <<"[{\"kind\":\"identify\",\"creationDate\":1,\"context\":{\"kind\":\"user\",\"key\":\"user-key\"}}]">>).

%% Start an instance that sends its events to the mock server and does not
%% flush them on a timer.
start_events_instance(Tag, Options) ->
    ok = ldclient:start_instance("sdk-key", Tag, Options#{
        stream => false,
        polling_update_requestor => ldclient_update_requestor_test,
        events_uri => ?MOCK_URI,
        events_flush_interval => 60000
    }).

%% Make the instance send one identify event, and get the first request and
%% the retry that a 503 response causes.
capture_first_attempt_and_retry(Tag) ->
    bookish_spork:stub_request([503, #{}, <<>>]),
    bookish_spork:stub_request([202, #{}, <<>>]),
    Context = ldclient_context:new(<<"user-key">>),
    ok = ldclient_event_server:add_event(Tag, ldclient_event:new_identify(Context), #{}),
    ok = ldclient_event_server:flush(Tag),
    {ok, First} = bookish_spork:capture_request(5000),
    {ok, Retry} = bookish_spork:capture_request(5000),
    {First, Retry}.

%% The retry must be a copy of the first attempt: the same payload ID, the
%% same headers for the body, and the same body bytes.
assert_same_request(First, Retry) ->
    PayloadId = bookish_spork_request:header(First, "x-launchdarkly-payload-id"),
    true = is_list(PayloadId),
    PayloadId = bookish_spork_request:header(Retry, "x-launchdarkly-payload-id"),
    ContentEncoding = bookish_spork_request:header(First, "content-encoding"),
    ContentEncoding = bookish_spork_request:header(Retry, "content-encoding"),
    Body = bookish_spork_request:body(First),
    Body = bookish_spork_request:body(Retry),
    ok.

%%====================================================================
%% Tests
%%====================================================================

%% An endpoint that accepts the request and never answers must not hold the
%% worker: the configured request timeout turns it into a temporary failure.
request_timeout_is_a_temporary_failure(_) ->
    State = ldclient_event_dispatch_httpc:init(slow_endpoint, "sdk-key"),
    bookish_spork:stub_request(fun(_Request) ->
        timer:sleep(1500),
        [200, #{}, <<>>]
    end),
    T0 = erlang:monotonic_time(millisecond),
    {error, temporary, _Reason} = ldclient_event_dispatch_httpc:send(State, <<"[]">>, [], uuid:get_v4(), ?MOCK_URI ++ "/bulk"),
    Elapsed = erlang:monotonic_time(millisecond) - T0,
    true = Elapsed < 1200.

authorization_header_set_on_request(_) ->
    PayloadId = uuid:get_v4(),
    State = ldclient_event_dispatch_httpc:init(default, "sdk-key"),
    bookish_spork:stub_request([200, #{}, <<>>]),
    {ok, _} = ldclient_event_dispatch_httpc:send(State, <<"">>, [], PayloadId, ?MOCK_URI),
    {ok, Request} = bookish_spork:capture_request(),
    "sdk-key" = bookish_spork_request:header(Request, "authorization").

custom_headers_appended(_) ->
    PayloadId = uuid:get_v4(),
    State = ldclient_event_dispatch_httpc:init(custom, "sdk-key"),
    bookish_spork:stub_request([200, #{}, <<>>]),
    {ok, _} = ldclient_event_dispatch_httpc:send(State, <<"">>, [], PayloadId, ?MOCK_URI),
    {ok, Request} = bookish_spork:capture_request(),
    %% Includes non-custom headers.
    "sdk-key" = bookish_spork_request:header(Request, "authorization"),
    %% The custom headers are there as well.
    "String" = bookish_spork_request:header(Request, "basic-string-header"),
    "Binary" = bookish_spork_request:header(Request, "binary-string-header").

tls_request(_) ->
    PayloadId = uuid:get_v4(),
    State = ldclient_event_dispatch_httpc:init(tls, "sdk-key"),
    bookish_spork:stub_request([200, #{}, <<>>]),
    {ok, _} = ldclient_event_dispatch_httpc:send(State, <<"">>, [], PayloadId, ?MOCK_URI),
    {ok, _} = bookish_spork:capture_request().

handle_date_in_headers(_) ->
    %% This doesn't use bookish_spork, because it adds a date header in the incorrect format and overriding
    %% it with a good date doesn't work. Instead we just mock httpc here.
    PayloadId = uuid:get_v4(),
    State = ldclient_event_dispatch_httpc:init(tls, "sdk-key"),
    meck:new(httpc, [unstick]),
    meck:expect(httpc, request, fun(_, _, _, _, _) -> {ok, {{0, 200, ""}, [{"date", "Mon, 07 Nov 2022 18:43:12 GMT"}], ""}} end),
    {ok, 1667846592000} = ldclient_event_dispatch_httpc:send(State, <<"">>, [], PayloadId, "mock-doesn't-care").

handles_correct_rfc1123_dates(_) ->
    1667846592000 = ldclient_event_dispatch_httpc:get_server_time([{"date", "Mon, 07 Nov 2022 18:43:12 GMT"}]).

handles_incorrect_rfc1123_dates(_) ->
    %% Day needs to be 2 digits. Bookish spork doesn't do this right.
    0 = ldclient_event_dispatch_httpc:get_server_time([{"date", "Mon, 7 Nov 2022 18:43:12 GMT"}]),
    0 = ldclient_event_dispatch_httpc:get_server_time([{"date", "potato"}]).

handles_incorrect_date_types(_) ->
    0 = ldclient_event_dispatch_httpc:get_server_time([{"date", <<"Mon, 7 Nov 2022 18:43:12 GMT">>}]),
    0 = ldclient_event_dispatch_httpc:get_server_time([1667846592000]),
    0 = ldclient_event_dispatch_httpc:get_server_time([{"date", [[]]}]).

handles_no_date_present(_) ->
    0 = ldclient_event_dispatch_httpc:get_server_time([{"whatever", "value"}]),
    0 = ldclient_event_dispatch_httpc:get_server_time([]).

%% On the default httpc profile the manager queues up to five requests behind
%% the one in flight on a keep-alive connection, so several reporter workers
%% posting at once would be served one after another. The instance profile
%% reuses a connection only when it is idle.
requests_from_several_workers_run_in_parallel(_) ->
    {ok, Listen} = gen_tcp:listen(0, [binary, {active, false}, {reuseaddr, true}]),
    {ok, Port} = inet:port(Listen),
    Concurrency = atomics:new(2, []),
    Acceptor = spawn_link(fun() -> slow_accept_loop(Listen, Concurrency) end),
    State = ldclient_event_dispatch_httpc:init(default, "sdk-key"),
    Uri = "http://localhost:" ++ integer_to_list(Port) ++ "/bulk",
    Self = self(),
    T0 = erlang:monotonic_time(millisecond),
    Senders = [spawn_link(fun() ->
        Self ! {done, self(), ldclient_event_dispatch_httpc:send(State, <<"[]">>, [], uuid:get_v4(), Uri)}
    end) || _ <- lists:seq(1, 4)],
    lists:foreach(fun(Pid) ->
        receive {done, Pid, {ok, _}} -> ok after 5000 -> ct:fail("send did not complete") end
    end, Senders),
    Elapsed = erlang:monotonic_time(millisecond) - T0,
    MaxConcurrent = atomics:get(Concurrency, 2),
    ct:pal("4 requests against a 400 ms endpoint took ~b ms, max concurrent ~b", [Elapsed, MaxConcurrent]),
    true = MaxConcurrent >= 2,
    %% Serial delivery would take at least 1 600 ms.
    true = Elapsed < 1200,
    unlink(Acceptor),
    exit(Acceptor, kill),
    gen_tcp:close(Listen).

stop_releases_the_instance_profile(_) ->
    #{profile := Profile} = ldclient_event_dispatch_httpc:init(default, "sdk-key"),
    ldclient_events_default = Profile,
    Manager = httpc:profile_name(Profile),
    true = is_pid(whereis(Manager)),
    ok = ldclient_event_dispatch_httpc:stop(default),
    undefined = whereis(Manager),
    %% Stopping twice is harmless, and the next init starts it again.
    ok = ldclient_event_dispatch_httpc:stop(default),
    #{profile := Profile} = ldclient_event_dispatch_httpc:init(default, "sdk-key"),
    true = is_pid(whereis(Manager)).

slow_accept_loop(Listen, Concurrency) ->
    case gen_tcp:accept(Listen) of
        {ok, Socket} ->
            spawn(fun() -> handle_slowly(Socket, Concurrency) end),
            slow_accept_loop(Listen, Concurrency);
        {error, _} ->
            ok
    end.

handle_slowly(Socket, Concurrency) ->
    bump_max(Concurrency, atomics:add_get(Concurrency, 1, 1)),
    _ = gen_tcp:recv(Socket, 0, 2000),
    timer:sleep(400),
    ok = gen_tcp:send(Socket, <<"HTTP/1.1 202 Accepted\r\nContent-Length: 0\r\nConnection: close\r\n\r\n">>),
    atomics:sub(Concurrency, 1, 1),
    gen_tcp:close(Socket).

bump_max(Ref, Current) ->
    Max = atomics:get(Ref, 2),
    case Current > Max of
        true ->
            case atomics:compare_exchange(Ref, 2, Max, Current) of
                ok -> ok;
                _ -> bump_max(Ref, Current)
            end;
        false ->
            ok
    end.

%% An HTTP error response is reported with its status code, classified as
%% recoverable or not; a failure without a response has none.
error_responses_carry_the_status_code(_) ->
    State = ldclient_event_dispatch_httpc:init(default, "sdk-key"),
    bookish_spork:stub_request([503, #{}, <<>>]),
    {error, temporary, _, 503} = ldclient_event_dispatch_httpc:send(State, <<"[]">>, [], uuid:get_v4(), ?MOCK_URI ++ "/bulk"),
    bookish_spork:stub_request([401, #{}, <<>>]),
    {error, permanent, _, 401} = ldclient_event_dispatch_httpc:send(State, <<"[]">>, [], uuid:get_v4(), ?MOCK_URI ++ "/bulk"),
    {error, temporary, _} = ldclient_event_dispatch_httpc:send(State, <<"[]">>, [], uuid:get_v4(), "http://127.0.0.1:1/bulk").

%% An application that has stopped inets' default httpc profile gets an event
%% pipeline that inherits no network options, not one that cannot start.
init_works_without_the_default_httpc_profile(_) ->
    ok = inets:stop(httpc, default),
    try
        {error, inets_not_started} = httpc:get_options(all),
        #{profile := Profile} = ldclient_event_dispatch_httpc:init(default, "sdk-key"),
        {ok, [{max_keep_alive_length, 0}]} = httpc:get_options([max_keep_alive_length], Profile),
        {ok, [{socket_opts, [{linger, {true, 0}}]}]} = httpc:get_options([socket_opts], Profile)
    after
        {ok, _} = inets:start(httpc, [{profile, default}])
    end,
    {ok, _} = httpc:get_options(all).

%% Socket options an application set on the default profile, whatever their
%% shape, reach the instance profile; only a linger of its own is replaced.
inherited_socket_options_are_kept(_) ->
    {ok, [{socket_opts, Before}]} = httpc:get_options([socket_opts]),
    UserTimeout = {raw, 6, 18, <<7000:32/native>>},
    ok = httpc:set_options([{socket_opts, [UserTimeout, {nodelay, true}, {linger, {true, 5}}]}]),
    try
        #{profile := Profile} = ldclient_event_dispatch_httpc:init(default, "sdk-key"),
        {ok, [{socket_opts, Opts}]} = httpc:get_options([socket_opts], Profile),
        true = lists:member(UserTimeout, Opts),
        true = lists:member({nodelay, true}, Opts),
        true = lists:member({linger, {true, 0}}, Opts),
        false = lists:member({linger, {true, 5}}, Opts)
    after
        ok = httpc:set_options([{socket_opts, Before}])
    end.

%% An endpoint that accepts the connection and then never reads leaves the
%% request body queued in the socket. The request times out as a temporary
%% failure, and the socket must be released with it instead of living on,
%% holding the payload, until the peer closes.
stalled_connections_are_released_after_the_request_timeout(_) ->
    stalled_connection_is_released(tcp, noread).

stalled_tls_connections_are_released_after_the_request_timeout(_) ->
    stalled_connection_is_released(tls, noread_tls).

stalled_connection_is_released(Transport, Tag) ->
    {Port, Stop} = start_non_reading_server(Transport),
    State = ldclient_event_dispatch_httpc:init(Tag, "sdk-key"),
    Scheme = case Transport of tcp -> "http"; tls -> "https" end,
    Uri = Scheme ++ "://127.0.0.1:" ++ integer_to_list(Port) ++ "/bulk",
    Body = binary:copy(<<"a">>, 8 * 1024 * 1024),
    try
        T0 = erlang:monotonic_time(millisecond),
        {error, temporary, _} = ldclient_event_dispatch_httpc:send(State, Body, [], uuid:get_v4(), Uri),
        Elapsed = erlang:monotonic_time(millisecond) - T0,
        ct:pal("~p request against a non-reading endpoint timed out after ~b ms", [Transport, Elapsed]),
        true = Elapsed < 2500,
        %% The socket that still holds the unsent body must go away by itself:
        %% at once over tcp, within ssl's own close timeout (5 s) over tls.
        ok = wait_until_no_stuck_ports(Port, 200)
    after
        Stop()
    end.

%% Client-side TCP ports to the test server with output still queued in the
%% port: the signature of a connection whose peer stopped reading.
stuck_ports(ServerPort) ->
    [P || P <- erlang:ports(),
          {name, "tcp_inet"} =:= erlang:port_info(P, name),
          connected_to(P, ServerPort),
          {queue_size, Queued} <- [erlang:port_info(P, queue_size)],
          Queued > 0].

connected_to(Port, ServerPort) ->
    case catch inet:peername(Port) of
        {ok, {_, ServerPort}} -> true;
        _ -> false
    end.

wait_until_no_stuck_ports(ServerPort, 0) ->
    ct:fail("Sockets with unsent output are still open: ~p", [[{P, erlang:port_info(P, queue_size)} || P <- stuck_ports(ServerPort)]]);
wait_until_no_stuck_ports(ServerPort, Retries) ->
    case stuck_ports(ServerPort) of
        [] -> ok;
        _ -> timer:sleep(50), wait_until_no_stuck_ports(ServerPort, Retries - 1)
    end.

%% A server with a tiny receive buffer that accepts connections (completing the
%% TLS handshake for tls) and never reads from them. Returns the port and a fun
%% that stops it.
start_non_reading_server(tcp) ->
    {ok, Listen} = gen_tcp:listen(0, [binary, {active, false}, {reuseaddr, true}, {ip, {127, 0, 0, 1}}, {recbuf, 4096}]),
    {ok, Port} = inet:port(Listen),
    Acceptor = spawn_link(fun() -> non_reading_accept_loop(tcp, Listen) end),
    {Port, fun() -> unlink(Acceptor), exit(Acceptor, kill), gen_tcp:close(Listen) end};
start_non_reading_server(tls) ->
    #{server_config := ServerConfig} = public_key:pkix_test_data(#{
        server_chain => #{root => [{key, {rsa, 2048, 17}}], intermediates => [], peer => [{key, {rsa, 2048, 17}}]},
        client_chain => #{root => [{key, {rsa, 2048, 17}}], intermediates => [], peer => [{key, {rsa, 2048, 17}}]}
    }),
    {ok, Listen} = ssl:listen(0, ServerConfig ++ [binary, {active, false}, {reuseaddr, true}, {ip, {127, 0, 0, 1}}, {recbuf, 4096}]),
    {ok, {_, Port}} = ssl:sockname(Listen),
    Acceptor = spawn_link(fun() -> non_reading_accept_loop(tls, Listen) end),
    {Port, fun() -> unlink(Acceptor), exit(Acceptor, kill), ssl:close(Listen) end}.

%% Accepted sockets are handed to processes linked to the acceptor, so that
%% stopping the server closes them too.
non_reading_accept_loop(tcp, Listen) ->
    case gen_tcp:accept(Listen) of
        {ok, Socket} ->
            Holder = spawn_link(fun() -> receive stop -> ok end end),
            ok = gen_tcp:controlling_process(Socket, Holder),
            non_reading_accept_loop(tcp, Listen);
        {error, _} ->
            ok
    end;
non_reading_accept_loop(tls, Listen) ->
    case ssl:transport_accept(Listen) of
        {ok, Transport} ->
            case ssl:handshake(Transport, 5000) of
                {ok, Socket} ->
                    Holder = spawn_link(fun() -> receive stop -> ok end end),
                    ok = ssl:controlling_process(Socket, Holder);
                _ ->
                    ok
            end,
            non_reading_accept_loop(tls, Listen);
        {error, _} ->
            ok
    end.

%% The event pipeline encodes the body and gives the headers that describe it.
%% The dispatcher puts both on the request without changes.
send_puts_the_given_body_and_headers_on_the_request(_) ->
    State = ldclient_event_dispatch_httpc:init(custom, "sdk-key"),
    Body = zlib:gzip(?EVENTS_JSON),
    PayloadId = uuid:get_v4(),
    bookish_spork:stub_request([202, #{}, <<>>]),
    {ok, _} = ldclient_event_dispatch_httpc:send(State, Body, [{"Content-Encoding", "gzip"}], PayloadId, ?MOCK_URI ++ "/bulk"),
    {ok, Request} = bookish_spork:capture_request(),
    Body = bookish_spork_request:body(Request),
    "gzip" = bookish_spork_request:header(Request, "content-encoding"),
    "application/json" = bookish_spork_request:header(Request, "content-type"),
    %% The headers of the dispatcher are still there.
    PayloadIdString = uuid:uuid_to_string(PayloadId),
    PayloadIdString = bookish_spork_request:header(Request, "x-launchdarkly-payload-id"),
    "sdk-key" = bookish_spork_request:header(Request, "authorization"),
    "String" = bookish_spork_request:header(Request, "basic-string-header").

%% A payload header describes the body, so a custom header with the same name
%% must not replace it. httpc compares header names without case and sends
%% only the last `Content-Encoding' that it gets.
a_custom_header_does_not_replace_a_payload_header(_) ->
    Settings = ldclient_config:parse_options("sdk-key", #{
        http_options => #{custom_headers => [{"content-encoding", "identity"}]}
    }),
    ok = ldclient_config:register(custom_content_encoding, Settings),
    State = ldclient_event_dispatch_httpc:init(custom_content_encoding, "sdk-key"),
    Body = zlib:gzip(?EVENTS_JSON),
    bookish_spork:stub_request([202, #{}, <<>>]),
    {ok, _} = ldclient_event_dispatch_httpc:send(State, Body, [{"Content-Encoding", "gzip"}], uuid:get_v4(), ?MOCK_URI ++ "/bulk"),
    {ok, Request} = bookish_spork:capture_request(),
    "gzip" = bookish_spork_request:header(Request, "content-encoding"),
    Body = bookish_spork_request:body(Request).

%% The `compress_events' option is true by default, but the dispatcher does not
%% read it. It sends a plain body as plain JSON.
send_does_not_compress_the_body(_) ->
    true = ldclient_config:get_value(default, compress_events),
    State = ldclient_event_dispatch_httpc:init(default, "sdk-key"),
    bookish_spork:stub_request([202, #{}, <<>>]),
    {ok, _} = ldclient_event_dispatch_httpc:send(State, ?EVENTS_JSON, [], uuid:get_v4(), ?MOCK_URI ++ "/bulk"),
    {ok, Request} = bookish_spork:capture_request(),
    nil = bookish_spork_request:header(Request, "content-encoding"),
    "application/json" = bookish_spork_request:header(Request, "content-type"),
    ?EVENTS_JSON = bookish_spork_request:body(Request).

%% Through the whole event pipeline: a batch that gets a temporary failure is
%% sent once more, with the same compressed body.
retry_sends_the_same_compressed_body(_) ->
    Tag = compressed_retry,
    ok = start_events_instance(Tag, #{}),
    try
        {First, Retry} = capture_first_attempt_and_retry(Tag),
        ok = assert_same_request(First, Retry),
        "gzip" = bookish_spork_request:header(First, "content-encoding"),
        [#{<<"kind">> := <<"identify">>, <<"context">> := #{<<"key">> := <<"user-key">>}}] =
            jsx:decode(zlib:gunzip(bookish_spork_request:body(First)))
    after
        ldclient:stop_instance(Tag)
    end.

retry_sends_the_same_uncompressed_body(_) ->
    Tag = uncompressed_retry,
    ok = start_events_instance(Tag, #{compress_events => false}),
    try
        {First, Retry} = capture_first_attempt_and_retry(Tag),
        ok = assert_same_request(First, Retry),
        nil = bookish_spork_request:header(First, "content-encoding"),
        [#{<<"kind">> := <<"identify">>, <<"context">> := #{<<"key">> := <<"user-key">>}}] =
            jsx:decode(bookish_spork_request:body(First))
    after
        ldclient:stop_instance(Tag)
    end.
