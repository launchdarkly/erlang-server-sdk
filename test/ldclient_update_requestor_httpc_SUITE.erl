-module(ldclient_update_requestor_httpc_SUITE).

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
    user_agent_header_set_on_request/1,
    event_schema_set_on_request/1,
    instance_id_header_set_on_request/1,
    instance_id_header_stable_across_requests/1,
    instance_id_header_differs_between_instances/1,
    none_match_is_not_set_with_empty_state/1,
    none_match_is_set_with_state/1,
    etag_response_recorded/1,
    not_modified_test/1,
    etag_updated_on_modified/1,
    etag_cleared_on_modified_without_etag/1,
    error_status_returned/1,
    invalid_uri_test/1,
    no_server_uri_test/1,
    custom_headers_appended/1,
    accept_encoding_gzip_set_on_request/1,
    gzip_response_decompressed/1,
    gzip_response_encoding_case_insensitive/1,
    gzip_response_encoding_variants_decompressed/1,
    identity_encoding_response_returned/1,
    unsupported_encoding_returns_error/1,
    uncompressed_response_returned/1,
    corrupt_gzip_response_returns_error/1
]).

all() ->
    [
        authorization_header_set_on_request,
        user_agent_header_set_on_request,
        event_schema_set_on_request,
        instance_id_header_set_on_request,
        instance_id_header_stable_across_requests,
        instance_id_header_differs_between_instances,
        none_match_is_not_set_with_empty_state,
        none_match_is_set_with_state,
        etag_response_recorded,
        not_modified_test,
        etag_updated_on_modified,
        etag_cleared_on_modified_without_etag,
        error_status_returned,
        invalid_uri_test,
        no_server_uri_test,
        custom_headers_appended,
        accept_encoding_gzip_set_on_request,
        gzip_response_decompressed,
        gzip_response_encoding_case_insensitive,
        gzip_response_encoding_variants_decompressed,
        identity_encoding_response_returned,
        unsupported_encoding_returns_error,
        uncompressed_response_returned,
        corrupt_gzip_response_returns_error
    ].

init_per_suite(Config) ->
    %% Config registration needs the settings table of the application.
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
    Config.

end_per_testcase(_, _Config) ->
    lists:foreach(fun ldclient_config:unregister/1, [default, custom, other_instance]),
    bookish_spork:stop_server().

%%====================================================================
%% Helpers
%%====================================================================

-define(MOCK_URI, "http://localhost:32002").
-define(INVALID_URI, "abc://1.4:67000").
% Assigned as TEST-NET-1, unused on net.
-define(NO_SERVER_URI, "http://192.0.2.1").

%%====================================================================
%% Tests
%%====================================================================

authorization_header_set_on_request(_Config) ->
    State = ldclient_update_requestor_httpc:init(default, "sdk-key"),
    bookish_spork:stub_request([200, #{}, <<>>]),
    {{ok, <<>>}, _} = ldclient_update_requestor_httpc:all(?MOCK_URI, State),
{ok, Request} = bookish_spork:capture_request(),
    "sdk-key" = bookish_spork_request:header(Request, "authorization").

user_agent_header_set_on_request(_Config) ->
    State = ldclient_update_requestor_httpc:init(default, "sdk-key"),
    bookish_spork:stub_request([200, #{}, <<>>]),
    {{ok, <<>>}, _} = ldclient_update_requestor_httpc:all(?MOCK_URI, State),
    {ok, Request} = bookish_spork:capture_request(),
    UserAgent = bookish_spork_request:header(Request, "user-agent"),
    true = string:prefix(UserAgent, "ErlangClient") /= nomatch.

event_schema_set_on_request(_Config) ->
    State = ldclient_update_requestor_httpc:init(default, "sdk-key"),
    bookish_spork:stub_request([200, #{}, <<>>]),
    {{ok, <<>>}, _} = ldclient_update_requestor_httpc:all(?MOCK_URI, State),
    {ok, Request} = bookish_spork:capture_request(),
    "4" = bookish_spork_request:header(Request, "x-launchdarkly-event-schema").

none_match_is_not_set_with_empty_state(_Config) ->
    State = ldclient_update_requestor_httpc:init(default, "sdk-key"),
    bookish_spork:stub_request([200, #{}, <<>>]),
    {{ok, <<>>}, _} = ldclient_update_requestor_httpc:all(?MOCK_URI, State),
    {ok, Request} = bookish_spork:capture_request(),
    nil = bookish_spork_request:header(Request, "if-none-match").

none_match_is_set_with_state(_Config) ->
    BaseState = ldclient_update_requestor_httpc:init(default, "sdk-key"),
    bookish_spork:stub_request([200, #{}, <<>>]),
    State = BaseState#{etag_state => #{?MOCK_URI => "etagval"}},
    {{ok, <<>>}, _} = ldclient_update_requestor_httpc:all(?MOCK_URI, State),
    {ok, Request} = bookish_spork:capture_request(),
    "etagval" = bookish_spork_request:header(Request, "if-none-match").

etag_response_recorded(_Config) ->
    State = ldclient_update_requestor_httpc:init(default, "sdk-key"),
    bookish_spork:stub_request([200, #{<<"etag">> => <<"etagval">>}, <<>>]),
    {{ok, <<>>}, #{etag_state := #{?MOCK_URI := "etagval"}}} = ldclient_update_requestor_httpc:all(?MOCK_URI, State).

not_modified_test(_Config) ->
    State = ldclient_update_requestor_httpc:init(default, "sdk-key"),
    bookish_spork:stub_request([304, #{}, <<>>]),
    {{ok, not_modified}, State} = ldclient_update_requestor_httpc:all(?MOCK_URI, State).

etag_updated_on_modified(_Config) ->
    BaseState = ldclient_update_requestor_httpc:init(default, "sdk-key"),
    bookish_spork:stub_request([200, #{<<"etag">> => <<"etagval2">>}, <<>>]),
    State = BaseState#{etag_state => #{?MOCK_URI => "etagval"}},
    {{ok, <<>>}, UpdatedState} = ldclient_update_requestor_httpc:all(?MOCK_URI, State),
    #{etag_state := #{?MOCK_URI := "etagval2"}} = UpdatedState.

%% A 200 response without an ETag replaces the payload of the previous ETag.
%% The SDK must not send the previous ETag on the next request.
%% Otherwise the server can answer 304 for out-of-date data.
etag_cleared_on_modified_without_etag(_Config) ->
    State0 = ldclient_update_requestor_httpc:init(default, "sdk-key"),
    bookish_spork:stub_request([200, #{<<"etag">> => <<"etagval">>}, <<"a">>]),
    {{ok, <<"a">>}, State1} = ldclient_update_requestor_httpc:all(?MOCK_URI, State0),
    {ok, _} = bookish_spork:capture_request(),
    bookish_spork:stub_request([200, #{}, <<"b">>]),
    {{ok, <<"b">>}, State2} = ldclient_update_requestor_httpc:all(?MOCK_URI, State1),
    {ok, Req2} = bookish_spork:capture_request(),
    "etagval" = bookish_spork_request:header(Req2, "if-none-match"),
    #{etag_state := EtagState} = State2,
    false = maps:is_key(?MOCK_URI, EtagState),
    bookish_spork:stub_request([200, #{<<"etag">> => <<"etagval">>}, <<"a">>]),
    {{ok, <<"a">>}, _} = ldclient_update_requestor_httpc:all(?MOCK_URI, State2),
    {ok, Req3} = bookish_spork:capture_request(),
    nil = bookish_spork_request:header(Req3, "if-none-match").

error_status_returned(_Config) ->
    State = ldclient_update_requestor_httpc:init(default, "sdk-key"),
    bookish_spork:stub_request([504, #{}, <<>>]),
    {Response, State} = ldclient_update_requestor_httpc:all(?MOCK_URI, State),
    {error, {bad_status, 504, _FormattedResponse}} = Response.

invalid_uri_test(_Config) ->
    State = ldclient_update_requestor_httpc:init(default, "sdk-key"),
    {Response, State} = ldclient_update_requestor_httpc:all(?INVALID_URI, State),
    {error, network_error} = Response.

no_server_uri_test(_Config) ->
    State = ldclient_update_requestor_httpc:init(default, "sdk-key"),
    {Response, State} = ldclient_update_requestor_httpc:all(?NO_SERVER_URI, State),
    {error, network_error} = Response.

custom_headers_appended(_Config) ->
    State = ldclient_update_requestor_httpc:init(custom, "sdk-key"),
    bookish_spork:stub_request([200, #{}, <<>>]),
    {{ok, <<>>}, State} = ldclient_update_requestor_httpc:all(?MOCK_URI, State),
    {ok, Request} = bookish_spork:capture_request(),
    %% Includes non-custom headers.
    "sdk-key" = bookish_spork_request:header(Request, "authorization"),
    %% The custom headers are there as well.
    "String" = bookish_spork_request:header(Request, "basic-string-header"),
    "Binary" = bookish_spork_request:header(Request, "binary-string-header").

%% End-to-end check that polling requests carry the spec-required
%% X-LaunchDarkly-Instance-Id header and that the value is a v4 UUID.
instance_id_header_set_on_request(_Config) ->
    State = ldclient_update_requestor_httpc:init(default, "sdk-key"),
    bookish_spork:stub_request([200, #{}, <<>>]),
    {{ok, <<>>}, _} = ldclient_update_requestor_httpc:all(?MOCK_URI, State),
    {ok, Request} = bookish_spork:capture_request(),
    InstanceId = bookish_spork_request:header(Request, "x-launchdarkly-instance-id"),
    true = is_list(InstanceId),
    36 = length(InstanceId),
    true = uuid:is_v4(uuid:string_to_uuid(InstanceId)).

%% The instance id must remain constant across multiple polling requests
%% for the same SDK instance.
instance_id_header_stable_across_requests(_Config) ->
    State0 = ldclient_update_requestor_httpc:init(default, "sdk-key"),
    bookish_spork:stub_request([200, #{}, <<>>]),
    {{ok, <<>>}, State1} = ldclient_update_requestor_httpc:all(?MOCK_URI, State0),
    {ok, Req1} = bookish_spork:capture_request(),
    bookish_spork:stub_request([200, #{}, <<>>]),
    {{ok, <<>>}, _} = ldclient_update_requestor_httpc:all(?MOCK_URI, State1),
    {ok, Req2} = bookish_spork:capture_request(),
    Id1 = bookish_spork_request:header(Req1, "x-launchdarkly-instance-id"),
    Id2 = bookish_spork_request:header(Req2, "x-launchdarkly-instance-id"),
    Id1 = Id2.

%% Different SDK instances (different tags) must produce different
%% instance ids on their polling requests.
instance_id_header_differs_between_instances(_Config) ->
    OtherSettings = ldclient_config:parse_options("sdk-key", #{}),
    ok = ldclient_config:register(other_instance, OtherSettings),
    StateA = ldclient_update_requestor_httpc:init(default, "sdk-key"),
    StateB = ldclient_update_requestor_httpc:init(other_instance, "sdk-key"),
    bookish_spork:stub_request([200, #{}, <<>>]),
    {{ok, <<>>}, _} = ldclient_update_requestor_httpc:all(?MOCK_URI, StateA),
    {ok, ReqA} = bookish_spork:capture_request(),
    bookish_spork:stub_request([200, #{}, <<>>]),
    {{ok, <<>>}, _} = ldclient_update_requestor_httpc:all(?MOCK_URI, StateB),
    {ok, ReqB} = bookish_spork:capture_request(),
    IdA = bookish_spork_request:header(ReqA, "x-launchdarkly-instance-id"),
    IdB = bookish_spork_request:header(ReqB, "x-launchdarkly-instance-id"),
    true = IdA =/= IdB.

accept_encoding_gzip_set_on_request(_Config) ->
    State = ldclient_update_requestor_httpc:init(default, "sdk-key"),
    bookish_spork:stub_request([200, #{}, <<>>]),
    {{ok, <<>>}, _} = ldclient_update_requestor_httpc:all(?MOCK_URI, State),
    {ok, Request} = bookish_spork:capture_request(),
    "gzip" = bookish_spork_request:header(Request, "accept-encoding").

gzip_response_decompressed(_Config) ->
    State = ldclient_update_requestor_httpc:init(default, "sdk-key"),
    Payload = <<"{\"flags\":{},\"segments\":{}}">>,
    bookish_spork:stub_request([200, #{
        <<"content-encoding">> => <<"gzip">>,
        <<"etag">> => <<"etagval">>
    }, zlib:gzip(Payload)]),
    {{ok, Payload}, #{etag_state := #{?MOCK_URI := "etagval"}}} =
        ldclient_update_requestor_httpc:all(?MOCK_URI, State).

gzip_response_encoding_case_insensitive(_Config) ->
    State = ldclient_update_requestor_httpc:init(default, "sdk-key"),
    Payload = <<"{\"flags\":{},\"segments\":{}}">>,
    bookish_spork:stub_request([200, #{<<"Content-Encoding">> => <<"GZIP">>}, zlib:gzip(Payload)]),
    {{ok, Payload}, _} = ldclient_update_requestor_httpc:all(?MOCK_URI, State).

gzip_response_encoding_variants_decompressed(_Config) ->
    State = ldclient_update_requestor_httpc:init(default, "sdk-key"),
    Payload = <<"{\"flags\":{},\"segments\":{}}">>,
    lists:foreach(fun(Encoding) ->
        bookish_spork:stub_request([200, #{<<"content-encoding">> => Encoding}, zlib:gzip(Payload)]),
        {{ok, Payload}, _} = ldclient_update_requestor_httpc:all(?MOCK_URI, State)
    end, [<<" gzip ">>, <<"\tgzip">>, <<"x-gzip">>, <<"X-Gzip">>, <<"gzip, identity">>, <<"identity,gzip">>]).

identity_encoding_response_returned(_Config) ->
    State = ldclient_update_requestor_httpc:init(default, "sdk-key"),
    Payload = <<"{\"flags\":{},\"segments\":{}}">>,
    lists:foreach(fun(Encoding) ->
        bookish_spork:stub_request([200, #{<<"content-encoding">> => Encoding}, Payload]),
        {{ok, Payload}, _} = ldclient_update_requestor_httpc:all(?MOCK_URI, State)
    end, [<<"identity">>, <<"Identity, identity">>]).

unsupported_encoding_returns_error(_Config) ->
    State = ldclient_update_requestor_httpc:init(default, "sdk-key"),
    Payload = <<"{\"flags\":{},\"segments\":{}}">>,
    lists:foreach(fun(Encoding) ->
        bookish_spork:stub_request([200, #{
            <<"content-encoding">> => Encoding,
            <<"etag">> => <<"etagval">>
        }, zlib:gzip(Payload)]),
        %% The state does not record the ETag of a response that the SDK cannot decode.
        {{error, {unsupported_encoding, _}}, State} =
            ldclient_update_requestor_httpc:all(?MOCK_URI, State)
    end, [<<"br">>, <<"gzip, br">>, <<"gzip, gzip">>]).

uncompressed_response_returned(_Config) ->
    State = ldclient_update_requestor_httpc:init(default, "sdk-key"),
    Payload = <<"{\"flags\":{},\"segments\":{}}">>,
    bookish_spork:stub_request([200, #{}, Payload]),
    {{ok, Payload}, _} = ldclient_update_requestor_httpc:all(?MOCK_URI, State).

corrupt_gzip_response_returns_error(_Config) ->
    State = ldclient_update_requestor_httpc:init(default, "sdk-key"),
    bookish_spork:stub_request([200, #{
        <<"content-encoding">> => <<"gzip">>,
        <<"etag">> => <<"etagval">>
    }, <<"not gzip data">>]),
    %% The state does not record the ETag of a response that fails to decode.
    {{error, {decompress_error, _}}, State} =
        ldclient_update_requestor_httpc:all(?MOCK_URI, State).
