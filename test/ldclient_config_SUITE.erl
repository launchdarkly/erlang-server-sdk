-module(ldclient_config_SUITE).

-include_lib("common_test/include/ct.hrl").

%% ct functions
-export([all/0]).
-export([init_per_suite/1]).
-export([end_per_suite/1]).
-export([init_per_testcase/2]).
-export([end_per_testcase/2]).

%% Tests
-export([
    get_http_options_from_default_config/1,
    get_http_options_from_empty_specified_options/1,
    get_http_options_from_only_connect_timeout_specified/1,
    get_http_options_custom_headers/1,
    get_http_options_tls_options/1,
    get_http_options_multiple_options/1,
    tls_basic_options/1,
    tls_with_ca_certfile_options/1,
    tls_basic_linux_options/1,
    with_tls_revocation/1,
    app_info_options/1,
    compress_events_defaults_to_true/1,
    compress_events_can_be_turned_off/1,
    compress_events_ignores_a_value_that_is_not_a_boolean/1,
    events_dispatcher_is_always_the_httpc_dispatcher/1
]).

%%====================================================================
%% ct functions
%%====================================================================

all() ->
    [
        get_http_options_from_default_config,
        get_http_options_from_empty_specified_options,
        get_http_options_from_only_connect_timeout_specified,
        get_http_options_custom_headers,
        get_http_options_tls_options,
        get_http_options_multiple_options,
        tls_basic_options,
        tls_with_ca_certfile_options,
        tls_basic_linux_options,
        with_tls_revocation,
        app_info_options,
        compress_events_defaults_to_true,
        compress_events_can_be_turned_off,
        compress_events_ignores_a_value_that_is_not_a_boolean,
        events_dispatcher_is_always_the_httpc_dispatcher
    ].

init_per_suite(Config) ->
    {ok, _} = application:ensure_all_started(ldclient),
    Config.

end_per_suite(_) ->
    ok = application:stop(ldclient).

init_per_testcase(_, Config) ->
    Config.

end_per_testcase(_, _Config) ->
    ok.

%%====================================================================
%% Helpers
%%====================================================================

%%====================================================================
%% Tests
%%====================================================================

get_http_options_from_default_config(_) ->
    Settings = ldclient_config:parse_options("sdk-key", #{}),
    #{
        tls_options := undefined,
        connect_timeout := 2000,
        custom_headers := undefined
    } = maps:get(http_options, Settings, undefined).

get_http_options_from_empty_specified_options(_) ->
    Settings = ldclient_config:parse_options("sdk-key", #{
        http_options => #{}
    }),
    #{
        tls_options := undefined,
        connect_timeout := 2000,
        custom_headers := undefined
    } = maps:get(http_options, Settings, undefined).

get_http_options_from_only_connect_timeout_specified(_) ->
    Settings = ldclient_config:parse_options("sdk-key", #{
        http_options => #{
            connect_timeout => 12345
        }
    }),
    #{
        tls_options := undefined,
        connect_timeout := 12345,
        custom_headers := undefined
    } = maps:get(http_options, Settings, undefined).

get_http_options_custom_headers(_) ->
    Settings = ldclient_config:parse_options("sdk-key", #{
        http_options => #{
            custom_headers => [{"example-header-1", "heaver-value"}]
        }
    }),
    #{
        tls_options := undefined,
        connect_timeout := 2000,
        custom_headers := [{"example-header-1", "heaver-value"}]
    } = maps:get(http_options, Settings, undefined).

get_http_options_tls_options(_) ->
    Settings = ldclient_config:parse_options("sdk-key", #{
        http_options => #{
            tls_options => [{verify, verify_peer}]
        }
    }),
    #{
        tls_options := [{verify, verify_peer}],
        connect_timeout := 2000,
        custom_headers := undefined
    } = maps:get(http_options, Settings, undefined).

get_http_options_multiple_options(_) ->
    Settings = ldclient_config:parse_options("sdk-key", #{
        http_options => #{
            tls_options => [{verify, verify_peer}],
            connect_timeout => 12345,
            custom_headers => [{"example-header-1", "heaver-value"}]
        }
    }),
    #{
        tls_options := [{verify, verify_peer}],
        connect_timeout := 12345,
        custom_headers := [{"example-header-1", "heaver-value"}]
    } = maps:get(http_options, Settings, undefined).

tls_basic_options(_) ->
    BasicOptions = ldclient_config:tls_basic_options(),
    CaCerts = public_key:cacerts_get(),
    [{cacerts, CaCerts},
    {verify, verify_peer},
    {ciphers, Ciphers},
    {depth, 3},
    {versions, _Versions},
    {customize_hostname_check, _}] = BasicOptions,
    true = (length(Ciphers) =/= 0).

tls_with_ca_certfile_options(_) ->
    [
        {cacertfile, "imaginary/path/to/certfile.crt"},
        {verify, verify_peer},
        {ciphers, Ciphers},
        {depth, 3},
        {versions, _Versions},
        {customize_hostname_check, _}] = ldclient_config:tls_ca_certfile_options("imaginary/path/to/certfile.crt"),
    true = (length(Ciphers) =/= 0).

tls_basic_linux_options(_) ->
    [
        {cacertfile, "/etc/ssl/certs/ca-certificates.crt"},
        {verify, verify_peer},
        {ciphers, Ciphers},
        {depth, 3},
        {versions, _Versions},
        {customize_hostname_check, _}] = ldclient_config:tls_basic_linux_options(),
    true = (length(Ciphers) =/= 0).

with_tls_revocation(_) ->
    [
        {crl_check, true},
        {crl_cache,
            {ssl_crl_cache,
                {internal, [{http, 1000}]}
            }
        },
        {verify, verify_peer}
    ] = ldclient_config:with_tls_revocation([{verify, verify_peer}]).

app_info_options(_) ->
    #{application := undefined} = ldclient_config:parse_options("sdk-key", #{}),
    #{application := #{id := <<"the-id">>}} = ldclient_config:parse_options("sdk-key",
        #{application => #{id => <<"the-id">>}}),
    #{application := #{version := <<"the-version">>}} = ldclient_config:parse_options("sdk-key",
        #{application => #{version => <<"the-version">>}}),
    #{application := #{version := <<"the-version">>, id := <<"the-id">>}} = ldclient_config:parse_options("sdk-key",
        #{application => #{version => <<"the-version">>, id => <<"the-id">>}}),
    %% Contains invalid characters
    #{application := #{version := <<"the-version">>}} = ldclient_config:parse_options("sdk-key",
        #{application => #{version => <<"the-version">>, id => <<"the-id#$%*&#%">>}}),
    %% Contains a string that is too long.
    #{application := ApplicationWithoutId} = ldclient_config:parse_options("sdk-key", #{application => #{version => <<"the-version">>,
        id => list_to_binary(lists:duplicate(65, $A))}}),
    undefined = maps:get(id, ApplicationWithoutId, undefined),
    %% Contains a string that is the max length.
    MaxLengthId = list_to_binary(lists:duplicate(64, $A)),
    #{application := #{version := <<"the-version">>, id := MaxLengthId}} = ldclient_config:parse_options("sdk-key",
        #{application => #{version => <<"the-version">>,
        id => MaxLengthId}}).

compress_events_defaults_to_true(_) ->
    #{compress_events := true} = ldclient_config:parse_options("sdk-key", #{}).

compress_events_can_be_turned_off(_) ->
    #{compress_events := false} = ldclient_config:parse_options("sdk-key", #{compress_events => false}),
    #{compress_events := true} = ldclient_config:parse_options("sdk-key", #{compress_events => true}).

%% A value that is not a boolean, such as the string "false", is replaced by
%% the default.
compress_events_ignores_a_value_that_is_not_a_boolean(_) ->
    #{compress_events := true} = ldclient_config:parse_options("sdk-key", #{compress_events => "false"}),
    #{compress_events := true} = ldclient_config:parse_options("sdk-key", #{compress_events => 0}).

%% The events dispatcher is not an option. The settings always name the httpc
%% dispatcher, also when the options contain an `events_dispatcher' key.
events_dispatcher_is_always_the_httpc_dispatcher(_) ->
    #{events_dispatcher := ldclient_event_dispatch_httpc} = ldclient_config:parse_options("sdk-key", #{}),
    #{events_dispatcher := ldclient_event_dispatch_httpc} =
        ldclient_config:parse_options("sdk-key", #{events_dispatcher => ldclient_event_dispatch_test}).
