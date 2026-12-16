%%-------------------------------------------------------------------
%% @doc `ldclient_usage' module
%% @private
%% @end
%%-------------------------------------------------------------------

%% This file contains top level usage of ldclient to allow for dialyzing
%% these methods. If the methods were only used in tests, then issue with
%% their usage would not be reported.

-module(ldclient_usage).

-export([
    use_variation_with_hand_built_contexts/0,
    use_variation_with_hand_built_multi_context/0,
    use_set_with_context_field_names/0,
    init_with_all_options/0,
    use_variation_with_all_types_context/0,
    use_every_client_function_with_contexts/0,
    use_variation_with_context_from_map/0
]).

init_with_all_options() ->
    ldclient:start_instance("sdk-key", instance_name, #{
        base_uri => "",
        stream_uri => "",
        feature_store => ldclient_storage_map,
        events_capacity => 10,
        events_flush_interval => 5000,
        events_dispatcher => ldclient_event_dispatch_test,
        context_keys_capacity => 1,
        private_attributes => all,
        stream => false,
        polling_interval => 5000,
        polling_update_requestor => ldclient_update_requestor_httpc,
        offline => true,
        redis_host => "redis_host",
        redis_port => 9900,
        redis_database => 0,
        redis_username => "username",
        redis_password => "password",
        redis_prefix => "prefix",
        redis_tls => [
            {verify, verify_peer}
        ],
        use_ldd => false,
        cache_ttl => 1000,
        send_events => false,
        file_datasource => true,
        file_paths => ["example1.json", "example2.yml"],
        file_auto_update => true,
        file_poll_interval => 1000,
        file_allow_duplicate_keys => true,
        http_options => #{
            tls_options => ldclient_config:tls_basic_options(),
            connect_timeout => 12345,
            custom_headers => [{"example-header-1", "heaver-value"}]
        }
    }).

%% The attributes map of a context has binary keys. The context fields, such as name, are at the top level.
%% A nested object can use any binary keys, including the names of context fields.
use_variation_with_hand_built_contexts() ->
    UserContext = #{
        kind => <<"user">>,
        key => <<"user-key">>,
        name => <<"Sandy">>,
        anonymous => false,
        private_attributes => [<<"email">>],
        attributes => #{
            <<"email">> => <<"sandy@example.com">>,
            <<"address">> => #{<<"key">> => <<"address-key">>, <<"name">> => <<"Home">>}
        }
    },
    OrgContext = #{
        kind => <<"org">>,
        key => <<"org-key">>,
        attributes => #{<<"plan">> => <<"gold">>}
    },
    _ = ldclient:variation(<<"flag-key">>, UserContext, false),
    ldclient:variation(<<"flag-key">>, ldclient_context:new_multi_from([UserContext, OrgContext]), false).

%% A context in a hand-built multi-context does not need a name.
use_variation_with_hand_built_multi_context() ->
    ldclient:variation(<<"flag-key">>, #{
        kind => <<"multi">>,
        <<"user">> => #{key => <<"user-key">>, attributes => #{<<"email">> => <<"sandy@example.com">>}},
        <<"org">> => #{key => <<"org-key">>, anonymous => false}
    }, false).

%% set/3 and set/4 accept the atom names of context fields, and set those fields.
use_set_with_context_field_names() ->
    Context = ldclient_context:set(private_attributes, [<<"email">>],
        ldclient_context:set(anonymous, true,
        ldclient_context:set(name, <<"Sandy">>,
        ldclient_context:set(kind, <<"user">>,
        ldclient_context:set(key, <<"user-key">>,
        ldclient_context:new(<<"before-key">>)))))),
    MultiContext = ldclient_context:set(<<"org">>, name, <<"The Org">>,
        ldclient_context:new_multi_from([Context, ldclient_context:new(<<"org-key">>, <<"org">>)])),
    ldclient:variation(<<"flag-key">>, MultiContext, false).

use_variation_with_all_types_context() ->
    ldclient:variation(<<"flag-key">>,
        ldclient_context:set_private_attributes([<<"binary">>],
        ldclient_context:set(<<"binary">>, <<"myString">>,
        ldclient_context:set(<<"integer">>, 14,
        ldclient_context:set(<<"float">>, 3.14,
        ldclient_context:set(<<"boolean">>, false,
        ldclient_context:set(<<"array">>, [true, 14, 3.14, <<"myString">>, #{<<"a">> => <<"b">>}, [<<"arr">>]],
        ldclient_context:set(<<"object">>, #{
            <<"binary">> => <<"myString">>,
            <<"integer">> => <<"myString">>,
            <<"float">> => <<"myString">>,
            <<"boolean">> => <<"myString">>,
            <<"array">> => [<<"arr">>],
            <<"object">> => #{<<"a">> => <<"b">>}
        },
        ldclient_context:new(<<"org-key">>, <<"org">>)))))))), false).

use_every_client_function_with_contexts() ->
    Context = ldclient_context:new(<<"user-key">>),
    MultiContext = ldclient_context:new_multi_from([Context, ldclient_context:new(<<"org-key">>, <<"org">>)]),
    true = ldclient_context:is_valid(Context),
    true = ldclient_context:is_valid(MultiContext),
    _ = ldclient:variation(<<"flag-key">>, Context, false),
    _ = ldclient:variation(<<"flag-key">>, MultiContext, false, instance_name),
    _ = ldclient:variation_detail(<<"flag-key">>, Context, false),
    _ = ldclient:variation_detail(<<"flag-key">>, MultiContext, false, instance_name),
    _ = ldclient:all_flags_state(Context),
    _ = ldclient:all_flags_state(MultiContext, instance_name),
    _ = ldclient:all_flags_state(Context, #{with_reasons => true, client_side_only => false}, instance_name),
    ok = ldclient:identify(Context),
    ok = ldclient:identify(MultiContext, instance_name),
    ok = ldclient:track(<<"event-key">>, Context, #{}),
    ok = ldclient:track(<<"event-key">>, MultiContext, #{<<"amount">> => 2}, instance_name),
    ok = ldclient:track_metric(<<"event-key">>, Context, null, 1.5),
    ok = ldclient:track_metric(<<"event-key">>, MultiContext, #{}, 2, instance_name).

use_variation_with_context_from_map() ->
    ldclient:variation(<<"flag-key">>, ldclient_context:new_from_map(#{
        key => <<"user-key">>,
        kind => <<"user">>,
        name => <<"Sandy">>,
        attributes => #{email => <<"sandy@example.com">>}
    }), false).
