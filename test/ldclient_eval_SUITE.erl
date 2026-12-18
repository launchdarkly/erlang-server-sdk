-module(ldclient_eval_SUITE).

-include_lib("common_test/include/ct.hrl").

%% ct functions
-export([all/0]).
-export([init_per_suite/1]).
-export([end_per_suite/1]).
-export([init_per_testcase/2]).
-export([end_per_testcase/2]).

%% Tests
-export([
    sdk_offline/1,
    unknown_flag/1,
    unknown_flag_another/1,
    context_with_empty_key_is_invalid/1,
    name_that_is_not_a_string_is_invalid/1,
    string_and_null_names_are_evaluated/1,
    rule_on_name_treats_nil_and_undefined_as_no_name/1,
    off_flag/1,
    off_flag_another/1,
    off_flag_null_off_variation/1,
    deleted_flag/1,
    prerequisite_fail_off/1,
    prerequisite_fail_off_null/1,
    prerequisite_off_null_off_variation/1,
    prerequisite_fail_variation/1,
    prerequisite_success/1,
    target_context/1,
    target_context_another/1,
    segment_included/1,
    segment_excluded_negated/1,
    segment_excluded_negated_noncontext/1,
    segment_excluded_another/1,
    rule_match_in/1,
    rule_match_ends_with/1,
    rule_match_ends_and_starts_with_order/1,
    rule_match_starts_with/1,
    rule_match_regex/1,
    rule_match_contains/1,
    rule_match_less_than/1,
    rule_match_less_than_or_equal/1,
    rule_match_greater_than/1,
    rule_match_greater_than_or_equal/1,
    rule_match_before_int/1,
    rule_match_after_int/1,
    rule_match_semver_equal/1,
    rule_match_semver_greater_than/1,
    rule_match_semver_less_than/1,
    rule_match_before_date/1,
    rule_match_after_date/1,
    rule_nomatch_in_negated_null_attribute/1,
    fallthrough_rollout/1,
    fallthrough_rollout_custom/1,
    fallthrough_rollout_custom_integer/1,
    fallthrough_rollout_custom_float/1,
    fallthrough_rollout_custom_float_invalid/1,
    fallthrough_rollout_invalid_last_variation/1,
    variation_out_of_range/1,
    extra_fields/1,
    missing_some_fields/1,
    missing_all_fields/1,
    missing_rollout_for_rule/1,
    missing_rollout_for_rule_match_rule/1,
    fallthrough_no_rollout_or_variation/1,
    fallthrough_rollout_in_experiment/1,
    fallthrough_rollout_not_in_experiment/1,
    rule_match_rollout_in_experiment/1,
    rule_match_rollout_not_in_experiment/1,
    all_flags_state/1,
    all_flags_state_with_reason/1,
    all_flags_state_offline/1,
    all_flags_state_client_side_only/1,
    malformed_clause/1,
    malformed_rollout/1,
    malformed_segment_rollout/1,
    detects_circular_reference/1,
    no_events_for_invalid_context/1,
    reserved_attribute_names_return_default_without_events/1,
    reserved_names_in_nested_attributes_are_evaluated/1,
    unknown_flag_with_invalid_context/1,
    invalid_context_does_not_crash_the_event_server/1,
    exception_with_invalid_context_sends_no_event/1,
    map_without_kind_is_an_invalid_context/1,
    all_flags_state_with_invalid_context_is_invalid/1
]).

%%====================================================================
%% ct functions
%%====================================================================

all() ->
    [
        sdk_offline,
        unknown_flag,
        unknown_flag_another,
        context_with_empty_key_is_invalid,
        name_that_is_not_a_string_is_invalid,
        string_and_null_names_are_evaluated,
        rule_on_name_treats_nil_and_undefined_as_no_name,
        off_flag,
        off_flag_another,
        off_flag_null_off_variation,
        deleted_flag,
        prerequisite_fail_off,
        prerequisite_fail_off_null,
        prerequisite_off_null_off_variation,
        prerequisite_fail_variation,
        prerequisite_success,
        target_context,
        target_context_another,
        segment_included,
        segment_excluded_negated,
        segment_excluded_negated_noncontext,
        segment_excluded_another,
        rule_match_in,
        rule_match_ends_with,
        rule_match_ends_and_starts_with_order,
        rule_match_starts_with,
        rule_match_regex,
        rule_match_contains,
        rule_match_less_than,
        rule_match_less_than_or_equal,
        rule_match_greater_than,
        rule_match_greater_than_or_equal,
        rule_match_before_int,
        rule_match_after_int,
        rule_match_semver_equal,
        rule_match_semver_greater_than,
        rule_match_semver_less_than,
        rule_match_before_date,
        rule_match_after_date,
        rule_nomatch_in_negated_null_attribute,
        fallthrough_rollout,
        fallthrough_rollout_custom,
        fallthrough_rollout_custom_integer,
        fallthrough_rollout_custom_float,
        fallthrough_rollout_custom_float_invalid,
        fallthrough_rollout_invalid_last_variation,
        variation_out_of_range,
        extra_fields,
        missing_some_fields,
        missing_all_fields,
        missing_rollout_for_rule,
        missing_rollout_for_rule_match_rule,
        fallthrough_no_rollout_or_variation,
        fallthrough_rollout_in_experiment,
        fallthrough_rollout_not_in_experiment,
        rule_match_rollout_in_experiment,
        rule_match_rollout_not_in_experiment,
        all_flags_state,
        all_flags_state_with_reason,
        all_flags_state_offline,
        all_flags_state_client_side_only,
        malformed_clause,
        malformed_rollout,
        malformed_segment_rollout,
        detects_circular_reference,
        no_events_for_invalid_context,
        reserved_attribute_names_return_default_without_events,
        reserved_names_in_nested_attributes_are_evaluated,
        unknown_flag_with_invalid_context,
        invalid_context_does_not_crash_the_event_server,
        exception_with_invalid_context_sends_no_event,
        map_without_kind_is_an_invalid_context,
        all_flags_state_with_invalid_context_is_invalid
    ].

init_per_suite(Config) ->
    {ok, _} = application:ensure_all_started(ldclient),
    Options = #{
        stream => false,
        polling_update_requestor => ldclient_update_requestor_test
    },
    OfflineOptions = #{
        polling_update_requestor => ldclient_update_requestor_test,
        offline => true
    },
    ldclient:start_instance("", Options),
    ldclient:start_instance("", another1, Options),
    ldclient:start_instance("", malformed_flags, Options),
    ldclient:start_instance("", offline, OfflineOptions),
    ok = create_flags(),
    Config.

end_per_suite(_) ->
    ok = application:stop(ldclient).

init_per_testcase(_, Config) ->
    Config.

end_per_testcase(_, Config) ->
    Config.

%%====================================================================
%% Helpers
%%====================================================================

create_flags() ->
    DataFilename = code:priv_dir(ldclient) ++ "/flags-segments-put-data.json",
    DataFilename2 = code:priv_dir(ldclient) ++ "/flags-segments-put-data-another1.json",
    {ok, PutData} = file:read_file(DataFilename),
    {ok, PutData2} = file:read_file(DataFilename2),
    ok = ldclient_update_stream_server:process_event(#{event => <<"put">>, data => PutData}, ldclient_storage_ets, default),
    ok = ldclient_update_stream_server:process_event(#{event => <<"put">>, data => PutData2}, ldclient_storage_ets, another1).

extract_events(Events) ->
    extract_events(Events, false).

%% Maps without a kind. Some of them have the legacy user format.
maps_without_kind() ->
    [
        #{key => <<"no-kind">>},
        #{key => <<"no-kind">>, name => <<"Tester">>, first_name => <<"Tester">>, country => <<"gb">>},
        #{key => <<"no-kind">>, custom => #{<<"kind">> => <<"org">>, <<"key">> => <<"other-key">>}},
        #{<<"key">> => <<"no-kind">>, <<"anonymous">> => true}
    ].

%% Maps without a kind, and the results of new_from_map/1 for these maps.
%% new_from_map/1 does not give a kind to a map that has no kind.
maps_without_kind_and_contexts_from_them() ->
    maps_without_kind() ++ [ldclient_context:new_from_map(Map) || Map <- maps_without_kind()].

%% Contexts that are not valid for different reasons.
invalid_contexts() ->
    maps_without_kind_and_contexts_from_them() ++ [
        #{kind => <<"user">>, key => <<>>},
        #{kind => <<"bad$kind">>, key => <<"no-kind">>},
        #{kind => <<"multi">>, <<"user">> => #{key => <<"no-kind">>}, <<"org">> => #{key => <<>>}},
        #{kind => <<"user">>, key => <<"no-kind">>, name => 123},
        #{kind => <<"multi">>, <<"user">> => #{key => <<"no-kind">>}, <<"org">> => #{key => <<"org-key">>, name => "Org"}}
    ].

%% The flag values in an all flags state. The keys that start with $ hold metadata.
flag_values(State) ->
    maps:filter(fun(<<"$", _/binary>>, _) -> false; (_, _) -> true end, State).

extract_events(Events, false) ->
    [
        {Key, Type, Variation, VariationValue, DefaultValue, Reason, PrereqOf} ||
        #{
            type := Type,
            data := #{
                key := Key,
                variation := Variation,
                value := VariationValue,
                default := DefaultValue,
                eval_reason := Reason,
                prereq_of := PrereqOf
            }
        } <- Events
    ];
extract_events(Events, true) ->
    [
        {Key, Type, Variation, VariationValue, DefaultValue, Reason, PrereqOf, TrackEvents, IncludeReason} ||
        #{
            type := Type,
            data := #{
                key := Key,
                variation := Variation,
                value := VariationValue,
                default := DefaultValue,
                eval_reason := Reason,
                prereq_of := PrereqOf,
                trackEvents := TrackEvents,
                include_reason := IncludeReason
            }
        } <- Events
    ].

%%====================================================================
%% Tests
%%====================================================================

sdk_offline(_) ->
    {{null, "foo", {error, client_not_ready}}, []} =
        ldclient_eval:flag_key_for_context(offline, <<"keep-it-off">>, #{key => <<"some-context">>, kind => <<"user">>}, "foo").

unknown_flag(_) ->
    {{null, "foo", {error, flag_not_found}}, Events} =
        ldclient_eval:flag_key_for_context(default, <<"flag-that-does-not-exist">>, #{key => <<"some-context">>, kind => <<"user">>}, "foo"),
    ExpectedEvents = lists:sort([
        {<<"flag-that-does-not-exist">>, feature_request, null, "foo", "foo", {error, flag_not_found}, null}
    ]),
    ActualEvents = lists:sort(extract_events(Events)),
    ExpectedEvents = ActualEvents.

unknown_flag_another(_) ->
    % Flag exists in default instance, doesn't exist in another1 instance
    {{null, "foo", {error, flag_not_found}}, Events} =
        ldclient_eval:flag_key_for_context(another1, <<"bad-variation">>, #{key => <<"some-context">>, kind => <<"user">>}, "foo"),
    ExpectedEvents = lists:sort([
        {<<"bad-variation">>, feature_request, null, "foo", "foo", {error, flag_not_found}, null}
    ]),
    ActualEvents = lists:sort(extract_events(Events)),
    ExpectedEvents = ActualEvents.

%% A context with an empty key is not valid, and neither is a multi-context
%% with an empty key in one of its contexts. The evaluation returns the
%% default value with the user_not_specified reason and creates no events.
context_with_empty_key_is_invalid(_) ->
    Contexts = [
        #{key => <<>>, name => <<"some-context">>, kind => <<"user">>},
        #{kind => <<"multi">>, <<"user">> => #{key => <<>>}, <<"org">> => #{key => <<"org-key">>}}
    ],
    lists:foreach(fun(Context) ->
        lists:foreach(fun(FlagKey) ->
            {{null, "foo", {error, user_not_specified}}, []} =
                ldclient_eval:flag_key_for_context(default, FlagKey, Context, "foo")
        end, [<<"keep-it-off">>, <<"flag-that-does-not-exist">>]),
        {null, "foo", {error, user_not_specified}} = ldclient:variation_detail(<<"keep-it-off">>, Context, "foo")
    end, Contexts).

%% A context with a name that is not a string is not valid, and neither is a
%% multi-context with such a name in one of its contexts. The evaluation
%% returns the default value with the user_not_specified reason and creates
%% no events.
name_that_is_not_a_string_is_invalid(_) ->
    Contexts = lists:flatmap(fun(Name) ->
        [
            #{kind => <<"user">>, key => <<"user-key">>, name => Name},
            ldclient_context:set(name, Name, ldclient_context:new(<<"user-key">>)),
            ldclient_context:new_from_map(#{<<"kind">> => <<"user">>, <<"key">> => <<"user-key">>, <<"name">> => Name}),
            #{kind => <<"multi">>, <<"user">> => #{key => <<"user-key">>}, <<"org">> => #{key => <<"org-key">>, name => Name}}
        ]
    end, [123, true, 'Sandy', "Sandy", #{<<"first">> => <<"Sandy">>}]),
    lists:foreach(fun(Context) ->
        lists:foreach(fun(FlagKey) ->
            {{{null, "foo", {error, user_not_specified}}, []}, Context} =
                {ldclient_eval:flag_key_for_context(default, FlagKey, Context, "foo"), Context}
        end, [<<"keep-it-off">>, <<"flag-that-does-not-exist">>, <<"keep-it-deleted">>]),
        {"foo", Context} = {ldclient:variation(<<"keep-it-off">>, Context, "foo"), Context},
        {{null, "foo", {error, user_not_specified}}, Context} =
            {ldclient:variation_detail(<<"keep-it-off">>, Context, "foo"), Context}
    end, Contexts).

%% The SDK evaluates a context with a binary name or no name. It treats a null,
%% nil or undefined name as no name, so it evaluates that context too. The
%% evaluation creates an event with the context.
string_and_null_names_are_evaluated(_) ->
    Contexts = [
        ldclient_context:new(<<"user-key">>),
        #{kind => <<"user">>, key => <<"user-key">>, name => <<"Sandy">>},
        #{kind => <<"user">>, key => <<"user-key">>, name => null},
        #{kind => <<"user">>, key => <<"user-key">>, name => nil},
        ldclient_context:set(name, undefined, ldclient_context:new(<<"user-key">>)),
        #{kind => <<"multi">>, <<"user">> => #{key => <<"user-key">>, name => <<"Sandy">>},
            <<"org">> => #{key => <<"org-key">>, name => null}},
        #{kind => <<"multi">>, <<"user">> => #{key => <<"user-key">>, name => nil},
            <<"org">> => #{key => <<"org-key">>, name => undefined}}
    ],
    lists:foreach(fun(Context) ->
        {{{1, false, off}, [#{type := feature_request, context := Context}]}, Context} =
            {ldclient_eval:flag_key_for_context(default, <<"keep-it-off">>, Context, "foo"), Context}
    end, Contexts).

%% A rule on the name evaluates a nil or an undefined name as it evaluates a
%% context without a name. The first rule matches the strings "nil" and
%% "undefined". The second rule matches a name that is not "Sandy". A clause
%% does not match a context without a name, even when the clause is negated.
rule_on_name_treats_nil_and_undefined_as_no_name(_) ->
    ok = ldclient_update_stream_server:process_event(#{event => <<"put">>, data => <<"
    {
        \"path\": \"/\",
        \"data\": {
            \"flags\": {
                \"name-rules\": {
                    \"key\": \"name-rules\",
                    \"variations\": [\"string-nil-or-undefined\", \"not-sandy\", \"fallthrough\", \"off\"],
                    \"fallthrough\": {\"variation\": 2},
                    \"offVariation\": 3,
                    \"on\": true,
                    \"salt\": \"d0888ec8341e45fdgf5bc10b47b033bb\",
                    \"rules\": [
                        {
                            \"clauses\": [{\"attribute\": \"name\", \"negate\": false, \"op\": \"in\",
                                \"values\": [\"nil\", \"undefined\"], \"contextKind\": \"user\"}],
                            \"id\": \"rule-string-nil\",
                            \"trackEvents\": false,
                            \"variation\": 0
                        },
                        {
                            \"clauses\": [{\"attribute\": \"name\", \"negate\": true, \"op\": \"in\",
                                \"values\": [\"Sandy\"], \"contextKind\": \"user\"}],
                            \"id\": \"rule-not-sandy\",
                            \"trackEvents\": false,
                            \"variation\": 1
                        }
                    ]
                }
            },
            \"segments\": {}
        }
    }
    ">>}, ldclient_storage_ets, malformed_flags),
    Evaluate = fun(Context) ->
        {Result, _Events} = ldclient_eval:flag_key_for_context(malformed_flags, <<"name-rules">>, Context, "foo"),
        Result
    end,
    Fallthrough = {2, <<"fallthrough">>, fallthrough},
    Fallthrough = Evaluate(ldclient_context:new(<<"user-key">>)),
    lists:foreach(fun(Name) ->
        Contexts = [
            #{kind => <<"user">>, key => <<"user-key">>, name => Name},
            ldclient_context:set(name, Name, ldclient_context:new(<<"user-key">>)),
            ldclient_context:new_from_map(#{<<"kind">> => <<"user">>, <<"key">> => <<"user-key">>, <<"name">> => Name}),
            ldclient_context:set(<<"user">>, name, Name, ldclient_context:new_multi_from([
                ldclient_context:new(<<"user-key">>),
                ldclient_context:new(<<"org-key">>, <<"org">>)
            ]))
        ],
        lists:foreach(fun(Context) ->
            {Fallthrough, Context} = {Evaluate(Context), Context}
        end, Contexts)
    end, [nil, undefined, null]),
    %% The rules match string names.
    {0, <<"string-nil-or-undefined">>, {rule_match, 0, <<"rule-string-nil">>}} =
        Evaluate(ldclient_context:set(name, <<"nil">>, ldclient_context:new(<<"user-key">>))),
    {0, <<"string-nil-or-undefined">>, {rule_match, 0, <<"rule-string-nil">>}} =
        Evaluate(ldclient_context:set(name, <<"undefined">>, ldclient_context:new(<<"user-key">>))),
    {1, <<"not-sandy">>, {rule_match, 1, <<"rule-not-sandy">>}} =
        Evaluate(ldclient_context:set(name, <<"Other">>, ldclient_context:new(<<"user-key">>))),
    Fallthrough = Evaluate(ldclient_context:set(name, <<"Sandy">>, ldclient_context:new(<<"user-key">>))).

off_flag(_) ->
    {{1, false, off}, Events} = ldclient_eval:flag_key_for_context(default, <<"keep-it-off">>, #{key => <<"context123">>, kind => <<"user">>}, "foo"),
    ExpectedEvents = lists:sort([{<<"keep-it-off">>, feature_request, 1, false, "foo", off, null}]),
    ActualEvents = lists:sort(extract_events(Events)),
    ExpectedEvents = ActualEvents.

off_flag_another(_) ->
    {{1, false, off}, Events} = ldclient_eval:flag_key_for_context(another1, <<"keep-it-off">>, #{key => <<"context123">>, kind => <<"user">>}, "foo"),
    ExpectedEvents = lists:sort([{<<"keep-it-off">>, feature_request, 1, false, "foo", off, null}]),
    ActualEvents = lists:sort(extract_events(Events)),
    ExpectedEvents = ActualEvents.

off_flag_null_off_variation(_) ->
    {{null, "foo", off}, Events} = ldclient_eval:flag_key_for_context(default, <<"keep-it-off-null-off-variation">>, #{key => <<"context123">>, kind => <<"user">>}, "foo"),
    ExpectedEvents = lists:sort([{<<"keep-it-off-null-off-variation">>, feature_request, null, "foo", "foo", off, null}]),
    ActualEvents = lists:sort(extract_events(Events)),
    ExpectedEvents = ActualEvents.

deleted_flag(_) ->
    {{null, "foo", {error, flag_not_found}}, Events} = ldclient_eval:flag_key_for_context(default, <<"keep-it-deleted">>, #{key => <<"context123">>, kind => <<"user">>}, "foo"),
    ExpectedEvents = lists:sort([{<<"keep-it-deleted">>, feature_request, null, "foo", "foo", {error, flag_not_found}, null}]),
    ActualEvents = lists:sort(extract_events(Events)),
    ExpectedEvents = ActualEvents.

prerequisite_fail_off(_) ->
    {{1, false, {prerequisite_failed, [<<"keep-it-off">>]}}, Events} =
        ldclient_eval:flag_key_for_context(default, <<"prereqs-fail-off">>, #{key => <<"context123">>, kind => <<"user">>}, "foo"),
    ExpectedEvents = lists:sort([
        {<<"keep-it-off">>, feature_request, 1, false, null, off, <<"prereqs-fail-off">>},
        {<<"prereqs-fail-off">>, feature_request, 1, false, "foo", {prerequisite_failed, [<<"keep-it-off">>]}, null}
    ]),
    ActualEvents = lists:sort(extract_events(Events)),
    ExpectedEvents = ActualEvents.

prerequisite_fail_off_null(_) ->
    {{null, "foo", {prerequisite_failed, [<<"keep-it-off">>]}}, Events} =
        ldclient_eval:flag_key_for_context(default, <<"prereqs-fail-off-null">>, #{key => <<"context123">>, kind => <<"user">>}, "foo"),
    ExpectedEvents = lists:sort([
        {<<"keep-it-off">>, feature_request, 1, false, null, off, <<"prereqs-fail-off-null">>},
        {<<"prereqs-fail-off-null">>, feature_request, null, "foo", "foo", {prerequisite_failed, [<<"keep-it-off">>]}, null}
    ]),
    ActualEvents = lists:sort(extract_events(Events)),
    ExpectedEvents = ActualEvents.

prerequisite_off_null_off_variation(_) ->
    % Evaluate a flag whose prerequisite is off and has no off variation.
    {{1, false, {prerequisite_failed, [<<"keep-it-off-null-off-variation">>]}}, Events} =
        ldclient_eval:flag_key_for_context(another1, <<"prereqs-fail-off-null-off-variation">>,
            #{key => <<"context123">>, kind => <<"user">>}, "foo"),
    % The prerequisite event has a null value. It does not contain the default value of the dependent flag.
    ExpectedEvents = lists:sort([
        {<<"keep-it-off-null-off-variation">>, feature_request, null, null, null, off,
            <<"prereqs-fail-off-null-off-variation">>},
        {<<"prereqs-fail-off-null-off-variation">>, feature_request, 1, false, "foo",
            {prerequisite_failed, [<<"keep-it-off-null-off-variation">>]}, null}
    ]),
    ActualEvents = lists:sort(extract_events(Events)),
    ExpectedEvents = ActualEvents.

prerequisite_fail_variation(_) ->
    {{1, false, {prerequisite_failed, [<<"keep-it-on">>]}}, Events} =
        ldclient_eval:flag_key_for_context(default, <<"prereqs-fail-variation">>, #{key => <<"context123">>, kind => <<"user">>}, "foo"),
    ExpectedEvents = lists:sort([
        {<<"keep-it-on">>, feature_request, 0, true, null, fallthrough, <<"prereqs-fail-variation">>},
        {<<"keep-it-on-two">>, feature_request, 0, true, null, fallthrough, <<"keep-it-on">>},
        {<<"prereqs-fail-variation">>, feature_request, 1, false, "foo", {prerequisite_failed, [<<"keep-it-on">>]}, null}
    ]),
    ActualEvents = lists:sort(extract_events(Events)),
    ExpectedEvents = ActualEvents.

prerequisite_success(_) ->
    {{1, false, fallthrough}, Events} =
        ldclient_eval:flag_key_for_context(default, <<"prereqs-success">>, #{key => <<"context123">>, kind => <<"user">>}, "foo"),
    ExpectedEvents = lists:sort([
        {<<"prereqs-success">>, feature_request, 1, false, "foo", fallthrough, null},
        {<<"keep-it-on-another">>, feature_request, 0, true, null, fallthrough, <<"prereqs-success">>},
        {<<"keep-it-on">>, feature_request, 0, true, null, fallthrough, <<"prereqs-success">>},
        {<<"keep-it-on-two">>, feature_request, 0, true, null, fallthrough, <<"keep-it-on">>}
    ]),
    ActualEvents = lists:sort(extract_events(Events)),
    ExpectedEvents = ActualEvents.

target_context(_) ->
    {{0, true, target_match}, Events} =
        ldclient_eval:flag_key_for_context(default, <<"target-me">>, #{key => <<"context-33333">>, kind => <<"user">>}, "foo"),
    ExpectedEvents = lists:sort([
        {<<"target-me">>, feature_request, 0, true, "foo", target_match, null}
    ]),
    ActualEvents = lists:sort(extract_events(Events)),
    ExpectedEvents = ActualEvents.

target_context_another(_) ->
    % Same context, different instance, different target result
    {{1, false, target_match}, Events} =
        ldclient_eval:flag_key_for_context(another1, <<"target-me">>, #{key => <<"context-33333">>, kind => <<"user">>}, "foo"),
    ExpectedEvents = lists:sort([
        {<<"target-me">>, feature_request, 1, false, "foo", target_match, null}
    ]),
    ActualEvents = lists:sort(extract_events(Events)),
    ExpectedEvents = ActualEvents.

segment_included(_) ->
    ExpectedReason = {rule_match, 0, <<"ab4a9fb3-7e85-429f-8078-23aa70094540">>},
    {{1, false, ExpectedReason}, Events} =
        ldclient_eval:flag_key_for_context(default, <<"segment-me">>, #{key => <<"context-12345">>, kind => <<"user">>}, "foo"),
    ExpectedEvents = lists:sort([
        {<<"segment-me">>, feature_request, 1, false, "foo", ExpectedReason, null}
    ]),
    ActualEvents = lists:sort(extract_events(Events)),
    ExpectedEvents = ActualEvents.

segment_excluded_negated(_) ->
    ExpectedReason = {rule_match, 1, <<"489a185d-caaf-4db9-b192-e09e927d070c">>},
    {{1, false, ExpectedReason}, Events} =
        ldclient_eval:flag_key_for_context(default, <<"segment-me">>, #{key => <<"context-33333">>, kind => <<"user">>}, "foo"),
    ExpectedEvents = lists:sort([
        {<<"segment-me">>, feature_request, 1, false, "foo", ExpectedReason, null}
    ]),
    ActualEvents = lists:sort(extract_events(Events)),
    ExpectedEvents = ActualEvents.

segment_excluded_negated_noncontext(_) ->
    % This context isn't specified in a segment
    ExpectedReason = {rule_match, 1, <<"489a185d-caaf-4db9-b192-e09e927d070c">>},
    {{1, false, ExpectedReason}, Events} =
        ldclient_eval:flag_key_for_context(default, <<"segment-me">>, #{key => <<"context-99999">>, kind => <<"user">>}, "foo"),
    ExpectedEvents = lists:sort([
        {<<"segment-me">>, feature_request, 1, false, "foo", ExpectedReason, null}
    ]),
    ActualEvents = lists:sort(extract_events(Events)),
    ExpectedEvents = ActualEvents.

segment_excluded_another(_) ->
    % Same context, different instance, different segment result
    ExpectedReason = {rule_match, 1, <<"489a185d-caaf-4db9-b192-e09e927d070c">>},
    {{1, false, ExpectedReason}, Events} =
        ldclient_eval:flag_key_for_context(another1, <<"segment-me">>, #{key => <<"context-12345">>, kind => <<"user">>}, "foo"),
    ExpectedEvents = lists:sort([
        {<<"segment-me">>, feature_request, 1, false, "foo", ExpectedReason, null}
    ]),
    ActualEvents = lists:sort(extract_events(Events)),
    ExpectedEvents = ActualEvents.

rule_match_in(_) ->
    ExpectedReason = {rule_match, 0, <<"08b9b261-5df6-4881-892b-e25bdb28b6d3">>},
    {{0, <<"a">>, ExpectedReason}, Events} =
        ldclient_eval:flag_key_for_context(default, <<"rule-me">>, #{key => <<"context-key-match@example.com">>, kind => <<"user">>}, "foo"),
    ExpectedEvents = lists:sort([
        {<<"rule-me">>, feature_request, 0, <<"a">>, "foo", ExpectedReason, null}
    ]),
    ActualEvents = lists:sort(extract_events(Events)),
    ExpectedEvents = ActualEvents.

rule_match_ends_with(_) ->
    ExpectedReason = {rule_match, 1, <<"2fac50d0-d912-424a-831e-ab60ad0547b4">>},
    {{1, <<"b">>, ExpectedReason}, Events} =
        ldclient_eval:flag_key_for_context(default, <<"rule-me">>, #{key => <<"context-ends-with@example.com">>, kind => <<"user">>}, "foo"),
    ExpectedEvents = lists:sort([
        {<<"rule-me">>, feature_request, 1, <<"b">>, "foo", ExpectedReason, null}
    ]),
    ActualEvents = lists:sort(extract_events(Events)),
    ExpectedEvents = ActualEvents.

rule_match_ends_and_starts_with_order(_) ->
    ExpectedReason = {rule_match, 1, <<"2fac50d0-d912-424a-831e-ab60ad0547b4">>},
    {{1, <<"b">>, ExpectedReason}, Events} =
        ldclient_eval:flag_key_for_context(default, <<"rule-me">>, #{key => <<"context-starts-with@example.com">>, kind => <<"user">>}, "foo"),
    ExpectedEvents = lists:sort([
        {<<"rule-me">>, feature_request, 1, <<"b">>, "foo", ExpectedReason, null}
    ]),
    ActualEvents = lists:sort(extract_events(Events)),
    ExpectedEvents = ActualEvents.

rule_match_starts_with(_) ->
    ExpectedReason = {rule_match, 2, <<"e3b70ddf-a000-4649-93c5-ac0eaea675f8">>},
    {{2, <<"c">>, ExpectedReason}, Events} =
        ldclient_eval:flag_key_for_context(default, <<"rule-me">>, #{key => <<"context-starts-with@foo.com">>, kind => <<"user">>}, "foo"),
    ExpectedEvents = lists:sort([
        {<<"rule-me">>, feature_request, 2, <<"c">>, "foo", ExpectedReason, null}
    ]),
    ActualEvents = lists:sort(extract_events(Events)),
    ExpectedEvents = ActualEvents.

rule_match_regex(_) ->
    ExpectedReason = {rule_match, 3, <<"1d63c99a-3016-4778-bf1f-68d1fce5004e">>},
    {{3, <<"d">>, ExpectedReason}, Events} =
        ldclient_eval:flag_key_for_context(default, <<"rule-me">>, #{key => <<"context-regex-match@foo.com">>, kind => <<"user">>}, "foo"),
    ExpectedEvents = lists:sort([
        {<<"rule-me">>, feature_request, 3, <<"d">>, "foo", ExpectedReason, null}
    ]),
    ActualEvents = lists:sort(extract_events(Events)),
    ExpectedEvents = ActualEvents.

rule_match_contains(_) ->
    ExpectedReason = {rule_match, 4, <<"1f1dadfc-0e66-42e0-b479-979186d972ce">>},
    {{4, <<"e">>, ExpectedReason}, Events} =
        ldclient_eval:flag_key_for_context(default, <<"rule-me">>, #{key => <<"context-contains@foo.com">>, kind => <<"user">>}, "foo"),
    ExpectedEvents = lists:sort([
        {<<"rule-me">>, feature_request, 4, <<"e">>, "foo", ExpectedReason, null}
    ]),
    ActualEvents = lists:sort(extract_events(Events)),
    ExpectedEvents = ActualEvents.

rule_match_less_than(_) ->
    Context = #{
        key => <<"user-foo">>,
        kind => <<"user">>,
        attributes => #{<<"custom1">> => 30}
    },
    ExpectedReason = {rule_match, 5, <<"ca092500-1cb7-4b14-a11c-81b46ca19cae">>},
    {{5, <<"f">>, ExpectedReason}, Events} =
        ldclient_eval:flag_key_for_context(default, <<"rule-me">>, Context, "foo"),
    ExpectedEvents = lists:sort([
        {<<"rule-me">>, feature_request, 5, <<"f">>, "foo", ExpectedReason, null}
    ]),
    ActualEvents = lists:sort(extract_events(Events)),
    ExpectedEvents = ActualEvents.

rule_match_less_than_or_equal(_) ->
    Context = #{
        key => <<"user-foo">>,
        kind => <<"user">>,
        attributes => #{<<"custom1">> => 50}
    },
    ExpectedReason = {rule_match, 6, <<"d38e11f8-93d1-453e-8022-6d8ed7f106ea">>},
    {{6, <<"g">>, ExpectedReason}, Events} =
        ldclient_eval:flag_key_for_context(default, <<"rule-me">>, Context, "foo"),
    ExpectedEvents = lists:sort([
        {<<"rule-me">>, feature_request, 6, <<"g">>, "foo", ExpectedReason, null}
    ]),
    ActualEvents = lists:sort(extract_events(Events)),
    ExpectedEvents = ActualEvents.

rule_match_greater_than(_) ->
    Context = #{
        key => <<"user-foo">>,
        kind => <<"user">>,
        attributes => #{<<"custom2">> => 70}
    },
    ExpectedReason = {rule_match, 7, <<"a92a93c2-2004-482b-9e4a-38abe81d7050">>},
    {{7, <<"h">>, ExpectedReason}, Events} =
        ldclient_eval:flag_key_for_context(default, <<"rule-me">>, Context, "foo"),
    ExpectedEvents = lists:sort([
        {<<"rule-me">>, feature_request, 7, <<"h">>, "foo", ExpectedReason, null}
    ]),
    ActualEvents = lists:sort(extract_events(Events)),
    ExpectedEvents = ActualEvents.

rule_match_greater_than_or_equal(_) ->
    Context = #{
        key => <<"user-foo">>,
        kind => <<"user">>,
        attributes => #{<<"custom2">> => 50}
    },
    ExpectedReason = {rule_match, 8, <<"9158e01a-a70f-4924-8cf8-9401e2cf6c67">>},
    {{8, <<"i">>, ExpectedReason}, Events} =
        ldclient_eval:flag_key_for_context(default, <<"rule-me">>, Context, "foo"),
    ExpectedEvents = lists:sort([
        {<<"rule-me">>, feature_request, 8, <<"i">>, "foo", ExpectedReason, null}
    ]),
    ActualEvents = lists:sort(extract_events(Events)),
    ExpectedEvents = ActualEvents.

rule_match_before_int(_) ->
    Context = #{
        key => <<"user-foo">>,
        kind => <<"user">>,
        attributes => #{<<"beforeInt">> => 1451772244}

    },
    ExpectedReason = {rule_match, 9, <<"500633a7-2c82-4baf-8201-4892b68b31b4">>},
    {{9, <<"j">>, ExpectedReason}, Events} =
        ldclient_eval:flag_key_for_context(default, <<"rule-me">>, Context, "foo"),
    ExpectedEvents = lists:sort([
        {<<"rule-me">>, feature_request, 9, <<"j">>, "foo", ExpectedReason, null}
    ]),
    ActualEvents = lists:sort(extract_events(Events)),
    ExpectedEvents = ActualEvents.

rule_match_after_int(_) ->
    Context = #{
        key => <<"user-foo">>,
        kind => <<"user">>,
        attributes => #{<<"afterInt">> => 1451772246}
    },
    ExpectedReason = {rule_match, 10, <<"77473bea-d93f-4787-84d2-92cf08b35f2b">>},
    {{10, <<"k">>, ExpectedReason}, Events} =
        ldclient_eval:flag_key_for_context(default, <<"rule-me">>, Context, "foo"),
    ExpectedEvents = lists:sort([
        {<<"rule-me">>, feature_request, 10, <<"k">>, "foo", ExpectedReason, null}
    ]),
    ActualEvents = lists:sort(extract_events(Events)),
    ExpectedEvents = ActualEvents.

rule_match_semver_equal(_) ->
    Context = #{
        key => <<"user-foo">>,
        kind => <<"user">>,
        attributes => #{
            <<"version">> => <<"5.0.0">>
        }
    },
    ExpectedReason = {rule_match, 11, <<"9398cafc-0ab7-4d0d-8e01-6683cc4d17ec">>},
    {{11, <<"l">>, ExpectedReason}, Events} =
        ldclient_eval:flag_key_for_context(default, <<"rule-me">>, Context, "foo"),
    ExpectedEvents = lists:sort([
        {<<"rule-me">>, feature_request, 11, <<"l">>, "foo", ExpectedReason, null}
    ]),
    ActualEvents = lists:sort(extract_events(Events)),
    ExpectedEvents = ActualEvents.

rule_match_semver_greater_than(_) ->
    Context = #{
        key => <<"user-foo">>,
        kind => <<"user">>,
        attributes => #{
            <<"version">> => <<"5.1.0">>
        }
    },
    ExpectedReason = {rule_match, 12, <<"3570714f-d03b-4068-ab79-18f15c74382d">>},
    {{12, <<"m">>, ExpectedReason}, Events} =
        ldclient_eval:flag_key_for_context(default, <<"rule-me">>, Context, "foo"),
    ExpectedEvents = lists:sort([
        {<<"rule-me">>, feature_request, 12, <<"m">>, "foo", ExpectedReason, null}
    ]),
    ActualEvents = lists:sort(extract_events(Events)),
    ExpectedEvents = ActualEvents.

rule_match_semver_less_than(_) ->
    Context = #{
        key => <<"user-foo">>,
        kind => <<"user">>,
        attributes => #{
            <<"version">> => <<"4.0.0">>
        }
    },
    ExpectedReason = {rule_match, 13, <<"2c002923-2db0-4fcc-a95e-f3cb5b4bd13d">>},
    {{13, <<"n">>, ExpectedReason}, Events} =
        ldclient_eval:flag_key_for_context(default, <<"rule-me">>, Context, "foo"),
    ExpectedEvents = lists:sort([
        {<<"rule-me">>, feature_request, 13, <<"n">>, "foo", ExpectedReason, null}
    ]),
    ActualEvents = lists:sort(extract_events(Events)),
    ExpectedEvents = ActualEvents.

rule_match_before_date(_) ->
    Context = #{
        key => <<"user-foo">>,
        kind => <<"user">>,
        attributes => #{
            <<"beforeDate">> => <<"2018-01-01T11:59:59Z">>
        }
    },
    ExpectedReason = {rule_match, 14, <<"b6c5ceec-364d-4c23-a041-7865f4f136d3">>},
    {{14, <<"o">>, ExpectedReason}, Events} =
        ldclient_eval:flag_key_for_context(default, <<"rule-me">>, Context, "foo"),
    ExpectedEvents = lists:sort([
        {<<"rule-me">>, feature_request, 14, <<"o">>, "foo", ExpectedReason, null}
    ]),
    ActualEvents = lists:sort(extract_events(Events)),
    ExpectedEvents = ActualEvents.

rule_match_after_date(_) ->
    Context = #{
        key => <<"user-foo">>,
        kind => <<"user">>,
        attributes => #{
            <<"afterDate">> => <<"2018-01-01T12:00:01Z">>
        }
    },
    ExpectedReason = {rule_match, 15, <<"764c5346-6478-4d34-83e7-59c0afc7a15b">>},
    {{15, <<"p">>, ExpectedReason}, Events} =
        ldclient_eval:flag_key_for_context(default, <<"rule-me">>, Context, "foo"),
    ExpectedEvents = lists:sort([
        {<<"rule-me">>, feature_request, 15, <<"p">>, "foo", ExpectedReason, null}
    ]),
    ActualEvents = lists:sort(extract_events(Events)),
    ExpectedEvents = ActualEvents.

rule_nomatch_in_negated_null_attribute(_) ->
    ExpectedReason = fallthrough,
    {{0, <<"a">>, ExpectedReason}, Events} =
        ldclient_eval:flag_key_for_context(default, <<"rule-me">>, #{key => <<"no-match">>,  kind => <<"user">>}, "foo"),
    ExpectedEvents = lists:sort([
        {<<"rule-me">>, feature_request, 0, <<"a">>, "foo", ExpectedReason, null}
    ]),
    ActualEvents = lists:sort(extract_events(Events)),
    ExpectedEvents = ActualEvents.

fallthrough_rollout(_) ->
    ExpectedReason = fallthrough,
    {{4, <<"e">>, ExpectedReason}, Events} =
        ldclient_eval:flag_key_for_context(default, <<"roll-me">>, #{key => <<"user-foo">>,  kind => <<"user">>}, "foo"),
    ExpectedEvents = lists:sort([
        {<<"roll-me">>, feature_request, 4, <<"e">>, "foo", ExpectedReason, null}
    ]),
    ActualEvents = lists:sort(extract_events(Events)),
    ExpectedEvents = ActualEvents.

fallthrough_rollout_custom(_) ->
    ExpectedReason = fallthrough,
    Context = #{
        key => <<"user-foo">>,
        kind => <<"user">>,
        attributes => #{
            <<"customProp">> => <<"514343">>
        }
    },
    {{4, <<"e">>, ExpectedReason}, Events} =
        ldclient_eval:flag_key_for_context(default, <<"roll-me-custom">>, Context, "foo"),
    ExpectedEvents = lists:sort([
        {<<"roll-me-custom">>, feature_request, 4, <<"e">>, "foo", ExpectedReason, null}
    ]),
    ActualEvents = lists:sort(extract_events(Events)),
    ExpectedEvents = ActualEvents.

fallthrough_rollout_custom_integer(_) ->
    ExpectedReason = fallthrough,
    Context = #{
        key => <<"user-foo">>,
        kind => <<"user">>,
        attributes => #{
            <<"customProp">> => 514343
        }
    },
    {{4, <<"e">>, ExpectedReason}, Events} =
        ldclient_eval:flag_key_for_context(default, <<"roll-me-custom">>, Context, "foo"),
    ExpectedEvents = lists:sort([
        {<<"roll-me-custom">>, feature_request, 4, <<"e">>, "foo", ExpectedReason, null}
    ]),
    ActualEvents = lists:sort(extract_events(Events)),
    ExpectedEvents = ActualEvents.

fallthrough_rollout_custom_float(_) ->
    ExpectedReason = fallthrough,
    Context = #{
        key => <<"user-foo">>,
        kind => <<"user">>,
        attributes => #{
            <<"customProp">> => 514343.0
        }
    },
    {{4, <<"e">>, ExpectedReason}, Events} =
        ldclient_eval:flag_key_for_context(default, <<"roll-me-custom">>, Context, "foo"),
    ExpectedEvents = lists:sort([
        {<<"roll-me-custom">>, feature_request, 4, <<"e">>, "foo", ExpectedReason, null}
    ]),
    ActualEvents = lists:sort(extract_events(Events)),
    ExpectedEvents = ActualEvents.

fallthrough_rollout_custom_float_invalid(_) ->
    ExpectedReason = fallthrough,
    Context = #{
        key => <<"user-foo">>,
        kind => <<"user">>,
        attributes => #{
            <<"customProp">> => 514343.05
        }
    },
    {{0, <<"a">>, ExpectedReason}, Events} =
        ldclient_eval:flag_key_for_context(default, <<"roll-me-custom">>, Context, "foo"),
    ExpectedEvents = lists:sort([
        {<<"roll-me-custom">>, feature_request, 0, <<"a">>, "foo", ExpectedReason, null}
    ]),
    ActualEvents = lists:sort(extract_events(Events)),
    ExpectedEvents = ActualEvents.

fallthrough_rollout_invalid_last_variation(_) ->
    ExpectedReason = fallthrough,
    {{1, <<"b">>, ExpectedReason}, Events} =
        ldclient_eval:flag_key_for_context(default, <<"roll-me-invalid">>, #{key => <<"user-foo">>,  kind => <<"user">>}, "foo"),
    ExpectedEvents = lists:sort([
        {<<"roll-me-invalid">>, feature_request, 1, <<"b">>, "foo", ExpectedReason, null}
    ]),
    ActualEvents = lists:sort(extract_events(Events)),
    ExpectedEvents = ActualEvents.

variation_out_of_range(_) ->
    {{null, "foo", {error, malformed_flag}}, Events} =
        ldclient_eval:flag_key_for_context(default, <<"bad-variation">>, #{key => <<"some-context">>,  kind => <<"user">>}, "foo"),
    ExpectedEvents = lists:sort([
        {<<"bad-variation">>, feature_request, null, "foo", "foo", {error, malformed_flag}, null}
    ]),
    ActualEvents = lists:sort(extract_events(Events)),
    ExpectedEvents = ActualEvents.

extra_fields(_) ->
    ExpectedReason = {rule_match, 0, <<"ab4a9fb3-7e85-429f-8078-23aa70094540">>},
    {{1, false, ExpectedReason}, Events} =
        ldclient_eval:flag_key_for_context(default, <<"extra-fields">>, #{key => <<"context-12345">>, kind => <<"user">>}, "foo"),
    ExpectedEvents = lists:sort([
        {<<"extra-fields">>, feature_request, 1, false, "foo", ExpectedReason, null}
    ]),
    ActualEvents = lists:sort(extract_events(Events)),
    ExpectedEvents = ActualEvents.

missing_some_fields(_) ->
    ExpectedReason = fallthrough,
    {{0, true, ExpectedReason}, Events} =
        ldclient_eval:flag_key_for_context(default, <<"missing-some-fields">>, #{key => <<"context-msf">>, kind => <<"user">>}, "foo"),
    ExpectedEvents = lists:sort([
        {<<"missing-some-fields">>, feature_request, 0, true, "foo", ExpectedReason, null}
    ]),
    ActualEvents = lists:sort(extract_events(Events)),
    ExpectedEvents = ActualEvents.

missing_all_fields(_) ->
    ExpectedReason = off,
    {{null, "foo", ExpectedReason}, Events} =
        ldclient_eval:flag_key_for_context(default, <<"missing-all-fields">>, #{key => <<"context-maf">>, kind => <<"user">>}, "foo"),
    ExpectedEvents = lists:sort([
        {<<"missing-all-fields">>, feature_request, null, "foo", "foo", ExpectedReason, null}
    ]),
    ActualEvents = lists:sort(extract_events(Events)),
    ExpectedEvents = ActualEvents.

missing_rollout_for_rule(_) ->
    {{2,<<"FallthroughValue">>,fallthrough}, Events} = ldclient_eval:flag_key_for_context(default, <<"missing-rollout-for-rule">>, #{key => <<"context123">>, kind => <<"user">>}, "DefaultValue"),
    ExpectedEvents = lists:sort([{<<"missing-rollout-for-rule">>, feature_request, 2, <<"FallthroughValue">>, "DefaultValue", fallthrough, null}]),
    ActualEvents = lists:sort(extract_events(Events)),
    ExpectedEvents = ActualEvents.

missing_rollout_for_rule_match_rule(_) ->
    % For this test the context key matters because the rule matches keys containing "maybe".
    {{null, "DefaultValue", {error, malformed_flag}}, Events} = ldclient_eval:flag_key_for_context(default, <<"missing-rollout-for-rule">>, #{key => <<"key1Maybe">>, kind => <<"user">>}, "DefaultValue"),
    ExpectedEvents = lists:sort([{<<"missing-rollout-for-rule">>, feature_request, null, "DefaultValue", "DefaultValue", {error, malformed_flag}, null}]),
    ActualEvents = lists:sort(extract_events(Events)),
    ExpectedEvents = ActualEvents.

fallthrough_no_rollout_or_variation(_) ->
    {{null, "DefaultValue", {error, malformed_flag}}, Events} = ldclient_eval:flag_key_for_context(default, <<"fallthrough-no-rollout-or-variation">>, #{key => <<"context123">>, kind => <<"user">>}, "DefaultValue"),
    ExpectedEvents = lists:sort([{<<"fallthrough-no-rollout-or-variation">>, feature_request, null, "DefaultValue", "DefaultValue", {error, malformed_flag}, null}]),
    ActualEvents = lists:sort(extract_events(Events)),
    ExpectedEvents = ActualEvents.

fallthrough_rollout_in_experiment(_) ->
    ExpectedReason = {fallthrough, in_experiment},
    {{0, <<"a">>, ExpectedReason}, Events} =
        ldclient_eval:flag_key_for_context(default, <<"experiment-traffic-allocation-v2">>, #{key => <<"userKeyA">>, kind => <<"user">>}, "foo"),
    ExpectedEvents = lists:sort([
        {<<"experiment-traffic-allocation-v2">>, feature_request, 0, <<"a">>, "foo", ExpectedReason, null, true, true}
    ]),
    ActualEvents = lists:sort(extract_events(Events, true)),
    ExpectedEvents = ActualEvents.

fallthrough_rollout_not_in_experiment(_) ->
    ExpectedReason = fallthrough,
    {{1, <<"b">>, ExpectedReason}, Events} =
        ldclient_eval:flag_key_for_context(default, <<"experiment-traffic-allocation-v2">>, #{key => <<"userKeyB">>, kind => <<"user">>}, "foo"),
    ExpectedEvents = lists:sort([
        {<<"experiment-traffic-allocation-v2">>, feature_request, 1, <<"b">>, "foo", ExpectedReason, null, false, false}
    ]),
    ActualEvents = lists:sort(extract_events(Events, true)),
    ExpectedEvents = ActualEvents.

rule_match_rollout_in_experiment(_) ->
    ExpectedReason = {rule_match, 0, <<"ab4a9fb3-7e85-429f-8078-23aa70094540">>, in_experiment},
    {{0, <<"a">>, ExpectedReason}, Events} =
        ldclient_eval:flag_key_for_context(default, <<"experiment-traffic-allocation-v2-rules">>, #{key => <<"userKeyA">>, kind => <<"user">>}, "foo"),
    ExpectedEvents = lists:sort([
        {<<"experiment-traffic-allocation-v2-rules">>, feature_request, 0, <<"a">>, "foo", ExpectedReason, null, true, true}
    ]),
    ActualEvents = lists:sort(extract_events(Events, true)),
    ExpectedEvents = ActualEvents.

rule_match_rollout_not_in_experiment(_) ->
    ExpectedReason = {rule_match, 0, <<"ab4a9fb3-7e85-429f-8078-23aa70094540">>},
    {{1, <<"b">>, ExpectedReason}, Events} =
        ldclient_eval:flag_key_for_context(default, <<"experiment-traffic-allocation-v2-rules">>, #{key => <<"userKeyB">>, kind => <<"user">>}, "foo"),
    ExpectedEvents = lists:sort([
        {<<"experiment-traffic-allocation-v2-rules">>, feature_request, 1, <<"b">>, "foo", ExpectedReason, null, true, false}
    ]),
    ActualEvents = lists:sort(extract_events(Events, true)),
    ExpectedEvents = ActualEvents.

all_flags_state(_) ->
    #{<<"$flagsState">> :=
        #{<<"bad-variation">> :=
        #{<<"trackEvents">> := true,<<"version">> := 5},
        <<"experiment-traffic-allocation-v2">> :=
            #{<<"reason">> :=
                    #{kind := <<"FALLTHROUGH">>,inExperiment := true},
                <<"trackReason">> := true,<<"variation">> := 0,
                <<"version">> := 5},
        <<"experiment-traffic-allocation-v2-rules">> :=
            #{<<"trackEvents">> := true,<<"variation">> := 0,
                <<"version">> := 1},
        <<"extra-fields">> :=
            #{<<"trackEvents">> := true,<<"variation">> := 0,
                <<"version">> := 5},
        <<"fallthrough-no-rollout-or-variation">> :=
            #{<<"trackEvents">> := true,<<"version">> := 7243},
        <<"keep-it-off">> :=
            #{<<"trackEvents">> := true,<<"variation">> := 1,
                <<"version">> := 5},
        <<"keep-it-off-null-off-variation">> :=
            #{<<"trackEvents">> := true,<<"version">> := 5},
        <<"keep-it-on">> :=
            #{<<"prerequisites">> := [<<"keep-it-on-two">>],
                <<"trackEvents">> := true,<<"variation">> := 0,
                <<"version">> := 5},
        <<"keep-it-on-another">> :=
            #{<<"trackEvents">> := true,<<"variation">> := 0,
                <<"version">> := 5},
        <<"keep-it-on-two">> :=
            #{<<"trackEvents">> := true,<<"variation">> := 0,
                <<"version">> := 5},
        <<"missing-all-fields">> := #{<<"version">> := 0},
        <<"missing-rollout-for-rule">> :=
            #{<<"trackEvents">> := true,<<"variation">> := 2,
                <<"version">> := 4243},
        <<"missing-some-fields">> :=
            #{<<"variation">> := 0,<<"version">> := 0},
        <<"prereqs-fail-off">> :=
            #{<<"trackEvents">> := true,<<"variation">> := 1,
                <<"version">> := 245},
        <<"prereqs-fail-off-null">> :=
            #{<<"trackEvents">> := true,<<"version">> := 2},
        <<"prereqs-fail-variation">> :=
            #{<<"prerequisites">> := [<<"keep-it-on">>],
                <<"trackEvents">> := true,<<"variation">> := 1,
                <<"version">> := 245},
        <<"prereqs-success">> :=
            #{<<"prerequisites">> :=
                    [<<"keep-it-on">>,<<"keep-it-on-another">>],
                <<"trackEvents">> := true,<<"variation">> := 1,
                <<"version">> := 24},
        <<"roll-me">> :=
            #{<<"trackEvents">> := true,<<"variation">> := 4,
                <<"version">> := 5},
        <<"roll-me-custom">> :=
            #{<<"trackEvents">> := true,<<"variation">> := 0,
                <<"version">> := 5},
        <<"roll-me-invalid">> :=
            #{<<"trackEvents">> := true,<<"variation">> := 1,
                <<"version">> := 5},
        <<"rule-me">> :=
            #{<<"trackEvents">> := true,<<"variation">> := 0,
                <<"version">> := 5},
        <<"segment-me">> :=
            #{<<"trackEvents">> := true,<<"variation">> := 1,
                <<"version">> := 5},
        <<"target-me">> :=
            #{<<"trackEvents">> := true,<<"variation">> := 0,
                <<"version">> := 5}
    },
    <<"$valid">> := true,
    <<"bad-variation">> := null,
    <<"experiment-traffic-allocation-v2">> := <<"a">>,
    <<"experiment-traffic-allocation-v2-rules">> := <<"a">>,
    <<"extra-fields">> := true,
    <<"fallthrough-no-rollout-or-variation">> := null,
    <<"keep-it-off">> := false,
    <<"keep-it-off-null-off-variation">> := null,
    <<"keep-it-on">> := true,
    <<"keep-it-on-another">> := true,
    <<"keep-it-on-two">> := true,
    <<"missing-all-fields">> := null,
    <<"missing-rollout-for-rule">> := <<"FallthroughValue">>,
    <<"missing-some-fields">> := true,
    <<"prereqs-fail-off">> := false,
    <<"prereqs-fail-off-null">> := null,
    <<"prereqs-fail-variation">> := false,
    <<"prereqs-success">> := false,
    <<"roll-me">> := <<"e">>,
    <<"roll-me-custom">> := <<"a">>,
    <<"roll-me-invalid">> := <<"b">>,
    <<"rule-me">> := <<"a">>,<<"segment-me">> := false,
    <<"target-me">> := true} = ldclient_eval:all_flags_state(#{key => <<"userKeyA">>, kind => <<"user">>}, #{with_reasons => false}, default).

all_flags_state_with_reason(_) ->
    #{<<"$flagsState">> :=
        #{<<"bad-variation">> :=
            #{<<"reason">> :=
                #{errorKind := <<"MALFORMED_FLAG">>,
                    kind := <<"ERROR">>},
                <<"trackEvents">> := true,
                <<"version">> := 5},
        <<"experiment-traffic-allocation-v2">> :=
            #{<<"reason">> :=
                #{inExperiment := true,
                    kind := <<"FALLTHROUGH">>},
                <<"variation">> := 0,
                <<"version">> := 5},
        <<"experiment-traffic-allocation-v2-rules">> :=
            #{<<"reason">> :=
                #{inExperiment := true,
                kind := <<"RULE_MATCH">>,
                ruleId :=
                <<"ab4a9fb3-7e85-429f-8078-23aa70094540">>,
                ruleIndex := 0},
            <<"trackEvents">> := true,
            <<"variation">> := 0,
            <<"version">> := 1},
        <<"extra-fields">> :=
            #{<<"reason">> := #{kind := <<"FALLTHROUGH">>},
            <<"trackEvents">> := true,
            <<"variation">> := 0,
            <<"version">> := 5},
        <<"fallthrough-no-rollout-or-variation">> :=
            #{<<"reason">> :=
            #{errorKind := <<"MALFORMED_FLAG">>,
            kind := <<"ERROR">>},
            <<"trackEvents">> := true,
            <<"version">> := 7243},
        <<"keep-it-off">> :=
            #{<<"reason">> := #{kind := <<"OFF">>},
            <<"trackEvents">> := true,
            <<"variation">> := 1,
            <<"version">> := 5},
        <<"keep-it-off-null-off-variation">> :=
            #{<<"reason">> := #{kind := <<"OFF">>},
            <<"trackEvents">> := true,
            <<"version">> := 5},
        <<"keep-it-on">> :=
            #{<<"reason">> := #{kind := <<"FALLTHROUGH">>},
            <<"trackEvents">> := true,
            <<"variation">> := 0,
            <<"version">> := 5},
        <<"keep-it-on-another">> :=
            #{<<"reason">> := #{kind := <<"FALLTHROUGH">>},
            <<"trackEvents">> := true,
            <<"variation">> := 0,
            <<"version">> := 5},
        <<"keep-it-on-two">> :=
            #{<<"reason">> := #{kind := <<"FALLTHROUGH">>},
            <<"trackEvents">> := true,
            <<"variation">> := 0,
            <<"version">> := 5},
        <<"missing-all-fields">> :=
            #{<<"reason">> := #{kind := <<"OFF">>},
                <<"version">> := 0},
        <<"missing-rollout-for-rule">> :=
            #{<<"reason">> := #{kind := <<"FALLTHROUGH">>},
            <<"trackEvents">> := true,
            <<"variation">> := 2,
                <<"version">> := 4243},
        <<"missing-some-fields">> :=
            #{<<"variation">> := 0,
            <<"version">> := 0},
        <<"prereqs-fail-off">> :=
            #{<<"reason">> :=
            #{kind := <<"PREREQUISITE_FAILED">>,
                prerequisiteKey := <<"keep-it-off">>},
            <<"trackEvents">> := true,
            <<"variation">> := 1,
            <<"version">> := 245},
        <<"prereqs-fail-off-null">> :=
            #{<<"reason">> :=
                #{kind := <<"PREREQUISITE_FAILED">>,
                    prerequisiteKey := <<"keep-it-off">>},
            <<"trackEvents">> := true,
            <<"version">> := 2},
        <<"prereqs-fail-variation">> :=
            #{<<"reason">> :=
            #{kind := <<"PREREQUISITE_FAILED">>,
                prerequisiteKey := <<"keep-it-on">>},
                <<"trackEvents">> := true,
                <<"variation">> := 1,
                <<"version">> := 245},
        <<"prereqs-success">> :=
            #{<<"reason">> := #{kind := <<"FALLTHROUGH">>},
                <<"trackEvents">> := true,
                <<"variation">> := 1,
                <<"version">> := 24},
        <<"roll-me">> :=
            #{<<"reason">> := #{kind := <<"FALLTHROUGH">>},
            <<"trackEvents">> := true,
            <<"variation">> := 4,
            <<"version">> := 5},
        <<"roll-me-custom">> :=
            #{<<"reason">> := #{kind := <<"FALLTHROUGH">>},
            <<"trackEvents">> := true,
            <<"variation">> := 0,
            <<"version">> := 5},
        <<"roll-me-invalid">> :=
            #{<<"reason">> := #{kind := <<"FALLTHROUGH">>},
            <<"trackEvents">> := true,
            <<"variation">> := 1,
            <<"version">> := 5},
        <<"rule-me">> :=
            #{<<"reason">> := #{kind := <<"FALLTHROUGH">>},
            <<"trackEvents">> := true,
            <<"variation">> := 0,
            <<"version">> := 5},
        <<"segment-me">> :=
            #{<<"reason">> :=
                #{kind := <<"RULE_MATCH">>,
                    ruleId :=
                    <<"489a185d-caaf-4db9-b192-e09e927d070c">>,
                    ruleIndex := 1},
            <<"trackEvents">> := true,
            <<"variation">> := 1,
            <<"version">> := 5},
        <<"target-me">> :=
            #{<<"reason">> := #{kind := <<"FALLTHROUGH">>},
            <<"trackEvents">> := true,
            <<"variation">> := 0,
            <<"version">> := 5}
        },
        <<"$valid">> := true,
        <<"bad-variation">> := null,
        <<"experiment-traffic-allocation-v2">> := <<"a">>,
        <<"experiment-traffic-allocation-v2-rules">> := <<"a">>,
        <<"extra-fields">> := true,
        <<"fallthrough-no-rollout-or-variation">> := null,
        <<"keep-it-off">> := false,
        <<"keep-it-off-null-off-variation">> := null,
        <<"keep-it-on">> := true,
        <<"keep-it-on-another">> := true,
        <<"keep-it-on-two">> := true,
        <<"missing-all-fields">> := null,
        <<"missing-rollout-for-rule">> := <<"FallthroughValue">>,
        <<"missing-some-fields">> := true,
        <<"prereqs-fail-off">> := false,
        <<"prereqs-fail-off-null">> := null,
        <<"prereqs-fail-variation">> := false,
        <<"prereqs-success">> := false,
        <<"roll-me">> := <<"e">>,
        <<"roll-me-custom">> := <<"a">>,
        <<"roll-me-invalid">> := <<"b">>,
        <<"rule-me">> := <<"a">>,
        <<"segment-me">> := false,
        <<"target-me">> := true
    } = ldclient_eval:all_flags_state(#{key => <<"userKeyA">>, kind => <<"user">>}, #{with_reasons => true}, default).

all_flags_state_offline(_) ->
    #{
        <<"$flagsState">> := #{},
        <<"$valid">> := false
    } = ldclient_eval:all_flags_state(#{key => <<"userKeyA">>, kind => <<"user">>}, #{with_reasons => true}, offline).

  all_flags_state_client_side_only(_) ->
    #{<<"$flagsState">> :=
    #{<<"fallthrough-no-rollout-or-variation">> :=
        #{<<"trackEvents">> := true,<<"version">> := 7243},
    <<"missing-rollout-for-rule">> :=
        #{<<"trackEvents">> := true,<<"variation">> := 2,
            <<"version">> := 4243},
    <<"prereqs-fail-off">> :=
        #{<<"trackEvents">> := true,<<"variation">> := 1,
            <<"version">> := 245},
    <<"prereqs-fail-off-null">> :=
        #{<<"trackEvents">> := true,<<"version">> := 2},
    <<"prereqs-fail-variation">> :=
        #{<<"prerequisites">> := [<<"keep-it-on">>],
            <<"trackEvents">> := true,<<"variation">> := 1,
            <<"version">> := 245},
    <<"prereqs-success">> :=
        #{<<"prerequisites">> :=
                [<<"keep-it-on">>,<<"keep-it-on-another">>],
            <<"trackEvents">> := true,<<"variation">> := 1,
            <<"version">> := 24}},
    <<"$valid">> := true,
    <<"fallthrough-no-rollout-or-variation">> := null,
    <<"missing-rollout-for-rule">> := <<"FallthroughValue">>,
    <<"prereqs-fail-off">> := false,
    <<"prereqs-fail-off-null">> := null,
    <<"prereqs-fail-variation">> := false,
    <<"prereqs-success">> := false} = ldclient_eval:all_flags_state(#{key => <<"userKeyA">>, kind => <<"user">>}, #{with_reasons => false, client_side_only => true}, default).

malformed_clause(_) ->
    ok = ldclient_update_stream_server:process_event(#{event => <<"put">>, data => <<"
    {
        \"path\": \"/\",
        \"data\": {
            \"flags\": {
                \"malformed-clause\": {
                    \"key\": \"malformed-clause\",
                    \"variations\": [
                        true,
                        false
                    ],
                    \"fallthrough\": {
                        \"variation\": 0
                    },
                    \"offVariation\": 1,
                    \"on\": true,
                    \"salt\": \"d0888ec8341e45fdgf5bc10b47b033bb\",
                    \"rules\": [
                    {
                        \"clauses\": [
                            {
                                \"attribute\": \"/~5key\",
                                \"negate\": false,
                                \"op\": \"in\",
                                \"values\": [
                                    \"context-key-match@example.com\"
                                ],
                                \"contextKind\": \"user\"
                            }
                        ],
                        \"id\": \"08b9b261-5df6-4881-892b-689bdf28b6d3\",
                        \"trackEvents\": false,
                        \"variation\": 1
                    }]
                }
            },
            \"segments\":  {}
        }
    }
    ">>}, ldclient_storage_ets, malformed_flags),
    {{null, "foo", {error, malformed_flag}}, [#{context := #{key := <<"some-context">>,kind := <<"user">>},
        data :=
        #{debug := false,debugEventsUntilDate := null,
            default := "foo",
            eval_reason := {error,malformed_flag},
            include_reason := false,key := <<"malformed-clause">>,
            prereq_of := null,trackEvents := false,value := "foo",
            variation := null,version := 0},
        type := feature_request}]} =
        ldclient_eval:flag_key_for_context(
            malformed_flags,
            <<"malformed-clause">>,
            #{key => <<"some-context">>, kind => <<"user">>},
            "foo"
        ).

malformed_rollout(_) ->
    ok = ldclient_update_stream_server:process_event(#{event => <<"put">>, data => <<"
    {
        \"path\": \"/\",
        \"data\": {
            \"flags\": {
                \"malformed-rollout\": {
                    \"key\": \"malformed-rollout\",
                    \"variations\": [
                        true,
                        false
                    ],
                    \"fallthrough\": {
                        \"variation\": 0
                    },
                    \"offVariation\": 1,
                    \"on\": true,
                    \"salt\": \"d0888ec8341e45fdgf5bc10b47b033bb\",
                    \"rules\": [
                    {
                        \"clauses\": [
                            {
                                \"attribute\": \"key\",
                                \"negate\": false,
                                \"op\": \"in\",
                                \"values\": [
                                    \"some-context\"
                                ],
                                \"contextKind\": \"user\"
                            }
                        ],
                        \"id\": \"08b9b261-5df6-4881-892b-689bdf28b6d3\",
                        \"trackEvents\": false,
                        \"rollout\": {
                            \"weight\": 100000,
                            \"bucketBy\": \"//\",
                            \"rolloutContextKind\": \"user\",
                            \"id\": \"id\"
                        }
                    }]
                }
            },
            \"segments\":  {}
        }
    }
    ">>}, ldclient_storage_ets, malformed_flags),
    {{null, "foo", {error, malformed_flag}}, [#{context := #{key := <<"some-context">>,kind := <<"user">>},
        data :=
        #{debug := false,debugEventsUntilDate := null,
            default := "foo",
            eval_reason := {error,malformed_flag},
            include_reason := false,key := <<"malformed-rollout">>,
            prereq_of := null,trackEvents := false,value := "foo",
            variation := null,version := 0},
        type := feature_request}]} =
        ldclient_eval:flag_key_for_context(
            malformed_flags,
            <<"malformed-rollout">>,
            #{key => <<"some-context">>, kind => <<"user">>},
            "foo"
        ).

malformed_segment_rollout(_) ->
    ok = ldclient_update_stream_server:process_event(#{event => <<"put">>, data => <<"
    {
        \"path\": \"/\",
        \"data\": {
            \"flags\": {
                \"malformed-rollout\": {
                    \"key\": \"malformed-rollout\",
                    \"variations\": [
                        true,
                        false
                    ],
                    \"fallthrough\": {
                        \"variation\": 0
                    },
                    \"offVariation\": 1,
                    \"on\": true,
                    \"salt\": \"d0888ec8341e45fdgf5bc10b47b033bb\",
                    \"rules\": [
                    {
                        \"clauses\": [
                            {
                                \"negate\": false,
                                \"op\": \"segmentMatch\",
                                \"values\": [
                                    \"bad-segment\"
                                ],
                                \"contextKind\": \"user\"
                            }
                        ],
                        \"id\": \"08b9b261-5df6-4881-892b-689bdf28b6d3\",
                        \"trackEvents\": false,
                        \"variation\": 1
                    }]
                }
            },
            \"segments\":  {
                \"bad-segment\": {
                  \"key\": \"test\",
                  \"rules\": [
                    {
                      \"clauses\": [{
                        \"attribute\": \"key\",
                        \"op\": \"in\",
                        \"values\": [\"some-context\"]
                      }],
                      \"weight\": 100000,
                      \"bucketBy\": \"//\",
                      \"rolloutContextKind\": \"user\",
                      \"id\": \"id\"
                    }
                  ],
                  \"version\": 1
                }
            }
        }
    }
    ">>}, ldclient_storage_ets, malformed_flags),
    {{null, "foo", {error, malformed_flag}}, [#{context := #{key := <<"some-context">>,kind := <<"user">>},
        data :=
        #{debug := false,debugEventsUntilDate := null,
            default := "foo",
            eval_reason := {error,malformed_flag},
            include_reason := false,key := <<"malformed-rollout">>,
            prereq_of := null,trackEvents := false,value := "foo",
            variation := null,version := 0},
        type := feature_request}]} =
        ldclient_eval:flag_key_for_context(
            malformed_flags,
            <<"malformed-rollout">>,
            #{key => <<"some-context">>, kind => <<"user">>},
            "foo"
        ).

detects_circular_reference(_) ->
    {{null,"foo",{error,malformed_flag}}, Events} = ldclient_eval:flag_key_for_context(another1, <<"circular-reference-flag">>, #{key => <<"context123">>, kind => <<"user">>}, "foo"),
    ExpectedEvents = lists:sort([{<<"circular-reference-flag">>,feature_request,null,"foo","foo", {error,malformed_flag}, null}]),
    ActualEvents = lists:sort(extract_events(Events)),
    ExpectedEvents = ActualEvents.

no_events_for_invalid_context(_) ->
    {{null,"foo",{error,user_not_specified}}, []} =
        ldclient_eval:flag_key_for_context(default, <<"keep-it-off">>, #{}, "foo").

reserved_attribute_names_return_default_without_events(_) ->
    %% These names belong to context fields. In the attributes map they would
    %% make the event output disagree with the evaluation.
    Names = [<<"key">>, <<"kind">>, <<"anonymous">>, <<"name">>, <<"private_attributes">>, <<"_meta">>,
        key, kind, anonymous, name, private_attributes, '_meta'],
    Contexts = lists:flatmap(fun(Name) ->
        Attributes = #{Name => <<"attribute-value">>},
        [
            #{kind => <<"user">>, key => <<"user-key">>, attributes => Attributes},
            #{
                kind => <<"multi">>,
                <<"user">> => #{key => <<"user-key">>},
                <<"org">> => #{key => <<"org-key">>, attributes => Attributes}
            }
        ]
    end, Names),
    lists:foreach(fun(Context) ->
        lists:foreach(fun(FlagKey) ->
            {{null, "foo", {error, user_not_specified}}, []} =
                ldclient_eval:flag_key_for_context(default, FlagKey, Context, "foo")
        end, [<<"keep-it-off">>, <<"flag-that-does-not-exist">>, <<"keep-it-deleted">>]),
        "foo" = ldclient:variation(<<"keep-it-off">>, Context, "foo"),
        {null, "foo", {error, user_not_specified}} = ldclient:variation_detail(<<"keep-it-off">>, Context, "foo")
    end, Contexts).

reserved_names_in_nested_attributes_are_evaluated(_) ->
    Address = #{<<"key">> => <<"address-key">>, <<"kind">> => <<"home">>, <<"name">> => <<"Home">>},
    Context = #{kind => <<"user">>, key => <<"user-key">>, attributes => #{<<"address">> => Address}},
    {{1, false, off}, [#{type := feature_request, context := Context}]} =
        ldclient_eval:flag_key_for_context(default, <<"keep-it-off">>, Context, "foo"),
    MultiContext = #{
        kind => <<"multi">>,
        <<"user">> => #{key => <<"user-key">>},
        <<"org">> => #{key => <<"org-key">>, attributes => #{<<"address">> => Address}}
    },
    {{1, false, off}, [#{type := feature_request, context := MultiContext}]} =
        ldclient_eval:flag_key_for_context(default, <<"keep-it-off">>, MultiContext, "foo").

unknown_flag_with_invalid_context(_) ->
    %% The unknown-flag and deleted-flag paths used to create an event carrying
    %% the invalid context. The event server derives a key from every context
    %% it sees and crashed on these, taking the buffered events and the summary
    %% with it.
    InvalidContexts = [
        #{kind => <<"org">>},                              % no key
        #{kind => 123, key => <<"a">>},                    % kind not a binary
        #{kind => <<"org">>, key => 42},                   % key not a binary
        #{kind => <<"multi">>, <<"org">> => 42},           % part not a map
        #{}
    ],
    lists:foreach(fun(Context) ->
        lists:foreach(fun(FlagKey) ->
            {{null, "foo", {error, user_not_specified}}, []} =
                ldclient_eval:flag_key_for_context(default, FlagKey, Context, "foo")
        end, [<<"flag-that-does-not-exist">>, <<"keep-it-deleted">>, <<"keep-it-off">>])
    end, InvalidContexts).

exception_with_invalid_context_sends_no_event(_) ->
    %% An exception while evaluating (here: the feature store failing, as it
    %% does after the store has been lost) is reported as an unknown-flag event.
    %% That event must not be created for an invalid context either.
    ServerName = list_to_atom("ldclient_event_server_" ++ atom_to_list(default)),
    Pid = whereis(ServerName),
    meck:new(ldclient_storage_ets, [passthrough]),
    try
        meck:expect(ldclient_storage_ets, get, fun
            (default, features, <<"boom">>) -> error(simulated_store_failure);
            (Tag, Bucket, Key) -> meck:passthrough([Tag, Bucket, Key])
        end),
        %% A valid context keeps the existing behaviour: default value, the
        %% exception reason, and an event describing the failed evaluation.
        {{null, "foo", {error, exception}}, [#{type := feature_request}]} =
            ldclient_eval:flag_key_for_context(default, <<"boom">>, #{kind => <<"user">>, key => <<"ok">>}, "foo"),
        {{null, "foo", {error, user_not_specified}}, []} =
            ldclient_eval:flag_key_for_context(default, <<"boom">>, #{kind => <<"org">>, key => 42}, "foo"),
        "foo" = ldclient:variation(<<"boom">>, #{kind => <<"org">>}, "foo"),
        _ = sys:get_state(Pid),
        Pid = whereis(ServerName),
        true = is_process_alive(Pid)
    after
        meck:unload(ldclient_storage_ets)
    end.

invalid_context_does_not_crash_the_event_server(_) ->
    ServerName = list_to_atom("ldclient_event_server_" ++ atom_to_list(default)),
    Pid = whereis(ServerName),
    true = is_pid(Pid),
    "foo" = ldclient:variation(<<"flag-that-does-not-exist">>, #{kind => <<"org">>, key => 42}, "foo"),
    "foo" = ldclient:variation(<<"flag-that-does-not-exist">>, #{kind => <<"org">>}, "foo"),
    {null, "foo", {error, user_not_specified}} =
        ldclient:variation_detail(<<"keep-it-off">>, #{kind => 123, key => <<"a">>}, "foo"),
    %% A synchronous call drains anything the evaluations may have sent.
    _ = sys:get_state(Pid),
    Pid = whereis(ServerName),
    true = is_process_alive(Pid),
    %% The pipeline still works for a valid context afterwards.
    false = ldclient:variation(<<"keep-it-off">>, #{kind => <<"user">>, key => <<"still-fine">>}, true),
    _ = sys:get_state(Pid),
    Pid = whereis(ServerName).

map_without_kind_is_an_invalid_context(_) ->
    %% A valid context with the same key gets the off variation of this flag.
    {{1, false, off}, [_]} =
        ldclient_eval:flag_key_for_context(default, <<"keep-it-off">>, ldclient_context:new(<<"no-kind">>), "foo"),
    lists:foreach(fun(Map) ->
        {{null, "foo", {error, user_not_specified}}, []} =
            ldclient_eval:flag_key_for_context(default, <<"keep-it-off">>, Map, "foo"),
        "foo" = ldclient:variation(<<"keep-it-off">>, Map, "foo"),
        {null, "foo", {error, user_not_specified}} = ldclient:variation_detail(<<"keep-it-off">>, Map, "foo")
    end, maps_without_kind_and_contexts_from_them()).

%% For an invalid context, all_flags_state evaluates no flags. The state from
%% all_flags_state/3 is not valid and has no flags. all_flags_state/1,2
%% return no flag values.
all_flags_state_with_invalid_context_is_invalid(_) ->
    %% A valid context with the same key gets flag values.
    ValidContext = ldclient_context:new(<<"no-kind">>),
    #{flag_values := ValidValues} = ldclient:all_flags_state(ValidContext),
    true = lists:any(fun(Value) -> Value =/= null end, maps:values(ValidValues)),
    #{<<"$valid">> := true} = ValidState =
        ldclient:all_flags_state(ValidContext, #{with_reasons => true}, default),
    true = lists:any(fun(Value) -> Value =/= null end, maps:values(flag_values(ValidState))),
    InvalidState = #{<<"$valid">> => false, <<"$flagsState">> => #{}},
    NoFlagValues = #{flag_values => #{}},
    lists:foreach(fun(Context) ->
        {InvalidState, Context} =
            {ldclient_eval:all_flags_state(Context, #{with_reasons => false}, default), Context},
        {InvalidState, Context} =
            {ldclient:all_flags_state(Context, #{with_reasons => true}, default), Context},
        {InvalidState, Context} =
            {ldclient:all_flags_state(Context, #{with_reasons => false, client_side_only => true}, default), Context},
        {NoFlagValues, Context} = {ldclient_eval:all_flags_eval(Context, default), Context},
        {NoFlagValues, Context} = {ldclient:all_flags_state(Context), Context},
        {NoFlagValues, Context} = {ldclient:all_flags_state(Context, default), Context}
    end, invalid_contexts()).
