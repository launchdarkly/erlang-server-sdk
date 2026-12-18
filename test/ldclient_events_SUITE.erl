-module(ldclient_events_SUITE).

-include_lib("common_test/include/ct.hrl").

%% ct functions
-export([all/0]).
-export([init_per_suite/1]).
-export([end_per_suite/1]).
-export([init_per_testcase/2]).
-export([end_per_testcase/2]).

%% Tests
-export([
    add_flag_eval_events_flush_with_track/1,
    add_flag_eval_events_flush_with_track_no_reasons/1,
    add_flag_eval_events_flush_with_track_experimentation_rule/1,
    add_flag_eval_events_flush_with_track_experimentation_fallthrough/1,
    add_flag_eval_events_flush_no_track/1,
    add_flag_eval_events_with_debug/1,
    add_flag_eval_events_with_debug_track_events/1,
    add_identify_events/1,
    add_custom_events/1,
    add_custom_events_redacts_anonymous_context/1,
    reserved_attribute_names_send_no_events/1,
    reserved_names_in_nested_attributes_reach_events/1,
    new_from_map_contexts_report_top_level_fields/1,
    auto_flush/1,
    exceed_capacity/1,
    fail_and_retry/1,
    payload_id_differs/1,
    add_flag_eval_events_flush_in_experiment_fallthrough/1,
    add_flag_eval_events_flush_in_experiment_rule_match/1,
    map_without_kind_creates_no_events/1,
    empty_key_creates_no_events/1,
    name_that_is_not_a_string_creates_no_events/1,
    string_names_reach_events_and_null_names_are_left_out/1,
    null_nil_and_undefined_names_are_left_out_of_identify_events/1,
    null_nil_and_undefined_names_are_left_out_of_feature_events/1
]).

%%====================================================================
%% ct functions
%%====================================================================

all() ->
    [
        add_flag_eval_events_flush_with_track,
        add_flag_eval_events_flush_with_track_no_reasons,
        add_flag_eval_events_flush_with_track_experimentation_rule,
        add_flag_eval_events_flush_with_track_experimentation_fallthrough,
        add_flag_eval_events_flush_no_track,
        add_flag_eval_events_with_debug,
        add_identify_events,
        add_custom_events,
        add_custom_events_redacts_anonymous_context,
        reserved_attribute_names_send_no_events,
        reserved_names_in_nested_attributes_reach_events,
        new_from_map_contexts_report_top_level_fields,
        auto_flush,
        exceed_capacity,
        fail_and_retry,
        payload_id_differs,
        add_flag_eval_events_flush_in_experiment_fallthrough,
        add_flag_eval_events_flush_in_experiment_rule_match,
        map_without_kind_creates_no_events,
        empty_key_creates_no_events,
        name_that_is_not_a_string_creates_no_events,
        string_names_reach_events_and_null_names_are_left_out,
        null_nil_and_undefined_names_are_left_out_of_identify_events,
        null_nil_and_undefined_names_are_left_out_of_feature_events
    ].

init_per_suite(Config) ->
    {ok, _} = application:ensure_all_started(ldclient),
    ok = ldclient_events_dispatcher_mock:install(#{
        default => ldclient_event_dispatch_test,
        another1 => ldclient_event_dispatch_test,
        failer => ldclient_event_dispatch_test
    }),
    Options = #{
        stream => false,
        polling_update_requestor => ldclient_update_requestor_test
    },
    ldclient:start_instance("", Options),
    Another1Options = Options#{
        events_capacity => 2,
        events_flush_interval => 1000
    },
    ldclient:start_instance("", another1, Another1Options),
    ldclient:start_instance("sdk-key-events-fail", failer, Another1Options),
    Config.

end_per_suite(_) ->
    ok = application:stop(ldclient),
    ok = ldclient_events_dispatcher_mock:uninstall().

init_per_testcase(_, Config) ->
    Config.

end_per_testcase(_, Config) ->
    Config.

%%====================================================================
%% Helpers
%%====================================================================

get_simple_flag_track() ->
    #{
        <<"clientSide">> => false,
        <<"debugEventsUntilDate">> => null,
        <<"deleted">> => false,
        <<"fallthrough">> => #{<<"variation">> => 0},
        <<"key">> => <<"abc">>,
        <<"offVariation">> => 1,
        <<"on">> => true,
        <<"prerequisites">> => [],
        <<"rules">> => [],
        <<"salt">> => <<"d0888ec5921e45c7af5bc10b47b033ba">>,
        <<"sel">> => <<"8b4d79c59adb4df492ebea0bf65dfd4c">>,
        <<"targets">> => [],
        <<"trackEvents">> => true,
        <<"trackEventsFallthrough">> => false,
        <<"variations">> => [true,false],
        <<"version">> => 5
    }.

get_simple_flag_no_track() ->
    #{
        <<"clientSide">> => false,
        <<"debugEventsUntilDate">> => null,
        <<"deleted">> => false,
        <<"fallthrough">> => #{<<"variation">> => 0},
        <<"key">> => <<"abc">>,
        <<"offVariation">> => 1,
        <<"on">> => true,
        <<"prerequisites">> => [],
        <<"rules">> => [],
        <<"salt">> => <<"d0888ec5921e45c7af5bc10b47b033ba">>,
        <<"sel">> => <<"8b4d79c59adb4df492ebea0bf65dfd4c">>,
        <<"targets">> => [],
        <<"trackEvents">> => false,
        <<"trackEventsFallthrough">> => false,
        <<"variations">> => [true,false],
        <<"version">> => 5
    }.

get_simple_flag_experimentation_rule() ->
    #{
        <<"clientSide">> => false,
        <<"debugEventsUntilDate">> => null,
        <<"deleted">> => false,
        <<"fallthrough">> => #{<<"variation">> => 0},
        <<"key">> => <<"abc">>,
        <<"offVariation">> => 1,
        <<"on">> => true,
        <<"prerequisites">> => [],
        <<"rules">> => [#{
            <<"clauses">> => [],
            <<"id">> => <<"12345">>,
            <<"variation">> => 0,
            <<"trackEvents">> => true
        }],
        <<"salt">> => <<"d0888ec5921e45c7af5bc10b47b033ba">>,
        <<"sel">> => <<"8b4d79c59adb4df492ebea0bf65dfd4c">>,
        <<"targets">> => [],
        <<"trackEvents">> => false,
        <<"trackEventsFallthrough">> => false,
        <<"variations">> => [true,false],
        <<"version">> => 5
    }.

get_simple_flag_experimentation_fallthrough() ->
    #{
        <<"clientSide">> => false,
        <<"debugEventsUntilDate">> => null,
        <<"deleted">> => false,
        <<"fallthrough">> => #{<<"variation">> => 0},
        <<"key">> => <<"abc">>,
        <<"offVariation">> => 1,
        <<"on">> => true,
        <<"prerequisites">> => [],
        <<"rules">> => [],
        <<"salt">> => <<"d0888ec5921e45c7af5bc10b47b033ba">>,
        <<"sel">> => <<"8b4d79c59adb4df492ebea0bf65dfd4c">>,
        <<"targets">> => [],
        <<"trackEvents">> => false,
        <<"trackEventsFallthrough">> => true,
        <<"variations">> => [true,false],
        <<"version">> => 5
    }.

get_simple_flag_experiment_allocation_v2_fallthrough() ->
    #{
        <<"clientSide">> => false,
        <<"debugEventsUntilDate">> => null,
        <<"deleted">> => false,
        <<"fallthrough">> => #{<<"rollout">> => #{
            <<"kind">> => <<"experiment">>,
            <<"seed">>  => 61,
            <<"variations">> => [
                #{
                    <<"variation">> => 0,
                    <<"weight">> => 10000
                }
            ]
        }},
        <<"key">> => <<"abc">>,
        <<"offVariation">> => 1,
        <<"on">> => true,
        <<"prerequisites">> => [],
        <<"rules">> => [],
        <<"salt">> => <<"d0888ec5921e45c7af5bc10b47b033ba">>,
        <<"sel">> => <<"8b4d79c59adb4df492ebea0bf65dfd4c">>,
        <<"targets">> => [],
        <<"trackEvents">> => false,
        <<"trackEventsFallthrough">> => false,
        <<"variations">> => [true,false],
        <<"version">> => 5
    }.

get_simple_flag_experiment_allocation_v2_rule() ->
    #{
        <<"clientSide">> => false,
        <<"debugEventsUntilDate">> => null,
        <<"deleted">> => false,
        <<"fallthrough">> => #{<<"variation">> => 0},
        <<"key">> => <<"abc">>,
        <<"offVariation">> => 1,
        <<"on">> => true,
        <<"prerequisites">> => [],
        <<"rules">> => [#{
            <<"clauses">> => [],
            <<"id">> => <<"12345">>,
            <<"variation">> => 0,
            <<"trackEvents">> => false,
            <<"rollout">> => #{
                <<"kind">> => <<"experiment">>,
                <<"seed">>  => 61,
                <<"variations">> => [
                    #{
                        <<"variation">> => 0,
                        <<"weight">> => 10000
                    }
                ]
            }
        }],
        <<"salt">> => <<"d0888ec5921e45c7af5bc10b47b033ba">>,
        <<"sel">> => <<"8b4d79c59adb4df492ebea0bf65dfd4c">>,
        <<"targets">> => [],
        <<"trackEvents">> => false,
        <<"trackEventsFallthrough">> => true,
        <<"variations">> => [true,false],
        <<"version">> => 5
    }.

get_simple_flag_debug(TrackEvents) ->
    % Now + 30 secs
    DebugDate = erlang:system_time(milli_seconds) + 30000,
    #{
        <<"clientSide">> => false,
        <<"debugEventsUntilDate">> => DebugDate,
        <<"deleted">> => false,
        <<"fallthrough">> => #{<<"variation">> => 0},
        <<"key">> => <<"abc">>,
        <<"offVariation">> => 1,
        <<"on">> => true,
        <<"prerequisites">> => [],
        <<"rules">> => [],
        <<"salt">> => <<"d0888ec5921e45c7af5bc10b47b033ba">>,
        <<"sel">> => <<"8b4d79c59adb4df492ebea0bf65dfd4c">>,
        <<"targets">> => [],
        <<"trackEvents">> => TrackEvents,
        <<"trackEventsFallthrough">> => false,
        <<"variations">> => [true,false],
        <<"version">> => 5
    }.

send_await_events(Events, Options) ->
    send_await_events(Events, Options, default).

send_await_events(Events, Options, Tag) ->
    register_event_forwarding_process(),
    IncludeReasons = maps:get(include_reasons, Options, false),
    Flush = maps:get(flush, Options, false),
    [ok = ldclient_event_server:add_event(Tag, E, #{include_reasons => IncludeReasons}) || E <- Events],
    ok = if Flush -> ldclient_event_server:flush(Tag); true -> ok end,
    receive_events().

await_events() ->
    register_event_forwarding_process(),
    receive_events().

receive_events() ->
    {Ok, ActualEventsBin, PayloadId} = receive
        {EventsReceived, PayloadIdReceived} ->
            {ok, EventsReceived, PayloadIdReceived}
        after 2000 ->
            {error, <<>>, <<>>}
    end,
    ok = Ok,
    true = is_binary(ActualEventsBin),
    true = is_binary(PayloadId),
    true = uuid:is_v4(PayloadId),
    ActualEvents = jsx:decode(ActualEventsBin, [return_maps]),
    true = is_list(ActualEvents),
    {ActualEvents, PayloadId}.

register_event_forwarding_process() ->
    TestPid = self(),
    ErPid = spawn(fun() -> receive ErEvents -> TestPid ! ErEvents end end),
    true = register(ldclient_test_events, ErPid).

%% A user context with first and last name attributes.
tester_context(Key) ->
    ldclient_context:set(<<"firstName">>, <<"Tester">>,
        ldclient_context:set(<<"lastName">>, <<"Testerson">>,
            ldclient_context:new(Key))).


%%====================================================================
%% Tests
%%====================================================================

add_flag_eval_events_flush_with_track(_) ->
    FlagBin = get_simple_flag_track(),
    Flag = ldclient_flag:new(FlagBin),
    Event = ldclient_event:new_flag_eval(
        5,
        <<"variation-value-5">>,
        <<"default-value">>,
        tester_context(<<"12345-track">>),
        target_match,
        Flag
    ),
    Events = [Event],
    {ActualEvents, _} = send_await_events(Events, #{flush => true, include_reasons => true}),
    [
        #{
            <<"features">> := #{
                <<"abc">> := #{
                    <<"counters">> := [
                        #{
                            <<"count">> := 1,
                            <<"value">> := <<"variation-value-5">>,
                            <<"variation">> := 5,
                            <<"version">> := 5
                        }
                    ],
                    <<"default">> := <<"default-value">>
                }
            },
            <<"kind">> := <<"summary">>,
            <<"startDate">> := _,
            <<"endDate">> := _
        },
        #{
            <<"kind">> := <<"index">>,
            <<"context">> :=
                #{
                    <<"firstName">> := <<"Tester">>,
                    <<"key">> := <<"12345-track">>,
                    <<"kind">> := <<"user">>,
                    <<"lastName">> := <<"Testerson">>
                },
            <<"creationDate">> := _
        },
        #{
            <<"kind">> := <<"feature">>,
            <<"key">> := <<"abc">>,
            <<"default">> := <<"default-value">>,
            <<"reason">> := #{<<"kind">> := <<"TARGET_MATCH">>},
            <<"value">> := <<"variation-value-5">>,
            <<"variation">> := 5,
            <<"version">> := 5,
            <<"creationDate">> := _,
            <<"context">> :=
                #{
                    <<"firstName">> := <<"Tester">>,
                    <<"key">> := <<"12345-track">>,
                    <<"kind">> := <<"user">>,
                    <<"lastName">> := <<"Testerson">>
                }
        }
    ] = ActualEvents.

add_flag_eval_events_flush_with_track_no_reasons(_) ->
    FlagBin = get_simple_flag_track(),
    Flag = ldclient_flag:new(FlagBin),
    Event = ldclient_event:new_flag_eval(
        5,
        <<"variation-value-5">>,
        <<"default-value">>,
        tester_context(<<"12345-track-no-reasons">>),
        target_match,
        Flag
    ),
    Events = [Event],
    {ActualEvents, _} = send_await_events(Events, #{flush => true, include_reasons => false}),
    [
        #{
            <<"features">> := #{
                <<"abc">> := #{
                    <<"counters">> := [
                        #{
                            <<"count">> := 1,
                            <<"value">> := <<"variation-value-5">>,
                            <<"variation">> := 5,
                            <<"version">> := 5
                        }
                    ],
                    <<"default">> := <<"default-value">>
                }
            },
            <<"kind">> := <<"summary">>,
            <<"startDate">> := _,
            <<"endDate">> := _
        },
        #{
            <<"kind">> := <<"index">>,
            <<"context">> :=
            #{
                <<"firstName">> := <<"Tester">>,
                <<"key">> := <<"12345-track-no-reasons">>,
                <<"kind">> := <<"user">>,
                <<"lastName">> := <<"Testerson">>
            },
            <<"creationDate">> := _
        },
        #{
            <<"kind">> := <<"feature">>,
            <<"key">> := <<"abc">>,
            <<"default">> := <<"default-value">>,
            <<"value">> := <<"variation-value-5">>,
            <<"variation">> := 5,
            <<"version">> := 5,
            <<"creationDate">> := _,
            <<"context">> :=
            #{
                <<"firstName">> := <<"Tester">>,
                <<"key">> := <<"12345-track-no-reasons">>,
                <<"kind">> := <<"user">>,
                <<"lastName">> := <<"Testerson">>
            }
        }
    ] = ActualEvents.

add_flag_eval_events_flush_with_track_experimentation_rule(_) ->
    FlagBin = get_simple_flag_experimentation_rule(),
    Flag = ldclient_flag:new(FlagBin),
    Event = ldclient_event:new_flag_eval(
        5,
        <<"variation-value-5">>,
        <<"default-value">>,
        tester_context(<<"12345-track-experimentation-rule">>),
        {rule_match, 0, <<"12345">>},
        Flag
    ),
    Events = [Event],
    {ActualEvents, _} = send_await_events(Events, #{flush => true, include_reasons => false}),
    [
        #{
            <<"features">> := #{
                <<"abc">> := #{
                    <<"counters">> := [
                        #{
                            <<"count">> := 1,
                            <<"value">> := <<"variation-value-5">>,
                            <<"variation">> := 5,
                            <<"version">> := 5
                        }
                    ],
                    <<"default">> := <<"default-value">>
                }
            },
            <<"kind">> := <<"summary">>,
            <<"startDate">> := _,
            <<"endDate">> := _
        },
        #{
            <<"kind">> := <<"index">>,
            <<"context">> :=
            #{
                <<"firstName">> := <<"Tester">>,
                <<"key">> := <<"12345-track-experimentation-rule">>,
                <<"kind">> := <<"user">>,
                <<"lastName">> := <<"Testerson">>
            },
            <<"creationDate">> := _
        },
        #{
            <<"kind">> := <<"feature">>,
            <<"key">> := <<"abc">>,
            <<"default">> := <<"default-value">>,
            <<"reason">> := #{<<"kind">> := <<"RULE_MATCH">>, <<"ruleId">> := <<"12345">>, <<"ruleIndex">> := 0},
            <<"value">> := <<"variation-value-5">>,
            <<"variation">> := 5,
            <<"version">> := 5,
            <<"creationDate">> := _,
            <<"context">> :=
            #{
                <<"firstName">> := <<"Tester">>,
                <<"key">> := <<"12345-track-experimentation-rule">>,
                <<"kind">> := <<"user">>,
                <<"lastName">> := <<"Testerson">>
            }
        }
    ] = ActualEvents.

add_flag_eval_events_flush_with_track_experimentation_fallthrough(_) ->
    FlagBin = get_simple_flag_experimentation_fallthrough(),
    Flag = ldclient_flag:new(FlagBin),
    Event = ldclient_event:new_flag_eval(
        5,
        <<"variation-value-5">>,
        <<"default-value">>,
        tester_context(<<"12345-track-experimentation-fallthrough">>),
        fallthrough,
        Flag
    ),
    Events = [Event],
    {ActualEvents, _} = send_await_events(Events, #{flush => true, include_reasons => false}),
    [
        #{
            <<"features">> := #{
                <<"abc">> := #{
                    <<"counters">> := [
                        #{
                            <<"count">> := 1,
                            <<"value">> := <<"variation-value-5">>,
                            <<"variation">> := 5,
                            <<"version">> := 5
                        }
                    ],
                    <<"default">> := <<"default-value">>
                }
            },
            <<"kind">> := <<"summary">>,
            <<"startDate">> := _,
            <<"endDate">> := _
        },
        #{
            <<"kind">> := <<"index">>,
            <<"context">> :=
            #{
                <<"firstName">> := <<"Tester">>,
                <<"key">> := <<"12345-track-experimentation-fallthrough">>,
                <<"kind">> := <<"user">>,
                <<"lastName">> := <<"Testerson">>
            },
            <<"creationDate">> := _
        },
        #{
            <<"kind">> := <<"feature">>,
            <<"key">> := <<"abc">>,
            <<"default">> := <<"default-value">>,
            <<"reason">> := #{<<"kind">> := <<"FALLTHROUGH">>},
            <<"value">> := <<"variation-value-5">>,
            <<"variation">> := 5,
            <<"version">> := 5,
            <<"creationDate">> := _,
            <<"context">> :=
            #{
                <<"firstName">> := <<"Tester">>,
                <<"key">> := <<"12345-track-experimentation-fallthrough">>,
                <<"kind">> := <<"user">>,
                <<"lastName">> := <<"Testerson">>
            }
        }
    ] = ActualEvents.

add_flag_eval_events_flush_no_track(_) ->
    FlagBin = get_simple_flag_no_track(),
    Flag = ldclient_flag:new(FlagBin),
    Event = ldclient_event:new_flag_eval(
        5,
        <<"variation-value-5">>,
        <<"default-value">>,
        tester_context(<<"12345-no-track">>),
        target_match,
        Flag
    ),
    Events = [Event],
    {ActualEvents, _} = send_await_events(Events, #{flush => true, include_reasons => true}),
    [
        #{
            <<"features">> := #{
                <<"abc">> := #{
                    <<"counters">> := [
                        #{
                            <<"count">> := 1,
                            <<"value">> := <<"variation-value-5">>,
                            <<"variation">> := 5,
                            <<"version">> := 5
                        }
                    ],
                    <<"default">> := <<"default-value">>
                }
            },
            <<"kind">> := <<"summary">>,
            <<"startDate">> := _,
            <<"endDate">> := _
        },
        #{
            <<"kind">> := <<"index">>,
            <<"context">> :=
            #{
                <<"firstName">> := <<"Tester">>,
                <<"key">> := <<"12345-no-track">>,
                <<"kind">> := <<"user">>,
                <<"lastName">> := <<"Testerson">>
            },
            <<"creationDate">> := _
        }
    ] = ActualEvents,
    % Evaluate flag for same user
    Event2 = ldclient_event:new_flag_eval(
        5,
        <<"variation-value-5">>,
        <<"default-value">>,
        tester_context(<<"12345-no-track">>),
        target_match,
        Flag
    ),
    Events2 = [Event2],
    {ActualEvents2, _} = send_await_events(Events2, #{flush => true}),
    % No index event this time: the context was already noticed by the seen-context cache
    [
        #{
            <<"features">> := #{
                <<"abc">> := #{
                    <<"counters">> := [
                        #{
                            <<"count">> := 1,
                            <<"value">> := <<"variation-value-5">>,
                            <<"variation">> := 5,
                            <<"version">> := 5
                        }
                    ],
                    <<"default">> := <<"default-value">>
                }
            },
            <<"kind">> := <<"summary">>,
            <<"startDate">> := _,
            <<"endDate">> := _
        }
    ] = ActualEvents2.

add_flag_eval_events_with_debug(_) ->
    FlagBin = get_simple_flag_debug(false),
    Flag = ldclient_flag:new(FlagBin),
    Event = ldclient_event:new_flag_eval(
        5,
        <<"variation-value-5">>,
        <<"default-value">>,
        tester_context(<<"12345-debug">>),
        target_match,
        Flag
    ),
    Events = [Event],
    {ActualEvents, _} = send_await_events(Events, #{flush => true}),
    [
        #{
            <<"features">> := #{
                <<"abc">> := #{
                    <<"counters">> := [
                        #{
                            <<"count">> := 1,
                            <<"value">> := <<"variation-value-5">>,
                            <<"variation">> := 5,
                            <<"version">> := 5
                        }
                    ],
                    <<"default">> := <<"default-value">>
                }
            },
            <<"kind">> := <<"summary">>,
            <<"startDate">> := _,
            <<"endDate">> := _
        },
        #{
            <<"kind">> := <<"index">>,
            <<"context">> :=
            #{
                <<"firstName">> := <<"Tester">>,
                <<"key">> := <<"12345-debug">>,
                <<"kind">> := <<"user">>,
                <<"lastName">> := <<"Testerson">>
            },
            <<"creationDate">> := _
        },
        #{
            <<"kind">> := <<"debug">>,
            <<"key">> := <<"abc">>,
            <<"default">> := <<"default-value">>,
            % The reason should only be included with trackEvents (flag or rule), or if with_reason is specified.
            %<<"reason">> := #{<<"kind">> := <<"TARGET_MATCH">>},
            <<"value">> := <<"variation-value-5">>,
            <<"variation">> := 5,
            <<"version">> := 5,
            <<"creationDate">> := _,
            <<"context">> :=
            #{
                <<"firstName">> := <<"Tester">>,
                <<"key">> := <<"12345-debug">>,
                <<"kind">> := <<"user">>,
                <<"lastName">> := <<"Testerson">>
            }
        }
    ] = ActualEvents.

add_flag_eval_events_with_debug_track_events(_) ->
    FlagBin = get_simple_flag_debug(true),
    Flag = ldclient_flag:new(FlagBin),
    Event = ldclient_event:new_flag_eval(
        5,
        <<"variation-value-5">>,
        <<"default-value">>,
        tester_context(<<"12345-debug">>),
        target_match,
        Flag
    ),
    Events = [Event],
    {ActualEvents, _} = send_await_events(Events, #{flush => true}),
    [
        #{
            <<"features">> := #{
                <<"abc">> := #{
                    <<"counters">> := [
                        #{
                            <<"count">> := 1,
                            <<"value">> := <<"variation-value-5">>,
                            <<"variation">> := 5,
                            <<"version">> := 5
                        }
                    ],
                    <<"default">> := <<"default-value">>
                }
            },
            <<"kind">> := <<"summary">>,
            <<"startDate">> := _,
            <<"endDate">> := _
        },
        #{
            <<"kind">> := <<"index">>,
            <<"context">> :=
            #{
                <<"firstName">> := <<"Tester">>,
                <<"key">> := <<"12345-debug">>,
                <<"kind">> := <<"user">>,
                <<"lastName">> := <<"Testerson">>
            },
            <<"creationDate">> := _
        },
        #{
            <<"kind">> := <<"debug">>,
            <<"key">> := <<"abc">>,
            <<"default">> := <<"default-value">>,
            <<"reason">> := #{<<"kind">> := <<"TARGET_MATCH">>},
            <<"value">> := <<"variation-value-5">>,
            <<"variation">> := 5,
            <<"version">> := 5,
            <<"creationDate">> := _,
            <<"contextKeys">> := #{<<"user">> := <<"12345-debug">>}
        }
    ] = ActualEvents.

add_identify_events(_) ->
    Event1 = ldclient_event:new_identify(tester_context(<<"12345">>)),
    Event2 = ldclient_event:new_identify(tester_context(<<"abcde">>)),
    Events = [Event1, Event2],
    {ActualEvents, _} = send_await_events(Events, #{flush => true}),
    [
        #{
            <<"kind">> := <<"identify">>,
            <<"context">> :=
            #{
                <<"firstName">> := <<"Tester">>,
                <<"key">> := <<"12345">>,
                <<"kind">> := <<"user">>,
                <<"lastName">> := <<"Testerson">>
            },
            <<"creationDate">> := _
        },
        #{
            <<"kind">> := <<"identify">>,
            <<"context">> :=
            #{
                <<"firstName">> := <<"Tester">>,
                <<"key">> := <<"abcde">>,
                <<"kind">> := <<"user">>,
                <<"lastName">> := <<"Testerson">>
            },
            <<"creationDate">> := _
        }
    ] = ActualEvents.

add_custom_events(_) ->
    Event1 = ldclient_event:new_custom(<<"event-foo">>,
        tester_context(<<"123456">>)
        , #{k1 => <<"v1">>}),
    Event2 = ldclient_event:new_custom(<<"event-bar">>,
        tester_context(<<"abcdef">>)
        , #{k2 => <<"v2">>}),
    Event3 = ldclient_event:new_custom(<<"event-baz">>,
        tester_context(<<"987656">>)
        , #{k3 => <<"v3">>}, 123),
    Events = [Event1, Event2, Event3],
    {ActualEvents, _} = send_await_events(Events, #{flush => true}),
    [
        #{
            <<"kind">> := <<"index">>,
            <<"context">> := #{<<"key">> := <<"123456">>, <<"kind">> := <<"user">>, <<"firstName">> := <<"Tester">>, <<"lastName">> := <<"Testerson">>},
            <<"creationDate">> := _
        },
        #{
            <<"key">> := <<"event-foo">>,
            <<"kind">> := <<"custom">>,
            <<"context">> := #{<<"key">> := <<"123456">>, <<"kind">> := <<"user">>, <<"firstName">> := <<"Tester">>, <<"lastName">> := <<"Testerson">>},
            <<"data">> := #{<<"k1">> := <<"v1">>},
            <<"creationDate">> := _
        },
        #{
            <<"kind">> := <<"index">>,
            <<"context">> := #{<<"key">> := <<"abcdef">>, <<"kind">> := <<"user">>, <<"firstName">> := <<"Tester">>, <<"lastName">> := <<"Testerson">>},
            <<"creationDate">> := _
        },
        #{
            <<"key">> := <<"event-bar">>,
            <<"kind">> := <<"custom">>,
            <<"context">> := #{<<"key">> := <<"abcdef">>, <<"kind">> := <<"user">>, <<"firstName">> := <<"Tester">>, <<"lastName">> := <<"Testerson">>},
            <<"data">> := #{<<"k2">> := <<"v2">>},
            <<"creationDate">> := _
        },
        #{
            <<"kind">> := <<"index">>,
            <<"context">> := #{<<"key">> := <<"987656">>, <<"kind">> := <<"user">>, <<"firstName">> := <<"Tester">>, <<"lastName">> := <<"Testerson">>},
            <<"creationDate">> := _
        },
        #{
            <<"key">> := <<"event-baz">>,
            <<"kind">> := <<"custom">>,
            <<"context">> := #{<<"key">> := <<"987656">>, <<"kind">> := <<"user">>, <<"firstName">> := <<"Tester">>, <<"lastName">> := <<"Testerson">>},
            <<"data">> := #{<<"k3">> := <<"v3">>},
            <<"metricValue">> := 123,
            <<"creationDate">> := _
        }
    ] = ActualEvents.

add_custom_events_redacts_anonymous_context(_) ->
    %% Single-kind anonymous context: every optional attribute (built-in name and
    %% custom attributes) must be redacted from the custom event context.
    AnonContext =
        ldclient_context:set(name, <<"the-name">>,
        ldclient_context:set(anonymous, true,
        ldclient_context:set(<<"user">>, <<"setup">>, <<"a-setup">>,
            ldclient_context:new(<<"anon-key">>, <<"user">>)))),
    Event1 = ldclient_event:new_custom(<<"event-anon">>, AnonContext, #{k1 => <<"v1">>}),
    %% Multi-kind context: only the anonymous kind (user) is redacted; the
    %% non-anonymous kind (org) is left intact.
    MultiContext = ldclient_context:new_multi_from([
        ldclient_context:set(<<"user">>, <<"setup">>, <<"a-setup">>,
            ldclient_context:set(anonymous, true,
                ldclient_context:new(<<"user-key">>, <<"user">>))),
        ldclient_context:set(<<"org">>, <<"orgAttr">>, <<"orgValue">>,
            ldclient_context:new(<<"org-key">>, <<"org">>))
    ]),
    Event2 = ldclient_event:new_custom(<<"event-multi">>, MultiContext, #{k2 => <<"v2">>}),
    {ActualEvents, _} = send_await_events([Event1, Event2], #{flush => true}),
    [
        #{<<"kind">> := <<"index">>, <<"creationDate">> := _},
        #{
            <<"key">> := <<"event-anon">>,
            <<"kind">> := <<"custom">>,
            <<"data">> := #{<<"k1">> := <<"v1">>},
            <<"context">> := #{
                <<"key">> := <<"anon-key">>,
                <<"kind">> := <<"user">>,
                <<"anonymous">> := true,
                <<"_meta">> := #{<<"redactedAttributes">> := Redacted1}
            } = SingleContext,
            <<"creationDate">> := _
        },
        #{<<"kind">> := <<"index">>, <<"creationDate">> := _},
        #{
            <<"key">> := <<"event-multi">>,
            <<"kind">> := <<"custom">>,
            <<"data">> := #{<<"k2">> := <<"v2">>},
            <<"context">> := #{
                <<"kind">> := <<"multi">>,
                <<"user">> := #{
                    <<"key">> := <<"user-key">>,
                    <<"anonymous">> := true,
                    <<"_meta">> := #{<<"redactedAttributes">> := Redacted2}
                } = MultiUserContext,
                <<"org">> := #{
                    <<"key">> := <<"org-key">>,
                    <<"orgAttr">> := <<"orgValue">>
                } = MultiOrgContext
            },
            <<"creationDate">> := _
        }
    ] = ActualEvents,
    %% Single-kind: name + setup redacted, and nothing else remains besides
    %% key/kind/anonymous/_meta.
    [<<"name">>, <<"setup">>] = lists:sort(Redacted1),
    4 = map_size(SingleContext),
    %% Multi-kind anonymous user kind: only setup redacted; key/anonymous/_meta remain.
    [<<"setup">>] = lists:sort(Redacted2),
    3 = map_size(MultiUserContext),
    %% Multi-kind non-anonymous org kind is untouched (no _meta, attribute intact).
    2 = map_size(MultiOrgContext).

reserved_attribute_names_send_no_events(_) ->
    %% In the attributes map, these names would replace the context fields in
    %% the event output. Contexts that use them are not valid, so identify,
    %% track and track_metric send nothing for them.
    Names = [<<"key">>, <<"kind">>, <<"anonymous">>, <<"name">>, <<"private_attributes">>, <<"_meta">>,
        key, kind, anonymous, name, private_attributes, '_meta'],
    register_event_forwarding_process(),
    lists:foreach(fun(Name) ->
        Attributes = #{Name => <<"attribute-value">>},
        Single = #{kind => <<"user">>, key => <<"user-key">>, attributes => Attributes},
        Multi = #{
            kind => <<"multi">>,
            <<"user">> => #{key => <<"user-key">>},
            <<"org">> => #{key => <<"org-key">>, attributes => Attributes}
        },
        lists:foreach(fun(Context) ->
            ok = ldclient:identify(Context),
            ok = ldclient:track(<<"event-key">>, Context, #{}),
            ok = ldclient:track_metric(<<"event-key">>, Context, #{}, 1)
        end, [Single, Multi])
    end, Names),
    %% The valid identify shows that the payload holds only the events that were sent.
    ok = ldclient:identify(ldclient_context:new(<<"valid-key">>)),
    ok = ldclient_event_server:flush(default),
    {[
        #{
            <<"kind">> := <<"identify">>,
            <<"context">> := #{<<"key">> := <<"valid-key">>, <<"kind">> := <<"user">>}
        }
    ], _} = receive_events().

reserved_names_in_nested_attributes_reach_events(_) ->
    Address = #{<<"key">> => <<"address-key">>, <<"kind">> => <<"home">>, <<"name">> => <<"Home">>},
    Context = #{
        kind => <<"user">>,
        key => <<"user-key-nested">>,
        attributes => #{<<"address">> => Address}
    },
    register_event_forwarding_process(),
    ok = ldclient:identify(Context),
    ok = ldclient_event_server:flush(default),
    {[
        #{
            <<"kind">> := <<"identify">>,
            <<"context">> := #{
                <<"key">> := <<"user-key-nested">>,
                <<"kind">> := <<"user">>,
                <<"address">> := Address
            } = EventContext
        }
    ], _} = receive_events(),
    3 = map_size(EventContext).

%% new_from_map/1 drops the reserved names from the attributes map, so the events report the top-level fields.
new_from_map_contexts_report_top_level_fields(_) ->
    %% Each value differs from the top-level field.
    BinaryNames = [
        {<<"key">>, <<"attribute-key">>},
        {<<"kind">>, <<"attribute-kind">>},
        {<<"anonymous">>, true},
        {<<"name">>, <<"attribute-name">>},
        {<<"private_attributes">>, [<<"plan">>]},
        {<<"_meta">>, #{<<"privateAttributes">> => [<<"plan">>]}}
    ],
    AtomNames = [{binary_to_atom(Name), Value} || {Name, Value} <- BinaryNames],
    lists:foreach(fun({Name, Value}) ->
        Fields = #{
            key => <<"user-key">>,
            name => <<"user-name">>,
            anonymous => false,
            private_attributes => [<<"email">>],
            attributes => #{Name => Value, <<"email">> => <<"user@example.com">>, <<"plan">> => <<"gold">>}
        },
        EventFields = #{
            <<"key">> => <<"user-key">>,
            <<"name">> => <<"user-name">>,
            <<"anonymous">> => false,
            <<"plan">> => <<"gold">>,
            <<"_meta">> => #{<<"redactedAttributes">> => [<<"email">>]}
        },
        Cases = [
            {ldclient_context:new_from_map(Fields#{kind => <<"user">>}), EventFields#{<<"kind">> => <<"user">>}},
            {ldclient_context:new_from_map(#{kind => <<"multi">>, <<"user">> => Fields, <<"org">> => #{key => <<"org-key">>}}),
                #{<<"kind">> => <<"multi">>, <<"user">> => EventFields, <<"org">> => #{<<"key">> => <<"org-key">>}}}
        ],
        lists:foreach(fun({Context, ExpectedEventContext}) ->
            register_event_forwarding_process(),
            ok = ldclient:identify(Context),
            ok = ldclient_event_server:flush(default),
            {[#{<<"kind">> := <<"identify">>, <<"context">> := EventContext}], _} = receive_events(),
            {ExpectedEventContext, Name} = {EventContext, Name}
        end, Cases)
    end, BinaryNames ++ AtomNames).

auto_flush(_) ->
    Event1 = ldclient_event:new_identify(
        tester_context(<<"12345">>)),
    Event2 = ldclient_event:new_identify(
        tester_context(<<"abcde">>)),
    Events = [Event1, Event2],
    {ActualEvents, _} = send_await_events(Events, #{flush => false}, another1),
    [
        #{
            <<"kind">> := <<"identify">>,
            <<"context">> := #{<<"key">> := <<"12345">>, <<"kind">> := <<"user">>, <<"firstName">> := <<"Tester">>, <<"lastName">> := <<"Testerson">>},
            <<"creationDate">> := _
        },
        #{
            <<"kind">> := <<"identify">>,
            <<"context">> := #{<<"key">> := <<"abcde">>, <<"kind">> := <<"user">>, <<"firstName">> := <<"Tester">>, <<"lastName">> := <<"Testerson">>},
            <<"creationDate">> := _
        }
    ] = ActualEvents.

exceed_capacity(_) ->
    Event1 = ldclient_event:new_identify(tester_context(<<"foo">>)),
    Event2 = ldclient_event:new_identify(tester_context(<<"bar">>)),
    Event3 = ldclient_event:new_identify(tester_context(<<"baz">>)),
    Events = [Event1, Event2, Event3],
    {ActualEvents, _} = send_await_events(Events, #{flush => true}, another1),
    [
        #{
            <<"kind">> := <<"identify">>,
            <<"context">> := #{<<"key">> := <<"foo">>, <<"kind">> := <<"user">>, <<"firstName">> := <<"Tester">>, <<"lastName">> := <<"Testerson">>},
            <<"creationDate">> := _
        },
        #{
            <<"kind">> := <<"identify">>,
            <<"context">> := #{<<"key">> := <<"bar">>, <<"kind">> := <<"user">>, <<"firstName">> := <<"Tester">>, <<"lastName">> := <<"Testerson">>},
            <<"creationDate">> := _
        }
    ] = ActualEvents.

fail_and_retry(_) ->
    Event1 = ldclient_event:new_identify(tester_context(<<"foo">>)),
    Event2 = ldclient_event:new_identify(tester_context(<<"bar">>)),
    Events = [Event1, Event2],
    % Await and match events and payload ID (first try)
    {ActualEvents, PayloadId} = send_await_events(Events, #{flush => true}, failer),
    [
        #{
            <<"kind">> := <<"identify">>,
            <<"context">> := #{<<"key">> := <<"foo">>, <<"kind">> := <<"user">>, <<"firstName">> := <<"Tester">>, <<"lastName">> := <<"Testerson">>},
            <<"creationDate">> := _
        },
        #{
            <<"kind">> := <<"identify">>,
            <<"context">> := #{<<"key">> := <<"bar">>, <<"kind">> := <<"user">>, <<"firstName">> := <<"Tester">>, <<"lastName">> := <<"Testerson">>},
            <<"creationDate">> := _
        }
    ] = ActualEvents,
    % Await and match same events and payload ID the 2nd time (on retry)
    {ActualEvents, PayloadId} = await_events().

payload_id_differs(_) ->
    Event1 = ldclient_event:new_identify(tester_context(<<"foo">>)),
    % Await and match events and payload ID (first try)
    {ActualEvents1, PayloadId1} = send_await_events([Event1], #{flush => true}),
    [
        #{
            <<"kind">> := <<"identify">>,
            <<"context">> := #{<<"key">> := <<"foo">>, <<"kind">> := <<"user">>, <<"firstName">> := <<"Tester">>, <<"lastName">> := <<"Testerson">>},
            <<"creationDate">> := _
        }
    ] = ActualEvents1,
    Event2 = ldclient_event:new_identify(tester_context(<<"bar">>)),
    {ActualEvents2, PayloadId2} = send_await_events([Event2], #{flush => true}),
    [
        #{
            <<"kind">> := <<"identify">>,
            <<"context">> := #{<<"key">> := <<"bar">>, <<"kind">> := <<"user">>, <<"firstName">> := <<"Tester">>, <<"lastName">> := <<"Testerson">>},
            <<"creationDate">> := _
        }
    ] = ActualEvents2,
    false = PayloadId1 =:= PayloadId2.

add_flag_eval_events_flush_in_experiment_fallthrough(_) ->
    FlagBin = get_simple_flag_experiment_allocation_v2_fallthrough(),
    Flag = ldclient_flag:new(FlagBin),
    Event = ldclient_event:new_flag_eval(
        0,
        <<"a">>,
        <<"default-value">>,
        #{key => <<"experiment-fallthrough">>, kind => <<"user">>},
        {fallthrough, in_experiment},
        Flag
    ),
    Events = [Event],
    {ActualEvents, _} = send_await_events(Events, #{flush => true, include_reasons => true}),
    [
        #{
            <<"features">> := #{
                <<"abc">> := #{
                    <<"counters">> := [
                        #{
                            <<"count">> := 1,
                            <<"value">> := <<"a">>,
                            <<"variation">> := 0,
                            <<"version">> := 5
                        }
                    ],
                    <<"default">> := <<"default-value">>
                }
            },
            <<"kind">> := <<"summary">>,
            <<"startDate">> := _,
            <<"endDate">> := _
        },
        #{
            <<"kind">> := <<"index">>,
            <<"context">> := #{<<"key">> := <<"experiment-fallthrough">>, <<"kind">> := <<"user">>},
            <<"creationDate">> := _
        },
        #{
            <<"kind">> := <<"feature">>,
            <<"key">> := <<"abc">>,
            <<"default">> := <<"default-value">>,
            <<"reason">> := #{<<"kind">> := <<"FALLTHROUGH">>, <<"inExperiment">> := true},
            <<"context">> := #{<<"key">> := <<"experiment-fallthrough">>, <<"kind">> := <<"user">>},
            <<"value">> := <<"a">>,
            <<"variation">> := 0,
            <<"version">> := 5,
            <<"creationDate">> := _
        }
    ] = ActualEvents.

add_flag_eval_events_flush_in_experiment_rule_match(_) ->
    FlagBin = get_simple_flag_experiment_allocation_v2_rule(),
    Flag = ldclient_flag:new(FlagBin),
    Event = ldclient_event:new_flag_eval(
        0,
        <<"a">>,
        <<"default-value">>,
        #{key => <<"experiment-rule">>, kind => <<"user">>},
        {rule_match, 0, <<"id">>, in_experiment},
        Flag
    ),
    Events = [Event],
    {ActualEvents, _} = send_await_events(Events, #{flush => true, include_reasons => true}),
    [
        #{
            <<"features">> := #{
                <<"abc">> := #{
                    <<"counters">> := [
                        #{
                            <<"count">> := 1,
                            <<"value">> := <<"a">>,
                            <<"variation">> := 0,
                            <<"version">> := 5
                        }
                    ],
                    <<"default">> := <<"default-value">>
                }
            },
            <<"kind">> := <<"summary">>,
            <<"startDate">> := _,
            <<"endDate">> := _
        },
        #{
            <<"kind">> := <<"index">>,
            <<"context">> := #{<<"key">> := <<"experiment-rule">>, <<"kind">> := <<"user">>},
            <<"creationDate">> := _
        },
        #{
            <<"kind">> := <<"feature">>,
            <<"key">> := <<"abc">>,
            <<"default">> := <<"default-value">>,
            <<"reason">> := #{<<"kind">> := <<"RULE_MATCH">>, <<"ruleIndex">> := 0, <<"ruleId">> := <<"id">>, <<"inExperiment">> := true},
            <<"context">> := #{<<"key">> := <<"experiment-rule">>, <<"kind">> := <<"user">>},
            <<"value">> := <<"a">>,
            <<"variation">> := 0,
            <<"version">> := 5,
            <<"creationDate">> := _
        }
    ] = ActualEvents.

map_without_kind_creates_no_events(_) ->
    %% A map without a kind is not a context. Maps in the legacy user format are not converted.
    MapsWithoutKind = [
        #{key => <<"no-kind">>},
        #{key => <<"no-kind">>, name => <<"Tester">>, first_name => <<"Tester">>,
            custom => #{<<"kind">> => <<"org">>}, private_attribute_names => [<<"name">>]},
        #{<<"key">> => <<"no-kind">>, <<"custom">> => #{<<"key">> => <<"other-key">>}}
    ],
    %% new_from_map/1 does not give a kind to these maps.
    ContextsFromMaps = [ldclient_context:new_from_map(Map) || Map <- MapsWithoutKind],
    register_event_forwarding_process(),
    lists:foreach(fun(Map) ->
        false = ldclient:variation(<<"abc">>, Map, false),
        {null, false, {error, user_not_specified}} = ldclient:variation_detail(<<"abc">>, Map, false),
        ok = ldclient:identify(Map),
        ok = ldclient:track(<<"event-foo">>, Map, #{}),
        ok = ldclient:track_metric(<<"event-foo">>, Map, #{}, 1)
    end, MapsWithoutKind ++ ContextsFromMaps),
    %% A valid context makes the flush send a payload. The payload holds only its event.
    ok = ldclient:identify(ldclient_context:new(<<"valid-key">>)),
    ok = ldclient_event_server:flush(default),
    {[
        #{
            <<"kind">> := <<"identify">>,
            <<"context">> := #{<<"key">> := <<"valid-key">>, <<"kind">> := <<"user">>}
        }
    ], _} = receive_events().

%% A context with an empty key is not valid, and neither is a multi-context
%% with an empty key in one of its contexts. Evaluations and the event
%% functions create no events for them.
empty_key_creates_no_events(_) ->
    ContextsWithEmptyKey = [
        #{kind => <<"user">>, key => <<>>},
        #{kind => <<"multi">>, <<"user">> => #{key => <<>>}, <<"org">> => #{key => <<"org-key">>}}
    ],
    register_event_forwarding_process(),
    lists:foreach(fun(Context) ->
        false = ldclient:variation(<<"abc">>, Context, false),
        {null, false, {error, user_not_specified}} = ldclient:variation_detail(<<"abc">>, Context, false),
        ok = ldclient:identify(Context),
        ok = ldclient:track(<<"event-foo">>, Context, #{}),
        ok = ldclient:track_metric(<<"event-foo">>, Context, #{}, 1)
    end, ContextsWithEmptyKey),
    %% A valid context makes the flush send a payload. The payload holds only its event.
    ok = ldclient:identify(ldclient_context:new(<<"valid-key">>)),
    ok = ldclient_event_server:flush(default),
    {[
        #{
            <<"kind">> := <<"identify">>,
            <<"context">> := #{<<"key">> := <<"valid-key">>, <<"kind">> := <<"user">>}
        }
    ], _} = receive_events().

%% A context with a name that is not a string is not valid, and neither is a
%% multi-context with such a name in one of its contexts. Evaluations and the
%% event functions create no events for them.
name_that_is_not_a_string_creates_no_events(_) ->
    Contexts = lists:flatmap(fun(Name) ->
        [
            ldclient_context:set(name, Name, ldclient_context:new(<<"user-key">>)),
            ldclient_context:new_from_map(#{kind => <<"user">>, key => <<"user-key">>, name => Name}),
            ldclient_context:set(<<"org">>, name, Name, ldclient_context:new_multi_from([
                ldclient_context:new(<<"user-key">>),
                ldclient_context:new(<<"org-key">>, <<"org">>)
            ]))
        ]
    end, [123, true, 'Sandy', "Sandy", #{<<"first">> => <<"Sandy">>}]),
    register_event_forwarding_process(),
    lists:foreach(fun(Context) ->
        false = ldclient:variation(<<"abc">>, Context, false),
        {null, false, {error, user_not_specified}} = ldclient:variation_detail(<<"abc">>, Context, false),
        ok = ldclient:identify(Context),
        ok = ldclient:track(<<"event-foo">>, Context, #{}),
        ok = ldclient:track_metric(<<"event-foo">>, Context, #{}, 1)
    end, Contexts),
    %% A valid context makes the flush send a payload. The payload holds only its event.
    ok = ldclient:identify(ldclient_context:new(<<"valid-key">>)),
    ok = ldclient_event_server:flush(default),
    {[
        #{
            <<"kind">> := <<"identify">>,
            <<"context">> := #{<<"key">> := <<"valid-key">>, <<"kind">> := <<"user">>}
        }
    ], _} = receive_events().

%% Events carry a binary name. The SDK treats a null name as no name, so the event leaves it out. The context
%% with a null name and the context without a name have the same key, so their events must be equal.
string_names_reach_events_and_null_names_are_left_out(_) ->
    Contexts = [
        ldclient_context:set(name, <<"Sandy">>, ldclient_context:new(<<"name-key">>)),
        #{kind => <<"user">>, key => <<"unnamed-key">>, name => null},
        ldclient_context:new(<<"unnamed-key">>),
        ldclient_context:set(<<"org">>, name, <<"The Org">>, ldclient_context:new_multi_from([
            ldclient_context:set(name, <<"Sandy">>, ldclient_context:new(<<"multi-user-key">>)),
            ldclient_context:new(<<"multi-org-key">>, <<"org">>)
        ]))
    ],
    register_event_forwarding_process(),
    lists:foreach(fun(Context) -> ok = ldclient:identify(Context) end, Contexts),
    ok = ldclient_event_server:flush(default),
    {Events, _} = receive_events(),
    Unnamed = #{<<"kind">> => <<"user">>, <<"key">> => <<"unnamed-key">>},
    Expected = [
        #{<<"kind">> => <<"user">>, <<"key">> => <<"name-key">>, <<"name">> => <<"Sandy">>},
        Unnamed,
        Unnamed,
        #{
            <<"kind">> => <<"multi">>,
            <<"user">> => #{<<"key">> => <<"multi-user-key">>, <<"name">> => <<"Sandy">>},
            <<"org">> => #{<<"key">> => <<"multi-org-key">>, <<"name">> => <<"The Org">>}
        }
    ],
    Expected = [EventContext || #{<<"kind">> := <<"identify">>, <<"context">> := EventContext} <- Events],
    4 = length(Events).

%% The SDK treats a null, a nil or an undefined name as no name. The identify event does not contain the name. It
%% does not contain the strings "nil" or "undefined".
null_nil_and_undefined_names_are_left_out_of_identify_events(_) ->
    Contexts = [
        ldclient_context:set(name, nil, ldclient_context:new(<<"nil-key">>)),
        ldclient_context:set(name, undefined, ldclient_context:new(<<"undefined-key">>)),
        ldclient_context:set(name, null, ldclient_context:new(<<"null-key">>)),
        ldclient_context:new_from_map(#{kind => <<"user">>, key => <<"map-nil-key">>, name => nil}),
        ldclient_context:new_from_json(
            jsx:decode(<<"{\"kind\": \"user\", \"key\": \"json-null-key\", \"name\": null}">>, [return_maps])),
        %% A private name and an anonymous context have no name to redact.
        ldclient_context:set_private_attributes([<<"name">>],
            ldclient_context:set(name, nil, ldclient_context:new(<<"private-nil-key">>))),
        ldclient_context:set_private_attributes([<<"name">>],
            ldclient_context:set(name, null, ldclient_context:new(<<"private-null-key">>))),
        ldclient_context:set(anonymous, true, ldclient_context:set(name, undefined, ldclient_context:new(<<"anon-key">>))),
        ldclient_context:set(anonymous, true, ldclient_context:set(name, null, ldclient_context:new(<<"anon-null-key">>))),
        ldclient_context:set(<<"org">>, name, undefined, ldclient_context:new_multi_from([
            ldclient_context:set(name, nil, ldclient_context:new(<<"multi-user-key">>)),
            ldclient_context:new(<<"multi-org-key">>, <<"org">>)
        ])),
        ldclient_context:new_multi_from([
            ldclient_context:set(name, null, ldclient_context:new(<<"multi-null-user-key">>)),
            ldclient_context:set(name, null, ldclient_context:new(<<"multi-null-org-key">>, <<"org">>))
        ])
    ],
    register_event_forwarding_process(),
    lists:foreach(fun(Context) -> ok = ldclient:identify(Context) end, Contexts),
    ok = ldclient_event_server:flush(default),
    {Events, _} = receive_events(),
    Expected = [
        #{<<"kind">> => <<"user">>, <<"key">> => <<"nil-key">>},
        #{<<"kind">> => <<"user">>, <<"key">> => <<"undefined-key">>},
        #{<<"kind">> => <<"user">>, <<"key">> => <<"null-key">>},
        #{<<"kind">> => <<"user">>, <<"key">> => <<"map-nil-key">>},
        #{<<"kind">> => <<"user">>, <<"key">> => <<"json-null-key">>},
        #{<<"kind">> => <<"user">>, <<"key">> => <<"private-nil-key">>},
        #{<<"kind">> => <<"user">>, <<"key">> => <<"private-null-key">>},
        #{<<"kind">> => <<"user">>, <<"key">> => <<"anon-key">>, <<"anonymous">> => true},
        #{<<"kind">> => <<"user">>, <<"key">> => <<"anon-null-key">>, <<"anonymous">> => true},
        #{
            <<"kind">> => <<"multi">>,
            <<"user">> => #{<<"key">> => <<"multi-user-key">>},
            <<"org">> => #{<<"key">> => <<"multi-org-key">>}
        },
        #{
            <<"kind">> => <<"multi">>,
            <<"user">> => #{<<"key">> => <<"multi-null-user-key">>},
            <<"org">> => #{<<"key">> => <<"multi-null-org-key">>}
        }
    ],
    Expected = [EventContext || #{<<"kind">> := <<"identify">>, <<"context">> := EventContext} <- Events],
    11 = length(Events).

%% The feature event and the index event for a tracked flag do not contain a null, a nil or an undefined name.
%% They are the same as for a context without a name. A binary name is sent as it is.
null_nil_and_undefined_names_are_left_out_of_feature_events(_) ->
    Flag = ldclient_flag:new(get_simple_flag_track()),
    Cases = [
        {ldclient_context:set(name, nil, ldclient_context:new(<<"feature-nil-key">>)),
            #{<<"kind">> => <<"user">>, <<"key">> => <<"feature-nil-key">>}},
        {ldclient_context:set(name, undefined, ldclient_context:new(<<"feature-undefined-key">>)),
            #{<<"kind">> => <<"user">>, <<"key">> => <<"feature-undefined-key">>}},
        {ldclient_context:set(name, null, ldclient_context:new(<<"feature-null-key">>)),
            #{<<"kind">> => <<"user">>, <<"key">> => <<"feature-null-key">>}},
        {ldclient_context:new(<<"feature-no-name-key">>),
            #{<<"kind">> => <<"user">>, <<"key">> => <<"feature-no-name-key">>}},
        {ldclient_context:set(name, <<"Sandy">>, ldclient_context:new(<<"feature-sandy-key">>)),
            #{<<"kind">> => <<"user">>, <<"key">> => <<"feature-sandy-key">>, <<"name">> => <<"Sandy">>}}
    ],
    Events = [ldclient_event:new_flag_eval(0, true, false, Context, fallthrough, Flag) || {Context, _} <- Cases],
    {ActualEvents, _} = send_await_events(Events, #{flush => true}),
    Expected = [ExpectedContext || {_, ExpectedContext} <- Cases],
    Expected = [C || #{<<"kind">> := <<"index">>, <<"context">> := C} <- ActualEvents],
    Expected = [C || #{<<"kind">> := <<"feature">>, <<"context">> := C} <- ActualEvents],
    %% Five index events, five feature events and one summary event.
    11 = length(ActualEvents).
