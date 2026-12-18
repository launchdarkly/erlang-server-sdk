-module(ldclient_context_filter_SUITE).
-include_lib("common_test/include/ct.hrl").

%% ct functions
-export([all/0]).
-export([init_per_suite/1]).
-export([end_per_suite/1]).
-export([init_per_testcase/2]).
-export([end_per_testcase/2]).

%% Tests
-export([
    can_flatten_attributes_single_context/1,
    can_redact_attributes_single_context/1,
    cannot_redact_key_kind_anonymous_single_context/1,
    can_redact_attributes_multi_context/1,
    redacts_from_meta_single_context/1,
    handles_missing_attributes/1,
    can_redact_all_attributes_single_context/1,
    can_redact_all_attributes_multi_context/1,
    can_redact_single_context_anonymous_attributes/1,
    can_redact_multi_context_anonymous_attributes/1,
    key_attribute_does_not_replace_key/1,
    kind_attribute_does_not_replace_kind/1,
    anonymous_attribute_does_not_replace_anonymous/1,
    meta_attribute_is_left_out/1,
    name_attribute_does_not_replace_name/1,
    name_attribute_is_kept_without_name_field/1,
    nested_field_names_are_kept/1,
    private_attributes_redact_remaining_attributes/1,
    context_without_field_attributes_is_unchanged/1,
    removed_attributes_log_one_warning_without_values/1
]).


%%====================================================================
%% ct functions
%%====================================================================

all() ->
    [
        can_flatten_attributes_single_context,
        can_redact_attributes_single_context,
        cannot_redact_key_kind_anonymous_single_context,
        can_redact_attributes_multi_context,
        redacts_from_meta_single_context,
        handles_missing_attributes,
        can_redact_all_attributes_single_context,
        can_redact_all_attributes_multi_context,
        can_redact_single_context_anonymous_attributes,
        can_redact_multi_context_anonymous_attributes,
        key_attribute_does_not_replace_key,
        kind_attribute_does_not_replace_kind,
        anonymous_attribute_does_not_replace_anonymous,
        meta_attribute_is_left_out,
        name_attribute_does_not_replace_name,
        name_attribute_is_kept_without_name_field,
        nested_field_names_are_kept,
        private_attributes_redact_remaining_attributes,
        context_without_field_attributes_is_unchanged,
        removed_attributes_log_one_warning_without_values
    ].

init_per_suite(Config) ->
    Config.

end_per_suite(_) ->
    ok.

init_per_testcase(_, Config) ->
    Config.

end_per_testcase(_, _Config) ->
    ok.

%%====================================================================
%% Helpers
%%====================================================================

%% Format the context with both functions that build the context of an event.
format_for_events(Context) ->
    [
        ldclient_context_filter:format_context_for_event([], Context),
        ldclient_context_filter:format_context_for_event_with_anonyous_redaction([], Context)
    ].

%%====================================================================
%% Tests
%%====================================================================

can_flatten_attributes_single_context(_) ->
    TestContext =
        ldclient_context:set(<<"org">>, <<"anAttribute">>, <<"aValue">>,
        ldclient_context:new(<<"org-key">>, <<"org">>)),
    #{
        <<"kind">> := <<"org">>,
        <<"key">> := <<"org-key">>,
        <<"anAttribute">> := <<"aValue">>
    } = ldclient_context_filter:format_context_for_event([], TestContext).

can_redact_attributes_single_context(_) ->
    TestContext =
        ldclient_context:set(<<"org">>, <<"anAttribute">>, <<"aValue">>,
        ldclient_context:set(<<"org">>, <<"nested">>, #{
            <<"key1">> => <<"value1">>,
            <<"key2">> => <<"value2">>
        },
        ldclient_context:new(<<"org-key">>, <<"org">>))),
    #{
        <<"kind">> := <<"org">>,
        <<"key">> := <<"org-key">>,
        <<"nested">> := #{<<"key2">> := <<"value2">>},
        <<"_meta">> := #{<<"redactedAttributes">> := [<<"anAttribute">>, <<"/nested/key1">>]}
    } = ldclient_context_filter:format_context_for_event([
        ldclient_attribute_reference:new(<<"/nested/key1">>),
        ldclient_attribute_reference:new(<<"anAttribute">>)
    ], TestContext).

cannot_redact_key_kind_anonymous_single_context(_) ->
    TestContext =
        ldclient_context:set(<<"org">>, <<"anAttribute">>, <<"aValue">>,
            ldclient_context:set(<<"org">>, <<"nested">>, #{
                <<"key1">> => <<"value1">>,
                <<"key2">> => <<"value2">>
            },
                ldclient_context:new(<<"org-key">>, <<"org">>))),
    #{
        <<"kind">> := <<"org">>,
        <<"key">> := <<"org-key">>,
        <<"anAttribute">> := <<"aValue">>,
        <<"nested">> := #{
            <<"key1">> := <<"value1">>,
            <<"key2">> := <<"value2">>
        %% Also note no _meta because there are no redacted attributes.
        }
    } = ldclient_context_filter:format_context_for_event([
        ldclient_attribute_reference:new(<<"key">>),
        ldclient_attribute_reference:new(<<"kind">>),
        ldclient_attribute_reference:new(<<"anonymous">>)
    ], TestContext).

can_redact_attributes_multi_context(_) ->
    TestContext = ldclient_context:new_multi_from([
        ldclient_context:set(<<"org">>, <<"anAttribute">>, <<"aValue">>,
            ldclient_context:set(<<"org">>, <<"nested">>, #{
                <<"key1">> => <<"value1">>,
                <<"key2">> => <<"value2">>
            },
            ldclient_context:new(<<"org-key">>, <<"org">>))),
        ldclient_context:set(<<"user">>, <<"anAttribute">>, <<"aValue">>,
            ldclient_context:set(<<"user">>, <<"nested">>, #{
                <<"key1">> => <<"value1">>,
                <<"key2">> => <<"value2">>
            },
                ldclient_context:new(<<"user-key">>, <<"user">>)))
    ]),
    #{
        <<"kind">> := <<"multi">>,
        <<"org">> := #{
            <<"key">> := <<"org-key">>,
            <<"nested">> := #{<<"key2">> := <<"value2">>},
            <<"_meta">> := #{<<"redactedAttributes">> := [<<"anAttribute">>, <<"/nested/key1">>]}
        },
        <<"user">> := #{
            <<"key">> := <<"user-key">>,
            <<"nested">> := #{<<"key2">> := <<"value2">>},
            <<"_meta">> := #{<<"redactedAttributes">> := [<<"anAttribute">>, <<"/nested/key1">>]}
        }
    } = ldclient_context_filter:format_context_for_event([
        ldclient_attribute_reference:new(<<"/nested/key1">>),
        ldclient_attribute_reference:new(<<"anAttribute">>)
    ], TestContext).

redacts_from_meta_single_context(_) ->
    %% Mixed global and meta.
    TestContext =
        ldclient_context:set_private_attributes([<<"anAttribute">>],
            ldclient_context:set(<<"org">>, <<"anAttribute">>, <<"aValue">>,
                ldclient_context:set(<<"org">>, <<"nested">>, #{
                    <<"key1">> => <<"value1">>,
                    <<"key2">> => <<"value2">>
                },
                    ldclient_context:new(<<"org-key">>, <<"org">>)))),
    #{
        <<"kind">> := <<"org">>,
        <<"key">> := <<"org-key">>,
        <<"nested">> := #{<<"key2">> := <<"value2">>},
        <<"_meta">> := #{<<"redactedAttributes">> := [<<"anAttribute">>, <<"/nested/key1">>]}
    } = ldclient_context_filter:format_context_for_event([
        ldclient_attribute_reference:new(<<"/nested/key1">>)
    ], TestContext),
    %% Only Meta
    TestContext2 =
        ldclient_context:set_private_attributes([<<"anAttribute">>, <<"/nested/key1">>],
            ldclient_context:set(<<"org">>, <<"anAttribute">>, <<"aValue">>,
                ldclient_context:set(<<"org">>, <<"nested">>, #{
                    <<"key1">> => <<"value1">>,
                    <<"key2">> => <<"value2">>
                },
                    ldclient_context:new(<<"org-key">>, <<"org">>)))),
    #{
        <<"kind">> := <<"org">>,
        <<"key">> := <<"org-key">>,
        <<"nested">> := #{<<"key2">> := <<"value2">>},
        <<"_meta">> := #{<<"redactedAttributes">> := [<<"anAttribute">>, <<"/nested/key1">>]}
    } = ldclient_context_filter:format_context_for_event([], TestContext2).

handles_missing_attributes(_) ->
    NoAttributesContext = ldclient_context:new(<<"org-key">>, <<"org">>),
    #{
        <<"kind">> := <<"org">>,
        <<"key">> := <<"org-key">>
    } = ldclient_context_filter:format_context_for_event([], NoAttributesContext),
    #{
        <<"kind">> := <<"org">>,
        <<"key">> := <<"org-key">>
        } = ldclient_context_filter:format_context_for_event([
        ldclient_attribute_reference:new(<<"/nested/key1">>),
        ldclient_attribute_reference:new(<<"anAttribute">>)
    ], NoAttributesContext),
    AttributesContext =
        ldclient_context:set_private_attributes([<<"missingAttribute">>],
            ldclient_context:set(<<"org">>, <<"anAttribute">>, <<"aValue">>,
                ldclient_context:set(<<"org">>, <<"nested">>, #{
                    <<"key1">> => <<"value1">>,
                    <<"key2">> => <<"value2">>
                },
                    ldclient_context:new(<<"org-key">>, <<"org">>)))),
    #{
        <<"kind">> := <<"org">>,
        <<"key">> := <<"org-key">>,
        <<"anAttribute">> := <<"aValue">>,
        <<"nested">> := #{<<"key1">> := <<"value1">>},
        <<"_meta">> := #{<<"redactedAttributes">> := [<<"/nested/key2">>]}
    } = ldclient_context_filter:format_context_for_event([
        ldclient_attribute_reference:new(<<"potato">>),
        ldclient_attribute_reference:new(<<"/nested/key2">>)
    ], AttributesContext),
    #{
        <<"kind">> := <<"org">>,
        <<"key">> := <<"org-key">>,
        <<"anAttribute">> := <<"aValue">>,
        <<"nested">> := #{<<"key1">> := <<"value1">>, <<"key2">> := <<"value2">>}
    } = ldclient_context_filter:format_context_for_event([
        ldclient_attribute_reference:new(<<"potato">>)
    ], AttributesContext).

can_redact_all_attributes_single_context(_) ->
    TestContext =
        ldclient_context:set(name, <<"the-name">>,
        ldclient_context:set(anonymous, true,
        ldclient_context:set(<<"org">>, <<"anAttribute">>, <<"aValue">>,
            ldclient_context:set(<<"org">>, <<"nested">>, #{
                <<"key1">> => <<"value1">>,
                <<"key2">> => <<"value2">>
            },
                ldclient_context:new(<<"org-key">>, <<"org">>))))),
    #{
        <<"kind">> := <<"org">>,
        <<"key">> := <<"org-key">>,
        <<"anonymous">> := true,
        <<"_meta">> := #{
            <<"redactedAttributes">> := [
                <<"name">>,
                <<"anAttribute">>,
                <<"nested">>
            ]
        }
    } = ldclient_context_filter:format_context_for_event(all, TestContext).

can_redact_all_attributes_multi_context(_) ->
    TestContext = ldclient_context:new_multi_from([
        ldclient_context:set(<<"org">>, <<"anAttribute">>, <<"aValue">>,
            ldclient_context:set(<<"org">>, <<"nested">>, #{
                <<"key1">> => <<"value1">>,
                <<"key2">> => <<"value2">>
            },
                ldclient_context:new(<<"org-key">>, <<"org">>))),
        ldclient_context:set(<<"user">>, <<"anAttribute">>, <<"aValue">>,
            ldclient_context:set(<<"user">>, <<"nested">>, #{
                <<"key1">> => <<"value1">>,
                <<"key2">> => <<"value2">>
            },
                ldclient_context:new(<<"user-key">>, <<"user">>)))
    ]),
    #{
        <<"kind">> := <<"multi">>,
        <<"org">> := #{
            <<"key">> := <<"org-key">>,
            <<"_meta">> := #{<<"redactedAttributes">> := [<<"anAttribute">>, <<"nested">>]}
        },
        <<"user">> := #{
            <<"key">> := <<"user-key">>,
            <<"_meta">> := #{<<"redactedAttributes">> := [<<"anAttribute">>, <<"nested">>]}
        }
    } = ldclient_context_filter:format_context_for_event(all, TestContext).

can_redact_single_context_anonymous_attributes(_) ->
    TestContext =
        ldclient_context:set(name, <<"the-name">>,
        ldclient_context:set(anonymous, true,
        ldclient_context:set(<<"org">>, <<"anAttribute">>, <<"aValue">>,
            ldclient_context:set(<<"org">>, <<"nested">>, #{
                <<"key1">> => <<"value1">>,
                <<"key2">> => <<"value2">>
            },
                ldclient_context:new(<<"org-key">>, <<"org">>))))),
    #{
        <<"kind">> := <<"org">>,
        <<"key">> := <<"org-key">>,
        <<"anonymous">> := true,
        <<"_meta">> := #{
            <<"redactedAttributes">> := [
                <<"name">>,
                <<"anAttribute">>,
                <<"nested">>
            ]
        }
    } = ldclient_context_filter:format_context_for_event_with_anonyous_redaction([], TestContext).

can_redact_multi_context_anonymous_attributes(_) ->
    TestContext = ldclient_context:new_multi_from([
        ldclient_context:set(<<"org">>, <<"anAttribute">>, <<"aValue">>,
            ldclient_context:set(anonymous, true,
            ldclient_context:set(<<"org">>, <<"nested">>, #{
                <<"key1">> => <<"value1">>,
                <<"key2">> => <<"value2">>
            },
                ldclient_context:new(<<"org-key">>, <<"org">>)))),
        ldclient_context:set(<<"user">>, <<"anAttribute">>, <<"aValue">>,
            ldclient_context:set(<<"user">>, <<"nested">>, #{
                <<"key1">> => <<"value1">>,
                <<"key2">> => <<"value2">>
            },
                ldclient_context:new(<<"user-key">>, <<"user">>)))
    ]),
    #{
        <<"kind">> := <<"multi">>,
        <<"org">> := #{
            <<"key">> := <<"org-key">>,
            <<"anonymous">> := true,
            <<"_meta">> := #{<<"redactedAttributes">> := [<<"anAttribute">>, <<"nested">>]}
        },
        <<"user">> := #{
            <<"key">> := <<"user-key">>,
            <<"anAttribute">> := <<"aValue">>,
            <<"nested">> := #{<<"key1">> := <<"value1">>, <<"key2">> := <<"value2">>}
        }
    } = ldclient_context_filter:format_context_for_event_with_anonyous_redaction([], TestContext).

key_attribute_does_not_replace_key(_) ->
    lists:foreach(fun(Name) ->
        Single = #{kind => <<"user">>, key => <<"user-key">>, attributes => #{Name => <<"other-key">>}},
        Multi = #{
            kind => <<"multi">>,
            <<"user">> => #{key => <<"user-key">>, attributes => #{Name => <<"other-key">>}},
            <<"org">> => #{key => <<"org-key">>}
        },
        ExpectedSingle = #{<<"kind">> => <<"user">>, <<"key">> => <<"user-key">>},
        ExpectedMulti = #{
            <<"kind">> => <<"multi">>,
            <<"user">> => #{<<"key">> => <<"user-key">>},
            <<"org">> => #{<<"key">> => <<"org-key">>}
        },
        %% Format each context for events.
        SingleEvents = format_for_events(Single),
        MultiEvents = format_for_events(Multi),
        %% The events use the context key, as evaluation does, and leave out the attribute.
        [ExpectedSingle, ExpectedSingle] = SingleEvents,
        [ExpectedMulti, ExpectedMulti] = MultiEvents
    end, [<<"key">>, key]).

kind_attribute_does_not_replace_kind(_) ->
    lists:foreach(fun(Name) ->
        Single = #{kind => <<"user">>, key => <<"user-key">>, attributes => #{Name => <<"org">>}},
        Multi = #{
            kind => <<"multi">>,
            <<"user">> => #{key => <<"user-key">>, attributes => #{Name => <<"org">>}},
            <<"org">> => #{key => <<"org-key">>}
        },
        ExpectedSingle = #{<<"kind">> => <<"user">>, <<"key">> => <<"user-key">>},
        ExpectedMulti = #{
            <<"kind">> => <<"multi">>,
            <<"user">> => #{<<"key">> => <<"user-key">>},
            <<"org">> => #{<<"key">> => <<"org-key">>}
        },
        %% Format each context for events.
        SingleEvents = format_for_events(Single),
        MultiEvents = format_for_events(Multi),
        %% The single context keeps its kind. A part of a multi context gets no kind member.
        [ExpectedSingle, ExpectedSingle] = SingleEvents,
        [ExpectedMulti, ExpectedMulti] = MultiEvents
    end, [<<"kind">>, kind]).

anonymous_attribute_does_not_replace_anonymous(_) ->
    lists:foreach(fun(Name) ->
        NoField = #{kind => <<"user">>, key => <<"user-key">>,
            attributes => #{Name => true, <<"email">> => <<"e">>}},
        TrueField = #{kind => <<"user">>, key => <<"user-key">>, anonymous => true,
            attributes => #{Name => false, <<"email">> => <<"e">>}},
        FalseField = #{kind => <<"user">>, key => <<"user-key">>, anonymous => false,
            attributes => #{Name => true, <<"email">> => <<"e">>}},
        Multi = #{
            kind => <<"multi">>,
            <<"user">> => #{key => <<"user-key">>, anonymous => true,
                attributes => #{Name => false, <<"email">> => <<"e">>}},
            <<"org">> => #{key => <<"org-key">>, attributes => #{Name => true, <<"email">> => <<"e">>}}
        },
        ExpectedNoField = #{<<"kind">> => <<"user">>, <<"key">> => <<"user-key">>, <<"email">> => <<"e">>},
        ExpectedTrueField = #{<<"kind">> => <<"user">>, <<"key">> => <<"user-key">>, <<"anonymous">> => true,
            <<"email">> => <<"e">>},
        ExpectedTrueFieldRedacted = #{<<"kind">> => <<"user">>, <<"key">> => <<"user-key">>, <<"anonymous">> => true,
            <<"_meta">> => #{<<"redactedAttributes">> => [<<"email">>]}},
        ExpectedFalseField = #{<<"kind">> => <<"user">>, <<"key">> => <<"user-key">>, <<"anonymous">> => false,
            <<"email">> => <<"e">>},
        ExpectedMulti = #{
            <<"kind">> => <<"multi">>,
            <<"user">> => #{<<"key">> => <<"user-key">>, <<"anonymous">> => true, <<"email">> => <<"e">>},
            <<"org">> => #{<<"key">> => <<"org-key">>, <<"email">> => <<"e">>}
        },
        ExpectedMultiRedacted = ExpectedMulti#{
            <<"user">> => #{<<"key">> => <<"user-key">>, <<"anonymous">> => true,
                <<"_meta">> => #{<<"redactedAttributes">> => [<<"email">>]}}
        },
        %% Format each context for events.
        NoFieldEvents = format_for_events(NoField),
        TrueFieldEvents = format_for_events(TrueField),
        FalseFieldEvents = format_for_events(FalseField),
        MultiEvents = format_for_events(Multi),
        %% The events use the anonymous field, as evaluation does. The field also decides the anonymous redaction.
        [ExpectedNoField, ExpectedNoField] = NoFieldEvents,
        [ExpectedTrueField, ExpectedTrueFieldRedacted] = TrueFieldEvents,
        [ExpectedFalseField, ExpectedFalseField] = FalseFieldEvents,
        [ExpectedMulti, ExpectedMultiRedacted] = MultiEvents
    end, [<<"anonymous">>, anonymous]).

meta_attribute_is_left_out(_) ->
    lists:foreach(fun(Name) ->
        Meta = #{<<"redactedAttributes">> => [<<"other">>]},
        Single = #{kind => <<"user">>, key => <<"user-key">>, attributes => #{Name => Meta}},
        Private = #{kind => <<"user">>, key => <<"user-key">>, private_attributes => [<<"email">>],
            attributes => #{Name => Meta, <<"email">> => <<"e">>}},
        Multi = #{
            kind => <<"multi">>,
            <<"user">> => #{key => <<"user-key">>, attributes => #{Name => Meta}},
            <<"org">> => #{key => <<"org-key">>}
        },
        ExpectedSingle = #{<<"kind">> => <<"user">>, <<"key">> => <<"user-key">>},
        ExpectedPrivate = ExpectedSingle#{<<"_meta">> => #{<<"redactedAttributes">> => [<<"email">>]}},
        ExpectedMulti = #{
            <<"kind">> => <<"multi">>,
            <<"user">> => #{<<"key">> => <<"user-key">>},
            <<"org">> => #{<<"key">> => <<"org-key">>}
        },
        %% Format each context for events, and once with all attributes private.
        SingleEvents = format_for_events(Single),
        PrivateEvents = format_for_events(Private),
        AllPrivateEvent = ldclient_context_filter:format_context_for_event(all, Private),
        MultiEvents = format_for_events(Multi),
        %% The events leave out the attribute. Only the redaction writes _meta.
        [ExpectedSingle, ExpectedSingle] = SingleEvents,
        [ExpectedPrivate, ExpectedPrivate] = PrivateEvents,
        ExpectedPrivate = AllPrivateEvent,
        [ExpectedMulti, ExpectedMulti] = MultiEvents
    end, [<<"_meta">>, '_meta']).

name_attribute_does_not_replace_name(_) ->
    lists:foreach(fun(Name) ->
        Single = #{kind => <<"user">>, key => <<"user-key">>, name => <<"Sandy">>,
            attributes => #{Name => <<"Other">>}},
        Multi = #{
            kind => <<"multi">>,
            <<"user">> => #{key => <<"user-key">>, name => <<"Sandy">>, attributes => #{Name => <<"Other">>}},
            <<"org">> => #{key => <<"org-key">>}
        },
        ExpectedSingle = #{<<"kind">> => <<"user">>, <<"key">> => <<"user-key">>, <<"name">> => <<"Sandy">>},
        ExpectedAllPrivate = #{<<"kind">> => <<"user">>, <<"key">> => <<"user-key">>,
            <<"_meta">> => #{<<"redactedAttributes">> => [<<"name">>]}},
        ExpectedMulti = #{
            <<"kind">> => <<"multi">>,
            <<"user">> => #{<<"key">> => <<"user-key">>, <<"name">> => <<"Sandy">>},
            <<"org">> => #{<<"key">> => <<"org-key">>}
        },
        %% Format each context for events, and once with all attributes private.
        SingleEvents = format_for_events(Single),
        AllPrivateEvent = ldclient_context_filter:format_context_for_event(all, Single),
        MultiEvents = format_for_events(Multi),
        %% The events use the name field, as evaluation does. The redaction lists name once.
        [ExpectedSingle, ExpectedSingle] = SingleEvents,
        ExpectedAllPrivate = AllPrivateEvent,
        [ExpectedMulti, ExpectedMulti] = MultiEvents
    end, [<<"name">>, name]).

name_attribute_is_kept_without_name_field(_) ->
    lists:foreach(fun(Name) ->
        Single = #{kind => <<"user">>, key => <<"user-key">>, attributes => #{Name => <<"Sandy">>}},
        Multi = #{
            kind => <<"multi">>,
            <<"user">> => #{key => <<"user-key">>, attributes => #{Name => <<"Sandy">>}},
            <<"org">> => #{key => <<"org-key">>}
        },
        ExpectedSingle = #{<<"kind">> => <<"user">>, <<"key">> => <<"user-key">>, <<"name">> => <<"Sandy">>},
        ExpectedMulti = #{
            <<"kind">> => <<"multi">>,
            <<"user">> => #{<<"key">> => <<"user-key">>, <<"name">> => <<"Sandy">>},
            <<"org">> => #{<<"key">> => <<"org-key">>}
        },
        %% Format each context for events.
        SingleEvents = format_for_events(Single),
        MultiEvents = format_for_events(Multi),
        %% Without a name field, the events show the name attribute.
        [ExpectedSingle, ExpectedSingle] = SingleEvents,
        [ExpectedMulti, ExpectedMulti] = MultiEvents
    end, [<<"name">>, name]).

nested_field_names_are_kept(_) ->
    Address = #{<<"key">> => <<"address-key">>, <<"kind">> => <<"home">>, <<"name">> => <<"Home">>,
        <<"anonymous">> => true, <<"_meta">> => #{}},
    Single = #{kind => <<"user">>, key => <<"user-key">>, attributes => #{<<"address">> => Address}},
    Multi = #{
        kind => <<"multi">>,
        <<"user">> => #{key => <<"user-key">>},
        <<"org">> => #{key => <<"org-key">>, attributes => #{<<"address">> => Address}}
    },
    ExpectedSingle = #{<<"kind">> => <<"user">>, <<"key">> => <<"user-key">>, <<"address">> => Address},
    ExpectedMulti = #{
        <<"kind">> => <<"multi">>,
        <<"user">> => #{<<"key">> => <<"user-key">>},
        <<"org">> => #{<<"key">> => <<"org-key">>, <<"address">> => Address}
    },
    %% Format each context for events.
    SingleEvents = format_for_events(Single),
    MultiEvents = format_for_events(Multi),
    %% A nested map keeps members with the names of context fields.
    [ExpectedSingle, ExpectedSingle] = SingleEvents,
    [ExpectedMulti, ExpectedMulti] = MultiEvents.

private_attributes_redact_remaining_attributes(_) ->
    Context = #{
        kind => <<"user">>,
        key => <<"user-key">>,
        name => <<"Sandy">>,
        private_attributes => [<<"email">>],
        attributes => #{
            <<"key">> => <<"other-key">>,
            <<"name">> => <<"Other">>,
            <<"email">> => <<"e">>,
            <<"age">> => 3,
            <<"address">> => #{<<"city">> => <<"c">>, <<"key">> => <<"address-key">>}
        }
    },
    %% Format the context with a global private attribute, and with all attributes private.
    #{<<"_meta">> := #{<<"redactedAttributes">> := Redacted}} = PrivateEvent =
        ldclient_context_filter:format_context_for_event([ldclient_attribute_reference:new(<<"/address/city">>)], Context),
    #{<<"_meta">> := #{<<"redactedAttributes">> := AllRedacted}} = AllPrivateEvent =
        ldclient_context_filter:format_context_for_event(all, Context),
    %% The private attributes still apply to the attributes that the events keep.
    [<<"/address/city">>, <<"email">>] = lists:sort(Redacted),
    PrivateEvent = #{
        <<"kind">> => <<"user">>,
        <<"key">> => <<"user-key">>,
        <<"name">> => <<"Sandy">>,
        <<"age">> => 3,
        <<"address">> => #{<<"key">> => <<"address-key">>},
        <<"_meta">> => #{<<"redactedAttributes">> => Redacted}
    },
    [<<"address">>, <<"age">>, <<"email">>, <<"name">>] = lists:sort(AllRedacted),
    AllPrivateEvent = #{
        <<"kind">> => <<"user">>,
        <<"key">> => <<"user-key">>,
        <<"_meta">> => #{<<"redactedAttributes">> => AllRedacted}
    }.

context_without_field_attributes_is_unchanged(_) ->
    Context = #{
        kind => <<"user">>,
        key => <<"user-key">>,
        name => <<"Sandy">>,
        anonymous => false,
        private_attributes => [<<"email">>],
        attributes => #{<<"email">> => <<"e">>, <<"age">> => 3, <<"address">> => #{<<"city">> => <<"c">>}}
    },
    LegacyUser = ldclient_context:new_from_user(#{key => <<"user-key">>, anonymous => true, name => <<"Sandy">>,
        email => <<"e">>}),
    Expected = #{
        <<"kind">> => <<"user">>,
        <<"key">> => <<"user-key">>,
        <<"name">> => <<"Sandy">>,
        <<"anonymous">> => false,
        <<"age">> => 3,
        <<"address">> => #{<<"city">> => <<"c">>},
        <<"_meta">> => #{<<"redactedAttributes">> => [<<"email">>]}
    },
    ExpectedLegacyUser = #{<<"kind">> => <<"user">>, <<"key">> => <<"user-key">>, <<"anonymous">> => true,
        <<"name">> => <<"Sandy">>, <<"email">> => <<"e">>},
    ExpectedLegacyUserRedacted = #{<<"kind">> => <<"user">>, <<"key">> => <<"user-key">>, <<"anonymous">> => true,
        <<"_meta">> => #{<<"redactedAttributes">> => [<<"name">>, <<"email">>]}},
    %% Format each context for events.
    Events = format_for_events(Context),
    LegacyUserEvents = format_for_events(LegacyUser),
    %% The events are the same as before attributes with field names were left out.
    [Expected, Expected] = Events,
    [ExpectedLegacyUser, ExpectedLegacyUserRedacted] = LegacyUserEvents.

removed_attributes_log_one_warning_without_values(_) ->
    Single = #{kind => <<"user">>, key => <<"user-key">>, name => <<"Sandy">>,
        attributes => #{<<"key">> => <<"value-1">>, name => <<"value-2">>, <<"email">> => <<"value-3">>}},
    Multi = #{
        kind => <<"multi">>,
        <<"user">> => #{key => <<"user-key">>, attributes => #{kind => <<"value-1">>, <<"_meta">> => <<"value-2">>}},
        <<"org">> => #{key => <<"org-key">>, attributes => #{<<"anonymous">> => <<"value-3">>}}
    },
    %% The events keep every attribute of these contexts, or the attribute has the same value as its field.
    Quiet = [
        #{kind => <<"user">>, key => <<"user-key">>, attributes => #{name => <<"Sandy">>}},
        #{kind => <<"user">>, key => <<"user-key">>, attributes => #{<<"address">> => #{<<"key">> => <<"a">>}}},
        #{kind => <<"user">>, key => <<"user-key">>, name => <<"Sandy">>, attributes => #{<<"name">> => <<"Sandy">>}},
        ldclient_context:new_from_user(#{key => <<"user-key">>, anonymous => true})
    ],
    ExpectedSingleNames = #{<<"user">> => [<<"key">>, name]},
    ExpectedMultiNames = #{<<"user">> => [kind, <<"_meta">>], <<"org">> => [<<"anonymous">>]},
    %% Format each context once.
    {_, SingleWarnings} = ldclient_test_utils:removed_attribute_warnings(fun() ->
        ldclient_context_filter:format_context_for_event([], Single) end),
    {_, MultiWarnings} = ldclient_test_utils:removed_attribute_warnings(fun() ->
        ldclient_context_filter:format_context_for_event_with_anonyous_redaction([], Multi) end),
    {_, QuietWarnings} = ldclient_test_utils:removed_attribute_warnings(fun() -> [format_for_events(Context) || Context <- Quiet] end),
    %% Each call logs one warning. It names the removed attributes of each kind, but not their values.
    [{ExpectedSingleNames, SingleText}] = SingleWarnings,
    [{ExpectedMultiNames, MultiText}] = MultiWarnings,
    nomatch = string:find(SingleText, "value-"),
    nomatch = string:find(MultiText, "value-"),
    [] = QuietWarnings.
