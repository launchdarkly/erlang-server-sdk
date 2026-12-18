-module(ldclient_context_SUITE).

-include_lib("common_test/include/ct.hrl").

%% ct functions
-export([all/0]).
-export([init_per_suite/1]).
-export([end_per_suite/1]).
-export([init_per_testcase/2]).
-export([end_per_testcase/2]).

%% Tests
-export([
    can_make_single_kind_context/1,
    can_get_kind_of_single_kind_context/1,
    can_set_attribute_in_single_context/1,
    can_get_attribute_in_single_context/1,
    returns_null_for_missing_attribute_in_single_context/1,
    returns_null_for_invalid_attribute_reference/1,
    can_create_a_multi_context_from_singles/1,
    can_get_kinds_of_multi_context/1,
    can_get_kinds_of_multi_context_binary_kind/1,
    can_get_attribute_in_multi_context/1,
    multi_created_from_single_is_single/1,
    can_merge_multi_context_with_single_contexts/1,
    can_merge_multiple_multi_contexts/1,
    merging_multi_with_overlapping_kinds_uses_last/1,
    setting_attribute_by_atom_uses_binary/1,
    can_validate_kinds/1,
    can_set_built_in_attributes/1,
    can_create_single_from_map/1,
    map_without_kind_from_map_is_not_valid/1,
    can_create_multi_context_from_map/1,
    can_validate_single_context/1,
    can_validate_multi_context/1,
    name_that_is_not_a_string_is_not_valid/1,
    name_that_is_not_a_string_is_not_valid_in_multi_context/1,
    string_names_are_valid_and_null_names_are_treated_as_no_name/1,
    nil_and_undefined_names_are_treated_as_no_name/1,
    nil_and_undefined_names_get_null/1,
    invalid_contexts_are_described/1,
    reserved_attribute_names_are_not_valid_in_single_context/1,
    reserved_attribute_names_are_not_valid_in_multi_context_part/1,
    reserved_attribute_names_are_described/1,
    name_is_verified_before_reserved_attribute_names/1,
    reserved_names_in_nested_attributes_are_valid/1,
    set_puts_reserved_names_in_context_fields/1,
    set_with_meta_makes_the_context_invalid/1,
    new_from_map_drops_reserved_names_in_single_context/1,
    new_from_map_drops_reserved_names_in_multi_context_part/1,
    new_from_map_drops_reserved_names_without_top_level_fields/1,
    new_from_map_keeps_reserved_names_in_nested_attributes/1,
    can_set_private_attributes/1,
    can_get_built_in_attributes/1,
    can_encode_context_key/1,
    can_get_canonical_key/1,
    map_without_kind_is_not_valid/1,
    can_get_context_keys/1,
    can_create_context_from_json/1,
    returns_null_for_get_from_missing_context/1,
    returns_null_for_get_from_missing_attribute_in_present_context/1,
    can_get_key_from_contexts/1,
    can_set_all_attribute_types/1
]).

%%====================================================================
%% ct functions
%%====================================================================

all() ->
    [
        can_make_single_kind_context,
        can_get_kind_of_single_kind_context,
        can_set_attribute_in_single_context,
        can_get_attribute_in_single_context,
        returns_null_for_missing_attribute_in_single_context,
        returns_null_for_invalid_attribute_reference,
        can_create_a_multi_context_from_singles,
        can_get_kinds_of_multi_context,
        can_get_kinds_of_multi_context_binary_kind,
        can_get_attribute_in_multi_context,
        multi_created_from_single_is_single,
        can_merge_multi_context_with_single_contexts,
        can_merge_multiple_multi_contexts,
        merging_multi_with_overlapping_kinds_uses_last,
        setting_attribute_by_atom_uses_binary,
        can_validate_kinds,
        can_set_built_in_attributes,
        can_create_single_from_map,
        map_without_kind_from_map_is_not_valid,
        can_create_multi_context_from_map,
        can_validate_single_context,
        can_validate_multi_context,
        name_that_is_not_a_string_is_not_valid,
        name_that_is_not_a_string_is_not_valid_in_multi_context,
        string_names_are_valid_and_null_names_are_treated_as_no_name,
        nil_and_undefined_names_are_treated_as_no_name,
        nil_and_undefined_names_get_null,
        invalid_contexts_are_described,
        reserved_attribute_names_are_not_valid_in_single_context,
        reserved_attribute_names_are_not_valid_in_multi_context_part,
        reserved_attribute_names_are_described,
        name_is_verified_before_reserved_attribute_names,
        reserved_names_in_nested_attributes_are_valid,
        set_puts_reserved_names_in_context_fields,
        set_with_meta_makes_the_context_invalid,
        new_from_map_drops_reserved_names_in_single_context,
        new_from_map_drops_reserved_names_in_multi_context_part,
        new_from_map_drops_reserved_names_without_top_level_fields,
        new_from_map_keeps_reserved_names_in_nested_attributes,
        can_set_private_attributes,
        can_get_built_in_attributes,
        can_encode_context_key,
        can_get_canonical_key,
        map_without_kind_is_not_valid,
        can_get_context_keys,
        can_create_context_from_json,
        returns_null_for_get_from_missing_context,
        returns_null_for_get_from_missing_attribute_in_present_context,
        can_get_key_from_contexts,
        can_set_all_attribute_types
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

%% The names of context fields. The attributes map must not use them.
reserved_binary_names() ->
    [<<"key">>, <<"kind">>, <<"anonymous">>, <<"name">>, <<"private_attributes">>, <<"_meta">>].

%% Event output converts atom keys to binaries, so the atom forms are reserved too.
reserved_names() ->
    reserved_binary_names() ++ [key, kind, anonymous, name, private_attributes, '_meta'].

name_binary(Name) when is_atom(Name) -> atom_to_binary(Name);
name_binary(Name) -> Name.

%% A value for a reserved name in an attributes map. Each value differs from the top-level field in the tests.
reserved_name_value(Name) ->
    case name_binary(Name) of
        <<"key">> -> <<"attribute-key">>;
        <<"kind">> -> <<"attribute-kind">>;
        <<"anonymous">> -> true;
        <<"name">> -> <<"attribute-name">>;
        <<"private_attributes">> -> [<<"plan">>];
        <<"_meta">> -> #{<<"privateAttributes">> => [<<"plan">>]}
    end.

%% Values that are not strings. "Sandy" is a list, the same as an Elixir charlist. The atoms null, nil and
%% undefined are the same as no name, so they are not in this list.
names_that_are_not_strings() ->
    [123, 1.5, true, false, 'Sandy', 'Nil', "nil", "Sandy", [], [<<"Sandy">>], #{<<"first">> => <<"Sandy">>}].

%% A multi-context with a user and an org context.
user_and_org() ->
    ldclient_context:new_multi_from([
        ldclient_context:new(<<"user-key">>),
        ldclient_context:new(<<"org-key">>, <<"org">>)
    ]).

%%====================================================================
%% Tests
%%====================================================================

can_make_single_kind_context(_) ->
    #{key := <<"user-key">>, kind := <<"user">>} = ldclient_context:new(<<"user-key">>),
    #{key := <<"org-key">>, kind := <<"org">>} = ldclient_context:new(<<"org-key">>, <<"org">>).

can_get_kind_of_single_kind_context(_) ->
    [<<"user">>] = ldclient_context:get_kinds(ldclient_context:new(<<"user-key">>)),
    [<<"org">>] = ldclient_context:get_kinds(ldclient_context:new(<<"org-key">>, <<"org">>)).

can_set_attribute_in_single_context(_) ->
    #{key := <<"user-key">>, kind := <<"user">>, attributes := #{<<"myAttribute">> := <<"myValue">>}} =
        ldclient_context:set(<<"myAttribute">>, <<"myValue">>, ldclient_context:new(<<"user-key">>)),
    #{key := <<"org-key">>, kind := <<"org">>, attributes := #{<<"myAttribute">> := <<"myValue">>}} =
        ldclient_context:set(<<"myAttribute">>, <<"myValue">>, ldclient_context:new(<<"org-key">>, <<"org">>)).

can_get_attribute_in_single_context(_) ->
    <<"myValue">> = ldclient_context:get(<<"user">>, <<"/myAttribute">>,
        #{kind => <<"user">>, key => <<"my-key">>, attributes => #{<<"myAttribute">> => <<"myValue">>}}),
    %% Works with a pre-processed attribute as well.
    <<"myValue">> = ldclient_context:get(<<"user">>, ldclient_attribute_reference:new(<<"/myAttribute">>),
        #{kind => <<"user">>, key => <<"my-key">>, attributes => #{<<"myAttribute">> => <<"myValue">>}}),
    <<"myValue">> = ldclient_context:get(<<"user">>, <<"/myContainer/myAttribute">>,
        #{kind => <<"user">>, key => <<"my-key">>,
            attributes => #{<<"myContainer">> => #{<<"myAttribute">> => <<"myValue">>}}}).

returns_null_for_missing_attribute_in_single_context(_) ->
    null = ldclient_context:get(<<"user">>, <<"/myPotato">>,
        #{kind => <<"user">>, <<"myAttribute">> => <<"myValue">>, key => <<"my-key">>}),
    null = ldclient_context:get(<<"user">>, <<"/myContainer/myPotato">>,
        #{kind => <<"user">>, <<"myContainer">> => #{<<"myAttribute">> => <<"myValue">>}, key => <<"my-key">>}).

returns_null_for_get_from_missing_context(_) ->
    null = ldclient_context:get(<<"user">>, <<"/myPotato">>,
        #{kind => <<"multi">>, <<"org">> => #{<<"key">> => <<"org-key">>}}).

returns_null_for_get_from_missing_attribute_in_present_context(_) ->
    null = ldclient_context:get(<<"org">>, <<"/myPotato">>,
        #{kind => <<"multi">>, <<"org">> => #{<<"key">> => <<"org-key">>}}).

returns_null_for_invalid_attribute_reference(_) ->
    null = ldclient_context:get(<<"user">>, <<"/myAttribute/">>,
        #{kind => <<"user">>, <<"myAttribute">> => <<"myValue">>, key => <<"my-key">>}),
    null = ldclient_context:get(<<"user">>, <<"/myContainer/myAttribute~3">>,
        #{kind => <<"user">>, <<"myContainer">> => #{<<"myAttribute">> => <<"myValue">>}, key => <<"my-key">>}).

can_create_a_multi_context_from_singles(_) ->
    #{kind := <<"multi">>, <<"user">> := #{key := <<"user-key">>}, <<"org">> := #{key := <<"org-key">>}} =
        ldclient_context:new_multi_from([
            ldclient_context:new(<<"user-key">>),
            ldclient_context:new(<<"org-key">>, <<"org">>)]).

multi_created_from_single_is_single(_) ->
    %% If you attempt to create a multi context from a single context, then you just get that same single context back.
    #{kind := <<"org">>, key := <<"org-key">>} =
        ldclient_context:new_multi_from([ldclient_context:new(<<"org-key">>, <<"org">>)]).

can_merge_multi_context_with_single_contexts(_) ->
    %% Create an initial multi context
    MultiContext = ldclient_context:new_multi_from([
        ldclient_context:new(<<"user-key">>),
        ldclient_context:new(<<"org-key">>, <<"org">>)
    ]),
    %% Merge the multi context with a new single context
    MergedContext = ldclient_context:new_multi_from([
        MultiContext,
        ldclient_context:new(<<"device-key">>, <<"device">>)
    ]),
    %% Verify the result is a flattened multi context with all three kinds
    #{
        kind := <<"multi">>,
        <<"user">> := #{key := <<"user-key">>},
        <<"org">> := #{key := <<"org-key">>},
        <<"device">> := #{key := <<"device-key">>}
    } = MergedContext,
    %% Verify it's valid
    true = ldclient_context:is_valid(MergedContext),
    %% Verify get_kinds returns all three kinds
    Kinds = ldclient_context:get_kinds(MergedContext),
    true = lists:member(<<"user">>, Kinds),
    true = lists:member(<<"org">>, Kinds),
    true = lists:member(<<"device">>, Kinds).

can_merge_multiple_multi_contexts(_) ->
    %% Create two multi contexts
    Multi1 = ldclient_context:new_multi_from([
        ldclient_context:new(<<"user-key">>),
        ldclient_context:new(<<"org-key">>, <<"org">>)
    ]),
    Multi2 = ldclient_context:new_multi_from([
        ldclient_context:new(<<"device-key">>, <<"device">>),
        ldclient_context:new(<<"app-key">>, <<"app">>)
    ]),
    %% Merge both multi contexts
    MergedContext = ldclient_context:new_multi_from([Multi1, Multi2]),
    %% Verify the result is a flattened multi context with all four kinds
    #{
        kind := <<"multi">>,
        <<"user">> := #{key := <<"user-key">>},
        <<"org">> := #{key := <<"org-key">>},
        <<"device">> := #{key := <<"device-key">>},
        <<"app">> := #{key := <<"app-key">>}
    } = MergedContext,
    %% Verify it's valid
    true = ldclient_context:is_valid(MergedContext).

merging_multi_with_overlapping_kinds_uses_last(_) ->
    %% Create a multi context with user and org
    Multi1 = ldclient_context:new_multi_from([
        ldclient_context:new(<<"user-key-1">>),
        ldclient_context:new(<<"org-key">>, <<"org">>)
    ]),
    %% Create a single user context with a different key
    UserContext = ldclient_context:new(<<"user-key-2">>),
    %% Merge - the later user context should override the earlier one
    MergedContext = ldclient_context:new_multi_from([Multi1, UserContext]),
    %% Verify the user key is from the second context
    #{
        kind := <<"multi">>,
        <<"user">> := #{key := <<"user-key-2">>},
        <<"org">> := #{key := <<"org-key">>}
    } = MergedContext.

can_get_kinds_of_multi_context(_) ->
    [<<"org">>, <<"user">>] =
        ldclient_context:get_kinds(#{
            kind => <<"multi">>,
            <<"user">> => #{key => <<"user-key">>},
            <<"org">> => #{key => <<"org-key">>}}).

can_get_kinds_of_multi_context_binary_kind(_) ->
    [<<"org">>, <<"user">>] =
        ldclient_context:get_kinds(#{
            <<"kind">> => <<"multi">>,
            <<"user">> => #{key => <<"user-key">>},
            <<"org">> => #{key => <<"org-key">>}}).

can_get_attribute_in_multi_context(_) ->
    MultiContext = #{
        kind => <<"multi">>,
        <<"user">> => #{key => <<"user-key">>, attributes => #{<<"firstName">> => <<"Bob">>}},
        <<"org">> => #{key => <<"org-key">>, attributes => #{<<"detail">> => #{<<"name">> => <<"LaunchDarkly">>}}}},
    <<"Bob">> = ldclient_context:get(<<"user">>, <<"firstName">>, MultiContext),
    <<"LaunchDarkly">> = ldclient_context:get(<<"org">>, <<"/detail/name">>, MultiContext).

setting_attribute_by_atom_uses_binary(_) ->
    #{key := <<"user-key">>, kind := <<"user">>, attributes := #{<<"myAttribute">> := <<"myValue">>}} =
        ldclient_context:set(myAttribute, <<"myValue">>, ldclient_context:new(<<"user-key">>)),
    #{key := <<"org-key">>, kind := <<"org">>, attributes := #{<<"myAttribute">> := <<"myValue">>}} =
        ldclient_context:set(myAttribute, <<"myValue">>, ldclient_context:new(<<"org-key">>, <<"org">>)).

can_validate_kinds(_) ->
    ok = ldclient_context:validate_kind(<<"user">>),
    ok = ldclient_context:validate_kind(<<"org">>),
    ok = ldclient_context:validate_kind(<<"_._">>),
    {error, _} = ldclient_context:validate_kind(<<"kind">>),
    {error, _} = ldclient_context:validate_kind(<<" ">>),
    {error, _} = ldclient_context:validate_kind(<<>>),
    {error, _} = ldclient_context:validate_kind(<<"">>),
    ok = ldclient_context:validate_kind(<<"0123456789ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz._-">>),
    lists:foreach(fun(Grapheme) ->
        {error, _} = ldclient_context:validate_kind(Grapheme)
                  end,
        [
            <<"$"/utf8>>, <<"%"/utf8>>, <<"&"/utf8>>, <<"'"/utf8>>, <<"("/utf8>>, <<")"/utf8>>, <<"*"/utf8>>,
            <<"+"/utf8>>, <<","/utf8>>, <<"/"/utf8>>, <<":"/utf8>>, <<";"/utf8>>, <<"<"/utf8>>, <<"="/utf8>>,
            <<">"/utf8>>, <<"?"/utf8>>, <<"@"/utf8>>, <<"["/utf8>>, <<"\\"/utf8>>, <<"]"/utf8>>, <<"^"/utf8>>,
            <<"`"/utf8>>, <<"{"/utf8>>, <<"|"/utf8>>, <<"}"/utf8>>, <<"~"/utf8>>, <<" "/utf8>>, <<"¡"/utf8>>,
            <<"¢"/utf8>>, <<"£"/utf8>>, <<"¤"/utf8>>, <<"¥"/utf8>>, <<"¦"/utf8>>, <<"§"/utf8>>, <<"¨"/utf8>>,
            <<"©"/utf8>>, <<"ª"/utf8>>, <<"«"/utf8>>, <<"¬"/utf8>>, <<"®"/utf8>>, <<"¯"/utf8>>, <<"°"/utf8>>,
            <<"±"/utf8>>, <<"²"/utf8>>, <<"³"/utf8>>, <<"´"/utf8>>, <<"µ"/utf8>>, <<"¶"/utf8>>, <<"·"/utf8>>,
            <<"¸"/utf8>>, <<"¹"/utf8>>, <<"º"/utf8>>, <<"»"/utf8>>, <<"¼"/utf8>>, <<"½"/utf8>>, <<"¾"/utf8>>,
            <<"¿"/utf8>>, <<"À"/utf8>>, <<"汉"/utf8>>, <<"字"/utf8>>, <<"#"/utf8>>
        ]).

can_set_built_in_attributes(_) ->
    #{key := <<"after-key">>} = ldclient_context:set(key, <<"after-key">>, ldclient_context:new(<<"before-key">>)),
    #{key := <<"after-key">>} = ldclient_context:set(<<"key">>, <<"after-key">>, ldclient_context:new(<<"before-key">>)),
    #{kind := <<"after-kind">>} = ldclient_context:set(kind, <<"after-kind">>,
        ldclient_context:new(<<"key">>, <<"before-kind">>)),
    #{kind := <<"after-kind">>} = ldclient_context:set(<<"kind">>, <<"after-kind">>,
        ldclient_context:new(<<"key">>, <<"before-kind">>)),
    #{anonymous := false} = ldclient_context:set(anonymous, false, ldclient_context:new(<<"before-key">>)),
    #{anonymous := true} = ldclient_context:set(<<"anonymous">>, true, ldclient_context:new(<<"before-key">>)),
    #{private_attributes := []} = ldclient_context:set(private_attributes, [], ldclient_context:new(<<"before-key">>)),
    #{private_attributes := []} = ldclient_context:set(<<"private_attributes">>, [],
        ldclient_context:new(<<"before-key">>)).

can_create_single_from_map(_) ->
    #{key := <<"my-key">>, kind := <<"the-kind">>} = WithAtomKind =
        ldclient_context:new_from_map(#{key => <<"my-key">>, kind => <<"the-kind">>}),
    true = ldclient_context:is_valid(WithAtomKind),
    #{key := <<"my-key">>, kind := <<"the-kind">>} = WithBinaryKind =
        ldclient_context:new_from_map(#{<<"key">> => <<"my-key">>, <<"kind">> => <<"the-kind">>}),
    true = ldclient_context:is_valid(WithBinaryKind),
    #{key := <<"my-key">>, kind := <<"user">>, attributes := #{<<"nested">> := #{
        <<"deeper">> := #{
            <<"value">> := <<"my-value">>
        }
    }}} = ldclient_context:new_from_map(#{key => <<"my-key">>, kind => <<"user">>, <<"attributes">> => #{nested => #{
        deeper => #{
            value => <<"my-value">>
        }
    }}}).

%% new_from_map/1 does not give a kind to a map that has no kind. The result is not valid.
map_without_kind_from_map_is_not_valid(_) ->
    Cases = [
        {#{key => <<"my-key">>}, #{key => <<"my-key">>}},
        {#{<<"key">> => <<"my-key">>}, #{key => <<"my-key">>}},
        {#{key => <<"my-key">>, <<"name">> => <<"the-name">>, attributes => #{nested => #{deeper => 1}}},
            #{key => <<"my-key">>, name => <<"the-name">>, attributes => #{<<"nested">> => #{<<"deeper">> => 1}}}}
    ],
    lists:foreach(fun({Map, Expected}) ->
        Context = ldclient_context:new_from_map(Map),
        {Expected, Map} = {Context, Map},
        {false, Map} = {ldclient_context:is_valid(Context), Map},
        {{error, <<"the context has no kind">>}, Map} = {ldclient_context:validate(Context), Map}
    end, Cases).

can_create_multi_context_from_map(_) ->
    #{
        kind := <<"multi">>,
        <<"meal">> := #{
            key := <<"user-key">>,
            name := <<"the-name">>,
            attributes := #{
                <<"potato">> := #{
                    <<"bacon">> := true,
                    <<"cheese">> := true
                }
            }
        },
        <<"location">> := #{
            key := <<"location-key">>
        }
    } = ldclient_context:new_from_map(#{
        kind => <<"multi">>,
        <<"meal">> => #{
            key => <<"user-key">>,
            <<"name">> => <<"the-name">>, %% Key that will become an atom.
            attributes => #{
                potato => #{ %% Key that will become a binary.
                    <<"bacon">> => true,
                    <<"cheese">> => true
                }
            }
        },
        <<"location">> => #{
            key => <<"location-key">>
        }
    }),
    %% The kind can have a binary key.
    #{
        kind := <<"multi">>,
        <<"user">> := #{key := <<"user-key">>},
        <<"org">> := #{key := <<"org-key">>}
    } = WithBinaryKind = ldclient_context:new_from_map(#{
        <<"kind">> => <<"multi">>,
        <<"user">> => #{<<"key">> => <<"user-key">>},
        <<"org">> => #{key => <<"org-key">>}
    }),
    3 = map_size(WithBinaryKind),
    true = ldclient_context:is_valid(WithBinaryKind).

can_validate_single_context(_) ->
    false = ldclient_context:is_valid(#{key => <<"good-key">>}),
    true = ldclient_context:is_valid(#{key => <<"good-key">>, kind => <<"good-kind">>}),
    false = ldclient_context:is_valid(#{key => <<>>, kind => <<"good-kind">>}),
    false = ldclient_context:is_valid(#{key => 17, kind => <<"good-kind">>}),
    false = ldclient_context:is_valid(#{key => <<"good-key">>, kind => <<"bad$kind">>}),
    false = ldclient_context:is_valid(#{key => <<>>}).

can_validate_multi_context(_) ->
    true = ldclient_context:is_valid(#{
        kind => <<"multi">>,
        <<"user">> => #{key => <<"user-key">>},
        <<"org">> => #{key => <<"org-key">>}
    }),
    false = ldclient_context:is_valid(#{
        kind => <<"multi">>,
        <<"user">> => <<"not-a-context">>,
        <<"org">> => #{key => <<"org-key">>}
    }),
    false = ldclient_context:is_valid(#{
        kind => <<"multi">>,
        <<"us$er">> => #{key => <<"user-key">>},
        <<"org">> => #{key => <<"org-key">>}
    }),
    %% Each context of a multi-context must have a key that is not empty.
    false = ldclient_context:is_valid(#{
        kind => <<"multi">>,
        <<"user">> => #{key => <<>>},
        <<"org">> => #{key => <<"org-key">>}
    }).

%% set/3 and new_from_map/1 put the value in the name field. The context is then not valid.
name_that_is_not_a_string_is_not_valid(_) ->
    UserDescription = <<"the name of the \"user\" context is not a string">>,
    OrgDescription = <<"the name of the \"org\" context is not a string">>,
    lists:foreach(fun(Name) ->
        Cases = [
            {#{kind => <<"user">>, key => <<"user-key">>, name => Name}, UserDescription},
            {ldclient_context:set(name, Name, ldclient_context:new(<<"user-key">>)), UserDescription},
            {ldclient_context:set(<<"name">>, Name, ldclient_context:new(<<"user-key">>)), UserDescription},
            {ldclient_context:set(<<"org">>, name, Name, ldclient_context:new(<<"org-key">>, <<"org">>)),
                OrgDescription},
            {ldclient_context:new_from_map(#{kind => <<"user">>, key => <<"user-key">>, name => Name}),
                UserDescription},
            {ldclient_context:new_from_map(#{<<"kind">> => <<"org">>, <<"key">> => <<"org-key">>, <<"name">> => Name}),
                OrgDescription}
        ],
        lists:foreach(fun({Context, Description}) ->
            #{name := Name} = Context,
            {{error, Description}, Context} = {ldclient_context:validate(Context), Context},
            {false, Context} = {ldclient_context:is_valid(Context), Context}
        end, Cases)
    end, names_that_are_not_strings()).

name_that_is_not_a_string_is_not_valid_in_multi_context(_) ->
    Description = <<"in the multi-context, the name of the \"org\" context is not a string">>,
    lists:foreach(fun(Name) ->
        Cases = [
            #{
                kind => <<"multi">>,
                <<"user">> => #{key => <<"user-key">>, name => <<"Sandy">>},
                <<"org">> => #{key => <<"org-key">>, name => Name}
            },
            ldclient_context:set(<<"org">>, name, Name, user_and_org()),
            ldclient_context:set(<<"org">>, <<"name">>, Name, user_and_org()),
            ldclient_context:new_multi_from([
                ldclient_context:new(<<"user-key">>),
                ldclient_context:set(name, Name, ldclient_context:new(<<"org-key">>, <<"org">>))
            ]),
            ldclient_context:new_from_map(#{
                kind => <<"multi">>,
                user => #{key => <<"user-key">>},
                org => #{key => <<"org-key">>, <<"name">> => Name}
            })
        ],
        lists:foreach(fun(Context) ->
            #{<<"org">> := #{name := Name}} = Context,
            {{error, Description}, Context} = {ldclient_context:validate(Context), Context},
            {false, Context} = {ldclient_context:is_valid(Context), Context}
        end, Cases)
    end, names_that_are_not_strings()).

%% A binary name is valid, and so is no name. The SDK treats a null name as no name. JSON null decodes to null.
string_names_are_valid_and_null_names_are_treated_as_no_name(_) ->
    lists:foreach(fun(Name) ->
        Cases = [
            #{kind => <<"user">>, key => <<"user-key">>, name => Name},
            ldclient_context:set(name, Name, ldclient_context:new(<<"user-key">>)),
            ldclient_context:set(<<"name">>, Name, ldclient_context:new(<<"user-key">>)),
            ldclient_context:new_from_map(#{<<"kind">> => <<"user">>, <<"key">> => <<"user-key">>, <<"name">> => Name}),
            #{
                kind => <<"multi">>,
                <<"user">> => #{key => <<"user-key">>, name => Name},
                <<"org">> => #{key => <<"org-key">>, name => Name}
            },
            ldclient_context:set(<<"org">>, name, Name, user_and_org())
        ],
        lists:foreach(fun(Context) ->
            {ok, Context} = {ldclient_context:validate(Context), Context},
            {true, Context} = {ldclient_context:is_valid(Context), Context}
        end, Cases)
    end, [<<"Sandy">>, <<>>, null]),
    ok = ldclient_context:validate(ldclient_context:new(<<"user-key">>)),
    ok = ldclient_context:validate(user_and_org()),
    SingleJson = jsx:decode(<<"{\"kind\": \"user\", \"key\": \"user-key\", \"name\": null}">>, [return_maps]),
    MultiJson = jsx:decode(<<
        "{\"kind\": \"multi\", \"user\": {\"key\": \"user-key\"}, \"org\": {\"key\": \"org-key\", \"name\": null}}"
    >>, [return_maps]),
    #{name := null} = FromJson = ldclient_context:new_from_json(SingleJson),
    ok = ldclient_context:validate(FromJson),
    #{name := null} = FromMap = ldclient_context:new_from_map(SingleJson),
    ok = ldclient_context:validate(FromMap),
    #{<<"org">> := #{name := null}} = MultiFromJson = ldclient_context:new_from_json(MultiJson),
    ok = ldclient_context:validate(MultiFromJson),
    #{<<"org">> := #{name := null}} = MultiFromMap = ldclient_context:new_from_map(MultiJson),
    ok = ldclient_context:validate(MultiFromMap).

%% The SDK treats the Elixir nil and the Erlang undefined as no name. set/3, set/4 and new_from_map/1 keep the
%% value as given, and validation accepts the context.
nil_and_undefined_names_are_treated_as_no_name(_) ->
    lists:foreach(fun(Name) ->
        SingleCases = [
            #{kind => <<"user">>, key => <<"user-key">>, name => Name},
            ldclient_context:set(name, Name, ldclient_context:new(<<"user-key">>)),
            ldclient_context:set(<<"name">>, Name, ldclient_context:new(<<"user-key">>)),
            ldclient_context:set(<<"org">>, name, Name, ldclient_context:new(<<"org-key">>, <<"org">>)),
            ldclient_context:new_from_map(#{kind => <<"user">>, key => <<"user-key">>, name => Name}),
            ldclient_context:new_from_map(#{<<"kind">> => <<"org">>, <<"key">> => <<"org-key">>, <<"name">> => Name})
        ],
        MultiCases = [
            #{
                kind => <<"multi">>,
                <<"user">> => #{key => <<"user-key">>, name => <<"Sandy">>},
                <<"org">> => #{key => <<"org-key">>, name => Name}
            },
            ldclient_context:set(<<"org">>, name, Name, user_and_org()),
            ldclient_context:set(<<"org">>, <<"name">>, Name, user_and_org()),
            ldclient_context:new_multi_from([
                ldclient_context:new(<<"user-key">>),
                ldclient_context:set(name, Name, ldclient_context:new(<<"org-key">>, <<"org">>))
            ]),
            ldclient_context:new_from_map(#{
                kind => <<"multi">>,
                user => #{key => <<"user-key">>},
                org => #{key => <<"org-key">>, <<"name">> => Name}
            })
        ],
        lists:foreach(fun(Context) ->
            #{name := Name} = Context,
            {ok, Context} = {ldclient_context:validate(Context), Context},
            {true, Context} = {ldclient_context:is_valid(Context), Context}
        end, SingleCases),
        lists:foreach(fun(Context) ->
            #{<<"org">> := #{name := Name}} = Context,
            {ok, Context} = {ldclient_context:validate(Context), Context},
            {true, Context} = {ldclient_context:is_valid(Context), Context}
        end, MultiCases)
    end, [nil, undefined]).

%% For a nil or an undefined name, get/3 returns null, the same as for a context without a name.
nil_and_undefined_names_get_null(_) ->
    lists:foreach(fun(Name) ->
        Single = ldclient_context:set(name, Name, ldclient_context:new(<<"user-key">>)),
        Multi = ldclient_context:set(<<"org">>, name, Name, user_and_org()),
        {null, Name} = {ldclient_context:get(<<"user">>, <<"name">>, Single), Name},
        {null, Name} = {ldclient_context:get(<<"user">>, ldclient_attribute_reference:new(<<"/name">>), Single), Name},
        {null, Name} = {ldclient_context:get(<<"org">>, <<"name">>, Multi), Name},
        %% The other attributes do not change.
        <<"user-key">> = ldclient_context:get(<<"user">>, <<"key">>, Single),
        <<"org-key">> = ldclient_context:get(<<"org">>, <<"key">>, Multi)
    end, [nil, undefined, null]),
    null = ldclient_context:get(<<"user">>, <<"name">>, ldclient_context:new(<<"user-key">>)),
    %% The strings "nil" and "undefined" are names.
    <<"nil">> = ldclient_context:get(<<"user">>, <<"name">>,
        ldclient_context:set(name, <<"nil">>, ldclient_context:new(<<"user-key">>))),
    <<"undefined">> = ldclient_context:get(<<"user">>, <<"name">>,
        ldclient_context:set(name, <<"undefined">>, ldclient_context:new(<<"user-key">>))).

%% The description of an invalid context says what is wrong with it. It
%% does not contain the key or other values of the context.
invalid_contexts_are_described(_) ->
    ok = ldclient_context:validate(ldclient_context:new(<<"user-key">>)),
    ok = ldclient_context:validate(ldclient_context:new_multi_from([
        ldclient_context:new(<<"user-key">>),
        ldclient_context:new(<<"org-key">>, <<"org">>)
    ])),
    Cases = [
        {not_a_context, <<"the context is not a map">>},
        {#{key => <<"user-key">>}, <<"the context has no kind">>},
        {#{kind => user, key => <<"user-key">>}, <<"the context kind is not a binary">>},
        {#{kind => <<>>, key => <<"user-key">>}, <<"the context kind is empty">>},
        {#{kind => <<"kind">>, key => <<"user-key">>}, <<"the context kind cannot be \"kind\"">>},
        {#{kind => <<"bad$kind">>, key => <<"user-key">>},
            <<"the context kind has characters that are not allowed">>},
        {#{kind => <<"user">>}, <<"the context has no key">>},
        {#{kind => <<"user">>, key => 17}, <<"the context key is not a binary">>},
        {#{kind => <<"user">>, key => <<>>}, <<"the context key is empty">>},
        {#{kind => <<"multi">>, <<"user">> => #{key => <<>>}},
            <<"in the multi-context, the context key is empty">>},
        {#{kind => <<"multi">>, <<"org">> => <<"not-a-context">>},
            <<"in the multi-context, the context is not a map">>},
        {#{kind => <<"multi">>, <<"us$er">> => #{key => <<"user-key">>}},
            <<"in the multi-context, the context kind has characters that are not allowed">>},
        {#{kind => <<"user">>, key => <<"user-key">>, name => 123},
            <<"the name of the \"user\" context is not a string">>},
        {#{kind => <<"multi">>, <<"user">> => #{key => <<"user-key">>}, <<"org">> => #{key => <<"org-key">>, name => 123}},
            <<"in the multi-context, the name of the \"org\" context is not a string">>},
        %% The kind and the key are verified before the name.
        {#{kind => <<"user">>, key => <<>>, name => 123}, <<"the context key is empty">>},
        {#{kind => <<"bad$kind">>, key => <<"user-key">>, name => 123},
            <<"the context kind has characters that are not allowed">>}
    ],
    lists:foreach(fun({Context, Description}) ->
        {{error, Description}, Context} = {ldclient_context:validate(Context), Context},
        {false, Context} = {ldclient_context:is_valid(Context), Context}
    end, Cases).

reserved_attribute_names_are_not_valid_in_single_context(_) ->
    lists:foreach(fun(Name) ->
        Context = #{
            kind => <<"user">>,
            key => <<"user-key">>,
            attributes => #{Name => <<"attribute-value">>, <<"email">> => <<"user@example.com">>}
        },
        Description = <<"the attributes map of the \"user\" context uses reserved names: ",
            (name_binary(Name))/binary>>,
        {{error, Description}, Name} = {ldclient_context:validate(Context), Name},
        {false, Name} = {ldclient_context:is_valid(Context), Name}
    end, reserved_names()).

reserved_attribute_names_are_not_valid_in_multi_context_part(_) ->
    lists:foreach(fun(Name) ->
        Context = #{
            kind => <<"multi">>,
            <<"user">> => #{key => <<"user-key">>, attributes => #{<<"email">> => <<"user@example.com">>}},
            <<"org">> => #{key => <<"org-key">>, attributes => #{Name => <<"attribute-value">>}}
        },
        Description = <<"in the multi-context, the attributes map of the \"org\" context uses reserved names: ",
            (name_binary(Name))/binary>>,
        {{error, Description}, Name} = {ldclient_context:validate(Context), Name},
        {false, Name} = {ldclient_context:is_valid(Context), Name}
    end, reserved_names()).

%% The description gives the reserved names for each kind. It does not contain the attribute values.
reserved_attribute_names_are_described(_) ->
    Cases = [
        {#{kind => <<"user">>, key => <<"user-key">>,
            attributes => #{name => <<"Sandy">>, <<"key">> => <<"other-key">>, <<"email">> => <<"e">>}},
            <<"the attributes map of the \"user\" context uses reserved names: key, name">>},
        %% The atom and the binary form of one name give that name one time.
        {#{kind => <<"user">>, key => <<"user-key">>,
            attributes => #{name => <<"Sandy">>, <<"name">> => <<"Sandy">>}},
            <<"the attributes map of the \"user\" context uses reserved names: name">>},
        {#{kind => <<"multi">>,
            <<"user">> => #{key => <<"user-key">>, attributes => #{name => <<"Sandy">>}},
            <<"device">> => #{key => <<"device-key">>, attributes => #{<<"model">> => <<"m">>}},
            <<"org">> => #{key => <<"org-key">>, attributes => #{'_meta' => #{}, <<"kind">> => <<"x">>}}},
            <<"in the multi-context, the attributes map of the \"org\" context uses reserved names: kind, _meta; "
                "the attributes map of the \"user\" context uses reserved names: name">>},
        %% The kinds and the keys are verified first.
        {#{kind => <<"user">>, key => <<>>, attributes => #{<<"name">> => <<"Sandy">>}},
            <<"the context key is empty">>},
        {#{kind => <<"bad$kind">>, key => <<"user-key">>, attributes => #{<<"name">> => <<"Sandy">>}},
            <<"the context kind has characters that are not allowed">>},
        {#{kind => <<"multi">>,
            <<"user">> => #{key => <<"user-key">>, attributes => #{<<"name">> => <<"Sandy">>}},
            <<"org">> => #{key => <<>>}},
            <<"in the multi-context, the context key is empty">>}
    ],
    lists:foreach(fun({Context, Description}) ->
        {{error, Description}, Context} = {ldclient_context:validate(Context), Context},
        {false, Context} = {ldclient_context:is_valid(Context), Context}
    end, Cases).

%% The kind, the key and the name of each context are verified before the attributes maps. For a context with a
%% name that is not a string and reserved names in its attributes map, the description gives the name problem.
name_is_verified_before_reserved_attribute_names(_) ->
    Cases = [
        {#{kind => <<"user">>, key => <<"user-key">>, name => 123,
            attributes => #{<<"name">> => <<"Sandy">>, key => <<"other-key">>}},
            <<"the name of the \"user\" context is not a string">>},
        {#{kind => <<"user">>, key => <<"user-key">>, name => "Sandy", attributes => #{name => <<"Sandy">>}},
            <<"the name of the \"user\" context is not a string">>},
        {#{kind => <<"multi">>,
            <<"user">> => #{key => <<"user-key">>},
            <<"org">> => #{key => <<"org-key">>, name => 123, attributes => #{<<"_meta">> => #{}}}},
            <<"in the multi-context, the name of the \"org\" context is not a string">>},
        %% The reserved names are in the other context. The fields of all the contexts are verified first, so
        %% the description gives the name problem.
        {#{kind => <<"multi">>,
            <<"user">> => #{key => <<"user-key">>, attributes => #{<<"name">> => <<"Sandy">>}},
            <<"org">> => #{key => <<"org-key">>, name => 123}},
            <<"in the multi-context, the name of the \"org\" context is not a string">>},
        {#{kind => <<"multi">>,
            <<"user">> => #{key => <<"user-key">>, name => 123},
            <<"org">> => #{key => <<"org-key">>, attributes => #{<<"name">> => <<"Sandy">>}}},
            <<"in the multi-context, the name of the \"user\" context is not a string">>},
        %% The SDK treats a null, nil or undefined name as no name, so the attributes map is verified.
        {#{kind => <<"user">>, key => <<"user-key">>, name => nil, attributes => #{<<"name">> => <<"Sandy">>}},
            <<"the attributes map of the \"user\" context uses reserved names: name">>},
        {#{kind => <<"multi">>,
            <<"user">> => #{key => <<"user-key">>, name => undefined},
            <<"org">> => #{key => <<"org-key">>, name => null, attributes => #{name => <<"Sandy">>}}},
            <<"in the multi-context, the attributes map of the \"org\" context uses reserved names: name">>}
    ],
    lists:foreach(fun({Context, Description}) ->
        {{error, Description}, Context} = {ldclient_context:validate(Context), Context},
        {false, Context} = {ldclient_context:is_valid(Context), Context}
    end, Cases).

reserved_names_in_nested_attributes_are_valid(_) ->
    %% Only the top level of the attributes map holds context attributes.
    %% A custom object can use any names for its own members.
    Nested = maps:from_list([{Name, <<"nested-value">>} || Name <- reserved_binary_names()]),
    Attributes = #{
        <<"address">> => Nested,
        <<"history">> => [Nested, #{<<"detail">> => Nested}]
    },
    ok = ldclient_context:validate(#{
        kind => <<"user">>,
        key => <<"user-key">>,
        attributes => Attributes
    }),
    ok = ldclient_context:validate(#{
        kind => <<"multi">>,
        <<"user">> => #{key => <<"user-key">>, attributes => Attributes},
        <<"org">> => #{key => <<"org-key">>, attributes => Attributes}
    }).

set_puts_reserved_names_in_context_fields(_) ->
    Single = ldclient_context:set(<<"private_attributes">>, [<<"email">>],
        ldclient_context:set(<<"anonymous">>, true,
        ldclient_context:set(<<"name">>, <<"the-name">>,
        ldclient_context:set(<<"kind">>, <<"org">>,
        ldclient_context:set(<<"key">>, <<"set-key">>,
        ldclient_context:set(<<"email">>, <<"org@example.com">>,
        ldclient_context:new(<<"before-key">>))))))),
    #{
        key := <<"set-key">>,
        kind := <<"org">>,
        name := <<"the-name">>,
        anonymous := true,
        private_attributes := [<<"email">>],
        attributes := #{<<"email">> := <<"org@example.com">>} = SingleAttributes
    } = Single,
    1 = map_size(SingleAttributes),
    ok = ldclient_context:validate(Single),
    Multi = ldclient_context:set(<<"org">>, <<"name">>, <<"org-name">>,
        ldclient_context:set(<<"org">>, <<"key">>, <<"set-org-key">>,
        ldclient_context:set(<<"org">>, <<"plan">>, <<"gold">>,
        ldclient_context:new_multi_from([
            ldclient_context:new(<<"user-key">>),
            ldclient_context:new(<<"org-key">>, <<"org">>)
        ])))),
    #{<<"org">> := #{
        key := <<"set-org-key">>,
        name := <<"org-name">>,
        attributes := #{<<"plan">> := <<"gold">>} = MultiAttributes
    }} = Multi,
    1 = map_size(MultiAttributes),
    ok = ldclient_context:validate(Multi).

%% _meta is not a context field that set/3 and set/4 can set. They put it in the attributes map, so the
%% context is not valid.
set_with_meta_makes_the_context_invalid(_) ->
    Single = ldclient_context:set(<<"_meta">>, #{<<"privateAttributes">> => [<<"email">>]},
        ldclient_context:new(<<"user-key">>)),
    #{attributes := #{<<"_meta">> := _}} = Single,
    {error, <<"the attributes map of the \"user\" context uses reserved names: _meta">>} =
        ldclient_context:validate(Single),
    Multi = ldclient_context:set(<<"org">>, <<"_meta">>, #{},
        ldclient_context:new_multi_from([
            ldclient_context:new(<<"user-key">>),
            ldclient_context:new(<<"org-key">>, <<"org">>)
        ])),
    {error, <<"in the multi-context, the attributes map of the \"org\" context uses reserved names: _meta">>} =
        ldclient_context:validate(Multi).

new_from_map_drops_reserved_names_in_single_context(_) ->
    lists:foreach(fun(Name) ->
        Map = #{
            kind => <<"user">>,
            key => <<"user-key">>,
            name => <<"user-name">>,
            anonymous => false,
            private_attributes => [<<"email">>],
            attributes => #{Name => reserved_name_value(Name), <<"email">> => <<"user@example.com">>, plan => <<"gold">>}
        },
        Expected = #{
            kind => <<"user">>,
            key => <<"user-key">>,
            name => <<"user-name">>,
            anonymous => false,
            private_attributes => [<<"email">>],
            attributes => #{<<"email">> => <<"user@example.com">>, <<"plan">> => <<"gold">>}
        },
        Context = ldclient_context:new_from_map(Map),
        {Expected, Name} = {Context, Name},
        {ok, Name} = {ldclient_context:validate(Context), Name},
        %% Without new_from_map/1, the map keeps the name, so it is not a valid context.
        {{error, _}, Name} = {ldclient_context:validate(Map), Name}
    end, reserved_names()).

new_from_map_drops_reserved_names_in_multi_context_part(_) ->
    lists:foreach(fun(Name) ->
        Map = #{
            kind => <<"multi">>,
            <<"user">> => #{key => <<"user-key">>, attributes => #{<<"email">> => <<"user@example.com">>}},
            <<"org">> => #{
                key => <<"org-key">>,
                name => <<"org-name">>,
                anonymous => false,
                private_attributes => [<<"email">>],
                attributes => #{Name => reserved_name_value(Name), <<"email">> => <<"org@example.com">>, plan => <<"gold">>}
            }
        },
        Expected = #{
            kind => <<"multi">>,
            <<"user">> => #{key => <<"user-key">>, attributes => #{<<"email">> => <<"user@example.com">>}},
            <<"org">> => #{
                key => <<"org-key">>,
                name => <<"org-name">>,
                anonymous => false,
                private_attributes => [<<"email">>],
                attributes => #{<<"email">> => <<"org@example.com">>, <<"plan">> => <<"gold">>}
            }
        },
        Context = ldclient_context:new_from_map(Map),
        {Expected, Name} = {Context, Name},
        {ok, Name} = {ldclient_context:validate(Context), Name},
        {{error, _}, Name} = {ldclient_context:validate(Map), Name}
    end, reserved_names()).

%% new_from_map/1 drops the reserved names also when the map has no top-level field with that name.
%% The result is the context that the map gives without these entries.
new_from_map_drops_reserved_names_without_top_level_fields(_) ->
    AllNames = maps:from_list([{Name, reserved_name_value(Name)} || Name <- reserved_names()]),
    Cases = [
        {#{kind => <<"user">>, key => <<"user-key">>, attributes => AllNames#{<<"email">> => <<"user@example.com">>}},
            #{kind => <<"user">>, key => <<"user-key">>, attributes => #{<<"email">> => <<"user@example.com">>}},
            ok},
        %% The kind and the attributes map can have binary keys.
        {#{<<"kind">> => <<"user">>, <<"key">> => <<"user-key">>, <<"attributes">> => AllNames},
            #{kind => <<"user">>, key => <<"user-key">>},
            ok},
        {#{kind => <<"multi">>,
            <<"user">> => #{key => <<"user-key">>, attributes => AllNames},
            <<"org">> => #{key => <<"org-key">>, attributes => AllNames#{<<"plan">> => <<"gold">>}}},
            #{kind => <<"multi">>,
                <<"user">> => #{key => <<"user-key">>},
                <<"org">> => #{key => <<"org-key">>, attributes => #{<<"plan">> => <<"gold">>}}},
            ok},
        {#{kind => <<"user">>, attributes => #{<<"key">> => <<"attribute-key">>}},
            #{kind => <<"user">>},
            {error, <<"the context has no key">>}},
        {#{key => <<"user-key">>, attributes => #{kind => <<"user">>}},
            #{key => <<"user-key">>},
            {error, <<"the context has no kind">>}},
        {#{kind => <<"multi">>,
            <<"user">> => #{key => <<"user-key">>},
            <<"org">> => #{attributes => #{key => <<"org-key">>}}},
            #{kind => <<"multi">>, <<"user">> => #{key => <<"user-key">>}, <<"org">> => #{}},
            {error, <<"in the multi-context, the context has no key">>}}
    ],
    lists:foreach(fun({Map, Expected, Validation}) ->
        Context = ldclient_context:new_from_map(Map),
        {Expected, Map} = {Context, Map},
        {Validation, Map} = {ldclient_context:validate(Context), Map}
    end, Cases).

new_from_map_keeps_reserved_names_in_nested_attributes(_) ->
    Address = #{key => <<"address-key">>, <<"kind">> => <<"home">>, name => <<"Home">>, '_meta' => #{}},
    ExpectedAddress = #{
        <<"key">> => <<"address-key">>,
        <<"kind">> => <<"home">>,
        <<"name">> => <<"Home">>,
        <<"_meta">> => #{}
    },
    Single = ldclient_context:new_from_map(#{
        kind => <<"user">>,
        key => <<"user-key">>,
        attributes => #{address => Address}
    }),
    ExpectedSingle = #{kind => <<"user">>, key => <<"user-key">>, attributes => #{<<"address">> => ExpectedAddress}},
    ExpectedSingle = Single,
    ok = ldclient_context:validate(Single),
    Multi = ldclient_context:new_from_map(#{
        kind => <<"multi">>,
        <<"user">> => #{key => <<"user-key">>},
        <<"org">> => #{key => <<"org-key">>, attributes => #{address => Address}}
    }),
    ExpectedMulti = #{
        kind => <<"multi">>,
        <<"user">> => #{key => <<"user-key">>},
        <<"org">> => #{key => <<"org-key">>, attributes => #{<<"address">> => ExpectedAddress}}
    },
    ExpectedMulti = Multi,
    ok = ldclient_context:validate(Multi).

can_set_private_attributes(_) ->
    #{private_attributes := [<<"attr1">>, <<"attr2">>]} =
        ldclient_context:set_private_attributes([<<"attr1">>, <<"attr2">>], ldclient_context:new(<<"the-key">>)),
    #{private_attributes := [<<"attr1">>, <<"attr2">>]} =
        ldclient_context:set_private_attributes(<<"user">>, [<<"attr1">>, <<"attr2">>],
            ldclient_context:new(<<"the-key">>)),
    #{<<"org">> := #{private_attributes := [<<"attr1">>, <<"attr2">>]}} =
        ldclient_context:set_private_attributes(<<"org">>, [<<"attr1">>, <<"attr2">>],
            ldclient_context:new_multi_from([
                ldclient_context:new(<<"user-key">>),
                ldclient_context:new(<<"org-key">>, <<"org">>)
            ])
        ),
    %% Empty list does not get added.
    undefined = maps:get(private_attributes,
        ldclient_context:set_private_attributes([], ldclient_context:new(<<"the-key">>)),
        undefined),
    undefined =
        maps:get(private_attributes, maps:get(<<"org">>,
        ldclient_context:set_private_attributes(<<"org">>, [],
            ldclient_context:new_multi_from([
                ldclient_context:new(<<"user-key">>),
                ldclient_context:new(<<"org-key">>, <<"org">>)
            ])
        )), undefined).

can_get_built_in_attributes(_) ->
    TestContext = #{
        kind => <<"user">>, %% Will not get this one, kinds work different.
        private_attributes => [], %% Cannot get this either, as it is a meta attribute.
        key => <<"user-key">>,
        anonymous => true,
        name => <<"Namerson">>
    },
    <<"user-key">> = ldclient_context:get(<<"user">>, <<"key">>, TestContext),
    true = ldclient_context:get(<<"user">>, <<"anonymous">>, TestContext),
    null = ldclient_context:get(<<"user">>, <<"kind">>, TestContext),
    null = ldclient_context:get(<<"user">>, <<"private_attributes">>, TestContext),
    <<"Namerson">> = ldclient_context:get(<<"user">>, <<"name">>, TestContext).

can_encode_context_key(_) ->
    <<"my%25silly%3Akey%25%3A%3A%25">> = ldclient_context:encode_key(<<"my%silly:key%::%">>),
    <<"my-less-silly-key">> = ldclient_context:encode_key(<<"my-less-silly-key">>).

can_get_canonical_key(_) ->
    <<"test">> = ldclient_context:get_canonical_key(#{kind => <<"user">>, key => <<"test">>}),
    <<"org:orgtest">> = ldclient_context:get_canonical_key(#{kind => <<"org">>, key => <<"orgtest">>}),
    <<"org:orgtest:user:usertest:zebra:a1">> = ldclient_context:get_canonical_key(
        #{
            kind => <<"multi">>,
            <<"zebra">> => #{key => <<"a1">>},
            <<"user">> => #{key => <<"usertest">>},
            <<"org">> => #{key => <<"orgtest">>}
        }
    ),
    %% Map order should not affect key.
    <<"org:orgtest:user:usertest:zebra:a1">> = ldclient_context:get_canonical_key(
        #{
            kind => <<"multi">>,
            <<"org">> => #{key => <<"orgtest">>},
            <<"zebra">> => #{key => <<"a1">>},
            <<"user">> => #{key => <<"usertest">>}
        }
    ),
    <<"org:org%25%3Atest:user:user%25%3Atest">> = ldclient_context:get_canonical_key(
        #{
            kind => <<"multi">>,
            <<"user">> => #{key => <<"user%:test">>},
            <<"org">> => #{key => <<"org%:test">>}
        }
    ).

map_without_kind_is_not_valid(_) ->
    %% The legacy user format is not supported. A map without a kind is not a context.
    MapsWithoutKind = [
        #{key => <<"user-key">>},
        #{key => <<>>},
        #{<<"key">> => <<"user-key">>},
        #{key => <<"user-key">>, name => <<"a">>, first_name => <<"b">>, anonymous => false,
            custom => #{<<"kind">> => <<"org">>}, private_attribute_names => [<<"first_name">>]}
    ],
    lists:foreach(fun(Map) ->
        false = ldclient_context:is_valid(Map)
    end, MapsWithoutKind).

can_get_context_keys(_) ->
    #{<<"user">> := <<"user-key">>} = ldclient_context:get_keys_and_kinds(ldclient_context:new(<<"user-key">>)),
    #{
        <<"user">> := <<"user-key">>,
        <<"org">> := <<"org-key">>
    } = ldclient_context:get_keys_and_kinds(ldclient_context:new_multi_from([
        ldclient_context:new(<<"user-key">>),
        ldclient_context:new(<<"org-key">>, <<"org">>)
    ])).

can_create_context_from_json(_) ->
    BasicUserJsonMap = jsx:decode(<<"{\"key\": \"user-key\", \"kind\": \"user\"}">>, [return_maps]),
    ExpectedBasicUser = ldclient_context:new(<<"user-key">>),
    ExpectedBasicUser = ldclient_context:new_from_json(BasicUserJsonMap),
    ComplexSingleKindJson = jsx:decode(<<
        "{
            \"key\": \"org-key\",
            \"kind\": \"org\",
            \"anonymous\": true,
            \"complex\": {\"value\": 18},
            \"_meta\": {\"privateAttributes\": [\"/complex\"]}
        }"
    >>, [return_maps]),
    ExpectedComplexSingleKind =
        ldclient_context:set_private_attributes([<<"/complex">>],
            ldclient_context:set(<<"anonymous">>, true,
                ldclient_context:set(<<"complex">>, #{<<"value">> => 18},
                    ldclient_context:new(<<"org-key">>, <<"org">>)))),
    ExpectedComplexSingleKind = ldclient_context:new_from_json(ComplexSingleKindJson),
    ExpectedComplexSingleKind2 =
        ldclient_context:set_private_attributes([<<"/complex2">>],
            ldclient_context:set(<<"name">>, <<"place">>,
                ldclient_context:set(<<"complex2">>, #{<<"value2">> => 22},
                    ldclient_context:new(<<"office-key">>, <<"office">>)))),
    ExpectedMultiKind = ldclient_context:new_multi_from([ExpectedComplexSingleKind, ExpectedComplexSingleKind2]),
    MultiKindJson = jsx:decode(<<
        "{
            \"kind\": \"multi\",
            \"org\": {
                \"key\": \"org-key\",
                \"anonymous\": true,
                \"complex\": {\"value\": 18},
                \"_meta\": {\"privateAttributes\": [\"/complex\"]}
            },
            \"office\": {
                \"key\": \"office-key\",
                \"name\": \"place\",
                \"complex2\": {\"value2\": 22},
                \"_meta\": {\"privateAttributes\": [\"/complex2\"]}
            }
        }"
    >>, [return_maps]),
    DecodedMultiKind = ldclient_context:new_from_json(MultiKindJson),
    ExpectedMultiKind = DecodedMultiKind.

can_get_key_from_contexts(_) ->
    <<"user-key">> = ldclient_context:get_key(<<"user">>, ldclient_context:new(<<"user-key">>)),
    <<"org-key">> = ldclient_context:get_key(<<"org">>, ldclient_context:new(<<"org-key">>, <<"org">>)),
    <<"org-key">> = ldclient_context:get_key(<<"org">>,
        ldclient_context:new_multi_from([
            ldclient_context:new(<<"user-key">>),
            ldclient_context:new(<<"org-key">>, <<"org">>)
        ])),
    null = ldclient_context:get_key(<<"user">>, ldclient_context:new(<<"org-key">>, <<"org">>)),
    null = ldclient_context:get_key(<<"potato">>,
        ldclient_context:new_multi_from([
            ldclient_context:new(<<"user-key">>),
            ldclient_context:new(<<"org-key">>, <<"org">>)
        ])).

can_set_all_attribute_types(_) ->
    #{
        kind := <<"org">>,
        key := <<"org-key">>,
        attributes := #{
            <<"binary">> := <<"myString">>,
            <<"boolean">> := false,
            <<"integer">> := 14,
            <<"float">> := 3.14,
            <<"array">> := [true, 14, 3.14, <<"myString">>, #{<<"a">> := <<"b">>}, [<<"arr">>]],
            <<"object">> := #{
                <<"array">> := [<<"arr">>],
                <<"binary">> := <<"myString">>,
                <<"boolean">> := <<"myString">>,
                <<"float">> := <<"myString">>,
                <<"integer">> := <<"myString">>,
                <<"object">> := #{<<"a">> := <<"b">>}
            }
        }
    } = ldclient_context:set(<<"binary">>, <<"myString">>,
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
    ldclient_context:new(<<"org-key">>, <<"org">>))))))).
