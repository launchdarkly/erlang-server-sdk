%%-------------------------------------------------------------------
%% @doc Context data type
%% When constructing a context by hand or with new_from_map, not using new/1 or new/2,
%% then you must include a kind attribute.
%%
%% A map without a kind attribute is not a valid context. The SDK does not
%% support the legacy user format.
%% @end
%%-------------------------------------------------------------------

-module(ldclient_context).

%% API
-export([
    new/1,
    new/2,
    set/3,
    set/4,
    get/3,
    get_kinds/1,
    new_multi_from/1,
    set_private_attributes/2,
    set_private_attributes/3,
    new_from_map/1,
    is_valid/1,
    get_canonical_key/1,
    new_from_json/1,
    get_keys_and_kinds/1,
    get_key/2
]).

%% For other SDK modules
-export([validate/1]).

%% Types

%% Some of the last lines of complex types are formatted unusually. This is to ensure the edoc comments are included.
%% A type where the last line is '}.' will not work, so the last line needs to be collapsed until it includes a field.

-type key() :: binary().
%% Keys may be any non-empty binary() string. `<<>>' and `<<"">>' are not valid.
%% Keys must be binaries, and should match those in LaunchDarkly exactly.
%% No casing conversions will be applied `<<"my_attribute">>' will only match `<<"my_attribute">>', it would not match
%% `<<"myAttribute">>'.

-type attribute_value() :: binary() | integer() | float() | boolean() | attribute_map() | [attribute_value()].
%% Attribute values should all be data types which are compatible with JSON and nested JSON collections.
%% The leaf nodes of these values are what are ultimately used when evaluating flags which are dependent on attributes.

-type attribute_key() :: binary() | key | kind | anonymous | private_attributes | name.
%% The name of an attribute. Names should be binary() strings, and they should not be empty.
%%
%% {@link set/3} and {@link set/4} also accept the atoms. The atoms, and the binaries with the same names,
%% set the top-level context field with that name. Other names set an entry in the attributes map.
%% The attributes map itself must use binary keys, see {@link attributes()}.
-type attribute_map() :: #{attribute_key() => attribute_value()}.

-type attributes() :: #{binary() => attribute_value()}.
%% The attributes map of a context. Keys must be binary() strings, and they should not be empty.
%%
%% These names are reserved: `<<"key">>', `<<"kind">>', `<<"anonymous">>', `<<"name">>',
%% `<<"private_attributes">>' and `<<"_meta">>'. They are the names of context fields. A context with one
%% of these names in its attributes map, as a binary or as an atom, is not valid. Put key, kind, anonymous,
%% name and private_attributes at the top level of the context, or set them with {@link set/3}.
%% {@link new_from_map/1} drops these names from the attributes map.
%%
%% The names are reserved only at the top level of the attributes map. A nested object can use them:
%% `#{<<"address">> => #{<<"key">> => <<"address-key">>}}' is valid.

-type kind_value() :: binary().
%% May only contain ASCII letters, numbers, ., _ or -.
%% `<<"my_kind.0-1">>' would be valid.
%% `<<"my:kind.{0}">>' would not, it contains ':' and '{}' which are not allowed.
%% Kinds should be binaries, and should match the context kinds exactly.
%% No casing conversions will be applied `<<"my_kind">>' will only match `<<"my_kind">>', it would not match
%% `<<"myKind">>'.

-type single_context() :: #{
    key := key(),
    name => binary(),
    kind := kind_value(),
    private_attributes => [binary()],
    anonymous => boolean(),
    attributes => attributes()}.
%% A context which represents a single kind.
%%
%% For a single kind context the 'kind' may not be `<<"multi">>'.
%%
%% ```
%% MyOrgContext = #{
%%     kind => <<"org">>,
%%     key => <<"my-org-key">>,
%%     attributes => #{
%%       <<"someAttribute">> => <<"my-attribute-value">>
%%     }
%% }.
%% '''
%%
%% The above context would be a single kind context representing an organization. It has a key
%% for that organization, and a single attribute 'someAttribute'.

-type context_part() :: #{
    key := key(),
    name => binary(),
    private_attributes => [binary()],
    anonymous => boolean(),
    attributes => attributes()}.
%% The content of a multi context. Should be the same as a {@link single_context/0} aside from missing 'kind'.
%% A multi context is keyed by the 'kind'.

-type multi_context() :: #{
    kind := kind_value(),
    kind_value() := context_part()}.
%% A context which represents multiple kinds. Each kind having its own key and attributes.
%%
%% A multi-context must contain `kind => <<"multi">>' at the root.
%%
%% ```
%% MyMultiContext = #{
%%   %% Multi-contexts must be of kind <<"multi">>.
%%   kind => <<"multi">>,
%%   %% The context is namespaced by its kind. This is an 'org' kind context.
%%   <<"org">> => #{
%%     // Each component context has its own key and attributes.
%%     key => <<"my-org-key">>,
%%     attributes => #{
%%         <<"someAttribute">> => <<"my-attribute-value">>,
%%     }
%%   },
%%   <<"user">> => #{
%%     key => <<"my-user-key">>,
%%     %% Each component context has its own meta attributes. This will only apply the this
%%     %% 'user' context.
%%     private_attributes => [<<"firstName">>]
%%     attributes => #{
%%         <<"firstName">> => <<"Bob">>,
%%         <<"lastName">> => <<"Bobberson">>,
%%     }
%%   }
%% }.
%% '''
%%
%% The above multi-context contains both an 'org' and a 'user'. Each with their own key,
%% attributes, and _meta attributes.

-type context() :: single_context() | multi_context().

-export_type([
    single_context/0,
    multi_context/0,
    context/0,
    attribute_value/0,
    attribute_key/0,
    attributes/0,
    kind_value/0,
    key/0
]).

-ifdef(TEST).
-compile(export_all).
-endif.

%% @doc Create a new 'user' context with the specified key.
%%
%% @end
-spec new(Key :: binary()) -> single_context().
new(Key) when erlang:is_binary(Key) ->
    #{key => Key, kind => <<"user">>}.

%% @doc Create a new context with the specified key and kind.
%%
%% @end
-spec new(Key :: binary(), Kind :: kind_value()) -> single_context().
new(Key, Kind) when erlang:is_binary(Key) and erlang:is_binary(Kind) ->
    #{key => Key, kind => Kind}.

%% @doc Create a multi context from several single kind contexts and/or multi contexts.
%%
%% ```
%% MyMultiContext = ldclient_context:new_multi_from([
%%     ldclient_context:new(<<"user-key">>), %% This defaults to a <<"user">> kind.
%%     ldclient_context:new(<<"org-key">>, <<"org">>)]).
%% '''
%%
%% Multi contexts in the input list will be flattened, with each of their component contexts being added individually:
%% ```
%% MultiContext1 = ldclient_context:new_multi_from([
%%     ldclient_context:new(<<"user-key">>),
%%     ldclient_context:new(<<"org-key">>, <<"org">>)]),
%% MultiContext2 = ldclient_context:new_multi_from([
%%     MultiContext1,
%%     ldclient_context:new(<<"device-key">>, <<"device">>)]).
%% %% MultiContext2 contains user, org, and device contexts.
%% '''
%%
%% Each of the contexts being combined should have unique kinds. If more than one context of the same kind is added,
%% then only a single context of the duplicated kind will remain.
%%
%% If `new_multi_from' is called with a list containing a single context (or a multi-context containing only 1 context),
%% then a single-kind context will be returned.
%% @end
-spec new_multi_from(Contexts :: [context()]) -> multi_context() | single_context().
new_multi_from(Contexts) ->
    MultiContext = new_multi_from(Contexts, #{kind => <<"multi">>}),
    %% If the result only has one kind (besides the 'kind' key itself), return a single-kind context.
    case maps:size(MultiContext) of
        2 ->
            %% One kind plus 'kind' key - convert back to single context.
            [SingleKind] = get_kinds(MultiContext),
            #{SingleKind := ContextPart} = MultiContext,
            ContextPart#{kind => SingleKind};
        _ ->
            MultiContext
    end.

%% @doc Create a context from a map.
%%
%% Using this method will help to ensure that all your context keys and values are of supported types. For instance
%% converting all atom() keys into binary() (both for attribute keys and kinds). This can be useful for contexts
%% from a serialized source.
%%
%% If the map contains a 'kind' attribute, then the resulting context will be of that kind.
%% If the map contains a 'kind' attribute, with the value of `<<"multi">>', then a multi context will be created,
%% and each top level field in the map will be a component of that context.
%%
%% If the map does not contain a 'kind' attribute, then the result has no kind, and it is not a valid context.
%% To create a context of the `<<"user">>' kind from a key, use {@link new/1}.
%%
%% If the input map contains invalid data, such as bad kinds, then the context will still be created.
%% If the context contains invalid data, then evaluations will return default values with a reason of
%% 'user_not_specified'.
%%
%% The same key should not be provided in the map as both an atom and a binary. For instance:
%% ```
%% #{key => <<"the-key">>, <<"key">> => <<"the-key">>}
%% '''
%%
%% Put the context fields at the top level of the map. The function drops the reserved names, see
%% {@link attributes()}, from the top level of the attributes map. It does this for a single kind context and for
%% each context of a multi context. The top-level fields keep their values. Nested maps keep the reserved names.
%% ```
%% ldclient_context:new_from_map(#{
%%     key => <<"my-key">>,
%%     kind => <<"user">>,
%%     attributes => #{
%%         <<"key">> => <<"other-key">>,
%%         name => <<"other-name">>,
%%         <<"email">> => <<"my-email">>
%%     }
%% }).
%% Produces the context
%% #{
%%     key := <<"my-key">>,
%%     kind := <<"user">>,
%%     attributes := #{
%%         <<"email">> := <<"my-email">>
%%     }
%% }.
%% The context has no name, because the map has no name at the top level.
%% '''
%%
%% Create a context of the user kind:
%% ```
%% ldclient_context:new_from_map(#{
%%     key => <<"my-key">>,
%%     kind => <<"user">>,
%%     attributes => #{
%%         nested => #{
%%             deeper => #{
%%                 value => <<"my-value">>
%%             }
%%         }
%%     }
%% }).
%% Produces the context
%% #{
%%     key := <<"my-key">>,
%%     kind := <<"user">>,
%%     attributes := #{
%%         <<"nested">> := #{
%%             <<"deeper">> := #{
%%                 <<"value">> := <<"my-value">>
%%             }
%%         }
%%     }
%% }.
%% Notice that all the keys, and nested keys, within attributes have been converted to binaries.
%% '''
%%
%% Creating a context with a specified kind.
%% ```
%%    ldclient_context:new_from_map(#{<<"key">> => <<"my-key">>, <<"kind">> => <<"the-kind">>}).
%% Produces the context
%% {key := <<"my-key">>, kind := <<"the-kind">>}.
%% Notice here how the built-in keys have been corrected to atoms.
%% '''
%%
%% ```
%% ldclient_context:new_from_map(#{
%%     kind => <<"multi">>,
%%     <<"meal">> => #{
%%         key => <<"user-key">>,
%%         <<"name">> => <<"the-name">>, %% Key that will become an atom.
%%         attributes => #{
%%             potato => #{ %% Key that will become a binary.
%%                 <<"bacon">> => true,
%%                 <<"cheese">> => true
%%             }
%%         }
%%     },
%%     <<"location">> => #{
%%         key => <<"location-key">>
%%     }
%% }).
%% Produces the context
%% #{
%%    kind := <<"multi">>,
%%    <<"meal">> := #{
%%        key := <<"user-key">>,
%%        name := <<"the-name">>,
%%        attributes := #{
%%            <<"potato">> := #{
%%                <<"bacon">> := true,
%%                <<"cheese">> := true
%%            }
%%        }
%%    },
%%    <<"location">> := #{
%%        key := <<"location-key">>
%%    }
%% }
%% '''
%% @end
-spec new_from_map(MapContext :: map()) -> Context :: context().
new_from_map(#{kind := <<"multi">>} = MapContext) ->
    Kinds = get_kinds(MapContext), %% Will be original type atom()/binary() at this point.
    lists:foldl(fun(Kind, Acc) ->
                    #{Kind := ContextPart} = MapContext,
                    Acc#{ensure_binary(Kind) => format_context_part(ContextPart)}
                end, #{kind => <<"multi">>}, Kinds);
new_from_map(#{kind := _Kind} = MapContext) ->
    format_context_part(MapContext);
%% The kind is keyed with a binary.
new_from_map(#{<<"kind">> := Kind} = MapContext) ->
    new_from_map(MapContext#{kind => ensure_binary(Kind)});
%% There is no kind. The result has no kind, so it is not a valid context.
new_from_map(MapContext) ->
    format_context_part(MapContext).

%% @doc Set an attribute value with the specified key in a single kind context.
%%
%% This method cannot be used to set attributes in nested maps.
%%
%% Any built-in attributes private_attributes, anonymous, key, kind, name, will be set at the top level of the context.
%% This is the same for the atom and the binary form of the name.
%% Any attributes that are not built-ins will be set in an 'attributes' map.
%%
%% Attempting to set 'attributes' will result in an attribute named `<<"attributes">>'.
%%
%% Do not set `<<"_meta">>'. It is a reserved name, see {@link attributes()}. This function puts it in the
%% attributes map, and the context is then not valid.
%% @end
-spec set(AttributeKey :: attribute_key(), AttributeValue :: attribute_value(), Context :: single_context()) ->
    single_context().
set(AttributeKey, AttributeValue, Context) ->
    ProcessedKey = get_attribute_key(AttributeKey),
    case is_built_in(ProcessedKey) of
        true -> Context#{get_attribute_key(AttributeKey) => AttributeValue};
        false -> set_in_attributes(ProcessedKey, binary_keys(AttributeValue), Context)
    end.

%% @doc Set an attribute value in the specified context kind with the specified key.
%%
%% If the context is a single kind, then it must be of the kind specified.
%%
%% If it is a multi context, then specified kind must exist in it.
%%
%% This method cannot be used to set attributes in nested maps.
%% @end
-spec set(
    ContextKind :: kind_value(),
    AttributeKey :: attribute_key(),
    AttributeValue :: attribute_value(),
    Context :: context()
) -> multi_context().
set(ContextKind, AttributeKey, AttributeValue, #{kind := <<"multi">>} = Context) ->
    #{ContextKind := SingleContext} = Context,
    ProcessedKey = get_attribute_key(AttributeKey),
    case is_built_in(ProcessedKey) of
        true -> Context#{ContextKind => SingleContext#{ProcessedKey => AttributeValue}};
        false -> Context#{ContextKind => set_in_attributes(ProcessedKey, binary_keys(AttributeValue), SingleContext)}
    end;
set(ContextKind, AttributeKey, AttributeValue, #{kind := Kind} = Context) when ContextKind =:= Kind ->
    set(AttributeKey, AttributeValue, Context).

%% @doc Set private attributes for a single kind context.
%%
%% Designate any number of Context attributes, or properties within them, as private: that is,
%% their values will not be sent to LaunchDarkly.
%%
%% Each parameter can be a simple attribute name, such as "email". Or, if the first character is
%% a slash, the parameter is interpreted as a slash-delimited path to a property within a JSON
%% object, where the first path component is a Context attribute name and each following
%% component is a nested property name: for example, suppose the attribute "address" had the
%% following value
%%
%% ```
%% 	#{<<"street">>: #{<<"line1">>: <<"abc">>, <<"line2">>: <<"def">>}}
%% '''
%%
%% Using ["/address/street/line1"] in this case would cause the "line1" property to be marked as
%% private. This syntax deliberately resembles JSON Pointer, but other JSON Pointer features
%% such as array indexing are not supported for Private.
%%
%% This action only affects analytics events that involve this particular Context. To mark some
%% (or all) Context attributes as private for all users, use the overall configuration for the
%% SDK.
%%
%% The attributes "kind" and "key", and the meta attributes (like private_attribute_names) cannot be made private.
%%
%% In this example, firstName is marked as private, but lastName is not:
%%
%% ```
%% Context = #{
%%     kind => <<"org">>,
%%     key => <<"my-key">>,
%%     private_attributes: [<<"firstName">>],
%%     attributes => #{
%%         <<"firstName">> => <<"Pierre">>,
%%         <<"lastName">> => <<"Menard">>
%%     }
%% }.
%% '''
%%
%% This is a metadata property, rather than an attribute that can be addressed in evaluations:
%% that is, a rule clause that references the attribute name "private_attributes", will not use
%% this value, but instead will use whatever value (if any) you have set for that name with a
%% method such as set/3 or by including it in the attributes map.
%% @end
-spec set_private_attributes(AttributeValues :: [binary()], Context :: single_context()) -> single_context().
set_private_attributes([] = _AttributeValues, Context) -> Context;
set_private_attributes(AttributeValues, Context) ->
    set(private_attributes, AttributeValues, Context).

%% @doc Set private attributes for the specified context kind.
%%
%% Context can either be a single kind context of the specified kind or a multi context containing the kind.
%% @end
-spec set_private_attributes(ContextKind :: kind_value(),
    AttributeValues :: [binary()], Context :: context()) -> context().
set_private_attributes(_ContextKind, [] = _AttributeValues, Context) -> Context;
set_private_attributes(ContextKind, AttributeValues, Context) ->
    set(ContextKind, private_attributes, AttributeValues, Context).

%% @doc Get an attribute value from the specified context kind by the specified attribute reference
%%
%% If the context is a single kind context, and the ContextKind matches the context's kind, and the context contains
%% the specified attribute, then that value will be provided.
%%
%% If the context is a multi-context, and it contains the specified context kind, and that context kind contains
%% the specified attribute, then that value will be provided.
%%
%% If the attribute value does not exist, then the null atom will be returned.
%%
%% A name must be a binary. The SDK treats a `nil' or `undefined' name as no name, so the result for the name is
%% the null atom.
%% @end
-spec get(
    ContextKind :: kind_value(),
    AttributeReference :: ldclient_attribute_reference:attribute_reference() | binary(),
    Context :: context()
) -> attribute_value() | null.
get(ContextKind, AttributeReference, Context) when erlang:is_binary(AttributeReference) ->
    get(ContextKind, ldclient_attribute_reference:new(AttributeReference), Context);
get(ContextKind, #{valid := true} = AttributeReference, #{kind := <<"multi">>} = Context) ->
    get_from_multi(ContextKind, AttributeReference, Context);
get(ContextKind, #{valid := true} = AttributeReference, #{kind := Kind} = Context) ->
    case ContextKind =:= Kind of
        true -> get_from_common(AttributeReference, Context);
        false -> null
    end;
get(_ContextKind, _AttributeReference, _Context) ->
    %% The attribute reference was not valid.
    null.

%% @doc Get the key for the specified context kind.
%%
%% If the context is of a single kind, and it does not match the specified context kind, then null will be returned.
%%
%% If the context is a multi-context, and does not contain the specified kind, then null will be returned.
%% @end
-spec get_key(ContextKind :: kind_value(), Context :: context()) -> binary() | null.
get_key(ContextKind, #{kind := Kind} = Context) when Kind =:= ContextKind ->
    maps:get(key, Context, null);
get_key(ContextKind, #{kind := <<"multi">>} = Context) ->
    ContextPart = maps:get(ContextKind, Context, undefined),
    case ContextPart of
        undefined -> null;
        _ -> maps:get(key, ContextPart, null)
    end;
get_key(_ContextKind, _Context) -> null.

%% @doc Get all the kinds in the specified context. Can be a single or multi context.
%%
%% The kind in the context may be an atom or a binary, but this will always return them as binaries for use
%% in comparison against strings from LaunchDarkly.
%% @end
-spec get_kinds(Context :: context()) -> [binary()].
get_kinds(#{kind := <<"multi">>} = Context) ->
    filter_kinds(maps:keys(Context));
get_kinds(#{<<"kind">> := <<"multi">>} = Context) ->
    filter_kinds(maps:keys(Context));
get_kinds(#{kind := Kind}) -> [Kind].

%% @doc Verify a context is valid.
%%
%% This will ensure that the context, or contexts of a multi context, have:
%%
%% 1.) Valid keys. Key must exist, must be a binary, and cannot be empty.
%%
%% 2.) Valid kind. Kind must exist, must be a binary, and must be composed of ASCII letters, numbers, as well as
%%     '-', '.', and '_'. A map without a kind is not valid.
%%
%% 3.) A name that is a binary, if the context has a name. The SDK treats a `null', `nil' or `undefined' name
%%     as no name. Other values, such as other atoms, numbers, lists and maps, make the context invalid. A
%%     charlist is a list.
%%
%% 4.) No reserved names in the attributes map. The reserved names are key, kind, anonymous, name,
%%     private_attributes and _meta, as binaries or as atoms. See {@link attributes()}. Only the top level of
%%     the attributes map is checked, so a nested object can use these names.
%%
%% 5.) All parts of a multi context meet #1, #2, #3 and #4.
%%
%% Other aspects of the context may be invalid, and evaluation will proceed, but those invalid
%% parts will not impact the evaluation. For example an attribute with an atom() key will not successfully targeted
%% by rules. Some of these issues can be avoided by using the new_from_map function which will convert keys.
%%
%% Evaluations which are done against an invalid context will return default values with a reason
%% of user_not_specified, and they create no events. The event functions, such as
%% {@link ldclient:identify/2}, send no event for an invalid context.
%% @end
-spec is_valid(Context :: context()) -> boolean().
is_valid(Context) ->
    validate(Context) =:= ok.

%% @doc Verify a context, and describe why it is not valid.
%%
%% The rules are those of {@link is_valid/1}. For an invalid context, the result describes the first problem
%% that the check finds. The check verifies the kind, the key and the name of each context, in that order.
%% Then it verifies the attributes maps. If the attributes maps use reserved names, then the description gives
%% all of them for each kind. The description does not contain the key, the name or the attribute values of the
%% context, so the SDK can put it in a log. The term can be of any type. A term that is not a map is not valid.
%% @private
%% @end
-spec validate(Context :: term()) -> ok | {error, Description :: binary()}.
validate(#{kind := <<"multi">>} = Context) ->
    Kinds = filter_kinds(maps:keys(Context)),
    case validate_parts(Kinds, Context) of
        ok ->
            Parts = [{Kind, maps:get(Kind, Context)} || Kind <- Kinds],
            validate_attribute_names(<<"in the multi-context, ">>, Parts);
        Error ->
            Error
    end;
validate(#{kind := Kind} = Context) ->
    case validate_fields(Kind, Context) of
        ok -> validate_attribute_names(<<>>, [{Kind, Context}]);
        Error -> Error
    end;
validate(Context) when is_map(Context) ->
    {error, <<"the context has no kind">>};
validate(_Context) ->
    {error, <<"the context is not a map">>}.

%% @doc A string that describes the entire Context based on Kind and Key values.
%%
%% This value is used whenever LaunchDarkly needs a string identifier based on all of the Kind and
%% Key values in the context; the SDK may use this for caching previously seen contexts, for instance.
%% @end
-spec get_canonical_key(Context :: context()) -> binary().
get_canonical_key(#{kind := <<"user">>, key := Key} = _Context) -> Key;
get_canonical_key(#{kind := <<"multi">>} = Context) ->
    SortedParts = lists:keysort(1,maps:to_list(Context)),
    lists:foldl(fun({Kind, Value}, Acc) ->
                canonical_part(Kind, Value, Acc)
              end, <<>>, SortedParts);
get_canonical_key(#{kind := Kind, key := Key} = _Context) ->
    encode_kind_key_pair(Kind, Key).

%% @doc Get a map of the kinds of the context to the keys to those kinds.
%% This is intended for usage in generating analytics events.
%% Should only be called on valid contexts.
%% @private
%% @end
-spec get_keys_and_kinds(Context :: context()) -> map().
get_keys_and_kinds(#{kind := <<"multi">>} = Context) ->
    maps:fold(fun(Kind, ContextPart, Acc) ->
            case Kind of
                kind -> Acc;
                _ ->
                    ContextKey = maps:get(key, ContextPart, null),
                    Acc#{Kind => ContextKey}
            end
        end
    , #{}, Context);
get_keys_and_kinds(#{kind := Kind, key := Key} = _Context) -> #{Kind => Key}.

%% @doc Parse a map created from the JSON representation of a context into an {@link ldclient_context:context()}.
%%
%% If the map cannot be parsed into a context, then `undefined' will be returned.
%% @end
-spec new_from_json(JsonMap :: map()) -> context() | undefined.
new_from_json(#{<<"kind">> := <<"multi">>} = JsonMap) ->
    Kinds = get_kinds(JsonMap), %% Will be original type atom()/binary() at this point.
    lists:foldl(fun(Kind, Acc) ->
            #{Kind := ContextPart} = JsonMap,
            case Kind of
                <<"kind">> -> Acc;
                _ -> Acc#{Kind => new_part_from_json(ContextPart)}
            end
        end, #{kind => <<"multi">>}, Kinds);
new_from_json(#{<<"kind">> := _ContextKind, <<"key">> := _ContextKey} = JsonMap) ->
    new_part_from_json(JsonMap).


%%===================================================================
%% Internal functions
%%===================================================================

-spec get_from_multi(ContextKind :: binary(),
    AttributeReference :: ldclient_attribute_reference:attribute_reference(),
    Context :: multi_context()) -> Value :: attribute_value().
get_from_multi(ContextKind, AttributeReference, Context) ->
    ContextPart = maps:get(ContextKind, Context, undefined),
    case ContextPart of
        undefined -> null;
        _ -> get_from_common(AttributeReference, ContextPart)
    end.

-spec get_from_common(AttributeReference :: ldclient_attribute_reference:attribute_reference(),
    Context :: map()) -> Value :: attribute_value().
get_from_common(#{components := [<<"key">>]} = _AttributeReference, Context) ->
    maps:get(key, Context, null);
get_from_common(#{components := [<<"anonymous">>]} = _AttributeReference, Context) ->
    maps:get(anonymous, Context, false);
get_from_common(#{components := [<<"name">>]} = _AttributeReference, Context) ->
    case maps:get(name, Context, null) of
        %% A nil or an undefined name is the same as no name.
        Name when Name =:= nil; Name =:= undefined -> null;
        Name -> Name
    end;
get_from_common(#{components := Components} = _AttributeReference, #{attributes := Attributes} = _Context) ->
    get_by_components(Components, Attributes);
get_from_common(_AttributeReference, _Context) -> null.

get_by_components(_Components, null = _MapOrItem) ->
    null;
get_by_components([H | T] = _Components, MapOrItem) when is_map(MapOrItem) ->
    get_by_components(T, maps:get(H, MapOrItem, null));
get_by_components([] = _Components, MapOrItem) -> MapOrItem;
get_by_components(_Components, _MapOrItem) ->
    null.

-spec get_attribute_key(attribute_key()) -> attribute_key().
get_attribute_key(key) -> key;
get_attribute_key(kind) -> kind;
get_attribute_key(anonymous) -> anonymous;
get_attribute_key(private_attributes) -> private_attributes;
get_attribute_key(name) -> name;
get_attribute_key(Attribute) when is_atom(Attribute) -> atom_to_binary(Attribute, utf8);
get_attribute_key(<<"key">>) -> key;
get_attribute_key(<<"kind">>) -> kind;
get_attribute_key(<<"anonymous">>) -> anonymous;
get_attribute_key(<<"private_attributes">>) -> private_attributes;
get_attribute_key(<<"name">>) -> name;
get_attribute_key(Attribute) when erlang:is_binary(Attribute) -> Attribute.

-spec is_built_in(Key :: binary() | atom()) -> boolean().
is_built_in(key = _Key) -> true;
is_built_in(kind = _Key) -> true;
is_built_in(private_attributes = _Key) -> true;
is_built_in(anonymous = _Key) -> true;
is_built_in(name = _Key) -> true;
is_built_in(_Key) -> false.


%% Get a list of the kinds in a multi-context. This isn't all the keys in the object, because it excludes the 'kind'
%% key (either as atom or binary).
-spec filter_kinds(Kinds :: [binary() | atom()]) -> [binary()].
filter_kinds(Kinds) -> lists:filter(fun(Key) -> Key =/= kind andalso Key =/= <<"kind">> end, Kinds).

-spec new_multi_from(Contexts :: [context()], MultiContext :: multi_context()) -> multi_context().
new_multi_from([#{kind := <<"multi">>} = Context | RemainingContexts] = _Contexts, MultiContext) ->
    %% Flatten multi-context: extract each kind and add it to the accumulator.
    Kinds = get_kinds(Context),
    UpdatedMultiContext = lists:foldl(fun(Kind, Acc) ->
        #{Kind := ContextPart} = Context,
        Acc#{Kind => ContextPart}
    end, MultiContext, Kinds),
    new_multi_from(RemainingContexts, UpdatedMultiContext);
new_multi_from([#{kind := Kind} = Context | RemainingContexts] = _Contexts, MultiContext) ->
    ContextWithoutKind = maps:remove(kind, Context),
    new_multi_from(RemainingContexts, MultiContext#{Kind => ContextWithoutKind});
new_multi_from([] = _Contexts, MultiContext) -> MultiContext.

-spec ensure_binary(Value :: binary() | atom()) -> binary().
ensure_binary(Value) when is_atom(Value) -> atom_to_binary(Value, utf8);
ensure_binary(Value) when is_binary(Value) -> Value.

%% This could be done with a regex instead, but it would be better to compile the regex for performance.
%% Considering this is just data, and not a process, keeping that compiled regex around is more complex.
%% Instead this just does a single comparison for ascii values/ranges.
%%
%% If we did use a regex, then it would look something like below. This regex is a bit verbose because
%% "\w" matches characters like the feminine ordinal indicator, which are not valid for kinds.
%% Sample regex: <<"^[a-zA-Z0-9._-]+$">>.
-spec valid_kind_chars(Chars :: binary(), Valid :: boolean()) -> boolean().
valid_kind_chars(_Chars, false = _Valid) -> false;
valid_kind_chars(<<H, T/binary>> = _Chars, true = _Valid) -> valid_kind_chars(T, valid_kind_char(H));
valid_kind_chars(<<>> = _Chars, Valid) -> Valid.

-spec valid_kind_char(Char :: integer()) -> boolean().
valid_kind_char($-) -> true;
valid_kind_char($.) -> true;
valid_kind_char($_) -> true;
valid_kind_char(H) ->
    ((H >= $0) and (H =< $9)) orelse %% Numbers
    ((H >= $A) and (H =< $Z)) orelse %% Capital letters
    ((H >= $a) and (H =< $z)). %% Lowercase letters

-spec set_in_attributes(Key :: attribute_key(), Value :: attribute_value(), Context :: map()) -> map().
set_in_attributes(Key, Value, Context) ->
    Attributes = maps:get(attributes, Context, #{}),
    Context#{attributes => Attributes#{Key => Value}}.

-spec format_context_part(ContextPart :: map()) -> context_part().
format_context_part(ContextPart) ->
    Attributes = maps:get(attributes, ContextPart, maps:get(<<"attributes">>, ContextPart, #{})),
    NewContext = maps:fold(fun(Key, Value, Acc) ->
        ProcessedKey = get_attribute_key(Key),
        case ProcessedKey of
            <<"attributes">> -> Acc;
            _ -> Acc#{ProcessedKey => Value}
        end
                           end, #{}, ContextPart),
    %% Drop the reserved names. Otherwise set/3 sets a top-level field with the value, or it puts _meta in the
    %% attributes map.
    maps:fold(fun set/3, NewContext, without_reserved_names(Attributes)).

%% Remove the reserved names, as binaries and as atoms, from the top level of an attributes map.
-spec without_reserved_names(Attributes :: map()) -> map().
without_reserved_names(Attributes) ->
    maps:without([Key || {Name, Atom} <- reserved_attribute_names(), Key <- [Name, Atom]], Attributes).

%% Recursively convert keys in maps to binary.
-spec binary_keys(MaybeMap :: term()) -> term().
binary_keys(MaybeMap) when is_map(MaybeMap) ->
    maps:fold(fun(Key, Value, Acc) ->
                  Acc#{ensure_binary(Key) => binary_keys(Value)}
              end, #{}, MaybeMap);
binary_keys(MaybeMap) -> MaybeMap.

%% Verify each context of a multi context. The kinds are the keys of the multi context.
-spec validate_parts(Kinds :: [term()], Context :: map()) -> ok | {error, binary()}.
validate_parts([], _Context) ->
    ok;
validate_parts([Kind | Kinds], Context) ->
    #{Kind := ContextPart} = Context,
    case validate_part(Kind, ContextPart) of
        ok -> validate_parts(Kinds, Context);
        {error, Description} -> {error, <<"in the multi-context, ", Description/binary>>}
    end.

-spec validate_part(Kind :: term(), ContextPart :: term()) -> ok | {error, binary()}.
validate_part(Kind, ContextPart) when is_map(ContextPart) ->
    validate_fields(Kind, ContextPart);
validate_part(_Kind, _ContextPart) ->
    {error, <<"the context is not a map">>}.

%% Verify the kind, the key and the name of a context, in that order.
-spec validate_fields(Kind :: term(), Context :: map()) -> ok | {error, binary()}.
validate_fields(Kind, Context) ->
    case validate_kind(Kind) of
        ok ->
            case validate_key(Context) of
                ok -> validate_name(Kind, Context);
                KeyError -> KeyError
            end;
        KindError ->
            KindError
    end.

-spec validate_kind(Kind :: term()) -> ok | {error, binary()}.
validate_kind(Kind) when not is_binary(Kind) -> {error, <<"the context kind is not a binary">>};
validate_kind(<<>>) -> {error, <<"the context kind is empty">>};
validate_kind(<<"kind">>) -> {error, <<"the context kind cannot be \"kind\"">>};
validate_kind(Kind) ->
    case valid_kind_chars(Kind, true) of
        true -> ok;
        false -> {error, <<"the context kind has characters that are not allowed">>}
    end.

%% A key must be a binary, and it cannot be empty.
-spec validate_key(Context :: map()) -> ok | {error, binary()}.
validate_key(#{key := <<>>}) -> {error, <<"the context key is empty">>};
validate_key(#{key := Key}) when is_binary(Key) -> ok;
validate_key(#{key := _Key}) -> {error, <<"the context key is not a binary">>};
validate_key(_Context) -> {error, <<"the context has no key">>}.

%% The name is optional. If the context has a name, the name must be a binary. The SDK treats a null, nil or
%% undefined name as no name and does not reject the context. JSON null decodes to null. The Elixir nil is the
%% atom nil.
%% The kind is valid at this point, so the description can contain it. It does not contain the name.
-spec validate_name(Kind :: kind_value(), Context :: map()) -> ok | {error, binary()}.
validate_name(_Kind, #{name := Name}) when is_binary(Name) -> ok;
validate_name(_Kind, #{name := Name}) when Name =:= null; Name =:= nil; Name =:= undefined -> ok;
validate_name(Kind, #{name := _Name}) -> {error, <<"the name of the \"", Kind/binary, "\" context is not a string">>};
validate_name(_Kind, _Context) -> ok.

%% Verify that the attributes maps of the contexts do not use reserved names. The description gives the
%% reserved names for each kind. This check runs after the kind, the key and the name of each context are
%% verified, so each kind is a valid binary.
-spec validate_attribute_names(Prefix :: binary(), Parts :: [{kind_value(), map()}]) -> ok | {error, binary()}.
validate_attribute_names(Prefix, Parts) ->
    case [{Kind, Names} || {Kind, Part} <- Parts, Names <- [reserved_names(Part)], Names =/= []] of
        [] ->
            ok;
        Reserved ->
            Descriptions = [describe_reserved_names(Kind, Names) || {Kind, Names} <- lists:sort(Reserved)],
            {error, iolist_to_binary([Prefix, lists:join(<<"; ">>, Descriptions)])}
    end.

-spec describe_reserved_names(Kind :: kind_value(), Names :: [binary()]) -> iolist().
describe_reserved_names(Kind, Names) ->
    [<<"the attributes map of the \"">>, Kind, <<"\" context uses reserved names: ">>, lists:join(<<", ">>, Names)].

%% Get the reserved names that the attributes map of a context uses.
-spec reserved_names(ContextPart :: map()) -> [binary()].
reserved_names(#{attributes := Attributes} = _ContextPart) when is_map(Attributes) ->
    [Name || {Name, Atom} <- reserved_attribute_names(),
        maps:is_key(Name, Attributes) orelse maps:is_key(Atom, Attributes)];
reserved_names(_ContextPart) -> [].

%% The names of context fields, as binaries and as atoms. The attributes map must not use either form.
%% Event output converts atom keys to binaries, so both forms would replace the context field in events.
-spec reserved_attribute_names() -> [{binary(), atom()}].
reserved_attribute_names() ->
    [
        {<<"key">>, key},
        {<<"kind">>, kind},
        {<<"anonymous">>, anonymous},
        {<<"name">>, name},
        {<<"private_attributes">>, private_attributes},
        {<<"_meta">>, '_meta'}
    ].

%% Encode a key for use in a canonical key.
-spec encode_key(Key :: binary()) -> binary().
encode_key(Key) -> encode_key(Key, <<>>).

-spec encode_key(Key :: binary(), Acc :: binary()) -> binary().
encode_key(<<>>, Acc) -> Acc;
encode_key(<<"%", T/binary>>, Acc) -> encode_key(T, <<Acc/binary, "%25">>);
encode_key(<<":", T/binary>>, Acc) -> encode_key(T, <<Acc/binary, "%3A">>);
encode_key(<<H,T/binary>>, Acc) -> encode_key(T,<<Acc/binary, H>>).

%% In a multi-context each key-value pair needs to be extracted and turned into a kind:key string.
%% The kind part of the context should be ignored.
-spec canonical_part(Kind :: binary() | kind, Value :: map(), Acc :: binary()) -> binary().
canonical_part(kind, _Value, Acc) -> Acc;
canonical_part(Kind, #{key := Key} = _Value, <<>> = _Acc) ->
    Pair = encode_kind_key_pair(Kind, Key),
    <<Pair/binary>>;
canonical_part(Kind, #{key := Key} = _Value, Acc) ->
    Pair = encode_kind_key_pair(Kind, Key),
    <<Acc/binary, ":", Pair/binary>>.

%% Encode a kind and key into a canonical key component.
-spec encode_kind_key_pair(Kind :: binary(), Key :: binary()) -> binary().
encode_kind_key_pair(Kind, Key) ->
    EncodedKey = encode_key(Key),
    <<Kind/binary, ":", EncodedKey/binary>>.

-spec new_part_from_json(JsonMap :: map()) -> map().
new_part_from_json(#{<<"key">> := ContextKey} = JsonMap) ->
    maps:fold(fun(Key, Value, Acc) ->
        case Key of
            <<"_meta">> ->
                PrivateAttributes = maps:get(<<"privateAttributes">>, Value, []),
                set_private_attributes(PrivateAttributes, Acc);
            _ -> set(Key, Value, Acc)
        end
              end, #{key => ContextKey}, JsonMap).
