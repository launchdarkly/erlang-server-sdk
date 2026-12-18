%%%-------------------------------------------------------------------
%%% @doc Filter private attributes and format for events.
%%% @private
%%% @end
%%%-------------------------------------------------------------------
-module(ldclient_context_filter).


%% API
-export([
    format_context_for_event/2,
    format_context_for_event_with_anonyous_redaction/2
]).

-ifdef(TEST).
-compile(export_all).
-endif.

%% @doc Format a context for events.
%%
%% Should produce an event schema v4 formatted context.
%%
%% The private attributes specified in the context, and those included in the private attributes parameter, will be
%% removed from the context. Additionally they will be added to the redacted attributes list in _meta.
%%
%% Attributes with the name of a context field are left out. See without_field_attributes/1.
%% @end
-spec format_context_for_event(PrivateAttributes :: [ldclient_attribute_reference:attribute_reference()] | all,
    Context :: ldclient_context:context()
    ) -> Formatted :: map().
format_context_for_event(PrivateAttributes, Context) ->
    internal_format_context_for_event(PrivateAttributes, without_field_attributes(Context), false).

%% @doc Format a context for events.
%%
%% Should produce an event schema v4 formatted context.
%%
%% The private attributes specified in the context, and those included in the private attributes parameter, will be
%% removed from the context. Additionally they will be added to the redacted attributes list in _meta.
%%
%% If a provided context is anonymous, all attributes will be redacted except for key, kind, and anonymous.
%%
%% Attributes with the name of a context field are left out. See without_field_attributes/1.
%% @end
-spec format_context_for_event_with_anonyous_redaction(PrivateAttributes :: [ldclient_attribute_reference:attribute_reference()] | all,
    Context :: ldclient_context:context()
    ) -> Formatted :: map().
format_context_for_event_with_anonyous_redaction(PrivateAttributes, Context) ->
    internal_format_context_for_event(PrivateAttributes, without_field_attributes(Context), true).

-spec internal_format_context_for_event(PrivateAttributes :: [ldclient_attribute_reference:attribute_reference()] | all,
    Context :: ldclient_context:context(),
    RedactAnonymous :: boolean()
    ) -> Formatted :: map().
internal_format_context_for_event(PrivateAttributes, #{kind := <<"multi">>} = Context, RedactAnonymous) ->
    maps:fold(fun(Key, Value, Acc) ->
                Acc#{ensure_binary(Key) => format_context_part(PrivateAttributes, Key, Value, RedactAnonymous)}
              end, #{}, Context);
internal_format_context_for_event(_PrivateAttributes, #{anonymous := true} = Context, true) ->
    internal_format_context_for_event(all, Context, false);
internal_format_context_for_event(PrivateAttributes, Context, _RedactAnonymous) ->
    Attributes = maps:get(attributes, Context, null),
    ContextPrivateAttributes = lists:map(fun(Value) ->
                                               ldclient_attribute_reference:new(Value)
                                           end, maps:get(private_attributes, Context, [])),
    ContextWithoutAttributes = maps:remove(attributes, Context),
    ContextWithoutPrivateAttributes = maps:remove(private_attributes, ContextWithoutAttributes),
    case PrivateAttributes of
        all -> clone_with_redaction(all,
            merge_attributes(ContextWithoutPrivateAttributes, Attributes));
        _ -> clone_with_redaction(PrivateAttributes ++ ContextPrivateAttributes,
            merge_attributes(ContextWithoutPrivateAttributes, Attributes))
    end.

%%===================================================================
%% Internal functions
%%===================================================================

%% Remove the attributes that would replace a context field in the event.
%%
%% The event puts the attributes at the same level as the context fields, and it converts atom keys to binaries.
%% As a result, an attribute named key, kind, anonymous or _meta, as a binary or an atom, can replace a field.
%% Evaluation uses the context fields, so the event uses them too. This function removes those attributes
%% from the context and from each part of a multi context. It does not change nested maps.
%%
%% An attribute named name is removed only when the context has a name field.
%%
%% When it removes attributes, the function logs one warning. The warning gives the removed names for each
%% kind, but not the values. An attribute with the same value as its field loses no data, so it gets no
%% warning. A context from a legacy user has anonymous both as a field and as an attribute.
-spec without_field_attributes(Context :: ldclient_context:context()) -> ldclient_context:context().
without_field_attributes(#{kind := <<"multi">>} = Context) ->
    {NewContext, Removed} = maps:fold(fun
        (kind, Kind, {ContextAcc, RemovedAcc}) ->
            {ContextAcc#{kind => Kind}, RemovedAcc};
        (Kind, Part, {ContextAcc, RemovedAcc}) ->
            {NewPart, Names} = without_field_attributes_in_part(Part),
            {ContextAcc#{Kind => NewPart}, add_removed_names(Kind, Names, RemovedAcc)}
        end, {#{}, #{}}, Context),
    warn_removed_names(Removed),
    NewContext;
without_field_attributes(Context) ->
    {NewContext, Names} = without_field_attributes_in_part(Context),
    warn_removed_names(add_removed_names(maps:get(kind, Context, undefined), Names, #{})),
    NewContext.

%% Remove the field attributes from a single context or from one part of a multi context.
%% Return the names that need a warning.
-spec without_field_attributes_in_part(Part :: term()) -> {term(), [binary() | atom()]}.
without_field_attributes_in_part(#{attributes := Attributes} = Part) when is_map(Attributes) ->
    Removed = [{Field, Name} || {Field, Name} <- field_attribute_names(),
        is_map_key(Name, Attributes), is_removed(Field, Part)],
    case Removed of
        [] -> {Part, []};
        _ ->
            Conflicts = [Name || {Field, Name} <- Removed,
                maps:find(Field, Part) =/= {ok, maps:get(Name, Attributes)}],
            {Part#{attributes := maps:without([Name || {_Field, Name} <- Removed], Attributes)}, Conflicts}
    end;
without_field_attributes_in_part(Part) ->
    {Part, []}.

%% Each context field, and the attribute names that become the same member in the event.
%% The context has no _meta field. The event uses _meta for the list of redacted attributes.
-spec field_attribute_names() -> [{Field :: atom(), Name :: binary() | atom()}].
field_attribute_names() ->
    [
        {key, <<"key">>}, {key, key},
        {kind, <<"kind">>}, {kind, kind},
        {anonymous, <<"anonymous">>}, {anonymous, anonymous},
        {name, <<"name">>}, {name, name},
        {'_meta', <<"_meta">>}, {'_meta', '_meta'}
    ].

%% Without a name field, the event keeps a name attribute. Some applications set the name only as an attribute.
-spec is_removed(Field :: atom(), Part :: map()) -> boolean().
is_removed(name, Part) -> is_map_key(name, Part);
is_removed(_Field, _Part) -> true.

-spec add_removed_names(Kind :: term(), Names :: [binary() | atom()], Removed :: map()) -> map().
add_removed_names(_Kind, [] = _Names, Removed) -> Removed;
add_removed_names(Kind, Names, Removed) -> Removed#{Kind => Names}.

-spec warn_removed_names(Removed :: map()) -> ok.
warn_removed_names(Removed) when map_size(Removed) =:= 0 -> ok;
warn_removed_names(Removed) ->
    error_logger:warning_msg("Analytics events leave out context attributes that have the names of context fields: ~0p. "
        "Set key, kind, anonymous and name at the top level of the context, not in its attributes. "
        "Do not use _meta as an attribute name.", [Removed]).

-spec merge_attributes(Context :: map(), Attributes :: map() | null) -> map().
merge_attributes(Context, null = _Attributes) ->
    Context;
merge_attributes(Context, Attributes) ->
    maps:merge(Attributes, Context).

-spec clone_with_redaction(
    PrivateAttributes :: [ldclient_attribute_reference:attribute_reference()] | all,
    Context :: map()
) -> map().
clone_with_redaction(all, Context) ->
    #{redacted := RedactedAttributes, item := RedactedContext} = clone_with_redaction(all, Context, []),
    ContextMaybeWithMeta = case RedactedAttributes of
                               [] -> RedactedContext;
                               _ -> RedactedContext#{
                                   <<"_meta">> => #{
                                       <<"redactedAttributes">> => [Binary || #{binary := Binary} <- RedactedAttributes]
                                   }
                               }
                           end,
    ContextMaybeWithMeta;
clone_with_redaction(PrivateAttributes, Context) ->
    AttributeReferences =
    [Reference || #{valid := Valid, components := Components} = Reference <- PrivateAttributes, Valid and can_redact(Components)],
    #{redacted := RedactedAttributes, item := RedactedContext} = clone_with_redaction(AttributeReferences, Context, []),
    ContextMaybeWithMeta = case RedactedAttributes of
                               [] -> RedactedContext;
                               _ -> RedactedContext#{
                                   <<"_meta">> => #{
                                       <<"redactedAttributes">> => [Binary || #{binary := Binary} <- RedactedAttributes]
                                   }
                               }
                           end,
    ContextMaybeWithMeta.

-spec clone_with_redaction(
    PrivateAttributeComponents :: [[binary()]] | all,
    MapOrItem :: term(), ParentComponents :: [binary()]
) -> map().
%% When redacting `all' we never recurse, so we don't need parent components.
clone_with_redaction(all, MapOrItem, _ParentComponents) when is_map(MapOrItem) ->
    maps:fold(fun(Key, Value, #{redacted := Redacted, item := Item} = _Acc) ->
        BinaryKey = ensure_binary(Key),
        case can_redact([BinaryKey]) of
            true ->
                #{redacted => Redacted ++ [#{binary => BinaryKey}], item => Item};
            false ->
                %% No need to recurse, because you always remove the top level when all attribute are private.
                #{redacted => Redacted, item => Item#{BinaryKey => Value}}
        end
              end, #{redacted => [],item => #{}}, MapOrItem);
clone_with_redaction(PrivateAttributeComponents, MapOrItem, ParentComponents) when is_map(MapOrItem) ->
    maps:fold(fun(Key, Value, #{redacted := Redacted, item := Item} = _Acc) ->
        Components = lists:append(ParentComponents, [ensure_binary(Key)]),
        case lists:search(fun(AttributeReference) ->
                       #{components := ReferenceComponents} = AttributeReference,
                        ReferenceComponents == Components
                       end, PrivateAttributeComponents) of
            {value, MatchedReference} ->
                #{redacted => Redacted ++ [MatchedReference], item => Item};
            false ->
                #{redacted := RedactedKeys, item := RedactedValue} = clone_with_redaction(PrivateAttributeComponents, Value, Components),
                #{redacted => Redacted ++ RedactedKeys, item => Item#{ensure_binary(Key) => RedactedValue}}
        end
    end, #{redacted => [],item => #{}}, MapOrItem);
clone_with_redaction(_PrivateAttributes, MapOrItem, _ParentComponents) -> #{redacted => [], item => MapOrItem}.

-spec can_redact(Components :: [binary()]) -> boolean().
can_redact([<<"key">>]) -> false;
can_redact([<<"kind">>]) -> false;
can_redact([<<"anonymous">>]) -> false;
can_redact(_Components) -> true.

-spec format_context_part(PrivateAttributes :: [ldclient_attribute_reference:attribute_reference()],
    Key :: string() | atom(),
    Value :: map() | binary(),
    RedactAnonymous :: boolean()
) -> map() | binary().
format_context_part(_PrivateAttributes, kind, Value, _RedactAnonymous) ->  Value;
format_context_part(PrivateAttributes, _Key, Value, RedactAnonymous) ->
    internal_format_context_for_event(PrivateAttributes, Value, RedactAnonymous).

-spec ensure_binary(Value :: binary() | atom()) -> binary().
ensure_binary(Value) when is_atom(Value) -> atom_to_binary(Value, utf8);
ensure_binary(Value) when is_binary(Value) -> Value.
