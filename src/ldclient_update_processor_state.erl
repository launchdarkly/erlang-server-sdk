%%-------------------------------------------------------------------
%% @doc `ldclient_update_processor_state' module
%% @private
%% @end
%%-------------------------------------------------------------------

-module(ldclient_update_processor_state).

% API
-export([init/0]).
-export([create_initialized_state/2]).
-export([delete_initialized_state/1]).
-export([set_initialized_state/2]).
-export([get_initialized_state/1]).
-export([create_storage_initialized_state/2]).
-export([delete_storage_initialized_state/1]).
-export([set_storage_initialized_state/2]).
-export([get_storage_initialized_state/1]).
-export([mark_warning_logged/2]).
-export([delete_warning_states/1]).
-export([reset_states/1]).
-export([delete_states/2]).

-define(UPDATE_TABLE, ldclient_update_processor_initialization).

%%===================================================================
%% API
%%===================================================================

%% @doc Initialize update processor ETS table
%%
%% Initializes an empty ETS table for initialization state of update processors.
%% @end
-spec init() -> ok.
init() ->
    _UTID = ets:new(?UPDATE_TABLE, [set, public, named_table, {read_concurrency, true}]),
    ok.

%% @doc Create a state for a new processor
%%
%% @end
-spec create_initialized_state(Tag :: atom(), Value :: boolean()) -> boolean().
create_initialized_state(Tag, Value) ->
    ets:insert_new(?UPDATE_TABLE, {Tag, Value}).

%% @doc Delete initialized state for a processor
%%
%% @end
-spec delete_initialized_state(Tag :: atom()) -> boolean().
delete_initialized_state(Tag) ->
    ets:delete(?UPDATE_TABLE, Tag).

%% @doc Change the update processor status for a given Tag
%%
%% @end
-spec set_initialized_state(Tag :: atom(), Value :: boolean()) -> boolean().
set_initialized_state(Tag, Value) ->
    ets:insert(?UPDATE_TABLE, {Tag, Value}).

%% @doc Return the update processor status for a given Tag
%%
%% @end
-spec get_initialized_state(Tag :: atom()) -> boolean().
get_initialized_state(Tag) ->
    [{_Tag, Initialized}] = ets:lookup(?UPDATE_TABLE, Tag),
    Initialized.

%% @doc Create a state for a new storage server
%%
%% @end
-spec create_storage_initialized_state(Tag :: atom(), Value :: atom()) -> boolean().
create_storage_initialized_state(Tag, Value) ->
    ets:insert_new(?UPDATE_TABLE, {get_storage_name(Tag), Value}).

%% @doc Delete initialized state for a storage server
%%
%% @end
-spec delete_storage_initialized_state(Tag :: atom()) -> boolean().
delete_storage_initialized_state(Tag) ->
    ets:delete(?UPDATE_TABLE, get_storage_name(Tag)).

%% @doc Change the storage server status for a given Tag
%%
%% @end
-spec set_storage_initialized_state(Tag :: atom(), Value :: atom()) -> boolean().
set_storage_initialized_state(Tag, Value) ->
    ets:insert(?UPDATE_TABLE, {get_storage_name(Tag), Value}).

%% @doc Return the storage server status for a given Tag
%%
%% @end
-spec get_storage_initialized_state(Tag :: atom()) -> atom().
get_storage_initialized_state(Tag) ->
    [{_Tag, Initialized}] = ets:lookup(?UPDATE_TABLE, get_storage_name(Tag)),
    Initialized.

%% @doc Record that a warning is logged for a given Tag
%%
%% Returns true on the first call for a Tag and Warning pair. Later calls return false.
%% @end
-spec mark_warning_logged(Tag :: atom(), Warning :: atom()) -> boolean().
mark_warning_logged(Tag, Warning) ->
    ets:insert_new(?UPDATE_TABLE, {{Tag, Warning}, true}).

%% @doc Delete all warning records for a given Tag
%%
%% @end
-spec delete_warning_states(Tag :: atom()) -> true.
delete_warning_states(Tag) ->
    ets:match_delete(?UPDATE_TABLE, {{Tag, '_'}, '_'}).

%% @doc Set the update processor and storage states of a tag to `false'
%%
%% The instance supervisor calls this function each time it starts. The
%% store and the update processor of a restarted instance start again, so
%% they have not initialized yet.
%% @end
-spec reset_states(Tag :: atom()) -> true.
reset_states(Tag) ->
    ets:insert(?UPDATE_TABLE, [{Tag, false}, {get_storage_name(Tag), false}]).

%% @doc Delete all states of a tag
%%
%% The caller gives the feature store of the tag, so the settings of the tag
%% do not have to exist.
%% @end
-spec delete_states(Tag :: atom(), FeatureStore :: atom()) -> true.
delete_states(Tag, FeatureStore) ->
    true = ets:delete(?UPDATE_TABLE, Tag),
    true = ets:delete(?UPDATE_TABLE, get_storage_name(Tag, FeatureStore)),
    delete_warning_states(Tag).

-spec get_storage_name(Tag :: atom()) -> atom().
get_storage_name(Tag) ->
    get_storage_name(Tag, ldclient_config:get_value(Tag, feature_store)).

-spec get_storage_name(Tag :: atom(), FeatureStore :: atom()) -> atom().
get_storage_name(Tag, FeatureStore) ->
	list_to_atom(atom_to_list(Tag) ++ atom_to_list(FeatureStore)).