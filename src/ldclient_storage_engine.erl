%%-------------------------------------------------------------------
%% @doc `ldclient_storage_engine' module
%% @private
%% This is a behavior that all storage engines must implement. It works with
%% the concept of buckets and keys.
%% @end
%%-------------------------------------------------------------------

-module(ldclient_storage_engine).

%% Types
-type event_operation() :: put | patch | delete.
%% Operation for processing events.

-export_type([event_operation/0]).

%% `child_specs' returns the child specs of the processes that the storage
%% engine needs for the instance `Tag'. The instance supervisor of `Tag' calls
%% this function each time it starts. It starts these children first, in the
%% order of the list, and then the update processor and the event processes.
%%
%% The `features' and `segments' buckets must be reachable when the children
%% have started. The update processor writes to them as soon as it starts.
%%
%% The strategy of the instance supervisor is `rest_for_one'. When a child of
%% the storage engine exits, the supervisor restarts it, and then the children
%% after it. The update processor restarts too, so it loads all data into the
%% new store. If the children exit more than 10 times in 60 seconds, the
%% whole instance stops, and the SDK does not start it again. A stop and a
%% start of the instance start it again.
%%
%% Rules for the children:
%%
%% - A child must start quickly. One SDK supervisor, `ldclient_sup', starts,
%%   stops and restarts the instances of all tags, one at a time. When a
%%   child starts as part of the start or restart of an instance, the starts,
%%   stops and restarts of all other tags wait until its `init' returns.
%%   Connect to a database after the start, for example in
%%   `handle_continue/2', or connect on the first request.
%% - Clean up in the `terminate' callbacks of the children. The SDK stops an
%%   instance with `supervisor:terminate_child/2', which stops the children in
%%   the reverse order of the list. A worker must trap exits to run
%%   `terminate' at that time.
%% - The child ids must be unique in the list, and must differ from
%%   `ldclient_update_sup' and `ldclient_event_sup'.
%% - A child can read the settings of the instance with
%%   `ldclient_config:get_value/2'.
-callback child_specs(Tag :: atom()) -> [supervisor:child_spec()].

%% `create' must create a named bucket with a given atom. It must return
%% `already_exists' error if the bucket by that name was previously created.
-callback create(Tag :: atom(), Bucket :: atom()) ->
    ok
    | {error, already_exists, string()}.

%% `empty' must delete all records from the specified bucket.
%% If the bucket doesn't exist, it must return `bucket_not_found' error.
-callback empty(Tag :: atom(), Bucket :: atom()) ->
    ok
    | {error, bucket_not_found, string()}.

%% `get' must look up the given key in the bucket and return the result as a
%% list of matching key-value pairs as tuples. If the bucket doesn't exist it
%% must return `bucket_not_found' error.
-callback get(Tag :: atom(), Bucket :: atom(), Key :: binary()) ->
    [{Key :: binary(), Value :: any()}]
    | {error, bucket_not_found, string()}.

%% `all' must return all key-value pairs for the specified bucket as tuples.
%% If the bucket doesn't exist, it must return `bucket_not_found' error.
-callback all(Tag :: atom(), Bucket :: atom()) ->
    [{Key :: binary(), Value :: any()}]
    | {error, bucket_not_found, string()}.

%% `upsert' must create or update key-value pair records in the given bucket.
%% If the bucket doesn't exist, it must return `bucket_not_found' error.
-callback upsert(Tag :: atom(), Bucket :: atom(), Item :: #{Key :: binary() => Value :: any()}) ->
    ok
    | {error, bucket_not_found, string()}.

%% `upsert_clean' must perform `empty' and `upsert' atomically on a given bucket.
-callback upsert_clean(Tag :: atom(), Bucket :: atom(), Item :: #{Key :: binary() => Value :: any()}) ->
    ok
    | {error, bucket_not_found, string()}.

%% `delete` must delete a record from the specified bucket.
-callback delete(Tag:: atom(), Bucket :: atom(), Key :: binary()) ->
    ok
    | {error, bucket_not_found, string()}.
