%%-------------------------------------------------------------------
%% @doc Test feature store with a process that has a fixed registered
%% name.
%%
%% The store has the processes of `ldclient_storage_map' and one more
%% process, which registers the name `ldclient_storage_fixed_name'. Thus
%% only one instance can use this store at a time. All reads and writes go
%% to `ldclient_storage_map'.
%% @private
%% @end
%%-------------------------------------------------------------------

-module(ldclient_storage_fixed_name).

-behaviour(ldclient_storage_engine).
-behaviour(gen_server).

%% ldclient_storage_engine callbacks
-export([child_specs/1, create/2, empty/2, get/3, all/2, upsert/3, upsert_clean/3, delete/3]).

%% gen_server callbacks
-export([start_link/0, init/1, handle_call/3, handle_cast/2]).

-spec child_specs(Tag :: atom()) -> [supervisor:child_spec()].
child_specs(Tag) ->
    ldclient_storage_map:child_specs(Tag) ++ [#{id => ?MODULE, start => {?MODULE, start_link, []}}].

create(Tag, Bucket) -> ldclient_storage_map:create(Tag, Bucket).
empty(Tag, Bucket) -> ldclient_storage_map:empty(Tag, Bucket).
get(Tag, Bucket, Key) -> ldclient_storage_map:get(Tag, Bucket, Key).
all(Tag, Bucket) -> ldclient_storage_map:all(Tag, Bucket).
upsert(Tag, Bucket, Items) -> ldclient_storage_map:upsert(Tag, Bucket, Items).
upsert_clean(Tag, Bucket, Items) -> ldclient_storage_map:upsert_clean(Tag, Bucket, Items).
delete(Tag, Bucket, Key) -> ldclient_storage_map:delete(Tag, Bucket, Key).

-spec start_link() -> {ok, pid()} | {error, term()}.
start_link() ->
    gen_server:start_link({local, ?MODULE}, ?MODULE, [], []).

init([]) ->
    {ok, #{}}.

handle_call(_Request, _From, State) ->
    {reply, ok, State}.

handle_cast(_Request, State) ->
    {noreply, State}.
