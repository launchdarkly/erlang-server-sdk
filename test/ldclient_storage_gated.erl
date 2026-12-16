%%-------------------------------------------------------------------
%% @doc Test feature store whose processes can wait for the test.
%%
%% The store has the processes of `ldclient_storage_map' and one more
%% process, the gate process. All reads and writes go to
%% `ldclient_storage_map'.
%%
%% After `set_gate(Tag, init, Pid)', the next init of the gate process of
%% `Tag' sends `{store_init, Tag, GatePid}' to `Pid'. It then waits for
%% `{release, ok}' or `{release, fail}'. A fail stops the start of the gate
%% process. `set_gate(Tag, terminate, Pid)' does the same for the next
%% terminate of the gate process, with `store_terminate'. A fail raises an
%% error in terminate. If no release comes in 10 seconds, the call fails, so
%% a test that fails before the release does not hold the start or the stop.
%%
%% After `set_gate(Tag, link, Pid)', the next call of `child_specs/1' for
%% `Tag' links the calling process to a new process. It sends
%% `{store_linked, Tag, CallerPid, LinkedPid}' to `Pid' and does not wait.
%% The linked process exits with the reason `linked_process_exit' when it
%% receives `exit'.
%%
%% Each gate holds one call only.
%% @private
%% @end
%%-------------------------------------------------------------------

-module(ldclient_storage_gated).

-behaviour(ldclient_storage_engine).
-behaviour(gen_server).

%% ldclient_storage_engine callbacks
-export([child_specs/1, create/2, empty/2, get/3, all/2, upsert/3, upsert_clean/3, delete/3]).

%% Gates
-export([set_gate/3, clear_gates/1]).

%% gen_server callbacks
-export([start_link/1, init/1, handle_call/3, handle_cast/2, handle_info/2, terminate/2]).

-type gate() :: init | terminate | link.

-spec set_gate(Tag :: atom(), Gate :: gate(), Pid :: pid()) -> ok.
set_gate(Tag, Gate, Pid) when is_atom(Tag), is_pid(Pid) ->
    persistent_term:put({?MODULE, Tag, Gate}, Pid).

-spec clear_gates(Tag :: atom()) -> ok.
clear_gates(Tag) when is_atom(Tag) ->
    lists:foreach(fun(Gate) -> _ = persistent_term:erase({?MODULE, Tag, Gate}) end, [init, terminate, link]).

%%===================================================================
%% ldclient_storage_engine callbacks
%%===================================================================

-spec child_specs(Tag :: atom()) -> [supervisor:child_spec()].
child_specs(Tag) ->
    case take_gate(Tag, link) of
        undefined ->
            ok;
        Pid ->
            Linked = spawn_link(fun() -> receive exit -> exit(linked_process_exit) end end),
            Pid ! {store_linked, Tag, self(), Linked}
    end,
    ldclient_storage_map:child_specs(Tag) ++ [#{
        id => ?MODULE,
        start => {?MODULE, start_link, [Tag]},
        shutdown => 5000
    }].

create(Tag, Bucket) -> ldclient_storage_map:create(Tag, Bucket).
empty(Tag, Bucket) -> ldclient_storage_map:empty(Tag, Bucket).
get(Tag, Bucket, Key) -> ldclient_storage_map:get(Tag, Bucket, Key).
all(Tag, Bucket) -> ldclient_storage_map:all(Tag, Bucket).
upsert(Tag, Bucket, Items) -> ldclient_storage_map:upsert(Tag, Bucket, Items).
upsert_clean(Tag, Bucket, Items) -> ldclient_storage_map:upsert_clean(Tag, Bucket, Items).
delete(Tag, Bucket, Key) -> ldclient_storage_map:delete(Tag, Bucket, Key).

%%===================================================================
%% gen_server callbacks
%%===================================================================

-spec start_link(Tag :: atom()) -> {ok, pid()} | {error, term()}.
start_link(Tag) ->
    gen_server:start_link(?MODULE, Tag, []).

init(Tag) ->
    %% Trap exits, so that a stop of the instance runs terminate/2.
    process_flag(trap_exit, true),
    case pass_gate(Tag, init, store_init) of
        ok -> {ok, Tag};
        fail -> {stop, store_init_failed}
    end.

handle_call(_Request, _From, Tag) ->
    {reply, ok, Tag}.

handle_cast(_Request, Tag) ->
    {noreply, Tag}.

handle_info(_Info, Tag) ->
    {noreply, Tag}.

terminate(_Reason, Tag) ->
    case pass_gate(Tag, terminate, store_terminate) of
        ok -> ok;
        fail -> error(store_terminate_failed)
    end.

%%===================================================================
%% Internal functions
%%===================================================================

-spec take_gate(Tag :: atom(), Gate :: gate()) -> pid() | undefined.
take_gate(Tag, Gate) ->
    Key = {?MODULE, Tag, Gate},
    Pid = persistent_term:get(Key, undefined),
    _ = Pid =/= undefined andalso persistent_term:erase(Key),
    Pid.

-spec pass_gate(Tag :: atom(), Gate :: init | terminate, Message :: atom()) -> ok | fail.
pass_gate(Tag, Gate, Message) ->
    case take_gate(Tag, Gate) of
        undefined ->
            ok;
        Pid ->
            Pid ! {Message, Tag, self()},
            receive
                {release, Result} -> Result
            after 10000 ->
                error({store_gate_not_released, Gate})
            end
    end.
