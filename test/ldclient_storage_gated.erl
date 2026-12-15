%%-------------------------------------------------------------------
%% @doc Test feature store whose `init/3' and `terminate/1' can wait for
%% the test.
%%
%% After `set_gate(Tag, init, Pid)', the next `init/3' for `Tag' sends
%% `{store_init, Tag, CallerPid}' to `Pid'. It then waits for `{release, ok}'
%% or `{release, fail}'. `set_gate(Tag, terminate, Pid)' does the same for
%% the next `terminate/1', with `store_terminate'. If no release comes in 10
%% seconds, the call fails, so a test that fails before the release does not
%% hold the start or the stop.
%%
%% After `set_gate(Tag, link, Pid)', the next `init/3' for `Tag' links the
%% calling process to a new process. It sends `{store_linked, Tag,
%% LinkedPid}' to `Pid' and does not wait. The linked process exits with the
%% reason `linked_process_exit' when it receives `exit'.
%%
%% After `set_gate(Tag, terminate_link, Pid)', each `terminate/1' for `Tag'
%% sends `{store_terminate_linked, Tag, CallerPid}' to `Pid'. Then it links
%% the calling process to a new process that exits at once with the reason
%% `linked_process_exit', and waits for that exit. Thus a caller that does
%% not trap exits stops in `terminate/1'. This gate holds all calls until
%% `clear_gates(Tag)'.
%%
%% Each other gate holds one call only. All other calls go to
%% `ldclient_storage_map'.
%% @private
%% @end
%%-------------------------------------------------------------------

-module(ldclient_storage_gated).

-behaviour(ldclient_storage_engine).

-export([init/3, create/2, empty/2, get/3, all/2, upsert/3, upsert_clean/3, delete/3, terminate/1]).
-export([set_gate/3, clear_gates/1]).

-type gate() :: init | terminate | link | terminate_link.

-spec set_gate(Tag :: atom(), Gate :: gate(), Pid :: pid()) -> ok.
set_gate(Tag, Gate, Pid) when is_atom(Tag), is_pid(Pid) ->
    persistent_term:put({?MODULE, Tag, gate_call(Gate)}, {Gate, Pid}).

-spec clear_gates(Tag :: atom()) -> ok.
clear_gates(Tag) when is_atom(Tag) ->
    _ = persistent_term:erase({?MODULE, Tag, init}),
    _ = persistent_term:erase({?MODULE, Tag, terminate}),
    ok.

-spec init(SupRef :: atom(), Tag :: atom(), Options :: list()) -> ok.
init(SupRef, Tag, Options) ->
    ok = pass_gate(Tag, init),
    ldclient_storage_map:init(SupRef, Tag, Options).

-spec terminate(Tag :: atom()) -> ok.
terminate(Tag) ->
    ok = pass_gate(Tag, terminate),
    ldclient_storage_map:terminate(Tag).

create(Tag, Bucket) -> ldclient_storage_map:create(Tag, Bucket).
empty(Tag, Bucket) -> ldclient_storage_map:empty(Tag, Bucket).
get(Tag, Bucket, Key) -> ldclient_storage_map:get(Tag, Bucket, Key).
all(Tag, Bucket) -> ldclient_storage_map:all(Tag, Bucket).
upsert(Tag, Bucket, Items) -> ldclient_storage_map:upsert(Tag, Bucket, Items).
upsert_clean(Tag, Bucket, Items) -> ldclient_storage_map:upsert_clean(Tag, Bucket, Items).
delete(Tag, Bucket, Key) -> ldclient_storage_map:delete(Tag, Bucket, Key).

%% The store call that a gate holds.
-spec gate_call(Gate :: gate()) -> init | terminate.
gate_call(link) -> init;
gate_call(terminate_link) -> terminate;
gate_call(Gate) -> Gate.

-spec pass_gate(Tag :: atom(), Call :: init | terminate) -> ok.
pass_gate(Tag, Call) ->
    Key = {?MODULE, Tag, Call},
    case persistent_term:get(Key, undefined) of
        undefined ->
            ok;
        {link, Pid} ->
            _ = persistent_term:erase(Key),
            Linked = spawn_link(fun() -> receive exit -> exit(linked_process_exit) end end),
            Pid ! {store_linked, Tag, Linked},
            ok;
        {terminate_link, Pid} ->
            Pid ! {store_terminate_linked, Tag, self()},
            Linked = spawn_link(fun() -> exit(linked_process_exit) end),
            receive
                {'EXIT', Linked, linked_process_exit} -> ok
            end;
        {Call, Pid} ->
            _ = persistent_term:erase(Key),
            Pid ! {message(Call), Tag, self()},
            receive
                {release, ok} -> ok;
                {release, fail} -> error({store_call_failed, Call})
            after 10000 ->
                error({store_call_not_released, Call})
            end
    end.

-spec message(Call :: init | terminate) -> store_init | store_terminate.
message(init) -> store_init;
message(terminate) -> store_terminate.
