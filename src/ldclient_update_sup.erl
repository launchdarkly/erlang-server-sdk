%%-------------------------------------------------------------------
%% @doc Update processor supervisor
%% @private
%% @end
%%-------------------------------------------------------------------

-module(ldclient_update_sup).

-behaviour(supervisor).

%% Supervision
-export([start_link/3, init/1]).

%%===================================================================
%% Supervision
%%===================================================================

-spec start_link(UpdateSupName :: atom(), UpdateWorkerModule :: atom(), Tag :: atom()) ->
    {ok, Pid :: pid()} | ignore | {error, Reason :: term()}.
start_link(UpdateSupName, UpdateWorkerModule, Tag) ->
    supervisor:start_link({local, UpdateSupName}, ?MODULE, [UpdateWorkerModule, Tag]).

-spec init(Args :: term()) ->
    {ok, {{supervisor:strategy(), non_neg_integer(), pos_integer()}, [supervisor:child_spec()]}}.
init([UpdateWorkerModule, Tag]) ->
    MaxRestart = 10,
    MaxTime = 3600,
    %% The update processor is a static child. A restart of this supervisor
    %% or of the instance supervisor starts it again.
    ChildSpec = {
        UpdateWorkerModule,
        {UpdateWorkerModule, start_link, [Tag]},
        permanent,
        5000, % shutdown time
        worker,
        [UpdateWorkerModule]
    },
    {ok, {{one_for_one, MaxRestart, MaxTime}, [ChildSpec]}}.
