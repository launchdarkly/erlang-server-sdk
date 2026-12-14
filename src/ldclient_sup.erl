%%-------------------------------------------------------------------
%% @doc Top level application supervisor
%% @private
%% @end
%%-------------------------------------------------------------------

-module(ldclient_sup).

-behaviour(supervisor).

%% Supervision
-export([start_link/0, init/1]).

%%===================================================================
%% Supervision
%%===================================================================

-spec(start_link() ->
    {ok, Pid :: pid()} | ignore | {error, Reason :: term()}).
start_link() ->
    supervisor:start_link({local, ?MODULE}, ?MODULE, []).

-spec init(Args :: term()) ->
    {ok, {{supervisor:strategy(), non_neg_integer(), pos_integer()}, [supervisor:child_spec()]}}.
init([]) ->
    MaxRestart = 10,
    MaxTime = 3600,
    %% Each start or stop of a client instance gets the claim of its tag
    %% from the instance server. This supervisor adds the instances as
    %% children. The server starts before the instances, so it stops after
    %% them. Other children have atom ids, for example the testdata tag, so
    %% the id of the server is a tuple.
    InstanceServer = #{
        id => {ldclient_instance, server},
        start => {ldclient_instance, start_link, []},
        restart => permanent,
        shutdown => 5000,
        type => worker,
        modules => [ldclient_instance]
    },
    {ok, {{one_for_one, MaxRestart, MaxTime}, [InstanceServer]}}.
