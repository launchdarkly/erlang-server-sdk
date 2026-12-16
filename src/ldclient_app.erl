%%-------------------------------------------------------------------
%% @doc Top level application module
%% @private
%% @end
%%-------------------------------------------------------------------

-module(ldclient_app).

-behaviour(application).

%% Behavior callbacks
-export([start/2]).
-export([stop/1]).

%%===================================================================
%% Behavior callbacks
%%===================================================================

start(_Type, _Args) ->
    ok = ldclient_logger:check_setting(),
    ok = ldclient_config:init(),
    ldclient_sup:start_link().

%% The application master calls this function after the supervision tree
%% has stopped, so no instance runs. The settings and state tables go when
%% the process that called start/2 exits, after this function returns.
stop(_State) ->
    ok.
