%%-------------------------------------------------------------------
%% @doc `ldclient_usage_logger' module
%% @private
%% @end
%%-------------------------------------------------------------------

%% A logger module that an application can set in the logger setting of
%% the ldclient application. Dialyzer checks it against the callback of
%% the ldclient_logger behaviour.

-module(ldclient_usage_logger).

-behaviour(ldclient_logger).

-export([log/4, use_logger/0]).

log(Level, Format, Args, Metadata) ->
    logger:log(Level, Format, Args, Metadata#{domain => [usage, ldclient]}).

use_logger() ->
    application:set_env(ldclient, logger, ?MODULE).
