%%-------------------------------------------------------------------
%% @doc A logger module for tests that raises an error for each event. It
%% first tells the process that is registered as `ldclient_logger_events'
%% which process called it.
%% @end
%%-------------------------------------------------------------------

-module(ldclient_logger_raise).

-behaviour(ldclient_logger).

-export([log/4]).

log(Level, Format, _Args, _Metadata) ->
    ldclient_logger_events ! {raising_log, self(), {Level, Format}},
    error(logger_failed).
