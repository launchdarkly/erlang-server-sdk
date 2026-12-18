%%-------------------------------------------------------------------
%% @doc A logger module for tests. It sends each SDK log event to the
%% process that is registered as `ldclient_logger_events'.
%% @end
%%-------------------------------------------------------------------

-module(ldclient_logger_forward).

-behaviour(ldclient_logger).

-export([log/4]).

log(Level, Format, Args, Metadata) ->
    ldclient_logger_events ! {forwarded_log, self(), {Level, Format, Args, Metadata}},
    ok.
