%%-------------------------------------------------------------------
%% @doc `ldclient_logger' module
%%
%% Logs the events of the SDK log macros.
%% @private
%% @end
%%-------------------------------------------------------------------

-module(ldclient_logger).

%% API
-export([log_event/4]).

%%===================================================================
%% API
%%===================================================================

%% @doc Logs one event through the OTP logger module.
%%
%% The log macros call this function after the level check. The metadata
%% holds the location of the call, so module levels apply to the event.
%% The SDK does not set a domain, so the OTP default handler prints the
%% event.
%% @end
-spec log_event(
    Level :: logger:level(),
    Format :: io:format(),
    Args :: [term()],
    Metadata :: logger:metadata()
) -> ok.
log_event(Level, Format, Args, Metadata) ->
    logger:log(Level, Format, Args, Metadata).
