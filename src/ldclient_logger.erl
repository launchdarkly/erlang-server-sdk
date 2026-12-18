%%-------------------------------------------------------------------
%% @doc `ldclient_logger' module
%%
%% The behaviour of a module that receives the log events of the SDK.
%%
%% By default, the SDK logs through the OTP `logger' module. The SDK does
%% not set a domain, so the OTP default handler shows the warnings and
%% errors of the SDK. The metadata of each event holds the location of the
%% call in the SDK: `mfa', `file' and `line'.
%%
%% == Log levels ==
%%
%% Each SDK module checks the OTP logger level before it logs an event. To
%% change the level for the SDK, use `logger:set_application_level/2' with
%% the `ldclient' application, or `logger:set_module_level/2' with an SDK
%% module. This check applies to a custom logger module too.
%%
%% == Custom logger module ==
%%
%% To handle the log events of the SDK in your own module, set the `logger'
%% key of the `ldclient' application to the name of the module, for example
%% in `sys.config':
%%
%% ```
%% {ldclient, [{logger, my_ldclient_logger}]}
%% '''
%%
%% The module must export `log/4'. For each event that passes the level
%% check, the SDK calls `Module:log(Level, Format, Args, Metadata)'.
%% `Format' is a format string, `Args' is a list of format arguments, and
%% `Metadata' holds `mfa', `file' and `line'. These are the arguments of
%% `logger:log/4', so the default value of the setting is `logger'. This
%% module adds a domain to each event:
%%
%% ```
%% -module(my_ldclient_logger).
%% -behaviour(ldclient_logger).
%% -export([log/4]).
%%
%% log(Level, Format, Args, Metadata) ->
%%     logger:log(Level, Format, Args, Metadata#{domain => [my_app, ldclient]}).
%% '''
%%
%% The OTP default handler does not print events with this domain. To print
%% them, add the filter `{fun logger_filters:domain/2, {log, sub, [my_app]}}'
%% to the default handler.
%%
%% The SDK reads the setting for each event, so a change applies to the
%% next event. The SDK loads the module if it is not loaded. If the value
%% is not a module that exports `log/4', the SDK logs through the OTP
%% `logger' module. When the `ldclient' application starts, the SDK logs a
%% warning if the value is not valid.
%%
%% The SDK calls the module in the process that logs the event. This is an
%% SDK process, or a process of your application that calls the SDK, for
%% example to evaluate a flag. Keep the callback short, and do not call the
%% SDK from it: an SDK call can log an event, and the SDK then calls the
%% module again. If the callback raises an exception, the SDK logs the event
%% and the exception through the OTP `logger' module. The exception does not
%% stop the process.
%% @end
%%-------------------------------------------------------------------

-module(ldclient_logger).

-include("ldclient_logger.hrl").

-callback log(
    Level :: logger:level(),
    Format :: io:format(),
    Args :: [term()],
    Metadata :: logger:metadata()
) -> term().

%% API
-export([log_event/4]).
-export([check_setting/0]).

%%===================================================================
%% API
%%===================================================================

%% @doc Gives one log event to the configured logger module.
%%
%% The log macros call this function after the level check.
%% @private
%% @end
-spec log_event(
    Level :: logger:level(),
    Format :: io:format(),
    Args :: [term()],
    Metadata :: logger:metadata()
) -> ok.
log_event(Level, Format, Args, Metadata) ->
    case logger_module() of
        logger ->
            logger:log(Level, Format, Args, Metadata);
        Module ->
            try
                _ = Module:log(Level, Format, Args, Metadata),
                ok
            catch
                Class:Reason:Stacktrace ->
                    %% Do not use the log macros here. They call the failed
                    %% module again, and it can fail again without end.
                    logger:log(Level, Format, Args, Metadata),
                    logger:log(error,
                        "The ldclient logger module ~p raised ~p:~p when it logged an SDK event."
                        " The SDK logged that event through the OTP logger module. Stacktrace: ~p",
                        [Module, Class, Reason, Stacktrace], ?LD_LOCATION)
            end
    end.

%% @doc Logs a warning if the logger setting is not valid.
%%
%% The application calls this function when it starts.
%% @private
%% @end
-spec check_setting() -> ok.
check_setting() ->
    case application:get_env(ldclient, logger) of
        undefined ->
            ok;
        {ok, Module} ->
            case is_logger_module(Module) of
                true ->
                    ok;
                false ->
                    ?LD_LOG_WARNING("The logger setting of the ldclient application is ~p, which is not a module"
                        " that exports log/4. The SDK logs through the OTP logger module.", [Module])
            end
    end.

%%===================================================================
%% Internal functions
%%===================================================================

%% Reads the setting for each event, so that a change applies to the next
%% event. A value that is not valid selects the OTP logger module.
-spec logger_module() -> module().
logger_module() ->
    case application:get_env(ldclient, logger) of
        {ok, Module} ->
            case is_logger_module(Module) of
                true -> Module;
                false -> logger
            end;
        undefined ->
            logger
    end.

%% A module that is not loaded yet does not export log/4, so the check
%% loads it. code:ensure_loaded/1 returns at once for a loaded module.
-spec is_logger_module(Value :: term()) -> boolean().
is_logger_module(Module) when is_atom(Module) ->
    erlang:function_exported(Module, log, 4) orelse
        (code:ensure_loaded(Module) =:= {module, Module} andalso erlang:function_exported(Module, log, 4));
is_logger_module(_Value) ->
    false.
