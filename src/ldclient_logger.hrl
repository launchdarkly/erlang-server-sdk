%%-------------------------------------------------------------------
%% Log macros for SDK modules. All SDK log events go through these macros.
%%
%% Each macro first checks the OTP logger level for the calling module. If
%% the level drops the event, the macro does not evaluate its arguments.
%% Otherwise, the macro gives the event and the location of the call to
%% ldclient_logger:log_event/4, which calls the configured logger module.
%%-------------------------------------------------------------------

-ifndef(LDCLIENT_LOGGER_HRL).
-define(LDCLIENT_LOGGER_HRL, true).

%% The location of the call. The keys are the same as the location keys
%% that the OTP logger macros add.
-define(LD_LOCATION, #{
    mfa => {?MODULE, ?FUNCTION_NAME, ?FUNCTION_ARITY},
    file => ?FILE,
    line => ?LINE
}).

-define(LD_LOG(Level, Format, Args),
    case logger:allow(Level, ?MODULE) of
        true ->
            ldclient_logger:log_event(Level, Format, Args, ?LD_LOCATION);
        false ->
            ok
    end).

-define(LD_LOG_EMERGENCY(Format, Args), ?LD_LOG(emergency, Format, Args)).
-define(LD_LOG_ALERT(Format, Args), ?LD_LOG(alert, Format, Args)).
-define(LD_LOG_CRITICAL(Format, Args), ?LD_LOG(critical, Format, Args)).
-define(LD_LOG_ERROR(Format, Args), ?LD_LOG(error, Format, Args)).
-define(LD_LOG_WARNING(Format, Args), ?LD_LOG(warning, Format, Args)).
-define(LD_LOG_NOTICE(Format, Args), ?LD_LOG(notice, Format, Args)).
-define(LD_LOG_INFO(Format, Args), ?LD_LOG(info, Format, Args)).
-define(LD_LOG_DEBUG(Format, Args), ?LD_LOG(debug, Format, Args)).

-endif.
