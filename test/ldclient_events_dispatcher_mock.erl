%%-------------------------------------------------------------------
%% @doc Sets the events dispatcher of the instances that a test starts.
%%
%% The SDK always delivers events with `ldclient_event_dispatch_httpc'. The
%% event pipeline reads the module with
%% `ldclient_config:get_value(Tag, events_dispatcher)'. This module replaces
%% `ldclient_config:get_value/2' with a meck mock. For a tag that the test
%% names, the mock returns the dispatcher of the test. For all other calls,
%% the mock calls the real function.
%%
%% Call `install/1' before the instances start, and `uninstall/0' after they
%% stop. A reporter worker reads the dispatcher when it starts. A worker that
%% starts after `uninstall/0' gets the httpc dispatcher.
%% @private
%% @end
%%-------------------------------------------------------------------

-module(ldclient_events_dispatcher_mock).

-export([install/1, add/2, uninstall/0]).

-define(DISPATCHERS_KEY, {?MODULE, dispatchers}).

%% @doc Mock `ldclient_config:get_value/2'. Each tag in `Dispatchers' gets the
%% dispatcher module that the map gives for it.
%% @end
-spec install(Dispatchers :: #{atom() => module()}) -> ok.
install(Dispatchers) when is_map(Dispatchers) ->
    persistent_term:put(?DISPATCHERS_KEY, Dispatchers),
    %% The mock stays when the process that installs it stops, for example
    %% the process of init_per_suite. The mock keeps no history of the calls,
    %% so long tests do not fill the memory of the meck process.
    ok = meck:new(ldclient_config, [passthrough, no_link, no_history]),
    ok = meck:expect(ldclient_config, get_value, fun get_value/2).

%% @doc Give the dispatcher `Dispatcher' to the instance `Tag'. Call it after
%% `install/1' and before the instance starts.
%% @end
-spec add(Tag :: atom(), Dispatcher :: module()) -> ok.
add(Tag, Dispatcher) when is_atom(Tag), is_atom(Dispatcher) ->
    Dispatchers = persistent_term:get(?DISPATCHERS_KEY),
    persistent_term:put(?DISPATCHERS_KEY, Dispatchers#{Tag => Dispatcher}).

%% @doc Remove the mock and the dispatchers that the test named.
%% @end
-spec uninstall() -> ok.
uninstall() ->
    ok = meck:unload(ldclient_config),
    _ = persistent_term:erase(?DISPATCHERS_KEY),
    ok.

%% The mock runs this function in the process that calls
%% `ldclient_config:get_value/2'.
get_value(Tag, events_dispatcher) ->
    case persistent_term:get(?DISPATCHERS_KEY, #{}) of
        #{Tag := Dispatcher} -> Dispatcher;
        _ -> meck:passthrough([Tag, events_dispatcher])
    end;
get_value(Tag, Key) ->
    meck:passthrough([Tag, Key]).
