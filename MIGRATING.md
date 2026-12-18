# Migration guide

This guide explains the changes in each major version of the LaunchDarkly Server-Side SDK for Erlang/Elixir that can require changes to your application.

## Migrating from 3.x to 4.0

### Understanding changes to Erlang/OTP support

**Version 4.0 requires Erlang/OTP 27 or later.** Version 3.x requires Erlang/OTP 24 or later. If your application runs on Erlang/OTP 26 or earlier, upgrade Erlang/OTP before you upgrade the SDK, or continue to use 3.x.

#### Why this is a major version

The SDK uses gun for its streaming connection to LaunchDarkly, and gun uses cowlib. Starting with gun 2.6.0 and cowlib 2.20.0, these libraries require Erlang/OTP 27. To support older Erlang/OTP releases, 3.x kept these libraries at older versions. Version 4.0 removes these limits and the code that supported Erlang/OTP 26 and earlier ([#239](https://github.com/launchdarkly/erlang-server-sdk/issues/239)). An application that cannot upgrade Erlang/OTP cannot use 4.0, so the change is in a major version.

#### Building on an older Erlang/OTP release

On Erlang/OTP 26 or earlier, the build of an application that uses 4.0 fails. rebar3 stops before it compiles anything:

```
===> OTP release 27 or later is required by ldclient. Version in use: 25.3.2.21
```

Mix stops when it compiles cowlib, with a syntax error in a cowlib module, for example:

```
===> Compiling src/cow_capsule.erl failed
src/cow_capsule.erl:67:3: syntax error before: '{'
```

#### Understanding changes to `tls_basic_options/0`

`ldclient_config:tls_basic_options/0` now always gets the trusted certificates from the operating system, through `public_key:cacerts_get/0`. On Erlang/OTP 25 and later, 3.x already did this. On Erlang/OTP 24, 3.x read `/etc/ssl/certs/ca-certificates.crt`, or used the certifi store that comes with the SDK when that file did not exist.

If you upgrade from Erlang/OTP 24 and use `tls_basic_options/0`, make sure that Erlang/OTP can find the certificate store of the operating system. If it cannot, for example in a container image without CA certificates, `tls_basic_options/0` raises an error. To use a certificate file, call `ldclient_config:tls_ca_certfile_options/1` with the path of the file. To use the certifi store, call `ldclient_config:tls_basic_certifi_options/0`.

### Understanding changes to logging

**Version 4.0 logs through the OTP `logger` module.** Version 3.x logged through `error_logger`. The messages are mostly the same, but what each log event contains, and the level of the SDK's informational messages, are different. The SDK's warnings and errors still appear by default. You can also give the SDK your own logger module.

#### Why this is a major version

The `error_logger` API is only for legacy code, and OTP plans to [remove it in a later release](https://www.erlang.org/doc/apps/kernel/logger_chapter#backwards-compatibility-with-error_logger). In 3.x, the SDK's log events carry almost no metadata, so you cannot reliably filter or route them ([#160](https://github.com/launchdarkly/erlang-server-sdk/issues/160)). In 4.0, every SDK log event names the module that logged it, so you can configure SDK logs like the logs of any other OTP application.

The change can break an application that worked around the 3.x logging. An `error_logger` report handler no longer receives SDK log events. A `logger` filter that matches the `error_logger` report or metadata of a 3.x event no longer matches. The SDK's informational messages also move to a lower level, so they are hidden by default in Erlang. Because applications can depend on any of these behaviors, the change is in a major version.

#### Understanding log event contents

In 3.x, a log event from the SDK is an `error_logger` report. Its metadata holds only the process, the group leader, the time, an `error_logger` tag, and a callback that formats the report:

```erlang
#{level => notice,
  msg => {report, #{label => {error_logger, info_msg},
                    format => "Received event with ~p flags and ~p segments",
                    args => [360, 0]}},
  meta => #{error_logger => #{tag => info_msg},
            report_cb => ..., pid => ..., gl => ..., time => ...}}
```

In 4.0, a log event from the SDK is a standard `logger` event. Its metadata also holds the location of the call. The SDK does not set a domain:

```erlang
#{level => info,
  msg => {"Received event with ~p flags and ~p segments", [360, 0]},
  meta => #{mfa => {ldclient_update_stream_server, process_items, 4},
            file => "...", line => ..., pid => ..., gl => ..., time => ...}}
```

The OTP default handler prints an event only if the event has no domain, or one of the domains that OTP uses for its own events. Because SDK events have no domain, the default handler prints the SDK's warnings and errors, as in 3.x.

#### Understanding changes to log levels

| 3.x call | Level in 3.x | Level in 4.0 |
|---|---|---|
| `error_logger:info_msg` | `notice` | `info` |
| `error_logger:warning_msg` | `warning` | `warning` |
| `error_logger:error_msg` | `error` | `error` |

The SDK's informational messages are routine. They report SDK processes as they start and stop, streaming connections as they open and reconnect, and the number of flags and segments after each update. Warnings and errors report problems, and their levels do not change.

In Erlang, the default primary log level is `notice`. Version 4.0 does not show the SDK's informational messages unless you enable them. In Elixir, the default `Logger` level is `:debug`, so these messages still appear unless your configuration sets the level to `:notice` or higher.

#### Showing the SDK's informational messages

Set the log level for the `ldclient` application. Call this after the application loads, for example in the `start/2` callback of your application:

```erlang
ok = logger:set_application_level(ldclient, info).
```

```elixir
Logger.put_application_level(:ldclient, :info)
```

`Logger.put_application_level/2` requires Elixir 1.13 or later. On earlier versions, call `:logger.set_application_level(:ldclient, :info)`.

The application level applies to every SDK log event. For example, to hide the SDK's warnings and show only its errors, set the level to `error`.

#### Setting the level of one SDK module

To set the level of one SDK module, use `logger:set_module_level/2`. A module level overrides the application level for that module. For example, flag evaluations log their warnings from the `ldclient_eval` module. To show only the errors of flag evaluations:

```erlang
ok = logger:set_module_level(ldclient_eval, error).
```

```elixir
Logger.put_module_level(:ldclient_eval, :error)
```

#### Using your own logger module

By default, the SDK logs each event with `logger:log/4`. To handle the SDK's log events in your own code, set the `logger` parameter of the `ldclient` application to a module that implements the `ldclient_logger` behaviour. The module exports `log/4`, which takes the same arguments as `logger:log/4`: the level, a format string, the list of format arguments, and the metadata. The metadata holds the location of the call in the SDK: `mfa`, `file` and `line`.

This module adds the domain `[my_app, ldclient]` to each SDK event. With this domain, you can route the SDK's logs, as in [Filtering SDK logs](#filtering-sdk-logs):

```erlang
-module(my_ldclient_logger).
-behaviour(ldclient_logger).
-export([log/4]).

log(Level, Format, Args, Metadata) ->
    logger:log(Level, Format, Args, Metadata#{domain => [my_app, ldclient]}).
```

```elixir
defmodule MyApp.LDClientLogger do
  @behaviour :ldclient_logger

  @impl true
  def log(level, format, args, metadata) do
    :logger.log(level, format, args, Map.put(metadata, :domain, [:my_app, :ldclient]))
  end
end
```

**In Erlang, this domain hides the SDK's warnings and errors from the default handler.** The OTP default handler prints only events with no domain or an OTP domain. To print the SDK's events in the default handler, add a domain filter to it:

```erlang
ok = logger:add_handler_filter(default, my_app,
    {fun logger_filters:domain/2, {log, sub, [my_app]}}).
```

This filter passes events with the domain `[my_app]`, or a domain that starts with `my_app`, such as `[my_app, ldclient]`. The default handler of Elixir prints events with any domain, so it needs no filter.

Set the module in `sys.config`:

```erlang
[{ldclient, [{logger, my_ldclient_logger}]}].
```

In Elixir, set it in `config/config.exs`:

```elixir
config :ldclient, logger: MyApp.LDClientLogger
```

You can also set it in code, at any time:

```erlang
ok = application:set_env(ldclient, logger, my_ldclient_logger).
```

```elixir
Application.put_env(:ldclient, :logger, MyApp.LDClientLogger)
```

The SDK reads the setting for each event, so a change applies to the next event. If the module is not loaded, the SDK loads it. Before the SDK calls your module, it checks the log level of the SDK module that logs the event, as in [Showing the SDK's informational messages](#showing-the-sdks-informational-messages).

The SDK calls your module in the process that logs the event. This is an SDK process, or a process of your application that calls the SDK, for example to evaluate a flag. Keep the function short, and do not call the SDK from it: an SDK call can log an event, and the SDK then calls your module again.

If your module raises an exception, the SDK logs the event and an error about the exception with `logger:log/4`, and continues. If the value is not a module that exports `log/4`, the SDK logs with `logger:log/4`. When the `ldclient` application starts with such a value, the SDK logs a warning.

#### Filtering SDK logs

SDK log events have no domain. To route them, set a logger module that adds a domain, as in [Using your own logger module](#using-your-own-logger-module). Then use the OTP domain filter, `logger_filters:domain/2`, to select or drop the SDK's events in a handler. The examples in this section use the domain `[my_app, ldclient]`.

To write the SDK's logs to their own file, add a handler that logs only the events with this domain:

```erlang
ok = logger:add_handler(ldclient_log, logger_std_h, #{
    config => #{file => "log/ldclient.log"},
    filter_default => stop,
    filters => [{ldclient_only, {fun logger_filters:domain/2, {log, sub, [my_app, ldclient]}}}]
}).
```

```elixir
:ok = :logger.add_handler(:ldclient_log, :logger_std_h, %{
  config: %{file: ~c"log/ldclient.log"},
  filter_default: :stop,
  filters: [ldclient_only: {&:logger_filters.domain/2, {:log, :sub, [:my_app, :ldclient]}}]
})
```

To keep the SDK's logs out of the default handler in Erlang, you do not need a filter. The OTP default handler does not print events with the domain `[my_app, ldclient]`. In Elixir, the default handler prints events with any domain, so add a filter that drops the SDK's events:

```elixir
:ok = :logger.add_handler_filter(:default, :drop_ldclient,
  {&:logger_filters.domain/2, {:stop, :sub, [:my_app, :ldclient]}})
```

To do both in `sys.config`, set the logger module in the `ldclient` application, and add the handler in the `logger` parameter of the `kernel` application. The default handler does not change:

```erlang
[{kernel,
  [{logger,
    [{handler, ldclient_log, logger_std_h,
      #{config => #{file => "log/ldclient.log"},
        filter_default => stop,
        filters => [{ldclient_only, {fun logger_filters:domain/2, {log, sub, [my_app, ldclient]}}}]}}]}]},
 {ldclient, [{logger, my_ldclient_logger}]}].
```

In Elixir, configure both in `config/config.exs`. A `filters` key on the default handler replaces the `remote_gl` filter that Elixir adds, so list it again. Put the handler for the file in the `logger` key of your application:

```elixir
config :ldclient, logger: MyApp.LDClientLogger

config :logger, :default_handler,
  filters: [
    remote_gl: {&:logger_filters.remote_gl/2, :stop},
    drop_ldclient: {&:logger_filters.domain/2, {:stop, :sub, [:my_app, :ldclient]}}
  ]

config :my_app, :logger, [
  {:handler, :ldclient_log, :logger_std_h,
   %{
     config: %{file: ~c"log/ldclient.log"},
     filter_default: :stop,
     filters: [ldclient_only: {&:logger_filters.domain/2, {:log, :sub, [:my_app, :ldclient]}}]
   }}
]
```

Elixir adds the handlers in the `logger` key of your application when you call `Logger.add_handlers/1`. Call it in the `start/2` callback of your application, before you start an SDK instance:

```elixir
Logger.add_handlers(:my_app)
```

These filters select only the events that the SDK logs through your module. They do not select the crash reports and supervisor reports that OTP logs for SDK processes, or the logs of the SDK's dependencies. They also do not select the events that the SDK logs with `logger:log/4` when your module raises an exception.

A handler filter does not change the log level. To send the SDK's informational messages to a handler, also set the application level, as in [Showing the SDK's informational messages](#showing-the-sdks-informational-messages).

#### Replacing an `error_logger` report handler

If your application captures SDK logs with `error_logger:add_report_handler/1,2`, that handler no longer receives them in 4.0. Replace it with a `logger` handler that uses the domain filter in [Filtering SDK logs](#filtering-sdk-logs). A `logger` handler is a module that exports `log/2`. To learn more, read [Logger](https://www.erlang.org/doc/apps/kernel/logger_chapter) in the OTP documentation.

### Understanding changes to `start_instance` return values

**In 4.0, `ldclient:start_instance/1,2,3` returns an error tuple in two cases where 3.x raised an error in the calling process** ([#202](https://github.com/launchdarkly/erlang-server-sdk/issues/202)).

| Situation | 3.x | 4.0 |
|---|---|---|
| The instance starts. | `ok` | `ok` |
| An instance with this tag is running. | `{error, already_started, Pid}` | `{error, already_started, Pid}` |
| An instance with this tag exists, but it is restarting. | Raises `{case_clause, {error, already_present}}` | `{error, already_started, restarting}` |
| The instance cannot start. | Raises `{case_clause, {error, Reason}}` | `{error, start_failed, Reason}` |

An instance is restarting when its supervisor stopped and the SDK has not started it again yet, for example because an attempt to start it failed. During an attempt to start it again, the call returns the pid of the new supervisor. The SDK also returns `restarting` for a short time while another call starts or stops the instance, and for an instance that stopped at its restart limit, until you stop it. To learn more, read [Understanding an instance that stopped at its restart limit](#understanding-an-instance-that-stopped-at-its-restart-limit). When 4.0 returns `{error, start_failed, Reason}`, no part of the instance stays running. You can call `start_instance` again after you correct the cause.

#### Why this is a major version

Code that matches the result of `start_instance` can fail on the new values:

* In 3.x, the third element of `{error, already_started, _}` is always a pid. In 4.0, it can be the atom `restarting`. Code that uses it as a pid does not work. For example, `link(restarting)` raises `badarg`, and `erlang:monitor(process, restarting)` immediately sends a `'DOWN'` message with the reason `noproc`, as if the instance had stopped.
* In 3.x, a failed start raises a `case_clause` error from inside the SDK. In 4.0, the call returns `{error, start_failed, Reason}` instead, so code that catches the 3.x error does not run. If your code does not match the new tuple, your code raises a `case_clause` or `try_clause` error (`CaseClauseError` or `TryClauseError` in Elixir).

#### Handling the new return values

Match `restarting` before you use the third element as a pid, and match `start_failed`:

```erlang
case ldclient:start_instance(SdkKey, Tag, Options) of
    ok ->
        ok;
    {error, already_started, Pid} when is_pid(Pid) ->
        %% An instance with this tag is running.
        _ = erlang:monitor(process, Pid),
        ok;
    {error, already_started, restarting} ->
        %% An instance with this tag exists, and the SDK is restarting it.
        ok;
    {error, start_failed, Reason} ->
        logger:error("The LaunchDarkly client did not start: ~p", [Reason]),
        {error, Reason}
end.
```

```elixir
case :ldclient.start_instance(sdk_key, tag, options) do
  :ok ->
    :ok

  {:error, :already_started, pid} when is_pid(pid) ->
    # An instance with this tag is running.
    Process.monitor(pid)
    :ok

  {:error, :already_started, :restarting} ->
    # An instance with this tag exists, and the SDK is restarting it.
    :ok

  {:error, :start_failed, reason} ->
    Logger.error("The LaunchDarkly client did not start: #{inspect(reason)}")
    {:error, reason}
end
```

#### Replacing a `catch` for the 3.x error

If your code catches the error that 3.x raises, match the error tuple instead.

In 3.x:

```erlang
try ldclient:start_instance(SdkKey, Tag, Options) of
    ok -> ok;
    {error, already_started, _Pid} -> ok
catch
    error:{case_clause, {error, Reason}} -> {error, Reason}
end.
```

```elixir
try do
  :ldclient.start_instance(sdk_key, tag, options)
rescue
  e in CaseClauseError -> {:error, elem(e.term, 1)}
else
  :ok -> :ok
  {:error, :already_started, _pid} -> :ok
end
```

In 4.0:

```erlang
case ldclient:start_instance(SdkKey, Tag, Options) of
    ok -> ok;
    {error, already_started, _PidOrRestarting} -> ok;
    {error, start_failed, Reason} -> {error, Reason}
end.
```

```elixir
case :ldclient.start_instance(sdk_key, tag, options) do
  :ok -> :ok
  {:error, :already_started, _pid_or_restarting} -> :ok
  {:error, :start_failed, reason} -> {:error, reason}
end
```

### Understanding changes to starting a running instance

**In 4.0, a `start_instance` call for a tag that is already in use does not change the instance with that tag.** The call returns an `already_started` error at once, and the instance keeps the options that it started with.

In 3.x, a call for a running tag returned the same error, but first it replaced the settings of the running instance with the new options. The instance then used a mix of its old and new options. Evaluations used the new `feature_store` option immediately, and `ldclient:is_offline/1` and `ldclient:initialized/1` used the new `offline` option. Each SDK process of the instance used the new options, such as the SDK key, after it restarted. A call for a tag whose instance was restarting also replaced the settings, and then it raised a `case_clause` error.

In 4.0, a tag that another call starts or stops is in use too. A start for that tag does not wait for the other call:

- A start during a start of the same tag returns `{error, already_started, Pid}` or `{error, already_started, restarting}`. If the first start fails, the tag is free again, and you can start it.
- A start during a stop of the same tag returns the same errors. When the stop returns, the tag is free.
- A stop during a start of the same tag waits for the start, and then stops the instance. If the stop comes before the start adds the supervisor of the instance, the stop returns `{error, not_found, Tag}`, and the instance starts.

The SDK runs each start and stop in a new process. If the process that calls `start_instance` or `stop_instance` exits before the call returns, the start or stop still completes. After a start, the instance runs, and you can stop it. After a stop, the tag is free.

When the ldclient application is not running, a start exits with `{noproc, {ldclient_config, {register, Tag}}}`. The reason names the tag, and not the options. In 3.x, a start raised `{badmatch, undefined}` when the application was not loaded, or a `noproc` error for an internal SDK process.

#### Changing the options of a running instance

If your application calls `start_instance` again to change the options of a running instance, stop the instance first. Then start it with the new options:

```erlang
ok = ldclient:stop_instance(Tag),
ok = ldclient:start_instance(SdkKey, Tag, NewOptions).
```

```elixir
:ok = :ldclient.stop_instance(tag)
:ok = :ldclient.start_instance(sdk_key, tag, new_options)
```

Between the two calls, no instance has the tag. During that time, evaluations for the tag return the default value, and `ldclient:is_offline/1` and `ldclient:initialized/1` raise an error.

#### Stopping a tag that has no instance

In 4.0, `stop_instance` for a tag without an instance returns `{error, not_found, Tag}`. In 3.x, the call raised an error. If your code catches that error, match the tuple instead:

```erlang
case ldclient:stop_instance(Tag) of
    ok -> ok;
    {error, not_found, Tag} -> ok
end.
```

```elixir
case :ldclient.stop_instance(tag) do
  :ok -> :ok
  {:error, :not_found, ^tag} -> :ok
end
```

### Understanding changes to instance restarts

**In 4.0, a restart of an instance starts all parts of the instance again.** In 3.x, when the supervisor of an instance restarted, the new supervisor had no feature store and no update processor. Evaluations then returned the default value, flag updates did not arrive, and `ldclient:initialized/1` could still return `true`. If the supervisor was killed, the restart could fail, and the ldclient application could stop.

In 4.0, the supervisor of an instance starts the feature store, the update processor and the event processes each time it starts. After a restart, the instance loads its flags again and gets updates.

If the update processor of an instance fails again and again, the SDK stops it after more than 10 failures in an hour, and does not start it again. The instance keeps its feature store and its event processes, but it does not get flag updates. To start the update processor again, stop the instance and start it.

#### Understanding an instance that stopped at its restart limit

When a part of an instance fails, the SDK restarts that part. If the parts of an instance restart more than 10 times in 60 seconds, the SDK stops the whole instance and does not start it again. The ldclient application and the other instances continue. In 3.x, the SDK started the supervisor of the instance again, without its feature store and its update processor.

The tag keeps the options of the instance until you stop the instance. Until then:

- `ldclient:initialized/1` returns `false`. `ldclient:is_offline/1` returns the `offline` option of the instance.
- Evaluations return the default value.
- `start_instance` for the tag returns `{error, already_started, restarting}`, and does not start the instance.
- `stop_instance` for the tag returns `ok`, and the tag is free. `stop_all_instances` also stops the instance.

To start the instance again, stop it, and then start it:

```erlang
ok = ldclient:stop_instance(Tag),
ok = ldclient:start_instance(SdkKey, Tag, Options).
```

```elixir
:ok = :ldclient.stop_instance(tag)
:ok = :ldclient.start_instance(sdk_key, tag, options)
```

### Understanding changes to custom feature stores

**In 4.0, a custom feature store gives the SDK the specs of its processes, and the SDK supervises them.** This affects you only if you set the `feature_store` option to your own module that implements the `ldclient_storage_engine` behaviour.

In 3.x, the SDK called `init/3` of the store in the process that called `start_instance`, and `terminate/1` in the process that called `stop_instance`. In 4.0, the behaviour has no `init/3` and no `terminate/1` callbacks. It has a new callback, `child_specs/1`. The read and write callbacks do not change.

#### Why this is a major version

A store module that exports `init/3` and `terminate/1`, and not `child_specs/1`, does not start in 4.0. The SDK does not call `init/3` and `terminate/1`.

#### Moving a store to `child_specs/1`

`child_specs(Tag)` returns a list of child specs. Each time the supervisor of the instance starts, it calls `child_specs/1`, and starts these children before the update processor and the event processes. Move the work of `init/3` to these children, and the work of `terminate/1` to their `terminate` callbacks:

- When the children have started, the `features` and `segments` buckets must be reachable.
- A child must start quickly. One SDK supervisor starts, stops and restarts the instances of all tags, one at a time. When a child starts as part of the start or restart of an instance, the starts, stops and restarts of all other tags wait until its `init` returns. Connect to a database after the start, for example in `handle_continue/2`, or connect on the first request.
- A worker that cleans up must trap exits. Otherwise the SDK does not run its `terminate` callback when it stops the instance.
- The child ids must be unique, and must not be `ldclient_update_sup` or `ldclient_event_sup`.
- A child can read the options of the instance with `ldclient_config:get_value/2`.

In 3.x:

```erlang
init(SupRef, Tag, _Options) ->
    {ok, _} = supervisor:start_child(SupRef, #{id => my_store, start => {my_store_server, start_link, [Tag]}}),
    ok.

terminate(Tag) ->
    my_store_server:stop(Tag).
```

In 4.0:

```erlang
child_specs(Tag) ->
    [#{id => my_store, start => {my_store_server, start_link, [Tag]}}].
```

In Elixir, the same callback returns a list of child specs:

```elixir
def child_specs(tag) do
  [%{id: :my_store, start: {MyStoreServer, :start_link, [tag]}}]
end
```

If a store process exits, the SDK restarts it, and then the update processor, so the update processor loads all flags into the new store. If the store processes exit more than 10 times in 60 seconds, the SDK stops the whole instance. To learn more, read [Understanding an instance that stopped at its restart limit](#understanding-an-instance-that-stopped-at-its-restart-limit).

### Understanding changes to contexts

**Version 4.0 accepts only contexts.** Version 3.x also accepted users in the legacy user format: the maps of the `ldclient_user` module, and any other map that has no `kind`. Version 4.0 removes the `ldclient_user` module and `ldclient_context:new_from_user/1`. A map without a `kind` is not a valid context.

The `user` context kind does not change. A context with `kind => <<"user">>` works as it did in 3.x, unless its key is empty, its `name` is not a string, or its `attributes` map uses a reserved name. To learn more, read [Understanding contexts with an empty key](#understanding-contexts-with-an-empty-key) and [Understanding reserved attribute names](#understanding-reserved-attribute-names).

#### Why this is a major version

Contexts replaced users in version 2.0, and the legacy user format has been deprecated since then. In 3.x, the SDK converts each legacy user to a context before it evaluates flags or sends events. LaunchDarkly SDKs do not do this conversion in the same way. LaunchDarkly is removing the legacy user format from the next major version of most of its SDKs.

The change can break an application that passes users to the SDK. After you upgrade, a call with a user gets default values and sends no events. Because an application can depend on the 3.x behavior, the change is in a major version.

#### Understanding what happens to a map without a kind

In 4.0, the SDK handles a map without a `kind` as it handles every other invalid context:

* `ldclient:variation/3,4` returns the default value. `ldclient:variation_detail/3,4` returns the default value with the reason `{error, user_not_specified}`. The SDK logs a warning that says why the context is invalid, and sends no analytics events for the evaluation.
* `ldclient:all_flags_state/1,2,3` evaluates no flags. The SDK logs one warning that says why the context is invalid. `ldclient:all_flags_state/1,2` return `#{flag_values => #{}}`. `ldclient:all_flags_state/3` returns `#{<<"$valid">> => false, <<"$flagsState">> => #{}}`, the state that it also returns when the client is offline or not initialized.
* `ldclient:identify/1,2`, `ldclient:track/3,4` and `ldclient:track_metric/4,5` log a warning that says why the context is invalid, and send no event.

The change to `all_flags_state` applies to every invalid context. In 3.x, for an invalid context, `all_flags_state` evaluated each flag. It returned `null` for each flag, the state from `ldclient:all_flags_state/3` had `<<"$valid">> => true`, and the SDK logged one warning for each flag.

The SDK does not convert the map. For example, `#{key => <<"user-key-123abc">>}` does not become a `user` context.

`ldclient_context:new_from_map/1` does not give a kind to a map without a `kind`. In 3.x, it gave the map the `user` kind. In 4.0, the result has no kind, so it is an invalid context. Put the kind in the map, with the key `kind` or `<<"kind">>`, or create the context with `ldclient_context:new/1`:

```erlang
%% In 3.x, this is a user context. In 4.0, it is an invalid context.
ldclient_context:new_from_map(#{key => <<"user-key-123abc">>, name => <<"Sandy">>}).

%% In 4.0, both of these are user contexts.
ldclient_context:new_from_map(#{kind => <<"user">>, key => <<"user-key-123abc">>, name => <<"Sandy">>}).
ldclient_context:set(name, <<"Sandy">>, ldclient_context:new(<<"user-key-123abc">>)).
```

```elixir
# In 3.x, this is a user context. In 4.0, it is an invalid context.
:ldclient_context.new_from_map(%{key: "user-key-123abc", name: "Sandy"})

# In 4.0, both of these are user contexts.
:ldclient_context.new_from_map(%{kind: "user", key: "user-key-123abc", name: "Sandy"})
:ldclient_context.set(:name, "Sandy", :ldclient_context.new("user-key-123abc"))
```

#### Understanding contexts with an empty key

In 3.x, the SDK evaluated flags for a context with an empty key, `<<>>`. It allowed the empty key in evaluations so that it could evaluate legacy users. In 4.0, a context with an empty key is invalid for evaluations too. The SDK handles it as it handles a map without a `kind`.

A multi-context is invalid if one of its contexts has an empty key. In 3.x, the SDK accepted such a multi-context for evaluations and for events.

`ldclient_context:is_valid/1` replaces `ldclient_context:is_valid/2`. The second argument of `is_valid/2` chose whether an empty key was valid. In 4.0, an empty key always makes a context invalid.

In 4.0, a context is also invalid if its `name` is not a string, and so is a multi-context with such a name in one of its contexts. In 3.x, the SDK accepted any value and sent it in analytics events. `ldclient_context:set/3,4` and `ldclient_context:new_from_map/1` still put any value in the `name` field, and the context is then invalid. The SDK handles such a context as it handles a map without a `kind`, and the warning says `the name of the "user" context is not a string`.

A name must be a string. If a context has no name, do not set `name`. The SDK treats a `null`, `nil` or `undefined` name as no name instead of rejecting the context, but applications should leave the name out. In 3.x, analytics events sent a `nil` or `undefined` name as the string `"nil"` or `"undefined"`, and a rule such as `name` is not one of `"Sandy"` matched the context. In 4.0, events leave out a `null`, `nil` or `undefined` name, and that rule does not match.

```erlang
%% In 4.0, this context is invalid: "Sandy" is a list.
ldclient_context:set(name, "Sandy", ldclient_context:new(<<"user-key-123abc">>)).

%% Use a binary.
ldclient_context:set(name, <<"Sandy">>, ldclient_context:new(<<"user-key-123abc">>)).
```

```elixir
# In 4.0, this context is invalid: ~c"Sandy" is a charlist.
:ldclient_context.set(:name, ~c"Sandy", :ldclient_context.new("user-key-123abc"))

# Use a string. If there is no name, do not set it.
:ldclient_context.set(:name, "Sandy", :ldclient_context.new("user-key-123abc"))
```

#### Understanding reserved attribute names

In 4.0, a context is invalid if its `attributes` map uses the name of a context field: `key`, `kind`, `anonymous`, `name`, `private_attributes` or `_meta`, as a binary or as an atom. This applies to each context of a multi-context too. In 3.x, the SDK accepted these names, so the change can break an application that builds context maps by hand.

In a context map, the context fields are at the top level, and the custom attributes are in the `attributes` map. In 3.x, a reserved name in the `attributes` map conflicts with the context field of the same name. Evaluations use the context field, but analytics events can use the value from the `attributes` map. For example, a context with `key => <<"user-key-123abc">>` and `<<"key">> => <<"other-key">>` in its `attributes` map is evaluated as `user-key-123abc`, but its events can report it as `other-key`. Also, a `<<"private_attributes">>` entry in the `attributes` map does not make any attribute private.

The SDK handles such a context as it handles a map without a `kind`. The warning names the reserved attributes of each context kind, for example:

```
Flag <<"flag-key-123abc">> evaluated with an invalid context (the attributes map of the "user" context uses reserved names: name); returning default value
```

The SDK checks the `name` of each context before the `attributes` maps. If a context also has a `name` that is not a string, the warning describes the `name` instead.

The SDK checks only the top level of the `attributes` map. A nested object can use these names. For example, `#{<<"address">> => #{<<"key">> => <<"address-key-123abc">>}}` is valid.

`ldclient_context:new_from_map/1` drops these names from the top level of each `attributes` map and keeps the top-level fields: `ldclient_context:new_from_map(#{kind => <<"user">>, key => <<"user-key-123abc">>, attributes => #{<<"key">> => <<"other-key">>, <<"name">> => <<"Sandy">>}})` gives a valid context with the key `user-key-123abc` and no name. In 3.x, the function used `key`, `kind`, `anonymous`, `name` and `private_attributes` from the `attributes` map to set the top-level fields, so put these values at the top level of the map.

To fix the context, put the value in the top-level field, or set it with `ldclient_context:set/3`. For the names `key`, `kind`, `anonymous`, `name` and `private_attributes`, `set/3` and `set/4` set the top-level field. This is the same for the atom and the binary form of the name. Do not use `_meta` as an attribute name: `set/3` puts it in the `attributes` map, so the context is invalid.

In 3.x, the SDK accepts this context:

```erlang
Context = #{
    kind => <<"user">>,
    key => <<"user-key-123abc">>,
    attributes => #{
        <<"name">> => <<"Sandy">>,
        <<"email">> => <<"sandy@example.com">>
    }
}.
```

In 4.0, put `name` at the top level:

```erlang
Context = #{
    kind => <<"user">>,
    key => <<"user-key-123abc">>,
    name => <<"Sandy">>,
    attributes => #{
        <<"email">> => <<"sandy@example.com">>
    }
}.
```

Or create the context with `ldclient_context:set/3`:

```erlang
Context = ldclient_context:set(<<"email">>, <<"sandy@example.com">>,
    ldclient_context:set(name, <<"Sandy">>,
    ldclient_context:new(<<"user-key-123abc">>))).
```

In Elixir, the SDK accepts this context in 3.x:

```elixir
context = %{
  kind: "user",
  key: "user-key-123abc",
  attributes: %{"name" => "Sandy", "email" => "sandy@example.com"}
}
```

In 4.0, put `name` at the top level:

```elixir
context = %{
  kind: "user",
  key: "user-key-123abc",
  name: "Sandy",
  attributes: %{"email" => "sandy@example.com"}
}
```

Or create the context with `:ldclient_context.set/3`:

```elixir
context = :ldclient_context.new("user-key-123abc")
context = :ldclient_context.set(:name, "Sandy", context)
context = :ldclient_context.set("email", "sandy@example.com", context)
```

An Elixir map such as `attributes: %{name: "Sandy"}` has the atom key `:name`. The atom forms are reserved too.

In a multi-context, make the same change in each context. To set a field in one context of a multi-context, use `ldclient_context:set/4`.

If you run Dialyzer, it reports a context map in your code whose `attributes` map has an atom key, such as `name`. It cannot report a binary key, such as `<<"name">>`.

#### Replacing a user with a context

Create a context with `ldclient_context:new/1` (a `user` context) or `ldclient_context:new/2` (a context of another kind). Then add attributes with `ldclient_context:set/3` and private attributes with `ldclient_context:set_private_attributes/2`.

In 3.x, a user looks like this:

```erlang
User = #{
    key => <<"user-key-123abc">>,
    name => <<"Sandy">>,
    email => <<"sandy@example.com">>,
    custom => #{<<"groups">> => [<<"beta_testers">>]},
    private_attribute_names => [<<"email">>]
},
ldclient:variation(<<"flag-key-123abc">>, User, false).
```

In 4.0, use a context:

```erlang
Context = ldclient_context:set_private_attributes([<<"email">>],
    ldclient_context:set(<<"groups">>, [<<"beta_testers">>],
    ldclient_context:set(<<"email">>, <<"sandy@example.com">>,
    ldclient_context:set(name, <<"Sandy">>,
    ldclient_context:new(<<"user-key-123abc">>))))),
ldclient:variation(<<"flag-key-123abc">>, Context, false).
```

Elixir applications often pass a map such as `%{key: "user-key-123abc"}`. In 4.0, use a context:

```elixir
context = :ldclient_context.new("user-key-123abc")
context = :ldclient_context.set(:name, "Sandy", context)
context = :ldclient_context.set("email", "sandy@example.com", context)
context = :ldclient_context.set_private_attributes(["email"], context)
:ldclient.variation("flag-key-123abc", context, false)
```

For a context of another kind, give the kind as the second argument:

```elixir
:ldclient_context.new("org-key-123abc", "org")
```

You can also create a context from a map with `ldclient_context:new_from_map/1`. The map must have the shape of a context: put the custom attributes in the `attributes` map, and use context attribute names in `private_attributes`. The map must have a `kind`. If the map has no `kind`, the result is an invalid context.

Do not pass a map in the 3.x user format to `new_from_map/1`. A map in this format has no `kind`, so the result is an invalid context. If you add a `kind` to the map, the function still does not convert the fields of a user. It keeps top-level keys such as `email`, `custom` and `private_attribute_names` at the top level of the context. Evaluations do not read these keys, so rules on these attributes do not match. The SDK sends these keys in analytics events. Because `private_attribute_names` is not a context field, the SDK does not redact the attributes that it names. To convert a user map, read [Converting a map in the 3.x user format](#converting-a-map-in-the-3x-user-format).

```erlang
Context = ldclient_context:new_from_map(#{
    kind => <<"user">>,
    key => <<"user-key-123abc">>,
    name => <<"Sandy">>,
    private_attributes => [<<"email">>],
    attributes => #{
        email => <<"sandy@example.com">>,
        groups => [<<"beta_testers">>]
    }
}).
```

```elixir
context = :ldclient_context.new_from_map(%{
  kind: "user",
  key: "user-key-123abc",
  name: "Sandy",
  private_attributes: ["email"],
  attributes: %{email: "sandy@example.com", groups: ["beta_testers"]}
})
```

#### Mapping user fields to context attributes

In 3.x, the SDK renamed some user fields when it converted a user to a context. To keep the flag rules that target these attributes working, use the context names:

| 3.x user field | 4.0 context |
|---|---|
| `key` | `key` |
| `name` | `name` |
| `anonymous` | `anonymous` |
| `ip`, `country`, `email`, `avatar` | The attributes `<<"ip">>`, `<<"country">>`, `<<"email">>` and `<<"avatar">>` |
| `first_name`, `last_name` | The attributes `<<"firstName">>` and `<<"lastName">>` |
| Each entry in `custom` | An attribute with the same name |
| `private_attribute_names` | `private_attributes` |

A private attribute of a context uses the attribute name of the context, such as `<<"firstName">>`. If the value starts with `/`, it is a path to a value in a nested attribute. In 3.x, the SDK used each private attribute name of a user as a literal attribute name.

#### Converting a map in the 3.x user format

If your application keeps users in the 3.x format, for example in a session store, convert each user to a context. This function follows the table in [Mapping user fields to context attributes](#mapping-user-fields-to-context-attributes). It copies the private attribute names without changes, so they must use the context attribute names.

```erlang
%% Convert a map in the 3.x user format to a user context.
user_to_context(#{key := Key} = User) ->
    Custom = maps:get(custom, User, #{}),
    WithCustom = maps:fold(fun ldclient_context:set/3, ldclient_context:new(Key), Custom),
    WithFields = maps:fold(fun set_user_field/3, WithCustom, User),
    PrivateNames = maps:get(private_attribute_names, User, []),
    ldclient_context:set_private_attributes(PrivateNames, WithFields).

set_user_field(first_name, Value, Context) -> ldclient_context:set(<<"firstName">>, Value, Context);
set_user_field(last_name, Value, Context) -> ldclient_context:set(<<"lastName">>, Value, Context);
set_user_field(Field, Value, Context) when Field =:= name; Field =:= anonymous; Field =:= ip;
        Field =:= country; Field =:= email; Field =:= avatar ->
    ldclient_context:set(Field, Value, Context);
set_user_field(_Field, _Value, Context) ->
    Context.
```

```elixir
defmodule MyApp.Users do
  # Convert a map in the 3.x user format to a user context.
  def to_context(%{key: key} = user) do
    custom = Map.get(user, :custom, %{})
    context = Enum.reduce(custom, :ldclient_context.new(key), fn {name, value}, acc ->
      :ldclient_context.set(name, value, acc)
    end)
    context = Enum.reduce(user, context, &set_user_field/2)
    :ldclient_context.set_private_attributes(Map.get(user, :private_attribute_names, []), context)
  end

  defp set_user_field({:first_name, value}, context), do: :ldclient_context.set("firstName", value, context)
  defp set_user_field({:last_name, value}, context), do: :ldclient_context.set("lastName", value, context)

  defp set_user_field({field, value}, context)
       when field in [:name, :anonymous, :ip, :country, :email, :avatar],
       do: :ldclient_context.set(field, value, context)

  defp set_user_field(_field, context), do: context
end
```

#### Replacing the removed functions and types

| Removed in 4.0 | Use instead |
|---|---|
| `ldclient_user:new/1` | `ldclient_context:new/1` |
| `ldclient_user:new_from_map/1` | `ldclient_context:new/1` with `ldclient_context:set/3`. To convert a map in the 3.x user format, read [Converting a map in the 3.x user format](#converting-a-map-in-the-3x-user-format). `ldclient_context:new_from_map/1` does not convert these maps. |
| `ldclient_user:get/2` | `ldclient_context:get/3` |
| `ldclient_user:set/3` | `ldclient_context:set/3` |
| `ldclient_user:set_private_attribute_names/2` | `ldclient_context:set_private_attributes/2` |
| `ldclient_user:scrub/2`, `ldclient_user:event_format/1` | No replacement. The SDK removes private attributes when it sends events. |
| `ldclient_context:new_from_user/1` | `ldclient_context:new/1` with `ldclient_context:set/3`. To convert a map in the 3.x user format, read [Converting a map in the 3.x user format](#converting-a-map-in-the-3x-user-format). `ldclient_context:new_from_map/1` does not convert these maps. |
| `ldclient_context:is_valid/2` | `ldclient_context:is_valid/1`. An empty key always makes a context invalid. |
| `ldclient_user:user()` | `ldclient_context:context()` |
| `ldclient_user:key()` | `ldclient_context:key()` |
| `ldclient_user:attribute()` | `ldclient_context:attribute_key()` |

The `ldclient` functions now have the type `ldclient_context:context()` for the context argument. If you run Dialyzer, it can report a call that passes a map without a `kind`. It reports the call only when it can see that the map has no `kind`, for example a map that your code builds. It does not report a map that comes from external data.

### Understanding changes to event compression

**Version 4.0 compresses analytics event payloads with gzip by default.** Version 3.x sent them uncompressed. In 4.0, the SDK sends each payload with the `Content-Encoding: gzip` header. The events in the payload do not change.

A compressed payload is much smaller than the JSON, so the SDK uses less network bandwidth to send events. The `size` measurement of the `[ldclient, events, flush]` telemetry event is still the size of the JSON before compression.

#### Why this is a major version

Relay Proxy versions before 8.9 cannot accept compressed events. If your application sends events through one of these versions, the events do not reach LaunchDarkly. These versions answer with success before they read the payload, so the SDK reports the events as delivered while they are lost. Because the new default can stop event delivery for some applications, the change is in a major version.

#### Using the Relay Proxy

If your application sends events through the Relay Proxy, turn off event compression. This is necessary for Relay Proxy versions before 8.9. Relay Proxy 8.9 and later accept compressed events, but they decompress each payload and compress it again. This uses CPU in your application and in the Relay Proxy, and saves little bandwidth on the network between them.

#### Turning off event compression

Set the `compress_events` option to `false` when you start the client:

```erlang
ldclient:start_instance("sdk-key", #{
    events_uri => "https://relay.example.com",
    compress_events => false
}).
```

```elixir
:ldclient.start_instance(~c"sdk-key", %{
  events_uri: ~c"https://relay.example.com",
  compress_events: false
})
```

The option applies only to the instance that you start with it. For a named instance, pass the options to `ldclient:start_instance/3`.

#### Removing the `events_dispatcher` option

Version 4.0 removes the `events_dispatcher` option. The option was only for the tests of the SDK, and the documentation did not describe it. The SDK ignores the option and always sends events with its own HTTP client. If your application sets the option, remove it.

### Understanding the new telemetry events

**Version 4.0 emits [telemetry](https://hexdocs.pm/telemetry/) events for flag evaluations and for the delivery of analytics events.** The SDK now depends on the `telemetry` library (`~> 1.0`), so your build gets it with the SDK.

The events come from the new analytics event pipeline in 4.0 ([#202](https://github.com/launchdarkly/erlang-server-sdk/issues/202)). The new pipeline changes how the SDK buffers and sends analytics events, but it needs no changes to your application.

This change does not break existing code. You do not have to use the events. If you attach a handler, read [Writing fast handlers](#writing-fast-handlers), because a handler for evaluations runs in your application's processes.

#### Understanding the events

The metadata of every event contains the instance `tag`. Durations are in native time units. Use `erlang:convert_time_unit/3` or `System.convert_time_unit/3` to convert them. The `ldclient` module documentation also describes the events.

| Event | When the SDK emits it | Measurements | Metadata |
|---|---|---|---|
| `[ldclient, evaluation, stop]` | `variation/3,4` or `variation_detail/3,4` evaluated a flag. `all_flags_state/1,2,3` does not emit it. | `duration` | `flag_key`, `variation` (the variation index, or `null`) |
| `[ldclient, events, flush]` | The SDK delivered a batch of events, or it discarded the batch after it failed to deliver it. The SDK does not send a failed batch again. | `count` (events in the batch), `size` (bytes of JSON), `duration` (the time to deliver the batch, retries included) | `outcome` (`succeeded` or `failed`), and `status_code` after an HTTP error response |
| `[ldclient, events, published]` | The SDK delivered a batch of events. | `count` | |
| `[ldclient, events, send_error]` | An attempt to deliver a batch failed. | `count` (always `1`) | `type` (`temporary`, `permanent` or `worker_exit`), and `status_code` after an HTTP error response |
| `[ldclient, events, dropped]` | The SDK discarded events before delivery. The event reports the number since the previous report, one event for each reason. | `count` | `reason`: `capacity` (the buffer was full, and the summary still counts the evaluations) or `unencodable` (the event could not be encoded as JSON) |
| `[ldclient, events, shed]` | The SDK discarded events because they arrived faster than it could process them. The event reports the number since the previous report. The summary does not count the evaluations among them, and `dropped` does not include them. | `count` | |
| `[ldclient, events, flush_skipped]` | A flush found all delivery workers busy. The flush runs when a worker is free. | `count` (always `1`) | |
| `[ldclient, events, pool_size]` | The number of delivery workers changed. | `workers` | `direction` (`initial`, `up` or `down`) |

#### Attaching a handler

Use `telemetry:attach/4` for one event, or `telemetry:attach_many/4` for a list of events. Attach the handler once, for example in the `start/2` callback of your application. You can attach it before or after you start an SDK instance. The handler ID must be unique. If a handler with the same ID is attached, `attach/4` returns `{error, already_exists}`.

This handler logs a warning when an evaluation takes more than one millisecond:

```erlang
-module(my_app_ldclient_telemetry).

-export([attach/0, handle_event/4]).

attach() ->
    telemetry:attach(
        my_app_slow_flag_evaluations,
        [ldclient, evaluation, stop],
        fun ?MODULE:handle_event/4,
        #{threshold_us => 1000}).

handle_event([ldclient, evaluation, stop], #{duration := Duration},
             #{tag := Tag, flag_key := FlagKey}, #{threshold_us := Threshold}) ->
    Micros = erlang:convert_time_unit(Duration, native, microsecond),
    case Micros > Threshold of
        true ->
            logger:warning("Evaluation of ~ts on ~p took ~b us", [FlagKey, Tag, Micros]);
        false ->
            ok
    end.
```

```elixir
defmodule MyApp.LDClientTelemetry do
  require Logger

  def attach do
    :telemetry.attach(
      "my-app-slow-flag-evaluations",
      [:ldclient, :evaluation, :stop],
      &__MODULE__.handle_event/4,
      %{threshold_us: 1000}
    )
  end

  def handle_event([:ldclient, :evaluation, :stop], %{duration: duration},
        %{tag: tag, flag_key: flag_key}, %{threshold_us: threshold}) do
    micros = System.convert_time_unit(duration, :native, :microsecond)

    if micros > threshold do
      Logger.warning("Evaluation of #{flag_key} on #{inspect(tag)} took #{micros} us")
    end
  end
end
```

Pass a capture of an exported function, `fun Module:Function/4` in Erlang or `&Module.function/4` in Elixir, as these examples do. The `telemetry` documentation recommends this, because an anonymous function or a local capture such as `fun handle_event/4` is slower to call.

#### Writing fast handlers

`telemetry` calls each handler synchronously, in the process that emits the event:

* The SDK emits `[ldclient, evaluation, stop]` in the process that calls `variation` or `variation_detail`. The time that your handler takes adds to every evaluation in your application.
* The SDK emits the `[ldclient, events, ...]` events in its own processes. A slow handler delays the processing and delivery of analytics events. If events arrive faster than the SDK can process them, the SDK sheds them.

Keep handlers short. For slow work, such as a network call, send a message to another process from the handler.

If a handler raises an exception, `telemetry` logs an error and detaches the handler. The SDK continues to work, but the handler gets no more events.
