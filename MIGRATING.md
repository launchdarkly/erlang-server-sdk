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

**Version 4.0 logs through the OTP `logger` module.** Version 3.x logged through `error_logger`. The messages are mostly the same, but what each log event contains, and the level of the SDK's informational messages, are different.

#### Why this is a major version

The `error_logger` API is only for legacy code, and OTP plans to [remove it in a later release](https://www.erlang.org/doc/apps/kernel/logger_chapter#backwards-compatibility-with-error_logger). In 3.x, the SDK's log events carry almost no metadata, so you cannot reliably filter or route them ([#160](https://github.com/launchdarkly/erlang-server-sdk/issues/160)). In 4.0, every SDK log event names its domain and the module that logged it, so you can configure SDK logs like the logs of any other OTP application.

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

In 4.0, a log event from the SDK is a standard `logger` event. Its metadata also holds the `ldclient` domain and the location of the call:

```erlang
#{level => info,
  msg => {"Received event with ~p flags and ~p segments", [360, 0]},
  meta => #{domain => [ldclient],
            mfa => {ldclient_update_stream_server, process_items, 4},
            file => "...", line => ..., pid => ..., gl => ..., time => ...}}
```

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

#### Filtering SDK logs

Every SDK log event has the domain `[ldclient]`. Use `logger_filters:domain/2` to select or drop SDK events in a handler.

To write the SDK's logs to their own file:

```erlang
ok = logger:add_handler(ldclient_log, logger_std_h, #{
    config => #{file => "log/ldclient.log"},
    filter_default => stop,
    filters => [{ldclient_only, {fun logger_filters:domain/2, {log, sub, [ldclient]}}}]
}).
```

To keep the SDK's logs out of the default handler:

```erlang
ok = logger:add_handler_filter(default, drop_ldclient,
    {fun logger_filters:domain/2, {stop, sub, [ldclient]}}).
```

In Elixir 1.15 and later, the default handler is also named `:default`. In earlier versions, it is named `Logger`:

```elixir
:ok = :logger.add_handler_filter(:default, :drop_ldclient,
  {&:logger_filters.domain/2, {:stop, :sub, [:ldclient]}})
```

A handler filter does not change the log level. To send the SDK's informational messages to a handler, also set the application level as shown above.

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

An instance is restarting when its supervisor stopped and the SDK has not started it again yet, for example because an attempt to start it failed. When 4.0 returns `{error, start_failed, Reason}`, no part of the instance stays running. You can call `start_instance` again after you correct the cause.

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

**In 4.0, a `start_instance` call for a tag that is already in use does not change the instance with that tag.** The call returns an `already_started` error, and the instance keeps the options that it started with.

In 3.x, a call for a running tag returned the same error, but first it replaced the settings of the running instance with the new options. The instance then used a mix of its old and new options. Evaluations used the new `feature_store` option immediately, and `ldclient:is_offline/1` and `ldclient:initialized/1` used the new `offline` option. Each SDK process of the instance used the new options, such as the SDK key, after it restarted. A call for a tag whose instance was restarting also replaced the settings, and then it raised a `case_clause` error.

In 4.0, the SDK runs the `start_instance` and `stop_instance` calls for one tag one at a time, in the order of the calls. A call for a tag that another start or stop is using waits until that start or stop completes:

- A second start waits for the first start. If the first start succeeds, the second start returns `{error, already_started, Pid}`. If the first start returns `{error, start_failed, Reason}`, the second start starts the instance with its own options. A first start that raises an error can leave a partly started instance. Then the second start returns `already_started`, and a stop removes the instance.
- A stop waits for the start, and then stops the instance. If the start left no instance, the stop raises an error, as a stop for a tag that never started does.
- A start waits for the stop, and then starts a new instance.

Calls for different tags do not wait for each other, except in the steps that add or remove the supervisor of an instance. Those steps include the `init/2` of a custom event dispatcher. Calls for instances that use the same test data source also wait for each other. Thus a start that waits for its feature store, for example for an unreachable Redis server, does not delay the calls for other tags that do not share its test data source.

If the process that calls `start_instance` exits before the call returns, the SDK stops the parts of the instance that this call started, and removes the options that this call set. If the process that calls `stop_instance` exits before the call returns, the SDK completes the stop.

When a start or stop cannot reach the SDK or cannot write the options, it exits with a reason that names the call and the tag, and not the options:

- If the ldclient application is not running, a start exits with `{noproc, {ldclient_instance, {start, Tag}}}`, and a stop with `{noproc, {ldclient_instance, {stop, Tag}}}`. In 3.x, the reason named an internal SDK process, or a start raised `{badmatch, undefined}` when the application was not loaded.
- While an application stops, for example in the `prep_stop/1` or `stop/1` of your application, the application controller does not answer. A stop then waits 5 seconds, as in 3.x, and exits with `{settings_not_written, {ldclient_instance, {stop, Tag}}}`. A start waits up to 10 seconds, because it also removes the options that it tried to write, and exits with `{settings_not_written, {ldclient_instance, {start, Tag}}}`. In 3.x, both calls exited with a `timeout` reason that held the options of all instances. After such a start, no part of the instance runs. After such a stop, the instance is stopped, and its options are removed when the application controller answers again.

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
