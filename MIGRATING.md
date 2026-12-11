# Migration guide

This guide explains the changes in each major version of the LaunchDarkly Server-Side SDK for Erlang/Elixir that can require changes to your application.

## Migrating from 3.x to 4.0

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

### Understanding changes to starting a running instance

**In 4.0, a `start_instance` call for a tag that is already in use does not change the instance with that tag.** The call returns an `already_started` error, and the instance keeps the options that it started with.

In 3.x, the call returned the same error, but first it replaced the settings of the running instance with the new options. The instance then used a mix of its old and new options. Evaluations used the new `feature_store` option immediately, and `ldclient:is_offline/1` and `ldclient:initialized/1` used the new `offline` option. Each SDK process of the instance used the new options, such as the SDK key, after it restarted.

In 4.0, the SDK runs calls to `start_instance` and `stop_instance` one at a time, for all tags. A start that takes a long time delays the other calls until it completes.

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
