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

### Understanding changes to contexts

**Version 4.0 accepts only contexts.** Version 3.x also accepted users in the legacy user format: the maps of the `ldclient_user` module, and any other map that has no `kind`. Version 4.0 removes the `ldclient_user` module and `ldclient_context:new_from_user/1`. A map without a `kind` is not a valid context.

The `user` context kind does not change. A context with `kind => <<"user">>` works as it did in 3.x.

#### Why this is a major version

Contexts replaced users in version 2.0, and the legacy user format has been deprecated since then. In 3.x, the SDK converts each legacy user to a context before it evaluates flags or sends events. LaunchDarkly SDKs do not do this conversion in the same way. LaunchDarkly is removing the legacy user format from the next major version of most of its SDKs.

The change can break an application that passes users to the SDK. After you upgrade, a call with a user gets default values and sends no events. Because an application can depend on the 3.x behavior, the change is in a major version.

#### Understanding what happens to a map without a kind

In 4.0, the SDK handles a map without a `kind` as it handles every other invalid context:

* `ldclient:variation/3,4` returns the default value. `ldclient:variation_detail/3,4` returns the default value with the reason `{error, user_not_specified}`. The SDK logs a warning and sends no analytics events for the evaluation.
* `ldclient:all_flags_state/1,2,3` returns `null` for each flag.
* `ldclient:identify/1,2`, `ldclient:track/3,4` and `ldclient:track_metric/4,5` log a warning and send no event.

The SDK does not convert the map. For example, `#{key => <<"user-key-123abc">>}` does not become a `user` context.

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

You can also create a context from a map with `ldclient_context:new_from_map/1`. If the map has no `kind`, the result is a `user` context. Put the custom attributes in the `attributes` map. `new_from_map/1` keeps other top-level keys at the top level of the context, and evaluations do not read them.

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

#### Replacing the removed functions and types

| Removed in 4.0 | Use instead |
|---|---|
| `ldclient_user:new/1` | `ldclient_context:new/1` |
| `ldclient_user:new_from_map/1` | `ldclient_context:new_from_map/1` |
| `ldclient_user:get/2` | `ldclient_context:get/3` |
| `ldclient_user:set/3` | `ldclient_context:set/3` |
| `ldclient_user:set_private_attribute_names/2` | `ldclient_context:set_private_attributes/2` |
| `ldclient_user:scrub/2`, `ldclient_user:event_format/1` | No replacement. The SDK removes private attributes when it sends events. |
| `ldclient_context:new_from_user/1` | `ldclient_context:new/1,2` with `ldclient_context:set/3`, or `ldclient_context:new_from_map/1` |
| `ldclient_user:user()` | `ldclient_context:context()` |
| `ldclient_user:key()` | `ldclient_context:key()` |
| `ldclient_user:attribute()` | `ldclient_context:attribute_key()` |

The `ldclient` functions now have the type `ldclient_context:context()` for the context argument. If you run Dialyzer, it reports a call that passes a map without a `kind`.
