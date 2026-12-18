# Change log

All notable changes to the LaunchDarkly Erlang/Elixir SDK will be documented in this file. This project adheres to [Semantic Versioning](http://semver.org).

## [4.0.0-alpha.2](https://github.com/launchdarkly/erlang-server-sdk/compare/v4.0.0-alpha.1...v4.0.0-alpha.2) (2026-12-18)


### ⚠ BREAKING CHANGES

* Prevent events from reporting attribute values as the context key, kind or name ([#252](https://github.com/launchdarkly/erlang-server-sdk/issues/252))
* Treat a context whose name is not a string as invalid ([#255](https://github.com/launchdarkly/erlang-server-sdk/issues/255))
* Compress analytics event payloads with gzip by default ([#244](https://github.com/launchdarkly/erlang-server-sdk/issues/244))
* Remove support for the legacy user format ([#245](https://github.com/launchdarkly/erlang-server-sdk/issues/245))

### Features

* Compress analytics event payloads with gzip by default ([#244](https://github.com/launchdarkly/erlang-server-sdk/issues/244)) ([dbeaa1c](https://github.com/launchdarkly/erlang-server-sdk/commit/dbeaa1c3cc239e1304c427c69ab7d9a195137e6f))
* Let applications set the logger module for SDK log events ([745960a](https://github.com/launchdarkly/erlang-server-sdk/commit/745960aa3cfd841c60b1ca76bf257dc8dbc19c0d))
* Remove support for the legacy user format ([#245](https://github.com/launchdarkly/erlang-server-sdk/issues/245)) ([00d6f10](https://github.com/launchdarkly/erlang-server-sdk/commit/00d6f100479c4ce998cf2a14d6f6f259679c59a7))


### Bug Fixes

* Accept a context without a name in a multi-context type ([#252](https://github.com/launchdarkly/erlang-server-sdk/issues/252)) ([f272b65](https://github.com/launchdarkly/erlang-server-sdk/commit/f272b65d5b1fb9361322dd50e69353713d3ec49a))
* Prevent events from reporting attribute values as the context key, kind or name ([#252](https://github.com/launchdarkly/erlang-server-sdk/issues/252)) ([f272b65](https://github.com/launchdarkly/erlang-server-sdk/commit/f272b65d5b1fb9361322dd50e69353713d3ec49a))
* Show the SDK's warnings and errors in the OTP default handler ([#249](https://github.com/launchdarkly/erlang-server-sdk/issues/249)) ([745960a](https://github.com/launchdarkly/erlang-server-sdk/commit/745960aa3cfd841c60b1ca76bf257dc8dbc19c0d))
* Treat a context whose name is not a string as invalid ([#255](https://github.com/launchdarkly/erlang-server-sdk/issues/255)) ([a0c7a0c](https://github.com/launchdarkly/erlang-server-sdk/commit/a0c7a0c505c0c966687a72b48ea28f1087f51dc2))

## [4.0.0-alpha.1](https://github.com/launchdarkly/erlang-server-sdk/compare/v3.13.1...v4.0.0-alpha.1) (2026-12-10)


### ⚠ BREAKING CHANGES

* scalable, non-blocking event pipeline with a pooled autoscaling dispatcher ([#202](https://github.com/launchdarkly/erlang-server-sdk/issues/202))
* Require Erlang/OTP 27 or later ([#239](https://github.com/launchdarkly/erlang-server-sdk/issues/239))
* Migrate from error_logger to OTP logger module ([#173](https://github.com/launchdarkly/erlang-server-sdk/issues/173))

### Features

* Migrate from error_logger to OTP logger module ([#173](https://github.com/launchdarkly/erlang-server-sdk/issues/173)) ([066c2f4](https://github.com/launchdarkly/erlang-server-sdk/commit/066c2f481c1ebd46cdeb39db4674091329916fbb))
* Require Erlang/OTP 27 or later ([#239](https://github.com/launchdarkly/erlang-server-sdk/issues/239)) ([caeb73d](https://github.com/launchdarkly/erlang-server-sdk/commit/caeb73d6962de602c7fdd4723d0927467a9e56ad))
* scalable, non-blocking event pipeline with a pooled autoscaling dispatcher ([#202](https://github.com/launchdarkly/erlang-server-sdk/issues/202)) ([cf6d9f3](https://github.com/launchdarkly/erlang-server-sdk/commit/cf6d9f31ada80d1cd9fdba0ff693129dac6e7db5))


### Bug Fixes

* match numeric values by value in the in operator ([#236](https://github.com/launchdarkly/erlang-server-sdk/issues/236)) ([71a8b05](https://github.com/launchdarkly/erlang-server-sdk/commit/71a8b053034efc1f7932edef675ceae982ca3022))

## [3.13.1](https://github.com/launchdarkly/erlang-server-sdk/compare/v3.13.0...v3.13.1) (2026-12-01)


### Bug Fixes

* Prevent polling from keeping a stale ETag after a response without one ([#228](https://github.com/launchdarkly/erlang-server-sdk/issues/228)) ([5e03a58](https://github.com/launchdarkly/erlang-server-sdk/commit/5e03a58021145c0053403892cd3664e75576143a))

## [3.13.0](https://github.com/launchdarkly/erlang-server-sdk/compare/v3.12.2...v3.13.0) (2026-11-20)


### Features

* Request and decode gzip-compressed polling responses ([#212](https://github.com/launchdarkly/erlang-server-sdk/issues/212)) ([3d8431c](https://github.com/launchdarkly/erlang-server-sdk/commit/3d8431cc93311f2389f253b7f7f8bbb644eda724))


### Bug Fixes

* Ensure daemon mode works correctly with Redis ([#216](https://github.com/launchdarkly/erlang-server-sdk/issues/216)) ([f6eb58d](https://github.com/launchdarkly/erlang-server-sdk/commit/f6eb58d8626197773a351468757371fb29f90483))
* Make TestData value_for_all return its value when targeting is off ([#210](https://github.com/launchdarkly/erlang-server-sdk/issues/210)) ([baf5cbc](https://github.com/launchdarkly/erlang-server-sdk/commit/baf5cbcbcef00a743ec6939f31467ea35432a563))
* Record the evaluation of a prerequisite flag that is off ([#218](https://github.com/launchdarkly/erlang-server-sdk/issues/218)) ([b06cd16](https://github.com/launchdarkly/erlang-server-sdk/commit/b06cd16b427e3414f8c07b0395ae3e866fffd3be))
* Report CLIENT_NOT_READY instead of FLAG_NOT_FOUND before the first successful poll ([#221](https://github.com/launchdarkly/erlang-server-sdk/issues/221)) ([0ca95f6](https://github.com/launchdarkly/erlang-server-sdk/commit/0ca95f671f0aa448b46b227a5a47a0e7bb787999))
* Restart the stream when a delete event has a version that is not an integer ([#213](https://github.com/launchdarkly/erlang-server-sdk/issues/213)) ([5fbf4e9](https://github.com/launchdarkly/erlang-server-sdk/commit/5fbf4e9f689732cbc701abc5228ca8a91b5a8723))
* Stop the Redis store from writing a "null" item that other SDKs read as a flag or segment ([#215](https://github.com/launchdarkly/erlang-server-sdk/issues/215)) ([ec6c8ff](https://github.com/launchdarkly/erlang-server-sdk/commit/ec6c8ffd628ffb3c17b3952d44c4f933e811a6ec))
* Treat null optional properties in flag and segment data as omitted ([#219](https://github.com/launchdarkly/erlang-server-sdk/issues/219)) ([05d8350](https://github.com/launchdarkly/erlang-server-sdk/commit/05d835085d39df31b2ac1452b703dc1bba1d2ff9))

## [3.12.2](https://github.com/launchdarkly/erlang-server-sdk/compare/v3.12.1...v3.12.2) (2026-11-02)


### Bug Fixes

* Remove the emSign ECC Root CA - G3 filter from the bundled certifi store, because certifi 2.18.0 no longer includes that root ([787bc28](https://github.com/launchdarkly/erlang-server-sdk/commit/787bc28560bf33c1a296516d124d44e87a424f3d))
* Require certifi 2.18.0 or later ([787bc28](https://github.com/launchdarkly/erlang-server-sdk/commit/787bc28560bf33c1a296516d124d44e87a424f3d))

## [3.12.1](https://github.com/launchdarkly/erlang-server-sdk/compare/v3.12.0...v3.12.1) (2026-10-20)


### Bug Fixes

* Filter emSign ECC Root CA - G3 out of the bundled certifi store ([#206](https://github.com/launchdarkly/erlang-server-sdk/issues/206)) ([6c5980d](https://github.com/launchdarkly/erlang-server-sdk/commit/6c5980d69b1b15ff6a944ef5bc96d4bb2070e1d3))
* return the default value for an invalid context without creating analytics events ([#204](https://github.com/launchdarkly/erlang-server-sdk/issues/204)) ([0bc26ea](https://github.com/launchdarkly/erlang-server-sdk/commit/0bc26ea532db89365aa0932bd64002eb400c9b73))

## [3.12.0](https://github.com/launchdarkly/erlang-server-sdk/compare/v3.11.3...v3.12.0) (2026-10-06)


### Features

* add a read timeout to the streaming data source ([#200](https://github.com/launchdarkly/erlang-server-sdk/issues/200)) ([563ae28](https://github.com/launchdarkly/erlang-server-sdk/commit/563ae28422744f5446ee4a7dffc6f8a4dec4cb99))

## [3.11.3](https://github.com/launchdarkly/erlang-server-sdk/compare/v3.11.2...v3.11.3) (2026-09-23)


### Bug Fixes

* Log the cached-data evaluation warning only once per client ([#197](https://github.com/launchdarkly/erlang-server-sdk/issues/197)) ([555a2eb](https://github.com/launchdarkly/erlang-server-sdk/commit/555a2eb94b124a3037e7eab8ec524b12f2989a9d))

## [3.11.2](https://github.com/launchdarkly/erlang-server-sdk/compare/v3.11.1...v3.11.2) (2026-07-31)


### Bug Fixes

* Close streaming connection promptly when client is closed ([#195](https://github.com/launchdarkly/erlang-server-sdk/issues/195)) ([98eb562](https://github.com/launchdarkly/erlang-server-sdk/commit/98eb562a0d22ab2192de55546ce6fc15de4549c6))

## [3.11.1](https://github.com/launchdarkly/erlang-server-sdk/compare/v3.11.0...v3.11.1) (2026-07-21)


### Bug Fixes

* Redact anonymous context attributes in custom events ([#191](https://github.com/launchdarkly/erlang-server-sdk/issues/191)) ([56d2fb4](https://github.com/launchdarkly/erlang-server-sdk/commit/56d2fb45d09b390c2f4000a964c1d7b5375c8784))

## [3.11.0](https://github.com/launchdarkly/erlang-server-sdk/compare/v3.10.1...v3.11.0) (2026-06-17)


### Features

* Ensure shotgun dependency is at least 1.2.2. ([#189](https://github.com/launchdarkly/erlang-server-sdk/issues/189)) ([b06a5c6](https://github.com/launchdarkly/erlang-server-sdk/commit/b06a5c6ca5948ba5417fc113ae7002ecc971ae8f))
* Update rebar config, use shotgun ~&gt; 1.2 ([#187](https://github.com/launchdarkly/erlang-server-sdk/issues/187)) ([6c3e626](https://github.com/launchdarkly/erlang-server-sdk/commit/6c3e626fbb14935210e6e8be751e239a095f3d9b))

## [3.10.1](https://github.com/launchdarkly/erlang-server-sdk/compare/v3.10.0...v3.10.1) (2026-05-28)


### Bug Fixes

* Fix apache license format ([#183](https://github.com/launchdarkly/erlang-server-sdk/issues/183)) ([de83758](https://github.com/launchdarkly/erlang-server-sdk/commit/de83758033c19aadfcdb79809eb3129c58d1b01b))

## [3.10.0](https://github.com/launchdarkly/erlang-server-sdk/compare/v3.9.0...v3.10.0) (2026-05-28)


### Features

* add X-LaunchDarkly-Instance-Id header ([#181](https://github.com/launchdarkly/erlang-server-sdk/issues/181)) ([2fbe6cc](https://github.com/launchdarkly/erlang-server-sdk/commit/2fbe6cc9069deda079c33184343cbf82d8a3ce3a))

## [3.9.0](https://github.com/launchdarkly/erlang-server-sdk/compare/v3.8.1...v3.9.0) (2026-02-09)


### Features

* Support combining multi-contexts using ldcontext:new_multi_from. ([#167](https://github.com/launchdarkly/erlang-server-sdk/issues/167)) ([7c9f934](https://github.com/launchdarkly/erlang-server-sdk/commit/7c9f934ec307d266ce0c4588c83c822021508a07)), closes [#126](https://github.com/launchdarkly/erlang-server-sdk/issues/126)


### Bug Fixes

* Fix an issue where &lt;<kind&gt;> would be included in the list of context kinds when kind was binary. ([#168](https://github.com/launchdarkly/erlang-server-sdk/issues/168)) ([8cdee5c](https://github.com/launchdarkly/erlang-server-sdk/commit/8cdee5cfcc13f9a6dd1f49ba5ce91ed2007c36b5))

## [3.8.1](https://github.com/launchdarkly/erlang-server-sdk/compare/v3.8.0...v3.8.1) (2025-11-12)


### Bug Fixes

* Handle connection errors during read operations. ([#163](https://github.com/launchdarkly/erlang-server-sdk/issues/163)) ([5838c2b](https://github.com/launchdarkly/erlang-server-sdk/commit/5838c2b31609e2e27ffa6bfed7ad1725f7725188))
* Handle redis errors during mutations. ([#165](https://github.com/launchdarkly/erlang-server-sdk/issues/165)) ([9dbe853](https://github.com/launchdarkly/erlang-server-sdk/commit/9dbe8535c376cd992a089d2b82f63311f93b4494))
* Prevent uninitialized SDK warning in daemon mode. ([#162](https://github.com/launchdarkly/erlang-server-sdk/issues/162)) ([0961922](https://github.com/launchdarkly/erlang-server-sdk/commit/0961922ac65ba91ee9b11bb30f54d4ef2ffe2996))
* Redact SDK in gen_server descriptions and network errors. ([#166](https://github.com/launchdarkly/erlang-server-sdk/issues/166)) ([3a4e005](https://github.com/launchdarkly/erlang-server-sdk/commit/3a4e005f55b0a3a96e11371d311c9b2bf990b5b9))

## [3.8.0](https://github.com/launchdarkly/erlang-server-sdk/compare/v3.7.2...v3.8.0) (2025-08-08)


### Features

* Update minimum OTP version to 24. ([82f0e77](https://github.com/launchdarkly/erlang-server-sdk/commit/82f0e773475f5cd78a54d2aad36994e129f9cbd0))


### Bug Fixes

* Fix issue where sometimes a dropped stream would not reconnect. ([82f0e77](https://github.com/launchdarkly/erlang-server-sdk/commit/82f0e773475f5cd78a54d2aad36994e129f9cbd0))

## [3.7.2](https://github.com/launchdarkly/erlang-server-sdk/compare/v3.7.1...v3.7.2) (2025-06-25)


### Bug Fixes

* Fix an issue with rollouts with a missing attribute. ([#153](https://github.com/launchdarkly/erlang-server-sdk/issues/153)) ([a94ed9c](https://github.com/launchdarkly/erlang-server-sdk/commit/a94ed9c50f6f65f155d1604e29eedab8780192a9)), closes [#152](https://github.com/launchdarkly/erlang-server-sdk/issues/152)

## [3.7.1](https://github.com/launchdarkly/erlang-server-sdk/compare/v3.7.0...v3.7.1) (2025-06-03)


### Bug Fixes

* Change certifi dependency to a minimum version. ([#150](https://github.com/launchdarkly/erlang-server-sdk/issues/150)) ([b1a91c0](https://github.com/launchdarkly/erlang-server-sdk/commit/b1a91c0ccc91ca130b243d53bbd65288fa6f0fbf)), closes [#149](https://github.com/launchdarkly/erlang-server-sdk/issues/149)

## [3.7.0](https://github.com/launchdarkly/erlang-server-sdk/compare/v3.6.0...v3.7.0) (2025-05-08)


### Features

* Inline context for custom events ([#147](https://github.com/launchdarkly/erlang-server-sdk/issues/147)) ([1cd2357](https://github.com/launchdarkly/erlang-server-sdk/commit/1cd2357ee71b4fb003445856fa1ca4e5b5575e93))

## [3.6.0](https://github.com/launchdarkly/erlang-server-sdk/compare/v3.5.0...v3.6.0) (2025-03-17)


### Features

* Add support for setting the redis username when using redis persistence. ([#142](https://github.com/launchdarkly/erlang-server-sdk/issues/142)) ([c37fefd](https://github.com/launchdarkly/erlang-server-sdk/commit/c37fefdcf0788deab39ae0ecb351dab25ddb34c6))
* Update certifi to 2.14.0 ([#144](https://github.com/launchdarkly/erlang-server-sdk/issues/144)) ([69771cf](https://github.com/launchdarkly/erlang-server-sdk/commit/69771cf5f20147f10d785c759e694719b88dd44a))

## [3.5.0](https://github.com/launchdarkly/erlang-server-sdk/compare/v3.4.0...v3.5.0) (2024-11-07)


### Features

* Updates shotgun version to 1.1.0 release ([#139](https://github.com/launchdarkly/erlang-server-sdk/issues/139)) ([52dafc3](https://github.com/launchdarkly/erlang-server-sdk/commit/52dafc354ecc93145b6f6b833799d91c5611dfb9))

## [3.4.0](https://github.com/launchdarkly/erlang-server-sdk/compare/v3.3.1...v3.4.0) (2024-10-24)


### Features

* Add support for client-side prerequisite events. ([167308a](https://github.com/launchdarkly/erlang-server-sdk/commit/167308a01dc334ef960e56d976b6be32bac60326))
* Add support for client-side visibility for all_flags_state. ([167308a](https://github.com/launchdarkly/erlang-server-sdk/commit/167308a01dc334ef960e56d976b6be32bac60326))
* Use ets for last-known server-time. ([#136](https://github.com/launchdarkly/erlang-server-sdk/issues/136)) ([568ac51](https://github.com/launchdarkly/erlang-server-sdk/commit/568ac5146cf881a63d33d2576ca6dc9490c9c002))

## [3.3.1](https://github.com/launchdarkly/erlang-server-sdk/compare/v3.3.0...v3.3.1) (2024-09-23)


### Bug Fixes

* Add mising events_uri type to options ([#133](https://github.com/launchdarkly/erlang-server-sdk/issues/133)) ([65bb39c](https://github.com/launchdarkly/erlang-server-sdk/commit/65bb39c48172bb5c2492b8d66b212f0e3bb1dcdc))

## [3.3.0](https://github.com/launchdarkly/erlang-server-sdk/compare/v3.2.0...v3.3.0) (2024-05-20)


### Features

* add tlsv1.3 to default cipher suites ([#128](https://github.com/launchdarkly/erlang-server-sdk/issues/128)) ([4074483](https://github.com/launchdarkly/erlang-server-sdk/commit/407448308d9d0f4aaaef0243cec16885f7300a7c))

## [3.2.0](https://github.com/launchdarkly/erlang-server-sdk/compare/v3.1.0...v3.2.0) (2024-03-14)


### Features

* Always inline contexts for feature events ([#119](https://github.com/launchdarkly/erlang-server-sdk/issues/119)) ([e5c6cc4](https://github.com/launchdarkly/erlang-server-sdk/commit/e5c6cc4da4cd6dc59326bb5fa0b0a75864c72bc7))
* Redact anonymous attributes within feature events ([#120](https://github.com/launchdarkly/erlang-server-sdk/issues/120)) ([d334861](https://github.com/launchdarkly/erlang-server-sdk/commit/d33486181d87e38cff15a423e44f11cee79c8766))

## [3.1.0](https://github.com/launchdarkly/erlang-server-sdk/compare/v3.0.4...v3.1.0) (2024-01-04)


### Features

* For otp 25+ use public_key:cacerts_get for the default certificate list. ([#114](https://github.com/launchdarkly/erlang-server-sdk/issues/114)) ([b7065aa](https://github.com/launchdarkly/erlang-server-sdk/commit/b7065aacb2bdfab1a395eb8bdd5a0754b19bee1a))


### Bug Fixes

* Make gun open errors explicitly into temporary failures ([#118](https://github.com/launchdarkly/erlang-server-sdk/issues/118)) ([fc70445](https://github.com/launchdarkly/erlang-server-sdk/commit/fc70445daf179e3d24a5dc5685f5db6ea0ee91cc))

## [3.0.4](https://github.com/launchdarkly/erlang-server-sdk/compare/v3.0.3...v3.0.4) (2023-12-04)


### Bug Fixes

* handle `already_started` when starting instance ([#111](https://github.com/launchdarkly/erlang-server-sdk/issues/111)) ([5e181d4](https://github.com/launchdarkly/erlang-server-sdk/commit/5e181d44c371dc1021255090bceab8151d7dfb76))

## [3.0.3](https://github.com/launchdarkly/erlang-server-sdk/compare/v3.0.2...v3.0.3) (2023-11-17)


### Bug Fixes

* Allow Elixir projects to read flags from a local file ([#106](https://github.com/launchdarkly/erlang-server-sdk/issues/106)) ([c290599](https://github.com/launchdarkly/erlang-server-sdk/commit/c290599223c9115115b36628bc16bc529bb87afd))

## [3.0.2](https://github.com/launchdarkly/erlang-server-sdk/compare/v3.0.1...v3.0.2) (2023-11-16)


### Bug Fixes

* Update certifi dependency to 2.12.0 ([b0c5e56](https://github.com/launchdarkly/erlang-server-sdk/commit/b0c5e56066fc432705a822adbecef723ce77a86c))

## [3.0.1](https://github.com/launchdarkly/erlang-server-sdk/compare/v3.0.0...v3.0.1) (2023-09-26)


### Bug Fixes

* Fix arithmetic error in stream re-connection logic. ([#104](https://github.com/launchdarkly/erlang-server-sdk/issues/104)) ([416af68](https://github.com/launchdarkly/erlang-server-sdk/commit/416af68f61975cbfbab1b5e38982c4b489043a8e))

## [3.0.0](https://github.com/launchdarkly/erlang-server-sdk/compare/2.1.2...v3.0.0) (2023-09-14)

**Version 3.0 requires Gun 2.x**. There are no changes to the Erlang SDK API or functionality. However, version 3.0 now requires [Gun 2.x](https://hex.pm/packages/gun).

If your application depends directly on Gun, or if you have other dependencies that use Gun, then you must ensure that they work with Gun 2.x.

### ⚠ BREAKING CHANGES

* Upgrade to support Gun 2.x ([#99](https://github.com/launchdarkly/erlang-server-sdk/issues/99))

### Features

* Upgrade to support Gun 2.x ([#99](https://github.com/launchdarkly/erlang-server-sdk/issues/99)) ([f15bf4d](https://github.com/launchdarkly/erlang-server-sdk/commit/f15bf4d8011c3d83e127b6aefb6e55c67c359649))

## [2.1.2](https://github.com/launchdarkly/erlang-server-sdk/compare/2.1.1...v2.1.2) (2023-08-24)


### Bug Fixes

* Changes for OTP 26. ([#93](https://github.com/launchdarkly/erlang-server-sdk/issues/93)) ([5f40282](https://github.com/launchdarkly/erlang-server-sdk/commit/5f40282f56a825138af9ca869e9a2c99bdeecd08))

### Changed
* Update to `eredis` version `1.7.1`.

## [2.1.1] - 2023-08-02
### Fixed:
- Fixed `ldclient_instance:options()` to include new `redis_tls` option. Only specs affected.

## [2.1.0] - 2023-08-01
### Added:
- A new configuration option, `redis_tls`, for configuring TLS settings for redis. When this option is omitted Redis will not use TLS. When specified it should contain a list of `ssl:tls_option()`. These options will be forwarded to `eredis`.

## [2.0.5] - 2023-06-12
### Changed:
- Upgraded `yamerl` to version `0.10.0`.

## [2.0.4] - 2023-06-05
### Fixed:
- Remove error log message associated with debugging redis initialization state.

## [2.0.3] - 2023-05-30
### Fixed:
- Add missing `boolean()` type to the `ldclient_context:attribute_value()` definition.

## [2.0.2] - 2023-05-26
### Fixed:
- Fixed an issue that would prevent using values from redis for `variation` or `all_flags_state` calls before client initialization was complete. After this change if the erlang SDK is using an initialized redis prefix, then it will be able to evaluate against that store before initialization is complete. Note that the SDK did not previously store the `$inited` key used when detecting that a store is initialized, so the store will need updated by this SDK version (or newer) at least once before it would be considered initialized.

## [2.0.1] - 2023-05-04
### Fixed:
- Fixed an issue where invalid contexts would generate events resulting in a crash in the event server.

## [2.0.0] - 2023-02-22
The latest version of this SDK supports LaunchDarkly's new custom contexts feature. Contexts are an evolution of a previously-existing concept, "users." Contexts let you create targeting rules for feature flags based on a variety of different information, including attributes pertaining to users, organizations, devices, and more. You can even combine contexts to create "multi-contexts." 

For detailed information about this version, please refer to the list below. For information on how to upgrade from the previous version, please read the [migration guide](https://docs.launchdarkly.com/sdk/server-side/erlang/migration-1-to-2).

### Added:
- Added a new module, `ldclient_context`, which defines the new "context" model.
- All SDK methods that took an `ldclient_user:user()` now accept an `ldclient_context:context()` as well.
- Added `ldclient_flagbuilder:if_match/4`, `ldclient_flagbuilder:if_not_match/4`, `ldclient_flagbuilder:and_match/4`, and `ldclient_flagbuilder:and_not_match/4` which allow creating rules targeting specific context kinds using `ldclient_testdata`.

### Changed _(breaking changes from 1.x)_:
- The secondary meta-attribute, which previously affected percentage rollouts, no longer exists. If you set an attribute with that name in `ldclient_context:context()`, it will simply be a custom attribute like any other.
- Evaluations now treat the anonymous attribute as a simple boolean, with no distinction between a false state and an undefined state.
- The `binary()` values in `private_attributes` in the configuration map now represent attribute references. If an attribute name had started with a `/`, then that will need to be escaped. For instance `/myAttribute` would now reference an attribute named `myAttribute` not an attribute named `/myAttribute`. The attribute reference would need to be updated to the escaped form `/~1myAttribute`.
- `ldclient_flagbuilder:variation_for_all_users` has been replaced with `ldclient_flagbuilder:variation_for_all` and now applies to contexts.
- `ldclient_flagbuilder:variation_for_user` has been replaced with `ldclient_flagbuilder:variation_for_context` and requires a context kind to be provided.
- `user_keys_capacity` has been replaced with `context_keys_capacity` in the option configuration map.

### Changed (behavioral changes):
- The SDK can now evaluate segments that have rules referencing other segments.
- Analytics event data now uses a new JSON schema due to differences between the context model and the old user model.

### Removed:
- Removed the `secondary` meta-attribute in `ldclient_user:user()`.
- The `ldclient:alias` method no longer exists because alias events are not needed in the new context model.
- The `inline_users_in_events` option no longer exists because it is not relevant in the new context model.

## [1.6.0] - 2023-01-30
### Added:
- `application` option, for configuration of application metadata that may be used in LaunchDarkly analytics or other product features. This does not affect feature flag evaluations.
```
ldclient:start_instance("sdk-key", #{
  application => #{
    id => <<"my-app-id">>,
    version => <<"my-app-version">>
  }
})
```
- Added support for using server time, from response headers, when determining if debug events should be sent.

### Changed:
- Updated jitter/backoff implementation to be consistent with other SDK implementations.
- Upgraded `lru` to version `2.4.0`.
- Upgrade `certifi` to version `2.10.0`.
- Removed dependency on `backoff`.

### Fixed:
- Fixed an issue where the SDK did not handle deleted flags/segments correctly in combination with evaluation of all flags.
- Allow for track data to be `null`.

## [1.5.0] - 2022-06-23
### Changed:
- Updated `certifi` to 2.9.0.
- Updated `shotgun` to 0.5.3. This should obviate the need to override `shotgun` in `mix.exs` for Elixir projects.

### Fixed:
- Updated URI parsing to work with OTP 25. Removing the usage of `http_uri:parse` and replacing it with `uri_string:parse`.

## [1.4.0] - 2022-04-20
### Added:
- `ldclient:all_flags_state/3` to be used instead of `ldclient:all_flags_state/1 or /2` if you are passing flag data to the front end for use with the JavaScript SDK. It preserves some flag metadata that the front end requires in order to send analytics events correctly. It does NOT yet support selecting client-side-enabled flags.
- `ldclient_testdata` is a new way to inject feature flag data programmatically into the SDK for testing—either with fixed values for each flag, or with targets and/or rules that can return different values for different users. Unlike the file data source, this mechanism does not use any external resources, only the data that your test code has provided.
- Support for the [SDK test harness](https://github.com/launchdarkly/sdk-test-harness).

### Fixed:
- An issue with handling `firstName` and `lastName` in rules. The SDK uses `first_name` and `last_name` atoms for these fields and there was an issue with when the attribute names were converted. Now name conversion for attributes are done after evaluation and processing of private attributes.
- `ldclient:track` and `ldclient:tack_metric` will not allow for types other than `map()` to be used for `data`.
- The SDK was sending identify events for users with an empty key when it should not.
- The SDK would send duplicate events for a user which had been identified and then was noticed by a feature evaluation. Now the event will be de-duplicated correctly within the LRU cache timeout.
- Rule matches against dates in the user object, which could not be parsed, would cause evaluation to fail and return the default value. Now they will correctly result in the rule not matching instead.
- The configuration was not trimming trailing `/` from URLs.

### Changed:
- Event fields which contained false or null will not generally be omitted from events for compactness.
- Clarifications to documentation.

## [1.3.2] - 2021-12-30
### Fixed:
- The file `file_auto_update` feature was not working correctly. If the flag files did not contain any changes between polling intervals, then the file system watcher would crash. (Thanks, [matt-glover](https://github.com/launchdarkly/erlang-server-sdk/pull/52)!)

## [1.3.1] - 2021-11-09
### Fixed:
- Updated the `options()` typings for `ldclient_instance:start` to include missing configuration options. These included redis configuration, ld relay configuration, cache ttl, file data source configuration, and the http options. This is not a functionality change, but will correct issues reported by the dialyzer.

## [1.3.0] - 2021-11-03
### Added:
- Support for configuring HTTP options. Including:
     - The ability to specify custom headers.

     ```
      ldclient_config:parse_options("sdk-key", #{
        http_options => #{
            custom_headers => [
                {"Basic-String-Header", "String"},
                {"Binary-String-Header", "Binary"}
            ]}
        }),
    ```
    - The ability to specify a custom connect timeout.
 
    ```
    ldclient_config:parse_options("sdk-key", #{
        http_options => #{
            connect_timeout => 2000
        }
    }),
    ```
    - The ability to specify a custom TLS configuration.
    The default behavior for OTP is to use `verify_none` for TLS verification. If no configuration is specified, then the SDK will inherit this behavior.

    ```
    ldclient_config:parse_options("sdk-key", #{
        http_options => #{
            %% This is a list of tls_client_options()
            %% https://www.erlang.org/doc/man/ssl.html#type-tls_client_option
            tls_options => ldclient_config:tls_basic_options()
        }
    }),
    ```
    - A number of TLS configuration helpers. A full TLS configuration can be specified, but these methods provide a number of basic configurations.
        - `ldclient_config:tls_basic_options() -> [ssl:tls_client_option()]`  
        Create a basic TLS configuration which will try to use a default location for certificate authority store.
        If that store is not present, then instead the configuration will use a certifi store which is a Rebar3 dependency.
        - `ldclient_config:tls_basic_linux_options() -> [ssl:tls_client_option()]`
        Create a basic TLS configuration which will use a default location for a certificate store. If the store is not present, then it will produce an error.
        - `ldclient_config:tls_ca_certfile_options(CaStorePath :: string()) -> [ssl:tls_client_option()]`
        Create a basic TLS configuration with the specified certificate store. If the store is not present, then it will produce an error.
        - `ldclient_config:with_tls_revocation(Options :: [ssl:tls_client_option()]) -> [ssl:tls_client_option()]`
        Decorate a configuration with revocation checks. Currently revocation checks are not cached in OTP, so this will result in additional requests for each HTTP request.
        - `ldclient_config:tls_basic_certifi_options() -> [ssl:tls_client_option()]`
        Create a basic TLS configuration which will use the certifi store specified in the Rebar3 dependencies.

## [1.2.0] - 2021-10-18
### Added:
- The SDK now supports the ability to control the proportion of traffic allocation to an experiment. This works in conjunction with a new platform feature now available to early access customers.
- The SDK now supports the ability to read flags from a file.

## [1.1.3] - 2021-09-27
### Fixed:
- When a rule was missing both the rollout and the variation, and that rule was matched, then variation 0 would be returned instead of the default value.
- When a fall-through was missing both a rollout and a variation, then null would be returned instead of the default value.

## [1.1.2] - 2021-09-13
### Fixed:
- The SDK now forces connections to use HTTP/1.1 instead of the newer HTTP/2 protocol as an underlying dependency does not yet support HTTP/2. This change does not impact current behavior as LaunchDarkly’s servers do not yet accept requests with HTTP/2; however, this SDK change ensures operational continuity when LaunchDarkly’s services enable HTTP/2 compatibility.
- The SDK is more resilient when opening an SSE connection, processing events from the stream, and evaluating feature flags.

## [1.1.1] - 2021-08-06
### Changed:
- Updated the `eredis` dependency to version `1.4.0`. (Thanks, [jeffgrunewald](https://github.com/launchdarkly/erlang-server-sdk/pull/32)!)
- Updated the `jsx` dependency to version `3.1.0`. (Thanks, [bitwalker](https://github.com/launchdarkly/erlang-server-sdk/pull/35)!)
- Updated the `uuid` dependency to version `2.0.2`. (Thanks, [jeffgrunewald](https://github.com/launchdarkly/erlang-server-sdk/pull/32)!)
- Expanded test coverage to include OTP 24.

## [1.1.0] - 2021-05-06
### Added:
- `ldclient:alias/2` and `ldclient:alias/3` functions. These can be used to associate two user objects for analytics purposes with an alias event.


## [1.0.1] - 2021-02-23
### Changed:
- Removed internal storage files from generated documentation.




## [1.0.0] - 2021-02-22
Initial supported release of the SDK.

### Added:
- Added Redis feature store.
- Added LDD mode.
- Reload in-memory flag data when storage server fails.

### Changed:
- Parse flags and segments before in-memory storage.
- Updated the default base URL to `sdk.launchdarkly.com`.
- Events URL path from `api/events/bulk` to `/bulk`.
- Renamed `ldclient_settings` to `ldclient_config`.
- Renamed `ldclient:track_with_metric` to `ldclient:track_metric`.
- Improved generated documentation.

### Fixed:
- Ignore path in streaming put events.

### Removed:
- Removed `ldclient_settings`.
- Removed `ldclient:track_with_metric`.



## [1.0.0-beta4] - 2020-08-27

### Changed

- Updaters now initialize asynchronously.
- Updated `shotgun` from 0.4.0 to 0.5.0.

### Fixed

- Fixed `GenServer` crash on socket close in `handle_cast` in `ldclient_event_dispatch_httpc.erl`.
- Fixed network timeout on initial connection.
- Fixed restarting updates after a crash.
- Fixed updater initialization state bugs.

## [1.0.0-beta3] - 2020-05-18

### Added

- Added Erlang/OTP 23 image to CircleCI tests

### Fixed

- Fixed a bug preventing user first name and last name attibutes from properly being set
- Fixed dates in tests to be RFC3339 compliant
- Fixed dialyzer warning when application was started with `offline` option
- Fixed SSE parsing bug in shotgun library with a workaround

## [1.0.0-beta2] - 2020-02-20

### Changed

- Renamed `eld` to `ldclient` to better adhere to LaunchDarkly SDK naming conventions.
- Changed the `pkg_name` to `launchdarkly_server_sdk`

## [1.0.0-beta1] - 2020-02-12

### Added

- Added offline mode which stops the SDK making remote calls to LaunchDarkly and variation calls will then fall back to default values for your feature flags. You can do this by setting offline mode in the config map with the `offline` key.

- Added ETag polling cache for If-None-Match on update requests.

- The SDK now specifies a uniquely identifiable request header when sending events to LaunchDarkly to ensure that events are only processed once, even if the SDK sends them two times due to a failed initial attempt.

- Added an initialized function which indicates whether the SDK is in offline mode or if the update processor has been initialized.

### Changed

- Return last variation when user bucket exceeds variation weight sum.

- Client now checks initialization status when evaluating a variation or all flags.

## [1.0.0-alpha4] - 2019-12-19

### Added

- Support for experimentation features. See `eld:track_with_metric/4-5`.

### Fixed

- Custom URI configuration is now consistent with other SDKs
- Bucketing logic for custom non-string attributes is brought in line with the other SDKs

## [1.0.0-alpha3] - 2019-10-29

### Fixed

- Dependencies specify tagged versions and use hex (thank you @hez)
- `eld:all_flags_state/2` now uses correct non-default instance (thank you @hez)
- Streaming connection will now retry after initial request timeout

### Removed
- `eld:evaluate/3-4` which were deprecated in the previous version
- `erlang.mk`, `Makefile` now uses `rebar3`

## [1.0.0-alpha2] - 2019-08-07

### Added

- Support for all server side LaunchDarkly events
- `eld:variation/3-4` and `eld:variation_detail/3-4` functions to replace `eld:evaluate/3-4` to reflect the naming convention
- Feature to inline users inside events
- Feature to define global private user attributes, including making all user attributes private

### Fixed

- Events POST URI, it no longer gets HTTP 405 Method Not Allowed error

### Deprecated
- `eld:evaluate/3-4` will be removed in a future release

### Missing

- Polling support
- Known issues for some edge case error conditions, and other minor missing features

## [1.0.0-alpha1] - 2019-07-24

### Added

- Initial public release
- Support for streaming and evaluations

### Missing

- Events don't pass integration tests
- Polling support
- Other known issues and minor missing features
