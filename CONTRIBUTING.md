# Contributing to the LaunchDarkly Server-Side SDK for Erlang/Elixir

LaunchDarkly has published an [SDK contributor's guide](https://launchdarkly.com/docs/sdk/concepts/contributors-guide?utm_source=github&utm_medium=sdk_readme&utm_campaign=devrel&utm_term=erlang_server_sdk&utm_content=erlang_server_sdk_docs) that provides a detailed explanation of how our SDKs work. See below for additional information on how to contribute to this SDK.

## Submitting bug reports and feature requests

The LaunchDarkly SDK team monitors the [issue tracker](https://github.com/launchdarkly/erlang-server-sdk/issues) in the SDK repository. Bug reports and feature requests specific to this SDK should be filed in this issue tracker. The SDK team will respond to all newly filed issues within two business days.

## Submitting pull requests

We encourage pull requests and other contributions from the community. Before submitting pull requests, ensure that all temporary or unintended code is removed. Don't worry about adding reviewers to the pull request; the LaunchDarkly SDK team will add themselves. The SDK team will acknowledge all pull requests within two business days.

The `main` branch holds development of version 4 of the SDK and publishes 4.x pre-releases. The `3.x` branch holds the 3.x release line. Open pull requests for 3.x fixes against the `3.x` branch.

## Build instructions

### Prerequisites

This project is built with [rebar3](https://www.rebar3.org/) and `make`. To run the unit tests you will need to install Docker and keep the Docker daemon running.

### Run all tasks

From the project root directory:

```
make
```

### Testing

To run all unit tests:

```
make tests
```
