# Tox clients in Haskell

This is a Tox client without a UI, built on top of hs-toxcore, hs-toxav, and
hs-toxsync. It supports chats, contacts, files, avatars, calls, export and
import, and account devices. hTox (in `apps/client`) provides a UI for it.

`Tox.Client.Update` applies events to client state and returns Tox commands as
pure functions. `Tox.Client.Network` drives Tox and plays call audio through
`Tox.AV.Playout` from hs-toxav.

## Tests

The client tests and the tests for all three Tox libraries use the same Hspec
suite. Run it from the workspace root with `bazel test //hs-tox:all`. This runs
the laws at the same time as the others. To select examples, pass `--match` to
the test binary:

```sh
bazel test //hs-tox:testsuite --test_arg=--match --test_arg=Devices
```

`laws_test` runs nodes of all three libraries on a simulated network, where time
passes as fast as they compute. The `LeanSpec` examples use real sockets.

Each law tries only a few random scenarios by default. Set `TOX_TEST_SCALE` to
try more, e.g. 4 times as many:

```sh
bazel test //hs-tox:laws_test --test_env=TOX_TEST_SCALE=4
```

With Cabal, run `cabal test testsuite --test-options='--match Laws'` here.
The test binary links both native backends even if you select only client
examples. You need the toxcore and toxengine libraries, libuv and libsodium.

## Echo bot

`tools/echobot.hs` echoes messages, audio, and video back to friends. It is a
Haskell port of the rs-toxcore-c echobot, named echobot-hs so clients can call
both:

```sh
bazel run -c opt //hs-tox/tools:echobot
```

Send `!help` to list the available call commands.
