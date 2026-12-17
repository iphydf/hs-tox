# hTox

hTox is a Tox client for Android, written in Haskell with
[Hatter](https://github.com/jappeace/hatter) on top of hs-tox (the Tox client
without a UI). It also includes iOS, desktop, terminal, and browser versions.

## Layout

- `src/` contains the main application code. `Model` tracks screen state on top
  of the hs-tox client, and `Store` persists data in SQLite across runs (Tox
  only reads the secret key, and migrations update the schema). `View` builds
  the screen widgets, while `App` connects `Model` and `View` to Hatter. `Theme`
  defines the light and dark colours, and `Emoji` and `Links` parse messages for
  display.
- `app/Main.hs` is the entry point used by the Hatter Android and iOS builds.
- `browser/` runs hTox in a browser using the Hatter browser host and a
  WebSocket gateway for Tox relays.
- `desktop/` runs hTox on the desktop using the Hatter Qt Quick platform and the
  Android icons.
- `ios/` contains the Xcode project and the script that builds the iOS app from
  it. The icons are made from the Android ones.
- `platform/` contains the Android manifest, theme and icons. The manifest also
  declares the foreground service of Hatter, which keeps Tox running when no
  screen is open.
- `terminal/` runs hTox in a terminal using the Hatter terminal platform and
  character icons.
- `nix/` contains the Hatter pin, the Android and iOS builds, and Haskell
  packages that are missing from nixpkgs. Hatter is built from
  `third_party/hatter` in this workspace with local changes. hs-toxcore,
  hs-toxav, hs-toxsync, and msgpack are built from local checkouts, and hs-tox
  is built from this repository.

## Android

To build and install the APK for arm64 phones:

```sh
nix/build-apk.sh htox.apk
adb install htox.apk
```

By default, the APK is signed with the Android debug key, like our other apps.
You can set `KEYSTORE` and `KEYSTORE_PASS` to sign it with a different
keystore. The first Android build compiles a cross GHC, which takes a while.

In the TokTok workspace, we can also build it with Bazel. This uses the same
compiler, but the workspace's own C libraries:

```sh
bazel run -c opt //hs-tox/apps/client:apk -- htox.apk
```

## iOS

To build hTox for iPhones and for the simulator on an Apple silicon Mac with
Xcode:

```sh
ios/build.sh out
```

This creates `out/htox.ipa` for iPhones and `out/htox.app` for the simulator.
The IPA isn't signed. You need to sign it to install it. First sign the extension
`PlugIns/PushExtension.appex`, and then the app using the entitlements in
`ios/hTox.entitlements`. The extension only needs the identifiers that every app
has. You can choose the bundle ID of the app, but the extension must have the
same one with `.push` at the end.

Notifications while hTox is closed require a paid Apple account and a bundle ID
with push notifications enabled. Without them, leave out `aps-environment`.

## Desktop

```sh
nix-build desktop
result/bin/htox
```

You can also run it from the desktop shell, which builds the Hatter Qt platform
locally.

```sh
cd desktop
nix-shell --run 'cabal run htox'
```

Both the desktop and terminal builds store their chats in `~/.local/share/htox`.
Outside NixOS, Qt from Nix won't find a GL driver and falls back to CPU
rendering without shadows. Run it under nixGL if you want to use the GPU.

## Terminal

```sh
cd terminal
nix-shell --run 'cabal run htox'
```

Chats are stored in `~/.local/share/htox`, encrypted with `database.key`, and
logs are written to `log.txt` in the same directory. Tab and the arrow keys move
focus between controls, Enter taps, Alt-Enter or right click long-presses, Esc
navigates back, and Ctrl-Q quits. Calls, camera, and location are not supported.

## Tests

Run the test suite on the desktop with `nix-shell`.

```sh
nix-shell --run 'cabal test'
```
