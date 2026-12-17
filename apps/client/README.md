# hTox

hTox is a Tox client for Android, written in Haskell with
[Hatter](https://github.com/jappeace/hatter) on hs-tox, the Tox client
without its UI.

- `src/`: the app. `Model` tracks screen state on top of the hs-tox client.
  `Store` persists data in SQLite across runs (Tox reads only the secret key
  and migrations update the schema). `View` builds screen widgets and `App`
  connects `Model` and `View` to Hatter. `Theme` defines light and dark
  colours; `Emoji` and `Links` parse messages for display.
- `app/Main.hs`: the entry point Hatter's Android build runs.
- `browser/`: hTox in a browser using the Hatter browser host and a WebSocket
  gateway for Tox relays.
- `desktop/`: hTox on desktop using the Hatter Qt Quick platform and Android
  icons.
- `platform/`: the Android manifest, theme, icons, activity, and the
  foreground service that keeps Tox running while no screen is open.
- `terminal/`: hTox in a terminal using the Hatter terminal platform and
  character icons.
- `nix/`: the Hatter pin, Android builds and Haskell packages missing from
  nixpkgs. Hatter builds from `third_party/hatter` in this workspace with local
  changes. hs-toxcore, hs-toxav, hs-toxsync and msgpack build from local
  checkouts, and hs-tox from this repository.

Build the APK, for arm64 phones:

```sh
nix-build nix/apk.nix
adb install result/htox.apk
```

We sign every APK with `nix/debug.keystore` to allow installing over previous builds.

Run the tests on the desktop:

```sh
nix-shell --run 'cabal test'
```

The first Android build compiles a cross GHC, which takes a while.

Build and run hTox on desktop:

```sh
nix-build desktop
result/bin/htox
```

Or run from the desktop shell, which also builds the Hatter Qt platform locally:

```sh
cd desktop
nix-shell --run 'cabal run htox'
```

Both desktop and terminal builds store chats in `~/.local/share/htox`.
Outside NixOS, Qt from Nix finds no GL driver and falls back to CPU rendering
without shadows. Run under nixGL to use the GPU.

Run hTox in a terminal:

```sh
cd terminal
nix-shell --run 'cabal run htox'
```

Chats live in `~/.local/share/htox`, encrypted with `database.key`, and logs
write to `log.txt` in the same directory. Tab and arrow keys move focus between
controls; Enter taps, Alt-Enter or right click long-presses, Esc navigates back
and Ctrl-Q quits. Calls, camera and location are not supported.
