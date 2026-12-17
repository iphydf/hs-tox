#!/bin/sh
# Build the wasm32-wasi hTox web bundle for the Hatter browser host.
# Run this inside shell.nix.
set -eu

out=$1
here=$(cd "$(dirname "$0")" && pwd)
cd "$here"

# A machine that never built with this cabal has no package list yet.
wasm32-wasi-cabal update
set -- "--extra-include-dirs=$LIBCRYPTO/include" "--extra-lib-dirs=$LIBCRYPTO/lib"
wasm32-wasi-cabal build "$@" exe:htox
"$here/../../../../third_party/hatter/browser/page.sh" "$(wasm32-wasi-cabal list-bin "$@" exe:htox)" "$out" hTox
node "$here/icons.mjs" "$here/../platform/res/drawable" "$out/res"
