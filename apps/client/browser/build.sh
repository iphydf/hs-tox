#!/bin/sh
# Build the wasm32-wasi hTox web bundle for the Hatter browser host inside
# shell.nix.
set -eu

out=$1
here=$(cd "$(dirname "$0")" && pwd)
cd "$here"

wasm32-wasi-cabal build exe:htox
"$here/../../../../third_party/hatter/browser/page.sh" "$(wasm32-wasi-cabal list-bin exe:htox)" "$out"
node "$here/icons.mjs" "$here/../platform/res/drawable" "$out/res"
